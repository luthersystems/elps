// Copyright © 2018 The ELPS authors

package rdparser

import (
	"errors"
	"io"
	"strconv"
	"strings"

	"github.com/luthersystems/elps/internal/fmtraw"
	"github.com/luthersystems/elps/lisp"
	"github.com/luthersystems/elps/parser/token"
)

type reader struct {
}

// NewReader returns a lisp.Reader to use in a lisp.Runtime.
func NewReader() lisp.Reader {
	return &reader{}
}

// Read implements lisp.Reader.
func (*reader) Read(name string, r io.Reader) ([]*lisp.LVal, error) {
	s := token.NewScanner(name, r)
	p := New(s)
	return p.ParseProgram()
}

// ReadLocation implements lisp.LocationReader.
func (*reader) ReadLocation(name string, loc string, r io.Reader) ([]*lisp.LVal, error) {
	s := token.NewScanner(name, r)
	s.SetPath(loc)
	p := New(s)
	return p.ParseProgram()
}

// DefaultMaxParseDepth is the maximum nesting depth allowed by the parser.
// Deeply nested input (e.g. 50K+ unmatched parens) can overflow the Go
// goroutine stack with a fatal crash that recover() cannot catch.  This
// limit converts the fatal crash into a parse error.
//
// It bounds the PARSER's recursion only.  It used to be, incidentally, the
// only thing bounding the EVALUATOR's recursion as well -- nesting had to be
// parsed before it could be evaluated -- but that composition was never
// sound: a recursive macro generates nesting at expansion time and never
// passes through here, as does any embedder building an AST through the Go
// API.  lisp.DefaultMaxEvalNesting is the limit that bounds evaluation depth
// (issue #316); this one is not load-bearing for it.
const DefaultMaxParseDepth = 10000

// Parser is a lisp parser.
type Parser struct {
	src             *TokenSource
	nameReadback    map[string]bool
	locGivenAway    *token.Location
	lastNodeLoc     *token.Location
	pendingComments []*token.Token
	depth           int
	maxDepth        int
	parsing         bool
	preserveFormat  bool
}

// NewFromSource initializes and returns a Parser that reads tokens from src.
func NewFromSource(src *TokenSource) *Parser {
	return &Parser{
		src:      src,
		maxDepth: DefaultMaxParseDepth,
	}
}

// New initializes and returns a new Parser that reads tokens from scanner.
func New(scanner *token.Scanner) *Parser {
	return NewFromSource(NewTokenSource(scanner))
}

// NewFormatting initializes a Parser in format-preserving mode.
// Comments, bracket types, original literal text, and blank lines are
// attached as formatting metadata (internal/fmtmeta) on the returned AST.
func NewFormatting(scanner *token.Scanner) *Parser {
	p := New(scanner)
	p.preserveFormat = true
	return p
}

// Parse is a generic entry point that is similar to ParseExpression but is
// capable of handling EOF before reading an expression.
func (p *Parser) Parse() (*lisp.LVal, error) {
	p.ignoreComments()
	if p.src.IsEOF() {
		return nil, io.EOF
	}
	expr := p.ParseExpression()
	if expr.IsError() {
		return nil, lisp.GoError(expr)
	}
	// In formatting mode, check for a trailing comment on the same line
	// as the expression's closing bracket (e.g., (foo)) ;; comment).
	if p.preserveFormat {
		p.ignoreComments()
		if len(p.pendingComments) > 0 && p.pendingComments[0].PrecedingNewlines == 0 {
			fmtraw.EnsureMeta(expr).TrailingComment = p.pendingComments[0]
			p.pendingComments = p.pendingComments[1:]
		}
	}
	return expr, nil
}

// ParseProgram parses a series of expressions potentially preceded by a
// hash-bang, `#!`.
func (p *Parser) ParseProgram() ([]*lisp.LVal, error) {
	var exprs []*lisp.LVal

	p.ignoreHashBang()

	for {
		expr, err := p.Parse()
		if errors.Is(err, io.EOF) {
			break
		}
		if err != nil {
			return nil, err
		}
		exprs = append(exprs, expr)
	}

	return exprs, nil
}

// ParseExpression parses a single expression.  Unlike Parse, ParseExpression
// requires an expression to be present in the input stream and will report
// unexpected EOF tokens encountered.
func (p *Parser) ParseExpression() *lisp.LVal {
	p.depth++
	defer func() { p.depth-- }()
	if p.depth > p.maxDepth {
		return p.errorf("parse-error", "expression nesting exceeds maximum depth (%d)", p.maxDepth)
	}

	fn := p.parseExpression()

	// We have a token marking the beginning of an expression.  Flag that we
	// are currently in the middle of an expression while we finish parsing the
	// expression so that an Interactive parser can determine what state we are
	// in (and thus imply what the REPL prompt should be).
	if !p.parsing {
		p.parsing = true
		defer func() { p.parsing = false }()
	}

	expr := fn(p)
	if p.depth == 1 && !p.preserveFormat {
		// Seal each completed top-level expression: from here the tree may
		// be cached and shared by every environment that evaluates this
		// parse, and the sealed flag is what stops kernel mutation sites
		// from writing it in place (lisp/seal.go).  Sealing happens at
		// depth 1 — after every nested ParseExpression call has finished
		// its construction-time fixups — so the parser never writes a
		// sealed node's fields.  SealAST ignores error values.
		//
		// Format-preserving parses are excluded: they are the one path where
		// construction of a top-level node is NOT finished here — Parse()
		// attaches a same-line trailing comment to the expression's formatting metadata after this
		// point (`(foo) ;; c`), which would be a write to an already-sealed
		// node and would stale the fingerprint recorded at seal time.
		// Format trees are never evaluated or shared across environments
		// (the formatter only reads Meta), so they need no seal, and the
		// documented seal scope (Reader.Read, LoadString, ParseProgram, the
		// REPL — all non-format) already excludes them.
		expr.SealAST()
	}
	return expr
}

func (p *Parser) ignoreHashBang() {
	if p.PeekType() != token.HASH_BANG {
		return
	}
	p.src.Scan()
	if p.preserveFormat {
		// Preserve the hashbang + comment as a pending comment
		tok := *p.src.Token
		p.pendingComments = append(p.pendingComments, &tok)
	}
	if p.src.AcceptType(token.COMMENT) {
		if p.preserveFormat {
			tok := *p.src.Token
			// Merge hashbang text with the comment text
			if len(p.pendingComments) > 0 {
				p.pendingComments[len(p.pendingComments)-1].Text += tok.Text
			}
		}
	}
}

func (p *Parser) parseExpression() func(p *Parser) *lisp.LVal {
	p.ignoreComments()
	switch p.PeekType() {
	case token.INT:
		return (*Parser).ParseLiteralInt
	case token.INT_OCTAL_MACRO:
		return (*Parser).ParseLiteralIntOctal
	case token.INT_HEX_MACRO:
		return (*Parser).ParseLiteralIntHex
	case token.FLOAT:
		return (*Parser).ParseLiteralFloat
	case token.STRING:
		return (*Parser).ParseLiteralString
	case token.STRING_RAW:
		return (*Parser).ParseLiteralStringRaw
	case token.NEGATIVE:
		return (*Parser).ParseNegative
	case token.QUOTE:
		return (*Parser).ParseQuote
	case token.UNBOUND:
		return (*Parser).ParseUnbound
	case token.FUN_REF:
		return (*Parser).ParseFunRef
	case token.SYMBOL:
		return (*Parser).ParseSymbol
	case token.PAREN_L:
		return (*Parser).ParseConsExpression
	case token.BRACE_L:
		return (*Parser).ParseList
	case token.ERROR, token.INVALID:
		return func(p *Parser) *lisp.LVal {
			p.ReadToken()
			return p.errorf("scan-error", "%s", p.TokenText())
		}
	default:
		return func(p *Parser) *lisp.LVal {
			p.ReadToken()
			return p.errorf("parse-error", "unexpected token: %v", p.TokenType())
		}
	}
}

func (p *Parser) ParseLiteralInt() *lisp.LVal {
	if !p.Accept(token.INT) {
		return p.errorf("parse-error", "invalid integer literal: %v", p.PeekType())
	}
	text := p.TokenText()
	x, err := strconv.Atoi(text)
	if err != nil {
		return p.errorf("integer-overflow-error", "integer literal overflows int: %v", text)
	}
	v := p.Int(x)
	if m := fmtraw.Meta(v); p.preserveFormat && m != nil {
		m.OriginalText = text
	}
	return v
}

func (p *Parser) ParseLiteralIntOctal() *lisp.LVal {
	if !p.Accept(token.INT_OCTAL_MACRO) {
		return p.errorf("parse-error", "unexpected token: %v", p.PeekType())
	}
	macroText := p.TokenText()
	macroLoc := p.Location()
	if !p.Accept(token.INT_OCTAL) {
		if p.Accept(token.ERROR, token.INVALID) {
			return p.scanError("invalid-octal-literal")
		}
		return p.errorf("invalid-octal-literal", "unexpected token: %v", p.PeekType())
	}
	text := p.TokenText()
	x, err := strconv.ParseInt(text, 8, 0)
	if err != nil {
		return p.errorf("integer-overflow-error", "octal literal overflows int: %v", text)
	}
	v := p.tokenLValFrom(lisp.Int(int(x)), macroLoc)
	if m := fmtraw.Meta(v); p.preserveFormat && m != nil {
		m.OriginalText = macroText + text
	}
	return v
}

func (p *Parser) ParseLiteralIntHex() *lisp.LVal {
	if !p.Accept(token.INT_HEX_MACRO) {
		return p.errorf("parse-error", "unexpected token: %v", p.PeekType())
	}
	macroText := p.TokenText()
	macroLoc := p.Location()
	if !p.Accept(token.INT_HEX) {
		if p.Accept(token.ERROR, token.INVALID) {
			return p.scanError("invalid-hex-literal")
		}
		return p.errorf("invalid-hex-literal", "unexpected token: %v", p.PeekType())
	}
	text := p.TokenText()
	x, err := strconv.ParseInt(text, 16, 0)
	if err != nil {
		return p.errorf("integer-overflow-error", "hex literal overflows int: %v", text)
	}
	v := p.tokenLValFrom(lisp.Int(int(x)), macroLoc)
	if m := fmtraw.Meta(v); p.preserveFormat && m != nil {
		m.OriginalText = macroText + text
	}
	return v
}

func (p *Parser) ParseLiteralFloat() *lisp.LVal {
	if !p.Accept(token.FLOAT) {
		return p.errorf("parse-error", "invalid float literal: %v", p.PeekType())
	}
	text := p.TokenText()
	x, err := strconv.ParseFloat(text, 64)
	if err != nil {
		return p.errorf(lisp.CondInvalidFloat, "invalid floating point literal: %v", text)
	}
	v := p.Float(x)
	if m := fmtraw.Meta(v); p.preserveFormat && m != nil {
		m.OriginalText = text
	}
	return v
}

func (p *Parser) ParseLiteralString() *lisp.LVal {
	if !p.Accept(token.STRING) {
		return p.errorf("parse-error", "invalid string literal: %v", p.PeekType())
	}
	text := p.TokenText()
	s, err := strconv.Unquote(text)
	if err != nil {
		return p.errorf(lisp.CondInvalidString, "invalid string literal: %v", text)
	}
	v := p.String(s)
	if m := fmtraw.Meta(v); p.preserveFormat && m != nil {
		m.OriginalText = text
	}
	return v
}

func (p *Parser) ParseLiteralStringRaw() *lisp.LVal {
	if !p.Accept(token.STRING_RAW) {
		return p.errorf("parse-error", "invalid raw string literal: %v", p.PeekType())
	}
	text := p.TokenText()
	if len(text) < 6 {
		return p.errorf("parse-error", "invalid raw string literal: too short")
	}
	v := p.String(text[3 : len(text)-3])
	if m := fmtraw.Meta(v); p.preserveFormat && m != nil {
		m.OriginalText = text
	}
	return v
}

func (p *Parser) ParseQuote() *lisp.LVal {
	if !p.Accept(token.QUOTE) {
		return p.errorf("parse-error", "invalid quote: %v", p.PeekType())
	}
	prefixNewlines := p.src.Token.PrecedingNewlines
	prefixSpaces := p.src.Token.PrecedingSpaces
	quoteLoc := p.Location() // save ' location before parsing inner expression
	inner := p.ParseExpression()
	result := p.Quote(inner)
	if inner.IsError() {
		// p.Quote returns errors untouched, so the historical in-place
		// position fixups rewrote the error's own location to start at the
		// quote token.  Replicate that on a private copy of the location —
		// LVal locations are read-only outside package lisp (issue #362).
		if src, ok := inner.Source(); ok {
			applyPrefixLocation(&src, quoteLoc)
			inner.SetSource(&src)
		}
	} else {
		// Fix result up through the parser's own reference to the very
		// Location p.Quote gave it -- see lastNodeLoc.
		resultLoc := p.lastNodeLoc
		inheritEndPos(resultLoc, inner)
		applyPrefixLocation(resultLoc, quoteLoc)
	}
	p.hoistOperandComments(result, inner)
	p.applyPrefixNewlines(result, prefixNewlines, prefixSpaces)
	return result
}

func (p *Parser) ParseUnbound() *lisp.LVal {
	if !p.Accept(token.UNBOUND) {
		return p.errorf("parse-error", "invalid quote: %v", p.PeekType())
	}
	prefixNewlines := p.src.Token.PrecedingNewlines
	prefixSpaces := p.src.Token.PrecedingSpaces
	prefixLoc := p.Location() // save #^ location before parsing inner expression
	sym := p.locateSynthesized(lisp.Symbol("lisp:expr"))
	expr := p.ParseExpression()
	if expr.IsError() {
		return expr
	}
	// The head keeps the location locateSynthesized gave it -- the #^ token's
	// own -- and does NOT borrow the operand's.
	//
	// It used to borrow it, on the reasoning that "the head stands for the
	// whole #^ form, and pointing it at the operand keeps `#^x` reporting the
	// same position it always has" (#419).  That reasoning depended on the
	// aliasing this file no longer has: the operand's Location was the same
	// object as the enclosing form's, and applyPrefixLocation rewrote it to
	// the prefix, so borrowing the operand's Location was in fact how the head
	// ended up reporting the PREFIX.  Now that each node owns its Location,
	// borrowing the operand's would move the head to the operand and lose the
	// position it always had.  Keeping the #^ token's location preserves it,
	// and makes #^ agree with #', whose lisp:function head has spanned its
	// own "#'" since #419.

	// Ensure that the expression doesn't contain nested cons expressions.
	for _, c := range expr.Cells {
		if c.Type == lisp.LSExpr && !c.IsQuoted() {
			return p.errorf("unbound-expression-error", "unbound expression cannot contain nested expressions")
		}
	}
	result := p.SExpr([]*lisp.LVal{sym, expr})
	// Fix result up through the parser's own reference to the very Location
	// p.SExpr gave it -- see lastNodeLoc.
	resultLoc := p.lastNodeLoc
	p.recordSynthesizedBrackets(result)
	inheritEndPos(resultLoc, expr)
	applyPrefixLocation(resultLoc, prefixLoc)
	p.hoistOperandComments(result, expr)
	p.applyPrefixNewlines(result, prefixNewlines, prefixSpaces)
	return result
}

func (p *Parser) ParseFunRef() *lisp.LVal {
	if !p.Accept(token.FUN_REF) {
		return p.errorf("parse-error", "invalid quote: %v", p.PeekType())
	}
	prefixNewlines := p.src.Token.PrecedingNewlines
	prefixSpaces := p.src.Token.PrecedingSpaces
	prefixLoc := p.Location() // save #' location before parsing inner expression
	op := p.locateSynthesized(lisp.Symbol("lisp:function"))
	name := p.ParseSymbol()
	if name.IsError() {
		return name
	}
	// The operand has to be a name the reader gives back as a symbol. #' is
	// shorthand, printed in longhand as "(lisp:function <name>)", so a name
	// that reads back as anything else means the printer changed the program.
	//
	// "#'0" was rejected earlier by requiring a symbol-START rune in the
	// lexer, but '-' and '+' ARE symbol-start runes, so "#'-0", "#'-1",
	// "#'+0", "#'1.5" and "#'-1abc" all sailed past it and produced symbols
	// that turn back into INTs in longhand -- `elps fmt` silently rewriting a
	// function reference as a number. Found by FuzzFormatCompact on "#'-0".
	//
	// The check lives here and not in the lexer because the lexer is the
	// wrong layer to ask: "--" and "-a" lex as NEGATIVE, and only become
	// symbols when ParseNegative merges them. A token-level guard rejects
	// those valid names; re-reading through the parser gets them right.
	if !p.readsBackAsSymbol(name.Str) {
		return p.errorf("parse-error",
			"invalid symbol following #': %q does not read back as a symbol", name.Str)
	}
	result := p.SExpr([]*lisp.LVal{op, name})
	// Fix result up through the parser's own reference to the very Location
	// p.SExpr gave it -- see lastNodeLoc.
	resultLoc := p.lastNodeLoc
	p.recordSynthesizedBrackets(result)
	inheritEndPos(resultLoc, name)
	applyPrefixLocation(resultLoc, prefixLoc)
	p.hoistOperandComments(result, name)
	p.applyPrefixNewlines(result, prefixNewlines, prefixSpaces)
	return result
}

// locateSynthesized gives a node the parser SYNTHESIZED -- one that stands for
// a prefix the reader desugared rather than for a token of its own -- the real
// location of the prefix token it was synthesized from.  It must be called
// while that token is still the one under the cursor, i.e. immediately after
// the Accept that consumed it.
//
// WHY THIS IS NOT COSMETIC.  lisp.Symbol gives every new symbol
// lisp.nativeSource(), the shared "<native code>" location whose Pos is -1,
// and the head symbols behind #' and #^ were left carrying it.  That put a
// PARSER-PRODUCED node into the population that lisp.stampMacroExpansion
// treated as its own to rewrite: the stamp walk, then in place (it stamps a
// private copy since issue #582), replaced any Source that is nil or has
// Pos < 0 with the macro call site (and, with a debugger attached, attached
// a MacroExpansionInfo).
//
// Macro arguments are not evaluated, so a form containing #' reaches the
// macro's parameters as the caller's own parse-tree nodes and is spliced into
// the expansion; the stamp walk then wrote into the caller's parse tree.  The
// AST is not private to one evaluation.  LEnv.load evaluates the reader's
// nodes directly (it does not copy), a function body is the parse tree it was
// defined from and is re-entered on every call, and a *Package -- LFun bodies
// included -- is shared by pointer across the per-request environments an
// embedder derives from one registry.  Two environments expanding the same
// macro call therefore wrote to the same *LVal.Source word with nothing
// between them: elps#370, reported by -race at macro.go:276/277.
//
// Fixing it here rather than in the stamp walk is deliberate.  A synthetic
// location on a node the reader produced is wrong on its own terms -- a
// function reference the user wrote reported itself as "<native code>" -- and
// internal/fuzzval already documents the intended invariant: "every callable
// that receives an UNEVALUATED fragment receives it straight from the reader,
// so in production those nodes all carry real, distinct, per-node locations.
// Synthetic locations are what a COMPUTED value has."  Restoring that
// invariant empties the set of shared nodes the stamp can reach instead of
// teaching the stamp to recognise them, and it costs nothing at expansion
// time.  TestParserEmitsNoSyntheticSourceLocations pins it.
//
// The Location handed over is this node's own -- Parser.Location gives each
// caller a Location no other caller holds (elps#426) -- so the end positions
// written into it below reach only this node.  In practice this is the second
// ask about the prefix token, the first being prefixLoc in the caller, so what
// this node gets is a copy and the scanner's token keeps its own; nothing
// reads a token's end fields either way, since TokenEnd recomputes them from
// the token text.
func (p *Parser) locateSynthesized(v *lisp.LVal) *lisp.LVal {
	loc := p.Location()
	if loc == nil {
		return v
	}
	// No `p.src.Token != nil` here: Location returned a Location, so there is
	// a token under the cursor.  The second instance of that unreachable
	// conjunct, the one in tokenLVal, is what elps#430 is about; see the
	// token-under-the-cursor note above Parser.TokenText.
	loc.EndLine, loc.EndCol, loc.EndPos = token.TokenEnd(p.src.Token)
	//elps:aliases the producer-fixup contract, same as tokenLVal's: Parser.Location gives each caller a Location no other caller holds (elps#426), the end-position fixup above is this function's own and completes before the node escapes, and sealing freezes it at the end of the parse
	v.SetSource(loc)
	return v
}

// recordSynthesizedBrackets stamps the paren bracket kind onto an s-expression
// the parser BUILT rather than read -- the desugared forms behind #^ and #',
// which have no bracket of their own in the source.
//
// Without it those nodes reach the formatter with BracketType unset, and
// printer.bracketOpen falls back to '[' for any quoted value.  A quoted
// shorthand therefore printed as '[lisp:expr 0] -- the bracket quotes the
// value a second time, so it re-parses with a level of quoting the source
// never had.  Found by FuzzFormat on the input "'#^0".
func (p *Parser) recordSynthesizedBrackets(v *lisp.LVal) {
	m := fmtraw.Meta(v)
	if !p.preserveFormat || m == nil {
		return
	}
	m.BracketType = '('
}

// inheritEndPos copies the end position from inner's location onto outerLoc,
// for prefix forms where the outer node starts at the prefix token but ends
// at the inner expression's end.  outerLoc is the parser-owned Location most
// recently stamped onto the outer node by tokenLVal.
func inheritEndPos(outerLoc *token.Location, inner *lisp.LVal) {
	innerLoc, ok := inner.Source()
	if outerLoc != nil && ok {
		outerLoc.EndPos = innerLoc.EndPos
		outerLoc.EndLine = innerLoc.EndLine
		outerLoc.EndCol = innerLoc.EndCol
	}
}

// applyPrefixLocation overwrites the start position of a prefix form's
// location dst (quote, #', #^) with the prefix token's location. tokenLVal
// sets the node's source from the last consumed token, which for prefix
// forms is the inner expression — not the prefix. This corrects it so that
// e.g. '() has its location at the ' rather than at the (.
func applyPrefixLocation(dst, loc *token.Location) {
	if dst != nil && loc != nil {
		dst.File = loc.File
		dst.Path = loc.Path
		dst.Line = loc.Line
		dst.Col = loc.Col
		dst.Pos = loc.Pos
	}
}

// hoistOperandComments moves comments that landed on a prefix form's OPERAND
// up onto the prefix node itself.
//
// tokenLVal drains p.pendingComments onto whatever LVal it is building, and
// for a prefix form the first LVal built is the operand.  Every comment
// written anywhere in front of the operand therefore ends up attached to it --
// the ones before the prefix token ("; c\n#\'a") and the ones in the gap after
// it ("#^; c\na") alike.
//
// The printer reaches an operand through writeQuote or tryPrefixForm, and
// neither writes a child's LeadingComments; the s-expression and list printers
// do, but a prefix form is printed as neither.  Those comments were therefore
// DELETED: `elps fmt` turned
//
//	; c
//	#'a
//
// into "#'a", and "'\n; c\n[a]" into "'[a]".  Worse, when the operand could
// not be re-sugared the longhand path printed the comment INSIDE the form, so
// "#!/usr/bin/env elps\n#':%" formatted to "(lisp:function\n  #!/usr/bin/env
// elps\n  :%)" -- output the parser then rejected, because a hash-bang is only
// legal at the start of a program.  Found by FuzzGeneratedPipeline.
//
// It only bites when the prefix node has a Meta of its OWN.  lisp.Quote
// shallow-copies an unquoted operand, Meta pointer included, so "'\n; c\na"
// happened to survive -- the outer node saw the very same comments.  Quoting
// an ALREADY-quoted operand builds an LQuote node with a fresh Meta, and #'
// and #^ build a fresh two-cell s-expression, and those three lost them.
//
// Must run BEFORE applyPrefixNewlines, which reads LeadingComments to decide
// which gap the node's newline metadata describes.
func (p *Parser) hoistOperandComments(outer, inner *lisp.LVal) {
	if !p.preserveFormat || outer.IsError() || inner == nil {
		return
	}
	im := fmtraw.Meta(inner)
	if im == nil || len(im.LeadingComments) == 0 {
		return
	}
	if fmtraw.Meta(outer) == im {
		// Shared Meta: the comments are already on the node the printer
		// writes.  Moving them would move them onto themselves.
		return
	}
	om := fmtraw.EnsureMeta(outer)
	om.LeadingComments = append(om.LeadingComments, im.LeadingComments...)
	im.LeadingComments = nil
}

// applyPrefixNewlines sets the newline and spacing metadata on a prefix form
// (quote, #', #^) using the prefix token's values, which would otherwise be
// lost because tokenLVal reads from the inner expression's token.
func (p *Parser) applyPrefixNewlines(v *lisp.LVal, newlines int, spaces int) {
	if !p.preserveFormat || v.IsError() {
		return
	}
	m := fmtraw.EnsureMeta(v)
	if len(m.LeadingComments) > 0 {
		// Two independent gaps have to be recorded here, and NEITHER can be
		// left to tokenLVal.
		//
		// BlankLinesAfterComments is the gap between the last comment and
		// this node, which the prefix token measures because the prefix IS
		// this node's first token.  tokenLVal derived it from the INNER
		// expression's token, which sits after the prefix and so measures the
		// wrong whitespace: for ";\n'\n\n0" it recorded the blank line
		// between ' and 0 instead of the (none) between ; and ', so the blank
		// line moved on every re-format and Format stopped being idempotent.
		// Found by FuzzFormat.
		//
		// NewlineBefore / BlankLinesBefore describe the gap before the FIRST
		// COMMENT.  These used to be left alone on the premise that tokenLVal
		// had already taken them from that comment.  That held only while this
		// branch was reachable ONLY for a node sharing its operand's Meta --
		// the quote-a-plain-symbol case, where tokenLVal really did see the
		// comments.  hoistOperandComments made it reachable for #', #^ and
		// LQuote too, and those have a Meta of their OWN that tokenLVal filled
		// in BEFORE the hoist, from the operand token.  For #' that operand
		// inherits the prefix's own PrecedingNewlines -- readFunRef emits
		// FUN_REF and its symbol from a single readToken, with no
		// skipWhitespace between them -- so "(a)\n; c\n\n#'f\n" reported one
		// blank line before the comment and `elps fmt` INSERTED one, reflowing
		// a comment that describes the line above it.  It reaches real source:
		// the `; <-` markers in editors/vscode/test/grammar/basics.lisp are
		// syntax-test assertions ABOUT the preceding line, so moving them
		// changes what they assert.
		m.BlankLinesAfterComments = 0
		if newlines > 1 {
			m.BlankLinesAfterComments = newlines - 1
		}
		m.NewlineBefore = true
		m.BlankLinesBefore = 0
		if n := m.LeadingComments[0].PrecedingNewlines; n > 1 {
			m.BlankLinesBefore = n - 1
		}
	} else {
		// Clear any newlines tokenLVal took from the operand's closing
		// bracket, even when the prefix starts on the same line.
		m.NewlineBefore = newlines > 0
		m.BlankLinesBefore = max(0, newlines-1)
	}
	m.PrecedingSpaces = spaces
}

func (p *Parser) ParseNegative() *lisp.LVal {
	if !p.Accept(token.NEGATIVE) {
		return p.errorf("parse-error", "invalid negative: %v", p.PeekType())
	}
	switch p.PeekType() {
	case token.INT, token.FLOAT, token.SYMBOL:
		// The sign and the digits are two tokens that become one literal, so
		// the merged token has to inherit the SIGN's position AND its
		// whitespace bookkeeping -- the sign is the literal's first character,
		// so it is the sign that measures the gap in front of it.  The digits
		// are glued to the sign and always report a gap of zero.
		//
		// Only Source was carried over.  PrecedingNewlines therefore collapsed
		// to zero, tokenLVal cleared NewlineBefore, and the formatter put the
		// literal back on the previous line -- which, when that line ended in
		// a comment, meant "(a ; c\n-1)" formatted to "(a ; c -1)" and the
		// -1 was swallowed by the comment.  `elps fmt` silently deleting a
		// term from the program it was tidying.  Found by
		// FuzzGeneratedPipeline.
		p.src.Peek().Source = p.Location()
		p.src.Peek().PrecedingNewlines = p.src.Token.PrecedingNewlines
		p.src.Peek().PrecedingSpaces = p.src.Token.PrecedingSpaces
		p.src.Peek().Text = p.TokenText() + p.src.Peek().Text
	default:
		return p.Symbol(p.TokenText())
	}
	return p.ParseExpression()
}

func (p *Parser) ParseSymbol() *lisp.LVal {
	if !p.Accept(token.SYMBOL) {
		return p.errorf("parse-error", "invalid symbol: %v", p.PeekType())
	}
	tok := p.src.Token
	// Most symbol tokens have no ':' and none of the checks below applies to
	// them. Find the ':' in place: strings.Split allocated a slice for every
	// symbol, 17% to 19% of all allocations of a parse
	// (luthersystems/elps#944).
	colon := strings.IndexByte(tok.Text, ':')
	if colon < 0 {
		return p.Symbol(tok.Text)
	}
	pieces := [2]string{tok.Text[:colon], tok.Text[colon+1:]}
	if strings.IndexByte(pieces[1], ':') >= 0 {
		// More than one ':'.
		return p.errorf("invalid-symbol", "invalid symbol %q", tok.Text)
	}
	if pieces[1] == "" {
		return p.errorf("invalid-symbol", "invalid symbol %q", tok.Text)
	}
	// A package-qualified symbol NAMES A BINDING: "pkg:name" is the qualified
	// spelling of the symbol "name" inside package "pkg", so both halves have
	// to be names the reader gives back as symbols on their own.
	//
	// They were not checked, and "a:1" was the result -- the symbol named "1"
	// in package "a". Nothing else in the language can write that name: a bare
	// 1 is an INT, and docs/lang.md has said since the beginning that
	// identifiers cannot start with a number. The binding it creates is
	// reachable only through the qualified spelling and can never be imported
	// usefully by use-package, so it is a trap rather than a capability.
	//
	// This is the same defect as "#'0", recorded in lexer.readFunRef: isWord
	// is the CONTINUATION rune class and admits digits, and readSymbol gets
	// away with using it only because it is entered after isWordStart or ':'
	// has already matched. Matching ':' is what admits the digit here. The
	// fix is deliberately the same one ParseFunRef got -- re-read the name and
	// require a symbol back -- rather than a second, differently-worded rune
	// test. Re-reading also states the requirement exactly: it accepts "+1"
	// and ".1", which ARE writable as bare symbols, and it keeps working if
	// the number syntax changes. Issue #319.
	//
	// A LEADING ':' IS NOT COVERED, deliberately: ":1" is a keyword, and a
	// keyword names no binding. It is a self-evaluating literal that PutGlobal
	// explicitly refuses to bind, so the rule above has nothing to say about
	// it. See docs/lang.md, "Keywords".
	if pieces[0] != "" {
		for _, piece := range pieces {
			if !p.readsBackAsSymbol(piece) {
				return p.errorf("invalid-symbol",
					"invalid symbol %q: %q does not read back as a symbol", tok.Text, piece)
			}
		}
	}
	return p.Symbol(tok.Text)
}

func (p *Parser) ParseConsExpression() *lisp.LVal {
	if !p.Accept(token.PAREN_L) {
		return p.errorf("parse-error", "invalid symbol: %v", p.PeekType())
	}
	open := p.src.Token
	expr := p.SExpr(nil)
	if m := fmtraw.Meta(expr); p.preserveFormat && m != nil {
		m.BracketType = '('
	}
	for {
		p.ignoreComments()
		p.attachTrailingComment(expr)
		if p.src.IsEOF() {
			// open.Source.Copy(): the error outlives the parse, and the
			// token's Location belongs to the scanner (elps#426).
			return p.errorAtf(open.Source.Copy(), "unmatched-syntax", "unclosed %s opened at %s", open.Text, open.Source)
		}
		if p.PeekType() == token.BRACE_R {
			p.ReadToken()
			return p.errorf("mismatched-syntax", "expected ) to close %s opened at %s, but found ]", open.Text, open.Source)
		}
		if p.Accept(token.PAREN_R) {
			// Set end position from closing bracket.  p.SExpr stamped expr
			// with the opening bracket token's Location, so open.Source is
			// the parser's own reference to expr's location (issue #362).
			if p.src.Token.Source != nil && open.Source != nil {
				open.Source.EndPos = p.src.Token.Source.Pos + 1
				open.Source.EndLine = p.src.Token.Source.Line
				open.Source.EndCol = p.src.Token.Source.Col + 1
			}
			p.recordClosingBracketNewline(expr)
			break
		}
		x := p.ParseExpression()
		if x.IsError() {
			return x
		}
		expr.Cells = append(expr.Cells, x) //elps:mutates children accumulate onto this parse's own node (p.SExpr/p.QExpr above) while the tree is parser-owned
	}
	p.captureInnerTrailingComments(expr)
	return expr
}

func (p *Parser) ParseList() *lisp.LVal {
	if !p.Accept(token.BRACE_L) {
		return p.errorf("parse-error", "invalid symbol: %v", p.PeekType())
	}
	open := p.src.Token
	expr := p.QExpr(nil)
	if m := fmtraw.Meta(expr); p.preserveFormat && m != nil {
		m.BracketType = '['
	}
	for {
		p.ignoreComments()
		p.attachTrailingComment(expr)
		if p.src.IsEOF() {
			// open.Source.Copy(): the error outlives the parse, and the
			// token's Location belongs to the scanner (elps#426).
			return p.errorAtf(open.Source.Copy(), "unmatched-syntax", "unclosed %s opened at %s", open.Text, open.Source)
		}
		if p.PeekType() == token.PAREN_R {
			p.ReadToken()
			return p.errorf("mismatched-syntax", "expected ] to close %s opened at %s, but found )", open.Text, open.Source)
		}
		if p.Accept(token.BRACE_R) {
			// Set end position from closing bracket.  p.QExpr stamped expr
			// with the opening bracket token's Location, so open.Source is
			// the parser's own reference to expr's location (issue #362).
			if p.src.Token.Source != nil && open.Source != nil {
				open.Source.EndPos = p.src.Token.Source.Pos + 1
				open.Source.EndLine = p.src.Token.Source.Line
				open.Source.EndCol = p.src.Token.Source.Col + 1
			}
			p.recordClosingBracketNewline(expr)
			break
		}
		x := p.ParseExpression()
		if x.IsError() {
			return x
		}
		expr.Cells = append(expr.Cells, x) //elps:mutates children accumulate onto this parse's own node (p.SExpr/p.QExpr above) while the tree is parser-owned
	}
	p.captureInnerTrailingComments(expr)
	return expr
}

func (p *Parser) ignoreComments() {
	for p.Accept(token.COMMENT) {
		if p.preserveFormat {
			tok := *p.src.Token // copy the token
			p.pendingComments = append(p.pendingComments, &tok)
		}
	}
}

// attachTrailingComment checks if the first pending comment is an inline
// trailing comment (PrecedingNewlines == 0) on the last child of parent.
// If so, it moves the comment from pendingComments to the child's TrailingComment.
func (p *Parser) attachTrailingComment(parent *lisp.LVal) {
	if !p.preserveFormat || len(parent.Cells) == 0 || len(p.pendingComments) == 0 {
		return
	}
	if p.pendingComments[0].PrecedingNewlines == 0 {
		last := parent.Cells[len(parent.Cells)-1]
		fmtraw.EnsureMeta(last).TrailingComment = p.pendingComments[0]
		p.pendingComments = p.pendingComments[1:]
	}
}

// recordClosingBracketNewline records whether the closing bracket was on
// its own line in the source.
func (p *Parser) recordClosingBracketNewline(expr *lisp.LVal) {
	if !p.preserveFormat {
		return
	}
	if p.src.Token.PrecedingNewlines > 0 {
		fmtraw.EnsureMeta(expr).ClosingBracketNewline = true
	}
}

// captureInnerTrailingComments moves any remaining pending comments to the
// expression's InnerTrailingComments. These are comments that appear between
// the last child and the closing bracket of an s-expression or list.
func (p *Parser) captureInnerTrailingComments(expr *lisp.LVal) {
	if !p.preserveFormat || len(p.pendingComments) == 0 {
		return
	}
	fmtraw.EnsureMeta(expr).InnerTrailingComments = p.pendingComments
	p.pendingComments = nil
}

func (p *Parser) ReadToken() *token.Token {
	p.src.Scan()
	return p.src.Token
}

// THE TOKEN-UNDER-THE-CURSOR INVARIANT (elps#430).
//
// TokenSource.Token starts nil and is only ever assigned by scan(), so "no
// token under the cursor" is a real state; token.Source documents it -- "Token
// returns nil if Scan has not been called."  Inside this file that state is
// unreachable: every caller of TokenText, TokenType and Location runs after an
// Accept or a ReadToken has consumed a token, and the parser never rewinds to
// before the first one.
//
// It is reachable through the EXPORTED API, and it panicked.  All three
// accessors are exported, NewFromSource is exported, and
//
//	p := rdparser.NewFromSource(rdparser.NewTokenStreamSource(stream))
//	p.Location()
//
// dereferenced a nil *Token -- "invalid memory address or nil pointer
// dereference" -- from an accessor whose entire job is to answer a question
// about the parser's state.  An embedder driving a Parser through
// NewFromSource/TokenStream/TokenGenerator, which is what those exist for, has
// no way to ask "have you started yet?" except by calling one of these.
//
// So each answers with the value that already means "nothing here": nil, ""
// and token.INVALID (the zero Type, which renders as "invalid").  Inside the
// parser the branch is never taken, so this STATES the invariant rather than
// weakening it -- once, here, instead of at each call site.  tokenLVal used to
// carry such a restatement, `p.src.Token != nil`, one line after Location()
// had already dereferenced that same pointer: it could not fail, and it
// advertised a contract the rest of the file does not honour.

// TokenText returns the text of the token under the cursor, or "" if no token
// has been scanned yet.
func (p *Parser) TokenText() string {
	if p.src.Token == nil {
		return ""
	}
	return p.src.Token.Text
}

// TokenType returns the type of the token under the cursor, or token.INVALID
// if no token has been scanned yet.
func (p *Parser) TokenType() token.Type {
	if p.src.Token == nil {
		return token.INVALID
	}
	return p.src.Token.Type
}

// Location returns the position of the token under the cursor, as a Location
// the caller OWNS.  No two callers are ever given the same one.
//
// THE DEFECT (elps#426).  This used to return p.src.Token.Source -- the
// scanner's own object -- so every caller asking about one token took joint
// ownership of it with every other, and the parser has callers that WRITE
// through what Location returns.  tokenLVal stores it on the LVal it is
// building and then writes EndLine/EndCol/EndPos into it; a prefix form builds
// TWO LVals from one token, because the operand is parsed first and nothing is
// consumed after it, so the operand's token is still under the cursor when the
// enclosing s-expression is built.  Both nodes held that one object, and
// applyPrefixLocation then rewrote it to the prefix's column -- moving the
// operand's reported position along with the form's.  "#'car" reported the
// symbol "car" as spanning "#'car"; "#^a" gave all three of its nodes one
// position.  Longhand "(quote x)" consumes a ")" after its operand, so its
// form is built from a different token, and it reported "x" at "x" all along:
// #426 is the two spellings disagreeing about where the operand is.
//
// THE MODEL.  A Location is MOVED, not shared.  Scanner.LocStart allocates one
// per token; the parser hands that object to the FIRST caller to ask about the
// token, which is the node the token produces, and gives every later caller an
// independent copy.  The scanner's per-token allocation therefore becomes the
// AST node's, rather than being duplicated by it.
//
// Ownership is tracked by comparing against the last object given away, which
// is sufficient because the parser never returns to an earlier token: a
// pointer equal to locGivenAway is necessarily the current token's, asked for
// a second time.  A token whose Location has been given away is not thereby
// corrupted -- the new owner writes only the End fields (tokenLVal) or is a
// private copy (every prefix form's enclosing node, which is by construction
// a second ask), and the start fields the parser reads back off a token, in
// the "unclosed %s opened at %s" errors, are never written.
//
// Copying HERE rather than only in tokenLVal is the choice among the three
// #426 lists.  It is the only one that also covers the next caller: errorf and
// scanError put the result on an error value that outlives the parse, and
// locateSynthesized writes end positions into it.
//
// The alternative -- copying unconditionally -- was implemented and measured
// first.  It costs one extra Location per parsed node: +7.4% to +8.5%
// allocs/op and +8.7% to +16.1% B/op across the six BenchmarkParser corpora,
// deterministic (all rows p=0.000, +-0%).  That is a real cost on the parse
// path for no additional safety, since a Location given away exactly once
// cannot be shared.
//
// A nil result means "no position": either no token has been scanned yet (see
// the token-under-the-cursor note above, elps#430) or the token carries no
// Location.  Callers store it on an LVal or an error, where nil Source already
// means the same thing.
func (p *Parser) Location() *token.Location {
	if p.src.Token == nil {
		return nil
	}
	loc := p.src.Token.Source
	if loc == nil {
		return nil
	}
	if loc == p.locGivenAway {
		return loc.Copy()
	}
	p.locGivenAway = loc
	return loc
}

func (p *Parser) PeekType() token.Type {
	return p.src.Peek().Type
}

// PeekLocation returns the position of the NEXT token, as a Location the
// caller owns.
//
// It copies unconditionally rather than taking ownership the way Location
// does (elps#426).  Taking it would give away the Location of a token the
// parser has not reached yet, so the node eventually built from that token
// would be the one paying for a copy -- charging the parse path for a call it
// did not make.  PeekLocation has no caller in this repository and is
// exported, which is the whole reason it is closed here: an embedder's peek
// must not be able to move a position the parser later reports.
func (p *Parser) PeekLocation() *token.Location {
	return p.src.Peek().Source.Copy()
}

func (p *Parser) String(s string) *lisp.LVal {
	return p.tokenLVal(lisp.String(s))
}

func (p *Parser) Symbol(sym string) *lisp.LVal {
	return p.tokenLVal(lisp.Symbol(sym))
}

func (p *Parser) Int(x int) *lisp.LVal {
	// Int and not SharedInt: the literal gets this token's location, and a
	// shared small integer cannot carry one.
	return p.tokenLVal(lisp.Int(x))
}

func (p *Parser) Float(x float64) *lisp.LVal {
	return p.tokenLVal(lisp.Float(x))
}

func (p *Parser) Quote(v *lisp.LVal) *lisp.LVal {
	if v.IsError() {
		return v
	}
	return p.tokenLVal(lisp.Quote(v))
}

func (p *Parser) SExpr(cells []*lisp.LVal) *lisp.LVal {
	return p.tokenLVal(lisp.SExpr(cells))
}

func (p *Parser) QExpr(cells []*lisp.LVal) *lisp.LVal {
	return p.tokenLVal(lisp.QExpr(cells))
}

func (p *Parser) tokenLVal(v *lisp.LVal) *lisp.LVal {
	return p.tokenLValFrom(v, nil)
}

// tokenLValFrom includes the optional #x or #o prefix in the value's span.
func (p *Parser) tokenLValFrom(v *lisp.LVal, prefix *token.Location) *lisp.LVal {
	// The parser owns the current token's Location, so it mutates the
	// end-position fields through its own reference before handing the same
	// reference to the LVal.  Callers that need to fix up positions after
	// tokenLVal returns (prefix forms, bracket-close fixups) likewise keep
	// their own *token.Location references instead of reading them back
	// through the LVal — LVal locations are read-only outside package lisp
	// (issue #362).
	loc := p.Location()
	// Set end position from the current token.
	//
	// A non-nil loc is by itself proof that there IS a token under the
	// cursor: Location returns nil when p.src.Token is nil.  The `p.src.Token
	// != nil` conjunct this condition used to carry could not fail -- and, in
	// the shape it was written, could not have caught anything either, because
	// Location() dereferenced p.src.Token one line above it (elps#430).
	if loc != nil {
		loc.EndLine, loc.EndCol, loc.EndPos = token.TokenEnd(p.src.Token)
		if prefix != nil {
			// Keep the digit token's own start for the parser cursor.
			prefix.EndLine, prefix.EndCol, prefix.EndPos = loc.EndLine, loc.EndCol, loc.EndPos
			loc = prefix
		}
	}
	// Record the exact object handed to the node.  Prefix forms fix their
	// result up afterwards and cannot read the pointer back out of the LVal
	// (locations are read-only outside package lisp -- issue #362 -- and
	// Source() returns a value copy), so the writable reference has to come
	// from here.  Location() will not serve: under the give-away-once rule
	// (elps#426) its second call for one token returns a COPY, and fixups
	// applied to that copy would land on an object no node holds.
	p.lastNodeLoc = loc
	//elps:aliases the documented producer-fixup contract (see the comment above and SetSource's doc): the parser owns this token's Location and keeps fixing up its end-position fields until the parse completes, after which sealing freezes it
	v.SetSource(loc)
	if p.preserveFormat {
		m := fmtraw.EnsureMeta(v)
		if len(p.pendingComments) > 0 {
			m.LeadingComments = p.pendingComments
			p.pendingComments = nil
		}
		// Compute newline info from the first pending comment or the current token.
		// When there are leading comments, also preserve the gap between the
		// last comment and the expression itself.
		tokenNewlines := p.src.Token.PrecedingNewlines
		newlines := tokenNewlines
		if len(m.LeadingComments) > 0 {
			newlines = m.LeadingComments[0].PrecedingNewlines
			if tokenNewlines > 1 {
				m.BlankLinesAfterComments = tokenNewlines - 1
			}
		}
		if newlines >= 1 {
			m.NewlineBefore = true
		}
		if newlines > 1 {
			m.BlankLinesBefore = newlines - 1
		}
		m.PrecedingSpaces = p.src.Token.PrecedingSpaces
	}
	return v
}

func (p *Parser) Accept(typ ...token.Type) bool {
	return p.src.AcceptType(typ...)
}

func (p *Parser) errorf(condition string, format string, v ...any) *lisp.LVal {
	err := lisp.ErrorConditionf(condition, format, v...)
	//elps:aliases producer-fixup contract (SetSource's documented convention): the parser owns the current token's Location and may still fix up its end-position fields; a parse error's position moving with those fixups is the intended behavior
	err.SetSource(p.Location())
	return err
}

func (p *Parser) errorAtf(source *token.Location, condition, format string, v ...any) *lisp.LVal {
	err := lisp.ErrorConditionf(condition, format, v...)
	err.SetSource(source)
	return err
}

func (p *Parser) scanError(condition string) *lisp.LVal {
	err := lisp.ErrorCondition(condition, errors.New(p.TokenText()))
	//elps:aliases producer-fixup contract (SetSource's documented convention) — see errorf above
	err.SetSource(p.Location())
	return err
}

// ParseResult holds the result of a fault-tolerant parse: a partial AST
// and any errors encountered during parsing.
type ParseResult struct {
	Exprs  []*lisp.LVal
	Errors []error
}

// maxRecoveryErrors is the maximum number of errors collected before
// ParseProgramFaultTolerant stops attempting to recover. This prevents
// runaway recovery on pathological input.
const maxRecoveryErrors = 50

// ParseProgramFaultTolerant parses a series of expressions like
// ParseProgram, but recovers from errors and continues parsing. It returns
// all successfully parsed expressions alongside all collected errors.
// This is useful for IDE/LSP scenarios where partial ASTs are valuable.
func (p *Parser) ParseProgramFaultTolerant() ParseResult {
	var result ParseResult

	p.ignoreHashBang()

	for {
		expr, err := p.Parse()
		if errors.Is(err, io.EOF) {
			break
		}
		if err != nil {
			result.Errors = append(result.Errors, err)
			// Once consumed, a terminal scanner error cannot be recovered from.
			// Keep recovering from ordinary lexical errors and from custom
			// token streams that do not expose terminal error state.
			if src, ok := p.src.lex.(interface{ Err() error }); ok && p.TokenType() == token.ERROR && src.Err() != nil {
				break
			}
			if len(result.Errors) >= maxRecoveryErrors {
				break
			}
			p.skipToNextExpression()
			continue
		}
		result.Exprs = append(result.Exprs, expr)
	}

	return result
}

// skipToNextExpression advances the token stream past the current error
// region to find the start of the next top-level expression. It consumes
// stray closing brackets and skips over any remaining tokens inside
// unbalanced brackets.
func (p *Parser) skipToNextExpression() {
	// Clear pending comments to prevent comment leakage across error boundaries.
	p.pendingComments = nil

	bracketDepth := 0
	for {
		if p.src.IsEOF() {
			return
		}
		switch p.PeekType() {
		case token.PAREN_L, token.BRACE_L:
			if bracketDepth == 0 {
				// Found the start of a new expression.
				return
			}
			bracketDepth++
			p.ReadToken()
		case token.PAREN_R, token.BRACE_R:
			p.ReadToken()
			if bracketDepth > 0 {
				bracketDepth--
			}
			// At depth 0, stray closers are consumed as orphans; continue.
		default:
			if bracketDepth == 0 {
				// Found a non-bracket token at top level — this is the
				// start of a new expression (e.g., a symbol or literal).
				return
			}
			p.ReadToken()
		}
	}
}

// PendingComments returns any comments collected but not yet attached to an
// LVal (e.g., trailing comments at end of file). Only useful in formatting mode.
func (p *Parser) PendingComments() []*token.Token {
	return p.pendingComments
}

// readsBackAsSymbol memoizes readsBackAsSymbol over the lifetime of p.
//
// The predicate is a pure function of the string, and source repeats names:
// substrate's phylum sources hold thousands of qualified-symbol occurrences
// drawn from ~200 distinct names, and ParseSymbol asks about both halves of
// every one of them. Without the cache the check costs +18% on the wall clock
// of parsing that corpus; with it the sub-parse runs once per distinct name
// per file.
func (p *Parser) readsBackAsSymbol(s string) bool {
	if ok, seen := p.nameReadback[s]; seen {
		return ok
	}
	ok := readsBackAsSymbol(s)
	if p.nameReadback == nil {
		p.nameReadback = make(map[string]bool)
	}
	p.nameReadback[s] = ok
	return ok
}

// readsBackAsSymbol reports whether s, parsed on its own, yields exactly one
// expression and that expression is a symbol named s.
//
// Used by ParseFunRef to reject #' operands that cannot survive the round trip
// through the printer, and by ParseSymbol to reject either half of a
// package-qualified symbol that is not a name (issue #319). Re-parsing rather
// than pattern-matching the name states the requirement exactly: an earlier
// attempt used strconv.ParseInt/ParseFloat and was wrong, because "-1abc" is
// not a number by either yet still reads back as an INT. Re-parsing also stays
// correct if the number syntax ever changes.
//
// s never contains a ':' at either call site -- ParseSymbol has already split
// on it and rejected any symbol with more than one -- so the ParseSymbol call
// below cannot recurse back into here.
func readsBackAsSymbol(s string) bool {
	if s == "" {
		return false
	}
	// NewScannerString, not NewScanner: this runs once per #' operand and
	// twice per package-qualified symbol, and NewScanner charges a 128KiB
	// sliding window per call regardless of how few bytes it scans.
	exprs, err := New(token.NewScannerString("", s)).ParseProgram()
	if err != nil || len(exprs) != 1 {
		return false
	}
	return exprs[0].IsSymbol(s)
}
