// Copyright © 2026 The ELPS authors

package lisp

import (
	"errors"
	"fmt"
	"strconv"
	"strings"
	"unicode"

	"github.com/luthersystems/elps/internal/lambdalist"
)

// The limits of CanonicalText.  Shared structure is written out once for
// each place it is used, so a small value can have a text of any size.
const (
	maxCanonicalNodes = 1 << 20
	maxCanonicalDepth = 10000
	maxCanonicalBytes = 1 << 26
	// maxCanonicalLookups limits the scopes searched for names, which is
	// uses times nesting and so can be large within the other limits.
	maxCanonicalLookups = 1 << 26
)

var errCanonicalSize = errors.New("canonical text: the code is too large or too deeply nested")

// CanonicalText returns form as text in which each name that form binds
// (with let, lambda, flet, match and the like) is a number: #1, #2 and so
// on, in the order the names first appear.  Forms that differ only in the
// names of their locals have one text, and forms that behave differently
// have different ones, within the limits below.  So a host can hash it to
// ask whether code changed.
//
// It exists because the name of a local can change when the code does not.
// A macro names its locals with gensym, which counts over the whole load:
// a gensym added in one file renames locals in every later one.  Printed
// text does not say which names are locals, so a host that hashed text had
// to guess from how a name looks, and could miss that a call of one
// function became a call of another.  Printed text also writes 1 and 1.0
// alike, and cuts off deep code, which this text does not.
//
// A name stays as written where it could matter, so a doubt shows as a
// change:
//
//   - a free name, such as a global function that form calls;
//   - a &key parameter, which callers write, and a parameter of expr;
//   - a local whose name is also in quoted data or a quasiquote template;
//   - every name, when form uses a macro, eval, builtin, or a special
//     operator that a host registered.  Each can lead to a use of a local
//     that form does not show: a macro by what it expands to, and eval by
//     its argument, which it runs in the scope of its caller.  So expand
//     form with MacroExpandAll first.
//
// local, which may be nil, reports further names to number, wherever they
// are in form.  It is for a form cut out of a larger one, which uses locals
// of the code around it that a tool named.  form alone cannot tell those
// from globals.  Uses of one such name get one number.
//
// Heads resolve in env, as the evaluator resolves them, so env must be in
// the package that form runs in.  A function value that lambda or defun
// made is read as its lambda form, and heads resolve where it was made; the
// values it captured are not part of the text.
//
// The text does not show:
//
//   - what a free name is bound to, or the package that form runs in;
//   - that a call is of a macro, when nothing in form says so: env does not
//     define its head, or the head is a value that code outside form made.
//     Such a call is read as a call of a function;
//   - a use of a local through a symbol that form does not hold.  funcall,
//     map and the like look a symbol up in the scope of their caller, so
//     (funcall (f)) can call a function by a name that f returns, and a
//     builtin of a host can evaluate its argument in that scope;
//   - the name of a local in printed code: an assert with no message puts
//     its test in the error, and a function can be formatted as a string.
//
// CanonicalText does not evaluate or modify form.  It returns an error when
// form or its text is too large, or when form holds a value with no text of
// its own: a native value, an error, or a function that is not a registered
// builtin.  Text is for comparing within one elps version: another can write
// it another way.
func (env *LEnv) CanonicalText(form *LVal, local func(name string) bool) (string, error) {
	c := &canonicalizer{
		env:     env,
		local:   local,
		resolve: env.Get,
		global:  env.GetGlobal,
		kept:    map[string]bool{lambdalist.Blank: true, TrueSymbol: true, FalseSymbol: true},
		macros:  make(map[string]bool),
		names:   make(map[string]string),
		uses:    make(map[*LVal]*canonicalBinding),
		written: make(map[string]bool),
	}
	if form.Type == LFun {
		c.writeStable(form)
		if form.Builtin() != nil || form.IsSpecialFun() || form.funEnv() == nil || len(form.Cells) == 0 {
			return "", errors.New("canonical text: the function is not a lambda")
		}
		pkg := env.Runtime.Registry.Package(form.Package())
		if pkg == nil {
			return "", fmt.Errorf("canonical text: unknown package: %q", form.Package())
		}
		c.resolve = closureResolver(env.Runtime.Registry, pkg, form.funEnv())
		c.global = closureResolver(env.Runtime.Registry, pkg, nil)
		head := Symbol(env.Runtime.Registry.Lang + ":lambda")
		form = Cells{head, SExpr(form.Cells[0].Cells)}.Append(form.Cells[1:]...).SExpr()
	}
	code, err := c.copy(form, 0)
	if err != nil {
		return "", err
	}
	c.walk(code)
	if c.lookups > maxCanonicalLookups {
		return "", errCanonicalSize
	}
	eachSymbol(code, func(sym *LVal) {
		if b, ok := c.uses[sym]; !ok {
			c.written[sym.Str] = true
			c.verbatim = c.verbatim || c.namesEval(sym)
		} else if b == nil && c.isMacro(sym) {
			c.verbatim = true
		}
	})
	if err := c.write(code); err != nil {
		return "", err
	}
	return c.out.String(), nil
}

// closureResolver returns a lookup of heads as a closure's code does them:
// in the frames it captured, then in its package.
func closureResolver(registry *PackageRegistry, pkg *Package, frames *LEnv) func(*LVal) *LVal {
	return func(sym *LVal) *LVal {
		p, name := pkg, sym.Str
		if i := strings.IndexByte(name, ':'); i >= 0 {
			if p = registry.Package(name[:i]); p == nil {
				return Nil()
			}
			name = name[i+1:]
		} else {
			for fr := frames; fr != nil; fr = fr.Parent() {
				for bound, v := range fr.Bindings() {
					if bound == name {
						return v
					}
				}
			}
		}
		return p.Get(Symbol(name))
	}
}

// canonicalBinding is one binding of a name.  Its address is its identity.
type canonicalBinding struct {
	// text is what is written for the name, or "" until it is decided.
	text string
	// macro says that macrolet made the binding.
	macro bool
}

// canonicalScope is one scope the walk is in.
type canonicalScope struct {
	names map[string]*canonicalBinding
	// function says that the scope is a function's, so what it binds are
	// parameters.  The walker names the scope of a macrolet and of each of
	// the macros in it by the one operator.
	function bool
}

// canonicalizer holds the state of one CanonicalText call.  It works on a
// copy in which each node is in one place, so a node says which occurrence
// of a name it is.
type canonicalizer struct {
	env *LEnv
	// resolve returns what a symbol is bound to where the form is, and
	// global what it is bound to outside any function, as funcall reads it.
	resolve, global func(sym *LVal) *LVal
	local           func(string) bool
	// uses maps each symbol node the walk resolved to its binding, or to
	// nil when it is free.
	uses map[*LVal]*canonicalBinding
	// kept holds the names that are never numbered, whatever local says.
	kept map[string]bool
	// written holds the names with a use that is not known.
	written map[string]bool
	// macros holds the names that a defmacro in the form defines, without
	// their packages.
	macros map[string]bool
	// names holds the numbers of the names local reports.
	names  map[string]string
	scopes []canonicalScope
	walker *CodeWalker
	out    strings.Builder
	nodes  int
	count  int
	// lookups is how many scopes were searched for names.
	lookups int
	// verbatim says that no name is numbered, because the form can use a
	// local that it does not show.  It is one answer for the whole form: a
	// macro is a value, which code can store in one place and call in
	// another, so where it matters cannot be told.
	verbatim bool
}

// charge counts one value at depth against the limits.
func (c *canonicalizer) charge(depth int) error {
	c.nodes++
	if c.nodes > maxCanonicalNodes || depth > maxCanonicalDepth {
		return errCanonicalSize
	}
	return nil
}

// copy returns form with a node of its own for each occurrence of a list or
// a symbol.  Every other value is shared, and not written.
func (c *canonicalizer) copy(v *LVal, depth int) (*LVal, error) {
	if err := c.charge(depth); err != nil {
		return nil, err
	}
	if v.Type == LSymbol {
		return &LVal{Type: LSymbol, Str: v.Str, quoted: v.quoted}, nil
	}
	if ShapeOf(v.Type) != ShapeList {
		return v, c.keepData(v, depth)
	}
	cells := make([]*LVal, len(v.Cells))
	keys := false
	for i, cell := range v.Cells {
		var err error
		if cells[i], err = c.copy(cell, depth+1); err != nil {
			return nil, err
		}
		switch {
		case cell.IsSymbol(KeyArgSymbol):
			keys = true
		case keys && cell.Type == LSymbol:
			c.kept[cell.Str] = true
		case keys && cell.Type == LSExpr && len(cell.Cells) > 0 && cell.Cells[0].Type == LSymbol:
			c.kept[cell.Cells[0].Str] = true // (name default)
		}
	}
	return &LVal{Type: v.Type, Cells: cells, quoted: v.quoted}, nil
}

// keepData records the names in v, a value inside the code that is not
// code, such as an array that a macro put there.
func (c *canonicalizer) keepData(v *LVal, depth int) error {
	if err := c.charge(depth); err != nil {
		return err
	}
	switch ShapeOf(v.Type) {
	case ShapeFun:
		c.verbatim = c.verbatim || v.IsSpecialFun() || c.opensScope(v)
		return nil
	case ShapeMap:
		pairs, err := canonicalPairs(v)
		if err != nil {
			return err
		}
		for _, pair := range pairs {
			if err := c.keepData(pair, depth+1); err != nil {
				return err
			}
		}
		return nil
	case ShapeLeaf:
		if v.Type == LSymbol {
			c.written[v.Str] = true
			c.verbatim = c.verbatim || c.namesEval(v)
		}
		return nil
	case ShapeList, ShapeArray, ShapeTagged:
		for _, cell := range v.Cells {
			if err := c.keepData(cell, depth+1); err != nil {
				return err
			}
		}
	case ShapeError, ShapeNative, ShapeMark, ShapeInvalid:
		// write refuses these.
	}
	return nil
}

// canonicalPairs returns the entries of the map v in the order of its keys.
// The Map of an embedder can return them in any order, or fail.
func canonicalPairs(v *LVal) ([]*LVal, error) {
	entries := v.MapEntries()
	if entries.IsError() {
		return nil, errorOf(entries)
	}
	sortMapEntriesByKey(entries.Cells)
	return entries.Cells, nil
}

// walk resolves the names in code, a tree that copy made.
func (c *canonicalizer) walk(code *LVal) {
	w := &CodeWalker{
		SpecialOp: func(head *LVal) (string, bool) {
			v := c.resolve(head)
			if v.Type != LFun || v.Builtin() == nil {
				return "", false
			}
			if v.IsSpecialOp() && !v.funData().core {
				return "host:" + registeredFunName(v), true // no kind: opaque
			}
			return c.env.specialOpOf(v)
		},
		Visit:     c.visit,
		MaxDepth:  maxCanonicalDepth,
		KeepGoing: true,
	}
	c.walker = w
	w.Walk(code)
}

func (c *canonicalizer) lookup(name string) *canonicalBinding {
	c.lookups += len(c.scopes)
	if c.lookups > maxCanonicalLookups {
		// Stop the walk here and not at its next list, since one list can
		// hold most of the uses.  The result is an error, so the answer is
		// not used.
		c.walker.fail(Error(errCanonicalSize))
		return nil
	}
	for i := len(c.scopes) - 1; i >= 0; i-- {
		if b := c.scopes[i].names[name]; b != nil {
			return b
		}
	}
	return nil
}

// isMacro reports whether sym, a free name that code uses, is bound to a
// macro or a special operator, or to what opensScope reports.
func (c *canonicalizer) isMacro(sym *LVal) bool {
	if c.macros[unqualified(sym.Str)] {
		return true
	}
	v := c.resolve(sym)
	return v.Type == LFun && v.IsSpecialFun() || c.opensScope(v)
}

// namesEval reports whether sym, a symbol in data, names what opensScope
// reports.  Those are functions, so the name can become a call: (funcall
// 'eval form).
func (c *canonicalizer) namesEval(sym *LVal) bool {
	return c.opensScope(c.resolve(sym)) || c.opensScope(c.global(sym))
}

// opensScope reports whether v is eval, or builtin, which returns eval when
// it is given its name.
func (c *canonicalizer) opensScope(v *LVal) bool {
	reg := c.env.Runtime.Registry
	pkg, name, _ := reg.RegisteredBuiltinName(v)
	return pkg == reg.Lang && (name == "eval" || name == "builtin")
}

// unqualified returns name without its package.
func unqualified(name string) string {
	return name[strings.LastIndexByte(name, ':')+1:]
}

func (c *canonicalizer) visit(n *WalkNode) bool {
	switch n.Event {
	case WalkForm:
		if n.Op != "" {
			c.verbatim = c.verbatim || specialFormKind(n.Op).opaque()
		} else if head := n.Node.Cells[0]; head.Type == LSymbol && !head.quoted {
			// The walker reports no use of the name in a call of a local
			// macro.
			b := c.lookup(head.Str)
			c.verbatim = c.verbatim || b != nil && b.macro
		}
	case WalkEnter:
		c.scopes = append(c.scopes, canonicalScope{names: make(map[string]*canonicalBinding), function: n.Function})
	case WalkLeave:
		c.scopes = c.scopes[:len(c.scopes)-1]
	case WalkBind:
		c.bind(n)
	case WalkRef, WalkSet:
		b := c.lookup(n.Node.Str)
		if n.Bound != (b != nil) {
			break // not resolved: the name stays
		}
		c.uses[n.Node] = b
		c.verbatim = c.verbatim || b != nil && b.macro
	case WalkDefine:
		if specialFormKind(n.Op) == kindDefmacro {
			c.macros[unqualified(n.Node.Str)] = true
		}
	case WalkLiteral, WalkData, walkEnd, walkFormalsOccurrence:
	}
	return true
}

func (c *canonicalizer) bind(n *WalkNode) {
	name := n.Node.Str
	if len(c.scopes) == 0 || strings.Contains(name, ":") {
		return // not a local, whatever let accepts; the name stays
	}
	if strings.HasPrefix(name, "&") || strings.HasPrefix(name, "%") {
		// The first cannot be bound, and code that fails must not read as
		// code that works.  expr counts its parameters by the % names in
		// its body, those that a let binds again included.
		c.kept[name] = true
	}
	top := c.scopes[len(c.scopes)-1]
	b := top.names[name]
	if b == nil {
		b = &canonicalBinding{macro: !top.function && specialFormKind(n.Op) == kindMacrolet}
		top.names[name] = b
	}
	// A name bound twice in one scope is one variable in a let*, and an
	// error in a lambda list.  One number for both shows either.
	c.uses[n.Node] = b
}

// eachSymbol calls fn with each symbol node of v, a tree that copy made.
func eachSymbol(v *LVal, fn func(*LVal)) {
	if v.Type == LSymbol {
		fn(v)
		return
	}
	if ShapeOf(v.Type) == ShapeList {
		for _, cell := range v.Cells {
			eachSymbol(cell, fn)
		}
	}
}

// write adds the text of v, whose size copy has checked.  Values that
// differ get texts that differ, so each value whose printed form could be
// read as another's starts with a # and its type.  No symbol starts with #.
func (c *canonicalizer) write(v *LVal) error {
	size := len(v.Str)
	if v.Type == LBytes {
		size = len(v.Bytes())
	}
	if c.out.Len()+size > maxCanonicalBytes {
		return errCanonicalSize
	}
	if v.quoted {
		c.out.WriteByte('\'')
	}
	switch v.Type {
	case LSymbol:
		c.out.WriteString(c.symbol(v))
		return nil
	case LInt:
		c.out.WriteString(strconv.Itoa(v.Int))
		return nil
	case LFloat:
		// The hexadecimal form has a p in it, which tells 1.0 from 1.
		c.out.WriteString("#float:" + strconv.FormatFloat(v.Float, 'x', -1, 64))
		return nil
	case LString:
		c.out.WriteString(strconv.Quote(v.Str))
		return nil
	case LBytes:
		c.out.WriteString("#bytes:" + strconv.Quote(string(v.Bytes())))
		return nil
	case LFun:
		pkg, name, ok := c.env.Runtime.Registry.RegisteredBuiltinName(v)
		if !ok {
			return errors.New("canonical text: the code holds a function that is not a registered builtin")
		}
		c.writeStable(v)
		c.out.WriteString("#builtin:" + strconv.Quote(pkg) + ":" + strconv.Quote(name))
		return nil
	case LSExpr:
		return c.writeCells("(", v.Cells)
	case LQuote:
		return c.writeCells("#quote(", v.Cells)
	case LArray:
		return c.writeCells("#array(", v.Cells)
	case LSortMap:
		pairs, err := canonicalPairs(v)
		if err != nil {
			return err
		}
		return c.writeCells("#map(", pairs)
	case LTaggedVal:
		return c.writeCells("#tagged:"+strconv.Quote(v.Str)+"(", v.Cells)
	case LInvalid, LError, LNative, LMarkTerminal, LMarkTailRec, LMarkMacExpand, LTypeMax:
	}
	return fmt.Errorf("canonical text: the code holds a value of type %v", v.Type)
}

// writeStable marks the function v when stable marked it, since a host can
// treat it differently (LEnv.CallStable).
func (c *canonicalizer) writeStable(v *LVal) {
	if IsStable(v) {
		c.out.WriteString("#stable:")
	}
}

func (c *canonicalizer) writeCells(open string, cells []*LVal) error {
	c.out.WriteString(open)
	for i, cell := range cells {
		if i > 0 {
			c.out.WriteByte(' ')
		}
		if err := c.write(cell); err != nil {
			return err
		}
	}
	c.out.WriteByte(')')
	return nil
}

// symbol returns the text of the symbol v.
func (c *canonicalizer) symbol(v *LVal) string {
	name := v.Str
	switch b := c.uses[v]; {
	case c.verbatim, c.kept[name]:
	case c.local != nil && c.local(name):
		if c.names[name] == "" {
			c.names[name] = c.next()
		}
		return c.names[name]
	case b != nil && !c.written[name]:
		if b.text == "" {
			b.text = c.next()
		}
		return b.text
	}
	if plainSymbol(name) {
		return name
	}
	// Go code can build a symbol of any text, such as one with a space.
	return "|" + strconv.Quote(name)
}

func (c *canonicalizer) next() string {
	c.count++
	return "#" + strconv.Itoa(c.count)
}

// plainSymbol reports whether name, written as it is, can only be read as a
// symbol: it has no character that write uses for something else, and does
// not look like a number.
func plainSymbol(name string) bool {
	for _, r := range name {
		if !unicode.IsLetter(r) && !unicode.IsDigit(r) && !strings.ContainsRune("._+-*/=<>!&~%?$:", r) {
			return false
		}
	}
	_, err := strconv.Atoi(name)
	return name != "" && err != nil
}
