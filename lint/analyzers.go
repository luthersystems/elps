// Copyright © 2024 The ELPS authors

package lint

import (
	"cmp"
	"fmt"
	"path/filepath"
	"slices"
	"sort"
	"strings"

	"github.com/luthersystems/elps/analysis"
	"github.com/luthersystems/elps/astutil"
	"github.com/luthersystems/elps/internal/codewalk"
	"github.com/luthersystems/elps/internal/lambdalist"
	"github.com/luthersystems/elps/internal/testforms"
	"github.com/luthersystems/elps/lisp"
	"github.com/luthersystems/elps/parser/rdparser"
	"github.com/luthersystems/elps/parser/token"
)

// AnalyzerSetUsage warns when `set` is used to reassign a symbol that was
// already bound by a prior `set` in the same file. The first `set` creating
// a binding is fine (ELPS has no `defvar`), but subsequent mutations of the
// same symbol should use `set!` to signal intent.
var AnalyzerSetUsage = &Analyzer{
	Name:     "set-usage",
	Severity: SeverityWarning,
	Doc:      "Warn when `set` is used to reassign an already-bound symbol.\n\nThe first `set` creating a new binding is fine — ELPS has no `defvar`, so `set` is the standard way to create top-level bindings. However, subsequent `set` calls on the same symbol should use `set!` to clearly signal mutation intent.",
	Run: func(pass *Pass) error {
		seen := make(map[string]bool)
		WalkSExprs(pass.Exprs, func(sexpr *lisp.LVal, depth int) {
			// Reset tracking when the package context changes.
			// Each package has its own namespace, so a `set` in a
			// new package is a first binding, not a reassignment.
			if HeadSymbol(sexpr) == "in-package" && depth == 0 {
				seen = make(map[string]bool)
				return
			}
			if HeadSymbol(sexpr) != "set" {
				return
			}
			if ArgCount(sexpr) < 1 {
				return
			}
			// Extract the symbol name from the first argument.
			// (set 'name value) — the arg is a quoted symbol.
			arg := sexpr.Cells[1]
			name := ""
			if arg.Type == lisp.LSymbol {
				name = arg.Str
			} else if arg.Type == lisp.LSExpr && arg.IsQuoted() && len(arg.Cells) > 0 && arg.Cells[0].Type == lisp.LSymbol {
				name = arg.Cells[0].Str
			}
			if name == "" {
				return
			}
			if seen[name] {
				src := SourceOf(sexpr)
				pass.Report(Diagnostic{
					Message: fmt.Sprintf("use set! instead of set to mutate '%s (already bound)", name),
					Pos:     posFromSource(astutil.SourceLoc(src)),
					EndPos:  endPosFromNode(src),
					Notes:   []string{"set creates a new binding; set! mutates an existing one"},
				})
			}
			seen[name] = true
		})
		return nil
	},
}

// AnalyzerInPackageToplevel warns when `in-package` is used inside nested
// expressions (function bodies, let forms, etc.) where it has no useful effect.
var AnalyzerInPackageToplevel = &Analyzer{
	Name:     "in-package-toplevel",
	Severity: SeverityWarning,
	Doc:      "Warn when `in-package` is used inside nested expressions.\n\n`in-package` only has meaningful effect at the top level of a file. Using it inside a `defun`, `let`, `lambda`, or other nested form is almost certainly a mistake.",
	Run: func(pass *Pass) error {
		WalkSExprs(pass.Exprs, func(sexpr *lisp.LVal, depth int) {
			if HeadSymbol(sexpr) == "in-package" && depth > 0 {
				src := SourceOf(sexpr)
				pass.Reportf(astutil.SourceLoc(src), "in-package should only be used at the top level")
			}
		})
		return nil
	},
}

// AnalyzerIfArity checks that `if` has exactly 3 arguments (condition, then, else).
var AnalyzerIfArity = &Analyzer{
	Name:     "if-arity",
	Severity: SeverityError,
	Doc:      "Check that `if` has exactly 3 arguments: condition, then-branch, else-branch.\n\nA missing else branch is a common source of subtle nil-return bugs. Extra arguments are silently ignored at parse time but indicate a structural error.",
	Run: func(pass *Pass) error {
		WalkSExprs(pass.Exprs, func(sexpr *lisp.LVal, depth int) {
			if HeadSymbol(sexpr) != "if" {
				return
			}
			argc := ArgCount(sexpr)
			if argc == 3 {
				return
			}
			head := sexpr.Cells[0]
			if argc < 3 {
				pass.Report(Diagnostic{
					Message: fmt.Sprintf("if requires 3 arguments (condition, then, else), got too few (%d)", argc),
					Pos:     posFromSource(astutil.SourceLoc(head)),
					EndPos:  endPosFromNode(head),
					Notes:   []string{"use cond for multi-branch conditionals, or provide an else branch"},
				})
			} else {
				pass.Report(Diagnostic{
					Message: fmt.Sprintf("if requires 3 arguments (condition, then, else), got too many (%d)", argc),
					Pos:     posFromSource(astutil.SourceLoc(head)),
					EndPos:  endPosFromNode(head),
					Notes:   []string{"if takes exactly (condition then-expr else-expr); use progn to group multiple expressions"},
				})
			}
		})
		return nil
	},
}

// AnalyzerLetBindings checks for malformed `let` and `let*` binding lists.
var AnalyzerLetBindings = &Analyzer{
	Name:     "let-bindings",
	Severity: SeverityError,
	Doc:      "Check for malformed `let`/`let*` binding lists.\n\nThe first argument to `let` or `let*` must be a list of (name value) pairs. A name is a symbol or a list pattern such as (list a b). Common mistakes include forgetting the outer list: `(let (x 1) ...)` instead of `(let ((x 1)) ...)`.",
	Run: func(pass *Pass) error {
		WalkSExprs(pass.Exprs, func(sexpr *lisp.LVal, depth int) {
			head := HeadSymbol(sexpr)
			if head != "let" && head != "let*" {
				return
			}
			headNode := sexpr.Cells[0]
			if ArgCount(sexpr) < 1 {
				pass.Report(Diagnostic{
					Message: head + " requires a binding list and body",
					Pos:     posFromSource(astutil.SourceLoc(headNode)),
					EndPos:  endPosFromNode(headNode),
				})
				return
			}
			bindings := sexpr.Cells[1]
			src := SourceOf(sexpr)

			// Bindings must be a list
			if bindings.Type != lisp.LSExpr {
				pass.Reportf(astutil.SourceLoc(src), "%s bindings must be a list, got %s", head, bindings.Type)
				return
			}

			// Each binding must be a 2-element list (symbol value)
			for i, binding := range bindings.Cells {
				if binding.Type != lisp.LSExpr {
					pass.Report(Diagnostic{
						Message: fmt.Sprintf("%s binding %d is not a list (did you forget the outer parentheses?)", head, i+1),
						Pos:     posFromSource(bindingSource(binding, src)),
						EndPos:  endPosFromNode(binding),
						Notes:   []string{"correct form: (let ((x 1) (y 2)) body...)"},
					})
					continue
				}
				if len(binding.Cells) == 0 {
					pass.Reportf(bindingSource(binding, src),
						"%s binding %d is empty", head, i+1)
					continue
				}
				name := binding.Cells[0]
				pattern := name.Type != lisp.LSymbol
				if pattern {
					if !isBindingPattern(name) {
						pass.Reportf(bindingSource(binding, src),
							"%s binding %d: first element must be a symbol or a list pattern, got %s", head, i+1, name.Type)
						continue
					}
					if err := checkBindingPattern(name); err != nil {
						pass.Reportf(bindingSource(binding, src),
							"%s binding %d: %v", head, i+1, err)
						continue
					}
				}
				switch {
				case len(binding.Cells) == 2:
				case pattern && len(binding.Cells) > 2 && binding.Cells[1].IsSymbol(":when"):
					pass.Reportf(bindingSource(binding, src),
						"%s binding %d (%v): a binding pattern takes no :when guard; use match to test a value", head, i+1, name)
				case pattern:
					pass.Reportf(bindingSource(binding, src),
						"%s binding %d (%v): expected 2 elements (pattern value), got %d", head, i+1, name, len(binding.Cells))
				default:
					pass.Reportf(bindingSource(binding, src),
						"%s binding %d (%s): expected 2 elements (symbol value), got %d", head, i+1, name.Str, len(binding.Cells))
				}
			}
		})
		return nil
	},
}

// isBindingPattern reports whether v, the first cell of a let binding that
// is not a symbol, is a list pattern: (list ...), (vector ...),
// (sorted-map ...), a record pattern or [name T] (a quoted list).  It also accepts (unquote
// sym) and every other list: in a macro template a list can expand to a
// symbol.  let also takes a literal pattern such as 42, but it binds no
// name and only tests the value, so the check goes on reporting it:
// (let ((42 1)) ...) is more likely a mistake than a test, and match
// states a test plainly.  checkBindingPattern checks the list's shape.
func isBindingPattern(v *lisp.LVal) bool {
	return v.Type == lisp.LSExpr
}

// checkBindingPattern checks the shape of the let binding pattern p with
// lisp's own rules (lisp.MatchPatternNames), so a pattern that let always
// refuses when it runs is reported here.  A pattern that holds an unquote
// is a macro template, whose shape is known only after expansion, so it
// is not checked.
func checkBindingPattern(p *lisp.LVal) error {
	if hasUnquote(p) {
		return nil
	}
	_, err := lisp.MatchPatternNames(p)
	return err
}

// bindingPatternNames returns the names that the let binding pattern p
// binds, or nil when p is a macro template or a bad pattern.
func bindingPatternNames(p *lisp.LVal) []*lisp.LVal {
	if hasUnquote(p) {
		return nil
	}
	names, err := lisp.MatchPatternNames(p)
	if err != nil {
		return nil
	}
	return names
}

// hasUnquote reports whether v holds an (unquote x) or an
// (unquote-splicing x) form at any depth.
func hasUnquote(v *lisp.LVal) bool {
	if v.Type != lisp.LSExpr {
		return false
	}
	if h := HeadSymbol(v); h == "unquote" || h == "unquote-splicing" {
		return true
	}
	for _, c := range v.Cells {
		if hasUnquote(c) {
			return true
		}
	}
	return false
}

// AnalyzerLetRecursion identifies unresolved self-references in closures
// created by let/let* initializers. It also works without workspace analysis.
var AnalyzerLetRecursion = &Analyzer{
	Name:     "let-recursion",
	Severity: SeverityWarning,
	Doc: "Warn when an initializer-created closure refers to its unavailable let/let* binding.\n\n" +
		"Use labels for local recursion. Known outer bindings and parameter shadows are respected. " +
		"Runs without --workspace; supply workspace context for functions defined in other files. " +
		"Quoted templates and opaque macro-dependent references are excluded; dynamic code is not fully covered.",
	Run: func(pass *Pass) error {
		semantics := pass.Semantics
		if semantics == nil {
			semantics = analysis.Analyze(pass.Exprs, nil)
		}
		state := letRecursionState{
			pass:       pass,
			unresolved: make(map[Position]string),
			shadowed:   make(map[string]bool),
			pending:    make(map[string][]letRecursionBinding),
		}
		for _, ref := range semantics.Unresolved {
			if !ref.InsideMacroCall && ref.Source != nil {
				state.unresolved[posFromSource(ref.Source)] = ref.Name
			}
		}
		if len(state.unresolved) == 0 {
			return nil
		}
		// Scope analysis recognizes special forms by spelling. Conservatively
		// skip bare spellings shadowed anywhere in this file or workspace;
		// explicitly qualified lisp: forms still identify the kernel forms.
		for _, sym := range semantics.Symbols {
			if sym.Source != nil || sym.External {
				state.shadowed[sym.Name] = true
			}
		}
		for _, expr := range pass.Exprs {
			state.walk(expr, 0)
		}
		return nil
	},
}

type letRecursionBinding struct {
	name  *lisp.LVal
	form  string
	depth int
}

type letRecursionState struct {
	pass       *Pass
	unresolved map[Position]string
	shadowed   map[string]bool
	pending    map[string][]letRecursionBinding
}

// walk visits the source once, tracking which initializer encloses a closure.
// Resolution is joined by source position: pass.Exprs and pass.Semantics can
// be separate parses, so comparing their LVal pointers would miss every ref.
func (s *letRecursionState) walk(node *lisp.LVal, depth int) {
	if s.visit(node, depth) {
		for _, child := range node.Cells {
			s.walk(child, depth)
		}
	}
}

// visit handles node and reports whether walk should descend into all of its
// children at the same function depth.
func (s *letRecursionState) visit(node *lisp.LVal, depth int) bool {
	if node == nil || node.IsQuoted() {
		return false
	}
	if node.Type == lisp.LSymbol {
		pos := posFromSource(astutil.SourceLoc(node))
		if s.unresolved[pos] != node.Str {
			return false
		}
		bindings := s.pending[node.Str]
		for i := len(bindings) - 1; i >= 0; i-- {
			binding := bindings[i]
			if depth <= binding.depth {
				continue // an immediate initializer reference is not recursion
			}
			s.pass.Report(Diagnostic{
				Message: fmt.Sprintf("%s initializer cannot refer to its own binding '%s'; use labels for local recursion", binding.form, node.Str),
				Pos:     pos,
				EndPos:  endPosFromNode(node),
				Notes: []string{
					"the closure captures the initializer's environment, which excludes the binding being introduced",
					"if this names a function from another file, provide --workspace so its outer binding can be resolved",
				},
				Related: relatedFromSource(astutil.SymbolLoc(binding.name), "binding introduced after its initializer"),
			})
			return false
		}
		return false
	}
	if node.Type != lisp.LSExpr || len(node.Cells) == 0 {
		return false
	}
	spelling := HeadSymbol(node)
	head := codewalk.Operator(node)
	switch head {
	case codewalk.OpQuote, codewalk.OpQuasiquote:
		return false
	case codewalk.OpLet, codewalk.OpLetSeq, codewalk.OpLambda, codewalk.OpExpr, codewalk.OpFlet, codewalk.OpLabels, codewalk.OpDefun, codewalk.OpDefmacro:
		if spelling == head && s.shadowed[head] {
			return false
		}
	}
	switch head {
	case codewalk.OpLet, codewalk.OpLetSeq:
		if len(node.Cells) < 2 || node.Cells[1] == nil || node.Cells[1].Type != lisp.LSExpr {
			return false
		}
		for _, binding := range node.Cells[1].Cells {
			if binding == nil || binding.Type != lisp.LSExpr || len(binding.Cells) != 2 || binding.Cells[0] == nil {
				continue
			}
			// The names a binding introduces: one symbol, or the names of
			// a match pattern (luthersystems/elps#910).  The initializer
			// is walked in every case, so a closure inside it is checked.
			names := []*lisp.LVal{binding.Cells[0]}
			if binding.Cells[0].Type != lisp.LSymbol {
				names = bindingPatternNames(binding.Cells[0])
			}
			previous := make([][]letRecursionBinding, len(names))
			for i, name := range names {
				previous[i] = s.pending[name.Str]
				s.pending[name.Str] = append(previous[i], letRecursionBinding{name: name, form: spelling, depth: depth})
			}
			s.walk(binding.Cells[1], depth)
			for i := len(names) - 1; i >= 0; i-- {
				s.pending[names[i].Str] = previous[i]
			}
		}
		for _, body := range node.Cells[2:] {
			s.walk(body, depth)
		}
	case codewalk.OpLambda:
		if len(node.Cells) >= 2 {
			for _, body := range node.Cells[2:] {
				s.walk(body, depth+1)
			}
		}
	case codewalk.OpExpr:
		for _, body := range node.Cells[1:] {
			s.walk(body, depth+1)
		}
	case codewalk.OpFlet, codewalk.OpLabels:
		if len(node.Cells) < 2 || node.Cells[1] == nil || node.Cells[1].Type != lisp.LSExpr {
			return false
		}
		for _, binding := range node.Cells[1].Cells {
			if binding != nil && binding.Type == lisp.LSExpr && len(binding.Cells) >= 2 {
				for _, body := range binding.Cells[2:] {
					s.walk(body, depth+1)
				}
			}
		}
		for _, body := range node.Cells[2:] {
			s.walk(body, depth)
		}
	case codewalk.OpDefun, codewalk.OpDefmacro:
		if len(node.Cells) >= 3 {
			for _, body := range node.Cells[3:] {
				s.walk(body, depth+1)
			}
		}
	default:
		return true
	}
	return false
}

// AnalyzerQuoteCall warns when set is called with an unquoted symbol
// as the first argument, which is almost always a mistake.
//
// NOTE: defconst is deliberately NOT checked. It is a macro that quotes its
// own name argument — (defconst x 42) expands to (set 'x 42) — so the
// correct spelling is the unquoted one. Flagging it reported every correct
// use, and the suggested "fix" of (defconst 'x 42) makes the program fail at
// runtime with "lisp:set: first argument is not a symbol: quote".
var AnalyzerQuoteCall = &Analyzer{
	Name:     "quote-call",
	Severity: SeverityWarning,
	Doc:      "Warn when set is called with an unquoted symbol argument.\n\nThe first argument to set should be a quoted symbol: (set 'x 42). Writing (set x 42) evaluates x first, which is rarely intended. This check does not flag set!, which takes an unquoted symbol by design, nor defconst, which quotes its own name argument.",
	Run: func(pass *Pass) error {
		WalkSExprs(pass.Exprs, func(sexpr *lisp.LVal, depth int) {
			head := HeadSymbol(sexpr)
			if head != "set" {
				return
			}
			if ArgCount(sexpr) < 1 {
				return
			}
			arg := sexpr.Cells[1]
			// Warn if the first argument is a bare (unquoted) symbol.
			// Quoted symbols have Quoted == true (e.g. 'x parses as
			// LSymbol{Quoted: true}). A bare LSymbol with Quoted == false
			// means the user forgot the quote.
			if arg.Type == lisp.LSymbol && !arg.IsQuoted() {
				src := SourceOf(sexpr)
				pass.Report(Diagnostic{
					Message: fmt.Sprintf("%s first argument should be quoted: (set '%s ...) not (set %s ...)", head, arg.Str, arg.Str),
					Pos:     posFromSource(astutil.SourceLoc(src)),
					EndPos:  endPosFromNode(src),
					Notes:   []string{fmt.Sprintf("did you mean (%s '%s ...)?", head, arg.Str)},
				})
			}
		})
		return nil
	},
}

// AnalyzerCondMissingElse warns when a cond has no default (else or true) clause.
var AnalyzerCondMissingElse = &Analyzer{
	Name:     "cond-missing-else",
	Severity: SeverityInfo,
	Doc:      "Warn when a cond expression has no default clause.\n\nWithout an else or (true ...) clause, cond returns nil when no condition matches. This is a common source of unexpected nil values. Add (else ...) or (true ...) as the last clause to handle the default case.",
	Run: func(pass *Pass) error {
		WalkSExprs(pass.Exprs, func(sexpr *lisp.LVal, depth int) {
			if HeadSymbol(sexpr) != "cond" {
				return
			}
			// Skip empty cond (no clauses)
			if ArgCount(sexpr) == 0 {
				return
			}
			// Check the last clause for else or true
			last := sexpr.Cells[len(sexpr.Cells)-1]
			if last.Type != lisp.LSExpr || len(last.Cells) == 0 {
				return // malformed clause, handled by cond-structure
			}
			head := last.Cells[0]
			if head.Type == lisp.LSymbol && isCondDefault(head.Str) {
				return // has default clause
			}
			src := SourceOf(sexpr)
			pass.Report(Diagnostic{
				Message: "cond has no default (else) clause",
				Pos:     posFromSource(astutil.SourceLoc(src)),
				EndPos:  endPosFromNode(src),
				Notes:   []string{"add (else ...) or (true ...) as the last clause to handle unmatched cases"},
			})
		})
		return nil
	},
}

// isCondDefault returns true if sym is a recognized default-clause head for cond.
// ELPS users commonly write (else ...), (true ...), (:else ...), or (:true ...).
func isCondDefault(sym string) bool {
	return sym == "else" || sym == "true" || sym == ":else" || sym == ":true"
}

// posFromSource converts a *token.Location to a Position, handling nil.
func posFromSource(src *token.Location) Position {
	if src == nil {
		return Position{}
	}
	return Position{File: src.File, Line: src.Line, Col: src.Col}
}

// endPosFromNode extracts an end position from a node. Uses EndLine/EndCol
// from the source location if available, otherwise estimates from the symbol
// name length. Returns zero Position when no end can be determined.
func endPosFromNode(node *lisp.LVal) Position {
	if node == nil {
		return Position{}
	}
	src, ok := node.Source()
	if !ok {
		return Position{}
	}
	if src.EndLine > 0 && src.EndCol > 0 {
		return Position{File: src.File, Line: src.EndLine, Col: src.EndCol}
	}
	if node.Type == lisp.LSymbol && len(node.Str) > 0 && src.Col > 0 {
		return Position{File: src.File, Line: src.Line, Col: src.Col + len(node.Str)}
	}
	return Position{}
}

func bindingSource(binding *lisp.LVal, fallback *lisp.LVal) *token.Location {
	if loc := astutil.SourceLoc(binding); loc != nil && loc.Line > 0 {
		return loc
	}
	return astutil.SourceLoc(fallback)
}

// AnalyzerDefunStructure checks for malformed `defun` and `defmacro` forms.
var AnalyzerDefunStructure = &Analyzer{
	Name:     "defun-structure",
	Severity: SeverityError,
	Doc:      "Check for malformed `defun`/`defmacro` definitions.\n\nA `defun` requires a symbol name and a formals list. An empty body (no-op) is valid. Common mistakes include non-symbol names or a non-list formals argument.",
	Run: func(pass *Pass) error {
		WalkSExprs(pass.Exprs, func(sexpr *lisp.LVal, depth int) {
			head := HeadSymbol(sexpr)
			if head != "defun" && head != "defmacro" {
				return
			}
			headNode := sexpr.Cells[0]
			argc := ArgCount(sexpr)
			if argc < 2 {
				pass.Report(Diagnostic{
					Message: fmt.Sprintf("%s requires at least a name and formals list (got %d argument(s))", head, argc),
					Pos:     posFromSource(astutil.SourceLoc(headNode)),
					EndPos:  endPosFromNode(headNode),
				})
				return
			}
			name := sexpr.Cells[1]
			if name.Type != lisp.LSymbol {
				pass.Report(Diagnostic{
					Message: fmt.Sprintf("%s name must be a symbol, got %s", head, name.Type),
					Pos:     posFromSource(astutil.SourceLoc(headNode)),
					EndPos:  endPosFromNode(headNode),
				})
			}
			formals := sexpr.Cells[2]
			if formals.Type != lisp.LSExpr {
				pass.Report(Diagnostic{
					Message: fmt.Sprintf("%s formals must be a list, got %s", head, formals.Type),
					Pos:     posFromSource(astutil.SourceLoc(headNode)),
					EndPos:  endPosFromNode(headNode),
				})
			}
		})
		return nil
	},
}

// AnalyzerCondStructure checks for malformed `cond` clauses.
var AnalyzerCondStructure = &Analyzer{
	Name:     "cond-structure",
	Severity: SeverityError,
	Doc:      "Check for malformed `cond` clauses.\n\nEach `cond` clause must be a non-empty list. The `else` clause, if present, must be last. Common mistakes include bare values instead of lists, or misplaced `else`.",
	Run: func(pass *Pass) error {
		WalkSExprs(pass.Exprs, func(sexpr *lisp.LVal, depth int) {
			if HeadSymbol(sexpr) != "cond" {
				return
			}
			src := SourceOf(sexpr)
			last := len(sexpr.Cells) - 1

			for i := 1; i < len(sexpr.Cells); i++ {
				clause := sexpr.Cells[i]
				clauseSrc := SourceOf(clause)
				if loc := astutil.SourceLoc(clauseSrc); loc == nil || loc.Line == 0 {
					clauseSrc = src
				}

				if clause.Type != lisp.LSExpr {
					pass.Report(Diagnostic{
						Message: fmt.Sprintf("cond clause %d is not a list", i),
						Pos:     posFromSource(astutil.SourceLoc(clauseSrc)),
						EndPos:  endPosFromNode(clauseSrc),
						Notes:   []string{"cond clauses must be lists: (cond ((test1) body1) ((test2) body2) (else default))"},
					})
					continue
				}
				if len(clause.Cells) == 0 {
					pass.Reportf(astutil.SourceLoc(clauseSrc), "cond clause %d is empty", i)
					continue
				}

				// Check for misplaced else
				if clause.Cells[0].Type == lisp.LSymbol && isCondDefault(clause.Cells[0].Str) {
					if i != last {
						pass.Reportf(astutil.SourceLoc(clauseSrc), "cond else clause must be last (is clause %d of %d)", i, last)
					}
				}
			}
		})
		return nil
	},
}

// AnalyzerBuiltinArity checks for wrong argument counts to known builtin functions.
var AnalyzerBuiltinArity = &Analyzer{
	Name:     "builtin-arity",
	Severity: SeverityError,
	Doc:      "Check argument counts for calls to known builtin functions and special forms.\n\nELPS builtin functions have well-defined argument signatures. This check catches calls with too few or too many arguments before runtime. User-defined functions that shadow builtin names are automatically excluded, including names bound by let/let*/flet/labels/macrolet. Binding lists, formals lists and threading macro children are also excluded.",
	Run: func(pass *Pass) error {
		// Collect user-defined names so we don't flag shadowed builtins.
		userDefs := UserDefined(pass.Exprs)

		// Collect AST nodes where arity checking should be skipped.
		skipNodes := aritySkipNodes(pass.Exprs)

		// Consume code events directly rather than building role maps and then
		// traversing the same tree again. The syntactic lint walk historically
		// omits the entire quasiquote, including its holes.
		walker := lisp.CodeWalker{KeepGoing: true, Visit: func(n *lisp.WalkNode) bool {
			if n.Event != lisp.WalkForm {
				return true
			}
			checkBuiltinArity(pass, n.Node, skipNodes, userDefs)
			return n.Op != "quasiquote"
		}}
		for _, expr := range pass.Exprs {
			codewalk.Forms(&walker, expr)
		}
		return nil
	},
}

func checkBuiltinArity(pass *Pass, sexpr *lisp.LVal, skipNodes map[*lisp.LVal]bool, userDefs map[string]bool) {
	if skipNodes[sexpr] {
		return
	}
	head := HeadSymbol(sexpr)
	if head == "" {
		return
	}
	if userDefs[head] {
		return
	}
	spec, ok := builtinArityTable[head]
	if !ok {
		return
	}
	argc := ArgCount(sexpr)
	if argc >= spec.min && (spec.max < 0 || argc <= spec.max) {
		return
	}
	helpNote := fmt.Sprintf("see (help '%s) or `elps doc %s` for usage", head, head)
	headNode := sexpr.Cells[0]
	if argc < spec.min {
		pass.Report(Diagnostic{
			Message: fmt.Sprintf("%s requires at least %d argument(s), got %d", head, spec.min, argc),
			Pos:     posFromSource(astutil.SourceLoc(headNode)),
			EndPos:  endPosFromNode(headNode),
			Notes:   []string{helpNote},
		})
	}
	if spec.max >= 0 && argc > spec.max {
		pass.Report(Diagnostic{
			Message: fmt.Sprintf("%s accepts at most %d argument(s), got %d", head, spec.max, argc),
			Pos:     posFromSource(astutil.SourceLoc(headNode)),
			EndPos:  endPosFromNode(headNode),
			Notes:   []string{helpNote},
		})
	}
}

// bindingList reads binding-list syntax selected by a walker operator event.
// Preserve the arity check's bare-spelling policy and permissive validation.
func bindingList(sexpr *lisp.LVal, op string) (*lisp.LVal, bool) {
	if HeadSymbol(sexpr) != op || ArgCount(sexpr) < 1 {
		return nil, false
	}
	funBinding := false
	switch op {
	case codewalk.OpLet, codewalk.OpLetSeq:
	case codewalk.OpFlet, codewalk.OpLabels, codewalk.OpMacrolet:
		funBinding = true
	default:
		return nil, false
	}
	binds := sexpr.Cells[1]
	if binds == nil || binds.Type != lisp.LSExpr {
		return nil, false
	}
	return binds, funBinding
}

// markLocallyShadowedCalls marks every call in form's subtree whose head is
// one of the names form binds, so those calls are not checked against the
// builtin arity table.
//
// The marking is scoped to the binding form's own subtree. A file-global name
// set would be simpler but silently disables the check for that name
// everywhere in the file: one unrelated (let ([map ...]) ...) in one function
// would suppress a genuine (map 'list) arity error in another. builtin-arity
// is a SeverityError check that gates the build, so it must not go quietly
// dark outside the scope that actually rebinds the name.
//
// Scoping to the whole form rather than to each binding's body is a
// deliberate over-approximation — it costs nothing in practice and avoids
// duplicating let/let*/flet/labels scope rules here.
func markLocallyShadowedCalls(form *lisp.LVal, binds *lisp.LVal, funBinding bool, skip map[*lisp.LVal]bool) {
	local := make(map[string]bool)
	for _, bind := range binds.Cells {
		if bind == nil || bind.Type != lisp.LSExpr || len(bind.Cells) == 0 {
			continue
		}
		if name := bind.Cells[0]; name.Type == lisp.LSymbol {
			local[name.Str] = true
		}
		if funBinding && len(bind.Cells) >= 2 {
			CollectFormals(bind.Cells[1], local)
		}
	}
	if len(local) == 0 {
		return
	}
	WalkSExprs([]*lisp.LVal{form}, func(sexpr *lisp.LVal, depth int) {
		if head := HeadSymbol(sexpr); head != "" && local[head] {
			skip[sexpr] = true
		}
	})
}

// aritySkipNodes returns a set of AST nodes that should be excluded from
// arity checking. This covers three cases:
//
//  1. Formals lists — (defun f (x y) ...) the (x y) is a parameter list,
//     not a function call.
//  2. Threading macro children — (thread-first v (get "key")) expands to
//     (get v "key"), so the static arg count is one less than the runtime count.
//  3. Binding-form entries — the (map (sorted-map)) inside
//     (let ((map (sorted-map))) ...) binds the name `map`; it is not a call
//     to the builtin `map`. Same for let*, flet, labels and macrolet, whose
//     entries additionally carry a formals list.
func aritySkipNodes(exprs []*lisp.LVal) map[*lisp.LVal]bool {
	skip := make(map[*lisp.LVal]bool)
	visit := func(sexpr, _ *lisp.LVal, op string, _ int) bool {
		if op == codewalk.OpQuasiquote {
			return false
		}
		if sexpr.Type != lisp.LSExpr || sexpr.IsQuoted() || len(sexpr.Cells) == 0 {
			return true
		}
		if HeadSymbol(sexpr) != op {
			return true
		}
		switch op {
		case codewalk.OpDefun, codewalk.OpDefmacro:
			// Formals at position 2: (defun name (formals...) body...)
			if ArgCount(sexpr) >= 2 {
				skip[sexpr.Cells[2]] = true
			}
		case codewalk.OpLambda:
			// Formals at position 1: (lambda (formals...) body...)
			if ArgCount(sexpr) >= 1 {
				skip[sexpr.Cells[1]] = true
			}
		case codewalk.OpThreadFirst, codewalk.OpThreadLast:
			// Children at positions 2+ are forms that get an extra arg
			// inserted by the macro: (thread-first val (f a)) => (f val a)
			for i := 2; i < len(sexpr.Cells); i++ {
				skip[sexpr.Cells[i]] = true
			}
		}
		if binds, funBinding := bindingList(sexpr, op); binds != nil {
			skip[binds] = true
			for _, bind := range binds.Cells {
				if bind == nil || bind.Type != lisp.LSExpr {
					continue
				}
				skip[bind] = true
				if funBinding && len(bind.Cells) >= 2 {
					skip[bind.Cells[1]] = true // formals list
				}
			}
			markLocallyShadowedCalls(sexpr, binds, funBinding, skip)
		}
		return true
	}
	for _, expr := range exprs {
		codewalk.Syntax(expr, codewalk.SyntaxContext{Parent: nil, Depth: 0}, visit)
	}
	return skip
}

// aritySpec defines the min/max argument count for a function.
// max == -1 means variadic (unlimited).
type aritySpec struct {
	min int
	max int
}

// builtinArityTable is the static arity table for all known builtins,
// special ops, and macros. Built from the Formals() definitions.
var builtinArityTable = buildArityTable()

func buildArityTable() map[string]aritySpec {
	table := make(map[string]aritySpec)

	// Parse a Formals() spec into min/max arity.
	parseFormals := func(name string, formals *lisp.LVal) {
		if formals == nil || formals.Type != lisp.LSExpr {
			return
		}
		minArity := 0
		maxArity := 0
		variadic := false
		inOptional := false
		inKey := false

		for _, sym := range formals.Cells {
			if sym.Type != lisp.LSymbol {
				continue
			}
			switch sym.Str {
			case "&rest":
				variadic = true
			case "&optional":
				inOptional = true
			case "&key":
				inKey = true
			default:
				if variadic {
					// The symbol after &rest is the variadic param name, skip
					continue
				}
				maxArity++
				if !inOptional && !inKey {
					minArity++
				}
			}
		}

		if variadic || inKey {
			table[name] = aritySpec{min: minArity, max: -1}
		} else {
			table[name] = aritySpec{min: minArity, max: maxArity}
		}
	}

	// Builtins
	for _, b := range lisp.DefaultBuiltins() {
		parseFormals(b.Name(), b.Formals())
	}

	// Special operators
	for _, op := range lisp.DefaultSpecialOps() {
		parseFormals(op.Name(), op.Formals())
	}

	// Macros
	for _, m := range lisp.DefaultMacros() {
		parseFormals(m.Name(), m.Formals())
	}

	// Remove entries that are checked by more specific analyzers to avoid
	// duplicate diagnostics.
	delete(table, "if")   // checked by if-arity
	delete(table, "cond") // checked by cond-structure

	return table
}

// AnalyzerRethrowContext warns when `rethrow` is used outside of a
// `handler-bind` form, and when `error-stack` or `error-message` is used
// outside both a `handler-bind` form and any function body (a function may be
// called from a handler). At runtime, all three read the error a handler-bind
// handler is handling and can only be called from within one; calling them
// elsewhere always produces an error.
var AnalyzerRethrowContext = &Analyzer{
	Name:     "rethrow-context",
	Severity: SeverityError,
	Doc:      "Warn when `rethrow` is used outside a `handler-bind` form, or `error-stack` or `error-message` outside both a `handler-bind` form and any function body.\n\n`rethrow` re-raises the current error being handled by handler-bind, preserving the original stack trace, and `error-stack` and `error-message` return that error's call stack and message. Calling either outside any handler-bind always produces an error at runtime.",
	Run: func(pass *Pass) error {
		walkRethrowContext(pass, func(sexpr *lisp.LVal, incomplete bool) {
			src := SourceOf(sexpr)
			if incomplete {
				pass.Report(Diagnostic{
					Message: "too many rethrow, error-stack or error-message calls in this form to check",
					Pos:     posFromSource(astutil.SourceLoc(src)),
					EndPos:  endPosFromNode(src),
					Notes:   []string{"the form shares or repeats calls past the checker's budget, so a call outside handler-bind cannot be ruled out; split the form"},
				})
				return
			}
			name := HeadSymbol(sexpr)
			pass.Report(Diagnostic{
				Message: name + " used outside handler-bind",
				Pos:     posFromSource(astutil.SourceLoc(src)),
				EndPos:  endPosFromNode(src),
				Notes:   []string{name + " can only be called from within a handler-bind handler"},
			})
		})
		return nil
	},
}

// walkRethrowContext expands each top-level form (astutil.ExpandAll) and
// asks astutil.FindCalls for every (rethrow) and (error-stack) call with the
// handler-bind forms and function bodies around it.  For a call outside
// every handler-bind, it calls report.
//
// The code walker knows each special form's shape, so quoted data is not
// searched, and a local function or variable named rethrow is not the
// builtin.  When semantic analysis ran with a macro expander, the whole
// form is expanded first, including macros nested in the arguments of other
// calls, so a user macro that expands to handler-bind is a handler-bind.
//
// A call a macro synthesizes has no location in this file, or one inside
// the macro's template, and is not reported against the call site.
// Instead, the quoted and quasiquoted templates inside a defmacro body are
// searched syntactically, as templates are code once expanded, so a macro
// that emits a bare (rethrow) is reported at its template.
//
// When FindCallSites runs out of budget for a form, the form itself is
// reported: a dropped call may be outside every handler-bind.
func walkRethrowContext(pass *Pass, report func(form *lisp.LVal, incomplete bool)) {
	hasExpander := pass.Semantics != nil && pass.Semantics.MacroExpander != nil
	if hasExpander && !mentionsRethrowContext(pass.Exprs) {
		return
	}
	passFile := analysis.NormalizePath(pass.Filename)
	reported := make(map[int]bool)
	reportOnce := func(form *lisp.LVal, incomplete bool) {
		src, ok := form.Source()
		if !ok || analysis.NormalizePath(src.File) != passFile {
			return
		}
		if src.Pos >= 0 {
			if reported[src.Pos] {
				return
			}
			reported[src.Pos] = true
		}
		report(form, incomplete)
	}
	macroScanner := lisp.CodeWalker{KeepGoing: true, Visit: func(n *lisp.WalkNode) bool {
		if n.Op == "defmacro" {
			scanMacroTemplates(n.Node, func(f *lisp.LVal) { reportOnce(f, false) })
			return false
		}
		return true
	}}
	check := func(code *lisp.LVal) {
		if !mentionsRethrowContext([]*lisp.LVal{code}) {
			return
		}
		sites, complete := astutil.FindCallSites(code, "rethrow", "error-stack", "error-message")
		if !complete {
			// Sites past the budget were dropped; one may be a violation.
			reportOnce(code, true)
		}
		for _, site := range sites {
			name := strings.TrimPrefix(site.Name, lisp.DefaultLangPackage+":")
			inHandler, inFunction := false, false
			for _, e := range site.Enclosing {
				switch {
				case e.Function:
					inFunction = true
				case e.Op == "handler-bind":
					inHandler = true
				}
			}
			if inHandler || (name != "rethrow" && inFunction) {
				continue
			}
			reportOnce(site.Form, false)
		}
		codewalk.Forms(&macroScanner, code)
	}
	if !hasExpander {
		// Unexpanded input needs no whole-file expansion cache or package
		// bookkeeping. Only selected forms are scanned for calls/templates.
		for _, code := range pass.Exprs {
			check(code)
		}
		return
	}
	for _, ef := range pass.expandedExprs() {
		check(ef.code)
	}
}

// scanMacroTemplates walks a defmacro form as code and searches each
// quoted datum and quasiquote template in it as code, since a template is
// code once the macro expands.  A template inside a handler-bind in the
// macro body is left alone, as are binding lists, which read as quoted
// lists but are structure.
func scanMacroTemplates(macro *lisp.LVal, report func(*lisp.LVal)) {
	astutil.ExpandAll(macro, nil, "", func(n *lisp.WalkNode) bool {
		switch {
		case n.Event == lisp.WalkForm && n.Op == "handler-bind":
			return false // templates inside a handler are fine
		case n.Event == lisp.WalkData:
			walkRethrowTemplate(n.Node, 0, true, report)
		case n.Event == lisp.WalkForm && n.Op == "quasiquote":
			for _, c := range n.Node.Cells[1:] {
				walkRethrowTemplate(c, 0, true, report)
			}
		}
		return true
	})
}

// mentionsRethrowContext reports whether any symbol in exprs is spelled
// rethrow, error-stack or error-message.  A file that never names one cannot contain a
// call written in it, so the check skips expanding it.
func mentionsRethrowContext(exprs []*lisp.LVal) bool {
	for _, e := range exprs {
		if nodeMentionsRethrowContext(e) {
			return true
		}
	}
	return false
}

func nodeMentionsRethrowContext(v *lisp.LVal) bool {
	if v == nil {
		return false
	}
	if v.Type == lisp.LSymbol {
		switch strings.TrimPrefix(v.Str, lisp.DefaultLangPackage+":") {
		case "rethrow", "error-stack", "error-message":
			return true
		}
		return false
	}
	for _, c := range v.Cells {
		if nodeMentionsRethrowContext(c) {
			return true
		}
	}
	return false
}

// walkRethrowTemplate searches a macro template syntactically, the way the
// check searched all code before it used the code walker: a template is
// code once the macro expands.  handlerDepth counts the handler-bind forms
// inside the template around node.
func walkRethrowTemplate(node *lisp.LVal, handlerDepth int, inFunction bool, report func(*lisp.LVal)) {
	if node == nil {
		return
	}
	if (node.Type != lisp.LSExpr && node.Type != lisp.LQuote) || len(node.Cells) == 0 {
		return
	}
	head := strings.TrimPrefix(HeadSymbol(node), lisp.DefaultLangPackage+":")
	if node.Type == lisp.LSExpr && !node.IsQuoted() {
		if handlerDepth == 0 && (head == "rethrow" || ((head == "error-stack" || head == "error-message") && !inFunction)) {
			report(node)
			return
		}
		if head == "handler-bind" {
			handlerDepth++
		}
		inFunction = inFunction || rethrowFunctionForms[head]
	}
	for _, child := range node.Cells {
		walkRethrowTemplate(child, handlerDepth, inFunction, report)
	}
}

// rethrowFunctionForms are the forms whose body may run later, from inside a
// handler that calls the function.  error-stack in such a body is not
// reported: a logging helper a handler calls is the common way to use it,
// and whether it runs under a handler is only known at run time.
var rethrowFunctionForms = map[string]bool{
	"defun": true, "lambda": true, "defmacro": true, "flet": true, "labels": true,
}

// implicitPrognForms lists forms whose body already supports multiple
// expressions, making a wrapping progn redundant. The int value is the
// index of the first body argument (0-based from the s-expression head).
// For example, defun has name + formals before the body, so bodyStart = 3.
var implicitPrognForms = map[string]int{
	"lambda":        2, // (lambda (formals) body...)
	"defun":         3, // (defun name (formals) body...)
	"defmacro":      3, // (defmacro name (formals) body...)
	"let":           2, // (let (bindings) body...)
	"let*":          2, // (let* (bindings) body...)
	"flet":          2, // (flet (bindings) body...)
	"labels":        2, // (labels (bindings) body...)
	"macrolet":      2, // (macrolet (bindings) body...)
	"handler-bind":  2, // (handler-bind (bindings) body...)
	"ignore-errors": 1, // (ignore-errors body...)
	"with-cleanup":  2, // (with-cleanup (cleanup...) body...)
	"dotimes":       2, // (dotimes (var n) body...)
	"progn":         1, // (progn body...) — nested progn
	"when":          2, // (when test body...)
	"unless":        2, // (unless test body...)
	"while":         2, // (while test body...)
}

// AnalyzerWithCleanupForms warns about two degenerate spellings of the
// with-cleanup spec list, both of which run without complaint.
//
// An EMPTY list makes the form a no-op wrapper around its body: it still
// runs and still returns the same value, so nothing at runtime
// distinguishes it from the body alone.
//
// A BARE SYMBOL in the list is the missing-paren mistake that let-bindings
// catches for let, and it is the more dangerous of the two:
//
//	(with-cleanup (release h) (work))
//
// parses as a spec list of two forms -- the symbol `release` and the symbol
// `h` -- neither of which does anything.  The release never happens, and
// the program behaves exactly as if the cleanup had been written correctly
// right up until the body signals.  A real cleanup form is a call; a bare
// symbol as one is always either this mistake or dead code.
var AnalyzerWithCleanupForms = &Analyzer{
	Name:     "with-cleanup-forms",
	Severity: SeverityWarning,
	Doc:      "Warn about a with-cleanup spec list that is empty or holds a bare symbol.\n\nAn empty list guarantees nothing, so the form is indistinguishable from its body alone. A bare symbol is the missing-paren mistake -- `(with-cleanup (release h) ...)` runs neither `release` nor `h`, so the cleanup silently never happens.",
	Run: func(pass *Pass) error {
		WalkSExprs(pass.Exprs, func(sexpr *lisp.LVal, depth int) {
			if HeadSymbol(sexpr) != "with-cleanup" {
				return
			}
			// Zero arguments is an arity error that builtin-arity already
			// reports, so leave it alone rather than double-reporting.
			if ArgCount(sexpr) < 1 {
				return
			}
			spec := sexpr.Cells[1]
			if spec.Type != lisp.LSExpr {
				// A non-list spec is the operator's own runtime error.
				return
			}
			if len(spec.Cells) == 0 {
				src := SourceOf(sexpr)
				pass.Report(Diagnostic{
					Message: "with-cleanup has no cleanup forms, so it guarantees nothing",
					Pos:     posFromSource(astutil.SourceLoc(src)),
					EndPos:  endPosFromNode(src),
					Notes: []string{
						"cleanup forms go in the first argument: (with-cleanup ((release h)) body...)",
					},
				})
				return
			}
			for _, form := range spec.Cells {
				if form.Type != lisp.LSymbol {
					continue
				}
				src := SourceOf(form)
				pass.Report(Diagnostic{
					Message: fmt.Sprintf("cleanup form %q is a bare symbol and does nothing"+
						" (missing parentheses?)", form.Str),
					Pos:    posFromSource(astutil.SourceLoc(src)),
					EndPos: endPosFromNode(src),
					Notes: []string{
						"the spec is a LIST of forms: (with-cleanup ((release h)) body...)",
						"written as (with-cleanup (release h) ...) the cleanup never runs",
					},
				})
			}
		})
		return nil
	},
}

// AnalyzerUnnecessaryProgn warns when progn is used as the sole body
// expression in a form that already supports multiple body expressions.
var AnalyzerUnnecessaryProgn = &Analyzer{
	Name:     "unnecessary-progn",
	Severity: SeverityInfo,
	Doc:      "Warn when `progn` wraps the body of a form that already supports multiple expressions.\n\nForms like `defun`, `defmacro`, `lambda`, `let`, and others evaluate their body as an implicit progn. Wrapping the body in an explicit `(progn ...)` is redundant. This does not flag `progn` inside `if` branches, where it is needed.",
	Run: func(pass *Pass) error {
		WalkSExprs(pass.Exprs, func(sexpr *lisp.LVal, depth int) {
			head := HeadSymbol(sexpr)
			bodyStart, ok := implicitPrognForms[head]
			if !ok {
				return
			}
			// Check if there is exactly one body expression and it's a progn
			bodyExprs := len(sexpr.Cells) - bodyStart
			if bodyExprs != 1 {
				return
			}
			body := sexpr.Cells[bodyStart]
			if HeadSymbol(body) != "progn" {
				return
			}
			src := SourceOf(body)
			var msg string
			if head == "progn" {
				msg = "nested progn is redundant"
			} else {
				msg = fmt.Sprintf("progn is unnecessary in %s body (it supports multiple expressions)", head)
			}
			pass.Report(Diagnostic{
				Message: msg,
				Pos:     posFromSource(astutil.SourceLoc(src)),
				EndPos:  endPosFromNode(src),
				Notes:   []string{fmt.Sprintf("remove the progn and move its contents directly into the %s body", head)},
			})
		})
		// Also check cond clause bodies
		WalkSExprs(pass.Exprs, func(sexpr *lisp.LVal, depth int) {
			if HeadSymbol(sexpr) != "cond" {
				return
			}
			for i := 1; i < len(sexpr.Cells); i++ {
				clause := sexpr.Cells[i]
				if clause.Type != lisp.LSExpr || len(clause.Cells) < 2 {
					continue
				}
				// Clause body starts at index 1 (after the test)
				if len(clause.Cells) == 2 && HeadSymbol(clause.Cells[1]) == "progn" {
					src := SourceOf(clause.Cells[1])
					pass.Report(Diagnostic{
						Message: "progn is unnecessary in cond clause body (it supports multiple expressions)",
						Pos:     posFromSource(astutil.SourceLoc(src)),
						EndPos:  endPosFromNode(src),
						Notes:   []string{"remove the progn and move its contents directly into the cond clause"},
					})
				}
			}
		})
		return nil
	},
}

// AnalyzerUnusedVariable warns about variables and parameters that are defined
// but never referenced. Requires semantic analysis (pass.Semantics != nil).
var AnalyzerUnusedVariable = &Analyzer{
	Name:     "unused-variable",
	Severity: SeverityWarning,
	Semantic: true,
	Doc:      "Warn about variables and parameters that are defined but never referenced.\n\nRequires semantic analysis (--workspace flag). Skips variables with underscore prefix (conventional \"ignored\" marker) and top-level (global scope) variables.",
	Run: func(pass *Pass) error {
		if pass.Semantics == nil {
			return nil
		}
		for _, sym := range pass.Semantics.Symbols {
			if sym.References > 0 {
				continue
			}
			if sym.Kind != analysis.SymVariable && sym.Kind != analysis.SymParameter {
				continue
			}
			// Skip global scope variables (top-level set bindings)
			if sym.Scope == pass.Semantics.RootScope {
				continue
			}
			// Skip _ prefixed names (conventional "unused" marker)
			if len(sym.Name) > 0 && sym.Name[0] == '_' {
				continue
			}
			pass.Report(Diagnostic{
				Message:     fmt.Sprintf("unused %s: %s", sym.Kind, sym.Name),
				Pos:         posFromSource(sym.Source),
				EndPos:      endPosFromNode(sym.Node),
				Notes:       []string{fmt.Sprintf("if '%s' is intentionally unused, prefix it with '_'", sym.Name)},
				Unnecessary: true,
			})
		}
		return nil
	},
}

// AnalyzerUnusedFunction warns about functions and macros that are defined at
// the top level but never referenced. Requires semantic analysis.
var AnalyzerUnusedFunction = &Analyzer{
	Name:     "unused-function",
	Severity: SeverityWarning,
	Semantic: true,
	Doc:      "Warn about top-level functions and macros that are defined but never referenced.\n\nRequires semantic analysis (--workspace flag). Exported symbols and functions with underscore prefix are excluded.",
	Run: func(pass *Pass) error {
		if pass.Semantics == nil {
			return nil
		}
		for _, sym := range pass.Semantics.Symbols {
			if sym.References > 0 {
				continue
			}
			if sym.Kind != analysis.SymFunction && sym.Kind != analysis.SymMacro {
				continue
			}
			// Only check top-level definitions
			if sym.Scope != pass.Semantics.RootScope {
				continue
			}
			// Skip exported symbols
			if sym.Exported {
				continue
			}
			// Skip _ prefixed names
			if len(sym.Name) > 0 && sym.Name[0] == '_' {
				continue
			}
			// Check cross-file references from workspace scanning.
			// Per-file analysis can't see callers in other files.
			if pass.Semantics.WorkspaceRefs != nil {
				key := analysis.SymbolToKey(sym).String()
				if refs, ok := pass.Semantics.WorkspaceRefs[key]; ok {
					hasExternal := false
					for _, ref := range refs {
						// The name in an export form is in the index for
						// rename, and is not a use. A function that
						// another file only exports has no caller.
						if ref.Export {
							continue
						}
						if ref.File != pass.Filename {
							hasExternal = true
							break
						}
					}
					if hasExternal {
						continue
					}
				}
			}
			pass.Report(Diagnostic{
				Message:     fmt.Sprintf("unused %s: %s", sym.Kind, sym.Name),
				Pos:         posFromSource(sym.Source),
				EndPos:      endPosFromNode(sym.Node),
				Notes:       []string{"if this is a public API, add it to an (export ...) form"},
				Unnecessary: true,
			})
		}
		return nil
	},
}

// AnalyzerShadowing reports when a local binding shadows a name from an
// enclosing scope. This is informational — shadowing is valid but can cause
// confusion. Requires semantic analysis (pass.Semantics != nil).
var AnalyzerShadowing = &Analyzer{
	Name:     "shadowing",
	Severity: SeverityInfo,
	Semantic: true,
	Doc: "Report when a local binding shadows a name from an enclosing scope.\n\n" +
		"Requires semantic analysis (--workspace flag). Severity follows what is being " +
		"hidden: shadowing a builtin, special operator or macro is a WARNING, because a " +
		"later call to that name silently means something else; shadowing another local " +
		"is INFO.\n\n" +
		"A binding whose initialiser references the name it shadows is NOT reported \u2014 " +
		"(let* ([ctx (default ctx (sorted-map))]) refines one value rather than " +
		"introducing a second meaning, and ELPS offers no other way to default an " +
		"&optional argument (elps#559).",
	Run: func(pass *Pass) error {
		if pass.Semantics == nil {
			return nil
		}
		for _, sym := range pass.Semantics.Symbols {
			if sym.Scope == nil || sym.Scope == pass.Semantics.RootScope {
				continue // top-level definitions can't shadow
			}
			if sym.Scope.Parent == nil {
				continue
			}
			outer := sym.Scope.Parent.Lookup(sym.Name)
			if outer == nil {
				continue
			}
			// Don't report shadowing of external (workspace/package-imported)
			// symbols — these are injected globally and would produce noise
			// for common parameter names like x, y, v, etc.
			if outer.External {
				continue
			}
			// Don't report when a parameter shadows a builtin or special-op.
			// Names like expr, car, map are pervasive in formals and shadowing
			// them is idiomatic — the builtins themselves use these names.
			if sym.Kind == analysis.SymParameter &&
				(outer.Kind == analysis.SymSpecialOp || outer.Kind == analysis.SymBuiltin) {
				continue
			}
			// Don't report a binding that REFINES the thing it shadows.
			// (let* ([ctx (default ctx (sorted-map))]) narrows one value; it
			// does not give the name a second meaning, and it is the only way
			// to default an &optional argument. See elps#559.
			//
			// This does NOT apply when the shadowed name is callable. There,
			// (let ([car (car xs)]) (car xs)) narrows nothing -- the body's
			// (car xs) applies an element as a function and fails at runtime.
			// Refinement is only coherent for a value; silencing it here would
			// suppress exactly the hazard hidesCallable exists to promote.
			if !hidesCallable(outer.Kind) && refinesShadowed(sym) {
				continue
			}
			// Hiding a builtin, special-op or macro is a different category of
			// problem from shadowing a local: a later (min a b) in that scope
			// silently denotes the local instead of the builtin.
			severity := SeverityInfo
			note := fmt.Sprintf("rename '%s' to avoid confusion with the outer %s", sym.Name, outer.Kind)
			if hidesCallable(outer.Kind) {
				severity = SeverityWarning
				note = fmt.Sprintf("rename '%s': while this binding is in scope, a call to %s "+
					"resolves to it rather than to the %s", sym.Name, sym.Name, outer.Kind)
			}
			pass.Report(Diagnostic{
				Message:  fmt.Sprintf("%s '%s' shadows %s from enclosing scope", sym.Kind, sym.Name, outer.Kind),
				Severity: severity,
				Pos:      posFromSource(sym.Source),
				EndPos:   endPosFromNode(sym.Node),
				Notes:    []string{note},
			})
		}
		return nil
	},
}

// hidesCallable reports whether shadowing a symbol of this kind changes what a
// CALL means. While the binding is in scope, (min a b) silently denotes the
// local instead of the builtin, so these are reported at warning severity
// rather than info (elps#559).
//
// SymFunction counts for the same reason a builtin does, and leaving it out was
// a real gap: after (defun helper (x) x), a (let ([helper 2])) makes the body's
// (helper 1) apply the integer 2. Nothing about that is milder because the
// callee happened to be user-defined.
func hidesCallable(k analysis.SymbolKind) bool {
	switch k {
	case analysis.SymBuiltin, analysis.SymSpecialOp, analysis.SymMacro, analysis.SymFunction:
		return true
	case analysis.SymVariable, analysis.SymParameter, analysis.SymType:
		return false
	default:
		return false
	}
}

// refinesShadowed reports whether a binding's initialiser references the very
// name the binding shadows — (let* ([ctx (default ctx (sorted-map))]).
//
// That shape narrows a single value rather than introducing a second meaning
// for the name, and ELPS gives authors no other way to default an &optional
// argument, so reporting it is noise that buries the shadows that matter
// (elps#559). Only let/let* bindings carry an Init, so every other symbol kind
// falls through to being reported exactly as before.
func refinesShadowed(sym *analysis.Symbol) bool {
	if sym == nil || sym.Init == nil {
		return false
	}
	return mentionsUnquoted(sym.Init, sym.Name)
}

// mentionsUnquoted reports whether name occurs in node as live code, refusing
// to descend into quoted subtrees.
//
// A quoted occurrence is data, not a use: (let ([keys 'keys]) ...) rebinds keys
// to the SYMBOL keys, which narrows nothing. Skipping the whole quoted subtree
// rather than only a quoted leaf also covers '(keys foo), whose elements do not
// individually carry the flag.
//
// Known limitation: an occurrence that a nested binding form inside the
// initialiser rebinds -- (let ([v (lambda (v) ...)]) ...) -- still counts,
// because this is a syntactic walk with no scope of its own. That can only
// under-report an info-level shadow of a local; hidesCallable kinds never reach
// here.
func mentionsUnquoted(node *lisp.LVal, name string) bool {
	if node == nil || node.IsQuoted() {
		return false
	}
	if node.Type == lisp.LSymbol {
		return node.Str == name
	}
	for _, c := range node.Cells {
		if mentionsUnquoted(c, name) {
			return true
		}
	}
	return false
}

// AnalyzerUserArity checks argument counts for calls to user-defined functions
// and macros whose signatures are known from the same file. Requires semantic
// analysis (pass.Semantics != nil).
var AnalyzerUserArity = &Analyzer{
	Name:     "user-arity",
	Severity: SeverityError,
	Semantic: true,
	Doc:      "Check argument counts for calls to user-defined functions and macros.\n\nRequires semantic analysis (--workspace flag). Only checks calls to functions with known signatures (Source != nil). Complements builtin-arity which covers builtins.",
	Run: func(pass *Pass) error {
		if pass.Semantics == nil {
			return nil
		}
		// Reuse aritySkipNodes to exclude formals lists and threading macro children.
		skipNodes := aritySkipNodes(pass.Exprs)

		root := pass.Semantics.RootScope
		isLocalCallable := func(sym *analysis.Symbol) bool {
			return sym != nil && sym.Scope == root && !sym.External &&
				sym.Signature != nil && sym.Source != nil &&
				(sym.Kind == analysis.SymFunction || sym.Kind == analysis.SymMacro)
		}

		// Analysis does not resolve every call to the local definition: a
		// call through use-package can stay unresolved or resolve to the
		// imported External copy. For those the check falls back to the
		// name, but only when the file defines that name once and the
		// call's package can see it (visibleIn), so it never applies one
		// package's signature to another package's function.
		// One definition per name is all the fallback can use, so the map
		// keeps that definition, or ambiguousDef once a second one shows
		// up, rather than a slice per name.
		defsByName := make(map[string]*analysis.Symbol)
		// Names also bound locally (let, lambda params, ...) are skipped by
		// the fallback: an unresolved call may mean the local binding.
		locallyShadowed := make(map[string]bool)
		for _, sym := range pass.Semantics.Symbols {
			if sym == nil {
				continue
			}
			if isLocalCallable(sym) {
				if defsByName[sym.Name] == nil {
					defsByName[sym.Name] = sym
				} else {
					defsByName[sym.Name] = ambiguousDef
				}
			}
		}
		for _, sym := range pass.Semantics.Symbols {
			if sym != nil && sym.Scope != nil && sym.Scope != root && defsByName[sym.Name] != nil {
				locallyShadowed[sym.Name] = true
			}
		}

		// Prefer the definition each call resolves to: two packages in one
		// file can define the same name with different signatures, and a
		// bare-name lookup checked a call against whichever came last. The
		// linter reparses the file, so references are matched by byte
		// offset, and file names are compared normalized because the host
		// may have analyzed the file under another spelling of its path.
		// NormalizePath stats the file system and the LSP runs this on
		// each keystroke, so normalize each distinct name once, and the
		// pass's own name only when a reference names another spelling:
		// usually every reference carries pass.Filename itself, and the
		// stats for a deep path were most of this analyzer's allocations.
		passFile := ""
		sameFile := map[string]bool{pass.Filename: true}
		isSameFile := func(file string) bool {
			same, seen := sameFile[file]
			if seen {
				return same
			}
			if passFile == "" {
				passFile = analysis.NormalizePath(pass.Filename)
				sameFile[passFile] = true
				if same, seen = sameFile[file]; seen {
					return same
				}
			}
			same = analysis.NormalizePath(file) == passFile
			sameFile[file] = same
			return same
		}
		// Only a call whose name the file defines as a function or macro
		// can be checked, and a reference to a name's one definition is
		// the common case, implied below by "neither here nor
		// unresolved". So a lookup only needs the other references.
		useful := func(ref *analysis.Reference) bool {
			if ref == nil || ref.Source == nil || ref.Symbol == nil {
				return false
			}
			d := defsByName[ref.Symbol.Name]
			return d != nil && ref.Symbol != d && isSameFile(ref.Source.File)
		}
		// Analysis records references as it walks, so they normally come
		// sorted by offset already and are searched in place. Copying them
		// into an index, as a map and then a slice, was most of this
		// analyzer's time and memory. Only an unsorted list is copied.
		refs := pass.Semantics.References
		var refAt []posSymbol
		inOrder := referencesInOrder(refs)
		if !inOrder {
			for _, ref := range refs {
				if useful(ref) {
					refAt = append(refAt, posSymbol{ref.Source.Pos, ref.Symbol})
				}
			}
			slices.SortStableFunc(refAt, func(a, b posSymbol) int { return cmp.Compare(a.pos, b.pos) })
		}
		// referenceAt returns the symbol of the last useful reference at
		// pos, or nil.
		// The walk below meets calls in source order, so a cursor that
		// only moves forward finds each one in constant time; a binary
		// search is the fallback when an offset goes backwards.
		next := 0 // the first reference past the last offset looked up
		referenceAt := func(pos int) *analysis.Symbol {
			if !inOrder {
				return symbolAt(refAt, pos)
			}
			if next > 0 && refs[next-1].Source.Pos > pos {
				next, _ = slices.BinarySearchFunc(refs, pos+1, func(r *analysis.Reference, p int) int { return cmp.Compare(r.Source.Pos, p) })
			}
			for next < len(refs) && refs[next].Source.Pos <= pos {
				next++
			}
			for i := next; i > 0 && refs[i-1].Source.Pos == pos; i-- {
				if useful(refs[i-1]) {
					return refs[i-1].Symbol
				}
			}
			return nil
		}
		// The offsets of unresolved calls to names the file defines. Only
		// a call with no useful reference to a name defined once asks, so
		// the list is built on the first such call.
		var unresolvedAt []int
		unresolvedBuilt := false
		isUnresolved := func(pos int) bool {
			if !unresolvedBuilt {
				unresolvedBuilt = true
				for _, u := range pass.Semantics.Unresolved {
					if u != nil && u.Source != nil && defsByName[unqualifiedName(u.Name)] != nil &&
						isSameFile(u.Source.File) {
						unresolvedAt = append(unresolvedAt, u.Source.Pos)
					}
				}
				slices.Sort(unresolvedAt)
			}
			_, found := slices.BinarySearch(unresolvedAt, pos)
			return found
		}

		// A quoted list, and every list inside it, is data, never a call.
		// Analysis records no reference there, so without this the name
		// fallback would check '((put 1 2 3)) against put's signature.
		// Only a call with the wrong arity needs the answer, and those are
		// rare, so the set is built the first time one is found: marking
		// every quoted list up front cost about a sixth of this analyzer.
		var quoted map[*lisp.LVal]bool
		isQuoted := func(sexpr *lisp.LVal) bool {
			if quoted == nil {
				quoted = make(map[*lisp.LVal]bool)
				for _, e := range pass.Exprs {
					markQuotedLists(e, false, defsByName, quoted)
				}
			}
			return quoted[sexpr]
		}

		// The package each top-level form runs in, and the packages each
		// package uses, so the name fallback only reaches a definition
		// the call can actually see.
		// A file with no in-package runs in the workspace's default
		// package, as analysis and Pass.expandedExprs assume.
		pkg := "user"
		if pass.Semantics.DefaultPackage != "" {
			pkg = pass.Semantics.DefaultPackage
		}
		uses := make(map[string]map[string]bool)
		check := func(sexpr *lisp.LVal, depth int) {
			head := HeadSymbol(sexpr)
			if head == "" {
				return
			}
			// A qualified head (a:scale) names the same definition as its
			// bare name; the message keeps the spelling the user wrote.
			name, qualifier := head, ""
			if i := strings.LastIndexByte(head, ':'); i > 0 && i < len(head)-1 {
				name, qualifier = head[i+1:], head[:i]
			}
			if defsByName[name] == nil {
				return // the file defines no function or macro by this name
			}
			// skipNodes is keyed by pointer and holds most of the file's
			// lists, so it is the slowest test here; the name test above
			// turns most lists away before it.
			if skipNodes[sexpr] {
				return
			}
			loc, ok := sexpr.Cells[0].Source()
			if !ok {
				return
			}
			var sym *analysis.Symbol
			target := referenceAt(loc.Pos)
			if d := defsByName[name]; target == nil && qualifier == "" && d != ambiguousDef {
				if !isUnresolved(loc.Pos) {
					target = d // resolved to the name's one definition
				}
			}
			switch {
			case target != nil && target.Name != name:
				return // the offset matched some other symbol; do not guess
			case isLocalCallable(target):
				sym = target
			case target != nil && !target.External:
				return // a local binding, a builtin, or a non-callable
			default:
				// Unresolved, or resolved to an imported External copy.
				// An External target must be the import of that very
				// definition, not a same-named one from another file.
				// A qualified head names its package outright: use the
				// file's definition only if it is in that package (a host
				// package such as statedb may define the same name), and
				// no local binding can shadow pkg:name.
				def := defsByName[name]
				if def == ambiguousDef || (target != nil && target.Package != def.Package) {
					break
				}
				if target != nil && (target.Source == nil || !isSameFile(target.Source.File)) {
					break // imported from another file, whose signature may differ
				}
				if qualifier != "" && qualifier == def.Package ||
					qualifier == "" && !locallyShadowed[name] && visibleIn(pkg, def.Package, uses) {
					sym = def
				}
			}
			if sym == nil {
				return
			}
			argc := ArgCount(sexpr)
			minArity := sym.Signature.MinArity()
			maxArity := sym.Signature.MaxArity()
			if argc >= minArity && (maxArity < 0 || argc <= maxArity) || isQuoted(sexpr) {
				return
			}
			if argc < minArity {
				src := SourceOf(sexpr)
				pass.Report(Diagnostic{
					Message: fmt.Sprintf("%s requires at least %d argument(s), got %d", head, minArity, argc),
					Pos:     posFromSource(astutil.SourceLoc(src)),
					EndPos:  endPosFromNode(src),
					Notes:   []string{"defined at " + sourceString(sym.Source)},
					Related: relatedFromSource(sym.Source, "defined here"),
				})
			}
			if maxArity >= 0 && argc > maxArity {
				src := SourceOf(sexpr)
				pass.Report(Diagnostic{
					Message: fmt.Sprintf("%s accepts at most %d argument(s), got %d", head, maxArity, argc),
					Pos:     posFromSource(astutil.SourceLoc(src)),
					EndPos:  endPosFromNode(src),
					Notes:   []string{"defined at " + sourceString(sym.Source)},
					Related: relatedFromSource(sym.Source, "defined here"),
				})
			}
		}
		for _, e := range pass.Exprs {
			if e != nil && e.Type == lisp.LSExpr && !e.IsQuoted() && len(e.Cells) == 2 {
				name := packageNameArg(e.Cells[1])
				switch unqualifiedLispName(HeadSymbol(e)) {
				case "in-package":
					pkg = name // "" when the switch is dynamic: package unknown
				case "use-package":
					if uses[pkg] == nil {
						uses[pkg] = make(map[string]bool)
					}
					uses[pkg][name] = true
				}
			}
			WalkSExprs([]*lisp.LVal{e}, check)
		}
		return nil
	},
}

// visibleIn reports whether an unqualified call in package pkg reaches the
// definition in package def: pkg is def, or pkg uses def and no other
// package (besides lisp and user) that could supply the same name.
func visibleIn(pkg, def string, uses map[string]map[string]bool) bool {
	if pkg == "" {
		return false
	}
	if pkg == def {
		return true
	}
	if !uses[pkg][def] {
		return false
	}
	for other := range uses[pkg] {
		if other != def && other != "lisp" && other != "user" {
			return false
		}
	}
	return true
}

// markQuotedLists marks every list that is quoted or sits inside a quoted
// form, so user-arity never reads data as a call. A quote may be the
// reader's flag on an LSExpr, an LQuote node (a quote of a quote), or a
// (quote ...) form, so the walk descends through all three.
//
// Only lists headed by a name in defs are recorded, since user-arity looks at
// no other list; recording every quoted list cost more than the check.
func markQuotedLists(v *lisp.LVal, in bool, defs map[string]*analysis.Symbol, out map[*lisp.LVal]bool) {
	if v == nil {
		return
	}
	switch v.Type {
	case lisp.LSExpr:
		in = in || v.IsQuoted() ||
			(len(v.Cells) > 0 && (v.Cells[0].IsSymbol("quote") || v.Cells[0].IsSymbol("lisp:quote")))
		if in && len(v.Cells) > 0 && v.Cells[0].Type == lisp.LSymbol &&
			defs[unqualifiedName(v.Cells[0].Str)] != nil {
			out[v] = true
		}
		for _, c := range v.Cells {
			markQuotedLists(c, in, defs, out)
		}
	case lisp.LQuote:
		for _, c := range v.Cells {
			markQuotedLists(c, true, defs, out)
		}
	default:
		// Atoms and runtime-only values hold no source lists.
	}
}

// ambiguousDef stands in AnalyzerUserArity's defsByName for a name the file
// defines more than once, where the name alone cannot pick a signature. A
// sentinel rather than a count keeps the map's values one pointer wide: the
// map is this analyzer's main allocation beyond what the arity checks share.
//
//elpsvet:allow an empty Symbol compared by identity only; it holds no LVal and is never read or changed
var ambiguousDef = &analysis.Symbol{}

// posSymbol is a reference's byte offset and the symbol it resolved to.
type posSymbol struct {
	pos int
	sym *analysis.Symbol
}

// referencesInOrder reports whether every reference has a source and they are
// sorted by byte offset, so they can be binary searched without a copy.
func referencesInOrder(refs []*analysis.Reference) bool {
	prev := -1
	for _, r := range refs {
		if r == nil || r.Source == nil || r.Source.Pos < prev {
			return false
		}
		prev = r.Source.Pos
	}
	return true
}

// symbolAt returns the symbol of the last reference at pos in refs, which is
// sorted by offset, or nil.
func symbolAt(refs []posSymbol, pos int) *analysis.Symbol {
	i, found := slices.BinarySearchFunc(refs, pos+1, func(r posSymbol, p int) int { return cmp.Compare(r.pos, p) })
	_ = found
	if i == 0 || refs[i-1].pos != pos {
		return nil
	}
	return refs[i-1].sym
}

// unqualifiedName drops a package qualifier: a:scale gives scale.
func unqualifiedName(sym string) string {
	if i := strings.LastIndexByte(sym, ':'); i > 0 && i < len(sym)-1 {
		return sym[i+1:]
	}
	return sym
}

// sourceString formats a token.Location for use in diagnostic notes.
func sourceString(loc *token.Location) string {
	if loc == nil {
		return "<unknown>"
	}
	if loc.Col > 0 {
		return fmt.Sprintf("%s:%d:%d", loc.File, loc.Line, loc.Col)
	}
	return fmt.Sprintf("%s:%d", loc.File, loc.Line)
}

func relatedFromSource(loc *token.Location, message string) []RelatedInformation {
	if loc == nil {
		return nil
	}
	return []RelatedInformation{{
		Location: posFromSource(loc),
		Message:  message,
	}}
}

// UndefinedSymbolMessage returns the message AnalyzerUndefinedSymbol reports
// for name.  A tool that knows the names it is looking for compares a
// diagnostic with it, so the wording lives here only.  The name is not a
// field of Diagnostic because that makes every finding of every check
// larger.
func UndefinedSymbolMessage(name string) string {
	return "undefined symbol: " + name
}

// AnalyzerUndefinedSymbol reports symbols that could not be resolved in any
// enclosing scope. Requires semantic analysis (pass.Semantics != nil).
var AnalyzerUndefinedSymbol = &Analyzer{
	Name:     "undefined-symbol",
	Severity: SeverityError,
	Semantic: true,
	Doc:      "Report symbols that cannot be resolved in any enclosing scope.\n\nRequires semantic analysis (--workspace flag). Keywords and qualified symbols are excluded. Builtins, special operators, and macros are pre-populated.",
	Run: func(pass *Pass) error {
		if pass.Semantics == nil {
			return nil
		}
		// The set! targets come from a second walk of the file, so build
		// them only when an unresolved _ needs them.  Doing it up front
		// made this analyzer more than twice as slow on every file,
		// though almost no file has an unresolved _.
		var blankSets map[[2]int]bool
		blankSetsDone := false
		for _, u := range pass.Semantics.Unresolved {
			if u.Name == lambdalist.Blank && u.Source != nil && !blankSetsDone {
				blankSets = blankSetTargets(pass.Exprs)
				blankSetsDone = true
			}
			if u.Name == lambdalist.Blank && u.Source != nil && blankSets[[2]int{u.Source.Line, u.Source.Col}] {
				// (set! _ v) is legal: it discards v, and _ needs no
				// binding.  A read of _ stays an error here.
				continue
			}
			sev := SeverityError
			notes := []string{fmt.Sprintf("'%s' is not defined in any enclosing scope; did you mean a different name?", u.Name)}
			if u.InsideMacroCall {
				sev = SeverityWarning
				notes = append(notes, "inside a macro call — the macro may introduce this binding at expansion time")
			}
			pass.Report(Diagnostic{
				Severity: sev,
				Message:  UndefinedSymbolMessage(u.Name),
				Pos:      posFromSource(u.Source),
				EndPos:   endPosFromNode(u.Node),
				Notes:    notes,
			})
		}
		return nil
	},
}

// blankSetTargets returns the source positions of the _ that set! forms in
// exprs assign.  Semantic analysis records such a target as an unresolved
// reference, and it parses the file itself, so undefined-symbol matches the
// two by position.
func blankSetTargets(exprs []*lisp.LVal) map[[2]int]bool {
	var sets map[[2]int]bool
	w := codewalk.Walker{Visit: func(n *codewalk.Node) bool {
		if n.Event == lisp.WalkSet && n.Node.Str == lambdalist.Blank {
			if loc := astutil.SourceLoc(n.Node); loc != nil {
				if sets == nil {
					sets = make(map[[2]int]bool)
				}
				sets[[2]int{loc.Line, loc.Col}] = true
			}
		}
		return true
	}}
	for _, expr := range exprs {
		w.Walk(expr)
	}
	return sets
}

// AnalyzerDuplicateDefinition warns when the same symbol is defined more than
// once at the top level (e.g. two defun with the same name). Only flags
// defun/defmacro duplicates — repeated set is already covered by set-usage.
// Cross-file duplicates are detected when an External symbol matches a local
// definition. Requires semantic analysis.
var AnalyzerDuplicateDefinition = &Analyzer{
	Name:     "duplicate-definition",
	Severity: SeverityWarning,
	Semantic: true,
	Doc:      "Warn when a symbol is defined more than once at the top level.\n\nRequires semantic analysis (--workspace flag). Detects same-file duplicates (two defun with the same name) and cross-file duplicates (a local defun that shadows an imported definition). Only checks defun and defmacro — repeated set is handled by set-usage.",
	Run: func(pass *Pass) error {
		if pass.Semantics == nil {
			return nil
		}

		// definitionKinds are the symbol kinds we check for duplicates.
		isDefKind := func(k analysis.SymbolKind) bool {
			return k == analysis.SymFunction || k == analysis.SymMacro
		}

		// Collect local (non-external) root-scope definitions by (name, package).
		type defKey struct {
			name string
			pkg  string
		}
		groups := make(map[defKey][]*analysis.Symbol)

		for _, sym := range pass.Semantics.Symbols {
			if sym.Scope != pass.Semantics.RootScope {
				continue
			}
			if sym.External {
				continue
			}
			if !isDefKind(sym.Kind) {
				continue
			}
			if sym.Source == nil {
				continue // skip builtins
			}
			key := defKey{name: sym.Name, pkg: sym.Package}
			groups[key] = append(groups[key], sym)
		}

		// Build an index of ExtraGlobals for cross-file duplicate checking.
		// This avoids relying on scope lookups which may have been
		// overwritten by local definitions during prescan.
		type extKey struct {
			name string
			pkg  string
		}
		// The index holds only the keys this file defines. An index of
		// every global of the workspace, built for each file, made a
		// workspace lint grow with the square of the workspace
		// (luthersystems/elps#944).
		wanted := make(map[extKey]bool, len(groups))
		for key := range groups {
			pkg := key.pkg
			if pkg == "" {
				pkg = "user"
			}
			wanted[extKey{name: key.name, pkg: pkg}] = true
		}
		extIndex := make(map[extKey]*analysis.ExternalSymbol, len(wanted))
		consider := func(ext *analysis.ExternalSymbol) {
			if !isDefKind(ext.Kind) || ext.Source == nil {
				return
			}
			pkg := ext.Package
			if pkg == "" {
				pkg = "user"
			}
			// Keep only the first external occurrence per key.
			ek := extKey{name: ext.Name, pkg: pkg}
			if !wanted[ek] {
				return
			}
			if _, exists := extIndex[ek]; !exists {
				extIndex[ek] = ext
			}
		}
		if index := pass.Semantics.GlobalIndex; index != nil {
			// The globals of each wanted name, in the order of
			// ExtraGlobals, so the first per key is the one the scan
			// below finds.
			names := make(map[string]bool, len(wanted))
			for key := range wanted {
				if !names[key.name] {
					names[key.name] = true
					for ext := range index.Named(key.name) {
						consider(ext)
					}
				}
			}
		} else {
			for i := range pass.Semantics.ExtraGlobals {
				if len(extIndex) == len(wanted) {
					break
				}
				consider(&pass.Semantics.ExtraGlobals[i])
			}
		}

		// Normalize the current filename for reliable self-file comparison.
		// Paths from workspace scanning may be absolute while lint filenames
		// may be relative (or vice versa).
		cleanFilename := analysis.NormalizePath(pass.Filename)

		for key, syms := range groups {
			first := syms[0]

			// Same-file duplicates: report on 2nd+ definitions.
			for _, sym := range syms[1:] {
				pass.Report(Diagnostic{
					Message: fmt.Sprintf("duplicate definition: %s '%s' already defined", sym.Kind, sym.Name),
					Pos:     posFromSource(sym.Source),
					EndPos:  endPosFromNode(sym.Node),
					Notes:   []string{"first defined at " + sourceString(first.Source)},
					Related: relatedFromSource(first.Source, "first defined here"),
				})
			}

			// Cross-file: check if an external symbol with the same name
			// and package exists in ExtraGlobals. The extIndex maps each
			// (name, pkg) to at most one external, so this produces at
			// most one cross-file warning per local symbol.
			localPkg := key.pkg
			if localPkg == "" {
				localPkg = "user"
			}
			if ext, ok := extIndex[extKey{name: key.name, pkg: localPkg}]; ok {
				// Skip if the external definition is from the same file
				// (self-reference from workspace scanning).
				if cleanFilename != "" && analysis.NormalizePath(ext.Source.File) == cleanFilename {
					continue
				}
				pass.Report(Diagnostic{
					Message: fmt.Sprintf("duplicate definition: %s '%s' is also defined externally", first.Kind, first.Name),
					Pos:     posFromSource(first.Source),
					EndPos:  endPosFromNode(first.Node),
					Notes:   []string{"also defined at " + sourceString(ext.Source)},
					Related: relatedFromSource(ext.Source, "also defined here"),
				})
			}
		}
		return nil
	},
}

// AnalyzerDeprecated reports uses of symbols whose docstring marks them
// deprecated, following the convention Go doc comments use: a docstring
// paragraph beginning with "Deprecated:" (or "DEPRECATED:") deprecates the
// symbol and the rest of the paragraph says what to use instead.
// lisp.DeprecationNotice is the canonical detector.
//
// Every symbol kind semantic analysis records a docstring for is covered:
// same-file defun/defmacro, workspace-scanned definitions, the compiled-in
// builtins, special operators and macros, and the builtins an embedder
// registers through a lisp.PackageRegistry (LintConfig.Registry).
//
// Requires semantic analysis (pass.Semantics != nil).
var AnalyzerDeprecated = &Analyzer{
	Name:     "deprecated",
	Severity: SeverityWarning,
	Semantic: true,
	Doc:      "Report uses of symbols marked deprecated by their docstring.\n\nRequires semantic analysis (--workspace flag). A symbol is deprecated when a paragraph of its docstring begins with \"Deprecated:\", the same convention Go doc comments use; the rest of that paragraph is reported as the notice. Definitions are never flagged, only uses, and a use inside the body of a definition that is itself deprecated is not reported — deprecated code may call deprecated code.",
	Run: func(pass *Pass) error {
		if pass.Semantics == nil {
			return nil
		}
		// Source spans of the definitions that are themselves deprecated. Go's
		// rule is that deprecated code may use deprecated code, so references
		// from inside those bodies are exempt. Built lazily: almost every file
		// has no deprecated reference at all, and the LSP runs this on each
		// keystroke.
		var exempt byteSpans
		exemptBuilt := false
		passFile := analysis.NormalizePath(pass.Filename)

		// References is a slice, in resolution order. Never iterate a Go map
		// here: diagnostic order is part of the CLI's output contract and
		// FuzzLintSource asserts two runs over the same bytes agree.
		reported := make(map[int]bool)
		for _, ref := range pass.Semantics.References {
			if ref == nil || ref.Symbol == nil || ref.Source == nil {
				continue
			}
			notice, ok := lisp.DeprecationNotice(ref.Symbol.DocString)
			if !ok {
				continue
			}
			// A configured MacroExpander analyzes expanded forms whose nodes
			// come from the macro's defining file, not the file being linted.
			// Their byte offsets are meaningless against this file -- reporting
			// them misattributes the diagnostic, and testing them against this
			// file's exemption spans can silently drop real findings. A
			// deprecated use inside a macro template is reported when the
			// template's own file is linted.
			if analysis.NormalizePath(ref.Source.File) != passFile {
				continue
			}
			if !exemptBuilt {
				exempt = deprecatedBodySpans(pass.Exprs)
				exemptBuilt = true
			}
			if exempt.contains(ref.Source.Pos) {
				continue
			}
			// One use, one diagnostic. A call to a user macro is resolved
			// twice -- analyzeCall records the head before trying expansion
			// and resolveSymbol records it again -- and with an expander the
			// two References need not share a node, so the key is the byte
			// offset of the use, which they always share.
			if ref.Source.Pos >= 0 {
				if reported[ref.Source.Pos] {
					continue
				}
				reported[ref.Source.Pos] = true
			}
			// Name it as the reference site spells it, so a qualified use
			// reports 'pkg:name' rather than the bare symbol.
			name := ref.Symbol.Name
			if ref.Node != nil && ref.Node.Type == lisp.LSymbol && ref.Node.Str != "" {
				name = ref.Node.Str
			}
			msg := fmt.Sprintf("use of deprecated %s '%s'", deprecatedKind(ref.Symbol.Kind), name)
			if notice != "" {
				msg += ": " + notice
			}
			// A builtin has no declaration to point at, and neither does a
			// symbol whose location was synthesised rather than scanned
			// (Location.Pos < 0 is the "no position" spelling token.Location
			// itself uses). Both leave the diagnostic with only its message.
			decl := ref.Symbol.Source
			if decl != nil && decl.Pos < 0 {
				decl = nil
			}
			// No hand-written nolint note: the CLI appends the suppression
			// hint to every diagnostic (cmd/diagnostic.go), and no other
			// analyzer duplicates it.
			var notes []string
			if decl != nil {
				notes = []string{"deprecated at " + sourceString(decl)}
			}
			pass.Report(Diagnostic{
				Message:    msg,
				Pos:        posFromSource(ref.Source),
				EndPos:     endPosFromNode(ref.Node),
				Notes:      notes,
				Related:    relatedFromSource(decl, "deprecated declaration here"),
				Deprecated: true,
			})
		}
		return nil
	},
}

// deprecatedKind renders a symbol kind for the deprecated diagnostic. It is
// deliberately not analysis.SymbolKind.String(): that spells SymSpecialOp
// "special-op", which reads as an identifier rather than prose in a sentence.
func deprecatedKind(k analysis.SymbolKind) string {
	switch k {
	case analysis.SymFunction:
		return "function"
	case analysis.SymMacro:
		return "macro"
	case analysis.SymBuiltin:
		return "builtin"
	case analysis.SymSpecialOp:
		return "special operator"
	default:
		return "symbol"
	}
}

// byteSpan is a half-open [start, end) range of byte offsets into the file
// being linted.
type byteSpan struct {
	start int
	end   int
}

// byteSpans is a sorted, non-overlapping set of source spans.
type byteSpans []byteSpan

// contains reports whether the byte offset pos falls inside any span.
func (s byteSpans) contains(pos int) bool {
	if pos < 0 || len(s) == 0 {
		return false
	}
	// The first span that could contain pos is the last one starting at or
	// before it.
	i := sort.Search(len(s), func(i int) bool { return s[i].start > pos })
	if i == 0 {
		return false
	}
	return pos < s[i-1].end
}

// deprecatedBodySpans returns the source spans of the defun/defmacro forms in
// exprs whose own docstring is deprecated.
//
// Suppression is keyed on source position rather than on node identity because
// the two ASTs an analyzer sees are two separate parses of the same bytes:
// LintFileWithContext parses pass.Exprs with the format-preserving parser,
// while pass.Semantics was analyzed over a plain parse (LintFileWithAnalysis).
// No *lisp.LVal is ever shared between them, so a node-identity set would
// silently match nothing. Byte offsets are assigned by the shared scanner and
// do agree.
//
// The returned spans are sorted and non-overlapping: the walk stops descending
// at the first deprecated definition it finds, so a deprecated definition
// nested inside another contributes no span of its own.
func deprecatedBodySpans(exprs []*lisp.LVal) byteSpans {
	var spans byteSpans
	for _, expr := range exprs {
		spans = collectDeprecatedSpans(expr, spans)
	}
	// The end is part of the ordering only so that two spans sharing a start
	// -- which disjoint spans cannot produce, but a fault-tolerant parse of
	// malformed source might -- still sort into one fixed order. sort.Slice is
	// not stable, and contains() reads the last span starting at or before the
	// offset, so an ambiguous order would be an ambiguous answer.
	sort.Slice(spans, func(i, j int) bool {
		if spans[i].start != spans[j].start {
			return spans[i].start < spans[j].start
		}
		return spans[i].end < spans[j].end
	})
	return spans
}

// collectDeprecatedSpans appends the span of every deprecated definition at or
// below v to spans.
//
// The traversal is hand-rolled rather than astutil.Walk because Walk stops at
// a quasiquote — but analysis.resolveTemplateSymbol resolves symbols inside
// templates and records References for them, so a macro's template body does
// produce references. Suppression has to cover the same source a reference can
// come from, or a deprecated macro whose template calls a deprecated function
// would report against itself.
func collectDeprecatedSpans(v *lisp.LVal, spans byteSpans) byteSpans {
	if v == nil {
		return spans
	}
	if isDeprecatedDefinition(v) {
		// A definition with untracked offsets yields no span: the check then
		// reports uses inside it, which is the conservative direction.
		if loc := astutil.SourceLoc(v); loc != nil && loc.EndPos > loc.Pos {
			return append(spans, byteSpan{start: loc.Pos, end: loc.EndPos})
		}
		return spans
	}
	for _, cell := range v.Cells {
		spans = collectDeprecatedSpans(cell, spans)
	}
	return spans
}

// isDeprecatedDefinition reports whether v is a defun/defmacro whose own
// docstring is deprecated. The docstring is read through
// analysis.DefunDocstring, the same function that fills the DocString this
// check reads off a reference's symbol -- so the definition a use is
// suppressed inside is judged by exactly the rule that deprecated it.
func isDeprecatedDefinition(v *lisp.LVal) bool {
	if v == nil || v.Type != lisp.LSExpr || v.IsQuoted() {
		return false
	}
	switch astutil.HeadSymbol(v) {
	case "defun", "defmacro":
	default:
		return false
	}
	_, ok := lisp.DeprecationNotice(analysis.DefunDocstring(v))
	return ok
}

// mutationOperatorPackage is the package qualifier the mutation checks
// canonicalise away. Every operator they match on -- the sorting and
// higher-order builtins, the mutating builtins, and the lambda, defun, quote
// and quasiquote special operators -- is exported by `lisp` and by no other
// package, so `lisp:stable-sort` names the same function as `stable-sort` and
// nothing else can. A qualifier naming any OTHER package is somebody else's
// function and is left alone.
const mutationOperatorPackage = "lisp:"

// unqualifiedLispName strips a leading `lisp:` from sym and returns it
// unchanged otherwise. It rewrites nothing else: no other qualifier is
// removed, and an unqualified name passes through.
//
// The mutation checks compare head symbols against fixed spellings, and the
// interpreter resolves both spellings to one function, so matching only the
// bare name left `(lisp:stable-sort (lisp:lambda (a b) (lisp:assoc! ...)) xs)`
// -- which runs and mutates -- with no diagnostic at all.
//
// It is deliberately NOT applied to the unquote markers inside a quasiquote
// template. lisp/macro.go's getUnquoteType compares the head symbol's Str to
// the bare "unquote" and "unquote-splicing" literally, so `(lisp:unquote x)`
// stays template data at runtime; canonicalising it here would report a
// mutation the interpreter never performs.
func unqualifiedLispName(sym string) string {
	if name, ok := strings.CutPrefix(sym, mutationOperatorPackage); ok {
		return name
	}
	return sym
}

// mutationHead returns the head symbol of sexpr with the `lisp:` qualifier
// canonicalised away. Every head-symbol comparison in the two mutation checks
// goes through it, so the qualified and bare spellings of one hazard are one
// finding rather than one finding and one blind spot.
func mutationHead(sexpr *lisp.LVal) string {
	return unqualifiedLispName(HeadSymbol(sexpr))
}

// mutatingBuiltins maps a destructive builtin to the index, within an
// s-expression's Cells, of the argument it writes through. Index 1 is the
// first argument.
//
// Every entry but one is spelled with the trailing `!` docs/lang.md describes
// as the naming rule for mutation. `stable-sort` is the documented exception:
// it carries no `!`, yet it sorts its list in place and returns the sequence
// it sorted -- and the value it writes through is its SECOND argument, the
// first being the predicate.
var mutatingBuiltins = map[string]int{
	"assoc!":        1,
	"dissoc!":       1,
	"append!":       1,
	"append-bytes!": 1,
	"set!":          1,
	"stable-sort":   2,
}

// comparatorPredicateArg maps a sorting form to the index, within its Cells,
// of the comparator it calls. Read off the builtins rather than guessed --
// the predicate is not in the same place in the two forms:
//
//	(stable-sort   less-predicate list      &optional key-fun)            ; builtinSortStable
//	(insert-sorted type-specifier list predicate item &optional key-fun)  ; builtinInsertSorted
var comparatorPredicateArg = map[string]int{
	"stable-sort":   1,
	"insert-sorted": 3,
}

// AnalyzerComparatorMutation reports a call to a mutating builtin inside a
// sort comparator.
//
// A comparator is called an unspecified number of times and in an unspecified
// order. This conservative policy rejects every mutating builtin, including
// writes to callback-local scratch values; it does not prove impurity.
var AnalyzerComparatorMutation = &Analyzer{
	Name:     "comparator-mutation",
	Severity: SeverityError,
	Doc: "Report a mutating call inside a stable-sort or insert-sorted predicate.\n\n" +
		"A comparator runs an unspecified number of times in an unspecified order, " +
		"so writes to shared state or input elements are unsafe. This conservative " +
		"check also reports writes to callback-local scratch values. Every mutating " +
		"builtin is reported whatever it writes to: " +
		"assoc!, dissoc!, append!, append-bytes!, set! and stable-sort itself, which " +
		"sorts in place despite carrying no `!`.\n\n" +
		"Two spellings of the predicate are followed: an inline lambda, and a plain " +
		"symbol naming a defun in the same file. The symbol hop is ONE level deep -- " +
		"the named defun's own body is scanned, but a call it makes to a third " +
		"function is not followed, so a comparator that mutates two hops away is not " +
		"reported.\n\n" +
		"Data is skipped whole, in all three spellings: a reader-quoted form, an " +
		"explicit (quote ...) form, and a quasiquote template -- except for the " +
		"(unquote ...) and (unquote-splicing ...) subtrees inside a template, which " +
		"are evaluated where they stand and so are still checked. That applies to the " +
		"sort form itself as much as to its predicate's body, and a defun written " +
		"inside data defines nothing, so a symbol naming one resolves to no callback.",
	Run: func(pass *Pass) error {
		run := newMutationRun(pass)
		walkEvaluatedSExprs(pass.Exprs, func(sexpr *lisp.LVal) {
			form := mutationHead(sexpr)
			idx, ok := comparatorPredicateArg[form]
			if !ok || idx >= len(sexpr.Cells) {
				return
			}
			cb := run.resolveCallback(sexpr.Cells[idx])
			if cb == nil {
				return
			}
			run.query(mutationQuery{form: form}, cb.sites)
		})
		run.reportQueries()
		return nil
	},
}

// iterationForm locates the callback and the collection arguments of a
// higher-order builtin. Indices are into the s-expression's Cells, so 1 is
// the first argument.
type iterationForm struct {
	// collections holds the indices of the arguments that are iterated.
	collections []int
	// callback is the index of the user function applied to the elements.
	callback int
	// accumulator is the position, among the callback's own parameters, of
	// the value the form threads rather than an element of the collection.
	// -1 for a form that threads nothing.
	accumulator int
}

// iterationForms is read off the builtins in lisp/builtins.go, not guessed --
// the callback is first in some of these and second in others, and one
// argument that looks like a collection is not one:
//
//	(map    type-specifier fn        seq)  ; builtinMap: exactly one seq
//	(foldl  fn             z         seq)  ; builtinFoldLeft:  z is the accumulator
//	(foldr  fn             z         seq)  ; builtinFoldRight: z is the accumulator
//	(select type-specifier predicate seq)  ; builtinSelect
//	(reject type-specifier predicate seq)  ; builtinReject
//	(all?   predicate      seq)            ; builtinAllP
//	(any?   predicate      seq)            ; builtinAnyP
//
// The fold accumulator is deliberately NOT a collection, and it is not an
// element either: the standard idiom
// (foldl (lambda (acc x) (assoc! acc k v)) (sorted-map) xs) mutates a map the
// fold itself threads, which is correct code. Which PARAMETER holds it
// differs between the two folds -- builtinFoldLeft calls (fn acc elem) and
// builtinFoldRight calls (fn elem acc) -- so each names its own position.
//
// `zip` is absent on purpose. It does read several collections --
// (zip type-specifier list &rest lists) -- but builtinZip takes NO user
// callback, so there is no callback body for this check to look inside.
var iterationForms = map[string]iterationForm{
	"map":    {callback: 2, collections: []int{3}, accumulator: -1},
	"foldl":  {callback: 1, collections: []int{3}, accumulator: 0},
	"foldr":  {callback: 1, collections: []int{3}, accumulator: 1},
	"select": {callback: 2, collections: []int{3}, accumulator: -1},
	"reject": {callback: 2, collections: []int{3}, accumulator: -1},
	"all?":   {callback: 1, collections: []int{2}, accumulator: -1},
	"any?":   {callback: 1, collections: []int{2}, accumulator: -1},
}

// iterationMutatingTargets is mutatingBuiltins MINUS set!, and the omission is
// the point rather than an oversight.
//
// set! rebinds a NAME; it does not write through the value the name held. A
// callback's (set! x 1) gives the local parameter a new value and leaves the
// element the traversal handed it untouched, and a (set! xs ...) rebinds the
// caller's variable while the builtin goes on walking the sequence it was
// already given. Neither changes anything underneath the traversal, so
// reporting either would be a false positive -- the comparator check still
// counts set!, because there ANY side effect is a finding whatever it writes
// to.
//
// It is derived rather than spelled out a second time so the target index of
// each builtin -- the reason stable-sort's is 2 -- has one definition.
var iterationMutatingTargets = func() map[string]int {
	targets := make(map[string]int, len(mutatingBuiltins))
	for name, target := range mutatingBuiltins {
		if name == "set!" {
			continue
		}
		targets[name] = target
	}
	return targets
}()

// AnalyzerIterationMutation reports a callback that mutates the very
// collection it is iterating, or an element that collection handed it.
var AnalyzerIterationMutation = &Analyzer{
	Name:     "iteration-mutation",
	Severity: SeverityWarning,
	Doc: "Report a callback that mutates the collection a higher-order builtin is iterating.\n\n" +
		"Covers map, foldl, foldr, select, reject, all? and any?. A mutating call " +
		"(assoc!, dissoc!, append!, append-bytes! or stable-sort) is reported when " +
		"the value it writes through is the collection argument itself -- which " +
		"must be a plain symbol for the check to see it -- or one of the callback's " +
		"own parameters, which holds an element of that collection.\n\n" +
		"set! is NOT on that list, unlike in comparator-mutation: it rebinds a name " +
		"rather than writing through the value the name held, so a callback's " +
		"(set! x 1) leaves the element alone and a (set! xs ...) leaves the sequence " +
		"the builtin is already walking alone.\n\n" +
		"A fold's accumulator is neither: not the collection, and not an element, " +
		"even though the callback receives it as a parameter -- so the usual " +
		"(foldl (lambda (acc x) (assoc! acc k v)) (sorted-map) xs) idiom is clean, and " +
		"so is a mutation of any unrelated binding. Both an inline lambda and a plain " +
		"symbol naming a same-file defun are followed, one hop deep.\n\n" +
		"Known blind spots: the check is syntactic and keeps no scope of its own, so a " +
		"callback parameter that an inner let rebinds is still treated as the element; " +
		"a collection passed as an expression rather than a symbol is invisible; and " +
		"zip is not covered because it takes no callback at all.\n\n" +
		"Data is skipped whole, in all three spellings: a reader-quoted form, an " +
		"explicit (quote ...) form, and a quasiquote template -- except for the " +
		"(unquote ...) and (unquote-splicing ...) subtrees inside a template, which " +
		"are evaluated where they stand and so are still checked.",
	Run: func(pass *Pass) error {
		run := newMutationRun(pass)
		walkEvaluatedSExprs(pass.Exprs, func(sexpr *lisp.LVal) {
			form := mutationHead(sexpr)
			spec, ok := iterationForms[form]
			if !ok || spec.callback >= len(sexpr.Cells) {
				return
			}
			cb := run.resolveCallback(sexpr.Cells[spec.callback])
			if cb == nil {
				return
			}
			collections := make(map[string]bool)
			for _, idx := range spec.collections {
				if idx < len(sexpr.Cells) && sexpr.Cells[idx].Type == lisp.LSymbol {
					name := sexpr.Cells[idx].Str
					collections[name] = true
					run.query(mutationQuery{form: form, target: name}, cb.sites)
				}
			}
			run.iterationScope(form, cb, collections)
		})
		run.elementQueries()
		run.reportQueries()
		return nil
	},
}

// callback is a function argument a higher-order form was handed: the names
// it binds its parameters to, in order, and the body forms that run.
//
// The order matters: a fold hands one parameter the accumulator it threads
// rather than an element of the collection, and which one differs between
// foldl and foldr.
type callback struct {
	// node is the lambda or defun the body was read off.
	node   *lisp.LVal
	params []string
	body   []*lisp.LVal
	// sites indexes a shared DFS array, not a copy of descendant sites.
	sites mutationSpan
}

// resolveCallback returns the parameters and body of a function argument.
//
// Two spellings resolve. An inline lambda is read directly. A symbol is
// looked up among the file's own defuns -- ONE hop: the named function's body
// is scanned, but a call it in turn makes is not followed. Quoting is ignored
// in this position because a callback slot holds a function reference either
// way: (stable-sort 'less xs) and (stable-sort less xs) both call less.
//
// Anything else -- a builtin such as `<`, a symbol defined in another file, a
// call returning a function -- yields nil, and the caller reports nothing.
func (r *mutationRun) resolveCallback(node *lisp.LVal) *callback {
	if node == nil {
		return nil
	}
	if node.Type == lisp.LSymbol {
		node = r.defuns[node.Str]
	}
	if node == nil {
		return nil
	}
	r.index()
	return r.callbacks[node]
}

// lambdaCallback reads (lambda (formals) body...) off node, or returns nil
// when node is anything else.
func lambdaCallback(node *lisp.LVal) *callback {
	if node == nil || node.Type != lisp.LSExpr || node.IsQuoted() {
		return nil
	}
	if mutationHead(node) != "lambda" || len(node.Cells) < 2 {
		return nil
	}
	return &callback{node: node, params: formalNames(node.Cells[1]), body: node.Cells[2:]}
}

// sameFileDefuns indexes the file's defuns, nested ones included, by name. A
// duplicate name keeps the LAST definition, because that is the one the
// interpreter runs: ELPS defun overwrites, so a second definition of a name
// replaces the first and every later call reaches the second body.
//
// Keeping the first instead -- which is what the duplicate-definition check
// reports against, a different question -- made a clean-first/dirty-second
// duplicate a silent false negative, and a dirty-first/clean-second duplicate
// a finding against a body no call reaches.
//
// Last in TRAVERSAL order, which for the top-level definitions this resolves
// in practice is source order. A nested defun does not take effect until its
// enclosing form runs, so the shape it wins against is one this ordering does
// not model; that is the same syntactic approximation the rest of the check
// makes.
//
// A defun spelled inside quoted data or a macro template is not indexed: it
// defines nothing, so a symbol naming it resolves to no callback at all
// rather than to a body whose mutations get attributed to a live sort.
func sameFileDefuns(exprs []*lisp.LVal) map[string]*lisp.LVal {
	defs := make(map[string]*lisp.LVal)
	walkEvaluatedSExprs(exprs, func(sexpr *lisp.LVal) {
		// A malformed defun with no formals list is skipped outright, so
		// resolveCallback can index Cells[2] and Cells[3:] unconditionally.
		if mutationHead(sexpr) != "defun" || len(sexpr.Cells) < 3 {
			return
		}
		name := sexpr.Cells[1]
		if name.Type != lisp.LSymbol {
			return
		}
		defs[name.Str] = sexpr
	})
	return defs
}

// formalNames collects the parameter names of a formals list in order,
// dropping the &rest, &optional and &key markers.
//
// It keeps the order that lint.CollectFormals discards, because a caller has
// to be able to say which POSITION a parameter occupies. Dropping the markers
// does shift the positions of what follows them, so a fold whose callback
// declares &optional or &rest parameters before its accumulator is read
// wrongly -- a shape neither fold can actually call.
func formalNames(formals *lisp.LVal) []string {
	if formals == nil || formals.Type != lisp.LSExpr {
		return nil
	}
	var names []string
	for _, sym := range formals.Cells {
		if sym.Type != lisp.LSymbol {
			continue
		}
		switch sym.Str {
		case "&rest", "&optional", "&key":
			// markers, not parameters
		default:
			names = append(names, sym.Str)
		}
	}
	return names
}

// mutationDiagKey identifies a diagnostic by where it points and what it
// says. Two findings that agree on both are the same finding reported twice.
type mutationDiagKey struct {
	pos Position
	msg string
}

// mutationSpan is a half-open range in mutationRun.sites. Every callback
// body is contiguous in DFS order, including its nested callback bodies.
// Keeping just the range avoids copying descendants once per ancestor.
type mutationSpan struct {
	start, end int
}

// An empty target denotes a comparator query (every mutator). Iteration
// queries select only calls writing through target; element distinguishes
// the two diagnostic messages possible at the same site.
type mutationQuery struct {
	form, target string
	element      bool
}

type iterationScopeKey struct {
	callback *callback
	form     string
}

// mutationRun builds one site array and an index by mutation target. A
// callback contributes ranges to queries rather than walking its sites.
// Merging overlapping ranges before reporting bounds work by input size
// (plus sorting and actual findings), even for deeply nested callbacks or
// one large callback used with many distinct collections. No diagnostic is
// formatted merely to discard it because another scope already covered it.
type mutationRun struct {
	pass      *Pass
	defuns    map[string]*lisp.LVal
	callbacks map[*lisp.LVal]*callback
	sites     []*lisp.LVal
	targets   map[string][]int
	queries   map[mutationQuery][]mutationSpan
	// scopes records collection names common to EVERY use of a callback
	// with this form. Only those names always override element findings.
	scopes   map[iterationScopeKey]map[string]bool
	reported map[mutationDiagKey]bool
}

func newMutationRun(pass *Pass) *mutationRun {
	return &mutationRun{
		pass:     pass,
		defuns:   sameFileDefuns(pass.Exprs),
		queries:  make(map[mutationQuery][]mutationSpan),
		scopes:   make(map[iterationScopeKey]map[string]bool),
		reported: make(map[mutationDiagKey]bool),
	}
}

// index is lazy: files with no resolvable callback need no site index.
func (r *mutationRun) index() {
	if r.callbacks != nil {
		return
	}
	r.callbacks = make(map[*lisp.LVal]*callback)
	r.targets = make(map[string][]int)
	for _, expr := range r.pass.Exprs {
		r.indexNode(expr)
	}
}

func (r *mutationRun) indexNode(node *lisp.LVal) {
	walkEvaluated(node, func(sexpr *lisp.LVal) bool {
		cb := lambdaCallback(sexpr)
		if cb == nil && mutationHead(sexpr) == "defun" && len(sexpr.Cells) >= 3 {
			cb = &callback{node: sexpr, params: formalNames(sexpr.Cells[2]), body: sexpr.Cells[3:]}
		}
		if cb != nil {
			r.callbacks[sexpr] = cb
			cb.sites.start = len(r.sites)
			for _, body := range cb.body {
				r.indexNode(body)
			}
			cb.sites.end = len(r.sites)
			return false
		}
		name := mutationHead(sexpr)
		if _, ok := mutatingBuiltins[name]; ok {
			index := len(r.sites)
			r.sites = append(r.sites, sexpr)
			if target, ok := iterationMutatingTargets[name]; ok && target < len(sexpr.Cells) {
				if arg := sexpr.Cells[target]; arg.Type == lisp.LSymbol {
					r.targets[arg.Str] = append(r.targets[arg.Str], index)
				}
			}
		}
		return true
	})
}

func (r *mutationRun) query(key mutationQuery, span mutationSpan) {
	if span.start < span.end {
		r.queries[key] = append(r.queries[key], span)
	}
}

func (r *mutationRun) iterationScope(form string, cb *callback, collections map[string]bool) {
	key := iterationScopeKey{callback: cb, form: form}
	common, exists := r.scopes[key]
	if !exists {
		r.scopes[key] = collections
		return
	}
	for name := range common {
		if !collections[name] {
			delete(common, name)
		}
	}
}

func (r *mutationRun) elementQueries() {
	for scope, collections := range r.scopes {
		for i, name := range scope.callback.params {
			if i != iterationForms[scope.form].accumulator && !collections[name] {
				r.query(mutationQuery{form: scope.form, target: name, element: true}, scope.callback.sites)
			}
		}
	}
}

// visitMutationSpans visits each site in the union exactly once. Sorting
// works for references in any source order, including named callbacks whose
// definitions are in the opposite order. Adjacent half-open spans merge too.
func visitMutationSpans(spans []mutationSpan, visit func(mutationSpan)) {
	sort.Slice(spans, func(i, j int) bool { return spans[i].start < spans[j].start })
	for i := 0; i < len(spans); {
		span := spans[i]
		i++
		for i < len(spans) && spans[i].start <= span.end {
			span.end = max(span.end, spans[i].end)
			i++
		}
		visit(span)
	}
}

func (r *mutationRun) reportQueries() {
	// Query maps group identical work, but must not choose diagnostic order.
	// Linter's final source sort leaves same-line ties in reporting order.
	keys := make([]mutationQuery, 0, len(r.queries))
	for key := range r.queries {
		keys = append(keys, key)
	}
	sort.Slice(keys, func(i, j int) bool {
		if keys[i].form != keys[j].form {
			return keys[i].form < keys[j].form
		}
		if keys[i].target != keys[j].target {
			return keys[i].target < keys[j].target
		}
		return !keys[i].element && keys[j].element
	})
	for _, query := range keys {
		visitMutationSpans(r.queries[query], func(span mutationSpan) {
			if query.target == "" {
				for _, call := range r.sites[span.start:span.end] {
					r.reportSite(query, call)
				}
				return
			}
			sites := r.targets[query.target]
			first := sort.SearchInts(sites, span.start)
			for _, index := range sites[first:] {
				if index >= span.end {
					break
				}
				r.reportSite(query, r.sites[index])
			}
		})
	}
}

func (r *mutationRun) reportSite(query mutationQuery, call *lisp.LVal) {
	// The canonical spelling, so one hazard written two ways reads as one
	// finding: query.form is canonical because it keyed the query.
	name := mutationHead(call)
	var msg, note string
	switch {
	case query.target == "":
		msg = fmt.Sprintf("%s predicate mutates state: %s is called inside a comparator", query.form, name)
		note = "comparators run in unspecified order and may receive the list's own elements; this conservative check also reports writes to callback-local scratch values"
	case query.element:
		msg = fmt.Sprintf("%s mutates the element %s of %s", name, query.target, query.form)
	default:
		msg = fmt.Sprintf("%s mutates %s while %s iterates over it", name, query.target, query.form)
	}
	if note == "" {
		note = "iterate a copy (copy or concat) or build a new collection and return it, rather than writing through the one being traversed"
	}
	src := SourceOf(call)
	r.report(Diagnostic{
		Message: msg,
		Pos:     posFromSource(astutil.SourceLoc(src)),
		EndPos:  endPosFromNode(src),
		Notes:   []string{note},
	})
}

// report emits d unless a diagnostic with the same position and message has
// already been emitted this pass.
func (r *mutationRun) report(d Diagnostic) {
	key := mutationDiagKey{pos: d.Pos, msg: d.Message}
	if r.reported[key] {
		return
	}
	r.reported[key] = true
	r.pass.Report(d)
}

// walkEvaluatedSExprs calls fn for every s-expression in exprs that the
// program evaluates, skipping the ones that are data.
func walkEvaluatedSExprs(exprs []*lisp.LVal, fn func(sexpr *lisp.LVal)) {
	w := evaluatedSyntax{fn: func(sexpr *lisp.LVal) bool {
		fn(sexpr)
		return true
	}}
	for _, expr := range exprs {
		w.code(expr)
	}
}

// walkEvaluated calls fn for every s-expression at or below node that the
// program evaluates, descending into a node's children only when fn returns
// true for it.
//
// Three spellings put a form beyond evaluation, and honouring only the first
// of them was what left ONE of them clean and reported the other two:
//
//   - the reader's quote flag, which a leading apostrophe sets on the node
//     itself. The elements of a quoted list do not each carry it, so the
//     subtree is skipped whole.
//   - a (quote ...) FORM, which the reader leaves entirely unflagged -- the
//     operand is an ordinary s-expression and only the head says otherwise.
//   - a (quasiquote ...) template, which is data except for its unquote and
//     unquote-splicing operands. ELPS finds these even under nested quotes or
//     quasiquotes; see findAndUnquote in lisp/macro.go.
//
// The canonical lisp:quote and lisp:quasiquote spellings have the same effect.
func walkEvaluated(node *lisp.LVal, fn func(sexpr *lisp.LVal) bool) {
	if node == nil || node.IsQuoted() {
		return
	}
	w := evaluatedSyntax{fn: fn}
	w.code(node)
}

// evaluatedSyntax preserves this check's raw-structure policy: formals and
// binding entries are inspected as before, and malformed template holes may
// contain several operands. Ordinary evaluated-code walks omit that syntax.
// Operator spellings come from CodeWalker's registry through codewalk.IsOp.
type evaluatedSyntax struct {
	fn func(*lisp.LVal) bool
}

func (w *evaluatedSyntax) code(node *lisp.LVal) {
	if node == nil || node.IsQuoted() {
		return
	}
	if node.Type == lisp.LSExpr && len(node.Cells) > 0 {
		switch {
		case codewalk.IsOp(node, codewalk.OpQuote):
			return
		case codewalk.IsOp(node, codewalk.OpQuasiquote):
			for _, cell := range node.Cells[1:] {
				w.template(cell)
			}
			return
		}
		if !w.fn(node) {
			return
		}
	}
	for _, cell := range node.Cells {
		w.code(cell)
	}
}

// template follows the interpreter's hole vocabulary through nested quotes
// and quasiquotes, including reader-quoted lists. Qualified hole names are data.
func (w *evaluatedSyntax) template(node *lisp.LVal) {
	if node == nil {
		return
	}
	if codewalk.IsOp(node, codewalk.OpUnquote) || codewalk.IsOp(node, codewalk.OpUnquoteSplicing) {
		for _, cell := range node.Cells[1:] {
			w.code(cell)
		}
		return
	}
	for _, cell := range node.Cells {
		w.template(cell)
	}
}

// AnalyzerNames returns a sorted list of all default analyzer names.
func AnalyzerNames() []string {
	analyzers := DefaultAnalyzers()
	names := make([]string, len(analyzers))
	for i, a := range analyzers {
		names[i] = a.Name
	}
	slices.Sort(names)
	return names
}

// AnalyzerDoc returns a formatted documentation string for all analyzers.
func AnalyzerDoc() string {
	var b strings.Builder
	for _, a := range DefaultAnalyzers() {
		fmt.Fprintf(&b, "  %s\n", a.Name)
		lines := strings.Split(a.Doc, "\n")
		fmt.Fprintf(&b, "    %s\n\n", lines[0])
	}
	return b.String()
}

// AnalyzerPackageBuiltins diagnoses literal arguments rejected by package builtins.
var AnalyzerPackageBuiltins = &Analyzer{
	Name:     "package-builtins",
	Severity: SeverityError,
	Doc: "Check literal export, in-package, and use-package arguments.\n\n" +
		"Export accepts unqualified symbols, strings, and lists of these; invalid " +
		"arguments now leave all exports unchanged. Package names must be non-empty " +
		"symbol identifiers without colons, and package documentation must be strings. " +
		"Dynamic arguments and macro templates are not checked. Shadowed calls are " +
		"excluded conservatively; this check does not prove that deferred exports " +
		"will be bound at import time.",
	Run: func(pass *Pass) error {
		userDefs := UserDefined(pass.Exprs)
		skip := aritySkipNodes(pass.Exprs)
		var walk func(*lisp.LVal)
		walk = func(v *lisp.LVal) {
			if v == nil || v.IsQuoted() || v.Type != lisp.LSExpr {
				return
			}
			head := unqualifiedLispName(HeadSymbol(v))
			if head == "quote" || head == "quasiquote" {
				return
			}
			if len(v.Cells) > 0 && !skip[v] && !userDefs[HeadSymbol(v)] {
				for i, arg := range v.Cells[1:] {
					value, known := packageLiteralArg(arg, userDefs, skip)
					if !known {
						continue
					}
					switch head {
					case "export":
						if message := invalidExportLiteral(value); message != "" {
							pass.ReportNode(arg, "%s", message)
						}
					case "in-package", "use-package":
						if head == "in-package" && i > 0 {
							if value.Type != lisp.LString {
								pass.ReportNode(arg, "in-package documentation arguments must be strings; fix the argument before switching packages")
							}
						} else if !validPackageLiteral(value) {
							pass.ReportNode(arg, "%s package name must be a non-empty symbol identifier without colons; use a name such as 'my-package", head)
						}
					}
				}
			}
			for _, child := range v.Cells {
				walk(child)
			}
		}
		for _, expr := range pass.Exprs {
			walk(expr)
		}
		return nil
	},
}

func packageLiteralArg(arg *lisp.LVal, userDefs map[string]bool, skip map[*lisp.LVal]bool) (*lisp.LVal, bool) {
	if arg.IsQuoted() {
		return arg, true
	}
	switch arg.Type {
	case lisp.LSymbol:
		return arg, strings.HasPrefix(arg.Str, ":")
	case lisp.LSExpr:
		head := HeadSymbol(arg)
		if unqualifiedLispName(head) == "quote" && !userDefs[head] && !skip[arg] && len(arg.Cells) == 2 {
			return arg.Cells[1], true
		}
		return arg, len(arg.Cells) == 0
	default:
		return arg, true
	}
}

func invalidExportLiteral(v *lisp.LVal) string {
	switch v.Type {
	case lisp.LSymbol, lisp.LString:
		if strings.Contains(v.Str, ":") {
			return "export requires an unqualified name; export the local name from its providing package"
		}
	case lisp.LSExpr:
		for _, child := range v.Cells {
			if message := invalidExportLiteral(child); message != "" {
				return message
			}
		}
	default:
		return "export expects symbols, strings, or lists of these; remove the invalid value (a failed call exports nothing)"
	}
	return ""
}

func validPackageLiteral(v *lisp.LVal) bool {
	if (v.Type != lisp.LSymbol && v.Type != lisp.LString) || v.Str == "" || strings.Contains(v.Str, ":") {
		return false
	}
	exprs, err := rdparser.New(token.NewScannerString("", v.Str)).ParseProgram()
	return err == nil && len(exprs) == 1 && exprs[0].IsSymbol(v.Str)
}

// AnalyzerLispPackageSeal diagnoses statically recognizable writes to the
// sealed core package. Dynamic names and opaque macro expansions need runtime
// enforcement; shadowed calls are excluded conservatively.
var AnalyzerLispPackageSeal = &Analyzer{
	Name:     "lisp-package-seal",
	Severity: SeverityError,
	Doc: "Check set, set!, defun, and defmacro writes to the sealed lisp package.\n\n" +
		"Define application bindings in your own package instead. Checks literal " +
		"qualified names and unqualified names after a top-level in-package. " +
		"Dynamic names, shadowed calls, and macro templates are not checked.",
	Run: func(pass *Pass) error { return checkLispBindings(pass, true) },
}

// AnalyzerBuiltinShadowing warns about legal package-level Lisp-1 shadowing.
// Local bindings remain the responsibility of AnalyzerShadowing; together
// they are the shadowing family, and "; nolint:shadowing" suppresses both
// (nolintFamilies in lint.go).
var AnalyzerBuiltinShadowing = &Analyzer{
	Name:     "builtin-shadowing",
	Severity: SeverityWarning,
	Doc: "Warn when a top-level binding shadows a lisp export.\n\n" +
		"Builtin, special operator, and macro names are ordinary symbols. " +
		"Shadowing is legal in user packages, but changes later calls in that " +
		"package. Rename the binding or call the core value with lisp: qualification. " +
		"Suppress with ; nolint:builtin-shadowing or ; nolint:shadowing. " +
		"Dynamic names and macro-generated definitions are not checked.",
	Run: func(pass *Pass) error { return checkLispBindings(pass, false) },
}

func checkLispBindings(pass *Pass, sealed bool) error {
	userDefs := UserDefined(pass.Exprs)
	skip := aritySkipNodes(pass.Exprs)
	exports := make(map[string]string)
	if !sealed {
		for _, def := range lisp.DefaultBuiltins() {
			exports[def.Name()] = "builtin"
		}
		for _, def := range lisp.DefaultSpecialOps() {
			exports[def.Name()] = "special operator"
		}
		for _, def := range lisp.DefaultMacros() {
			exports[def.Name()] = "macro"
		}
	}
	pkg := lisp.DefaultUserPackage
	var walk func(*lisp.LVal, bool)
	walk = func(v *lisp.LVal, topLevel bool) {
		if v == nil || v.IsQuoted() || v.Type != lisp.LSExpr || len(v.Cells) == 0 {
			return
		}
		head := unqualifiedLispName(HeadSymbol(v))
		if head == "quote" || head == "quasiquote" {
			return
		}
		if !skip[v] && !userDefs[HeadSymbol(v)] && len(v.Cells) > 1 {
			arg := v.Cells[1]
			if topLevel && head == "in-package" {
				pkg = "" // A dynamic package switch makes the current package unknown.
				if value, known := packageLiteralArg(arg, userDefs, skip); known && validPackageLiteral(value) {
					pkg = value.Str
				}
			}
			var name string
			switch head {
			case "set":
				if value, known := packageLiteralArg(arg, userDefs, skip); known && value.Type == lisp.LSymbol {
					name = value.Str
				}
			case "set!":
				// Unlike set, set! takes its symbol argument unevaluated.
				if arg.Type == lisp.LSymbol {
					name = arg.Str
				}
			case "defun", "defmacro":
				if arg.Type == lisp.LSymbol && !arg.IsQuoted() {
					name = arg.Str
				}
			}
			if name != "" {
				target := pkg
				if ns, local, qualified := strings.Cut(name, ":"); qualified {
					target, name = ns, local
				}
				if target == lisp.DefaultLangPackage && sealed {
					pass.ReportNode(arg, "cannot rebind lisp package binding: %s; define an unqualified name in your own package", name)
				} else if target != lisp.DefaultLangPackage && !sealed && topLevel && exports[name] != "" {
					pass.ReportNode(arg, "top-level binding '%s' shadows lisp %s; rename it or use lisp:%s for core calls", name, exports[name], name)
				}
			}
		}
		for _, child := range v.Cells {
			walk(child, topLevel && head == "progn")
		}
	}
	for _, expr := range pass.Exprs {
		walk(expr, true)
	}
	return nil
}

// AnalyzerLambdaList diagnoses invalid formals before a definition is evaluated.
var AnalyzerLambdaList = &Analyzer{
	Name:     "lambda-list",
	Severity: SeverityError,
	Doc: "Check lambda lists for malformed control markers and duplicate parameter names.\n\n" +
		"Use unique symbols, at most one of each marker, at least one name after &optional or &key, " +
		"and exactly one final name after &rest. " +
		"Checks literal definitions; shadowed constructors and macro templates are not checked.",
	Run: func(pass *Pass) error {
		userDefs := UserDefined(pass.Exprs)
		skip := aritySkipNodes(pass.Exprs)
		codewalk.Calls(pass.Exprs, nil, func(n codewalk.Node) {
			if n.Role != codewalk.Parameters || userDefs[HeadSymbol(n.Owner)] || skip[n.Owner] {
				return
			}
			formals := n.Formals
			if formals.Type != lisp.LSExpr {
				return
			}
			for _, sym := range formals.Cells {
				if sym.Type != lisp.LSymbol {
					pass.ReportNode(sym, "lambda list requires symbol parameters; replace the non-symbol parameter")
					return
				}
			}
			if i, message := lambdalist.Validate(len(formals.Cells), func(i int) string { return formals.Cells[i].Str }); message != "" {
				hint := "use unique parameter names and valid &optional, &key, or final &rest name"
				if name := formals.Cells[i].Str; strings.HasPrefix(name, ":") {
					// A keyword formal is positional and evaluates to itself.
					hint = fmt.Sprintf("a keyword parameter name is positional, not a keyword argument; use &key for keyword arguments, e.g. (&key %s ...), or rename it to a plain symbol", strings.TrimLeft(name, ":"))
				}
				pass.ReportNode(formals.Cells[i], "%s; %s", message, hint)
			}
		})
		return nil
	},
}

// AnalyzerDuplicateBinding warns about legal last-wins local bindings.
var AnalyzerDuplicateBinding = &Analyzer{
	Name:     "duplicate-binding",
	Severity: SeverityWarning,
	Doc: "Warn about duplicate binding names in let, labels, and flet.\n\n" +
		"The last binding wins at runtime. Use distinct names or let* for sequential rebinding.",
	Run: func(pass *Pass) error {
		userDefs := UserDefined(pass.Exprs)
		skip := aritySkipNodes(pass.Exprs)
		walkLambdaListCalls(pass.Exprs, func(v *lisp.LVal) {
			if userDefs[HeadSymbol(v)] || skip[v] {
				return
			}
			head := unqualifiedLispName(HeadSymbol(v))
			if head != "let" && head != "labels" && head != "flet" {
				return
			}
			if len(v.Cells) < 2 || v.Cells[1].Type != lisp.LSExpr {
				return
			}
			seen := make(map[string]bool)
			for _, binding := range v.Cells[1].Cells {
				if binding.Type != lisp.LSExpr || len(binding.Cells) == 0 {
					continue
				}
				names := []*lisp.LVal{binding.Cells[0]}
				if binding.Cells[0].Type != lisp.LSymbol {
					if head != "let" {
						continue
					}
					// A let pattern binds each of its names
					// (luthersystems/elps#910).
					names = bindingPatternNames(binding.Cells[0])
				}
				for _, name := range names {
					if name.Str == lambdalist.Blank {
						// _ binds nothing, so a second one rebinds nothing.
						continue
					}
					if seen[name.Str] {
						pass.ReportNode(name, "duplicate %s binding: %s; the last binding wins, use distinct names or let* for sequential rebinding", head, name.Str)
					}
					seen[name.Str] = true
				}
			}
		})
		return nil
	},
}

// AnalyzerDuplicateKeyword warns about literal keyword pairs repeated in calls.
var AnalyzerDuplicateKeyword = &Analyzer{
	Name:     "duplicate-keyword",
	Severity: SeverityWarning,
	Doc: "Warn about duplicate literal keyword arguments in calls.\n\n" +
		"ELPS uses the rightmost value, unlike Common Lisp. Remove the earlier pair. " +
		"Checks literal keyword/value suffixes; dynamic keys and macro expansions are not checked. " +
		"A callee may instead consume these pairs as positional data.",
	Run: func(pass *Pass) error {
		special := make(map[string]bool)
		for _, def := range lisp.DefaultSpecialOps() {
			special[def.Name()] = true
		}
		for _, def := range lisp.DefaultMacros() {
			special[def.Name()] = true
		}
		walkLambdaListCalls(pass.Exprs, func(v *lisp.LVal) {
			if special[unqualifiedLispName(HeadSymbol(v))] {
				return
			}
			keyword := func(v *lisp.LVal) bool {
				return v.Type == lisp.LSymbol && !v.IsQuoted() && strings.HasPrefix(v.Str, ":")
			}
			start := 1
			for start < len(v.Cells) && !keyword(v.Cells[start]) {
				start++
			}
			if (len(v.Cells)-start)%2 != 0 {
				return
			}
			for i := start; i < len(v.Cells); i += 2 {
				if !keyword(v.Cells[i]) {
					return
				}
			}
			seen := make(map[string]bool)
			for i := start; i < len(v.Cells); i += 2 {
				key := v.Cells[i]
				if seen[key.Str] {
					pass.ReportNode(key, "duplicate keyword argument: %s; the rightmost value wins, remove the earlier pair", key.Str)
				}
				seen[key.Str] = true
			}
		})
		return nil
	},
}

// walkLambdaListCalls excludes data, formals and binding entries, including
// qualified core forms. Initializers and function bodies remain executable.
func walkLambdaListCalls(exprs []*lisp.LVal, visit func(*lisp.LVal)) {
	codewalk.Calls(exprs, visit, nil)
}

// AnalyzerTestOutsideTestFile flags test registration in a file that is not a
// test file.  Tests belong in *_test.lisp files, which only test runners load;
// a production load has no test suite, so a test form there fails the load
// with "no test suite" (elps#736).
var AnalyzerTestOutsideTestFile = &Analyzer{
	Name:     "test-outside-test-file",
	Severity: SeverityError,
	Doc: "Report test, test-let, test-let*, benchmark and benchmark-simple calls in a file whose name does not end in _test.lisp.\n\n" +
		"Tests are registered only by *_test.lisp files, which test runners load. A production load has no " +
		"test suite, so a test form there signals \"no test suite\". Shared *_testhelpers.lisp files define " +
		"helpers and are reported too. A file that defines its own function or macro under one of these " +
		"names is not checked for that name; forms inside quoted data and quasiquote templates are ignored. " +
		"Input without a .lisp file name (stdin) is not checked.",
	Run: func(pass *Pass) error {
		base := filepath.Base(pass.Filename)
		if !strings.HasSuffix(base, ".lisp") || strings.HasSuffix(base, "_test.lisp") {
			return nil
		}
		helpers := strings.HasSuffix(base, "_testhelpers.lisp")
		userDefs := UserDefined(pass.Exprs)
		WalkSExprs(pass.Exprs, func(sexpr *lisp.LVal, _ int) {
			head := HeadSymbol(sexpr)
			name := testforms.Name(head)
			if name == "" || userDefs[head] {
				return
			}
			note := "move the test into a file named *_test.lisp; production loads have no test suite"
			if helpers {
				note = "a *_testhelpers.lisp file defines helpers for tests; register the test in a *_test.lisp file"
			}
			src := SourceOf(sexpr)
			pass.Report(Diagnostic{
				Message: head + " registers a test outside a _test.lisp file",
				Pos:     posFromSource(astutil.SourceLoc(src)),
				EndPos:  endPosFromNode(src),
				Notes:   []string{note},
			})
		})
		return nil
	},
}

// removedBuiltins maps each standard-library builtin elps has removed to the
// migration advice reported for it.  Add a row when a stdlib export is
// removed, so a program that still names it gets a pointed diagnostic rather
// than only a runtime unbound-symbol error.
var removedBuiltins = map[string]string{
	"time:utc-now": "removed because the standard library does not read the wall clock (elps#757); " +
		"use a timestamp the host supplies (substrate: cc:now or utils:now)",
	"time:time-elapsed": "removed because it read the wall clock (elps#757); " +
		"compute (time:time-from start end) with a host-supplied end time",
	"time:sleep": "removed because its timing is non-deterministic (elps#757); " +
		"a host that needs a sleep registers libtime.BuiltinSleep in its own package",
}

// AnalyzerRemovedBuiltin reports references to standard-library builtins
// that elps has removed (removedBuiltins), naming the replacement.
//
// It is structural: a qualified reference (time:utc-now) is reported wherever
// it appears outside a quasiquote template, quoted or not, and an unqualified
// one is reported in call position when the file contains a top-level
// (use-package 'time) or (in-package 'time), unless the file defines that
// name itself, the file use-packages another package (other than lisp and
// user) that could supply the same short name, or the semantic info names a
// host symbol of that name from another package.  It cannot see a name built at runtime, produced by a macro,
// inside a quasiquote template, or imported into a package by another file.
var AnalyzerRemovedBuiltin = &Analyzer{
	Name:     "removed-builtin",
	Severity: SeverityError,
	Doc:      "Report references to standard-library builtins that elps has removed, naming the replacement.\n\nCovers time:utc-now, time:time-elapsed and time:sleep (elps#757). Qualified references are reported anywhere outside a quasiquote template; unqualified calls are reported when the file uses or is in the time package, does not define the name itself, uses no other package that could supply it, and no host symbol of that name comes from another package. Names built at runtime or produced by macros are not seen.",
	Run: func(pass *Pass) error {
		// Packages whose removed names this file can reach unqualified.
		unqualified := map[string]bool{}
		// Other packages this file imports; any of them may export the same
		// short name, so an unqualified match is ambiguous.
		imported := map[string]bool{}
		for _, top := range pass.Exprs {
			head := HeadSymbol(top)
			if (head == "use-package" || head == "in-package" ||
				head == "lisp:use-package" || head == "lisp:in-package") && ArgCount(top) >= 1 {
				if name := packageNameArg(top.Cells[1]); name != "" {
					unqualified[name] = true
					if head == "use-package" || head == "lisp:use-package" {
						imported[name] = true
					}
				}
			}
		}
		// suppliedElsewhere reports whether the short name of pkg:short may
		// resolve to another package: another use-package in the file, or a
		// host symbol of that name from a different package.
		suppliedElsewhere := func(pkg, short string) bool {
			for other := range imported {
				if other != pkg && other != "lisp" && other != lisp.DefaultUserPackage {
					return true
				}
			}
			if pass.Semantics != nil {
				if index := pass.Semantics.GlobalIndex; index != nil {
					for ext := range index.Named(short) {
						if ext.Package != pkg {
							return true
						}
					}
					return false
				}
				for _, ext := range pass.Semantics.ExtraGlobals {
					if ext.Name == short && ext.Package != pkg {
						return true
					}
				}
			}
			return false
		}
		defined := UserDefined(pass.Exprs)
		Walk(pass.Exprs, func(node, parent *lisp.LVal, depth int) {
			if node == nil || node.Type != lisp.LSymbol {
				return
			}
			name := node.Str
			if _, ok := removedBuiltins[name]; !ok {
				if len(unqualified) == 0 || defined[name] || parent == nil ||
					parent.Type != lisp.LSExpr || len(parent.Cells) == 0 || parent.Cells[0] != node {
					return
				}
				found := false
				for pkg := range unqualified {
					if _, ok := removedBuiltins[pkg+":"+name]; ok && !suppliedElsewhere(pkg, name) {
						name, found = pkg+":"+name, true
						break
					}
				}
				if !found {
					return
				}
			}
			src := SourceOf(node)
			pass.Report(Diagnostic{
				Message: fmt.Sprintf("'%s' is %s", name, removedBuiltins[name]),
				Pos:     posFromSource(astutil.SourceLoc(src)),
				EndPos:  endPosFromNode(src),
			})
		})
		return nil
	},
}

// storingCalls are the calls whose function argument outlives the loop
// turn: the value is bound, stored in a container, or returned inside one.
var storingCalls = map[string]bool{
	"set": true, "set!": true, "append!": true, "append": true, "assoc!": true,
	"assoc": true, "cons": true, "list": true, "vector": true, "concat": true,
	"sorted-map": true, "insert-index": true, "insert-sorted": true,
}

// AnalyzerLoopVariableCapture warns when a closure created in a dotimes
// body captures the loop variable and is stored.  dotimes reuses one
// binding for every turn (docs/lang.md, "dotimes and captured loop
// variables"), so every stored closure sees the variable's final value.
//
// It reads the analysis package's scope resolution (the same resolver the
// LSP and the semantic checks use, with the macro expander when there is
// one): a reference inside the closure that resolves to the dotimes
// variable is a capture, so a closure whose own parameter or an inner let
// shadows the variable is not reported.  A closure only counts as stored
// when it is the direct argument of a storing call (set, set!, append!,
// assoc!, cons, list, ...) that no local function shadows; one passed to
// map or called on the spot runs during the turn and is fine.  Only the
// loop body is checked: the result form runs once, after the loop.
var AnalyzerLoopVariableCapture = &Analyzer{
	Name:     "loop-variable-capture",
	Severity: SeverityWarning,
	Doc:      "Warn when a closure stored from a dotimes body captures the loop variable.\n\ndotimes reuses one binding for every turn, so each stored closure sees the variable's final value, not the value of the turn that created it. Bind a fresh copy inside the body: (let ((i i)) (lambda () i)).",
	Run: func(pass *Pass) error {
		if !mentionsSymbol(pass.Exprs, "dotimes") && (pass.Semantics == nil || pass.Semantics.MacroExpander == nil) {
			return nil // no loop in the file, and no macro can make one
		}
		// Reuse the file's analysis (its workspace config, custom
		// definition forms and macro expansion); without one, analyze
		// the file alone.  A closure a macro synthesizes is resolved
		// but has no place in the source tree, so it is not checked.
		sem := pass.Semantics
		if sem == nil {
			sem = analysis.Analyze(pass.Exprs, nil)
		}
		reportLoopCaptures(pass, sem)
		return nil
	},
}

// packageNameArg returns the package name a use-package/in-package
// argument spells: a quoted symbol, a bare symbol or a string.
func packageNameArg(v *lisp.LVal) string {
	if v == nil {
		return ""
	}
	if v.Type == lisp.LSymbol || v.Type == lisp.LString {
		return v.Str
	}
	if v.Type == lisp.LSExpr && len(v.Cells) == 2 && v.Cells[0].Type == lisp.LSymbol &&
		(v.Cells[0].Str == "quote" || v.Cells[0].Str == "lisp:quote") &&
		v.Cells[1].Type == lisp.LSymbol {
		return v.Cells[1].Str
	}
	return ""
}

func reportLoopCaptures(pass *Pass, sem *analysis.Result) {
	passFile := analysis.NormalizePath(pass.Filename)
	refAt := make(map[*lisp.LVal]*analysis.Reference, len(sem.References))
	for _, r := range sem.References {
		if r.Node != nil {
			refAt[r.Node] = r
		}
	}
	var visit func(s *analysis.Scope)
	visit = func(s *analysis.Scope) {
		if s.Kind == analysis.ScopeDotimes && s.Node != nil && len(s.Node.Cells) > 2 {
			checkLoop(pass, sem, loopCheck{loop: s, refAt: refAt, passFile: passFile})
		}
		for _, c := range s.Children {
			visit(c)
		}
	}
	visit(sem.RootScope)
}

// loopCheck holds the loop, reference index and source path.
type loopCheck struct {
	// loop is the loop scope.
	loop *analysis.Scope
	// refAt indexes references by node.
	refAt map[*lisp.LVal]*analysis.Reference
	// passFile is the analyzed file path.
	passFile string
}

func checkLoop(pass *Pass, sem *analysis.Result, opts loopCheck) {
	loop, refAt, passFile := opts.loop, opts.refAt, opts.passFile

	// The loop variable is the first name of the control list; other
	// names defined in the loop scope (a deftype in the body) are not it.
	ctrl := loop.Node.Cells[1]
	if ctrl.Type != lisp.LSExpr || len(ctrl.Cells) == 0 || ctrl.Cells[0].Type != lisp.LSymbol {
		return
	}
	loopVar := loop.Symbols[ctrl.Cells[0].Str]
	if loopVar == nil {
		return
	}
	// parent maps each node of the loop body to the list holding it.
	parent := make(map[*lisp.LVal]*lisp.LVal)
	inBody := make(map[*lisp.LVal]bool)
	var link func(v *lisp.LVal)
	link = func(v *lisp.LVal) {
		if inBody[v] {
			return
		}
		inBody[v] = true
		for _, c := range v.Cells {
			if c != nil && !inBody[c] {
				parent[c] = v
				link(c)
			}
		}
	}
	for _, body := range loop.Node.Cells[2:] {
		link(body)
	}
	var visit func(s *analysis.Scope)
	visit = func(s *analysis.Scope) {
		for _, c := range s.Children {
			if c.Kind == analysis.ScopeLambda && inBody[c.Node] && storedClosure(c.Node, parent, refAt) {
				if r := firstCapture(c.Node, loopVar, refAt); r != nil {
					if src, ok := r.Node.Source(); ok && analysis.NormalizePath(src.File) == passFile {
						pass.Report(Diagnostic{
							Message: "closure captures dotimes variable " + loopVar.Name + ", which the loop reuses",
							Pos:     posFromSource(astutil.SourceLoc(r.Node)),
							EndPos:  endPosFromNode(r.Node),
							Notes: []string{
								"every stored closure sees the variable's final value, not this turn's",
								"bind a fresh copy inside the body: (let ((" + loopVar.Name + " " + loopVar.Name + ")) ...)",
							},
						})
					}
				}
				continue // one report per closure; nested closures are inside it
			}
			visit(c)
		}
	}
	visit(loop)
}

// storedClosure reports whether the lambda (or expr) form fn is the direct
// argument of a storing call whose head is not a local binding.
func storedClosure(fn *lisp.LVal, parent map[*lisp.LVal]*lisp.LVal, refAt map[*lisp.LVal]*analysis.Reference) bool {
	call := parent[fn]
	if call == nil || len(call.Cells) == 0 || call.Cells[0] == fn || call.IsQuoted() {
		return false
	}
	head := call.Cells[0]
	if !storingCalls[strings.TrimPrefix(HeadSymbol(call), lisp.DefaultLangPackage+":")] {
		return false
	}
	if r := refAt[head]; r != nil && r.Symbol != nil && r.Symbol.Scope != nil && r.Symbol.Scope.Kind != analysis.ScopeGlobal {
		return false // a local function shadows the builtin
	}
	return true
}

// firstCapture returns the first reference inside fn that resolves to v.
func firstCapture(fn *lisp.LVal, v *analysis.Symbol, refAt map[*lisp.LVal]*analysis.Reference) *analysis.Reference {
	// A symbol in a quasiquote template is data; only its holes are code.
	roles := astutil.ClassifyNodes(fn)
	var found *analysis.Reference
	seen := make(map[*lisp.LVal]bool)
	var walk func(n *lisp.LVal)
	walk = func(n *lisp.LVal) {
		if found != nil || n == nil || seen[n] {
			return
		}
		seen[n] = true
		if r := refAt[n]; r != nil && r.Symbol == v && roles.Role(n) != astutil.RoleData {
			found = r
			return
		}
		for _, c := range n.Cells {
			walk(c)
		}
	}
	walk(fn)
	return found
}

// mentionsSymbol reports whether any symbol in exprs is spelled name, bare
// or lisp-qualified.
func mentionsSymbol(exprs []*lisp.LVal, name string) bool {
	return astutil.MentionsSymbol(exprs, func(sym string) bool {
		return strings.TrimPrefix(sym, lisp.DefaultLangPackage+":") == name
	})
}

// AnalyzerHandlerOrder reports a handler-bind binding that follows a binding
// for one of its ancestors, or for its own type (luthersystems/elps#831).
// handler-bind runs the most specific matching binding, so a binding after
// an ancestor's runs for its conditions; before #831 the first match in
// source order ran and the later binding was dead code.  It knows elps's
// built-in parents and the define-condition calls in the same file whose
// arguments are literals.  It cannot see a parent defined in another file, by
// Go code, or by a computed define-condition call.
var AnalyzerHandlerOrder = &Analyzer{
	Name:     "handler-order",
	Severity: SeverityWarning,
	Doc:      "Warn when a handler-bind binding follows a binding for one of its ancestors, or for its own type.\n\nhandler-bind runs the most specific matching binding: the one for the raised condition, else the one for its nearest ancestor, with the catch-all `condition` last. Before luthersystems/elps#831 it ran the first match in source order, so a binding written after `condition`, or after a parent such as `error` (the parent of the built-in argument-error, match-error and record-error), never ran; it now runs for its conditions. A second binding for the same type still never runs. List the most specific binding first so the code reads as it runs.",
	Run: func(pass *Pass) error {
		rt := &lisp.Runtime{}
		WalkSExprs(pass.Exprs, func(sexpr *lisp.LVal, depth int) {
			if langHead(sexpr) != "define-condition" || ArgCount(sexpr) != 2 {
				return
			}
			child, parent := conditionLiteral(sexpr.Cells[1]), conditionLiteral(sexpr.Cells[2])
			if child != "" && parent != "" {
				_ = rt.DefineCondition(child, parent) // a refused definition is the runtime's error
			}
		})
		WalkSExprs(pass.Exprs, func(sexpr *lisp.LVal, depth int) {
			if langHead(sexpr) != "handler-bind" || ArgCount(sexpr) < 1 {
				return
			}
			binds := sexpr.Cells[1]
			if binds.Type != lisp.LSExpr {
				return
			}
			var seen []string
			for _, bind := range binds.Cells {
				if bind.Type != lisp.LSExpr || len(bind.Cells) == 0 || bind.Cells[0].Type != lisp.LSymbol {
					continue
				}
				typ := bind.Cells[0].Str
				for _, prev := range seen {
					var msg string
					switch {
					case prev == typ:
						msg = fmt.Sprintf("handler for %s never runs: an earlier binding handles %s", typ, typ)
					case prev == lisp.CondCatchAll && typ == lisp.CondInternalPanic:
						// condition never catches a recovered panic, so an
						// internal-panic binding has always run.
						continue
					case prev == lisp.CondCatchAll || rt.ConditionIsA(typ, prev):
						msg = fmt.Sprintf("handler for %s follows a handler for its ancestor %s;"+
							" the most specific handler runs, so this one runs for %s", typ, prev, typ)
					default:
						continue
					}
					src := SourceOf(bind)
					pass.Report(Diagnostic{
						Message: msg,
						Pos:     posFromSource(astutil.SourceLoc(src)),
						EndPos:  endPosFromNode(src),
						Notes: []string{
							"before luthersystems/elps#831 the first matching binding in source order ran",
							"list the most specific binding first",
						},
					})
					break
				}
				seen = append(seen, typ)
			}
		})
		return nil
	},
}

// conditionLiteral returns the condition a define-condition argument names
// when it is a literal: a quoted symbol or a string.  Otherwise it returns "".
// langHead returns the head symbol of sexpr without a lisp: qualifier, so
// lisp:handler-bind reads as handler-bind.
func langHead(sexpr *lisp.LVal) string {
	return strings.TrimPrefix(HeadSymbol(sexpr), lisp.DefaultLangPackage+":")
}

func conditionLiteral(v *lisp.LVal) string {
	switch {
	case v.Type == lisp.LString:
		return v.Str
	case v.Type == lisp.LSymbol && v.IsQuoted():
		return v.Str
	case v.Type == lisp.LSExpr && len(v.Cells) == 2 && v.Cells[0].IsSymbol("quote") && v.Cells[1].Type == lisp.LSymbol:
		return v.Cells[1].Str
	}
	return ""
}
