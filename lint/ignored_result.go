// Copyright © 2026 The ELPS authors

package lint

import (
	"fmt"
	"strings"
	"sync"

	"github.com/luthersystems/elps/analysis"
	"github.com/luthersystems/elps/astutil"
	"github.com/luthersystems/elps/internal/codewalk"
	"github.com/luthersystems/elps/lisp"
)

// AnalyzerIgnoredResult reports a call of a pure builtin whose result the
// program throws away.
//
// A pure builtin does nothing but compute its result, so such a call has no
// effect.  It is nearly always a mistake about which form changes a value:
// (assoc m "k" 1) as a statement reads like an update and leaves m as it
// was.  Nothing fails at run time.  The effect classes the stable guard
// needs (lisp.LangEffect) already say which builtins are pure, so the check
// reads them there and a builtin added later is covered when it is classed.
var AnalyzerIgnoredResult = &Analyzer{
	Name:     "ignored-result",
	Severity: SeverityWarning,
	Doc: "Warn when the result of a pure builtin is thrown away.\n\n" +
		"assoc, append, concat, get, + and the like change nothing: they return a new " +
		"value. A call of one that is not the last form of a body does nothing. Use the " +
		"result, or the mutating form (assoc!, append!) when the value should change in " +
		"place.\n\n" +
		"The check follows the bodies of defun, lambda, let, progn, when, unless, if, " +
		"cond, while and dotimes. It does not report builtins that run a function they " +
		"are given (map, foldl, funcall), since that function may have effects, nor the " +
		"to-* conversions, which programs call for the error a bad value raises. It " +
		"does not look at top-level forms, or anywhere inside ignore-errors, try, " +
		"handler-bind or a benchmark. A name the file or its package defines is not the " +
		"builtin; names from other files need --workspace.",
	Run: func(pass *Pass) error {
		// Most files have no finding, so a walk that allocates nothing and
		// knows no scopes looks for a candidate first.  The scope-aware
		// walk costs allocations on every form.
		found := false
		for _, e := range pass.Exprs {
			if mayIgnoreResult(e, false) {
				found = true
				break
			}
		}
		if !found {
			return nil
		}
		own, macro := programNames(pass)
		ignored := make(map[*lisp.LVal]bool)
		walkScoped(pass.Exprs, nil, nil, func(n *codewalk.Node, local bool, _ *lexScope) bool {
			if n.Event != lisp.WalkForm {
				return true
			}
			// A macro may use its arguments as data, or bind names around
			// them: a when inside (query (when a b)) need not be the core
			// form.  A def-like macro is followed, since its arguments are
			// a body.
			head := HeadSymbol(n.Node)
			if macro(head) && !defLike(head) {
				return false
			}
			if local {
				return true
			}
			if ignoresOnPurpose(n.Node) || bindsUnseen(n.Node) {
				return false
			}
			// Node.Op names only the forms that open a scope, so if and
			// when are known by their head.  The walk visits a form before
			// its arguments, so a form is marked by the time it is reached.
			// A program's own when may use every value it is given.
			name := mutationHead(n.Node)
			// lisp:when is always the core form.
			if !strings.HasPrefix(head, "lisp:") && own(name) {
				return true
			}
			eachChild(n.Node, name, ignored[n.Node], func(c *lisp.LVal, unused bool) bool {
				if unused && c.Type == lisp.LSExpr {
					ignored[c] = true
				}
				return true
			})
			if !ignored[n.Node] || !resultOnly(name, n.Node) {
				return true
			}
			src := SourceOf(n.Node)
			d := Diagnostic{
				Message: fmt.Sprintf("result of %s is ignored, so this call does nothing", name),
				Pos:     posFromSource(astutil.SourceLoc(src)),
				EndPos:  endPosFromNode(src),
				Notes:   []string{name + " returns a new value and changes nothing; use the result or remove the call"},
			}
			if m := name + "!"; mutatingBuiltins[m] != 0 && !appendsList(name, n.Node) {
				d.Notes = []string{name + " returns a changed copy; use the result, or " + m + " to change the value in place"}
			}
			if hasCallArgument(n.Node) {
				// The calls inside still run, so "remove the call" would
				// be bad advice.
				d.Message = fmt.Sprintf("result of %s is ignored, so only the calls in its arguments can do anything", name)
				d.Notes = []string{"use the result, or keep only the calls that have an effect"}
			}
			pass.Report(d)
			return true
		})
		return nil
	},
}

// runsCallersCode names the pure builtins whose call can still do
// something.  Their class says that they do nothing themselves; the
// function or form they are given may, or they raise an error on purpose.
var runsCallersCode = map[string]bool{
	"funcall": true, "apply": true, "unpack": true, "eval": true,
	"map": true, "foldl": true, "foldr": true, "select": true, "reject": true,
	"all?": true, "any?": true, "insert-sorted": true, "search-sorted": true,
	"new":         true, // runs the type's constructor
	"macroexpand": true, "macroexpand-1": true, "macroexpand-all": true, "macroexpand-all-lowered": true,
	"error": true, "rethrow": true,
	// Called for the error a value that does not convert raises.
	"to-int": true, "to-float": true, "to-string": true, "to-bytes": true,
}

// ignoresOnPurpose reports whether v is a form whose body may compute a
// value for something other than the value.  A benchmark times it.  A form
// that catches errors may want the error: in
// (ignore-errors (let ((n 9)) (nth m n) true)) the nth decides the result.
// How deep the call is does not matter, so the check skips all of v.
func ignoresOnPurpose(v *lisp.LVal) bool {
	switch mutationHead(v) {
	case "benchmark", "benchmark-simple", "testing:benchmark", "testing:benchmark-simple",
		"ignore-errors", "try", "handler-bind":
		return true
	}
	return false
}

// programNames returns two functions.  own reports whether the program gives
// name a meaning of its own, so that a call of it is not the builtin.  macro
// reports whether the program defines name as a macro.
//
// The syntax of the file answers for definitions in it, with or without
// semantic analysis.  The analysis answers for other files and for packages
// use-package imports, Go ones included.  The exports of the standard
// library are always known, since an analysis may run without them.
//
// Each answer leans towards yes: a definition in any package counts, and so
// does a parameter of any def-like form.  That can miss a finding, which
// costs less than advice to delete a call that does something.
func programNames(pass *Pass) (func(name string) bool, func(name string) bool) {
	names, macros := make(map[string]bool), make(map[string]bool)
	// It reads quoted lists too, since brackets parse as one.  A name found
	// in real data only silences the check for that name.
	visit := func(form, _ *lisp.LVal, _ string, _ int) bool {
		if form.Type != lisp.LSExpr || ArgCount(form) < 1 {
			return true
		}
		head, target := HeadSymbol(form), form.Cells[1]
		op := bareName(head)
		switch {
		case op == "set", op == "set!", defLike(head), head == "s:method":
			if target.Type == lisp.LSExpr && len(target.Cells) == 2 && target.Cells[0].IsSymbol("quote") {
				target = target.Cells[1]
			}
			if target.Type == lisp.LSymbol {
				names[bareName(target.Str)] = true
				if op == "defmacro" {
					macros[bareName(target.Str)] = true
				}
			}
			switch head {
			case "set", "set!", "defconst", "deftype", "lisp:set", "lisp:set!", "lisp:defconst", "lisp:deftype":
				// What follows the name is a value.
			case "defun", "defmacro":
				// The scope walk knows the parameters.
			default:
				addParameters(form, names)
			}
		case op == "macrolet":
			for _, b := range target.Cells {
				if b.Type == lisp.LSExpr && len(b.Cells) > 0 && b.Cells[0].Type == lisp.LSymbol {
					macros[b.Cells[0].Str] = true
				}
			}
		case op == "use-package":
			for _, arg := range form.Cells[1:] {
				pkg, _ := packageLiteralArg(arg, nil, nil)
				if pkg.Str == lisp.DefaultLangPackage {
					continue // imports the builtins themselves
				}
				for _, ext := range stdlibExports()[pkg.Str] {
					names[ext.Name] = true
				}
			}
		}
		return true
	}
	for _, e := range pass.Exprs {
		codewalk.Syntax(e, codewalk.SyntaxContext{}, visit)
	}
	// resolved adds what the analysis knows of name, once per name.
	resolved := make(map[string]bool)
	resolve := func(name string) {
		if resolved[name] || pass.Semantics == nil || pass.Semantics.RootScope == nil {
			return
		}
		resolved[name] = true
		for _, sym := range pass.Semantics.RootScope.LookupAllLocal(name) {
			if sym.Package == lisp.DefaultLangPackage || sym.Package == "" && sym.Source == nil {
				continue // the builtin itself
			}
			names[name] = true
			// The standard library's macros, such as testing:assert-equal,
			// evaluate their arguments as written.
			if _, std := stdlibExports()[sym.Package]; sym.Kind == analysis.SymMacro && !std {
				macros[name] = true
			}
		}
	}
	own := func(name string) bool {
		resolve(name)
		return names[name]
	}
	macro := func(name string) bool {
		if strings.HasPrefix(name, "lisp:") {
			return false
		}
		name = bareName(name)
		resolve(name)
		return macros[name]
	}
	return own, macro
}

// defLike reports whether head names a form that defines something, by the
// usual spelling: defun, s:defmethod, or a program's own defhandler or
// def-route.  default only reads like one.
func defLike(head string) bool {
	op := bareName(head)
	return strings.HasPrefix(op, "def") && op != "default"
}

// appendsList reports whether form is an append that builds a list.  append!
// takes only a vector, so it is no replacement.
func appendsList(name string, form *lisp.LVal) bool {
	if name != "append" || len(form.Cells) < 2 {
		return false
	}
	kind, _ := quotedName(form.Cells[1])
	return kind != "vector"
}

// stdlibExports returns what each standard library package exports.  The s
// package exports its own when and not, for one.  It boots an env, so only a
// file that may have a finding and calls use-package pays for it.
var stdlibExports = sync.OnceValue(func() map[string][]analysis.ExternalSymbol {
	return analysis.ExtractPackageExports(newStdlibEnv().Runtime.Registry)
})

// addParameters adds to names the parameters of a def-like form, such as
// s:defmethod or a program's own defhandler.  The linter does not know the
// grammar of each such macro, so it takes the first list after the name that
// could be a list of parameters: symbols, or [name type] pairs.
func addParameters(form *lisp.LVal, names map[string]bool) {
	for _, c := range form.Cells[2:] {
		if c.Type != lisp.LSExpr {
			continue
		}
		var params []string
		for _, p := range c.Cells {
			if p.Type == lisp.LSExpr && len(p.Cells) > 0 {
				p = p.Cells[0]
			}
			if p.Type != lisp.LSymbol {
				return
			}
			params = append(params, p.Str)
		}
		for _, p := range params {
			names[p] = true
		}
		return
	}
}

// bareName returns name without its package: a definition of app:first is
// called as first inside app.
func bareName(name string) string {
	return name[strings.LastIndexByte(name, ':')+1:]
}

// bindsUnseen reports whether form is one of the binding forms the scope
// walk knows only without the lisp: prefix.  It reports no binding for
// lisp:defun, so a parameter would look like the builtin it hides.  The
// spelling is rare, so the check skips the form.
func bindsUnseen(form *lisp.LVal) bool {
	switch HeadSymbol(form) {
	case "lisp:defun", "lisp:defmacro", "lisp:deftype", "lisp:macrolet", "lisp:dotimes",
		"testing:test-let", "testing:test-let*":
		return true
	}
	return false
}

// hasCallArgument reports whether an argument of the call form is itself a
// call.
func hasCallArgument(form *lisp.LVal) bool {
	for _, arg := range form.Cells[1:] {
		if arg.Type == lisp.LSExpr && !arg.IsQuoted() && len(arg.Cells) > 0 {
			return true
		}
	}
	return false
}

// resultOnlyBuiltins holds the functions of package lisp whose call does
// nothing but compute its result.  Special operators and macros are absent:
// what (if ...) or (assert ...) does depends on the forms in it.
var resultOnlyBuiltins = func() map[string]bool {
	names := make(map[string]bool)
	for _, def := range lisp.DefaultBuiltins() {
		name := def.Name()
		if e, _ := lisp.LangEffect(name); e == lisp.EffectPure && !runsCallersCode[name] {
			names[name] = true
		}
	}
	return names
}()

// resultOnly reports whether the call form of the builtin name does nothing
// but return a value.
func resultOnly(name string, form *lisp.LVal) bool {
	if !resultOnlyBuiltins[name] {
		return false
	}
	switch name {
	case "list", "vector", "identity":
		// (list (f) (g)) as a statement is an old way to write progn: the
		// calls in it are the point.
		return !hasCallArgument(form)
	}
	return true
}

// ignoresChild reports whether the special form op throws away the value of
// its child at index i of n.  ignored says whether op's own value is thrown
// away, which passes on to the children whose value op returns.
func ignoresChild(op string, i, n int, ignored bool) bool {
	last := i == n-1
	switch op {
	case "progn":
		return i >= 1 && (!last || ignored)
	case "let", "let*", "flet", "labels", "macrolet", "when", "unless":
		return i >= 2 && (!last || ignored)
	case "lambda":
		return i >= 2 && !last
	case "defun", "defmacro":
		return i >= 3 && !last
	case "while", "dotimes":
		return i >= 2
	case "if":
		return i >= 2 && ignored
	}
	return false
}

// eachChild calls fn with each form directly inside form, whose head is op,
// and whether op throws its value away.  It stops when fn returns false.
//
// The clauses of a cond and the bindings of a let are lists of forms, not
// calls, so their elements count as directly inside.
func eachChild(form *lisp.LVal, op string, ignored bool, fn func(c *lisp.LVal, unused bool) bool) bool {
	for i, c := range form.Cells {
		switch {
		case op == "cond" && i > 0 && c.Type == lisp.LSExpr:
			for j, b := range c.Cells {
				if !fn(b, j >= 1 && (j != len(c.Cells)-1 || ignored)) {
					return false
				}
			}
		case i == 1 && c.Type == lisp.LSExpr && bindsFirst(op):
			functions := op == "flet" || op == "labels" || op == "macrolet"
			for _, b := range c.Cells {
				if b.Type != lisp.LSExpr {
					continue
				}
				for j, v := range b.Cells {
					// (name formals body...), as in a lambda.
					if !fn(v, functions && j >= 2 && j != len(b.Cells)-1) {
						return false
					}
				}
			}
		default:
			if !fn(c, ignoresChild(op, i, len(form.Cells), ignored)) {
				return false
			}
		}
	}
	return true
}

// bindsFirst reports whether the first argument of op is a list of bindings.
func bindsFirst(op string) bool {
	switch op {
	case "let", "let*", "flet", "labels", "macrolet":
		return true
	}
	return false
}

// mayIgnoreResult reports whether v holds a call the check could report,
// reading heads by name alone.  It reads quoted lists too: the brackets of a
// let, cond or match clause parse as one, and skipping them would hide a call
// the scope-aware walk reports.  Real data costs only that second walk.
func mayIgnoreResult(v *lisp.LVal, ignored bool) bool {
	if v == nil || v.Type != lisp.LSExpr || len(v.Cells) == 0 || ignoresOnPurpose(v) || bindsUnseen(v) {
		return false
	}
	name := mutationHead(v)
	if ignored && resultOnly(name, v) {
		return true
	}
	return !eachChild(v, name, ignored, func(c *lisp.LVal, unused bool) bool {
		return !mayIgnoreResult(c, unused)
	})
}
