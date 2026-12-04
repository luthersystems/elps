// Copyright © 2026 The ELPS authors

package lint

import (
	"github.com/luthersystems/elps/astutil"
	"github.com/luthersystems/elps/internal/codewalk"
	"github.com/luthersystems/elps/lisp"
)

// AnalyzerNestedDefun reports a defun, defmacro or deftype inside a function
// body.
//
// A defun defines a global of the current package however deep it sits, so a
// nested one rebinds that global each time the outer function runs.  The
// code reads like a local helper but is not: two calls share the binding, a
// recursive or concurrent caller can see the other's helper, and the name
// leaks into the package.  It also costs: a host that shares loaded packages
// between VMs, as substrate does, must give the VM private copies of the
// package's tables before the first new binding, so a nested defun in
// request code once copied a whole package on every request (10% of the CPU
// of a write request in a production program).
var AnalyzerNestedDefun = &Analyzer{
	Name:     "nested-defun",
	Severity: SeverityWarning,
	Doc: "Report a defun, defmacro or deftype inside a function body.\n\n" +
		"A defun defines a package global wherever it is written, so one inside a " +
		"defun, lambda, or flet or labels function rebinds the global each time the " +
		"outer function runs. The helper is not local: every call shares it and the " +
		"name leaks into the package. Bind a local function with flet or labels, or " +
		"a lambda in a let, or move the definition to the top level. A definition " +
		"in a top-level let, progn, when or test body runs once, at load or when the " +
		"test runs, and is not reported. A definition in the arguments of a macro " +
		"call is not reported, since the lint does not know when the macro runs them.",
	Run: func(pass *Pass) error {
		for _, expr := range pass.Exprs {
			walkNestedDefuns(pass, expr)
		}
		return nil
	},
}

// walkNestedDefuns reports each global definition in expr that sits inside a
// function body.  The code walker marks a function body (defun, defmacro,
// lambda, one flet, labels or macrolet binding) with a Function enter event
// and reports the global a definition binds with a WalkDefine event, which
// comes before the definition's own body is entered, so an outer defun's
// define is never inside its own frame.
func walkNestedDefuns(pass *Pass, expr *lisp.LVal) {
	type frame struct {
		op    string
		depth int
	}
	var frames []frame
	w := codewalk.Walker{Visit: func(n *codewalk.Node) bool {
		for len(frames) > 0 && frames[len(frames)-1].depth >= n.Depth {
			frames = frames[:len(frames)-1]
		}
		switch n.Event {
		case lisp.WalkEnter:
			if n.Function {
				op := n.Op
				if op == "" {
					op = HeadSymbol(n.Node)
				}
				frames = append(frames, frame{op: op, depth: n.Depth})
			}
		case lisp.WalkDefine:
			if len(frames) == 0 || !nestedDefiner(n.Op) || n.Owner == nil {
				break
			}
			outer := frames[len(frames)-1].op
			if outer == "" {
				outer = "a function"
			}
			pass.Report(Diagnostic{
				Message: n.Op + " " + n.Node.Str + " inside " + outer + " rebinds the package global " +
					n.Node.Str + " each time the outer function runs",
				Pos:    posFromSource(astutil.SourceLoc(n.Owner)),
				EndPos: endPosFromNode(n.Owner),
				Notes: []string{"bind a local function with flet or labels, or a lambda in a let, " +
					"or move the " + n.Op + " to the top level"},
			})
		default:
		}
		// Quoted data and quasiquote templates define nothing.
		return n.Event != lisp.WalkForm || n.Op != "quasiquote"
	}}
	w.Walk(expr)
}

// nestedDefiner reports whether a WalkDefine op binds a package global.
func nestedDefiner(op string) bool {
	switch op {
	case "defun", "defmacro", "deftype":
		return true
	}
	return false
}
