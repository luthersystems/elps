// Copyright © 2026 The ELPS authors

package lint

import (
	"strings"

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
		"defun, lambda, flet or labels function, or benchmark body rebinds the global " +
		"each time that body runs. The helper is not local: every call shares it and " +
		"the name leaks into the package. Bind a local function with flet or labels, " +
		"or a lambda in a let, or move the definition to the top level. A definition " +
		"in a top-level let, progn, when or test body runs once, at load or when the " +
		"test runs, and is not reported. Nor is one in the arguments of a top-level " +
		"macro call: the lint does not expand macros, so it does not know whether " +
		"the macro puts them in a function. Inside a function body, a macro call's " +
		"arguments are treated as code and checked.",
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
	report := func(op, name string, owner *lisp.LVal) {
		outer := frames[len(frames)-1].op
		if outer == "" {
			outer = "a function"
		}
		pass.Report(Diagnostic{
			Message: op + " " + name + " inside " + outer + " rebinds the package global " +
				name + " each time the outer function runs",
			Pos:    posFromSource(astutil.SourceLoc(owner)),
			EndPos: endPosFromNode(owner),
			Notes: []string{"bind a local function with flet or labels, or a lambda in a let, " +
				"or move the " + op + " to the top level"},
		})
	}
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
			if len(frames) > 0 && nestedDefiner(n.Op) && n.Owner != nil {
				report(n.Op, n.Node.Str, n.Owner)
			}
		case lisp.WalkForm:
			head := HeadSymbol(n.Node)
			// The walker gives a qualified lisp:defun no special form, so
			// it emits no WalkDefine for it; it is the same definition.
			if op, ok := strings.CutPrefix(head, "lisp:"); ok && len(frames) > 0 && nestedDefiner(op) &&
				len(n.Node.Cells) > 1 && n.Node.Cells[1].Type == lisp.LSymbol {
				report(op, n.Node.Cells[1].Str, n.Node)
			}
			// A benchmark body is not a function, but the runner calls it
			// many times (benchmark-simple wraps it in dotimes), so a
			// definition in it is rebound on every iteration, as in a
			// function body.  A test body runs once and is not a frame.
			switch head {
			case "benchmark", "benchmark-simple", "testing:benchmark", "testing:benchmark-simple":
				frames = append(frames, frame{op: head, depth: n.Depth})
			}
		default:
		}
		// Keep walking quasiquote templates: the walker reports only their
		// unquote holes, which run as code each time the template is built.
		return true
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
