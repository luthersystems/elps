// Copyright © 2026 The ELPS authors

package lint

import (
	"strings"

	"github.com/luthersystems/elps/astutil"
	"github.com/luthersystems/elps/internal/codewalk"
	"github.com/luthersystems/elps/internal/lambdalist"
	"github.com/luthersystems/elps/lisp"
)

// AnalyzerBlankRead warns about a read of the blank name _.
//
// The runtime treats _ as Go treats its blank identifier: a lambda list may
// repeat it, it binds nothing, and reading it is an error.  Before that rule
// a single _ was an ordinary name, so code such as
// (lambda (c &rest _) (car _)) ran and now fails when it reads _.  This
// check finds such reads before the program runs, as a migration aid.
//
// It is a warning because the runtime error is the rule and this check does
// not expand user macros.  A macro call may bind _ as a parameter in its
// arguments, and the check cannot tell that from a read.
var AnalyzerBlankRead = &Analyzer{
	Name:     "blank-read",
	Severity: SeverityWarning,
	Doc: "Warn about a read of the blank name _.\n\n" +
		"_ binds nothing, like Go's blank identifier: a lambda list may repeat it, as in " +
		"(lambda (_ _ id) id), and reading it is an error at run time. Give the argument " +
		"or variable a name to read it. The check does not expand user macros, so a _ " +
		"that a macro call binds as a parameter can be reported; suppress that line with " +
		"; nolint:blank-read. In a form whose head starts with def, such as " +
		"(defun-traced f (c _) ...), the list semantic analysis reads as formals is not " +
		"reported.",
	Run: func(pass *Pass) error {
		// heads holds the cells of definer formals (definerFormals): the
		// lint cannot expand (defun-traced f (c _) ...), so the walker sees
		// those formals as a call form.
		var heads map[*lisp.LVal]bool
		w := codewalk.Walker{
			// Visit rather than Reference: Reference also receives set!
			// targets, and (set! _ v) is legal; it discards v, as _ = v does.
			Visit: func(n *codewalk.Node) bool {
				sym := n.Node
				// Op is empty for a function or user macro call; the walker
				// binds a built-in form's formals itself.
				if n.Event == lisp.WalkForm && n.Op == "" {
					if formals := definerFormals(sym); formals != nil {
						if heads == nil {
							heads = make(map[*lisp.LVal]bool)
						}
						for _, cell := range formals.Cells {
							heads[cell] = true
						}
					}
				}
				if n.Event != lisp.WalkRef || sym.Type != lisp.LSymbol || !isBlankRead(sym.Str) || heads[sym] {
					return true
				}
				pass.Report(Diagnostic{
					Message: "cannot use _ as value: _ binds nothing",
					Pos:     posFromSource(astutil.SourceLoc(sym)),
					EndPos:  endPosFromNode(sym),
					Notes: []string{
						"give the argument or variable a name, such as rest or ignored, to read it",
						"if a macro call binds this _ as a parameter, it is not a read",
					},
				})
				return true
			},
		}
		for _, expr := range pass.Exprs {
			w.Walk(expr)
		}
		return nil
	},
}

// isBlankRead reports whether a referenced symbol reads _, unqualified or
// through a package (pkg:_), as the runtime refuses both.
func isBlankRead(name string) bool {
	if name == lambdalist.Blank {
		return true
	}
	for i := 1; i < len(name); i++ {
		if name[i] == ':' {
			return name[i+1:] == lambdalist.Blank
		}
	}
	return false
}

// definerFormals returns the list that holds formals in a form that may be
// an unexpanded definer macro, or nil.  It applies the def-prefix rule of
// semantic analysis (heuristicDefLikeFormalsIndex in analysis/analyzer.go),
// so the two agree on what a definer's formals are: a form of at least four
// cells whose head, after any package prefix, starts with def (or one of the
// standard library's bindingMacros); empty formals () after a name; else
// the first list before the last cell whose cells are all symbols.  The
// caller applies it only to calls (WalkForm with an empty Op): the walker
// binds a built-in special form's formals itself.  A method form of the
// record library is a definer too, with its formals at a fixed position.
func definerFormals(form *lisp.LVal) *lisp.LVal {
	if form.Type != lisp.LSExpr || form.IsQuoted() || len(form.Cells) == 0 || form.Cells[0].Type != lisp.LSymbol {
		return nil
	}
	if isMethodForm(form) {
		// (s:method name (_ x) body...) and (s:defmethod type name (_ x)
		// body...): the position is fixed, so a formal with a type,
		// [x int], does not hide the list as it does below.  _ is how a
		// method ignores its receiver (luthersystems/elps#1084).
		i := 2
		if strings.HasSuffix(form.Cells[0].Str, "defmethod") {
			i = 3
		}
		if len(form.Cells) > i && form.Cells[i].Type == lisp.LSExpr {
			return form.Cells[i]
		}
		return nil
	}
	head := form.Cells[0].Str
	local := head
	if i := strings.LastIndexByte(head, ':'); i >= 0 {
		local = head[i+1:]
	}
	// defconst is a built-in macro, so it reaches here as a call, and its
	// value is code (luthersystems/elps#977), as analysis also rules.
	definer := (strings.HasPrefix(local, "def") && local != "defconst") || bindingMacros[head]
	if len(form.Cells) < 4 || !definer {
		return nil
	}
	if form.Cells[1].Type == lisp.LSymbol && form.Cells[2].Type == lisp.LSExpr && len(form.Cells[2].Cells) == 0 {
		// (defun-traced f () body...): empty formals, as analysis reads
		// them, so no body form is taken for formals.
		return nil
	}
	for _, cell := range form.Cells[1 : len(form.Cells)-1] {
		if formalsLike(cell) {
			return cell
		}
	}
	return nil
}

// formalsLike reports whether v is a non-empty, unquoted list of symbols,
// as analysis's isFormalsLike does.
func formalsLike(v *lisp.LVal) bool {
	if v.Type != lisp.LSExpr || v.IsQuoted() || len(v.Cells) == 0 {
		return false
	}
	for _, cell := range v.Cells {
		if cell.Type != lisp.LSymbol {
			return false
		}
	}
	return true
}
