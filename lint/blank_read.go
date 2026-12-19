// Copyright © 2026 The ELPS authors

package lint

import (
	"strings"

	"github.com/luthersystems/elps/astutil"
	"github.com/luthersystems/elps/internal/codewalk"
	"github.com/luthersystems/elps/internal/lambdalist"
	"github.com/luthersystems/elps/lisp"
)

// AnalyzerBlankRead reports a read of the blank name _.
//
// The runtime treats _ as Go treats its blank identifier: a lambda list may
// repeat it, it binds nothing, and reading it is an error.  Before that rule
// a single _ was an ordinary name, so code such as
// (lambda (c &rest _) (car _)) ran and now fails when it reads _.  This
// check finds such reads before the program runs, which is the migration
// path for code written against the old rule.
var AnalyzerBlankRead = &Analyzer{
	Name:     "blank-read",
	Severity: SeverityError,
	Doc: "Report a read of the blank name _.\n\n" +
		"_ binds nothing, like Go's blank identifier: a lambda list may repeat it, as in " +
		"(lambda (_ _ id) id), and reading it is an error at run time. Give the argument " +
		"or variable a name to read it. The check does not expand macros: the arguments " +
		"of a user macro call are checked as code, so a macro that treats _ as data can " +
		"be reported; suppress that line with ; nolint:blank-read. In a form whose head " +
		"starts with def, such as (defun-traced f (c _) ...), the list semantic analysis " +
		"reads as formals is not reported.",
	Run: func(pass *Pass) error {
		// Visit rather than Reference: Reference also receives set!
		// targets, and (set! _ v) is legal; it discards v, as _ = v does.
		//
		// The formals of a user definer macro are skipped (definerFormals):
		// the lint cannot expand (defun-traced f (c _) ...), so the walker
		// sees its formals as a call form.
		var heads map[*lisp.LVal]bool
		w := codewalk.Walker{
			Visit: func(n *codewalk.Node) bool {
				sym := n.Node
				if n.Event == lisp.WalkForm {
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
					Notes:   []string{"give the argument or variable a name, such as rest or ignored, to read it"},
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
// cells whose head starts with def; empty formals () after a name; else
// the first list before the last cell whose cells are all symbols.  The
// built-in def forms are excluded: the walker binds their formals itself, and
// their bodies (and defconst's value, luthersystems/elps#977) are code.  It also treats a form headed by _ as
// formals, because calling _ is not a real pattern while an unexpanded
// macro's formals list can start with _.  The built-in definers bind their
// formals.
func definerFormals(form *lisp.LVal) *lisp.LVal {
	if form.Type != lisp.LSExpr || form.IsQuoted() || len(form.Cells) == 0 || form.Cells[0].Type != lisp.LSymbol {
		return nil
	}
	head := form.Cells[0].Str
	if head == lambdalist.Blank {
		return form
	}
	if len(form.Cells) < 4 || !strings.HasPrefix(head, "def") || builtinDefiner(head) {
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

// builtinDefiner reports whether head is a def form the language defines,
// whose formals the code walker already binds.
func builtinDefiner(head string) bool {
	switch strings.TrimPrefix(head, "lisp:") {
	case "defun", "defmacro", "defconst", "deftype":
		return true
	}
	return false
}
