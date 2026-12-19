// Copyright © 2026 The ELPS authors

package lint

import (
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
		"be reported; suppress that line with ; nolint:blank-read. A form headed by _ is " +
		"not reported, because an unexpanded definer macro such as " +
		"(defun-traced f (_ e) ...) looks like a call of _.",
	Run: func(pass *Pass) error {
		// Visit rather than Reference: Reference also receives set!
		// targets, and (set! _ v) is legal; it discards v, as _ = v does.
		//
		// A form headed by _ is skipped, with every _ in it.  Calling _ is
		// not a real pattern, while a user definer macro the lint cannot
		// expand, such as (defun-traced f (_ _ e) ...), hands its formals
		// to the walker as a call form headed by _.
		var heads map[*lisp.LVal]bool
		w := codewalk.Walker{
			Visit: func(n *codewalk.Node) bool {
				sym := n.Node
				if n.Event == lisp.WalkForm && len(sym.Cells) > 0 && sym.Cells[0].IsSymbol(lambdalist.Blank) {
					if heads == nil {
						heads = make(map[*lisp.LVal]bool)
					}
					for _, cell := range sym.Cells {
						heads[cell] = true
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
