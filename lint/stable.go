package lint

import (
	"fmt"
	"strings"

	"github.com/luthersystems/elps/astutil"
	"github.com/luthersystems/elps/lisp"
)

// The two stable checks look inside the function a (stable f) form marks.
// A stable function promises that a call changes nothing that outlives it,
// so a host may call it once and reuse the answer (lisp/stable.go).  The
// runtime enforces the first half of the promise: inside LEnv.CallStable,
// a call to a builtin whose effect class is not Stable raises impure-call.
// That error comes only when the code runs, perhaps on a rare path, so
// stable-mutation reports the same refusals from the source.  The runtime
// cannot see the second hazard at all: a stable function that reads a
// global the program later changes gives a cached answer that is out of
// date, and stable-mutable-global reports it.
//
// Both resolve the marked function as comparator-mutation resolves a
// comparator: an inline lambda, or a symbol naming a defun of the same file,
// one hop.  A function the marked one calls is not followed; the runtime
// check still covers it.

// AnalyzerStableMutation reports a call, inside a function passed to
// stable, to a builtin of package lisp that a stable call refuses.
var AnalyzerStableMutation = &Analyzer{
	Name:     "stable-mutation",
	Severity: SeverityError,
	Doc: "Report a call that a stable function would be refused at run time.\n\n" +
		"(stable f) promises that a call to f changes nothing that outlives it, and " +
		"a host that calls f through LEnv.CallStable refuses each call to a builtin " +
		"whose effect class is not stable: the mutators (assoc!, dissoc!, append!, " +
		"append-bytes!, set!, stable-sort) and the global writers (set, defun, " +
		"defconst, gensym and the like). The refusal is an impure-call error when " +
		"the code runs; this check reports it from the source. Mutating a value the " +
		"function made itself is refused too: copy, then change the copy with the " +
		"non-mutating form (assoc, dissoc, append).\n\n" +
		"The marked function is an inline lambda or a symbol naming a defun of the " +
		"same file. The check looks at that body only; a function it calls is " +
		"checked at run time. Builtins of other packages are not known here.",
	Run: func(pass *Pass) error {
		run := newMutationRun(pass)
		seen := make(map[*lisp.LVal]bool)
		forEachStableBody(run, func(cb *callback) {
			walkEvaluatedSExprs(cb.body, func(sexpr *lisp.LVal) {
				if seen[sexpr] {
					return
				}
				seen[sexpr] = true
				name := mutationHead(sexpr)
				if name == "" || strings.Contains(name, ":") {
					return
				}
				e, ok := lisp.LangEffect(name)
				what := e.String()
				switch {
				case name == "gensym":
					// Checked: allowed only while a macro expands, and a
					// stable body's own call is not an expansion.
					what = "takes a name from the symbol counter"
				case !ok || e.Stable():
					return
				}
				src := SourceOf(sexpr)
				run.report(Diagnostic{
					Message: fmt.Sprintf("%s %s, so a stable function may not call it", name, what),
					Pos:     posFromSource(astutil.SourceLoc(src)),
					EndPos:  endPosFromNode(src),
					Notes: []string{"a stable call raises impure-call here; " +
						"build a new value (assoc, dissoc, append, a let binding) instead of changing one"},
				})
			})
		})
		return nil
	},
}

// AnalyzerStableMutableGlobal reports a read, inside a function passed to
// stable, of a global the file changes after it defines it.
var AnalyzerStableMutableGlobal = &Analyzer{
	Name:     "stable-mutable-global",
	Severity: SeverityWarning,
	Doc: "Warn when a stable function reads a global that the file changes.\n\n" +
		"A host may call a stable function once and reuse the answer, for example " +
		"in a cache that lasts a transaction. The cache knows what the ledger did, " +
		"not what Lisp globals did: if the function reads a global that the program " +
		"later changes with set! (or with set, inside a function or a second time), " +
		"the reused answer is out of date. Pass the value as an argument instead, so " +
		"it is part of the cache key, or do not mark the function stable.\n\n" +
		"A global is a name the file binds with a top-level (set 'name ...). The " +
		"check is syntactic: a local of the same name that shadows the global is " +
		"not told apart. The marked function is an inline lambda or a symbol naming " +
		"a defun of the same file, one hop.",
	Run: func(pass *Pass) error {
		changed := changedGlobals(pass.Exprs)
		if len(changed) == 0 {
			return nil
		}
		run := newMutationRun(pass)
		seen := make(map[*lisp.LVal]bool)
		forEachStableBody(run, func(cb *callback) {
			local := make(map[string]bool, len(cb.params))
			for _, p := range cb.params {
				local[p] = true
			}
			Walk(cb.body, func(node, _ *lisp.LVal, _ int) {
				if node.Type != lisp.LSymbol || node.IsQuoted() || seen[node] {
					return
				}
				name := unqualifiedLispName(node.Str)
				if !changed[name] || local[name] {
					return
				}
				seen[node] = true
				src := SourceOf(node)
				run.report(Diagnostic{
					Message: fmt.Sprintf("stable function reads global %s, which this file changes", name),
					Pos:     posFromSource(astutil.SourceLoc(src)),
					EndPos:  endPosFromNode(src),
					Notes: []string{"a host may reuse an answer computed before the change; " +
						"pass the value as an argument so it is part of the cache key"},
				})
			})
		})
		return nil
	},
}

// forEachStableBody calls fn with the function of each (stable f) form the
// program evaluates, when f resolves to a body.
func forEachStableBody(run *mutationRun, fn func(cb *callback)) {
	walkEvaluatedSExprs(run.pass.Exprs, func(sexpr *lisp.LVal) {
		if mutationHead(sexpr) != "stable" || len(sexpr.Cells) < 2 {
			return
		}
		if cb := run.resolveCallback(sexpr.Cells[1]); cb != nil {
			fn(cb)
		}
	})
}

// changedGlobals returns the names the file binds with a top-level set and
// also changes: with set! anywhere, or with set inside another form or a
// second time at the top level.
func changedGlobals(exprs []*lisp.LVal) map[string]bool {
	defined := make(map[string]int)
	top := make(map[*lisp.LVal]bool, len(exprs))
	for _, e := range exprs {
		top[e] = true
		if mutationHead(e) == "set" {
			if name := setTarget(e); name != "" {
				defined[name]++
			}
		}
	}
	changed := make(map[string]bool)
	for name, n := range defined {
		if n > 1 {
			changed[name] = true
		}
	}
	walkEvaluatedSExprs(exprs, func(sexpr *lisp.LVal) {
		switch mutationHead(sexpr) {
		case "set!":
			if len(sexpr.Cells) > 1 && sexpr.Cells[1].Type == lisp.LSymbol {
				if name := unqualifiedLispName(sexpr.Cells[1].Str); defined[name] > 0 {
					changed[name] = true
				}
			}
		case "set":
			if name := setTarget(sexpr); !top[sexpr] && defined[name] > 0 {
				changed[name] = true
			}
		}
	})
	return changed
}

// setTarget returns the name (set 'name value) binds, or "".
func setTarget(sexpr *lisp.LVal) string {
	if len(sexpr.Cells) < 2 {
		return ""
	}
	arg := sexpr.Cells[1]
	switch {
	case arg.Type == lisp.LSymbol:
		return unqualifiedLispName(arg.Str)
	case arg.Type == lisp.LSExpr && arg.IsQuoted() && len(arg.Cells) > 0 && arg.Cells[0].Type == lisp.LSymbol:
		return unqualifiedLispName(arg.Cells[0].Str)
	}
	return ""
}
