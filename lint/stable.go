package lint

import (
	"fmt"
	"strings"

	"github.com/luthersystems/elps/astutil"
	"github.com/luthersystems/elps/internal/codewalk"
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
		if !mentionsStable(pass.Exprs) {
			return nil
		}
		run := newMutationRun(pass)
		seen := make(map[*lisp.LVal]bool)
		forEachStableBody(run, func(cb *callback, outer *lexScope) {
			walkStableCode(cb, outer, func(n *codewalk.Node, local bool) {
				// A special form names itself in Op; a call names its
				// function in the head reference.  A name a local binding
				// of the function shadows (a formal, a let or flet name)
				// is not the builtin.
				var name string
				switch {
				case n.Event == lisp.WalkForm && n.Op != "":
					name = n.Op
				case n.Event == lisp.WalkRef && n.Head && !local:
					name = n.Node.Str
				default:
					return
				}
				if seen[n.Node] || strings.Contains(unqualifiedLispName(name), ":") {
					return
				}
				name = unqualifiedLispName(name)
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
				seen[n.Node] = true
				src := SourceOf(n.Node)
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
		"A global is a name the file binds with a top-level (set 'name ...). A local " +
		"of the same name (a formal, a let binding, a nested lambda's parameter) " +
		"shadows it and is not reported, nor is the name in quoted data. The marked " +
		"function is an inline lambda or a symbol naming a defun of the same file, " +
		"one hop.",
	Run: func(pass *Pass) error {
		if !mentionsStable(pass.Exprs) {
			return nil
		}
		changed := changedGlobals(pass.Exprs)
		if len(changed) == 0 {
			return nil
		}
		run := newMutationRun(pass)
		seen := make(map[*lisp.LVal]bool)
		forEachStableBody(run, func(cb *callback, outer *lexScope) {
			walkStableCode(cb, outer, func(n *codewalk.Node, local bool) {
				// Only an evaluated reference reads the global: quoted
				// data is a symbol, not a read, and a local binding of
				// the same name (a formal of a nested lambda, a let)
				// shadows it.
				if n.Event != lisp.WalkRef || local || n.Node.Type != lisp.LSymbol || seen[n.Node] {
					return
				}
				name := unqualifiedLispName(n.Node.Str)
				if !changed[name] {
					return
				}
				seen[n.Node] = true
				src := SourceOf(n.Node)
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

// walkStableCode walks the code of the stable function cb (walkScoped),
// with its parameters bound, inside outer: the scope an inline lambda is
// written in, whose locals it can see, or nil for a defun.  The checks used to walk raw s-expressions,
// which read a let* binding (trace (get doc "trace")) as a call of trace, a
// formal named set as a call of set, and quoted data as reads.
//
// Every nested lambda is walked, also one the function only builds and
// returns.  Whether a lambda runs inside the stable call is not decidable
// from the source: a let-bound lambda may be called, passed to map, or
// returned.  Skipping by position was tried and missed real refusals
// (a let-bound lambda passed to map) while still reporting a closure
// returned through if.  So the check reports them all, and a stable
// function that returns a closure that mutates when a caller runs it later
// takes a nolint comment, which docs/lint-checks.md describes.
func walkStableCode(cb *callback, outer *lexScope, visit func(n *codewalk.Node, local bool)) {
	walkScoped(cb.body, cb.params, outer, func(n *codewalk.Node, local bool, _ *lexScope) bool {
		visit(n, local)
		return true
	})
}

// lexScope is one lexical scope of walkScoped: the names it binds and the
// scope its code resolves names in after its own.
type lexScope struct {
	names  map[string]bool
	parent *lexScope
}

// bind records name in sc.  The map is made at the first name, because
// most scopes the walker opens (a call's let, a body) bind few or none and
// the checks run on every file.
func (sc *lexScope) bind(name string) {
	if sc.names == nil {
		sc.names = make(map[string]bool, 2)
	}
	sc.names[name] = true
}

// mentionsStable reports whether any symbol of exprs is stable, in any
// package.  Both checks need a (stable f) form, and most files have none,
// so they skip the scope-aware walks, which cost allocations on every file
// (the LintCorpus benchmark gate), with this one cheap pass over the forms.
func mentionsStable(exprs []*lisp.LVal) bool {
	return astutil.MentionsSymbol(exprs, func(name string) bool {
		return unqualifiedLispName(name) == "stable" || strings.HasSuffix(name, ":stable")
	})
}

// bound reports whether a local binding of sc or a scope it resolves in
// shadows name.
func (sc *lexScope) bound(name string) bool {
	// As in LEnv.Get, a qualified name never resolves lexically.
	if strings.IndexByte(name, ':') >= 0 {
		return false
	}
	for ; sc != nil; sc = sc.parent {
		if sc.names[name] {
			return true
		}
	}
	return false
}

// walkScoped walks forms with the source code walker, which skips quoted
// data, formals and binding lists, and calls visit for each event that is
// not about scopes, with whether a local binding shadows the event's
// symbol, and the scope the event is in.  params are bound around the
// forms, inside outer (nil for the top level).  visit's result skips a
// WalkForm's arguments, as the walker's does.
//
// The walker leaves scopes to its caller: it reports where each opens
// (WalkEnter), closes (WalkLeave) and what it binds (WalkBind).  A scope
// marked Outer is code that runs in the scope around the one being built,
// such as a let initializer or a flet function's body, which cannot see
// the let's or flet's own names.  So each scope links to the one it
// resolves in, as the analysis package's resolver does, and an Outer
// scope skips the scope it is nested in.
func walkScoped(forms []*lisp.LVal, params []string, outer *lexScope, visit func(n *codewalk.Node, local bool, sc *lexScope) bool) {
	cur := &lexScope{parent: outer}
	for _, p := range params {
		cur.bind(p)
	}
	var saved []*lexScope
	w := codewalk.Walker{Visit: func(n *codewalk.Node) bool {
		switch n.Event {
		case lisp.WalkEnter:
			saved = append(saved, cur)
			parent := cur
			if n.Outer && cur.parent != nil {
				parent = cur.parent
			}
			cur = &lexScope{parent: parent}
			return true
		case lisp.WalkLeave:
			if len(saved) > 0 {
				cur = saved[len(saved)-1]
				saved = saved[:len(saved)-1]
			}
			return true
		case lisp.WalkBind:
			if n.Node.Type == lisp.LSymbol {
				cur.bind(n.Node.Str)
			}
			return true
		case lisp.WalkForm:
			// A call is local when its head is: (stable f) with a formal
			// named stable is not the builtin.
			local := n.Op == "" && len(n.Node.Cells) > 0 && n.Node.Cells[0].Type == lisp.LSymbol && cur.bound(n.Node.Cells[0].Str)
			return visit(n, local, cur)
		case lisp.WalkRef, lisp.WalkSet, lisp.WalkDefine, lisp.WalkLiteral, lisp.WalkData:
			// The other events go to visit, which decides which of them
			// matter to the check.
		}
		visit(n, n.Node.Type == lisp.LSymbol && cur.bound(n.Node.Str), cur)
		return true
	}}
	for _, form := range forms {
		w.Walk(form)
	}
}

// forEachStableBody calls fn with the function of each (stable f) form the
// program evaluates, when f resolves to a body, with the scope an inline
// lambda's body resolves names in.  A call of a local named stable, a
// formal or a let binding, is not the builtin and marks nothing.  A symbol
// f that a local binds is that local, not a defun of the same name, so it
// is not resolved.  A defun's body sees no local of the stable form, so it
// gets no outer scope.
func forEachStableBody(run *mutationRun, fn func(cb *callback, outer *lexScope)) {
	walkScoped(run.pass.Exprs, nil, nil, func(n *codewalk.Node, local bool, sc *lexScope) bool {
		if n.Event != lisp.WalkForm || n.Op != "" || local || mutationHead(n.Node) != "stable" || len(n.Node.Cells) < 2 {
			return true
		}
		arg := n.Node.Cells[1]
		var outer *lexScope
		if arg.Type == lisp.LSymbol {
			if sc.bound(arg.Str) {
				return true
			}
		} else {
			outer = sc
		}
		if cb := run.resolveCallback(arg); cb != nil {
			fn(cb, outer)
		}
		return true
	})
}

// changedGlobals returns the names the file binds with a top-level set and
// also changes: with set! anywhere, or with set inside another form or a
// second time at the top level.  A set! of a local of the same name, a
// formal or a let binding, does not change the global.
func changedGlobals(exprs []*lisp.LVal) map[string]bool {
	defined := make(map[string]int)
	for _, e := range exprs {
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
	walkScoped(exprs, nil, nil, func(n *codewalk.Node, local bool, _ *lexScope) bool {
		switch {
		case n.Event == lisp.WalkSet && !local && n.Node.Type == lisp.LSymbol:
			if name := unqualifiedLispName(n.Node.Str); defined[name] > 0 {
				changed[name] = true
			}
		case n.Event == lisp.WalkForm && n.Op == "" && !local && n.Depth > 0 && mutationHead(n.Node) == "set":
			if name := setTarget(n.Node); defined[name] > 0 {
				changed[name] = true
			}
		}
		return true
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
