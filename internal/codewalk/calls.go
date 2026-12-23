// Copyright © 2026 The ELPS authors

package codewalk

import (
	"github.com/luthersystems/elps/internal/codewalk/hook"
	"github.com/luthersystems/elps/lisp"
)

// Calls visits executable calls without validating binding grammar.
// It skips quoted data, quasiquote, signatures and binding structure.
// The formals callback optionally receives signature events by value before grammar validation.
// A nil formals callback avoids constructing events. Calls allocates no walk state.
func Calls(exprs []*lisp.LVal, visit func(*lisp.LVal), formals func(Node)) {
	calls := callVisitor{visit: visit, formals: formals}
	for _, expr := range exprs {
		syntax(expr, nil, 0, syntaxVisitors{visit: nil, stop: nil, calls: &calls})
	}
}

type callVisitor struct {
	visit   func(*lisp.LVal)
	formals func(Node)
}

// callFormals holds the formals owner, binding and traversal context.
type callFormals struct {
	// owner is the form that owns the formals.
	owner *lisp.LVal
	// formals contains the argument symbols.
	formals *lisp.LVal
	// binding is the local function binding.
	binding *lisp.LVal
	// op is the canonical operator name.
	op string
	// depth is the traversal depth.
	depth int
	// role is the formals role.
	role FormalsRole
}

func emitCallFormals(visit func(Node), opts callFormals) {
	owner, formals, binding, op, depth, role := opts.owner, opts.formals, opts.binding, opts.op, opts.depth, opts.role

	visit(Node{Event: FormalsOccurrence, Node: formals, Formals: formals,
		Owner: owner, Binding: binding, Op: op, Depth: depth, Role: role})
}

var syntaxCall func(*lisp.LVal) (string, *hook.CallPolicy)

func init() {
	var ok bool
	syntaxCall, ok = hook.SyntaxCall.(func(*lisp.LVal) (string, *hook.CallPolicy))
	if !ok {
		panic("codewalk: lisp did not inject the call policy")
	}
}

// EvaluatedChildren calls fn, in source order, with each child of form that
// form evaluates. Binding names, formals and clause lists are not passed;
// the code inside them is. A quoted form, quote and quasiquote have none.
//
// It is the one-level counterpart of Calls, for a visitor whose state
// changes with depth: the performance analyzer raises its loop depth inside
// a loop form, which Calls gives it no chance to do. Such a visitor must not
// walk raw cells instead. (let ((total 0)) ...) would then read as a call of
// total, and a cond clause as a call of its test (luthersystems/elps#1080).
func EvaluatedChildren(form *lisp.LVal, fn func(child *lisp.LVal)) {
	if form == nil || form.Type != lisp.LSExpr || form.IsQuoted() || len(form.Cells) == 0 {
		return
	}
	op, policy := syntaxCall(form.Cells[0])
	if op == OpQuote || op == OpQuasiquote {
		return
	}
	if policy == nil {
		for _, child := range form.Cells {
			fn(child)
		}
		return
	}
	if policy.BindingStart > 0 && len(form.Cells) > 1 && form.Cells[1].Type == lisp.LSExpr {
		for _, binding := range form.Cells[1].Cells {
			evaluatedEntry(binding, policy.BindingStart, policy.Patterns, fn)
		}
	}
	start := min(policy.CallsStart, len(form.Cells))
	if !policy.Clauses {
		for _, child := range form.Cells[start:] {
			fn(child)
		}
		return
	}
	// Cells before the clauses (match's value) are code.
	first := min(max(1, policy.CallsStart), len(form.Cells))
	for _, child := range form.Cells[1:first] {
		fn(child)
	}
	skip := 0
	if policy.Patterns {
		skip = 1
	}
	for _, clause := range form.Cells[first:] {
		evaluatedEntry(clause, skip, policy.Patterns, fn)
	}
}

// evaluatedEntry calls fn with the code in one binding or clause: the type
// expressions of a match pattern in its first cell, then the cells at start
// and after.
func evaluatedEntry(entry *lisp.LVal, start int, patterns bool, fn func(*lisp.LVal)) {
	if entry.Type != lisp.LSExpr {
		return
	}
	if patterns && len(entry.Cells) > 0 {
		patternCode(entry.Cells[0], fn)
	}
	for _, child := range entry.Cells[min(start, len(entry.Cells)):] {
		fn(child)
	}
}
