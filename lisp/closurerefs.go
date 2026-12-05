// Copyright © 2026 The ELPS authors

package lisp

import (
	"cmp"
	"slices"
)

// ClosureRefKind classifies a ClosureRef.
type ClosureRefKind uint8

// The kinds of ClosureRef.
const (
	// ClosureRefRead is a global the code reads as a value, or names with
	// function.
	ClosureRefRead ClosureRefKind = iota + 1
	// ClosureRefCall is a call of a global function.
	ClosureRefCall
	// ClosureRefSet is a global the code assigns with set!.
	ClosureRefSet
	// ClosureRefMacro is a call of a global macro the walk did not expand:
	// a macro written in Lisp, or a builtin macro whose expansion failed.
	// Its arguments are not walked, so the code they hold is not reported.
	ClosureRefMacro
	// ClosureRefCaptured is a name one of fn's captured frames binds.  Its
	// Value is the binding the code would see: the innermost frame's.
	ClosureRefCaptured
)

// ClosureRef is one global reference that LEnv.ClosureRefs reports.
type ClosureRef struct {
	// Name is the symbol as the code spells it.
	Name string
	// Value is the global's binding when the walk ran, or nil when no
	// binding defines it.
	Value *LVal
	// Kind is how the code uses the global.
	Kind ClosureRefKind
}

// ClosureRefs reports the globals that fn's code uses, resolved as
// CheckClosure resolves them (the two share one walk), and the names that
// fn's captured frames bind, with their values (kind ClosureRefCaptured).
// The captured values matter as much as the globals: a closure that calls a
// function it captured runs that function's code, and a closure that reads
// captured data computes from it, though neither is a global.  An embedder uses it to decide what a function
// can depend on without running it: for example, to prove that a memoized
// function reads nothing but its arguments and the globals it names.
//
// A reference to a local the code binds, or to a name a captured frame
// binds, is not a global and is not reported.  The walk has the limits
// CheckClosure documents: it cannot see a name the code computes (funcall
// or apply of a value, eval, a symbol in quoted data), and it does not walk
// the arguments of a macro written in Lisp (reported as ClosureRefMacro).
// Code a reported function runs is not walked: call ClosureRefs on it.
//
// The refs are sorted by name and kind, each once; captured is sorted by
// name.  Every captured binding is reported, used by the code or not:
// the walk does not track which ones the code reads.
//
// Unlike CheckClosure, ClosureRefs leaves the runtime as it found it: the
// steps the walk charges and the gensym names the builtin macros it expands
// take are given back, so calling it inside an evaluation changes neither
// that evaluation's step count nor the names its later gensym calls
// return.  The walk still stops at the evaluation's step limit or budget,
// or a cancelled context, with that error.
func (env *LEnv) ClosureRefs(fn *LVal) (refs []ClosureRef, captured []ClosureRef, err error) {
	defer env.Runtime.saveCounters()()
	c, err := env.walkClosure(fn, "closure refs", true)
	if err != nil {
		return nil, nil, err
	}
	slices.SortFunc(c.refs, func(a, b ClosureRef) int {
		return cmp.Or(cmp.Compare(a.Name, b.Name), cmp.Compare(a.Kind, b.Kind))
	})
	refs = slices.CompactFunc(c.refs, func(a, b ClosureRef) bool {
		return a.Name == b.Name && a.Kind == b.Kind
	})
	return refs, env.ClosureCaptured(fn), nil
}

// ClosureCaptured returns the bindings of fn's captured frames, as
// ClosureRefs reports them, without walking fn's code.  It reads each
// frame once and evaluates nothing, so an embedder that keeps what
// ClosureRefs found for a piece of code can check cheaply, on each later
// call, that the values the code captured are still the same.  It returns
// nil for a value that is not a function written in Lisp.
func (env *LEnv) ClosureCaptured(fn *LVal) []ClosureRef {
	if fn == nil || fn.Type != LFun || fn.Builtin() != nil || fn.IsSpecialFun() {
		return nil
	}
	var captured []ClosureRef
	seen := map[string]bool{}
	for fr := fn.funEnv(); fr != nil; fr = fr.Parent() {
		for name, v := range fr.Bindings() {
			if !seen[name] {
				seen[name] = true
				captured = append(captured, ClosureRef{Name: name, Value: v, Kind: ClosureRefCaptured})
			}
		}
	}
	slices.SortFunc(captured, func(a, b ClosureRef) int { return cmp.Compare(a.Name, b.Name) })
	return captured
}

// ref records a reference to the global name, bound to v (nil when
// unbound).  call marks the head of a function call.
func (c *closureCheck) ref(name string, v *LVal, call bool) {
	kind := ClosureRefRead
	if call {
		kind = ClosureRefCall
		if v != nil && v.Type == LFun && v.IsMacro() {
			kind = ClosureRefMacro
		}
	}
	c.refs = append(c.refs, ClosureRef{Name: name, Value: v, Kind: kind})
}

// saveCounters records the runtime's step counts and gensym counter and
// returns a function that restores them.
func (r *Runtime) saveCounters() func() {
	steps, total, used := r.steps, r.totalSteps, r.stepBudgetUsed
	over, budgetOver := r.stepsOverflowed, r.stepBudgetOverflowed
	sym, seq := r.numsym.Load(), r.macroExpSeq
	return func() {
		r.steps, r.totalSteps, r.stepBudgetUsed = steps, total, used
		r.stepsOverflowed, r.stepBudgetOverflowed = over, budgetOver
		r.numsym.Store(sym)
		r.macroExpSeq = seq
	}
}
