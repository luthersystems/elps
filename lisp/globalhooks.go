package lisp

// GlobalHooks lets a host observe the package-level bindings that a
// Runtime's Lisp code reads and writes.
//
// Why it exists: a host that caches the result of a Lisp call across
// evaluations (luthersystems/substrate#1181, a read-checked cache of a
// read-only route's result) must know two things the result alone does not
// show.  The call may set a global (for example a request handler that sets
// `me` to the caller's record), and a later evaluation that reuses the
// result must set it too.  And the call may read a global that code earlier
// in the same evaluation set (a hook that sets `now` from the transaction
// time), so the result is only valid while that global holds the same value.
// Package values are otherwise invisible to the host: a binding read
// resolves inside the evaluator, with no Go call the host could watch.
//
// Why a per-Runtime pointer: hooks are set only while a host records a call,
// so the cost when they are unset must be one load and one nil check on the
// global read path, and nothing on a VM that never sets them.  A package
// level variable would be shared by every VM in the process, and VMs
// evaluate concurrently.
//
// The hooks see the writes Lisp makes through set, set! and the definition
// forms built on set (defun, defmacro, ...), and the reads of package
// bindings by an unqualified or qualified symbol.  They do not see lexical
// bindings, Go registration (AddBuiltins, UsePackage, Package.Put) or
// a change inside a value (assoc! on a map held by a global): the host
// compares values, not bindings, where that matters.
type GlobalHooks struct {
	// Read, when not nil, is called after a symbol resolves to a package
	// binding, with the package that holds the binding, the local name and
	// the value read.  It is not called for an unbound symbol.
	Read func(pkg, name string, v *LVal)
	// Write, when not nil, is called after set or set! binds a package
	// symbol, with the package, the local name and the value bound.
	Write func(pkg, name string, v *LVal)
}

// SetGlobalHooks installs h on the Runtime, or removes the hooks when h is
// nil.  Like the rest of the Runtime it is not synchronized: call it on the
// goroutine that evaluates on r, between evaluations or from a builtin.
func (r *Runtime) SetGlobalHooks(h *GlobalHooks) {
	r.globalHooks = h
}

// CurrentGlobalHooks returns the hooks SetGlobalHooks installed, or nil.
func (r *Runtime) CurrentGlobalHooks() *GlobalHooks {
	return r.globalHooks
}

// globalRead reports a resolved package read to the Read hook.  It is kept
// out of line so the read paths pay only the nil check when no hook is set.
//
//go:noinline
func (r *Runtime) globalRead(pkg, name string, v *LVal) {
	if h := r.globalHooks; h != nil && h.Read != nil && !v.IsError() {
		h.Read(pkg, name, v)
	}
}

// globalWrite reports a package write to the Write hook.
//
//go:noinline
func (r *Runtime) globalWrite(pkg, name string, v *LVal) {
	if h := r.globalHooks; h != nil && h.Write != nil {
		h.Write(pkg, name, v)
	}
}

// StepMark is a Runtime's step counters at one point of an evaluation,
// for RewindSteps.
type StepMark struct {
	steps          int64
	budgetUsed     int64
	overflowed     bool
	budgetOverflow bool
}

// MarkSteps returns the Runtime's step counters, for a later RewindSteps.
func (r *Runtime) MarkSteps() StepMark {
	return StepMark{
		steps:          r.steps,
		budgetUsed:     r.stepBudgetUsed,
		overflowed:     r.stepsOverflowed,
		budgetOverflow: r.stepBudgetOverflowed,
	}
}

// RewindSteps sets the step counters of the current evaluation, and the
// shared step budget's use, back to m.
//
// Why it exists: a host may run Go work on an evaluation's behalf that must
// not count, because a peer that skips the work must reach the same count.
// The route cache in luthersystems/substrate#1181 checks a cached result by
// calling the builtins the route called (auth claims, the creator, the
// transaction time) and comparing their results.  When a check fails it runs
// the route for real, and the count must then be the one a peer without the
// cache reaches, or a step limit could end the transaction on one peer and
// not on another.
//
// m must come from MarkSteps in the same top-level evaluation: rewinding
// across an evaluation boundary would move steps between evaluations.
func (r *Runtime) RewindSteps(m StepMark) {
	r.steps = m.steps
	r.stepBudgetUsed = m.budgetUsed
	r.stepsOverflowed = m.overflowed
	r.stepBudgetOverflowed = m.budgetOverflow
}

// StepsFit reports whether n more steps would leave the current evaluation
// within its step limit and the Runtime within its shared step budget.
//
// Why it exists: the route cache in luthersystems/substrate#1181 charges a
// cached route's recorded steps all at once, after it has checked the
// entry.  A peer without the cache runs the route and, if a limit is
// crossed, stops partway with fewer keys read.  The cache asks first and
// runs the route itself when the steps would not fit, so both peers stop at
// the same step with the same reads.
func (r *Runtime) StepsFit(n int64) bool {
	if n < 0 {
		return false
	}
	if r.maxSteps > 0 && (r.stepsOverflowed || n > r.maxSteps-r.steps) {
		return false
	}
	if r.stepBudget > 0 && (r.stepBudgetOverflowed || n > r.stepBudget-r.stepBudgetUsed) {
		return false
	}
	return true
}
