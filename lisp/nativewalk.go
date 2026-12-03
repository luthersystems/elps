// Copyright © 2026 The ELPS authors

package lisp

// Native walks (luthersystems/elps#1025).
//
// Some builtins recurse in Go through values they were built from.  A
// schema validator applies the constraints it holds, which apply theirs.
// None of that recursion is an evaluation: it charges no step, polls no
// context and is not counted against MaxEvalNesting.  That is harmless for
// the small, tree-shaped validators programs write, and unbounded for the
// others.  A validator can hold one constraint along many paths, so D
// constructor calls build one that applies 2^D constraints in one step.  A
// value can hold one container along many paths too, so (s:of (s:of ...))
// over a vector built with (set! v (vector v v)) does the same.  And a chain
// of a million (s:not ...) recurses a million levels deep in Go, which
// aborts the process with a stack overflow that nothing can recover.
//
// EnterNative and LeaveNative bracket one level of such a recursion.  A
// level:
//
//   - counts against MaxEvalNesting together with the evaluator's own
//     levels.  They use one Go stack, and Lisp code that a walk calls (a
//     record's :check) nests on top of the walk;
//   - counts one unit of work.  The first nativeWorkAllowance units of an
//     outermost walk are free, and each further unit is charged one step,
//     so the step limit and the step budget bound the rest.  The allowance
//     keeps the exact step count of every ordinary call, which a consensus
//     embedder relies on, and it is per walk, so a program cannot spend it
//     across calls;
//   - polls the evaluation's context every nativePollGrain units, which
//     charges nothing.
//
// A level entered while a walk is in progress joins that walk, even when
// Lisp code ran in between (a :check that calls s:validate): it shares the
// walk's count.

// nativeWorkAllowance is the work an outermost native walk may do before
// each further unit is charged a step.  It is quasiquote's
// quasiquoteRebuildAllowance and elpspath's iterWorkAllowance: a million
// units is far past what an ordinary call does (a validation of ten thousand
// records with ten fields each applies about a hundred thousand
// constraints), and it bounds the uncharged work to the order of what one
// builtin step may already do.
const nativeWorkAllowance = 1 << 20

// nativePollGrain is how many units of native work pass between polls of
// the context: sharedWalkBudget, the grain the value walkers poll at.
const nativePollGrain = sharedWalkBudget

// EnterNative begins one level of a native walk: a builtin's own recursion
// in Go through values it holds, as a schema validator recurses through its
// constraints.  It counts the level against MaxEvalNesting and one unit of
// the walk's work, and it returns nil when the walk may go on.  Otherwise it
// returns the condition the evaluator itself would raise, as a *ErrorVal
// for the builtin to return with Error: eval-nesting-exceeded,
// step-limit-exceeded, step-budget-exceeded or context-cancelled.
//
// Call LeaveNative when the level ends, whatever EnterNative returned, as
// with a deferred call:
//
//	err := env.EnterNative()
//	defer env.LeaveNative()
//	if err != nil {
//		return lisp.Error(err)
//	}
//
// See the comment at the top of lisp/nativewalk.go for what is charged.
func (env *LEnv) EnterNative() error {
	r := env.Runtime
	r.evalNesting++
	if r.nativeDepth == 0 {
		r.nativeWork = 0
	}
	r.nativeDepth++
	r.nativeWork++
	if r.evalNestingExceeded() || r.nativeWork > nativeWorkAllowance || r.nativeWork%nativePollGrain == 0 {
		return env.enterNativeLimits()
	}
	return nil
}

// enterNativeLimits is EnterNative's check of a level that reached the
// nesting limit, the end of the allowance or a poll.
//
//go:noinline
func (env *LEnv) enterNativeLimits() error {
	r := env.Runtime
	if r.evalNestingExceeded() {
		return errorOf(env.ErrorConditionf(CondEvalNestingExceeded,
			"evaluation nesting depth exceeded maximum: %d"+
				" (a builtin recursed this deeply in Go, as a schema validator does"+
				" through the constraints it holds, so the limit stops the Go runtime"+
				" from aborting the process with an unrecoverable stack overflow;"+
				" raise or disable it with WithMaxEvalNesting)", r.evalNesting))
	}
	if r.nativeWork > nativeWorkAllowance {
		// ChargeSteps also polls the context when there is one.
		return errorOf(env.step())
	}
	return errorOf(env.checkContext())
}

// LeaveNative ends the level of a native walk that EnterNative began.
func (env *LEnv) LeaveNative() {
	r := env.Runtime
	r.evalNesting--
	r.nativeDepth--
}
