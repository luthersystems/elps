// Copyright © 2026 The ELPS authors

package lisp_test

import (
	"context"
	"fmt"
	"math"
	"testing"

	"github.com/stretchr/testify/assert"
	"github.com/stretchr/testify/require"

	"github.com/luthersystems/elps/lisp"
)

// Native walk tests (luthersystems/elps#1025).  LEnv.EnterNative and
// LEnv.LeaveNative bracket one level of a builtin's own recursion in Go, as
// a schema validator recurses through its constraints.  These tests pin what
// a level costs, because a consensus embedder relies on the exact step count
// of every call: the first nativeAllowance units of a walk are free, each
// further unit is one step, and a level counts against MaxEvalNesting.

// nativeAllowance is lisp's nativeWorkAllowance: the units of work a walk
// does before each further unit is charged a step.
const nativeAllowance = 1 << 20

// nativePollGrain is lisp's nativePollGrain: a walk polls its context at
// every multiple of it.
const nativePollGrain = 4096

// walkBuiltin is a builtin of one integer argument that runs walk.
type walkBuiltin struct {
	name string
	walk func(env *lisp.LEnv, n int) *lisp.LVal
}

func (b walkBuiltin) Name() string        { return b.name }
func (b walkBuiltin) Formals() *lisp.LVal { return lisp.Formals("n") }
func (b walkBuiltin) Eval(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
	return b.walk(env, args.Cells[0].Int)
}

// walkWide is a native walk of n units: one level that holds n-1 levels,
// one after another, as a validator applies the constraints it holds.
func walkWide(env *lisp.LEnv, n int) *lisp.LVal {
	err := env.EnterNative()
	defer env.LeaveNative()
	if err != nil {
		return lisp.Error(err)
	}
	for range n - 1 {
		if r := walkWide(env, 1); r.IsError() {
			return r
		}
	}
	return lisp.Nil()
}

// walkDeep is a native walk n levels deep.
func walkDeep(env *lisp.LEnv, n int) *lisp.LVal {
	err := env.EnterNative()
	defer env.LeaveNative()
	if err != nil {
		return lisp.Error(err)
	}
	if n > 1 {
		return walkDeep(env, n-1)
	}
	return lisp.Nil()
}

// newWalkEnv returns a test env with walk-wide and walk-deep.
func newWalkEnv(t *testing.T, cfg ...lisp.Config) *lisp.LEnv {
	t.Helper()
	env := newLimitTestEnv(t, cfg...)
	env.AddBuiltins(true,
		walkBuiltin{"walk-wide", walkWide},
		walkBuiltin{"walk-deep", walkDeep})
	return env
}

// loadSteps evaluates src and returns the steps it took.
func loadSteps(t *testing.T, env *lisp.LEnv, src string) int64 {
	t.Helper()
	res := env.LoadString("t.lisp", src)
	require.False(t, res.IsError(), "%s: %v", src, res)
	return env.Runtime.Steps()
}

// TestNativeWalkIsFreeUpToItsAllowance pins the exact cost of a walk.  A
// step limit is set only so that steps are counted: with no limit, budget
// or context the evaluator does not count them.
func TestNativeWalkIsFreeUpToItsAllowance(t *testing.T) {
	env := newWalkEnv(t, lisp.WithMaxSteps(math.MaxInt64))
	base := loadSteps(t, env, `(walk-wide 1)`)
	assert.Equal(t, base, loadSteps(t, env, fmt.Sprintf(`(walk-wide %d)`, nativeAllowance)),
		"a walk of the allowance must keep the step count of a walk of one unit")
	assert.Equal(t, base+7, loadSteps(t, env, fmt.Sprintf(`(walk-wide %d)`, nativeAllowance+7)),
		"each unit past the allowance must be one step")
	// The allowance is per walk: a second walk in the same evaluation
	// starts again.
	assert.Equal(t, loadSteps(t, env, `(progn (walk-wide 1) (walk-wide 1))`),
		loadSteps(t, env, fmt.Sprintf(`(progn (walk-wide %d) (walk-wide %d))`, nativeAllowance, nativeAllowance)))
}

// TestNativeWalkStopsAtTheStepLimits checks that the step limit and the step
// budget stop a walk past its allowance, with the condition the evaluator
// raises.
func TestNativeWalkStopsAtTheStepLimits(t *testing.T) {
	src := fmt.Sprintf(`(walk-wide %d)`, 2*nativeAllowance)
	t.Run("step limit", func(t *testing.T) {
		env := newWalkEnv(t, lisp.WithMaxSteps(1000))
		res := env.LoadString("t.lisp", src)
		require.Equal(t, lisp.LError, res.Type, "got %v", res)
		assert.Equal(t, lisp.CondStepLimitExceeded, res.Str)
		assert.Equal(t, 0, env.Runtime.EvalNesting())
	})
	t.Run("step budget", func(t *testing.T) {
		env := newWalkEnv(t)
		env.Runtime.SetStepBudget(1000)
		res := env.LoadString("t.lisp", src)
		require.Equal(t, lisp.LError, res.Type, "got %v", res)
		assert.Equal(t, lisp.CondStepBudgetExceeded, res.Str)
		assert.Equal(t, 0, env.Runtime.EvalNesting())
	})
}

// TestNativeWalkPollsTheContext checks that a walk sees a cancelled context
// at its next multiple of nativePollGrain, within its allowance, where it
// charges no step.
func TestNativeWalkPollsTheContext(t *testing.T) {
	ctx, cancel := context.WithCancel(t.Context())
	defer cancel()
	failedAt := 0
	env := newWalkEnv(t)
	env.AddBuiltins(true, walkBuiltin{"walk-cancel", func(env *lisp.LEnv, n int) *lisp.LVal {
		err := env.EnterNative()
		defer env.LeaveNative()
		if err != nil {
			return lisp.Error(err)
		}
		cancel()
		for i := 2; i <= n; i++ {
			err := env.EnterNative()
			env.LeaveNative()
			if err != nil {
				failedAt = i
				return lisp.Error(err)
			}
		}
		return lisp.Nil()
	}})
	res := env.LoadStringContext(ctx, "t.lisp", `(walk-cancel 100000)`)
	require.Equal(t, lisp.LError, res.Type, "got %v", res)
	assert.Equal(t, lisp.CondContextCancelled, res.Str)
	assert.Equal(t, nativePollGrain, failedAt)
}

// TestNativeWalkCountsAgainstEvalNesting checks that each level of a walk
// counts one level against MaxEvalNesting, with the evaluator's own levels:
// they use one Go stack.
func TestNativeWalkCountsAgainstEvalNesting(t *testing.T) {
	const limit = 200
	// at is the evaluation nesting when walk-at runs: the levels of the
	// evaluation that called it.
	at := 0
	env := newWalkEnv(t, lisp.WithMaxEvalNesting(limit))
	env.AddBuiltins(true, walkBuiltin{"walk-at", func(env *lisp.LEnv, n int) *lisp.LVal {
		at = env.Runtime.EvalNesting()
		return walkDeep(env, n)
	}})
	loadSteps(t, env, `(walk-at 1)`)
	require.Positive(t, at)

	loadSteps(t, env, fmt.Sprintf(`(walk-at %d)`, limit-at))
	assert.Equal(t, 0, env.Runtime.EvalNesting())

	res := env.LoadString("t.lisp", fmt.Sprintf(`(walk-at %d)`, limit-at+1))
	require.Equal(t, lisp.LError, res.Type, "got %v", res)
	assert.Equal(t, lisp.CondEvalNestingExceeded, res.Str)
	assert.Contains(t, res.String(), "a builtin recursed this deeply in Go")
	assert.Equal(t, 0, env.Runtime.EvalNesting(), "the levels must be left on the way out")

	// Lisp nested in the calls to the walk counts against the same limit.
	res = env.LoadString("t.lisp", fmt.Sprintf(`(identity (identity (walk-at %d)))`, limit-at))
	require.Equal(t, lisp.LError, res.Type, "got %v", res)
	assert.Equal(t, lisp.CondEvalNestingExceeded, res.Str)

	// The limit is what stops the walk.
	env.Runtime.MaxEvalNesting = -1
	loadSteps(t, env, fmt.Sprintf(`(walk-at %d)`, 10*limit))
}

// TestNativeWalkJoinsAnEnclosingWalk checks that a walk that starts while
// another is in progress, with Lisp between them as a record's :check that
// calls s:validate puts it, shares the enclosing walk's allowance.  A
// program could otherwise get a fresh allowance for each nested call.
func TestNativeWalkJoinsAnEnclosingWalk(t *testing.T) {
	env := newWalkEnv(t, lisp.WithMaxSteps(math.MaxInt64))
	env.AddBuiltins(true, aroundBuiltin{})
	res := env.LoadString("t.lisp", `(set 'inner (lambda () (walk-wide 20)))`)
	require.False(t, res.IsError(), "%v", res)
	alone := loadSteps(t, env, `(walk-around 1 inner)`)
	joined := loadSteps(t, env, fmt.Sprintf(`(walk-around %d inner)`, nativeAllowance-10))
	assert.Equal(t, alone+10, joined,
		"the 20 units of the inner walk must count after the outer walk's")
}

// aroundBuiltin is (walk-around n f): a native walk of n units that calls f
// in its first level, after the other units.
type aroundBuiltin struct{}

func (aroundBuiltin) Name() string        { return "walk-around" }
func (aroundBuiltin) Formals() *lisp.LVal { return lisp.Formals("n", "f") }
func (aroundBuiltin) Eval(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
	err := env.EnterNative()
	defer env.LeaveNative()
	if err != nil {
		return lisp.Error(err)
	}
	for range args.Cells[0].Int - 1 {
		if r := walkWide(env, 1); r.IsError() {
			return r
		}
	}
	return env.FunCallContext(env.Context(), args.Cells[1], lisp.Nil())
}

// TestNativeWalkIsLeftAfterAPanic checks that a Go panic in a walk leaves
// its levels as it unwinds, so the next walk starts afresh: it neither
// joins the walk the panic ended nor counts its levels against
// MaxEvalNesting.
func TestNativeWalkIsLeftAfterAPanic(t *testing.T) {
	env := newWalkEnv(t, lisp.WithMaxSteps(math.MaxInt64))
	env.AddBuiltins(true, walkBuiltin{"walk-panic", walkPanic})
	res := env.LoadString("t.lisp", `(walk-panic 10)`)
	require.True(t, lisp.IsInternalPanic(res), "got %v", res)
	assert.Equal(t, 0, env.Runtime.EvalNesting())
	assert.Equal(t, loadSteps(t, env, `(walk-wide 1)`),
		loadSteps(t, env, fmt.Sprintf(`(walk-wide %d)`, nativeAllowance)),
		"a walk after the panic must get the whole allowance")
}

// walkPanic is a native walk n levels deep that panics in its deepest level.
func walkPanic(env *lisp.LEnv, n int) *lisp.LVal {
	err := env.EnterNative()
	defer env.LeaveNative()
	if err != nil {
		return lisp.Error(err)
	}
	if n > 1 {
		return walkPanic(env, n-1)
	}
	panic("host bug in a walk")
}
