// Copyright © 2026 The ELPS authors

package libschema_test

import (
	"context"
	"fmt"
	"math"
	"testing"

	"github.com/stretchr/testify/assert"
	"github.com/stretchr/testify/require"

	"github.com/luthersystems/elps/lisp"
	"github.com/luthersystems/elps/lisp/lisplib/libschema"
)

// Bounds of the validator walk (luthersystems/elps#1025).  s:validate
// applies the constraints a validator holds in Go, and s:describe walks
// them to build its result.  Each constraint applied, and each description
// built, is a level of a native walk (lisp.LEnv.EnterNative): it counts
// against MaxEvalNesting, the walk polls the context, and each constraint
// past the first 1,048,576 of a walk is charged one step.

// walkAllowance is lisp's nativeWorkAllowance.
const walkAllowance = 1 << 20

// validatorDAGSetup builds v, a validator that holds the one before it twice.
// 22 constructor calls build a validator that applies about eight million
// constraints to a value.
const validatorDAGSetup = `
(set 'v (s:make-validator "Base" s:int))
(dotimes (i 21) (set 'v (s:make-validator "V" s:int v v)))
`

// sharedValueSetup builds x, a vector that holds the one before it twice,
// and c, a validator as deep as x.  c applies a constraint to each of the
// four million elements x reaches along its paths.
const sharedValueSetup = `
(set 'x (vector 1 1))
(dotimes (i 20) (set 'x (vector x x)))
(set 'c (s:of s:int))
(dotimes (i 20) (set 'c (s:of c)))
`

// TestValidateChargesALargeWalk checks that the step limit, the step budget
// and the context stop a validation that applies millions of constraints in
// one step: through a validator that holds a constraint along many paths,
// and through a value that holds a container along many paths.
func TestValidateChargesALargeWalk(t *testing.T) {
	shapes := []struct {
		name  string
		setup string
		expr  string
	}{
		{"validator DAG", validatorDAGSetup, `(s:validate (s:make-validator "W" s:int cancel-v v) 42)`},
		{"shared value", sharedValueSetup, `(s:validate (s:make-validator "W" "any" cancel-v c) x)`},
	}
	modes := []struct {
		name  string
		limit func(env *lisp.LEnv)
		cond  string
	}{
		{"step limit", func(env *lisp.LEnv) { require.True(t, lisp.WithMaxSteps(10_000)(env).IsNil()) }, lisp.CondStepLimitExceeded},
		{"step budget", func(env *lisp.LEnv) { env.Runtime.SetStepBudget(10_000) }, lisp.CondStepBudgetExceeded},
		// cancel-v cancels the context, so the walk must poll it.
		{"context", nil, lisp.CondContextCancelled},
	}
	for _, s := range shapes {
		for _, m := range modes {
			t.Run(s.name+"/"+m.name, func(t *testing.T) {
				ctx, cancel := context.WithCancel(t.Context())
				defer cancel()
				env := newSchemaEnv(t)
				// cancel-v passes any value.  In the context mode it
				// cancels the context first.
				env.PutGlobal(lisp.Symbol("cancel-v"), libschema.NewValidator(lisp.Formals("input"),
					func(*lisp.LEnv, *lisp.LVal) *lisp.LVal {
						if m.limit == nil {
							cancel()
						}
						return lisp.Nil()
					}))
				res := env.LoadString("setup.lisp", s.setup)
				require.False(t, res.IsError(), "setup: %v", res)
				if m.limit != nil {
					m.limit(env)
				}
				res = env.LoadStringContext(ctx, "case.lisp", s.expr)
				require.Equal(t, lisp.LError, res.Type, "got %v", res)
				assert.Equal(t, m.cond, res.Str, "got %v", res)
				assert.Equal(t, 0, env.Runtime.EvalNesting())
			})
		}
	}
}

// TestValidateKeepsItsStepCountWithinTheAllowance checks that a validation
// that applies fewer constraints than the allowance takes the steps it took
// before the walk was charged, whatever the number, and that each
// constraint past the allowance is one step.  A consensus embedder relies on
// the first: every endorser must count the same steps, and a step count may
// only go down.  A step limit is set only so that steps are counted.
func TestValidateKeepsItsStepCountWithinTheAllowance(t *testing.T) {
	env := newSchemaEnv(t)
	require.True(t, lisp.WithMaxSteps(math.MaxInt64)(env).IsNil())
	// ints returns a vector of n ints.  It holds one int n times: the test
	// measures the walk, not the value.
	ints := func(n int) *lisp.LVal {
		cells := make([]*lisp.LVal, n)
		one := lisp.Int(1)
		for i := range cells {
			cells[i] = one
		}
		return lisp.Vector(cells)
	}
	steps := func(n int) int64 {
		env.PutGlobal(lisp.Symbol("xs"), ints(n))
		res := env.LoadString("case.lisp", `(s:validate (s:of s:int) xs)`)
		require.False(t, res.IsError(), "n=%d: %v", n, res)
		return env.Runtime.Steps()
	}
	base := steps(1)
	assert.Equal(t, base, steps(100_000))
	// (s:of s:int) is one unit of the walk, and s:int is two for each
	// element: it checks the type, then applies the constraints it holds,
	// here none.  So n elements are 1 + 2n units, all free while that is
	// at most the allowance.  A change to these counts changes the steps of
	// every validation past the allowance, so this pins them.
	free := (walkAllowance - 1) / 2
	assert.Equal(t, base, steps(free))
	assert.Equal(t, base+1, steps(free+1))
	assert.Equal(t, base+1001, steps(free+501))
}

// TestDeepValidatorRaisesEvalNestingExceeded checks that s:validate and
// s:describe of a validator deeper than MaxEvalNesting raise
// eval-nesting-exceeded.  Without the limit a chain of a million (s:not ...)
// overflows the Go stack, which aborts the process: no recover can catch it.
func TestDeepValidatorRaisesEvalNestingExceeded(t *testing.T) {
	chain := func(depth int) string {
		return fmt.Sprintf(`
(set 'v (s:make-validator "B" s:int))
(dotimes (i %d) (set 'v (s:not v)))`, depth)
	}
	t.Run("under the limit", func(t *testing.T) {
		env := newSchemaEnv(t)
		env.Runtime.MaxEvalNesting = 1000
		res := env.LoadString("setup.lisp", chain(500))
		require.False(t, res.IsError(), "setup: %v", res)
		res = env.LoadString("case.lisp", `(s:validate v 42)`)
		require.False(t, res.IsError(), "an even chain passes 42: %v", res)
		res = env.LoadString("case.lisp", `(s:describe v)`)
		require.False(t, res.IsError(), "%v", res)
		assert.Equal(t, 0, env.Runtime.EvalNesting())
	})
	for _, c := range []struct {
		name  string
		limit int // MaxEvalNesting; 0 leaves the default
		depth int
	}{
		{"set limit", 1000, 2000},
		{"default limit", 0, lisp.DefaultMaxEvalNesting + 1000},
	} {
		t.Run(c.name, func(t *testing.T) {
			if c.limit == 0 && testing.Short() {
				t.Skip("builds a validator a hundred thousand levels deep")
			}
			env := newSchemaEnv(t)
			if c.limit != 0 {
				env.Runtime.MaxEvalNesting = c.limit
			}
			res := env.LoadString("setup.lisp", chain(c.depth))
			require.False(t, res.IsError(), "setup: %v", res)
			for _, expr := range []string{`(s:validate v 42)`, `(s:describe v)`} {
				res = env.LoadString("case.lisp", expr)
				require.Equal(t, lisp.LError, res.Type, "%s: got %v", expr, res)
				assert.Equal(t, lisp.CondEvalNestingExceeded, res.Str, "%s: got %v", expr, res)
				assert.Equal(t, 0, env.Runtime.EvalNesting(), "%s", expr)
			}
		})
	}
}

// TestDescribeSharesARepeatedConstraint checks that s:describe of a
// validator that holds one constraint along many paths builds each
// description once past the first 4096, and returns a value equal to the
// description of the same validator built as a tree.
func TestDescribeSharesARepeatedConstraint(t *testing.T) {
	env := newSchemaEnv(t)
	res := env.LoadString("setup.lisp", `
(defun tree (d) (if (= d 0) s:int (s:of (tree (- d 1)) (tree (- d 1)))))
(set 'dag s:int)
(dotimes (i 13) (set 'dag (s:of dag dag)))
(equal? (s:describe dag) (s:describe (tree 13)))`)
	require.False(t, res.IsError(), "%v", res)
	assert.True(t, lisp.True(res), "the description of a DAG must equal the description of the tree it unfolds to")

	// Past the budget each constraint is described once: 40 levels unfold
	// to a tree of 2^41 - 1 descriptions.
	res = env.LoadString("setup.lisp", `
(set 'dag s:int)
(dotimes (i 40) (set 'dag (s:of dag dag)))
(s:describe dag)`)
	require.False(t, res.IsError(), "%v", res)
	assert.LessOrEqual(t, countMaps(res), 4096+41)
}

// countMaps returns the number of distinct sorted maps in the description
// d, a DAG of maps and the vectors of their "children".
func countMaps(d *lisp.LVal) int {
	seen := map[*lisp.LVal]bool{}
	var walk func(m *lisp.LVal)
	walk = func(m *lisp.LVal) {
		if seen[m] {
			return
		}
		seen[m] = true
		children, ok := m.Map().GetString("children")
		if !ok {
			return
		}
		_, data := children.ArrayParts()
		for _, c := range data.Cells {
			walk(c)
		}
	}
	walk(d)
	return len(seen)
}
