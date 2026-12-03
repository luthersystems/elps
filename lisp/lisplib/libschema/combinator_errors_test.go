// Copyright © 2026 The ELPS authors

package libschema_test

import (
	"context"
	"fmt"
	"testing"

	"github.com/stretchr/testify/require"

	"github.com/luthersystems/elps/elpsutil"
	"github.com/luthersystems/elps/lisp"
	"github.com/luthersystems/elps/lisp/lisplib/libschema"
)

// combinatorTripSetup defines trip, which does what the global mode says,
// and a record type R whose :check calls it.  r is made while mode is
// pass, so making it passes; a test then sets mode.
const combinatorTripSetup = `
(set 'mode 'pass)
(defun trip ()
  (cond ((equal? mode 'panic) (host-panic))
        ((equal? mode 'spin) (dotimes (i 1000000) i))
        ((equal? mode 'cancel) (progn (cancel-now) (dotimes (i 1000000) i)))
        ((equal? mode 'custom) (error 'bad-r "trip refused the value"))
        ((equal? mode 'type) (error 'failed-constraint "trip refused the value"))
        (:else ())))
(set 'R (s:make-record "R" (s:has-key "x" s:int) :check (lambda (self) (trip))))
(set 'VR (s:make-validator "VR" R))
(set 'r (R :x 1))
`

// TestCombinatorsPropagateErrorsThatAreNotTypeFailures checks that s:not,
// the guard of s:when, s:of, s:has-key, s:may-have-key and s:map-of read
// only a type failure of the constraint they hold as "no match", as s:is?
// does, and return any other error as it is (luthersystems/elps#1024).
// Each combinator holds a constraint that calls trip: R, VR, or, on the key
// side of s:map-of, where no record object can be, a validator made in Go.
func TestCombinatorsPropagateErrorsThatAreNotTypeFailures(t *testing.T) {
	combinators := []struct {
		name string
		expr string
		// typeAnswer is the condition of the answer when the constraint
		// fails with failed-constraint, or "" when the combinator passes.
		typeAnswer string
	}{
		{"s:not", `(s:validate (s:not VR) r)`, ""},
		{"s:when guard", `(s:validate (s:when "a" R "b" (s:gt 100)) (sorted-map "a" r "b" -1))`, ""},
		{"s:of", `(s:validate (s:of R) (vector r))`, libschema.WrongType},
		{"s:has-key", `(s:validate (s:has-key "k" R) (sorted-map "k" r))`, libschema.WrongType},
		{"s:may-have-key", `(s:validate (s:may-have-key "k" R) (sorted-map "k" r))`, libschema.WrongType},
		{"s:map-of value", `(s:validate (s:map-of s:string R) (sorted-map "k" r))`, libschema.WrongType},
		{"s:map-of key", `(s:validate (s:map-of trip-key s:int) (sorted-map "k" 1))`, libschema.WrongType},
	}
	// Each mode sets mode, wraps the expression and checks the result.
	modes := []struct {
		name string
		mode string // the value of mode
		// wrap places the combinator's expression, %s, in the program.
		wrap  string
		setup func(env *lisp.LEnv)
		check func(t *testing.T, res *lisp.LVal, typeAnswer string)
	}{
		{
			// A recovered Go panic is not raised again, so a combinator
			// that drops it lets the program carry on past the panic.
			// ignore-errors never drops an internal-panic itself.
			name: "panic",
			mode: "panic",
			wrap: `(progn (ignore-errors %s) 'went-on)`,
			check: func(t *testing.T, res *lisp.LVal, _ string) {
				require.True(t, lisp.IsInternalPanic(res), "got %v", res)
			},
		},
		{
			// The step limit is raised again at the next step, so the
			// expression is the program's last step: otherwise the next
			// step would raise it whatever the combinator did.
			name: "step limit",
			mode: "spin",
			wrap: `%s`,
			setup: func(env *lisp.LEnv) {
				require.True(t, lisp.WithMaxSteps(10_000)(env).IsNil())
			},
			check: func(t *testing.T, res *lisp.LVal, _ string) {
				require.Equal(t, lisp.LError, res.Type, "got %v", res)
				require.Equal(t, lisp.CondStepLimitExceeded, res.Str, "got %v", res)
			},
		},
		{
			name: "step budget",
			mode: "spin",
			wrap: `%s`,
			setup: func(env *lisp.LEnv) {
				env.Runtime.SetStepBudget(10_000)
			},
			check: func(t *testing.T, res *lisp.LVal, _ string) {
				require.Equal(t, lisp.LError, res.Type, "got %v", res)
				require.Equal(t, lisp.CondStepBudgetExceeded, res.Str, "got %v", res)
			},
		},
		{
			name: "context cancelled",
			mode: "cancel",
			wrap: `%s`,
			check: func(t *testing.T, res *lisp.LVal, _ string) {
				require.Equal(t, lisp.LError, res.Type, "got %v", res)
				require.Equal(t, lisp.CondContextCancelled, res.Str, "got %v", res)
			},
		},
		{
			// A condition a :check raises itself is not a type failure:
			// s:is? returns it too.
			name: "custom condition",
			mode: "custom",
			wrap: `%s`,
			check: func(t *testing.T, res *lisp.LVal, _ string) {
				require.Equal(t, lisp.LError, res.Type, "got %v", res)
				require.Equal(t, "bad-r", res.Str, "got %v", res)
			},
		},
		{
			// failed-constraint is a type failure, and still the answer it
			// always was.
			name: "failed-constraint",
			mode: "type",
			wrap: `%s`,
			check: func(t *testing.T, res *lisp.LVal, typeAnswer string) {
				if typeAnswer == "" {
					require.False(t, res.IsError(), "got %v", res)
					return
				}
				require.Equal(t, lisp.LError, res.Type, "got %v", res)
				require.Equal(t, typeAnswer, res.Str, "got %v", res)
			},
		},
	}
	for _, m := range modes {
		for _, c := range combinators {
			t.Run(m.name+"/"+c.name, func(t *testing.T) {
				ctx, cancel := context.WithCancel(t.Context())
				defer cancel()
				env := newSchemaEnv(t)
				env.AddBuiltins(true,
					elpsutil.Function("host-panic", lisp.Formals(), func(*lisp.LEnv, *lisp.LVal) *lisp.LVal {
						panic("host bug")
					}),
					elpsutil.Function("cancel-now", lisp.Formals(), func(*lisp.LEnv, *lisp.LVal) *lisp.LVal {
						cancel()
						return lisp.Nil()
					}))
				// trip-key reaches trip from Go, as a validator made with
				// NewValidator that runs Lisp does.
				env.PutGlobal(lisp.Symbol("trip-key"), libschema.NewValidator(lisp.Formals("input"),
					func(env *lisp.LEnv, _ *lisp.LVal) *lisp.LVal {
						trip := env.GetGlobal(lisp.Symbol("user:trip"))
						if trip.IsError() {
							return trip
						}
						if r := env.FunCallContext(env.Context(), trip, lisp.Nil()); r.IsError() {
							return r
						}
						return lisp.Nil()
					}))
				res := env.LoadStringContext(ctx, "setup.lisp", combinatorTripSetup)
				require.False(t, res.IsError(), "setup: %v", res)
				res = env.LoadStringContext(ctx, "mode.lisp", fmt.Sprintf("(set! mode '%s)", m.mode))
				require.False(t, res.IsError(), "mode: %v", res)
				if m.setup != nil {
					m.setup(env)
				}
				res = env.LoadStringContext(ctx, "case.lisp", fmt.Sprintf(m.wrap, c.expr))
				m.check(t, res, c.typeAnswer)
			})
		}
	}
}

// TestCombinatorsMatchAnyResultThatIsNotAnError checks that s:of, s:has-key
// and s:may-have-key take any result of the constraint they hold that is not
// an error as a match, as s:is?, s:not, s:when and s:map-of do.  s:has-key
// and s:may-have-key return the key name when they pass, for
// s:no-other-keys, so these three used to reject every value that a nested
// s:has-key or s:may-have-key accepted (luthersystems/elps#1028).
func TestCombinatorsMatchAnyResultThatIsNotAnError(t *testing.T) {
	cases := []struct {
		expr string
		// cond is the condition of the result, or "" when the value passes.
		cond string
	}{
		{`(s:validate (s:of (s:has-key "a" s:int)) (vector (sorted-map "a" 1)))`, ""},
		{`(s:validate (s:of (s:may-have-key "a" s:int)) (list (sorted-map "a" 1) (sorted-map)))`, ""},
		{`(s:validate (s:has-key "k" (s:has-key "a" s:int)) (sorted-map "k" (sorted-map "a" 1)))`, ""},
		{`(s:validate (s:may-have-key "k" (s:has-key "a" s:int)) (sorted-map "k" (sorted-map "a" 1)))`, ""},
		{`(s:is? (vector (sorted-map "a" 1)) (s:of (s:has-key "a" s:int)))`, ""},
		// A nested check that fails still fails the combinator.
		{`(s:validate (s:of (s:has-key "a" s:int)) (vector (sorted-map "b" 1)))`, libschema.WrongType},
		{`(s:validate (s:has-key "k" (s:has-key "a" s:int)) (sorted-map "k" (sorted-map "a" "x")))`, libschema.WrongType},
		{`(s:validate (s:may-have-key "k" (s:has-key "a" s:int)) (sorted-map "k" (sorted-map)))`, libschema.WrongType},
	}
	for _, c := range cases {
		t.Run(c.expr, func(t *testing.T) {
			res := newSchemaEnv(t).LoadString("case.lisp", c.expr)
			if c.cond == "" {
				require.False(t, res.IsError(), "got %v", res)
				require.NotEqual(t, lisp.Bool(false).String(), res.String(), "s:is? said no")
				return
			}
			require.Equal(t, lisp.LError, res.Type, "got %v", res)
			require.Equal(t, c.cond, res.Str, "got %v", res)
		})
	}
}
