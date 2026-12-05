// Copyright © 2026 The ELPS authors

package lisp_test

import (
	"testing"

	"github.com/luthersystems/elps/elpsutil"
	"github.com/luthersystems/elps/lisp"
	"github.com/stretchr/testify/assert"
	"github.com/stretchr/testify/require"
)

type globalEvent struct {
	kind, pkg, name, value string
}

// TestGlobalHooks pins what the hooks see: package writes by set and set!,
// unqualified and qualified, and package reads, but not lexical bindings,
// unbound symbols or anything after the hooks are removed.
func TestGlobalHooks(t *testing.T) {
	env := testEnv(t)
	var got []globalEvent
	env.Runtime.SetGlobalHooks(&lisp.GlobalHooks{
		Read: func(pkg, name string, v *lisp.LVal) {
			got = append(got, globalEvent{"read", pkg, name, v.String()})
		},
		Write: func(pkg, name string, v *lisp.LVal) {
			got = append(got, globalEvent{"write", pkg, name, v.String()})
		},
	})
	for _, src := range []string{
		`(set 'g 1)`,
		`(set! g 2)`,
		`(set 'user:h 3)`,
		`(let ([x 4]) x)`,
		`g`,
		`user:h`,
		`(ignore-errors unbound-name)`,
	} {
		v := env.LoadString("test", src)
		require.NotEqual(t, lisp.LError, v.Type, "%s: %v", src, v)
	}
	env.Runtime.SetGlobalHooks(nil)
	assert.Nil(t, env.Runtime.CurrentGlobalHooks())
	env.LoadString("test", `(set 'g 5) g`)

	var ours []globalEvent
	for _, e := range got {
		// set, set!, let and ignore-errors are package reads too (of the
		// names use-package imported into user); keep g's and h's.
		if e.name == "g" || e.name == "h" {
			ours = append(ours, e)
		}
	}
	assert.Equal(t, []globalEvent{
		// set returns the value it bound by reading it back, so each set
		// is a write and then a read; set! is a write alone.
		{"write", "user", "g", "1"},
		{"read", "user", "g", "1"},
		{"write", "user", "g", "2"},
		{"write", "user", "h", "3"},
		{"read", "user", "h", "3"},
		{"read", "user", "g", "2"},
		{"read", "user", "h", "3"},
	}, ours)
}

// TestRewindSteps checks that RewindSteps undoes the steps counted since
// MarkSteps, in both the evaluation's counter and the shared budget.
func TestRewindSteps(t *testing.T) {
	env := testEnv(t)
	env.Runtime.SetStepBudget(1_000_000)
	var mark lisp.StepMark
	var before, during int64
	env.AddBuiltins(true,
		elpsutil.Function("mark", lisp.Formals(), func(env *lisp.LEnv, _ *lisp.LVal) *lisp.LVal {
			mark = env.Runtime.MarkSteps()
			before = env.Runtime.TotalSteps()
			return lisp.Nil()
		}),
		elpsutil.Function("rewind", lisp.Formals(), func(env *lisp.LEnv, _ *lisp.LVal) *lisp.LVal {
			during = env.Runtime.TotalSteps()
			env.Runtime.RewindSteps(mark)
			return lisp.Nil()
		}),
	)
	v := env.LoadString("test", `(progn (mark) (dotimes (i 100) (+ i 1)) (rewind))`)
	require.NotEqual(t, lisp.LError, v.Type, "%v", v)
	assert.Greater(t, during, before+100)
	assert.Equal(t, before, env.Runtime.TotalSteps())
}

func TestStepsFit(t *testing.T) {
	rt := &lisp.Runtime{}
	assert.True(t, rt.StepsFit(1<<40), "no limit")
	assert.False(t, rt.StepsFit(-1))
	rt.SetStepBudget(100)
	assert.True(t, rt.StepsFit(100))
	assert.False(t, rt.StepsFit(101))
	env := testEnv(t)
	env.Runtime.SetStepBudget(1000)
	var fit, over bool
	env.AddBuiltins(true, elpsutil.Function("probe", lisp.Formals(), func(env *lisp.LEnv, _ *lisp.LVal) *lisp.LVal {
		_, used := env.Runtime.StepBudget()
		fit = env.Runtime.StepsFit(1000 - used)
		over = env.Runtime.StepsFit(1001 - used)
		return lisp.Nil()
	}))
	v := env.LoadString("test", `(progn (dotimes (i 10) (+ i 1)) (probe))`)
	require.NotEqual(t, lisp.LError, v.Type, "%v", v)
	assert.True(t, fit)
	assert.False(t, over)
}
