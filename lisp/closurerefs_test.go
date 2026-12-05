// Copyright © 2026 The ELPS authors

package lisp_test

import (
	"fmt"
	"testing"

	"github.com/luthersystems/elps/lisp"
	"github.com/stretchr/testify/assert"
	"github.com/stretchr/testify/require"
)

// closureRefs evaluates src, whose value must be a lambda, and returns the
// refs ClosureRefs reports for it as "kind name" strings, and the captured
// names.
func closureRefs(t *testing.T, env *lisp.LEnv, src string) ([]string, []string) {
	t.Helper()
	fn := env.LoadString("test", src)
	require.NoError(t, lisp.GoError(fn))
	refs, captured, err := env.ClosureRefs(fn)
	require.NoError(t, err)
	kinds := map[lisp.ClosureRefKind]string{lisp.ClosureRefRead: "read", lisp.ClosureRefCall: "call",
		lisp.ClosureRefSet: "set", lisp.ClosureRefMacro: "macro"}
	out := make([]string, len(refs))
	for i, r := range refs {
		bound := ""
		if r.Value == nil {
			bound = " (unbound)"
		}
		out[i] = fmt.Sprintf("%s %s%s", kinds[r.Kind], r.Name, bound)
	}
	names := make([]string, len(captured))
	for i, c := range captured {
		require.Equal(t, lisp.ClosureRefCaptured, c.Kind)
		require.NotNil(t, c.Value)
		names[i] = c.Name + "=" + c.Value.String()
	}
	return out, names
}

func TestClosureRefs(t *testing.T) {
	t.Parallel()
	env := newCowTestEnv(t)
	require.NoError(t, lisp.GoError(env.LoadString("test", `
(defun two (a b) (+ a b))
(defmacro mac (a) a)
(set 'value 5)
(set 'table (sorted-map "a" 1))`)))
	cases := []struct {
		name     string
		src      string
		want     []string
		captured []string
	}{
		{"calls and reads", `(lambda (x) (two x value))`, []string{"call two", "read value"}, nil},
		{"builtin calls", `(lambda (x) (get table x))`, []string{"call get", "read table"}, nil},
		{"locals are not globals", `(lambda (x) (let ((y x)) (flet ((f (z) (+ z y))) (f x))))`, []string{"call +"}, nil},
		{"set! of a global", `(lambda () (set! value 2))`, []string{"set value"}, nil},
		{"set builtin is a call", `(lambda () (set 'value 2))`, []string{"call set"}, nil},
		{"function names", `(lambda () (map 'list (function two) '(1)))`, []string{"call map", "read two"}, nil},
		{"lisp macro arguments are not walked", `(lambda () (mac (two 1 2)))`, []string{"macro mac"}, nil},
		{"builtin macros expand", `(lambda (m) (get-default m "k" (two 1 2)))`, []string{"call two"}, nil},
		{"nested lambdas are walked", `(lambda (xs) (map 'list (lambda (x) (two x value)) xs))`,
			[]string{"call map", "call two", "read value"}, nil},
		{"unbound", `(lambda () (nope missing))`, []string{"read missing (unbound)", "call nope (unbound)"}, nil},
		{"qualified", `(lambda () (lisp:cons 1 2) (user:two 1 2))`, []string{"call lisp:cons", "call user:two"}, nil},
		{"each ref once", `(lambda () (two 1 2) (two 3 4) value value)`, []string{"call two", "read value"}, nil},
		{"captured", `(let ((h (lambda (x) x)) (v 1)) (lambda () (h v)))`, []string{}, []string{"v=1"}},
		{"innermost capture wins", `(let ((v 1)) (let ((v 2)) (lambda () v)))`, []string{}, []string{"v=2"}},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			got, captured := closureRefs(t, env, tc.src)
			assert.Equal(t, tc.want, append([]string{}, got...))
			for _, c := range tc.captured {
				assert.Contains(t, captured, c)
			}
		})
	}
}

// TestClosureRefsLeavesCounters pins that ClosureRefs gives back the steps
// its walk charges and the gensym names its builtin macro expansions take.
// An embedder calls it in the middle of a transaction, where the step count
// and every later gensym name must be the same as if the walk had not run,
// or peers that cached differently would disagree on the result.
func TestClosureRefsLeavesCounters(t *testing.T) {
	t.Parallel()
	const src = `(lambda (x) (trace (curry-function + x)) (list 1 2 3))`
	walked, plain := newCowTestEnv(t), newCowTestEnv(t)
	for _, env := range []*lisp.LEnv{walked, plain} {
		require.NoError(t, lisp.GoError(env.LoadString("test", src)))
	}
	fn := walked.LoadString("test", src)
	plain.LoadString("test", src)
	steps := walked.Runtime.TotalSteps()
	_, _, err := walked.ClosureRefs(fn)
	require.NoError(t, err)
	assert.Equal(t, steps, walked.Runtime.TotalSteps(), "steps")
	assert.Equal(t, plain.GenSym().Str, walked.GenSym().Str, "next gensym")
}
