// Copyright © 2026 The ELPS authors

package lisp_test

import (
	"strings"
	"testing"

	"github.com/luthersystems/elps/lisp"
	"github.com/stretchr/testify/assert"
	"github.com/stretchr/testify/require"
)

// checkClosure evaluates src, whose value must be a lambda, and returns
// the messages CheckClosure reports for it.
func checkClosure(t *testing.T, env *lisp.LEnv, src string) []string {
	t.Helper()
	fn := env.LoadString("test", src)
	require.NoError(t, lisp.GoError(fn))
	issues, err := env.CheckClosure(fn)
	require.NoError(t, err)
	out := make([]string, len(issues))
	for i, is := range issues {
		out[i] = is.Message
	}
	return out
}

func TestCheckClosure(t *testing.T) {
	t.Parallel()
	env := newCowTestEnv(t)
	require.NoError(t, lisp.GoError(env.LoadString("test", `
(defun two (a b) (+ a b))
(defun opt (a &optional b) a)
(defun rest (a &rest b) a)
(defun keys (a &key k) a)
(defmacro mac (a) a)
(set 'value 5)
(set '_ 6)`)))
	cases := []struct {
		name string
		src  string
		want []string
	}{
		{"clean", `(let ((x 1)) (lambda (y) (two x y)))`, []string{}},
		{"unbound read", `(lambda () (list missing))`, []string{"reads missing, which is not defined"}},
		{"unbound call", `(lambda () (nope 1))`, []string{"calls nope, which is not defined"}},
		{"not a function", `(lambda () (value 1))`, []string{"calls value, which is bound to a value of type int, not a function"}},
		{"too few", `(lambda () (two 1))`, []string{"calls two with 1 argument(s); two takes 2"}},
		{"too many", `(lambda () (two 1 2 3))`, []string{"calls two with 3 argument(s); two takes 2"}},
		{"optional", `(lambda () (list (opt 1) (opt 1 2) (opt 1 2 3)))`, []string{"calls opt with 3 argument(s); opt takes 1 to 2"}},
		{"rest", `(lambda () (list (rest) (rest 1 2 3)))`, []string{"calls rest with 0 argument(s); rest takes at least 1"}},
		{"keys", `(lambda () (list (keys 1) (keys 1 :k 2) (keys 1 :k)))`, []string{"calls keys with 2 argument(s); keys takes 1 plus keyword pairs"}},
		{"builtin arity", `(lambda () (cons 1))`, []string{"calls cons with 1 argument(s); cons takes 2"}},
		{"set! of a global", `(lambda () (set! nothing 1) (set! value 2))`, []string{"sets nothing, which is not defined"}},
		{"function", `(lambda () (list (function two) (function absent)))`, []string{"reads absent, which is not defined"}},
		{"captured names are locals", `(let ((h (lambda (x) x)) (v 1)) (lambda () (h v 1 2)))`, []string{}},
		{"local bindings", `(lambda (a) (let* ((b a) (c b)) (flet ((f (x) (+ x c))) (labels ((g (n) (g n))) (f (g b))))))`, []string{}},
		{"let scope", `(lambda () (let ((a 1) (b a)) b))`, []string{"reads a, which is not defined"}},
		{"flet scope", `(lambda () (flet ((f (x) (f x))) (f 1)))`, []string{"calls f, which is not defined"}},
		{"cond and handler-bind", `(lambda (x) (cond ((two x) (gone)) (:else x)) (handler-bind ((error (lambda (c &rest _) (lost c)))) x))`,
			[]string{"calls gone, which is not defined", "calls lost, which is not defined", "calls two with 1 argument(s); two takes 2"}},
		{"macro arguments are not code", `(lambda () (mac (anything at all)) (mac 1 2))`, []string{"calls mac with 2 argument(s); mac takes 1"}},
		{"quoted data", `(lambda () '(missing 1 2) (quote (also missing)))`, []string{}},
		{"thread steps", `(lambda (x) (thread-first x (two 1)) (thread-last x (two)) (thread-first x (two 1 2)))`,
			[]string{"calls two with 1 argument(s); two takes 2", "calls two with 3 argument(s); two takes 2"}},
		{"thread initial value", `(lambda (x) (thread-first (two 1 2) (two 1) two) (thread-first (two 1) (thread-last x (two 1)) (opt)))`,
			[]string{"calls two with 1 argument(s); two takes 2"}},
		{"qualified", `(lambda () (lisp:cons 1 2) (user:two 1 2) (user:gone) (nopkg:x))`,
			[]string{"calls nopkg:x, which is not defined", "calls user:gone, which is not defined"}},
		{"dotimes", `(lambda () (dotimes (i 3) (two i i)))`, []string{}},
		{"builtin macro expands", `(lambda (m) (get-default m "k" (absent)) (trace (two 1)))`,
			[]string{"calls absent, which is not defined", "calls two with 1 argument(s); two takes 2"}},
		{"builtin macro arity", `(lambda (m) (curry-function))`, []string{"calls curry-function with 0 argument(s); curry-function takes at least 1"}},
		// get-default is a special operator (luthersystems/elps#944): the
		// check reads its three arguments as code and, as for if or
		// default, leaves its arity to the evaluator.
		{"get-default arguments are code", `(lambda (m) (get-default (gone m) (two 1) (absent)) (get-default m))`,
			[]string{"calls absent, which is not defined", "calls gone, which is not defined", "calls two with 1 argument(s); two takes 2"}},
		{"with-cleanup and while", `(lambda () (with-cleanup ((cleanup)) (while (cond1) (body))))`,
			[]string{"calls body, which is not defined", "calls cleanup, which is not defined", "calls cond1, which is not defined"}},
		{"quasiquote holes", "(lambda (x) (quasiquote (a (unquote (b x)) (unquote-splicing c))))",
			[]string{"calls b, which is not defined", "reads c, which is not defined"}},
		// _ binds nothing: every read of it fails, whatever binds _, and
		// (set! _ v) discards v.
		{"blank read", `(lambda (_ x) (list _ x))`, []string{"reads _, and _ binds nothing"}},
		{"blank repeated", `(lambda (_ _ id) id)`, []string{}},
		{"blank call", `(lambda () (_ 1))`, []string{"calls _, and _ binds nothing"}},
		{"blank qualified", `(lambda () user:_)`, []string{"reads user:_, and _ binds nothing"}},
		{"blank set!", `(lambda (x) (set! _ x) x)`, []string{}},
		{"blank keyword", `(lambda () :_)`, []string{}},
		{"sorted and once", `(lambda () (zz) (aa) (zz) (aa 1))`, []string{"calls aa, which is not defined", "calls zz, which is not defined"}},
	}
	for _, c := range cases {
		got := checkClosure(t, env, c.src)
		assert.Equal(t, c.want, got, c.name)
	}
}

// A closure's globals resolve in its own package, and the check reads the
// current bindings: a rebinding after the closure was made is what it
// checks against.
func TestCheckClosureCurrentBindings(t *testing.T) {
	t.Parallel()
	env := newCowTestEnv(t)
	fn := env.LoadString("test", `
(in-package 'other)
(defun helper (a) a)
(lambda () (helper 1))`)
	require.NoError(t, lisp.GoError(fn))
	require.NoError(t, lisp.GoError(env.LoadString("test", `(in-package 'user)`)))
	issues, err := env.CheckClosure(fn)
	require.NoError(t, err)
	assert.Empty(t, issues)
	require.NoError(t, lisp.GoError(env.LoadString("test", `(in-package 'other) (defun helper (a b) a) (in-package 'user)`)))
	issues, err = env.CheckClosure(fn)
	require.NoError(t, err)
	assert.Equal(t, []lisp.ClosureIssue{{Name: "helper", Kind: lisp.ClosureArity, Use: lisp.ClosureCalls, Args: 1, Takes: "2", Message: "calls helper with 1 argument(s); helper takes 2"}}, issues)
}

// An embedder words a finding from the fields, so each one must hold what
// the Message says.
func TestCheckClosureFields(t *testing.T) {
	t.Parallel()
	env := newCowTestEnv(t)
	require.NoError(t, lisp.GoError(env.LoadString("test", `(defun one-or-two (a &optional b) a) (set 'value 1)`)))
	for _, tt := range []struct {
		src  string
		want lisp.ClosureIssue
	}{
		{`(lambda () (list missing))`, lisp.ClosureIssue{Name: "missing", Kind: lisp.ClosureUnbound, Use: lisp.ClosureReads}},
		{`(lambda () (list (function missing)))`, lisp.ClosureIssue{Name: "missing", Kind: lisp.ClosureUnbound, Use: lisp.ClosureReads}},
		{`(lambda () (missing 1))`, lisp.ClosureIssue{Name: "missing", Kind: lisp.ClosureUnbound, Use: lisp.ClosureCalls}},
		{`(lambda () (set! missing 1))`, lisp.ClosureIssue{Name: "missing", Kind: lisp.ClosureUnbound, Use: lisp.ClosureSets}},
		{`(lambda () (list _))`, lisp.ClosureIssue{Name: "_", Kind: lisp.ClosureUnbound, Use: lisp.ClosureReads}},
		{`(lambda () (value 1 2))`, lisp.ClosureIssue{Name: "value", Kind: lisp.ClosureNotFunction, Use: lisp.ClosureCalls, Args: 2}},
		{`(lambda () (one-or-two))`, lisp.ClosureIssue{Name: "one-or-two", Kind: lisp.ClosureArity, Use: lisp.ClosureCalls, Takes: "1 to 2"}},
	} {
		fn := env.LoadString("test", tt.src)
		require.NoError(t, lisp.GoError(fn), tt.src)
		issues, err := env.CheckClosure(fn)
		require.NoError(t, err, tt.src)
		require.Len(t, issues, 1, tt.src)
		got := issues[0]
		assert.True(t, strings.HasPrefix(got.Message, got.Use.String()+" "+got.Name), "%s: %s", tt.src, got.Message)
		assert.Contains(t, got.Message, got.Takes, tt.src)
		got.Message = ""
		assert.Equal(t, tt.want, got, tt.src)
	}
}

func TestCheckClosureRefuses(t *testing.T) {
	t.Parallel()
	env := newCowTestEnv(t)
	for _, src := range []string{`1`, `'cons`, `(lambda () 1)`} {
		v := env.LoadString("test", src)
		require.NoError(t, lisp.GoError(v))
		if v.Type == lisp.LSymbol {
			v = env.Get(v)
		}
		_, err := env.CheckClosure(v)
		if v.Type == lisp.LFun && v.Builtin() == nil {
			require.NoError(t, err)
			continue
		}
		require.Error(t, err, src)
		assert.Contains(t, err.Error(), "not a lambda")
	}
}

// The walk charges steps, so a step budget stops it.
func TestCheckClosureChargesSteps(t *testing.T) {
	t.Parallel()
	env := newCowTestEnv(t)
	fn := env.LoadString("test", `(lambda () (list (list (list 1)) (list (list 2)) (list (list 3))))`)
	require.NoError(t, lisp.GoError(fn))
	env.Runtime.SetStepBudget(1000)
	before := env.Runtime.TotalSteps()
	_, err := env.CheckClosure(fn)
	require.NoError(t, err)
	assert.Equal(t, int64(8), env.Runtime.TotalSteps()-before, "one step per list walked")
	env.Runtime.SetStepBudget(2)
	_, err = env.CheckClosure(fn)
	require.Error(t, err)
	assert.Contains(t, err.Error(), "step budget exceeded")
}

// Steps an earlier evaluation left do not count against the check's step
// limit, and the builtin macros it expands do not reset its count.
func TestCheckClosureStepLimit(t *testing.T) {
	t.Parallel()
	env := newCowTestEnv(t)
	require.NoError(t, lisp.GoError(lisp.WithMaxSteps(1000)(env)))
	fn := env.LoadString("test", `(lambda (m) (trace (list (list (list 1)))) (trace (list (list (list 2)))) (list (list (list 3))))`)
	require.NoError(t, lisp.GoError(fn))
	_, err := env.CheckClosure(fn)
	require.NoError(t, err)
	steps := env.Runtime.Steps()
	require.Greater(t, steps, int64(10))

	require.NoError(t, lisp.GoError(lisp.WithMaxSteps(steps)(env)))
	require.NoError(t, lisp.GoError(env.LoadString("test", `(dotimes (i 3) i)`)))
	require.Positive(t, env.Runtime.Steps())
	_, err = env.CheckClosure(fn)
	require.NoError(t, err, "the earlier evaluation's steps do not count")

	require.NoError(t, lisp.GoError(lisp.WithMaxSteps(steps-1)(env)))
	_, err = env.CheckClosure(fn)
	require.Error(t, err, "a macro expansion does not reset the count")
	assert.Contains(t, err.Error(), "step limit exceeded")
}
