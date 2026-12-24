// Copyright © 2026 The ELPS authors

package lisp_test

import (
	"strings"
	"testing"

	"github.com/stretchr/testify/assert"
	"github.com/stretchr/testify/require"

	"github.com/luthersystems/elps/lisp"
	"github.com/luthersystems/elps/lisp/lisplib"
	"github.com/luthersystems/elps/parser"
)

func canonicalEnv(t *testing.T) *lisp.LEnv {
	t.Helper()
	env := lisp.NewEnv(nil)
	env.Runtime.Reader = parser.NewReader()
	require.True(t, lisp.InitializeUserEnv(env).IsNil())
	require.True(t, lisplib.LoadLibrary(env).IsNil())
	require.True(t, env.InPackage(lisp.String(lisp.DefaultUserPackage)).IsNil())
	v := env.LoadString("setup.lisp", `(defmacro reads-x () (quasiquote (list x)))
(defmacro same (form) form)`)
	require.False(t, v.IsError(), "%v", v)
	return env
}

func readForm(t *testing.T, env *lisp.LEnv, src string) *lisp.LVal {
	t.Helper()
	forms, err := env.Runtime.Reader.Read("form.lisp", strings.NewReader(src))
	require.NoError(t, err, src)
	require.Len(t, forms, 1, src)
	return forms[0]
}

func canonical(t *testing.T, env *lisp.LEnv, form *lisp.LVal, local func(string) bool) string {
	t.Helper()
	before := form.String()
	out, err := env.CanonicalForm(form, local)
	require.NoError(t, err)
	require.Equal(t, before, form.String(), "the form must not change")
	return out.String()
}

func TestCanonicalForm(t *testing.T) {
	env := canonicalEnv(t)
	for src, want := range map[string]string{
		`(f x)`:                                      `(f x)`,
		`(lambda (a b) (f b a c))`:                   `(lambda (#1 #2) (f #2 #1 c))`,
		`(let ([a 1] [b a]) (+ a b))`:                `(let ('(#1 1) '(#2 a)) (+ #1 #2))`,
		`(let* ((a 1) (b a)) (+ a b))`:               `(let* ((#1 1) (#2 #1)) (+ #1 #2))`,
		`(let ((a 1)) (let ((a 2)) a) a)`:            `(let ((#1 1)) (let ((#2 2)) #2) #1)`,
		`(progn a (let ((a 1)) a) a)`:                `(progn a (let ((#1 1)) #1) a)`,
		`(let ((a 1)) (set! a 2) (set! b 3))`:        `(let ((#1 1)) (set! #1 2) (set! b 3))`,
		`(labels ((go (n) (go n))) (go 1))`:          `(labels ((#1 (#2) (#1 #2))) (#1 1))`,
		`(flet ((go (n) (go n))) (go 1))`:            `(flet ((#1 (#2) (go #2))) (#1 1))`,
		`(flet ((if (a) a)) (if 1))`:                 `(flet ((#1 (#2) #2)) (#1 1))`,
		`(let ((f 1)) (funcall (function f)))`:       `(let ((#1 1)) (funcall (function #1)))`,
		`(dotimes (i n) (f i))`:                      `(dotimes (#1 n) (f #1))`,
		`(match v ((list a b) (f b a)) (a a))`:       `(match v ((list #1 #2) (f #2 #1)) (#3 #3))`,
		`(let (((list a b) v)) (f b a))`:             `(let (((list #1 #2) v)) (f #2 #1))`,
		`(lambda (a &optional b &rest c) (f a b c))`: `(lambda (#1 &optional #2 &rest #3) (f #1 #2 #3))`,
		// A caller writes the name of a &key parameter.
		`(lambda (a &key b) (f a b))`: `(lambda (#1 &key b) (f #1 b))`,
		// A #^ function's parameter names say what it takes.
		`(let ((a 1)) #^(f a %2 %1))`: `(let ((#1 1)) (lisp:expr (f #1 %2 %1)))`,
		`(defun top (a) (top a))`:     `(defun top (#1) (top #1))`,
		// A name whose use is not known stays, wherever it is bound.
		`(let ((x 1) (y 2)) (list 'x y))`:                    `(let ((x 1) (#1 2)) (list 'x #1))`,
		`(let ((x 1) (y 2)) (quasiquote (x (unquote y))))`:   `(let ((x 1) (#1 2)) (quasiquote (x (unquote #1))))`,
		`(let ((x 1) (y 2)) (same (list x)) y)`:              `(let ((x 1) (#1 2)) (same (list x)) #1)`,
		`(macrolet ((m (a) a)) (let ((x 1) (y 2)) (m x) y))`: `(macrolet ((m (#1) #1)) (let ((x 1) (#2 2)) (m x) #2))`,
		`(lambda (_ _ a) a)`:                                 `(lambda (_ _ #1) #1)`,
	} {
		assert.Equal(t, want, canonical(t, env, readForm(t, env, src), nil), src)
	}
}

// TestCanonicalFormDifferent: code that does different things must not have
// one canonical form.
func TestCanonicalFormDifferent(t *testing.T) {
	env := canonicalEnv(t)
	for _, tc := range [][2]string{
		// What numbering every generated-looking name in the text missed.
		{`(gen00000001 x)`, `(gen00000002 x)`},
		{`(lambda (a b) (f a b))`, `(lambda (a b) (f b a))`},
		{`(lambda (a) (lambda (b) a))`, `(lambda (a) (lambda (b) b))`},
		{`(lambda (a) (f a))`, `(lambda (a) (f b))`},
		{`(lambda (&key a) a)`, `(lambda (&key b) b)`},
		{`(let ((x 1) (y 2)) (eval 'x))`, `(let ((y 1) (x 2)) (eval 'x))`},
		// reads-x expands to a use of the local x, but its call does not say
		// so.  Expanding first does.
		{`(let ((x 1)) (macrolet ((m () (quasiquote x))) (m)))`, `(let ((y 1)) (macrolet ((m () (quasiquote x))) (m)))`},
		{`(let ((x 1) (y 2)) (macrolet ((m () (quasiquote x))) (m)))`, `(let ((y 1) (x 2)) (macrolet ((m () (quasiquote x))) (m)))`},
		{`(f "a")`, `(f a)`},
	} {
		a, b := canonical(t, env, readForm(t, env, tc[0]), nil), canonical(t, env, readForm(t, env, tc[1]), nil)
		assert.NotEqual(t, a, b, "%s and %s", tc[0], tc[1])
	}
}

// TestCanonicalFormExpanded: a gensym's counter, and only that, drops out of
// expanded code.
func TestCanonicalFormExpanded(t *testing.T) {
	env := canonicalEnv(t)
	v := env.LoadString("m.lisp", `(defmacro twice (form)
  (let ([v (gensym)]) (quasiquote (let ([(unquote v) (unquote form)]) (+ (unquote v) (unquote v))))))`)
	require.False(t, v.IsError(), "%v", v)
	expand := func(src string) *lisp.LVal {
		out := env.MacroExpandAll(readForm(t, env, src))
		require.False(t, out.IsError(), "%v", out)
		return out
	}
	a, b := expand(`(twice (f 1))`), expand(`(twice (f 1))`)
	require.NotEqual(t, a.String(), b.String(), "gensym counts")
	assert.Equal(t, canonical(t, env, a, nil), canonical(t, env, b, nil))
	assert.NotEqual(t, canonical(t, env, a, nil), canonical(t, env, expand(`(twice (g 1))`), nil))
	// An unhygienic macro reads the caller's local once it is expanded.
	x, y := expand(`(let ((x 1) (y 2)) (reads-x))`), expand(`(let ((y 1) (x 2)) (reads-x))`)
	assert.NotEqual(t, canonical(t, env, x, nil), canonical(t, env, y, nil))
}

func TestCanonicalFormLocal(t *testing.T) {
	env := canonicalEnv(t)
	local := func(name string) bool { return strings.HasPrefix(name, "flow.") }
	got := canonical(t, env, readForm(t, env, `(f flow.b (lambda (a) (g a flow.a flow.b)) 'flow.a other)`), local)
	assert.Equal(t, `(f #1 (lambda (#2) (g #2 #3 #1)) '#3 other)`, got)
}

func TestCanonicalFormFunction(t *testing.T) {
	env := canonicalEnv(t)
	fn := env.LoadString("f.lisp", `(let ((n 1)) (lambda (a) (+ a n)))`)
	require.Equal(t, lisp.LFun, fn.Type)
	assert.Equal(t, `(lisp:lambda (#1) (+ #1 n))`, canonical(t, env, fn, nil))
}

// TestCanonicalFormForeignSymbol: Go code can name a symbol #1, which must
// not read as a numbered local.
func TestCanonicalFormForeignSymbol(t *testing.T) {
	env := canonicalEnv(t)
	lambda := func(use string) *lisp.LVal {
		return lisp.SExpr([]*lisp.LVal{lisp.Symbol("lambda"), lisp.SExpr([]*lisp.LVal{lisp.Symbol("a")}), lisp.Symbol(use)})
	}
	assert.Equal(t, `(lambda (#1) #1)`, canonical(t, env, lambda("a"), nil))
	assert.Equal(t, `(lambda (#1) ##1)`, canonical(t, env, lambda("#1"), nil))
}

// TestCanonicalFormShared: one node used in two scopes has a name for each,
// and the input is left alone.
func TestCanonicalFormShared(t *testing.T) {
	env := canonicalEnv(t)
	x := lisp.Symbol("x")
	inner := lisp.SExpr([]*lisp.LVal{lisp.Symbol("lambda"), lisp.SExpr([]*lisp.LVal{x}), x})
	form := lisp.SExpr([]*lisp.LVal{lisp.Symbol("lambda"), lisp.SExpr([]*lisp.LVal{x}), x, inner, inner})
	assert.Equal(t, `(lambda (#1) #1 (lambda (#2) #2) (lambda (#3) #3))`, canonical(t, env, form, nil))
}

func TestCanonicalFormTooLarge(t *testing.T) {
	env := canonicalEnv(t)
	// Doubling: 2^40 nodes when written out.
	form := lisp.Symbol("x")
	for range 40 {
		form = lisp.SExpr([]*lisp.LVal{lisp.Symbol("list"), form, form})
	}
	_, err := env.CanonicalForm(form, nil)
	require.Error(t, err)
	// A list that holds itself.
	loop := lisp.SExpr([]*lisp.LVal{lisp.Symbol("list"), nil})
	loop.Cells[1] = loop
	_, err = env.CanonicalForm(loop, nil)
	require.Error(t, err)
}
