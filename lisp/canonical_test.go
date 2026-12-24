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
(defmacro same (form) form)
(defun plain (form) form)`)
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
	out, err := env.CanonicalText(form, local)
	require.NoError(t, err)
	require.Equal(t, before, form.String(), "the form must not change")
	return out
}

func TestCanonicalText(t *testing.T) {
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
		`(let ((x 1) (y 2)) (same (list x)) y)`:              `(let ((x 1) (y 2)) (same (list x)) y)`,
		`(macrolet ((m (a) a)) (let ((x 1) (y 2)) (m x) y))`: `(macrolet ((m (a) a)) (let ((x 1) (y 2)) (m x) y))`,
		`(lambda (_ _ a) a)`:                                 `(lambda (_ _ #1) #1)`,
		// A form with a macro or eval in it can use a local it does not show.
		`(let ((x 1)) (macrolet ((m () (helper))) (m)))`:        `(let ((x 1)) (macrolet ((m () (helper))) (m)))`,
		`(let ((x 1)) (macrolet ((m () (helper))) x))`:          `(let ((#1 1)) (macrolet ((#2 () (helper))) #1))`,
		`(progn (f (lambda (x) (m))) (defmacro m () (helper)))`: `(progn (f (lambda (x) (m))) (defmacro m () (helper)))`,
		`(progn (f (lambda (x) x)) (defmacro m (y) y))`:         `(progn (f (lambda (#1) #1)) (defmacro m (#2) #2))`,
		`(let ((x 1)) (thread-first x (if 1 2)))`:               `(let ((x 1)) (thread-first x (if 1 2)))`,
		`(lambda (f x) (f x) ((f 1) x))`:                        `(lambda (#1 #2) (#1 #2) ((#1 1) #2))`,
		`(let ((f plain) (x 1)) (f x))`:                         `(let ((#1 plain) (#2 1)) (#1 #2))`,
		`(list (lambda (x) x) same)`:                            `(list (lambda (x) x) same)`,
		// In data, the name of a macro is a symbol like any other.
		`(let ((x 1)) (get x 'when))`:            `(let ((#1 1)) (get #1 'when))`,
		`(let ((a 1)) (expr (let ((%1 a)) %1)))`: `(let ((#1 1)) (expr (let ((%1 #1)) %1)))`,
		// A let* has one scope, so f reads the second a.
		`(let* ((a 1) (f (lambda () a)) (a 2)) (f))`: `(let* ((#1 1) (#2 (lambda () #1)) (#1 2)) (#2))`,
		// Code that fails is not read as code that works.
		`(lambda (a a) a)`:      `(lambda (#1 #1) #1)`,
		`(lambda (true) true)`:  `(lambda (true) true)`,
		`(list 1 1.0 -2 "a b")`: `(list 1 #float:0x1p+00 -2 "a b")`,
	} {
		assert.Equal(t, want, canonical(t, env, readForm(t, env, src), nil), src)
	}
}

// TestCanonicalTextDifferent: code that does different things must not have
// one text.
func TestCanonicalTextDifferent(t *testing.T) {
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
		{`(f 1)`, `(f 1.0)`},
		{`(f 0.0)`, `(f -0.0)`},
		{`(let ((x 1) (y 2)) (reads-x))`, `(let ((y 1) (x 2)) (reads-x))`},
		{`(let ((x 1) (y 2) (m reads-x)) (m))`, `(let ((y 1) (x 2) (m reads-x)) (m))`},
		{`(let ((x 1) (y 2)) ((function reads-x)))`, `(let ((y 1) (x 2)) ((function reads-x)))`},
		{`(lambda (a a) a)`, `(lambda (a b) b)`},
		// eval runs its argument in the scope around the call.
		{`(let ((x 1) (y 2)) (eval '(reads-x)))`, `(let ((y 1) (x 2)) (eval '(reads-x)))`},
		{`(let ((x 1) (y 2)) (eval (helper)))`, `(let ((y 1) (x 2)) (eval (helper)))`},
		{`(let ((x 1) (y 2) (e eval)) (e (helper)))`, `(let ((y 1) (x 2) (e eval)) (e (helper)))`},
		{`(let ((x 1) (y 2) (user:reads-x 3)) (user:reads-x))`, `(let ((y 1) (x 2) (user:reads-x 3)) (user:reads-x))`},
		{`(let* ((a 1) (f (lambda () a)) (a 2)) (f))`, `(let* ((a 1) (f (lambda () a)) (b 2)) (f))`},
		// A macro that is a value, or defined below its use, or qualified.
		{`(let ((x 1) (y 2)) (macrolet ((m () (helper))) (let ((f m)) (f))))`, `(let ((y 1) (x 2)) (macrolet ((m () (helper))) (let ((f m)) (f))))`},
		{`(let ((x 1) (y 2)) (macrolet ((m () (helper))) ((function m))))`, `(let ((y 1) (x 2)) (macrolet ((m () (helper))) ((function m))))`},
		{`(progn (defun g () (let ((f m) (x 1) (y 2)) (f))) (defmacro m () (helper)))`, `(progn (defun g () (let ((f m) (y 1) (x 2)) (f))) (defmacro m () (helper)))`},
		{`(let ((x 1) (y 2)) (flet ((f () 1)) (f) (set! f reads-x)))`, `(let ((y 1) (x 2)) (flet ((f () 1)) (f) (set! f reads-x)))`},
		{`(progn (defmacro m () (helper)) (let ((x 1) (y 2)) (user:m)))`, `(progn (defmacro m () (helper)) (let ((y 1) (x 2)) (user:m)))`},
		{`(let ((x 1) (y 2)) (funcall eval '(reads-x)))`, `(let ((y 1) (x 2)) (funcall eval '(reads-x)))`},
		{`(let ((x 1) (y 2)) (funcall 'eval (helper)))`, `(let ((y 1) (x 2)) (funcall 'eval (helper)))`},
		{`(let ((x 1) (y 2)) (thread-last (helper) (funcall eval)))`, `(let ((y 1) (x 2)) (thread-last (helper) (funcall eval)))`},
		{`(let ((x 1) (y 2)) ((builtin 'lisp:eval) (helper)))`, `(let ((y 1) (x 2)) ((builtin 'lisp:eval) (helper)))`},
		{`(let ((f car)) (eval '(set! f reads-x)) (let ((x 1) (y 2)) (f)))`, `(let ((f car)) (eval '(set! f reads-x)) (let ((y 1) (x 2)) (f)))`},
		{`(let ((f (same reads-x))) (let ((x 1) (y 2)) (f)))`, `(let ((f (same reads-x))) (let ((y 1) (x 2)) (f)))`},
		{`(let ((x 1) (y 2)) (set! user:plain reads-x) (plain))`, `(let ((y 1) (x 2)) (set! user:plain reads-x) (plain))`},
		{`(let ((x 1) (y 2)) (set 'plain reads-x) (plain))`, `(let ((y 1) (x 2)) (set 'plain reads-x) (plain))`},
		{`(let ((x 1) (y 2)) (set! plain reads-x) (plain))`, `(let ((y 1) (x 2)) (set! plain reads-x) (plain))`},
		{`#^(f %1)`, `#^(f %2)`},
	} {
		a, b := canonical(t, env, readForm(t, env, tc[0]), nil), canonical(t, env, readForm(t, env, tc[1]), nil)
		assert.NotEqual(t, a, b, "%s and %s", tc[0], tc[1])
	}
}

// TestCanonicalTextExpanded: a gensym's counter, and only that, drops out of
// expanded code.
func TestCanonicalTextExpanded(t *testing.T) {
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

func TestCanonicalTextLocal(t *testing.T) {
	env := canonicalEnv(t)
	local := func(name string) bool { return strings.HasPrefix(name, "flow.") }
	got := canonical(t, env, readForm(t, env, `(f flow.b (lambda (a) (g a flow.a flow.b)) 'flow.a other)`), local)
	assert.Equal(t, `(f #1 (lambda (#2) (g #2 #3 #1)) '#3 other)`, got)
	got = canonical(t, env, readForm(t, env, `(f flow.b (reads-x))`), local)
	assert.Equal(t, `(f flow.b (reads-x))`, got)
}

func TestCanonicalTextFunction(t *testing.T) {
	env := canonicalEnv(t)
	fn := env.LoadString("f.lisp", `(let ((n 1)) (lambda (a) (+ a n)))`)
	require.Equal(t, lisp.LFun, fn.Type)
	assert.Equal(t, `(lisp:lambda (#1) (+ #1 n))`, canonical(t, env, fn, nil))
}

// TestCanonicalTextForeignSymbol: Go code can name a symbol #1, which must
// not read as a numbered local.
func TestCanonicalTextForeignSymbol(t *testing.T) {
	env := canonicalEnv(t)
	lambda := func(use string) *lisp.LVal {
		return lisp.SExpr([]*lisp.LVal{lisp.Symbol("lambda"), lisp.SExpr([]*lisp.LVal{lisp.Symbol("a")}), lisp.Symbol(use)})
	}
	assert.Equal(t, `(lambda (#1) #1)`, canonical(t, env, lambda("a"), nil))
	assert.Equal(t, `(lambda (#1) |"#1")`, canonical(t, env, lambda("#1"), nil))
}

// TestCanonicalTextShared: one node used in two scopes has a name for each,
// and the input is left alone.
func TestCanonicalTextShared(t *testing.T) {
	env := canonicalEnv(t)
	x := lisp.Symbol("x")
	inner := lisp.SExpr([]*lisp.LVal{lisp.Symbol("lambda"), lisp.SExpr([]*lisp.LVal{x}), x})
	form := lisp.SExpr([]*lisp.LVal{lisp.Symbol("lambda"), lisp.SExpr([]*lisp.LVal{x}), x, inner, inner})
	assert.Equal(t, `(lambda (#1) #1 (lambda (#2) #2) (lambda (#3) #3))`, canonical(t, env, form, nil))
}

func TestCanonicalTextTooLarge(t *testing.T) {
	env := canonicalEnv(t)
	// Doubling: 2^40 nodes when written out.
	form := lisp.Symbol("x")
	for range 40 {
		form = lisp.SExpr([]*lisp.LVal{lisp.Symbol("list"), form, form})
	}
	_, err := env.CanonicalText(form, nil)
	require.Error(t, err)
	// A list that holds itself.
	loop := lisp.SExpr([]*lisp.LVal{lisp.Symbol("list"), nil})
	loop.Cells[1] = loop
	_, err = env.CanonicalText(loop, nil)
	require.Error(t, err)
	// Many uses inside many scopes.
	uses := []*lisp.LVal{lisp.Symbol("f")}
	for range 50000 {
		uses = append(uses, lisp.Symbol("x"))
	}
	form = lisp.SExpr(uses)
	for range 4000 {
		form = lisp.SExpr([]*lisp.LVal{lisp.Symbol("lambda"), lisp.SExpr(nil), lisp.SExpr([]*lisp.LVal{lisp.Symbol("f"), lisp.Symbol("x")}), form})
	}
	_, err = env.CanonicalText(form, nil)
	require.Error(t, err)
	// Few nodes, and each writes out a long string.
	form = lisp.String(strings.Repeat("a", 1<<20))
	for range 10 {
		form = lisp.SExpr([]*lisp.LVal{lisp.Symbol("list"), form, form})
	}
	_, err = env.CanonicalText(form, nil)
	require.Error(t, err)
}

// deepList returns v inside n lists.
func deepList(v *lisp.LVal, n int) *lisp.LVal {
	for range n {
		v = lisp.SExpr([]*lisp.LVal{lisp.Symbol("list"), v})
	}
	return v
}

// TestCanonicalTextValues: values that a macro or a host put in code, which
// have no source text, differ when they are different.
func TestCanonicalTextValues(t *testing.T) {
	env := canonicalEnv(t)
	fun := func(name string) *lisp.LVal { return env.Get(lisp.Symbol(name)) }
	symbols := func(names ...string) *lisp.LVal {
		var cells []*lisp.LVal
		for _, name := range names {
			cells = append(cells, lisp.Symbol(name))
		}
		return lisp.SExpr(cells)
	}
	mapOf := func(k string, v *lisp.LVal) *lisp.LVal {
		m := lisp.SortedMap()
		require.True(t, m.MapSet(k, v).IsNil())
		return m
	}
	quote := func(v *lisp.LVal) *lisp.LVal { return lisp.Quote(v) }
	values := map[string]*lisp.LVal{
		"car":           fun("car"),
		"cdr":           fun("cdr"),
		"symbol":        lisp.Symbol("car"),
		"string":        lisp.String("car"),
		"bytes":         lisp.Bytes([]byte("car")),
		"list":          symbols("a", "b"),
		"one symbol":    symbols("a b"),
		"closing":       symbols("a)", "(b"),
		"quoted list":   quote(symbols("a", "b")),
		"quoted twice":  quote(quote(symbols("a", "b"))),
		"array":         lisp.Array(nil, symbols("a", "b").Cells),
		"map":           mapOf("k", lisp.Symbol("a")),
		"map of string": mapOf("k", lisp.String("a")),
		"int":           lisp.Int(1),
		"int symbol":    lisp.Symbol("1"),
		"plus symbol":   lisp.Symbol("+1"),
		"empty symbol":  lisp.Symbol(""),
		"empty list":    symbols(),
		"deep a":        deepList(lisp.Symbol("a"), 5000),
		"deep b":        deepList(lisp.Symbol("b"), 5000),
	}
	seen := map[string]string{}
	for name, v := range values {
		text, err := env.CanonicalText(lisp.SExpr([]*lisp.LVal{lisp.Symbol("f"), v}), nil)
		require.NoError(t, err, name)
		assert.Empty(t, seen[text], "%s has the text of another value: %.80s", name, text)
		seen[text] = name
	}
	// A name in such a value can be a use of the local.
	for _, v := range []*lisp.LVal{values["array"], values["map"]} {
		form := lisp.SExpr([]*lisp.LVal{lisp.Symbol("lambda"), symbols("a", "c"), v})
		assert.Contains(t, canonical(t, env, form, nil), `(lambda (a #1) `)
	}
	// eval and macros as values in the code, not names.
	for _, v := range []*lisp.LVal{fun("eval"), fun("if"), lisp.Array(nil, []*lisp.LVal{fun("eval")})} {
		form := lisp.SExpr([]*lisp.LVal{lisp.Symbol("lambda"), symbols("a", "c"), v})
		assert.Contains(t, canonical(t, env, form, nil), `(lambda (a c) `)
	}
	for name, v := range map[string]*lisp.LVal{
		"native": lisp.Native(1),
		"lambda": env.LoadString("l.lisp", `(lambda (x) x)`),
	} {
		_, err := env.CanonicalText(lisp.SExpr([]*lisp.LVal{lisp.Symbol("f"), v}), nil)
		require.Error(t, err, name)
	}
}

// TestCanonicalTextFunctionScope: the heads in a function's code resolve
// where the function was made, not where it is compared.
func TestCanonicalTextFunctionScope(t *testing.T) {
	env := canonicalEnv(t)
	v := env.LoadString("other.lisp", `(in-package 'other)
(use-package 'lisp)
(defmacro other-macro () 'x)
(export 'in-package-other)
(defun in-package-other (x y) (other-macro))
(in-package 'user)`)
	require.False(t, v.IsError(), "%v", v)
	fn := env.LoadString("get.lisp", `other:in-package-other`)
	require.Equal(t, lisp.LFun, fn.Type, "%v", fn)
	assert.Equal(t, `(lisp:lambda (x y) (other-macro))`, canonical(t, env, fn, nil))

	fn = env.LoadString("l.lisp", `(labels ((reads-x (a) a)) (lambda (x) (reads-x x)))`)
	require.Equal(t, lisp.LFun, fn.Type, "%v", fn)
	assert.Equal(t, `(lisp:lambda (#1) (reads-x #1))`, canonical(t, env, fn, nil))

	// funcall reads a symbol as a global, whatever the function captured.
	fn = env.LoadString("e.lisp", `(let ((eval car)) (lambda (x y) (funcall 'eval (helper))))`)
	require.Equal(t, lisp.LFun, fn.Type, "%v", fn)
	assert.Equal(t, `(lisp:lambda (x y) (funcall 'eval (helper)))`, canonical(t, env, fn, nil))

	stable := env.LoadString("s.lisp", `(stable (lambda (a) (car a)))`)
	require.Equal(t, lisp.LFun, stable.Type, "%v", stable)
	assert.Equal(t, `#stable:(lisp:lambda (#1) (car #1))`, canonical(t, env, stable, nil))

	for _, name := range []string{"car", "if", "same"} {
		_, err := env.CanonicalText(env.Get(lisp.Symbol(name)), nil)
		require.Error(t, err, name)
	}
}

// hostMap is an embedder's Map, which returns its entries in any order.
type hostMap struct {
	lisp.Map
	err     *lisp.LVal
	entries []*lisp.LVal
}

func (m hostMap) Len() int { return len(m.entries) }

func (m hostMap) Entries(buf []*lisp.LVal) *lisp.LVal {
	if m.err != nil {
		return m.err
	}
	copy(buf, m.entries)
	return lisp.Int(len(m.entries))
}

func TestCanonicalTextHostMap(t *testing.T) {
	env := canonicalEnv(t)
	entry := func(k string) *lisp.LVal { return lisp.QExpr([]*lisp.LVal{lisp.String(k), lisp.Int(1)}) }
	a, b := entry("a"), entry("b")
	form := func(m hostMap) *lisp.LVal {
		return lisp.SExpr([]*lisp.LVal{lisp.Symbol("f"), lisp.SortedMapFromData(lisp.NewMapData(m))})
	}
	want := `(f #map('("a" 1) '("b" 1)))`
	for _, entries := range [][]*lisp.LVal{{a, b}, {b, a}} {
		got, err := env.CanonicalText(form(hostMap{entries: entries}), nil)
		require.NoError(t, err)
		assert.Equal(t, want, got)
	}
	_, err := env.CanonicalText(form(hostMap{entries: []*lisp.LVal{a}, err: lisp.Errorf("boom")}), nil)
	require.ErrorContains(t, err, "boom")
}
