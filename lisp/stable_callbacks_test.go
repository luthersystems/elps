// Copyright © 2026 The ELPS authors

package lisp_test

import (
	"fmt"
	"testing"

	"github.com/luthersystems/elps/lisp"

	"github.com/stretchr/testify/assert"
	"github.com/stretchr/testify/require"
)

// The core builtins call a callback the program marked stable with the
// guard on (lisp/stable.go, "Marked callbacks of the core builtins"), so a
// comparator or predicate that breaks its promise fails where it breaks it
// instead of quietly changing the builtin's answer.  Each row runs the same
// call twice: with the callback marked, the write is refused before it
// happens; with it unmarked, the call runs as it always did.
func TestStableCallbacksOfCoreBuiltins(t *testing.T) {
	rows := []struct {
		name string
		call string // a Lisp call of the builtin; f is the callback
		want string // the result with the unmarked callback
	}{
		{"map", "(map 'list f '(1 2 3))", "'(true true true)"},
		{"foldl", "(foldl (lambda (acc x) (f acc x)) 0 '(1 2))", "true"},
		{"foldl direct", "(foldl f 0 '(1 2))", "true"},
		{"foldr", "(foldr f 0 '(1 2))", "true"},
		{"select", "(select 'list f '(1 2))", "'(1 2)"},
		{"reject", "(reject 'list f '(1 2))", "'()"},
		{"all?", "(all? f '(1 2))", "true"},
		{"any?", "(any? f '(1 2))", "true"},
		{"stable-sort comparator", "(stable-sort f (copy '(2 1)))", "'(1 2)"},
		{"stable-sort key", "(stable-sort < (copy '(2 1)) (lambda (x) (f x x) x))", "'(1 2)"},
		{"insert-sorted comparator", "(insert-sorted 'list '(1 3) f 2)", "'(2 1 3)"},
		{"insert-sorted key", "(insert-sorted 'list '(1 3) (lambda (a b) false) 2 f)", "'(1 3 2)"},
		{"search-sorted", "(search-sorted 3 f)", "0"},
	}
	for _, row := range rows {
		t.Run(row.name, func(t *testing.T) {
			env, writes := stableEnv(t)
			// The callback takes one or two arguments and returns true,
			// after a write the guard must refuse.
			mustLoad(t, env, `(defun g (&optional a b) (host-write) true)`)

			mustLoad(t, env, `(set 'f (stable g))`)
			// These rows hand the builtin a lambda that calls f.  The
			// lambda is not marked, and f called from it is a direct
			// call, so nothing is checked.
			if row.name == "foldl" || row.name == "stable-sort key" {
				v := load(t, env, row.call)
				require.False(t, v.IsError(), "%v", v)
				assert.Positive(t, *writes, "a callback the builtin was not handed is not checked")
				return
			}
			v := load(t, env, row.call)
			requireImpure(t, v)
			assert.Equal(t, 0, *writes, "the refused write must not run")
			assert.False(t, env.Runtime.InStable(), "the guard is off after the builtin returns")

			mustLoad(t, env, `(set 'f g)`)
			v = load(t, env, row.call)
			require.False(t, v.IsError(), "%v", v)
			want := mustLoad(t, env, row.want)
			assert.Equal(t, want.String(), v.String())
			assert.Positive(t, *writes, "an unmarked callback runs as before")
		})
	}
}

// A marked comparator that keeps its promise gives the same order as an
// unmarked one, and may read and log.
func TestStableComparatorSorts(t *testing.T) {
	env, _ := stableEnv(t)
	v := mustLoad(t, env, `(stable-sort (stable (lambda (a b) (host-read) (< a b))) (copy '(3 1 2)))`)
	assert.Equal(t, "'(1 2 3)", v.String())
	v = mustLoad(t, env, `(select 'list (stable (lambda (x) (debug-print x) (> x 1))) '(1 2 3))`)
	assert.Equal(t, "'(2 3)", v.String())
}

// The bug the check exists for: a comparator that counts its calls in a
// captured binding gives an order that depends on how the sort compared.
func TestStableComparatorMutationRefused(t *testing.T) {
	env, _ := stableEnv(t)
	mustLoad(t, env, `(set 'n 0)`)
	requireImpure(t, load(t, env, `(stable-sort (stable (lambda (a b) (set! n (+ n 1)) (< a b))) (copy '(3 1 2)))`))
	assert.Equal(t, "0", mustLoad(t, env, `n`).String())
}

// funcall and a direct call run a marked function as the call form does:
// only a callback a builtin was handed is checked.
func TestStableDirectCallUnchecked(t *testing.T) {
	env, writes := stableEnv(t)
	mustLoad(t, env, `(set 'f (stable (lambda () (host-write) 1)))`)
	mustLoad(t, env, `(f)`)
	mustLoad(t, env, `(funcall f)`)
	mustLoad(t, env, `(apply f '())`)
	assert.Equal(t, 3, *writes)
}

// A marked callback inside a stable call stays checked, and the outer
// call's guard is still on when the builtin returns.
func TestStableCallbackNested(t *testing.T) {
	env, writes := stableEnv(t)
	v := load(t, env, `(call-stable (stable (lambda () (map 'list (stable (lambda (x) x)) '(1)) (host-write))))`)
	requireImpure(t, v)
	assert.Equal(t, 0, *writes)
	assert.False(t, env.Runtime.InStable())
}

// The refusal from a builtin's stable callback reaches the program's catch
// forms after the guard is off, and they must still let it through, or an
// ignore-errors around the builtin would hide the broken promise.  A
// forged impure-call stays catchable.
func TestStableCallbackRefusalNotSwallowed(t *testing.T) {
	env, writes := stableEnv(t)
	mustLoad(t, env, `(set 'f (stable (lambda (x) (host-write) x)))`)
	for _, src := range []string{
		`(ignore-errors (map 'list f '(1 2)))`,
		`(try (select 'list f '(1 2)) (catch c 'caught))`,
		`(handler-bind ((condition (lambda (c &rest _) 'caught))) (map 'list f '(1)))`,
		`(ignore-errors (call-stable f 1))`,
	} {
		requireImpure(t, load(t, env, src))
	}
	assert.Equal(t, 0, *writes)
	v := mustLoad(t, env, `(ignore-errors (error 'impure-call "forged"))`)
	assert.True(t, v.IsNil(), "%v", v)
}

// A host builtin that wraps a CallStable error in a Go error must not
// turn the refusal into a plain error that the catch forms swallow: the
// guard's mark survives the wrap, as an internal panic's does.
func TestImpureCallWrappedByHost(t *testing.T) {
	env, writes := stableEnv(t)
	env.AddBuiltins(false, &testBuiltinDef{name: "wrap-stable", formals: lisp.Formals("f"),
		fn: func(env *lisp.LEnv, a *lisp.LVal) *lisp.LVal {
			v, err := env.CallStable(a.Cells[0])
			if err != nil {
				return env.Error(fmt.Errorf("filter: %w", err))
			}
			return v
		}})
	for _, src := range []string{
		`(ignore-errors (wrap-stable (stable (lambda () (host-write)))))`,
		`(handler-bind ((condition (lambda (c &rest _) 'caught))) (wrap-stable (stable (lambda () (host-write)))))`,
	} {
		requireImpure(t, load(t, env, src))
	}
	assert.Equal(t, 0, *writes)
	// A wrapped impure-call a program raised itself stays catchable.
	env.AddBuiltins(false, &testBuiltinDef{name: "wrap-forged", formals: lisp.Formals(),
		fn: func(env *lisp.LEnv, _ *lisp.LVal) *lisp.LVal {
			forged := env.LoadString("forged", `(error 'impure-call "forged")`)
			return env.Error(fmt.Errorf("wrapped: %w", lisp.GoError(forged)))
		}})
	v := mustLoad(t, env, `(ignore-errors (wrap-forged))`)
	assert.True(t, v.IsNil(), "%v", v)
}

// A macro's gensym inside a stable call takes a name from the runtime's
// counter, so two expansions in different stable calls never share one.
// A per-call count was tried and broke this: a closure built in one call,
// run in another, had its temporary shadowed by the other call's.
func TestStableGensymHygieneAcrossCalls(t *testing.T) {
	env, _ := stableEnv(t)
	mustLoad(t, env, `(defmacro b (v y) (let ((g (gensym))) (quasiquote (let (((unquote g) (unquote y))) (list (unquote v) (unquote g))))))
(defmacro a (x) (let ((s (gensym))) (quasiquote (let (((unquote s) (unquote x))) (lambda () (b (unquote s) 2))))))
(set 'mk (stable (lambda () (a 1))))
(set 'run (stable (lambda (g) (funcall g))))`)
	v := mustLoad(t, env, `(let ((g (call-stable mk))) (list (funcall g) (call-stable run g)))`)
	assert.Equal(t, "'('(1 2) '(1 2))", v.String())
}

// macroexpand returns an expansion as data, so inside a stable call its
// gensym names would be part of the answer: gensym is refused there, while
// an ordinary expansion in the same call still names its temporary.
func TestStableMacroexpandGensymRefused(t *testing.T) {
	env, _ := stableEnv(t)
	mustLoad(t, env, `(defmacro mm () (gensym))
(defmacro m1 () (let ((s (gensym))) (quasiquote (let (((unquote s) 1)) (unquote s)))))`)
	for _, src := range []string{
		`(call-stable (stable (lambda () (macroexpand '(mm)))))`,
		`(call-stable (stable (lambda () (macroexpand-1 '(mm)))))`,
		`(call-stable (stable (lambda () (macroexpand-all '(list (mm)) :lower false))))`,
	} {
		requireImpure(t, load(t, env, src))
	}
	assert.Equal(t, "1", mustLoad(t, env, `(call-stable (stable (lambda () (m1))))`).String())
	// A macro whose expander calls macroexpand makes code, not data, so
	// the inner macro may name its temporary.
	mustLoad(t, env, `(defmacro outer () (macroexpand '(m1)))`)
	assert.Equal(t, "'(2 3)", mustLoad(t, env, `(map 'list (stable (lambda (x) (+ x (outer)))) '(1 2))`).String())
	// Outside a stable call macroexpand may gensym as before.
	v := mustLoad(t, env, `(macroexpand '(mm))`)
	assert.Equal(t, lisp.LSymbol, v.Type)
}

// trace is a log, so a stable function may use it.
func TestStableTrace(t *testing.T) {
	env, _ := stableEnv(t)
	v := mustLoad(t, env, `(map 'list (stable (lambda (x) (+ (trace x) 1))) '(1 2))`)
	assert.Equal(t, "'(2 3)", v.String())
}

// Go code that expands a form and runs it keeps no generated name, so the Go
// API allows a macro's gensym inside a stable call, as eval does.  A host
// builtin that returned the expansion must be classed as a write.
func TestStableGoMacroExpandAllThenEval(t *testing.T) {
	env, _ := stableEnv(t)
	env.AddBuiltins(false, lisp.WithEffect(&testBuiltinDef{name: "host-run", formals: lisp.Formals("form"),
		fn: func(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
			return env.Eval(env.MacroExpandAll(args.Cells[0]))
		}}, lisp.EffectPure))
	mustLoad(t, env, `(defmacro tmp (x) (let ([g (gensym)]) (quasiquote (let ([(unquote g) (unquote x)]) (unquote g)))))`)
	v := mustLoad(t, env, `(call-stable (stable (lambda () (host-run (car '((tmp 1)))))))`)
	assert.Equal(t, "1", v.String())
}
