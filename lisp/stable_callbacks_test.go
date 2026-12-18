// Copyright © 2026 The ELPS authors

package lisp_test

import (
	"testing"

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
