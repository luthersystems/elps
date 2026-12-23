// Copyright © 2026 The ELPS authors

package lisp_test

import (
	"testing"

	"github.com/luthersystems/elps/lisp"
	"github.com/stretchr/testify/assert"
	"github.com/stretchr/testify/require"
)

// A FID is any text the host chooses.  An operator the host built itself
// must stay opaque to the walker even when its FID is spelled like that of a
// builtin special form: its arguments need not be code, so expanding a macro
// among them would change what the operator receives.
func TestMacroExpandAllIgnoresFIDText(t *testing.T) {
	t.Parallel()
	env := newCowTestEnv(t)
	require.NoError(t, lisp.GoError(env.LoadString("test", `(defmacro m () 1)`)))
	require.NoError(t, lisp.GoError(env.LoadString("test", `(set 'my-if if)`)))
	fake := lisp.SpecialOpInPackage(env.Runtime.Registry.Lang, "<special-op ``if''>", lisp.Formals("a", "b", "c"),
		func(*lisp.LEnv, *lisp.LVal) *lisp.LVal { return lisp.Nil() })
	require.NoError(t, lisp.GoError(env.Put(lisp.Symbol("fake-if"), fake)))

	for src, want := range map[string]string{
		`(if (m) (m) (m))`:      `'(if 1 1 1)`,
		`(my-if (m) (m) (m))`:   `'(my-if 1 1 1)`, // an alias is the same operator
		`(fake-if (m) (m) (m))`: `'(fake-if (m) (m) (m))`,
	} {
		got := env.LoadString("test", "(macroexpand-all '"+src+")")
		require.NoError(t, lisp.GoError(got))
		assert.Equal(t, want, got.String(), src)
	}
}
