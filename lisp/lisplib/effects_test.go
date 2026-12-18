// Copyright © 2026 The ELPS authors

package lisplib_test

import (
	"testing"

	"github.com/luthersystems/elps/lisp"
	"github.com/luthersystems/elps/lisp/lisplib"
	"github.com/luthersystems/elps/lisp/lisplib/libtesting"
	"github.com/luthersystems/elps/parser"
	"github.com/stretchr/testify/assert"
	"github.com/stretchr/testify/require"
)

// TestLibraryEffectsComplete fails on a standard library builtin that has
// no effect class.  Each package's table is classified by libutil.Classify,
// which already panics on a gap; this test also catches a builtin
// registered outside those tables.  The testing package is left
// unclassified on purpose: it registers tests in the runtime, which stable
// code has no reason to do.
func TestLibraryEffectsComplete(t *testing.T) {
	env := lisp.NewEnv(nil)
	env.Runtime.Reader = parser.NewReader()
	require.True(t, lisp.InitializeUserEnv(env).IsNil())
	require.True(t, lisplib.LoadLibrary(env).IsNil())
	var missing []string
	seen := map[string]bool{}
	env.Runtime.Registry.EachBuiltinEffect(func(pkg, name string, e lisp.Effect) {
		if pkg == lisp.DefaultLangPackage || pkg == libtesting.DefaultPackageName {
			return
		}
		seen[pkg] = true
		if e == lisp.EffectUnclassified {
			missing = append(missing, pkg+":"+name)
		}
	})
	assert.Empty(t, missing)
	assert.Len(t, seen, 10, "every library package but testing should register builtins: %v", seen)
}

// TestLibraryEffectsRefuseMutation checks a few classes end to end: a
// stable callback may read a path but not set one in place, and may not
// change the json package's mode.
func TestLibraryEffectsRefuseMutation(t *testing.T) {
	env := lisp.NewEnv(nil)
	env.Runtime.Reader = parser.NewReader()
	require.True(t, lisp.InitializeUserEnv(env).IsNil())
	require.True(t, lisplib.LoadLibrary(env).IsNil())
	call := func(src string) *lisp.LVal {
		f := env.LoadString("test", src)
		require.False(t, f.IsError(), "%v", f)
		return lisp.ValueOrError(env.CallStable(f))
	}
	v := call(`(stable (lambda () (elpspath:? (sorted-map "a" 1) "a")))`)
	assert.Equal(t, "1", v.String())
	v = call(`(stable (lambda () (string:join (list (string:uppercase "a") (json:dump-string 1)) ",")))`)
	assert.Equal(t, `"A,1"`, v.String())
	for _, src := range []string{
		`(stable (lambda () (elpspath:?set! (sorted-map) "a" 1)))`,
		`(stable (lambda () (json:use-string-numbers true)))`,
		`(stable (lambda () (s:gt 3)))`,
	} {
		v := call(src)
		assert.Equal(t, lisp.CondImpureCall, v.Str, "%s: %v", src, v)
	}
}

// TestLibraryFunctionValuesAreClassified checks the Go function values the
// standard library makes at run time: validators and Lisp record types and
// objects run in a stable call.
func TestLibraryFunctionValuesAreClassified(t *testing.T) {
	env := lisp.NewEnv(nil)
	env.Runtime.Reader = parser.NewReader()
	require.True(t, lisp.InitializeUserEnv(env).IsNil())
	require.True(t, lisplib.LoadLibrary(env).IsNil())
	require.True(t, env.InPackage(lisp.String(lisp.DefaultUserPackage)).IsNil())
	setup := env.LoadString("setup", `
		(set 'positive-int (s:make-validator "positive-int" s:int (s:gt 0)))
		(set 'point (s:make-record "point" (s:has-key "x" s:int)))`)
	require.False(t, setup.IsError(), "%v", setup)
	f := env.LoadString("test", `(stable (lambda ()
		(let ([p (point :x 3)])
			(list (p 'x) (s:validate positive-int 5)))))`)
	require.False(t, f.IsError(), "%v", f)
	v, err := env.CallStable(f)
	require.NoError(t, err)
	assert.False(t, v.IsError(), "%v", v)
}
