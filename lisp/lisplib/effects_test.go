// Copyright © 2026 The ELPS authors

package lisplib_test

import (
	"testing"

	"github.com/luthersystems/elps/lisp"
	"github.com/luthersystems/elps/lisp/lisplib"
	"github.com/luthersystems/elps/lisp/lisplib/libschema"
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

// TestStableReachesHostSchemaValues checks the schema values a host makes
// in Go.  A validator is applied by s:validate without going through the
// evaluator, so libschema applies the guard itself: an unclassified one is
// refused and a classified one runs.  A Go record's getter and type run;
// a method runs only when its spec gives it a stable class.  Wrapping an
// unclassified validator in one built there does not get it past the guard.
func TestStableReachesHostSchemaValues(t *testing.T) {
	env := lisp.NewEnv(nil)
	env.Runtime.Reader = parser.NewReader()
	require.True(t, lisp.InitializeUserEnv(env).IsNil())
	require.True(t, lisplib.LoadLibrary(env).IsNil())
	require.True(t, env.InPackage(lisp.String(lisp.DefaultUserPackage)).IsNil())
	// applyConstraint passes the value itself, not an argument list.
	anything := func(_ *lisp.LEnv, v *lisp.LVal) *lisp.LVal { return v }
	env.PutGlobal(lisp.Symbol("host-v"), libschema.NewValidator(lisp.Formals("x"), anything))
	env.PutGlobal(lisp.Symbol("pure-v"), lisp.FunEffect(libschema.NewValidator(lisp.Formals("x"), anything), lisp.EffectPure))
	ret := func(_ *lisp.LEnv, _ libschema.Record, _ []*lisp.LVal) *lisp.LVal { return lisp.Int(1) }
	rt, err := libschema.NewRecordType(libschema.RecordSpec{
		Package: "user", Name: "order",
		Fields: []libschema.FieldSpec{{Name: "status", Getter: true}},
		Methods: []libschema.MethodSpec{
			{Name: "peek", Call: ret, Effect: lisp.EffectPure},
			{Name: "touch", Call: ret},
		},
		Default: func(_ *lisp.LEnv, _ libschema.Record, _ *lisp.LVal, _ []*lisp.LVal) *lisp.LVal { return lisp.Int(2) },
	})
	require.NoError(t, err)
	env.PutGlobal(lisp.Symbol("order"), rt.Value())
	call := func(src string) *lisp.LVal {
		f := env.LoadString("test", src)
		require.False(t, f.IsError(), "%v", f)
		return lisp.ValueOrError(env.CallStable(f))
	}
	v := call(`(stable (lambda () (let ([o (order :status "new")]) (list (o 'status) (o 'peek) (s:validate pure-v 1)))))`)
	assert.Equal(t, `'("new" 1 1)`, v.String())
	for _, src := range []string{
		`(stable (lambda () (s:validate host-v 1)))`,
		`(stable (lambda () ((order :status "new") 'touch)))`,
		`(stable (lambda () ((order :status "new") 'other)))`,
		`(stable (lambda () (s:validate (s:has-key "x" host-v) (sorted-map "x" 1))))`,
	} {
		v := call(src)
		assert.Equal(t, lisp.CondImpureCall, v.Str, "%s: %v", src, v)
	}
	// Outside a stable call nothing changes.
	f := env.LoadString("test", `(list (s:validate host-v 1) ((order :status "new") 'touch))`)
	assert.Equal(t, `'(1 1)`, f.String())
}

// TestRecordCheckStable checks that a record's :check the program marked
// stable runs with the stable guard on (libschema runRecordCheck): a check
// that changes state is refused where it does it, and one that only reads
// the object still checks it.  An unmarked :check runs as before.
func TestRecordCheckStable(t *testing.T) {
	env := lisp.NewEnv(nil)
	env.Runtime.Reader = parser.NewReader()
	require.True(t, lisp.InitializeUserEnv(env).IsNil())
	require.True(t, lisplib.LoadLibrary(env).IsNil())
	load := func(src string) *lisp.LVal { return env.LoadString("test", src) }
	require.False(t, load(`
(set 'n 0)
(set 'counting (lambda (o) (set! n (+ n 1))))
(set 'R (s:make-record "R" (s:has-key "x" s:int) :check (stable counting)))
(set 'U (s:make-record "U" (s:has-key "x" s:int) :check counting))
(set 'Q (s:make-record "Q" (s:has-key "x" s:int)
  :check (stable (lambda (o) (when (> (o 'x) 10) (error 'too-big (o 'x)))))))
`).IsError())

	v := load(`(R :x 1)`)
	require.True(t, v.IsError(), "%v", v)
	assert.Equal(t, lisp.CondImpureCall, v.Str, "%v", v)
	assert.Equal(t, "0", load(`n`).String(), "the refused set! must not run")
	assert.False(t, env.Runtime.InStable())

	v = load(`(U :x 1)`)
	require.False(t, v.IsError(), "%v", v)
	assert.Equal(t, "1", load(`n`).String())

	v = load(`(Q :x 1)`)
	require.False(t, v.IsError(), "%v", v)
	v = load(`(Q :x 11)`)
	require.True(t, v.IsError())
	assert.Equal(t, "too-big", v.Str, "%v", v)
}
