// Copyright © 2026 The ELPS authors

package lisp_test

import (
	"context"
	"testing"

	"github.com/luthersystems/elps/elpstest/oracle"
	"github.com/luthersystems/elps/lisp"
	"github.com/stretchr/testify/assert"
	"github.com/stretchr/testify/require"
)

// stableEnv returns an environment with the host builtins the stable tests
// need.  call-stable is the host entry point under test: it runs
// LEnv.CallStable from Lisp, as substrate runs it from Go.  The host-
// builtins have one of each kind of effect class, and writes counts the
// calls host-write actually ran, so a test can tell a refused call from one
// that ran and failed.
func stableEnv(t *testing.T) (*lisp.LEnv, *int) {
	t.Helper()
	env := oracle.NewEnv(t, context.Background())
	writes := new(int)
	env.AddBuiltins(false,
		&testBuiltinDef{name: "call-stable", formals: lisp.Formals("f", lisp.VarArgSymbol, "args"),
			fn: func(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
				return lisp.ValueOrError(env.CallStable(args.Cells[0], args.Cells[1:]...))
			}},
		lisp.WithEffect(&testBuiltinDef{name: "host-read", formals: lisp.Formals(),
			fn: func(*lisp.LEnv, *lisp.LVal) *lisp.LVal { return lisp.Int(1) }}, lisp.EffectReads),
		lisp.WithEffect(&testBuiltinDef{name: "host-write", formals: lisp.Formals(),
			fn: func(*lisp.LEnv, *lisp.LVal) *lisp.LVal { *writes++; return lisp.Nil() }}, lisp.EffectWrites),
		// DropsArgList outside WithEffect: the class must be found through
		// the outer wrapper.
		lisp.DropsArgList(lisp.WithEffect(&testBuiltinDef{name: "host-wrapped-read", formals: lisp.Formals(),
			fn: func(*lisp.LEnv, *lisp.LVal) *lisp.LVal { return lisp.Int(2) }}, lisp.EffectReads)),
		&testBuiltinDef{name: "host-unclassified", formals: lisp.Formals(),
			fn: func(*lisp.LEnv, *lisp.LVal) *lisp.LVal { *writes++; return lisp.Nil() }},
	)
	return env, writes
}

func load(t *testing.T, env *lisp.LEnv, src string) *lisp.LVal {
	t.Helper()
	return env.LoadString("test", src)
}

func mustLoad(t *testing.T, env *lisp.LEnv, src string) *lisp.LVal {
	t.Helper()
	v := load(t, env, src)
	require.False(t, v.IsError(), "%s: %v", src, v)
	return v
}

func requireImpure(t *testing.T, v *lisp.LVal) {
	t.Helper()
	require.True(t, v.IsError(), "want impure-call, got %v", v)
	assert.Equal(t, lisp.CondImpureCall, v.Str, "%v", v)
}

func TestStableMarksACopy(t *testing.T) {
	env, _ := stableEnv(t)
	mustLoad(t, env, `(defun f (x) x) (set 'g (stable f))`)
	assert.Equal(t, "false", mustLoad(t, env, `(stable? f)`).String(), "stable must not mark its argument")
	assert.Equal(t, "true", mustLoad(t, env, `(stable? g)`).String())
	assert.Equal(t, "true", mustLoad(t, env, `(stable? (stable g))`).String(), "marking twice")
	assert.Equal(t, "false", mustLoad(t, env, `(stable? 3)`).String())
	assert.Equal(t, "3", mustLoad(t, env, `(g 3)`).String(), "a marked function still calls")
	assert.True(t, lisp.IsStable(env.GetGlobal(lisp.Symbol("g"))))
	assert.False(t, lisp.IsStable(env.GetGlobal(lisp.Symbol("f"))))
	// A builtin's registered header is shared, so stable must copy it too.
	mustLoad(t, env, `(set 'p (stable +))`)
	assert.Equal(t, "false", mustLoad(t, env, `(stable? +)`).String())
	assert.Equal(t, "3", mustLoad(t, env, `(call-stable p 1 2)`).String())
}

func TestStableRefusesNonFunctions(t *testing.T) {
	env, _ := stableEnv(t)
	for _, src := range []string{`(stable 3)`, `(stable 'f)`, `(stable defun)`, `(stable let)`} {
		v := load(t, env, src)
		assert.True(t, v.IsError(), "%s: %v", src, v)
	}
}

func TestCallStableRefusesUnmarked(t *testing.T) {
	env, _ := stableEnv(t)
	v := load(t, env, `(call-stable (lambda (x) x) 1)`)
	require.True(t, v.IsError())
	assert.Contains(t, v.String(), "not stable")
	v = load(t, env, `(call-stable 3 1)`)
	require.True(t, v.IsError())
}

// TestCallStableAllows runs code that only reads, logs and computes: all of
// it must run, through helpers that are not themselves marked, because a
// Lisp function's body is checked call by call.
func TestCallStableAllows(t *testing.T) {
	env, _ := stableEnv(t)
	mustLoad(t, env, `
		(defun helper (xs) (map 'list (lambda (x) (+ x (host-read))) xs))
		(set 'f (stable (lambda (xs)
			(debug-print "logging is allowed")
			(let* ([m (sorted-map "a" 1)]
			       [ys (helper xs)])
				(foldl (lambda (acc y) (+ acc y)) (+ (get m "a") (host-wrapped-read)) ys)))))`)
	assert.Equal(t, "12", mustLoad(t, env, `(call-stable f '(1 2 3))`).String())
	// Errors are allowed: raising changes no state.
	v := load(t, env, `(call-stable (stable (lambda () (error 'my-error "no"))))`)
	require.True(t, v.IsError())
	assert.Equal(t, "my-error", v.Str)
}

func TestCallStableRefusesEffects(t *testing.T) {
	cases := []struct{ name, body string }{
		{"assoc!", `(let ([m (sorted-map)]) (assoc! m "k" 1))`},
		{"append!", `(let ([v (vector)]) (append! v 1))`},
		{"set! of a local", `(let ([x 1]) (set! x 2))`},
		{"set", `(set 'leak 1)`},
		{"defun", `(defun leak () 1)`},
		{"host write", `(host-write)`},
		{"unclassified host builtin", `(host-unclassified)`},
		{"through an unmarked helper", `(mutate-arg (sorted-map))`},
		{"through map", `(map 'list (lambda (x) (host-write)) '(1))`},
		{"gensym", `(gensym)`},
		{"macroexpand of a macro that calls gensym", `(macroexpand '(tmp 1))`},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			env, writes := stableEnv(t)
			mustLoad(t, env, `(defun mutate-arg (m) (assoc! m "k" 1))
				(defmacro tmp (x) (let ([g (gensym)]) (quasiquote (let ([(unquote g) (unquote x)]) (unquote g)))))`)
			mustLoad(t, env, `(set 'f (stable (lambda () `+tc.body+`)))`)
			requireImpure(t, load(t, env, `(call-stable f)`))
			assert.Zero(t, *writes, "a refused builtin must not run")
			assert.True(t, load(t, env, `leak`).IsError(), "nothing may be defined")
			// The guard applies only inside CallStable: the same function
			// called normally runs.
			v := load(t, env, `(f)`)
			assert.False(t, v.IsError() && v.Str == lisp.CondImpureCall, "outside CallStable: %v", v)
		})
	}
}

// TestCallStableMutationLeavesInputs checks the case strict mode exists
// for: a callback that mutates a value it was given leaves it unchanged.
func TestCallStableMutationLeavesInputs(t *testing.T) {
	env, _ := stableEnv(t)
	mustLoad(t, env, `(set 'doc (sorted-map "k" 1)) (set 'f (stable (lambda (d) (assoc! d "k" 2))))`)
	requireImpure(t, load(t, env, `(call-stable f doc)`))
	assert.Equal(t, "1", mustLoad(t, env, `(get doc "k")`).String())
}

// TestImpureCallIsNotSwallowed checks that the forms that swallow ordinary
// errors do not hide a refused call: a stable function that wrapped its
// mutation in ignore-errors would otherwise behave differently under
// CallStable, silently.
func TestImpureCallIsNotSwallowed(t *testing.T) {
	cases := map[string]string{
		"ignore-errors":      `(ignore-errors (host-write))`,
		"try":                `(try (host-write) 0)`,
		"catch-all handler":  `(handler-bind ([condition (lambda (c &rest _) 0)]) (host-write))`,
		"cleanup that fails": `(ignore-errors (with-cleanup (error 'cleanup-failed "x") (host-write)))`,
	}
	for name, body := range cases {
		t.Run(name, func(t *testing.T) {
			env, writes := stableEnv(t)
			mustLoad(t, env, `(set 'f (stable (lambda () `+body+`)))`)
			requireImpure(t, load(t, env, `(call-stable f)`))
			assert.Zero(t, *writes)
		})
	}
	// A handler that names impure-call is the program's own choice, and
	// the refused builtin did not run, so it may catch it.
	env, writes := stableEnv(t)
	mustLoad(t, env, `(set 'f (stable (lambda ()
		(handler-bind ([impure-call (lambda (c &rest _) 0)]) (host-write)))))`)
	assert.Equal(t, "0", mustLoad(t, env, `(call-stable f)`).String())
	assert.Zero(t, *writes)
}

// TestCallStableDepthRestored checks that the guard ends with the call,
// whether it returned or raised, and that nested calls keep it until the
// outer one ends.
func TestCallStableDepthRestored(t *testing.T) {
	env, writes := stableEnv(t)
	mustLoad(t, env, `(set 'bad (stable (lambda () (host-write))))
		(set 'ok (stable (lambda () 1)))
		(set 'nest (stable (lambda () (call-stable ok))))`)
	requireImpure(t, load(t, env, `(call-stable bad)`))
	assert.False(t, env.Runtime.InStable())
	mustLoad(t, env, `(host-write)`)
	assert.Equal(t, 1, *writes)
	// call-stable itself is an unclassified host builtin, so a stable
	// function cannot call it: a host decides where stable calls start.
	requireImpure(t, load(t, env, `(call-stable nest)`))
	assert.False(t, env.Runtime.InStable())
}

func TestWithEffect(t *testing.T) {
	def := &testBuiltinDef{name: "x", formals: lisp.Formals()}
	w := lisp.WithEffect(def, lisp.EffectReads)
	assert.Equal(t, "x", w.Name())
	env := lisp.NewEnv(nil)
	require.False(t, lisp.InitializeUserEnv(env).IsError())
	env.AddBuiltins(true, w, lisp.DropsArgList(lisp.WithEffect(&testBuiltinDef{name: "y", formals: lisp.Formals()}, lisp.EffectLogs)))
	pkg := env.Runtime.Package.Name
	e, ok := env.Runtime.Registry.BuiltinEffect(pkg, "x")
	require.True(t, ok)
	assert.Equal(t, lisp.EffectReads, e)
	e, ok = env.Runtime.Registry.BuiltinEffect(pkg, "y")
	require.True(t, ok)
	assert.Equal(t, lisp.EffectLogs, e)
	// The outermost class wins.
	env.AddBuiltins(true, lisp.WithEffect(lisp.WithEffect(&testBuiltinDef{name: "z", formals: lisp.Formals()}, lisp.EffectWrites), lisp.EffectPure))
	e, _ = env.Runtime.Registry.BuiltinEffect(pkg, "z")
	assert.Equal(t, lisp.EffectPure, e)
	assert.True(t, env.Runtime.Registry.SetBuiltinEffect(pkg, "z", lisp.EffectMutates))
	e, _ = env.Runtime.Registry.BuiltinEffect(pkg, "z")
	assert.Equal(t, lisp.EffectMutates, e)
	assert.False(t, env.Runtime.Registry.SetBuiltinEffect(pkg, "no-such-builtin", lisp.EffectPure))
}

func TestEffectStable(t *testing.T) {
	for e, want := range map[lisp.Effect]bool{
		lisp.EffectUnclassified: false,
		lisp.EffectPure:         true,
		lisp.EffectReads:        true,
		lisp.EffectLogs:         true,
		lisp.EffectMutates:      false,
		lisp.EffectWrites:       false,
		lisp.EffectChecked:      true,
	} {
		assert.Equal(t, want, e.Stable(), e.String())
		assert.NotEmpty(t, e.String())
	}
}

// langUnclassified lists the core registrations deliberately left
// unclassified, so that stable code cannot call them.  The testing forms
// register tests and benchmarks in the runtime; nothing in stable code has
// a reason to.
var langUnclassified = map[string]bool{
	"test": true, "test-let": true, "test-let*": true,
	"benchmark": true, "benchmark-simple": true,
}

// TestLangEffectsComplete fails on a core builtin, macro or special
// operator that is neither classified nor listed in langUnclassified.  It
// is what keeps deny-by-default from turning into a silent refusal: a new
// core builtin must be classified when it is added.
func TestLangEffectsComplete(t *testing.T) {
	env := lisp.NewEnv(nil)
	require.False(t, lisp.InitializeUserEnv(env).IsError())
	var missing []string
	env.Runtime.Registry.EachBuiltinEffect(func(pkg, name string, e lisp.Effect) {
		if pkg != lisp.DefaultLangPackage || e != lisp.EffectUnclassified || langUnclassified[name] {
			return
		}
		missing = append(missing, name)
	})
	assert.Empty(t, missing, "classify these in langEffects (lisp/stable.go) or list them in langUnclassified")
}

// TestStableSurvivesTemplate checks that a mark made while a template's
// source loads is still on the value in every VM, for a lambda and for a
// marked builtin header, and that each VM's guard is its own.
func TestStableSurvivesTemplate(t *testing.T) {
	source, _ := stableEnv(t)
	mustLoad(t, source, `(set 'f (stable (lambda (x) (+ x 1))))
		(set 'p (stable +))
		(set 'bad (stable (lambda (m) (assoc! m "k" 1))))`)
	tmpl, err := lisp.NewTemplate(source, lisp.TemplateWithBuiltinPolicy(func(*lisp.LVal) bool { return true }))
	require.NoError(t, err)
	for range 2 {
		vm, err := tmpl.NewVM()
		require.NoError(t, err)
		for _, name := range []string{"f", "p", "bad"} {
			assert.True(t, lisp.IsStable(vm.GetGlobal(lisp.Symbol(name))), name)
		}
		got, err := vm.CallStable(vm.GetGlobal(lisp.Symbol("f")), lisp.Int(1))
		require.NoError(t, err)
		assert.Equal(t, "2", got.String())
		_, err = vm.CallStable(vm.GetGlobal(lisp.Symbol("bad")), lisp.SortedMap())
		require.Error(t, err)
		assert.Contains(t, err.Error(), lisp.CondImpureCall)
		assert.False(t, vm.Runtime.InStable())
	}
}

// TestImpureCallForgery checks that lisp code cannot use the name to make
// an error that ignore-errors cannot contain, outside a stable call, and
// that no condition can be defined around impure-call.
func TestImpureCallForgery(t *testing.T) {
	env, _ := stableEnv(t)
	assert.Equal(t, "()", mustLoad(t, env, `(ignore-errors (error 'impure-call "forged"))`).String())
	assert.Equal(t, "0", mustLoad(t, env, `(handler-bind ([condition (lambda (c &rest _) 0)]) (error 'impure-call "forged"))`).String())
	for _, src := range []string{`(define-condition 'impure-call 'error)`, `(define-condition 'mine 'impure-call)`} {
		assert.True(t, load(t, env, src).IsError(), src)
	}
}

// TestSetBuiltinEffectReachesCalls checks that a class set after
// registration is the one the guard reads when the builtin is called.
func TestSetBuiltinEffectReachesCalls(t *testing.T) {
	env, writes := stableEnv(t)
	mustLoad(t, env, `(set 'f (stable (lambda () (host-unclassified))))`)
	requireImpure(t, load(t, env, `(call-stable f)`))
	require.True(t, env.Runtime.Registry.SetBuiltinEffect(env.Runtime.Package.Name, "host-unclassified", lisp.EffectLogs))
	mustLoad(t, env, `(call-stable f)`)
	assert.Equal(t, 1, *writes)
}

// TestCheckedBuiltin checks the EffectChecked contract with a host object
// that answers 'get and 'put: it runs inside a stable call, refuses its
// own 'put there with LEnv.ImpureCall, and that refusal behaves as the
// guard's.
func TestCheckedBuiltin(t *testing.T) {
	env, _ := stableEnv(t)
	store := map[string]*lisp.LVal{}
	obj := lisp.NewCapturedFun(lisp.CapturedFun{
		Package: lisp.DefaultUserPackage, FID: "store-object", Name: "store",
		Formals: lisp.Formals("op", lisp.VarArgSymbol, "args"),
		Effect:  lisp.EffectChecked,
		Eval: func(env *lisp.LEnv, args, _ *lisp.LVal) *lisp.LVal {
			switch args.Cells[0].Str {
			case "get":
				if v, ok := store[args.Cells[1].Str]; ok {
					return v
				}
				return lisp.Nil()
			case "put":
				if env.Runtime.InStable() {
					return env.ImpureCall("user:store 'put")
				}
				store[args.Cells[1].Str] = args.Cells[2]
				return lisp.Nil()
			}
			return env.Errorf("unknown op")
		},
	})
	require.False(t, obj.IsError(), "%v", obj)
	require.False(t, env.PutGlobal(lisp.Symbol("store"), obj).IsError())
	mustLoad(t, env, `(store 'put "a" 1)
		(set 'get-a (stable (lambda () (store 'get "a"))))
		(set 'put-b (stable (lambda () (ignore-errors (store 'put "b" 2)))))`)
	assert.Equal(t, "1", mustLoad(t, env, `(call-stable get-a)`).String())
	requireImpure(t, load(t, env, `(call-stable put-b)`))
	assert.NotContains(t, store, "b")
}

// TestFunEffect checks that a Go function value built at run time is
// refused in a stable call until FunEffect classifies it.
func TestFunEffect(t *testing.T) {
	env, _ := stableEnv(t)
	mk := func() *lisp.LVal {
		return lisp.FunInPackage(lisp.DefaultUserPackage, "made", lisp.Formals(),
			func(*lisp.LEnv, *lisp.LVal) *lisp.LVal { return lisp.Int(7) })
	}
	require.False(t, env.PutGlobal(lisp.Symbol("made"), mk()).IsError())
	mustLoad(t, env, `(set 'f (stable (lambda () (made))))`)
	requireImpure(t, load(t, env, `(call-stable f)`))
	require.False(t, env.PutGlobal(lisp.Symbol("made"), lisp.FunEffect(mk(), lisp.EffectPure)).IsError())
	assert.Equal(t, "7", mustLoad(t, env, `(call-stable f)`).String())
	assert.Equal(t, lisp.Int(3), lisp.FunEffect(lisp.Int(3), lisp.EffectPure), "a non-function is returned as is")
}

// TestCallStableGensymInMacroExpansion: a macro that makes a hygienic
// temporary with gensym may expand inside a stable call, because a name
// made there is a variable of the expansion.  gensym in the code the
// expansion runs is still refused, and so is gensym in a stable call that a
// macro's own expander makes: only an expansion the stable call starts
// counts.
func TestCallStableGensymInMacroExpansion(t *testing.T) {
	env, _ := stableEnv(t)
	mustLoad(t, env, `(defmacro twice (x)
  (let ([g (gensym)])
    (quasiquote (let ([(unquote g) (unquote x)]) (+ (unquote g) (unquote g))))))`)
	mustLoad(t, env, `(defmacro runtime-gensym () (quote (gensym)))`)
	mustLoad(t, env, `(set 'f (stable (lambda (y) (twice y))))`)
	assert.Equal(t, "4", mustLoad(t, env, `(call-stable f 2)`).String())

	mustLoad(t, env, `(set 'g (stable (lambda () (runtime-gensym))))`)
	requireImpure(t, load(t, env, `(call-stable g)`))

	mustLoad(t, env, `(set 'h (stable (lambda () (gensym))))`)
	mustLoad(t, env, `(defmacro expand-with-stable () (call-stable h) 1)`)
	requireImpure(t, load(t, env, `(expand-with-stable)`))
}
