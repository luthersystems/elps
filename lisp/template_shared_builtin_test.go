// Copyright © 2026 The ELPS authors

package lisp_test

import (
	"fmt"
	"sync"
	"testing"

	"github.com/luthersystems/elps/lisp"
	"github.com/stretchr/testify/assert"
	"github.com/stretchr/testify/require"
)

// sharedBuiltinTemplates returns a lazy and an eager template of a source
// that binds the Go builtin regpkg:reg-fn under a second name and holds a
// closure, with the options each VM is minted with.
func sharedBuiltinTemplates(t *testing.T, source *lisp.LEnv) []struct {
	name string
	tmpl *lisp.Template
	opts []lisp.VMOption
} {
	t.Helper()
	policy := lisp.TemplateWithBuiltinPolicy(func(*lisp.LVal) bool { return true })
	lazy, err := lisp.NewTemplate(source, policy)
	require.NoError(t, err)
	eager, err := lisp.NewTemplate(source, policy, lisp.TemplateWithEagerInstantiation())
	require.NoError(t, err)
	frozen, err := lisp.NewTemplate(source, policy, lisp.TemplateWithFrozenPackages("regpkg"))
	require.NoError(t, err)
	return []struct {
		name string
		tmpl *lisp.Template
		opts []lisp.VMOption
	}{
		{"lazy", lazy, nil},
		{"lazy prewarmed", lazy, []lisp.VMOption{lisp.VMWithPrewarm()}},
		{"eager", eager, nil},
		{"frozen", frozen, nil},
	}
}

func sharedBuiltinSource(t *testing.T) *lisp.LEnv {
	t.Helper()
	source := registryEnv(t)
	evalOK(t, source, `(in-package 'regpkg)
(set 'reg-alias reg-fn)
(in-package 'user)
(set 'clo (let ([n 1]) (lambda () n)))`)
	return source
}

func symbolIn(t *testing.T, env *lisp.LEnv, pkg, name string) *lisp.LVal {
	t.Helper()
	v, ok := env.Runtime.Registry.Package(pkg).Symbol(name)
	require.True(t, ok, "%s:%s is not bound", pkg, name)
	return v
}

// A closure-free builtin is one value that every VM of a template shares,
// not a copy per VM (luthersystems/elps#1039).  The value is the plan's own
// copy, not the source's, its names in one VM are still one value, and it
// still evaluates as before.  A closure is still a copy per VM.
func TestTemplateSharedBuiltinIdentity(t *testing.T) {
	source := sharedBuiltinSource(t)
	for _, c := range sharedBuiltinTemplates(t, source) {
		t.Run(c.name, func(t *testing.T) {
			vm1, err := c.tmpl.NewVM(c.opts...)
			require.NoError(t, err)
			vm2, err := c.tmpl.NewVM(c.opts...)
			require.NoError(t, err)
			fn1 := symbolIn(t, vm1, "regpkg", "reg-fn")
			fn2 := symbolIn(t, vm2, "regpkg", "reg-fn")
			assert.Same(t, fn1, fn2, "the builtin is not shared by the VMs")
			assert.NotSame(t, symbolIn(t, source, "regpkg", "reg-fn"), fn1, "the VMs share the source's own value")
			assert.Same(t, fn1, symbolIn(t, vm1, "regpkg", "reg-alias"), "two names of one builtin came apart")
			assert.Same(t, vm1.Get(lisp.Symbol("car")), vm2.Get(lisp.Symbol("car")), "a kernel builtin is not shared")
			assert.NotSame(t, symbolIn(t, vm1, "user", "clo"), symbolIn(t, vm2, "user", "clo"), "a closure is shared")
			assert.Equal(t, "7", evalOK(t, vm1, `(reg-fn 0)`))
			assert.Equal(t, "1", evalOK(t, vm2, `(clo)`))
		})
	}
}

// A binding that renames a builtin in its own package names it in that VM
// only, exactly as it did when each VM had its own copy: other VMs, the
// source and the template keep the old name, and a template published from
// the renaming VM keeps the new one.
func TestTemplateSharedBuiltinNames(t *testing.T) {
	const rename = `(in-package 'regpkg)
(set 'renamed reg-fn)
(in-package 'user)`
	// The name an environment without templates gives the builtin.
	cold := sharedBuiltinSource(t)
	evalOK(t, cold, rename)
	want := cold.GetFunName(symbolIn(t, cold, "regpkg", "reg-fn"))
	require.Equal(t, "renamed", want)
	// An error names the function, so it shows the name too.
	wantErr := cold.LoadString("test", `(reg-fn)`)
	require.Equal(t, lisp.LError, wantErr.Type)
	fresh := sharedBuiltinSource(t)
	before := fresh.GetFunName(symbolIn(t, fresh, "regpkg", "reg-fn"))

	source := sharedBuiltinSource(t)
	for _, c := range sharedBuiltinTemplates(t, source) {
		t.Run(c.name, func(t *testing.T) {
			vm1, err := c.tmpl.NewVM(c.opts...)
			require.NoError(t, err)
			vm2, err := c.tmpl.NewVM(c.opts...)
			require.NoError(t, err)
			evalOK(t, vm1, rename)
			fn := symbolIn(t, vm1, "regpkg", "reg-fn")
			assert.Equal(t, want, vm1.GetFunName(fn))
			assert.Equal(t, lisp.GoError(wantErr).Error(), lisp.GoError(vm1.LoadString("test", `(reg-fn)`)).Error())
			assert.Equal(t, before, vm2.GetFunName(symbolIn(t, vm2, "regpkg", "reg-fn")))
			assert.Equal(t, before, source.GetFunName(symbolIn(t, source, "regpkg", "reg-fn")))
			vm3, err := c.tmpl.NewVM(c.opts...)
			require.NoError(t, err)
			assert.Equal(t, before, vm3.GetFunName(symbolIn(t, vm3, "regpkg", "reg-fn")))

			// Republished from the renaming VM, the builtin keeps its name.
			policy := lisp.TemplateWithBuiltinPolicy(func(*lisp.LVal) bool { return true })
			again, err := lisp.NewTemplate(vm1, policy)
			require.NoError(t, err)
			vm4, err := again.NewVM()
			require.NoError(t, err)
			assert.Equal(t, want, vm4.GetFunName(symbolIn(t, vm4, "regpkg", "reg-fn")))
		})
	}
}

// A VM can hold its own Copy of a shared builtin's header, over the same
// function data but with cells of its own.  A template published from that
// VM copies that header per VM, so it gives every header of that function
// data a copy per VM again: the headers keep one funData in each new VM, and
// both show the name the source VM last gave it.
func TestTemplateSharedBuiltinCopyRepublished(t *testing.T) {
	source := sharedBuiltinSource(t)
	policy := lisp.TemplateWithBuiltinPolicy(func(*lisp.LVal) bool { return true })
	tmpl, err := lisp.NewTemplate(source, policy)
	require.NoError(t, err)
	vm1, err := tmpl.NewVM()
	require.NoError(t, err)
	evalOK(t, vm1, `(in-package 'regpkg)
(set 'renamed reg-fn)
(in-package 'user)`)
	fn := symbolIn(t, vm1, "regpkg", "reg-fn")
	cp := fn.Copy()
	require.Equal(t, fn.Native, cp.Native, "Copy no longer shares the function data; this test no longer builds its case")
	require.NoError(t, lisp.GoError(vm1.Runtime.Registry.Package("user").Put(lisp.Symbol("cp"), cp)))

	again, err := lisp.NewTemplate(vm1, policy)
	require.NoError(t, err)
	for _, opts := range [][]lisp.VMOption{nil, {lisp.VMWithPrewarm()}} {
		vm, err := again.NewVM(opts...)
		require.NoError(t, err)
		fn4 := symbolIn(t, vm, "regpkg", "reg-fn")
		cp4 := symbolIn(t, vm, "user", "cp")
		assert.Equal(t, "renamed", vm.GetFunName(fn4))
		assert.Equal(t, "renamed", vm.GetFunName(cp4))
		assert.Equal(t, fn4.Native, cp4.Native, "the two headers came apart from their one function data")
		evalOK(t, vm, `(in-package 'regpkg)
(set 'again reg-fn)
(in-package 'user)`)
		assert.Equal(t, "again", vm.GetFunName(cp4), "a rename through one header did not name the other")
	}
}

// VMs on different goroutines rename one shared builtin at once.  Each sees
// its own name, and the race detector sees no write to the shared value.
func TestTemplateSharedBuiltinConcurrentNames(t *testing.T) {
	source := sharedBuiltinSource(t)
	policy := lisp.TemplateWithBuiltinPolicy(func(*lisp.LVal) bool { return true })
	tmpl, err := lisp.NewTemplate(source, policy)
	require.NoError(t, err)
	var wg sync.WaitGroup
	for i := range 8 {
		wg.Add(1)
		go func() {
			defer wg.Done()
			vm, err := tmpl.NewVM()
			if !assert.NoError(t, err) {
				return
			}
			name := fmt.Sprintf("renamed-%d", i)
			v := vm.LoadString("test", fmt.Sprintf("(in-package 'regpkg) (set '%s reg-fn) (in-package 'user)", name))
			if !assert.NoError(t, lisp.GoError(v)) {
				return
			}
			fn, _ := vm.Runtime.Registry.Package("regpkg").Symbol("reg-fn")
			assert.Equal(t, name, vm.GetFunName(fn))
		}()
	}
	wg.Wait()
}
