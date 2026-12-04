// Copyright © 2026 The ELPS authors

package lisp_test

import (
	"fmt"
	"strings"
	"testing"

	"github.com/luthersystems/elps/lisp"
	"github.com/stretchr/testify/assert"
	"github.com/stretchr/testify/require"
)

// symSlotProgram is loaded into package app of a template.  Its functions
// read globals of app and of the core package, so a VM forked from the
// template resolves them through the slot cache (lisp/symslot.go).
const symSlotProgram = `
(in-package 'app)
(export 'run 'read-g 'shadow 'unbound 'set-g 'setbang-g 'many)
(set 'g 1)
(defun fib (n) (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2)))))
(defun run () (list (fib 12) (map 'list (lambda (x) (* x g)) '(1 2 3))))
(defun read-g () g)
(defun shadow (g) (let ((h g)) (+ h g)))
(defun unbound () (+ 1 no-such-name))
(defun set-g (v) (set 'g v))
(defun setbang-g (v) (set! g v))
(in-package 'user)
`

func symSlotTemplate(t *testing.T, extra string) (*lisp.Template, func() *lisp.LEnv) {
	t.Helper()
	load := func() *lisp.LEnv {
		env := templateTestEnv(t)
		if got := env.LoadString("app.lisp", symSlotProgram+extra); got.Type == lisp.LError {
			t.Fatal(got)
		}
		return env
	}
	tmpl, err := lisp.NewTemplate(load(), templateCorePolicy())
	require.NoError(t, err)
	return tmpl, load
}

// TestSymSlotCacheParity runs one transaction script in a cold environment,
// which has no base and never uses the cache, and in a template VM, which
// does.  Every result, error text and step count must be the same.  The
// script rebinds g with set! and set after the VM has cached reads of g,
// shadows g lexically, and reads an unbound name.
func TestSymSlotCacheParity(t *testing.T) {
	tmpl, load := symSlotTemplate(t, "")
	script := []string{
		"(app:run)",
		"(app:read-g)",
		"(app:shadow 5)",
		"(app:unbound)",
		"(app:run)",
		"(app:setbang-g 7)",
		"(app:read-g)",
		"(app:run)",
		"(app:set-g 9)",
		"(app:read-g)",
		"(app:run)",
		"(app:unbound)",
	}
	cold := load()
	vm, err := tmpl.NewVM()
	require.NoError(t, err)
	for i, src := range script {
		name := fmt.Sprintf("tx%d.lisp", i)
		coldBefore, vmBefore := cold.Runtime.TotalSteps(), vm.Runtime.TotalSteps()
		want := cold.LoadString(name, src)
		got := vm.LoadString(name, src)
		assert.Equal(t, want.Type, got.Type, src)
		assert.Equal(t, want.String(), got.String(), src)
		assert.Equal(t, cold.Runtime.TotalSteps()-coldBefore, vm.Runtime.TotalSteps()-vmBefore, "steps of %s", src)
		if i == 2 {
			_, used := lisp.SymSlotEntries(vm)
			assert.NotZero(t, used, "the VM made no cached lookup")
		}
	}
	assert.Contains(t, vm.LoadString("u.lisp", "(app:unbound)").String(), "no-such-name")
}

// TestSymSlotCacheChecksBase evaluates one parsed symbol node in two
// packages of the same VM.  Each package has its own base, and the name has
// a different value in each, so a cache entry made under one package must
// not answer a lookup under the other.
func TestSymSlotCacheChecksBase(t *testing.T) {
	tmpl, _ := symSlotTemplate(t, `
(in-package 'other)
(set 'filler-a 0)
(set 'filler-b 0)
(set 'g 2)
(in-package 'user)
`)
	vm, err := tmpl.NewVM()
	require.NoError(t, err)
	// Make enough lookups that the VM makes its table.
	require.False(t, vm.LoadString("warm.lisp", "(app:run)").IsError())
	size, _ := lisp.SymSlotEntries(vm)
	require.NotZero(t, size, "the VM has no slot cache")
	exprs, err := vm.Runtime.Reader.Read("g.lisp", strings.NewReader("g"))
	require.NoError(t, err)
	require.Len(t, exprs, 1)
	form := exprs[0]
	require.True(t, form.IsSealed(), "the reader must seal the node for the cache to take it")
	for range 3 {
		for _, c := range []struct {
			pkg  string
			want int
		}{{"app", 1}, {"other", 2}} {
			require.False(t, vm.InPackage(lisp.String(c.pkg)).IsError())
			got := vm.Eval(form)
			require.Equal(t, lisp.LInt, got.Type, got.String())
			assert.Equal(t, c.want, got.Int, "g in %s", c.pkg)
		}
	}
	// A rebind of a bound name writes this VM's slot and keeps the base, so
	// the cached entry stays in use and must read the new value.
	require.False(t, vm.InPackage(lisp.String("app")).IsError())
	require.False(t, vm.LoadString("w.lisp", "(set 'g 3)").IsError())
	require.True(t, lisp.PackageHasBase(vm, "app"), "a rebind must not thaw")
	assert.Equal(t, 3, vm.Eval(form).Int)
	// A new name goes to the VM's overlay and keeps the base, so the cached
	// entry for g stays in use, and the new name is read through the miss
	// path, which consults the overlay.
	require.False(t, vm.LoadString("w.lisp", "(set 'new-name 0) (set 'g 4)").IsError())
	require.True(t, lisp.PackageHasBase(vm, "app"), "a new name must not thaw")
	assert.Equal(t, 4, vm.Eval(form).Int)
	newForm, err := vm.Runtime.Reader.Read("n.lisp", strings.NewReader("new-name"))
	require.NoError(t, err)
	for range 3 {
		got := vm.Eval(newForm[0])
		require.Equal(t, lisp.LInt, got.Type, got.String())
		assert.Equal(t, 0, got.Int)
	}
	// An export changes a shared table and thaws app.  The thawed package
	// has no base, so the lookup takes the uncached path and still reads
	// the value.
	require.False(t, vm.LoadString("w.lisp", "(export 'new-name) (set 'g 5)").IsError())
	require.False(t, lisp.PackageHasBase(vm, "app"), "an export must thaw")
	assert.Equal(t, 5, vm.Eval(form).Int)
	assert.Equal(t, 0, vm.Eval(newForm[0]).Int)
	require.False(t, vm.InPackage(lisp.String("other")).IsError())
	assert.Equal(t, 2, vm.Eval(form).Int)
}

// TestSymSlotCacheGrowsToCap evaluates more distinct global references than
// the largest table holds, in a loop, so misses keep replacing live entries.
// The table must grow, stop at its cap, and keep every result right.
func TestSymSlotCacheGrowsToCap(t *testing.T) {
	const n = 1500
	var src strings.Builder
	src.WriteString("(in-package 'big)\n(export 'sum)\n")
	for i := range n {
		fmt.Fprintf(&src, "(set 'v%d %d)\n", i, i)
	}
	src.WriteString("(defun sum () (+")
	for i := range n {
		fmt.Fprintf(&src, " v%d", i)
	}
	src.WriteString("))\n(in-package 'user)\n")
	tmpl, _ := symSlotTemplate(t, src.String())
	vm, err := tmpl.NewVM()
	require.NoError(t, err)
	want := n * (n - 1) / 2
	for range 4 {
		got := vm.LoadString("sum.lisp", "(big:sum)")
		require.Equal(t, lisp.LInt, got.Type, got.String())
		require.Equal(t, want, got.Int)
	}
	size, used := lisp.SymSlotEntries(vm)
	assert.Equal(t, lisp.SymSlotMaxEntries, size)
	assert.NotZero(t, used)
}

// TestSymSlotCacheIsPerVM runs two VMs of one template.  Each has its own
// table, and a write in one VM does not change what the other reads.
func TestSymSlotCacheIsPerVM(t *testing.T) {
	tmpl, _ := symSlotTemplate(t, "")
	a, err := tmpl.NewVM()
	require.NoError(t, err)
	b, err := tmpl.NewVM()
	require.NoError(t, err)
	for _, vm := range []*lisp.LEnv{a, b} {
		assert.Equal(t, 1, vm.LoadString("r.lisp", "(app:read-g)").Int)
	}
	require.False(t, a.LoadString("w.lisp", "(app:set-g 5)").IsError())
	assert.Equal(t, 5, a.LoadString("r.lisp", "(app:read-g)").Int)
	assert.Equal(t, 1, b.LoadString("r.lisp", "(app:read-g)").Int)
}
