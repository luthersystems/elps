// Copyright © 2026 The ELPS authors

// Exact allocation pins exclude race and ownership instrumentation, as in
// sort_alloc_pin_test.go. Behavioral coverage lives in
// template_builtin_cells_test.go.
//go:build !race && !elpscheck

package lisp

import "testing"

// TestTemplateBuiltinReadAllocs pins the cost of the first reads of
// registered builtins from a frozen package in a forked VM (issue #870).
func TestTemplateBuiltinReadAllocs(t *testing.T) {
	_, tmpl, syms := builtinCellsTemplate(t)
	var err error
	const runs = 50
	vms := make([]*LEnv, runs+1)
	for i := range vms {
		if vms[i], err = tmpl.NewVM(); err != nil {
			t.Fatal(err)
		}
	}
	next := 0
	allocs := testing.AllocsPerRun(runs, func() {
		pkg := vms[next].Runtime.Registry.packages[DefaultLangPackage]
		next++
		for _, sym := range syms {
			pkg.Get(sym)
		}
	})
	inst := lazyInstanceOf(vms[0])
	values, functions := lazyTablePages(&inst.values), lazyTablePages(&inst.functions)
	pages := values + functions
	if most := (len(syms) + 1) / 2; pages > most {
		t.Errorf("first reads of %d builtins stored into %d table pages, want at most %d", len(syms), pages, most)
	}
	// The first page uses the inline slice header. Each table that
	// reaches a second page needs one list, however many pages follow.
	pkg := vms[0].Runtime.Registry.packages[DefaultLangPackage]
	lists := 0
	for _, n := range []int{values, functions, lazyTablePages(pkg.baseValues)} {
		if n > 1 {
			lists++
		}
	}
	// Allow a value and function data per builtin, plus the package's
	// first page, which shares its allocation with the table header.
	if limit := float64(2*len(syms) + 1 + pages + lists); allocs > limit {
		t.Errorf("first reads of %d builtins allocated %v objects, want at most %v", len(syms), allocs, limit)
	}
}

// lazyTablePages returns the number of pages a VM has allocated in one of
// its tables of built objects.
func lazyTablePages[T any](table *lazyTable[T]) int {
	if table == nil {
		return 0
	}
	n := 0
	for _, page := range table.pages {
		if page != nil {
			n++
		}
	}
	return n
}
