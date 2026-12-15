// Copyright © 2026 The ELPS authors

package lisp

import (
	"strconv"
	"testing"

	"github.com/stretchr/testify/assert"
	"github.com/stretchr/testify/require"
)

// TestLazyTable checks a paged table against a flat slice at the sizes
// where the page arithmetic can go wrong: empty, one slot, one slot either
// side of a page boundary, and several pages with a short last page.
func TestLazyTable(t *testing.T) {
	for _, bits := range []uint8{lazyPageBits1, lazyPageBits2, lazyPageBits3} {
		page := 1 << bits
		for _, n := range []int{0, 1, page - 1, page, page + 1, 3*page - 1, 3 * page, 3*page + 1, 10*page + 7} {
			var table lazyTable[int]
			table.init(n, bits)
			flat := make([]int, n)
			for i := range n {
				require.Zero(t, table.get(i), "bits %d, n %d: slot %d before any store", bits, n, i)
			}
			// Store out of order, so that a page is allocated by a store
			// into its middle and into its last slot.
			for k := range n {
				i := (k*7 + 3) % n
				if k%3 == 0 {
					continue
				}
				flat[i] = i + 1
				table.set(i, i+1)
			}
			for i := range n {
				require.Equal(t, flat[i], table.get(i), "bits %d, n %d: slot %d", bits, n, i)
			}
			slots := 0
			for _, p := range table.pages {
				assert.LessOrEqual(t, len(p), page)
				slots += len(p)
			}
			assert.LessOrEqual(t, slots, n, "bits %d, n %d: the pages hold more slots than the plan has", bits, n)
		}
	}
}

// A missing page is normal for a valid index. An invalid index must
// fail before a write can allocate a page or change the page list.
func TestLazyTableBounds(t *testing.T) {
	const page = 1 << lazyPageBits1
	for _, n := range []int{0, page, page + 1} {
		var table lazyTable[int]
		table.init(n, lazyPageBits1)
		for _, i := range []int{-1, n, n + page} {
			assert.Panics(t, func() { table.get(i) }, "get(%d), n=%d", i, n)
			assert.Panics(t, func() { table.slot(i) }, "slot(%d), n=%d", i, n)
			assert.Nil(t, table.pages)
		}
	}
}

// The first store can land in the short last page. A later store to
// another page must preserve both the value and the address of that slot.
func TestLazyTableFirstPage(t *testing.T) {
	const page = 1 << lazyPageBits1
	var table lazyTable[int]
	table.init(4*page+2, lazyPageBits1)
	last := table.slot(4*page + 1)
	*last = 7
	require.Len(t, table.pages, 1)
	assert.Len(t, table.pages[0], 2)
	assert.Zero(t, table.get(1))
	assert.Equal(t, 7, table.get(4*page+1))

	table.set(1, 9)
	require.Len(t, table.pages, 5)
	assert.Nil(t, table.pages[2])
	assert.Same(t, last, table.slot(4*page+1))
	assert.Equal(t, 7, *last)
	assert.Equal(t, 9, table.get(1))
}

// A Go nil is an invalid value. Lisp's empty list is Nil(). A failed Put
// must leave both the old binding and any pending lazy fill intact.
func TestPackagePutNil(t *testing.T) {
	source := templateOwnershipEnv()
	shared, private, fresh := Symbol("shared"), Symbol("private"), Symbol("new")
	source.Runtime.Package.Put(shared, Nil())
	source.Runtime.Package.Put(private, Int(1))
	check := func(t *testing.T, pkg *Package) {
		t.Helper()
		// Key validation takes precedence even when the value is invalid.
		require.Equal(t, LError, pkg.Put(Int(0), nil).Type)
		require.Equal(t, LError, pkg.Put(Symbol(TrueSymbol), nil).Type)
		for _, sym := range []*LVal{shared, private, fresh} {
			require.Panics(t, func() { pkg.Put(sym, nil) }, sym.Str)
		}
		require.Same(t, Nil(), pkg.Get(shared))
		require.Equal(t, 1, pkg.Get(private).Int)
		_, bound := pkg.Symbol(fresh.Str)
		require.False(t, bound)
	}
	t.Run("plain", func(t *testing.T) { check(t, source.Runtime.Package) })
	frozen := TemplateWithFrozenPackages("user")
	eager := TemplateWithEagerInstantiation()
	for _, tc := range []struct {
		name string
		opts []TemplateOption
		thaw bool
	}{
		{"lazy", nil, false},
		{"lazy-frozen", []TemplateOption{frozen}, false},
		{"lazy-thawed", []TemplateOption{frozen}, true},
		{"eager", []TemplateOption{eager}, false},
		{"eager-frozen", []TemplateOption{eager, frozen}, false},
		{"eager-thawed", []TemplateOption{eager, frozen}, true},
	} {
		t.Run(tc.name, func(t *testing.T) {
			tmpl, err := NewTemplate(source, tc.opts...)
			require.NoError(t, err)
			vm, err := tmpl.NewVM()
			require.NoError(t, err)
			pkg := vm.Runtime.Package
			if tc.thaw {
				pkg.Export(shared.Str)
			}
			check(t, pkg)
		})
	}
}

// The eager table shares its allocation with the package. An old slot
// array left on that table would retain values after a thaw and rebind.
func TestEagerPackageReleasesSlotsOnThaw(t *testing.T) {
	source := templateOwnershipEnv()
	source.Runtime.Package.Put(Symbol("x"), Int(1))
	tmpl, err := NewTemplate(source, TemplateWithFrozenPackages("user"), TemplateWithEagerInstantiation())
	require.NoError(t, err)
	vm, err := tmpl.NewVM()
	require.NoError(t, err)
	pkg := vm.Runtime.Package
	table := pkg.baseValues
	require.NotNil(t, table)
	pkg.Export("x")
	assert.Nil(t, table.pages)
	assert.Nil(t, table.one[0])
}

// Check the storage before the first store can trim the last page.
// A one-binding package should pay for only one slot.
func TestSmallPackageSlotPage(t *testing.T) {
	for n := 1; n < 1<<packagePageBits; n++ {
		pkg := &Package{base: &packageBase{bindings: make([]templateBinding, n)}}
		pkg.ensureBaseValues()
		assert.Equal(t, n, cap(pkg.baseValues.one[0]))
		last := Int(n)
		pkg.baseValues.set(n-1, last)
		assert.Same(t, last, pkg.slotValue(n-1))
	}
}

// The first page includes the table. The next two share one allocation
// even when their indices are far apart and the last page is short.
func TestPackageSlotPageAllocations(t *testing.T) {
	const page = 1 << packagePageBits
	pkg := &Package{base: &packageBase{bindings: make([]templateBinding, 5*page+1)}}
	a, b, c := Int(1), Int(2), Int(3)
	allocs := testing.AllocsPerRun(100, func() {
		pkg.baseValues = nil
		pkg.ensureBaseValues()
		pkg.baseValues.set(page, a)
		pkg.baseValues.set(5*page, b)
		pkg.baseValues.set(0, c)
	})
	assert.LessOrEqual(t, allocs, 3.0, "first page, page list and one pair")
	assert.Len(t, pkg.baseValues.pages[5], 1)
	assert.Nil(t, pkg.baseValues.pages[2])
	assert.Same(t, a, pkg.slotValue(page))
	assert.Same(t, b, pkg.slotValue(5*page))
	assert.Same(t, c, pkg.slotValue(0))
}

// A pending count that reaches zero early loses the only way to resolve
// an empty private slot. Detect that before thaw can publish a marker.
func TestPackageMissingLazyInstance(t *testing.T) {
	source := templateOwnershipEnv()
	source.Runtime.Package.Put(Symbol("first"), Int(1))
	source.Runtime.Package.Put(Symbol("pending"), Int(2))
	tmpl, err := NewTemplate(source, TemplateWithFrozenPackages("user"))
	require.NoError(t, err)
	vm, err := tmpl.NewVM()
	require.NoError(t, err)
	pkg := vm.Runtime.Package
	i, ok := pkg.base.index.Lookup("pending")
	require.True(t, ok)
	pkg.lazy.pending = 1
	require.Equal(t, 1, pkg.Get(Symbol("first")).Int)
	require.Nil(t, pkg.lazy.inst)

	const want = "pending package binding without a lazy instance"
	assert.PanicsWithValue(t, want, func() { pkg.Get(Symbol("pending")) })
	assert.PanicsWithValue(t, want, func() { pkg.slotIdentity(i) })
	assert.PanicsWithValue(t, want, func() { pkg.bindingIsFun("pending", nil) })
	assert.PanicsWithValue(t, want, func() { pkg.Put(Symbol("pending"), Int(3)) })
	assert.PanicsWithValue(t, want, func() { pkg.Export("first") })
	assert.Nil(t, pkg.symbols)

	// A thaw can also precede the bad count. Check the marker before
	// a function lookup tries to find its descriptor by name.
	thawed, err := tmpl.NewVM()
	require.NoError(t, err)
	pkg = thawed.Runtime.Package
	pkg.Export("first")
	pkg.lazy.pending = 1
	require.Equal(t, 1, pkg.Get(Symbol("first")).Int)
	assert.PanicsWithValue(t, want, func() { pkg.bindingIsFun("pending", nil) })
}

func TestTemplatePackageSlotPages(t *testing.T) {
	source := templateOwnershipEnv()
	pkg := source.Runtime.Package
	pkg.Put(Symbol("a"), Int(1))
	shared := String("shared")
	shared.SealAST()
	pkg.Put(Symbol("b"), shared)
	for i := range 2 * (1 << packagePageBits) {
		pkg.Put(Symbol("middle"+strconv.Itoa(i)), Int(i))
	}
	pkg.Put(Symbol("z"), Int(2))
	tmpl, err := NewTemplate(source, TemplateWithFrozenPackages("user"))
	require.NoError(t, err)
	vm, err := tmpl.NewVM()
	require.NoError(t, err)
	pkg = vm.Runtime.Package

	// The template assigns slots. Derive the pages from its index so
	// the test does not depend on the order of the binding descriptors.
	slotOf := func(name string) int {
		t.Helper()
		i, ok := pkg.base.index.Lookup(name)
		require.True(t, ok, name)
		return i
	}
	zPage, aPage := slotOf("z")>>packagePageBits, slotOf("a")>>packagePageBits
	b := slotOf("b")
	require.Equal(t, aPage, b>>packagePageBits)
	require.NotEqual(t, zPage, aPage, "the write must promote the single page to a page list")
	z, ok := pkg.Symbol("z")
	require.True(t, ok)
	require.Equal(t, 2, z.Int)
	require.Len(t, pkg.baseValues.pages, 1)
	assert.Equal(t, zPage<<packagePageBits, pkg.baseValues.firstSlot)
	assert.Same(t, shared, pkg.Get(Symbol("b")))
	assert.Same(t, shared, pkg.slotValue(b), "a missing page should read the descriptor inline")
	require.Len(t, pkg.baseValues.pages, 1, "a shared read allocated a page")
	pkg.Put(Symbol("a"), Int(3))
	lastPage := (len(pkg.base.bindings) - 1) >> packagePageBits
	require.Len(t, pkg.baseValues.pages, lastPage+1)
	var middle *LVal
	for i, page := range pkg.baseValues.pages {
		if i == zPage || i == aPage {
			assert.NotNil(t, page)
			continue
		}
		assert.Nil(t, page, "unexpected allocation for page %d", i)
		// A binding on an untouched page must still resolve after thaw.
		middle = Symbol(pkg.base.bindings[i<<packagePageBits].name)
	}
	require.NotNil(t, middle)
	pending := pkg.lazy.pending
	assert.Same(t, shared, pkg.Get(Symbol("b")))
	assert.Same(t, shared, pkg.baseValues.get(b), "the next read should hit the private page")
	assert.Equal(t, pending, pkg.lazy.pending, "a shared read settled a private binding")
	pkg.Put(Symbol("b"), Nil())
	assert.Same(t, Nil(), pkg.Get(Symbol("b")), "the empty list shadows the shared value")
	assert.Same(t, z, pkg.Get(Symbol("z")))
	assert.True(t, pkg.Frozen())

	pkg.Export("a")
	assert.Nil(t, pkg.baseValues)
	assert.Equal(t, 3, pkg.Get(Symbol("a")).Int)
	assert.Same(t, Nil(), pkg.Get(Symbol("b")))
	assert.Same(t, z, pkg.Get(Symbol("z")))
	assert.Equal(t, source.Runtime.Package.Get(middle).Int, pkg.Get(middle).Int)
	other, err := tmpl.NewVM()
	require.NoError(t, err)
	assert.Equal(t, 1, other.Runtime.Package.Get(Symbol("a")).Int)
	assert.Same(t, shared, other.Runtime.Package.Get(Symbol("b")))
}

// TestLazyTablePagesFollowUse pins what the paging is for: a VM that reads
// one binding of a large plan allocates the pages that binding lands in,
// not a slot for each object of the plan.
func TestLazyTablePagesFollowUse(t *testing.T) {
	vm, err := lazyFixture(t).NewVM()
	require.NoError(t, err)
	inst := lazyInstanceOf(vm)
	require.NotNil(t, inst)
	allocated := func() int {
		n := 0
		for _, p := range inst.values.pages {
			if p != nil {
				n++
			}
		}
		return n
	}
	require.Zero(t, allocated(), "a new VM has built no value")
	require.Nil(t, inst.values.pages, "an unused multi-page table allocated its page list")
	got := vm.Eval(Symbol("lib:v5"))
	require.Equal(t, LSExpr, got.Type, "%v", got)
	assert.Positive(t, allocated())
	if len(inst.values.pages) > 2 {
		assert.Less(t, allocated(), len(inst.values.pages), "one read allocated every page")
	}
}
