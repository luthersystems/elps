// Copyright © 2026 The ELPS authors

package lisp

import (
	"runtime"
	"strconv"
	"testing"
	"weak"
)

// lazyFixture publishes a graph with sharing and a cycle:
//
//	user:shared  = (1 2)
//	user:a       = {"x": shared, "y": shared, "self": a, "inner": {"z": shared}}
//	user:b       = shared
//	lib:fn       = a closure; lib:v0..v199 scalars in lists
func lazyFixture(t *testing.T, opts ...TemplateOption) *Template {
	t.Helper()
	source := templateOwnershipEnv()
	user := source.Runtime.Package
	shared := QExpr([]*LVal{Int(1), Int(2)})
	a := SortedMap()
	inner := SortedMap()
	inner.MapSetString("z", shared)
	a.MapSetString("x", shared)
	a.MapSetString("y", shared)
	a.MapSetString("inner", inner)
	a.MapSetString("self", a)
	user.Put(Symbol("shared"), shared)
	user.Put(Symbol("a"), a)
	user.Put(Symbol("b"), shared)
	lib := source.Runtime.Registry.DefinePackage("lib")
	lib.Put(Symbol("fn"), source.Lambda(Formals(), []*LVal{Int(1)}))
	for n := range 200 {
		lib.Put(Symbol("v"+strconv.Itoa(n)), QExpr([]*LVal{Int(n), String("s")}))
	}
	tmpl, err := NewTemplate(source, append([]TemplateOption{TemplateWithFrozenPackages("lib")}, opts...)...)
	if err != nil {
		t.Fatal(err)
	}
	return tmpl
}

func lazyInstanceOf(vm *LEnv) *lazyInstance {
	for _, pkg := range vm.Runtime.Registry.packages {
		if pkg.lazy.inst != nil {
			return pkg.lazy.inst
		}
	}
	return nil
}

// TestTemplateLazySlotStorage exercises the initial descriptor reads and both
// ways to leave that state: filling/writing a slot, or thawing straight to a
// symbol table. Shared-only packages never need a lazy-instance link.
func TestTemplateLazySlotStorage(t *testing.T) {
	for _, frozen := range []bool{false, true} {
		for _, pending := range []bool{false, true} {
			for _, action := range []string{"fill", "overwrite", "shared-write", "thaw"} {
				t.Run("frozen="+strconv.FormatBool(frozen)+"/pending="+strconv.FormatBool(pending)+"/"+action, func(t *testing.T) {
					source := templateOwnershipEnv()
					pkg := source.Runtime.Package
					pkg.Put(Symbol("shared"), Nil())
					// A nil binding must not be mistaken for a pending value.
					pkg.symbols["nil"] = nil
					if pending {
						pkg.Put(Symbol("private"), QExpr([]*LVal{Int(7)}))
					}
					var opts []TemplateOption
					if frozen {
						opts = append(opts, TemplateWithFrozenPackages("user"))
					}
					tmpl, err := NewTemplate(source, opts...)
					if err != nil {
						t.Fatal(err)
					}
					vm, err := tmpl.NewVM()
					if err != nil {
						t.Fatal(err)
					}
					pkg = vm.Runtime.Package
					if pkg.baseValues != nil || (pkg.lazy.inst != nil) != pending || pkg.Frozen() != frozen {
						t.Fatal("fresh package has unexpected storage, lazy link or frozen state")
					}
					if v, ok := pkg.Symbol("shared"); !ok || v != Nil() {
						t.Fatalf("shared binding = %v, %v", v, ok)
					}
					if v, ok := pkg.Symbol("nil"); !ok || v != nil {
						t.Fatalf("nil binding = %v, %v", v, ok)
					}
					if pkg.baseValues != nil {
						t.Fatal("shared/nil read allocated private slot storage")
					}
					switch action {
					case "fill":
						if pending {
							if v, _ := pkg.Symbol("private"); v.Cells[0].Int != 7 {
								t.Fatalf("private binding = %v", v)
							}
						}
					case "overwrite":
						if pending {
							pkg.Put(Symbol("private"), Int(9))
						}
					case "shared-write":
						pkg.Put(Symbol("shared"), Int(9))
					case "thaw":
						pkg.Export("shared")
						if pkg.baseValues != nil || pkg.base != nil {
							t.Fatal("thaw allocated unnecessary slot storage or retained the base")
						}
					}
					if action != "shared-write" {
						if v, _ := pkg.Symbol("shared"); v != Nil() {
							t.Fatal("privatization lost a shared binding")
						}
					}
					if pending && (action == "fill" || action == "overwrite") && pkg.lazy != (lazyPackage{}) {
						t.Fatal("settled embedded lazy state retained a VM or base")
					}
					if v, ok := pkg.Symbol("nil"); !ok || v != nil {
						t.Fatal("privatization lost a nil binding")
					}
					// A second VM still reads the original immutable descriptors.
					other, err := tmpl.NewVM()
					if err != nil {
						t.Fatal(err)
					}
					if v, _ := other.Runtime.Package.Symbol("shared"); v != Nil() {
						t.Fatal("slot write changed the template or another VM")
					}
					if pending {
						if v, _ := other.Runtime.Package.Symbol("private"); v.Cells[0].Int != 7 {
							t.Fatal("fill/write changed another VM's pending binding")
						}
					}
					pkg.symbolTable() // settles bindings carried across a thaw
					if pkg.lazy != (lazyPackage{}) {
						t.Fatal("fully materialized package retained its embedded lazy state")
					}
					checkPackageBases(tmpl.plan.packages)
				})
			}
		}
	}
}

func TestTemplateLazyIdentityAndSharing(t *testing.T) {
	for _, mode := range []string{"lazy", "eager"} {
		t.Run(mode, func(t *testing.T) {
			var opts []TemplateOption
			if mode == "eager" {
				opts = append(opts, TemplateWithEagerInstantiation())
			}
			vm, err := lazyFixture(t, opts...).NewVM()
			if err != nil {
				t.Fatal(err)
			}
			user := vm.Runtime.Registry.Package("user")
			if user.Frozen() {
				t.Fatal("an unfrozen package reports Frozen")
			}
			// Reach the shared list through the map first, then the slots.
			a, _ := user.Symbol("a")
			x := testMapGet(a, "x")
			if testMapGet(a, "y") != x || testMapGet(testMapGet(a, "inner"), "z") != x {
				t.Fatal("shared value materialized twice through one map")
			}
			if testMapGet(a, "self") != a {
				t.Fatal("cycle not closed")
			}
			b, _ := user.Symbol("b")
			shared, _ := user.Symbol("shared")
			if b != x || shared != x {
				t.Fatal("slot and map entry disagree on a shared value")
			}
			if again, _ := user.Symbol("a"); again != a {
				t.Fatal("slot identity unstable")
			}
			// Mutation is visible through every path, and only in this VM.
			x.Cells[0] = Int(99) //elps:mutates test mutates its own VM's private list
			other, err := lazyFixture(t, opts...).NewVM()
			if err != nil {
				t.Fatal(err)
			}
			if b.Cells[0].Int != 99 {
				t.Fatal("mutation not shared within the VM")
			}
			ob, _ := other.Runtime.Registry.Package("user").Symbol("b")
			if ob.Cells[0].Int != 1 {
				t.Fatal("mutation leaked across VMs")
			}
		})
	}
}

// TestTemplateLazyMaterializesOnlyWhatIsReached pins the point of laziness.
func TestTemplateLazyMaterializesOnlyWhatIsReached(t *testing.T) {
	vm, err := lazyFixture(t).NewVM()
	if err != nil {
		t.Fatal(err)
	}
	inst := lazyInstanceOf(vm)
	if inst == nil {
		t.Fatal("no lazy instance")
	}
	total := len(inst.p.values)
	if inst.count != 0 {
		t.Fatalf("NewVM materialized %d of %d values", inst.count, total)
	}
	lib := vm.Runtime.Registry.Package("lib")
	v7, _ := lib.Symbol("v7")
	if v7.Cells[0].Int != 7 {
		t.Fatalf("v7 = %v", v7)
	}
	if inst.count > 4 {
		t.Fatalf("one slot materialized %d of %d values", inst.count, total)
	}
	lib.symbolTable()
	if lib.lazy.inst != nil {
		t.Fatal("a fully materialized package kept its lazy link")
	}
	eager, err := lazyFixture(t, TemplateWithEagerInstantiation()).NewVM()
	if err != nil {
		t.Fatal(err)
	}
	if lazyInstanceOf(eager) != nil {
		t.Fatal("TemplateWithEagerInstantiation built a lazy VM")
	}
}

// TestTemplateLazyThawKeepsPendingBindings: a write thaws a package without
// materializing its other bindings, and no reader sees the marker.
func TestTemplateLazyThawKeepsPendingBindings(t *testing.T) {
	vm, err := lazyFixture(t).NewVM()
	if err != nil {
		t.Fatal(err)
	}
	lib := vm.Runtime.Registry.Package("lib")
	inst := lib.lazy.inst
	lib.Put(Symbol("v3"), Int(-3)) // overwrite a pending binding
	lib.Export("new")              // a table write; a new binding alone does not thaw
	lib.Put(Symbol("new"), Int(1))
	if lib.Frozen() || lib.base != nil {
		t.Fatal("write did not thaw")
	}
	if inst.count != 0 {
		t.Fatalf("thaw materialized %d values", inst.count)
	}
	if v, _ := lib.Symbol("v3"); v.Int != -3 {
		t.Fatalf("v3 = %v", v)
	}
	if v, _ := lib.Symbol("v4"); v.Type != LSExpr || v.Cells[0].Int != 4 {
		t.Fatalf("v4 = %v", v)
	}
	for name, v := range lib.symbolTable() {
		if v == lazyPending {
			t.Fatalf("%s leaked the pending marker", name)
		}
	}
	if lib.lazy.inst != nil {
		t.Fatal("thawed package kept its lazy link after materializing everything")
	}
}

// TestTemplateLazyMapPendingAccounting: Set and Del of a pending entry, and a
// full sweep, leave no marker and drop the map's lazy link.
func TestTemplateLazyMapPendingAccounting(t *testing.T) {
	vm, err := lazyFixture(t).NewVM()
	if err != nil {
		t.Fatal(err)
	}
	a, _ := vm.Runtime.Registry.Package("user").Symbol("a")
	sm, isSorted := a.Map().mapBacking.(sortedmap)
	if !isSorted {
		t.Fatalf("map backing: got %T, want sortedmap", a.Map().mapBacking)
	}
	if sm.lz == nil || sm.lz.pending == 0 {
		t.Fatal("map has nothing pending")
	}
	sm.Set(String("x"), Int(1))
	sm.Del(String("inner"))
	buf := make([]*LVal, sm.Len())
	sm.Entries(buf)
	for _, pair := range buf {
		if pair.Cells[1] == lazyPending {
			t.Fatal("Entries leaked the pending marker")
		}
	}
	if sm.lz.pending != 0 || sm.lz.inst != nil {
		t.Fatalf("map kept its lazy link: pending=%d", sm.lz.pending)
	}
}

// TestTemplateLazyDetachParity: detach walks a pending map exactly as it walks
// an eager one.
func TestTemplateLazyDetachParity(t *testing.T) {
	get := func(opts ...TemplateOption) string {
		vm, err := lazyFixture(t, opts...).NewVM()
		if err != nil {
			t.Fatal(err)
		}
		inner, _ := vm.Runtime.Registry.Package("user").Symbol("a")
		d, err := testMapGet(inner, "inner").detach()
		if err != nil {
			t.Fatal(err)
		}
		return d.String()
	}
	if lazy, eager := get(), get(TemplateWithEagerInstantiation()); lazy != eager {
		t.Fatalf("detach: lazy %s, eager %s", lazy, eager)
	}
}

// TestTemplateLazySlotWrite: rebinding an existing name writes the VM's slot
// (putSlot) without thawing or materializing, in frozen and unfrozen packages.
func TestTemplateLazySlotWrite(t *testing.T) {
	vm, err := lazyFixture(t).NewVM()
	if err != nil {
		t.Fatal(err)
	}
	for _, name := range []string{"lib", "user"} {
		pkg := vm.Runtime.Registry.Package(name)
		inst := pkg.lazy.inst
		before, pending := inst.count, pkg.lazy.pending
		sym := "v5"
		if name == "user" {
			sym = "b"
		}
		pkg.Put(Symbol(sym), Int(-5))
		if pkg.base == nil {
			t.Fatalf("%s: rebinding an existing name thawed", name)
		}
		if inst.count != before {
			t.Fatalf("%s: slot write materialized %d values", name, inst.count-before)
		}
		if pkg.lazy.inst != nil && pkg.lazy.pending != pending-1 {
			t.Fatalf("%s: pending %d, want %d", name, pkg.lazy.pending, pending-1)
		}
		if v, _ := pkg.Symbol(sym); v.Int != -5 {
			t.Fatalf("%s: %s = %v", name, sym, v)
		}
	}
	// The overwritten slot's old value is still shared correctly elsewhere.
	a, _ := vm.Runtime.Registry.Package("user").Symbol("a")
	shared, _ := vm.Runtime.Registry.Package("user").Symbol("shared")
	if testMapGet(a, "x") != shared {
		t.Fatal("sharing broken after a slot write")
	}
}

// TestTemplateLazyPrewarm: a VM created with VMWithPrewarm builds, at NewVM,
// exactly the values the one earlier VM read, with the same identities and
// sharing, and a VM created without it still builds nothing.
func TestTemplateLazyPrewarm(t *testing.T) {
	tmpl := lazyFixture(t)
	first, err := tmpl.NewVM(VMWithPrewarm()) // nothing is hot yet
	if err != nil {
		t.Fatal(err)
	}
	if n := lazyInstanceOf(first).count; n != 0 {
		t.Fatalf("prewarm with an empty hot set built %d values", n)
	}
	lib := first.Runtime.Registry.Package("lib")
	lib.Symbol("v7")
	a, _ := first.Runtime.Registry.Package("user").Symbol("a")
	testMapGet(a, "x")
	used := lazyInstanceOf(first).count

	warm, err := tmpl.NewVM(VMWithPrewarm())
	if err != nil {
		t.Fatal(err)
	}
	inst := lazyInstanceOf(warm)
	if inst.count != used {
		t.Fatalf("prewarm built %d values, earlier VM used %d", inst.count, used)
	}
	user := warm.Runtime.Registry.Package("user")
	wa, _ := user.Symbol("a")
	shared, _ := user.Symbol("shared")
	if testMapGet(wa, "x") != shared || testMapGet(wa, "self") != wa || testMapGet(testMapGet(wa, "inner"), "z") != shared {
		t.Fatal("prewarm broke identity or sharing")
	}
	if v, _ := warm.Runtime.Registry.Package("lib").Symbol("v7"); v.Cells[0].Int != 7 {
		t.Fatalf("v7 = %v", v)
	}
	if fa, _ := first.Runtime.Registry.Package("user").Symbol("a"); fa == wa {
		t.Fatal("prewarmed VM shares a value with another VM")
	}
	cold, err := tmpl.NewVM()
	if err != nil {
		t.Fatal(err)
	}
	if n := lazyInstanceOf(cold).count; n != 0 {
		t.Fatalf("a VM without VMWithPrewarm built %d values", n)
	}
	eager, err := lazyFixture(t, TemplateWithEagerInstantiation()).NewVM(VMWithPrewarm())
	if err != nil || lazyInstanceOf(eager) != nil {
		t.Fatalf("VMWithPrewarm on an eager template: %v", err)
	}
}

// TestTemplatePackageSlotsDoNotRetainOtherPackages: retaining one package of
// a VM must not keep another package's values alive through a shared slot
// backing array.
func TestTemplatePackageSlotsDoNotRetainOtherPackages(t *testing.T) {
	for _, mode := range []string{"lazy", "lazy-frozen", "eager-frozen"} {
		t.Run(mode, func(t *testing.T) {
			source := templateOwnershipEnv()
			source.Runtime.Registry.DefinePackage("tiny").Put(Symbol("x"), Int(1))
			source.Runtime.Registry.DefinePackage("bulk").Put(Symbol("blob"), Bytes(make([]byte, 8<<20)))
			var opts []TemplateOption
			if mode != "lazy" {
				opts = append(opts, TemplateWithFrozenPackages("tiny", "bulk"))
			}
			if mode == "eager-frozen" {
				opts = append(opts, TemplateWithEagerInstantiation())
			}
			tmpl, err := NewTemplate(source, opts...)
			if err != nil {
				t.Fatal(err)
			}
			tiny, blob := lazySlotRetentionVM(t, tmpl)
			runtime.GC()
			runtime.GC()
			if blob.Value() != nil {
				t.Fatal("retaining one package kept another package's value alive")
			}
			if v, _ := tiny.Symbol("x"); v.Int != 1 {
				t.Fatalf("tiny:x = %v", v)
			}
		})
	}
}

//go:noinline
func lazySlotRetentionVM(t *testing.T, tmpl *Template) (*Package, weak.Pointer[LVal]) {
	vm, err := tmpl.NewVM()
	if err != nil {
		t.Fatal(err)
	}
	tiny := vm.Runtime.Registry.Package("tiny")
	tiny.Symbol("x")
	blob, _ := vm.Runtime.Registry.Package("bulk").Symbol("blob")
	if len(blob.Bytes()) != 8<<20 {
		t.Fatal("bulk not built")
	}
	return tiny, weak.Make(blob)
}
