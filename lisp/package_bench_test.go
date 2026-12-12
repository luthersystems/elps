// Copyright © 2025 The ELPS authors

package lisp

import (
	"strconv"
	"testing"
)

// benchPackage builds a package with a realistic number of bindings, a
// mix of functions and non-functions, plus one function value bound
// under two names (the shape that used to make Package.Get write
// FunNames on every other lookup — see issue #397).
func benchPackage() (*Package, []*LVal, []*LVal) {
	pkg := NewPackage("bench")
	shared := FunInPackage("bench", "fid-shared", Formals(), func(env *LEnv, args *LVal) *LVal {
		return Nil()
	})
	pkg.Put(Symbol("alpha"), shared)
	pkg.Put(Symbol("beta"), shared)

	funSyms := []*LVal{Symbol("alpha"), Symbol("beta")}
	valSyms := make([]*LVal, 0, 128)
	for i := range 128 {
		name := "fn-" + strconv.Itoa(i)
		pkg.Put(Symbol(name), FunInPackage("bench", "fid-"+strconv.Itoa(i), Formals(),
			func(env *LEnv, args *LVal) *LVal { return Nil() }))
		funSyms = append(funSyms, Symbol(name))

		vname := "val-" + strconv.Itoa(i)
		pkg.Put(Symbol(vname), Int(i))
		valSyms = append(valSyms, Symbol(vname))
	}
	return pkg, funSyms, valSyms
}

// BenchmarkPackageGetFun measures the hot path: looking up a symbol
// bound to a function.  This is the path issue #397 lived on.
func BenchmarkPackageGetFun(b *testing.B) {
	pkg, funSyms, _ := benchPackage()
	b.ReportAllocs()
	b.ResetTimer()
	for i := range b.N {
		pkg.Get(funSyms[i%len(funSyms)])
	}
}

// BenchmarkPackageGetFunAliased hammers only the two names bound to the
// same function value.  Pre-fix every iteration wrote FunNames; post-fix
// it is a pure read.
func BenchmarkPackageGetFunAliased(b *testing.B) {
	pkg, _, _ := benchPackage()
	alpha, beta := Symbol("alpha"), Symbol("beta")
	b.ReportAllocs()
	b.ResetTimer()
	for i := range b.N {
		if i%2 == 0 {
			pkg.Get(alpha)
		} else {
			pkg.Get(beta)
		}
	}
}

// BenchmarkPackageGetVal is the control: looking up a non-function
// binding never touched FunNames, so this arm should not move.
func BenchmarkPackageGetVal(b *testing.B) {
	pkg, _, valSyms := benchPackage()
	b.ReportAllocs()
	b.ResetTimer()
	for i := range b.N {
		pkg.Get(valSyms[i%len(valSyms)])
	}
}

// BenchmarkFrozenGlobalRead measures the global read in a hot loop. Use
// one sealed symbol so the slot cache removes the cost of hashing its name.
func BenchmarkFrozenGlobalRead(b *testing.B) {
	source := templateOwnershipEnv()
	// Keep car, constant and global together beyond page zero. Reading
	// global gives both shared values a page without reading either one.
	for i := range 100 {
		source.Runtime.Package.Put(Symbol("binding-"+strconv.Itoa(i)), Int(i))
	}
	for _, def := range DefaultBuiltins() {
		if def.Name() == "car" {
			source.AddBuiltins(false, def)
			break
		}
	}
	constant := String("constant")
	constant.SealAST()
	source.Runtime.Package.Put(Symbol("constant"), constant)
	source.Runtime.Package.Put(Symbol("global"), Int(42))
	frozen := TemplateWithFrozenPackages("user")
	policy := TemplateWithBuiltinPolicy(func(v *LVal) bool { return v.Builtin() != nil })
	eager := []TemplateOption{frozen, policy, TemplateWithEagerInstantiation()}
	lazy := []TemplateOption{frozen, policy}
	for _, tc := range []struct {
		name        string
		opts        []TemplateOption
		first, read string
	}{
		{"eager", eager, "global", "global"},
		{"lazy", lazy, "global", "global"},
		{"lazy-multiple-pages", lazy, "binding-0", "global"},
		{"eager-shared-builtin", eager, "global", "car"},
		{"lazy-shared-builtin", lazy, "global", "car"},
		{"eager-shared-constant", eager, "global", "constant"},
		{"lazy-shared-constant", lazy, "global", "constant"},
		{"lazy-shared-missing-page", lazy, "binding-0", "car"},
	} {
		b.Run(tc.name, func(b *testing.B) {
			tmpl, err := NewTemplate(source, tc.opts...)
			if err != nil {
				b.Fatal(err)
			}
			vm, err := tmpl.NewVM()
			if err != nil {
				b.Fatal(err)
			}
			// A fresh lazy package reads all shared values directly from
			// the plan. Force a private table before warming the slot cache.
			pkg := vm.Runtime.Package
			if vm.Get(Symbol(tc.first)).IsError() || pkg.baseValues == nil || !pkg.Frozen() {
				b.Fatal("expected a frozen package with private slots")
			}
			sym := Symbol(tc.read)
			sym.SealAST()
			for range symSlotWarmup + 1 {
				vm.Get(sym)
			}
			if vm.Runtime.symSlots == nil || vm.Runtime.symSlots.entry(sym).sym != sym {
				b.Fatal("expected a cached global")
			}
			got := vm.Get(sym)
			if tc.read == "global" {
				if got.Int != 42 {
					b.Fatal(got)
				}
			} else if got == nil || got != pkg.base.bindings[vm.Runtime.symSlots.entry(sym).slot].value.shared {
				b.Fatalf("%s must be shared by all VMs", tc.read)
			}
			b.ReportAllocs()
			for b.Loop() {
				vm.Get(sym)
			}
		})
	}
}

// BenchmarkPackageGetFunParallel measures the concurrent case the fix
// exists for: many goroutines reading one shared *Package.  Pre-fix this
// benchmark is not merely slow, it is a fatal runtime error.
func BenchmarkPackageGetFunParallel(b *testing.B) {
	pkg, funSyms, _ := benchPackage()
	b.ReportAllocs()
	b.ResetTimer()
	b.RunParallel(func(pb *testing.PB) {
		i := 0
		for pb.Next() {
			pkg.Get(funSyms[i%len(funSyms)])
			i++
		}
	})
}

// BenchmarkFirstNameLookup looks up one function's first name in packages
// of growing size.  The FID index (luthersystems/elps#847) reads only that
// function's names, so the time does not grow with the package.
func BenchmarkFirstNameLookup(b *testing.B) {
	for _, size := range []int{100, 1000, 10000} {
		env := templateOwnershipEnv()
		pkg := env.Runtime.Package
		fn := env.Lambda(Formals(), []*LVal{Int(1)})
		for i := range size {
			pkg.Put(Symbol("v"+strconv.Itoa(i)), env.Lambda(Formals(), []*LVal{Int(i)}))
		}
		pkg.Put(Symbol("zz-fn"), fn)
		fid := fn.FID()
		b.Run("FunNameByFID/"+strconv.Itoa(size), func(b *testing.B) {
			for b.Loop() {
				if _, ok := pkg.FunNameByFID(fid); !ok {
					b.Fatal("not found")
				}
			}
		})
		b.Run("FirstNameOf/"+strconv.Itoa(size), func(b *testing.B) {
			for b.Loop() {
				if _, ok, _ := pkg.FirstNameOf(fn); !ok {
					b.Fatal("not found")
				}
			}
		})
	}
}
