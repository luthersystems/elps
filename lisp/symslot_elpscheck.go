// Copyright © 2026 The ELPS authors

//go:build elpscheck

package lisp

import "fmt"

// checkSymSlot compares a lookup the slot cache answered with the uncached
// lookup, and panics when they differ.  Every test run with -tags elpscheck
// (make test-elpscheck, which CI runs) is so a differential run of the cache
// against Package.get over the whole suite.
//
// The cached lookup runs first, so a lazy slot is already filled here and
// get returns the same object.  The two results must be the same pointer.
func checkSymSlot(pkg *Package, k, got *LVal) {
	if want := pkg.get(k); want != got {
		panic(fmt.Sprintf("elpscheck: slot cache returned %p for %q in package %q, Package.get returned %p", got, k.Str, pkg.Name, want))
	}
}
