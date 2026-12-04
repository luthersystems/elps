// Copyright © 2026 The ELPS authors

//go:build !elpscheck

package lisp

// checkSymSlot is free in production builds.  Checked builds compare every
// cached lookup with the uncached one (symslot_elpscheck.go).
func checkSymSlot(*Package, *LVal, *LVal) {}
