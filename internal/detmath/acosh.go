// Copyright © 2026 The ELPS authors
//
// Adapted from Go 1.27.4's math/acosh.go, Copyright 2010 The Go Authors, under the
// BSD-style license in the Go source distribution.  The changes are the ones
// doc.go describes: math.FMA where Go's arm64 build fuses a product into
// an add, each other product rounded on its own, and no assembly.

package detmath

import "math"

// The original C code, the long comment, and the constants
// below are from FreeBSD's /usr/src/lib/msun/src/e_acosh.c
// and came with this notice. The go code is a simplified
// version of the original C.
//
// ====================================================
// Copyright (C) 1993 by Sun Microsystems, Inc. All rights reserved.
//
// Developed at SunPro, a Sun Microsystems, Inc. business.
// Permission to use, copy, modify, and distribute this
// software is freely granted, provided that this notice
// is preserved.
// ====================================================
//
//
// __ieee754_acosh(x)
// Method :
//	Based on
//	        acosh(x) = log [ x + sqrt(x*x-1) ]
//	we have
//	        acosh(x) := log(x)+ln2,	if x is large; else
//	        acosh(x) := log(2x-1/(sqrt(x*x-1)+x)) if x>2; else
//	        acosh(x) := log1p(t+sqrt(2.0*t+t*t)); where t=x-1.
//
// Special cases:
//	acosh(x) is NaN with signal if x<1.
//	acosh(NaN) is NaN without signal.
//

// Acosh returns the inverse hyperbolic cosine of x.
//
// Special cases are:
//
//	Acosh(+Inf) = +Inf
//	Acosh(x) = NaN if x < 1
//	Acosh(NaN) = NaN
func Acosh(x float64) float64 {
	const Large = 1 << 28 // 2**28
	// first case is special case
	switch {
	case x < 1 || math.IsNaN(x):
		return math.NaN()
	case x == 1:
		return 0
	case x >= Large:
		return Log(x) + math.Ln2 // x > 2**28
	case x > 2:
		// Go writes Log(2*x - 1/(x+Sqrt(x*x-1))).  Go's arm64 build
		// fuses x*x into its subtract.
		return Log(float64(2*x) - 1/(x+math.Sqrt(math.FMA(x, x, -1)))) // 2**28 > x > 2
	}
	// Go writes Log1p(t + Sqrt(2*t+t*t)).  Go's arm64 build fuses t*t into
	// its add.
	t := x - 1
	return Log1p(t + math.Sqrt(math.FMA(t, t, float64(2*t)))) // 2 >= x > 1
}
