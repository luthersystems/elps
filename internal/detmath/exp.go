// Copyright © 2026 The ELPS authors
//
// Adapted from Go 1.27.4's math/exp_arm64.s and math/exp.go, Copyright 2009
// and 2017 The Go Authors, under the BSD-style license in the Go source
// distribution.  On arm64, Go's Exp is the assembly in exp_arm64.s, not the
// Go code in exp.go.  This file is that assembly written in Go, step for
// step, so that it gives the assembly's results on every CPU (see doc.go).

package detmath

import "math"

// The original C code, the long comment, and the constants
// below are from FreeBSD's /usr/src/lib/msun/src/e_exp.c
// and came with this notice. The go code is a simplified
// version of the original C.
//
// ====================================================
// Copyright (C) 2004 by Sun Microsystems, Inc. All rights reserved.
//
// Permission to use, copy, modify, and distribute this
// software is freely granted, provided that this notice
// is preserved.
// ====================================================
//
//
// exp(x)
// Returns the exponential of x.
//
// Method
//   1. Argument reduction:
//      Reduce x to an r so that |r| <= 0.5*ln2 ~ 0.34658.
//      Given x, find r and integer k such that
//
//               x = k*ln2 + r,  |r| <= 0.5*ln2.
//
//      Here r will be represented as r = hi-lo for better
//      accuracy.
//
//   2. Approximation of exp(r) by a special rational function on
//      the interval [0,0.34658]:
//      Write
//          R(r**2) = r*(exp(r)+1)/(exp(r)-1) = 2 + r*r/6 - r**4/360 + ...
//      We use a special Remez algorithm on [0,0.34658] to generate
//      a polynomial of degree 5 to approximate R. The maximum error
//      of this polynomial approximation is bounded by 2**-59. In
//      other words,
//          R(z) ~ 2.0 + P1*z + P2*z**2 + P3*z**3 + P4*z**4 + P5*z**5
//      (where z=r*r, and the values of P1 to P5 are listed below)
//      and
//          |                  5          |     -59
//          | 2.0+P1*z+...+P5*z   -  R(z) | <= 2
//          |                             |
//      The computation of exp(r) thus becomes
//                             2*r
//              exp(r) = 1 + -------
//                            R - r
//                                 r*R1(r)
//                     = 1 + r + ----------- (for better accuracy)
//                                2 - R1(r)
//      where
//                               2       4             10
//              R1(r) = r - (P1*r  + P2*r  + ... + P5*r   ).
//
//   3. Scale back to obtain exp(x):
//      From step 1, we have
//         exp(x) = 2**k * exp(r)
//
// Special cases:
//      exp(INF) is INF, exp(NaN) is NaN;
//      exp(-INF) is 0, and
//      for finite argument, only exp(0)=1 is exact.
//
// Accuracy:
//      according to an error analysis, the error is always less than
//      1 ulp (unit in the last place).
//
// Misc. info.
//      For IEEE double
//          if x >  7.09782712893383973096e+02 then exp(x) overflow
//          if x < -7.45133219101941108420e+02 then exp(x) underflow
//
// Constants:
// The hexadecimal values are the intended ones for the following
// constants. The decimal values may be used, provided that the
// compiler will convert from decimal to binary accurately enough
// to produce the hexadecimal values shown.

// Exp returns e**x, the base-e exponential of x.
//
// Special cases are:
//
//	Exp(+Inf) = +Inf
//	Exp(NaN) = NaN
//
// Very large values overflow to 0 or +Inf.
// Very small values underflow to 1.
//
// Exp is archExp of Go 1.27.4's exp_arm64.s.  The assembly fuses five of
// its multiply-adds, in other places than the compiler would fuse exp.go,
// and scales the result by 2**k with its own short form of Ldexp.  Each
// step below is one instruction, or a few, of the assembly, in its order.
func Exp(x float64) float64 {
	const (
		Ln2Hi = 6.93147180369123816490e-01
		Ln2Lo = 1.90821492927058770002e-10
		Log2e = 1.44269504088896338700e+00

		Overflow  = 7.09782712893383973096e+02
		Underflow = -7.45133219101941108420e+02
		NearZero  = 1.0 / (1 << 28) // 2**-28

		P1 = 1.66666666666666657415e-01  /* 0x3FC55555; 0x55555555 */
		P2 = -2.77777777770155933842e-03 /* 0xBF66C16C; 0x16BEBD93 */
		P3 = 6.61375632143793436117e-05  /* 0x3F11566A; 0xAF25DE2C */
		P4 = -1.65339022054652515390e-06 /* 0xBEBBBD41; 0xC5D26BF1 */
		P5 = 4.13813679705723846039e-08  /* 0x3E663769; 0x72BEA4D0 */
	)

	// special cases, in the assembly's order
	switch {
	case math.IsNaN(x):
		return x
	case x > Overflow: // handles case where x is +∞
		return math.Inf(1)
	case x < Underflow: // handles case where x is -∞
		return 0
	case math.Abs(x) < NearZero:
		return 1 + x
	}

	// argument reduction, x = k*ln2 + r,  |r| <= 0.5*ln2, computed as
	// r = hi - lo for extra precision.  The assembly rounds Log2e*x +- 0.5
	// once (FMADDD, FNMSUBD) and truncates it toward zero (FCVTZSD).  x is
	// within (Underflow, Overflow) here, so k fits an int64.
	var kf float64
	if x < 0 {
		kf = math.FMA(Log2e, x, -0.5)
	} else {
		kf = math.FMA(Log2e, x, 0.5)
	}
	k := int64(kf)
	kf = float64(k)
	hi := math.FMA(-kf, Ln2Hi, x) // x - k*Ln2Hi, rounded once (FMSUBD)
	lo := float64(kf * Ln2Lo)
	r := hi - lo

	// compute y = e**r, each step of the polynomial rounded once (FMADDD)
	t := float64(r * r)
	p := math.FMA(P5, t, P4)
	p = math.FMA(p, t, P3)
	p = math.FMA(p, t, P2)
	p = math.FMA(p, t, P1)
	c := math.FMA(-p, t, r) // r - t*p, rounded once (FMSUBD)
	y := 1 - ((lo - float64(r*c)/(2-c)) - hi)

	// The assembly's short Ldexp(y, k).  It adds k to the exponent field
	// of y.  For a result below the normal range, the sum is below 1: it
	// adds 52 more and multiplies by 2**-52, which rounds once.  It checks
	// for nothing else, unlike ldexp.  y is in about [0.71, 1.42], so its
	// sign bit is clear and its exponent field is 1022 or 1023.  x is at
	// most Overflow, just below 1024*ln2, so k is at most 1024, and y is
	// below 1 when k is 1024.  So the sum is at most 2046, and fits the
	// 11-bit field.  x is at least Underflow, so the sum is at least -52.
	// At -52 it adds up to 0, which drops the leading bit of y, and Exp
	// returns 0 where the nearest float64 is 2**-1074 (x in about
	// [Underflow, -744.79]).  Go's arm64 Exp returns the same, so the
	// package keeps it.
	bits := math.Float64bits(y)
	e := int64(bits>>52) + k
	m := 1.0
	if e < 1 {
		e += 52
		m = 1.0 / (1 << 52) // 2**-52
	}
	bits = bits&(1<<52-1) | uint64(e)<<52 //nolint:gosec // G115: e is 0..2046 here, by the bounds above
	return float64(m * math.Float64frombits(bits))
}
