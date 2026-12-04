// Copyright © 2026 The ELPS authors
//
// Adapted from Go 1.27.4's math/ldexp.go and math/bits.go, Copyright 2009
// and 2010 The Go Authors, under the BSD-style license in the Go source
// distribution.  The changes are the ones doc.go describes: math.FMA where
// Go's arm64 build fuses a product into an add, each other product rounded
// on its own, and no assembly.

package detmath

import "math"

// The bits of a float64: its exponent field is mask<<shift, biased by bias.
const (
	mask  = 0x7FF
	shift = 64 - 11 - 1
	bias  = 1023
)

// ldexp returns frac × 2**exp, as math.Ldexp does.
//
// It is a copy, not a call to math.Ldexp, because math.Ldexp ends with a
// product.  The compiler may inline it, and a product it can see may be
// fused into an add that uses the result.  This copy rounds the product on
// its own, so the result is the same wherever it is inlined.
//
// Special cases are:
//
//	ldexp(±0, exp) = ±0
//	ldexp(±Inf, exp) = ±Inf
//	ldexp(NaN, exp) = NaN
func ldexp(frac float64, exp int) float64 {
	// special cases
	switch {
	case frac == 0:
		return frac // correctly return -0
	case math.IsInf(frac, 0) || math.IsNaN(frac):
		return frac
	}
	frac, e := normalize(frac)
	exp += e
	x := math.Float64bits(frac)
	exp += int(x>>shift)&mask - bias
	if exp < -1075 {
		return math.Copysign(0, frac) // underflow
	}
	if exp > 1023 { // overflow
		if frac < 0 {
			return math.Inf(-1)
		}
		return math.Inf(1)
	}
	var m float64 = 1
	if exp < -1022 { // denormal
		exp += 53
		m = 1.0 / (1 << 53) // 2**-53
	}
	x &^= mask << shift
	x |= uint64(exp+bias) << shift //nolint:gosec // G115: exp+bias is 1..2046 here, after the overflow, underflow and denormal cases above
	return float64(m * math.Float64frombits(x))
}

// normalize returns a normal number y and exponent exp
// satisfying x == y × 2**exp. It assumes x is finite and non-zero.
func normalize(x float64) (float64, int) {
	const SmallestNormal = 2.2250738585072014e-308 // 2**-1022
	if math.Abs(x) < SmallestNormal {
		return float64(x * (1 << 52)), -52
	}
	return x, 0
}
