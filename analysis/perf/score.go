// Copyright © 2026 The ELPS authors

package perf

import (
	"math"
	"math/bits"
)

// Scores grow by the loop multiplier at each loop level and add up along call
// chains, so a dozen functions with nested loops exceed an int. A wrapped
// score is worse than an inexact one: a negative score is below every
// threshold, and the hottest functions were the ones not reported
// (luthersystems/elps#1081). The arithmetic therefore stops at the largest
// int, which keeps "more expensive" true of every comparison.

// amplify multiplies cost by multiplier once for each loop level.
func amplify(cost, multiplier, loopDepth int) int {
	for range loopDepth {
		cost = saturatingMul(cost, multiplier)
	}
	return cost
}

// saturatingAdd returns a+b, or the nearest int when the sum overflows.
func saturatingAdd(a, b int) int {
	switch {
	case b > 0 && a > math.MaxInt-b:
		return math.MaxInt
	case b < 0 && a < math.MinInt-b:
		return math.MinInt
	}
	return a + b
}

// saturatingMul returns a*b, or the nearest int when the product overflows.
// Costs and the multiplier come from the user's configuration, so either can
// be negative.
func saturatingMul(a, b int) int {
	hi, lo := bits.Mul(magnitude(a), magnitude(b))
	if (a < 0) != (b < 0) {
		if hi != 0 || lo > magnitude(math.MinInt) {
			return math.MinInt
		}
		return a * b
	}
	if hi != 0 || lo > math.MaxInt {
		return math.MaxInt
	}
	return a * b
}

// magnitude returns |n|, which for the smallest int does not fit an int.
func magnitude(n int) uint {
	if n < 0 {
		return -uint(n)
	}
	return uint(n)
}
