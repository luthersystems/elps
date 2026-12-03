// Copyright © 2026 The ELPS authors

// Package detmath computes the math functions of ELPS with one result on
// every CPU.
//
// ELPS runs where machines must agree.  Substrate, for one, runs each
// transaction on several endorsing peers, and the transaction fails unless
// every peer computes the same bits.  Go's math package does not promise
// that, for two reasons:
//
//   - A function can be assembly on one CPU and Go on another.  In Go
//     1.27, Log and Exp are assembly on amd64, and the amd64 Exp takes a
//     different path on a CPU with FMA than on one without.  On arm64, Exp
//     is assembly and Log is Go.
//   - The Go spec lets the compiler fuse x*y + z into one fused
//     multiply-add, which rounds once where the two operations round
//     twice.  The arm64 compiler fuses, and so does the amd64 compiler at
//     GOAMD64=v3 and above.  So the functions written in Go, such as
//     math.Log on arm64 and math.Sin everywhere, give a different last bit
//     on a CPU that fuses for some inputs.  (math:ln 2985.59) printed
//     8.001552661236913 on amd64 and 8.00155266123691 on arm64.
//
// This package holds Go 1.27.4's portable code for the functions ELPS
// exposes, from the math package, with these changes:
//
//   - Each product is written float64(x * y).  The Go spec says an
//     explicit conversion rounds to the precision of its type, which
//     prevents fusion.  So every product is rounded on its own on every
//     CPU, at every GOAMD64 level, and wherever the compiler inlines the
//     code.  The Go compilers fuse only a product into an add or a
//     subtract, so the other operations need no change: IEEE 754 defines
//     the result of each add, subtract, divide and square root to the last
//     bit, and every CPU Go supports follows it.
//   - No function has an assembly version.  The package calls only the
//     math functions whose results are exact, or defined to the last bit:
//     Abs, Copysign, Float64bits, Float64frombits, Frexp, Inf, IsInf,
//     IsNaN, Modf, NaN, Signbit and Sqrt.  It has its own ldexp, because
//     math.Ldexp ends in a product that the compiler could fuse into an
//     add in the caller.
//   - Each conversion of a float to an int is of a value the function has
//     already bounded.  Go leaves an out-of-range conversion to the CPU.
//
// The algorithms, and so the accuracy, are Go's.  The results are the
// ones Go 1.27.4's math gives for GOARCH=386, where Go neither fuses nor
// uses assembly for these functions.  On amd64 they differ from math only
// for Exp and the functions that call it (Sinh, Cosh, Tanh, and Pow with a
// fractional exponent), whose amd64 assembly is a different algorithm.
// Because the code is copied, a later Go release that changes the math
// package does not change these results.
//
// A NaN result has no fixed bits: an invalid operation gives a NaN with
// the sign bit set on amd64 and clear on arm64.  ELPS cannot see the bits
// of a NaN, so this does not split results, and the tests compare all
// NaNs as one value.
//
// TestEveryProductIsRounded and TestOnlyExactMath fail a change that
// breaks the rules above, and TestGolden pins the results of a seeded
// sweep of inputs.  CI runs them on arm64, on amd64 at GOAMD64=v1 and v3,
// and on 386.
package detmath
