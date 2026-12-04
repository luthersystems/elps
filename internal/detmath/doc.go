// Copyright © 2026 The ELPS authors

// Package detmath computes the math functions of ELPS.  On every CPU, each
// function gives the result that Go 1.27.4's math package gives on arm64,
// bit for bit.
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
//     GOAMD64=v3 and above.  So a function written in Go, such as math.Log
//     on arm64 and math.Sin everywhere, can give a different result on a
//     CPU that fuses, most often in the last bit.  (math:ln 2985.59)
//     printed 8.001552661236913 on amd64 and 8.00155266123691 on arm64.
//
// The package gives arm64's results because the peers that run ELPS today
// are arm64.  A peer that moves to this package keeps the results it has
// always computed.  A machine with another CPU, such as an amd64 laptop or
// test runner, moves to arm64's results.  The two are about as accurate,
// with the same algorithms, except where Go's amd64 math is wrong.  In Go
// 1.27 its Log of a number below 2.2e-308 is wrong (golang/go#56600), and
// its Exp of a number from about 709.44 to 709.78 is +Inf where the result
// fits a float64 (golang/go#81995).
//
// The package holds Go 1.27.4's code for the functions ELPS exposes, from
// the math package, with these changes:
//
//   - Where Go's arm64 build fuses a product into an add or a subtract, the
//     package calls math.FMA, which rounds once on every CPU.  So it gets
//     the fused result whether or not the CPU, or the compiler, fuses.  It
//     writes each other product float64(x * y).  The Go spec says an
//     explicit conversion rounds to the precision of its type, which
//     prevents fusion.  A comment at each fused step shows Go's code.  The
//     Go compilers fuse only a product into an add or a subtract, so the
//     other operations need no change: IEEE 754 defines the result of each
//     add, subtract, divide and square root to the last bit, and every CPU
//     Go supports follows it.
//   - No function has an assembly version.  Exp is Go's arm64 assembly
//     (exp_arm64.s) written in Go, step for step, because that assembly
//     fuses in other places than the compiler would fuse exp.go.  The
//     package calls only the math functions whose results are exact, or
//     defined to the last bit: Abs, Copysign, FMA, Float64bits,
//     Float64frombits, Frexp, Inf, IsInf, IsNaN, Modf, NaN, Signbit and
//     Sqrt.  It has its own ldexp, because math.Ldexp ends in a product
//     that the compiler could fuse into an add in the caller.
//   - Each conversion of a float to an int is of a value the function has
//     already bounded.  Go leaves an out-of-range conversion to the CPU.
//
// The algorithms, and so the accuracy, are Go's.  The package copies Go's
// code, so a later Go release that changes the math package does not
// change these results.
//
// math.FMA is one instruction on arm64, and on amd64 CPUs that have FMA, as
// most made since 2013 do.  Elsewhere, such as on 386, Go computes it in
// software.  That is slower and gives the same result.
//
// A NaN result has no fixed bits: an invalid operation gives a NaN with
// the sign bit set on amd64 and clear on arm64.  ELPS cannot see the bits
// of a NaN, so this does not split results, and the tests compare all
// NaNs as one value.
//
// TestSameAsGo compares each function with Go 1.27.4's math on arm64 over
// about 15 million inputs.  A sweep can miss a wrong step that changes the
// result for only a few inputs, so TestSameRoundingsAsGo compiles the
// package and Go's math for arm64 and checks that each function has as
// many fused multiply-adds, products, adds, divides and square roots as
// Go's.  TestEveryProductIsRounded and TestOnlyExactMath fail a change that
// breaks the rules above.  TestGolden pins the results of a seeded sweep of
// inputs.  CI runs TestSameAsGo on arm64, and TestGolden on arm64, on amd64
// at GOAMD64=v1 and v3, and on 386.  So a result that depends on the CPU
// fails CI.  TestSameRoundingsAsGo needs the go command of Go 1.27.4.  CI
// runs it in the arm64 step that names that release, and on every runner
// while go.mod names that release as its toolchain.
package detmath
