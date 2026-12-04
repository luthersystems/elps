// Copyright © 2026 The ELPS authors

package detmath

import (
	"math"
	"math/rand/v2"
	"testing"
)

// benchSink keeps the benchmark results alive, so that the compiler cannot
// drop the calls.
var benchSink float64

// benchCases are the functions BenchmarkFunctions times, each with inputs
// in the range where most calls fall.  The ranges keep clear of the special
// cases, which return early, and of the huge arguments of Sin, Cos and Tan,
// which take a slow reduction that the package and Go share.
var benchCases = []struct {
	name     string
	det, std func(x, y float64) float64
	x, y     [2]float64 // y is used by the functions of two arguments
}{
	{"Exp", unary(Exp), unary(math.Exp), [2]float64{-20, 20}, [2]float64{}},
	{"Log", unary(Log), unary(math.Log), [2]float64{1e-3, 1e6}, [2]float64{}},
	{"Log1p", unary(Log1p), unary(math.Log1p), [2]float64{-0.5, 10}, [2]float64{}},
	{"Sin", unary(Sin), unary(math.Sin), [2]float64{-10, 10}, [2]float64{}},
	{"Cos", unary(Cos), unary(math.Cos), [2]float64{-10, 10}, [2]float64{}},
	{"Tan", unary(Tan), unary(math.Tan), [2]float64{-10, 10}, [2]float64{}},
	{"Sinh", unary(Sinh), unary(math.Sinh), [2]float64{-5, 5}, [2]float64{}},
	{"Cosh", unary(Cosh), unary(math.Cosh), [2]float64{-5, 5}, [2]float64{}},
	{"Tanh", unary(Tanh), unary(math.Tanh), [2]float64{-5, 5}, [2]float64{}},
	{"Asin", unary(Asin), unary(math.Asin), [2]float64{-1, 1}, [2]float64{}},
	{"Acos", unary(Acos), unary(math.Acos), [2]float64{-1, 1}, [2]float64{}},
	{"Atan", unary(Atan), unary(math.Atan), [2]float64{-10, 10}, [2]float64{}},
	{"Asinh", unary(Asinh), unary(math.Asinh), [2]float64{-100, 100}, [2]float64{}},
	{"Acosh", unary(Acosh), unary(math.Acosh), [2]float64{1, 100}, [2]float64{}},
	{"Atanh", unary(Atanh), unary(math.Atanh), [2]float64{-0.99, 0.99}, [2]float64{}},
	{"Atan2", Atan2, math.Atan2, [2]float64{-10, 10}, [2]float64{-10, 10}},
	{"Pow", Pow, math.Pow, [2]float64{0.1, 100}, [2]float64{-10, 10}},
}

// BenchmarkFunctions times each function of the package next to the same
// function of Go's math, on the same inputs, so that a reader can see what
// one result on every CPU costs.  Both run through the same function value,
// so the call costs the same on each side.
//
// On arm64, each math.FMA call is one instruction, as each fused step of
// Go's math is, so the two should take about the same time; the package's
// Exp is Go code where Go's is assembly.  On amd64 at GOAMD64=v1, each
// math.FMA call checks the CPU for FMA first, and Go's Exp and Log are
// assembly.  On 386, math.FMA is software, which is slower.
func BenchmarkFunctions(b *testing.B) {
	const n = 1024 // a power of two, for the index mask below
	for _, bc := range benchCases {
		r := rand.New(rand.NewPCG(seed(bc.name), 0x9e3779b97f4a7c15)) //nolint:gosec // G404: fixed inputs make runs comparable; nothing here is secret
		xs, ys := make([]float64, n), make([]float64, n)
		for i := range n {
			xs[i] = uniform(r, bc.x[0], bc.x[1])
			ys[i] = uniform(r, bc.y[0], bc.y[1])
		}
		for _, impl := range []struct {
			name string
			f    func(x, y float64) float64
		}{{"detmath", bc.det}, {"math", bc.std}} {
			b.Run(bc.name+"/"+impl.name, func(b *testing.B) {
				f := impl.f
				s, i := 0.0, 0
				for b.Loop() {
					s += f(xs[i&(n-1)], ys[i&(n-1)])
					i++
				}
				benchSink = s
			})
		}
	}
}
