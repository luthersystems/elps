// Copyright © 2026 The ELPS authors

package detmath

import (
	"crypto/sha256"
	"encoding/binary"
	"encoding/hex"
	"hash"
	"math"
	"math/rand/v2"
	"testing"
)

// sweep is the number of random inputs each golden case draws from each of
// its ranges.  TestSameAsGo draws more.
const sweep = 20000

// uniform returns a number in [lo, hi) drawn from r.  The product is
// rounded on its own, as in the package, so the inputs are the same on
// every CPU and a golden mismatch can only come from the function tested.
func uniform(r *rand.Rand, lo, hi float64) float64 {
	return lo + float64((hi-lo)*r.Float64())
}

// anyFloat returns a float64 with random bits: any sign and exponent, so
// tiny and huge values, and now and then an infinity or a NaN.
func anyFloat(r *rand.Rand) float64 {
	return math.Float64frombits(r.Uint64())
}

// specials are the inputs at the edges: zeros, infinities, NaN, the
// extremes, and the bounds where a function changes its special cases or
// its method, each with both signs and with its neighbours on each side.
var specials = withNeighbors(
	0, 1, 0.5, 2, 3, 1.5, 0.625, 0.66, 0.7, 21, 22,
	44.014845965556525,           // Tanh: 0.5*MAXLOG
	2.41421356237309504880,       // satan: tan(3*pi/8)
	math.Sqrt2-1, math.Sqrt2/2-1, // Log1p
	math.MaxFloat64, math.SmallestNonzeroFloat64, 0x1p-1022,
	0x1p-54, 0x1p-29, 0x1p-28, 0x1p28, 0x1p29, 0x1p30, 0x1p53,
	1e-300, 1e300, 1e15, 1e22,
	math.Pi, math.Pi/2, math.Pi/4, 3*math.Pi/4,
	709.782712893384, 709.79, // Exp: Overflow
	745.1332191019411, 745.14, // Exp: -Underflow
	745, 744.79, // Exp: results below the normal range
)

// withNeighbors returns the infinities, NaN, and each of xs with the
// float64 next to it on each side, all with both signs.
func withNeighbors(xs ...float64) []float64 {
	out := []float64{math.Inf(1), math.Inf(-1), math.NaN()}
	for _, x := range xs {
		for _, v := range []float64{x, math.Nextafter(x, math.Inf(-1)), math.Nextafter(x, math.Inf(1))} {
			out = append(out, v, -v)
		}
	}
	return out
}

// digest hashes results.  All NaNs hash as one value, because an invalid
// operation sets a NaN's sign bit on amd64 and clears it on arm64, and ELPS
// cannot see the difference (see the package doc).  Every other result,
// the sign of a zero included, is hashed bit for bit.
type digest struct {
	h hash.Hash
	n int
}

func (d *digest) put(v float64) {
	if math.IsNaN(v) {
		v = math.NaN()
	}
	var b [8]byte
	binary.LittleEndian.PutUint64(b[:], math.Float64bits(v))
	d.h.Write(b[:])
	d.n++
}

// inputs calls try with each input of a case: n random inputs from each of
// its ranges and its other sources, and the fixed inputs it always tries.
// A function of one argument ignores y.
type inputs func(r *rand.Rand, n int, try func(x, y float64))

// one returns the inputs of a function of one argument: the specials, n
// uniform inputs in each range, and n inputs of random bits.
func one(ranges ...[2]float64) inputs {
	return func(r *rand.Rand, n int, try func(x, y float64)) {
		for _, x := range specials {
			try(x, 0)
		}
		for _, lh := range ranges {
			for range n {
				try(uniform(r, lh[0], lh[1]), 0)
			}
		}
		for range n {
			try(anyFloat(r), 0)
		}
	}
}

// two returns the inputs of a function of two arguments: every pair of
// specials, n uniform pairs, and n pairs of random bits.
func two(x, y [2]float64) inputs {
	return func(r *rand.Rand, n int, try func(x, y float64)) {
		for _, a := range specials {
			for _, b := range specials {
				try(a, b)
			}
		}
		for range n {
			try(uniform(r, x[0], x[1]), uniform(r, y[0], y[1]))
		}
		for range n {
			try(anyFloat(r), anyFloat(r))
		}
	}
}

// unary makes a function of one argument fit testCase.
func unary(f func(float64) float64) func(x, y float64) float64 {
	return func(x, _ float64) float64 { return f(x) }
}

// testCase is a function of the package, the same function of Go's math
// package, and the inputs to try.
type testCase struct {
	name   string
	golden string // TestGolden's want
	det    func(x, y float64) float64
	std    func(x, y float64) float64
	two    bool // the function takes y
	inputs inputs
}

// cases are the functions the tests try.  The ranges cover each branch of
// each function; the specials cover the edges between them.
var cases = []testCase{
	{name: "Exp", golden: "ba0a888253c6db49", det: unary(Exp), std: unary(math.Exp), inputs: one(
		[2]float64{-746, 710}, [2]float64{-2, 2},
		// |x| < 2**-28 returns 1 + x.
		[2]float64{-1e-8, 1e-8},
		// Results below the normal range, where the scaling differs.
		[2]float64{-746, -707}, [2]float64{-745.2, -744.7},
		[2]float64{700, 710},
	)},
	{name: "Log", golden: "643a679607222645", det: unary(Log), std: unary(math.Log), inputs: one(
		[2]float64{0, 1e6}, [2]float64{0.5, 2}, [2]float64{0.999999, 1.000001},
	)},
	// The amounts of money in cents from 0.01: the review that found the
	// CPU split counted it in these.  They go up to 1000.00, or further
	// when a test asks for more than 100000 inputs.  TestSameAsGo asks for
	// more, and checks that each case tries as many as it asked for.
	{name: "Log cents", golden: "0f7cc70630aab93b", det: unary(Log), std: unary(math.Log), inputs: func(_ *rand.Rand, n int, try func(x, y float64)) {
		for i := range max(n, 100000) {
			try(float64(i+1)/100, 0)
		}
	}},
	{name: "Log1p", golden: "735b183b55afe807", det: unary(Log1p), std: unary(math.Log1p), inputs: one(
		[2]float64{-1, 10},
		// |x| < 2**-29, and the range where Log1p takes x as f.
		[2]float64{-1e-8, 1e-8}, [2]float64{-0.3, 0.42},
		[2]float64{-1, -0.99},
		// x past 2**53, where 1+x is x.
		[2]float64{1e15, 1e17},
	)},
	// Log1p takes a path of its own when 1+x is a power of two or within
	// three ulps below one.
	{name: "Log1p near powers of two", golden: "1a3db207975220d7", det: unary(Log1p), std: unary(math.Log1p), inputs: func(r *rand.Rand, n int, try func(x, y float64)) {
		for range n {
			u := math.Ldexp(1, r.IntN(113)-52)
			for range r.IntN(4) {
				u = math.Nextafter(u, 0)
			}
			try(u-1, 0)
		}
	}},
	{name: "Sin", golden: "249c172122dcf7b8", det: unary(Sin), std: unary(math.Sin), inputs: one(
		[2]float64{-1e3, 1e3}, [2]float64{-4, 4}, [2]float64{-1e-8, 1e-8},
		// Up to and past reduceThreshold.
		[2]float64{5e8, 6e8},
	)},
	{name: "Cos", golden: "49f29cc8ff3b854d", det: unary(Cos), std: unary(math.Cos), inputs: one(
		[2]float64{-1e3, 1e3}, [2]float64{-4, 4}, [2]float64{-1e-8, 1e-8},
		[2]float64{5e8, 6e8},
	)},
	{name: "Tan", golden: "f48273b5aa189864", det: unary(Tan), std: unary(math.Tan), inputs: one(
		[2]float64{-1e3, 1e3}, [2]float64{-4, 4},
		// zz <= 1e-14 returns z.
		[2]float64{-1e-6, 1e-6},
		[2]float64{5e8, 6e8},
	)},
	{name: "Sinh", golden: "4f8ee29dd13f0b4d", det: unary(Sinh), std: unary(math.Sinh), inputs: one(
		[2]float64{-30, 30}, [2]float64{-0.5, 0.5}, [2]float64{700, 711},
	)},
	{name: "Cosh", golden: "6c4e43847e736c81", det: unary(Cosh), std: unary(math.Cosh), inputs: one(
		[2]float64{-30, 30}, [2]float64{700, 711},
	)},
	{name: "Tanh", golden: "3f50797cbf71e374", det: unary(Tanh), std: unary(math.Tanh), inputs: one(
		[2]float64{-30, 30}, [2]float64{-0.625, 0.625}, [2]float64{40, 50},
	)},
	{name: "Asin", golden: "1fff49bb86a13ceb", det: unary(Asin), std: unary(math.Asin), inputs: one(
		[2]float64{-1, 1}, [2]float64{0.6, 0.8}, [2]float64{0.999, 1},
	)},
	{name: "Acos", golden: "b38151e23d30e05c", det: unary(Acos), std: unary(math.Acos), inputs: one(
		[2]float64{-1, 1}, [2]float64{0.6, 0.8}, [2]float64{0.999, 1},
	)},
	{name: "Atan", golden: "e71545107b0c9100", det: unary(Atan), std: unary(math.Atan), inputs: one(
		[2]float64{-100, 100}, [2]float64{-3, 3},
	)},
	{name: "Asinh", golden: "cf399de7014dc181", det: unary(Asinh), std: unary(math.Asinh), inputs: one(
		[2]float64{-1e3, 1e3}, [2]float64{-3, 3}, [2]float64{-1e-8, 1e-8},
	)},
	{name: "Acosh", golden: "e252150d9219e311", det: unary(Acosh), std: unary(math.Acosh), inputs: one(
		[2]float64{1, 1e3}, [2]float64{1, 3},
	)},
	{name: "Atanh", golden: "afc4146e465c2544", det: unary(Atanh), std: unary(math.Atanh), inputs: one(
		[2]float64{-1, 1}, [2]float64{0.4, 0.6}, [2]float64{0.999, 1},
	)},
	{name: "Atan2", golden: "e6f2b9a25a115d5c", det: Atan2, std: math.Atan2, two: true, inputs: two(
		[2]float64{-100, 100}, [2]float64{-100, 100},
	)},
	{name: "Pow", golden: "6b4924d75632c4a4", det: Pow, std: math.Pow, two: true, inputs: two(
		[2]float64{0, 100}, [2]float64{-50, 50},
	)},
	// A negative base needs a whole exponent, which takes Pow's repeated
	// squaring path.
	{name: "Pow whole exponent", golden: "68c71d9fc1de7b72", det: Pow, std: math.Pow, two: true, inputs: func(r *rand.Rand, n int, try func(x, y float64)) {
		for range n {
			try(uniform(r, -100, 100), math.Trunc(uniform(r, -40, 40)))
		}
	}},
	// Large exponents run many rounds of the squaring loop.
	{name: "Pow large exponent", golden: "9ddbf847aedad2f2", det: Pow, std: math.Pow, two: true, inputs: func(r *rand.Rand, n int, try func(x, y float64)) {
		for range n {
			try(uniform(r, 0.5, 2), uniform(r, -2000, 2000))
		}
	}},
}

// seed returns the seed of the case called name: the first 8 bytes of the
// SHA-256 of the name.  It comes from the name, not from the case's place
// in the list, so adding, removing or moving a case leaves the inputs of
// every other case, and so its want, as they were.  Renaming a case
// changes its inputs and its want.
func seed(name string) uint64 {
	sum := sha256.Sum256([]byte(name))
	return binary.LittleEndian.Uint64(sum[:8])
}

// TestGolden pins the results of each function: the first 16 hex digits of
// the SHA-256 of its results over a seeded sweep of inputs.  CI runs it on
// arm64, on amd64 at GOAMD64=v1 and v3, and on 386, so a result that
// depends on the CPU fails on one of them.  A change to a function that is
// meant to change its results must update its want, and is a change to the
// results of every program that calls it: for substrate, a coordinated
// upgrade of every peer.
func TestGolden(t *testing.T) {
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			d := &digest{h: sha256.New()}
			r := rand.New(rand.NewPCG(seed(tc.name), 0x9e3779b97f4a7c15)) //nolint:gosec // G404: a fixed seed gives every machine the same inputs, so the hashes can be pinned; nothing here is secret
			tc.inputs(r, sweep, func(x, y float64) { d.put(tc.det(x, y)) })
			if got := hex.EncodeToString(d.h.Sum(nil))[:16]; got != tc.golden {
				t.Errorf("results of %d inputs hash to %s, want %s", d.n, got, tc.golden)
			}
		})
	}
}

// TestExamples pins single results, each chosen for a reason given beside
// it, so that a failure names an input to look at.
func TestExamples(t *testing.T) {
	for _, tc := range []struct {
		name string
		got  float64
		want uint64
	}{
		// The review's example.  Go's math.Log gave 8.001552661236913 on
		// amd64 and 8.00155266123691 on arm64, which fuses Log's products.
		// The package gives arm64's result.
		{"Log(2985.59)", Log(2985.59), 0x402000cb82aa77f6},
		// The review that found the split modelled Go's math.Log on arm64
		// over the amounts in cents from 0.01 up; this is the first amount
		// whose result differed from amd64.
		{"Log(0.64)", Log(0.64), 0xbfdc8ff7c79a9a22},
		// Go's assembly math.Exp on amd64 returns +Inf here, though the
		// result, about 1.65e308, fits a float64.  The arm64 assembly
		// returns the finite result.
		{"Exp(709.7)", Exp(709.7), 0x7fed75ae7a50ee14},
		// The nearest float64 to e**-745 is 2**-1074, which amd64 returns.
		// Go's arm64 assembly returns 0: its short Ldexp drops the leading
		// bit of a result this small.  The package keeps arm64's result.
		{"Exp(-745)", Exp(-745), 0x0000000000000000},
		// An argument past reduceThreshold, reduced by trigReduce.
		{"Sin(1e22)", Sin(1e22), 0xbfeb453ab76bf398},
		// A fractional exponent: Exp of a product with Log, times a whole
		// power.
		{"Pow(1.1, 2.5)", Pow(1.1, 2.5), 0x3ff44e1080833b25},
	} {
		if got := math.Float64bits(tc.got); got != tc.want {
			t.Errorf("%s = %v (%#016x), want %v (%#016x)", tc.name, tc.got, got, math.Float64frombits(tc.want), tc.want)
		}
	}
}
