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
// its ranges.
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
// its method.
var specials = []float64{
	0, math.Copysign(0, -1), 1, -1, 0.5, -0.5, 2, -2, 3, 1.5, 0.625, 22,
	math.Inf(1), math.Inf(-1), math.NaN(),
	math.MaxFloat64, -math.MaxFloat64,
	math.SmallestNonzeroFloat64, -math.SmallestNonzeroFloat64,
	0x1p-1022, -0x1p-1022, 0x1p-28, 0x1p28, 1e-300, 1e300,
	math.Pi, -math.Pi, math.Pi / 2, math.Pi / 4,
	1 << 29, 1 << 30, 1e15, 1e22, -1e22,
	709.782712893384, 709.79, -745.1332191019411, -745.14,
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

// one sweeps f over the specials, over uniform inputs in each range, and
// over random bits.
func one(f func(float64) float64, ranges ...[2]float64) func(*rand.Rand, *digest) {
	return func(r *rand.Rand, d *digest) {
		for _, x := range specials {
			d.put(f(x))
		}
		for _, lh := range ranges {
			for range sweep {
				d.put(f(uniform(r, lh[0], lh[1])))
			}
		}
		for range sweep {
			d.put(f(anyFloat(r)))
		}
	}
}

// two sweeps f over every pair of specials, over uniform pairs, and over
// pairs of random bits.
func two(f func(x, y float64) float64, x, y [2]float64) func(*rand.Rand, *digest) {
	return func(r *rand.Rand, d *digest) {
		for _, a := range specials {
			for _, b := range specials {
				d.put(f(a, b))
			}
		}
		for range sweep {
			d.put(f(uniform(r, x[0], x[1]), uniform(r, y[0], y[1])))
		}
		for range sweep {
			d.put(f(anyFloat(r), anyFloat(r)))
		}
	}
}

// TestGolden pins the results of each function: the first 16 hex digits of
// the SHA-256 of its results over a seeded sweep of inputs.  CI runs it on
// arm64, on amd64 at GOAMD64=v1 and v3, and on 386, so a result that
// depends on the CPU fails on one of them.  A change to a function that is
// meant to change its results must update its want, and is a change to the
// results of every program that calls it: for substrate, a coordinated
// upgrade of every peer.
func TestGolden(t *testing.T) {
	for i, tc := range []struct {
		name string
		want string
		run  func(*rand.Rand, *digest)
	}{
		{"Exp", "1327ddf85fa8bda3", one(Exp, [2]float64{-746, 710}, [2]float64{-2, 2})},
		{"Log", "b9249e7ce047ef37", one(Log, [2]float64{0, 1e6}, [2]float64{0.5, 2})},
		// The amounts of money in cents up to 1000.00: the review that
		// found the CPU split counted it in these.
		{"Log cents", "aec4c39f3fc9cfbb", func(_ *rand.Rand, d *digest) {
			for i := range 100000 {
				d.put(Log(float64(i+1) / 100))
			}
		}},
		{"Log1p", "6711435086016c50", one(Log1p, [2]float64{-1, 10})},
		{"Sin", "78de79d6a96b391d", one(Sin, [2]float64{-1e3, 1e3})},
		{"Cos", "76a6a2ce983f177f", one(Cos, [2]float64{-1e3, 1e3})},
		{"Tan", "8831e1dbac9f6dd2", one(Tan, [2]float64{-1e3, 1e3})},
		{"Sinh", "46bcf0091ad1d508", one(Sinh, [2]float64{-30, 30})},
		{"Cosh", "1d25a22034805067", one(Cosh, [2]float64{-30, 30})},
		{"Tanh", "78014da122ddd695", one(Tanh, [2]float64{-30, 30})},
		{"Asin", "8ff7234d96256fc0", one(Asin, [2]float64{-1, 1})},
		{"Acos", "0cc6d47da0c15c38", one(Acos, [2]float64{-1, 1})},
		{"Atan", "017c93ea0feecf56", one(Atan, [2]float64{-100, 100})},
		{"Asinh", "22e324ad715f0d42", one(Asinh, [2]float64{-1e3, 1e3})},
		{"Acosh", "d6a0ea808b5c9cb0", one(Acosh, [2]float64{1, 1e3})},
		{"Atanh", "e3bef0ef8d5ae534", one(Atanh, [2]float64{-1, 1})},
		{"Atan2", "5402990f9abd4d17", two(Atan2, [2]float64{-100, 100}, [2]float64{-100, 100})},
		{"Pow", "e52b3ba2d0d4f5b2", two(Pow, [2]float64{0, 100}, [2]float64{-50, 50})},
		// A negative base needs a whole exponent, which takes Pow's
		// repeated squaring path.
		{"Pow whole exponent", "350eafb45d428400", func(r *rand.Rand, d *digest) {
			for range sweep {
				d.put(Pow(uniform(r, -100, 100), math.Trunc(uniform(r, -40, 40))))
			}
		}},
	} {
		t.Run(tc.name, func(t *testing.T) {
			d := &digest{h: sha256.New()}
			tc.run(rand.New(rand.NewPCG(uint64(i), 0x9e3779b97f4a7c15)), d) //nolint:gosec // G404: a fixed seed gives every machine the same inputs, so the hashes can be pinned; nothing here is secret
			if got := hex.EncodeToString(d.h.Sum(nil))[:16]; got != tc.want {
				t.Errorf("results of %d inputs hash to %s, want %s", d.n, got, tc.want)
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
		{"Log(2985.59)", Log(2985.59), 0x402000cb82aa77f7},
		// The review that found the split modelled Go's math.Log on arm64
		// over the amounts in cents from 0.01 up; this is the first amount
		// whose result differed from amd64.
		{"Log(0.64)", Log(0.64), 0xbfdc8ff7c79a9a21},
		// Go's assembly math.Exp on amd64 returns +Inf here, though the
		// result, about 1.65e308, fits a float64.
		{"Exp(709.7)", Exp(709.7), 0x7fed75ae7a50ee14},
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
