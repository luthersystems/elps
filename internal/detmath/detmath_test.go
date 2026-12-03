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

// seed returns the seed of the golden case called name: the first 8 bytes
// of the SHA-256 of the name.  It comes from the name, not from the case's
// place in the list, so adding, removing or moving a case leaves the inputs
// of every other case, and so its want, as they were.  Renaming a case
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
	for _, tc := range []struct {
		name string
		want string
		run  func(*rand.Rand, *digest)
	}{
		{"Exp", "526a6bc0e501ed12", one(Exp, [2]float64{-746, 710}, [2]float64{-2, 2})},
		{"Log", "622b2baa50d5a005", one(Log, [2]float64{0, 1e6}, [2]float64{0.5, 2})},
		// The amounts of money in cents up to 1000.00: the review that
		// found the CPU split counted it in these.
		{"Log cents", "aec4c39f3fc9cfbb", func(_ *rand.Rand, d *digest) {
			for i := range 100000 {
				d.put(Log(float64(i+1) / 100))
			}
		}},
		{"Log1p", "5f035c9909e74058", one(Log1p, [2]float64{-1, 10})},
		{"Sin", "4c0f4dc0d289d168", one(Sin, [2]float64{-1e3, 1e3})},
		{"Cos", "c2bb5bae0654cf28", one(Cos, [2]float64{-1e3, 1e3})},
		{"Tan", "eecfb0d9edc96aee", one(Tan, [2]float64{-1e3, 1e3})},
		{"Sinh", "7f0529a2a883e773", one(Sinh, [2]float64{-30, 30})},
		{"Cosh", "e2f56af15af0fff1", one(Cosh, [2]float64{-30, 30})},
		{"Tanh", "5b48b61207633c7e", one(Tanh, [2]float64{-30, 30})},
		{"Asin", "80569f4a389d04b6", one(Asin, [2]float64{-1, 1})},
		{"Acos", "96e976797f43d38a", one(Acos, [2]float64{-1, 1})},
		{"Atan", "5858d1924a5bf01c", one(Atan, [2]float64{-100, 100})},
		{"Asinh", "dd9f8255344fdb95", one(Asinh, [2]float64{-1e3, 1e3})},
		{"Acosh", "f5f4de310d2744d7", one(Acosh, [2]float64{1, 1e3})},
		{"Atanh", "6fbd0e70a6b3f865", one(Atanh, [2]float64{-1, 1})},
		{"Atan2", "3fa5389e679f31af", two(Atan2, [2]float64{-100, 100}, [2]float64{-100, 100})},
		{"Pow", "9b78cb11faf16581", two(Pow, [2]float64{0, 100}, [2]float64{-50, 50})},
		// A negative base needs a whole exponent, which takes Pow's
		// repeated squaring path.
		{"Pow whole exponent", "68c71d9fc1de7b72", func(r *rand.Rand, d *digest) {
			for range sweep {
				d.put(Pow(uniform(r, -100, 100), math.Trunc(uniform(r, -40, 40))))
			}
		}},
	} {
		t.Run(tc.name, func(t *testing.T) {
			d := &digest{h: sha256.New()}
			tc.run(rand.New(rand.NewPCG(seed(tc.name), 0x9e3779b97f4a7c15)), d) //nolint:gosec // G404: a fixed seed gives every machine the same inputs, so the hashes can be pinned; nothing here is secret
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
