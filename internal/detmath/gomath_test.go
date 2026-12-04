// Copyright © 2026 The ELPS authors

package detmath

import (
	"math"
	"math/rand/v2"
	"os"
	"runtime"
	"strconv"
	"testing"
)

// copiedGo is the Go release whose math package the package copies.
const copiedGo = "go1.27.4"

// requireEnv, set to 1, makes TestSameAsGo and TestSameRoundingsAsGo fail
// where they would skip.  The tests are the proof that the package gives
// Go's arm64 results, and a skip passes.  So CI's arm64 step that runs them
// sets this, and a change to the runner or the Go release that would turn
// the proof into a skip fails the step instead.
const requireEnv = "DETMATH_SAME_AS_GO"

// TestSameAsGo checks the promise of the package doc: each function gives
// the result Go's math package gives on arm64, bit for bit (all NaNs count
// as one value).  It compares the two over the inputs of TestGolden's
// cases, with more random inputs.
//
// It runs only on arm64 with the Go release the package copies, because
// only there is Go's math the reference.  On amd64 the two differ for some
// inputs by design.  A later Go may change its math package, and the
// package keeps its results, so a newer Go skips the test as well.
// TestGolden still pins the results there.  CI runs it on arm64 with
// GOTOOLCHAIN set to the copied release, whatever go.mod names.
func TestSameAsGo(t *testing.T) {
	if runtime.GOARCH != "arm64" || runtime.Version() != copiedGo {
		msg := "the package gives the results of " + copiedGo + "'s math on arm64, so this test needs " + copiedGo + " on arm64 to compare with, not " + runtime.Version() + " on " + runtime.GOARCH
		if os.Getenv(requireEnv) == "1" {
			t.Fatal(msg + " (" + requireEnv + "=1)")
		}
		t.Skip(msg)
	}
	n := 10 * sweep
	if testing.Short() || raceEnabled {
		n = sweep
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// A different stream from TestGolden's, so that the two tests
			// try different random inputs.
			r := rand.New(rand.NewPCG(seed(tc.name), 0x2545f4914f6cdd1d)) //nolint:gosec // G404: a fixed seed makes a failure repeatable; nothing here is secret
			tried, differ := 0, 0
			tc.inputs(r, n, func(x, y float64) {
				tried++
				got, want := tc.det(x, y), tc.std(x, y)
				if math.Float64bits(got) == math.Float64bits(want) || math.IsNaN(got) && math.IsNaN(want) {
					return
				}
				differ++
				if differ > 5 {
					return
				}
				in := fmtFloat(x)
				if tc.two {
					in += ", " + fmtFloat(y)
				}
				t.Errorf("%s(%s) = %s, Go's math gives %s", tc.name, in, fmtFloat(got), fmtFloat(want))
			})
			if differ > 0 {
				t.Errorf("%d of %d results differ from Go's math", differ, tried)
			}
			// A case that tries nothing passes for the wrong reason.
			if tried < n {
				t.Errorf("tried %d inputs, want at least %d", tried, n)
			}
		})
	}
}

// fmtFloat prints x with its bits, so that a failure names the exact
// input and result.
func fmtFloat(x float64) string {
	return strconv.FormatFloat(x, 'g', -1, 64) + " (" + strconv.FormatUint(math.Float64bits(x), 16) + ")"
}
