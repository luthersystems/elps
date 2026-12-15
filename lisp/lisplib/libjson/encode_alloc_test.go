// Copyright © 2018 The ELPS authors

// The allocation assertions for the JSON encoder's cycle guard live behind
// !race because the race detector allocates on its own account: it changes
// both the counts testing.AllocsPerRun reports and the ones the encoder makes,
// so an exact assertion under -race would be pinning the detector's behaviour
// rather than the encoder's.  Every other build runs them, including the plain
// `go test ./...` the CI gate uses.

//go:build !race

package libjson

import (
	"fmt"
	"strings"
	"testing"

	"github.com/luthersystems/elps/lisp"
	"github.com/stretchr/testify/assert"
)

// A shallow, wide sequence needs no heap storage for the traversal. Reserve
// the output buffer so this measures the walk, not the JSON bytes themselves.
// Queuing every sibling and separator instead of resuming the parent allocates
// megabytes here even though the document is only two value levels deep.
func TestEncodeWideSequenceTraversalSpace(t *testing.T) {
	const width = 16_384
	cells := make([]*lisp.LVal, width)
	for i := range cells {
		cells[i] = lisp.Int(7)
	}
	v := lisp.SExpr(cells)
	want := "[" + strings.Repeat("7,", width-1) + "7]"
	enc := getEncoder(false)
	defer putEncoder(enc)
	enc.buf.Grow(len(want))
	// testing.Benchmark reads process-wide MemStats, so an allocation made by
	// another goroutine during a short run shows up as a byte per op.  Take
	// the best of a few runs: a traversal that really allocates does so on
	// every run, while background noise does not repeat.
	bytesPerOp := int64(-1)
	for range 3 {
		result := testing.Benchmark(func(b *testing.B) {
			for range b.N {
				enc.buf.Reset()
				if err := enc.encode(v); err != nil {
					b.Fatal(err)
				}
			}
		})
		if n := result.AllocedBytesPerOp(); bytesPerOp < 0 || n < bytesPerOp {
			bytesPerOp = n
		}
		if bytesPerOp == 0 {
			break
		}
	}
	assert.Equal(t, want, enc.buf.String())
	assert.Zero(t, bytesPerOp, "shallow traversal allocated scratch storage")
}

// The counting pass only needs a depth counter. Allocating a path set
// before the walk reaches encodeGuardDepth would charge every document.
func TestEncodeDoesNotAllocateForCycleTracking(t *testing.T) {
	shared := lisp.SortedMap()
	shared.MapSetString("a", lisp.Int(1))

	tests := []struct {
		name string
		v    *lisp.LVal
	}{
		{"leaf", lisp.Int(1)},
		{"flat object", shared},
		// One map short of the depth that abandons the counting pass: the
		// value at the bottom sits at encodeGuardDepth-1.
		{"nested to the last depth the counting pass writes", nestMaps(encodeGuardDepth-2, lisp.Int(1))},
	}
	for _, test := range tests {
		t.Run(test.name, func(t *testing.T) {
			// AllocsPerRun warms the buffer once. Keep the encoder here
			// so GC cannot evict it, and measure the walk without copying
			// the result for a caller.
			var enc encoder
			walk := func() {
				enc.buf.Reset()
				if err := enc.encode(test.v); err != nil {
					t.Fatal(err)
				}
			}
			// GC can still clear mapPairPool. Retry a cold sample since
			// a path set would allocate on every walk.
			got := testing.AllocsPerRun(50, walk)
			if got != 0 {
				got = testing.AllocsPerRun(50, walk)
			}
			assert.Zero(t, got)

			// Dump itself, through the pool: with a warm pooled encoder the
			// only allocation is the caller's copy of the result.  A GC can
			// empty the pool, so retry once before failing; a change that
			// makes getEncoder or takeBytes allocate on every call still
			// fails both tries.
			dump := func() {
				if _, err := Dump(test.v, false); err != nil {
					t.Fatal(err)
				}
			}
			got = testing.AllocsPerRun(50, dump)
			if got > 1 {
				got = testing.AllocsPerRun(50, dump)
			}
			assert.LessOrEqual(t, got, 1.0)
		})
	}
}

// TestGuardIsFlatAcrossTheGuardDepth is the other half of the cost claim.  A
// document that nests past the guard depth is written twice -- once by the
// counting pass, which abandons it, and once by the pass that carries a path
// set -- and that second pass must allocate one set for the whole document,
// not one per value at the depth where tracking begins.
//
// The shapes compared are the same document at three widths, each measured
// just below the guard depth and just past it.  Crossing the guard costs
// whatever a second pass over that document costs; what must not happen is for
// that cost to grow with the width of the layer sitting at the boundary.
//
// Red-proof: making the path set inside encodeGuard.enter, so each of the
// width values at the boundary inherits a nil set from its parent and makes
// its own, turns the flat difference below into one that tracks width.
func TestGuardIsFlatAcrossTheGuardDepth(t *testing.T) {
	// wideAtDepth nests its wide layer under n maps, so the values in that
	// layer sit at depth n+2.  At below that is the last depth the counting
	// pass writes; at onGuard the document is abandoned and rewritten.
	const below = encodeGuardDepth - 3
	const onGuard = encodeGuardDepth - 2

	// Whatever crossing the guard costs, it is a fixed number of allocations
	// for the document and not a number per value in the widest layer.
	const constantCost = 32

	wideAtDepth := func(depth, width int) *lisp.LVal {
		cells := make([]*lisp.LVal, width)
		for i := range cells {
			cells[i] = lisp.Int(i)
		}
		return nestMaps(depth, lisp.SExpr(cells))
	}
	crossing := func(width int) float64 {
		lo := wideAtDepth(below, width)
		hi := wideAtDepth(onGuard, width)
		base := testing.AllocsPerRun(20, func() { _, _ = Dump(lo, false) })
		return testing.AllocsPerRun(20, func() { _, _ = Dump(hi, false) }) - base
	}

	narrow := crossing(2)
	for _, width := range []int{64, 1024} {
		t.Run(fmt.Sprintf("width=%d", width), func(t *testing.T) {
			got := crossing(width)
			assert.Less(t, got-narrow, float64(constantCost),
				"crossing the guard depth allocated per value in a layer of %d: %v vs %v",
				width, got, narrow)
		})
	}
}
