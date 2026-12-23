// Copyright © 2026 The ELPS authors

package lisp

import (
	"math"
	"testing"

	"github.com/stretchr/testify/assert"
	"github.com/stretchr/testify/require"
)

// A range that is too long is refused before it is built
// (luthersystems/elps#1083).  The allocation count is the evidence: a loop
// that builds the range first allocates at least once per element.
func TestMakeSequenceRefusesBeforeBuilding(t *testing.T) {
	const limit = 100_000
	env := NewEnv(nil)
	env.Runtime.MaxAlloc = limit
	for name, args := range map[string]*LVal{
		"ints":               SExpr([]*LVal{Int(0), Int(math.MaxInt)}),
		"whole int domain":   SExpr([]*LVal{Int(math.MinInt), Int(math.MaxInt)}),
		"one too many":       SExpr([]*LVal{Int(0), Int(limit + 1)}),
		"int step":           SExpr([]*LVal{Int(0), Int(7*limit + 1), Int(7)}),
		"floats":             SExpr([]*LVal{Float(0), Float(math.Inf(1))}),
		"ints to a float":    SExpr([]*LVal{Int(-5), Float(1e300)}),
		"int by float steps": SExpr([]*LVal{Int(0), Int(limit), Float(0.5)}),
		"float by int steps": SExpr([]*LVal{Float(0.5), Float(1e12), Int(2)}),
	} {
		t.Run(name, func(t *testing.T) {
			var got *LVal
			allocs := testing.AllocsPerRun(1, func() { got = builtinMakeSequence(env, args) })
			require.Equal(t, LError, got.Type)
			assert.Contains(t, got.String(), "allocation size 100001 exceeds maximum (100000)")
			assert.Less(t, allocs, 1000.0)
		})
	}
}

// sequenceExceeds must agree with the loop: true only for a range that has
// more than limit elements.  Each case is checked against the loop itself,
// run with a limit that lets it finish.
func TestSequenceExceedsAgreesWithTheLoop(t *testing.T) {
	env := NewEnv(nil)
	starts := []*LVal{Int(-3), Int(0), Int(5), Float(-2.5), Float(0), Int(math.MaxInt - 4), Float(1 << 53)}
	offsets := []float64{-1, 0, 1, 2, 9, 10, 11, 12, 25, 40}
	steps := []*LVal{Int(1), Int(2), Int(3), Float(0.5), Float(1), Float(2.5)}
	const limit = 10
	exceeded := 0
	for _, start := range starts {
		for _, off := range offsets {
			stops := []*LVal{Float(toFloat(start) + off)}
			if start.Type == LInt && int(off) <= math.MaxInt-max(start.Int, 0) {
				stops = append(stops, Int(start.Int+int(off)))
			}
			for _, stop := range stops {
				for _, step := range steps {
					got := builtinMakeSequence(env, SExpr([]*LVal{start, stop, step}))
					long := got.Type != LError && len(got.Cells) > limit
					if sequenceExceeds(start, stop, step, limit) {
						exceeded++
						assert.True(t, long, "(%v %v %v) has %d elements", start, stop, step, len(got.Cells))
					} else if start.Type == LInt && stop.Type == LInt && step.Type == LInt {
						assert.False(t, long, "(%v %v %v) has %d elements", start, stop, step, len(got.Cells))
					}
				}
			}
		}
	}
	assert.Positive(t, exceeded)
}

// An embedder may set the limit to the largest int to mean no limit.
func TestSequenceExceedsWithoutALimit(t *testing.T) {
	assert.False(t, sequenceExceeds(Int(math.MinInt), Int(math.MaxInt), Int(1), math.MaxInt))
	assert.True(t, sequenceExceeds(Int(math.MinInt), Int(math.MaxInt), Int(1), math.MaxInt-1))
}
