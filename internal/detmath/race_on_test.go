//go:build race

package detmath

// raceEnabled: the race detector makes the float code about ten times
// slower, so TestSameAsGo tries fewer inputs under it.
const raceEnabled = true
