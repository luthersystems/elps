// Copyright © 2026 The ELPS authors

package libjson_test

import (
	"testing"

	"github.com/luthersystems/elps/elpstest"
	"github.com/luthersystems/elps/lisp"
	"github.com/stretchr/testify/assert"
	"github.com/stretchr/testify/require"
)

// Keys that are not valid UTF-8 are written with U+FFFD in place of each bad
// byte.  Two that become one name would lose an entry when the text is
// loaded, so the dump refuses them (luthersystems/elps#1082).
func TestDumpInvalidUTF8KeyCollision(t *testing.T) {
	for _, expr := range []string{
		`(json:dump-string (sorted-map "\xff" 1 "\xfe" 2))`,
		`(json:dump-bytes (sorted-map "\xff" 1 "\xfe" 2))`,
		`(json:dump-string (sorted-map "\xff" 1 "\uFFFD" 2))`,
		`(json:dump-string (sorted-map "a\xffb" 1 "a\xfeb" 2 "z" 3))`,
		`(json:dump-string (list (sorted-map "outer" (sorted-map "\xff" 1 "\xfe" 2))))`,
		`(json:dump-string (sorted-map 3 3 "\xff" 1 "\xfe" 2))`,
	} {
		t.Run(expr, func(t *testing.T) {
			env, err := (&elpstest.Runner{}).NewEnv(t)
			require.NoError(t, err)
			got := env.LoadString("invalidkey.lisp", expr)
			require.Equal(t, lisp.LError, got.Type, "%v", got)
			assert.Contains(t, env.Render(got), "are the same key")
		})
	}
}

// Keys that stay distinct are still written.  In particular two bad bytes
// are two marks, not one.
func TestDumpInvalidUTF8KeysThatDiffer(t *testing.T) {
	for expr, n := range map[string]int{
		`(json:dump-string (sorted-map "\xff" 1))`:                    1,
		`(json:dump-string (sorted-map "\xff" 1 "\xff\xff" 2 "a" 3))`: 3,
		`(json:dump-string (sorted-map 1 1 "\xff" 1 "\xff\xff" 2))`:   3,
		`(json:dump-string (sorted-map "\uFFFD" 1 "\uFFFD\uFFFD" 2))`: 2,
	} {
		t.Run(expr, func(t *testing.T) {
			env, err := (&elpstest.Runner{}).NewEnv(t)
			require.NoError(t, err)
			got := env.LoadString("invalidkey.lisp", "(length (keys (json:load-string "+expr+")))")
			require.Equal(t, lisp.LInt, got.Type, "%v", got)
			assert.Equal(t, n, got.Int)
		})
	}
}
