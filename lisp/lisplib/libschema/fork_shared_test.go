// Copyright © 2026 The ELPS authors

package libschema_test

import (
	"fmt"
	"sync"
	"testing"

	"github.com/stretchr/testify/assert"
	"github.com/stretchr/testify/require"

	"github.com/luthersystems/elps/internal/funraw"
	"github.com/luthersystems/elps/lisp"
)

// A validator whose captures cannot change is one value in every VM of a
// template.  Copying it into each was most of what a substrate request
// allocated for its schema (luthersystems/substrate#1180).  A validator that
// reaches a value the program can change is still copied, with that value:
// TestSchemaMutableCaptureColdForkParity checks how it then behaves.
func TestForksShareImmutableValidators(t *testing.T) {
	shared := map[string]string{
		"no constraint":   `(s:make-validator "T" s:string)`,
		"literal":         `(s:gt 1)`,
		"enum":            `(s:in "a" "b")`,
		"nested":          `(s:make-validator "T" s:sorted-map (s:has-key "k" (s:make-validator "K" s:string (s:lengt 0))) (s:may-have-key "n" s:number))`,
		"of":              `(s:make-validator "T" s:array (s:of s:string))`,
		"map-of":          `(s:map-of s:string (s:gt 0))`,
		"when":            `(s:when "a" (s:gt 0) "b" (s:gt 1) (s:lt 9))`,
		"not":             `(s:not (s:gt 1))`,
		"no-other-keys":   `(s:no-other-keys (s:has-key "k" s:any))`,
		"through a value": `(let ([inner (s:gt 1)]) (s:make-validator "T" s:int inner))`,
	}
	copied := map[string]string{
		"map capture":        `(s:in (sorted-map "k" 1))`,
		"nested map capture": `(s:has-key "k" (s:in (sorted-map "k" 1)))`,
		"computed value":     `(s:in (concat 'string "a" "b"))`,
		"runtime list":       `(s:in (list 1 2))`,
	}
	// Get returns a header of its own for a named function, so compare the
	// function data, which is the value's identity.
	check := func(t *testing.T, expr string, want bool) {
		t.Helper()
		env := newSchemaForkEnv(t)
		mustLoad(t, env, "v.lisp", `(set 'check `+expr+`)`)
		template := schemaTemplate(t, env)
		a, b := forkSchemaTemplate(t, template), forkSchemaTemplate(t, template)
		va, vb := a.Get(lisp.Symbol("check")), b.Get(lisp.Symbol("check"))
		require.Equal(t, lisp.LFun, va.Type)
		assert.Equal(t, want, va.Native == vb.Native, "shared by the forks")
		assert.Equal(t, want, funraw.TemplateShared(va))
		assert.NotSame(t, env.Get(lisp.Symbol("check")).Native, va.Native, "a fork holds the source VM's own value")
	}
	for name, expr := range shared {
		t.Run("shared/"+name, func(t *testing.T) { check(t, expr, true) })
	}
	for name, expr := range copied {
		t.Run("copied/"+name, func(t *testing.T) { check(t, expr, false) })
	}
}

// A shared validator refers only to shared copies of the validators inside
// it.  A reference left to the source VM's value would keep that VM alive
// and let a rename there race with the forks.
func TestForkedValidatorDoesNotReachSource(t *testing.T) {
	env := newSchemaForkEnv(t)
	mustLoad(t, env, "v.lisp", `(set 'inner (s:gt 1)) (set 'outer (s:has-key "k" inner))`)
	template := schemaTemplate(t, env)
	fork := forkSchemaTemplate(t, template)
	inner := fork.Get(lisp.Symbol("inner"))
	captures := funraw.Captures(fork.Get(lisp.Symbol("outer")))
	require.Len(t, captures.Cells, 1)
	assert.Same(t, inner.Native, captures.Cells[0].Native, "the alias between two validators is lost")
	assert.NotSame(t, env.Get(lisp.Symbol("inner")).Native, captures.Cells[0].Native, "the fork reaches the source VM")

	// A fork of a fork, which shares the value once more, keeps both.
	again := mustForkEnv(t, fork)
	captures = funraw.Captures(again.Get(lisp.Symbol("outer")))
	assert.Same(t, again.Get(lisp.Symbol("inner")).Native, captures.Cells[0].Native)
	assert.Equal(t, `"k"`, again.LoadString("ok.lisp", `(s:validate outer (sorted-map "k" 2))`).String())
}

// Forks use one shared validator at the same time, and may each bind it to
// another name.  Run with -race.
func TestSharedValidatorConcurrentForks(t *testing.T) {
	env := newSchemaForkEnv(t)
	mustLoad(t, env, "v.lisp", `(set 'check (s:make-validator "T" s:sorted-map (s:has-key "k" (s:make-validator "K" s:int (s:gt 0)))))`)
	want := env.LoadString("bad.lisp", `(s:validate check (sorted-map "k" 0))`)
	require.Equal(t, lisp.LError, want.Type)
	template := schemaTemplate(t, env)
	var wg sync.WaitGroup
	for i := range 8 {
		wg.Go(func() {
			fork, err := template.NewVM()
			if err != nil {
				t.Errorf("NewVM: %v", err)
				return
			}
			for range 20 {
				got := fork.LoadString("ok.lisp", fmt.Sprintf(`(set 'mine-%d check) (s:validate mine-%d (sorted-map "k" 1))`, i, i))
				assert.NotEqual(t, lisp.LError, got.Type, "%v", got)
				got = fork.LoadString("bad.lisp", `(s:validate check (sorted-map "k" 0))`)
				assert.Equal(t, want.String(), got.String())
			}
		})
	}
	wg.Wait()
}
