// Copyright © 2026 The ELPS authors

package libtime

import (
	"github.com/luthersystems/elps/lisp"
	"github.com/luthersystems/elps/lisp/lisplib/internal/libutil"
)

// effects gives each builtin in this package its effect class, which decides
// whether stable code (lisp.LEnv.CallStable) may call it.  None of them reads the clock, so each computes its result from its arguments alone.
// libutil.Classify panics at package initialisation when a builtin is missing
// from this map, so a new builtin cannot reach stable code until someone has
// decided what it does.
var effects = map[string]lisp.Effect{
	"parse-rfc3339":       lisp.EffectPure,
	"parse-rfc3339-nano":  lisp.EffectPure,
	"format-rfc3339":      lisp.EffectPure,
	"format-rfc3339-nano": lisp.EffectPure,
	"time=":               lisp.EffectPure,
	"time<":               lisp.EffectPure,
	"time>":               lisp.EffectPure,
	"time-add":            lisp.EffectPure,
	"time-from":           lisp.EffectPure,
	"parse-duration":      lisp.EffectPure,
	"duration-s":          lisp.EffectPure,
	"duration-ms":         lisp.EffectPure,
	"duration-ns":         lisp.EffectPure,
}

func init() {
	libutil.Classify(effects, builtins)
}
