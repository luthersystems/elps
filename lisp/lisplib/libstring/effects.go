// Copyright © 2026 The ELPS authors

package libstring

import (
	"github.com/luthersystems/elps/lisp"
	"github.com/luthersystems/elps/lisp/lisplib/internal/libutil"
)

// effects gives each builtin in this package its effect class, which decides
// whether stable code (lisp.LEnv.CallStable) may call it.  Strings are immutable, so every function here only computes a result.
// libutil.Classify panics at package initialisation when a builtin is missing
// from this map, so a new builtin cannot reach stable code until someone has
// decided what it does.
var effects = map[string]lisp.Effect{
	"lowercase":   lisp.EffectPure,
	"uppercase":   lisp.EffectPure,
	"split":       lisp.EffectPure,
	"join":        lisp.EffectPure,
	"repeat":      lisp.EffectPure,
	"trim-space":  lisp.EffectPure,
	"trim":        lisp.EffectPure,
	"trim-left":   lisp.EffectPure,
	"trim-right":  lisp.EffectPure,
	"has-prefix?": lisp.EffectPure,
	"has-suffix?": lisp.EffectPure,
	"contains?":   lisp.EffectPure,
	"trim-prefix": lisp.EffectPure,
	"trim-suffix": lisp.EffectPure,
}

func init() {
	libutil.Classify(effects, builtins)
}
