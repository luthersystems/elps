// Copyright © 2026 The ELPS authors

package libelpspath

import (
	"github.com/luthersystems/elps/lisp"
	"github.com/luthersystems/elps/lisp/lisplib/internal/libutil"
)

// effects gives each builtin in this package its effect class, which decides
// whether stable code (lisp.LEnv.CallStable) may call it.  The functions ending in ! change the value they are given, so stable code may not call them; the rest return a new value.
// libutil.Classify panics at package initialisation when a builtin is missing
// from this map, so a new builtin cannot reach stable code until someone has
// decided what it does.
var effects = map[string]lisp.Effect{
	"?":          lisp.EffectPure,
	"??":         lisp.EffectPure,
	"parse-path": lisp.EffectPure,
	"?set":       lisp.EffectPure,
	"?del":       lisp.EffectPure,
	"?nil":       lisp.EffectPure,
	"?set!":      lisp.EffectMutates,
	"?del!":      lisp.EffectMutates,
	"?nil!":      lisp.EffectMutates,
}

func init() {
	libutil.Classify(effects, builtins)
}
