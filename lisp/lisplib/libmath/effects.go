// Copyright © 2026 The ELPS authors

package libmath

import (
	"github.com/luthersystems/elps/lisp"
	"github.com/luthersystems/elps/lisp/lisplib/internal/libutil"
)

// effects gives each builtin in this package its effect class, which decides
// whether stable code (lisp.LEnv.CallStable) may call it.  Every function here computes a result from its arguments.
// libutil.Classify panics at package initialisation when a builtin is missing
// from this map, so a new builtin cannot reach stable code until someone has
// decided what it does.
var effects = map[string]lisp.Effect{
	"nan?":  lisp.EffectPure,
	"abs":   lisp.EffectPure,
	"ceil":  lisp.EffectPure,
	"floor": lisp.EffectPure,
	"sqrt":  lisp.EffectPure,
	"exp":   lisp.EffectPure,
	"ln":    lisp.EffectPure,
	"log":   lisp.EffectPure,
	"sin":   lisp.EffectPure,
	"sinh":  lisp.EffectPure,
	"asin":  lisp.EffectPure,
	"asinh": lisp.EffectPure,
	"cos":   lisp.EffectPure,
	"cosh":  lisp.EffectPure,
	"acos":  lisp.EffectPure,
	"acosh": lisp.EffectPure,
	"tan":   lisp.EffectPure,
	"tanh":  lisp.EffectPure,
	"atan":  lisp.EffectPure,
	"atanh": lisp.EffectPure,
}

func init() {
	libutil.Classify(effects, builtins)
}
