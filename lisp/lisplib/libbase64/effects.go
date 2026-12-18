// Copyright © 2026 The ELPS authors

package libbase64

import (
	"github.com/luthersystems/elps/lisp"
	"github.com/luthersystems/elps/lisp/lisplib/internal/libutil"
)

// effects gives each builtin in this package its effect class, which decides
// whether stable code (lisp.LEnv.CallStable) may call it.  Encoding and decoding only compute a result.
// libutil.Classify panics at package initialisation when a builtin is missing
// from this map, so a new builtin cannot reach stable code until someone has
// decided what it does.
var effects = map[string]lisp.Effect{
	"encode": lisp.EffectPure,
	"decode": lisp.EffectPure,
}

func init() {
	libutil.Classify(effects, builtins)
}
