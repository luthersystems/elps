// Copyright © 2026 The ELPS authors

package libhelp

import (
	"github.com/luthersystems/elps/lisp"
	"github.com/luthersystems/elps/lisp/lisplib/internal/libutil"
)

// effects gives each builtin in this package its effect class, which decides
// whether stable code (lisp.LEnv.CallStable) may call it.  They read documentation the environment holds, which a later definition can change, so they are Reads, not Pure.
// libutil.Classify panics at package initialisation when a builtin is missing
// from this map, so a new builtin cannot reach stable code until someone has
// decided what it does.
var effects = map[string]lisp.Effect{
	"help-package":         lisp.EffectReads,
	"help-package-symbols": lisp.EffectReads,
	"help-packages":        lisp.EffectReads,
}

func init() {
	libutil.Classify(effects, builtins)
}
