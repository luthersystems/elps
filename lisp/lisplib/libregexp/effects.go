// Copyright © 2026 The ELPS authors

package libregexp

import (
	"github.com/luthersystems/elps/lisp"
	"github.com/luthersystems/elps/lisp/lisplib/internal/libutil"
)

// effects gives each builtin in this package its effect class, which decides
// whether stable code (lisp.LEnv.CallStable) may call it.  A compiled regexp is immutable, so compiling and matching only compute a result.
// libutil.Classify panics at package initialisation when a builtin is missing
// from this map, so a new builtin cannot reach stable code until someone has
// decided what it does.
var effects = map[string]lisp.Effect{
	"regexp?":        lisp.EffectPure,
	"regexp-compile": lisp.EffectPure,
	"regexp-pattern": lisp.EffectPure,
	"regexp-match?":  lisp.EffectPure,
}

func init() {
	libutil.Classify(effects, builtins)
}
