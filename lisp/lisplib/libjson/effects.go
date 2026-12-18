// Copyright © 2026 The ELPS authors

package libjson

import "github.com/luthersystems/elps/lisp"

// effects gives each builtin in this package its effect class, which decides
// whether stable code (lisp.LEnv.CallStable) may call it.  Builtins calls
// libutil.Classify with it, which panics when a builtin is missing, so a new
// builtin cannot reach stable code until someone has decided what it does.
//
// The dump and load functions read the environment's string-numbers and
// exact-integers modes when a call does not pass them, so they are Reads:
// their result can change if code outside the stable call changes a mode.
// The use- functions set those modes, which outlive the call, so they are
// Writes.
var effects = map[string]lisp.Effect{
	"message-bytes":      lisp.EffectPure,
	"dump-message":       lisp.EffectReads,
	"load-message":       lisp.EffectReads,
	"dump-bytes":         lisp.EffectReads,
	"load-bytes":         lisp.EffectReads,
	"dump-string":        lisp.EffectReads,
	"load-string":        lisp.EffectReads,
	"tag":                lisp.EffectPure,
	"untag":              lisp.EffectPure,
	"canonize":           lisp.EffectPure,
	"string-numbers?":    lisp.EffectReads,
	"use-string-numbers": lisp.EffectWrites,
	"use-exact-integers": lisp.EffectWrites,
}
