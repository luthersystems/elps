// Copyright © 2026 The ELPS authors

package libschema

import (
	"github.com/luthersystems/elps/lisp"
	"github.com/luthersystems/elps/lisp/lisplib/internal/libutil"
)

// The maps below give each builtin and macro in this package its effect
// class, which decides whether stable code (lisp.LEnv.CallStable) may call
// it.  libutil.Classify panics at package initialisation when one is missing,
// so a new builtin cannot reach stable code until someone has decided what it
// does.

// effects classifies the validator builtins.  Running a validator
// (validate) and reading one (describe) only inspect their arguments, so they
// are Pure.  Every constructor names its validator from the runtime's symbol
// counter, the counter gensym advances (runtimeSymbol), so it is Writes: a
// host that reused a stable answer instead of calling again would leave the
// counter, and every later name, different from a run without reuse.
var effects = map[string]lisp.Effect{
	"make-validator": lisp.EffectWrites,
	"in":             lisp.EffectWrites,
	"gt":             lisp.EffectWrites,
	"gte":            lisp.EffectWrites,
	"lt":             lisp.EffectWrites,
	"lte":            lisp.EffectWrites,
	"positive":       lisp.EffectWrites,
	"negative":       lisp.EffectWrites,
	"validate":       lisp.EffectPure,
	"len":            lisp.EffectWrites,
	"lengt":          lisp.EffectWrites,
	"lengte":         lisp.EffectWrites,
	"lenlt":          lisp.EffectWrites,
	"lenlte":         lisp.EffectWrites,
	"of":             lisp.EffectWrites,
	"has-key":        lisp.EffectWrites,
	"may-have-key":   lisp.EffectWrites,
	"no-other-keys":  lisp.EffectWrites,
	"when":           lisp.EffectWrites,
	"is-true":        lisp.EffectWrites,
	"is-false":       lisp.EffectWrites,
	"is-truthy":      lisp.EffectWrites,
	"is-falsy":       lisp.EffectWrites,
	"not":            lisp.EffectWrites,
	"regexp":         lisp.EffectWrites,
	"map-of":         lisp.EffectWrites,
	"describe":       lisp.EffectPure,
}

// recordEffects classifies the record builtins.  The % functions register a
// type or a method in the runtime, which outlives the call, so they are
// Writes.  ref builds a validator, which takes a name from the runtime's
// symbol counter as the other validator constructors do, so it is Writes
// too.  set-field! changes the record it is given.  The rest read a record.
var recordEffects = map[string]lisp.Effect{
	"%make-record":    lisp.EffectWrites,
	"%add-method":     lisp.EffectWrites,
	"%make-interface": lisp.EffectWrites,
	"set-field!":      lisp.EffectMutates,
	"fields":          lisp.EffectPure,
	"is?":             lisp.EffectPure,
	"as":              lisp.EffectPure,
	"ref":             lisp.EffectWrites,
	"record?":         lisp.EffectPure,
}

// recordMacroEffects classifies the record macros.  Their expansions call
// the % builtins above, which stable code refuses anyway; classing the macros
// as Writes too makes the refusal name the form the program wrote.
var recordMacroEffects = map[string]lisp.Effect{
	"make-record":    lisp.EffectWrites,
	"method":         lisp.EffectWrites,
	"defmethod":      lisp.EffectWrites,
	"make-interface": lisp.EffectWrites,
}

func init() {
	libutil.Classify(effects, builtins)
	libutil.Classify(recordEffects, recordBuiltins)
	libutil.Classify(recordMacroEffects, recordMacros)
}
