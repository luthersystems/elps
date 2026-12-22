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
// are Pure.  So is every constructor: it builds a validator from its
// arguments, and the number in its name is not gensym's (runtimeSymbol).
// error-stack can show the name, as it can a lambda's; docs/lang.md tells
// stable code not to return it.
var effects = map[string]lisp.Effect{
	"make-validator": lisp.EffectPure,
	"in":             lisp.EffectPure,
	"gt":             lisp.EffectPure,
	"gte":            lisp.EffectPure,
	"lt":             lisp.EffectPure,
	"lte":            lisp.EffectPure,
	"positive":       lisp.EffectPure,
	"negative":       lisp.EffectPure,
	"validate":       lisp.EffectPure,
	"len":            lisp.EffectPure,
	"lengt":          lisp.EffectPure,
	"lengte":         lisp.EffectPure,
	"lenlt":          lisp.EffectPure,
	"lenlte":         lisp.EffectPure,
	"of":             lisp.EffectPure,
	"has-key":        lisp.EffectPure,
	"may-have-key":   lisp.EffectPure,
	"no-other-keys":  lisp.EffectPure,
	"when":           lisp.EffectPure,
	"is-true":        lisp.EffectPure,
	"is-false":       lisp.EffectPure,
	"is-truthy":      lisp.EffectPure,
	"is-falsy":       lisp.EffectPure,
	"not":            lisp.EffectPure,
	"regexp":         lisp.EffectPure,
	"map-of":         lisp.EffectPure,
	"describe":       lisp.EffectPure,
}

// recordEffects classifies the record builtins.  The % functions register a
// type or a method in the runtime, which outlives the call, so they are
// Writes.  ref builds a validator, so it is Pure, as the constructors are.
// set-field! changes the record it is given.  The rest read a record.
var recordEffects = map[string]lisp.Effect{
	"%make-record":    lisp.EffectWrites,
	"%add-method":     lisp.EffectWrites,
	"%make-interface": lisp.EffectWrites,
	"set-field!":      lisp.EffectMutates,
	"fields":          lisp.EffectPure,
	"is?":             lisp.EffectPure,
	"as":              lisp.EffectPure,
	"ref":             lisp.EffectPure,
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
