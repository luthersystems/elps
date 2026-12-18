// Copyright © 2018 The ELPS authors

package libutil

import (
	"fmt"

	"github.com/luthersystems/elps/lisp"
)

// Function constructs a Builtin definition.  The formals list is sealed
// (lisp.LVal.SealAST) as part of construction: lisplib definition tables are
// package-level values shared by every Runtime in the process, and sealing
// lets lisp.LEnv.AddBuiltins alias the sealed list into each environment
// under the seal's write protection instead of deep-copying it per environment
// (see registrationFormals in lisp/env.go).  Callers must therefore pass a
// freshly constructed formals list (every table in this repository builds
// one inline with lisp.Formals) and must not mutate it after construction.
func Function(name string, formals *lisp.LVal, fun lisp.LBuiltin) *Builtin {
	formals.SealAST()
	return &Builtin{name: name, formals: formals, fun: fun}
}

// FunctionDoc constructs a documented Builtin definition.  The formals list
// is sealed as part of construction — see Function.
func FunctionDoc(name string, formals *lisp.LVal, fun lisp.LBuiltin, docs string) *Builtin {
	formals.SealAST()
	return &Builtin{name: name, formals: formals, fun: fun, docs: docs}
}

type Builtin struct {
	name    string
	formals *lisp.LVal
	fun     lisp.LBuiltin
	docs    string
	effect  lisp.Effect
}

func (fun *Builtin) Name() string {
	return fun.name
}

func (fun *Builtin) Formals() *lisp.LVal {
	return fun.formals
}

func (fun *Builtin) Eval(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
	return fun.fun(env, args)
}

func (fun *Builtin) Docstring() string {
	return fun.docs
}

// Effect returns the effect class Classify gave the builtin.  lisp reads it
// when the builtin is registered, and a builtin left at
// lisp.EffectUnclassified is refused inside lisp.LEnv.CallStable.
func (fun *Builtin) Effect() lisp.Effect {
	return fun.effect
}

// Classify gives each definition in defs its effect class from effects,
// keyed by the builtin's name.  Every lisplib package classifies its whole
// table this way, and Classify panics when a definition has no entry or an
// entry names no definition.  The panic is deliberate: an unclassified
// builtin is refused inside stable code, so a new builtin that nobody
// classified would break stable callers silently, and a stale entry hides a
// rename.  Failing at package initialisation makes every test in the package
// catch it.
//
// defs is a []*Builtin or a []lisp.LBuiltinDef.  A *Builtin gets the class in
// place.  An element of a []lisp.LBuiltinDef is replaced by lisp.WithEffect of
// itself, because it may be a lisp.DropsArgList wrapper whose *Builtin is out
// of reach.  Either way Classify changes defs, so call it once, from package
// initialisation or on a table built fresh for the caller (libjson's
// Builtins), before any environment registers the table.
func Classify(effects map[string]lisp.Effect, defs any) {
	seen := make(map[string]bool, len(effects))
	class := func(name string) lisp.Effect {
		e, ok := effects[name]
		if !ok {
			panic(fmt.Sprintf("libutil.Classify: builtin %s has no effect class", name))
		}
		seen[name] = true
		return e
	}
	switch defs := defs.(type) {
	case []*Builtin:
		for _, b := range defs {
			b.effect = class(b.name)
		}
	case []lisp.LBuiltinDef:
		for i, def := range defs {
			defs[i] = lisp.WithEffect(def, class(def.Name()))
		}
	default:
		panic(fmt.Sprintf("libutil.Classify: cannot classify a %T", defs))
	}
	for name := range effects {
		if !seen[name] {
			panic(fmt.Sprintf("libutil.Classify: effect class given for %s, which is not a builtin", name))
		}
	}
}
