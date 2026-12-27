// Copyright © 2026 The ELPS authors

package lisp

import (
	"strings"
	"unicode"
	"unicode/utf8"
)

// CapturedFun describes a Go function value whose VM state is explicit.  An
// embedder uses it to give Lisp code an object that dispatches in Go, where
// it would otherwise return a Lisp closure over the object's state.
//
// Eval receives the call's arguments and the capture graph of the VM that
// calls it.  Template.NewVM remaps the graph with the rest of the VM, so a
// value that a template holds gets a private copy of its state in each
// fork, as a Lisp closure does.  Eval must keep every mutable value it uses
// in Captures; it may close over immutable, concurrency-safe Go data only.
// Captures is held by reference, so aliases to other values in the same VM
// stay intact.  A nil Captures declares no VM state.
//
// Lisp code cannot read Captures: the state is as private as a closure's
// environment.  A durable dump saves the value only through a codec
// registered for its Package and FID (libjson.DurableFunCodec).
type CapturedFun struct {
	// Formals is the formal argument list, as for FunInPackage.
	Formals *LVal
	// Captures is the value's VM state.
	Captures *LVal
	// Eval runs a call.  It must not be nil.
	Eval func(env *LEnv, args, captures *LVal) *LVal
	// Package and FID identify the function, as for FunInPackage.  All the
	// values that one constructor makes share them.
	Package string
	FID     string
	// Name is the display name: the value prints as #<Name>.  An empty
	// Name prints #<builtin>, as any Go function does.  A Name must be
	// valid UTF-8 with no space, control character or '>'.
	Name string
	// Effect is the function's effect class, which decides whether a
	// stable call may call it (LEnv.CallStable).  The zero value,
	// EffectUnclassified, is refused there.  A value one constructor makes
	// at run time is never registered, so this field is the only place its
	// class can come from.
	Effect Effect
}

// NewCapturedFun returns the function value that spec describes.  It
// returns an error value when spec.Eval is nil.
func NewCapturedFun(spec CapturedFun) *LVal {
	if i := strings.IndexFunc(spec.Name, badNameRune); i >= 0 || !utf8.ValidString(spec.Name) {
		// A name prints inside #<...>: one with a space or a '>' could pass
		// for other printed values.
		return Errorf("captured function %s:%s: display name %q is not printable as one word without '>'", spec.Package, spec.FID, spec.Name)
	}
	return newCapturedBuiltin(spec)
}

func badNameRune(r rune) bool {
	return r == '>' || unicode.IsSpace(r) || !unicode.IsGraphic(r)
}

// capturedName returns the display name of a CapturedFun value, or "".
func (v *LVal) capturedName() string {
	if fd := v.funData(); fd != nil && fd.captures != nil {
		return fd.captures.name
	}
	return ""
}

// freezeCaptures marks fun's captures as frozen when none of them can change
// (funraw.FreezeCaptures).  The caller has just built fun, and vouches that
// its Eval never writes the captures.
//
// The captures may be nil, one frozen capture, or a list of them.  A frozen
// capture is a singleton, a sealed value, or a captured builtin that was
// itself frozen.  Because a nested builtin is already marked, the test looks
// one level down however deep the nesting goes.  An unsealed value is refused
// even when it is a string or a number: Go code in the source VM may still
// hold it.
//
// The list itself need not be sealed.  Only fun reaches it, and the template
// gives its shared copy a list of its own (frozenCapturesCopy).
func freezeCaptures(fun *LVal) {
	fd := fun.funData()
	if fd == nil || fd.captures == nil || fd.env != nil {
		return
	}
	if v := fd.captures.values; v != nil && !frozenCapture(v) {
		if v.Type != LSExpr || v.Native != nil {
			return
		}
		for _, cell := range v.Cells {
			if !frozenCapture(cell) {
				return
			}
		}
	}
	// The formals and docstring are shared with the function.  Seal them, as
	// a registered builtin's are, so that a write through them is refused.
	for _, cell := range fun.Cells {
		cell.SealAST()
	}
	fd.captures.frozen = true
}

func frozenCapture(v *LVal) bool {
	if v == nil {
		return false
	}
	return isSingleton(v) || v.sealed && sealableNodeType(v.Type) || v.frozenCaptures()
}

// frozenCaptures reports whether v is a function that freezeCaptures marked.
func (v *LVal) frozenCaptures() bool {
	if v.Type != LFun {
		return false
	}
	fd, ok := v.Native.(*funData)
	return ok && fd != nil && fd.captures != nil && fd.captures.frozen
}
