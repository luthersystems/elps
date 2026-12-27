// Copyright © 2026 The ELPS authors

// Package funraw grants ELPS libraries explicit builtin construction and
// in-repo tooling read-only access to a function's captured environment.
//
// lisp.LVal's FunData/Env accessors went unexported in issue #382: the
// captured environment was the deepest aliasing channel left in the exported
// API — an *LEnv handed to an embedder reaches the bindings of every closure
// sharing it, and rebinding one (Put, or the scope map itself before the
// same issue unexported it) is invisible to the seal.  Function
// identity stays on the exported surface (FID, Package, Builtin are string/
// func reads), but the environment itself is now reachable only through
// this package: it lives under internal/, so the Go compiler limits it to
// this module — the debugger classifies user-defined functions and the
// profiler resolves display names, and an embedder importing elps cannot
// reach the captured environment at all.
//
// The accessor is injected by package lisp's init through the untyped slot
// in the hook subpackage (see hook's doc comment for the cycle it breaks).
// Callers MUST treat graphs returned by the accessors as read-only. The
// constructor retains its caller-supplied captures by reference within that VM.
package funraw

import (
	"github.com/luthersystems/elps/internal/funraw/hook"
	"github.com/luthersystems/elps/lisp"
)

// Env returns the environment captured by the function value v (nil for
// builtins, for LFun values carrying no function data, and for non-function
// values).  The returned environment is the closure's own — read-only by
// contract.  Injected by package lisp's init; importing this package
// imports lisp, so the accessor is always non-nil by the time user code
// runs.
var Env func(v *lisp.LVal) *lisp.LEnv

// Captures returns the explicit graph owned by a NewCapturedBuiltin function,
// or nil when v has no declared captures. The graph and everything reachable
// from it are read-only to tooling; this is not an embedder mutation API.
var Captures func(v *lisp.LVal) *lisp.LVal

// TemplateShared reports whether v is a builtin that a template shares, one
// value with no VM state, with every VM it mints instead of copying it into
// each (luthersystems/elps#1039).  The fork checks in elpstest read it: such
// a value is the same object in every fork by design, so sharing it is not
// a leak between forks.
var TemplateShared func(v *lisp.LVal) bool

// FreezeCaptures declares that fun, which NewCapturedBuiltin has just built
// and nobody else holds yet, never writes its captures, and lets a template
// share it with every VM when they are all immutable.
//
// A capture graph is VM state by default, so a template copies it into each
// VM.  A schema validator pays that for nothing: a phylum's validators were
// most of what each substrate request copied (luthersystems/substrate#1180).
// Only the constructor knows that its callback does not write, so it says so
// here.  When a capture could still change, the call does nothing and the
// value is copied as before.
var FreezeCaptures func(fun *lisp.LVal)

// CapturedBuiltin describes a Go function whose VM state is explicit; see
// lisp.CapturedFun, which it is.
type CapturedBuiltin = lisp.CapturedFun

// NewCapturedBuiltin constructs a function with a remappable capture graph.
// Nil Captures declares no VM captures; nil Eval returns a Lisp error.
func NewCapturedBuiltin(spec CapturedBuiltin) *lisp.LVal {
	return lisp.NewCapturedFun(spec)
}

func init() {
	fn, ok := hook.Env.(func(*lisp.LVal) *lisp.LEnv)
	if !ok {
		// Unreachable: importing funraw imports lisp, whose init stores the
		// accessor before this init runs.
		panic("funraw: package lisp did not inject the Env accessor")
	}
	Env = fn
	captures, ok := hook.Captures.(func(*lisp.LVal) *lisp.LVal)
	if !ok {
		panic("funraw: package lisp did not inject the Captures accessor")
	}
	Captures = captures
	shared, ok := hook.TemplateShared.(func(*lisp.LVal) bool)
	if !ok {
		panic("funraw: package lisp did not inject the TemplateShared accessor")
	}
	TemplateShared = shared
	freeze, ok := hook.FreezeCaptures.(func(*lisp.LVal))
	if !ok {
		panic("funraw: package lisp did not inject the FreezeCaptures accessor")
	}
	FreezeCaptures = freeze
}
