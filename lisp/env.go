// Copyright © 2018 The ELPS authors

package lisp

import (
	"bytes"
	"context"
	"fmt"
	"io"
	"iter"
	"log"
	"strconv"
	"strings"

	"github.com/luthersystems/elps/internal/funname"
	"github.com/luthersystems/elps/internal/lambdalist"
	"github.com/luthersystems/elps/parser/token"
)

// DefaultLangPackage is the name of default language package
const DefaultLangPackage = "lisp"

// DefaultUserPackage is the name of the entry point package for interpreting
// user code.
const DefaultUserPackage = "user"

// InitializeUserEnv creates the default user environment.
func InitializeUserEnv(env *LEnv, config ...Config) *LVal {
	env.Runtime.Registry.DefinePackage(DefaultLangPackage)
	env.Runtime.Registry.Lang = DefaultLangPackage
	env.Runtime.Package = env.Runtime.Registry.packages[env.Runtime.Registry.Lang]
	env.Runtime.Package.Doc = `The core ELPS language package. Provides fundamental data types,
		control flow, function and macro definition, package management,
		error handling, collections, I/O, and the type system.`
	// Room for every default definition and the typedef, so registration
	// does not grow lisp's tables one doubling at a time.
	env.Runtime.Package.reserve(len(langMacros) + len(userMacros) + len(langSpecialOps) +
		len(userSpecialOps) + len(langBuiltins) + len(userBuiltins) + 1)
	env.AddMacros(true)
	env.AddSpecialOps(true)
	env.AddBuiltins(true)
	rc := InitializeTypedef(env)
	if rc.IsError() {
		return rc
	}
	// All default and host-registered core macros, operators, builtins, and
	// the metatype are installed. Seal Lisp writes before running user code;
	// Go registration APIs and other packages remain mutable.
	env.Runtime.Package.seal = langSeal
	env.Runtime.Registry.DefinePackage(DefaultUserPackage)
	env.Runtime.Registry.packages[DefaultUserPackage].Doc = "The default user package for application code."
	rc = env.InPackage(Symbol(DefaultUserPackage))
	if rc.IsError() {
		return rc
	}
	for _, fn := range config {
		lerr := fn(env)
		if lerr.IsError() {
			return lerr
		}
	}
	return env.UsePackage(Symbol(env.Runtime.Registry.Lang))
}

// InitializeTypedef injects the meta-typedef object so `new` and `deftype` can
// be used to create user-defined types.  The name of the injected typedef
// object is not exported and it should not be handled without abstraction in
// general because user error can break the type system.
//
// InitializeTypedef is a step inside InitializeUserEnv, not an alternative to
// it.  It requires an environment that InitializeUserEnv has already
// established: it reads env.Runtime.Package.Name, and it writes the typedef
// into the registry package named by env.Runtime.Registry.Lang.
// StandardRuntime leaves Runtime.Package nil and Registry.Lang "" (and
// Packages[""] is a nil *Package), so on a bare environment --
// lisp.InitializeTypedef(lisp.NewEnv(nil)) -- this panics on the first of
// those two before doing anything.
//
// The panics stay: under lisp/ a panic means a bug in the interpreter, or in
// code that had no business calling this (issue #361).  Embedders establish a
// top-level environment with InitializeUserEnv, which calls this itself; there
// is no initialization order in which an embedder calls it directly.  See
// issue #433.
//
// See LEnv.TaggedValue for more information about creating tagged-values.
func InitializeTypedef(env *LEnv) *LVal {
	// This callback lives inside the metatype, not a package registration.
	// Declare its empty capture graph so hosts need not approve arbitrary
	// nested callbacks merely to admit the core type system (#622).
	ctor := newCapturedBuiltin(CapturedFun{
		Package: env.Runtime.Package.Name,
		// A runtime has one metatype, so its constructor needs no number,
		// and errors from (new lisp:typedef ...) name what was called.
		FID:     "typedef",
		Formals: Formals("name", "ctor"),
		Eval: func(env *LEnv, args, _ *LVal) *LVal {
			sym := args.Cells[0]
			ctor := args.Cells[1]
			if sym.Type != LSymbol {
				return env.Errorf("first argument is not a symbol: %v", GetType(sym))
			}
			if ctor.Type != LFun {
				return env.Errorf("second argument is not a function: %v", GetType(ctor))
			}
			if ctor.IsSpecialFun() {
				return env.Errorf("second argument is not a regular function")
			}
			return Cells{sym, ctor}.List()
		},
	})
	if ctor.IsError() {
		return ctor
	}
	// Create a typedef for the typedef type that will use ctor to create new
	// typedefs. Pretty simple, really. *brain explosion*
	pkg := env.Runtime.Registry.Lang
	fqname := Symbol(pkg + ":typedef")
	typedef := env.TaggedValue(fqname, Cells{fqname, ctor}.List())
	if typedef.IsError() {
		return typedef
	}
	env.Runtime.Registry.packages[pkg].Put(Symbol("typedef"), typedef)
	return Nil()
}

// LEnv is a lisp environment.
//
// The binding state (scope), the lexical chain (parent) and the evaluator's
// current location (loc) are unexported — the issue #382 close applied one
// layer up from LVal.  `env.scope[sym] = v` used to let any holder of an
// *LEnv rebind a symbol in a live environment — including a closure's
// captured environment, shared by every function value that closed over it
// — without going through Put, invisible to the runtime seal and to
// elpsvet; `env.loc = loc` aliased a caller's mutable location into every
// error and stack frame the evaluator stamped afterwards (the #362 aliasing
// class).  Reads are mediated by Bindings, NumBindings, Parent and Source;
// the writes are kernel-only.
//
// There used to be a fourth unexported field, `funName map[string]string`,
// marked for removal in elps2.  It was dead the whole time: no site
// in the repository ever wrote or read it, so every environment ever
// created — one per function call, plus one per let/labels/dotimes scope —
// allocated an empty map that nothing could observe, and Fork rebuilt one
// per environment on top of that.  It is gone (issue #440 follow-up); the
// live name lookup is Package.funNames, reached through GetFunName.
//
// Field order is layout-sensitive: the pointer-bearing fields lead so the GC
// scan extent stops at 56 bytes, at the scope's bindings pointer. Keep scope
// last among them (its length and capacity are scalars) and the other
// scalars (ID and scopeHint) trailing.
type LEnv struct {
	loc       *token.Location
	parent    *LEnv
	Runtime   *Runtime
	evalCtx   context.Context // transient: set by call() at builtin boundary
	scope     scopeTable      // empty (allocates nothing) until the first successful Put
	ID        uint
	scopeHint int // bindings to make room for when the scope is first allocated
}

// Parent returns env's lexically enclosing environment, or nil when env is a
// root environment.  The chain is read-only through this accessor: the field
// went unexported in issue #382 because re-parenting a live environment
// silently re-scopes every closure that captured it.
//
// Parent is nil-receiver safe.
func (env *LEnv) Parent() *LEnv {
	if env == nil {
		return nil
	}
	return env.parent
}

// Bindings iterates the symbol bindings in env's immediate scope; parent
// scopes are not included (walk Parent for those).  Iteration order is
// unspecified.
//
// Bindings is the read half of the scope table, which went unexported (as a
// map) in issue #382: enumerating an environment is a legitimate need (the debugger's
// variable panes), while the write that came free with an exported map —
// rebinding a symbol in an environment the writer does not own — is not.
// Use Put or PutGlobal to bind.
//
// Binding into env while iterating (Put inside the loop) is unspecified: the
// loop may or may not see the new binding or an updated value.
//
// Bindings is nil-receiver safe: a nil LEnv yields nothing.
func (env *LEnv) Bindings() iter.Seq2[string, *LVal] {
	return func(yield func(string, *LVal) bool) {
		if env == nil {
			return
		}
		env.scope.each(yield)
	}
}

// NumBindings returns the number of symbols bound in env's immediate scope.
//
// NumBindings is nil-receiver safe.
func (env *LEnv) NumBindings() int {
	if env == nil {
		return 0
	}
	return env.scope.len()
}

// Source returns a copy of the location the evaluator is currently stamping
// onto values produced in env, or nil when it has none.  The location is
// copied because the evaluator rebinds and mutates its own (issue #382,
// closing the #362 aliasing class at the environment level): a caller
// holding the pointer would watch it change under evaluation.
//
// Source is nil-receiver safe.
func (env *LEnv) Source() *token.Location {
	if env == nil {
		return nil
	}
	return env.loc.Copy()
}

// Context returns the context.Context currently associated with this
// environment.  If no context has been set, context.Background() is returned.
func (env *LEnv) Context() context.Context {
	if env.evalCtx != nil {
		return env.evalCtx
	}
	return context.Background()
}

// NewEnvRuntime initializes a new LEnv, like NewEnv, but it explicitly
// specifies the runtime to use.  NewEnvRuntime is only suitable for creating
// root LEnv object, so it does not take a parent argument.  When rt is nil
// StandardRuntime() called to create a new Runtime for the returned LEnv.  It
// is an error to use the same runtime object in multiple calls to
// NewEnvRuntime if the two envs are not in the same tree and doing so will
// have unspecified results.
func NewEnvRuntime(rt *Runtime) *LEnv {
	if rt == nil {
		rt = StandardRuntime()
	}
	bindRegistryRuntime(rt)
	env := &LEnv{
		ID:      rt.GenEnvID(),
		Runtime: rt,
	}
	return env
}

// NewEnv returns initializes and returns a new LEnv.
func NewEnv(parent *LEnv) *LEnv {
	return newEnvN(parent, 0)
}

// newEnvN creates a child LEnv whose scope is pre-sized to hold n bindings:
// allocated together with the LEnv for n <= 4, otherwise on the first
// successful Put. Callers that know the number of bindings up front (let,
// let*, dotimes, etc.) avoid any growth by passing the exact count.
func newEnvN(parent *LEnv, n int) *LEnv {
	var runtime *Runtime
	var loc *token.Location
	var evalCtx context.Context
	if parent != nil {
		runtime = parent.Runtime
		loc = parent.loc
		evalCtx = parent.evalCtx
	} else {
		runtime = StandardRuntime()
	}
	env := allocEnvScope(n)
	env.ID = runtime.GenEnvID()
	env.loc = loc //elps:aliases the child env's Loc register deliberately aliases the parent's current location: LEnv is runtime-internal state, both registers are rebound on every eval step, and no consumer-facing value is built from this pointer
	env.scopeHint = n
	env.parent = parent
	env.Runtime = runtime
	env.evalCtx = evalCtx
	return env
}

// GenSym returns a runtime-counter symbol named genNNNNNNNN. Its name can
// collide with user symbols and depends on runtime history. Go macros should
// use NewGenSyms for deterministic temporary bindings in a reserved namespace.
func (env *LEnv) GenSym() *LVal {
	return Symbol(env.Runtime.GenSym())
}

func (env *LEnv) DefinePackage(name *LVal) *LVal {
	if name.Type != LSymbol && name.Type != LString {
		return env.Errorf("argument cannot be converted to string: %v", name.Type)
	}
	env.Runtime.Registry.DefinePackage(name.Str)
	return Nil()
}

// SetPackageDoc sets the documentation string for the current package.
func (env *LEnv) SetPackageDoc(doc string) {
	env.Runtime.Package.Doc = doc
}

// SetSymbolDoc sets the documentation string for a symbol in the current package.
func (env *LEnv) SetSymbolDoc(name, doc string) {
	env.Runtime.Package.setSymbolDoc(name, doc)
}

func (env *LEnv) InPackage(name *LVal) *LVal {
	if name.Type != LSymbol && name.Type != LString {
		return env.Errorf("argument cannot be converted to string: %v", name.Type)
	}
	pkg := env.Runtime.Registry.packages[name.Str]
	if pkg == nil {
		return env.Errorf("unknown package: %v", name.Str)
	}
	env.Runtime.Package = pkg
	return Nil()
}

func (env *LEnv) UsePackage(name *LVal) *LVal {
	if name.Type != LSymbol && name.Type != LString {
		return env.Errorf("argument cannot be converted to string: %v", name.Type)
	}
	pkg := env.Runtime.Registry.packages[name.Str]
	if pkg == nil {
		return env.Errorf("unknown package: %v", name.Str)
	}
	dst := env.Runtime.Package
	// A fresh package importing a whole package (every in-package package
	// imports lisp) gets its tables sized once instead of grown.
	dst.reserve(pkg.NumExternals())
	for sym := range pkg.externalNames() {
		if sym == TrueSymbol || sym == FalseSymbol {
			// Exporting a boolean constant was always a no-op: pkg.Get
			// resolved the constant to itself and Put refused the rebind
			// (its error was ignored).  Skipping keeps that behavior
			// without consulting the symbol table.
			continue
		}
		v, ok := pkg.Symbol(sym)
		if !ok {
			return env.Errorf("package %s: exported symbol is unbound: %s", pkg.Name, sym)
		}
		// putName, not Put: the hot import loop binds hundreds of names per
		// environment, and the two Symbol header allocations per name (one
		// for the probe, one for the store) were pure key packaging.  The
		// constant-rebind check Put performs is the guard above.
		dst.putName(sym, v)
	}
	return Nil()
}

// LoadString loads and evaluates expressions from a string.
//
// Deprecated: Use LoadStringContext for cancellation and timeout support.
func (env *LEnv) LoadString(name, exprs string) *LVal {
	return env.Load(name, strings.NewReader(exprs))
}

// LoadFile attempts to use env.Runtime.Library to read a lisp source file and
// evaluate expressions it contains.  Any error encountered will prevent
// execution of loaded source and be returned.  After evaluating expressions
// the current package is restored to the current package at the time Load was
// called, in case loaded source made calls to "in-package".  If
// env.Runtime.Reader has not been set then an error will be returned by Load.
//
// Deprecated: Use LoadFileContext for cancellation and timeout support.
func (env *LEnv) LoadFile(loc string) *LVal {
	exprs, lerr := env.readFile(loc)
	if lerr != nil {
		return lerr
	}
	return env.loadProgram(env.evalCtx, exprs)
}

// readFile reads the source file loc from env.Runtime.Library, for LoadFile
// and the Lisp function load-file.
func (env *LEnv) readFile(loc string) ([]*LVal, *LVal) {
	if env.Runtime.Library == nil {
		return nil, env.Errorf("no source library in environment runtime")
	}
	source, lerr := env.readLibrarySource(env.Runtime.sourceContext(), loc)
	if lerr != nil {
		return nil, lerr
	}
	return env.readLocation(source.name, source.path, bytes.NewReader(source.src))
}

// Load reads LVals from r and evaluates them as if in a progn.  The value
// returned by the last evaluated LVal will be retured.  After evaluating
// expressions the current package is restored to the current package at the
// time Load was called, in case loaded source made calls to "in-package".
// If env.Runtime.Reader has not been set then an error will be returned by Load.
//
// Deprecated: Use LoadContext for cancellation and timeout support.
func (env *LEnv) Load(name string, r io.Reader) *LVal {
	exprs, lerr := env.read(name, r)
	if lerr != nil {
		return lerr
	}
	return env.loadProgram(env.evalCtx, exprs)
}

// read reads the source named name from r, for Load, LoadContext and the
// Lisp functions load-string and load-bytes.
func (env *LEnv) read(name string, r io.Reader) ([]*LVal, *LVal) {
	if env.Runtime.Reader == nil {
		return nil, env.Errorf("no reader for environment runtime")
	}
	reader := env.Runtime.Reader
	exprs, err := env.readCached(name, "", cachedRead{byLoc: false, r: r}, func(rd io.Reader) ([]*LVal, error) {
		return env.readSource(reader, name, rd)
	})
	if err != nil {
		return nil, env.sourceReadError(err)
	}
	return exprs, nil
}

// LoadLocation attempts to use env.Runtime.Library to read a lisp source file,
// specifying its name and location explicity, and evaluate the expressions it
// contains.  Because the name and location of the stream are specfied
// explicitly LoadLocation does not depend explicity on an env.Runtime.Library
// implementation.
// Any error encountered will prevent execution of loaded source and
// be returned.  After evaluating expressions the current package is restored
// to the current package at the time Load was called, in case loaded source
// made calls to "in-package".  If env.Runtime.Reader has not been set then
// an error will be returned by Load.
//
// Deprecated: Use LoadLocationContext for cancellation and timeout support.
func (env *LEnv) LoadLocation(name string, loc string, r io.Reader) *LVal {
	exprs, lerr := env.readLocation(name, loc, r)
	if lerr != nil {
		return lerr
	}
	return env.loadProgram(env.evalCtx, exprs)
}

// readLocation reads the source named name at loc from r, for LoadLocation
// and its Context form.  A reader that is not a LocationReader reads it as
// read does, under the name loc.
func (env *LEnv) readLocation(name, loc string, r io.Reader) ([]*LVal, *LVal) {
	if env.Runtime.Reader == nil {
		return nil, env.Errorf("no reader for environment runtime")
	}
	reader, ok := env.Runtime.Reader.(LocationReader)
	if !ok {
		return env.read(loc, r)
	}
	exprs, err := env.readCached(name, loc, cachedRead{byLoc: true, r: r}, func(rd io.Reader) ([]*LVal, error) {
		return env.readSourceLocation(reader, name, loc, rd)
	})
	if err != nil {
		return nil, env.sourceReadError(err)
	}
	return exprs, nil
}

// loadProgram evaluates exprs as the program's load, the funnel for every
// exported Load* entry point: Runtime.Loading reports the load until it
// returns, also on an error or a panic.  The Lisp functions load-file,
// load-string and load-bytes call loadLisp instead, so the code they load
// runs in their caller's state: at load, or after it.
func (env *LEnv) loadProgram(ctx context.Context, exprs []*LVal) *LVal {
	env.Runtime.loadDepth++
	defer func() { env.Runtime.loadDepth-- }()
	return env.load(ctx, exprs)
}

// loadLisp evaluates the exprs that load-file, load-string or load-bytes
// read, or returns the error lerr of the read.  It leaves Runtime.Loading
// as its caller has it.
func (env *LEnv) loadLisp(exprs []*LVal, lerr *LVal) *LVal {
	if lerr != nil {
		return lerr
	}
	return env.load(env.evalCtx, exprs)
}

func (env *LEnv) load(ctx context.Context, exprs []*LVal) *LVal {
	if len(exprs) == 0 {
		return Nil()
	}
	// Treat the whole load as one top-level evaluation so the step budget
	// covers all of its forms rather than refilling per form.
	defer env.Runtime.beginEval()()

	// Remember the current package and restore it for the caller after
	// evaluation completes.
	currPkg := env.Runtime.Package
	defer func() {
		// This should be fine as packages can't be deleted.  The runtime
		// registry should definitely still contain currPkg.
		env.Runtime.Package = currPkg
	}()

	ret := Nil()
	for _, expr := range exprs {
		ret = env.eval(ctx, expr)
		if ret.IsError() {
			break
		}
	}
	// Checked builds re-verify this load's sealed parse against its
	// seal-time fingerprint, on the error path too — an evaluation error
	// does not excuse corrupting the shared tree.  A no-op in production
	// builds; see lisp/seal_check_elpscheck.go.
	verifySealedLoadRoots(exprs)
	return ret
}

// Get takes an LSymbol k and returns the LVal it is bound to in env.
//
// For a function the result MAY BE THE STORED BINDING ITSELF, not a
// private copy: callers must treat it as read-only.  Only when the binding
// does not already carry the looked-up name does Get hand back a FunRef
// header copy stamped with it.
func (env *LEnv) Get(k *LVal) *LVal {
	v := env.get(k)
	if v.Type == LFun {
		// The FunRef copy exists to stamp the name the programmer used
		// into LVal.Str.  That name is GetFunName's FALLBACK: a function
		// defined by defun or bound at top level by set is named through
		// the package's funNames table (putName overwrites it on every
		// rebind, so an alias (set 'g f) renames f globally), and Str is
		// consulted only for functions funNames never saw -- lambdas bound
		// locally by flet, labels and macrolet, which report the local
		// name in error messages and stack traces through this stamp.
		//
		// When the binding already carries the exact spelling there is
		// nothing to stamp, and the copy would be a 96-byte allocation
		// producing a byte-identical header.  Skipping it matters because
		// this runs once per evaluated s-expression (the head symbol),
		// which makes it one of the interpreter's highest-frequency
		// allocations.  Definitions stamp their own name at creation:
		// defun/defmacro on the lambda they freshly allocate, and
		// AddBuiltins/AddSpecialOps/AddMacros in registrationFunValue.
		// Functions built any other way (FunInPackage, env.builtin, a
		// lambda, an embedder's Put) have Str == "" and keep the copy
		// path, as does an alias; both still report their local name.
		if v.Str == k.Str {
			return v
		}
		v = FunRef(k, v)
	}
	return v
}

// GetFun returns a function referenced by the given LVal.  If fun is already
// an LFun, then fun is returned.  If fun is a symbol then GetFun looks for a
// function bound to the symbol.  If fun does not reference a symbol then an
// error is returned.
//
// GetFun is a suitable for backing an implementation of functional programing
// constructs, like funcall, map, reduce, etc.
func (env *LEnv) GetFun(fun *LVal) *LVal {
	if fun.Type == LSymbol {
		f := env.Get(fun)
		if f.IsError() {
			return f
		}
		if f.Type != LFun {
			return env.Errorf("symbol %s not bound to a function: %v", fun, f.Type)
		}
		return f
	} else if fun.Type != LFun {
		return env.Errorf("first argument is not a function: %v", fun.Type)
	}
	return fun
}

// GetFunGlobal is like GetFun but only accesses the global package environment.
func (env *LEnv) GetFunGlobal(fun *LVal) *LVal {
	if fun.Type == LSymbol {
		f := env.GetGlobal(fun)
		if f.IsError() {
			return f
		}
		if f.Type != LFun {
			return env.Errorf("symbol %s not bound to a function: %v", fun, f.Type)
		}
		return f
	} else if fun.Type != LFun {
		return env.Errorf("first argument is not a function: %v", fun.Type)
	}
	return fun
}

func (env *LEnv) get(k *LVal) *LVal {
	if k.Type != LSymbol {
		return Nil()
	}
	// Return pre-allocated singletons for true/false instead of
	// allocating a fresh Symbol on every boolean lookup.
	if k.Str == TrueSymbol {
		return singletonTrue
	}
	if k.Str == FalseSymbol {
		return singletonFalse
	}
	if k.Str == lambdalist.Blank {
		return env.errBlankRead(k)
	}
	if colonIdx := strings.IndexByte(k.Str, ':'); colonIdx >= 0 {
		return env.getQualified(k, colonIdx)
	}
	// Keep unqualified reads in this frame. Even a cached global must
	// check for a local binding that shadows it on every evaluation.
	for {
		if v, ok := env.scope.get(k.Str); ok {
			return v
		}
		if env.parent == nil {
			return env.packageGet(k)
		}
		env = env.parent
	}
}

// errBlankRead is the error a read of the blank name _ returns.  As with
// Go's blank identifier, _ is never bound lexically (Put discards it) and
// reading it is an error.  A lambda list may repeat _, as in
// (lambda (_ _ id) id), and a program must not depend on which argument it
// would have held.  The check comes before any lookup, so a package binding
// of _, made by (set '_ v) or by an embedder, cannot be read either.
func (env *LEnv) errBlankRead(k *LVal) *LVal {
	lerr := Errorf("cannot use _ as value: _ binds nothing; give the argument or variable a name to read it")
	lerr.setPlainLoc(k.loc().Copy())
	if err := env.ErrorAssociate(lerr); err != nil {
		return err
	}
	return lerr
}

func (env *LEnv) getQualified(k *LVal, colonIdx int) *LVal {
	if colonIdx == 0 {
		// keyword like :foo
		return k
	}
	ns := k.Str[:colonIdx]
	name := k.Str[colonIdx+1:]
	if strings.IndexByte(name, ':') >= 0 {
		lerr := Errorf("illegal symbol: %q", k.Str)
		if err := env.ErrorAssociate(lerr); err != nil {
			return err
		}
		return lerr
	}
	if name == lambdalist.Blank {
		return env.errBlankRead(k)
	}
	pkg := env.Runtime.Registry.packages[ns]
	if pkg == nil {
		return env.Errorf("unknown package: %q", ns)
	}
	lerr := pkg.getName(name)
	if lerr.IsError() {
		if err := env.ErrorAssociate(lerr); err != nil {
			return err
		}
	}
	return lerr
}

// packageGet looks k up in the current package.  A sealed symbol in a package
// with a template base goes through the VM's slot cache (symslot.go), which
// returns what Package.get returns without hashing the name again.
func (env *LEnv) packageGet(k *LVal) *LVal {
	var lerr *LVal
	rt := env.Runtime
	pkg := rt.Package
	if pkg.base == nil || !k.sealed {
		lerr = pkg.get(k)
	} else if rt.symSlots == nil {
		lerr = rt.packageSlotMiss(pkg, k, nil)
	} else if e := rt.symSlots.entry(k); e.sym != k || e.base != pkg.base {
		lerr = rt.packageSlotMiss(pkg, k, e)
	} else {
		lerr = pkg.baseValue(e.slot).resolve()
		checkSymSlot(pkg, k, lerr)
	}
	if lerr.IsError() {
		if err := env.ErrorAssociate(lerr); err != nil {
			return err
		}
	}
	return lerr
}

// GetFunName returns the function name (if any) known to be bound to the given
// function. If the function's FID is bound in its package then the global name
// of the function is returned.  When the function is bound within a local
// scope then the local name used to reference the function (if any) is
// returned.
//
// Safety: the error path in this function is cosmetic-only and does not mask
// data corruption.  Every caller (MacroCall, SpecialOpCall, funCall, call,
// profiler) has already verified that f.Type == LFun before reaching here, so
// pkgFunName should never fail.  The fallback to f.Str only affects the
// human-readable name shown in error messages and stack traces — it cannot
// influence evaluation, binding, or control flow.  We log at BUG level so the
// issue is visible in diagnostics without changing the return type to an error
// that every caller would have to handle for an unreachable code path.
func (env *LEnv) GetFunName(f *LVal) string {
	name, err := env.pkgFunName(f)
	if err != nil {
		log.Printf("BUG: GetFunName: %v", err)
		return f.Str
	}
	if name != "" {
		return name
	}
	return f.Str
}

func (env *LEnv) pkgFunName(f *LVal) (string, error) {
	if f.Type != LFun {
		return "", fmt.Errorf("not a function: %v", f.Type)
	}
	fd := f.funData()
	if fd.shared && sharedFunRenamed.Load() {
		// A shared funData's name is the one it was published with; a
		// binding in this VM since then recorded its name in the defining
		// package instead (Package.setFunName).
		if pkg := env.Runtime.Registry.packages[f.Package()]; pkg != nil {
			if name, ok := pkg.sharedFunNames[fd]; ok {
				return name, nil
			}
		}
	}
	if name := fd.name; name != "" {
		return name, nil
	}
	pkgname := f.Package()
	if pkgname == "" {
		return "", fmt.Errorf("unknown package for function %s", f.FID())
	}
	pkg := env.Runtime.Registry.packages[pkgname]
	if pkg == nil {
		return "", fmt.Errorf("package not found: %q", pkgname)
	}
	return pkg.GetFunName(f.FID()), nil
}

// Put takes an LSymbol k and binds it to v in env.  If k is already bound to a
// value the binding is updated so that k is bound to v.
// It only writes the lexical scope, never package bindings, so Lisp callers
// may use it even when the current package is sealed.
func (env *LEnv) Put(k, v *LVal) *LVal {
	// Qualified names are retained verbatim for compatibility, but Get
	// resolves them in a package, not this lexical scope; see docs/lang.md#scope.
	// Ownership check (elpscheck builds only; no-op otherwise): a binding
	// is the durable way a value enters a runtime, so both the key and the
	// value are adopted/asserted here.
	checkOwnership(env.Runtime, k)
	checkOwnership(env.Runtime, v)
	if k.Type != LSymbol {
		return env.Errorf("key is not a symbol: %v", k.Type)
	}
	// WithLegacyKeywordFormals (issue #686) restores v1.61's lexical keyword
	// bindings; package bindings of keywords stay refused (PutGlobal).
	if isKeyword(k.Str) && (env.Runtime == nil || !env.Runtime.LegacyKeywordFormals) {
		return env.Errorf("value cannot be assigned to a keyword: %s", k.Str)
	}
	if k.Str == TrueSymbol || k.Str == FalseSymbol {
		return env.Errorf("cannot rebind constant: %v", k.Str)
	}
	if k.Str == lambdalist.Blank {
		// The blank name binds nothing (see errBlankRead): a repeated _
		// formal, a let binding of _ and a dotimes over _ all discard the
		// value, as Go's _ does.
		return Nil()
	}
	env.scope.put(k.Str, v, env.scopeHint)
	return Nil()
}

// Update updates the binding of k to v within the scope of env.  Update can
// update either lexical or global bindings.  An unqualified k is resolved in
// env, an enclosing LEnv, then the current package; a package-qualified k
// (pkg:name) is resolved in package pkg only, bypassing lexical bindings.  If
// k is not bound there an error condition is signaled.  This is a trusted Go
// API that, like PutGlobal, bypasses the core package seal -- including for a
// qualified lisp:name; Lisp-facing writers must use UpdateFromLisp.
func (env *LEnv) Update(k, v *LVal) *LVal {
	if k.Type != LSymbol {
		return env.Errorf("key is not a symbol: %v", k.Type)
	}
	if k.Str == TrueSymbol || k.Str == FalseSymbol {
		return env.Errorf("cannot rebind constant: %v", k.Str)
	}
	return env.update(k, v, false)
}

// UpdateFromLisp updates an existing binding with the core package seal
// enforced. Use this for assignments with names controlled by Lisp code.
func (env *LEnv) UpdateFromLisp(k, v *LVal) *LVal {
	if k.Type != LSymbol {
		return env.Errorf("key is not a symbol: %v", k.Type)
	}
	if k.Str == TrueSymbol || k.Str == FalseSymbol {
		return env.Errorf("cannot rebind constant: %v", k.Str)
	}
	return env.update(k, v, true)
}

// update resolves k the way a reader would: the lexical chain first, then the
// current (or explicitly qualified) package.  The core package's seal belongs
// to the package branch alone -- a lexical binding is owned by the let, lambda
// or handler frame that introduced it, so writing to it cannot reach a sealed
// namespace even when the name shadows a core symbol.  fromLisp says whether
// the name came from Lisp source; a trusted Go caller (Update) writes through
// the seal, as the registration APIs do.
//
// A package-qualified name (pkg:name) bypasses the lexical chain, exactly as
// reading it does (see docs/lang.md#scope): a local declared with a qualified
// spelling is kept only for compatibility and is never visible through that
// name, so set! must not silently write it either.  The qualified branch
// mirrors PutGlobal -- same seal check, same package resolution, same errors
// -- and differs only in refusing to create a binding.  Keywords (a leading
// colon) are not qualified names and keep the lexical path, which the legacy
// keyword-formals mode relies on (issue #686).
func (env *LEnv) update(k, v *LVal, fromLisp bool) *LVal {
	if k.Str == lambdalist.Blank {
		// (set! _ v) discards v, as Go's `_ = v` does: _ is never bound
		// (see errBlankRead), so there is nothing to update.
		return Nil()
	}
	if i := strings.IndexByte(k.Str, ':'); i > 0 {
		return env.updateQualified(k, v, fromLisp)
	}
	for {
		if env.scope.update(k.Str, v) {
			return Nil()
		}
		if env.parent == nil {
			if fromLisp {
				if err := env.checkLispPackageBinding(k.Str, true); err != nil {
					return err
				}
			}
			lerr := env.Runtime.Package.Update(k, v)
			if lerr.IsError() {
				if err := env.ErrorAssociate(lerr); err != nil {
					return err
				}
				return lerr
			}
			return Nil()
		}
		env = env.parent
	}
}

// updateQualified is update's branch for a pkg:name key.  It resolves pkg in
// the registry the way GetGlobal and PutGlobal do and rebinds name there,
// without consulting the lexical chain or the current package.  Like set,
// it does not consult pkg's export list: qualified access reaches every
// symbol of a package (docs/lang.md, "Packages").
func (env *LEnv) updateQualified(k, v *LVal, fromLisp bool) *LVal {
	// A package binding is a durable write, as in PutGlobal (no-op outside
	// elpscheck builds).
	checkOwnership(env.Runtime, v)
	if fromLisp {
		// Same check, in the same order, as PutGlobalFromLisp.
		if err := env.checkLispPackageBinding(k.Str, true); err != nil {
			return err
		}
	}
	parts2 := splitSymbolParts(k.Str)
	ns, name, n := parts2.namespace, parts2.name, parts2.parts
	if k.Type != LSymbol || n > 2 {
		// Keep SplitSymbol's error construction and association unchanged.
		pieces := SplitSymbol(k)
		if err := env.ErrorAssociate(pieces); err != nil {
			return err
		}
		return pieces
	}
	pkg := env.Runtime.Registry.packages[ns]
	if pkg == nil {
		return env.Errorf("unknown package: %q", ns)
	}
	if name != TrueSymbol && name != FalseSymbol {
		// Package.Update would name only the local half; report the name
		// as written.
		if _, ok := pkg.Symbol(name); !ok {
			return env.Errorf("symbol not bound: %v (set! only mutates existing bindings; use set to create new ones)", k)
		}
	}
	lerr := pkg.Update(Symbol(name), v)
	if lerr.IsError() {
		if err := env.ErrorAssociate(lerr); err != nil {
			return err
		}
		return lerr
	}
	return Nil()
}

// GetGlobal takes LSymbol k and returns the value it is bound to in the
// current package.
func (env *LEnv) GetGlobal(k *LVal) *LVal {
	parts2 := splitSymbolParts(k.Str)
	ns, name, n := parts2.namespace, parts2.name, parts2.parts
	if k.Type != LSymbol || n > 2 {
		// Keep SplitSymbol's error construction and association unchanged.
		pieces := SplitSymbol(k)
		if err := env.ErrorAssociate(pieces); err != nil {
			return err
		}
		return pieces
	}
	if name == lambdalist.Blank && (n == 1 || ns != "") {
		// funcall, map and the other builtins that take a function
		// designator resolve it here, so '_ cannot reach a package binding
		// of _ either (see errBlankRead).
		return env.errBlankRead(k)
	}
	if n == 2 {
		if ns == "" {
			// keyword
			return k
		}
		pkg := env.Runtime.Registry.packages[ns]
		if pkg == nil {
			return env.Errorf("unknown package: %q", ns)
		}
		lerr := pkg.getName(name)
		if lerr.IsError() {
			if err := env.ErrorAssociate(lerr); err != nil {
				return err
			}
		}
		return lerr
	}
	return env.packageGet(k)
}

// PutGlobalFromLisp binds k to v in the current or explicitly qualified package
// with the core package seal enforced. Builtins accepting Lisp-controlled
// binding names must use this instead of the trusted Go registration API.
func (env *LEnv) PutGlobalFromLisp(k, v *LVal) *LVal {
	if k.Type != LSymbol {
		return env.Errorf("key is not a symbol: %v", k.Type)
	}
	if err := env.checkLispPackageBinding(k.Str, false); err != nil {
		return err
	}
	return env.PutGlobal(k, v)
}

// PutGlobal takes an LSymbol k and binds it to v in the current or explicitly
// qualified package. This trusted Go registration API bypasses the core package
// seal; Lisp-facing writers must use PutGlobalFromLisp.
func (env *LEnv) PutGlobal(k, v *LVal) *LVal {
	// Ownership check (elpscheck builds only; no-op otherwise).  This entry
	// covers the package-scope binding path, including the pkg.Put calls
	// below.  Package.Put itself is not instrumented — a Package has no
	// *Runtime reference to assert against; every evaluator-driven global
	// write funnels through here first.
	checkOwnership(env.Runtime, k)
	checkOwnership(env.Runtime, v)
	parts2 := splitSymbolParts(k.Str)
	ns, name, n := parts2.namespace, parts2.name, parts2.parts
	if k.Type != LSymbol || n > 2 {
		// Keep SplitSymbol's error construction and association unchanged.
		pieces := SplitSymbol(k)
		if err := env.ErrorAssociate(pieces); err != nil {
			return err
		}
		return pieces
	}
	if n == 2 {
		if ns == "" {
			return env.Errorf("value cannot be assigned to a keyword: %s", k.Str)
		}
		pkg := env.Runtime.Registry.packages[ns]
		if pkg == nil {
			return env.Errorf("unknown package: %q", ns)
		}
		lerr := pkg.Put(Symbol(name), v)
		if lerr.IsError() {
			if err := env.ErrorAssociate(lerr); err != nil {
				return err
			}
		}
		return lerr
	}

	lerr := env.Runtime.Package.Put(k, v)
	if lerr.IsError() {
		if err := env.ErrorAssociate(lerr); err != nil {
			return err
		}
		return lerr
	}
	return Nil()
}

// TaggedValue is a low-level function to create a tagged-value and should be
// used with great care and testing.  The first argument must be a symbol and
// is used as the type of the returned tagged-value.  The second argument is
// the value being tagged.
//
// The type of a tagged-value should be a qualified symbol (e.g. 'lisp:mytype).
// Unqualified type names can clash with primitive type symbols (e.g. 'string)
// which can lead to program failures.
func (env *LEnv) TaggedValue(typ *LVal, val *LVal) *LVal {
	if typ.Type != LSymbol {
		return env.Errorf("first argument is not a symbol: %v", GetType(typ))
	}
	return &LVal{
		//elps:aliases deliberate in-runtime alias: a tagged value is constructed and consumed inside the same runtime whose evaluator owns env.loc, and its location is display metadata only — nothing fixes up a tagged value's location after construction
		source: locWord(env.loc),
		Type:   LTaggedVal,
		Str:    typ.Str,
		Cells:  Cells{val},
	}
}

// New takes a typedef along with a list of constructor arguments and returns
// an LTaggedValue containing the result of invoking the typedef's constructor
// with the given arguments.  A typedef is an LTaggedVal itself that wraps a
// list holding the defined type name along with a constructor.
//
// New requires that the system have typedef tagged-values.  That is enabled
// by calling InitializeUserEnv when initializing the top-level environment.
// InitializeTypedef, which InitializeUserEnv calls, is a step inside it and
// not a substitute for it: it panics on an environment InitializeUserEnv has
// not already established.  See its doc comment, and issue #433.
func (env *LEnv) New(typ *LVal, args *LVal) *LVal {
	var result *LVal
	func() {
		defer env.recoverPanic(&result)
		result = env.newUnchecked(typ, args)
	}()
	return result
}

// newUnchecked is New without the panic recovery.
func (env *LEnv) newUnchecked(typ *LVal, args *LVal) *LVal {
	if typ.Type != LTaggedVal {
		return env.Errorf("first argument is not a typedef: %v", GetType(typ))
	}
	if typ.Str != env.Runtime.Registry.Lang+":typedef" {
		return env.Errorf("first argument is not a typedef: %v", GetType(typ))
	}
	if args.Type != LSExpr {
		return env.Errorf("second argument is not a list: %v", GetType(args))
	}
	descriptor, descriptorErr := env.typedefFields(typ)
	tname, ctor, lerr := descriptor.name, descriptor.ctor, descriptorErr
	if lerr != nil {
		return lerr
	}
	v := env.FunCall(ctor, args)
	if v.IsError() {
		return v
	}
	return env.TaggedValue(tname, v)
}

// typedefDescriptor holds a validated type name and constructor.
type typedefDescriptor struct {
	// name is the type name symbol.
	name *LVal
	// ctor is the type constructor.
	ctor *LVal
}

// typedefFields checks the descriptor before indexing or invoking it.
// Lisp can construct a value tagged lisp:typedef with arbitrary user data,
// or mutate an existing descriptor through user-data. The tag alone is not
// proof that the value is a usable type definition (docs/lang.md#user-defined-types).
func (env *LEnv) typedefFields(typ *LVal) (typedefDescriptor, *LVal) {
	var name *LVal
	var ctor *LVal
	if len(typ.Cells) != 1 || typ.Cells[0] == nil || typ.Cells[0].Type != LSExpr || len(typ.Cells[0].Cells) != 2 {
		return typedefDescriptor{name: nil, ctor: nil}, env.Errorf("invalid typedef: expected a name and constructor")
	}
	name, ctor = typ.Cells[0].Cells[0], typ.Cells[0].Cells[1]
	if name == nil || name.Type != LSymbol {
		return typedefDescriptor{name: nil, ctor: nil}, env.Errorf("invalid typedef: name is not a symbol")
	}
	if ctor == nil || ctor.Type != LFun || ctor.IsSpecialFun() {
		return typedefDescriptor{name: nil, ctor: nil}, env.Errorf("invalid typedef: constructor is not a regular function")
	}
	return typedefDescriptor{name: name, ctor: ctor}, nil
}

// Lambda returns a new Lambda with fun.Env and fun.Package set automatically.
//
// This is the one constructor that stores a live environment into a function
// value, and let* relies on that: opLetSeq decides whether an initializer
// could have captured its scope by whether the runtime's closure counter
// moved while the initializer ran (see closuresCreated). A Go builtin or
// debugger hook that retained its env argument and evaluated in it after
// returning would sit outside that contract; nothing in the tree does, and
// any new holder of a live *LEnv must either go through Lambda or count
// itself the same way.
func (env *LEnv) Lambda(formals *LVal, body []*LVal) *LVal {
	return env.lambdaIn(env.Runtime.Package.Name, env.loc, formals, body)
}

// LambdaCode is a lambda's formals and body, validated once by
// NewLambdaCode, for RestoreLambda.  Every lambda restored from one
// LambdaCode shares its cells, as the closures one lambda form makes share
// their formals and body forms: the code is immutable, so nothing is
// copied per lambda.
type LambdaCode struct {
	cells []*LVal
	// legacy is the formal-validation policy the code was validated
	// under (Runtime.LegacyKeywordFormals).
	legacy bool
}

// NewLambdaCode validates a lambda's formals as Lambda does and returns
// its code for RestoreLambda.  It evaluates nothing.  A serializer that
// restores many closures over one body calls it once for that body.
func (env *LEnv) NewLambdaCode(formals *LVal, body []*LVal) (*LambdaCode, error) {
	if lerr := env.validateLambdaFormals(formals); lerr != nil {
		return nil, (*ErrorVal)(lerr)
	}
	cells := make([]*LVal, 0, len(body)+1)
	cells = append(cells, formals)
	cells = append(cells, body...)
	return &LambdaCode{cells: cells, legacy: env.Runtime.LegacyKeywordFormals}, nil
}

// RestoreLambda rebuilds a lambda of package pkg that captures env, from
// code NewLambdaCode validated, and evaluates nothing.  It is how a
// serializer restores a closure: the caller rebuilds the captured frames
// with NewEnv and Put, and pkg names the package the lambda was defined
// in, whose globals its body resolves when it is called.  The lambda
// shares code's cells; it has a fresh FID and no source location.  Code
// validated in a runtime with another LegacyKeywordFormals setting is
// validated again here, so RestoreLambda accepts exactly the formals this
// runtime's lambda accepts.
// RestoreLambda returns an error when no package pkg is registered.
func (env *LEnv) RestoreLambda(pkg string, code *LambdaCode) *LVal {
	if env.Runtime.Registry.Package(pkg) == nil {
		return env.Errorf("unknown package: %q", pkg)
	}
	if code == nil || len(code.cells) == 0 {
		return env.Errorf("no lambda code")
	}
	// Code validated under another formal-validation policy is validated
	// again under this runtime's, as its own lambda would be.
	if code.legacy != env.Runtime.LegacyKeywordFormals {
		if lerr := env.validateLambdaFormals(code.cells[0]); lerr != nil {
			return lerr
		}
	}
	return env.newLambda(pkg, nil, code.cells)
}

// lambdaIn is Lambda for package pkg, located at loc.
func (env *LEnv) lambdaIn(pkg string, loc *token.Location, formals *LVal, body []*LVal) *LVal {
	if lerr := env.validateLambdaFormals(formals); lerr != nil {
		return lerr
	}
	cells := make([]*LVal, 0, len(body)+1)
	cells = append(cells, formals)
	cells = append(cells, body...)
	return env.newLambda(pkg, loc, cells)
}

// validateLambdaFormals checks a lambda's formals, or returns the error.
func (env *LEnv) validateLambdaFormals(formals *LVal) *LVal {
	if lerr := env.validateFormalSymbols(formals); lerr.IsError() {
		return lerr
	}
	formalName := func(i int) string { return formals.Cells[i].Str }
	var message string
	if env.Runtime.LegacyKeywordFormals {
		_, message = lambdalist.ValidateLegacyKeywords(len(formals.Cells), formalName)
	} else {
		_, message = lambdalist.Validate(len(formals.Cells), formalName)
	}
	if message != "" {
		return env.Errorf("%s", message)
	}
	return nil
}

// newLambda builds a lambda over validated cells (formals, then body).
func (env *LEnv) newLambda(pkg string, loc *token.Location, cells []*LVal) *LVal {
	// Every function value that captures an environment is built here, so
	// this counter is how opLetSeq learns that an initializer may have
	// captured the let* scope (see closuresCreated).
	env.Runtime.closures.Add(1)
	var name [24]byte
	copy(name[:], funname.LambdaPrefix)
	fid := strconv.AppendUint(name[:len(funname.LambdaPrefix)], uint64(env.Runtime.GenEnvID()), 10)
	fun := &LVal{
		Type: LFun,
		//elps:aliases deliberate in-runtime alias: a lambda's location is the defining form's parse location, already frozen before evaluation reaches this constructor, and the function value lives inside the same runtime as env.loc
		source: locWord(loc),
		Native: &funData{
			// The function captures its defining environment directly.  A
			// call binds the formals in a fresh child of it (see bind), which
			// is the same scope chain the former per-function child
			// environment produced, minus one LEnv (and its scope map) per
			// definition, per call-site Copy, and per fork remap.  The FID's
			// number is an environment ID, which keeps it unique; no text
			// shows it (see package funname).
			fid: string(fid),
			pkg: pkg,
			env: env,
			//elps:aliases deliberate in-runtime alias: the definition-site snapshot of the environment's location register, the same pointer NewEnv(env) froze into the per-function child environment this replaces, and the function value lives inside the same runtime as env.loc
			loc: loc,
		},
		Cells: cells,
	}
	return fun
}

// validateFormalSymbols is shared by every Lisp function constructor
// (LEnv.Lambda, and so every lambda, defun, defmacro, labels and flet form)
// and by registration of a host-defined function (the Add* methods below,
// through formalSymbolsMessage).  It is NOT called by the binder: formals are
// validated once, where the function value is created or registered, never on
// the calling path.  See the invariant recorded in bind.
func (env *LEnv) validateFormalSymbols(formals *LVal) *LVal {
	if message := formalSymbolsMessage(formals, env.Runtime.LegacyKeywordFormals); message != "" {
		if strings.HasPrefix(message, keywordFormalMessage) {
			message += keywordFormalHint
		}
		return env.Errorf("%s", message)
	}
	return Nil()
}

// formalSymbolsMessage reports what is wrong with a formal argument list, or
// "" when every name in it can be bound.  The message text is the diagnostic
// callers see, whether the list came from a lisp definition form (where
// validateFormalSymbols turns it into an error value) or from a host
// registration (where the Add* methods panic with it): one wording, quoted in
// docs/lang.md and matched by the lambda-list lint check.
// keywordFormalMessage prefixes lambdalist.InvalidName's keyword diagnostic;
// a Lisp definition appends keywordFormalHint to it (issue #686).
const (
	keywordFormalMessage = "function formal argument list contains a keyword: "
	keywordFormalHint    = " (a keyword parameter name is positional and evaluates to itself; use &key for keyword arguments, e.g. (defun f (&key a b) ...); an embedder can restore the pre-v1.62 behavior with lisp.WithLegacyKeywordFormals while migrating)"
)

func formalSymbolsMessage(formals *LVal, legacyKeywords bool) string {
	if formals == nil {
		return "formals is not a list of symbols: <nil>"
	}
	if formals.Type != LSExpr {
		return fmt.Sprintf("formals is not a list of symbols: %v", formals.Type)
	}
	for _, sym := range formals.Cells {
		if sym == nil {
			return "first argument contains a non-symbol: <nil>"
		}
		if sym.Type != LSymbol {
			return fmt.Sprintf("first argument contains a non-symbol: %v", sym.Type)
		}
		// A keyword or a constant is refused by Put when the call binds it,
		// so a function naming one could never be called.  Refusing it at
		// construction reports the mistake where the function is written.
		if legacyKeywords && isKeyword(sym.Str) {
			continue
		}
		if message := lambdalist.InvalidName(sym.Str); message != "" {
			return message
		}
	}
	return ""
}

func (env *LEnv) Terminal(expr *LVal) *LVal {
	return env.Runtime.newTerminalMark(env, expr)
}

func (env *LEnv) root() *LEnv {
	for env.parent != nil {
		env = env.parent
	}
	return env
}

// registrationFormals returns the formals list to install into a function
// value being registered from def-table storage: the SEALED template itself
// when sealing makes sharing safe, a private copy otherwise.
//
// Builtin definitions are commonly stored in package-level tables
// (var builtins = ...) whose Formals() lists are constructed once at Go
// program initialization, so one *LVal per definition is reachable from every
// environment in the process (issue #363).  Two mechanisms make that safe,
// and this function is where they meet:
//
//   - SEALED templates are ALIASED.  sealDefaultFormals (builtins.go), the
//     RegisterDefault* entry points and libutil's constructors mark the
//     tables' own lists sealed at construction, which puts them under the
//     sealed-write mutation guards (lisp/seal.go), the -race seal watchdog,
//     and, in checked builds, the fingerprint verifier (VerifySealedASTs).
//     A sealed list is immutable by contract, so handing the same *LVal to
//     every environment is the same topology lisp-defined functions have
//     always had — their formals are sealed parser output aliased into every
//     closure — and the same one substrate's parse cache ships in
//     production.  The calling convention never writes a formals cell
//     (bind/bindFormalNext read only; see TestSharedFormalsConcurrentCalls,
//     which hammers exactly that from concurrent runtimes), and sharing the
//     sealed list saves ~90KiB and ~220 allocations per LoadLibrary
//     environment against the per-env block copies (BenchmarkEnvInit:
//     -21.1% B/op; issues #379, #514) — live, pointer-dense bytes that
//     every GC cycle otherwise re-scans per environment, which is the
//     distributed timing drag issue #514 traces.
//
//   - UNSEALED formals still get a private copy (formalsCopier,
//     lisp/defformals.go, issue #513).  A third-party LBuiltinDef whose
//     Formals() was never sealed keeps exactly the pre-sharing behavior: each
//     registration carves a private list out of a block sized for the whole
//     call, so no two environments share mutable formals, and a write
//     through one environment's copy cannot be seen from another.  The copy
//     is unsealed — ordinary mutable storage its one owner may write.
//
// The alias condition is sealedShareableFormals, not IsSealed alone: every
// cell the calling convention will read must itself be sealed, so a
// hand-built header that only LOOKS sealed at the root falls back to the
// defensive copy.
func registrationFormals(c *formalsCopier, formals *LVal) *LVal {
	if sealedShareableFormals(formals) {
		return formals
	}
	return c.copy(formals)
}

// sealedShareableFormals reports whether formals is a sealed flat symbol
// list — the shape lisp.Formals builds and SealAST marks — safe to alias
// into every environment.  The per-cell seal check matters: bind() reads the
// cells, so a list whose root inherited a seal over unsealed cells must not
// be shared.  Anything else (including the nil and non-list shapes the
// copier also rejects) takes the copy path, whose own fallbacks handle them.
func sealedShareableFormals(v *LVal) bool {
	if v == nil || v.Type != LSExpr || !v.IsSealed() {
		return false
	}
	for _, cell := range v.Cells {
		if cell == nil || cell.Type != LSymbol || len(cell.Cells) != 0 || !cell.IsSealed() {
			return false
		}
	}
	return true
}

// registrationBound reports whether name is already bound in pkg, returning
// the bound value.  It answers the same question the Add* methods used to ask
// with pkg.Get, at none of Get's per-miss cost: Get constructs an "unbound
// symbol" LError — message formatting and all — for every miss, and on the
// registration path that error was built once per definition per environment
// only to be type-sniffed and dropped (measured at ~26% of env-construction
// allocation objects).  The boolean constants probe as bound-to-themselves,
// exactly as Get resolves them, so registering a definition named "true" or
// "false" still panics as a duplicate rather than silently failing to bind.
func registrationBound(pkg *Package, name string) (*LVal, bool) {
	if name == TrueSymbol || name == FalseSymbol {
		return Symbol(name), true
	}
	return pkg.Symbol(name)
}

// checkRegistrationFormals panics when a definition being registered names a
// formal argument that can never be bound: a keyword, a constant, or a
// non-symbol.  The message is the one a lisp definition form produces for the
// same mistake (formalSymbolsMessage), so docs/lang.md and the lambda-list
// lint check describe registration too.
//
// NOT LISP-REACHABLE (#367): AddBuiltins, AddSpecialOps and AddMacros are
// registration-time Go API an embedder drives, never lisp source, and they
// already panic on a duplicate name.  Failing loudly here is the same
// convention, and it is what moves the check off the calling path: the binder
// no longer re-validates formals on every call (issue #666).
//
// An embedder that prefers an error to a panic has one: elpsutil.PackageLoader
// validates a package's definitions -- these formals included -- and returns a
// lisp error before registering anything.
func checkRegistrationFormals(kind, name string, formals *LVal) {
	if message := formalSymbolsMessage(formals, false); message != "" {
		panic(kind + " " + name + " cannot be registered: " + message)
	}
}

// registrationFunction holds registered function metadata and implementation.
type registrationFunction struct {
	// formals contains the argument symbols.
	formals *LVal
	// fn is the builtin implementation.
	fn LBuiltin
	// fid is the function identifier.
	fid string
	// doc contains the symbol documentation.
	doc string
	// funType is the function kind.
	funType LFunType
	// effect is the definition's effect class (builtinEffect).
	effect Effect
}

// registrationFunValue builds the function value the Add* methods install: a
// fresh LFun header over the (possibly shared, sealed) formals and the
// documentation string.  It is FunInPackage/MacroInPackage/SpecialOpInPackage
// with the docstring placed at construction — the public constructors
// allocate an empty-string docstring cell the Add* methods immediately
// replaced, one dropped allocation per definition per environment.
//
// The value is born carrying its own registered name in Str.  That is the
// name LEnv.Get would otherwise stamp onto a per-lookup copy of the value
// (see Get), so pre-stamping it here lets every unqualified lookup of a
// builtin return the binding itself instead of a copy.  Str is written at
// construction, never onto a value a caller already holds.
//
// The docstring cell is sealed: nothing writes it after registration, and a
// template shares a function's cells only when every one is sealed.  When the
// formals are sealed too (the definition tables in this repository, and every
// elpsutil.Function), a VM forked from a template reads the builtin without
// copying its formals or docstring, as it reads a Lisp function whose body is
// sealed (issue #870).  Unsealed formals are copied (registrationFormals), so
// such a builtin keeps its per-VM cells.  As with a Lisp function's shared
// body, a host must not write a registered builtin's cells in place.
//
// The value is its own registration record (funData.reg, see
// builtinregistry.go), and the caller records it in the runtime's builtin
// registry.
func registrationFunValue(pkgName string, name string, opts registrationFunction) *LVal {
	fid, funType, formals, fn, doc := opts.fid, opts.funType, opts.formals, opts.fn, opts.doc

	docCell := String(doc)
	docCell.sealAST()
	v := &LVal{
		Type:    LFun,
		FunType: funType,
		Str:     name,
		Native: &funData{
			fid:        fid,
			builtin:    fn,
			pkg:        pkgName,
			positional: positionalShape(formals),
			effect:     opts.effect,
		},
		Cells: Cells{formals, docCell},
	}
	v.funData().reg = v
	return v
}

// AddMacros binds the given macros to their names in env.  When called with no
// arguments AddMacros adds the DefaultMacros to env.
//
// A macro's sealed formal argument list is shared with env by reference; an
// unsealed one is copied so environments never share mutable formals.  See
// registrationFormals and issues #363, #379, #514.
//
// CONTRACT FOR A GO MACRO'S EXPANSION.  The value a Go macro returns must
// consist of nodes the macro constructed and its arguments (which it may
// splice in as they are, unevaluated).  It must not embed a lisp value it
// looked up -- an unlocated runtime list reached through Get -- because,
// unless a debugger is attached, macroCall locates a Go macro's expansion IN
// PLACE (locateExpansionTree): every unlocated unsealed syntax node
// reachable from it, other than the arguments and what is under them, gets
// the macro call site as its source location, and a binding among them
// would keep that location for the rest of the process (the issue #582
// shape, closed for lisp macros and for a Go macro's arguments by the
// copy-on-write stamp).  Values -- functions, maps, vectors, bytes, natives
// -- are exempt: they are never written to.  The in-place locate is what
// keeps a Go macro's expansion free of per-node copies; see the warning
// above stampMacroExpansion (lisp/macro.go), "who pays".
func (env *LEnv) AddMacros(external bool, macs ...LBuiltinDef) {
	if len(macs) == 0 {
		macs = DefaultMacros()
	}
	formals := newFormalsCopier(macs)
	pkg := env.Runtime.Package
	registry := &env.Runtime.Registry.builtins
	for _, mac := range macs {
		name := mac.Name()
		// registrationBound replicates the probe pkg.Get used to answer,
		// without Get's per-miss error construction; see its comment.
		exist, bound := registrationBound(pkg, name)
		if bound && !replaceableLateOp(pkg, name, exist) && !exist.IsNil() && !exist.IsError() { // LError is a stored error value, not a binding conflict
			// NOT LISP-REACHABLE (#367): AddMacros is registration-time Go
			// API.  No builtin, operator or macro calls it, so the only way to
			// bind one name twice is an embedder registering it twice.  The
			// embedder-facing half of that story is #351.
			panic(env.formatError("macro already defined: %v (= %v)", []any{name, exist}))
		}
		// Formals() is read ONCE: a definition is free to build its list
		// afresh on every call, and the list that is checked must be the
		// list that is registered.
		macFormals := mac.Formals()
		checkRegistrationFormals("macro", name, macFormals)
		fn := registrationFunValue(pkg.Name, name, registrationFunction{fid: "<builtin-macro ``" + name + "''>", funType: LFunMacro, formals: registrationFormals(&formals, macFormals), fn: mac.Eval, doc: builtinDocstring(mac), effect: builtinEffect(mac)})
		pkg.putName(name, fn)
		registry.register(fn, bound)
		if external {
			pkg.appendExternal(name)
		}
	}
}

// AddSpecialOps binds the given special operators to their names in env.  When
// called with no arguments AddSpecialOps adds the DefaultSpecialOps to env.
//
// An operator's sealed formal argument list is shared with env by reference;
// an unsealed one is copied so environments never share mutable formals.  See
// registrationFormals and issues #363, #379, #514.
func (env *LEnv) AddSpecialOps(external bool, ops ...LBuiltinDef) {
	if len(ops) == 0 {
		ops = DefaultSpecialOps()
	}
	formals := newFormalsCopier(ops)
	pkg := env.Runtime.Package
	registry := &env.Runtime.Registry.builtins
	for _, op := range ops {
		name := op.Name()
		exist, bound := registrationBound(pkg, name)
		if bound && !replaceableLateOp(pkg, name, exist) && !exist.IsNil() && !exist.IsError() { // LError is a stored error value, not a binding conflict
			// NOT LISP-REACHABLE (#367): see AddMacros above -- registration
			// is Go API an embedder drives, never lisp source.
			panic(env.formatError("macro already defined: %v (= %v)", []any{name, exist}))
		}
		// One read of Formals(); see AddMacros.
		opFormals := op.Formals()
		checkRegistrationFormals("special operator", name, opFormals)
		fn := registrationFunValue(pkg.Name, name, registrationFunction{fid: "<special-op ``" + name + "''>", funType: LFunSpecialOp, formals: registrationFormals(&formals, opFormals), fn: op.Eval, doc: builtinDocstring(op), effect: builtinEffect(op)})
		if def, ok := op.(*langBuiltin); ok && !hostDefaults[def] {
			fn.funData().core = true
		}
		if dropsCallList(op) {
			fn.funData().dropsList = true
		}
		pkg.putName(name, fn)
		registry.register(fn, bound)
		if external {
			pkg.appendExternal(name)
		}
	}
}

// AddBuiltins binds the given funs to their names in env.  When called with no
// arguments AddBuiltins adds the DefaultBuiltins to env.
//
// A function's sealed formal argument list is shared with env by reference;
// an unsealed one is copied so environments never share mutable formals.  See
// registrationFormals and issues #363, #379, #514.
func (env *LEnv) AddBuiltins(external bool, funs ...LBuiltinDef) {
	if len(funs) == 0 {
		funs = DefaultBuiltins()
	}
	formals := newFormalsCopier(funs)
	pkg := env.Runtime.Package
	registry := &env.Runtime.Registry.builtins
	for _, f := range funs {
		name := f.Name()
		exist, bound := registrationBound(pkg, name)
		if bound && !replaceableLateOp(pkg, name, exist) && !exist.IsError() { // a stored LError value is overwritten, as pkg.Get's probe allowed
			// NOT LISP-REACHABLE (#367): see AddMacros above -- registration
			// is Go API an embedder drives, never lisp source.
			panic("symbol already defined: " + name)
		}
		// One read of Formals(); see AddMacros.
		funFormals := f.Formals()
		checkRegistrationFormals("builtin", name, funFormals)
		freeKeys, msg := freeKeysOf(f)
		if msg != "" {
			// NOT LISP-REACHABLE (#367): registration is Go API.
			panic(msg)
		}
		v := registrationFunValue(pkg.Name, name, registrationFunction{fid: "<builtin-function ``" + name + "''>", funType: LFunNone, formals: registrationFormals(&formals, funFormals), fn: f.Eval, doc: builtinDocstring(f), effect: builtinEffect(f)})
		if freeKeys != 0 {
			v.funData().freeKeys = freeKeys
		}
		if dropsCallList(f) {
			v.funData().dropsList = true
		}
		pkg.putName(name, v)
		registry.register(v, bound)
		if external {
			pkg.appendExternal(name)
		}
	}
}

// RegisterBuiltins registers funs as builtins of the current package
// without binding their names (luthersystems/elps#907), and returns the
// function values in the order of funs.
//
// It exists for builtins that only Go calls: for example a helper that a Go
// macro's expansion calls.  An expansion may hold the function value itself
// as the head of a call, so the helper needs no name that Lisp can reach.
// Before this, the only registration was a binding (AddBuiltins), so such a
// helper had to stay bound, visible and callable as pkg:name, only so that
// the registry knew it.
//
// A builtin registered here is registered like one AddBuiltins binds, less
// the binding:
//
//   - PackageRegistry.RegisteredBuiltin and RegisteredBuiltinName answer
//     for it, and a template publishes it with every other registered
//     builtin, so a builtin policy approves it by identity (compare the
//     value the policy gets with the value returned here).
//   - Stack frames and GetFunName show its name.
//   - Nothing binds the name: Lisp lookup (qualified or after use-package),
//     lisp:builtin, the export list, elps doc and completion do not see it.
//
// In a VM that a template mints, the function is the VM's own copy of the
// value returned here.  A Go macro that runs in such VMs gets it with
// env.Runtime.Registry.RegisteredBuiltin(pkg, name), never by holding the
// returned value, which belongs to the runtime that registered it.
//
// It panics when the current package binds a name in funs, or when a
// builtin is already registered under it, so a name never means two
// builtins at once.  A later AddBuiltins, AddMacros or AddSpecialOps of the
// name replaces the registration, as a later registration always does.
// Like the other registration functions it is Go API that an embedder
// calls at setup, never Lisp.
func (env *LEnv) RegisterBuiltins(funs ...LBuiltinDef) []*LVal {
	formals := newFormalsCopier(funs)
	pkg := env.Runtime.Package
	registry := &env.Runtime.Registry.builtins
	out := make([]*LVal, 0, len(funs))
	for _, f := range funs {
		name := f.Name()
		if _, bound := registrationBound(pkg, name); bound {
			// NOT LISP-REACHABLE (#367): registration is Go API.
			panic("symbol already defined: " + name)
		}
		if registry.currentRecord(pkg.Name, name) != nil {
			// NOT LISP-REACHABLE (#367): registration is Go API.
			panic("builtin already registered: " + name)
		}
		funFormals := f.Formals()
		checkRegistrationFormals("builtin", name, funFormals)
		freeKeys, msg := freeKeysOf(f)
		if msg != "" {
			// NOT LISP-REACHABLE (#367): registration is Go API.
			panic(msg)
		}
		v := registrationFunValue(pkg.Name, name, registrationFunction{fid: "<builtin-function ``" + name + "''>", funType: LFunNone, formals: registrationFormals(&formals, funFormals), fn: f.Eval, doc: builtinDocstring(f), effect: builtinEffect(f)})
		if freeKeys != 0 {
			v.funData().freeKeys = freeKeys
		}
		if dropsCallList(f) {
			v.funData().dropsList = true
		}
		// putName is what names a bound builtin in a stack frame.  With no
		// binding, the display name is set here; nothing binds the FID, so
		// nothing replaces it.
		v.funData().name = name
		registry.unbound = true
		registry.register(v, false)
		out = append(out, v)
	}
	return out
}

// errorStack snapshots the rendering policy along with the diagnostic frames.
// Only the byte cap is captured: it answers a question a late renderer cannot
// answer for itself (whose runtime produced this?), while a context answers
// one that is already stale by the time the error is rendered.
func (env *LEnv) errorStack() *CallStack {
	stack := env.Runtime.Stack.Copy()
	stack.renderLimit = env.Runtime.MaxAllocBytes()
	return stack
}

// formatError bounds each Lisp operand before fmt can invoke its String method.
// The bound is the diagnostic limit, not MaxAlloc: this text explains a
// failure, and a MaxAlloc small enough to cap collection sizes would otherwise
// leave nothing of the explanation but a truncation marker.
func (env *LEnv) formatError(format string, args []any) string {
	remaining := diagnosticLimit(env.Runtime.MaxAllocBytes())
	copied := false
	for i, arg := range args {
		var v *LVal
		switch arg := arg.(type) {
		case *LVal:
			v = arg
		case *ErrorVal:
			v = (*LVal)(arg)
		}
		if v != nil {
			if !copied {
				args = append([]any(nil), args...)
				copied = true
			}
			s, ok := v.boundedStringContext(remaining, env.evalCtx)
			if !ok {
				s = truncatedRender(s, remaining)
			}
			args[i] = s
			remaining -= len(s)
		}
	}
	// Keep generated condition data intact; diagnostic rendering applies the
	// final cap, independently of the operation that raised the condition.
	return fmt.Sprintf(format, args...)
}

// Error returns an LError value with an error message given by rendering msg.
//
// Error may be called either with an error or with any number of *LVal values.
// It is invalid to pass an error argument with any other values and doing so
// returns a runtime error.
//
// Unlike the exported function, the Error method returns LVal with a copy
// env.Runtime.Stack.
func (env *LEnv) Error(msg ...any) *LVal {
	return env.ErrorCondition("error", msg...)
}

// ErrorCondition returns an LError with the given condition type and an error
// message computed by rendering its arguments. Go errors become string data;
// an error wrapping an *ErrorVal propagates that original condition.
//
// ErrorCondition may be called either with an error or with any number of
// *LVal values.  It is invalid to pass ErrorCondition an error argument with
// any other values; doing so returns a runtime error.
//
// Unlike the exported function, the ErrorCondition method returns an LVal with
// a copy env.Runtime.Stack.
func (env *LEnv) ErrorCondition(condition string, v ...any) *LVal {
	var result *LVal
	func() {
		// Error/As/Unwrap are host hooks, including when a source reader returns
		// an error outside env.eval. Contain faults at this boundary as well.
		defer env.recoverPanic(&result)
		result = env.errorConditionUnchecked(condition, v...)
	}()
	return result
}

// errorConditionUnchecked is ErrorCondition without the panic recovery.
func (env *LEnv) errorConditionUnchecked(condition string, v ...any) *LVal {
	narg := len(v)
	cells := make([]*LVal, 0, len(v))
	for _, v := range v {
		switch v := v.(type) {
		case *LVal:
			cells = append(cells, v)
		case error:
			if narg > 1 {
				return ErrorConditionf("runtime", "invalid error argument: cannot mix error and *LVal arguments")
			}
			lerr := ErrorCondition(condition, v)
			if failure := env.ErrorAssociate(lerr); failure != nil {
				return failure
			}
			return env.notifyError(lerr)
		case string:
			cells = append(cells, String(v))
		default:
			cells = append(cells, Native(v)) //elpsvet:allow-native error-data cell holding a caller's arbitrary condition argument: the kernel only formats condition data, never writes through it, and publication still classifies the value by its dynamic type before any template could share it
		}
	}
	lerr := &LVal{
		Type: LError,
		// Copied, not aliased: the error outlives the evaluator's current
		// location and must not move when env.loc's pointee does.  The
		// evaluator (or a producing parser) may still fix that Location up
		// in place.  Same reasoning as ErrorAssociate below (issue #366).
		// Copy preserves nil, which is the "<native code>" convention.
		source: locWord(env.loc.Copy()),
		Str:    condition,
		Native: env.errorStack(), //elpsvet:allow-native the error's own captured stack, stamped at the capture point: checkDiagnosticPayload (lisp/template.go) refuses to publish any value carrying a CallStack, so an error never reaches a template with this payload
		Cells:  cells,
	}
	return env.notifyError(lerr)
}

// Errorf returns an LError value with a formatted error message.
//
// Unlike the exported function, the Errorf method returns an LVal with a copy
// env.Runtime.Stack.
func (env *LEnv) Errorf(format string, v ...any) *LVal {
	return env.ErrorConditionf("error", format, v...)
}

// ErrorfAt is Errorf located at form: the error carries form's source location
// (when form has one) instead of the evaluator's current location (the macro call).
func (env *LEnv) ErrorfAt(form *LVal, format string, v ...any) *LVal {
	lerr := env.newErrorConditionf("error", format, v...)
	var src *token.Location
	if form != nil {
		src = form.loc()
	}
	if src != nil && src.Pos >= 0 {
		// Copy the form's location for the escaping error, just as Errorf
		// copies env.loc (issues #366 and #431).
		lerr.setPlainLoc(src.Copy()) //elps:mutates sets the location on the fresh error newErrorConditionf allocated above, before notifying any observer
	}
	return env.notifyError(lerr)
}

// ErrorConditionf returns an LError value with the given condition type and a
// a formatted error message rendered using fmt.Sprintf.
//
// Unlike the exported function, the ErrorConditionf method returns an LVal
// with a copy env.Runtime.Stack.
func (env *LEnv) ErrorConditionf(condition string, format string, v ...any) *LVal {
	return env.notifyError(env.newErrorConditionf(condition, format, v...))
}

func (env *LEnv) newErrorConditionf(condition string, format string, v ...any) *LVal {
	lerr := &LVal{
		// Copied, not aliased -- see ErrorCondition and ErrorAssociate
		// (issue #366).
		source: locWord(env.loc.Copy()),
		Type:   LError,
		Str:    condition,
		Native: env.errorStack(), //elpsvet:allow-native the error's own captured stack, stamped at the capture point: checkDiagnosticPayload (lisp/template.go) refuses to publish any value carrying a CallStack, so an error never reaches a template with this payload
		Cells:  Cells{String(env.formatError(format, v))},
	}
	return lerr
}

// notifyError is a host-callback boundary. A broken observer produces a
// marked host fault instead of re-entering itself from panic recovery.
func (env *LEnv) notifyError(lerr *LVal) *LVal {
	var result *LVal
	func() {
		defer env.recoverPanic(&result)
		result = env.notifyErrorUnchecked(lerr)
	}()
	return result
}

// notifyErrorUnchecked is notifyError without the panic recovery.
func (env *LEnv) notifyErrorUnchecked(lerr *LVal) *LVal {
	if d := env.Runtime.Debugger; d != nil && d.IsEnabled() {
		if d.OnError(env, lerr) {
			d.WaitIfPaused(env, lerr)
		}
	}
	return lerr
}

// ErrorAssociate associates the LError value lerr with env's current call
// stack and source location.  ErrorAssociate returns an LError if lerr is
// not an error value (indicating a bug in the caller), or nil on success.
func (env *LEnv) ErrorAssociate(lerr *LVal) *LVal {
	if !lerr.IsError() {
		return env.Errorf("internal error: ErrorAssociate called with non-error: %v", lerr.Type)
	}
	if stack := lerr.CallStack(); stack == nil {
		lerr.SetCallStack(env.errorStack())
	} else if stack.renderLimit == 0 && len(stack.Frames) == 0 && stack.wraps != nil {
		// WrapError gave an error that had no stack one that holds only its
		// context: take this env's frames and keep the context.
		fresh := env.errorStack()
		fresh.wraps = stack.wraps
		lerr.SetCallStack(fresh)
	} else if stack.renderLimit == 0 {
		// Preserve a producer's frames while adding the policy at association.
		stack = stack.Copy()
		stack.renderLimit = env.Runtime.MaxAllocBytes()
		lerr.SetCallStack(stack)
	}
	// This check smells a little funny.  An object's source may be absent
	// (nil — the "<native code>" convention) or carry an invalid position
	// (-1).  When associating an error
	// the env's current location is probably more accurate than native
	// source (or it may also be native source).
	//
	// The location is COPIED rather than aliased (issue #366).  env.loc is a
	// pointer the evaluator keeps rebinding, and it points at an AST node's
	// own location -- which, once the node is SEALED, is storage every
	// environment evaluating that parse shares.  Storing the pointer leaves
	// the raised error and the still-running evaluator holding one Location,
	// so a later in-place write through either retroactively moves the
	// position an already-reported error blames, and the damage surfaces
	// nowhere near the write.  (Values Go constructed carry no location at
	// all now -- see nativeLocation -- so the process-wide singleton issue
	// #362 also named is gone; what remains is the parse tree's own
	// objects.)  Copy preserves nil, so a nil env.loc still yields a nil
	// source and the `source == nil` convention on the line above is
	// unchanged.
	if src := lerr.loc(); src == nil || src.Pos < 0 {
		// setLoc and not a field write: an error value a macro expansion
		// carried can hold a debugger record, which must move with it.
		lerr.setLoc(env.loc.Copy()) //elps:mutates stamps a location onto an in-flight error that had none; the location itself is copied, not aliased
	}
	return nil
}

// checkLimits is the fast-path evaluation limit check.  When neither a
// context nor a step limit is configured (the default), this is two nil/zero
// comparisons (~1-2ns) and returns nil immediately.
func (env *LEnv) checkLimits(ctx context.Context) *LVal {
	r := env.Runtime
	if ctx == nil && r.maxSteps|r.stepBudget == 0 { // both are non-negative: one compare
		return nil
	}
	return env.checkLimitsSlow(ctx)
}

// checkLimitsSlow is the cold-path limit check.  It increments the step
// counter, checks the step limit, and checks the context for cancellation.
//
// The increment saturates: ChargeSteps can legitimately drive the counter
// to math.MaxInt64, and a wrapping increment after that (an error handler
// or cleanup form still evaluating under the exhausted budget) would turn
// the counter negative and silently refill the budget.  See
// Runtime.addStepsToCurrent.
func (env *LEnv) checkLimitsSlow(ctx context.Context) *LVal {
	env.Runtime.addStepsToCurrent(1)
	return env.limitViolation(ctx)
}

// limitViolation reports the first evaluation limit the current step count
// and ctx violate, or nil.  The step limit is checked before the context, so
// a step that both exhausts the budget and observes a cancelled context
// reports the step limit.  checkLimitsSlow and ChargeSteps share it so a
// native charge raises exactly the condition and message the evaluator does.
func (env *LEnv) limitViolation(ctx context.Context) *LVal {
	r := env.Runtime
	if r.stepLimitExceeded() {
		return env.ErrorConditionf(CondStepLimitExceeded,
			"step limit exceeded (%d steps)", r.maxSteps)
	}
	if r.stepBudgetExceeded() {
		return env.ErrorConditionf(CondStepBudgetExceeded,
			"step budget exceeded (%d steps)", r.stepBudget)
	}
	if ctx != nil {
		if err := ctx.Err(); err != nil {
			return env.ErrorConditionf(CondContextCancelled,
				"context cancelled: %v", err)
		}
	}
	return nil
}

// chargeSteps is ChargeSteps as an error value or ().
func (env *LEnv) chargeSteps(n int64) *LVal {
	if n <= 0 {
		if n == 0 {
			return Nil()
		}
		return env.Errorf("negative step charge: %d", n)
	}
	r := env.Runtime
	ctx := env.evalCtx
	if ctx == nil && r.maxSteps|r.stepBudget == 0 { // both are non-negative: one compare
		return Nil()
	}
	r.addStepsToCurrent(n)
	if lerr := env.limitViolation(ctx); lerr != nil {
		return lerr
	}
	return Nil()
}

// ChargeSteps charges n evaluation steps to the current top-level
// evaluation on behalf of Go code, and reports whether the evaluation may
// continue.  It exists for native builtins that do work the interpreter would
// otherwise have counted: the evaluator charges a builtin's call form but
// nothing for the work inside it, so a builtin that replaces a Lisp loop
// costs the same few steps however many elements it visits, which silently
// loosens a WithMaxSteps budget.  Charging per element keeps the budget
// honest; the cost of a unit of work is the host's choice.
//
// ChargeSteps returns nil when the evaluation may continue and the error, a
// *ErrorVal, otherwise, so a builtin returns the error unchanged:
//
//	if err := env.ChargeSteps(1); err != nil {
//		return lisp.Error(err)
//	}
//
// The accounting is the evaluator's own, applied n times at once:
//
//   - When the runtime has neither a step limit nor a context (the default),
//     the evaluator counts nothing, and neither does ChargeSteps: it returns
//     nil without touching Steps or TotalSteps.  The check is a couple of
//     comparisons.
//   - Otherwise Steps (and so TotalSteps) grows by n, saturating at
//     math.MaxInt64 rather than wrapping.  The full n is recorded even when
//     it overruns the budget, just as the evaluator records the step that
//     overruns it.  A count that saturates exceeds every budget, including
//     one of math.MaxInt64.  (LEnv.StepEach records only up to the step
//     that overruns, as n single steps would.)
//   - If the step count now exceeds the WithMaxSteps budget, ChargeSteps
//     returns the same step-limit-exceeded condition (CondStepLimitExceeded)
//     with the same message the evaluator raises, so handler-bind, Go
//     callers and errors.Is see no difference.  Once over budget, every later
//     charge and every later evaluation step in the same top-level
//     evaluation fails the same way.
//   - Otherwise, if the evaluation's context is done, it returns the
//     context-cancelled condition (CondContextCancelled), as the evaluator
//     does between steps.  A long native loop that charges per element is
//     therefore also interruptible by a deadline.
//
// A zero n is a no-op that returns nil and checks nothing.  A negative n is
// a programming error in the builtin: ChargeSteps returns an ordinary error
// and changes no counter, whatever limits are configured, rather than
// refunding steps.
//
// The charge applies to the runtime's current top-level evaluation, which is
// reset (and its count folded into TotalSteps) when the next exported entry
// point is entered from outside an evaluation, or by Runtime.ResetSteps.
// Called outside any evaluation it charges the most recent one's counter,
// which the next evaluation resets.
//
// Like the rest of the evaluator, ChargeSteps is not safe for concurrent use:
// call it only from the goroutine evaluating on env's runtime.  The counters
// live on that Runtime alone, so a VM instantiated from a Template charges
// only its own budget.
//
// ChargeSteps bounds work, not time.  It does not make a builtin that blocks
// inside a single charge responsive to cancellation.
func (env *LEnv) ChargeSteps(n int64) error {
	return errorOf(env.chargeSteps(n))
}

// Eval evaluates v in the context (scope) of env and returns the resulting
// LVal.  Eval does not modify v.
//
// Deprecated: Use EvalContext for cancellation and timeout support.
func (env *LEnv) Eval(v *LVal) *LVal {
	defer env.Runtime.beginEval()()
	return env.eval(env.evalCtx, v)
}

// eval is the core evaluation implementation.  It evaluates v in the context
// (scope) of env using the given context.Context for cancellation/timeout.
//
// eval includes a recover() safety net that converts any Go panic during
// evaluation into an LError, preventing panics from crashing the host process
// when ELPS is embedded.  The deferred recover writes the named result, so
// eval carries a nolint for nonamedreturns.  Keep the defer and the body in
// this one frame.  A func literal around the body, or a separate helper for
// the body, adds Go calls to every evaluation: about 2% more instructions on
// BenchmarkWorkload (luthersystems/elps#818).
//
// eval also carries the evaluator's recursion-depth guard.  Every nested
// evaluation passes through here, so incrementing a counter on entry and
// decrementing it on exit measures the Go stack the evaluator is consuming.
// This is NOT the same quantity as CallStack height: evalSExprCells evaluates
// a call's arguments before any frame is pushed, so nested arguments recurse
// through eval at physical height zero and MaxHeightPhysical never sees them
// (issue #316).  A counter rather than a frame is deliberate -- a frame here
// would corrupt the error messages and stack dumps produced while an argument
// is being evaluated, which is why evalSExprCells pushes none.
//
// NOTE:  eval shouldn't unquote v during evaluation -- a difference between
// Eval and the "eval" builtin function, but it does.  For some reason macros
// won't work without this unquoting.
func (env *LEnv) eval(ctx context.Context, v *LVal) (result *LVal) { //nolint:nonamedreturns // the deferred recover sets the result in this frame (luthersystems/elps#818)
	env.Runtime.evalNesting++
	defer func() {
		env.Runtime.evalNesting--
		if r := recover(); r != nil {
			result = env.panicError(r)
		}
	}()
	// Ownership check (elpscheck builds only; no-op otherwise): eval is the
	// funnel every expression passes through, so the first evaluation of a
	// value adopts it for this Runtime and any later evaluation under a
	// different Runtime panics.  It runs after the deferred recover is
	// installed, so the evalNesting counter stays balanced when the check
	// panics.
	checkOwnership(env.Runtime, v)
	if env.Runtime.evalNestingExceeded() {
		return env.errEvalNestingExceeded()
	}
	macroDepth := 0
eval:
	if lerr := env.checkLimits(ctx); lerr != nil {
		return lerr
	}
	if v.spliced {
		return env.errSplicedExpression()
	}
	env.loc = v.loc()
	if env.loc != nil && env.Runtime.Debugger != nil {
		env.debugOnEvalIfEnabled(ctx, v)
	}
	if v.quoted {
		return v
	}
	switch v.Type {
	case LSymbol:
		return env.evalSymbol(v)
	case LSExpr:
		// evalSExpr's code, written out so a call form costs no evalSExpr
		// frame on the Go stack: one frame fewer per Lisp call level
		// (lisp/evalcold.go).  Change the two together:
		// TestEvalSExprMatchesEval compares their results.
		var res *LVal
		if len(v.Cells) == 0 {
			res = Nil()
		} else if call, back := env.evalSExprCells(ctx, v); call.IsError() {
			res = call
			if err := env.ErrorAssociate(call); err != nil {
				res = err
			}
		} else {
			fun := call.Cells[0] // call is not an empty expression -- fun is known LFun
			args := call
			args.Cells = call.Cells[1:] //elps:mutates decap of the call value evalSExprCells constructed just above with fresh backing
			switch fun.FunType {
			case LFunNone:
				if env.Runtime.Profiler != nil {
					res = env.funCallTraced(ctx, fun, args, true)
				} else {
					res = env.funCallFrame(ctx, fun, args, true)
				}
				if back != nil {
					env.returnCallList(res, args, back)
				}
			case LFunSpecialOp:
				res = env.specialOpCall(ctx, fun, args, true)
				if back != nil {
					env.returnCallList(res, args, back)
				}
			case LFunMacro:
				res = env.macroCall(ctx, fun, args)
			default:
				res = env.errInvalidFunType(fun)
			}
		}
		// Post-call check: after a function call returns, the stack
		// frame has been popped and depth has decreased. If the debugger
		// is stepping out, this is where we catch tail-position returns
		// that would otherwise unwind without hitting OnEval.
		if env.Runtime.Debugger != nil {
			env.debugAfterFunCall(v)
		}
		if res.Type == LMarkMacExpand {
			// A macro was just expanded and returned an unevaluated
			// expression.  We have to evaluate the result before we return.
			macroDepth++
			if macroDepth > env.Runtime.MaxMacroExpansions() {
				return env.errMacroExpansionDepth(macroDepth)
			}
			v = res.Cells[0]
			goto eval
		}
		if res.IsError() {
			if err := env.ErrorAssociate(res); err != nil {
				return err
			}
		}
		return res
	case LQuote:
		// this quote was unquoted... eval the underlying value
		v = v.Cells[0]
		goto eval
	default:
		return v
	}
}

// evalSymbol returns the value of the unquoted symbol v: eval's symbol arm.
func (env *LEnv) evalSymbol(v *LVal) *LVal {
	colonIdx := strings.IndexByte(v.Str, ':')
	if colonIdx < 0 {
		// No colon — simple unqualified symbol (the common case).
		return env.Get(v)
	}
	if colonIdx == 0 {
		// Keyword like :foo
		return v
	}
	// Qualified symbol like pkg:name — check for extra colons.
	ns := v.Str[:colonIdx]
	name := v.Str[colonIdx+1:]
	if strings.IndexByte(name, ':') >= 0 {
		return env.Errorf("illegal symbol: %q", v.Str)
	}
	if name == lambdalist.Blank {
		return env.errBlankRead(v)
	}
	pkg := env.Runtime.Registry.packages[ns]
	if pkg == nil {
		return env.Errorf("unknown package: %q", ns)
	}
	lerr := pkg.getName(name)
	if lerr.IsError() {
		if err := env.ErrorAssociate(lerr); err != nil {
			return err
		}
	}
	return lerr
}

// debugOnEval notifies the debugger that eval reached v and waits while it
// is paused.  Protocol renderers inspect Context while this environment is
// paused, including outside a builtin's context bridge, so env.evalCtx is ctx
// for the duration.
func (env *LEnv) debugOnEval(ctx context.Context, d Debugger, v *LVal) {
	previous := env.evalCtx
	env.evalCtx = ctx
	defer func() { env.evalCtx = previous }()
	if d.OnEval(env, v) {
		d.WaitIfPaused(env, v)
	}
}

// EvalSExpr evaluates s and returns the resulting LVal.
func (env *LEnv) EvalSExpr(s *LVal) *LVal {
	defer env.Runtime.beginEval()()
	var result *LVal
	func() {
		defer env.recoverPanic(&result)
		result = env.evalSExpr(env.evalCtx, s)
	}()
	return result
}

func (env *LEnv) evalSExpr(ctx context.Context, s *LVal) *LVal {
	if s.Type != LSExpr {
		return env.Errorf("not an s-expression")
	}
	if len(s.Cells) == 0 {
		return Nil()
	}
	call, back := env.evalSExprCells(ctx, s)
	if call.IsError() {
		if err := env.ErrorAssociate(call); err != nil {
			return err
		}
		return call
	}
	fun := call.Cells[0] // call is not an empty expression -- fun is known LFun
	args := call
	args.Cells = call.Cells[1:] //elps:mutates decap of the call value evalSExprCells constructed just above with fresh backing

	switch fun.FunType {
	case LFunNone:
		// funCall's checks hold here: evalSExprCells returned an LFun, and
		// FunType says it is a regular function.  So this does what funCall
		// does without funCall's frame, one fewer frame on the Go stack per
		// Lisp call level (see lisp/evalcold.go).
		var r *LVal
		if env.Runtime.Profiler != nil {
			r = env.funCallTraced(ctx, fun, args, true)
		} else {
			r = env.funCallFrame(ctx, fun, args, true)
		}
		if back != nil {
			// The call binds its arguments and keeps no list, so the next
			// call form can have this one (lisp/calllist.go).
			env.returnCallList(r, args, back)
		}
		return r
	case LFunSpecialOp:
		if back == nil {
			return env.specialOpCall(ctx, fun, args, true)
		}
		r := env.specialOpCall(ctx, fun, args, true)
		env.returnCallList(r, args, back)
		return r
	case LFunMacro:
		return env.macroCall(ctx, fun, args)
	default:
		return env.errInvalidFunType(fun)
	}
}

// MacroCall invokes macro fun with argument list args.  Inside a stable
// call the expansion may hold names from the symbol counter: see
// MacroExpandAll for what that asks of a host builtin that returns it.
func (env *LEnv) MacroCall(fun, args *LVal) *LVal {
	defer env.Runtime.beginEval()()
	var result *LVal
	func() {
		defer env.recoverPanic(&result)
		result = env.macroCall(env.evalCtx, fun, args)
	}()
	return result
}

func (env *LEnv) macroCall(ctx context.Context, fun, args *LVal) *LVal {
	if fun.Type != LFun {
		return env.Errorf("not a special function: %v", fun.Type)
	}
	if !fun.IsMacro() {
		return env.Errorf("not a special function: %v", fun.FunType)
	}

	// Capture the call-site location before entering the macro body so we
	// can stamp it onto expanded nodes that lack real source info.
	//
	// A COPY, not the pointer (elps#431).  env.loc is set by eval to the
	// location of the node being evaluated, so it is a *token.Location owned by
	// a node in the CALLER'S parse tree.  Handing that pointer to
	// stampMacroExpansion gave every synthesized node of the expansion the
	// caller's own object: one macro call put N+1 nodes -- the N stamped
	// nodes plus the call site itself -- on one mutable Location, spanning two
	// trees with independent lifetimes.  It is the same shape as elps#362 (the
	// process-wide native singleton) and elps#426 (a prefix form and its
	// operand sharing the scanner's object), and it was reproducible: writing
	// `expansion.Source.Line = 99` moved the caller's node to line 99.
	//
	// One copy per macro call, not one per stamped node.  The distinction the
	// copy has to buy is between two OWNERS -- the caller's tree and the
	// expansion -- and one object per expansion buys exactly that.  The N
	// stamped nodes still share, but they share a Location the expansion owns
	// and that no other tree can see, and they genuinely all sit at the call
	// site; collapsing that last bit of sharing is what making LVal.source
	// immutable is for, and it would cost an allocation per node on the
	// expansion path (elps#421 measured a fresh Location per call on a hot
	// path at +18.6% sec/op, +20.2% allocs/op geomean).  This costs one, next
	// to the whole expansion tree the macro has just allocated.
	//
	// Copy() preserves nil, so a macro called with no location still stamps
	// nothing -- stampMacroExpansion returns early on a nil callSite.
	//
	// The copy is taken here rather than inside stampMacroExpansion so that
	// macroExpansionContext.CallSite below, which outlives the expansion on
	// every node's macroExpansionInfo, is covered by the same allocation.
	callSite := env.loc.Copy()

	// Push a frame onto the stack to represent the function's execution.
	err := env.Runtime.Stack.PushFID(env.loc, fun.FID(), fun.Package(), env.GetFunName(fun))
	if err != nil {
		return env.Error(err)
	}
	env.Runtime.Stack.Top().GoFunc = fun.Builtin() != nil
	defer env.Runtime.Stack.Pop()
	// Macros can't participate in tail-recursion optimization at all.  Enable
	// the TROBlock on the stack fram so TerminalFID never seeks past the
	// macro's callsite.
	env.Runtime.Stack.setTopTROBlock()

	// The macro gets a copy of args (bind, not bindOwned): args.Cells is
	// read below, as the arguments the in-place locate stops at and as the
	// debugger's record of them, and a Go macro may rewrite its own list.
	// gensym may run while a macro expands inside a stable call
	// (builtinGensym).
	if rt := env.Runtime; rt.stableDepth != 0 {
		rt.stableExpanding++
		defer func() { rt.stableExpanding-- }()
	}
	r := env.call(ctx, fun, args, false)
	if r != nil && r.Type == LMarkTerminal {
		t, lerr := env.beginTerminal(ctx, r)
		if lerr != nil {
			r = lerr
		} else {
			r = t.env.eval(ctx, t.expr)
			env.endTerminal(t)
		}
	}
	if r == nil {
		return env.errReturnedNil("macro", fun)
	}
	if r.IsError() {
		return r
	}

	// A Go macro's expansion is fresh nodes and its arguments, by contract
	// (LEnv.AddMacros), so its fresh nodes are located IN PLACE here,
	// stopping at the arguments, and the copy-on-write stamp below shares
	// them: the copies would otherwise cost two allocations per node on
	// every expansion, on substrate's logging macros among others.  The
	// arguments may be bindings (a runtime-built call form), so they are
	// left to the stamp, which copies them.  Not under a debugger, whose
	// expansion metadata is attached to the stamp's copies.  Not for a lisp
	// macro, whose unlocated output may be a binding (issue #582) -- that
	// is what the copy is for.  See the warning above stampMacroExpansion,
	// "who pays".
	if fun.Builtin() != nil && env.Runtime.Debugger == nil {
		locateExpansionTree(r, callSite, args.Cells)
	}

	// NOTE:  There should be no need to check for LMarkTailRec objects because
	// we block all tail-recursion for macro calls.

	// Stamp expanded nodes that have synthetic source locations (Pos < 0)
	// with the call-site location so errors point to where the macro was
	// invoked rather than "<native code>" or the macro definition site.
	// When a debugger is attached, also populate macroExpansionInfo on
	// each stamped node with unique IDs for step-into differentiation.
	var mctx *macroExpansionContext
	if env.Runtime.Debugger != nil {
		qualName := env.GetFunName(fun)
		if pkg := fun.Package(); pkg != "" {
			qualName = pkg + ":" + qualName
		}
		mctx = &macroExpansionContext{
			CallSite: callSite,
			Name:     qualName,
			DefSite:  fun.loc(),
			Args:     args.Cells,
		}
	}
	r = stampMacroExpansion(r, callSite, mctx, env.Runtime)

	// The stamp is copy-on-write (see the warning above it): r is never
	// written to, and the stamped tree it returns is what is evaluated.
	// shallowUnquote below mints its own private header when the root is
	// quoted, copying the stamp along with the rest of the struct, so the
	// two are order-independent; stamp first so that the metadata is on the
	// node that shallowUnquote copies from.
	//
	// This is a lazy unquote.  Unquoting in this way appears to allow the
	// upcoming evaluation to produce the correct value for user defined
	// macros, which are typically using quasiquote.  Builtin macros can be
	// massaged to return a proper value.  I'm sure there is a bug where
	// something is unintentionally unquoted.  I will deal with
	// implementing a proper system for special operators at that point.
	r = shallowUnquote(r)
	return markMacExpand(r)
}

// SpecialOpCall invokes special operator fun with the argument list args.
func (env *LEnv) SpecialOpCall(fun, args *LVal) *LVal {
	defer env.Runtime.beginEval()()
	var result *LVal
	func() {
		defer env.recoverPanic(&result)
		result = env.specialOpCall(env.evalCtx, fun, args, false)
	}()
	return result
}

func (env *LEnv) specialOpCall(ctx context.Context, fun, args *LVal, owned bool) *LVal {
	if fun.Type != LFun {
		return env.Errorf("not a special function: %v", fun.Type)
	}
	if !fun.IsSpecialOp() {
		return env.Errorf("not a special function: %v", fun.FunType)
	}

	// Push a frame onto the stack to represent the function's execution.
	err := env.Runtime.Stack.PushFID(env.loc, fun.FID(), fun.Package(), env.GetFunName(fun))
	if err != nil {
		return env.errFromGo(err)
	}
	env.Runtime.Stack.Top().GoFunc = fun.Builtin() != nil
	defer env.Runtime.Stack.Pop()

	// Special functions in general cannot be candidates for tail-recursion
	// optimization because they receive unevaluated arguments.  As such,
	// unwinding the stack would put them at risk of losing bindings to a
	// symbol which still has yet to be evaluated (after normal functions would
	// have all of their argument evaled already).  Furthermore, special
	// operators like ``let'' define a lexical scope which cannot be collapsed
	// by tail-recursion-optimization.

callf:
	r := env.call(ctx, fun, args, owned)
	if r != nil && r.Type == LMarkTerminal {
		t, lerr := env.beginTerminal(ctx, r)
		if lerr != nil {
			r = lerr
		} else {
			r = t.env.eval(ctx, t.expr)
			env.endTerminal(t)
		}
	}
	if r == nil {
		return env.errReturnedNil("special operator", fun)
	}
	if r.IsError() {
		return r
	}

	if r.Type == LMarkTailRec {
		// Tail recursion optimization is occurring.
		if decrementMarkTailRec(r) {
			top := env.Runtime.Stack.Top()
			top.HeightLogical += r.tailRecElided()
			top.TailIterations++
			err := env.Runtime.Stack.CheckTailCall()
			if err != nil {
				return env.errFromGo(err)
			}
			if lerr := env.checkLimits(ctx); lerr != nil {
				return lerr
			}
			fun, args = extractMarkTailRec(r)
			env.Runtime.releaseTailRecMark(r)
			owned = false
			goto callf
		}
		return r
	}

	return r
}

// FunCall invokes regular function fun with the argument list args.
//
// Deprecated: Use FunCallContext for cancellation and timeout support.
func (env *LEnv) FunCall(fun, args *LVal) *LVal {
	defer env.Runtime.beginEval()()
	var result *LVal
	func() {
		defer env.recoverPanic(&result)
		result = env.funCall(env.evalCtx, fun, args, false)
	}()
	return result
}

// callValueFunction invokes an already-evaluated callback, error handler or
// threading step.
// These calls bypass Eval's entry check, so count a step and check cancellation
// here even if the function is native and never evaluates any Lisp itself.
func (env *LEnv) callValueFunction(fun, args *LVal) *LVal {
	if lerr := env.checkLimits(env.evalCtx); lerr != nil {
		return lerr
	}
	return env.FunCall(fun, args)
}

// funCallOwned is FunCall for an argument list from the VM's free call
// lists (lisp/calllist.go): the call owns the list, so a builtin that drops
// its list takes it as it is (bindOwned) instead of a copy.  It keeps
// FunCall's evaluation bookkeeping and its Go panic boundary.  The public
// LEnv.MapSeq reaches it outside any evaluation, and a host builtin that
// panics there must come back as internal-panic, as it does through
// FunCall, not unwind into the Go caller.
func (env *LEnv) funCallOwned(fun, args *LVal) *LVal {
	defer env.Runtime.beginEval()()
	var result *LVal
	func() {
		defer env.recoverPanic(&result)
		result = env.funCall(env.evalCtx, fun, args, true)
	}()
	return result
}

// callValueFunction1 is callValueCallback for a call with the one argument
// a.  map, select, reject and stable-sort's key call a function once per
// element, and each call used to build a fresh argument list, which a host
// builtin's binding then copied again.  When reusesCallList accepts fun,
// the list comes from the VM's free lists and goes back after the call, as
// the list of a call form does.  It stays out when the call ends in
// internal-panic, which is what a Go panic becomes: the panic may have
// left the list anywhere.  Any other function gets a fresh list, as
// before.  The step, the context check and the result are the same on both
// paths.
func (env *LEnv) callValueFunction1(fun, a *LVal) *LVal {
	if IsStable(fun) {
		// A marked callback runs with the guard on (lisp/stable.go).
		return env.callStableCallback(fun, Cells{a}.List())
	}
	if lerr := env.checkLimits(env.evalCtx); lerr != nil {
		return lerr
	}
	if reusesCallList(env.Runtime, fun) {
		fargs, back := env.Runtime.callLists.get(1)
		cells := back[:1:1]
		cells[0] = a
		fargs.Cells = cells //elps:mutates a call list callLists.get just took off this Runtime's free lists, which nothing else holds
		res := env.funCallOwned(fun, fargs)
		if !IsInternalPanic(res) {
			env.returnCallList(res, fargs, back)
		}
		return res
	}
	return env.FunCall(fun, Cells{a}.List())
}

// callValueFunction2 is callValueFunction1 for a call with the two
// arguments a and b: foldl, foldr and stable-sort's comparison.
func (env *LEnv) callValueFunction2(fun, a, b *LVal) *LVal {
	if IsStable(fun) {
		// A marked callback runs with the guard on (lisp/stable.go).
		return env.callStableCallback(fun, Cells{a, b}.List())
	}
	if lerr := env.checkLimits(env.evalCtx); lerr != nil {
		return lerr
	}
	if reusesCallList(env.Runtime, fun) {
		fargs, back := env.Runtime.callLists.get(2)
		cells := back[:2:2]
		cells[0], cells[1] = a, b
		fargs.Cells = cells //elps:mutates a call list callLists.get just took off this Runtime's free lists, which nothing else holds
		res := env.funCallOwned(fun, fargs)
		if !IsInternalPanic(res) {
			env.returnCallList(res, fargs, back)
		}
		return res
	}
	return env.FunCall(fun, Cells{a, b}.List())
}

// EvalContext evaluates v with the given context.  If ctx is cancelled or
// its deadline expires during evaluation, a CondContextCancelled error is
// returned.
func (env *LEnv) EvalContext(ctx context.Context, v *LVal) *LVal {
	defer env.Runtime.beginEval()()
	return env.eval(ctx, v)
}

// LoadContext reads LVals from r and evaluates them with the given context.
func (env *LEnv) LoadContext(ctx context.Context, name string, r io.Reader) *LVal {
	exprs, lerr := env.read(name, r)
	if lerr != nil {
		return lerr
	}
	return env.loadProgram(ctx, exprs)
}

// LoadFileContext loads and evaluates a source file with the given context.
func (env *LEnv) LoadFileContext(ctx context.Context, loc string) *LVal {
	exprs, lerr := env.readFile(loc)
	if lerr != nil {
		return lerr
	}
	return env.loadProgram(ctx, exprs)
}

// LoadStringContext loads and evaluates a string with the given context.
func (env *LEnv) LoadStringContext(ctx context.Context, name, exprs string) *LVal {
	return env.LoadContext(ctx, name, strings.NewReader(exprs))
}

// LoadLocationContext loads and evaluates a source stream at a given location
// with the given context.
func (env *LEnv) LoadLocationContext(ctx context.Context, name, loc string, r io.Reader) *LVal {
	exprs, lerr := env.readLocation(name, loc, r)
	if lerr != nil {
		return lerr
	}
	return env.loadProgram(ctx, exprs)
}

// FunCallContext invokes regular function fun with args under the given
// context.  If ctx is cancelled or its deadline expires during the call,
// a CondContextCancelled error is returned.
func (env *LEnv) FunCallContext(ctx context.Context, fun, args *LVal) *LVal {
	defer env.Runtime.beginEval()()
	var result *LVal
	func() {
		defer env.recoverPanic(&result)
		result = env.funCall(ctx, fun, args, false)
	}()
	return result
}

func (env *LEnv) trace(fun *LVal) func() {
	if env.Runtime.Profiler == nil {
		return func() {}
	}
	// fun might be an anon function, so we need to convert it to get the
	// right type of LVal for filtering and labeling
	return env.Runtime.Profiler.Start(fun)
}

func (env *LEnv) funCall(ctx context.Context, fun, args *LVal, owned bool) *LVal {
	if fun.Type != LFun {
		return env.Errorf("not a function: %v", fun.Type)
	}
	if fun.IsSpecialFun() {
		return env.Errorf("not a regular function: %v", fun.FunType)
	}
	if env.Runtime.Profiler != nil {
		return env.funCallTraced(ctx, fun, args, owned)
	}
	return env.funCallFrame(ctx, fun, args, owned)
}

// funCallTraced is funCall under a profiler.  The profiler's span covers the
// frame and the call and ends after the frame is popped, as it did when the
// deferred trace was in funCall itself.
func (env *LEnv) funCallTraced(ctx context.Context, fun, args *LVal, owned bool) *LVal {
	defer env.trace(fun)()
	return env.funCallFrame(ctx, fun, args, owned)
}

// funCallFrame pushes a frame for the regular function fun, calls it and pops
// the frame.  Keep its only defer, the pop, open-coded (go build
// -gcflags=-d=defer): the compiler gives up on that when a function's returns
// times its defers pass 15, and a defer record costs every function call the
// runtime's frame walk at return.  That is why the profiler's deferred trace
// is in funCallTraced.
func (env *LEnv) funCallFrame(ctx context.Context, fun, args *LVal, owned bool) *LVal {
	// Check for possible tail recursion before pushing to avoid hitting s when
	// checking.  But push FID onto the stack before popping to simplify
	// book-keeping.  When a debugger is attached, TRO is disabled globally
	// to provide predictable stepping and stack traces.
	npop := 0
	if env.Runtime.Debugger == nil {
		npop = env.Runtime.Stack.TerminalFID(fun.FID())
	}

	// Push a frame onto the stack to represent the function's execution.
	err := env.Runtime.Stack.PushFID(env.loc, fun.FID(), fun.Package(), env.GetFunName(fun))
	if err != nil {
		return env.errFromGo(err)
	}
	env.Runtime.Stack.Top().GoFunc = fun.Builtin() != nil
	defer env.Runtime.Stack.Pop()

	if npop > 0 {
		return env.Runtime.newTailRecMark(npop, fun, args)
	}

callf:
	r := env.call(ctx, fun, args, owned)
	if r != nil && r.Type == LMarkTerminal {
		t, lerr := env.beginTerminal(ctx, r)
		if lerr != nil {
			r = lerr
		} else {
			r = t.env.eval(ctx, t.expr)
			env.endTerminal(t)
		}
	}
	if r == nil {
		return env.errReturnedNil("function", fun)
	}
	if r.IsError() {
		return r
	}

	if r.Type == LMarkTailRec {
		// Tail recursion optimization is occurring.
		done := decrementMarkTailRec(r)
		if done {
			top := env.Runtime.Stack.Top()
			top.HeightLogical += r.tailRecElided()
			top.TailIterations++
			err := env.Runtime.Stack.CheckTailCall()
			if err != nil {
				return env.errFromGo(err)
			}
			if lerr := env.checkLimits(ctx); lerr != nil {
				return lerr
			}
			fun, args = extractMarkTailRec(r)
			env.Runtime.releaseTailRecMark(r)
			owned = false
			goto callf
		}
	}

	if env.Runtime.Debugger != nil {
		env.debugOnFunReturn(fun, r)
	}
	return r
}

func extractMarkTailRec(mark *LVal) (*LVal, *LVal) {
	return mark.tailRecFun(), mark.tailRecArgs()
}

// Decrement the tail recursion counter until it indicates 0 additional
// stack frames should be popped.  When that happens we can jump into the
// next call.
//
// mark must be LMarkTailRec
func decrementMarkTailRec(mark *LVal) bool {
	if len(mark.Cells) != 4 {
		// NOT LISP-REACHABLE (#367): markTailRec is the only producer of an
		// LMarkTailRec and it always builds exactly four cells; the mark is
		// consumed by funCall's own `r.Type == LMarkTailRec` branch and never
		// reaches a lisp binding, a reader syntax or a builtin's arguments.  A
		// wrong shape here is an evaluator bug, not program input.
		panic("invalid mark")
	}
	mark.Cells[0].Int-- //elps:mutates LMarkTailRec is evaluator-internal bookkeeping built by markTailRec; decrementing its counter is the mechanism
	return mark.Cells[0].Int <= 0
}

// evalSExprCells evaluates the function and the arguments of the call form s
// and returns the call's list.  The second result is nil unless the list
// came from the VM's free call lists and may go back to them
// (lisp/calllist.go): it is then the list's whole backing array, which the
// list's own cells do not reach.  That is decided here, once, before the
// arguments are evaluated: evalSExpr must return the list under the rule the
// list was built under.
func (env *LEnv) evalSExprCells(ctx context.Context, s *LVal) (*LVal, []*LVal) {
	// Avoid tail recursion during argument evaluation by temporarily
	// resetting Terminal.  We don't want to push anything on the stack
	// here because that would causes improper error messages/stack-dumps
	// if an error is encountered while evaluating the arguments to a
	// function.  One deferred call restores both Terminal and env.loc, in
	// the order two deferred closures did: a closure each made this frame
	// larger, and it is on the Go stack once per nested argument.
	resetTerminal := env.Runtime.Stack.clearTopTerminal()
	defer env.restoreAfterArgs(env.loc, resetTerminal)

	cells := s.Cells
	var f *LVal
	if operandNeedsEval(env.Runtime, cells[0]) {
		f = env.eval(ctx, cells[0])
	} else {
		f = env.evalLeaf(ctx, cells[0])
	}
	cells = cells[1:]
	if f.IsError() {
		return f, nil
	}
	if f.Type != LFun {
		// This also covers a tail-recursion mark, which is not an LFun.
		return env.errNotAFunction(f), nil
	}

	// The call value is allocated only once the function position has
	// evaluated to a function, so an error there allocates nothing for it.
	var call *LVal
	var newCells, back []*LVal
	if reusesCallList(env.Runtime, f) {
		// The cells are clipped to the call's length although the array
		// is longer.  The function that is handed the list (bindOwned) may
		// append to it and keep the result.  With spare capacity that
		// append would write into the free list's own array, and the next
		// call would overwrite it.  Clipped, it reallocates, as it does
		// for a list newSExprCap built.
		call, back = env.Runtime.callLists.get(len(s.Cells))
		newCells = back[:0:len(s.Cells)]
	} else {
		call, newCells = newSExprCap(len(s.Cells))
	}
	newCells = append(newCells, f)
	if f.IsSpecialFun() {
		// Arguments to a macro are not evaluated but they aren't quoted
		// either.  This behavior is what allows ``unquote'' to properly
		// resolve macro argument symbols during and still produce valid code
		// during macro expansion.  That is, if x is a macro argument then what
		// do the following expressions return?
		//		(quasiquote (unquote x))             	  => {expression bound to x}
		//		(quasiquote (unquote '(if 1 '(1) '(2))))  => '(1)
		// If the value given to x was quoted by eval then ``unquote'' would
		// have to undo that quoting.  But unquote is not supposed to unquote
		// the value returned by (if 1 '(1) '(2)), it merely evaluates the
		// expression and produces '(1).
		newCells = append(newCells, cells...)
		call.Cells = newCells //elps:mutates header freshly allocated by newSExprCap above for this call form and not yet visible to anything else
		return call, back
	}
	// Evaluate arguments before invoking f.
	for i, expr := range cells {
		if expr.Type == LSymbol && freeKeywordLiteral(f, expr, i) {
			// A builtin registered through FreeKeywords: this keyword
			// literal names a key, and evaluating it would only return it
			// (see eval's keyword arm) at the cost of a step.
			newCells = append(newCells, expr)
			continue
		}
		// evalOperand, spelled out so that a nested call form is
		// evaluated by an eval called from this frame: through
		// evalOperand it would keep evalOperand's frame on the Go stack
		// too, one more frame per nested argument (lisp/evalcold.go).
		var v *LVal
		if operandNeedsEval(env.Runtime, expr) {
			v = env.eval(ctx, expr)
		} else {
			v = env.evalLeaf(ctx, expr)
		}
		if v.IsError() {
			return v, nil
		}
		if v.Type == LMarkTailRec {
			env.panicTailRecInArgs(ctx, v)
		}

		newCells = append(newCells, v)
	}
	call.Cells = newCells //elps:mutates header freshly allocated by newSExprCap above for this call form and not yet visible to anything else
	return call, back
}

// evalOperand evaluates x, an element of a call form, as eval does, except
// for a Go panic (below).  Most elements are symbols and self-evaluating
// values, which cannot nest: they take the same step, ownership check,
// location and lookup here, without eval's frame.  Everything else, and
// every case a leaf would still have to report through eval (a spliced
// value, the nesting limit, an attached debugger), is left to eval.
//
// eval's frame turns a Go panic into an internal-panic error.  A leaf has no
// frame here, so a panic in its evaluation (for example, a host context
// whose Err panics) is recovered by the frame around the call form: eval's,
// or EvalSExpr's when a host calls it.  The deferred functions of
// evalSExprCells run first and restore env's location.  So the error has
// the call form's location under eval, and under EvalSExpr the location env
// had before the call.  The top frame of its stack trace can show
// [terminal].  Its condition, the frames of its trace and the step count
// are the same as through eval.
//
// evalSExprCells does not call evalOperand: it spells out these two lines
// at both of its call sites, so that a nested call form's eval is called
// from evalSExprCells's frame and evalOperand's frame is not under it
// (lisp/evalcold.go).  Keep the three the same.
func (env *LEnv) evalOperand(ctx context.Context, x *LVal) *LVal {
	if operandNeedsEval(env.Runtime, x) {
		return env.eval(ctx, x)
	}
	return env.evalLeaf(ctx, x)
}

// evalLeaf is evalOperand for an x that operandNeedsEval leaves to it: a
// symbol or a self-evaluating value, which cannot nest.
func (env *LEnv) evalLeaf(ctx context.Context, x *LVal) *LVal {
	r := env.Runtime
	checkOwnership(r, x)
	if lerr := env.checkLimits(ctx); lerr != nil {
		return lerr
	}
	env.loc = x.loc()
	if x.quoted || x.Type != LSymbol {
		return x
	}
	return env.evalSymbol(x)
}

// operandNeedsEval reports whether evalOperand must leave x to eval: x is
// nil, x can nest (an unquoted s-expression or quote), x is spliced, a
// debugger is attached, or eval's nesting check could fail.  Only a tree
// built in Go holds a nil element.  For a nil head, eval charges the head's
// step before the panic.  A nil argument panics before its step, in the
// keyword check of evalSExprCells, and never gets here.  The nesting check
// fails when the next eval would pass the limit, and the cached limit is
// unresolved or stale when MaxEvalNesting was written directly.
func operandNeedsEval(r *Runtime, x *LVal) bool {
	return x == nil || !x.quoted && (x.Type == LSExpr || x.Type == LQuote) || x.spliced || r.Debugger != nil ||
		r.evalNestingSetting != r.MaxEvalNesting || r.evalNesting >= r.evalNestingLimit
}

// call invokes LFun fun with the list args.  In general it is not safe to call
// env.call because the stack must be setup for tail recursion optimization.
//
// At the builtin boundary, ctx is bridged onto env.evalCtx so that builtins
// calling env.Eval() see the correct context.
func (env *LEnv) call(ctx context.Context, fun *LVal, args *LVal, owned bool) *LVal {
	// Argument or function-position evaluation may have cancelled the
	// request after Eval's entry check. Cover native functions, macros and
	// special operators here without counting an extra evaluation step.
	if ctx != nil {
		if err := ctx.Err(); err != nil {
			return env.errContextCancelled(err)
		}
	}
	var fenv *LEnv
	var list *LVal
	if owned {
		fenv, list = env.bindOwned(fun, args)
	} else {
		fenv, list = env.bind(fun, args)
	}
	if list.IsError() {
		return list
	}
	if env.Runtime.Debugger != nil {
		env.debugOnFunEntry(fun, fenv)
	}

	// NOTE:  The book's suggestion of chaining env here seems like dynamic
	// scoping.

	var fn LBuiltin
	fd := fun.funData()
	if fd != nil {
		fn = fd.builtin
	}
	if fn != nil {
		// Inside LEnv.CallStable, a builtin whose effect class may change
		// state does not run: builtinImpureCall runs in its place and raises
		// impure-call (lisp/stable.go).  Swapping fn, rather than returning
		// here, keeps call within the open-coded defer limit noted below.
		if env.Runtime.stableDepth != 0 && !fd.effect.Stable() {
			fn = builtinImpureCall
		}
		// A builtin's call, written out here rather than in a function of
		// its own: one frame fewer under every builtin, and so under the
		// body of every let, flet and other special operator that evaluates
		// its body with env.Eval (lisp/evalcold.go).
		//
		// Bridge ctx onto env so builtins that call env.Eval() pick it up.
		// Save and restore to prevent stale ctx from leaking after the
		// builtin returns.
		prev := env.evalCtx
		env.evalCtx = ctx
		// A library builtin runs in its own package, like a Lisp function
		// defined there (see the NOTE on the swap below).  The cheap tests
		// come first: a call from the library's own code is already in its
		// package, and core lisp never switches.  The package is looked up
		// by name on every call, never cached: forks and templates replace
		// registry entries.
		outer := env.Runtime.Package
		var switched bool
		if pkg := fd.pkg; outer != nil && pkg != outer.Name && pkg != env.Runtime.Registry.Lang &&
			fun.FunType != LFunSpecialOp {
			if inner := env.Runtime.Registry.packages[pkg]; inner != nil {
				env.Runtime.Package = inner
				switched = true
			}
		}
		// The deferred restore covers a panic out of the builtin; the
		// explicit one below covers every return.  call has two defers
		// (this one and the package restore for a Lisp function below) and
		// seven returns, so both are open-coded; one more return or defer
		// passes the compiler's limit (returns x defers <= 15) and every
		// call would pay for a defer record.  Check with
		// go build -gcflags=-d=defer.
		defer func() {
			env.evalCtx = prev
			if switched {
				env.Runtime.Package = outer
			}
		}()
		val := fn(env, list)
		if switched {
			env.Runtime.Package = outer
			switched = false
		}
		if val == nil {
			return env.errReturnedNil("builtin", fun)
		}
		// A terminal mark goes back to the frame that made the call
		// (funCallFrame, specialOpCall or macroCall), which evaluates its
		// expression (beginTerminal).
		return val
	}

	// With formal arguments bound, we can switch into the function's package
	// namespace for the duration of the call.
	//
	// NOTE(#736): a name resolves in the package of the code doing the
	// lookup, whether that code is Lisp or Go.  A Lisp function runs in the
	// package it was defined in (this swap).  A Go builtin or Go macro
	// registered in any package other than lisp runs in its own package too
	// (the swap in the builtin branch above), and the caller's package is
	// restored on return, on error, on panic and before a terminal
	// expression is evaluated, so a library builtin cannot change the
	// caller's package or resolve a global name in it.  Only the package
	// switches: a builtin still receives the caller's env, so a lexical
	// lookup (env.Get of a let-bound name) still sees the caller's lexical
	// scope, and an expression it hands back with env.Terminal is evaluated
	// in the caller, after the switch is undone, like a macro expansion
	// (elpsownpkg reports both).  Core lisp -- its builtins, macros and every
	// special operator -- is the language and acts in the caller's package:
	// that is what lets set, defun, defmacro, in-package, funcall with a
	// quoted name and the rest bind and resolve where the caller is.  There
	// are no exceptions.  A library that needs the caller's names takes
	// values (function values, qualified symbols), or is a macro whose
	// expansion uses core forms.  See "Packages" in docs/lang.md.
	outer := env.Runtime.Package
	pkg := fun.Package()
	if outer.Name != pkg {
		inner := env.Runtime.Registry.packages[pkg]
		if inner != nil {
			env.Runtime.Package = inner
			defer func() {
				env.Runtime.Package = outer
			}()
		}
	}

	// A lambda's body is read straight from its definition: bind returns
	// no list for a lambda, so a call allocates no wrapper around it.
	body := fun.Cells[1:]
	if len(body) == 0 {
		return Nil()
	}
	var ret *LVal
	for i := range len(body) - 1 {
		ret = fenv.eval(ctx, body[i])
		if ret.IsError() {
			return ret
		}
	}
	if !fun.IsMacro() {
		env.Runtime.Stack.setTopTerminal(true)
	}
	return fenv.eval(ctx, body[len(body)-1])
}

// terminalEval is the state of a terminal expression's evaluation between
// beginTerminal and endTerminal.
type terminalEval struct {
	env      *LEnv           // the mark's environment, which evaluates expr
	expr     *LVal           // the expression the mark carries
	prev     context.Context // the caller's evaluation context before
	prevTerm context.Context // env's evaluation context before
}

// beginTerminal prepares the evaluation of the terminal mark val that call
// returned for ctx, as call's builtin branch did before it returned the mark to its
// caller: the top frame is marked terminal, and the caller's env and the
// mark's environment both get ctx as their evaluation context.  The caller
// evaluates t.expr in t.env with ctx and then calls endTerminal:
//
//	t, lerr := env.beginTerminal(ctx, r)
//	if lerr != nil {
//		r = lerr
//	} else {
//		r = t.env.eval(ctx, t.expr)
//		env.endTerminal(t)
//	}
//
// The evaluation is spelled out in the caller, not wrapped in a function,
// because a wrapper's frame would stay on the Go stack under every terminal
// expression (lisp/evalcold.go).  beginTerminal returns before the
// evaluation starts, so its own frame does not.
//
// The restore in endTerminal is not deferred, as call's is: a
// deferred restore here would need a frame under the evaluation.  eval
// recovers every panic, so it returns normally.  The exceptions are an
// ownership violation under the elpscheck build tag, which eval re-panics
// to fail the test, and runtime.Goexit.  After either, the two evaluation
// contexts keep ctx; both mean the evaluation failed, and an env must not be
// used again after one.
func (env *LEnv) beginTerminal(ctx context.Context, val *LVal) (terminalEval, *LVal) {
	env.Runtime.Stack.setTopTerminal(true)
	termEnv, ok := val.Native.(*LEnv)
	if !ok {
		return terminalEval{}, env.errTerminalMarkNoEnv()
	}
	t := terminalEval{env: termEnv, expr: val.Cells[0], prev: env.evalCtx, prevTerm: termEnv.evalCtx}
	env.evalCtx = ctx
	termEnv.evalCtx = ctx
	env.Runtime.releaseTerminalMark(val)
	return t, nil
}

// endTerminal gives the mark's environment, then the caller's env, the
// evaluation context each had before beginTerminal: the order of
// call's deferred restores.
func (env *LEnv) endTerminal(t terminalEval) {
	t.env.evalCtx = t.prevTerm
	env.evalCtx = t.prev
}

// If fun is a builtin bind returns an LEnv for executing fun and a list of
// arguments.  If fun is a lambda bind returns a non-nil lexical environment
// and a nil list: the caller reads the body from fun.Cells[1:] itself, so a
// call does not allocate a list header to wrap it.  If an error is
// encountered then bind returns it as the second argument.
//
// The bind function does not modify fun or args.
func (env *LEnv) bind(fun, args *LVal) (*LEnv, *LVal) {
	// NO FORMALS VALIDATION HERE (issue #666).  Formals are validated once,
	// when the function value is constructed or registered, never on the
	// calling path -- this ran a linear scan with a string test per name on
	// every call of every function, measured at roughly a third of the
	// v1.61.2 -> v1.62.0 CPU regression in substrate's unit-test benchmark.
	//
	// The sites that uphold the invariant:
	//
	//   - LEnv.Lambda validates before building the value, so every function
	//     a lisp program can define is covered: lambda and the short lambda
	//     form, defun, labels and flet (op.go), defmacro and macrolet
	//     (macro.go), the partial-application helpers (builtins.go), and
	//     test and benchmark (testdefs.go).  Lambda is also the
	//     ONLY constructor that stores an environment into a function value,
	//     so it is the only one whose formals are ever Put into a scope.
	//   - AddBuiltins, AddSpecialOps and AddMacros validate each definition's
	//     formals before registering it, and panic on a bad name exactly as
	//     they do on a duplicate one (registration is Go API an embedder
	//     drives; NOT LISP-REACHABLE, #367).  That covers the default tables,
	//     the RegisterDefault* entry points, every lisplib package and every
	//     embedder table handed to elpsutil.
	//   - elpsutil.PackageLoader validates an embedder's package before
	//     registering anything (elpsutil/validate.go, checkFormals), so the
	//     public embedding path reports the same mistake as an error rather
	//     than a panic.
	//   - The low-level constructors (Fun, FunInPackage, Macro*, SpecialOp*,
	//     newCapturedBuiltin) build host functions, which have no captured
	//     environment: bind collects their arguments positionally and never
	//     Puts a formal name, so a name in one of their lists binds nothing.
	//     In-repo callers spell literal valid formals.
	//   - FunRef, LVal.Copy (copier.go) and template instantiation
	//     (template_plan.go) rebuild an existing function value and carry its
	//     already-validated formals through unchanged; detach refuses LFun
	//     outright.
	// The formals are read before funEnv so that a malformed function value
	// (no formals cell, or no function data) fails exactly as it does in
	// bindGeneral, which reads them first.
	formals := fun.Cells[0].Cells
	if fd := fun.funData(); fd == nil || fd.env == nil {
		if funPositionalOK(fd, formals, len(args.Cells)) {
			return env, positionalList(formals, args.Cells)
		}
	}
	return env.bindGeneral(fun, args)
}

// bindOwned is bind for an argument list the call owns: the list
// evalSExprCells built for one call form, with a fresh header and fresh
// cells, which no value or frame holds and which the evaluator drops when
// the call returns.  Where bind's fast path would copy the list for a host
// function, bindOwned hands over the list itself, marked as data the way
// QExpr marks the copy.  The copy existed so that a builtin may retain or
// write its list without touching the caller's; an owned list has no other
// reader, so the builtin gets the same contents, length and freedom
// without the copy (two allocations per call).  Only the capacity can
// differ: an owned list has no spare capacity, so an append to it always
// reallocates.  Every other call binds exactly as bind does.
//
// Builtin functions and special operators take an owned list.  A macro does
// not: macroCall reads the list after the call, so bind copies it.
//
// For a call of up to 7 arguments, an owned list's header and cells are one
// allocation (newSExprCap), which also holds the function slot.  A value
// that keeps a slice of the cells keeps that whole allocation alive, as a
// lambda's &rest list does after a direct call.  So vector copies its cells.
// list and libschema's s:in keep the list itself (see builtinList).  funcall
// and new pass a slice of the cells to a lambda, whose &rest list keeps it,
// and s:make-validator keeps one in the validator it returns.  A value that
// one of these three keeps holds 104 to 144 bytes more than it did with a
// copy, as much as a direct call's &rest list holds.  With 8 or more
// arguments, it holds at most 16 bytes more.
func (env *LEnv) bindOwned(fun, args *LVal) (*LEnv, *LVal) {
	formals := fun.Cells[0].Cells
	if fd := fun.funData(); (fd == nil || fd.env == nil) && funPositionalOK(fd, formals, len(args.Cells)) {
		args.quoted = true //elps:mutates the call's own argument list, which evalSExprCells built with a fresh header and backing for this call alone
		return env, args
	}
	return env.bind(fun, args)
}

// bindGeneral is bind for every call bindNativePositional does not take:
// any function with a captured environment, and a host function whose
// formals or argument count fall outside the fast path.  It handles every
// formal shape and reports every binding error.  It has the same results
// and contract as bind, and is also what bind's fast path is tested
// against.
func (env *LEnv) bindGeneral(fun, args *LVal) (*LEnv, *LVal) {
	argsp := argParser{args: args.Cells}
	formals := argParser{args: fun.Cells[0].Cells}
	narg := len(args.Cells)

	// A lambda call gets a fresh scope whose parent is the captured
	// environment: bindings made here are private to the call, and
	// everything the closure can see stays live through the parent.
	//
	// The call environment starts as a shallow copy of the captured one so
	// that a register added to LEnv later cannot silently arrive here
	// zeroed; the registers a call must not inherit are then
	// overridden.  The location register is the definition-site snapshot
	// taken in Lambda rather than the captured environment's live value,
	// because eval reads env.loc before it rebinds it -- see funData.loc.
	var funenv *LEnv
	if fenv := fun.funEnv(); fenv != nil {
		funenv = allocEnvScope(formals.Len())
		scope := funenv.scope
		*funenv = *fenv
		funenv.parent = fenv
		funenv.loc = fun.funData().loc //elps:aliases the definition-site location snapshot, frozen before evaluation reached Lambda, exactly as the shallow copy this replaced did
		funenv.scope = scope
		funenv.scopeHint = formals.Len()
	}
	putArg := func(k, v *LVal) *LVal {
		return funenv.Put(k, v)
	}
	putVarArg := func(k *LVal, v *LVal) *LVal {
		return funenv.Put(k, v)
	}
	var builtinArgs []*LVal
	if funenv == nil {
		// NOTE: Builtins don't have lexical envs.  We just store the args in
		// the cells for builtin functions.  A side effect of this is that
		// bindFormalNext is required to make put() calls in the order args are
		// defined.
		if argsp.Len() > formals.Len() {
			builtinArgs = make([]*LVal, 0, argsp.Len())
		} else {
			builtinArgs = make([]*LVal, 0, formals.Len())
		}
		putArg = func(k, v *LVal) *LVal {
			builtinArgs = append(builtinArgs, v)
			return Nil()
		}
		putVarArg = func(k *LVal, v *LVal) *LVal {
			builtinArgs = append(builtinArgs, v.Cells...)
			return Nil()
		}
	}
	nformal := formals.Pos()
	for !formals.IsEOF() {
		ret := env.bindFormalNext(fun, &formals, &argsp, formalBindings{put: putArg, putVarArgs: putVarArg})
		if ret.IsError() {
			return nil, ret
		}
		if ret.Type == LFun {
			// This is where one might return new function that allows partial
			// binding of function arguments.
			return nil, env.Errorf("invalid number of arguments: %v", narg)
		}
		if !ret.IsNil() {
			return nil, env.Errorf("internal error: unexpected formal binding state")
		}
		if formals.Pos() == nformal {
			return nil, env.Errorf("internal error: no progress binding formals")
		}
		nformal = formals.Pos()
	}
	if !argsp.IsEOF() {
		return nil, env.Errorf("invalid number of arguments: %d", narg)
	}
	if funenv == nil {
		return env, QExpr(builtinArgs)
	}
	return funenv, nil //elps:aliases the call env's loc register deliberately aliases the function's definition-site location, which was frozen before evaluation reached Lambda, and its evalCtx register aliases the captured env's current context: LEnv is runtime-internal state and no consumer-facing value is built from either pointer
}

// bindNativePositional is bind's fast path for a function with no captured
// environment (a builtin, special operator or macro implemented in Go) whose
// formals are only required names, optionally followed by a final
// `&rest name`, called with an argument count those formals accept.  It
// returns the argument list bind's general path would build for that call,
// or nil when the call is not of that shape; the caller then takes the
// general path, which owns every other formal shape and every error message.
//
// For these shapes the general path appends each argument once, in order,
// to a fresh slice of capacity max(len(args), len(formals)), and wraps the
// arguments a `&rest` formal collects in a transient list only to unwrap
// them again.  This builds the same slice directly: same contents, same
// length, same capacity, still a copy the builtin owns and may retain or
// mutate without touching the caller's argument list.  It skips the
// transient list (one LVal per `&rest` call) and the per-formal dispatch.
//
// A formal is a control symbol exactly when bindFormalNext would treat it
// as one (a MetaArgPrefix prefix); anything unusual about one, `&optional`,
// `&key`, a misplaced `&rest` or an unknown control symbol, falls back.  An
// arity mismatch falls back too, so its error keeps the general path's text.
// Steps are not involved: binding charges none on either path.
func bindNativePositional(formals, args []*LVal) *LVal {
	if !nativePositionalOK(formals, len(args)) {
		return nil
	}
	return positionalList(formals, args)
}

// positionalList builds the argument list of the fast path, for a call that
// nativePositionalOK or funPositionalOK accepted.  bind and
// bindNativePositional share it, so the two cannot build different lists.
func positionalList(formals, args []*LVal) *LVal {
	cells := make([]*LVal, len(args), max(len(args), len(formals)))
	copy(cells, args)
	return QExpr(cells)
}

// nativePositionalOK reports whether bindNativePositional takes a call of
// narg arguments against formals.  It scans the formals; funPositionalOK
// answers from the cached shape when there is one.
func nativePositionalOK(formals []*LVal, narg int) bool {
	shape := scanPositionalShape(formals)
	if shape == 0 {
		// A nil formal after `&rest`.  This read is the nil dereference
		// that such a list has always failed with on this path.
		return strings.HasPrefix(formals[len(formals)-1].Str, MetaArgPrefix)
	}
	return positionalShapeTakes(shape, narg)
}

// scanPositionalShape is the one scan of a formals list that decides the
// fast path.  It returns -1 for a list the fast path never takes and
// otherwise 1 + 2*nreq + rest, where nreq counts the required formals and
// rest is 1 when a `&rest` formal follows them.  It returns 0 for the one
// list it cannot read: a nil formal after `&rest`.
func scanPositionalShape(list []*LVal) int {
	for i, formal := range list {
		if formal == nil {
			// A hand-built formals list with a nil entry: leave it to the
			// general binder, which reads formals one at a time and may
			// report an arity error before it reaches the nil.
			return -1
		}
		if !strings.HasPrefix(formal.Str, MetaArgPrefix) {
			continue
		}
		if formal.Str != VarArgSymbol || i+2 != len(list) {
			return -1
		}
		if list[i+1] == nil {
			return 0
		}
		if strings.HasPrefix(list[i+1].Str, MetaArgPrefix) {
			return -1
		}
		return 2 + 2*i
	}
	return 1 + 2*len(list)
}

// positionalShapeTakes reports whether a function whose formals have the
// shape scanPositionalShape returned, other than 0, takes narg arguments on
// the fast path.
func positionalShapeTakes(shape, narg int) bool {
	shape--
	if shape < 0 {
		return false
	}
	nreq := shape >> 1
	return narg == nreq || (shape&1 != 0 && narg > nreq)
}

// positionalShape is the part of nativePositionalOK that does not depend on
// the argument count, in the form funData.positional keeps: 0 for not
// known, and otherwise what scanPositionalShape returns.
//
// It returns 0 for a list it cannot read without a panic (nil formals, or a
// nil formal after `&rest`), so the call still scans and fails where it did.
// A constructor calls it once.  The formals of a function value do not
// change after construction: registration seals them, and bind already
// relies on that for validation (luthersystems/elps#666).
func positionalShape(formals *LVal) int32 {
	if formals == nil {
		return 0
	}
	shape := scanPositionalShape(formals.Cells)
	if shape < -1 || shape > 1<<30 {
		// Too long for the field: the call scans.
		return 0
	}
	return int32(shape)
}

// funPositionalOK is nativePositionalOK for a call of the function that
// holds fd and formals.  It answers from fd.positional when a constructor
// cached the shape, and scans the formals otherwise.
func funPositionalOK(fd *funData, formals []*LVal, narg int) bool {
	if fd == nil || fd.positional == 0 {
		return nativePositionalOK(formals, narg)
	}
	return positionalShapeTakes(int(fd.positional), narg)
}

type bindfunc func(k, v *LVal) *LVal

// formalBindings holds the fixed and rest argument binders.
type formalBindings struct {
	// put binds fixed arguments.
	put bindfunc
	// putVarArgs binds rest arguments.
	putVarArgs bindfunc
}

// maxSmallKeyFormals is the largest number of &key formals that
// bindSmallKeyArgs binds. A function with more &key formals uses the map in
// bindFormalNext.
const maxSmallKeyFormals = 16

// bindSmallKeyArgs binds the &key formals in keyCells from the keyword
// arguments left in args, with fixed arrays in place of a map. It gives the
// same bindings and the same first error as the map path in bindFormalNext:
//
//   - A bad keyword argument is an error before any formal binds.
//   - When a keyword is given twice, the last value wins.
//   - When two formals have the same name, the first takes the value and the
//     second binds nil.
//   - After every formal binds, the first keyword in call order that matches
//     no formal is an error.
//
// keyCells must hold at most maxSmallKeyFormals cells.
func (env *LEnv) bindSmallKeyArgs(argSym *LVal, keyCells []*LVal, args *argParser, put bindfunc) *LVal {
	var vals [maxSmallKeyFormals]*LVal
	var found [maxSmallKeyFormals]bool
	var unknown string
	hasUnknown := false
	for !args.IsEOF() {
		key := args.Advance()
		val := args.Advance()
		if key.Type != LSymbol {
			return env.Errorf("argument is not a keyword: %v", key.Type)
		}
		if !isKeyword(key.Str) {
			return env.Errorf("argument is not a keyword: %v", key.Str)
		}
		name := key.Str[1:]
		matched := false
		for i, formal := range keyCells {
			if formal.Str == name {
				vals[i] = val
				found[i] = true
				matched = true
				break
			}
		}
		if !matched && !hasUnknown {
			unknown, hasUnknown = name, true
		}
	}
	for i, key := range keyCells {
		if strings.HasPrefix(key.Str, MetaArgPrefix) {
			return env.Errorf("function formal argument list contains a control symbol at an invalid location: %v", argSym.Str)
		}
		val := vals[i]
		if !found[i] {
			val = Nil()
		}
		if lerr := put(key, val); lerr.IsError() {
			return lerr
		}
	}
	if hasUnknown {
		return env.Errorf("unrecognized keyword argument: %v", unknown)
	}
	return Nil()
}

func (env *LEnv) bindFormalNext(fun *LVal, formals *argParser, args *argParser, opts formalBindings) *LVal {
	put, putVarArgs := opts.put, opts.putVarArgs

	argSym := formals.Advance()
	switch {
	case argSym.Str == KeyArgSymbol:
		if formals.IsEOF() {
			return env.Errorf("function formal argument list contains a control symbol at an invalid location: %v", argSym.Str)
		}
		keyCells := formals.Rest()
		if args.Rem()%2 != 0 {
			return env.Errorf("function called with an odd number of keyword arguments")
		}
		if args.IsEOF() {
			// No keywords supplied, the common call shape: every key formal
			// binds nil. Same checks, same order, same results as the general
			// path below, without its keyword map and key-order slice.
			for _, key := range keyCells {
				if strings.HasPrefix(key.Str, MetaArgPrefix) {
					return env.Errorf("function formal argument list contains a control symbol at an invalid location: %v", argSym.Str)
				}
				if lerr := put(key, Nil()); lerr.IsError() {
					return lerr
				}
			}
			return Nil()
		}
		if len(keyCells) <= maxSmallKeyFormals {
			return env.bindSmallKeyArgs(argSym, keyCells, args, put)
		}
		keymap := make(map[string]*LVal, len(keyCells))
		keys := make([]string, 0, len(keyCells))
		for !args.IsEOF() {
			key := args.Advance()
			val := args.Advance()
			if key.Type != LSymbol {
				return env.Errorf("argument is not a keyword: %v", key.Type)
			}
			if !isKeyword(key.Str) {
				return env.Errorf("argument is not a keyword: %v", key.Str)
			}
			keymap[key.Str[1:]] = val
			keys = append(keys, key.Str[1:])
		}
		for _, key := range keyCells {
			if strings.HasPrefix(key.Str, MetaArgPrefix) {
				return env.Errorf("function formal argument list contains a control symbol at an invalid location: %v", argSym.Str)
			}
			val, ok := keymap[key.Str]
			if !ok {
				if lerr := put(key, Nil()); lerr.IsError() {
					return lerr
				}
				continue
			}
			delete(keymap, key.Str)
			if lerr := put(key, val); lerr.IsError() {
				return lerr
			}
		}
		if len(keymap) > 0 {
			// Scan through keys in the order they were given to provide a
			// logical, deterministic error message.
			for _, k := range keys {
				_, ok := keymap[k]
				if ok {
					return env.Errorf("unrecognized keyword argument: %v", k)
				}
			}
		}
		return Nil()
	case argSym.Str == OptArgSymbol:
		if formals.IsEOF() {
			return env.Errorf("function formal argument list contains a control symbol at an invalid location: %v", argSym.Str)
		}
		for !formals.IsEOF() {
			argSym = formals.Peek()
			if strings.HasPrefix(argSym.Str, MetaArgPrefix) {
				return Nil()
			}
			formals.Advance()
			var val *LVal
			if args.IsEOF() {
				// No arguments left so we bind the optional arg to nil.
				val = Nil()
			} else {
				val = args.Advance()
			}
			if lerr := put(argSym, val); lerr.IsError() {
				return lerr
			}
		}
		return Nil()
	case argSym.Str == VarArgSymbol:
		symbols := formals.Rest()
		if len(symbols) != 1 {
			return env.Errorf("function formal argument list contains a control symbol at an invalid location: %v", argSym.Str)
		}
		argSym = symbols[0]
		if strings.HasPrefix(argSym.Str, MetaArgPrefix) {
			return env.Errorf("function formal argument list contains a control symbol at an invalid location: %v", argSym.Str)
		}
		return putVarArgs(argSym, QExpr(args.Rest()))
	case strings.HasPrefix(argSym.Str, MetaArgPrefix):
		return env.Errorf("function formal argument list contains invalid control symbol ``%s''", argSym.Str)
	default:
		if args.IsEOF() {
			return fun
		}
		// This is a normal (required) argument symbol.  Pull a value out of
		// args and bind it.
		return put(argSym, args.Advance())
	}
}

type argParser struct {
	args []*LVal
	i    int
}

func (p *argParser) Pos() int {
	return p.i
}

func (p *argParser) Len() int {
	return len(p.args)
}

func (p *argParser) Rem() int {
	return len(p.args) - p.i
}

func (p *argParser) IsEOF() bool {
	return p.i >= len(p.args)
}

func (p *argParser) Advance() *LVal {
	v := p.args[p.i]
	p.i += 1
	return v
}

func (p *argParser) Peek() *LVal {
	return p.args[p.i]
}

func (p *argParser) Rest() []*LVal {
	v := p.args[p.i:]
	p.i = len(p.args)
	return v
}

func isKeyword(sym string) bool {
	return strings.HasPrefix(sym, ":")
}
