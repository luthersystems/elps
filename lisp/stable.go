// Copyright © 2026 The ELPS authors

package lisp

// Stable functions: a mark that lets a host call a Lisp callback once and
// reuse the answer.
//
// Why this exists.  A host builtin that takes a callback often calls it
// more than once for the same input.  substrate's merged toset page peeks
// every set with the caller's filter before it takes an element, so each
// element is filtered once per peek; a depth-first search asks a node's id
// twice.  The host cannot keep the first answer, because nothing tells it
// that the second call would give the same one: the callback is arbitrary
// Lisp and may write the ledger, mutate a value it captured, or draw from
// the csprng.  Phyla worked around this by caching results themselves,
// which costs a mutation of their own.
//
// The design (luthersystems/elps, "a pure primitive for ELPS"):
//
//   - (stable f) returns f marked stable.  The mark is a promise: while the
//     function runs it may read anything, the host's state included, but
//     changes nothing that outlives the call.  PostgreSQL calls the same
//     promise STABLE: "cannot modify the database and is guaranteed to
//     return the same results given the same arguments for all rows within
//     a single statement".  Here the statement is one host builtin call.
//
//   - The promise is CHECKED, not trusted.  A host calls a stable callback
//     through LEnv.CallStable, and for that call's dynamic extent every
//     builtin, macro and special operator the evaluator calls must have an
//     effect class that cannot change state (Effect.Stable).  Anything else
//     raises the impure-call condition before the builtin runs, so the
//     forbidden effect never happens.  The check depends only on the code,
//     its arguments and the state it reads, so every peer of a ledger
//     refuses at the same step.
//
//   - Effect classes live on the builtin (funData.effect), set at
//     registration from the definition's Effect method.  The zero class is
//     EffectUnclassified, which is refused: a host builtin nobody has
//     classified can never break the promise, and the refusal names it.
//
//   - A Lisp function needs no class.  Its body runs through the evaluator,
//     which checks each builtin it reaches.  So stable code may call any
//     Lisp function, and higher-order builtins (map, foldl, funcall, apply)
//     are stable: the callbacks they run are checked as they run.  That is
//     why composing stable functions is stable without anyone proving it.
//
//   - The check runs inside CallStable, where a host relies on the
//     promise, and when a core builtin calls a marked callback (see
//     "Marked callbacks of the core builtins" below).  A stable function
//     called directly from Lisp runs unchecked, exactly as it did before it
//     was marked.  A host
//     that reuses answers changes how many times the callback runs, and so
//     its step count: that is why the reuse is opt-in, through the mark,
//     and never inferred.
//
// This first version forbids every mutation, set! of a local binding and
// assoc! on a map the function built itself included.  A later version can
// allow mutating values the call itself created; that only relaxes the
// rule, so no program that works now breaks.

// Effect classifies what calling a builtin, macro or special operator may
// do.  Only the classes for which Stable reports true may run inside
// LEnv.CallStable.
type Effect uint8

const (
	// EffectUnclassified is the zero class: nobody has said what the
	// builtin does, so a stable function may not call it.
	EffectUnclassified Effect = iota
	// EffectPure builtins compute their result from their arguments and
	// raise errors; they read and change nothing else.  A higher-order
	// builtin is pure: the callbacks it calls are checked as they run.
	EffectPure
	// EffectReads builtins read state the call does not own, such as the
	// host's ledger or a runtime setting, and change nothing.
	EffectReads
	// EffectLogs builtins write diagnostics only: logs, trace spans,
	// debug output.  Nothing a program can read back depends on them.
	EffectLogs
	// EffectMutates builtins change a value or a binding in place
	// (assoc!, append!, set!).
	EffectMutates
	// EffectWrites builtins change state outside any value: global
	// bindings, packages, counters, the host's ledger, a random stream.
	EffectWrites
	// EffectChecked builtins run inside a stable call and refuse their own
	// state changes: while Runtime.InStable reports true they raise
	// LEnv.ImpureCall instead of mutating or writing.  It exists for an
	// object whose one function value both reads and writes, chosen by a
	// message argument, such as a host's storage index answering 'get and
	// 'put.  A per-builtin class cannot tell those calls apart, so the
	// builtin checks the message itself.
	EffectChecked
)

var effectNames = [...]string{
	EffectUnclassified: "unclassified",
	EffectPure:         "pure",
	EffectReads:        "reads",
	EffectLogs:         "logs",
	EffectMutates:      "mutates",
	EffectWrites:       "writes",
	EffectChecked:      "checked",
}

// String returns the class's name.
func (e Effect) String() string {
	if int(e) < len(effectNames) {
		return effectNames[e]
	}
	return "unknown"
}

// Stable reports whether a builtin of class e may run inside
// LEnv.CallStable: pure, reads, logs or checked.
func (e Effect) Stable() bool {
	return e == EffectPure || e == EffectReads || e == EffectLogs || e == EffectChecked
}

// CondImpureCall is the condition a builtin call raises when a stable
// function, run through LEnv.CallStable, reaches a builtin whose effect
// class may change state.  The builtin does not run.
//
// Like internal-panic, it is not caught by ignore-errors, try or the
// catch-all condition handler, and an error from a with-cleanup cleanup
// form does not replace it: it reports a broken promise, which a program
// must fix rather than recover from.  A handler that names impure-call
// explicitly catches it: the builtin did not run, so nothing needs undoing.
// define-condition cannot name it.
const CondImpureCall = "impure-call"

// builtinEffectful is the optional interface a builtin definition
// implements to declare its effect class.
type builtinEffectful interface {
	Effect() Effect
}

// builtinEffect returns def's effect class, or EffectUnclassified when
// neither def nor a definition it wraps declares one.  The outermost
// declaration wins, so WithEffect can reclassify a definition that already
// carries a class.  The walk matters because DropsArgList and FreeKeywords
// hide the wrapped definition's methods: without it, marking a builtin
// DropsArgList would silently make it unclassified.
func builtinEffect(def LBuiltinDef) Effect {
	for def != nil {
		if e, ok := def.(builtinEffectful); ok {
			return e.Effect()
		}
		w, ok := def.(wrappingDef)
		if !ok {
			break
		}
		def = w.wrappedDef()
	}
	return EffectUnclassified
}

// WithEffect gives def the effect class e, which decides whether stable code
// may call it (see CallStable).  A host classifies its builtins this way
// before registering them; a builtin it leaves unclassified is refused in
// stable code, so forgetting a builtin fails safe.  The returned definition
// wraps def, as DropsArgList and FreeKeywords do, and composes with both in
// any order: a type assertion to def's concrete type fails on it.  Name,
// Formals, Eval and Docstring forward to def.
//
// The class is a promise the host makes about the Go code.  elps cannot check
// it: a builtin classed Pure that writes to the ledger breaks the guarantee
// stable gives.
func WithEffect(def LBuiltinDef, e Effect) LBuiltinDef {
	return effectDef{LBuiltinDef: def, effect: e}
}

type effectDef struct {
	LBuiltinDef
	effect Effect
}

// Docstring forwards the wrapped definition's docstring.
func (d effectDef) Docstring() string {
	return builtinDocstring(d.LBuiltinDef)
}

// Effect returns the class WithEffect gave the definition.
func (d effectDef) Effect() Effect { return d.effect }

func (d effectDef) wrappedDef() LBuiltinDef { return d.LBuiltinDef }

// IsStable reports whether v is a function that (stable f) marked.
func IsStable(v *LVal) bool {
	return v != nil && v.Type == LFun && v.stable
}

// CallStable calls the stable function fn with already-evaluated args, as
// CallValue does, and checks the promise the mark makes: until the call
// returns, a call to a builtin, macro or special operator whose effect
// class is not Stable raises impure-call instead of running.  A host calls
// a callback through CallStable when it means to call the callback once
// and reuse the answer, and only then.
//
// It returns an error when fn is not stable.  Calls nest: a stable
// function that itself calls a host builtin which calls another stable
// callback stays checked throughout.
func (env *LEnv) CallStable(fn *LVal, args ...*LVal) (*LVal, error) {
	if !IsStable(fn) {
		if err := env.CheckCallable(fn); err != nil {
			return nil, err
		}
		return nil, errorOf(env.Errorf("function is not stable"))
	}
	r := env.Runtime
	defer r.exitStable(r.enterStable())
	return env.CallValue(fn, args...)
}

// stableSaved is what a stable call hides of the expansions around it.
type stableSaved struct {
	expanding, dataExpand int
}

// enterStable turns the guard on for one stable call and returns what
// exitStable needs to put back.  Only an expansion the stable call itself
// starts may gensym (see builtinGensym), so an expansion around this call
// does not count: both counts start again at zero.
func (r *Runtime) enterStable() stableSaved {
	r.stableDepth++
	saved := stableSaved{r.stableExpanding, r.stableDataExpand}
	r.stableExpanding, r.stableDataExpand = 0, 0
	return saved
}

// exitStable ends the stable call enterStable began.
func (r *Runtime) exitStable(saved stableSaved) {
	r.stableDepth--
	r.stableExpanding, r.stableDataExpand = saved.expanding, saved.dataExpand
}

// enterDataExpansion marks a macroexpand builtin that the stable call's own
// code runs, whose expansion is returned as data, so gensym may not name
// its temporaries (builtinGensym).  A macroexpand a macro's expander runs
// is not counted: its result is part of that macro's expansion, which is
// code, as an ordinary expansion's is.  It reports whether it counted one,
// for exitDataExpansion.
func (r *Runtime) enterDataExpansion() bool {
	if !r.InStable() || r.stableExpanding != 0 {
		return false
	}
	r.stableDataExpand++
	return true
}

// exitDataExpansion undoes enterDataExpansion.
func (r *Runtime) exitDataExpansion(counted bool) {
	if counted {
		r.stableDataExpand--
	}
}

// Marked callbacks of the core builtins.
//
// Why.  A comparator, key function or predicate that changes state breaks
// the builtin that calls it, and quietly: a comparator that appends to a
// list it captured, or counts its calls, gives a sort order that depends
// on how many comparisons the sort made.  The comparator-mutation lint
// check finds the plain cases before the code runs.  When the program
// marks the callback stable, it has made the promise in writing, so the
// builtin checks it as it calls: map, foldl, foldr, select, reject,
// stable-sort (its comparator and its key function),
// insert-sorted, search-sorted, all? and any? call a marked callback with
// the guard on, as CallStable does, and the first builtin that could
// change state raises impure-call where the mistake is.
//
// An unmarked callback runs exactly as before, with no check and no extra
// cost but a flag test.  A marked one is held to the promise its mark
// already made: stable is new in this release, so no released program
// relied on a marked callback running unchecked.  The builtin
// still calls the callback every time: elps reuses no answer.  Only
// callbacks count.  funcall, apply, a threading step and a handler call a
// function as the call form would, and a stable function called directly
// runs unchecked (see the package comment above).

// callStableCallback calls the marked callback fun, as callValueFunction
// does, with the stable guard on.
func (env *LEnv) callStableCallback(fun, args *LVal) *LVal {
	r := env.Runtime
	defer r.exitStable(r.enterStable())
	return env.callValueFunction(fun, args)
}

// callValueCallback is callValueFunction for a callback a builtin was
// handed: a marked one runs with the stable guard on.
func (env *LEnv) callValueCallback(fun, args *LVal) *LVal {
	if IsStable(fun) {
		return env.callStableCallback(fun, args)
	}
	return env.callValueFunction(fun, args)
}

// InStable reports whether a call through LEnv.CallStable is in progress.
func (r *Runtime) InStable() bool {
	return r.stableDepth > 0
}

// builtinImpureCall stands in for a builtin the evaluator refused inside
// CallStable (LEnv.call).  It runs in the refused builtin's place, after
// its frame is pushed, so the top frame names it.
func builtinImpureCall(env *LEnv, _ *LVal) *LVal {
	name := "a builtin"
	if f := env.Runtime.Stack.Top(); f != nil {
		if n := f.QualifiedFunName(); n != "" {
			name = n
		}
	}
	return env.ImpureCall(name)
}

// ImpureCall returns the impure-call error the guard raises, for what, the
// name of the call refused: "pkg:name", or "pkg:name 'put" for one message
// of an object.  An EffectChecked builtin returns it, instead of changing
// state, while Runtime.InStable reports true.  The error is the guard's own,
// so the catch forms let it through in the same way.
func (env *LEnv) ImpureCall(what string) *LVal {
	lerr := env.newErrorConditionf(CondImpureCall,
		"%s may change state, so a stable function cannot call it", what)
	if stack, ok := lerr.Native.(*CallStack); ok {
		stack.impure = true //elps:mutates the stack newErrorConditionf just copied for this error, which nothing else holds
	}
	return env.notifyError(lerr)
}

// FunEffect gives v, a Go function value its caller has just built with
// FunInPackage, FunInPackageDoc or Fun, the effect class e, and returns v.
// A function value made at run time is not registered, so nothing else
// classifies it, and an unclassified one is refused in a stable call.  Call
// it before the value is shared: it changes v's function data.  It does
// nothing to a value that is not a Go function.  A CapturedFun takes its
// class in its Effect field instead.
func FunEffect(v *LVal, e Effect) *LVal {
	if v == nil || v.Type != LFun {
		return v
	}
	if fd := v.funData(); fd != nil && fd.builtin != nil && !fd.shared {
		fd.effect = e //elps:mutates the function data of a value the caller just built, before it is shared
	}
	return v
}

// EffectOf returns the effect class of v, a Go function value, and true.
// For any other value, a Lisp function included, it returns
// EffectUnclassified and false: the guard checks a Lisp function's body as
// it runs, so the function has no class of its own.  A host or library
// that calls a Go function value directly, not through the evaluator, uses
// it to apply the guard itself: such a call never reaches LEnv.call, so
// nothing else would refuse an unclassified function inside CallStable.
func EffectOf(v *LVal) (Effect, bool) {
	if v == nil || v.Type != LFun {
		return EffectUnclassified, false
	}
	fd := v.funData()
	if fd == nil || fd.builtin == nil {
		return EffectUnclassified, false
	}
	return fd.effect, true
}

// isImpureCall reports whether error val is an impure-call that the catch
// forms must let through.
//
// A refusal the guard raised (ImpureCall marks its stack) is let through
// everywhere.  It still is after the stable call returns: a builtin that
// called a marked callback, or a host's CallStable, hands it back to code
// outside the stable call, and an ignore-errors there would otherwise drop
// the broken promise without a word.
//
// An impure-call a program wrote, (error 'impure-call ...), is let through
// only inside a stable call, which only the stable function's own code can
// do and which ends at the stable call like any other error.  Outside one it
// stays an ordinary condition that ignore-errors contains, as a forged
// internal-panic does (IsInternalPanic): a program cannot make an error no
// handler stops.  The name is compared exactly: DefineCondition refuses
// impure-call, so no condition can inherit the exemption.
func isImpureCall(rt *Runtime, val *LVal) bool {
	if val.Str != CondImpureCall {
		return false
	}
	return rt.stableDepth != 0 || isGuardImpureCall(val)
}

// isGuardImpureCall reports whether val is an impure-call the stable guard
// raised (LEnv.ImpureCall marks its stack), not one a program wrote.
func isGuardImpureCall(val *LVal) bool {
	if !val.IsError() || val.Str != CondImpureCall {
		return false
	}
	stack, ok := val.Native.(*CallStack)
	return ok && stack != nil && stack.impure
}

// keepsIdentityWrapped reports whether the error val keeps its identity when
// a host wraps it in a Go error (ErrorCondition, ConditionOf): a host fault
// and a broken stable promise must reach the program as what they are.
func keepsIdentityWrapped(val *LVal) bool {
	return IsInternalPanic(val) || isGuardImpureCall(val)
}

// builtinStable is (stable f).
func builtinStable(env *LEnv, args *LVal) *LVal {
	f := args.Cells[0]
	if f.Type != LFun {
		return env.Errorf("argument is not a function: %v", f.Type)
	}
	if f.IsSpecialFun() {
		return env.Errorf("argument is not a regular function: %v", f.FunType)
	}
	return MarkStable(f)
}

// MarkStable returns f marked stable, as (stable f) does: f itself when it
// is already marked, else a new header over the same function data, so the
// caller's f stays unmarked and a registered builtin's header, which a
// template shares, is never written.  It returns nil when f is not a
// regular function.
//
// It exists for a host that rebuilds a function value from saved data,
// such as the durable JSON decoder: the mark lives on the header, so a
// decoder that resolves the function by name gets an unmarked header and
// must mark it again.  The mark is the program's promise, so mark only a
// function the program marked when it was saved.
func MarkStable(f *LVal) *LVal {
	if f == nil || f.Type != LFun || f.IsSpecialFun() {
		return nil
	}
	if f.stable {
		return f
	}
	cp := &LVal{}
	*cp = *f
	cp.stable = true
	return cp
}

// UnmarkStable returns f without the stable mark: f itself when it is not
// marked, else a new header over the same function data with the mark
// cleared.  It exists for the durable JSON decoder.  A saved function that
// was not marked is written by the name of a global, and that global may
// hold a stable copy of it; the loaded function must not gain a promise
// the program never made for it.
func UnmarkStable(f *LVal) *LVal {
	if f == nil || f.Type != LFun || !f.stable {
		return f
	}
	cp := &LVal{}
	*cp = *f
	cp.stable = false
	return cp
}

// builtinStableP is (stable? v).
func builtinStableP(_ *LEnv, args *LVal) *LVal {
	return Bool(IsStable(args.Cells[0]))
}

// SetBuiltinEffect sets the effect class of the builtin, macro or special
// operator registered as pkg:name in this runtime, and reports whether it
// found one it may change.  A host classifies its builtins at setup, before
// it publishes a template; a value a template shares cannot be changed, and
// neither can one a VM inherited from its template.  Prefer declaring the
// class on the definition with WithEffect, so the class sits next to the
// code it describes.
func (r *PackageRegistry) SetBuiltinEffect(pkg, name string, e Effect) bool {
	if r == nil {
		return false
	}
	fn := r.builtins.ownLookup(builtinKey{pkg, name})
	if fn == nil {
		return false
	}
	fd := fn.funData()
	if fd == nil || fd.shared {
		return false
	}
	fd.effect = e //elps:mutates the runtime's own registration record, at setup, before any template shares it
	return true
}

// BuiltinEffect returns the effect class of the builtin, macro or special
// operator registered as pkg:name, and false when none is registered.
func (r *PackageRegistry) BuiltinEffect(pkg, name string) (Effect, bool) {
	fn := r.RegisteredBuiltin(pkg, name)
	if fn == nil {
		return EffectUnclassified, false
	}
	return fn.funData().effect, true
}

// EachBuiltinEffect calls f with the package, name and effect class of
// every current registration, in registration order.  A host's tests use
// it to find builtins nobody has classified.  In a lazy VM it builds every
// builtin's value, so call it on a source runtime or in a test.
func (r *PackageRegistry) EachBuiltinEffect(f func(pkg, name string, e Effect)) {
	if r == nil {
		return
	}
	for _, fn := range r.builtins.current() {
		fd := fn.funData()
		k := registrationKey(fd.reg)
		f(k.pkg, k.name, fd.effect)
	}
}

// Effect returns the effect class of a core definition, from langEffects.
// A definition a host added with RegisterDefaultBuiltin, RegisterDefaultMacro
// or RegisterDefaultSpecialOp is unclassified, whatever its name: a host may
// register its own when or help there, and lisp's class says nothing about
// the host's code.  The host classifies it with SetBuiltinEffect.
func (fun *langBuiltin) Effect() Effect {
	if hostDefaults[fun] {
		return EffectUnclassified
	}
	return langEffects[fun.name]
}

// hostDefaults holds the definitions the RegisterDefault functions added.
// Like the tables they append to, it is written only at package
// initialisation, before any environment exists.
//
//elpsvet:allow set of the user-registered default definitions; keys are the same sealed-formals definitions userBuiltins, userMacros and userSpecialOps hold, and nothing is read through the map but membership
var hostDefaults = map[*langBuiltin]bool{}

// langEffects classifies the builtins, macros and special operators of
// package lisp.  A name missing here is unclassified, so a stable function
// may not call it; TestLangEffectsComplete lists every registration and
// fails on one that is neither here nor in its list of deliberate gaps.
//
// Macros are pure: expansion builds a form, and the form's own calls are
// checked when they run.  The definers (defun, defmacro, defconst, deftype)
// are classed as writes anyway, so a stable function that defines a
// global is refused at the definer, where the message makes sense.
// LangEffect returns the effect class of the builtin, macro or special
// operator registered as lisp:name, and whether package lisp registers one
// by that name with a class.  It exists for static checks, such as the
// linter's stable-mutation, that must know which calls a stable function
// would be refused without running it.  A host's own builtins are not
// here: their class is on their definitions (WithEffect).
func LangEffect(name string) (Effect, bool) {
	e, ok := langEffects[name]
	return e, ok
}

var langEffects = map[string]Effect{
	// Arithmetic, comparison and predicates.
	"*": EffectPure, "+": EffectPure, "-": EffectPure, "/": EffectPure,
	"<": EffectPure, "<=": EffectPure, "=": EffectPure, ">": EffectPure, ">=": EffectPure,
	"mod": EffectPure, "pow": EffectPure, "max": EffectPure, "min": EffectPure,
	"array?": EffectPure, "bool?": EffectPure, "bytes?": EffectPure, "float?": EffectPure,
	"int?": EffectPure, "list?": EffectPure, "nil?": EffectPure, "number?": EffectPure,
	"sorted-map?": EffectPure, "string?": EffectPure, "symbol?": EffectPure,
	"tagged-value?": EffectPure, "true?": EffectPure, "vector?": EffectPure,
	"empty?": EffectPure, "equal?": EffectPure, "not": EffectPure, "key?": EffectPure,
	"symbol=": EffectPure, "string<": EffectPure, "string<=": EffectPure,
	"string=": EffectPure, "string>": EffectPure, "string>=": EffectPure,
	"type": EffectPure, "type?": EffectPure, "condition-is?": EffectPure,
	"stable?": EffectPure,

	// Sequences and maps that build new values.
	"append": EffectPure, "append-bytes": EffectPure, "aref": EffectPure,
	"assoc": EffectPure, "dissoc": EffectPure, "car": EffectPure, "cdr": EffectPure,
	"concat": EffectPure, "cons": EffectPure, "copy": EffectPure, "first": EffectPure,
	"second": EffectPure, "rest": EffectPure, "nth": EffectPure, "get": EffectPure,
	"insert-index": EffectPure, "insert-sorted": EffectPure, "keys": EffectPure,
	"length": EffectPure, "list": EffectPure, "make-sequence": EffectPure,
	"reverse": EffectPure, "search-sorted": EffectPure, "slice": EffectPure,
	"sorted-map": EffectPure, "vector": EffectPure, "zip": EffectPure,
	"unpack": EffectPure, "user-data": EffectPure, "identity": EffectPure,

	// Conversion and formatting.
	"to-bytes": EffectPure, "to-float": EffectPure, "to-int": EffectPure,
	"to-string": EffectPure, "format-string": EffectPure,

	// Higher-order: the callbacks are checked as they run.
	"all?": EffectPure, "any?": EffectPure, "apply": EffectPure,
	"compose": EffectPure, "flip": EffectPure, "foldl": EffectPure,
	"foldr": EffectPure, "funcall": EffectPure, "map": EffectPure,
	"reject": EffectPure, "select": EffectPure, "new": EffectPure,
	"eval": EffectPure, "stable": EffectPure,

	// Errors.
	"error": EffectPure, "rethrow": EffectPure, "error-message": EffectPure,
	"error-stack": EffectPure,

	// Code as data.
	"macroexpand": EffectPure, "macroexpand-1": EffectPure,
	"macroexpand-all": EffectPure, "macroexpand-all-lowered": EffectPure,
	"builtin-name": EffectPure,

	// Reads of the runtime.
	"builtin": EffectReads,

	// Diagnostics.
	"debug-print": EffectLogs, "debug-stack": EffectLogs, "help": EffectLogs,

	// Special operators and macros that only control evaluation.
	"and": EffectPure, "or": EffectPure, "if": EffectPure, "cond": EffectPure,
	"when": EffectPure, "unless": EffectPure, "progn": EffectPure,
	"let": EffectPure, "let*": EffectPure, "flet": EffectPure, "labels": EffectPure,
	"macrolet": EffectPure, "lambda": EffectPure, "expr": EffectPure,
	"function": EffectPure, "quote": EffectPure, "quasiquote": EffectPure,
	"qualified-symbol": EffectPure, "match": EffectPure, "dotimes": EffectPure,
	"while": EffectPure, "thread-first": EffectPure, "thread-last": EffectPure,
	"default": EffectPure, "get-default": EffectPure, "assert": EffectPure,
	"handler-bind": EffectPure, "ignore-errors": EffectPure, "try": EffectPure,
	"with-cleanup": EffectPure,

	// In-place mutation.
	"append!": EffectMutates, "append-bytes!": EffectMutates,
	"assoc!": EffectMutates, "dissoc!": EffectMutates, "set!": EffectMutates,
	"stable-sort": EffectMutates, // sorts a mutable list in place

	// Global state.
	"set": EffectWrites, "defun": EffectWrites, "defmacro": EffectWrites,
	"defconst": EffectWrites, "deftype": EffectWrites,
	"define-condition": EffectWrites, "export": EffectWrites,
	"in-package": EffectWrites, "use-package": EffectWrites,
	"load-bytes": EffectWrites, "load-file": EffectWrites,
	"load-string": EffectWrites,
	// gensym checks itself: it may run while a macro inside the stable
	// call expands, and nowhere else in one (builtinGensym).
	"gensym": EffectChecked,
	// Both expand with a fresh name from the runtime's symbol counter.
	// trace's names a let variable that is gone when its code returns, so
	// it follows the rule of a user macro that calls gensym and checks
	// itself (LEnv.expansionGenSym).  curry-function's is the parameter of
	// the closure it returns: a stable function that returned the closure
	// would give an answer that depends on the counter, so it is refused.
	"curry-function": EffectWrites, "trace": EffectChecked,
}
