// Copyright © 2018 The ELPS authors

package lisp

import (
	"errors"
	"fmt"
	"math"
	"strconv"
	"strings"
)

//elpsvet:allow user-registered special-op table; formals are sealed (see sealDefaultFormals init in builtins.go / RegisterDefaultSpecialOp) and shared via registrationFormals (env.go AddSpecialOps)
var userSpecialOps []*langBuiltin

//elpsvet:allow default special-op table; formals are sealed (see sealDefaultFormals init in builtins.go / RegisterDefaultSpecialOp) and shared via registrationFormals (env.go AddSpecialOps)
var langSpecialOps = []*langBuiltin{
	{"function", Formals("name"), opFunction,
		`Returns the function bound to the given symbol without calling
		it. This is the operator behind the #' reader macro. Signals an
		error if the symbol is not bound to a function.`},
	{"set!", Formals("name", "expr"), opSetUpdate,
		`Mutates an existing variable binding. Evaluates expr and updates
		the binding of the quoted symbol name. Signals an error if the
		symbol is not already bound in any enclosing scope or the current
		package. Cannot rebind the constants true and false. After initialization,
		writes to the lisp package signal: cannot rebind lisp package binding: name.
		Unqualified builtin shadowing in your own package remains legal.`},
	{"assert", Formals("expr", VarArgSymbol, "message-format-args"), opAssert,
		`Evaluates the test expression exactly once and signals an error if
		the result is falsey. An optional message expression and formatting
		arguments, evaluated only on the failure path, customize the error
		message using {} placeholders. The message must produce a string and
		is evaluated before the formatting arguments.`},
	{"quote", Formals("expr"), opQuote,
		`Returns its argument unevaluated. This is the operator behind
		the ' prefix syntax.`},
	{"quasiquote", Formals("expr"), opQuasiquote,
		`Returns a quoted template in which (unquote expr) forms are
		evaluated and spliced in, and (unquote-splicing expr) forms are
		evaluated and their list elements are spliced in. All other
		subexpressions remain unevaluated. Raises an ordinary depth error
		when traversal exceeds 1000000 levels or the configured WithMaxValueDepth setting.`},
	{"lambda", Formals("formals", VarArgSymbol, "expr"), opLambda,
		`Returns an anonymous function. Formals is a list of parameter
		names that may include &optional, &rest, and &key markers.
		Malformed lists and duplicate parameter names are errors at creation.
		The blank name _ may repeat; it binds nothing and reading it is an
		error, as with Go's blank identifier.
		Each marker may occur once; &rest must have exactly one final name.
		Duplicate keyword arguments use the rightmost value, unlike Common Lisp.
		Parameter names must be symbols; naming true, false, or a keyword
		is an error at creation.
		The body expressions are evaluated in order and the last value
		is returned. A string literal as the first body expression
		serves as a documentation string.`},
	{"expr", Formals("pattern"), opExpr,
		`Creates an anonymous function from a template using positional
		placeholders: % for a single argument, %1 %2 etc. for numbered
		arguments, %&rest for variadic arguments. Returns a lambda
		whose formals are derived from the placeholders.`},
	{"thread-first", Formals("value", VarArgSymbol, "exprs"), opThreadFirst,
		`Threads a value through a series of function calls by inserting
		it as the first argument after the function name in each form.
		Evaluates the initial value once, before any step's function or
		arguments, then passes each result as data to the next step.
		A macro or special operator step gets the value as a quoted
		datum, as in (step 'value args...). Returns the result of the
		final form.`},
	{"thread-last", Formals("value", VarArgSymbol, "exprs"), opThreadLast,
		`Threads a value through a series of function calls by inserting
		it as the last argument in each form. Evaluates the initial value
		once, before any step's function or arguments, then passes each
		result as data to the next step. A macro or special operator step
		gets the value as a quoted datum, as in (step args... 'value).
		Returns the result of the final form.`},
	{"dotimes", Formals("control-sequence", VarArgSymbol, "exprs"), opDoTimes,
		`Iterates a body a fixed number of times. The control-sequence is
		(symbol count [result]) where count evaluates to an integer. The
		body is evaluated count times with symbol bound to 0, 1, ...,
		count-1. Returns the result expression (or () if omitted).`},
	{"labels", Formals("bindings", VarArgSymbol, "expr"), opLabels,
		`Binds locally-scoped named functions and evaluates the body.
		Each binding has the form (name formals &rest body). Unlike flet,
		all functions share the same scope so they may call each other
		and themselves recursively. Malformed lambda lists and duplicate parameter
		names are errors at creation. Duplicate function names are legal (the last
		binding wins), but lint warns. Returns the last body value.`},
	{"macrolet", Formals("bindings", VarArgSymbol, "expr"), opMacrolet,
		`Binds locally-scoped macros and evaluates the body. Each binding
		has the form (name formals &rest body). The macros do not share
		scope with each other. Malformed lambda lists and duplicate parameter
		names are errors at creation. Returns the last body value.`},
	{"flet", Formals("bindings", VarArgSymbol, "expr"), opFlet,
		`Binds locally-scoped named functions and evaluates the body.
		Each binding has the form (name formals &rest body). Functions
		cannot reference each other or recurse by name. Use labels for
		mutual or self-recursion. Malformed lambda lists and duplicate parameter
		names are errors at creation. Duplicate function names are legal (the last
		binding wins), but lint warns. Returns the last body value.`},
	{"let*", Formals("bindings", VarArgSymbol, "expr"), opLetSeq,
		`Creates local variable bindings evaluated sequentially, so each
		binding can refer to previously bound symbols. Repeated names are legal
		sequential rebinding and do not produce duplicate-binding lint warnings.
		The first argument is a list of [symbol value] pairs. In place of the
		symbol a binding may give a match pattern, such as [(list a b) v]: the
		value must match it, and its names are bound. A value that does not
		match raises match-error. Returns the last body value.`},
	{"let", Formals("bindings", VarArgSymbol, "expr"), opLet,
		`Creates local variable bindings evaluated in parallel. All value
		expressions are evaluated in the enclosing scope before any
		bindings are established. The first argument is a list of
		[symbol value] pairs. In place of the symbol a binding may give a match
		pattern, such as [(list a b) v]: the value must match it, and its names
		are bound. A value that does not match raises match-error. Duplicate
		names are legal (the last binding wins), but lint warns; use let* for
		sequential rebinding. Returns the last body value.`},
	{"progn", Formals(VarArgSymbol, "expr"), opProgn,
		`Evaluates its body forms sequentially and returns the value of
		the last form. Returns () if no forms are given.`},
	{"handler-bind", Formals("bindings", VarArgSymbol, "forms"), opHandlerBind,
		`Evaluates body forms with condition handlers in scope. The first
		argument is a list of (condition-type handler-fn) pairs. If a
		body form signals an error matching a condition type, the handler
		is called with the condition name and error data as values, without
		evaluating the data. Copying condition data beyond 1000000 levels
		(or the configured WithMaxValueDepth setting) raises an ordinary depth error
		that propagates to an outer handler: the copy failure keeps its own condition
		name rather than being reclassified. Go errors supply message strings. Source parse
		errors retain their parser condition names. An error raised by a handler
		propagates past this handler-bind and can be caught by an outer one.
		Handlers must be regular functions. A condition type also matches
		its descendants: 'error matches 'argument-error, which Go
		argument helpers raise for a bad argument, and define-condition adds parents. When
		several bindings match, the most specific one runs: the binding
		for the condition itself, else the one for its nearest ancestor,
		with 'condition last; bindings for the same type run in source
		order. Use the symbol 'condition to match any error. The internal-panic condition — a
		Go panic recovered from host code — is excluded from 'condition'
		and must be named explicitly to be intercepted. Returns () when
		there are no body forms, after validating the bindings. Like
		with-cleanup, blocks tail-call optimization across this form, even
		with empty bindings. Keep recursion outside the handler and handle
		each iteration's work inside it.`},
	{"ignore-errors", Formals(VarArgSymbol, "exprs"), opIgnoreErrors,
		`Evaluates body forms sequentially. If any form signals an error,
		evaluation stops and () is returned instead of propagating the
		error. Returns the last value if no error occurs. The conditions
		that stop an evaluation are never suppressed and always
		propagate: internal-panic (a Go panic recovered from host code,
		which signals a defect in that code), step-limit-exceeded,
		step-budget-exceeded and context-cancelled.`},
	{"try", Formals(VarArgSymbol, "exprs"), opTry,
		`Evaluates exprs in order and returns the value of the first one
		that does not signal an error. When an expr signals, its error is
		dropped and the next expr is evaluated. The last expr is not
		guarded: its value is returned and its error propagates, so a
		program can give a default value or raise its own error last.
		(try x) is x, and (try) returns (). A result of () or false is a
		success, unlike (or (ignore-errors x) y).
		The conditions that stop an evaluation are never caught and
		always propagate: internal-panic (a Go panic recovered from host
		code), step-limit-exceeded, step-budget-exceeded and
		context-cancelled. A fallback must not turn a stop into a value.
		Side effects of an expr that signals are not undone. Like
		ignore-errors, blocks tail-call optimization across this form.`},
	{"with-cleanup", Formals("cleanup", VarArgSymbol, "body"), opWithCleanup,
		`Evaluates the body forms, then always evaluates the cleanup forms
		-- whether the body returned normally or signalled. The first
		argument is a list of cleanup forms. Returns the last body value;
		cleanup values are discarded. Unlike handler-bind and
		ignore-errors it does not catch: an error keeps propagating after
		the cleanup has run. If a cleanup form itself signals, that error
		replaces the outcome already in flight and the remaining cleanup
		forms are skipped -- except over an internal-panic, which always
		wins and is never masked.`},
	{"cond", Formals(VarArgSymbol, "branch"), opCond,
		`Multi-way conditional. Each branch is a clause (test &rest body).
		Clauses are evaluated in order: for the first truthy test, the
		body forms are evaluated and the last value returned. Use else or
		:else as the test in the final clause to match unconditionally;
		either spelling in a non-final clause raises an error when reached.
		Returns () if no clause matches or the matching clause has no body.`},
	{"match", Formals("value", VarArgSymbol, "clause"), opMatch,
		`Pattern match. Evaluates value, then tries each clause
		(pattern [:when guard] body...) in order. For the first pattern
		that matches, and whose guard is truthy, the body forms are
		evaluated with the names the pattern binds, and the last value
		returned. A final (:else body...) clause matches anything.
		Returns () if no clause matches. Patterns: _ matches anything; a
		symbol matches anything and binds it; a number, string, keyword,
		true, false, () or 'sym matches an equal? value; (quote datum)
		matches an equal? datum; (list p... &rest r) matches a list;
		(vector p... &rest r) matches a vector, a 1-D array; with &rest,
		r gets a new list or vector of the remaining items;
		(sorted-map key p ...) matches a map with those keys; [name T]
		matches a value of type T; (T :field p ...) matches a value of
		type T with those fields. T is evaluated each time it is tried.
		Type patterns need a type library such as package s. A guard
		that is false goes on to the next clause; an error in a guard,
		a type expression or a pattern stops the match. A quoted list in
		a pattern is always [name T]; match a literal list with
		(list 'a 'b). A pattern that binds a name twice is an error.`},
	{"if", Formals("condition", "then", "else"), opIf,
		`Conditional branch. Evaluates condition; if truthy, evaluates
		and returns then, otherwise evaluates and returns else. All three
		arguments are required. Only one branch is evaluated.`},
	{"when", Formals("condition", VarArgSymbol, "body"), opWhen,
		`One-armed conditional. Evaluates condition; if truthy, evaluates
		the body forms in order and returns the last value (() when there
		is no body). If condition is falsey the body is not evaluated and
		() is returned. The last body form is in tail position. Equivalent
		to (if condition (progn body...) ()) without a macro expansion. A
		package may still define or import its own when, which shadows
		this operator there.`},
	{"unless", Formals("condition", VarArgSymbol, "body"), opUnless,
		`Inverse one-armed conditional. Evaluates condition; if falsey,
		evaluates the body forms in order and returns the last value (()
		when there is no body). If condition is truthy the body is not
		evaluated and () is returned. The last body form is in tail
		position. Equivalent to (if (not condition) (progn body...) ()).
		A package may still define or import its own unless, which
		shadows this operator there.`},
	{"default", Formals("value", "fallback"), opDefault,
		`Nil coalescing. Evaluates value exactly once; if it is not nil it
		is returned and fallback is not evaluated. Otherwise fallback is
		evaluated (in tail position) and its value returned. Note that
		only () counts as missing: false, 0 and "" are returned as-is. A
		package may still define or import its own default, which shadows
		this operator there.`},
	// get-default is a special operator, not a function, because it evaluates
	// the default expression only when the key is absent.  It was a macro
	// until luthersystems/elps#944; see opGetDefault.
	{"get-default", Formals("map", "key", "default"), opGetDefault,
		`Looks up key in a sorted-map, returning the associated value if
		found. If the key is not present or map is nil, evaluates and
		returns default. String and symbol keys with the same name are
		interchangeable, including in JSON-decoded maps. The default
		expression is evaluated only when needed (lazy evaluation), in
		tail position. The map and key expressions are evaluated once
		each, in that order.`},
	{"while", Formals("condition", VarArgSymbol, "body"), opWhile,
		`Loop. Evaluates condition; while it is truthy, evaluates the body
		forms in order and then re-evaluates condition. Always returns ().
		An error in condition or body stops the loop and propagates. Each
		turn counts against the evaluation limits: the step limit and
		context deadline when configured, and the tail-iteration limit
		(WithMaxTailIterations, on by default) as a runaway-loop backstop,
		so a while that never terminates stops as the equivalent
		tail-recursive loop would. The body introduces no new scope. A
		package may still define or import its own while, which shadows
		this operator there.`},
	{"or", Formals(VarArgSymbol, "expr"), opOr,
		`Short-circuit logical disjunction. Evaluates arguments left to
		right and returns the first truthy value. If no argument is
		truthy, returns the last value. Returns false with no arguments.`},
	{"and", Formals(VarArgSymbol, "expr"), opAnd,
		`Short-circuit logical conjunction. Evaluates arguments left to
		right and returns the first falsey value. If all arguments are
		truthy, returns the last value. Returns true with no arguments.
		The final argument preserves tail position if it is reached.`},
	{"help", Formals("var-name"), opHelp,
		`Prints documentation for the given variable name, as the calling
		code sees it: a lexical binding, a name in the current package, or a
		qualified name.  Functions have their signature and any docstring
		rendered.  Other variables have their types and current values
		printed.  The name is not evaluated.`},
	{"test", Formals("name", VarArgSymbol, "exprs"), opTest,
		`Defines a named test case. name must be a string. The body
		expressions are wrapped in a lambda, written in the current package
		like a defun body, and registered with the test suite for later
		execution. Use the testing package's assert macros inside the body
		to check conditions. Tests can only be defined while running tests:
		outside a test runner there is no test suite and test signals an
		error.`},
	{"benchmark", Formals("name", "args", VarArgSymbol, "exprs"), opBenchmark,
		`Defines a named benchmark. name must be a string. args is a
		list containing a single symbol that receives the iteration
		count. The body should use dotimes or similar to run the
		benchmarked code count times. Prefer benchmark-simple for
		simple cases. Like test, benchmark is only available while running
		tests.`},
	{"qualified-symbol", Formals("symbol"), opQualifiedSymbol,
		`Returns a quoted package-qualified symbol. If the symbol is
		already qualified (contains a colon), returns it as-is. Otherwise
		prepends the current package name (e.g. user:name).`},
}

// RegisterDefaultSpecialOp adds the given function to the list returned by
// DefaultSpecialOps.
func RegisterDefaultSpecialOp(name string, formals *LVal, fn LBuiltin) {
	def := &langBuiltin{name, sealedFormalsCopy(formals), fn, ""}
	hostDefaults[def] = true
	userSpecialOps = append(userSpecialOps, def)
}

// DefaultSpecialOps returns the default set of LBuiltinDef added to LEnv
// objects when LEnv.AddSpecialOps is called without arguments.
func DefaultSpecialOps() []LBuiltinDef {
	ops := make([]LBuiltinDef, 0, len(langSpecialOps)+len(userSpecialOps))
	for i := range langSpecialOps {
		// A host that registered its own operator under a name lisp gained
		// later keeps it; see lateSpecialOps.
		if lateSpecialOps[langSpecialOps[i].Name()] && hostRegistered(langSpecialOps[i].Name()) {
			continue
		}
		ops = append(ops, langSpecialOps[i])
	}
	for i := range userSpecialOps {
		ops = append(ops, userSpecialOps[i])
	}
	return ops
}

// lateSpecialOps names the special operators added to package lisp after
// hosts and programs had long supplied their own under the same names.  A
// host registration under one of these names replaces lisp's operator
// instead of colliding with it (RegisterDefaultSpecialOp, and AddBuiltins,
// AddMacros or AddSpecialOps into package lisp), so an embedding that
// defined its own when before lisp had one keeps initializing unchanged.
// help, test and benchmark joined lisp from packages help and testing in
// issue #736.
var lateSpecialOps = map[string]bool{"when": true, "unless": true, "while": true, "default": true, "help": true, "test": true, "benchmark": true}

// hostRegistered reports whether a host registered name through
// RegisterDefaultSpecialOp, RegisterDefaultMacro or RegisterDefaultBuiltin.
// Any kind counts: InitializeUserEnv adds macros, then special operators,
// then builtins, so a host's macro named like one of lisp's late operators
// would otherwise collide with it.
func hostRegistered(name string) bool {
	for _, table := range [][]*langBuiltin{userSpecialOps, userMacros, userBuiltins} {
		for _, def := range table {
			if def.Name() == name {
				return true
			}
		}
	}
	return false
}

// replaceableLateOp reports whether exist, found under name in pkg during a
// host registration, is lisp's own late special operator, which that
// registration may replace (see lateSpecialOps).
func replaceableLateOp(pkg *Package, name string, exist *LVal) bool {
	if pkg.Name != DefaultLangPackage || exist.Type != LFun || exist.Package() != DefaultLangPackage {
		return false
	}
	return lateSpecialOps[name] || lateMacros[name]
}

func opFunction(env *LEnv, args *LVal) *LVal {
	name := args.Cells[0]
	return env.GetFun(name)
}

func opSetUpdate(env *LEnv, args *LVal) *LVal {
	key, expr := args.Cells[0], args.Cells[1]
	if key.Type != LSymbol {
		return env.Errorf("first argument is not a symbol: %v", key.Type)
	}
	val := env.Eval(expr)
	if val.IsError() {
		return val
	}
	env.loc = key.loc()
	return env.UpdateFromLisp(key, val)
}

func opAssert(env *LEnv, args *LVal) *LVal {
	test := args.Cells[0]
	// Evaluate the original expression (docs/lang.md#assert). Copying would
	// redirect mutations to private runtime data and clear literal protection.
	ok := env.Eval(test)
	if ok.IsError() {
		return ok
	}
	if True(ok) {
		return Nil()
	}
	if len(args.Cells) == 1 {
		return env.Errorf("assertion failure: %s", test)
	}
	// The message is an expression too. Its evaluation and type check are
	// deferred until failure, before any formatting argument is evaluated.
	formatStr := env.Eval(args.Cells[1])
	if formatStr.IsError() {
		return formatStr
	}
	if formatStr.Type != LString {
		return env.Errorf("second argument is not a string: %v", formatStr.Type)
	}
	args.Cells[1] = formatStr //elps:mutates stores the evaluated message in this call's fresh arglist backing, not the original expression
	formatArgs := args.Cells[2:]
	for i := range formatArgs {
		formatArgs[i] = env.Eval(formatArgs[i]) //elps:mutates writes evaluated results into this call's arglist backing, which evalSExprCells allocates fresh per call
		if formatArgs[i].IsError() {
			return formatArgs[i]
		}
	}
	msg := builtinFormatString(env, SExpr(args.Cells[1:]))
	if msg.IsError() {
		return msg
	}
	return env.Error(errors.New(msg.Str))
}

func opQuote(env *LEnv, args *LVal) *LVal {
	if len(args.Cells) != 1 {
		return env.Errorf("one argument expected (got %d)", len(args.Cells))
	}
	// NOTE:  Racket seems to detect nested (quote ...) expressions when
	// quoting things.  That is, (quote (quote 3)) in Racket evaluates to ''3,
	// not '(quote 3).  We could try to dig into the quoted arguments to
	// determine if that were possible but it is unclear whether it's possible
	// for ``quote'' to resolve differently or for this macro to be called
	// under a different name.
	return Quote(args.Cells[0])
}

func opQuasiquote(env *LEnv, args *LVal) *LVal {
	// We need to find and unquote values in expr (possibly expr itself).
	expr := args.Cells[0]

	result := findAndUnquote(env, expr, 0)
	if result.IsError() {
		return result
	}

	// quasiquote will always return a quoted result.  It is a quoting
	// operation overall.
	return Quote(result)
}

func opLambda(env *LEnv, args *LVal) *LVal {
	formals, body := args.Cells[0], args.Cells[1:]
	// Construct the LVal and add env to the LEnv chain to get lexical scoping
	// (I think... -bmatsuo)
	lval := env.Lambda(formals, body)
	if lval.IsError() {
		lval.SetCallStack(env.Runtime.Stack.Copy())
	}
	return lval
}

// MaxExprFormals bounds the positional-placeholder index accepted by the
// `expr` special operator (the #^ reader macro).
//
// The index is read out of the source text and used directly as the length of
// the generated formals slice, so `#^(%N)` asks opExpr to construct N fresh
// symbols -- each an *LVal plus a fmt.Sprintf'd name -- from an input whose
// size is log10(N).  Measured on linux/amd64 that is ~136 bytes per formal, so
// the unbounded form reached `fatal error: out of memory` (a runtime.throw,
// which recover() cannot intercept and no handler-bind can contain) from 14
// bytes of source.
//
// This is deliberately a dedicated bound and NOT Runtime.MaxAlloc.  MaxAlloc's
// unit at every other call site is bytes of a buffer or elements of a slice
// the caller already holds; here one unit is a whole constructed value, so the
// two are ~130x apart in cost and no single number serves both.  The mismatch
// is visible in both directions: MaxAlloc's 10,000,000 default still permits
// ~1.3GB here, while a MaxAlloc of 8 -- reasonable for a byte buffer -- would
// reject `#^(list %9)`, an ordinary nine-argument lambda.
//
// 1024 is chosen against real programs rather than against memory: C's
// standard guarantees only 127 parameters (C99 5.2.4.1) and the JVM caps a
// method at 255, so a bound 4-8x above the most permissive mainstream limit
// cannot plausibly reject a program a human wrote, while capping this site at
// ~136KB.  It is a constant rather than a Runtime knob because it bounds a
// syntactic construct -- how many parameters a lambda literal may declare --
// which is not something an embedder's workload varies.
const MaxExprFormals = 1024

func opExpr(env *LEnv, args *LVal) *LVal {
	if args.Len() != 1 {
		return env.Errorf("one argument expected (got %d)", args.Len())
	}
	body := args.Cells[0]
	counts, countsErr := countExprArgs(body)
	n, short, nopt, vargs, err := counts.required, counts.short, counts.optional, counts.variadic, countsErr
	if err != nil {
		return env.Error(err)
	}
	formals := SExpr(nil)
	if short {
		formals.Cells = make([]*LVal, 1, 3)
		formals.Cells[0] = Symbol("%")
	} else {
		// countExprArgs has already range-checked every index it parsed, so
		// this is a defensive backstop rather than the primary guard: it keeps
		// the `make` from being reachable with a hostile length should a future
		// caller reach opExpr by another route.  A cap alone would not do --
		// `make([]*LVal, -1, 1)` panics, and a cap only rejects values ABOVE
		// it -- so the negative case is checked separately.
		if n < 0 || n > MaxExprFormals {
			return env.Errorf("expr argument index out of range: %d (max %d)", n, MaxExprFormals)
		}
		formals.Cells = make([]*LVal, n, n+2)
		for i := range formals.Cells {
			// Bounded by MaxExprFormals, but still checked: this loop
			// allocates per iteration, and a builtin that ignores the step
			// budget and the context deadline is exactly what made the
			// unbounded version of this site uninterruptible -- WithMaxSteps(10)
			// plus a 100ms deadline did not stop `#^(list %8000000)` until it
			// had run for 2.4s.  checkLimits costs two comparisons when no
			// limit is configured.
			if lerr := env.checkLimits(env.evalCtx); lerr != nil {
				return lerr
			}
			formals.Cells[i] = Symbol(fmt.Sprintf("%%%d", i+1))
		}
	}
	if nopt == 1 {
		formals.Cells = append(formals.Cells, Symbol(OptArgSymbol), Symbol("%"+OptArgSymbol))
	}
	// multiple optional args aren't supported currently
	if vargs {
		formals.Cells = append(formals.Cells, Symbol(VarArgSymbol), Symbol("%"+VarArgSymbol))
	}
	// The formals are synthesized from the placeholder names, so they carry
	// no location; locate them at the #^ form -- see the same step in
	// builtinCompose.  body is the operand the reader parsed and already has
	// one of its own.
	loc := env.loc.Copy()
	setSynthesizedSource(loc, formals)
	setSynthesizedSource(loc, formals.Cells...)
	return env.Lambda(formals, []*LVal{body})
}

// parseExprArgIndex parses the numeric part of an `expr` positional
// placeholder (`%3` -> 3) and range-checks it.
//
// It is a single function rather than an inline strconv.Atoi at each of
// countExprArgs' two branches because BOTH branches feed opExpr's formals
// slice length, and only one of them was reachable by the input that found
// this: `#^%-1` takes the bare-symbol branch, `#^(%555555591)` the s-expression
// branch.  Validating where the integer is parsed makes it impossible for a
// third placeholder syntax to be added without the check.
//
// Two separate rejections, because a cap only rejects values ABOVE it:
// a negative index reaches `make([]*LVal, -1, 1)`, which panics with
// "makeslice: len out of range", and an enormous one exhausts memory.
func parseExprArgIndex(numStr string) (int, error) {
	num, err := strconv.Atoi(numStr)
	if err != nil {
		// Includes the out-of-int64-range case (ErrRange), which Atoi
		// reports rather than silently truncating.
		return 0, fmt.Errorf("not an argument index: %s", numStr)
	}
	if num < 0 {
		return 0, fmt.Errorf("argument index must not be negative: %d", num)
	}
	if num > MaxExprFormals {
		return 0, fmt.Errorf("argument index %d exceeds the maximum of %d", num, MaxExprFormals)
	}
	return num, nil
}

// exprArgCounts holds an expression's required, optional and rest arguments.
type exprArgCounts struct {
	// required counts required arguments.
	required int
	// optional counts optional arguments.
	optional int
	// short reports the short argument spelling.
	short bool
	// variadic reports a rest argument.
	variadic bool
}

func countExprArgs(expr *LVal) (exprArgCounts, error) {
	var nargs int
	var nopt int
	var vargs bool
	if expr.quoted {
		return exprArgCounts{required: 0, short: false, optional: 0, variadic: false}, nil
	}
	switch expr.Type {
	case LSymbol:
		if !strings.HasPrefix(expr.Str, "%") {
			return exprArgCounts{required: 0, short: false, optional: 0, variadic: false}, nil
		}
		numStr := expr.Str[1:]
		if numStr == "" {
			return exprArgCounts{required: 1, short: true, optional: 0, variadic: false}, nil
		}
		if numStr == VarArgSymbol {
			return exprArgCounts{required: 0, short: false, optional: 0, variadic: true}, nil
		}
		if numStr == OptArgSymbol {
			// multple optional args aren't supported currently
			return exprArgCounts{required: 0, short: false, optional: 1, variadic: false}, nil
		}
		num, err := parseExprArgIndex(numStr)
		if err != nil {
			return exprArgCounts{required: 0, short: false, optional: 0, variadic: false}, fmt.Errorf("invalid expr argument symbol %s: %w", expr.Str, err)
		}
		return exprArgCounts{required: num, short: false, optional: 0, variadic: false}, nil
	case LSExpr:
		short := false
		for _, cell := range expr.Cells {
			// Only a symbol can be a placeholder.  A string keeps its text
			// in Str too, so without the type check "%1" in
			// #^(list "%1") would add a formal (luthersystems/elps#976).
			if cell.quoted || cell.Type != LSymbol {
				continue
			}
			if !strings.HasPrefix(cell.Str, "%") {
				continue
			}
			numStr := cell.Str[1:]
			if numStr == "" {
				if !short {
					if nargs > 0 {
						err := fmt.Errorf("invalid mixing of expr argument symbols: %s and %s",
							fmt.Sprintf("%%%d", nargs),
							cell.Str)
						return exprArgCounts{required: 0, short: false, optional: 0, variadic: false}, err
					}
					short = true
				}
				continue
			}
			if numStr == OptArgSymbol {
				nopt = 1 // multple optional args aren't supported currently
				continue
			}
			if numStr == VarArgSymbol {
				vargs = true
				continue
			}
			num, err := parseExprArgIndex(numStr)
			if err != nil {
				return exprArgCounts{required: 0, short: false, optional: 0, variadic: false}, fmt.Errorf("invalid expr argument symbol %s: %w", cell.Str, err)
			}
			if short {
				err := fmt.Errorf("invalid mix of expr argument symbols: %s and %s", "%", cell.Str)
				return exprArgCounts{required: 0, short: false, optional: 0, variadic: false}, err
			}
			if num > nargs {
				nargs = num
			}
		}
		return exprArgCounts{required: nargs, short: short, optional: nopt, variadic: vargs}, nil
	case LInt, LFloat, LString:
		return exprArgCounts{required: 0, short: false, optional: 0, variadic: false}, nil
	default:
		return exprArgCounts{required: 0, short: false, optional: 0, variadic: false}, fmt.Errorf("invalid internal expression type: %s", expr.Type)
	}
}

func opThreadLast(env *LEnv, args *LVal) *LVal {
	return threadValue(env, args, true)
}

func opThreadFirst(env *LEnv, args *LVal) *LVal {
	return threadValue(env, args, false)
}

func threadValue(env *LEnv, args *LVal, last bool) *LVal {
	val, exprs := args.Cells[0], args.Cells[1:]
	for _, expr := range exprs {
		if expr.Type != LSExpr || expr.quoted {
			return env.Errorf("expression argument is not a function call")
		}
		if expr.Len() < 1 {
			return env.Errorf("expression argument is nil")
		}
	}
	if len(exprs) == 0 {
		return env.Terminal(val)
	}
	val = env.Eval(val)
	if val.IsError() {
		return val
	}
	for i, expr := range exprs {
		fun := env.Eval(expr.Cells[0])
		if fun.IsError() {
			return fun
		}
		if fun.Type != LFun {
			return env.Errorf("thread step is not a function: %v", fun)
		}
		if fun.IsSpecialFun() {
			// A macro or special operator receives syntax, so the step
			// becomes a form with the value as a quoted datum.  Evaluating
			// that datum gives the value without running it as code.
			form := threadSpecialForm(fun, expr, val, last)
			if i == len(exprs)-1 {
				return env.Terminal(form)
			}
			val = env.Eval(form)
			if val.IsError() {
				return val
			}
			continue
		}
		// FunCall accepts values directly. Substituting val into an
		// evaluated expression would execute unquoted list or symbol data;
		// quoting it would change the observable quote depth.
		cells := make([]*LVal, 0, len(expr.Cells))
		if !last {
			cells = append(cells, val)
		}
		for _, arg := range expr.Cells[1:] {
			argval := env.Eval(arg)
			if argval.IsError() {
				return argval
			}
			cells = append(cells, argval)
		}
		if last {
			cells = append(cells, val)
		}
		if i == len(exprs)-1 {
			// Like builtinFunCall, the final invocation is terminal even
			// though its arguments have already been evaluated.
			env.Runtime.Stack.setTopTerminal(true)
		}
		// Restore the step's call site after evaluating its operands, as evalSExprCells does.
		env.loc = expr.loc()
		val = env.callValueFunction(fun, SExpr(cells))
		if val.IsError() {
			return val
		}
	}
	return val
}

// threadSpecialForm builds the form for a thread step whose head evaluated
// to the macro or special operator fun: (fun 'val args...) for
// thread-first and (fun args... 'val) for thread-last.  The step arguments
// stay unevaluated syntax, as they are in a direct call.  The form carries
// the location of the step.
func threadSpecialForm(fun, expr, val *LVal, last bool) *LVal {
	datum := threadDatum(val)
	cells := make([]*LVal, 0, len(expr.Cells)+1)
	cells = append(cells, fun)
	if !last {
		cells = append(cells, datum)
	}
	cells = append(cells, expr.Cells[1:]...)
	if last {
		cells = append(cells, datum)
	}
	form := SExpr(cells)
	form.SetSource(expr.loc().Copy())
	return form
}

// threadDatum returns an expression that evaluates to val without running
// it as code.  A quoted value, nil and a self-evaluating value are their
// own expression.  An unquoted symbol or non-empty list gets a quoted copy,
// like a datum written with '.  A value that is quoted already is not
// quoted again, so its quote depth does not change.
func threadDatum(val *LVal) *LVal {
	if val.quoted || val.IsNil() {
		return val
	}
	switch val.Type {
	case LSymbol, LSExpr, LQuote:
		return Quote(val)
	default:
		return val
	}
}

func opFlet(env *LEnv, args *LVal) *LVal {
	bindlist := args.Cells[0]
	fletenv := newEnvN(env, len(bindlist.Cells))
	args.Cells = args.Cells[1:] //elps:mutates decap of the per-call arglist header (evalSExprCells builds fresh backing per call) so we can call builtinProgn on args.
	if bindlist.Type != LSExpr {
		return env.Errorf("first argument is not a list: %s", bindlist.Type)
	}
	for _, bind := range bindlist.Cells {
		if bind.Type != LSExpr {
			return env.Errorf("first argument is not a list of function definitions")
		}
		if len(bind.Cells) < 2 {
			return env.Errorf("first argument is not a list of function definitions")
		}
		fenv := NewEnv(env) // lambdas in a flet get their own little environment
		name, formals, body := bind.Cells[0], bind.Cells[1], bind.Cells[2:]
		lval := fenv.Lambda(formals, body)
		if lval.IsError() {
			return lval
		}
		lerr := fletenv.Put(name, lval)
		if lerr.IsError() {
			return lerr
		}
	}
	return opProgn(fletenv, args)
}

func opDoTimes(env *LEnv, args *LVal) *LVal {
	ctrlseq := args.Cells[0]
	body := args.Cells[1:]
	if ctrlseq.Type != LSExpr {
		return env.Errorf("first argument is not a list: %v", ctrlseq.Type)
	}
	if ctrlseq.Len() > 3 {
		return env.Errorf("too many elements in control-sequence: %d", ctrlseq.Len())
	}
	if ctrlseq.Len() == 0 {
		return env.Errorf("missing symbol in control-sequence")
	}
	symbol := ctrlseq.Cells[0]
	if symbol.Type != LSymbol {
		return env.Errorf("control-sequence does not start with a symbol: %v", symbol.Type)
	}
	if ctrlseq.Len() < 2 {
		return env.Errorf("missing iteration count in control-sequence")
	}
	countexpr := ctrlseq.Cells[1]
	returnexpr := Nil()
	if ctrlseq.Len() == 3 {
		returnexpr = ctrlseq.Cells[2]
	}

	count := env.Eval(countexpr)
	if count.IsError() {
		return count
	}
	if count.Type != LInt {
		return env.Errorf("count did not evaluate to an int: %v", count.Type)
	}
	// Reuse one live binding deliberately; body closures share its final
	// value. See docs/lang.md#dotimes-and-captured-loop-variables for how to
	// capture a separate value on each turn with an inner let.
	loopenv := newEnvN(env, 1)
	n := 0
	for i := range count.Int {
		// Count a step for the TURN ITSELF, not just for the forms in the
		// body.  Without this, a dotimes with an EMPTY body evaluates nothing,
		// so it increments no counter and consults no context:
		// `(dotimes (i 1000000000))` ignored a 2s context deadline and a
		// 2,000,000-step budget alike and was still running 30s later, and
		// `(dotimes (i 2147483647))` measured 42s of uninterruptible CPU --
		// unbounded above, since count.Int can be MaxInt.  MaxSteps, MaxAlloc,
		// the stack limits and a context deadline were all blind to it, because
		// every one of them is only reached through Eval.  Found independently
		// by the evaluator and the stdlib fuzzers (issue #320, item B2).
		//
		// COST: exactly one extra step per turn.  As a FRACTION that depends
		// entirely on the body, so do not quote a single percentage -- two
		// earlier write-ups of this fix quoted "+16.6%" and "4 to 5 steps per
		// turn", which are the same +1 seen through two different bodies.
		// Measured at n=1000 on this tree, steps per turn:
		//
		//     body                 before  after
		//     (empty)                   0      1   <- the defect
		//     1                         1      2
		//     (+ i 1)                   4      5
		//     (+ (* i 2) (- i 1))      10     11
		//     (+ i 1) (+ i 2) (+ i 3)  12     13
		//
		// So a budget pinned tightly against a measured figure for a
		// dotimes-heavy program may need raising by one step per turn.
		//
		// CAVEAT, do not overclaim: checkLimits short-circuits when the runtime
		// has NEITHER a context NOR a step limit configured (see
		// LEnv.checkLimits), so a default embedding is still uninterruptible
		// here.  What this buys is that a runtime which HAS configured one of
		// them now actually gets it enforced.  For a caller that sets only a
		// context (substrate's shape) that is cancellability, not a bound.
		//
		// env.evalCtx, not loopenv.evalCtx: newEnvN copies the parent's ctx at
		// construction, so the two are equal here -- verified, in that the two
		// independently written fixes for this defect each pass the other's
		// tests -- but reading it live from the op's env cannot go stale should
		// loopenv ever be hoisted out of the loop.
		if lerr := loopenv.checkLimits(env.evalCtx); lerr != nil {
			return lerr
		}
		n++
		lerr := loopenv.Put(symbol, SharedInt(i))
		if lerr.IsError() {
			return lerr
		}
		for _, expr := range body {
			result := loopenv.Eval(expr)
			if result.IsError() {
				return result
			}
		}
	}
	lerr := loopenv.Put(symbol, SharedInt(n))
	if lerr.IsError() {
		return lerr
	}
	return loopenv.Terminal(returnexpr)
}

// NOTE: Labels is similar to what you might image a flet* being but flet* is
// not appropriate because the defined lambdas can have "forward references" in
// labels.
//
//	(labels [(f1 () (f2))
//	         (f2 () (debug-print "f2"))])
//	  (f1))
func opLabels(env *LEnv, args *LVal) *LVal {
	bindlist := args.Cells[0]
	fletenv := newEnvN(env, len(bindlist.Cells))
	args.Cells = args.Cells[1:] //elps:mutates decap of the per-call arglist header (evalSExprCells builds fresh backing per call) so we can call builtinProgn on args.
	if bindlist.Type != LSExpr {
		return env.Errorf("first argument is not a list: %s", bindlist.Type)
	}
	for _, bind := range bindlist.Cells {
		if bind.Type != LSExpr {
			return env.Errorf("first argument is not a list of function definitions")
		}
		if len(bind.Cells) < 2 {
			return env.Errorf("first argument is not a list of function definitions")
		}
		name, formals, body := bind.Cells[0], bind.Cells[1], bind.Cells[2:]
		// The lambda's lexical scope includes all lambdas that labels defines.
		lval := fletenv.Lambda(formals, body)
		if lval.IsError() {
			return lval
		}
		// Bind name for the function body and to allow cross-references
		// between label lambdas.
		lerr := fletenv.Put(name, lval)
		if lerr.IsError() {
			return lerr
		}
	}
	return opProgn(fletenv, args)
}

// macrolet functions similar to flet -- there are no cross-refrences between
// the set of macros defined in the local macrolet.
//
// NOTE:  macrolet functions will not be portable to other lisp implementations
// if they attempt to reference lexically bound symbols outside of the macro
// expansion.  That is, while the _expanded_ macro may reference local
// variables and functions, _during_ its exansion the macro may only make use
// of other macros and global symbols.
func opMacrolet(env *LEnv, args *LVal) *LVal {
	bindlist := args.Cells[0]
	fletenv := newEnvN(env, len(bindlist.Cells))
	args.Cells = args.Cells[1:] //elps:mutates decap of the per-call arglist header (evalSExprCells builds fresh backing per call) so we can call builtinProgn on args.
	if bindlist.Type != LSExpr {
		return env.Errorf("first argument is not a list: %s", bindlist.Type)
	}
	for _, bind := range bindlist.Cells {
		if bind.Type != LSExpr {
			return env.Errorf("first argument is not a list of function definitions")
		}
		if len(bind.Cells) < 2 {
			return env.Errorf("first argument is not a list of function definitions")
		}
		fenv := NewEnv(env) // lambdas in a macrolet get their own little environment
		name, formals, body := bind.Cells[0], bind.Cells[1], bind.Cells[2:]
		lval := fenv.Lambda(formals, body)
		if lval.IsError() {
			return lval
		}
		lval.FunType = LFunMacro //elps:mutates evaluate as a macro: lval is the closure fenv.Lambda freshly allocated above
		lerr := fletenv.Put(name, lval)
		if lerr.IsError() {
			return lerr
		}
	}
	return opProgn(fletenv, args)
}

func opLet(env *LEnv, args *LVal) *LVal {
	bindlist := args.Cells[0]
	letenv := newEnvN(env, len(bindlist.Cells))
	args.Cells = args.Cells[1:] //elps:mutates decap of the per-call arglist header (evalSExprCells builds fresh backing per call) so we can call builtinProgn on args.
	if bindlist.Type != LSExpr {
		return env.Errorf("first argument is not a list: %s", bindlist.Type)
	}
	vals := make([]*LVal, len(bindlist.Cells))
	for i, bind := range bindlist.Cells {
		if bind.Type != LSExpr {
			return env.Errorf("first argument is not a list of pairs")
		}
		if len(bind.Cells) != 2 {
			return badLetBinding(env, bind)
		}
		// Initializers run outside the new bindings, including closures
		// they return. Capturing letenv here would expose later bindings.
		vals[i] = env.Eval(bind.Cells[1])
		if vals[i].IsError() {
			return vals[i]
		}
	}
	for i, bind := range bindlist.Cells {
		// A name that is not a symbol is a match pattern (#910).  Put
		// refuses every such name, so no program that ran before takes this
		// branch, and a symbol binding pays one type test for it.  The
		// pattern's types are evaluated in env, as the initializers are.
		if name := bind.Cells[0]; name.Type != LSymbol {
			binds, lerr := matchBinding(env, name, vals[i])
			if lerr != nil {
				return lerr
			}
			if lerr := putBinds(letenv, binds); lerr != nil {
				return lerr
			}
			continue
		}
		lerr := letenv.Put(bind.Cells[0], vals[i])
		if lerr.IsError() {
			return lerr
		}
	}
	return opProgn(letenv, args)
}

func opLetSeq(env *LEnv, args *LVal) *LVal {
	bindlist := args.Cells[0]
	args.Cells = args.Cells[1:] //elps:mutates decap of the per-call arglist header (evalSExprCells builds fresh backing per call) so we can call builtinProgn on args.
	if bindlist.Type != LSExpr {
		return env.Errorf("first argument is not a list: %s", bindlist.Type)
	}
	letenv := newEnvN(env, len(bindlist.Cells))
	for i, bind := range bindlist.Cells {
		if bind.Type != LSExpr {
			return env.Errorf("first argument is not a list of pairs")
		}
		if len(bind.Cells) != 2 {
			return badLetBinding(env, bind)
		}
		// A name that is not a symbol is a match pattern (#910); see
		// opLet.  The symbol path below is unchanged.
		if bind.Cells[0].Type != LSymbol {
			var lerr *LVal
			if letenv, lerr = letSeqPattern(letenv, bind, len(bindlist.Cells)-i); lerr != nil {
				return lerr
			}
			continue
		}
		before := env.Runtime.closuresCreated()
		val := letenv.Eval(bind.Cells[1])
		if val.IsError() {
			return val
		}
		// Semantically each binding is a nested scope: a closure created by
		// an initializer retains the bindings that existed when it was
		// created, so a later binding (a shadowing one included) must not
		// become visible to it. Opening a scope per binding costs an
		// environment per binding and a lookup that walks them all, several
		// times the flat cost on ordinary binding lists. The only thing that
		// can retain letenv past this iteration is a function value built by
		// LEnv.Lambda, wherever it ends up (returned, stored in a vector,
		// bound elsewhere), and every one of those moves the runtime's
		// closure counter. So the scope is split only after an initializer
		// that created a closure; every other binding goes into the scope it
		// would have shared anyway, which is exactly the flat let* of before.
		if env.Runtime.closuresCreated() != before {
			letenv = newEnvN(letenv, splitScopeHint(len(bindlist.Cells)-i))
		}
		lerr := letenv.Put(bind.Cells[0], val)
		if lerr.IsError() {
			return lerr
		}
	}
	return opProgn(letenv, args)
}

// letSeqPattern runs one let* binding whose name is a match pattern and
// returns the scope that holds its names.  The initializer and the
// pattern's type expressions see the bindings so far.  As for a symbol
// binding, the scope is split when they created a closure, so the closure
// does not see the names this binding and later ones add.  room is the
// number of bindings left, the new scope's size hint.
func letSeqPattern(letenv *LEnv, bind *LVal, room int) (*LEnv, *LVal) {
	before := letenv.Runtime.closuresCreated()
	val := letenv.Eval(bind.Cells[1])
	if val.IsError() {
		return letenv, val
	}
	binds, lerr := matchBinding(letenv, bind.Cells[0], val)
	if lerr != nil {
		return letenv, lerr
	}
	if letenv.Runtime.closuresCreated() != before {
		letenv = newEnvN(letenv, splitScopeHint(room))
	}
	return letenv, putBinds(letenv, binds)
}

// splitScopeHint is the size hint for the scope a let* opens after an
// initializer that created a closure.  room is the number of bindings left,
// but only the ones up to the next closure land in the new scope, and in a
// run of closure bindings that is one each.  Sizing every split scope for
// all of room made n closure bindings allocate scopes for n, n-1, n-2, ...
// names, O(n^2) memory, and a room past scopeMapThreshold made each one an
// eager map.  Capping the hint at scopeMapThreshold keeps the exact size for
// a short let* and a slice-backed scope otherwise; a scope that does get
// more bindings grows, and moves into a map past the threshold, as any
// scope does.
func splitScopeHint(room int) int {
	return min(room, scopeMapThreshold)
}

func opProgn(env *LEnv, args *LVal) *LVal {
	if len(args.Cells) == 0 {
		return Nil()
	}
	term := args.Cells[len(args.Cells)-1]
	var val *LVal
	for _, c := range args.Cells[:len(args.Cells)-1] {
		val = env.Eval(c)
		if val.IsError() {
			return val
		}
	}
	return env.Terminal(term)
}

func opHandlerBind(env *LEnv, args *LVal) *LVal {
	lbinds, forms := args.Cells[0], args.Cells[1:]
	if lbinds.Type != LSExpr {
		return env.Errorf("first argument is not a list: %v", lbinds.Type)
	}
	for _, bind := range lbinds.Cells {
		if bind.Type != LSExpr {
			return env.Errorf("first argument is not a list of bindings: %v", bind.Type)
		}
		if len(bind.Cells) != 2 {
			return env.Errorf("first argument is not a list of bindings")
		}
		sym := bind.Cells[0]
		if sym.Type != LSymbol {
			return env.Errorf("binding type is not a symbol: %v", sym.Type)
		}
	}
	if len(forms) == 0 {
		return Nil()
	}
	var val *LVal
	// We can't call opProgn because we can't mark any expressions as
	// terminal.  If an expression were marked as terminal env might try to
	// invoke tail recursion optimizations.
	env.Runtime.Stack.setTopTROBlock()
	for _, c := range forms {
		val = env.Eval(c)
		if val.IsError() {
			bind := selectHandler(env.Runtime, lbinds.Cells, val)
			if bind != nil {
				sym, handler := bind.Cells[0], bind.Cells[1]
				// The condition matches so we evaluate the handler and then
				// call it, passing the error.
				hval := env.Eval(handler)
				if hval.IsError() {
					// Handler evaluation errors propagate to an outer handler-bind.
					return hval
				}
				if hval.Type != LFun {
					return env.Errorf("handler not a function for condition type %s: %v", sym.Str, hval.Type)
				}
				if hval.IsSpecialFun() {
					return env.Errorf("handler not a regular function for condition type %s: %v", sym.Str, hval.FunType)
				}
				// Make the original error available to rethrow.
				// Use defer to ensure the condition stack is cleaned up
				// even if a Go panic propagates through the handler.
				env.Runtime.PushCondition(val)
				defer env.Runtime.PopCondition()
				// Condition data is already evaluated. Rebuilding a call
				// expression would execute any unquoted list or symbol it
				// contains. Keep the existing private copy for the handler,
				// while rethrow retains the original error on the stack.
				copied, failure := val.copyWithRuntime(env.Runtime)
				if failure != nil {
					// The copier's failure is already a classified condition
					// -- a value-depth error, an allocation error -- carrying
					// the Go error behind it.  Rendering it into a freshly
					// built 'error threw both away, so an outer handler could
					// not match the depth error by name as this operator's
					// docstring promises and a host could not reach it with
					// errors.As.  ErrorCondition re-raises it under the
					// copier's own condition with the Go error still wrapped,
					// and hands a recovered host fault back unchanged.
					return env.ErrorCondition(failure.Str,
						fmt.Errorf("handler data cannot be copied: %w", GoError(failure)))
				}
				fargs := []*LVal{Quote(Symbol(val.Str))}
				fargs = append(fargs, copied.Cells...)
				return env.callValueFunction(hval, SExpr(fargs))
			}
			return val
		}
	}
	return val
}

// selectHandler returns the handler-bind binding that handles error val, or
// nil when none does (luthersystems/elps#831).  A binding matches when its
// type is val's condition or an ancestor of it in the runtime's hierarchy,
// or when it is the catch-all condition.  Of the matching bindings, the one
// whose type is nearest val's condition wins: the condition itself, then its
// parent, and so on, with the catch-all last.  Bindings at the same distance
// (the same type listed twice) go in source order.
//
// The catch-all deliberately does not match a recovered Go panic: that is a
// host defect and must be named explicitly to be intercepted.  The test is
// IsInternalPanic rather than a name comparison, so a Lisp-forged
// 'internal-panic remains an ordinary, containable condition.
//
// The walk charges no step.  Each binding walks at most MaxConditionDepth
// parent links.
func selectHandler(rt *Runtime, binds []*LVal, val *LVal) *LVal {
	// The catch-all ranks after every ancestor, however far.
	const catchAll = math.MaxInt - 1
	var best *LVal
	bestDist := math.MaxInt
	for _, bind := range binds {
		sym := bind.Cells[0]
		d := rt.conditionDistance(val.Str, sym.Str)
		if d < 0 {
			// A broken stable promise (impure-call) is not a condition a
			// catch-all should swallow either; see CondImpureCall.
			if sym.Str != CondCatchAll || IsInternalPanic(val) || isImpureCall(rt, val) {
				continue
			}
			d = catchAll
		}
		if d < bestDist {
			best, bestDist = bind, d
			if d == 0 {
				break
			}
		}
	}
	return best
}

// (with-cleanup (cleanup-form*) body-form*)
//
// The cleanup guarantee elps otherwise lacks (#554).  handler-bind and
// ignore-errors CATCH an error; neither can promise a form runs on the way
// out, so an acquire/release bracket written in lisp leaks its release
// whenever the body signals and something upstream recovers.
//
// This does not catch.  The body's outcome -- value or error -- is what
// propagates once the cleanup forms have run.
//
// The argument shape is handler-bind's, deliberately: a spec list first,
// then the body as &rest.  Common Lisp spells the equivalent operator
// unwind-protect and takes ONE protected form followed by the cleanup
// forms, which is the opposite split.  That was the first implementation
// here, and it put the progn tax on the wrong side -- measured across the
// real brackets in luthersystems/substrate, bodies are routinely 2-6 forms
// while cleanups are almost always exactly one.  It also made
// (unwind-protect (acquire) (body) (release)) silently protect only
// (acquire): legal, plausible-looking, and impossible to lint, because it
// is textually identical to a correct one-protected/two-cleanup call.
// Naming it with-cleanup rather than keeping unwind-protect's name for
// changed semantics is the same lesson elps already paid for once, with a
// handler-bind that behaves like Common Lisp's handler-case.
func opWithCleanup(env *LEnv, args *LVal) *LVal {
	cleanup, body := args.Cells[0], args.Cells[1:]
	if cleanup.Type != LSExpr {
		return env.Errorf("first argument is not a list of cleanup forms: %v",
			cleanup.Type)
	}
	// What actually keeps tail recursion from collapsing the frame that
	// owes the cleanup is that the body is evaluated EAGERLY here, never
	// handed back to the trampoline as an env.Terminal expression the way
	// opIf and opProgn hand back theirs.  TRO only ever fires for an
	// expression returned that way, so a frame sitting inside this
	// operator cannot be collapsed out from under the cleanup forms.
	//
	// The TROBlock is defence in depth on top of that, and is set for
	// consistency with opIgnoreErrors and opHandlerBind, which take it in
	// the same position for the same reason.  Be aware of what it is worth:
	// deleting it from any of the three leaves the whole suite green, so
	// nothing in the tree pins it -- it is a guard against a future change
	// that marks this frame terminal, which TerminalFID would then report
	// as an inconsistent stack rather than silently skipping cleanup.
	env.Runtime.Stack.setTopTROBlock()

	// The body is an implicit progn: forms run in order and the last value
	// is the result, with the first error abandoning the rest.
	val := Nil()
	for _, c := range body {
		val = env.Eval(c)
		if val.IsError() {
			break
		}
	}

	// A recovered Go panic marks a defect in host code, not a program
	// condition.  ignore-errors and handler-bind's catch-all 'condition
	// both refuse to swallow one; this must not become the operator that
	// reopens that hole by way of a cleanup form that happens to signal.
	// Remembered here because val is overwritten by neither path below.
	// A refused effect inside a stable call (impure-call) is kept the same
	// way: a cleanup error must not turn it into a condition that an inner
	// ignore-errors would then swallow.
	panicked := IsInternalPanic(val) || val.IsError() && isImpureCall(env.Runtime, val)

	// Cleanup runs on every path: normal return, ordinary error, and a
	// recovered panic.  That is the whole point of the operator -- the
	// panic path is exactly the one the handler-bind workaround misses.
	//
	// Running work after an error is not free, and an earlier draft of this
	// comment claimed a spent budget makes every Eval below fail
	// immediately.  That is only true of the two budgets that are OFF by
	// default.  maxSteps is 0 (unlimited) unless an embedder sets
	// WithMaxSteps, and NewRuntime installs no context deadline; what IS on
	// by default is MaxTailIterations and MaxHeightPhysical, and both are
	// PER-FRAME.  TailIterations lives on the top frame and the
	// physical-height check recovers headroom as the stack unwinds, so each
	// cleanup form starts with a fresh allowance.
	//
	// Measured at WithMaxTailIterations(1000): a spinning body plus three
	// spinning cleanup forms turns 1001 loop turns into 2002, and N nested
	// brackets multiply it by N+1.  A cleanup form that RECURSES is worse
	// than linear -- work grows as 2^(MaxHeightPhysical/2), which at the
	// 25000 default does not finish.
	//
	// Two things keep this in proportion rather than making it a defect
	// here.  The same amplification already existed through ignore-errors,
	// which can nest identically and shows the same exponential curve; and
	// an embedder that wants a hard ceiling has one in WithMaxSteps, which
	// IS monotonic and does cut every path below.  What is new is only that
	// the amplification now happens on a path with no catch in the program.
	// Anyone retuning these budgets should know that, which is why it is
	// written down instead of asserted away.
	for _, c := range cleanup.Cells {
		cval := env.Eval(c)
		if !cval.IsError() {
			continue
		}
		if panicked {
			// Propagate the ORIGINAL value, never a reconstruction:
			// IsInternalPanic is keyed off the recovered Go-stack
			// snapshot precisely so the marker cannot be forged, so a
			// rebuilt error would not satisfy it and the host defect
			// would stop being visible to FuzzEval's assertion.
			return val
		}
		// Common Lisp's semantics for the equivalent operator, which Go's
		// defer shares: an error raised by cleanup replaces the outcome
		// already in flight and abandons the cleanup forms after it.
		return cval
	}
	return val
}

func opIgnoreErrors(env *LEnv, args *LVal) *LVal {
	if len(args.Cells) == 0 {
		return Nil()
	}
	var val *LVal
	// We can't call opProgn because we can't mark any expressions as
	// terminal.  If an expression were marked as terminal env might try to
	// invoke tail recursion optimizations.
	env.Runtime.Stack.setTopTROBlock()
	for _, c := range args.Cells {
		val = env.Eval(c)
		if val.IsError() {
			// ignore-errors drops what try drops (tryCatches).  A
			// recovered Go panic is a host-code bug, not a program
			// condition: swallowing it would hide the defect and let
			// evaluation continue over unknown state.  The step limit,
			// the step budget and context cancellation stop the
			// evaluation.  They are sticky, so the next step raises them
			// again, but when this form was the evaluation's last step
			// nothing did, and the stop came back as () in place of the
			// error (luthersystems/elps#1022).
			if !tryCatches(env.Runtime, val) {
				return val
			}
			return Nil()
		}
	}
	return val
}

// opTry implements try, the fallback chain (luthersystems/elps#973).
//
// It exists because the two older ways to write a fallback both fall short.
// (or (ignore-errors a) b) cannot tell an error from a real () or false
// result, so it falls through on a success.  The handler-bind spelling is
// correct but needs one nested lambda per fallback, and each lambda costs a
// closure and extra evaluation steps, which a host with a step limit counts.
//
// try catches the same errors as ignore-errors (tryCatches): it lets the
// conditions that stop an evaluation propagate.  The evaluator raises a
// stop again on the next step, so a fallback after a stop would fail too.
// try does not depend on that: it returns the first stop error unchanged,
// and runs no fallback code after a stop.
func opTry(env *LEnv, args *LVal) *LVal {
	if len(args.Cells) == 0 {
		return Nil()
	}
	last := len(args.Cells) - 1
	// No guarded expr may be terminal: a tail call out of it would leave
	// this frame before its error comes back here to be caught.  The
	// unguarded last expr is evaluated the same way, as ignore-errors and
	// handler-bind do, so that the TROBlock rule stays the same for the
	// whole form.
	env.Runtime.Stack.setTopTROBlock()
	for _, c := range args.Cells[:last] {
		val := env.Eval(c)
		if !val.IsError() || !tryCatches(env.Runtime, val) {
			return val
		}
	}
	return env.Eval(args.Cells[last])
}

// tryCatches reports whether try drops error val and goes on to the next
// expr, and whether ignore-errors drops it and returns ().  It refuses a
// recovered Go panic (IsInternalPanic is not forgeable by lisp, so a
// lisp-raised 'internal-panic stays catchable).  It also refuses the step
// limit, the step budget and context cancellation, and any condition a
// program defines under one of them, as handler-bind would match it.
// These are matched by name, so a program can raise one with error; it
// then propagates, which is safe, because propagating is the default.
func tryCatches(rt *Runtime, val *LVal) bool {
	if IsInternalPanic(val) || isImpureCall(rt, val) {
		return false
	}
	for _, stop := range [...]string{CondStepLimitExceeded, CondStepBudgetExceeded, CondContextCancelled} {
		if rt.ConditionIsA(val.Str, stop) {
			return false
		}
	}
	return true
}

// (cond (test-form then-form)*)
func opCond(env *LEnv, args *LVal) *LVal {
	last := len(args.Cells) - 1
	for i, branch := range args.Cells {
		if branch.Type != LSExpr {
			return env.Errorf("argument is not a list: %v", branch.Type)
		}
		if len(branch.Cells) == 0 {
			return env.Errorf("argument is not a pair (length %d)", len(branch.Cells))
		}
		var test *LVal
		if branch.Cells[0].Type == LSymbol && (branch.Cells[0].Str == "else" || branch.Cells[0].Str == ":else") {
			if i != last {
				return env.Errorf("invalid syntax: else")
			}
			test = branch.Cells[0] // the value here doesn't matter as long as it isn't nil
		} else {
			test = env.Eval(branch.Cells[0])
		}
		if test.IsError() {
			return test
		}
		if Not(test) {
			continue
		}
		return opProgn(env, SExpr(branch.Cells[1:]))
	}
	return Nil()
}

// (if test-form then-form else-form)
func opIf(env *LEnv, s *LVal) *LVal {
	if len(s.Cells) != 3 {
		return env.Errorf("three arguments expected (got %d)", len(s.Cells))
	}
	r := env.Eval(s.Cells[0])
	if r.IsError() {
		return r
	}
	if Not(r) {
		// test-form evaluated to nil (false)
		return env.Terminal(s.Cells[2])
	}
	// test-form evaluated to something non-nil (true)
	return env.Terminal(s.Cells[1])
}

// (when test-form body-form*)
func opWhen(env *LEnv, s *LVal) *LVal {
	return opWhenUnless(env, s, "when", false)
}

// (unless test-form body-form*)
func opUnless(env *LEnv, s *LVal) *LVal {
	return opWhenUnless(env, s, "unless", true)
}

// opWhenUnless evaluates the body of when (negate false) or unless (negate
// true) as progn does, leaving the last body form in tail position.  It is
// allocation-free on the hot path: no macro expansion and no argument copy.
func opWhenUnless(env *LEnv, s *LVal, name string, negate bool) *LVal {
	if len(s.Cells) == 0 {
		return env.Errorf("%s: condition argument expected", name)
	}
	r := env.Eval(s.Cells[0])
	if r.IsError() {
		return r
	}
	if Not(r) != negate {
		return Nil()
	}
	body := s.Cells[1:]
	if len(body) == 0 {
		return Nil()
	}
	for _, c := range body[:len(body)-1] {
		if v := env.Eval(c); v.IsError() {
			return v
		}
	}
	return env.Terminal(body[len(body)-1])
}

// (default value-form fallback-form)
func opDefault(env *LEnv, s *LVal) *LVal {
	if len(s.Cells) != 2 {
		return env.Errorf("two arguments expected (got %d)", len(s.Cells))
	}
	v := env.Eval(s.Cells[0])
	if v.IsError() {
		return v
	}
	if !v.IsNil() {
		return v
	}
	return env.Terminal(s.Cells[1])
}

// (get-default map-form key-form default-form)
//
// opGetDefault does what the get-default macro did, without the expansion.
// The macro expanded on each evaluation to
//
//	(lisp:let ((map map-form) (key key-form))
//	  (lisp:if (lisp:if (lisp:nil? map) lisp:false (lisp:key? map key))
//	    (lisp:get map key)
//	    default-form))
//
// which built about twenty values and evaluated nine forms for one map
// lookup (luthersystems/elps#944).  The operator evaluates map-form, then
// key-form, makes one lookup, and leaves default-form in tail position.
//
// The result is the same for every input.  A call the macro failed, because
// lisp:key? refused the map or the key, takes getDefaultRefused, so the
// error is still the one lisp:key? raises.
func opGetDefault(env *LEnv, s *LVal) *LVal {
	loc := env.loc
	// The expansion's lisp:let took one environment ID before it evaluated
	// map-form.  Lambda names (_funN) come from the same counter and show in
	// error text and stack traces, so take the ID here to keep every name a
	// program prints after a get-default the same.
	env.Runtime.GenEnvID()
	m := env.Eval(s.Cells[0])
	if m.IsError() {
		return m
	}
	k := env.Eval(s.Cells[1])
	if k.IsError() {
		return k
	}
	if m.IsNil() {
		return env.Terminal(s.Cells[2])
	}
	if m.Type != LSortMap {
		env.loc = loc
		return getDefaultRefused(env, s, m, k)
	}
	v, ok := m.Map().Get(k)
	if v.IsError() {
		// The map refused k, or holds an error value under it.  lisp:key?
		// returns that error either way (see mapHasKey).
		env.loc = loc
		return getDefaultRefused(env, s, m, k)
	}
	if !ok {
		return env.Terminal(s.Cells[2])
	}
	return v
}

// getDefaultRefused is the rare path of opGetDefault: lisp:key? does not
// answer true or false for m and k.  It calls the lisp:key? function, as the
// macro's expansion did, so that the error has the same condition, the same
// message and the same function name in front of it ("lisp:key?: first
// argument is not a map: int").  Should lisp:key? answer after all, it
// finishes as the expansion did.
//
// The caller first puts env.loc back on the get-default form.  Evaluating
// the arguments moved it to the last of them; the expansion's lisp:key? call
// carried the form's location, so the error must report that one.
func getDefaultRefused(env *LEnv, s, m, k *LVal) *LVal {
	has := env.Get(Symbol(DefaultLangPackage + ":key?"))
	if has.IsError() {
		return has
	}
	r := env.FunCall(has, Cells{m, k}.List())
	if r.IsError() {
		return r
	}
	if Not(r) {
		return env.Terminal(s.Cells[2])
	}
	get := env.Get(Symbol(DefaultLangPackage + ":get"))
	if get.IsError() {
		return get
	}
	return env.FunCall(get, Cells{m, k}.List())
}

// whileTurnLimit is the per-entry turn bound for opWhile: the limit that
// stopped the labels macro it replaces in the same configuration, so that no
// runaway loop the macro stopped runs forever and no bounded loop the macro
// completed now errors.
//
//   - Normally each macro turn was one optimized tail call, bounded by
//     MaxTailIterations.  If that is disabled but the opt-in logical height
//     limit is on, the macro was stopped by logical height, which grows by at
//     least one elided frame per turn, so MaxHeightLogical turns is a bound
//     at least as loose.
//   - With a debugger attached tail-call optimization is off, so the macro
//     recursed at least one physical frame per turn and was bounded only by
//     MaxHeightPhysical; MaxTailIterations never counted.  Bounding turns by
//     MaxHeightPhysical is again at least as loose as the macro was.
//
// Zero means unbounded (step and context limits still apply per turn).
func whileTurnLimit(env *LEnv) int {
	st := env.Runtime.Stack
	if env.Runtime.Debugger != nil {
		return st.MaxHeightPhysical
	}
	if st.MaxTailIterations > 0 {
		return st.MaxTailIterations
	}
	return st.MaxHeightLogical
}

// (while test-form body-form*)
//
// An iterative loop: no closure, no recursion, no tail-call machinery.  The
// quasiquote/labels macro it replaces was bounded by the tail-iteration
// backstop because each turn was a tail call; an iterative loop never makes
// one, so the same bound is applied here explicitly, per loop entry, and
// checkLimits is consulted once per turn so that a step budget or context
// deadline stops even an empty-bodied loop (compare opDoTimes, issue #320).
func opWhile(env *LEnv, s *LVal) *LVal {
	if len(s.Cells) == 0 {
		return env.Errorf("while: condition argument expected")
	}
	cond, body := s.Cells[0], s.Cells[1:]
	maxTurns := whileTurnLimit(env)
	for turns := 0; ; turns++ {
		if maxTurns > 0 && turns > maxTurns {
			return env.Errorf("while: loop exceeded %d turns: a runaway-loop backstop"+
				" derived from the tail-iteration (or, when that is disabled or a debugger is"+
				" attached, stack height) limit; raise or disable it with WithMaxTailIterations", maxTurns)
		}
		if lerr := env.checkLimits(env.evalCtx); lerr != nil {
			return lerr
		}
		r := env.Eval(cond)
		if r.IsError() {
			return r
		}
		if Not(r) {
			return Nil()
		}
		for _, c := range body {
			if v := env.Eval(c); v.IsError() {
				return v
			}
		}
	}
}

func opOr(env *LEnv, s *LVal) *LVal {
	if len(s.Cells) == 0 {
		// Common lisp returns a nil value here. But logical operators
		// operating on booleans should return booleans.  And here all
		// arguments are booleans (vacuously true without any arguments).
		return Bool(false)
	}
	term := s.Cells[len(s.Cells)-1]
	for _, c := range s.Cells[:len(s.Cells)-1] {
		r := env.Eval(c)
		if r.IsError() {
			return r
		}
		if True(r) {
			return r
		}
	}
	// In the common lisp standard the ``or'' function returns the evaluated
	// result of its final argument if no arguments evaluated true.
	//		(or) == nil
	//		(or x) == x
	//		(or x1 x2 ... xn) == (cond (x1 x1) (x2 x2) ... (t xn))
	return env.Terminal(term)
}

func opAnd(env *LEnv, s *LVal) *LVal {
	if len(s.Cells) == 0 {
		// The identity for ``and'' is a true value.
		return Bool(true)
	}
	term := s.Cells[len(s.Cells)-1]
	for _, c := range s.Cells[:len(s.Cells)-1] {
		r := env.Eval(c)
		if r.IsError() {
			return r
		}
		if !True(r) {
			return r
		}
	}
	// Earlier falsey arguments return immediately. If the final argument is
	// reached, its value is returned unchanged, so it preserves tail position.
	return env.Terminal(term)
}

func opQualifiedSymbol(env *LEnv, args *LVal) *LVal {
	sym := args.Cells[0]
	if sym.Type != LSymbol {
		return env.Errorf("argument is not a symbol: %v", GetType(sym))
	}
	parts2 := splitSymbolParts(sym.Str)
	_, _, n := parts2.namespace, parts2.name, parts2.parts
	if n > 2 {
		pieces := SplitSymbol(sym)
		if err := env.ErrorAssociate(pieces); err != nil {
			return err
		}
		return pieces
	}
	if n == 2 {
		if sym.quoted {
			return sym
		}
		return Quote(sym)
	}
	pkg := env.Runtime.Package.Name
	return Quote(Symbol(fmt.Sprintf("%v:%v", pkg, sym.Str)))
}
