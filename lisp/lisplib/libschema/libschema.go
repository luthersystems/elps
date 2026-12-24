// Copyright © 2021 The ELPS authors
// This package provides schema validation for ELPS types
// Author: Reuben Thompson
package libschema

import (
	"cmp"
	"fmt"
	"math"
	"regexp"
	"sync/atomic"

	"github.com/luthersystems/elps/internal/funname"
	"github.com/luthersystems/elps/internal/funraw"
	"github.com/luthersystems/elps/internal/templatepolicy"
	"github.com/luthersystems/elps/lisp"
	"github.com/luthersystems/elps/lisp/lisplib/internal/libutil"
)

// DefaultPackageName is the package name used by LoadPackage.
const DefaultPackageName = "s"

// These are our types. We don't use the `LType`s in the lisp package as we have
// some extras and we don't want some of those
const (
	String    = "string"
	Number    = "number"
	Int       = "int"
	Float     = "float"
	Fun       = "fun"
	Bytes     = "bytes"
	Error     = "error"
	SortedMap = "sorted-map"
	Array     = "array"
	Bool      = "bool"
	TaggedVal = "tagged-value"
	Any       = "any"
	List      = "list"
	Sequence  = "sequence"
	Nil       = "nil"
)

var symbols = []string{
	String,
	Number,
	Int,
	Float,
	Fun,
	Bytes,
	Error,
	SortedMap,
	Array,
	Bool,
	TaggedVal,
	Any,
	List,
	Sequence,
	Nil,
}

// These are the errors we may produce
const (
	BadArgs          = "bad-arguments"
	FailedConstraint = "failed-constraint"
	WrongType        = "wrong-type"
	// RecordError is the condition of a record rule the runtime enforces:
	// s:set-field! outside a method of the object's type or in its :check,
	// and s:defmethod after the load ends.  It is a child of error.
	RecordError = lisp.CondRecordError
)

// LoadPackage adds the schema package to env.
//
// The package name is hardcoded to DefaultPackageName. If a future
// caller wants to load libschema under a different name, also update
// newValidator/newNamedValidator (below) to thread the chosen name
// through instead of using DefaultPackageName directly — otherwise
// validator LFuns will carry stale "s" labels in stack frames and
// profiler attributes.
func LoadPackage(env *lisp.LEnv) *lisp.LVal {
	prevPkg := env.Runtime.Package.Name
	defer env.InPackage(lisp.Symbol(prevPkg))
	name := lisp.Symbol(DefaultPackageName)
	e := env.DefinePackage(name)
	if !e.IsNil() {
		return e
	}
	e = env.InPackage(name)
	if !e.IsNil() {
		return e
	}
	env.SetPackageDoc(`Schema validation: define typed validators with constraints and
		check values against them at runtime. Validators compose to
		describe complex data structures.`)
	if err := lisp.SetMatchTypes(env.Runtime, matchIs, matchField); err != nil {
		return env.Error(err)
	}
	for _, fn := range builtins {
		env.AddBuiltins(true, fn)
	}
	for _, fn := range recordBuiltins {
		env.AddBuiltins(true, fn)
	}
	for _, fn := range recordMacros {
		env.AddMacros(true, fn)
	}
	// We export the type symbols to the package to make writing code using it less messy
	for _, symbol := range symbols {
		env.PutGlobal(lisp.Symbol(symbol), lisp.String(symbol))
	}
	env.Runtime.Package.Exports(symbols...)
	env.SetSymbolDoc("string", "Type name for string values.")
	env.SetSymbolDoc("number", "Type name for numeric values (int or float).")
	env.SetSymbolDoc("int", "Type name for integer values.")
	env.SetSymbolDoc("float", "Type name for floating-point values.")
	env.SetSymbolDoc("fun", "Type name for function values.")
	env.SetSymbolDoc("bytes", "Type name for byte-sequence values.")
	env.SetSymbolDoc("error", "Type name for error values.")
	env.SetSymbolDoc("sorted-map", "Type name for sorted-map (associative array) values.")
	env.SetSymbolDoc("array", "Type name for array values.")
	env.SetSymbolDoc("bool", "Type name for boolean values: the symbols true and false, not the strings \"true\" and \"false\".")
	env.SetSymbolDoc("tagged-value", "Type name for user-defined tagged values (created with deftype/new).")
	env.SetSymbolDoc("any", "Type name matching any value type (no type constraint).")
	env.SetSymbolDoc("list", "Type name for list values; () is the empty list. The s:len constraints do not measure a list, so they pass any list.")
	env.SetSymbolDoc("sequence", "Type name for a list or a vector. The s:len constraints measure a vector, not a list.")
	env.SetSymbolDoc("nil", "Type name for (), so (s:may-have-key \"k\" s:string s:nil) allows a nil value.")
	return lisp.Nil()
}

//elpsvet:allow package builtin table; formals are sealed by libutil at construction and shared via registrationFormals (lisp.LEnv.AddBuiltins)
var builtins = []lisp.LBuiltinDef{
	libutil.FunctionDoc("make-validator", lisp.Formals("name", "type", lisp.VarArgSymbol, "constraints"), builtinMakeValidator,
		`Creates and returns a validator function without binding it.
		name may be a string or a typedef (tagged value). When name is
		a typedef, the type argument is treated as a constraint on the
		user-data and "tagged-value" is implied. Bind the result with
		core set to use it with s:validate, e.g. (set 'title
		(s:make-validator "title" s:string (s:in "Mr" "Ms" "Dr"))).`),
	libutil.FunctionDoc("in", lisp.Formals("&rest", "allowed-values"), literalConstraint("in", builtinAllowedValues),
		`Returns a constraint that checks if the input is equal to one
		of the allowed values. Useful for creating enum-like types.
		Example: (s:in "red" "green" "blue").`),
	libutil.FunctionDoc("gt", lisp.Formals("allowed-value"), literalConstraint("gt", builtinGreaterThan),
		`Returns a constraint that checks if the input is strictly
		greater than allowed-value. Works with numeric types, and
		compares as the core comparisons do: two ints exactly, any other
		pair as floats. NaN never satisfies a numeric constraint, and a
		NaN allowed-value is an error.`),
	libutil.FunctionDoc("gte", lisp.Formals("allowed-value"), literalConstraint("gte", builtinGreaterThanOrEqual),
		`Returns a constraint that checks if the input is greater than
		or equal to allowed-value. Works with numeric types, and
		compares as the core comparisons do: two ints exactly, any other
		pair as floats. NaN never satisfies a numeric constraint, and a
		NaN allowed-value is an error.`),
	libutil.FunctionDoc("lt", lisp.Formals("allowed-value"), literalConstraint("lt", builtinLessThan),
		`Returns a constraint that checks if the input is strictly less
		than allowed-value. Works with numeric types, and
		compares as the core comparisons do: two ints exactly, any other
		pair as floats. NaN never satisfies a numeric constraint, and a
		NaN allowed-value is an error.`),
	libutil.FunctionDoc("lte", lisp.Formals("allowed-value"), literalConstraint("lte", builtinLessThanOrEqual),
		`Returns a constraint that checks if the input is less than or
		equal to allowed-value. Works with numeric types, and
		compares as the core comparisons do: two ints exactly, any other
		pair as floats. NaN never satisfies a numeric constraint, and a
		NaN allowed-value is an error.`),
	libutil.FunctionDoc("positive", lisp.Formals(), literalConstraint("positive", builtinPositive),
		`Returns a constraint that checks if the input is strictly
		greater than zero. NaN is neither positive nor negative.`),
	libutil.FunctionDoc("negative", lisp.Formals(), literalConstraint("negative", builtinNegative),
		`Returns a constraint that checks if the input is strictly
		less than zero. NaN is neither positive nor negative.`),
	lisp.DropsArgList(libutil.FunctionDoc("validate", lisp.Formals("type", "input"), builtinValidate,
		`Validates input against a type validator function (created by
		make-validator). Returns nil on success or an error with a
		condition string describing the validation failure. Each
		constraint applied counts one level against the evaluation
		nesting limit, and each one past the first 1048576 of a call is
		charged one evaluation step.`)),
	libutil.FunctionDoc("len", lisp.Formals("allowed-value"), literalConstraint("len", builtinLen),
		`Returns a constraint that checks if the length of the input
		equals allowed-value. Works with strings, bytes, and arrays.`),
	libutil.FunctionDoc("lengt", lisp.Formals("allowed-value"), literalConstraint("lengt", builtinLenGreaterThan),
		`Returns a constraint that checks if the length of the input is
		strictly greater than allowed-value. Works with strings, bytes,
		and arrays.`),
	libutil.FunctionDoc("lengte", lisp.Formals("allowed-value"), literalConstraint("lengte", builtinLenGreaterThanOrEqual),
		`Returns a constraint that checks if the length of the input is
		greater than or equal to allowed-value. Works with strings,
		bytes, and arrays.`),
	libutil.FunctionDoc("lenlt", lisp.Formals("allowed-value"), literalConstraint("lenlt", builtinLenLessThan),
		`Returns a constraint that checks if the length of the input is
		strictly less than allowed-value. Works with strings, bytes,
		and arrays.`),
	libutil.FunctionDoc("lenlte", lisp.Formals("allowed-value"), literalConstraint("lenlte", builtinLenLessThanOrEqual),
		`Returns a constraint that checks if the length of the input is
		less than or equal to allowed-value. Works with strings, bytes,
		and arrays.`),
	libutil.FunctionDoc("of", lisp.Formals("&rest", "allowed-types"), compositeConstraint("of", builtinArrayOf),
		`Returns a constraint for arrays and lists that checks each element matches
		one of the allowed types. Each allowed-type is a type string
		passed to the type handler. Example: (s:of "string") checks all
		elements are strings. An error other than wrong-type or
		failed-constraint from an allowed type, such as a step limit,
		is returned as it is.`),
	libutil.FunctionDoc("has-key", lisp.Formals("key", "&rest", "allowed-types"), keyedConstraint("has-key", builtinHasKey),
		`Returns a constraint for sorted-maps that checks the map has
		the specified key and its value matches one of the allowed
		types. key is a string. Returns the key name on success (used
		by no-other-keys). An error other than wrong-type or
		failed-constraint from an allowed type, such as a step limit,
		is returned as it is.`),
	libutil.FunctionDoc("may-have-key", lisp.Formals("key", "&rest", "allowed-types"), keyedConstraint("may-have-key", builtinMayHaveKey),
		`Returns a constraint for sorted-maps that checks if the key
		exists, and if so, validates its value matches one of the
		allowed types. If the key is absent, validation passes.
		key is a string, matching has-key. Returns the key name on
		success (used by no-other-keys). An error other than
		wrong-type or failed-constraint from an allowed type, such as
		a step limit, is returned as it is.`),
	libutil.FunctionDoc("no-other-keys", lisp.Formals("&rest", "constraints"), compositeConstraint("no-other-keys", builtinNoOtherKeys),
		`Returns a constraint for sorted-maps that rejects maps with
		keys not declared by the given has-key or may-have-key
		constraints. Pass all key constraints as arguments.`),
	libutil.FunctionDoc("when", lisp.Formals("key", "constraint", "matchKey", "&rest", "constraints"), whenConstraint(builtinWhen),
		`Returns a conditional constraint for sorted-maps. When the value
		at key satisfies constraint, the value at matchKey must satisfy
		all additional constraints. If the condition is not met, the
		constraint passes. The condition is not met when constraint
		fails with wrong-type or failed-constraint; any other error
		from it, such as a step limit or a condition a record's :check
		raises, is returned as it is.`),
	libutil.FunctionDoc("is-true", lisp.Formals(), literalConstraint("is-true", builtinIsTrue),
		`Returns a constraint that checks if the input is the boolean
		true symbol. The string "true" does not qualify.`),
	libutil.FunctionDoc("is-false", lisp.Formals(), literalConstraint("is-false", builtinIsFalse),
		`Returns a constraint that checks if the input is the boolean
		false symbol. The string "false" does not qualify.`),
	libutil.FunctionDoc("is-truthy", lisp.Formals(), literalConstraint("is-truthy", builtinIsTruthy),
		`Returns a constraint that checks if the input is truthy.
		Truthy values include: true, non-empty strings (not "false"),
		non-empty arrays/maps/bytes, and positive numbers. A map is
		non-empty when it has an entry, and an array when it has an
		element (a zero-dimensional array has one).`),
	libutil.FunctionDoc("is-falsy", lisp.Formals(), literalConstraint("is-falsy", builtinIsFalsy),
		`Returns a constraint that checks if the input is falsy (the
		logical negation of is-truthy).`),
	libutil.FunctionDoc("not", lisp.Formals("constraint"), compositeConstraint("not", builtinIsNot),
		`Returns a constraint that negates another constraint. The
		input passes if the inner constraint fails with wrong-type or
		failed-constraint, and fails if the inner constraint passes.
		Any other error from the inner constraint, such as a step limit
		or a condition a record's :check raises, is returned as it is.`),
	libutil.FunctionDoc("regexp", lisp.Formals("pattern"), literalConstraint("regexp", builtinRegexp),
		`Returns a constraint that checks if a string input matches
		the given regular expression pattern. Uses Go RE2 syntax.
		Returns an error if the pattern is invalid.`),
	lisp.DropsArgList(libutil.FunctionDoc("map-of", lisp.Formals("key-type", "value-type"), builtinMapOf,
		`Returns a constraint for sorted-maps that checks every key
		matches key-type and every value matches value-type, for a map
		keyed by data such as prices by SKU. Example: (s:map-of s:string
		s:number). An error other than wrong-type or failed-constraint
		from key-type or value-type, such as a step limit, is returned
		as it is.`)),
	lisp.DropsArgList(libutil.FunctionDoc("describe", lisp.Formals("validator"), builtinDescribe,
		`Returns the definition of a validator as a sorted map: its op
		("type", "has-key", "in", ...), and where they apply its name,
		base type, key, literal values and the definitions of the
		constraints it holds. Lint, the LSP and checks against other
		type systems read a schema back through it. A validator built
		in Go with NewValidator describes itself as "opaque". Once it
		has built 4096 descriptions, describe builds the description of
		a constraint the validator holds along many paths only once, and
		the result shares it: a change made in place to one path of such
		a result shows on the others, so copy it before changing it.`)),
}

// This is the `s:validate` keyword. It checks its input matches the type
// validator specified.
func builtinValidate(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
	if len(args.Cells) < 2 {
		return lisp.ErrorConditionf(BadArgs, "Not enough arguments")
	}
	val := args.Cells[0]
	input := args.Cells[1]
	if val.Type != lisp.LFun {
		return lisp.ErrorConditionf(BadArgs, "First argument is not a type")
	}
	return applyConstraint(env, val, input)
}

// This is the `s:make-validator` keyword.  It returns a reference to a
// validation handler constructed from the given name, type, and constraints.
// The type name may be a string or a typedef.  Passing a typedef implies the
// "tagged-value" typename and in that case the typename argument is used to
// constrain the user-data of validated objects.
func builtinMakeValidator(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
	lname := args.Cells[0]
	typeValidator := args.Cells[1]
	constraints := args.Cells[2:]
	if len(args.Cells) < 2 {
		return lisp.ErrorConditionf(BadArgs, "Not enough arguments")
	}
	var name string
	switch lname.Type {
	case lisp.LString:
		name = lname.Str
	case lisp.LTaggedVal:
		if lname.Str != "lisp:typedef" {
			return lisp.ErrorConditionf(BadArgs, "First argument must resolve to a string or typedef")
		}
		name = lname.UserData().Cells[0].Str
		taggedConstraints := []*lisp.LVal{typeValidator}
		taggedConstraints = append(taggedConstraints, constraints...)
		constraints = taggedConstraints
		typeValidator = lisp.String(TaggedVal)
	default:
		return lisp.ErrorConditionf(BadArgs, "First argument must resolve to a string or typedef")
	}
	res := getHandler(env, typeValidator, name, constraints)
	if res == nil {
		return lisp.Nil()
	}
	// A type given by name, or a validator given as the type with
	// constraints, builds a fresh validator and a fresh definition, which no
	// one else holds yet, so it is named in place.  A validator given as the
	// type with no constraints is returned as it is, and keeps its own.
	if isValidator(res) && res != typeValidator {
		descOf(res).name = name //elps:mutates construction-time naming of the definition getHandler just built
	}
	return res
}

// checkConstraints refuses, at construction time, any constraint that is not
// a validator.  Constraints are arguments function application has already
// evaluated, so a quoted form such as '(s:gt 1) or a quoted type symbol is
// data, and is reported here rather than when a value is validated (#737).
func checkConstraints(env *lisp.LEnv, constraints []*lisp.LVal) *lisp.LVal {
	for _, c := range constraints {
		if c.IsError() {
			return c
		}
		if !isValidator(c) {
			return env.ErrorConditionf(BadArgs,
				"Bad constraint: %s is not a schema constraint (%v). Constraints are evaluated arguments built by the s package (s:int, s:has-key, s:gt, ...); do not quote them.",
				c.Type.String(), c)
		}
	}
	return nil
}

// finds the correct validation handler for the type
func getHandler(env *lisp.LEnv, in *lisp.LVal, name string, constraints []*lisp.LVal) *lisp.LVal {
	lType, _ := lisp.GoString(in)
	// A tagged-value validator's leading type names are not constraints;
	// builtinCheckTaggedVal peels them off and checks what remains.
	if lType != TaggedVal {
		if err := checkConstraints(env, constraints); err != nil {
			return err
		}
	}
	var res *lisp.LVal
	switch lType {
	case String:
		res = builtinCheckString(env, name, constraints)
	case Int:
		res = builtinCheckInt(env, name, constraints)
	case Float:
		res = builtinCheckFloat(env, name, constraints)
	case Number:
		res = builtinCheckNumber(env, name, constraints)
	case Array:
		res = builtinCheckArray(env, name, constraints)
	case SortedMap:
		res = builtinCheckMap(env, name, constraints)
	case Fun:
		res = builtinCheckFun(env, name, constraints)
	case Bool:
		res = builtinCheckBool(env, name, constraints)
	case TaggedVal:
		res = builtinCheckTaggedVal(env, name, constraints)
	case Any:
		res = builtinCheckAny(env, constraints)
	case List:
		res = builtinCheckList(env, name, constraints)
	case Sequence:
		res = builtinCheckSequence(env, name, constraints)
	case Nil:
		res = builtinCheckNil(env, name, constraints)
	default:
		// `in` is an ordinary argument that function application has already
		// evaluated.  It is never evaluated or looked up again here (#737): a
		// quoted form such as '(s:gt 1), or a quoted symbol naming a
		// validator, is data and is refused below like any other non-validator.
		if t, ok := lispTypeOf(in); ok {
			// A record type checks its objects (luthersystems/elps#895).
			in = recordValidator(env, in, t.desc)
		} else if t := goTypeValueOf(in); t != nil {
			in = goTypeValidator(env, t)
		}
		if in.Type == lisp.LFun {
			// The choke point. Every composite constraint (s:has-key,
			// s:may-have-key, s:of, s:no-other-keys, s:when) and the
			// entry point (s:make-validator) reach an already-constructed
			// constraint through here, so refusing a foreign function HERE
			// refuses it at construction time for all of them -- before
			// any inverting caller (s:not, s:when) can misread the
			// refusal as "the constraint failed".
			if !isValidator(in) {
				return env.ErrorConditionf(BadArgs,
					"Bad input type: an ordinary function is not usable as a constraint (%v). Constraints must be built by the s package (s:int, s:has-key, s:gt, ...) or by libschema.NewValidator.",
					in)
			}
			if len(constraints) == 0 {
				return in
			}
			// A validator used as the type keeps its extra constraints;
			// they used to be dropped without a word.
			all := lisp.Cells{in}.Append(constraints...)
			return describeAs(builtinCheckAny(env, all), &schemaDesc{op: "all", children: descsOf(all)})
		}
		res = env.ErrorConditionf(BadArgs, "Bad input type: %s is not usable as a constraint (%v)", in.Type.String(), in)
		return res
	}
	if lType == TaggedVal {
		// builtinCheckTaggedVal describes its own validator.
		return res
	}
	return describeAs(res, &schemaDesc{op: "type", typ: lType, children: descsOf(constraints)})
}

// symcounter names anonymous validators.  It is ATOMIC, and it has to be
// (issue #364).
//
// Every validator this package mints takes its FID from here: NewValidator
// does, and so does every s: constructor reachable from ordinary ELPS source
// -- s:int and s:gt each mint one, and s:make-validator mints another around
// them.  So two runtimes evaluating schema code on two goroutines both land in
// GenSymbol, and while it was a plain int++ that was a data race with no Go
// embedder involvement required.  substrate runs dozens of environments
// evaluating concurrently, so that is the normal case, not an exotic one.
//
// The damage from losing an increment is only a duplicate name in a stack
// frame; the undefined behaviour of the unsynchronised read-modify-write is
// the actual defect, and it is why this was invisible for so long.
//
// Since issue #679 only GenSymbol and NewValidator draw from it: the s:
// constructors name validators per Runtime (runtimeSymbol), so names seen
// inside a VM do not depend on process history.  The rest of this comment is
// why the counter survives for NewValidator.
//
// The counter is process-global rather than per-Runtime because NewValidator
// has no runtime to hang it off: its signature is (formals, fn), and giving it
// one would be an API break for an extension point whose whole point is that
// the value it returns is runtime-independent.  Global-and-atomic also gives
// FIDs that stay distinct across runtimes, which is what you want when reading
// a stack trace out of a process running many.  lisp.Runtime.GenInternalID
// is the in-tree precedent for the atomic counter.
var symcounter atomic.Uint64

// GenSymbol returns a fresh name for an anonymous validator.  It is safe to
// call from multiple goroutines.
//
// The name depends on process history (issue #679), so nothing that runs
// inside a VM uses it any more: every s: constructor names its validator from
// the evaluating Runtime's own counter (see runtimeSymbol), and Go code with
// an env in hand should call NewValidatorEnv.  GenSymbol and NewValidator keep
// the process-global counter only for callers that have no runtime.
func GenSymbol() string {
	return fmt.Sprintf(funname.ValidatorPrefix+"%d", symcounter.Add(1))
}

// runtimeSymbol names a validator from env's Runtime internal counter
// (lisp.Runtime.GenInternalID), which a Template captures at publication and
// restores into every VM it mints.  Two fresh environments, or two VMs of
// one template, that build validators in the same order therefore produce
// the same names whatever else the process has done (issue #679).  It was
// the counter gensym reads, so building a validator changed the program's
// later gensym names.  A nil env or runtime falls back to GenSymbol.
//
// The padding keeps these names apart from GenSymbol's.
func runtimeSymbol(env *lisp.LEnv) string {
	if env == nil || env.Runtime == nil {
		return GenSymbol()
	}
	return fmt.Sprintf(funname.ValidatorPrefix+"%08d", env.Runtime.GenInternalID())
}

// validatorTag is a private zero-size type whose TYPE identifies a schema
// validator. It is unexported and has no exported constructor; ELPS source
// cannot build a native payload at all. Trusted Go code can inspect or copy
// a native type using reflection, so this is not a Go security boundary.
// A lookalike zero-size struct declared elsewhere is a DIFFERENT type and
// fails the assertion in isValidator; ordinary Lisp values cannot forge the
// credential.
//
// The type assertion is also immune to zero-size address coalescing: Go may
// give two distinct zero-size allocations the same address, so a credential
// compared by PAYLOAD address would be a credential a lookalike could match
// by accident.  That was never the old check -- it compared 112-byte *LVal
// headers, which are distinct -- so this is a hazard the type assertion
// forecloses, not a bug it fixes.
//
// What the old check did break is forking.  Keying off the type rather than
// the marker cell's HEADER identity is what makes the credential survive
// Template.NewVM (issue #579): NewVM shares this immutable native payload but
// gives every forked value a fresh *LVal header, so a credential compared by
// header identity is revoked in every fork.  (set 'T (s:make-validator "T"
// s:int)) on the template, (s:validate T 3) in the fork, and the fork
// raised "Value is not a schema constraint". The zero-state payload value
// travels intact, and so does its type. The template does not call native
// replacement or clone hooks.
type validatorTag struct {
	templatepolicy.Marker
	// desc is the validator's definition, for s:describe; nil for
	// NewValidator's.  describeAs builds it before the validator escapes and
	// nothing writes it after.
	desc *schemaDesc //elpsvet:allow-marker built once at construction and never written after
}

var _ templatepolicy.Immutable = validatorTag{}

// TransientNative marks validatorTag as never saved by a durable dump: it
// marks a validator that this package builds, and nothing saves the tag on
// its own.
func (validatorTag) TransientNative() {}

// validatorMarkerCell mints the marker cell markValidator stamps into
// Cells[validatorMarkerIndex].  The HEADER is FRESH per validator: nothing
// compares it by identity any more, so there is no reason to keep a
// package-level *lisp.LVal reachable from every Runtime in the process --
// which is exactly what cmd/elpsvet's rule against package-level LVals asks
// for, and why this no longer carries an //elpsvet:allow.  Only the payload
// is shared, and that is the credential.
func validatorMarkerCell() *lisp.LVal {
	return lisp.Native(validatorTag{})
}

// A validator LFun's cells are [formals, docstring, marker].  The first two
// come from lisp.FunInPackage; newValidator appends the third.  For a builtin
// LVal.Docstring reads only Cells[1], and nothing else in the interpreter
// walks an LFun's cells, so the extra cell is invisible.
const (
	validatorMarkerIndex = 2
	validatorCellCount   = 3
)

// isValidator reports whether v is a schema constraint minted by this package.
//
// WHY THIS EXISTS.  Every constraint in libschema is invoked through a PRIVATE
// calling convention: the validator LFun's Go closure takes the value under
// test DIRECTLY, not an argument list, so constraints are called by reaching
// into the Builtin accessor rather than through LEnv.FunCall.  That convention is
// unenforceable by the type system -- s:validate, s:has-key, s:not, s:when and
// the rest accepted ANY lisp.LFun -- so an ordinary function landing in a
// constraint slot was invoked with a bare value:
//
//	(s:validate identity 1)        -> index out of range [0] with length 0
//	(s:validate (lambda (x) x) 1)  -> nil pointer dereference (Builtin is nil)
//
// Both are reachable from phylum source, which in substrate is
// customer-supplied. The marker turns a whole CLASS of crash into a lisp-level
// error, rather than patching the instances one at a time.
//
// The Builtin check is not redundant with the marker check: it is what makes
// the credential unforgeable even if the marker value ever leaked into a
// user's hands, since a user lambda always has a nil Builtin.
//
// The marker is recognized by its payload TYPE, not by the address of the
// marker cell: see validatorTag above for why (Template.NewVM gives the marker
// cell a fresh header in every fork, issue #579).
func isValidator(v *lisp.LVal) bool {
	if v == nil || v.Type != lisp.LFun || len(v.Cells) != validatorCellCount {
		return false
	}
	if _, ok := lisp.NativeValue[validatorTag](v.Cells[validatorMarkerIndex]); !ok {
		return false
	}
	return v.Builtin() != nil
}

// applyConstraint is the ONE place a schema constraint is invoked.
//
// All sixteen former call sites in this file route through it, and
// TestNoUnroutedConstraintInvocation fails if a second raw invocation ever
// appears.  The check has to live in one place: sixteen copies of it would be
// sixteen chances to write the next one without it, which is exactly how the
// original defect looked.
func applyConstraint(env *lisp.LEnv, constraint *lisp.LVal, input *lisp.LVal) *lisp.LVal {
	if constraint == nil {
		return lisp.ErrorConditionf(BadArgs, "Missing constraint")
	}
	// A constructor that already failed propagates its own error unchanged;
	// re-wrapping it as "not a constraint" would hide the real cause.
	if constraint.IsError() {
		return constraint
	}
	// Each constraint applied is a level of a native walk
	// (lisp.LEnv.EnterNative).  A validator recurses in Go through the
	// constraints it holds, and it can hold one along many paths, as a value
	// can hold one container: so one validation could apply 2^D constraints
	// in one step, past its step limit and its deadline, or recurse deep
	// enough to overflow the Go stack (luthersystems/elps#1025).  A
	// validation that applies at most a million constraints keeps its step
	// count.
	err := env.EnterNative()
	defer env.LeaveNative()
	if err != nil {
		return lisp.Error(err)
	}
	if t, ok := lispTypeOf(constraint); ok {
		return validateRecordValue(env, t.desc, t.caps, input)
	}
	if t := goTypeValueOf(constraint); t != nil {
		return validateGoValue(env, t, input)
	}
	if !isValidator(constraint) {
		return env.ErrorConditionf(BadArgs,
			"Value is not a schema constraint: %v. Constraints must be built by the s package (s:int, s:has-key, s:gt, ...) or by libschema.NewValidator; an ordinary function cannot be used as one.",
			constraint)
	}
	// This call skips LEnv.call, and so the guard there.  Apply it here: a
	// host validator that no one classified may change state, and a stable
	// function must not reach it through s:validate, s:is?, s:as, s:of or
	// a field type any more than by calling it.
	if env.Runtime.InStable() {
		if e, _ := lisp.EffectOf(constraint); !e.Stable() {
			return env.ImpureCall(fmt.Sprintf("%s:%s", constraint.Package(), funname.Display(constraint.FID())))
		}
	}
	return constraint.Builtin()(env, input)
}

// newValidator is for internal callbacks that retain only immutable Go data
// (numbers, strings, comparison code, compiled regexps). Mutable LVals must go
// through newCapturedValidator, so NewVM can remap every reference they hold.
func newValidator(env *lisp.LEnv, formals *lisp.LVal, fn func(*lisp.LEnv, *lisp.LVal, *lisp.LVal) *lisp.LVal) *lisp.LVal {
	return newCapturedValidator(env, formals, nil, fn)
}

// newCapturedValidator preserves aliases between a validator's state and the
// rest of its VM. Its callback must not retain LVals outside captures, and
// must not write them: a validator whose captures are all immutable, which is
// most of them, is shared by every VM of a template instead of copied into
// each (funraw.FreezeCaptures).
//
// The FID is always a fresh runtimeSymbol, so no two validators of one
// runtime share it and none looks like a registered builtin's FID
// (luthersystems/elps#800).  A caller's name, such as the first argument of
// s:make-validator, appears only in messages.
func newCapturedValidator(env *lisp.LEnv, formals, captures *lisp.LVal, fn func(*lisp.LEnv, *lisp.LVal, *lisp.LVal) *lisp.LVal) *lisp.LVal {
	v := markValidator(funraw.NewCapturedBuiltin(funraw.CapturedBuiltin{
		Package:  DefaultPackageName,
		FID:      runtimeSymbol(env),
		Formals:  formals,
		Captures: captures,
		Eval:     fn,
		// A validator only inspects its argument; its constraints are
		// validators or Lisp functions, which are checked as they run.
		Effect: lisp.EffectPure,
	}))
	funraw.FreezeCaptures(v)
	return v
}

// markValidator stamps the credential onto fun's cells.
//
// The cell slice is allocated at EXACTLY its final length, so cap == len.
// That is the issue #373 clamp applied to an LFun: a slice handed out with
// spare capacity is a slice something else can append into, and that append
// writes through into cells the owner still considers its own.  Before the
// clamp, appending the marker onto the two-cell slice lisp.FunInPackage
// returns grew the backing array to capacity 4, so every validator carried a
// spare slot for life; append(v.Cells[:2], x) would have overwritten the
// marker in place, silently revoking the credential of a value that -- per
// NewValidator's contract below -- may be shared by every runtime in the
// process.
//
// Nothing does that today.  The clamp is what stops "nothing does that" from
// being load-bearing, and it is not a cost: one exact-length allocation
// replaces one grow-on-append allocation, and allocates less.
func markValidator(fun *lisp.LVal) *lisp.LVal {
	cells := make([]*lisp.LVal, 0, len(fun.Cells)+1)
	cells = append(cells, fun.Cells...)
	cells = append(cells, validatorMarkerCell())
	fun.Cells = cells //elps:mutates construction-time tagging of a function value, over backing this call just allocated
	return fun
}

// NewValidator returns a schema constraint implemented in Go.
//
// This is the extension point the marker would otherwise have closed.  Before
// the marker existed, a Go embedder could pass any lisp.LFun where libschema
// expected a constraint and it worked by accident -- the call sites simply
// invoked the raw builtin closure.  Requiring the marker ends that, so the capability
// is restored deliberately and with a documented contract instead of being
// dropped silently.  Nothing in this repository, and nothing in substrate, uses
// it today; it exists so that closing the crash does not also remove a
// capability someone might be relying on.
//
// CONTRACT: fn is called with the value under test as its second argument --
// the value itself, NOT an argument list.  It must return lisp.Nil() when the
// value satisfies the constraint and an LError (see lisp.ErrorConditionf, with
// FailedConstraint or WrongType) when it does not.  It must not panic: a panic
// here surfaces as an internal-panic condition, which handler-bind is
// documented not to catch.
//
// Handing an ELPS lambda to a constraint slot is still refused, by design.
// There is no way to call one with libschema's convention, and the whole point
// of the marker is that the refusal is a lisp-level error rather than a nil
// dereference.
//
// RUNTIME SCOPE (issue #364): the returned value may be bound into ANY number
// of lisp.LEnv / lisp.Runtime pairs, including concurrently.  That is the
// natural reading of an extension point -- build the constraint set once at
// process start, install it into every environment you create -- and it is now
// a guarantee rather than something that happened to work:
//
//   - NewValidator is itself safe to call from multiple goroutines.
//   - The returned value owns all of its own state.  The formals are COPIED,
//     so a caller that keeps its formals list and writes through it later
//     cannot reach into validators already built from it; and the cell slice
//     is capacity-clamped, so no append through a view of it can overwrite the
//     validator credential.
//   - The interpreter does not write into a validator while running it.
//     TestSharedValidatorIsNotMutatedByEvaluation pins that, so this line does
//     not quietly become false.
//
// Two obligations stay with the caller, because they cannot be enforced here:
// fn must be safe to call from multiple goroutines if the validator is shared
// across them, and any value fn captures is shared on exactly the same terms.
//
// NAMING (issue #679): the validator's FID comes from a process-global
// counter, because a value built once and installed into many runtimes has no
// single runtime to count in.  Its name therefore depends on process history.
// Build per-VM validators with NewValidatorEnv instead when the name must be
// deterministic.
//
// STABLE CALLS: the validator has no effect class, so a stable function
// (lisp.LEnv.CallStable) may not call it, because elps cannot see what fn
// does.  When fn only inspects its argument, classify the result before
// sharing it: lisp.FunEffect(NewValidator(formals, fn), lisp.EffectPure).
// The same holds for NewValidatorEnv.
func NewValidator(formals *lisp.LVal, fn lisp.LBuiltin) *lisp.LVal {
	// Copy the caller's formals: see RUNTIME SCOPE above.  This is done at
	// the exported boundary only.  The package-internal callers of
	// newValidator all build a fresh lisp.Formals(...) inline on the call
	// and drop the reference immediately, so making the copy unconditional
	// would put a second allocation on the path every s: constructor takes
	// -- and buy nothing, since there is no other holder to defend against.
	return markValidator(lisp.FunInPackage(DefaultPackageName, GenSymbol(), formals.Copy(), fn))
}

// NewValidatorEnv is NewValidator with the FID drawn from env's Runtime
// internal counter (runtimeSymbol) instead of the process-global one, so a VM that builds the
// same validators in the same order names them identically however much else
// the process has built (issue #679).  It carries NewValidator's contract
// otherwise; a validator built this way may still be shared across runtimes,
// but its name only means something in the runtime that minted it.
func NewValidatorEnv(env *lisp.LEnv, formals *lisp.LVal, fn lisp.LBuiltin) *lisp.LVal {
	return markValidator(lisp.FunInPackage(DefaultPackageName, runtimeSymbol(env), formals.Copy(), fn))
}

// Checks constraints and type for boolean values
//
// The inner validator for the constraints is built once, here, as in
// builtinCheckMap. With no constraints there is no inner validator.
func builtinCheckBool(env *lisp.LEnv, name string, constraints []*lisp.LVal) *lisp.LVal {
	// A boolean is the SYMBOL true or false.  The type check matters: a
	// string "true" carries the same Str, and used to pass.
	isBool := func(input *lisp.LVal) bool {
		return input.Type == lisp.LSymbol && (input.Str == lisp.TrueSymbol || input.Str == lisp.FalseSymbol)
	}
	if len(constraints) == 0 {
		// NB these aren't normal functions - they aren't looking for an array of args
		return newValidator(env, lisp.Formals("input"), func(_ *lisp.LEnv, input, _ *lisp.LVal) *lisp.LVal {
			if !isBool(input) {
				return lisp.ErrorConditionf(WrongType, "Input was not a boolean for type %s", name)
			}
			return lisp.Nil()
		})
	}
	rest := builtinCheckAny(env, constraints)
	// NB these aren't normal functions - they aren't looking for an array of args
	return newCapturedValidator(env, lisp.Formals("input"), rest, func(env *lisp.LEnv, input, captures *lisp.LVal) *lisp.LVal {
		if !isBool(input) {
			return lisp.ErrorConditionf(WrongType, "Input was not a boolean for type %s", name)
		}
		return applyConstraint(env, captures, input)
	})
}

// Checks constraints and type for values with a user-defined type.
func builtinCheckTaggedVal(env *lisp.LEnv, name string, constraints []*lisp.LVal) *lisp.LVal {
	var rest *lisp.LVal
	var children []*schemaDesc
	if len(constraints) == 0 || constraints[0].Type != lisp.LString {
		if err := checkConstraints(env, constraints); err != nil {
			return err
		}
		rest = builtinCheckAny(env, constraints)
		children = descsOf(constraints)
	} else {
		subtype := constraints[0]
		constraints = constraints[1:]
		rest = getHandler(env, subtype, name, constraints)
		if rest.IsError() {
			return rest
		}
		// The user data's type is part of the definition: describe the
		// subtype's own validator, its constraints inside it.
		children = []*schemaDesc{descOf(rest)}
	}
	// NB these aren't normal functions - they aren't looking for an array of args
	v := newCapturedValidator(env, lisp.Formals("input"), rest, func(env *lisp.LEnv, input, captures *lisp.LVal) *lisp.LVal {
		if input.Type != lisp.LTaggedVal {
			return lisp.ErrorConditionf(WrongType, "Input was not a tagged-value for type %s", name)
		}
		return applyConstraint(env, captures, input.UserData())
	})
	return describeAs(v, &schemaDesc{op: "type", typ: TaggedVal, children: children})
}

// Checks constraints and type for untyped values
func builtinCheckAny(env *lisp.LEnv, constraints []*lisp.LVal) *lisp.LVal {
	// NB these aren't normal functions - they aren't looking for an array of args
	return newCapturedValidator(env, lisp.Formals("input"), lisp.QExpr(constraints), func(env *lisp.LEnv, input, captures *lisp.LVal) *lisp.LVal {
		for _, constraint := range captures.Cells {
			if v := applyConstraint(env, constraint, input); v.IsError() {
				return v
			}
		}
		return lisp.Nil()
	})
}

// Checks constraints and type for functions
func builtinCheckFun(env *lisp.LEnv, name string, constraints []*lisp.LVal) *lisp.LVal {
	rest := builtinCheckAny(env, constraints)
	// NB these aren't normal functions - they aren't looking for an array of args
	return newCapturedValidator(env, lisp.Formals("input"), rest, func(env *lisp.LEnv, input, captures *lisp.LVal) *lisp.LVal {
		if input.Type != lisp.LFun {
			return lisp.ErrorConditionf(WrongType, "Input was not a function for type %s", name)
		}
		return applyConstraint(env, captures, input)
	})
}

// Checks constraints and type for sorted-map values
func builtinCheckMap(env *lisp.LEnv, name string, constraints []*lisp.LVal) *lisp.LVal {
	rest := builtinCheckAny(env, constraints)
	// NB these aren't normal functions - they aren't looking for an array of args
	return newCapturedValidator(env, lisp.Formals("input"), rest, func(env *lisp.LEnv, input, captures *lisp.LVal) *lisp.LVal {
		if input.Type != lisp.LSortMap {
			return lisp.ErrorConditionf(WrongType, "Input was not a sorted map for type %s", name)
		}
		return applyConstraint(env, captures, input)
	})
}

// Checks constraints and type for array values
func builtinCheckArray(env *lisp.LEnv, name string, constraints []*lisp.LVal) *lisp.LVal {
	rest := builtinCheckAny(env, constraints)
	// NB these aren't normal functions - they aren't looking for an array of args
	return newCapturedValidator(env, lisp.Formals("input"), rest, func(env *lisp.LEnv, input, captures *lisp.LVal) *lisp.LVal {
		if input.Type != lisp.LArray {
			return lisp.ErrorConditionf(WrongType, "Input was not an array for type %s", name)
		}
		return applyConstraint(env, captures, input)
	})
}

// Checks constraints and type for string values
func builtinCheckString(env *lisp.LEnv, name string, constraints []*lisp.LVal) *lisp.LVal {
	rest := builtinCheckAny(env, constraints)
	// NB these aren't normal functions - they aren't looking for an array of args
	return newCapturedValidator(env, lisp.Formals("input"), rest, func(env *lisp.LEnv, input, captures *lisp.LVal) *lisp.LVal {
		if input.Type != lisp.LString {
			return lisp.ErrorConditionf(WrongType, "Input was not a string for type %s", name)
		}
		return applyConstraint(env, captures, input)
	})
}

// Checks values are within the allowed set. Good for making enums.
func builtinAllowedValues(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
	// NB these aren't normal functions - they aren't looking for an array of args
	return newCapturedValidator(env, lisp.Formals("input"), args, func(env *lisp.LEnv, input, captures *lisp.LVal) *lisp.LVal {
		for _, v := range captures.Cells {
			eq := input.EqualWithEnv(v, env)
			if eq.IsError() {
				return eq
			}
			if lisp.True(eq) {
				return lisp.Nil()
			}
		}
		return lisp.ErrorConditionf(FailedConstraint, "Supplied value was not in the list of allowed values")
	})
}

func builtinRegexp(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
	pattern, ok := lisp.GoString(args.Cells[0])
	if !ok {
		return lisp.ErrorConditionf(BadArgs, "You must specify a pattern")
	}
	compiled, err := regexp.Compile(pattern)
	if err != nil {
		return lisp.ErrorConditionf(BadArgs, "You must specify a valid pattern: %s", err.Error())
	}
	// NB these aren't normal functions - they aren't looking for an array of args
	return newValidator(env, lisp.Formals("input"), func(env *lisp.LEnv, input, _ *lisp.LVal) *lisp.LVal {
		match, readable := lisp.GoString(input)
		if readable && compiled.MatchString(match) {
			return lisp.Nil()
		}
		return lisp.ErrorConditionf(FailedConstraint, "Supplied value did not match the pattern %s", pattern)
	})
}

// constraintLen returns the length of input for the three types the s:len*
// constraints know how to measure, and false for every other type.
//
// The false case is what the constraints have always done for, say, an int or
// a list: the constraint simply passes.  That is preserved here, but the
// switch now names every LType so that adding one forces a decision instead
// of quietly joining the "no length, always passes" group.
//
// Worth a second look: LSExpr (a list) and LSortMap are in that group today
// even though both have an obvious length, so (s:len 4) accepts a list of any
// size.  Deliberately left alone -- tightening it turns schema validations
// that pass today into failures for existing callers.  See
// TestLenConstraintUnmeasuredTypes, which pins the current behaviour.
func constraintLen(input *lisp.LVal) (int, bool) {
	switch input.Type {
	case lisp.LString:
		return len(input.Str), true
	case lisp.LBytes:
		return len(input.Bytes()), true
	case lisp.LArray:
		return input.Len(), true
	case lisp.LInvalid, lisp.LInt, lisp.LFloat, lisp.LError, lisp.LSymbol,
		lisp.LSExpr, lisp.LFun, lisp.LQuote, lisp.LSortMap,
		lisp.LNative, lisp.LTaggedVal, lisp.LMarkTerminal, lisp.LMarkTailRec,
		lisp.LMarkMacExpand, lisp.LTypeMax:
		return 0, false
	}
	return 0, false
}

// lenConstraint builds a validator that fails when input has a measurable
// length and cmp reports that length as out of bounds.  Inputs with no
// measurable length pass.
func lenConstraint(env *lisp.LEnv, args *lisp.LVal, cmp func(length, comparison int) bool) *lisp.LVal {
	comparison, ok := lisp.GoInt(args.Cells[0])
	if !ok {
		return env.ErrorConditionf(FailedConstraint, "You cannot compare %v to a number", args.Cells[0])
	}
	// NB these aren't normal functions - they aren't looking for an array of args
	return newValidator(env, lisp.Formals("input"), func(env *lisp.LEnv, input, _ *lisp.LVal) *lisp.LVal {
		length, ok := constraintLen(input)
		if ok && cmp(length, comparison) {
			return lisp.ErrorConditionf(FailedConstraint, "Length was not %d", comparison)
		}
		return lisp.Nil()
	})
}

// Checks length of a string, bytes or array
func builtinLen(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
	return lenConstraint(env, args, func(length, comparison int) bool { return length != comparison })
}

// Checks length of a string, bytes or array
func builtinLenGreaterThan(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
	return lenConstraint(env, args, func(length, comparison int) bool { return length <= comparison })
}

// Checks length of a string, bytes or array
func builtinLenGreaterThanOrEqual(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
	return lenConstraint(env, args, func(length, comparison int) bool { return length < comparison })
}

// Checks length of a string, bytes or array
func builtinLenLessThan(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
	return lenConstraint(env, args, func(length, comparison int) bool { return length >= comparison })
}

// Checks length of a string, bytes or array
func builtinLenLessThanOrEqual(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
	return lenConstraint(env, args, func(length, comparison int) bool { return length > comparison })
}

// numBound is the bound of a numeric comparison constraint.  It keeps an
// int bound as an int, so that order can compare it with an int input
// exactly.
type numBound struct {
	f     float64 // the bound as a float
	i     int     // the bound, when it is an int
	isInt bool    // whether the bound is an int
}

// numericBound returns the bound of a numeric comparison constraint.  NaN is
// refused when the constraint is built: every comparison with NaN is false,
// and the checks below fail only when a comparison is true, so (s:gt NaN)
// used to accept every input.
func numericBound(env *lisp.LEnv, v *lisp.LVal) (numBound, *lisp.LVal) {
	f, ok := lisp.GoFloat64(v)
	if !ok {
		return numBound{}, env.ErrorConditionf(FailedConstraint, "You cannot compare %v to a number", v)
	}
	if math.IsNaN(f) {
		return numBound{}, env.ErrorConditionf(FailedConstraint, "You cannot compare a number to NaN")
	}
	if v.Type == lisp.LInt {
		return numBound{f: f, i: v.Int, isInt: true}, nil
	}
	return numBound{f: f}, nil
}

// order returns -1, 0 or +1 as the bound is less than, equal to or greater
// than input.  It compares as <, <=, > and >= do: two ints exactly, any
// other pair as floats.  Until luthersystems/elps#1023 the constraints
// compared every pair as floats, and two ints past 2^53 that differ by less
// than the float spacing compared equal: (s:lte 1764750000000000000), a
// nanosecond timestamp, accepted a value 100 ns past it.
func (b numBound) order(input *lisp.LVal) (int, *lisp.LVal) {
	f, lerr := numericInput(input)
	if lerr != nil {
		return 0, lerr
	}
	if b.isInt && input.Type == lisp.LInt {
		return cmp.Compare(b.i, input.Int), nil
	}
	return cmp.Compare(b.f, f), nil
}

// numericInput returns the value a numeric constraint compares.  NaN is
// refused for the same reason numericBound refuses it: it is ordered neither
// above nor below anything, so it used to satisfy s:positive and s:negative
// at once.
func numericInput(input *lisp.LVal) (float64, *lisp.LVal) {
	f, ok := lisp.GoFloat64(input)
	if !ok {
		return 0, lisp.ErrorConditionf(FailedConstraint, "Value cannot be compared")
	}
	if math.IsNaN(f) {
		return 0, lisp.ErrorConditionf(FailedConstraint, "Value NaN cannot be compared")
	}
	return f, nil
}

// arrayHasElements reports whether an array holds at least one element: every
// dimension is non-zero.  A zero-dimensional array holds exactly one.
func arrayHasElements(v *lisp.LVal) bool {
	dims, _ := v.ArrayParts()
	for _, dim := range dims.Cells {
		if dim.Int <= 0 {
			return false
		}
	}
	return true
}

// Checks value is greater than specified value
func builtinGreaterThan(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
	bound, lerr := numericBound(env, args.Cells[0])
	if lerr != nil {
		return lerr
	}
	// NB these aren't normal functions - they aren't looking for an array of args
	return newValidator(env, lisp.Formals("input"), func(env *lisp.LEnv, input, _ *lisp.LVal) *lisp.LVal {
		order, lerr := bound.order(input)
		if lerr != nil {
			return lerr
		}
		if order >= 0 {
			return lisp.ErrorConditionf(FailedConstraint, "Supplied value was less than the allowed value")
		}
		return lisp.Nil()
	})
}

// Checks value is greater or equal than specified value
func builtinGreaterThanOrEqual(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
	bound, lerr := numericBound(env, args.Cells[0])
	if lerr != nil {
		return lerr
	}
	// NB these aren't normal functions - they aren't looking for an array of args
	return newValidator(env, lisp.Formals("input"), func(env *lisp.LEnv, input, _ *lisp.LVal) *lisp.LVal {
		order, lerr := bound.order(input)
		if lerr != nil {
			return lerr
		}
		if order > 0 {
			// The message prints both values as floats, as it always has.
			// Two that are equal as floats fail only since order compares
			// ints exactly, and both are ints: print them as ints, or the
			// message would show the same number twice.  order has checked
			// that input is a number.
			compareTo, _ := lisp.GoFloat64(input)
			got, allowed := any(compareTo), any(bound.f)
			if compareTo == bound.f {
				got, allowed = input.Int, bound.i
			}
			return lisp.ErrorConditionf(FailedConstraint, "Supplied value %v was less than the allowed value %v", got, allowed)
		}
		return lisp.Nil()
	})
}

// Checks value is less than specified value
func builtinLessThan(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
	bound, lerr := numericBound(env, args.Cells[0])
	if lerr != nil {
		return lerr
	}
	// NB these aren't normal functions - they aren't looking for an array of args
	return newValidator(env, lisp.Formals("input"), func(env *lisp.LEnv, input, _ *lisp.LVal) *lisp.LVal {
		order, lerr := bound.order(input)
		if lerr != nil {
			return lerr
		}
		if order <= 0 {
			return lisp.ErrorConditionf(FailedConstraint, "Supplied value was greater than the allowed value")
		}
		return lisp.Nil()
	})
}

// Checks value is less than or equal specified value
func builtinLessThanOrEqual(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
	bound, lerr := numericBound(env, args.Cells[0])
	if lerr != nil {
		return lerr
	}
	// NB these aren't normal functions - they aren't looking for an array of args
	return newValidator(env, lisp.Formals("input"), func(env *lisp.LEnv, input, _ *lisp.LVal) *lisp.LVal {
		order, lerr := bound.order(input)
		if lerr != nil {
			return lerr
		}
		if order < 0 {
			return lisp.ErrorConditionf(FailedConstraint, "Supplied value was greater than the allowed value")
		}
		return lisp.Nil()
	})
}

// Checks array members are of correct type
func builtinArrayOf(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
	compares := make([]*lisp.LVal, 0)
	for _, v := range args.Cells {
		c := getHandler(env, v, "x", []*lisp.LVal{})
		// Propagate at CONSTRUCTION. Left to be discovered at application
		// time the error is swallowed by the "did any allowed type match?"
		// loop below and reported as "Item N was of wrong type" -- a
		// misconfigured schema masquerading as bad data.
		if c.IsError() {
			return c
		}
		compares = append(compares, c)
	}
	// NB these aren't normal functions - they aren't looking for an array of args
	return newCapturedValidator(env, lisp.Formals("input"), lisp.QExpr(compares), func(env *lisp.LEnv, input, captures *lisp.LVal) *lisp.LVal {
		var items []*lisp.LVal
		switch input.Type {
		case lisp.LArray:
			_, data := input.ArrayParts()
			items = data.Cells
		case lisp.LSExpr:
			items = input.Cells
		default:
			return lisp.ErrorConditionf(WrongType, "Invalid input for 'of' - need an array or a list")
		}
		for k, v := range items {
			matched := false
			for _, compare := range captures.Cells {
				r := applyConstraint(env, compare, v)
				if mustPropagate(r) {
					return r
				}
				// Any result that is not an error is a match, as for
				// s:is?: s:has-key passes with its key name, not ()
				// (luthersystems/elps#1028).
				if !r.IsError() {
					matched = true
					break
				}
			}
			if !matched {
				return lisp.ErrorConditionf(WrongType, "Item %d was of wrong type", k)
			}
		}
		return lisp.Nil()
	})
}

// Checks value is greater than 0
func builtinPositive(env *lisp.LEnv, _ *lisp.LVal) *lisp.LVal {
	// NB these aren't normal functions - they aren't looking for an array of args
	return newValidator(env, lisp.Formals("input"), func(env *lisp.LEnv, input, _ *lisp.LVal) *lisp.LVal {
		compareTo, lerr := numericInput(input)
		if lerr != nil {
			return lerr
		}
		if compareTo <= 0 {
			return lisp.ErrorConditionf(FailedConstraint, "Supplied value was not positive")
		}
		return lisp.Nil()
	})
}

// Checks value is less than zero
func builtinNegative(env *lisp.LEnv, _ *lisp.LVal) *lisp.LVal {
	// NB these aren't normal functions - they aren't looking for an array of args
	return newValidator(env, lisp.Formals("input"), func(env *lisp.LEnv, input, _ *lisp.LVal) *lisp.LVal {
		compareTo, lerr := numericInput(input)
		if lerr != nil {
			return lerr
		}
		if compareTo >= 0 {
			return lisp.ErrorConditionf(FailedConstraint, "Supplied value was not negative")
		}
		return lisp.Nil()
	})
}

// Checks type and constraints for integers
func builtinCheckInt(env *lisp.LEnv, name string, constraints []*lisp.LVal) *lisp.LVal {
	rest := builtinCheckAny(env, constraints)
	// NB these aren't normal functions - they aren't looking for an array of args
	return newCapturedValidator(env, lisp.Formals("input"), rest, func(env *lisp.LEnv, input, captures *lisp.LVal) *lisp.LVal {
		if input.Type != lisp.LInt {
			return lisp.ErrorConditionf(WrongType, "Input was not an integer for type %s", name)
		}
		return applyConstraint(env, captures, input)
	})
}

// Checks type and constraints for floats
func builtinCheckFloat(env *lisp.LEnv, name string, constraints []*lisp.LVal) *lisp.LVal {
	rest := builtinCheckAny(env, constraints)
	// NB these aren't normal functions - they aren't looking for an array of args
	return newCapturedValidator(env, lisp.Formals("input"), rest, func(env *lisp.LEnv, input, captures *lisp.LVal) *lisp.LVal {
		if input.Type != lisp.LFloat {
			return lisp.ErrorConditionf(WrongType, "Input was not a float for type %s", name)
		}
		return applyConstraint(env, captures, input)
	})
}

// Checks type and constraints for numbers
func builtinCheckNumber(env *lisp.LEnv, name string, constraints []*lisp.LVal) *lisp.LVal {
	rest := builtinCheckAny(env, constraints)
	// NB these aren't normal functions - they aren't looking for an array of args
	return newCapturedValidator(env, lisp.Formals("input"), rest, func(env *lisp.LEnv, input, captures *lisp.LVal) *lisp.LVal {
		if input.Type != lisp.LInt && input.Type != lisp.LFloat {
			return lisp.ErrorConditionf(WrongType, "Input was not a number for type %s", name)
		}
		return applyConstraint(env, captures, input)
	})
}

// schemaKey is the ONE place a schema key string is turned into the LVal used
// to look it up in a sorted-map.  Every `.Get(` in this file goes through it,
// and TestSchemaKeysAreLookedUpAsStrings fails if a raw key LVal ever appears
// at a lookup again.
//
// THE KEY'S LVAL TYPE IS PART OF THE LOOKUP, NOT A LABEL ON IT.  lisp.Map is
// an interface with more than one implementation and they do NOT agree:
//
//   - the built-in sortedmap (lisp/maps.go) keys on LVal.Str for both LString
//     and LSymbol, so there a string lookup and a symbol lookup are the same
//     lookup -- and a string lookup also finds a symbol-keyed entry; but
//   - decoded JSON maps -- what json:load-string returns -- REJECT any key
//     whose Type is not LString, returning (LError, false).
//
// s:may-have-key looked its key up as lisp.Symbol(key) while s:has-key,
// s:when and s:no-other-keys all used strings.  On a JSON-decoded map that
// made Get return "not found" unconditionally, and may-have-key's "key is
// absent, so pass" branch swallowed it: the constraint was a silent no-op on
// exactly the maps it is most often written for.  Wrong answer, not a crash,
// so no fuzz target could see it.  See issue #325.
//
// STRING IS CANONICAL: it is what the other three constraints already used,
// it is the only key type a strict Map accepts, and it loses nothing on the
// built-in map where it matches symbol-keyed entries too.
func schemaKey(key string) *lisp.LVal {
	return lisp.String(key)
}

// Checks sorted-map has specified key and its type and constraints
func builtinHasKey(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
	key, ok := lisp.GoString(args.Cells[0])
	if !ok {
		return lisp.ErrorConditionf(FailedConstraint, "You must specify a key")
	}
	compares := make([]*lisp.LVal, 0)
	for _, v := range args.Cells[1:] {
		c := getHandler(env, v, "x", []*lisp.LVal{})
		// Propagate at CONSTRUCTION -- see builtinArrayOf.
		if c.IsError() {
			return c
		}
		compares = append(compares, c)
	}
	// NB these aren't normal functions - they aren't looking for an array of args
	return newCapturedValidator(env, lisp.Formals("input"), lisp.QExpr(compares), func(env *lisp.LEnv, input, captures *lisp.LVal) *lisp.LVal {
		if input.Type != lisp.LSortMap {
			return lisp.ErrorConditionf(WrongType, "Input is not sorted map")
		}
		matched := false
		// The !ok branch here is already the LOUD one: a map that cannot be
		// searched for this key and a map that simply lacks it both fail.
		// s:may-have-key's equivalent branch PASSES, which is why it needs the
		// extra distinction the sibling below draws.
		val, ok := input.Map().Get(schemaKey(key))
		if !ok {
			return lisp.ErrorConditionf(FailedConstraint, "Map does not have key %s", key)
		}
		for _, compare := range captures.Cells {
			r := applyConstraint(env, compare, val)
			if mustPropagate(r) {
				return r
			}
			// Any result that is not an error is a match: see
			// builtinArrayOf.
			if !r.IsError() {
				matched = true
				break
			}
		}
		if !matched {
			return lisp.ErrorConditionf(WrongType, "Key %s was of wrong type", key)
		}
		return lisp.String(key)
	})
}

// Checks if sorted-map has specified key and if so, its type and constraints
func builtinMayHaveKey(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
	key, ok := lisp.GoString(args.Cells[0])
	if !ok {
		return lisp.ErrorConditionf(FailedConstraint, "You must specify a key")
	}
	compares := make([]*lisp.LVal, 0)
	for _, v := range args.Cells[1:] {
		c := getHandler(env, v, "x", []*lisp.LVal{})
		// Propagate at CONSTRUCTION -- see builtinArrayOf.
		if c.IsError() {
			return c
		}
		compares = append(compares, c)
	}
	// NB these aren't normal functions - they aren't looking for an array of args
	return newCapturedValidator(env, lisp.Formals("input"), lisp.QExpr(compares), func(env *lisp.LEnv, input, captures *lisp.LVal) *lisp.LVal {
		if input.Type != lisp.LSortMap {
			return lisp.ErrorConditionf(WrongType, "Input is not sorted map")
		}
		matched := false
		val, ok := input.Map().Get(schemaKey(key))
		if !ok {
			// Get signals two different things through the same false: "no
			// such key" (val is nil-ish) and "this map cannot hold a key of
			// that type at all" (val is an LError).  Only the first means
			// absent.  Treating the second as absent is precisely how #325
			// hid -- the constraint passed on every input it was given.  No
			// in-tree Map reaches this branch now that the key is always an
			// LString; it is here so a future strict Map implementation
			// cannot silently reproduce the same no-op.
			if val.IsError() {
				return env.ErrorConditionf(WrongType,
					"Map cannot be searched for key %s: %v", key, val)
			}
			return lisp.String(key)
		}
		for _, compare := range captures.Cells {
			r := applyConstraint(env, compare, val)
			if mustPropagate(r) {
				return r
			}
			// Any result that is not an error is a match: see
			// builtinArrayOf.
			if !r.IsError() {
				matched = true
				break
			}
		}
		if !matched {
			return lisp.ErrorConditionf(WrongType, "Key %s was of wrong type", key)
		}
		return lisp.String(key)
	})
}

// Checks only the keys specified in its children exist on the sorted map
func builtinNoOtherKeys(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
	constraints := make([]*lisp.LVal, 0)
	for _, v := range args.Cells {
		c := getHandler(env, v, "x", []*lisp.LVal{})
		// Propagate at CONSTRUCTION -- see builtinArrayOf.
		if c.IsError() {
			return c
		}
		constraints = append(constraints, c)
	}
	// NB these aren't normal functions - they aren't looking for an array of args
	return newCapturedValidator(env, lisp.Formals("input"), lisp.QExpr(constraints), func(env *lisp.LEnv, input, captures *lisp.LVal) *lisp.LVal {
		// Check the type first, as s:has-key does. input.Map panics on a
		// value that is not a sorted-map.
		if input.Type != lisp.LSortMap {
			return lisp.ErrorConditionf(WrongType, "Input is not sorted map")
		}
		allowedKeys := make(map[string]bool)
		for _, c := range captures.Cells {
			val := applyConstraint(env, c, input)
			if val.IsError() {
				return val
			} else if val.Type == lisp.LString {
				allowedKeys[val.Str] = true
			}
		}
		for _, mapKey := range input.Map().Keys().Cells {
			if mapKey.Type != lisp.LString && mapKey.Type != lisp.LSymbol {
				return env.ErrorConditionf(FailedConstraint, "Map is not allowed to have key '%s'", mapKey)
			}
			if _, ok := allowedKeys[mapKey.Str]; !ok {
				return env.ErrorConditionf(FailedConstraint, "Map is not allowed to have key '%s'", mapKey)
			}
		}
		return lisp.Nil()
	})
}

// Checks sorted-map key when a condition on another key is met
//
// THE GUARD CONSTRAINT IS VALIDATED AT CONSTRUCTION, NOT AT APPLICATION.
// s:when reads a type failure from its guard as "the condition is not met,
// skip these checks".  That is correct for a real constraint and catastrophic
// for anything else: an error meaning "this is not a constraint", read the
// same way at application time, would silently skip the WHOLE CLAUSE.  Since
// luthersystems/elps#1024 an error that is not a type failure propagates
// (mustPropagate), but the check at construction still refuses a guard that
// is not a constraint before any data reaches it.
//
//	(set 'M (s:make-validator "M" s:sorted-map (s:has-key "a" s:int) (s:has-key "b" s:int)
//	                          (s:when "a" identity "b" (s:gt 100))))
//	(s:validate M (sorted-map "a" 1 "b" 1))
//
// Before any of this work that expression raised [INTERNAL-PANIC] -- loud, and
// obviously broken.  Routing the guard through applyConstraint and stopping
// there would make it return () -- VALIDATION PASSES, with b = 1 against a
// constraint demanding b > 100.  A crash in a validator is bad; a validator
// that quietly approves invalid data is worse.  Rejecting at construction, the
// way s:not does, is the only placement where the inversion cannot bite.
func builtinWhen(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
	// Both keys are captured as Go strings at CONSTRUCTION and re-minted
	// through schemaKey at application, rather than the argument LVals being
	// handed to Get directly.  Behaviour is unchanged -- GoString only
	// succeeds for an LString, so these were already string lookups -- but it
	// puts s:when under the same single funnel as its siblings, which is what
	// makes the drift guard able to see every lookup in the file.  See #325.
	whenKey, ok := lisp.GoString(args.Cells[0])
	if !ok {
		return lisp.ErrorConditionf(FailedConstraint, "You must specify a key")
	}
	matchKey, ok := lisp.GoString(args.Cells[2])
	if !ok {
		return lisp.ErrorConditionf(FailedConstraint, "You must specify a match key")
	}
	whenConstraint := getHandler(env, args.Cells[1], "x", []*lisp.LVal{})
	if whenConstraint.IsError() {
		return whenConstraint
	}
	if !isValidator(whenConstraint) {
		return lisp.ErrorConditionf(BadArgs, "Guard value is not a constraint")
	}
	// The guard comes first and the constraints follow it, in one list: a
	// nested list would keep the validator from being shared between VMs
	// (newCapturedValidator).
	captures := make([]*lisp.LVal, 1, len(args.Cells)-2)
	captures[0] = whenConstraint
	for _, v := range args.Cells[3:] {
		c := getHandler(env, v, "x", []*lisp.LVal{})
		if c.IsError() {
			return c
		}
		captures = append(captures, c)
	}
	// NB these aren't normal functions - they aren't looking for an array of args
	return newCapturedValidator(env, lisp.Formals("input"), lisp.QExpr(captures), func(env *lisp.LEnv, input, captures *lisp.LVal) *lisp.LVal {
		// input.Map() panics ("not sorted-map: int") on anything else. s:when
		// is reachable under s:any, where no earlier constraint has checked
		// the type: (set 'T (s:make-validator "T" "any" (s:when "a" s:int "b"
		// s:int))) then (s:validate T 1).
		if input.Type != lisp.LSortMap {
			return lisp.ErrorConditionf(WrongType, "Input is not sorted map")
		}
		lMap := input.Map()
		whenVal, _ := lMap.Get(schemaKey(whenKey))
		testVal, _ := lMap.Get(schemaKey(matchKey))
		val := applyConstraint(env, captures.Cells[0], whenVal)
		if mustPropagate(val) {
			return val
		}
		if val.IsError() {
			// Guard not satisfied: this clause does not apply. Safe only
			// because whenConstraint was proven to be a real constraint at
			// construction -- see the doc comment.
			return lisp.Nil()
		}
		for _, c := range captures.Cells[1:] {
			val := applyConstraint(env, c, testVal)
			if val.IsError() {
				return val
			}
		}
		return lisp.Nil()
	})
}

// Checks if value is false
func builtinIsFalse(env *lisp.LEnv, _ *lisp.LVal) *lisp.LVal {
	// NB these aren't normal functions - they aren't looking for an array of args
	return newValidator(env, lisp.Formals(), func(env *lisp.LEnv, input, _ *lisp.LVal) *lisp.LVal {
		if !input.IsSymbol(lisp.FalseSymbol) {
			return env.ErrorConditionf(FailedConstraint, "Value %v is not false", input)
		}
		return lisp.Nil()
	})
}

// Checks if value is true
func builtinIsTrue(env *lisp.LEnv, _ *lisp.LVal) *lisp.LVal {
	// NB these aren't normal functions - they aren't looking for an array of args
	return newValidator(env, lisp.Formals(), func(env *lisp.LEnv, input, _ *lisp.LVal) *lisp.LVal {
		if !input.IsSymbol(lisp.TrueSymbol) {
			return env.ErrorConditionf(FailedConstraint, "Value %v is not true", input)
		}
		return lisp.Nil()
	})
}

// Checks if value can reasonably be considered to be false
func builtinIsFalsy(env *lisp.LEnv, _ *lisp.LVal) *lisp.LVal {
	// NB these aren't normal functions - they aren't looking for an array of args
	return newValidator(env, lisp.Formals(), func(env *lisp.LEnv, input, _ *lisp.LVal) *lisp.LVal {
		if !isTruthy(input) {
			return lisp.Nil()
		}
		return env.ErrorConditionf(FailedConstraint, "Value %v is not falsy", input)
	})
}

// Checks if value can reasonably be considered to be true
func builtinIsTruthy(env *lisp.LEnv, _ *lisp.LVal) *lisp.LVal {
	// NB these aren't normal functions - they aren't looking for an array of args
	return newValidator(env, lisp.Formals(), func(env *lisp.LEnv, input, _ *lisp.LVal) *lisp.LVal {
		if isTruthy(input) {
			return lisp.Nil()
		}
		return env.ErrorConditionf(FailedConstraint, "Value %v is not truthy", input)
	})
}

// isTruthy reports whether input can reasonably be considered true. It is
// the rule of s:is-truthy, and s:is-falsy is its negation.
func isTruthy(input *lisp.LVal) bool {
	if input.IsSymbol(lisp.TrueSymbol) {
		return true
	}
	switch input.Type {
	case lisp.LArray:
		if arrayHasElements(input) {
			return true
		}
	case lisp.LSortMap, lisp.LBytes:
		// A map's entries live in Map() and bytes in Bytes(), not in
		// Cells, so Len is the only correct measure.
		if input.Len() > 0 {
			return true
		}
	case lisp.LString:
		if len(input.Str) > 0 && input.Str != lisp.FalseSymbol {
			return true
		}
	case lisp.LInt:
		if input.Int > 0 {
			return true
		}
	case lisp.LFloat:
		if input.Float > 0.0 {
			return true
		}
	case lisp.LInvalid, lisp.LError, lisp.LSymbol,
		lisp.LSExpr, lisp.LFun, lisp.LQuote, lisp.LNative, lisp.LTaggedVal,
		lisp.LMarkTerminal, lisp.LMarkTailRec, lisp.LMarkMacExpand,
		lisp.LTypeMax:
		// Not truthy.  Symbols other than 'true are handled by the
		// TrueSymbol check above; everything else here has no truthiness
		// rule and is rejected.  Enumerated so a new LType has to pick a
		// side rather than defaulting to "not truthy".
	}
	return false
}

// Reverses a constraint
func builtinIsNot(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
	constraint := args.Cells[0]
	// Rejected at CONSTRUCTION, not at application. s:not inverts its inner
	// constraint's result, so a "not a schema constraint" error raised at
	// application time would be read as "the inner constraint failed" and
	// s:not would PASS -- turning a loud crash into a silent wrong answer.
	// Same inversion hazard as s:when; see builtinWhen.
	if !isValidator(constraint) {
		return lisp.ErrorConditionf(BadArgs, "Value is not a constraint")
	}
	// NB these aren't normal functions - they aren't looking for an array of args
	return newCapturedValidator(env, lisp.Formals(), constraint, func(env *lisp.LEnv, input, captures *lisp.LVal) *lisp.LVal {
		val := applyConstraint(env, captures, input)
		if mustPropagate(val) {
			return val
		}
		if val.IsError() {
			return lisp.Nil()
		}
		return lisp.ErrorConditionf(FailedConstraint, "Inner constraint did not return an error")
	})
}
