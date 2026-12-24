// elpspath — positional-arg path operations
//
// The elpspath API addresses locations inside nested data structures with
// positional path steps: each step is an ordinary ELPS value — no
// mini-language to learn and no runtime string parsing. (parse-path is the
// deliberate exception: it converts a string path that arrives as data into
// those steps, once, so the operations themselves stay parse-free.) (A legacy jq-string
// path DSL is still spoken by builtins downstream in
// luthersystems/substrate, over the parser in selector.go; see below.)
//
// # Builtins
//
// All functions take a data structure as the first argument, followed by
// zero or more path steps. Functions ending in "!" mutate in place;
// ? reads without copying. The copying writes rebuild maps, lists and vectors;
// tagged and quote wrappers are rebuilt recursively. Other values, including
// functions, are opaque leaves shared by reference. Further steps into a
// leaf fail with its type and location. Out-of-range integer writes leave the
// document unchanged. In-place list element edits remain unsupported.
// The copying writes validate the whole document first: containers,
// including those inside tagged and quote wrappers, must be acyclic, and
// arrays must be one-dimensional, because a copying write copies every part
// of it. ? with at least one step does not (#960), nor do the mutating
// writes (#1005); ? with none still does, because there is no path to scope
// it to and embedders use it as a write gate. A read or a mutating write
// with a finite path never walks beyond the containers on that path (and
// the elements an iterator fans out over), and never recurses into the
// value it returns, so a fault elsewhere cannot change its answer;
// validating the whole document made every such call cost O(document). The
// accessors on the path refuse a bad shape they step into themselves. Opaque
// internals are not walked.
//
//	(elpspath:?      val &rest steps)             ; get
//	(elpspath:?set!  val &rest steps-and-value)   ; set (mutating)
//	(elpspath:?set   val &rest steps-and-value)   ; set (copy)
//	(elpspath:?del!  val &rest steps)             ; delete (mutating)
//	(elpspath:?del   val &rest steps)             ; delete (copy)
//	(elpspath:?nil!  val &rest steps)             ; nil (mutating)
//	(elpspath:?nil   val &rest steps)             ; nil (copy)
//	(elpspath:parse-path selector)                ; string path -> steps
//
// For ?set! and ?set the last variadic argument is always the new value;
// everything before it is treated as path steps.
//
// # Path step types
//
//	Type             Meaning        Example        jq analogue
//	─────────────    ───────        ───────        ───────────
//	string           map key        "foo"          .foo
//	int              array index    0, -1          [0], [-1]
//	symbol '*        iterate all    '*             []
//	list (range a b) array slice    '(range 1 3)   [1:3]
//
// # Examples
//
// Basic access:
//
//	(elpspath:? obj "name")                   ; get a key
//	(elpspath:? obj "address" "city")         ; nested keys
//	(elpspath:? obj "items" 0)                ; array index
//	(elpspath:? obj "items" -1)               ; last element
//
// Iterators:
//
//	(elpspath:? users '* "name")              ; all user names
//	(elpspath:? obj '* "tags" 0)              ; first tag from each item
//	(elpspath:? org "teams" '* "members" '* "name")  ; double iterate (flattens)
//
// Ranges:
//
//	(elpspath:? scores '(range 1 3))          ; elements [1,3)
//
// Mutations:
//
//	(elpspath:?set! user "profile" "bio" "hello")    ; mutating set
//	(set new (elpspath:?set user "profile" "bio" "hello"))  ; copy set
//	(elpspath:?set! data "users" '* "active" true)   ; set via iterator
//
// Deletes:
//
//	(elpspath:?del! user "tmp-field")                 ; mutating delete
//	(set clean (elpspath:?del obj "metadata" "internal-id"))  ; copy delete
//	(elpspath:?del! records '* "cache")               ; delete via iterator
//
// Nils:
//
//	(elpspath:?nil! record "deprecated")              ; null a field in place
//	(set redacted (elpspath:?nil patient "ssn"))       ; null with copy
//
// Dynamic paths (steps are plain values, so no string splicing is needed):
//
//	(defun get-field (obj field)
//	  (elpspath:? obj field))
//
//	(defun get-nth-result (resp n)
//	  (elpspath:? resp "results" n "value"))
//
// # Legacy jq-string DSL
//
// The deprecated legacy BUILTINS (get-path, set-path!, etc.), which encode
// paths as jq-style strings, did not move here: they remain downstream in
// luthersystems/substrate, whose loader composes them into this same
// lisp-visible elpspath package. The positional-arg API is ~3-4x faster
// because it skips regex-based string parsing — path steps are dispatched
// by type switch.
//
// The PARSER those builtins are built on does live here, as the Go-level
// ParseSelector in selector.go (issue #564): it is pure translation of a
// selector string into the exported Path constructors, so leaving it
// downstream meant one repository owning the syntax of a path language whose
// semantics live in another. The one lisp-visible way to reach it is
// parse-path, which converts a selector string into path steps rather than
// operating on a document with it.
package libelpspath

import (
	"errors"
	"fmt"
	"strings"

	"github.com/luthersystems/elps/lisp"
)

// ArgsToPath converts positional ELPS args into a Path.
// Each arg is dispatched by type:
//   - LString → Dot(key)
//   - LInt → Index(i)
//   - LSymbol "*" → Iter()
//   - LSExpr (range from to) → Range(from, to, false)
//   - LSExpr (range from) → Range(from, 0, true), the end resolved against
//     the input length at evaluation time (issue #563)
//
// More than maxPathSteps iterator steps are refused before compiling
// nested iterators, which would otherwise recurse over program-built values.
//
// A step copies at MaxValueDepth unless the operation is run through
// setPath, deletePath or nilPath, which carry the caller's own limit; the
// query builtins below take that from env.Runtime.ValueDepthLimit().
func ArgsToPath(args []*lisp.LVal) (Path, error) {
	if len(args) == 0 {
		return Root(Chain()), nil
	}
	steps := make([]Path, 0, len(args))
	iterators := 0
	for i, arg := range args {
		step, err := argToStep(arg)
		if err != nil {
			return nil, fmt.Errorf("step %d: %w", i, err)
		}
		if _, ok := step.(*iterPath); ok {
			iterators++
			if iterators > maxPathSteps {
				return nil, lisp.ValueDepthError(maxPathSteps)
			}
		}
		steps = append(steps, step)
	}
	return Root(Chain(steps...)), nil
}

func argToStep(arg *lisp.LVal) (Path, error) {
	switch arg.Type {
	case lisp.LString:
		return Dot(arg.Str), nil
	case lisp.LInt:
		return Index(arg.Int), nil
	case lisp.LSymbol:
		if arg.Str == "*" {
			return Iter(), nil
		}
		return nil, fmt.Errorf("unsupported symbol: %s (only '* is supported)", arg.Str)
	case lisp.LSExpr:
		return parseSExprStep(arg)
	default:
		return nil, fmt.Errorf("unsupported path step type: %v", arg.Type)
	}
}

// parseSExprStep parses an s-expression path step like (range 1 3).
func parseSExprStep(expr *lisp.LVal) (Path, error) {
	cells := expr.Cells
	if len(cells) == 0 {
		return nil, errors.New("empty path expression")
	}
	head := cells[0]
	if head.Type != lisp.LSymbol {
		return nil, fmt.Errorf("path expression head must be a symbol, got %v", head.Type)
	}
	switch head.Str {
	case "range":
		// One argument is the open-ended slice: (range from) means
		// [from, len). Two is the explicit half-open [from, to).
		//
		// The engine has always been able to express the open end --
		// rangePath carries an implicitTo flag and validateRange resolves
		// it against the input length -- but until issue #563 no elps
		// surface could construct one, so the capability was reachable
		// only by an embedder building Path values directly.
		if len(cells) != 2 && len(cells) != 3 {
			return nil, fmt.Errorf("range requires 1 or 2 arguments (from [to]), got %d", len(cells)-1)
		}
		from := cells[1]
		if from.Type != lisp.LInt {
			return nil, fmt.Errorf("range 'from' must be an integer, got %v", from.Type)
		}
		if len(cells) == 2 {
			// to is ignored when implicitTo is set; validateRange
			// overwrites it with the input length.
			return Range(from.Int, 0, true), nil
		}
		to := cells[2]
		if to.Type != lisp.LInt {
			return nil, fmt.Errorf("range 'to' must be an integer, got %v", to.Type)
		}
		return Range(from.Int, to.Int, false), nil
	default:
		return nil, fmt.Errorf("unsupported path expression: %s", head.Str)
	}
}

// requireFirstArg rejects a call carrying no arguments at all.
//
// The noun names what the missing argument IS, because the nine builtins do
// not agree about that: eight take a document first, and parse-path takes a
// selector string and no document at all. Reporting "parse-path requires a
// document argument" describes a signature that function does not have.
//
// Every document builtin below starts by reading args.Cells[0] as the
// document, and through the EVALUATOR that read is safe: the formals name
// "val" as a required parameter, so a lisp caller writing (?) is refused with
// "invalid number of arguments: 0" before the builtin ever runs.
//
// These functions are EXPORTED, though, and the arity guarantee lives in the
// REGISTRATION rather than in the function. A Go caller reaching one
// directly -- an embedder composing this package under its own formals, a
// test -- indexes an empty slice and panics:
//
//	runtime error: index out of range [0] with length 0
//
// All eight that existed then did. That is the same shape as the zero-dimensional array crash
// this package fixed alongside it: an exported entry point trusting a
// precondition only its caller can establish. ?set and ?set! already checked
// the OTHER end of the argument list for exactly this reason -- the trailing
// value -- so the document end was the half that was missing.
//
// It guards the LENGTH, not args itself. A Go-nil *LVal is not a value the
// reader or the evaluator can produce, and every LVal-consuming function in
// the repository dereferences its argument, so checking for one here would
// buy nothing and imply a contract the rest of the codebase does not keep.
func requireFirstArg(env *lisp.LEnv, name, noun string, args *lisp.LVal) *lisp.LVal {
	if len(args.Cells) < 1 {
		return env.Errorf("%s requires a %s argument", name, noun)
	}
	return nil
}

// getPlain reads a path of plain key and index steps, which is what most
// reads are, without building a Path for it.  The Path was most of the cost
// of such a read: an object per step, one per wrapper, and two slices, all
// dropped as soon as the read returned.  nilSafe is copyOp.nilSafe.
//
// Each step runs the same Get as the Path's step, so the two cannot disagree
// on a value.  getPlain never reports an error: it returns false and the
// caller reads again through the Path, which words the error with the path it
// failed at.  A read changes nothing, so the second pass gives the same
// answer.
func getPlain(val *lisp.LVal, steps []*lisp.LVal, nilSafe bool) (*lisp.LVal, bool) {
	// Look at every step first.  A step that is not a valid path is an error
	// even where ?? would stop before it.
	for _, step := range steps {
		if step.Type != lisp.LString && step.Type != lisp.LInt {
			return nil, false
		}
	}
	for _, step := range steps {
		if nilSafe && val.IsNil() {
			return lisp.Nil(), true
		}
		var err error
		if step.Type == lisp.LString {
			val, err = (&dotPath{key: step.Str}).Get(val)
		} else {
			val, err = (&indexPath{index: step.Int}).Get(val)
		}
		if err != nil {
			return nil, false
		}
	}
	return val, true
}

// setPlain is getPlain for ?set!: it stores newVal at the end of a path of
// plain steps and reports whether it did.  When it returns false it has
// stored nothing, because a step's SetMutate fails before it stores, and the
// caller writes again through the Path to get the error.
func setPlain(val *lisp.LVal, steps []*lisp.LVal, newVal *lisp.LVal) bool {
	last := len(steps) - 1
	if last < 0 {
		return false
	}
	in, ok := getPlain(val, steps[:last], false)
	if !ok {
		return false
	}
	var err error
	switch step := steps[last]; step.Type {
	case lisp.LString:
		_, err = (&dotPath{key: step.Str}).SetMutate(in, newVal)
	case lisp.LInt:
		_, err = (&indexPath{index: step.Int}).SetMutate(in, newVal)
	default:
		return false
	}
	return err == nil
}

// BuiltinQueryGet implements (elpspath:? val &rest steps).
func BuiltinQueryGet(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
	if lerr := requireFirstArg(env, "?", "document", args); lerr != nil {
		return lerr
	}
	val := args.Cells[0]
	steps := args.Cells[1:]
	// With no steps there is no path to scope the read to, and
	// (elpspath:? v) is the idiom embedders use as a whole-document write
	// gate (substrate's checkSimpleType), so it keeps the gate. Hot reads
	// always have steps and never pay for it.
	if len(steps) == 0 {
		if err := okSimpleType(val); err != nil {
			return env.Error(err)
		}
	}
	if data, ok := getPlain(val, steps, false); ok {
		return data
	}
	// Otherwise no whole-document gate, unlike the writes (#960): the read only
	// visits containers on its path, and the accessors refuse a bad shape
	// when the path steps into one -- toCells an array that is not
	// one-dimensional, indexTypeError any wrapper or leaf, and errNilCell a
	// host-built Go nil cell.
	path, err := ArgsToPath(steps)
	if err != nil {
		return env.Error(err)
	}
	if !hasIterStep(steps) {
		var data *lisp.LVal
		var opErr error
		if hasRangeStep(path) {
			// A range window aliases the document's cells; this op only
			// asks getPath to refuse a Go nil among them (see
			// copyOp.checkReadCells). Plain key/index reads skip it.
			data, opErr = getPath(path, val, &copyOp{checkReadCells: true})
		} else {
			data, opErr = path.Get(val)
		}
		if opErr != nil {
			return env.Error(opErr)
		}
		return data
	}
	// An iterator's work is counted and paid for (budget.go).
	op := newQueryOp(env)
	op.checkReadCells = true
	data, err := getPath(path, val, op)
	return opResult(env, op, data, err)
}

// BuiltinQueryGetNilSafe implements (elpspath:?? val &rest steps), the
// nil-safe read of luthersystems/elps#974.
//
// ? returns nil for a missing key or an out-of-range index, but a later
// step into that nil raises "first argument is nil".  A deep read of
// optional data then needs ignore-errors, which also hides a wrong type in
// the data or the path.  ?? stops at nil instead and returns nil.  A step
// into a leaf of the wrong type still raises the error of ?.
//
// It is ? with one flag on the operation (copyOp.nilSafe), so it walks the
// path once, counts iterator work as ? does, and words its errors as ? does.
func BuiltinQueryGetNilSafe(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
	if lerr := requireFirstArg(env, "??", "document", args); lerr != nil {
		return lerr
	}
	val := args.Cells[0]
	steps := args.Cells[1:]
	if len(steps) == 0 {
		// No steps: the whole-document gate of (elpspath:? v) applies.
		return BuiltinQueryGet(env, args)
	}
	if data, ok := getPlain(val, steps, true); ok {
		return data
	}
	path, err := ArgsToPath(steps)
	if err != nil {
		return env.Error(err)
	}
	op := newQueryOp(env)
	op.checkReadCells = true
	op.nilSafe = true
	data, err := getPath(path, val, op)
	return opResult(env, op, data, err)
}

// BuiltinQuerySetMutate implements (elpspath:?set! val &rest steps-and-value).
// The last vararg is the new value; all preceding varargs are path steps.
//
// ?set!, ?del! and ?nil! run no whole-document gate
// (luthersystems/elps#1005).  A mutating write changes one container at the
// end of its path, or one per element under an iterator, and copies nothing.  It steps through the
// containers on its path with the same accessors a read uses, and those
// refuse every bad shape a step meets: an array that is not one-dimensional
// (toCells), a tagged value or quote wrapper (indexTypeError), and a Go nil
// cell.  A cycle off the path is never walked, and a path is finite, so a
// cycle on it is walked one step at a time and never recursed through.  So a
// fault off the path cannot affect the write, as #960 found for reads.
// Under iterators the work follows the elements the iterators visit, which a
// cycle, like a shared subtree, makes exponential in the number of iterator
// steps; the iterator work budget of #722 meters it (budget.go,
// TestIterBudgetCyclicDocument).
//
// The gate made each write cost the whole document.  A program that builds a
// document of n entries with n writes then paid for n walks: quadratic in n,
// 4.4 s for 5000 writes, 8 ms after the fix.  The new value is
// still checked, because it becomes part of the document and its cost
// follows what is written, not what is already there.
//
// ?set, ?del and ?nil keep the gate.  They copy the whole document anyway,
// so the gate costs a constant factor, and the copy needs a sound graph.
func BuiltinQuerySetMutate(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
	if lerr := requireFirstArg(env, "?set!", "document", args); lerr != nil {
		return lerr
	}
	val := args.Cells[0]
	rest := args.Cells[1:]
	if len(rest) < 1 {
		return env.Errorf("?set! requires at least a value argument")
	}
	steps, newVal := rest[:len(rest)-1], rest[len(rest)-1]
	// No whole-document gate (#1005): see BuiltinQuerySetMutate.  The new
	// value is still checked, at a cost that follows what is written.
	if err := okSimpleType(newVal); err != nil {
		return env.Error(err)
	}
	if setPlain(val, steps, newVal) {
		return val
	}
	path, err := ArgsToPath(steps)
	if err != nil {
		return env.Error(err)
	}
	if !hasIterStep(steps) && !hasRangeStep(path) {
		data, opErr := path.SetMutate(val, newVal)
		if opErr != nil {
			return env.Error(opErr)
		}
		return data
	}
	op := newQueryOp(env)
	data, err := setMutatePath(path, val, newVal, op)
	return opResult(env, op, data, err)
}

// BuiltinQuerySet implements (elpspath:?set val &rest steps-and-value).
// The last vararg is the new value; all preceding varargs are path steps.
func BuiltinQuerySet(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
	if lerr := requireFirstArg(env, "?set", "document", args); lerr != nil {
		return lerr
	}
	val := args.Cells[0]
	rest := args.Cells[1:]
	if len(rest) < 1 {
		return env.Errorf("?set requires at least a value argument")
	}
	steps, newVal := rest[:len(rest)-1], rest[len(rest)-1]
	if err := okSimpleType(val); err != nil {
		return env.Error(err)
	}
	if err := okSimpleType(newVal); err != nil {
		return env.Error(err)
	}
	path, err := ArgsToPath(steps)
	if err != nil {
		return env.Error(err)
	}
	op := newQueryOp(env)
	data, err := setPath(path, val, newVal, op)
	return opResult(env, op, data, err)
}

// BuiltinQueryDeleteMutate implements (elpspath:?del! val &rest steps).
func BuiltinQueryDeleteMutate(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
	if lerr := requireFirstArg(env, "?del!", "document", args); lerr != nil {
		return lerr
	}
	val := args.Cells[0]
	steps := args.Cells[1:]
	// No whole-document gate (#1005): see BuiltinQuerySetMutate.
	path, err := ArgsToPath(steps)
	if err != nil {
		return env.Error(err)
	}
	if !hasIterStep(steps) {
		data, opErr := path.DeleteMutate(val)
		if opErr != nil {
			return env.Error(opErr)
		}
		return data
	}
	op := newQueryOp(env)
	data, err := deleteMutatePath(path, val, op)
	return opResult(env, op, data, err)
}

// BuiltinQueryDelete implements (elpspath:?del val &rest steps).
func BuiltinQueryDelete(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
	if lerr := requireFirstArg(env, "?del", "document", args); lerr != nil {
		return lerr
	}
	val := args.Cells[0]
	steps := args.Cells[1:]
	if err := okSimpleType(val); err != nil {
		return env.Error(err)
	}
	path, err := ArgsToPath(steps)
	if err != nil {
		return env.Error(err)
	}
	op := newQueryOp(env)
	data, err := deletePath(path, val, op)
	return opResult(env, op, data, err)
}

// BuiltinQueryNilMutate implements (elpspath:?nil! val &rest steps).
func BuiltinQueryNilMutate(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
	if lerr := requireFirstArg(env, "?nil!", "document", args); lerr != nil {
		return lerr
	}
	val := args.Cells[0]
	steps := args.Cells[1:]
	// No whole-document gate (#1005): see BuiltinQuerySetMutate.
	path, err := ArgsToPath(steps)
	if err != nil {
		return env.Error(err)
	}
	if !hasIterStep(steps) {
		data, opErr := path.NilMutate(val)
		if opErr != nil {
			return env.Error(opErr)
		}
		return data
	}
	op := newQueryOp(env)
	data, err := nilMutatePath(path, val, op)
	return opResult(env, op, data, err)
}

// BuiltinQueryNil implements (elpspath:?nil val &rest steps).
func BuiltinQueryNil(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
	if lerr := requireFirstArg(env, "?nil", "document", args); lerr != nil {
		return lerr
	}
	val := args.Cells[0]
	steps := args.Cells[1:]
	if err := okSimpleType(val); err != nil {
		return env.Error(err)
	}
	path, err := ArgsToPath(steps)
	if err != nil {
		return env.Error(err)
	}
	op := newQueryOp(env)
	data, err := nilPath(path, val, op)
	return opResult(env, op, data, err)
}

// BuiltinParsePath implements (elpspath:parse-path selector).
//
// It returns a LIST and not a vector because apply takes a list, and
// splicing the steps into a ? call is the entire point of the function.
//
// IT IS STRICTER THAN ParseSelector, in exactly one way, and this is the
// layer that difference belongs at. A bracket-led selector is cut at its
// first newline and the tail dropped in silence (see ParseSelector's second
// wart), so `.[0]\n.password` converts to the single step 0 -- a PREFIX of
// the path that was asked for, with no error anywhere. Through the pattern
// this function exists for,
//
//	(apply ?set (concat 'list (list obj) (parse-path sel) (list v)))
//
// that replaces the whole of element 0 instead of its "password" field. It is
// the same failure mode the empty step list has -- a shorter path is a
// LIVE path, not a dead one -- which is why a malformed selector already
// raises here rather than returning no steps.
//
// So a selector whose tail would be discarded is REFUSED. This is new surface
// with no downstream counterpart, so nothing depends on the wart; the two Go
// functions keep it, agree with each other about it, and stay one grammar
// that FuzzParseSelector can hold to a single acceptance rule.
//
// The check costs one IndexByte over the selector on the happy path, and only
// for a selector that leads with a bracket at all.
func BuiltinParsePath(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
	if lerr := requireFirstArg(env, "parse-path", "selector", args); lerr != nil {
		return lerr
	}
	sel := args.Cells[0]
	if sel.Type != lisp.LString {
		return env.Errorf("selector must be a string, got %v", sel.Type)
	}
	// Before the parse, not after: on a selector that is cut AND malformed
	// the cut is the root cause, and "failed to parse" would send the reader
	// after the wrong half.
	if _, discarded := selectorBodyCut(strings.TrimSpace(sel.Str)); discarded != "" {
		return env.Errorf("selector may not span lines: %q would be silently discarded",
			strings.TrimSpace(discarded))
	}
	steps, err := SelectorSteps(sel.Str)
	if err != nil {
		return env.Error(err)
	}
	return lisp.QExpr(steps)
}
