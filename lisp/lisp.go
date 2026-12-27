// Copyright © 2018 The ELPS authors

package lisp

import (
	"bytes"
	"errors"
	"fmt"
	"strconv"
	"strings"
	"unsafe"

	"github.com/luthersystems/elps/parser/token"
)

// LType is the type of an LVal
type LType uint

// Possible LValType values
const (
	// LInvalid (0) is not a valid lisp type.
	LInvalid LType = iota
	// LInt values store an int in the LVal.Int field.
	LInt
	// LFloat values store a float64 in the LVal.Float field.
	LFloat
	// LError values store the condition name in Str and error data in Cells.
	// Go errors become LString data, retaining the Go error in that string
	// cell's Native field for host diagnostics.
	//
	// In addition, LError values store a copy of the function call stack at
	// the time of their creation in the LVal.Native field.  A handler-bind
	// handler reads it with the error-stack builtin (#734).
	LError
	// LSymbol values store a string representation of the symbol in the
	// LVal.Str field.
	LSymbol
	// LSExpr values are "list" values in lisp and store their values in
	// LVal.Cells.
	LSExpr
	// LFun values use the following fields in an LVal:
	// 		LVal.Str      The local name used to reference the function (if any)
	// 		LVal.Native   A funData object
	//
	// In addition to these fields, a function defined in lisp (with defun,
	// lambda, defmacro, etc) uses the LVal.Cells field to store the following
	// items:
	//		[0]  a list describing the function's arguments
	//		[1:] body expressions of the function (potentially no expressions)
	//
	// NOTE:  Native go functions (LBuiltin) don't have a lexical environment
	// by default.  If a native function needs a lexical environment in order
	// to evaluate further expressions it is expected to create one.  See the
	// implementation of the builtin ``let''.
	//
	// NOTE: Cells[1] in an LFun may contain a string literal which contains a
	// docstring.  To match common-lisp semantics and maintain backwards
	// compatibility a function with a body consisting of only a string literal
	// returns the string constant and is considered to have no documentation.
	// A builtin function may also include a docstring in Cells[1].
	LFun
	// LQuote values are special values only used to represents two or more
	// levels of quoting (e.g. ''3 or '''''''()).  The quoted value is stored
	// in LVals.Cells[0].  The first level of quoting takes places by setting
	// the LVal.quoted field on a value with a normal value in LVal.Type.
	// LQuote values must always have a true LVal.quoted field.
	LQuote
	// LString values store a string in the LVal.Str field.
	LString
	// LBytes values store a *[]byte in the LVal.Native field.  LVal.Native,
	// and the contained pointer, must must never be nil (the slice being
	// pointed to may be nil though).
	LBytes
	// LSortMap value uses the LVal.Map field to store a map.
	LSortMap
	// LArray values use the LVal.Cells slice to store the following items:
	//		[0] a list containing dimension cardinalities in index 0
	//  	[1] a list containing row-major ordered array values
	LArray
	// LNative values store a Go value in the LVal.Native field and can be used
	// by builtin functions to store values of any type.
	LNative
	// LTaggedVal is a user-defined type that uses the following fields in an
	// LVal:
	// 		LVal.Str      The user-defined type name
	// 		LVal.Cells[0] The user-data for the typed-value
	LTaggedVal
	// Mark LVals are used to trasmit information down the stack through return
	// values.  Because the LEnv does not evaluate expressions using a stack
	// based virtual machine these Mark values, which often wrap other LVal
	// data in their Cells, are passed back from functions.  Typically the
	// environment is solely responsible for managing mark values and
	// applications should never see them during calls to builtin functions.
	LMarkTerminal  // LEnv marks the frame as terminal and evaluates tho contained expr
	LMarkTailRec   // LEnv resumes a call a set number of frames down the stack.
	LMarkMacExpand // LEnv will evaluate the returned LVal a subsequent time.
	// LTypeMax is not a real type but represents a value numerically greater
	// than all valid LType values.  It also can be used to determine the
	// number of valid LType values.
	LTypeMax
)

var lvalTypeStrings = []string{
	LInvalid:       "INVALID",
	LInt:           "int",
	LFloat:         "float",
	LError:         "error",
	LSymbol:        "symbol",
	LSExpr:         "list",
	LFun:           "function",
	LQuote:         "quote",
	LString:        "string",
	LBytes:         "bytes",
	LSortMap:       "sorted-map",
	LArray:         "array",
	LNative:        "native",
	LTaggedVal:     "tagged-value",
	LMarkTailRec:   "marker-tail-recursion",
	LMarkMacExpand: "marker-macro-expansion",
}

func (t LType) String() string {
	if t >= LType(len(lvalTypeStrings)) {
		return lvalTypeStrings[LInvalid]
	}
	return lvalTypeStrings[t]
}

// LFunType denotes special functions, either macros or special operators.
type LFunType uint8

// LFunType constants.  LFunNone indicates a normal function.
const (
	LFunNone LFunType = iota
	LFunMacro
	LFunSpecialOp
)

var lfunTypeStrings = []string{
	LFunNone:      "function",
	LFunMacro:     "macro",
	LFunSpecialOp: "operator",
}

func (ft LFunType) String() string {
	if ft >= LFunType(len(lfunTypeStrings)) { //nolint:gosec // bounded by iota constants
		return "invalid-function-type"
	}
	return lfunTypeStrings[ft]
}

// funData is the Native payload of every LFun value: the builtin
// implementation or the captured environment, plus the function's identity
// (FID, package).  Unexported (issue #382): the captured environment was
// the deepest aliasing channel left in the exported API — handing an
// embedder the *LEnv exposes the live Scope of every closure sharing it,
// invisible to the runtime seal.  External readers keep the narrow
// identity accessors (FID, Package, Builtin); in-repo tooling reaches the
// captured environment through internal/funraw.
//
// The FIELDS are unexported too, not just the type.  An unexported type
// reached through an exported field is not sealed: LFun values carry their
// funData in the exported LVal.Native, and reflect can read an EXPORTED
// field of an unexported struct and hand back a usable value
// (reflect.Value.Interface does not set the read-only flag for it).  With
// `Env` exported, an embedder could recover a closure's captured *LEnv
// with plain reflection and rebind inside it through the public Put — the
// exact channel this comment claims is closed.  Unexported fields make
// reflect.Value.Interface panic instead, so every other privatized field
// (LVal.source and its tooling record, LEnv.scope/parent/loc, MapData's
// backing) was already unreachable; these are now too.
type funData struct {
	builtin  LBuiltin
	env      *LEnv
	captures *builtinCaptures
	// reg is the registration record of a function, macro or special
	// operator that registration built: the function header registration
	// built, whose Str is the registered name (see builtinregistry.go).
	// It is nil for every other function.  It is immutable and shared by
	// every template VM, so it identifies the registration across forks.
	// A registered function's header is immutable: writing its fields
	// (Str included) is undefined.
	reg *LVal

	// loc is the captured environment's location register as it stood when
	// the function was defined.  bind gives the call environment this
	// snapshot rather than the captured environment's live register,
	// because eval READS env.loc before it rebinds it: the nesting-depth
	// guard and checkLimits both raise through env.ErrorConditionf, which
	// stamps env.loc into the error's rendered text and Source().  A
	// step-limit, nesting-limit or context cancellation that trips exactly
	// at a function-body entry therefore reports the definition site, which
	// is what the per-function child environment reported before functions
	// captured their defining environment directly.  Builtins leave it nil:
	// they carry no environment, so bind never reads it.
	loc *token.Location

	fid string
	pkg string
	// name memoises the display name pkgFunName would resolve through the
	// defining package's funNames table: the name this function was most
	// recently bound to in that package.  putName writes it on the same
	// line as the table entry, and only when the binding package is the
	// defining one, so a foreign package's binding never shadows it and the
	// documented most-recently-bound semantics hold.  Empty means fall back
	// to the table.  It exists because every call pushed a frame whose name
	// nobody reads until a stack is rendered, at the price of two map
	// lookups per call.  A shared funData never has it written after
	// publication: see shared.
	name string

	// shared is true for the function data of a builtin that a template
	// shares with every VM it mints (templateSharesBuiltin), and is set
	// before the template is published.  Many VMs read such a funData at
	// once, so no VM may write it: a binding that would write name records
	// the name in the defining package's sharedFunNames instead
	// (Package.setFunName), and
	// pkgFunName reads it from there first (luthersystems/elps#1039).
	shared bool

	// freeKeys is non-zero only for a builtin registered through
	// FreeKeywords (luthersystems/elps#745): one more than the number of its
	// required formals, which is where its &key section starts.  In a direct
	// call form, a keyword literal at a key-name position of that section is
	// passed as itself instead of evaluated, and so charges no step.  Zero
	// for every other function, so nothing else changes.  It is an int32 so
	// that positional fits beside it without growing the struct.
	freeKeys int32

	// positional caches what nativePositionalOK learns from the formals,
	// which is everything but the argument count (see positionalShape).  A
	// builtin call read the formals with a string test on each formal to
	// learn it again (luthersystems/elps#944).  The constructors write it
	// before the value is published, never a call: a template shares one
	// header with every VM.  Zero means not cached, and the call scans.
	positional int32

	// dropsList is true only for a kernel special operator or builtin that
	// keeps neither its argument list nor a slice of the list's cells once
	// it returns: the functions of callListDroppers (lisp/calllist.go) and
	// the definitions marked with DropsArgList.  AddSpecialOps,
	// AddBuiltins, BindBuiltins and RegisterBuiltins set it at
	// registration, from dropsCallList.  reusesCallList reads it, and the evaluator reuses the
	// list of a direct call of such a function.
	dropsList bool

	// effect is the effect class of a builtin, macro or special operator:
	// what calling it may do (lisp/stable.go).  Registration sets it from
	// the definition's Effect method, and PackageRegistry.SetBuiltinEffect
	// sets it before a template is published.  The zero value,
	// EffectUnclassified, is refused inside LEnv.CallStable, so a builtin
	// nobody has classified can never break a stable function's promise.
	// It is ignored for a Lisp function, whose body is checked call by
	// call instead.
	effect Effect
}

// macroExpansionContext is shared by all nodes in a single macro expansion.
// It records the macro call site, name, definition site, and unevaluated
// arguments for debugger inspection.  Unexported (issue #382): #370's stamp
// wrote expansion metadata onto shared parser nodes, so the only write path
// is the in-kernel stamp; external tooling reads a snapshot through the
// MacroExpansion accessor.
type macroExpansionContext struct {
	CallSite *token.Location // where the macro was invoked
	Name     string          // qualified macro name (e.g. "lisp:defun")
	DefSite  *token.Location // macro definition location (nil for builtins)
	Args     []*LVal         // unevaluated call-site arguments (for debugger scope)
}

// macroExpansionInfo is attached to LVal nodes produced by macro expansion.
// It is only allocated when a debugger is attached (Runtime.Debugger != nil),
// so production code pays zero allocation cost.
//
// The embedded *macroExpansionContext describes the macro CALL and is shared
// by every node of one expansion, by design.  This struct is the per-node
// half.  (*LVal).Copy does not carry either half across: the context's
// Args point at the tree the copy was made from, so a copy drops the
// record exactly as Fork and detach do (lisp/copier.go).
type macroExpansionInfo struct {
	*macroExpansionContext // shared across all nodes in one expansion

	// ID distinguishes one expansion node from another.  stampMacroExpansion
	// assigns it from Runtime.nextMacroExpID, monotonically increasing, so no
	// two nodes an expansion stamps share a value.
	//
	// It is unique per stamped node.  (*LVal).Copy used to duplicate it
	// -- Copy takes no *Runtime and had no counter to draw a fresh value
	// from -- so two distinct nodes could carry one ID, which the debugger's
	// stepper (exprStepLocation reads this into StepLocation.MacroID and
	// stepper.go steps on `loc.MacroID != s.start.MacroID`) would read as
	// one node and not pause between.  Copy now drops the whole record
	// (lisp/copier.go), as Fork and detach do, so a copy carries no ID and
	// that hazard (issue #466) has no path.
	ID int64
}

// MacroExpansionMeta is a read-only snapshot of the debug metadata attached
// to values produced by macro expansion while a debugger is attached.  It is
// returned by (*LVal).MacroExpansion; the metadata itself lives in
// unexported storage (issue #382) because the historical corruption in #370
// was a write of expansion metadata onto shared parser nodes — reads get a
// copy, and the in-kernel stamp is the only writer.
type MacroExpansionMeta struct {
	// CallSite is a copy of the location where the macro was invoked.
	CallSite *token.Location
	// DefSite is a copy of the macro definition location (nil for builtins).
	DefSite *token.Location
	// Name is the qualified macro name (e.g. "lisp:defun").
	Name string
	// Args holds the unevaluated call-site arguments.  The slice is a copy
	// but the nodes are the shared originals — read-only by contract (they
	// are typically sealed parse-tree nodes).
	Args []*LVal
	// ID is unique per stamped node, monotonically increasing within a
	// runtime.
	ID int64
}

// MacroExpansion returns a snapshot of v's macro-expansion debug metadata
// and reports whether v carries any.  Metadata exists only on nodes stamped
// during macro expansion while a debugger is attached (Runtime.Debugger !=
// nil); in production runs every value reports false.  The snapshot is a
// copy: mutating it does not touch v.
//
// MacroExpansion is nil-receiver safe: a nil LVal reports false.
func (v *LVal) MacroExpansion() (MacroExpansionMeta, bool) {
	if v == nil {
		return MacroExpansionMeta{}, false
	}
	mexp := v.macroExp()
	if mexp == nil || mexp.macroExpansionContext == nil {
		return MacroExpansionMeta{}, false
	}
	ctx := mexp.macroExpansionContext
	m := MacroExpansionMeta{
		Name: ctx.Name,
		ID:   mexp.ID,
	}
	m.CallSite = ctx.CallSite.Copy()
	m.DefSite = ctx.DefSite.Copy()
	if len(ctx.Args) > 0 {
		m.Args = Cells(ctx.Args).Clone()
	}
	return m, true
}

// LVal is a lisp value
//
// Field order is chosen so that every pointer-bearing word sits in the leading
// 48 bytes: the GC only scans up to the last pointer word, so grouping the
// pointers first and letting Str/Cells contribute their pointer word last
// leaves their len/cap tails (and all the scalars) outside the scan range.
// LVal is allocated for every value in the interpreter, so keep the pointers
// first when adding fields — `govet`'s fieldalignment check (see
// .golangci.yml) enforces this.
//
// The struct is 96 bytes, an allocator size class of its own, and one more
// pointer field moves every value up to the 112-byte class
// (TestLValSizeUnchanged pins the size; luthersystems/elps#944 measured the
// difference).  That is why tooling data has no field here: see auxKind.
type LVal struct {
	// Native is generic storage for data which cannot be represented as an
	// LVal (and thus can't be stored in Cells).
	Native any

	// source is the value's originating location in source code.  The
	// reference may be shared by multiple LVals (and with scanner tokens),
	// which is why the field is unexported: external packages read it
	// through Source(), which returns a copy, and write it through
	// SetSource().  See issue #362.
	//
	// It is an untyped word, not a *token.Location: for a node that
	// carries a tooling record it points to the record's carrier, and
	// auxKind says which (see auxKind for the design).  Kernel code reads
	// it through loc() and writes it through setPlainLoc, setLoc and the
	// other setters in nodeaux.go, never directly.
	//
	// The formatter's metadata and the debugger's macro-expansion record
	// have no field of their own.  They ride in the carrier and are
	// reached through fmtMeta and macroExp.  Formatting metadata exists
	// only in format-preserving mode, and only this module's format
	// tooling touches it, through internal/fmtraw (issue #382);
	// format-preserving trees are never sealed, evaluated, or shared.  The
	// macro-expansion record exists only while a debugger is attached;
	// external packages read a snapshot through the MacroExpansion
	// accessor, and the in-kernel stamp (stampMacroExpansion) is the only
	// writer.
	source unsafe.Pointer

	// Str used by LSymbol and LString values
	Str string

	// Cells used by many values as a storage space for lisp objects.
	// Function formals/body vectors are read-only after construction; a
	// template may share their backing when all entries are sealed code,
	// even though the function header and lexical scope remain per VM.
	//
	Cells []*LVal

	// Type is the native type for a value in lisp.
	Type LType

	// Fields used for numeric types.
	Int   int
	Float float64

	// FunType used to further classify LFun values.
	FunType LFunType

	// quoted is a flag indicating a single level of quoting.  It is
	// unexported (issue #382): external packages read it through IsQuoted;
	// the only write paths are construction-time (Quote, Splice,
	// shallowUnquote) because the #333/#334 singleton race was an external
	// in-place write to this field.
	quoted bool

	// spliced denotes the value as needing to be spliced into a parent
	// value.  Unexported (issue #382): the flag is pure evaluator plumbing
	// between Splice and quasiquote expansion — no external package has
	// ever had a legitimate read or write.
	spliced bool

	// sealed marks a node of a parsed program: the value (and, for
	// containers, its Cells backing array) may be shared by every
	// environment that evaluates the same parse — substrate's parse cache
	// shares one tree process-wide — so kernel code must never mutate it in
	// place.  Guarded mutation sites refuse with the catchable
	// modify-literal-error condition (empty inputs excepted); see
	// lisp/seal.go for the design and the full list of guarded sites.
	//
	// The field occupies an existing padding byte: LVal is 96 bytes with
	// or without it (TestLValSizeUnchanged pins this).
	//
	// The flag is monotone: it is set (only) by SealAST after parsing
	// completes, propagated by header copies (Quote, Splice,
	// shallowUnquote — `*cp = *v` — which share the Cells backing array and
	// therefore inherit the constraint) and by the kernel sites that create
	// new headers over shared backing (cdr, rest, slice), and cleared only
	// on fresh storage (Copy, detach).  It is never written after a tree
	// becomes shared, so concurrent readers are race-free.
	sealed bool

	// stable marks a function value that (stable f) made: the function
	// promises that, while a host calls it through LEnv.CallStable, it reads
	// what it likes but changes nothing that outlives the call, so the host
	// may call it once and reuse the answer (lisp/stable.go).  Only
	// builtinStable sets it, on a header it has just copied; a header copy
	// of a stable function (FunRef, Copy, a template's per-VM header) keeps
	// it, because it is the same function.  The field occupies an existing
	// padding byte, like sealed.
	stable bool

	// auxKind says what source points to: a location, or the carrier of
	// v's tooling record.  It is auxNone in production and occupies a
	// padding byte.  See auxKind.
	auxKind auxKind
}

// Source returns a copy of v's originating location in source code.  The
// boolean result reports whether v has a location at all — a false return
// means v carries no location (and the returned zero Location is
// meaningless), which is distinct from a real location whose fields happen
// to be zero.
//
// The returned Location is a value copy: mutating it never affects v or any
// other LVal.  The stored reference may be shared by many LVals, which is
// why no pointer accessor exists (issue #362).
//
// Source is nil-receiver safe: a nil LVal reports no recorded location.
//
// When v has no recorded location the boolean is false and the returned
// value is the synthetic "<native code>" location (File "<native code>",
// Pos -1) — the same location that values constructed by Go code have
// always reported — so the result is printable either way.
func (v *LVal) Source() (token.Location, bool) {
	if v == nil {
		return nativeLocation(), false
	}
	src := v.loc()
	if src == nil {
		return nativeLocation(), false
	}
	return *src, true
}

// SetSource sets v's originating location in source code.  A nil loc clears
// the location.  The LVal stores the provided pointer, so a producer (e.g. a
// parser) may retain loc and continue to fix up its fields after the call —
// but once an LVal escapes to consumers the location must be treated as
// frozen, because the reference may be shared by many LVals (issue #362).
//
// A sealed value (a parsed program node — see lisp/seal.go) keeps its
// parse-time location forever: SetSource on a sealed value is a no-op,
// because the node may be shared by every environment evaluating the same
// parse and restamping it would be a cross-environment write.  The parser
// itself always stamps locations before sealing, so no in-repo caller is
// affected.
func (v *LVal) SetSource(loc *token.Location) {
	if v.sealed {
		return
	}
	v.setLoc(loc)
}

// setSynthesizedSource gives every node in nodes that carries no location of
// its own the location loc.
//
// It is for the nodes a builtin SYNTHESIZES -- the formals, call and body
// forms that compose, flip and the `expr` operator build for the function
// they return.  Those come out of SExpr/Symbol/Formals with source == nil,
// and a nil source renders as "unknown" in a stack note, so a stack running
// through a composed function named no location at all.
//
// The macro stamp used to hide that for the composed functions a macro
// returned: stampMacroExpansion walked INTO the returned function value and
// wrote the macro CALL site onto its body.  That was the wrong location (the
// function was built where compose ran, not where the macro was called) and
// a write into storage the expansion did not own; the stamp no longer
// descends into a value, so the location has to be established here, where
// the node is constructed.  See the warning above stampMacroExpansion.
//
// loc must be a Location the constructed function may own -- env.loc.Copy(),
// ONE copy shared by the nodes of one constructed function, never env.loc
// itself (issue #431), whose pointee moves with the evaluator.
//
// Nodes that already carry a location are skipped, but that is a
// convenience, not a safety net: the caller must pass only nodes it
// constructed.  A function value the caller was HANDED (compose's f and g,
// flip's fun) has no location when it is a builtin, so passing one would
// stamp a live global binding -- exactly the corruption the ownership rule
// above stampMacroExpansion exists to prevent.
func setSynthesizedSource(loc *token.Location, nodes ...*LVal) {
	for _, v := range nodes {
		if v == nil || v.loc() != nil {
			continue
		}
		v.SetSource(loc)
	}
}

// IsQuoted reports whether v carries a single level of quoting — the flag
// behind the LQuote wrapper and the ['(...)/[...]] display forms.  The
// underlying field is unexported (issue #382): quoting is established at
// construction time (Quote, Splice, QExpr, the parser) and removed
// only by the evaluator's own unquote step, so external packages get a read
// but never a write — an in-place external write to the flag on a shared
// value was exactly the #333/#334 singleton corruption.
//
// IsQuoted is nil-receiver safe: a nil LVal reports false.
func (v *LVal) IsQuoted() bool {
	return v != nil && v.quoted
}

// IsSpliced reports whether v carries the spliced flag that Splice sets.
// A quasiquote splices such a value into its list even in an unquote
// position, so a Go caller that builds what a quasiquote would build reads
// it (elpsutil.Template.ExpandChecked).  Like quoted, the flag is read-only
// outside this package.
//
// IsSpliced is nil-receiver safe: a nil LVal reports false.
func (v *LVal) IsSpliced() bool {
	return v != nil && v.spliced
}

// GetType returns a quoted symbol denoting v's type.
func GetType(v *LVal) *LVal {
	t := Symbol(v.Str)
	t.quoted = true
	if v.Type != LTaggedVal {
		t.Str = v.Type.String()
	}
	return t
}

// Value conveniently converts v to an LVal.  Types which can be represented
// directly in lisp will be converted to the appropriate LVal.  All other types
// will be turned into a Native LVal.  Value is the inverse of the GoValue
// function.
func Value(v any) *LVal {
	switch v := v.(type) {
	case bool:
		return Bool(v)
	case string:
		return String(v)
	case []byte:
		return Bytes(v)
	case int:
		return Int(v)
	case float64:
		return Float(v)
	case []*LVal:
		return QExpr(v)
	default:
		return Native(v) //elpsvet:allow-native Value's fallthrough: the payload type is the caller's, and every Value call is checked at its own call site
	}
}

// Singleton LVals (singletonNil, singletonTrue, singletonFalse) and
// their helpers (isSingleton, assertNotSingleton, SingletonSnapshot)
// live in singleton.go.

// Bool returns an LVal with truthiness identical to b.
//
// The returned value is a shared singleton — callers MUST NOT mutate it.
func Bool(b bool) *LVal {
	if b {
		checkSingleton(singletonTrue)
		return singletonTrue
	}
	checkSingleton(singletonFalse)
	return singletonFalse
}

// SharedInt returns an LVal representing the number x, like Int, but for a
// small x (-16 to 1023) it returns an entry of a table every Runtime shares
// (see lisp/smallint.go) and allocates nothing.  The caller MUST NOT write
// to the result, and SetSource on it is a no-op, as on Nil and Bool.  Use
// it where an integer is made often and only read, as the kernel builtins
// do.  When in doubt, call Int.
func SharedInt(x int) *LVal {
	if i := x - smallIntMin; uint(i) < uint(len(smallInts)) {
		checkSmallInt(i)
		return smallInts[i]
	}
	return &LVal{
		Type: LInt,
		Int:  x,
	}
}

// Float returns an LVal representation of the number x
func Float(x float64) *LVal {
	return &LVal{
		Type:  LFloat,
		Float: x,
	}
}

// String returns an LVal representing the string str.
func String(str string) *LVal {
	return &LVal{
		Type: LString,
		Str:  str,
	}
}

// Bytes returns an LVal representing binary data b.
func Bytes(b []byte) *LVal {
	return &LVal{
		Type:   LBytes,
		Native: &b,
	}
}

// symbolParts holds a symbol namespace, name and part count.
type symbolParts struct {
	// namespace is the symbol namespace.
	namespace string
	// name is the unqualified name.
	name string
	// parts counts colon-separated symbol parts.
	parts int
}

// splitSymbolParts returns the namespace, name and number of colon-separated
// parts without allocating. An unqualified symbol has an empty namespace.
func splitSymbolParts(s string) symbolParts {
	var ns string
	var name string
	i := strings.IndexByte(s, ':')
	if i < 0 {
		return symbolParts{namespace: "", name: s, parts: 1}
	}
	ns, name = s[:i], s[i+1:]
	return symbolParts{namespace: ns, name: name, parts: 2 + strings.Count(name, ":")}
}

func SplitSymbol(sym *LVal) *LVal {
	if sym.Type != LSymbol {
		return Errorf("not a symbol")
	}
	parts2 := splitSymbolParts(sym.Str)
	ns, name, n := parts2.namespace, parts2.name, parts2.parts
	switch n {
	case 1:
		return Cells{sym}.List()
	case 2:
		return Cells{Symbol(ns), Symbol(name)}.List()
	default:
		return Errorf("illegal symbol: %q", sym.Str)
	}
}

// Symbol returns an LVal representing the symbol s
func Symbol(s string) *LVal {
	return &LVal{
		Type: LSymbol,
		Str:  s,
	}
}

// Nil returns an LVal representing nil, an empty list, an absent value.
//
// The returned value is a shared singleton — callers MUST NOT mutate it.
// If you need a mutable empty list (e.g., to append children), use
// SExpr(nil) directly.
func Nil() *LVal {
	checkSingleton(singletonNil)
	return singletonNil
}

// Native returns an LVal containng a native Go value.
func Native(v any) *LVal {
	return &LVal{
		Type:   LNative,
		Native: v, //elpsvet:allow-native the constructor itself: the payload type is the caller's, and every Native call is checked at its own call site
	}
}

// SExpr returns an LVal representing an S-expression, a symbolic expression.
// Provided cells are used as backing storage for the returned expression and
// are not copied.
func SExpr(cells []*LVal) *LVal {
	return &LVal{
		Type:  LSExpr,
		Cells: cells,
	}
}

// newSExprCap returns a fresh, unquoted s-expression header and an empty
// cells slice of capacity n for the caller to fill and then store into the
// header's Cells.  For the short lists that dominate evaluation (a call form
// and its evaluated arguments) the header and the backing array are one
// allocation rather than two, the same co-allocation Terminal uses for its
// marker.  The returned slice's capacity is exactly n, so the array slots
// beyond it stay nil and unreachable, and an append past n copies exactly as
// it would from make([]*LVal, 0, n).
//
// The header and the cells share one lifetime: anything that retains the
// cells keeps the header's storage alive too.  The case that matters is a
// lambda's &rest list, which aliases the call's cells: a program that stores
// its &rest lists retains one LVal header (96 bytes) per stored list beyond
// what it did with two allocations -- measured at 377 rather than 257 bytes
// per retained two-element list.  That is accepted deliberately.  Copying the
// cells when binding &rest would free it, but would add an allocation to every
// variadic lambda call to save memory only for the calls that keep their list.
func newSExprCap(n int) (*LVal, []*LVal) {
	switch {
	case n <= 2:
		x := &struct {
			c [2]*LVal
			v LVal
		}{v: LVal{Type: LSExpr}}
		return &x.v, x.c[:0:n]
	case n <= 4:
		x := &struct {
			c [4]*LVal
			v LVal
		}{v: LVal{Type: LSExpr}}
		return &x.v, x.c[:0:n]
	case n <= 8:
		x := &struct {
			c [8]*LVal
			v LVal
		}{v: LVal{Type: LSExpr}}
		return &x.v, x.c[:0:n]
	default:
		return &LVal{Type: LSExpr}, make([]*LVal, 0, n)
	}
}

// QExpr returns an LVal representing an Q-expression, a quoted expression, a
// list.  Provided cells are used as backing storage for the returned list and
// are not copied.
func QExpr(cells []*LVal) *LVal {
	return &LVal{
		Type:   LSExpr,
		quoted: true,
		Cells:  cells,
	}
}

// Vector returns an LVal representing a vector, a 1-dimensional array.
// Provided cells are used as backing storage for the returned vector and are
// not copied.  Vector(nil) is an empty vector: its length is 0 and its
// dimensions are (0), the same value as Array(nil, nil).  A vector is an
// LArray with one dimension; the Array* methods (ArrayDims, ArrayIndex,
// ArrayParts, SetArrayData) work on it.
func Vector(cells []*LVal) *LVal {
	return Array(nil, cells)
}

// MakeVector returns a vector with n cells initialized to Nil.
func MakeVector(n int) *LVal {
	cells := make([]*LVal, n)
	for i := range cells {
		cells[i] = Nil()
	}
	return Vector(cells)
}

// Array returns an LVal representing an array reference.  The dims argument is
// be a list of integers sizes for each dimension of the array.  If non-empty,
// cells provides the backing storage for the array.  The dims argument may be
// nil, in which case a vector (one dimensional array) is returned.  If dims is
// non-nil then cells must either be nil or have one element for every array
// element, in row-major order.
//
// When no backing storage is supplied every element is initialized to Nil,
// the same value MakeVector gives an unset element.  It used to be left as
// the zero value of the slice, a Go nil *LVal, which is not a value the rest
// of the interpreter can hold: reading one dereferences it.  In-tree that was
// latent -- every caller here fills the cells it asked for before the array
// escapes -- but Array is exported and its documentation says cells may be
// nil, so an embedder following it built a value that panicked the host the
// first time lisp touched it:
//
//	env.PutGlobal(Symbol("a"), Array(QExpr([]*LVal{SharedInt(3)}), nil))
//	(aref a 0)    ; internal-panic: nil pointer dereference
//
// A panic is the wrong answer twice over: the read is not an error at all
// (an unset element is nil, which is what the array now holds), and an
// internal-panic is deliberately not catchable by handler-bind, so the host
// had no way to contain it.  See issue #367.
func Array(dims *LVal, cells []*LVal) *LVal {
	// stored is the dims list the array keeps.  Caller-supplied dims are
	// copied because the array writes its cardinality in place later --
	// builtinAppendMutate grows a vector's dims as append! adds cells --
	// so sharing the caller's list would let that write land in a value
	// the caller still holds.  No in-tree production caller passes dims
	// any more (the vector-building builtins all derive them; only the
	// fuzz harness's multi-dimensional constructor remains), so this
	// branch now chiefly serves embedders.  Dims this function constructs
	// are reachable from nothing else, so that path stores them directly.  The parameter is
	// deliberately never assigned to stored: that flow would escape a
	// caller's dims into the returned value as far as the compiler can tell,
	// and heap-allocate the literal every builtin call site passes.
	var stored *LVal
	totalSize := 1
	if dims == nil {
		// A self-built dims list is exactly [len(cells)], so its product
		// needs no loop and cannot overflow.
		totalSize = len(cells)
		stored = Cells{Int(len(cells))}.List()
	} else if dims.Type != LSExpr {
		return Errorf("array dimensions are not a list: %v", dims.Type)
	} else {
		hasZero := false
		for _, n := range dims.Cells {
			if n.Type != LInt {
				return Errorf("array dimension is not an integer: %v", n.Type)
			}
			if n.Int < 0 {
				return Errorf("array dimension is negative: %d", n.Int)
			}
			hasZero = hasZero || n.Int == 0
		}
		if hasZero {
			// A zero dimension needs no backing, even if an earlier
			// prefix of the dimension product would overflow.
			totalSize = 0
		} else {
			// Bound the pointer backing's byte count, not just its element
			// count. A wrapped positive product is no safer than a negative
			// one: it can construct an array whose valid indices panic.
			maxCells := int(^uint(0)>>1) / (strconv.IntSize / 8)
			for _, n := range dims.Cells {
				if n.Int > maxCells/totalSize {
					return Errorf("array size exceeds maximum representable backing size")
				}
				totalSize *= n.Int
			}
		}
	}
	if len(cells) > 0 && len(cells) != totalSize {
		return Errorf("array contents do not match size")
	} else if len(cells) == 0 {
		cells = make([]*LVal, totalSize)
		for i := range cells {
			cells[i] = Nil()
		}
	}
	if stored == nil {
		// Deferred past every check above so the error paths stay copy-free.
		stored = dims.Copy()
	}
	// A new array's capacity is its length.  Only append! grows it, by
	// GrowCap, so an array's capacity depends on the program alone and not
	// on how the Go runtime rounded the caller's allocation.
	cells = cells[:len(cells):len(cells)]

	return &LVal{
		Type: LArray,
		Cells: Cells{
			stored,
			QExpr(cells),
		},
	}
}

// SortedMap returns an LVal representing a sorted map
func SortedMap() *LVal {
	return SortedMapFromData(&MapData{newmap()})
}

// SortedMapSized returns an empty sorted-map whose backing is sized to
// receive n entries, as make(map, n) sizes a Go map.  n is a capacity hint:
// the map is empty and it grows past n as SortedMap's would.  A negative n
// is clamped to zero rather than passed to make, because the language
// requires make's size argument to be non-negative and gc's tolerance of a
// negative map hint is not something an exported constructor should oblige
// its callers to rely on.  Use it where the entry count is known before the
// first Set, such as when copying a map.
func SortedMapSized(n int) *LVal {
	if n < 0 {
		n = 0
	}
	return SortedMapFromData(&MapData{newmapSized(n)})
}

// SortedMapFromData returns sorted-map with the given backing implementation.
// Applications calling this function must make ensure the Map implementation
// provided satisfies the semantics of Map methods.
func SortedMapFromData(data *MapData) *LVal {
	return &LVal{
		Type:   LSortMap,
		Native: data,
	}
}

// FunRef returns a reference to fun that uses the local name symbol.
func FunRef(symbol, fun *LVal) *LVal {
	if symbol.Type != LSymbol {
		return Errorf("argument is not a symbol: %v", symbol.Type)
	}
	if fun.Type != LFun {
		return Errorf("argument is not a function: %v", fun.Type)
	}
	cp := &LVal{}
	*cp = *fun
	cp.Str = symbol.Str
	return cp
}

// FunInPackage returns an LFun bound to the named package. Prefer this
// over Fun for code embedding ELPS: Fun leaves Package empty, and a
// package-less LFun reaching funCall / MacroCall / SpecialOpCall
// produces "BUG: GetFunName" log spam (issue #271).
func FunInPackage(pkg, fid string, formals *LVal, fn LBuiltin) *LVal {
	return FunInPackageDoc(pkg, fid, formals, fn, "")
}

// FunInPackageDoc is FunInPackage with the docstring doc.  The function value
// holds its formals and docstring in the layout registered builtins use, so
// Docstring returns doc.
//
//nolint:revive // FunInPackage plus its docstring; the design fixes the five arguments
func FunInPackageDoc(pkg, fid string, formals *LVal, fn LBuiltin, doc string) *LVal {
	return &LVal{
		Type: LFun,
		Native: &funData{
			fid:        fid,
			builtin:    fn,
			pkg:        pkg,
			positional: positionalShape(formals),
		},
		Cells: Cells{formals, String(doc)},
	}
}

// newCapturedBuiltin constructs an LFun whose explicit capture graph can be
// remapped by Fork. A nil Captures graph explicitly declares no VM captures.
// FunInPackage uses the legacy callback contract and needs template approval.
func newCapturedBuiltin(spec CapturedFun) *LVal {
	if spec.Eval == nil {
		return Errorf("captured builtin requires Eval")
	}
	// These three objects always travel together. Coallocation keeps explicit
	// ownership from adding an allocation for each edge in the capture graph.
	data := &capturedFunction{}
	data.captures = builtinCaptures{values: spec.Captures, code: spec.Eval, name: spec.Name}
	data.function = funData{
		fid: spec.FID, pkg: spec.Package,
		captures: &data.captures, builtin: data.captures.call,
		positional: positionalShape(spec.Formals),
		effect:     spec.Effect,
	}
	data.value = LVal{
		Type:   LFun,
		Native: &data.function, //elps:aliases the fresh coallocation owns this payload; its env and location are nil, with no borrowed runtime location
		Cells:  Cells{spec.Formals, String("")},
	}
	return &data.value
}

type capturedFunction struct {
	captures builtinCaptures
	function funData
	value    LVal
}

// builtinCaptures keeps state separate from code while preserving LBuiltin's
// public calling convention. Only functions with explicit captures allocate it.
type builtinCaptures struct {
	values *LVal
	code   func(env *LEnv, args, captures *LVal) *LVal
	// name is the display name the value prints as; "" prints #<builtin>.
	name string
	// frozen is true when values holds no VM state, so that a template
	// shares the function instead of copying it into each VM
	// (freezeCaptures).
	frozen bool
}

func (c *builtinCaptures) call(env *LEnv, args *LVal) *LVal {
	return c.code(env, args, c.values)
}

// Fun returns an LVal representing a function. Package is left empty;
// callers MUST set the funData Package before the value is invoked, or
// GetFunName will log "BUG: ..." at every call site that observes a
// package-less LFun.
//
// Deprecated: use FunInPackage, which sets Package atomically. See
// issue #271.
func Fun(fid string, formals *LVal, fn LBuiltin) *LVal {
	return FunInPackage("", fid, formals, fn)
}

// MacroInPackage returns a macro LFun bound to the named package.
// Prefer this over Macro for the same reasons FunInPackage is preferred
// over Fun. See issue #271.
func MacroInPackage(pkg, fid string, formals *LVal, fn LBuiltin) *LVal {
	return &LVal{
		Type:    LFun,
		FunType: LFunMacro,
		Native: &funData{
			fid:        fid,
			builtin:    fn,
			pkg:        pkg,
			positional: positionalShape(formals),
		},
		Cells: Cells{formals, String("")},
	}
}

// Macro returns an LVal representing a macro. Package is left empty;
// callers MUST set the funData Package before the value is invoked, or
// GetFunName will log "BUG: ..." at every call site that observes a
// package-less LFun.
//
// Deprecated: use MacroInPackage, which sets Package atomically. See
// issue #271.
func Macro(fid string, formals *LVal, fn LBuiltin) *LVal {
	return MacroInPackage("", fid, formals, fn)
}

// SpecialOpInPackage returns a special-operator LFun bound to the named
// package. Prefer this over SpecialOp for the same reasons FunInPackage
// is preferred over Fun. See issue #271.
func SpecialOpInPackage(pkg, fid string, formals *LVal, fn LBuiltin) *LVal {
	return &LVal{
		Type:    LFun,
		FunType: LFunSpecialOp,
		Native: &funData{
			fid:        fid,
			builtin:    fn,
			pkg:        pkg,
			positional: positionalShape(formals),
		},
		Cells: Cells{formals, String("")},
	}
}

// SpecialOp returns an LVal representing a special operator.  Special
// operators are function which receive unevaluated results, like macros.
// However values returned by special operations do not require further
// evaluation, unlike macros.
//
// Package is left empty; callers MUST set the funData Package before the
// value is invoked, or GetFunName will log "BUG: ..." at every call site
// that observes a package-less LFun.
//
// Deprecated: use SpecialOpInPackage, which sets Package atomically.
// See issue #271.
func SpecialOp(fid string, formals *LVal, fn LBuiltin) *LVal {
	return SpecialOpInPackage("", fid, formals, fn)
}

// Error returns an LError representing err.  Errors store their message in
// Cells and their condition type in Str.  The error condition type must be a
// valid lisp symbol.
//
// Errors generated during expression evaluation typically have a call stack.
// The LEnv.Error method captures that stack and is preferred during evaluation.
func Error(err error) *LVal {
	return ErrorCondition("error", err)
}

// ErrorCondition returns an LError representing err and having the given
// condition type. Go errors become string data while their original value
// remains recoverable through GoError and errors.Unwrap. The condition type
// must be a valid Lisp symbol.
//
// If err IS an *ErrorVal it is returned as itself: condition, data, stack and
// identity are preserved, which is what lets a handler rethrow the value it
// was given. If err merely WRAPS an *ErrorVal (fmt.Errorf with %w, or any
// Unwrap chain), the caller has asked for a new classification, and gets one:
// the result carries condition, the wrapper's full text as its message, and
// err as its Go error, so errors.As still reaches the inner value. The one
// exceptions are a wrapped internal panic and a wrapped impure-call the stable
// guard raised: each marker is non-forgeable evidence (of a host fault, and of
// a broken stable promise) and must survive a host wrapper unchanged, so each
// keeps its identity like a bare *ErrorVal.  Otherwise a host builtin that
// wraps a CallStable error would turn the refusal into a plain error that
// ignore-errors swallows.
//
// Errors generated during expression evaluation typically have a call stack.
// The LEnv.Error method captures that stack and is preferred during evaluation.
func ErrorCondition(condition string, err error) *LVal {
	if existing, ok := err.(*ErrorVal); ok && existing != nil { //nolint:errorlint // a WRAPPED *ErrorVal must not match here: that is the reclassification case below
		return (*LVal)(existing)
	}
	var wrapped *ErrorVal
	if errors.As(err, &wrapped) && wrapped != nil && keepsIdentityWrapped((*LVal)(wrapped)) {
		return (*LVal)(wrapped)
	}
	message := "<nil>"
	if err != nil {
		message = err.Error()
	}
	return &LVal{
		Type: LError,
		Str:  condition,
		Cells: Cells{{
			Type: LString,
			Str:  message,
			// Keep host identity without exposing a native value to Lisp.
			Native: err, //elpsvet:allow-native original Go error retained for diagnostics; template admission still checks this payload's dynamic type even on a string header
		}},
	}
}

// Errorf returns an LError with a formatted error message. Errors store their
// message in Cells and their condition type in Str. The condition type must be
// a valid symbol.
//
// Errors generated during expression evaluation typically have a non-nil Stack
// field.  The Env.Errorf() method is typically the preferred method for
// creating error LVal objects because it initializes Stack with an appropriate
// value.
func Errorf(format string, v ...any) *LVal {
	return ErrorConditionf("error", format, v...)
}

// ErrorConditionf returns an LError with a formatted error message. Errors
// store their message in Cells and their condition type in Str. The condition
// type must be a valid symbol.
//
// Errors generated during expression evaluation typically have a non-nil Stack
// field.  The Env.ErrorConditionf() method is typically the preferred method
// for creating error LVal objects because it initializes Stack with an
// appropriate value.
func ErrorConditionf(condition string, format string, v ...any) *LVal {
	return &LVal{
		Type:  LError,
		Str:   condition,
		Cells: Cells{String(fmt.Sprintf(format, v...))},
	}
}

// Quote quotes v and returns the quoted value.  The LVal v is modified.
func Quote(v *LVal) *LVal {
	if !v.quoted {
		cp := &LVal{}
		*cp = *v
		cp.quoted = true
		return cp
	}
	quote := &LVal{
		Type:   LQuote,
		quoted: true,
		Cells:  Cells{v},
	}
	return quote
}

// Splice is used in the implementation of quasiquote to insert a list into an
// outer slist.
func Splice(v *LVal) *LVal {
	cp := &LVal{}
	*cp = *v
	cp.spliced = true
	return cp
}

// shallowUnquote is an artifact from when functions could freely modify LVals
// It may be worth trying to unify all quoting under the LQuote type.
func shallowUnquote(v *LVal) *LVal {
	cp := &LVal{}
	*cp = *v
	cp.quoted = false
	return cp
}

// Formals returns an LVal reprsenting a function's formal argument list
// containing symbols with the given names.
func Formals(argSymbols ...string) *LVal {
	s := QExpr(make([]*LVal, len(argSymbols)))
	for i, name := range argSymbols {
		if name == VarArgSymbol {
			if i != len(argSymbols)-2 {
				return Errorf("invalid formal arguments: misplaced %s", VarArgSymbol)
			}
		}
		s.Cells[i] = Symbol(name)
	}
	return s
}

func markTailRec(npop int, fun *LVal, args *LVal) *LVal {
	// All storage belongs to this internal marker and dies with the trampoline.
	x := &struct {
		c      [4]*LVal
		counts [2]LVal
		v      LVal
	}{}
	x.counts[0] = LVal{Type: LInt, Int: npop}
	x.counts[1] = LVal{Type: LInt, Int: npop}
	x.c = [4]*LVal{&x.counts[0], &x.counts[1], fun, args}
	x.v = LVal{Type: LMarkTailRec, Cells: x.c[:]}
	return &x.v
}

// tailRecElided, tailRecFun and tailRecArgs read a tail-recursion mark.
//
// NOT LISP-REACHABLE (#367): the marks are produced only by markTailRec and
// consumed only inside funCall, which reaches these three accessors from
// behind its own `r.Type == LMarkTailRec` test.  LMarkTailRec has no reader
// syntax, no constructor a builtin can call and no path into a lisp binding,
// so no program can present a value of any other type here.  A panic marks a
// missing type test in the evaluator.
func (v *LVal) tailRecElided() int {
	if v.Type != LMarkTailRec {
		panic("not marker-tail-recursion")
	}
	return v.Cells[1].Int
}

func (v *LVal) tailRecFun() *LVal {
	if v.Type != LMarkTailRec {
		panic("not marker-tail-recursion")
	}
	return v.Cells[2]
}

func (v *LVal) tailRecArgs() *LVal {
	if v.Type != LMarkTailRec {
		panic("not marker-tail-recursion")
	}
	return v.Cells[3]
}

func markMacExpand(expr *LVal) *LVal {
	x := &struct {
		c [1]*LVal
		v LVal
	}{}
	x.c[0] = expr
	x.v = LVal{Type: LMarkMacExpand, Cells: x.c[:]}
	return &x.v
}

// IsInternalPanic reports whether v is an error produced by recovering a Go
// panic that escaped host code during evaluation.
//
// This is the check `ignore-errors`, `handler-bind` and `with-cleanup`
// use -- the last to refuse to let an error raised by a cleanup form mask
// an in-flight panic, rather than to catch one -- and embedders
// should use it too, rather than comparing the condition name against
// CondInternalPanic.  The condition name alone is forgeable: lisp code can
// write (error 'internal-panic "...") and, if the name were the only test,
// would produce an error that no catch-all handler could contain.
//
// The marker is the Go stack snapshot the recover handler attaches to the
// error's CallStack copy.  Nothing reachable from lisp can populate it — the
// live Runtime stack's GoStack is always nil, so an error raised by the
// `error` builtin always copies a nil GoStack.  A forged 'internal-panic is
// therefore treated as an ordinary condition and stays containable.
func IsInternalPanic(v *LVal) bool {
	if !v.IsError() || v.Str != CondInternalPanic {
		return false
	}
	stack, ok := v.Native.(*CallStack)
	return ok && stack != nil && len(stack.GoStack) > 0
}

// CallStack returns the call stack attached to the error v.  CallStack panics
// if v.Type is not LError.
//
// NOT LISP-REACHABLE (#367): the panic guards a Go type assertion, not a
// program's data.  Every in-tree caller -- builtinLoad*/builtinIsKey,
// env.Error*, macroDefun/macroDefmacro, opLambda, libjson's attachStack, and
// the two diagnostic renderers -- tests v.Type == LError first, so lisp source
// has no way to route a non-error here.  Reaching it means embedder Go code
// called the accessor on a value it had not classified, and that is the
// #351/#355 shape rather than this one.  A caller that cannot classify the
// value should test v.Type == LError itself: the type IS the check, so an
// accessor that answered nil would be reporting "no stack recorded" for a
// value that can never have one.
func (v *LVal) CallStack() *CallStack {
	if !v.IsError() {
		panic("not an error: " + v.Type.String())
	}
	stack, ok := v.Native.(*CallStack)
	if !ok {
		return nil
	}
	return stack
}

// SetCallStack attaches a copy of stack to the error v.  SetCallStack panics
// if v.Type is not LError.
//
// NOT LISP-REACHABLE (#367): same argument as CallStack above -- every
// in-tree caller guards on v.Type == LError.
func (v *LVal) SetCallStack(stack *CallStack) {
	if !v.IsError() {
		panic("not an error: " + v.Type.String())
	}
	//elps:mutates the audited setter stamping a copied stack onto an in-flight error at its capture point
	v.Native = stack.Copy() //elpsvet:allow-native a copied stack stamped onto an in-flight error: checkDiagnosticPayload (lisp/template.go) refuses to publish any value carrying a CallStack, so this payload never becomes shared template state
}

// funData returns the function payload of an LFun value.  It panics on
// non-function values.  Unexported (issue #382): external packages read
// function identity through FID, Package, and Builtin, and in-repo tooling
// reaches the captured environment through internal/funraw.
//
// NOT LISP-REACHABLE (#367): calling a non-function is rejected before this
// is consulted -- evalSExpr answers "unbound symbol"/"not a function", and
// the builtins that take a function argument (map, foldl/foldr, sort, apply,
// funcall) run it through GetFunGlobal and return an error for anything that
// is not an LFun.  The remaining callers reach it from inside a
// `Type == LFun` branch: Docstring, str, Package.put, funCall/MacroCall,
// libschema's isValidator, and the debugger and profiler annotators.  Its
// thin readers (Package, Builtin, FID, funEnv) inherit the same argument.
func (v *LVal) funData() *funData {
	if v.Type != LFun {
		panic("not a function: " + v.Type.String())
	}
	fd, ok := v.Native.(*funData)
	if !ok {
		panic("function has no function data")
	}
	return fd
}

// Package returns the name of the package a function value was defined in,
// or "" for a function value carrying no function data.  It panics on
// non-function values.
func (v *LVal) Package() string {
	if fd := v.funData(); fd != nil {
		return fd.pkg
	}
	return ""
}

// Builtin returns the native implementation of a builtin function value,
// or nil for user-defined functions and function values carrying no
// function data.  It panics on non-function values.
func (v *LVal) Builtin() LBuiltin {
	if fd := v.funData(); fd != nil {
		return fd.builtin
	}
	return nil
}

// FID returns the function value's unique identifier, or "" for a function
// value carrying no function data.  It panics on non-function values.
func (v *LVal) FID() string {
	if fd := v.funData(); fd != nil {
		return fd.fid
	}
	return ""
}

// funEnv returns the environment captured by a function value (nil for
// builtins).  Unexported (issue #382): the captured environment is the
// deepest aliasing channel into shared interpreter state, so external
// packages cannot reach it at all; in-repo tooling goes through
// internal/funraw.
func (v *LVal) funEnv() *LEnv {
	if fd := v.funData(); fd != nil {
		return fd.env
	}
	return nil
}

// Len returns the length of the list v.
func (v *LVal) Len() int {
	switch v.Type {
	case LString:
		return len(v.Str)
	case LBytes:
		return len(v.Bytes())
	case LSExpr:
		return len(v.Cells)
	case LSortMap:
		return v.Map().Len()
	case LArray:
		if v.Cells[0].Len() == 1 {
			return v.Cells[0].Cells[0].Int
		}
		fallthrough
	default:
		return -1
	}
}

// KeyArg returns the i'th cell of a builtin's argument list, or Nil if the
// list is shorter than that.
//
// The evaluator always passes one cell per declared formal, so for a builtin
// reached from lisp this is just Cells[i]. It differs for the builtins this
// package exports for embedding: an embedder binds the Go function to formals
// of its own, and one that declares fewer formals than the builtin reads --
// easily done for an &key argument, which is invisible at the call site --
// would otherwise index past the end of Cells and panic on every call. The Go
// signature is identical either way, so nothing catches it at compile time.
//
// An absent cell is reported as Nil, which is what the evaluator itself passes
// for an unsupplied &optional or &key argument. Builtins must therefore read
// those cells through KeyArg rather than indexing Cells directly.
//
// Use it ONLY for optional and &key cells, never for a required argument.
// Reporting an absent cell as Nil conflates "the caller supplied nothing" with
// "the caller supplied nil", and that is only safe where nil already means
// "not supplied". For a required argument whose valid domain includes Nil it
// is actively harmful: json:dump-string would answer "null" for a binding that
// supplied no argument at all, turning a panic into a silent wrong answer.
// Required arguments use ReqArg instead.
func (v *LVal) KeyArg(i int) *LVal {
	if i < 0 || i >= len(v.Cells) {
		return Nil()
	}
	return v.Cells[i]
}

// ReqArg returns the i'th cell of a builtin's argument list, or an error if the
// list is shorter than that.
//
// This is the required-argument counterpart to KeyArg. Indexing Cells directly
// panics when an embedder binds the builtin to formals declaring fewer
// arguments than it reads, and a panic in an embedder's process is a far worse
// outcome than an error value -- the evaluator can only report it as an opaque
// internal-panic, and a host embedding elps has no way to recover context from
// it. Reporting the absent cell as Nil is not an option either, for the reason
// given on KeyArg. So: an error, naming the mismatch.
func (v *LVal) ReqArg(env *LEnv, i int) *LVal {
	if i < 0 || i >= len(v.Cells) {
		return env.ErrorConditionf(CondMissingArgument,
			"missing required argument %d: this builtin reads at least %d argument(s)"+
				" but was bound to formals declaring only %d", i, i+1, len(v.Cells))
	}
	return v.Cells[i]
}

// UserData returns the user-data associated with an LTaggedVal.
// UserData returns an error if v is not an LTaggedVal.
func (v *LVal) UserData() *LVal {
	if v.Type != LTaggedVal {
		return Errorf("not tagged: %v", v.Type)
	}
	return v.Cells[0]
}

// Bytes returns the []byte stored in v.  Bytes panics if v.Type is not LBytes.
//
// NOT LISP-REACHABLE (#367), and the guard belongs to the CALLER: every
// in-tree caller tests v.Type == LBytes (or reaches this from inside a
// `case LBytes`) before calling.  `(append 'bytes 0)` was the counterexample
// -- the type SPECIFIER was validated and the sequence was not -- and it is
// now a seed in the eval fuzz corpus, replayed on every run.
//
// Deliberately not softened to "return nil for a non-LBytes": nil is a
// perfectly good empty byte string, so a caller that skipped its type check
// would get a silent wrong answer instead of a loud one.  That is the trade
// KeyArg's doc comment rejects.  A caller that cannot vouch for the type must
// test it and raise its own error; TestBuiltinRegistryNeverPanics
// (lisp/lisplib) is what finds the caller that forgot.
func (v *LVal) Bytes() []byte {
	if v.Type != LBytes {
		panic("not bytes: " + v.Type.String())
	}
	// NOTE:  Bytes are stored as a pointer to a slice to allow for effecient
	// appending in the same style as normal vectors.
	b, ok := v.Native.(*[]byte)
	if !ok {
		panic("bytes value has no byte slice")
	}
	return *b
}

// Map returns the map data stored in v.  Map panics if v.Type is not
// LSortMap.
//
// NOT LISP-REACHABLE (#367), on the same terms as Bytes above: every in-tree
// caller -- the sorted-map builtins, Copy's LSortMap case, equal, libschema
// and libelpspath's path walkers -- tests LSortMap first.  Returning nil for
// a non-map would only move the crash to the caller's next method call on the
// nil *MapData, so the type test stays the caller's job.
func (v *LVal) Map() *MapData {
	if v.Type != LSortMap {
		panic("not sorted-map: " + v.Type.String())
	}
	m, ok := v.Native.(*MapData)
	if !ok {
		panic("sorted-map value has no map data")
	}
	return m
}

// MapKeys returns a list of keys in the map.  MapKeys panics if v.Type is not
// LSortMap.  The type of each map key is retained from the first type a value
// was set for that key.  For example, if the MapSet(Symbol("a"), SharedInt(1)) is
// called before MapSet(String("a"), SharedInt(2)) then MapKey() will contain the
// symbol and not the string.
func (v *LVal) MapKeys() *LVal {
	return v.Map().Keys()
}

// MapEntries returns a list of key-value pairs in the map.  MapEntries
func (v *LVal) MapEntries() *LVal {
	return sortedMapEntries(v.Map())
}

// ArrayDims returns the dimensions of an array.  ArrayDims returns an error if
// v.Type is not LArray.
func (v *LVal) ArrayDims() *LVal {
	if v.Type != LArray {
		return Errorf("not an array: %v", v.Type)
	}
	return v.Cells[0].Copy()
}

// ArrayParts returns the dimension list (dims) and the data list (data) that
// the array v stores, in that order:
//
//	dims, data := v.ArrayParts()
//
// It does not copy them, so a write to either list changes v; use
// ArrayDims for a copy of the dimension list.  ArrayParts makes no check of
// the lists.  For an LArray value that does not hold two cells (a malformed
// value built by hand), it returns nil, nil.  ArrayParts panics if v.Type is
// not LArray, as Map and MapEntries panic for a value that is not a
// sorted-map.
func (v *LVal) ArrayParts() (*LVal, *LVal) {
	if v.Type != LArray {
		panic("not array: " + v.Type.String())
	}
	if len(v.Cells) != 2 {
		return nil, nil
	}
	return v.Cells[0], v.Cells[1]
}

// SetArrayData makes data the data list of the array v and sets its
// dimensions, in place.  v keeps its pointer, so a value that holds v sees
// the new contents.  With no dims, v becomes a vector of len(data.Cells)
// cells.  With dims, they are v's dimensions.  data is kept, not copied.
// SetArrayData makes no check that data is a list or that the dimensions
// match its length; Array is the checked form.  When the new rank equals
// the old rank, SetArrayData writes the dimensions into v's own dimension
// list, as append! does.  SetArrayData panics if v.Type is not LArray.
//
// Use SetArrayData when data has an identity of its own (a list that
// another value shares).  Use SetArrayCells to fill v's own data list.
func (v *LVal) SetArrayData(data *LVal, dims ...int) {
	if v.Type != LArray {
		panic("not array: " + v.Type.String())
	}
	//elps:mutates SetArrayData fills the caller's array in place by contract, so a value that holds v sees it
	v.Cells[1] = data
	v.setArrayDims(len(data.Cells), dims)
}

// SetArrayCells makes cells the cells of the data list of the array v and
// sets its dimensions, in place, as SetArrayData does.  It writes into v's
// own data list, so it builds no new list; a value that shares that list
// sees the new cells.  cells is kept, not copied.  SetArrayCells makes no
// check that the dimensions match len(cells).  It panics if v.Type is not
// LArray.
//
// A decoder that must give out an array before it reads the contents (a
// back-reference to the array from inside it) builds the empty array first
// and fills it last:
//
//	v := lisp.Vector(nil)
//	define(v)
//	cells := readElements()
//	v.SetArrayCells(cells)
func (v *LVal) SetArrayCells(cells []*LVal, dims ...int) {
	if v.Type != LArray {
		panic("not array: " + v.Type.String())
	}
	//elps:mutates SetArrayCells fills the caller's array's own data list in place by contract
	v.Cells[1].Cells = cells
	v.setArrayDims(len(cells), dims)
}

// setArrayDims sets the dimensions of the array v: dims, or a vector of n
// cells when dims is empty.  When the rank does not change, it writes into
// v's own dimension list.
func (v *LVal) setArrayDims(n int, dims []int) {
	d := v.Cells[0]
	if len(dims) == 0 {
		if len(d.Cells) == 1 {
			setArrayDim(d, 0, n)
			return
		}
		//elps:mutates the caller's array takes a new dimension list for the new rank
		v.Cells[0] = Cells{Int(n)}.List()
		return
	}
	if len(d.Cells) != len(dims) {
		cells := make([]*LVal, len(dims))
		for i, k := range dims {
			cells[i] = Int(k)
		}
		//elps:mutates the caller's array takes a new dimension list for the new rank
		v.Cells[0] = QExpr(cells)
		return
	}
	for i, k := range dims {
		setArrayDim(d, i, k)
	}
}

// setArrayDim sets dimension i of the dimension list d to n.
//
// An array owns its dimension list and writes a dimension in place, which
// append! does on every call.  A dimension can be an entry of the shared
// integer table (a list an embedder built with Int, or one a decoder
// built), and that entry belongs to every Runtime, so then the list takes
// a new integer instead.  The list is the array's own either way, so a
// reader of the list sees the same dimensions as before.
func setArrayDim(d *LVal, i, n int) {
	if isSmallInt(d.Cells[i]) {
		//elps:mutates an array owns its dimension list; the shared integer in it is replaced, not written
		d.Cells[i] = Int(n)
		return
	}
	//elps:mutates an array owns its dimension list, which append! writes in place too
	d.Cells[i].Int = n
}

// ArrayIndex returns the value at the given index in an array.
func (v *LVal) ArrayIndex(index ...*LVal) *LVal {
	if v.Type != LArray {
		return Errorf("not an array: %v", v.Type)
	}
	dims := v.Cells[0]
	if len(index) != dims.Len() {
		// %v, not %#v.  %#v prints the Go struct literal for the *LVal,
		// which embeds the Source and Cells POINTERS -- so this message
		// carried heap addresses and differed on every evaluation of the
		// same program (elps#427).  Downstream a phylum runs as chaincode,
		// where every endorsing peer must produce identical output for a
		// transaction, and this condition is reachable from lisp with
		// `(aref (vector))`.  An error message is program output.
		return Errorf("invalid index into array with dimensions %v: got %d index(es), want %d",
			dims, len(index), dims.Len())
	}
	if len(index) == 0 {
		return v.Cells[1].Cells[0]
	}
	for i, j := range index {
		n := dims.Cells[i]
		if j.Type != LInt {
			return Errorf("index is not an integer: %v", j.Type)
		}
		if j.Int < 0 {
			return Errorf("index is negative: %v", j)
		}
		if j.Int >= n.Int {
			return Errorf("index %d out of bounds for array dimension %d of %v", j.Int, i, dims)
		}
	}
	i := 0
	stride := 1
	for len(index) > 0 {
		i += index[len(index)-1].Int * stride
		stride *= dims.Cells[len(index)-1].Int
		index = index[:len(index)-1]
	}

	return v.Cells[1].Cells[i]
}

// MapSetLVal sets k to val in v.  MapSetLVal returns an error if v.Type is not
// LSortMap.  String and symbol keys are coerced to avoid programming errors
// causing symbol and string keys with equal string values from existing in the
// same map.
func (v *LVal) MapSetLVal(k *LVal, val *LVal) *LVal {
	if v.Type != LSortMap {
		return Errorf("not sorted-map: %v", v.Type)
	}
	return v.Map().Set(k, val)
}

// MapSetString is MapSetLVal with a string key.
func (v *LVal) MapSetString(k string, val *LVal) *LVal {
	if v.Type != LSortMap {
		return Errorf("not sorted-map: %v", v.Type)
	}
	return v.Map().setString(k, val)
}

// MapSet sets k to val in v.  MapSet returns an error if v.Type is not
// LSortMap.  String and symbol keys are coerced to avoid programming errors
// causing symbol and string keys with equal string values from existing in the
// same map.  A key that is neither *LVal nor string compiles but fails at
// run time.
//
// Deprecated: use MapSetLVal or MapSetString, which check the key type at
// compile time.
func (v *LVal) MapSet(k any, val *LVal) *LVal {
	if v.Type != LSortMap {
		return Errorf("not sorted-map: %v", v.Type)
	}
	switch k := k.(type) {
	case *LVal:
		return v.Map().Set(k, val)
	case string:
		return v.Map().setString(k, val)
	// numerics unsupported
	default:
		return Errorf("invalid key type: %T", k)
	}
}

// IsSpecialFun returns true if v is a special function.  IsSpecialFun doesn't
// actually check v.Type, only v.FunType.
func (v *LVal) IsSpecialFun() bool {
	return v.FunType != LFunNone
}

// IsMacro returns true if v is a macro function.  IsMacro doesn't
// actually check v.Type, only v.FunType.
func (v *LVal) IsMacro() bool {
	return v.FunType == LFunMacro
}

// IsSpecialOp returns true if v is a special operator.  IsMacro doesn't
// actually check v.Type, only v.FunType.
func (v *LVal) IsSpecialOp() bool {
	return v.FunType == LFunSpecialOp
}

// IsNil returns true if v represents a nil value.
//
// Only the empty list is nil.  Written as an expression rather than a switch:
// there is exactly one interesting type, so a switch would have to name the
// other seventeen LTypes to say nothing about them.
func (v *LVal) IsNil() bool {
	return v.Type == LSExpr && len(v.Cells) == 0
}

// IsError reports whether v is an error value (LError).  It is the same
// compare as v != nil && v.Type == LError.  A nil v is not an error.
func (v *LVal) IsError() bool {
	return v != nil && v.Type == LError
}

// IsSymbol reports whether v is the symbol name.  It is the same compare as
// v != nil && v.Type == LSymbol && v.Str == name.  A nil v is not a symbol.
//
//	if v.IsSymbol(lisp.TrueSymbol) { ... }
func (v *LVal) IsSymbol(name string) bool {
	return v != nil && v.Type == LSymbol && v.Str == name
}

// IsNumeric returns true if v has a primitive numeric type (int, float64).
//
// See IsNil for why this is an expression and not a switch.
func (v *LVal) IsNumeric() bool {
	return v.Type == LInt || v.Type == LFloat
}

// IsVector reports whether v is a vector: an array of one dimension, as the
// vector? builtin reads it.
func (v *LVal) IsVector() bool {
	return v.Type == LArray && v.Cells[0].Len() == 1
}

// Equal returns a non-nil value if v and other are logically equal, under the
// rules used by the "equal?" function.
//
// Cyclic operands terminate.  Comparison is co-inductive: when the walk
// reaches a pair of values it is already comparing further up the current
// path, it takes that pair to be equal and moves on.  That is the greatest
// fixed point -- equality of the two values' infinite unfoldings, the same
// answer R7RS requires of equal? on circular structure -- and it is an answer
// rather than a guess: false is only ever returned for a difference actually
// found at a finite depth, so no equality is claimed that a longer walk could
// refute.  See lisp/cycle.go and issue #390.
// Comparison descending beyond MaxValueDepth returns an ordinary LError.
//
// Equal is the RUNTIME-LESS form and always uses MaxValueDepth: it takes no
// Runtime and an *LVal carries none, so it cannot see a WithMaxValueDepth
// override.  Kernel code holding an environment calls EqualWithRuntime
// instead, which is what the equal? builtin does, so a configured limit bounds
// the comparison a program asks for.  Equal remains for callers with no
// runtime in reach -- test support, embedder code comparing two values it
// owns -- where the default is the only answer available.
func (v *LVal) Equal(other *LVal) *LVal { return v.EqualWithRuntime(other, nil) }

// EqualWithRuntime is Equal with the runtime's configurable value depth limit.
// Deep comparisons use an explicit stack, so limits above MaxValueDepth are safe.
// A nil runtime is MaxValueDepth, which is what Equal passes.
func (v *LVal) EqualWithRuntime(other *LVal, rt *Runtime) *LVal {
	budget := equalShallowBudget
	if result := v.equalShallow(other, 0, &budget); result != nil {
		return result
	}
	return v.equalDeep(other, rt, nil)
}

// EqualWithEnv is EqualWithRuntime for a caller holding an environment --
// the equal? builtin, and any native builtin comparing values a program
// supplied: env supplies the runtime and the context a long comparison
// polls (see equalIter).  Polling never changes a result a comparison
// reaches; it only stops one whose deadline has already passed.
//
// A nil env is EqualWithRuntime with a nil runtime.
func (v *LVal) EqualWithEnv(other *LVal, env *LEnv) *LVal {
	if env == nil {
		return v.EqualWithRuntime(other, nil)
	}
	budget := equalShallowBudget
	if result := v.equalShallow(other, 0, &budget); result != nil {
		return result
	}
	return v.equalDeep(other, env.Runtime, env)
}

// equalShallowBudget is the work -- one per container entered plus one per
// cell it holds -- after which equalShallow gives up and hands the
// comparison to equalIter, whose memo bounds a value with nested sharing
// (lisp/sharing.go).  It is larger than sharedWalkBudget because giving up
// costs a restart: the recursive pass is the fast path for every ordinary
// value, and this keeps values of up to about a million units of work on it
// -- a list of 250k two-element lists, say -- while capping what a sharing
// bomb can spend here at a few milliseconds.  A larger value pays the
// restart and runs on the iterative pass (BenchmarkEqualLarge measures both
// sides of the boundary).
const equalShallowBudget = 1 << 20

// equalDeep is the iterative comparison, run when equalShallow gives up.
//
// SHARING.  Both passes count their work: the containers they enter and
// the cells those hold, so a wide value shared along many paths cannot
// spend budget x width before a bound applies.  The shallow pass gives up
// past equalShallowBudget, and the iterative pass memoises finished pairs
// past sharedWalkBudget (see equalIter).  Without that, two values with
// nested sharing -- (set! x (list x x)) repeated D times -- were compared
// path by path, 2^D pairs inside one step (lisp/sharing.go).  A tree never
// reaches a pair twice, so its result is the one the unmemoised walk
// returns.
func (v *LVal) equalDeep(other *LVal, rt *Runtime, env *LEnv) *LVal {
	result, repeated := v.equalIter(other, rt.ValueDepthLimit(), false, env)
	if repeated {
		result, _ = v.equalIter(other, rt.ValueDepthLimit(), true, env)
	}
	return result
}

// equalShallow compares ordinary values without traversal scratch or cycle
// state. Like the JSON encoder's shallow pass, recursion stops at a fixed
// small depth, below every supported runtime limit, and once it has spent
// *budget work (one per container entered plus one per cell or map entry
// half it holds), so a value with nested sharing cannot make it
// unroll every path (lisp/sharing.go). A nil result abandons the entire pass
// immediately and restarts in the iterative walker.
func (v *LVal) equalShallow(other *LVal, depth int, budget *int) *LVal {
	if v.Type != other.Type {
		if v.IsNumeric() && other.IsNumeric() {
			return v.equalNum(other)
		}
		return Bool(false)
	}
	if v.IsNumeric() {
		return v.equalNum(other)
	}
	switch v.Type {
	case LString, LSymbol:
		return Bool(v.Str == other.Str)
	case LBytes:
		return Bool(bytes.Equal(v.Bytes(), other.Bytes()))
	case LSExpr, LArray:
		if len(v.Cells) != len(other.Cells) {
			return Bool(false)
		}
		if depth >= cycleGuardDepth || *budget <= 0 {
			return nil
		}
		*budget -= 1 + len(v.Cells)
		for i, child := range v.Cells {
			if result := child.equalShallow(other.Cells[i], depth+1, budget); result != Bool(true) {
				return result
			}
		}
		return Bool(true)
	case LTaggedVal:
		if v.Str != other.Str {
			return Bool(false)
		}
		if depth >= cycleGuardDepth || *budget <= 0 {
			return nil
		}
		*budget--
		return v.Cells[0].equalShallow(other.Cells[0], depth+1, budget)
	case LQuote:
		// A reader quote beyond the first layer (''a): equal when the
		// quoted values are, like a tagged value's payload.
		if depth >= cycleGuardDepth || *budget <= 0 {
			return nil
		}
		*budget--
		return v.Cells[0].equalShallow(other.Cells[0], depth+1, budget)
	case LSortMap:
		if v.Map().Len() != other.Map().Len() {
			return Bool(false)
		}
		if depth >= cycleGuardDepth || *budget <= 0 {
			return nil
		}
		*budget -= 1 + 2*v.Map().Len()
		ae, be := sortedMapEntries(v.Map()), sortedMapEntries(other.Map())
		if ae.IsError() {
			return ae
		}
		if be.IsError() {
			return be
		}
		if len(ae.Cells) != len(be.Cells) {
			return Bool(false)
		}
		for i, pair := range ae.Cells {
			a, b := pair.Cells[0], be.Cells[i].Cells[0]
			if isStringLike(a) && isStringLike(b) {
				if a.Str != b.Str {
					return Bool(false)
				}
			} else if result := a.equalShallow(b, depth+1, budget); result != Bool(true) {
				return result
			}
			if result := pair.Cells[1].equalShallow(be.Cells[i].Cells[1], depth+1, budget); result != Bool(true) {
				return result
			}
		}
		return Bool(true)
	case LError, LFun, LNative:
		return Bool(opaqueEqual(v, other))
	case LInvalid, LInt, LFloat,
		LMarkTerminal, LMarkTailRec, LMarkMacExpand, LTypeMax:
		return Bool(false)
	}
	return Bool(false)
}

// isOpaqueEqualType reports whether equal? compares values of type t with
// opaqueEqual instead of walking them.
func isOpaqueEqualType(t LType) bool {
	return t == LError || t == LFun || t == LNative
}

// A repeated pair restarts the entire comparison with memoization from the
// root. Merely skipping it would still unroll branching cycles exponentially
// in the shallow frames that precede lazy cycle tracking.
//
// SHARING.  Cycle tracking starts only below cycleGuardDepth, so a value
// that shares subtrees above that depth -- (set! x (list x x)) repeated D
// times, D < 64 -- used to be compared path by path: 2^D pairs.  Sharing
// below that depth already ends in seen and the strict restart, which is
// linear.  A walk that has done sharedWalkBudget work (pairs of containers
// entered plus the cells they hold) therefore memoises, in done, each pair
// it FINISHES whose own walk cost at least equalMemoGrain and stayed above
// cycleGuardDepth, with the height of containers it descended below it, and
// answers a pair found there -- when its re-walk would also stay above that
// depth -- without walking it again.  That is sound: a finished pair
// compared equal, or the walk would have ended, and a walk that stays above
// cycleGuardDepth touches neither seen nor the value depth limit, so its
// result does not depend on where the pair is reached.  Everything deeper is
// left to seen and the strict restart exactly as before, so every result,
// error included, is the unmemoised walk's.  A pair too cheap to record
// costs less than equalMemoGrain each time it is reached, so the walk above
// cycleGuardDepth is linear in the distinct pairs it records times that
// grain.  Recording only the costly pairs is what keeps a large TREE, which
// never reaches a pair twice, from paying a map insert per container.
//
// What is NOT bounded here is two values shared DIFFERENTLY: their distinct
// pairs can number |a|x|b|, quadratic in what the program built (not
// exponential), and the pair tables (done, seen) are Go memory outside
// MaxAlloc.  With env, the walk polls env's context every sharedWalkBudget
// work, in both modes, so a deadline still stops it.
func (v *LVal) equalIter(other *LVal, limit int, strict bool, env *LEnv) (*LVal, bool) {
	type frame struct {
		ac, bc  []*LVal
		index   int
		entries bool
	}
	// memoFrame is what done needs of a frame: the pair it compares, the
	// walk's work when it was entered, and the container levels found below
	// it so far.  Only a frame above cycleGuardDepth can be recorded, so
	// these live in a fixed array indexed by depth rather than in every
	// frame, and a deep walk's frames stay the size they were.
	type memoFrame struct {
		a, b          *LVal
		start, height int
	}
	// Reuse one by-value cursor per ancestor. Leaves never create or clear
	// a frame, and wide containers do not increase traversal scratch space.
	// The first 16 frames live on the Go stack; append spills past that.
	var buf [16]frame
	stack := buf[:0]
	var memoBuf [cycleGuardDepth]memoFrame
	memoFrames := memoBuf[:]
	var seen map[valuePair]bool
	// done is the sharing memo; it is nil until work passes
	// sharedWalkBudget, and never used in strict mode, whose seen already
	// records every pair.
	var done map[valuePair]int
	work := 0
	// h is the height of the element just compared, for its parent frame:
	// -1 for a leaf, or for a container not walked.
	var h int
	a, b := v, other
	key := false
walk:
	for {
		h = -1
		if key && isStringLike(a) && isStringLike(b) {
			if a.Str != b.Str {
				return Bool(false), false
			}
		} else if a.Type != b.Type {
			if !a.IsNumeric() || !b.IsNumeric() || !a.isEqualNum(b) {
				return Bool(false), false
			}
		} else if a.IsNumeric() {
			if !a.isEqualNum(b) {
				return Bool(false), false
			}
		} else if a.Type == LString || a.Type == LSymbol {
			if a.Str != b.Str {
				return Bool(false), false
			}
		} else if a.Type == LBytes {
			if !bytes.Equal(a.Bytes(), b.Bytes()) {
				return Bool(false), false
			}
		} else if isOpaqueEqualType(a.Type) {
			if !opaqueEqual(a, b) {
				return Bool(false), false
			}
		} else {
			var f frame
			width := 1 // the cells a pair of containers holds, for the budget
			switch a.Type {
			case LSExpr, LArray:
				if len(a.Cells) != len(b.Cells) {
					return Bool(false), false
				}
				f.ac, f.bc = a.Cells, b.Cells
				width = len(a.Cells)
			case LTaggedVal:
				if a.Str != b.Str {
					return Bool(false), false
				}
				f.ac, f.bc = a.Cells[:1], b.Cells[:1]
			case LQuote:
				f.ac, f.bc = a.Cells[:1], b.Cells[:1]
			case LSortMap:
				if a.Map().Len() != b.Map().Len() {
					return Bool(false), false
				}
				width = 2 * a.Map().Len()
			case LInvalid, LInt, LFloat, LError, LSymbol, LFun, LString, LBytes,
				LNative, LMarkTerminal, LMarkTailRec, LMarkMacExpand, LTypeMax:
				return Bool(false), false
			}
			if a.Type >= LTypeMax {
				return Bool(false), false
			}
			if len(stack) >= limit {
				return Error(ValueDepthError(limit)), false
			}
			repeated := false
			if strict || len(stack) >= cycleGuardDepth {
				if seen == nil {
					seen = make(map[valuePair]bool)
				}
				pair := valuePair{a, b}
				repeated = seen[pair]
				if repeated && !strict {
					return nil, true
				}
				seen[pair] = true
			}
			if !repeated && len(done) > 0 {
				// Reached again through sharing: equal.  Only a pair whose
				// re-walk would stay above cycleGuardDepth is answered here
				// -- a deeper re-walk would reach seen, and possibly the
				// strict restart, and the memo must not change what those
				// decide.  The value depth limit, at least 1024, is out of
				// reach of a walk that shallow.
				if height, ok := done[valuePair{a, b}]; ok && len(stack)+height < cycleGuardDepth {
					repeated, h = true, height
				}
			}
			if !repeated {
				work += 1 + width
				if work > sharedWalkBudget {
					if done == nil && !strict {
						done = make(map[valuePair]int)
					}
					// Polled in strict mode too: two differently shared
					// values that also share below cycleGuardDepth end up
					// here, with |a|x|b| distinct pairs in seen.
					if env != nil && work/sharedWalkBudget != (work-1-width)/sharedWalkBudget {
						if err := env.Context().Err(); err != nil {
							return env.ErrorConditionf(CondContextCancelled, "context cancelled: %v", err), false
						}
					}
				}
				if a.Type == LSortMap {
					ae, be := sortedMapEntries(a.Map()), sortedMapEntries(b.Map())
					if ae.IsError() {
						return ae, false
					}
					if be.IsError() {
						return be, false
					}
					if len(ae.Cells) != len(be.Cells) {
						return Bool(false), false
					}
					f.ac, f.bc, f.entries = ae.Cells, be.Cells, true
				}
				if len(f.ac) > 0 {
					if d := len(stack); d < len(memoFrames) {
						memoFrames[d] = memoFrame{a: a, b: b, start: work}
					}
					stack = append(stack, f)
				} else {
					h = 0
				}
			}
		}
		for len(stack) > 0 {
			f := &stack[len(stack)-1]
			d := len(stack) - 1
			if d < len(memoFrames) && h >= memoFrames[d].height {
				memoFrames[d].height = h + 1
			}
			n := len(f.ac)
			if f.entries {
				n *= 2
			}
			if f.index < n {
				key = f.entries && f.index%2 == 0
				if f.entries {
					a = f.ac[f.index/2].Cells[f.index%2]
					b = f.bc[f.index/2].Cells[f.index%2]
				} else {
					a, b = f.ac[f.index], f.bc[f.index]
				}
				f.index++
				continue walk
			}
			if d >= len(memoFrames) {
				// Nothing at or above this depth can be recorded; report a
				// height that keeps every ancestor from being recorded too.
				h = cycleGuardDepth
			} else {
				m := &memoFrames[d]
				h = m.height
				if done != nil && work-m.start >= equalMemoGrain && d+h < cycleGuardDepth {
					done[valuePair{m.a, m.b}] = h
				}
				*m = memoFrame{}
			}
			*f = frame{}
			stack = stack[:len(stack)-1]
		}
		return Bool(true), false
	}
}

// equalMemoGrain is the least work a finished pair's walk must have cost for
// equalIter's sharing memo to record it.  See equalIter.
const equalMemoGrain = 64

// isStringLike reports whether v is one of the name-carrying key types the
// stock sortedmap accepts.
func isStringLike(v *LVal) bool {
	return v.Type == LString || v.Type == LSymbol
}

// isMapKey reports whether v is a key type the stock sortedmap accepts: an
// int, a string or a symbol.
func isMapKey(v *LVal) bool {
	return v.Type == LInt || isStringLike(v)
}

// mapKeysCollide reports whether the stock sortedmap would store keys a and
// b (a may be nil) under one entry: two string-like keys collide on equal
// spelling, two ints on equal value, and an int never collides with a
// string-like key.  It allocates nothing; mapKeyDesc describes a key for the
// error message once a collision is found.
func mapKeysCollide(a, b *LVal) bool {
	switch {
	case a == nil:
		return false
	case a.Type == LInt && b.Type == LInt:
		return a.Int == b.Int
	case isStringLike(a) && isStringLike(b):
		return a.Str == b.Str
	default:
		return false
	}
}

// mapKeyDesc spells a map key for an error message.
func mapKeyDesc(k *LVal) string {
	if k.Type == LInt {
		return strconv.Itoa(k.Int)
	}
	return strconv.Quote(k.Str)
}

func (v *LVal) EqualNum(other *LVal) *LVal {
	if !v.IsNumeric() {
		return Errorf("receiver is not a number: %v", v.Type)
	}
	if !other.IsNumeric() {
		return Errorf("argument is not a number: %s", other.Type)
	}
	return v.equalNum(other)
}

func (v *LVal) equalNum(other *LVal) *LVal {
	return Bool(v.isEqualNum(other))
}

// isEqualNum is equalNum as a Go bool.  The = builtin, LEnv.NumEqual and
// the equality walk call it with numeric operands.
func (v *LVal) isEqualNum(other *LVal) bool {
	if bothInt(v, other) {
		return v.Int == other.Int
	}

	// Mixed comparisons intentionally convert ints to float, including the
	// loss of precision above 2^53 documented in
	// docs/lang.md#json-numbers-and-integer-precision.
	return toFloat(v) == toFloat(other)
}

// Copy creates a deep copy of the receiver.
//
// Copy has within-runtime semantics — a closure's environment, an LError's
// call stack and a native payload that is not a NativeCloner are shared with
// the receiver — so it is not a tool for transferring values between
// Runtimes; the in-kernel detach (lisp/detach.go, unexported until a real
// consumer appears) covers that.
//
// The copy owns its positions.  Every node Copy reaches gets its own
// *token.Location, so a write through the copy cannot move what the original
// reports, and the reverse.  That holds for the Locations reachable THROUGH
// meta's comment tokens as well as for source on the node.  Values Go
// constructed carry no location at all (source is nil and the accessor
// synthesizes one by value), so there is nothing left to share -- the
// process-wide "<native code>" singleton this used to except is deleted, see
// nativeLocation.
//
// The copy also owns its per-node metadata: meta and macroExpansion.  The one
// thing deliberately still shared is macroExpansionInfo's embedded
// *macroExpansionContext, which describes the macro CALL rather than the node
// -- see macroExpansionInfo.Copy.
//
// The copy owns its payloads, once each.  A sorted map, a bytes buffer or a
// NativeCloner payload reachable through several headers is rebuilt ONCE
// and shared by those headers in the copy exactly as it was in the source;
// a value reachable twice is copied once and a cycle closes onto the copy.
// A map's values, and an array's dims and data-list headers, are walked
// like a list's cells.  What stays shared: a closure's environment, an
// LError's call stack, and a native payload that is not a NativeCloner.  See
// copier in lisp/copier.go.
// Walks exceeding MaxValueDepth return an ordinary LError instead of a partial copy.
func (v *LVal) Copy() *LVal {
	if v == nil {
		return nil
	}
	// One walk, one set of memos: see copier in lisp/copier.go for what is
	// memoised and why.  Stack-resident; nothing captures it, and a leaf
	// costs its header alone.
	var c copier
	return c.copy(v)
}

// CopyMap returns a new sorted-map that holds v's entries.  Only the map is
// copied: the two maps share the values, so Set or Del on one does not
// change the other, but a write into a shared value shows in both.  It
// returns an error when v is not a sorted-map (() included), or when a
// custom Map (NewMapData) fails to list its entries or lists two under keys
// that a sorted-map treats as one.
//
// Use it where Go code changes a few keys of a map it does not own.  It is
// the copy assoc makes.  LEnv.MapAssoc makes that copy too, but it must set
// a key, and it refuses when the context is cancelled or the map is above
// the allocation limit.  A caller that must finish what it started could
// not use it without a second copy loop to fall back on.  CopyMap therefore
// makes no context or allocation check and charges no step: a caller that
// needs them calls LEnv.CheckContext and LEnv.CheckAlloc first.  Copy and
// LEnv.DeepCopy copy the values as well.
func (v *LVal) CopyMap() (*LVal, error) {
	if v.Type != LSortMap {
		return nil, fmt.Errorf("value is not a sorted-map: %s", v.Type)
	}
	data, err := v.copyMapData()
	if err != nil {
		return nil, err
	}
	if data == nil {
		// SortedMapFromData(nil) reads as an empty map but refuses every
		// write, so its copy is an empty map that accepts them.
		return SortedMap(), nil
	}
	if got, want := data.Len(), v.Map().Len(); got != want {
		// Only a custom Map can hold two keys that a sorted-map treats as
		// one ("a" and 'a).  LVal.Copy refuses it too.
		return nil, fmt.Errorf("failed to copy map: %d entries have only %d distinct keys", want, got)
	}
	return SortedMapFromData(data), nil
}

// copyMapData returns a fresh *MapData holding v's entries with the value
// pointers shared: the map structure is private to the copy, the values are
// not.  This is what assoc, dissoc and CopyMap build on every call, so the stock
// sorted map is cloned structurally (sortedmap.clone) rather than by
// enumerating its entries in sorted order and re-inserting them; an
// embedder map implementation keeps the entries path.
func (v *LVal) copyMapData() (*MapData, error) {
	m0 := v.Map()
	if m0 == nil {
		return nil, nil
	}
	if sm, ok := m0.mapBacking.(sortedmap); ok {
		return &MapData{sm.clone(nil)}, nil
	}
	if r, ok := m0.mapBacking.(StringKeyRanger); ok {
		// Same stock map the entries path builds for a string-keyed
		// embedder map, without boxing the entries first.
		nm := emptyForStringKeys(m0.Len())
		if err := r.RangeStringKeys(func(k string, v *LVal) {
			nm.m[k] = v
		}); err != nil {
			return nil, fmt.Errorf("failed to copy map: %w", err)
		}
		return &MapData{nm}, nil
	}
	m := &MapData{newmap()}
	entries := sortedMapEntries(m0)
	if entries.IsError() {
		return nil, fmt.Errorf("failed to copy map: %v", entries)
	}
	for _, pair := range entries.Cells {
		lerr := m.Set(pair.Cells[0], pair.Cells[1])
		if lerr.IsError() {
			return nil, fmt.Errorf("failed to copy map: %v", lerr)
		}
	}
	return m, nil
}

// String renders v as lisp source.
//
// A value that contains itself renders the marker "#<cycle>" at the point the
// walk reaches it a second time. Independently, rendering stops after 1024
// nested values and replaces deeper subtrees with "#<depth-limit>", keeping
// even acyclic graphs from overflowing the goroutine stack. Scalars at the
// boundary still render in full. Output and work are bounded by DefaultMaxAlloc;
// exhausted output is replaced by #<truncated>. Use LEnv.Render for runtime limits. See lisp/render_bounded.go and lisp/cycle.go.
func (v *LVal) String() string {
	//elpsvet:keep-idiom IsError's nil test costs 13% on BenchmarkString/int, and v is not nil here
	if v.Type == LError && !v.quoted {
		return (*ErrorVal)(v).Error()
	}
	s, ok := v.boundedString(DefaultMaxAlloc)
	if !ok {
		return truncatedRender(s, DefaultMaxAlloc)
	}
	return s
}

// JoinDocStrings joins multiple doc string parts into a single string.
// Non-empty strings are joined with spaces.  Empty strings produce blank
// lines, acting as paragraph separators.
func JoinDocStrings(parts []string) string {
	var b strings.Builder
	for i, p := range parts {
		if p == "" {
			b.WriteString("\n\n")
		} else {
			if i > 0 && parts[i-1] != "" {
				b.WriteByte(' ')
			}
			b.WriteString(p)
		}
	}
	return b.String()
}

// Docstring returns the docstring of the function reference v.  If v is not
// a function Docstring returns the empty string.  For user-defined functions,
// consecutive leading string expressions in the body are concatenated to form
// the docstring (the body must contain at least one non-string expression
// after the doc strings).  Empty strings produce paragraph breaks.
func (v *LVal) Docstring() string {
	if v.Type != LFun {
		return ""
	}
	if v.Builtin() != nil {
		if len(v.Cells) > 1 {
			return v.Cells[1].Str
		}
		return ""
	}
	// Functions of the form (lambda (x) "abc") are considered constant string
	// functions without documentation so there must be a length check on the
	// function body.
	if len(v.Cells) > 2 && v.Cells[1].Type == LString {
		var parts []string
		for i := 1; i < len(v.Cells); i++ {
			if v.Cells[i].Type != LString {
				break
			}
			parts = append(parts, v.Cells[i].Str)
		}
		// Only treat as docstring if there's at least one non-string
		// body expression after the strings.
		if len(parts) < len(v.Cells)-1 {
			return JoinDocStrings(parts)
		}
	}
	return ""
}

func isVec(v *LVal) bool {
	return v.Type == LArray && v.Cells[0].Len() == 1
}

func isSeq(v *LVal) bool {
	return v.Type == LSExpr || isVec(v)
}

// SeqCells returns the cells of a list or of a one-dimensional vector and
// true.  For any other value, a multi-dimensional array included, it returns
// nil and false.  The cells are the value's own storage, so treat them as
// read-only.  SeqCells makes no check and allocates nothing.
//
//	cells, ok := methodArgs.SeqCells()
//	if !ok {
//		return env.Errorf("argument is not a proper sequence: %v", methodArgs.Type)
//	}
func (v *LVal) SeqCells() ([]*LVal, bool) {
	if !isSeq(v) {
		return nil, false
	}
	return seqCells(v), true
}

func seqCells(v *LVal) []*LVal {
	// Callers must guard with isSeq.  The panic is the assertion for that
	// contract -- it is in a default clause so that reaching seqCells with a
	// type nobody thought about is loud rather than silent.
	//
	// NOT LISP-REACHABLE (#367): every caller either tests isSeq(v) and
	// returns "argument is not a proper sequence" first, or passes a
	// one-dimensional array this function just built.  isSeq is what makes
	// the multi-dimensional case unreachable too: it requires
	// v.Cells[0].Len() == 1, so an array with more than one dimension is
	// rejected as a sequence before it gets here.  A caller that forgets the
	// guard is caught by TestBuiltinRegistryNeverPanics (lisp/lisplib), which
	// offers a multi-dimensional array to every registered builtin in every
	// argument position.
	switch v.Type {
	case LSExpr:
		return v.Cells
	case LArray:
		if v.Cells[0].Len() > 1 {
			panic("multi-dimensional array is not a sequence")
		}
		return v.Cells[1].Cells
	default:
		panic("type is not a sequence")
	}
}

func makeByteSeq(v *LVal) *LVal {
	switch v.Type {
	case LString:
		v = Bytes([]byte(v.Str))
		fallthrough
	case LBytes:
		b := v.Bytes()
		cells := make([]*LVal, len(b))
		for i := range b {
			cells[i] = SharedInt(int(b[i]))
		}
		return QExpr(cells)
	default:
		return Errorf("type is not a native byte sequence: %v", v.Type)
	}
}

// nativeLocation returns the synthetic location reported for values that
// were constructed by Go code rather than read from a source file.  It is
// produced by value on demand: there is no shared "<native code>" Location
// object anymore, so issue #362's shared-singleton corruption vector no
// longer exists — constructors simply leave LVal.source nil and the
// accessor/print paths synthesize this location.
func nativeLocation() token.Location {
	return token.NativeLocation()
}
