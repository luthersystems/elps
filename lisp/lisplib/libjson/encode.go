package libjson

import (
	"bytes"
	"context"
	"encoding/base64"
	"encoding/json"
	"errors"
	"fmt"
	"math"
	"strconv"
	"sync"
	"unicode/utf8"

	"github.com/luthersystems/elps/lisp"
)

func init() {
	encoderFuncs[lisp.LBytes] = (*encoder).encodeLBytes
	encoderFuncs[lisp.LSymbol] = (*encoder).encodeLSymbol
	encoderFuncs[lisp.LString] = (*encoder).encodeLString
	encoderFuncs[lisp.LInt] = (*encoder).encodeLInt
	encoderFuncs[lisp.LFloat] = (*encoder).encodeLFloat
	encoderFuncs[lisp.LNative] = (*encoder).encodeLNative
	encoderFuncs[lisp.LQuote] = (*encoder).encodeLQuote
	encoderFuncs[lisp.LSExpr] = (*encoder).encodeLSExpr
	encoderFuncs[lisp.LArray] = (*encoder).encodeArray
	encoderFuncs[lisp.LSortMap] = (*encoder).encodeSortMap
	encoderFuncs[lisp.LTaggedVal] = (*encoder).encodeTaggedVal
}

var encoderFuncs [lisp.LTypeMax]func(enc *encoder, v *lisp.LVal, g encodeGuard) error

type encodeInvalidNumberError float64

func (e encodeInvalidNumberError) Error() string {
	return fmt.Sprintf("unable to encode number %g", float64(e))
}

// encoder is pooled (see getEncoder) rather than heap-allocated per document,
// but it is still sized as though it were not.  A pool is emptied at every GC,
// so a process that encodes in bursts separated by collections pays the
// allocation anyway, and the encoder's fields are charged to every encode that
// misses whether or not that encode uses them.  It fills the 112-byte size
// class exactly, which is why the cycle guard below is carried down the walk
// as an argument instead of being parked in fields here: one more word rounds
// the encoder up to the next size class, and almost no document in the process
// has anything to do with cycles.  TestEncoderFitsItsSizeClass pins the size.
//
// What costs nothing is a bool.  stringNums leaves seven bytes of tail padding
// before the struct rounds up to 112, so the two flags below sit in padding
// the encoder was already paying for, and the size is unchanged --
// TestEncoderFitsItsSizeClass would catch it if that ever stopped being true.
// A WORD is what the paragraph above is about, and a word is still charged in
// full.
//
// The words that do sit here (luthersystems/elps#802) are paid for by the
// 64-byte scratch array that used to: numbers and short base64 values are now
// formatted straight into the output buffer's spare capacity, as strings
// already were.
type encoder struct {
	// memo and memoMore hold the bytes of each native already written in
	// this document, so a native that appears more than once is marshalled
	// once (luthersystems/elps#802).  memo is one native, inline, because
	// nearly every document holds at most one; memoMore is made for the
	// second, and for any whose bytes keepNativeMemos had to copy out.  See
	// encodeLNative.
	memoMore map[*lisp.LVal]nativeMemo

	// env and legacyNatives are the document's encodeMeter.  They sit here
	// rather than in encodeBudget because they never change during a
	// document, and the budget is copied into every frame of the walk.
	env *lisp.LEnv

	// marshalJSON is the wrapper in which the native walk hands each
	// MarshalJSON method to encoding/json (see writeMarshaler).  It is made
	// on the first one and stays with the encoder in the pool.
	marshalJSON *nativeMarshalJSON

	memo nativeSpan

	buf bytes.Buffer

	// chargedKiB is how many KiB of this document's output have been charged
	// to env as steps, and next is the output length at which charge
	// must take its slow path: past the cap, or at the next KiB to charge.
	// See chargeKiB.
	chargedKiB int
	next       int

	stringNums    bool
	legacyNatives bool

	// nestedDeep and wroteNative record the two ways the bytes this encoder
	// produces can fall outside what it is able to vouch for. See loadableBytes.
	nestedDeep  bool
	wroteNative bool

	// visits counts the values encoded so far in this document, so the
	// context is polled every encodeContextInterval values rather than at
	// every one.  A uint32 sits in the tail padding after the flags above, so
	// it costs no size class (TestEncoderFitsItsSizeClass); wrapping is
	// harmless because only its residue is read.
	visits uint32
}

// loadableBytes reports whether this package can vouch, without reading them
// back, that the bytes this encoder just wrote will load.
//
// The claim is exactly the FuzzDumpJSON invariant -- whatever Dump emits, Load
// must accept -- so it is continuously tested rather than asserted here.  It
// is not unconditional, though, which is the whole reason this function
// exists.  Every number in the output was written by encodeInt or encodeFloat,
// which refuse anything a float64 cannot carry, so the elps#410 literal cannot
// appear; every string was written by encodeString, which escapes what
// encoding/json escapes.  That leaves two gaps, and this reports the absence
// of both:
//
//   - nestedDeep. The counting pass stopped at encodeGuardDepth. The
//     second pass enforces lisp.MaxValueDepth, but we conservatively decline
//     to vouch for a document outside the counting pass's shallow subset.
//
//   - wroteNative.  A native's bytes are not this encoder's.  checkLoadable
//     clears them in isolation, but nesting composes: a native holding a
//     10000-deep document, embedded in a two-deep lisp value, yields 10002.
//     So a document that embedded any native at all is not vouched for --
//     including one that embedded an ownMessage, which keeps this a statement
//     about a single encode rather than an induction over a chain of them.
//     It also covers a case elps#350 introduced after this function was
//     written: a native can hold a thirty-digit integer literal, which the
//     default decoder rounds to a float and an :exact-integers load REFUSES.
//     Foreign number text only reaches a document through a native, so
//     declining to vouch for a document that holds one closes that too --
//     TestOwnOutputLoadsWithExactIntegers and FuzzDumpExactIntegers are what
//     say the remaining, native-free case is safe under that option.
//
// Both flags are DEFENCE IN DEPTH rather than the only guard, and this is
// worth knowing before anyone decides they are dead weight.  Measured, not
// assumed: json.Marshal compacts whatever a MarshalJSON returns, that
// compaction applies the same 10000-deep bound the decoder does, and so a
// too-deep ownMessage is refused by encoding/json before checkLoadable would
// have run -- with a different error, but refused.  There is at present no
// document for which flipping these flags to true changes an OUTCOME.  They
// are kept because the reasoning above is about what this package emits, and
// leaning the whole exemption on an undocumented depth check inside
// encoding/json would make a correctness property depend on an implementation
// detail of another package.  They cost nothing: a document that trips either
// one is off the hot path by construction.
func (enc *encoder) loadableBytes() bool {
	return !enc.nestedDeep && !enc.wroteNative
}

// encodeGuardDepth is the nesting depth at which the encoder stops assuming
// the value it is serializing is a tree.
//
// assoc! and append! mutate a container in place, so a program can store a
// container inside itself, and an unguarded encoder walks such a value until
// the goroutine stack overflows and the Go runtime kills the process -- which
// recover() cannot catch, so it is not something the evaluator can turn into a
// condition.  See lisp/cycle.go and issue #390.
//
// It is chosen well above the nesting real documents reach and well below
// anything that troubles a goroutine stack.  Nothing depends on the exact
// number.
const encodeGuardDepth = 64

// errCyclicValue reports a value that contains itself.  JSON has no
// representation for one, so the encoder refuses rather than emitting a
// truncated document: the builtins turn this into an ordinary elps error that
// handler-bind can catch.
var errCyclicValue = errors.New("cannot serialize a value that contains itself")

// errDeepValue is internal to encode: it aborts the counting pass of a
// document that nests past encodeGuardDepth so the pass that can tell a deep
// tree from a cycle can start.  It never reaches a caller.
var errDeepValue = errors.New("value nests past the encoder's guard depth")

// encodeGuard bounds the encoder's recursion over an LVal graph.  It is copied
// by value down the walk. A non-nil path selects the second pass; both
// passes carry the depth counter and effective limit.
//
// The first pass carries nothing but depth: an int on the stack, incremented
// and compared, which is free next to the serialization the walk exists to do
// and -- the point of the split -- allocates nothing and puts no field on the
// encoder.  A document that nests past encodeGuardDepth abandons that pass
// with errDeepValue.
//
// The second pass carries path, the set of values between the root of the
// document and the current frame, together with the shared depth bound.  A value found on the
// path is on the walk's own ancestry and so contains itself.  The set is
// path-scoped rather than document-scoped, unwound by leave, because a
// document that merely mentions a value twice -- a DAG, (list x x) -- is not
// cyclic and must still serialize as the two copies it has always been.
//
// The set is made once, by encode, before the walk starts.  A guard that made
// its own on the way down would make one per value sitting at the depth that
// starts tracking, because every such value inherits a nil set from its parent
// one level up; making it up front is also what lets the guard stay a value
// with no shared state hanging off it.
//
// Both passes carry a counter bounded by lisp.MaxValueDepth (or a lower
// runtime setting). Acyclic values must stop before Go stack exhaustion too.
type encodeGuard struct {
	path map[*lisp.LVal]struct{}

	// budget bounds the output the document may produce and the context
	// that may cancel it.  It is copied down the walk with the depth rather
	// than stored on the encoder -- see TestEncoderFitsItsSizeClass.
	budget encodeBudget

	depth int
	limit int
}

// encodeBudget is what a json:dump-* call may spend on one document.
//
// maxBytes is the runtime's allocation cap (Runtime.MaxAllocBytes), which
// every other builtin that builds a buffer from a value already honours.
// Without it the encoder was the one place a program could build an unbounded
// string: a list can hold many references to one value, so a DAG made in n
// doubling steps renders as 2^n copies, and 34 steps is ~100 GB.  Because
// every value encoded writes at least one byte, bounding the bytes also
// bounds the work.  Zero means unlimited, which is what the Go-level Dump
// keeps: it has no runtime to read a cap from.
//
// ctx is the evaluation context, polled every encodeContextInterval values
// so a --timeout or a cancelled request stops an encode that is still under
// the byte cap.  Nil means never cancelled.  It is only polled when maxBytes
// is set, which the builtins always do.
type encodeBudget struct {
	ctx      context.Context
	maxBytes int
}

// encodeMeter is what a document is charged to, beside its encodeBudget.
//
// env, when set, is charged one step per KiB of output as the output is
// written (chargeKiB), so a step budget stops an encode partway rather than
// after the whole document is built (luthersystems/elps#802).  The total is
// floor(len/1024), the charge json:dump-* made after encoding before.
//
// legacyNatives selects the native encoder as it was before
// luthersystems/elps#802, with no bound, no charge and no memo.  Only tests
// set it, to compare the two.
type encodeMeter struct {
	env           *lisp.LEnv
	legacyNatives bool
}

// encodeContextInterval is how many values are encoded between polls of the
// context.  A poll is cheap but not free, and a thousand values is well below
// a millisecond of work.
const encodeContextInterval = 1024

// encodeSizeError reports a document that would exceed the allocation cap.
// The builtins turn it into the same "allocation size exceeds maximum (N)"
// error format-string raises.
type encodeSizeError int

func (e encodeSizeError) Error() string {
	return fmt.Sprintf("allocation size exceeds maximum (%d)", int(e))
}

// encodeCancelledError reports that the evaluation context was cancelled
// while a document was being encoded.  The builtins raise it as the
// context-cancelled condition, as the evaluator does.
type encodeCancelledError struct{ err error }

func (e encodeCancelledError) Error() string { return "context cancelled: " + e.err.Error() }

func (e encodeCancelledError) Unwrap() error { return e.err }

// charge and chargeSlow account for one value about to be encoded: they
// refuse once the output has passed the byte cap, and poll the context every
// encodeContextInterval values.  It is called before every value in both
// passes, so the output passes the cap by at most one value before the
// encode stops.  String and bytes values also check their minimum size up
// front (reserve), so the overshoot of one value is bounded by what escaping
// adds to it: up to 6x for a string of control or HTML characters.
//
// charge sits on the per-value hot path, so it is split: this half is small
// enough to inline and only reports whether chargeSlow has anything to check.
// A zero budget (the Go-level Dump) costs one comparison.
func (enc *encoder) charge(b encodeBudget) bool {
	if b.maxBytes == 0 {
		return false
	}
	enc.visits++
	return enc.buf.Len() >= enc.next || enc.visits%encodeContextInterval == 0
}

// setNext sets the output length at which charge takes its slow path: one
// byte past the cap, or the end of the next KiB to charge for steps,
// whichever comes first.
func (enc *encoder) setNext(b encodeBudget) {
	enc.next = math.MaxInt
	if b.maxBytes > 0 && b.maxBytes < math.MaxInt {
		enc.next = b.maxBytes + 1
	}
	if enc.env != nil {
		enc.next = min(enc.next, (enc.chargedKiB+1)<<10)
	}
}

func (enc *encoder) chargeSlow(b encodeBudget) error {
	if b.ctx != nil {
		if err := b.ctx.Err(); err != nil {
			return encodeCancelledError{err}
		}
	}
	if err := enc.chargeKiB(b, enc.buf.Len()); err != nil {
		return err
	}
	if b.maxBytes > 0 && enc.buf.Len() > b.maxBytes {
		return encodeSizeError(b.maxBytes)
	}
	return nil
}

// chargeKiB charges enc.env one step for each whole KiB of the first n bytes
// of output not charged yet.  It is called as the output grows, and once
// more when the document is finished, so the steps charged for a document
// are floor(len/1024) however the charges fall.
func (enc *encoder) chargeKiB(b encodeBudget, n int) error {
	if enc.env == nil {
		return nil
	}
	owed := n>>10 - enc.chargedKiB
	if owed <= 0 {
		return nil
	}
	enc.chargedKiB += owed
	enc.setNext(b)
	if err := enc.env.ChargeSteps(int64(owed)); err != nil {
		return encodeStepError{lisp.Error(err)}
	}
	return nil
}

// encodeStepError carries the error lisp.LEnv.ChargeSteps returned: an
// exhausted step budget or a cancelled context.  dumpError returns it as is.
type encodeStepError struct{ lerr *lisp.LVal }

func (e encodeStepError) Error() string { return lisp.GoError(e.lerr).Error() }

// reserve refuses a leaf that will write at least n more bytes than the cap
// allows, before it writes them.
func (enc *encoder) reserve(b encodeBudget, n int) error {
	if b.maxBytes > 0 && n > b.maxBytes-enc.buf.Len() {
		return encodeSizeError(b.maxBytes)
	}
	return nil
}

// enter descends into v.  It reports errCyclicValue if v is already on the
// path being encoded, and errDeepValue if this is the counting pass and the
// document has nested past encodeGuardDepth.  A caller that gets nil back must
// pair it with leave(v) on the returned guard.
func (g encodeGuard) enter(v *lisp.LVal) (encodeGuard, error) {
	if g.depth >= g.depthLimit() {
		return g, lisp.ValueDepthError(g.depthLimit())
	}
	g.depth++
	if g.path == nil {
		if g.depth < encodeGuardDepth {
			return g, nil
		}
		return g, errDeepValue
	}
	if _, ok := g.path[v]; ok {
		return g, errCyclicValue
	}
	g.path[v] = struct{}{}
	return g, nil
}

// leave ascends out of v, removing it from the current path.  It is a no-op in
// the counting pass, which has no path to unwind.
func (g encodeGuard) leave(v *lisp.LVal) {
	if g.path != nil {
		delete(g.path, v)
	}
}

// encoderPool recycles encoders, and with them their output buffers.
//
// The buffer is why this exists.  An encoder's bytes.Buffer starts empty and
// doubles its way up to the size of the document, so writing n bytes of JSON
// allocated about 2n bytes and log2(n) separate blocks, every time, for a
// buffer that was then thrown away.  In the issue #379 item-6 profile that was
// 17.5% of ALL bytes allocated by the libjson benchmark suite -- the single
// largest byte-consuming site after the LVals themselves.  A recycled buffer
// is already at the right size after the first document of a given shape, so
// in steady state the growth is free.
//
// A string result copies the buffer. For byte results, takeBytes decides
// whether to keep the buffer for the next document.
var encoderPool = sync.Pool{
	New: func() any { return &encoder{} },
}

// A byte result only benefits from a copy if the next dump reuses the
// buffer. Cap the extra allocation in case GC evicts it before then.
// See BenchmarkDumpPlainLargeGC.
const encoderCopyLimit = 64 << 10

// String results always need a copy, so their buffers are worth reusing
// even above encoderCopyLimit. Bound how much one dump can leave in the
// pool between collections.
const encoderBufferRetentionLimit = 1 << 20

func getEncoder(stringNums bool) *encoder {
	enc, _ := encoderPool.Get().(*encoder)
	enc.buf.Reset()
	enc.stringNums = stringNums
	enc.nestedDeep = false
	enc.wroteNative = false
	enc.visits = 0
	enc.chargedKiB = 0
	enc.next = 0
	enc.memo = nativeSpan{}
	enc.memoMore = nil
	enc.env = nil
	enc.legacyNatives = false
	return enc
}

func putEncoder(enc *encoder) {
	// Drop the document's natives and env so the pool does not keep them
	// alive.
	enc.memo = nativeSpan{}
	enc.memoMore = nil
	enc.env = nil
	if enc.marshalJSON != nil {
		// A MarshalJSON method that panicked left its value here.
		enc.marshalJSON.m = nil
	}
	if enc.buf.Cap() > encoderBufferRetentionLimit {
		// bytes.Buffer has no way to shrink in place; dropping the whole
		// value is how the oversized backing array is released.
		enc.buf = bytes.Buffer{}
	}
	encoderPool.Put(enc)
}

func (enc *encoder) bytes() []byte {
	return enc.buf.Bytes()
}

// takeBytes gives the caller its own bytes. Copy small documents so the
// next dump can write each key and value without growing the buffer again.
// Transfer larger documents directly to avoid a second full-size allocation.
//
// A native can fill the buffer in one write, so reuse saves little. Copy
// a small native result only to avoid tying it to a much larger array.
// Skip the copy if putEncoder would discard the buffer.
func (enc *encoder) takeBytes() []byte {
	b := enc.buf.Bytes()
	if len(b) <= encoderCopyLimit && cap(b) <= encoderBufferRetentionLimit &&
		(!enc.wroteNative || len(b) < cap(b)/2) {
		return bytes.Clone(b)
	}
	enc.buf = bytes.Buffer{}
	// The spare capacity can contain bytes from an earlier document.
	return b[:len(b):len(b)]
}

// encode serializes v, the root of a document.  It is the entry point for a
// whole document and the only place a guard is created.
//
// Almost every document is written by the counting pass alone, which carries
// one int down the stack and allocates nothing.  A document that nests past
// encodeGuardDepth is written twice, and that is the deliberate trade: the
// alternative is to keep the path set reachable from the encoder so the first
// pass can start tracking where it stands, and a field on the encoder is two
// words charged to every document in the process, including the overwhelming
// majority that are three levels deep.  Paying a second pass on documents that
// nest past 64 -- deeper than most JSON parsers will even accept -- is the
// cheaper half of that trade by a wide margin.
func (g encodeGuard) depthLimit() int {
	if g.limit >= 1024 {
		return g.limit
	}
	return lisp.MaxValueDepth
}

func (enc *encoder) encode(v *lisp.LVal) error {
	return enc.encodeLimit(v, lisp.MaxValueDepth, encodeBudget{}, encodeMeter{})
}

func (enc *encoder) encodeLimit(v *lisp.LVal, limit int, budget encodeBudget, meter encodeMeter) error {
	enc.env, enc.legacyNatives = meter.env, meter.legacyNatives
	enc.setNext(budget)
	mark := enc.buf.Len()
	err := enc.encodeValue(v, encodeGuard{limit: limit, budget: budget})
	if errors.Is(err, errDeepValue) {
		// The counting pass abandoned the document partway through, so its
		// output is a fragment.  Drop it and start the value over.
		enc.nestedDeep = true
		enc.keepNativeMemos(mark)
		enc.buf.Truncate(mark)
		err = enc.encodeDeepValue(v, encodeGuard{path: make(map[*lisp.LVal]struct{}, encodeGuardDepth), limit: limit, budget: budget})
	}
	if err != nil {
		return err
	}
	// The last value written is checked here: charge only sees the output
	// before each value.
	if budget.maxBytes > 0 && enc.buf.Len() > budget.maxBytes {
		return encodeSizeError(budget.maxBytes)
	}
	return enc.chargeKiB(budget, enc.buf.Len())
}

// encodeValue handles the shallow counting pass. Recursion stops before
// encodeGuardDepth, so ordinary documents need neither an explicit frame stack
// nor cycle-map operations. encodeLimit restarts deeper values in encodeDeepValue.
func (enc *encoder) encodeValue(v *lisp.LVal, g encodeGuard) error {
	if enc.charge(g.budget) {
		if err := enc.chargeSlow(g.budget); err != nil {
			return err
		}
	}
	if v.IsNil() {
		enc.buf.WriteString("null")
		return nil
	}
	fn := encoderFuncs[v.Type]
	if fn == nil {
		return fmt.Errorf("invalid type encountered: %v", lisp.GetType(v))
	}
	g.depth++
	// The effective value-depth limit is at least 1024, so this lower bound
	// always ends the recursive pass before that limit can be reached.
	if g.depth >= encodeGuardDepth {
		return errDeepValue
	}
	return fn(enc, v, g)
}

// encodeDeepValue uses heap-backed continuations for deep or cyclic documents,
// keeping the Go stack bounded while enforcing the configured value-depth limit.
func (enc *encoder) encodeDeepValue(v *lisp.LVal, g encodeGuard) error {
	// Keep one continuation per ancestor, consuming its children in order.
	// Queuing all children and punctuation makes scratch space grow with
	// width, even for shallow documents that never need cycle tracking.
	type frame struct {
		v     *lisp.LVal
		cells []*lisp.LVal
		g     encodeGuard
		token byte
		first bool
	}
	var local [256]frame
	pending := append(local[:0], frame{v: v, g: g})
	for len(pending) > 0 {
		f := &pending[len(pending)-1]
		if enc.charge(f.g.budget) {
			if err := enc.chargeSlow(f.g.budget); err != nil {
				return err
			}
		}
		if f.token != 0 {
			if len(f.cells) == 0 {
				if f.token != ' ' { // Quotes, tags and scalar arrays have no delimiter.
					enc.buf.WriteByte(f.token)
				}
				f.g.leave(f.v)
				*f = frame{}
				pending = pending[:len(pending)-1]
				continue
			}
			if !f.first {
				enc.buf.WriteByte(',')
			}
			f.first = false
			child := f.cells[0]
			f.cells = f.cells[1:]
			if f.token == '}' {
				if err := enc.encodeMapKey(child.Cells[0]); err != nil {
					return err
				}
				enc.buf.WriteByte(':')
				child = child.Cells[1]
			}
			pending = append(pending, frame{v: child, g: f.g})
			continue
		}
		v := f.v
		if v.IsNil() {
			enc.buf.WriteString("null")
			*f = frame{}
			pending = pending[:len(pending)-1]
			continue
		}
		fn := encoderFuncs[v.Type]
		if fn == nil {
			return fmt.Errorf("invalid type encountered: %v", lisp.GetType(v))
		}
		g, err := f.g.enter(v)
		if err != nil {
			return err
		}
		f.g = g
		f.first = true
		switch v.Type {
		case lisp.LQuote, lisp.LTaggedVal:
			f.cells = v.Cells[:1]
			f.token = ' '
		case lisp.LArray:
			dims, data := v.ArrayParts()
			switch dims.Len() {
			case 0:
				f.cells = data.Cells[:1]
				f.token = ' '
			case 1:
				enc.buf.WriteByte('[')
				f.cells = data.Cells
				f.token = ']'
			default:
				return fmt.Errorf("cannot serialize array with dimensions: %v", dims)
			}
		case lisp.LSExpr:
			enc.buf.WriteByte('[')
			f.cells = v.Cells
			f.token = ']'
		case lisp.LSortMap:
			entries := v.MapEntries()
			if entries.IsError() {
				return lisp.GoError(entries)
			}
			if err := checkKeyCollisions(entries.Cells); err != nil {
				return err
			}
			enc.buf.WriteByte('{')
			f.cells = entries.Cells
			f.token = '}'
		case lisp.LInvalid, lisp.LInt, lisp.LFloat, lisp.LError, lisp.LSymbol,
			lisp.LFun, lisp.LString, lisp.LBytes, lisp.LNative,
			lisp.LMarkTerminal, lisp.LMarkTailRec, lisp.LMarkMacExpand, lisp.LTypeMax:
			if err := fn(enc, v, g); err != nil {
				return err
			}
			g.leave(v)
			*f = frame{}
			pending = pending[:len(pending)-1]
		}
	}
	return nil
}

func (enc *encoder) encodeLQuote(v *lisp.LVal, g encodeGuard) error {
	return enc.encodeValue(v.Cells[0], g)
}

func (enc *encoder) encodeArray(v *lisp.LVal, g encodeGuard) error {
	dims, data := v.ArrayParts()
	switch dims.Len() {
	case 0:
		return enc.encodeValue(data.Cells[0], g)
	case 1:
		return enc.encodeSExpr(data.Cells, g)
	default:
		return fmt.Errorf("cannot serialize array with dimensions: %v", dims)
	}
}

// mapPairPool holds the scratch slices encodeSortMap sorts a map's entries
// into.  It is a pool of its own rather than a field of encoder because the
// encoder fills its size class exactly (TestEncoderFitsItsSizeClass) and most
// documents never need the slice's header charged to them.  One slice is
// taken per map, nested maps included, so no two maps ever share one.
var mapPairPool = sync.Pool{
	New: func() any { return new([]lisp.MapPair) },
}

// getMapPairs takes a scratch slice from mapPairPool.
func getMapPairs() *[]lisp.MapPair {
	sp, ok := mapPairPool.Get().(*[]lisp.MapPair)
	if !ok {
		sp = new([]lisp.MapPair)
	}
	return sp
}

// mapPairRetentionLimit bounds the entries a scratch slice may carry back
// into mapPairPool, so one unusually wide map does not pin its slice per P.
const mapPairRetentionLimit = 1 << 12

func (enc *encoder) encodeSortMap(v *lisp.LVal, g encodeGuard) error {
	var err error
	sp := getMapPairs()
	pairs, ok := v.AppendSortedPairs((*sp)[:0])
	defer func() {
		clear(pairs) // drop value references before the slice is pooled
		if cap(pairs) <= mapPairRetentionLimit {
			*sp = pairs[:0]
			mapPairPool.Put(sp)
		}
	}()
	if !ok {
		return enc.encodeSortMapEntries(v, g)
	}
	for i := range pairs {
		if !utf8.ValidString(pairs[i].Key) {
			keys := make([]string, len(pairs))
			for j := range pairs {
				keys[j] = pairs[j].Key
			}
			if err = checkEncodedKeys(keys); err != nil {
				return err
			}
			break
		}
	}
	enc.buf.WriteByte('{')
	for i := range pairs {
		if i > 0 {
			enc.buf.WriteByte(',')
		}
		if err = enc.encodeString(pairs[i].Key); err != nil {
			return err
		}
		enc.buf.WriteByte(':')
		if err = enc.encodeValue(pairs[i].Val, g); err != nil {
			return err
		}
	}
	enc.buf.WriteByte('}')
	return nil
}

// encodeSortMapEntries encodes a map through the generic pair list: a map
// whose backing is an embedder's own Map implementation, or a stock map that
// holds an int key (which AppendSortedPairs declines).
func (enc *encoder) encodeSortMapEntries(v *lisp.LVal, g encodeGuard) error {
	var err error
	ents := v.MapEntries()
	if ents.IsError() {
		return lisp.GoError(ents)
	}
	if err = checkKeyCollisions(ents.Cells); err != nil {
		return err
	}
	enc.buf.WriteByte('{')
	for i := range ents.Cells {
		if i > 0 {
			enc.buf.WriteByte(',')
		}
		err = enc.encodeMapKey(ents.Cells[i].Cells[0])
		if err != nil {
			return err
		}
		enc.buf.WriteByte(':')
		err = enc.encodeValue(ents.Cells[i].Cells[1], g)
		if err != nil {
			return err
		}
	}
	enc.buf.WriteByte('}')
	return nil
}

// encodeMapKey writes one object member name.  A JSON name is a string, so
// an int key (#733) is written as its decimal spelling; checkIntKeyCollisions
// has already refused a map where that spelling is also a string key.
func (enc *encoder) encodeMapKey(v *lisp.LVal) error {
	switch v.Type {
	case lisp.LString, lisp.LSymbol:
		return enc.encodeString(v.Str)
	case lisp.LInt:
		return enc.encodeString(strconv.Itoa(v.Int))
	case lisp.LInvalid, lisp.LFloat, lisp.LError, lisp.LSExpr, lisp.LFun,
		lisp.LQuote, lisp.LBytes, lisp.LSortMap, lisp.LArray, lisp.LNative,
		lisp.LTaggedVal, lisp.LMarkTerminal, lisp.LMarkTailRec,
		lisp.LMarkMacExpand, lisp.LTypeMax:
		return invalidKeyTypeError(v.Type)
	}
	return invalidKeyTypeError(v.Type)
}

// checkKeyCollisions refuses a map two keys of which would be written as one
// member name.  A decoder keeps one member of each name, so writing both
// would lose an entry without an error.
func checkKeyCollisions(entries []*lisp.LVal) error {
	if err := checkIntKeyCollisions(entries); err != nil {
		return err
	}
	for _, e := range entries {
		if k := e.Cells[0]; k.Type != lisp.LInt && !utf8.ValidString(k.Str) {
			keys := make([]string, 0, len(entries))
			for _, e := range entries {
				if k := e.Cells[0]; k.Type == lisp.LString || k.Type == lisp.LSymbol {
					keys = append(keys, k.Str)
				}
			}
			return checkEncodedKeys(keys)
		}
	}
	return nil
}

// checkEncodedKeys refuses keys that differ only in bytes that are not valid
// UTF-8.  encodeString writes each such byte as U+FFFD, so "\xff" and "\xfe"
// become one name (luthersystems/elps#1082).  A single key that is not valid
// UTF-8 is still written, because programs rely on the plain dump accepting
// any string; :typed true and :canonize true refuse it.  Callers check
// validity first, so a map of valid keys does not pay for the set.
func checkEncodedKeys(keys []string) error {
	written := make(map[string]string, len(keys))
	for _, key := range keys {
		// The conversion replaces one byte at a time, as encodeString does.
		// strings.ToValidUTF8 would replace a run of bytes with one mark.
		name := string([]rune(key))
		if other, ok := written[name]; ok {
			return fmt.Errorf("map keys %q and %q are the same key %q in JSON", other, key, name)
		}
		written[name] = key
	}
	return nil
}

// checkIntKeyCollisions refuses a map an int key of which spells the same
// member name as one of its string or symbol keys: the int 1 and the string
// "1" are distinct keys in a sorted-map but would both be written as the
// member "1", and a JSON object with a duplicate name loses one of them on
// decode.  A map without int keys costs one type check per entry.
func checkIntKeyCollisions(entries []*lisp.LVal) error {
	hasInt := false
	for _, e := range entries {
		if e.Cells[0].Type == lisp.LInt {
			hasInt = true
			break
		}
	}
	if !hasInt {
		return nil
	}
	names := make(map[string]bool, len(entries))
	for _, e := range entries {
		if k := e.Cells[0]; k.Type == lisp.LString || k.Type == lisp.LSymbol {
			names[k.Str] = true
		}
	}
	for _, e := range entries {
		if k := e.Cells[0]; k.Type == lisp.LInt {
			if name := strconv.Itoa(k.Int); names[name] {
				return fmt.Errorf("map int key %d collides with string key %q", k.Int, name)
			}
		}
	}
	return nil
}

type invalidKeyTypeError lisp.LType

func (e invalidKeyTypeError) Error() string {
	return fmt.Sprintf("invalid map key type: %v", lisp.LType(e))
}

func (enc *encoder) encodeTaggedVal(v *lisp.LVal, g encodeGuard) error {
	// Eventually there may be a way for lisp objects to implement custom
	// serialization but for now tagged values just have the user-data
	// serialized directly.
	return enc.encodeValue(v.Cells[0], g)
}

func (enc *encoder) encodeLSExpr(v *lisp.LVal, g encodeGuard) error {
	return enc.encodeSExpr(v.Cells, g)
}

func (enc *encoder) encodeSExpr(cells []*lisp.LVal, g encodeGuard) error {
	var err error
	enc.buf.WriteByte('[')
	for i, v := range cells {
		if i > 0 {
			enc.buf.WriteByte(',')
		}
		err = enc.encodeValue(v, g)
		if err != nil {
			return err
		}
	}
	enc.buf.WriteByte(']')
	return nil
}

// nativeSpan records the range of the output buffer one native's bytes were
// written to.
type nativeSpan struct {
	lv         *lisp.LVal
	start, end int
}

// nativeMemo is a remembered native's bytes: a range of the output buffer,
// or owned once that range has been truncated away.
type nativeMemo struct {
	owned      []byte
	start, end int
}

func (m nativeMemo) bytes(buf []byte) []byte {
	if m.owned != nil {
		return m.owned
	}
	return buf[m.start:m.end]
}

// encodeLNative writes a native, marshalling it at most once per document
// (luthersystems/elps#802).  A second occurrence of the same native LVal --
// a value shared by two containers, or one inside a container that holds
// itself -- copies the bytes the first one wrote.  So a costly or
// side-effecting MarshalJSON runs once, and a document cannot multiply the
// work of marshalling one native by referring to it many times.
func (enc *encoder) encodeLNative(v *lisp.LVal, g encodeGuard) error {
	if enc.legacyNatives {
		return enc.encodeNativeLegacy(v.Native)
	}
	if m, ok := enc.lookupNative(v); ok {
		b := m.bytes(enc.buf.Bytes())
		if err := enc.reserve(g.budget, len(b)); err != nil {
			return err
		}
		enc.wroteNative = true
		enc.buf.Write(b)
		return nil
	}
	est, err := enc.boundNative(v.Native, g.budget)
	if err != nil {
		return err
	}
	start := enc.buf.Len()
	if err := enc.encodeNative(v.Native, est); err != nil {
		return err
	}
	enc.rememberNative(v, nativeMemo{start: start, end: enc.buf.Len()})
	return nil
}

func (enc *encoder) lookupNative(v *lisp.LVal) (nativeMemo, bool) {
	if enc.memo.lv == v {
		return nativeMemo{start: enc.memo.start, end: enc.memo.end}, true
	}
	m, ok := enc.memoMore[v]
	return m, ok
}

func (enc *encoder) rememberNative(v *lisp.LVal, m nativeMemo) {
	if enc.memo.lv == nil {
		enc.memo = nativeSpan{lv: v, start: m.start, end: m.end}
		return
	}
	if enc.memoMore == nil {
		enc.memoMore = make(map[*lisp.LVal]nativeMemo)
	}
	enc.memoMore[v] = m
}

// keepNativeMemos copies out the bytes of every remembered native written
// after mark, before the output is truncated to mark.
func (enc *encoder) keepNativeMemos(mark int) {
	buf := enc.buf.Bytes()
	for v, m := range enc.memoMore {
		if m.owned == nil && m.end > mark {
			m.owned = append([]byte{}, buf[m.start:m.end]...)
			enc.memoMore[v] = m
		}
	}
	if m := enc.memo; m.lv != nil && m.end > mark {
		enc.memo = nativeSpan{}
		if enc.memoMore == nil {
			enc.memoMore = make(map[*lisp.LVal]nativeMemo)
		}
		enc.memoMore[m.lv] = nativeMemo{owned: append([]byte{}, buf[m.start:m.end]...)}
	}
}

// encodeNative writes an embedder's Go value, which boundNative has passed.
//
// libjson writes the value itself (writeNative), so the bytes are the same
// on both JSON engines.  encoding/json writes only the values with a
// MarshalJSON method, through json.Encoder (writeMarshaler).
func (enc *encoder) encodeNative(v any, est int) error {
	if _, own := v.(*ownMessage); own {
		// A message is one MarshalJSON value, which writeNative gives to
		// encoding/json as it is.  Going there directly saves the
		// walker's encoder on every JSON-RPC response.
		return enc.encodeNativeLegacy(v)
	}
	enc.wroteNative = true
	mark := enc.buf.Len()
	if err := enc.writeNative(v, est); err != nil {
		enc.buf.Truncate(mark)
		return err
	}
	return enc.checkNative(v, mark)
}

// encodeNativeLegacy writes an embedder's Go value through encoding/json, as
// encodeLNative did before luthersystems/elps#802: no bound before
// marshalling and no memo.  It exists so FuzzNativeEncodeMatchesLegacy can
// compare encodeNative with encoding/json; nothing else calls it.
//
// It goes through json.Encoder rather than json.Marshal, and the difference is
// one whole document's worth of bytes.  Both funnel into the same pooled
// encodeState with the same options -- json.NewEncoder defaults escapeHTML to
// true, which is the setting Marshal hard-codes -- but Marshal ends with
//
//	buf := append([]byte(nil), e.Bytes()...)
//
// to hand its caller an owned slice, and this package's caller for that slice
// is enc.buf.Write.  So a native used to be copied twice: once out of the
// pooled state and once into the document.  Encoder.Write goes straight from
// the pooled state into enc.buf.
//
// It is the largest remaining byte cost when embedding a native JSON message
// in a response -- json.Marshal was 41% of BenchmarkEncodeOwnMessageMedium's bytes
// in the issue #379 item-6 profile, second only to the output buffer itself --
// because every JSON-RPC envelope embeds one `json:dump-message` native whose
// size IS the response.
//
// Two details keep the output identical.  Encode terminates each value with a
// newline, which a document has no room for, so it is truncated off; and the
// bytes are now already in enc.buf when checkLoadable runs, so a native that
// fails the check is rolled back rather than never written.  Both are
// invisible to a caller: an encode that errors discards its buffer.
func (enc *encoder) encodeNativeLegacy(v any) error {
	enc.wroteNative = true
	mark := enc.buf.Len()
	if err := json.NewEncoder(&enc.buf).Encode(v); err != nil {
		// Encode returns before writing anything when marshalling fails,
		// but the document is abandoned on this path either way.
		enc.buf.Truncate(mark)
		return nativeMarshalError(err)
	}
	enc.buf.Truncate(enc.buf.Len() - 1) // drop Encode's trailing newline
	return enc.checkNative(v, mark)
}

// checkNative refuses the bytes native v wrote from mark on when this
// package would not load them back, and removes them.
func (enc *encoder) checkNative(v any, mark int) error {
	b := enc.buf.Bytes()[mark:]
	// elps#412.  The check below asks whether bytes this package did not
	// produce can be read back.  An ownMessage is the one native for which
	// this package DID produce them, and the loadable flag says it produced
	// them under the conditions loadableBytes checks -- so the answer is
	// already known, and re-deriving it duplicates work when an application
	// embeds one in a JSON response.
	//
	// The exemption is by TYPE, and the type is unexported with unexported
	// fields, minted on one line of DumpMessageBuiltin from this package's own
	// output: there is no expression an embedder can write that puts their
	// bytes inside one, and none that flips loadable on a message that did not
	// earn it.  TestEmbedderCannotObtainTheExemption is the guard.
	//
	// Nothing else is exempt.  Narrowing to *json.RawMessage instead of to our
	// own type would be the hole described under checkLoadable.
	if m, own := v.(*ownMessage); !own || !m.loadable {
		if err := enc.checkLoadable(b); err != nil {
			enc.buf.Truncate(mark)
			return err
		}
	}
	return nil
}

// nativeMarshalError turns an error of encoding/json into this package's
// error for a native a marshal method refused.
//
// The walk has passed the native, so encoding/json can only fail in a
// MarshalJSON or MarshalText method, or on what one returned.  Its own
// message names the method and the type, and both differ between Go's JSON
// engines: the v2 engine reports a pointer type, and jsontext.Value for a
// json.RawMessage.  So the message here keeps only the method's own error
// (luthersystems/elps#928).
//
// JSON that a MarshalJSON returned and encoding/json could not parse comes
// back as a *json.SyntaxError, with the engine's text.  The v2 engine also
// reports it when the JSON is valid but nests past its limit inside the
// containers around it, where the v1 engine writes the bytes and
// checkLoadable refuses them.  errNativeMarshalerJSON is the one error for
// all of these.  A method that returns a *json.SyntaxError of its own gets
// it too, which is the price of not parsing the message.
func nativeMarshalError(err error) error {
	var me *json.MarshalerError
	if !errors.As(err, &me) {
		// No test or fuzz target reaches this.  The last native known to
		// was a struct whose tag has a format option, which the v2
		// engine refuses, and the walk refuses that now.  The engine's
		// text is the only description there is.
		return encodeUnloadableNativeError{err: fmt.Errorf("encoding/json refused it: %w", err)}
	}
	if _, ok := me.Err.(*json.SyntaxError); ok { //nolint:errorlint // the engine's own error, not one a method wrapped
		return encodeUnloadableNativeError{err: errNativeMarshalerJSON}
	}
	return encodeUnloadableNativeError{err: fmt.Errorf("a marshal method failed: %w", me.Err)}
}

// errNativeMarshalerJSON reports JSON from a MarshalJSON method that this
// package cannot write or would not load back.
var errNativeMarshalerJSON = fmt.Errorf("a marshal method returned JSON that is not valid or nests more than %d levels deep", jsonNestingLimit)

// checkLoadable refuses native bytes this package would not read back.
//
// Every other encoder here builds its own bytes from a lisp value, so it
// controls what it emits -- encodeFloat already rejects Inf and NaN for exactly
// this reason. A native is the one case where bytes reach the output without
// libjson having produced them: a json.RawMessage is a json.Marshaler that
// emits its contents verbatim, so an embedder's bytes pass straight through,
// and any other json.Marshaler reachable from the value does the same.
//
// That is elps#410. `1E1000` is syntactically valid JSON -- the grammar puts no
// bound on the exponent -- so json.Marshal is happy to pass it along, and
// json.Valid would agree. It only fails at UNMARSHAL time, where the target is
// a float64 and the value overflows. The result was a document json:dump
// wrote and json:load then rejected: not corruption, but a value that cannot
// be read back, which prevents an application from restoring its saved state.
//
// The check calls jsonDecode -- the decoder's own function -- so the two agree
// by construction rather than by a rule restated here and left to drift. One
// call settles every way a native can fail to load, none of which has to be
// enumerated here to be covered:
//
//  1. SYNTAX. json.Marshal has in fact already settled this one, since it
//     compacts every json.Marshaler's output through the same scanner
//     json.Valid uses, but nothing here depends on that being true.
//  2. NESTING within encoding/json's limit of 10000. Marshal does NOT settle
//     this: it applies the limit when it PARSES, but a plain Go value is
//     walked structurally and never parsed, so an ordinary []interface{}
//     nested 10001 deep marshals without complaint into a document Load
//     refuses. TestDumpRefusesNativeTooDeepToLoad holds that line.
//  3. NUMBERS that fit a float64, which is #410 itself.
//
// stringNums is honoured because it changes the answer: Load uses UseNumber in
// that mode, which keeps a number as text and never converts it, so `1E1000` IS
// loadable there and must not be refused. The fuzz reproduction pins
// stringNums=false for exactly that reason.
//
// # The cost, and the faster check that was measured and rejected
//
// The cost is a full decode per native encoded, and it is not small: it takes
// BenchmarkEncodeNativeLarge (a 60-element document) from 3 allocs to 1159 and
// roughly quadruples its time, because decoding into an interface{}
// materialises the whole value only to throw it away. It is charged per
// NATIVE, not per document -- a document containing no native pays nothing,
// since nothing else reaches here -- but BenchmarkEncode does contain natives
// and does pay: see the comment on that benchmark in nativebench_test.go for
// the measured figures.
//
// A hand-rolled byte scan that counted nesting and range-checked number
// literals was written against this same parity table, and it worked: it
// restored allocation parity exactly, on every arm, and cut the native-encode
// overhead from roughly +300% to about +20%. It was dropped anyway. Measured
// END TO END in the downstream platform that is libjson's only heavy user --
// interleaved, n=12, compared with benchstat -- all 20 of that platform's
// benchmark rows were statistically indistinguishable between the scan and
// this decode. Its natives are small: 177 encodes across the whole suite, mean
// 25 bytes, largest 487, not one over a kilobyte, so the difference is per-byte
// on bytes there are few of. A second JSON parser that has to agree with
// encoding/json forever, in a package whose whole bug was two notions of
// "valid JSON" drifting apart, is not worth a speedup the only consumer's own
// regression gate cannot detect. Correct by construction wins on the evidence,
// not by preference.
//
// elps#412 was the direction that actually paid, and it has shipped: on that
// platform's hot path json:dump-message wrapped libjson's OWN output, so this
// check re-validated bytes this package had produced microseconds earlier and
// structurally could not fire. encodeNative now skips it for an ownMessage the
// encoder vouched for -- 70-78% off the time and up to 99.98% off the
// allocations of an envelope carrying one. Removing the work beat making it
// faster, which is the thing to remember before reaching for a faster check:
// the remaining callers are bytes this package did NOT write, and for those
// the decode is the point.
//
// # Other designs tried and rejected, recorded so they are not retried blind
//
// Token-scanning avoids building the value, but TestCheckLoadableMatchesLoad
// showed it accepts `""` and `{` -- an unterminated container ends the scan at
// EOF with no complaint -- and encoding/json applies a nesting limit inside
// Unmarshal that a token stream never sees, so it also passed documents Load
// rejects. Worse, it was not even cheaper: Token boxes every value it yields,
// measuring 4034 allocs against the decode's 1159.
//
// A pre-filter that only decodes when the bytes could hold an out-of-range
// number does not help either: an exponent marker is just `e`, which appears in
// most strings, so the filter fires on ordinary documents.
//
// Narrowing by TYPE -- checking only a json.RawMessage or json.Number, on the
// theory that everything else is marshalled by encoding/json and so cannot
// print an out-of-range literal -- is not an optimisation but a hole. Any
// json.Marshaler emits its own bytes, math/big.Int is one in the standard
// library, and such a value can sit in a struct field, map value or slice
// element at any depth behind an interface. The property is only decidable on
// the bytes. TestDumpRefusesUnloadableNativeBeyondRawMessage holds that line.
//
// # The error it reports
//
// The decoder's message differs between Go's JSON engines, so it is not
// passed on (luthersystems/elps#928).  The bytes are valid JSON, and the
// walk has bounded the nesting of the native's own containers.  So the
// decode can fail in two ways only.  A number that does not fit a float is a
// floatRangeError, which names the literal and reads the same on both
// engines.  Anything else is JSON from a marshal method that nests too deep
// where it sits, which the v2 engine refuses to write:
// errNativeMarshalerJSON on both.
func (enc *encoder) checkLoadable(b []byte) error {
	var x any
	err := jsonDecode(b, &x, enc.stringNums)
	if err == nil {
		return nil
	}
	var rangeErr floatRangeError
	if errors.As(err, &rangeErr) {
		return encodeUnloadableNativeError{err: rangeErr}
	}
	return encodeUnloadableNativeError{err: errNativeMarshalerJSON}
}

// encodeUnloadableNativeError reports a native value this package refuses to
// encode: one the native walk refuses, one a marshal method refuses, or one
// whose JSON this package would refuse to read back.  Its text is this
// package's own, so it is the same on both of Go's JSON engines.
type encodeUnloadableNativeError struct{ err error }

func (e encodeUnloadableNativeError) Error() string {
	return fmt.Sprintf("unable to encode native value: %v", e.err)
}

func (e encodeUnloadableNativeError) Unwrap() error { return e.err }

func (enc *encoder) encodeLInt(v *lisp.LVal, _ encodeGuard) error {
	return enc.encodeInt(v.Int)
}

// encodeInt and encodeFloat format straight into the buffer's spare
// capacity, as encodeString does: 32 bytes hold any int or float text and
// its quotes, so Grow(32) means the appends below never reallocate.
func (enc *encoder) encodeInt(x int) error {
	enc.buf.Grow(32)
	b := enc.buf.AvailableBuffer()
	if enc.stringNums {
		b = append(b, '"')
		b = strconv.AppendInt(b, int64(x), 10)
		b = append(b, '"')
	} else {
		b = strconv.AppendInt(b, int64(x), 10)
	}
	enc.buf.Write(b)
	return nil
}

func (enc *encoder) encodeLFloat(v *lisp.LVal, _ encodeGuard) error {
	return enc.encodeFloat(v.Float)
}

func (enc *encoder) encodeFloat(x float64) error {
	if math.IsInf(x, 0) || math.IsNaN(x) {
		return encodeInvalidNumberError(x)
	}
	enc.buf.Grow(32)
	b := enc.buf.AvailableBuffer()
	if enc.stringNums {
		b = append(b, '"')
		b = appendJSONFloat(b, x)
		b = append(b, '"')
	} else {
		b = appendJSONFloat(b, x)
	}
	enc.buf.Write(b)
	return nil
}

// appendJSONFloat appends the canonical JSON text of x to b.
//
// "Canonical" is meant literally and is depended upon outside the encoder:
// this is the ONLY rendering of a float this package ever emits, so the decode
// side can ask whether a number literal it is looking at is already the
// canonical text of the float it parses to.  That question is what separates a
// document elps can read back unchanged from one it can only round -- see
// loadNumber in json.go.  Any caller that formatted floats separately would
// let the two sides drift, and the drift would show up as this package
// refusing to load its own output.
//
// NOTE:  adapted from floatEncoder.encode in encoding/json, simplified to only
// work with native float64 values.
// https://cs.opensource.google/go/go/+/refs/tags/go1.16.4:src/encoding/json/encode.go;l=575
func appendJSONFloat(b []byte, x float64) []byte {
	// Convert as if by ES6 number to string conversion.
	// This matches most other JSON generators.
	// See golang.org/issue/6384 and golang.org/issue/14135.
	// Like fmt %g, but the exponent cutoffs are different
	// and exponents themselves are not padded to two digits.
	abs := math.Abs(x)
	fmt := byte('f')
	// NOTE:   Because ELPS only natively supports float64 values the exponent
	// check is simpler than in encoding/json
	if abs != 0 && (abs < 1e-6 || abs >= 1e21) {
		fmt = 'e'
	}
	n := len(b)
	b = strconv.AppendFloat(b, x, fmt, -1, 64)
	if fmt == 'e' {
		// clean up e-09 to e-9
		m := len(b)
		if m-n >= 4 && b[m-4] == 'e' && b[m-3] == '-' && b[m-2] == '0' {
			b[m-2] = b[m-1]
			b = b[:m-1]
		}
	}
	return b
}

func (enc *encoder) encodeLBytes(v *lisp.LVal, g encodeGuard) error {
	if b := v.Bytes(); b != nil {
		if err := enc.reserve(g.budget, enc64.EncodedLen(len(b))+2); err != nil {
			return err
		}
	}
	return enc.encodeBytes(v.Bytes())
}

var enc64 = base64.StdEncoding

func (enc *encoder) encodeBytes(b []byte) error {
	if b == nil {
		// This is needed for backwards compatability with v1.13.0 which would
		// use encoding/json to marshal all []byte values.
		enc.buf.WriteString("null")
		return nil
	}
	n := enc64.EncodedLen(len(b))
	enc.buf.WriteByte('"')
	if n < 1024 {
		// Encoded straight into the buffer's spare capacity.  1024 is the
		// size of the internal buffer base64.NewEncoder uses.
		enc.buf.Grow(n)
		dst := enc.buf.AvailableBuffer()[:n]
		enc64.Encode(dst, b)
		enc.buf.Write(dst)
	} else {
		w := base64.NewEncoder(enc64, &enc.buf)
		for len(b) > 0 {
			// This clobbers the variable we were using for encoded-len to save
			// stack space but we don't need that anymore.
			n, _ = w.Write(b)
			b = b[n:]
		}
		_ = w.Close()
	}
	enc.buf.WriteByte('"')
	return nil
}

func (enc *encoder) encodeLSymbol(v *lisp.LVal, _ encodeGuard) error {
	if v.Str == lisp.TrueSymbol || v.Str == lisp.FalseSymbol {
		enc.buf.WriteString(v.Str)
		return nil
	}
	if v.Str == "json:null" {
		enc.buf.WriteString("null")
		return nil
	}
	return enc.encodeString(v.Str)
}

func (enc *encoder) encodeLString(v *lisp.LVal, g encodeGuard) error {
	// Escaping only grows a string, so len+2 quotes is a lower bound.
	if err := enc.reserve(g.budget, len(v.Str)+2); err != nil {
		return err
	}
	return enc.encodeString(v.Str)
}

// encodeString writes s as a plain-mode JSON string, escaped exactly as
// encoding/json's v1 engine escapes it, on both JSON engines
// (TestPlainStringBytesMatchEncodingJSON).
func (enc *encoder) encodeString(s string) error {
	enc.buf.Grow(len(s) + 2)
	enc.buf.Write(appendJSONString(enc.buf.AvailableBuffer(), s))
	return nil
}

// appendJSONString appends s to b as a JSON string.  It is the one string
// writer of both modes, so their escaping cannot drift apart.
//
// Both modes escape what encoding/json escapes: control
// characters, '"', '\\', the HTML characters <, > and &, U+2028 and U+2029,
// and write each invalid UTF-8 byte as the escape \ufffd.  That is the
// JSON v1 engine's output; the v2 engine writes a raw U+FFFD.  This writer
// keeps the v1 bytes on both engines, because substrate hashes them
// (luthersystems/elps#928, TestStringEscapingIsEngineIndependent).
//
// The five controls with short forms use \b \f \n \r \t, the rest use
// lowercase six-character escapes. Typed callers reject invalid UTF-8 before
// calling this writer. Runs of bytes needing no escape use one append.
//
// NOTE:  adapted from encodeState.string in encoding/json.
// https://cs.opensource.google/go/go/+/refs/tags/go1.22.1:src/encoding/json/encode.go;l=956
func appendJSONString[T string | []byte](b []byte, s T) []byte {
	return appendJSONStringBody(append(b, '"'), s)
}

// appendJSONStringBody is appendJSONString after the opening quote, for a
// caller that writes a prefix inside the quotes first.
func appendJSONStringBody[T string | []byte](b []byte, s T) []byte {
	const hex = "0123456789abcdef"
	start := 0
	for i := 0; i < len(s); {
		if c := s[i]; c < utf8.RuneSelf {
			if htmlSafeSet[c] {
				i++
				continue
			}
			b = append(b, s[start:i]...)
			b = append(b, '\\')
			switch c {
			case '\\', '"':
				b = append(b, c)
			case '\b':
				b = append(b, 'b')
			case '\f':
				b = append(b, 'f')
			case '\n':
				b = append(b, 'n')
			case '\r':
				b = append(b, 'r')
			case '\t':
				b = append(b, 't')
			default:
				// The other control characters and <, >
				// and &, which can lead to security holes when
				// user-controlled strings are rendered into JSON and
				// served to some browsers.
				b = append(b, 'u', '0', '0', hex[c>>4], hex[c&0xF])
			}
			i++
			start = i
			continue
		}
		// Convert at most one rune's bytes, so a []byte s is not copied
		// from i to its end for every rune.
		c, size := utf8.DecodeRuneInString(string(s[i:min(i+utf8.UTFMax, len(s))]))
		if c == utf8.RuneError && size == 1 {
			b = append(b, s[start:i]...)
			b = append(b, '\\', 'u', 'f', 'f', 'f', 'd')
			i += size
			start = i
			continue
		}
		// U+2028 is LINE SEPARATOR.
		// U+2029 is PARAGRAPH SEPARATOR.
		// They are both technically valid characters in JSON strings,
		// but don't work in JSONP, which has to be evaluated as JavaScript,
		// and can lead to security holes there. It is valid JSON to
		// escape them, so both modes do so unconditionally.
		// See http://timelessrepo.com/json-isnt-a-javascript-subset for discussion.
		if c == 0x2028 || c == 0x2029 {
			b = append(b, s[start:i]...)
			b = append(b, '\\', 'u', '2', '0', '2', hex[c&0xF])
			i += size
			start = i
			continue
		}
		i += size
	}
	b = append(b, s[start:]...)
	return append(b, '"')
}

// NOTE:  htmlSafeSet is from the json package
// htmlSafeSet holds the value true if the ASCII character with the given
// array position can be safely represented inside a JSON string, embedded
// inside of HTML <script> tags, without any additional escaping.
//
// All values are true except for the ASCII control characters (0-31), the
// double quote ("), the backslash character ("\"), HTML opening and closing
// tags ("<" and ">"), and the ampersand ("&").
var htmlSafeSet = [utf8.RuneSelf]bool{
	' ':      true,
	'!':      true,
	'"':      false,
	'#':      true,
	'$':      true,
	'%':      true,
	'&':      false,
	'\'':     true,
	'(':      true,
	')':      true,
	'*':      true,
	'+':      true,
	',':      true,
	'-':      true,
	'.':      true,
	'/':      true,
	'0':      true,
	'1':      true,
	'2':      true,
	'3':      true,
	'4':      true,
	'5':      true,
	'6':      true,
	'7':      true,
	'8':      true,
	'9':      true,
	':':      true,
	';':      true,
	'<':      false,
	'=':      true,
	'>':      false,
	'?':      true,
	'@':      true,
	'A':      true,
	'B':      true,
	'C':      true,
	'D':      true,
	'E':      true,
	'F':      true,
	'G':      true,
	'H':      true,
	'I':      true,
	'J':      true,
	'K':      true,
	'L':      true,
	'M':      true,
	'N':      true,
	'O':      true,
	'P':      true,
	'Q':      true,
	'R':      true,
	'S':      true,
	'T':      true,
	'U':      true,
	'V':      true,
	'W':      true,
	'X':      true,
	'Y':      true,
	'Z':      true,
	'[':      true,
	'\\':     false,
	']':      true,
	'^':      true,
	'_':      true,
	'`':      true,
	'a':      true,
	'b':      true,
	'c':      true,
	'd':      true,
	'e':      true,
	'f':      true,
	'g':      true,
	'h':      true,
	'i':      true,
	'j':      true,
	'k':      true,
	'l':      true,
	'm':      true,
	'n':      true,
	'o':      true,
	'p':      true,
	'q':      true,
	'r':      true,
	's':      true,
	't':      true,
	'u':      true,
	'v':      true,
	'w':      true,
	'x':      true,
	'y':      true,
	'z':      true,
	'{':      true,
	'|':      true,
	'}':      true,
	'~':      true,
	'\u007f': true,
}
