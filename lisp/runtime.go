// Copyright © 2018 The ELPS authors

package lisp

import (
	"fmt"
	"io"
	"maps"
	"math"
	"os"
	"strconv"
	"sync/atomic"
	"time"
)

// Runtime is an object underlying a family of tree of LEnv values.  It is
// responsible for holding shared environment state, generating identifiers,
// and writing debugging output to a stream (typically os.Stderr).
//
// Step Limits: Runtime supports optional instruction counting via MaxSteps.
// Context cancellation is handled per-evaluation via LEnv.evalCtx, which
// is set by the *Context methods on LEnv (e.g. EvalContext) or the
// WithContext Config option.  When neither context nor step limits are
// configured, limit checks are two nil/zero comparisons with negligible
// overhead.
//
// Concurrency: Runtime and its associated LEnv tree are NOT safe for
// concurrent use from multiple goroutines.  All calls to Eval, Load, and
// any other methods that read or mutate Runtime or LEnv state must be
// serialized by the caller.  To evaluate ELPS code concurrently, create a
// separate Runtime (and LEnv tree) per goroutine.
//
// The only thread-safe operations are GenEnvID and GenSym, which use atomic
// counters internally.  All other fields — including Registry, Package,
// Stack, conditionStack, and the LEnv Scope maps — are unprotected.
//
// Field order is layout-sensitive: pointer-bearing fields lead so the GC scan
// extent is as short as it can be (govet fieldalignment checks it). Add
// scalars below callLists.
type Runtime struct {
	Stderr                 io.Writer
	Reader                 Reader
	Library                SourceLibrary
	Profiler               Profiler
	Debugger               Debugger  // nil = disabled (zero overhead on hot path)
	LoadCache              LoadCache // nil = disabled (the load path is then byte-identical to having no hook); see lisp/loadcache.go
	Registry               *PackageRegistry
	Package                *Package
	Stack                  *CallStack
	settings               map[string]bool           // Per-VM library flags; see Setting.
	values                 map[string]any            // Per-VM value settings; see SetSettingValue.
	vmValues               *vmValueTable             // Per-VM Lisp values; see SetVMValue.
	vmCache                map[any]any               // Go values a library cached on this VM; see SetVMCache.
	symSlots               *symSlotCache             // Package lookups this VM has resolved; see lisp/symslot.go.
	conditionParents       map[string]conditionEntry // The hierarchy from DefineCondition; see conditionParentsShared.
	marks                  evalMarks                 // Trampoline marks this VM reuses; see lisp/evalmarks.go.
	conditionStack         []*LVal
	callLists              callLists     // Free call lists of this VM; see lisp/calllist.go.
	symSlotLookups         int           // Package lookups made before symSlots exists; see symSlotWarmup.
	MaxValueDepth          int           // Optional limit for iterative value walks (zero uses MaxValueDepth).
	MaxAlloc               int           // Per-operation allocation size cap (0 = use default). Not cumulative.
	MaxMacroExpansionDepth int           // Maximum macro expansion iterations (0 = use default).
	MaxEvalNesting         int           // Evaluator recursion depth cap (0 = use default, negative = disabled).
	MaxSleep               time.Duration // Hard ceiling on a single host sleep, libtime.BuiltinSleep (0 or negative = none). See MaxSleepCeiling.
	evalDepth              int           // Re-entrancy depth of top-level evaluation entry points.
	loadDepth              int           // Loads in progress (LEnv.load); see Loading.
	evalNesting            int           // Current recursion depth of LEnv.eval (the Go-stack guard).
	evalNestingSetting     int           // MaxEvalNesting used to derive evalNestingLimit.
	evalNestingLimit       int           // Cached positive cap; zero means not yet resolved.
	nativeDepth            int           // Levels of native walks in progress; see EnterNative.
	stableDepth            int           // LEnv.CallStable calls in progress; see lisp/stable.go.
	stableExpanding        int           // Macro expansions in progress inside the innermost CallStable; see builtinGensym.
	stableDataExpand       int           // macroexpand calls in progress inside the innermost CallStable; see builtinGensym.
	maxSteps               int64         // Per-evaluation step limit (0 = unlimited).
	steps                  int64         // Steps consumed by the current top-level evaluation.
	totalSteps             int64         // Steps consumed by all completed top-level evaluations.
	stepBudget             int64         // Shared step budget spanning top-level evaluations (0 = unlimited); see SetStepBudget.
	stepBudgetUsed         int64         // Steps charged against stepBudget since it was last set or reset.
	nativeWork             int64         // Units of work the current outermost native walk has done; see EnterNative.
	numenv                 atomicCounter
	numsym                 atomicCounter
	numinternal            atomicCounter // Names elps gives its own values; see GenInternalID.
	closures               atomicCounter // Closures created so far; let* reads it to learn whether an initializer could have captured its scope.
	macroExpSeq            int64         // monotonic counter for macroExpansionInfo.ID
	LegacyKeywordFormals   bool          // Accept keyword parameter names with v1.61 semantics; see WithLegacyKeywordFormals.
	loadCacheActive        bool          // Guards LoadCache re-entrancy; see (*LEnv).readCached.
	stepsOverflowed        bool          // steps saturated: the true count exceeds math.MaxInt64, so it exceeds any budget.
	stepBudgetOverflowed   bool          // stepBudgetUsed saturated; it exceeds any budget.
	valuesShared           bool          // values is a template's map: copy it before a write.
	conditionParentsShared bool          // conditionParents is a template's map: copy it before a write.
}

// Loading reports whether the program's load is in progress: whether code
// runs inside one of the Go entry points Load, LoadFile, LoadString,
// LoadLocation, LoadProgram or their Context forms.  A function called
// during the load runs inside it; one called after the load returns, such
// as a call through Eval or FunCall, does not.  The Lisp functions
// load-file, load-string and load-bytes do not start a load: the code they
// load runs in their caller's state.  So an embedder runs its program with
// Load* and each later call, such as a transaction, with Eval or FunCall.
// A template VM starts with no load in progress.
func (r *Runtime) Loading() bool {
	return r.loadDepth > 0
}

// BeginLoad starts the program's load for a tool that reads the program's
// forms itself and evaluates them one at a time with Eval, such as a REPL:
// Loading reports true until the tool calls the function BeginLoad returns.
// Unlike a Load* call, it keeps each form's own step budget and the
// package a form switches to.  An embedder must not call it around a
// transaction (luthersystems/elps#908).  Like the rest of the runtime, the
// load depth is not synchronized: call BeginLoad and the returned function
// on the goroutine that evaluates the forms, while no other goroutine runs
// a load on the runtime.  Calling the returned function again does
// nothing.
func (r *Runtime) BeginLoad() func() {
	r.loadDepth++
	ended := false
	return func() {
		if !ended {
			ended = true
			r.loadDepth--
		}
	}
}

// MaxAllocBytes returns the effective per-operation allocation size cap.
// Allocation-aware builtins check newly built buffer/sequence/map size
// against this limit independently — it is NOT a cumulative memory tracker.
// If MaxAlloc is non-positive, DefaultMaxAlloc is returned.
func (r *Runtime) MaxAllocBytes() int {
	if r.MaxAlloc > 0 {
		return r.MaxAlloc
	}
	return DefaultMaxAlloc
}

// MaxMacroExpansions returns the effective maximum macro expansion depth.
// If MaxMacroExpansionDepth is zero, DefaultMaxMacroExpansionDepth is returned.
func (r *Runtime) MaxMacroExpansions() int {
	if r.MaxMacroExpansionDepth > 0 {
		return r.MaxMacroExpansionDepth
	}
	return DefaultMaxMacroExpansionDepth
}

// MaxEvalNestingDepth returns the effective evaluator recursion-depth cap.
// Zero means "use DefaultMaxEvalNesting"; a negative value disables the check
// and is reported as zero.
func (r *Runtime) MaxEvalNestingDepth() int {
	if r.MaxEvalNesting == 0 {
		return DefaultMaxEvalNesting
	}
	if r.MaxEvalNesting < 0 {
		return 0
	}
	return r.MaxEvalNesting
}

// EvalNesting reports how deeply LEnv.eval is currently recursed into itself.
// It is zero outside of an evaluation.  See DefaultMaxEvalNesting for what the
// quantity measures and why it is bounded separately from stack height.
func (r *Runtime) EvalNesting() int {
	return r.evalNesting
}

// evalNestingExceeded reports whether the evaluator has recursed past its
// depth cap.  It runs once per LEnv.eval call -- the interpreter's hottest
// path -- so it is deliberately a couple of loads and compares against a
// counter the caller has already incremented, with no function call in the
// common case (it inlines).
func (r *Runtime) evalNestingExceeded() bool {
	// MaxEvalNesting is public: embedders, Config and template instantiation
	// can all set it directly. Also lazily initialize a zero-value Runtime.
	if r.evalNestingSetting != r.MaxEvalNesting || r.evalNestingLimit == 0 {
		r.resolveEvalNestingLimit()
	}
	return r.evalNesting > r.evalNestingLimit
}

func (r *Runtime) resolveEvalNestingLimit() {
	limit := r.MaxEvalNestingDepth()
	if limit == 0 {
		// No int-valued nesting depth can exceed this disabled cap.
		limit = int(^uint(0) >> 1)
	}
	r.evalNestingSetting = r.MaxEvalNesting
	r.evalNestingLimit = limit
}

// CheckAlloc returns a non-empty error message if n exceeds the per-operation
// allocation size cap.  This is a point-in-time check for a single operation,
// not a cumulative memory tracker.  Callers should use this before allocating
// buffers or sequences whose size is determined by user input.
func (r *Runtime) CheckAlloc(n int) string {
	maxAlloc := r.MaxAllocBytes()
	if n > maxAlloc {
		return fmt.Sprintf("allocation size %d exceeds maximum (%d)", n, maxAlloc)
	}
	return ""
}

// Steps returns the number of steps consumed by the current top-level
// evaluation — or, if no evaluation is in progress, by the most recent one.
// Each call to Eval, tail-recursion iteration, macro re-expansion, dotimes
// turn, and value-passing callback, error handler or threading step (callValueFunction)
// increments the counter by one. Counting dotimes turns matters because an empty body
// evaluates nothing and would otherwise consume no budget at all -- see
// opDoTimes, which also records the measured per-turn cost.  A native
// builtin adds to it with LEnv.ChargeSteps.  Steps are counted only while a
// step limit or an evaluation context is configured; otherwise the counter
// stays at zero.
//
// The counter is reset when a new top-level evaluation begins (see
// WithMaxSteps), so it is not a lifetime total.  Use TotalSteps for that.
func (r *Runtime) Steps() int64 {
	return r.steps
}

// TotalSteps returns the number of steps consumed over the lifetime of the
// Runtime, across every top-level evaluation.  Unlike Steps it is not reset
// when a new evaluation begins.
//
// Both counters saturate at math.MaxInt64 rather than wrapping; see
// LEnv.ChargeSteps, which can advance them by arbitrary amounts.
func (r *Runtime) TotalSteps() int64 {
	return addSteps(r.totalSteps, r.steps)
}

// ResetSteps resets the current evaluation's step counter to zero.  It does
// not affect TotalSteps.
func (r *Runtime) ResetSteps() {
	r.totalSteps = addSteps(r.totalSteps, r.steps)
	r.steps = 0
	r.stepsOverflowed = false
}

// addStepsToCurrent adds n (non-negative) to the current evaluation's step
// count.  On overflow the count saturates at math.MaxInt64 and
// stepsOverflowed records that the true count is larger, so a budget of
// exactly math.MaxInt64 is still reported as exceeded.
func (r *Runtime) addStepsToCurrent(n int64) {
	if r.stepBudget > 0 {
		if n > math.MaxInt64-r.stepBudgetUsed {
			r.stepBudgetUsed = math.MaxInt64
			r.stepBudgetOverflowed = true
		} else {
			r.stepBudgetUsed += n
		}
	}
	if n > math.MaxInt64-r.steps {
		r.steps = math.MaxInt64
		r.stepsOverflowed = true
		return
	}
	r.steps += n
}

// stepLimitExceeded reports whether the current evaluation has used more
// steps than its budget allows.
func (r *Runtime) stepLimitExceeded() bool {
	return r.maxSteps > 0 && (r.steps > r.maxSteps || r.stepsOverflowed)
}

// SetStepBudget installs a step budget shared by every top-level evaluation
// on this Runtime until it is changed or cleared, and resets its usage to
// zero.  Unlike WithMaxSteps, which bounds each top-level evaluation (Eval,
// EvalContext, Load, ...) separately and refills on the next one, the shared
// budget does not refill between evaluations: a host that runs several
// top-level evaluations for one unit of work (a transaction, a batch of
// requests) bounds their total.  n <= 0 clears the budget (unlimited, the
// default).
//
// Steps are counted exactly as for WithMaxSteps -- the evaluator's own steps
// plus every LEnv.ChargeSteps charge -- so the count for a given program is
// deterministic and identical on a cold environment and on a VM from
// Template.NewVM.  When the budget is exceeded the evaluation fails with the
// CondStepBudgetExceeded condition, and every later step or charge fails the
// same way until the budget is reset or changed.  When both limits are set
// and one step exceeds both, CondStepLimitExceeded is reported.
//
// The budget is per Runtime and is not published by NewTemplate; give a VM
// its own with VMWithStepBudget or by calling SetStepBudget on its Runtime.
func (r *Runtime) SetStepBudget(n int64) {
	if n < 0 {
		n = 0
	}
	r.stepBudget = n
	r.ResetStepBudget()
}

// ResetStepBudget zeroes the usage of the shared step budget, leaving the
// budget itself in place.  It does not affect Steps or TotalSteps.
func (r *Runtime) ResetStepBudget() {
	r.stepBudgetUsed = 0
	r.stepBudgetOverflowed = false
}

// StepBudget returns the shared step budget (0 = unlimited) and the steps
// charged against it since it was last set or reset.  Usage saturates at
// math.MaxInt64.
func (r *Runtime) StepBudget() (int64, int64) {
	return r.stepBudget, r.stepBudgetUsed
}

// stepBudgetExceeded reports whether the shared step budget is exhausted.
func (r *Runtime) stepBudgetExceeded() bool {
	return r.stepBudget > 0 && (r.stepBudgetUsed > r.stepBudget || r.stepBudgetOverflowed)
}

// addSteps adds two non-negative step counts, saturating at math.MaxInt64.
// Step counts only grow, so saturation is the one overflow behavior that
// cannot turn an exhausted budget back into an available one.
func addSteps(a, b int64) int64 {
	if b > math.MaxInt64-a {
		return math.MaxInt64
	}
	return a + b
}

// beginEval marks entry into a top-level evaluation and returns a function
// that must be deferred by the caller to mark the exit.
//
// The per-evaluation step budget (see WithMaxSteps) is reset only on the
// outermost entry, so every nested evaluation — recursive Eval calls from a
// builtin, the tail-call loops in funCall/specialOpCall, forms evaluated by
// load — shares the enclosing budget rather than silently refilling it.
func (r *Runtime) beginEval() func() {
	r.evalDepth++
	if r.evalDepth == 1 {
		r.ResetSteps()
	}
	return r.endEval
}

func (r *Runtime) endEval() {
	if r.evalDepth > 0 {
		r.evalDepth--
	}
}

// PushCondition pushes an error onto the condition stack, making it available
// to rethrow within a handler-bind handler.
func (r *Runtime) PushCondition(err *LVal) {
	r.conditionStack = append(r.conditionStack, err)
}

// PopCondition removes and returns the top condition from the stack.
func (r *Runtime) PopCondition() *LVal {
	n := len(r.conditionStack)
	if n == 0 {
		return nil
	}
	err := r.conditionStack[n-1]
	r.conditionStack = r.conditionStack[:n-1]
	return err
}

// CurrentCondition returns the condition currently being handled, or nil.
func (r *Runtime) CurrentCondition() *LVal {
	n := len(r.conditionStack)
	if n == 0 {
		return nil
	}
	return r.conditionStack[n-1]
}

// DefaultMaxAlloc is the per-operation allocation size cap (in bytes for
// strings, in elements for sequences) enforced by builtins like concat,
// append, map, zip, reverse, make-sequence, and JSON load.  Each operation
// checks its own output size independently — this is not a cumulative memory
// budget.  It prevents a single malicious or accidental call from exhausting
// memory.  Applications can override this via Runtime.MaxAlloc.
const DefaultMaxAlloc = 10 * 1024 * 1024 // 10 million (bytes or elements)

// DefaultMaxMacroExpansionDepth is the maximum number of successive macro
// expansions allowed before Eval returns an error.  This prevents infinite
// macro expansion from exhausting memory or running forever.
const DefaultMaxMacroExpansionDepth = 1000

// Default evaluation depth limits.
//
// # DefaultMaxPhysicalStackHeight — the memory guard, keep it on
//
// This bounds the number of frames physically present on the call stack. It
// protects against unbounded *non-tail* recursion exhausting the Go
// goroutine stack, which aborts the whole process with an unrecoverable
// "stack overflow" that no handler-bind can catch. Measured on linux/amd64
// with the limit disabled, ELPS non-tail recursion survives 200,000 levels
// (~678MB of Go stack) and crashes the runtime at 400,000. 25000 sits 8-16x
// below that threshold, and the margin is load-bearing: the crash point
// moves with Go's stack settings, per-frame size, and architecture. Do not
// raise it casually and do not default it off.
//
// Frames elided by tail-call optimization do not count toward it, so a
// tail-recursive loop runs at constant physical height no matter how many
// iterations it performs.
//
// It bounds FRAMES, not evaluation depth. A frame is pushed when a function is
// invoked, and LEnv.evalSExprCells deliberately evaluates a call's arguments
// BEFORE pushing anything (pushing there would corrupt the error messages and
// stack dumps produced while an argument is being evaluated). Nested arguments
// therefore recurse through the Go evaluator at physical height zero, which is
// exactly the shape this limit exists to stop and exactly the shape it cannot
// see. DefaultMaxEvalNesting covers that path; see issue #316.
//
// # DefaultMaxEvalNesting — the same memory guard, on the evaluator's own recursion
//
// This bounds how deeply LEnv.eval may recurse into itself, which is the true
// measure of Go stack consumed by the evaluator. Every nested evaluation
// passes through eval — a call's arguments, a special operator's subforms, a
// builtin re-entering via env.Eval — so a single counter incremented on entry
// and decremented on exit bounds all of them, and unlike a stack frame it
// costs no allocation and does not appear in a stack trace.
//
// Measured on linux/amd64 against the 1GB default goroutine stack:
// argument-nesting depth 700,000 completes, 800,000 aborts the process with
// "fatal error: stack overflow" (~1.4KB of Go stack per level). 100,000 sits
// 7-8x below that, matching the margin DefaultMaxPhysicalStackHeight keeps.
//
// THAT MARGIN IS POINTER-SIZE DEPENDENT. Go caps a goroutine stack at 1GB on
// 64-bit but 250MB on 32-bit (runtime/proc.go: maxstacksize). At ~1.4KB per
// level the default costs ~140MB, so the same 100,000 is a 7-8x margin on
// amd64 and roughly 1.8x on a 32-bit build -- and an embedder whose own call
// stack is already deep when it enters Eval eats into what is left. Nothing
// here is exercised on 32-bit: CI builds ubuntu-latest and windows-latest,
// both amd64. A 32-bit embedder should lower this with WithMaxEvalNesting
// rather than trust the default.
//
// It also sits comfortably above ordinary recursion. Measured with
// (defun sum (n) (if (<= n 0) 0 (+ n (sum (- n 1))))), the physical limit
// binds first for any MaxEvalNesting of 38,000 or more: that recursion costs
// ~1.5 eval levels per physical frame, so it reaches physical height 25,001
// at nesting ~38,000. Only code whose body nests expressions more than ~4
// deep per recursion level can reach 100,000 nesting before 25,000 frames --
// such code costs 4 eval levels per frame, ~2.6x what ordinary recursion
// costs, so it really is consuming that much more Go stack per frame.
//
// The two limits bound different quantities and neither implies the other.
// Deeply nested arguments raise nesting at constant height; a long chain of
// tail-position calls raises neither.
//
// Before this limit existed the only thing bounding evaluator recursion was
// rdparser.DefaultMaxParseDepth (10,000) — incidentally, because nesting had
// to be parsed before it could be evaluated. That bound was never sound: a
// recursive macro generates nesting at expansion time from an integer
// argument, so ~120 bytes of source reached the fatal overflow with every
// documented limit at its default. Parse depth is no longer load-bearing for
// stack safety.
//
// # DefaultMaxTailIterations — the runaway-loop backstop
//
// This bounds turns per contiguous tail-call sequence at a single stack
// frame. The counter resets when that call returns; another call starts a
// fresh sequence. Nested calls have their own counters. Repeated calls that
// each return below the limit can therefore do unbounded aggregate work.
// WithMaxSteps is the total-work bound across those calls within a top-level
// evaluation; it does not reset when a nested call returns.
//
// It is a backstop against a loop that never terminates, NOT a time bound.
// One million turns of a trivial O(1) body costs ~4s of interpreter
// overhead, but turns say nothing about the work done per turn: a body that
// conses a list, concatenates a string, or calls any O(n) builtin can run
// for minutes — or effectively forever — inside the same turn budget, and a
// step limit does not help either because an O(n) builtin is one step
// (unless the builtin charges its work with LEnv.ChargeSteps). To
// bound wall-clock time, pass a context with a deadline (WithContext, or the
// *Context methods on LEnv). That is the only limit here that measures time.
//
// # DefaultMaxLogicalStackHeight — off by default
//
// Logical height accumulates every frame elided by tail-call optimization,
// so it is a running total of *elided frames*, not a nesting depth and not
// an iteration count. One turn of a tail loop adds the length of the elided
// terminal chain — 2 for a trivial body, more when the body nests terminal
// forms more deeply — so the same numeric limit permits a different number
// of iterations depending on the shape of the loop. That makes it unusable
// as a default runaway-loop bound: it fails data-dependently with a message
// that reads like runaway recursion when the program is a correct constant-
// space loop. MaxTailIterations does that job in honest units instead.
//
// Logical height remains valuable as a stack-trace diagnostic, and callers
// who specifically want to bound it can opt in via
// WithMaximumLogicalStackHeight.
//
// # Bounding total work
//
// None of these limits catch a non-recursive infinite loop (a host-provided
// `while`, for example) because such a loop neither grows the stack nor
// performs tail calls. WithMaxSteps bounds the number of evaluation steps,
// which does catch that shape.
//
// None of them — including WithMaxSteps — bound elapsed time, because a
// single step may perform an arbitrary amount of work inside a builtin. A
// context deadline is the only real time bound; see WithContext and the
// *Context methods on LEnv.
//
// # Bounding total memory
//
// Runtime.MaxAlloc is PER-OPERATION, not cumulative: each builtin checks its
// own output size against it, so a program that allocates a thousand buffers
// of MaxAlloc-1 bytes passes every check. Nothing here tracks total heap. The
// incidental bound is whatever limit stops the loop doing the allocating —
// MaxTailIterations for a tail loop, MaxSteps for a stepped one — multiplied
// by MaxAlloc, which is not a memory budget in any useful sense. A host that
// must bound total memory has to do it outside the interpreter (a cgroup, a
// container limit, or Go's GOMEMLIMIT plus a watchdog); see Runtime.MaxAlloc
// and CheckAlloc.
const (
	DefaultMaxLogicalStackHeight  = 0
	DefaultMaxPhysicalStackHeight = 25000
	DefaultMaxTailIterations      = 1000000
	DefaultMaxEvalNesting         = 100000
)

// DefaultMaxSleep bounds a single (time:sleep d) that does not pass an
// explicit :max (time:sleep meaning a host-registered libtime.BuiltinSleep;
// the standard library no longer registers one, #757), and is the last of the execution limits because it bounds
// WALL CLOCK rather than work.
//
// Every other limit here counts something the interpreter does — steps,
// frames, iterations, bytes, nesting. A sleeping goroutine does none of
// them, which is why time:sleep was unbounded by all of them at once and
// "9223372036854775807ns" blocked for ~292 years (issue #314). Bounding it
// needs a wall-clock number, and there is no work-based limit that implies
// one.
//
// One hour is chosen to be far above any plausible legitimate sleep in an
// embedded interpreter — a backoff, a poll interval, a test delay are all
// orders of magnitude below it — while still refusing the 292-year shape
// immediately rather than after 292 years. A caller who genuinely wants
// longer says so with :max, which is the point: the length becomes explicit
// at the call site instead of being an accident of arithmetic.
//
// :max raises the per-call cap but CANNOT exceed Runtime.MaxSleep when the
// embedder has set one. That split is deliberate. Program source and the
// embedder are different trust domains: downstream (luthersystems/substrate)
// the program is customer-supplied phylum running as chaincode, so a cap
// that program source could raise would be decorative. DefaultMaxSleep is a
// guard against accidents, which the program may relax; Runtime.MaxSleep is
// a containment bound, which only the host may relax.
const DefaultMaxSleep = time.Hour

// MaxSleepCeiling returns the hard upper bound on a single sleep, or 0 when
// the embedder has set none.  A negative Runtime.MaxSleep disables the bound
// explicitly and is also reported as 0.
//
// This is the ceiling on what (time:sleep d :max m) may request, NOT the cap
// applied when :max is absent — that is DefaultMaxSleep. See its doc comment
// for why the two are separate.
func (r *Runtime) MaxSleepCeiling() time.Duration {
	if r.MaxSleep <= 0 {
		return 0
	}
	return r.MaxSleep
}

// StandardRuntime returns a new Runtime with an empty package registry and
// Stderr set to os.Stderr.
func StandardRuntime() *Runtime {
	rt := &Runtime{
		Registry: NewRegistry(),
		Stderr:   os.Stderr,
		Stack: &CallStack{
			MaxHeightLogical:  DefaultMaxLogicalStackHeight,
			MaxHeightPhysical: DefaultMaxPhysicalStackHeight,
			MaxTailIterations: DefaultMaxTailIterations,
		},
	}
	bindRegistryRuntime(rt)
	return rt
}

func (r *Runtime) GenEnvID() uint {
	return r.getEnvID()
}

// closuresCreated returns the number of closures the runtime has built so
// far. It only ever moves forward, so two reads that agree prove no closure
// was created between them.
func (r *Runtime) closuresCreated() uint64 {
	return r.closures.Load()
}

// GenInternalID returns the next number for naming a value elps
// or a host makes, such as a schema validator, whose name shows only in
// error text, stack traces and Go tools.
//
// It exists to keep such names off the counter gensym reads.  A program can
// read that counter back, so every internal use of it is part of what a
// program sees: building one validator fewer, or porting a macro to Go,
// used to change the gensym names of programs that never asked for one, and
// peers that must agree on output had to upgrade together.  With a counter
// of its own, an internal change moves only internal names.  That is also
// why a stable call may take a number, as it may take a lambda's: no text
// Lisp code can read shows one of elps's (see package funname).  A host that
// puts the number in a FID of its own shows it, because elps cannot know
// that FID's form.
//
// Numbers never repeat in a runtime, and a VM of a template continues from
// the template's, so names stay unique across inherited values.
func (r *Runtime) GenInternalID() uint64 {
	return uint64(r.numinternal.Add(1))
}

// GenSym returns the next genNNNNNNNN name from this runtime's counter.
//
// The counter belongs to the program, which can read it with the Lisp gensym
// builtin, so no other elps code moves it (TestOnlyGensymMovesTheCounter).
// Go macros should use NewGenSyms for their temporary bindings, and Go code
// that names a value it builds should use GenInternalID.
func (r *Runtime) GenSym() string {
	// As fmt.Sprintf("gen%08d") produced; one allocation, the final string.
	// ParseGenSym recognizes the name.
	const zeros = genSymCounterZeros
	var digits [20]byte // the full decimal range of uint64
	d := strconv.AppendUint(digits[:0], uint64(r.gensym()), 10)
	var buf [len(genSymCounterHint) + len(zeros) + len(digits)]byte
	name := append(buf[:0], genSymCounterHint...)
	if len(d) < len(zeros) {
		name = append(name, zeros[len(d):]...)
	}
	name = append(name, d...)
	return string(name)
}

func (r *Runtime) getStderr() io.Writer {
	if r.Stderr != nil {
		return r.Stderr
	}
	return os.Stderr
}

func (r *Runtime) getEnvID() uint {
	return r.numenv.Add(1)
}

func (r *Runtime) gensym() uint {
	return r.numsym.Add(1)
}

// nextMacroExpID returns the next unique macro expansion node ID.
// Only called when a debugger is attached.
func (r *Runtime) nextMacroExpID() int64 {
	r.macroExpSeq++
	return r.macroExpSeq
}

// sourceContext uses the CallStack to determine the location/name of the
// currently executing file (i.e. the file containing the function call
// `(load-file ...)` that is being evaluated).
func (r *Runtime) sourceContext() SourceContext {
	top := r.Stack.Top()
	if top != nil {
		// A frame's Source is nil when the call was constructed by Go code
		// rather than read from a source file (issue #362: constructors no
		// longer stamp a shared "<native code>" location).  Report the same
		// synthetic native location those frames historically carried so
		// SourceLibrary implementations see an unchanged context.
		src := top.Source
		if src == nil {
			loc := nativeLocation()
			src = &loc
		}
		return &sourceContext{
			name: src.File,
			loc:  src.Path,
		}
	}
	return &sourceContext{
		name: "",
		loc:  "",
	}
}

// atomicCounter wraps atomic.Uint64, which the compiler keeps 64-bit
// aligned on 32-bit platforms; a bare uint64 field used with
// atomic.AddUint64 panics there when the field lands on a 4-byte boundary.
type atomicCounter struct{ v atomic.Uint64 }

func (c *atomicCounter) Add(n uint) uint {
	return uint(c.v.Add(uint64(n)))
}

func (c *atomicCounter) Load() uint64 { return c.v.Load() }

func (c *atomicCounter) Store(n uint64) { c.v.Store(n) }

// Setting reports the value of a named per-VM library flag and whether it
// has been set. Settings are interpreter state of this Runtime: a template
// publishes the source's settings and every VM it mints starts from a
// private copy, so SetSetting in one VM is invisible to every other. They
// let a library keep Lisp-controlled modes without writing a package, which
// may be frozen (TemplateWithFrozenPackages). SettingValue holds values of
// other types under the same rules.
func (rt *Runtime) Setting(name string) (bool, bool) {
	var value bool
	var ok bool
	value, ok = rt.settings[name]
	return value, ok
}

// SetSetting sets a named per-VM library flag (see Setting).
func (rt *Runtime) SetSetting(name string, value bool) {
	if rt.settings == nil {
		rt.settings = make(map[string]bool, 1)
	}
	rt.settings[name] = value
}

// SettingValue reports the value setting called name and whether it is set.
// A byte setting returns a fresh []byte on every call. Every other value
// keeps the dynamic type it was stored with. See SetSettingValue for the
// allowed types and the template rules.
func (rt *Runtime) SettingValue(name string) (any, bool) {
	v, ok := rt.values[name]
	if bytes, isBytes := v.(settingBytes); isBytes {
		return []byte(bytes), ok
	}
	return v, ok
}

// SetSettingValue sets the value setting called name to v. Value settings
// are per-VM interpreter state, like Setting, in a separate namespace. A
// template publishes the source's value settings and every VM it mints
// starts from them. A write in one VM is seen by no other VM, by the
// template, or by the source. A cold runtime has no value settings.
//
// VMs share stored values without copying them, so v must be immutable.
// SetSettingValue accepts the payloads that template publication shares
// without a host policy: a value of a Go scalar kind (bool, string, or an
// integer, float or complex kind, named types included), or a struct value
// that embeds the repository's internal immutability marker. It also
// accepts exactly []byte and stores a private copy. Any other type,
// including nil, a pointer, and a payload that only TemplateWithNativePolicy
// admits, returns an error and changes nothing.
//
// A VM reads the template's value map until its first write copies it, so
// Template.NewVM does no per-VM work for value settings.
func (rt *Runtime) SetSettingValue(name string, v any) error {
	if bytes, ok := v.([]byte); ok {
		v = settingBytes(bytes)
	} else if !templateSharesNative(v) {
		return fmt.Errorf("runtime setting %q: value of type %T cannot be shared between VMs", name, v)
	}
	if rt.valuesShared {
		rt.values = maps.Clone(rt.values)
		rt.valuesShared = false
	}
	if rt.values == nil {
		rt.values = make(map[string]any, 1)
	}
	rt.values[name] = v
	return nil
}

// DeleteSettingValue removes the value setting called name. Removing an
// unset name does nothing. A delete in one VM is seen by no other VM, by
// the template, or by the source.
func (rt *Runtime) DeleteSettingValue(name string) {
	if _, ok := rt.values[name]; !ok {
		return
	}
	if rt.valuesShared {
		rt.values = maps.Clone(rt.values)
		rt.valuesShared = false
	}
	delete(rt.values, name)
}

// settingBytes stores a private byte copy as an immutable string.
type settingBytes string
