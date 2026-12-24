// Copyright © 2026 The ELPS authors

//go:build elpscheck

package lisp

import (
	"fmt"
	"runtime"
	"sync"
	"sync/atomic"
	"weak"
)

// Runtime ownership checking — the dynamic half of hermetic sealing.
//
// The Runtime doc comment promises "to evaluate ELPS code concurrently,
// create a separate Runtime (and LEnv tree) per goroutine".  That promise
// is only as good as the isolation between runtimes, and issues #362/#363
// showed the isolation is not airtight: package-level tables hand the same
// *LVal to every runtime in the process, and nothing watches for a value
// leaking from one runtime into another.  This file watches.
//
// # How it works
//
// A process-wide side table maps weak value identities to the weak identity
// of the Runtime that first used them.
// Constructors cannot populate it — SharedInt(1) has no idea which runtime it is
// destined for — so the table is populated lazily: THE FIRST TOUCH ADOPTS.
// The first instrumented sighting of a value (LEnv.Put, LEnv.PutGlobal, or
// entry to the eval hot path) claims it for that sighting's Runtime.  Every
// later sighting asserts the same Runtime and panics on a mismatch, naming
// both runtimes and the value.  A found bug should be loud in checked
// builds: the panic deliberately punches through env.eval's recover() (see
// rethrowOwnershipViolation) so it cannot be laundered into an LError that
// a test — or ignore-errors — quietly absorbs.
//
// # What this does NOT catch
//
//   - It is SHALLOW.  Only the *LVal that passes through an instrumented
//     point is adopted — its Cells are not walked (walking would turn the
//     O(1) eval entry into O(tree) and the suite into a space heater).  A
//     shared value that only ever rides INSIDE another value is invisible.
//     That is not hypothetical: the shared builtin formals of issue #363
//     live in fun.Cells[0] and never surface at Put or eval — builtins have
//     no lexical env, so bind() routes their arguments through the
//     builtinArgs append path and never Puts a formal symbol.  The formals
//     sharing is documented, filed, and covered by the static rule
//     (cmd/elpsvet) and by sealing: definition-table formals are sealed at
//     construction and shared under the seal's write protection (see
//     registrationFormals in env.go); this checker covers the values that
//     actually flow.
//   - It only sees the instrumented points.  A value that crosses runtimes
//     purely through direct field reads (e.g. libschema's validator marker
//     cell, read straight out of a validator's cells) never hits Put or eval
//     and is not checked.  Again: cmd/elpsvet flags the producer pattern statically.
//   - Adoption order is first-touch, so a value CREATED for runtime B but
//     touched first by runtime A is blamed backwards.  The panic reports
//     both runtimes; which one is the rightful owner is for the reader to
//     decide.
//
// # Allowlist
//
// Two entries, and this file's own rule applies to both: an exemption is
// either a real bug or a deliberate design, and a deliberate design gets
// documented HERE with the reasoning.
//
//  1. The three singletons (Nil()/Bool(true)/Bool(false)).  Shared by
//     design, immutable by decree, guarded by checkSingleton.
//
//  2. SEALED nodes (LVal.sealed - lisp/seal.go), arrived at independently
//     three times - for issue #372, for #379 item 2 and for #380 - and a
//     deliberate design rather than a bug.  Worth spelling out, because
//     without it the checker forbade the exact topology the seal exists to
//     make safe.
//
//     The seal's contract, stated on the field itself in lisp/lisp.go, is
//     that a sealed node "may be shared by every environment that evaluates
//     the same parse - substrate's parse cache shares one tree
//     process-wide".  Sharing a parse ACROSS RUNTIMES is not an accident to
//     be caught; it is the point of sealing, and it is what
//     substrate#375/#378 does in production.  Before this exemption,
//     evaluating one lisp.Program in two Runtimes under `-tags elpscheck`
//     panicked on the first shared AST node — so an embedder running the
//     supported parse-cache topology could not use checked mode at all, and
//     the two halves of the #372 verification tooling contradicted each
//     other: the mode that hosts the sealed-AST inspector rejected the
//     topology the seal exists to sanction.  What the exemption permits is
//     therefore narrow and stated positively — a node that is sealed, and
//     only while it stays sealed, may be reached by more than one Runtime.
//
//     SANCTIONED SHARING TOPOLOGIES, which is what the exemption is sized
//     to.  Each was arrived at independently, which is itself the argument
//     that this is a design and not a bug:
//
//     - substrate's warm parse cache hands one sealed tree to many runtimes
//     (substrate#375/#378).
//     - elpstest.RunBenchmark shares the sealed program across its
//     per-iteration runtimes (#379 item 2, #387).
//     - Template.NewVM shares every sealed node between a template environment
//     and its forks (#380, this branch).
//     - Runtime.LoadCache serves one sealed per-file parse to every
//     environment that load-files it (#368) — substrate's warm parse cache
//     again, moved inside the module that owns the AST type so the alias
//     can be established by construction instead of by convention.  It
//     needs no exemption of its own: newCachedSource admits through
//     newProgram, so a cache entry is sealed throughout and is already
//     inside this one (lisp/loadcache_elpscheck_test.go drives both
//     directions).
//
//     Found by lisp.FuzzSharedProgramMultiEnv (#389), whose whole subject is
//     the first of those.  The exemption itself lives on
//     claude/exp-seal-tooling, where sealing is introduced and where the
//     contradiction it resolves is created; the branches named above are
//     where it was discovered and where the topologies are added, not where
//     it belongs.
//
//     What licenses the exemption is that a sealed node's cross-runtime
//     safety does not rest on ownership at all: sealed bytes never change
//     after parse, and three independent mechanisms enforce that.  Every
//     kernel mutation site copies before writing and the evaluator's
//     metadata writes (stampMacroExpansion, SetSource) skip sealed nodes
//     (lisp/seal.go); the fingerprint oracle re-checks every sealed parse
//     in checked builds (lisp/sealfp.go, VerifySealedASTs), so a hole in
//     that protection is a test failure rather than a silently-trusted
//     exemption; and the -race seal watchdog covers the concurrent case.
//     The layers are laid out together in docs/internals/sealed-ast.md section 3.
//     Immutability, not per-runtime confinement, is what protects a sealed
//     node — the same reasoning that exempts the singletons.
//
//     Ownership remains the right question for MUTABLE runtime storage,
//     and that stays fully checked: a value becomes unsealed the moment it
//     becomes runtime storage (Copy and detach clear the flag on fresh
//     storage), so crossing runtimes with one of those still trips the
//     gate.  The rule this checker enforces therefore keeps its spirit -
//     no MUTABLE value may be used by two Runtimes - and sealing is what
//     makes "not mutable" provable.  TestOwnershipCheck_SealedNodesExempt
//     (Put path, plus TestOwnershipCheck_CopyOfSealedIsChecked for the
//     Copy boundary) and TestOwnershipCheck_SealedASTExempt (eval path)
//     pin both directions.
//
//  3. CLOSURE-FREE BUILTIN FUNCTION VALUES (LFun, Builtin() != nil, no
//     captured environment) — added for issue #364, and again a deliberate
//     design rather than a bug.
//
//     libschema.NewValidator's doc comment states the topology outright:
//     "the returned value may be bound into ANY number of lisp.LEnv /
//     lisp.Runtime pairs, including concurrently.  That is the natural
//     reading of an extension point -- build the constraint set once at
//     process start, install it into every environment you create."  That is
//     shipped, guaranteed API, and libschema is not special: it is the shape
//     every Go embedder's extension point has.  Without this entry, checked
//     mode rejected the documented usage of an exported constructor, which is
//     the same failure mode entry 2 records — the verification tooling
//     forbidding a topology the library exists to sanction.
//
//     What licenses it is that such a value has no mutable state to race on,
//     and the argument is the file's own, applied positively rather than as a
//     limitation.  A closure-free builtin's funData is fixed at construction
//     (fid, package, the Go func, no *LEnv), and evaluation never writes its
//     Cells: bind() routes a builtin's arguments through the builtinArgs
//     append path and never Puts a formal symbol — which is exactly why the
//     "What this does NOT catch" section above says the shared formals of
//     issue #363 never surface at Put or eval.  The formals themselves are
//     sealed (sealDefaultFormals, the libutil constructors) or privately
//     copied (formalsCopier, issue #513), and NewValidator additionally
//     capacity-clamps the cell slice so no append through a view can
//     overwrite the credential.
//
//     The exemption is narrow in the one direction that matters: a function
//     that CAPTURED an environment is not exempt.  A closure's *LEnv is
//     mutable per-runtime state and is the deepest aliasing channel there is,
//     so an ELPS lambda crossing runtimes still trips the gate, and so does
//     a Go-built function value that closed over one. Explicit builtin capture
//     graphs are also mutable VM state, so newCapturedBuiltin is not exempt,
//     unless freezeCaptures found that no capture can change: a template
//     shares such a value on purpose.
//     TestOwnershipCheck_ClosureFreeBuiltinExempt pins both directions.
//
// Values whose Source is the shared native location need NO exemption —
// the Location is shared (#362) but the LVals carrying it are per-value.
// Nothing else is exempt.  If the suite finds a new cross-runtime flow,
// do not add an exemption reflexively: it is either a real bug (fix it,
// or file it like #363) or a deliberate design (document it HERE, with
// the reasoning, so the next reader knows which it was).
//
// # Declared affinity
//
// A second, narrower rule rides on this file's machinery: a native payload
// may DECLARE which Runtime it belongs to (RuntimeBound,
// lisp/runtime_bound.go), and checkNativeAffinity asserts the declaration.
// No adoption table is involved and no allowlist entry can apply, because
// there is nothing to infer and nothing to sanction — the payload carries
// its own truth, and a payload that answers nil is simply unchecked.  It is
// the type-level replacement for an embedder's load-time probe over the
// natives a loaded environment happens to hold (issue #546).
//
// The rule is enforced at the same instrumented points as ownership, and is
// therefore shallow in the same way: checkOwnership examines the payload of
// an LNative value crossing Put/PutGlobal/eval and never the payloads of
// natives riding inside its Cells. Template publication admits only immutable
// native payloads. At instantiation, every admitted native is checked against
// the fresh Runtime, including natives nested in containers. A violation raises the
// same ownershipViolation panic value as the ownership rule, for the same
// reason: an affinity bug found in a checked build must stop the test, not
// become a catchable LError.
//
// # Memory
//
// Both keys (LVal, funData, or MapData) and Runtime owners are weak pointers.
// Neither the table nor its cleanup bookkeeping keeps values, environments,
// runtimes, or their embedder context alive. Weak identities survive collection
// without confusing a new allocation at a reused address with an old value.
// One runtime.AddCleanup per adopting Runtime removes its entries and its side
// record after collection; the record holds only weak keys, never the Runtime.
// Cleanup is asynchronous and deletes only the entries whose VALUE is dead.
// An entry whose value outlived its owner (an embedder retained it) is kept:
// its weak owner handle is a tombstone that equals no live Runtime's handle
// and references nothing, so a later use by any other Runtime still panics,
// naming the owner as <collected>.  Collecting a Runtime never launders the
// values it adopted.  Those tombstones go on an orphan list that every
// Runtime cleanup sweeps, deleting each once its value dies.
//
// Weak handles and table/list storage still cost memory. Dead values owned by
// a LIVE Runtime keep that metadata until the Runtime dies or the table resets;
// there is deliberately no cleanup per value. As a backstop, after
// ownershipTableMaxEntries adoptions the table and old per-runtime key lists
// are dropped. A reset forgets every prior adoption, so a violation that
// straddles a reset is missed. The side record and its single cleanup persist
// until their Runtime dies, including across resets.
//
// Cost: weak identity creation and one sync.Map LoadOrStore per eval step
// and two per Put, plus a side-map lookup and locked append on first adoption
// in checked builds — the tagged suite runs several times slower than untagged
// (see the ownership-tag experiment report for measured numbers). Only enabled
// under the `elpscheck` build tag; release builds compile all of this out
// (no LVal field was added — the fieldalignment layout guard is untouched).
var ownershipTable ownershipState

// ownershipTableMaxEntries bounds table growth: after this many adoptions
// the table is dropped and restarted empty (see the Memory section above).
// 4M entries ≈ a few hundred MB of sync.Map overhead at worst — large
// enough that unit tests never reset, small enough that a fuzz worker
// stays bounded.
const ownershipTableMaxEntries = 4 << 20

type ownershipState struct {
	m     atomic.Pointer[sync.Map] // weak value identity → weak.Pointer[Runtime]
	count atomic.Int64             // adoptions since the last reset
}

// This map and cleanup arguments must never strongly reference a Runtime,
// even indirectly through a value or captured environment.
var ownershipRuntimes sync.Map // weak.Pointer[Runtime] → *ownershipAdoptions

type ownershipAdoptions struct {
	table *sync.Map
	keys  []any
	mu    sync.Mutex
}

func init() {
	ownershipTable.m.Store(new(sync.Map))
}

// ownershipViolation is the panic value raised on a cross-runtime sighting.
// A distinct type — not a string, not an error — so rethrowOwnershipViolation
// can recognize it inside env.eval's recover() and re-panic instead of
// converting it into a catchable LError.
type ownershipViolation struct {
	msg string
}

func (v ownershipViolation) String() string { return v.msg }

// checkOwnership records rt as the owner of v on first sighting and panics
// if v was previously sighted under a different Runtime.  It is called from
// LEnv.Put, LEnv.PutGlobal, and env.eval — see the file comment for why
// those three points and what they miss.
func checkOwnership(rt *Runtime, v *LVal) {
	// v.sealed && sealableNodeType(v.Type): see allowlist entry 2 in the file
	// comment.  A sealed node is shared across runtimes BY DESIGN (that is what
	// a parse cache is), and its safety is carried by the seal's own three
	// checkers rather than by ownership.  The exemption is the CONJUNCTION, not
	// the flag alone: the sealed flag is one byte an untrusted Reader can set
	// on any node, and the seal's immutability guarantees only cover the types
	// SealAST actually marks.  A node whose flag is set but whose type is
	// mutable/reference (an LFun closure laundered into a cache entry, whose
	// captured *LEnv the seal never freezes) is NOT exempt, so it still trips
	// the gate when it crosses runtimes.  The admission side keys off the same
	// conjunction (firstUnsealed, lisp/program.go).
	if v == nil || rt == nil || isSingleton(v) || (v.sealed && sealableNodeType(v.Type)) {
		return
	}
	// Declared affinity (see the section of that name above).  Type-gated on
	// the LVal so the interface assertion is only ever paid by real native
	// handles — an LFun's *funData and the kernel's own internal payloads
	// (*MapData, *CallStack, *[]byte) never reach it.
	if v.Type == LNative {
		checkNativeAffinity(rt, v.Native)
	}
	// See allowlist entry 3.  A builtin that captured no environment holds no
	// mutable per-runtime state, and evaluation never writes it.
	if isClosureFreeBuiltin(v) {
		return
	}
	// Weak handles alone do not keep these alive until bookkeeping finishes.
	defer runtime.KeepAlive(rt)
	defer runtime.KeepAlive(v)
	m := ownershipTable.m.Load()
	key := ownershipKey(v)
	wrt := weak.Make(rt)
	owner, loaded := m.LoadOrStore(key, wrt)
	if !loaded {
		recordOwnershipAdoption(rt, wrt, m, key)
		if ownershipTable.count.Add(1) >= ownershipTableMaxEntries {
			resetOwnershipTable()
		}
		return
	}
	ownerRT, ok := owner.(weak.Pointer[Runtime])
	if !ok {
		panic("elpscheck: ownership table entry is not a weak runtime pointer")
	}
	if ownerRT == wrt {
		return
	}
	panic(ownershipViolation{msg: ownershipViolationMessage(ownerRT.Value(), rt, v)})
}

// adoptionsOf returns the *ownershipAdoptions stored in ownershipRuntimes.
func adoptionsOf(entry any) *ownershipAdoptions {
	adoptions, ok := entry.(*ownershipAdoptions)
	if !ok {
		panic("elpscheck: ownershipRuntimes entry is not *ownershipAdoptions")
	}
	return adoptions
}

func recordOwnershipAdoption(rt *Runtime, owner weak.Pointer[Runtime], table *sync.Map, key any) {
	entry, ok := ownershipRuntimes.Load(owner)
	if !ok {
		var loaded bool
		entry, loaded = ownershipRuntimes.LoadOrStore(owner, new(ownershipAdoptions))
		if !loaded {
			runtime.AddCleanup(rt, cleanupOwnership, owner)
		}
	}
	adoptions := adoptionsOf(entry)
	adoptions.mu.Lock()
	defer adoptions.mu.Unlock()
	// A concurrent reset may have already discarded this insertion. Do not
	// resurrect an old table or its list after the reset has swept it.
	if table != ownershipTable.m.Load() {
		return
	}
	if adoptions.table != table {
		adoptions.table = table
		adoptions.keys = nil
	}
	adoptions.keys = append(adoptions.keys, key)
}

func cleanupOwnership(owner weak.Pointer[Runtime]) {
	entry, ok := ownershipRuntimes.LoadAndDelete(owner)
	if !ok {
		return
	}
	adoptions := adoptionsOf(entry)
	adoptions.mu.Lock()
	defer adoptions.mu.Unlock()
	table := ownershipTable.m.Load()
	if adoptions.table != table {
		return // a reset already discarded these adoptions
	}
	var live []any
	for _, key := range adoptions.keys {
		if ownershipKeyLive(key) {
			// The value outlived its owner.  Keep the entry: the stored owner
			// handle is now a tombstone that no live Runtime's handle equals
			// and that references nothing, so a later adoption by any other
			// Runtime still panics (naming the owner as <collected>).
			live = append(live, key)
			continue
		}
		// A reset may have let another Runtime adopt this same value. Its
		// ownership must survive a delayed cleanup of the previous owner.
		table.CompareAndDelete(key, owner)
	}
	adoptions.keys = nil
	if len(live) > 0 {
		ownershipOrphans.mu.Lock()
		if ownershipOrphans.table != table {
			ownershipOrphans.table = table
			ownershipOrphans.entries = nil
		}
		for _, key := range live {
			ownershipOrphans.entries = append(ownershipOrphans.entries, ownershipOrphan{key: key, owner: owner})
		}
		ownershipOrphans.mu.Unlock()
	}
	sweepOwnershipOrphans()
}

// ownershipOrphans holds the table entries whose owner Runtime was collected
// while the value itself was still live.  Those entries are tombstones and
// must stay until the value dies; sweepOwnershipOrphans removes them then, so
// the table does not accumulate entries for dead values of dead Runtimes.
//
//elpsvet:allow weak.Pointer[Runtime] only type-tags *LVal via a zero-length array; nothing is strongly held
var ownershipOrphans struct {
	table   *sync.Map
	entries []ownershipOrphan
	mu      sync.Mutex
}

type ownershipOrphan struct {
	key   any
	owner weak.Pointer[Runtime]
}

// sweepOwnershipOrphans deletes tombstone entries whose value has been
// collected.  It runs from every Runtime cleanup, so it is amortized over
// Runtime lifetimes rather than paid per adoption.
func sweepOwnershipOrphans() {
	ownershipOrphans.mu.Lock()
	defer ownershipOrphans.mu.Unlock()
	table := ownershipTable.m.Load()
	if ownershipOrphans.table != table {
		ownershipOrphans.table = nil
		ownershipOrphans.entries = nil
		return
	}
	kept := ownershipOrphans.entries[:0]
	for _, o := range ownershipOrphans.entries {
		if ownershipKeyLive(o.key) {
			kept = append(kept, o)
			continue
		}
		table.CompareAndDelete(o.key, o.owner)
	}
	clear(ownershipOrphans.entries[len(kept):])
	ownershipOrphans.entries = kept
}

func ownershipOrphanCount() int {
	ownershipOrphans.mu.Lock()
	defer ownershipOrphans.mu.Unlock()
	return len(ownershipOrphans.entries)
}

// ownershipKeyLive reports whether the object behind an ownershipKey result
// is still reachable.
func ownershipKeyLive(key any) bool {
	switch k := key.(type) {
	case weak.Pointer[LVal]:
		return k.Value() != nil
	case weak.Pointer[funData]:
		return k.Value() != nil
	case weak.Pointer[MapData]:
		return k.Value() != nil
	default:
		return false
	}
}

// ownershipKey returns the identity checkOwnership tracks for v.
//
// For most types that is a weak pointer to the *LVal itself. Two use weak
// pointers to their SHARED STORAGE instead, because a distinct header is not a
// distinct value: an LFun's *funData carries the whole function (the Go
// builtin or the captured *LEnv), and an LSortMap's *MapData carries the
// whole map, while the header around either can be duplicated freely.  Two
// duplicators ship: LEnv.Get returns a FunRef header copy on the
// unqualified-symbol path, and stampMacroExpansion stamps a value it splices
// into an expansion by giving it a private header rather than writing the
// binding's own.
//
// Keying on the header would therefore let a closure reach a second Runtime
// through a copy without the table ever seeing one key twice -- the checker
// would report clean on exactly the cross-runtime flow it exists to catch --
// and would additionally add a table entry per copy, one per macro expansion.
// Keying on the storage makes the identity survive the header copy, which is
// what "the same function" means.
//
// LNative is deliberately NOT keyed on its payload.  A payload is an
// arbitrary embedder value: it need not be a pointer and need not be
// comparable, and a sync.Map key that is not comparable panics.  Native
// payloads carry a stronger rule of their own anyway -- declared affinity
// (checkNativeAffinity), enforced at use time here and at fork time in
// templatePlan.instantiate.
//
// A malformed value (an LFun or LSortMap whose Native is not the expected
// payload, or is nil) falls back to the header, for isClosureFreeBuiltin's
// reason: a value that has not answered what its storage is gets the
// stricter treatment, not an exemption.
func ownershipKey(v *LVal) any {
	switch v.Type {
	case LFun:
		if fd, ok := v.Native.(*funData); ok && fd != nil {
			return weak.Make(fd)
		}
	case LSortMap:
		if md, ok := v.Native.(*MapData); ok && md != nil {
			return weak.Make(md)
		}
	case LInvalid, LInt, LFloat, LError, LSymbol, LSExpr, LQuote, LString,
		LBytes, LArray, LNative, LTaggedVal,
		LMarkTerminal, LMarkTailRec, LMarkMacExpand, LTypeMax:
		// These types use the header as the value's identity.
	}
	return weak.Make(v)
}

// checkNativeAffinity asserts a native payload's DECLARED runtime binding:
// a payload implementing RuntimeBound (lisp/runtime_bound.go) may only be
// used by the Runtime it names.  A payload that does not implement the
// interface, or that reports nil (unbound), is unchecked — declaring is
// opt-in and nil is the sanctioned "not bound to anything yet" answer.
//
// It is called from checkOwnership for LNative values (use time) and from
// templatePlan.instantiate for every payload a fork resolves (fork time).  The panic
// value is deliberately ownershipViolation, the same type the ownership
// rule raises, so rethrowOwnershipViolation keeps it a hard panic through
// env.eval's recover(): an affinity bug in a checked build must stop the
// test, not be laundered into an LError that ignore-errors absorbs.
func checkNativeAffinity(rt *Runtime, payload any) {
	b, ok := payload.(RuntimeBound)
	if !ok {
		return
	}
	bound := b.BoundRuntime()
	if bound == nil || bound == rt {
		return
	}
	panic(ownershipViolation{msg: affinityViolationMessage(bound, rt, payload)})
}

// checkDetachedNativeUnbound asserts that a clone minted for a strict
// detach carries no runtime binding.  detach is the sanctioned way to move
// a value BETWEEN Runtimes, and CloneNative has no way to know the
// destination, so unbound is the only answer a detached clone can give:
// one still bound anywhere — most likely to the source, the exact tether
// the transfer exists to sever — is the same bug class the fork-time check
// catches, surfacing at the one other point where the kernel manufactures
// a cross-runtime clone.  Without this, a binding-retaining clone rides
// into the destination inside a container, below what the shallow use-time
// check can see.  The panic value is ownershipViolation for the usual
// reason: hard panic, never a catchable LError.
func checkDetachedNativeUnbound(payload any) {
	b, ok := payload.(RuntimeBound)
	if !ok {
		return
	}
	bound := b.BoundRuntime()
	if bound == nil {
		return
	}
	panic(ownershipViolation{msg: fmt.Sprintf(
		"native affinity violation: detached clone retains a runtime binding\n"+
			"  payload type: %T\n"+
			"  bound runtime: %p (package %s)\n"+
			"a clone produced for detach must be unbound - CloneNative cannot know the"+
			" destination runtime; see lisp/runtime_bound.go",
		payload, bound, runtimePackageName(bound))})
}

// rethrowOwnershipViolation re-panics on checked ownership or seal violations.
// Recovery boundaries call it first so a failed invariant stays a hard panic
// instead of becoming a CondInternalPanic LError. A checked-build failure must
// stop the test, not decorate its output; arbitrary host panic text is not one.
func rethrowOwnershipViolation(r any) {
	switch v := r.(type) {
	case ownershipViolation, sealViolation:
		panic(v)
	}
}

// ResetOwnershipTable drops every recorded adoption, as the checker does
// itself when the table reaches ownershipTableMaxEntries adoptions.  The
// table holds only weak pointers, but its entries and the sync.Map storage
// they use stay until a reset (see the Memory section above).  A
// long-running checked host, such as a test harness that runs many VMs in
// turn, calls it when no VM it started earlier is in use, to bound that
// memory well below the automatic reset.  A reset opens a detection gap: a
// value shared between a VM from before the reset and one from after it goes
// unreported.  It is a no-op in production builds.
func ResetOwnershipTable() { resetOwnershipTable() }

// resetOwnershipTable drops every recorded adoption and starts the table
// empty. Called automatically when the table exceeds its size bound.
// Every reset opens a detection gap — see the Memory section above.
func resetOwnershipTable() {
	ownershipTable.m.Store(new(sync.Map))
	ownershipTable.count.Store(0)
	// Keep the one cleanup registration per Runtime, but discard metadata
	// from old tables too. Locking and checking the CURRENT table protects
	// new adoptions even if another reset or adoption races with this sweep.
	ownershipRuntimes.Range(func(_, entry any) bool {
		adoptions := adoptionsOf(entry)
		adoptions.mu.Lock()
		if adoptions.table != ownershipTable.m.Load() {
			adoptions.table = nil
			adoptions.keys = nil
		}
		adoptions.mu.Unlock()
		return true
	})
}

// ownershipViolationMessage renders the panic message: both runtime
// identities and the value's type/str/source.  It deliberately avoids
// LVal.String() — rendering an arbitrary (possibly cyclic or corrupted)
// value inside a panic path is how one panic becomes two.
func ownershipViolationMessage(owner, second *Runtime, v *LVal) string {
	str := v.Str
	if len(str) > 64 {
		str = str[:64] + "..."
	}
	loc := "<nil>"
	if src, ok := v.Source(); ok {
		loc = src.String()
	}
	ownerIdentity := "<collected>"
	if owner != nil {
		ownerIdentity = fmt.Sprintf("%p (package %s)", owner, runtimePackageName(owner))
	}
	return fmt.Sprintf("ownership violation: LVal used by two Runtimes\n"+
		"  value: %p type=%s str=%q cells=%d source=%s\n"+
		"  owner runtime:  %s\n"+
		"  second runtime: %p (package %s)\n"+
		"an LVal must be used by at most one Runtime; see lisp/ownership_check_elpscheck.go",
		v, v.Type, str, len(v.Cells), loc,
		ownerIdentity,
		second, runtimePackageName(second))
}

// affinityViolationMessage renders the panic message for a declared-affinity
// violation: the payload's Go type and both runtime identities.  It
// deliberately renders the payload with %T alone, for the same reason
// ownershipViolationMessage avoids LVal.String() — rendering an arbitrary
// embedder value inside a panic path is how one panic becomes two.  Even %p
// is out: on a value-type payload fmt falls back to %!p(type=value), which
// formats the value and so calls straight into an embedder String method.
func affinityViolationMessage(bound, using *Runtime, payload any) string {
	return fmt.Sprintf("native affinity violation: payload used by a foreign Runtime\n"+
		"  payload type: %T\n"+
		"  bound runtime: %p (package %s)\n"+
		"  using runtime: %p (package %s)\n"+
		"a RuntimeBound native payload may only be used by the Runtime it declares;"+
		" see lisp/runtime_bound.go",
		payload,
		bound, runtimePackageName(bound),
		using, runtimePackageName(using))
}

func runtimePackageName(rt *Runtime) string {
	if rt == nil || rt.Package == nil {
		return "<nil>"
	}
	return rt.Package.Name
}

// isClosureFreeBuiltin reports whether v is a function value backed by a Go
// builtin that captured no lexical environment or explicit value graph — see
// allowlist entry 3 in the file comment for why such a value is exempt from
// ownership checking, and for
// why the captured-environment half of the test is the load-bearing one.
func isClosureFreeBuiltin(v *LVal) bool {
	if v.Type != LFun {
		return false
	}
	fd, ok := v.Native.(*funData)
	// A malformed or payload-less LFun is NOT exempted: the question is
	// whether this value provably has no mutable state, and an LFun whose
	// Native is not a *funData has not answered it.
	return ok && fd != nil && fd.builtin != nil && fd.env == nil && (fd.captures == nil || fd.captures.frozen)
}
