// Copyright © 2026 The ELPS authors

package lisp

import "github.com/luthersystems/elps/parser/token"

// Test-only bridges to the unexported detach machinery (lisp/detach.go).
// detach has no production consumers and stays unexported until a real
// embedder consumer materializes; the external test battery in package
// lisp_test keeps exercising the full contract through these functions,
// which exist only in test builds.

// Detach exposes (*LVal).detach to package lisp_test.
func Detach(v *LVal) (*LVal, error) { return v.detach() }

// DeepCopy exposes (*LVal).deepCopy -- the within-env walk behind the
// `copy` builtin (lisp/copy.go) -- to package lisp_test, so the aliasing
// battery can drive both modes of the shared walker over Go-built shapes
// (a map holding a second header on itself) that lisp source cannot spell.
func DeepCopy(v *LVal) (*LVal, error) { return v.deepCopy() }

// ProgramDetach exposes Program.detach to package lisp_test.
func ProgramDetach(p Program) ([]*LVal, error) { return p.detach() }

// SplicedFlag exposes the unexported spliced flag to package lisp_test.
// The field has no production accessor (issue #382): splicing is evaluator
// plumbing, but the seal fingerprint tests hash it to prove sealed trees
// survive evaluation bit-identically.
func SplicedFlag(v *LVal) bool { return v.spliced }

// MapBacking exposes MapData's unexported backing field to package
// lisp_test.  The field went unexported in issue #382 (the backing is fixed
// at construction); the detach tests still nil-probe it to walk degenerate
// MapData values.
func MapBacking(md *MapData) Map { return md.mapBacking }

// --- test-only reads of the LVal fields issue #382 unexported ---
//
// WHY THESE HAVE TO EXIST.  #382 unexported LVal.source and made Source()
// return a value COPY, which is the point: a caller cannot obtain, and so
// cannot write through, a Location another value holds.  That also makes the
// aliasing property issue #446 is about ("the copy and the original hold ONE
// mutable Location") unobservable from outside the package.  The property did
// not stop mattering -- LVal.Copy CLEARS the seal, so a copy of a parsed node
// is mutable storage whose SetSource is live, and sharing the pointer would
// let a write through the copy move a position in the sealed tree every
// environment in the process is evaluating -- so its regression tests need the
// field, and a same-directory test build is the sanctioned way to have it.
//
// Do NOT promote these to production accessors.  Handing out the stored
// *token.Location is precisely what #362 removed.

// SourceRefForTest returns the *token.Location v stores, by reference, or nil
// when v records no position.
func SourceRefForTest(v *LVal) *token.Location {
	if v == nil {
		return nil
	}
	return v.loc()
}

// IsSealedForTest reports v's seal bit without going through the exported
// IsSealed, so a test can assert on the bit itself while IsSealed's own
// contract is under test.
func IsSealedForTest(v *LVal) bool {
	return v != nil && v.sealed
}

// SetEnvLocForTest sets env.loc, which eval owns and #382 unexported along
// with the rest of LEnv's mutable state.  It exists so a test can drive a
// macro or an error constructor from a KNOWN caller position and then check
// what the callee did with it -- the whole subject of issues #366 and #431.
func SetEnvLocForTest(env *LEnv, loc *token.Location) {
	env.loc = loc
}

// EnvLocForTest reads env.loc back, by reference, for the same reason.
func EnvLocForTest(env *LEnv) *token.Location {
	return env.loc
}

// --- test-only bridges into the sealed load cache (lisp/loadcache.go) ---
//
// WHY THESE HAVE TO EXIST.  CachedSource is opaque BY DESIGN: no exported
// member yields a *LVal, and the only constructor (newCachedSource) routes
// every parse through newProgram's admission, so a legally-minted entry is
// sealed throughout.  Both properties are exactly what the tests need to
// get around:
//
//   - The alias proof needs the nodes themselves, to assert that two loads
//     of one key evaluate the SAME *LVal rather than two equal ones.
//   - The seal-fingerprint proofs need the roots, to show a cached tree's
//     bytes are identical before and after another environment evaluated
//     it.
//   - The ownership red-proof needs an ILLEGAL entry — one carrying an
//     unsealed node — which no production path can build.  A guard that has
//     never been shown to fire is not known to work.
//
// Do NOT promote any of these.  CachedSourceForTest in particular
// constructs precisely the object the admission exists to make
// unconstructible.

// CachedSourceExprs exposes a cache entry's sealed expressions to the test
// battery.  Read-only by contract: the nodes ARE the cached program.
func CachedSourceExprs(s *CachedSource) []*LVal {
	if s == nil {
		return nil
	}
	return s.prog.exprs
}

// CachedSourceForTest mints a CachedSource around exprs WITHOUT the
// admission walk newCachedSource performs.  Test-only, and its only purpose
// is to build the entry the ownership red-proof needs.
func CachedSourceForTest(key, name, loc string, exprs []*LVal) *CachedSource {
	return &CachedSource{
		key:  key,
		name: name,
		loc:  loc,
		prog: Program{exprs: exprs},
		fp:   SealedASTFingerprint(exprs),
	}
}

// LoadCacheKeyForTest exposes the key derivation so a test can pre-seed a
// cache, or assert what elps will ask for.
func LoadCacheKeyForTest(name, loc, readerID string, byLoc bool, src []byte) string {
	return loadCacheKey(name, loc, loadKeySource{readerID: readerID, byLoc: byLoc, src: src})
}

// ReaderIdentityForTest exposes the reader-identity derivation so a test can
// build the exact key elps will ask for a given reader.  The second result is
// false when the reader declined to state an identity (an empty
// ReaderIdentity token), in which case no key is derivable at all.
func ReaderIdentityForTest(r Reader) (string, bool) {
	return readerIdentity(r)
}

// CopyWithHint exposes (*LVal).copyWithHint (lisp/copier.go) to package
// lisp_test, so the hinted walk can be driven through the alias guard and
// compared node for node against Copy.
func CopyWithHint(v *LVal, n int) *LVal { return v.copyWithHint(n) }

// CopierSmallMemo exposes the inline header-memo size so the hinted-copy
// tests can pick hints on either side of it.
const CopierSmallMemo = copierSmallMemo

// TextLoaderCopyHints runs TextLoader's admission walk over exprs and
// returns the per-expression memo hints it records for the per-load copy.
func TextLoaderCopyHints(exprs []*LVal) ([]int, error) { return admitTextLoaderStream(exprs) }

// LazyMaterialized exposes the number of plan values a lazy template VM has
// built, or -1 for a VM that is not lazy.  The builtin registry holds the
// VM's lazy instance whenever the plan has a registry.
func LazyMaterialized(vm *LEnv) int {
	if l := vm.Runtime.Registry.builtins.lazy; l != nil {
		return l.count
	}
	for _, pkg := range vm.Runtime.Registry.packages {
		if pkg.lazy.inst != nil {
			return pkg.lazy.inst.count
		}
	}
	return -1
}

// RegistryHolds reports whether the runtime's own registration chunks still
// hold fn's function data.
func RegistryHolds(env *LEnv, fn *LVal) bool {
	held := false
	env.Runtime.Registry.builtins.eachOwn(func(v *LVal) {
		if v.Native == fn.Native {
			held = true
		}
	})
	return held
}

// BuiltinGoHelperNames returns the names builtinGoHelpers lists, so
// package lisp_test can check that each is a builtin.
func BuiltinGoHelperNames() []string {
	names := make([]string, 0, len(builtinGoHelpers))
	for name := range builtinGoHelpers {
		names = append(names, name)
	}
	return names
}

// CallListsFree returns the number of free call lists r holds
// (lisp/calllist.go).
func CallListsFree(r *Runtime) int {
	n := 0
	for _, free := range r.callLists.free {
		n += len(free)
	}
	return n
}

// CallListKeep is the bound on each free list of call lists.
const CallListKeep = callListKeep

// FreeTerminalMark and FreeTailRecMark return r's free trampoline marks, or
// nil (lisp/evalmarks.go).
func FreeTerminalMark(r *Runtime) *LVal { return r.marks.freeTerminal }
func FreeTailRecMark(r *Runtime) *LVal  { return r.marks.freeTailRec }

// DisownTailRecMark gives up r's claim on m, as the evaluator does before a
// debugger is shown m.
func DisownTailRecMark(r *Runtime, m *LVal) { r.disownTailRecMark(m) }

// NewTailRecMark, ReleaseTerminalMark and ReleaseTailRecMark make and give
// back trampoline marks as the evaluator does.
func NewTailRecMark(r *Runtime, npop int, fun, args *LVal) *LVal {
	return r.newTailRecMark(npop, fun, args)
}
func ReleaseTerminalMark(r *Runtime, m *LVal) { r.releaseTerminalMark(m) }
func ReleaseTailRecMark(r *Runtime, m *LVal)  { r.releaseTailRecMark(m) }

// EvalMarksReused reports whether this build reuses trampoline marks.
const EvalMarksReused = evalMarksReused

// TerminalWork exposes CallStack.termWork, the frames that the terminal index
// paths of TerminalFID visit, to package lisp_test (luthersystems/elps#1009).
func TerminalWork(s *CallStack) int { return s.termWork }

// SymSlotEntries reports the size of env's slot cache table and how many of
// its entries are in use, for the slot cache tests (lisp/symslot.go).  Both
// are zero for a VM that has made no cached lookup.
func SymSlotEntries(env *LEnv) (int, int) {
	c := env.Runtime.symSlots
	if c == nil {
		return 0, 0
	}
	used := 0
	for _, e := range c.entries {
		if e.sym != nil {
			used++
		}
	}
	return len(c.entries), used
}

// SymSlotMaxEntries is the largest size of a slot cache table.
const SymSlotMaxEntries = 1 << symSlotMaxBits

// PackageHasBase reports whether package name of env still reads a template
// base, that is, whether env has not thawed it.
func PackageHasBase(env *LEnv, name string) bool {
	pkg := env.Runtime.Registry.Package(name)
	return pkg != nil && pkg.base != nil
}
