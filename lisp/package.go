// Copyright © 2018 The ELPS authors

package lisp

import (
	"iter"
	"maps"
	"slices"
	"sort"
	"strings"
	"sync/atomic"

	"github.com/luthersystems/elps/internal/packagetable"
	"github.com/luthersystems/elps/parser/lexer"
	"github.com/luthersystems/elps/parser/token"
)

// validPackageName checks the Lisp builtin boundary only. Go registration and
// LEnv.InPackage/UsePackage deliberately continue to accept arbitrary names.
func validPackageName(name string) bool {
	if name == "" || strings.Contains(name, ":") {
		return false
	}
	if isPlainASCIIName(name) {
		return true
	}
	// Use the reader's lexer rather than a second symbol alphabet. The only
	// parser rule needed without colons is ParseNegative: a leading minus
	// followed by a SYMBOL becomes one symbol; a numeric token does not.
	lex := lexer.New(token.NewScannerString("", name))
	tok := lex.ReadToken()[0]
	if tok.Type == token.NEGATIVE {
		tok = lex.ReadToken()[0]
		if tok.Text != name[1:] {
			return false
		}
	} else if tok.Text != name {
		return false
	}
	return tok.Type == token.SYMBOL && lex.ReadToken()[0].Type == token.EOF
}

// isPlainASCIIName is the allocation-free fast path of validPackageName: an
// ASCII letter or underscore followed by ASCII letters, digits, underscores
// and hyphens.  Every such string lexes as exactly one SYMBOL token
// (isWordStart admits letters and '_', isWord admits these plus digits and
// '-', and nothing here is a quote, colon, dispatch or number prefix), so the
// lexer below would return true; the lexer stays the authority for every
// other spelling.  Running the lexer here cost a lexer, a scanner and a token
// slice per in-package, use-package and export, which is every phylum load
// (substrate#504).  TestValidPackageNameFastPathAgreesWithLexer pins the
// agreement exhaustively over short strings.
func isPlainASCIIName(name string) bool {
	for i := range len(name) {
		c := name[i]
		switch {
		case 'a' <= c && c <= 'z', 'A' <= c && c <= 'Z', c == '_':
		case i > 0 && ('0' <= c && c <= '9' || c == '-'):
		default:
			return false
		}
	}
	return len(name) > 0
}

// PackageRegistry contains a set of packages.
type PackageRegistry struct {
	packages map[string]*Package
	// runtime is the Runtime this registry is the interpreter state of.  It
	// is set where a Runtime is first paired with an environment
	// (NewEnvRuntime, StandardRuntime), and it is nil in a registry that has
	// not been attached to one yet.  Admission reads
	// runtime.ValueDepthLimit() through it, so a registry admitting into a
	// runtime configured with WithMaxValueDepth applies the configured limit
	// rather than the MaxValueDepth default; a detached registry keeps the
	// default.  It is a back pointer to state the registry already belongs
	// to and never a second owner of it.
	runtime *Runtime
	Lang    string // A default package used by all other packages
	// builtins records every builtin as registered (luthersystems/elps#800).
	builtins builtinRegistry
}

// bindRegistryRuntime attaches rt to its own registry so that package
// admission can read rt.ValueDepthLimit().  It is called where a Runtime is
// first paired with an environment rather than on every environment: a child
// env inherits its parent's runtime, which is already bound, so the hot path
// pays nothing.  A registry already bound to another runtime keeps it -- two
// runtimes sharing one registry is not a configuration admission can resolve,
// and the first binding is the one whose limits the registry was filled under.
func bindRegistryRuntime(rt *Runtime) {
	if rt == nil || rt.Registry == nil || rt.Registry.runtime != nil {
		return
	}
	rt.Registry.runtime = rt
}

// NewRegistry initializes and returns a new PackageRegistry.
func NewRegistry() *PackageRegistry {
	return &PackageRegistry{
		packages: make(map[string]*Package),
	}
}

func (r *PackageRegistry) DefinePackage(name string) *Package {
	p, ok := r.packages[name]
	if ok {
		return p
	}
	p = NewPackage(name)
	r.packages[name] = p
	return p
}

// Package returns the package registered under name, or nil if no such
// package exists.
func (r *PackageRegistry) Package(name string) *Package {
	return r.packages[name]
}

// PackageNames returns the names of all registered packages in sorted order.
// PackageNames allocates a new slice on every call.
func (r *PackageRegistry) PackageNames() []string {
	names := make([]string, 0, len(r.packages))
	for name := range r.packages {
		names = append(names, name)
	}
	slices.Sort(names)
	return names
}

// AddPackage registers a private snapshot of p under p.Name if no package
// with that name exists already.  AddPackage returns true when p was added
// and false when a package named p.Name was already registered (in which
// case the registry is unchanged).
//
// AddPackage is an ADMISSION point, not a store (issue #524).  A registry is
// the interpreter state of a Runtime, so a package built outside it — by an
// embedder, or by another Runtime whose registry is being merged into this
// one — arrives full of values the caller still holds pointers to.  What
// gets registered is therefore a snapshot of p rather than p itself, and
// each bound value is admitted according to what the seal can promise about
// it (lisp/package_admit.go states the rule per value class):
//
//   - a value that is sealed throughout, and a singleton, are shared by
//     reference — the sanctioned cross-environment share;
//   - a code-like tree that is NOT sealed (a runtime-built list, symbol,
//     string or number: fresh mutable storage the caller still aliases) is
//     copied privately and sealed, so neither side can write what the other
//     evaluates;
//   - everything else — functions, natives, sorted-maps, arrays, byte
//     strings, and trees holding one — is shared by reference, because no
//     seal covers those classes.  For them AddPackage transfers custody: the
//     caller must stop mutating them, and evaluating a shared closure under
//     two Runtimes remains the caller's problem (checked builds report it).
//
// Two consequences worth stating for callers.  The registry does not hold p,
// so binding into p afterwards does not change the registered package —
// bind through the environment (or add a finished package).  And the
// snapshot reads p's maps on the calling goroutine, so, like every other
// read of a *Package, it requires that no other goroutine is writing p
// (issue #397).
func (r *PackageRegistry) AddPackage(p *Package) bool {
	if p == nil {
		return false
	}
	if _, ok := r.packages[p.Name]; ok {
		return false
	}
	r.packages[p.Name] = admitPackage(p, r.runtime.ValueDepthLimit())
	return true
}

// Package is a named set of bound symbols.  A package is interpreted code and
// belongs to the LEnv that creates it.
type Package struct {
	// symbols holds the package's bindings.  Unexported (issue #382): the
	// registry's LVal-bearing surface is the widest write channel into
	// another environment's interpreter state, so external packages read it
	// through Symbol/SymbolNames and write it through Put or Update.  Those
	// maintain funNames alongside it, and nothing on the read path repairs a
	// funNames entry a direct assignment would have skipped.
	symbols map[string]*LVal
	// sharedFunNames holds the display names (funData.name) this package
	// recorded for functions it defines whose funData a template shares with
	// every VM (funData.shared).  It is nil until such a binding, which is
	// rare: it takes rebinding a kernel builtin inside its own package.
	sharedFunNames map[*funData]string
	// symbolDocs maps a bound name to its documentation string.  It is
	// allocated LAZILY, by setSymbolDoc, and is nil in a package whose
	// symbols carry no docs — which is most of them: a docstring on a
	// *symbol* comes only from `(set 'name v "doc")` or the Go-side
	// SetSymbolDoc, while a function's docstring rides in the LFun's own
	// cells and never lands here.  Reading a nil map is legal Go and
	// returns the empty string, which is exactly SymbolDoc's answer for an
	// undocumented name, so every read path is nil-safe by construction;
	// only setSymbolDoc may write it, and it allocates first.  Ten of the
	// thirteen packages a fully loaded environment holds have no symbol
	// docs at all, and each of those used to cost an empty map in
	// NewPackage, another in every Fork, and another in every
	// AddPackage admission.
	symbolDocs map[string]string
	// funNames maps a function's FID to the name it was most recently bound
	// under in this package.  It is populated exclusively by the write path
	// (see put).  Reads must not write it: a *Package is routinely shared by
	// pointer across goroutines.  See issue #397.
	funNames map[string]string
	// fids maps an FID to the sorted names under which this package binds
	// a function with that FID, so FunNameByFID and FirstNameOf read only
	// the names of one function, not the whole package
	// (luthersystems/elps#847).  It is nil until the first lookup, which
	// builds it from the bindings and stores it atomically (loadFIDs,
	// fidIndex), so concurrent readers stay safe (issue #397) and a package
	// nobody looks up costs nothing.  Write paths, which never run beside a
	// reader, set and read it directly: an atomic operation there would move
	// every package that is written to the heap.  An eager template VM starts with the plan's index and a
	// thawed package with its base's.  Once it exists putName keeps it
	// exact: it adds a name when it binds a function and removes it when it
	// rebinds the name to anything else.  A thawed or eager VM's index logs
	// each change until its first lookup (fidIndex.pending), and it takes a new
	// function's first name from a spare block (fidIndex.insert), not one
	// allocation per name.  A frozen package does not use it:
	// it reads base.fidNames and this VM's slotOverlay.fidNames overlay.
	fids *fidIndex
	// lazy.inst keeps the plan alive until every pending binding has a
	// private value or the VM has overwritten it. See template_lazy.go.
	lazy lazyPackage
	// base is non-nil while this Package belongs to a VM minted from a
	// template that gave it a shared base -- it was named by
	// TemplateWithFrozenPackages, or the template instantiates lazily, which
	// gives every package a base (unfrozenBase then keeps Frozen false) --
	// and the VM has not written it yet.  The base's tables
	// are shared by every such VM and never written; symbols, funNames,
	// symbolDocs and externals are nil.  A binding of a new name or a doc
	// goes to this VM's overlays (slotOverlay.bindings, slotOverlay.symbolDocs) and keeps the base, so
	// a package with a base may still hold this VM's writes.  A write to a
	// shared table (an export) thaws the package (see ensureWritable): it
	// gets private tables and base becomes nil, for this VM only.
	base *packageBase
	// seal protects the package's bindings at Lisp mutation boundaries (see
	// Package.Seal); nil when the package is not sealed.  Go registration
	// APIs remain available to the host after the package is sealed.
	seal *packageSeal
	// slots holds this VM's writes to a frozen package (see slotOverlay).
	// It is nil until the first such write, and thaw merges it into the
	// private tables and sets it back to nil.
	slots *slotOverlay
	// baseValues holds this VM's materialized and rebound slots. A lazy VM
	// allocates only the pages it writes. Each package owns its table so
	// retaining one package cannot retain another package's private slots.
	baseValues *lazyTable[*LVal]
	Name       string
	Doc        string
	externals  []string
	// externalsSortedLen records the length externals had the last time
	// Exports left it in sorted order.  It is a validity token, not a flag:
	// every other writer of externals (Export, and the AddBuiltins family in
	// lisp/env.go) only ever APPENDS, so a length that no longer matches is
	// proof that unsorted names may have arrived since and the list must be
	// re-sorted before it can be binary searched.  A package copied
	// field-by-field (package admission, the template planner) starts at
	// zero, which matches only an empty -- and so trivially sorted -- list.
	externalsSortedLen int
	// unfrozenBase marks a package that reads a lazy plan's shared base
	// although it was not named frozen: it behaves exactly as an unfrozen
	// package (Frozen reports false) and thaws on its first write.
	unfrozenBase bool
}

// slotOverlay holds one VM's writes to a frozen package: the tables that
// differ from the shared base for this VM only.  Every read goes through a
// nil-safe getter, and only the write gate (slotsForWrite) allocates it.
//
// The five tables sit behind one pointer, not in Package, because a VM holds
// a Package for every package in its environment and most of them never see
// a write.  As fields of Package they cost 56 bytes in every package of
// every VM minted from a template, written to or not; a forked VM's
// retained size grew by more than 10% when they were added
// (luthersystems/elps#1036, #1041).  Behind the pointer a package that is
// never written costs 8 bytes.
type slotOverlay struct {
	// funNames is the overlay on base.funNames: the FID->name entries that
	// slot writes of function values recorded (see putSlot).  It is
	// consulted before the base by GetFunName, and is merged into the
	// private table by thaw, so function naming matches an unfrozen package
	// exactly.
	funNames map[string]string
	// fidNames is the overlay on base.fidNames.  Each entry replaces the
	// base list for its FID.  It moves into fids.over on thaw.
	fidNames map[string]fidNames
	// bindings holds the new bindings: the names the shared index does not
	// hold, bound after the VM was minted.  Binding such a name used to
	// thaw the package, copying all of its tables into the VM, so a program
	// whose request code ran a nested defun, or set a global its load never
	// bound, copied its whole package on every request.  That copy was 10%
	// of the CPU of a write request in a production program.  The overlay
	// costs one map entry instead.  Reads consult it after the shared index
	// misses, and thaw merges it into the private table.
	bindings map[string]*LVal
	// symbolDocs is the overlay on base.symbolDocs, so that a
	// `(set 'name v "doc")` at request time records its doc without a copy
	// either.  SymbolDoc reads it before the base, and thaw merges it.
	symbolDocs map[string]string
	// fidSpare backs the one-name lists that slot writes put in fidNames,
	// as fidIndex.spare does for a thawed package's index.  setSlotFIDNames
	// builds a fidIndex for each write, so without this the spare block
	// would start empty on every write and each new function name would
	// cost its own allocation.  A use-package into a frozen package binds
	// one new name per export, so that loop paid one allocation per export
	// once binding a new name stopped thawing (luthersystems/elps#1036).
	// It moves into fids.spare on thaw, where it serves only the writes the
	// index applies before its first lookup: settledFIDs builds the live
	// index without a spare, since readers racing to build it must not
	// share one array to write into.
	fidSpare []string
}

// The getters read an overlay that may not exist yet: a nil overlay reads as
// empty tables, which is what a VM that wrote nothing has.

func (o *slotOverlay) funs() map[string]string {
	if o == nil {
		return nil
	}
	return o.funNames
}

func (o *slotOverlay) fids() map[string]fidNames {
	if o == nil {
		return nil
	}
	return o.fidNames
}

func (o *slotOverlay) spare() []string {
	if o == nil {
		return nil
	}
	return o.fidSpare
}

func (o *slotOverlay) bound() map[string]*LVal {
	if o == nil {
		return nil
	}
	return o.bindings
}

func (o *slotOverlay) docs() map[string]string {
	if o == nil {
		return nil
	}
	return o.symbolDocs
}

// slotsForWrite returns this VM's overlay of a frozen package, allocating it
// on the first write.  Only the overlay write paths call it (putNew,
// setSymbolDoc, slotFunWrite, setSlotFIDNames): a read must not allocate.
func (pkg *Package) slotsForWrite() *slotOverlay {
	if pkg.slots == nil {
		pkg.slots = &slotOverlay{}
	}
	return pkg.slots
}

// packageBase holds a frozen package's read-only tables and binding descriptors.
// Table storage lives in packagetable, outside the kernel's reach. Descriptors
// contain only admitted shared values or plan indices, never VM values. The
// compiler builds the base before publication; elpsfrozenpackage confines every
// descriptor/table write to that constructor and the audited package writers.
type packageBase struct {
	check packageBaseCheck
	// onThaw is the template's TemplateWithThawHook callback, or nil. It is
	// set once at publication and only read afterwards.
	onThaw     func(pkg string)
	bindings   []templateBinding
	index      packagetable.Map[int]
	funNames   packagetable.Map[string]
	fidNames   packagetable.Lists
	symbolDocs packagetable.Map[string]
	externals  packagetable.Strings
	pending    int // bindings with a per-VM value (index != 0)
}

// Frozen reports whether pkg still reads a template-frozen package's shared
// tables. A frozen package stays shared through bindings and symbol docs,
// which go to this VM's slots and overlays; its first export thaws a private
// copy for this VM (see ensureWritable), after which Frozen is false.
func (pkg *Package) Frozen() bool {
	return pkg.base != nil && !pkg.unfrozenBase
}

// Use baseValue(i).resolve() together so a rebind cannot invalidate the
// read. Go can inline the slot lookup and the check for a miss separately.
// Combining them puts the call to fillBaseValue over the inlining budget.
type slotRead struct {
	pkg   *Package
	value *LVal
	index int
}

func (pkg *Package) baseValue(i int) slotRead {
	return slotRead{pkg, pkg.slotValue(i), i}
}

func (s slotRead) resolve() *LVal {
	if s.value != nil {
		return s.value
	}
	return s.pkg.fillBaseValue(s.index)
}

// slotValue reads without forcing a private value. A missing page rules
// out a rebind, so we can read the shared descriptor directly.
func (pkg *Package) slotValue(i int) *LVal {
	if t := pkg.baseValues; t != nil {
		if len(t.pages) <= 1 {
			// Eager arrays start at zero. A lazy VM can touch any page
			// first, so reject offsets on either side with one check.
			offset := i - t.firstSlot
			if uint(offset) < uint(len(t.one[0])) {
				return t.one[0][offset]
			}
		} else if page := t.pages[i>>packagePageBits]; page != nil {
			return page[i&(1<<packagePageBits-1)]
		}
	}
	return pkg.base.bindings[i].value.shared
}

// A shared value (including nil) needs no instance. Only a plan index
// requires the VM to build a private value after a slot miss.
func (pkg *Package) unfilledRef(i int) templateRef {
	ref := pkg.base.bindings[i].value
	if ref.index != 0 {
		pkg.checkPending()
	}
	return ref
}

// Thaw keeps pending bindings lazy. The private symbol table has no slot
// numbers, so a marker needs the retained base to find its descriptor.
func (pkg *Package) pendingSymbolRef(name string) templateRef {
	pkg.checkPending()
	i, _ := pkg.lazy.base.index.Lookup(name)
	return pkg.lazy.base.bindings[i].value
}

// A bad pending count can release the instance early. Fail before
// publishing a marker that no reader can resolve or following a stale one.
func (pkg *Package) checkPending() {
	if pkg.lazy.inst == nil {
		panic("pending package binding without a lazy instance")
	}
}

// With 32 pointers per page, both the first page with its table header
// and a pair of later pages fit within Go's 512-byte pointer map threshold.
const packagePageBits = 5

// Delay the table until a fill or write, so shared reads cost no storage.
// A full first page fits beside the header in a single allocation.
func (pkg *Package) ensureBaseValues() {
	if pkg.baseValues != nil {
		return
	}
	n := len(pkg.base.bindings)
	if n < 1<<packagePageBits {
		// A short package can never need a second page. Give it only
		// the slots it can use, even when it has just one binding.
		pkg.baseValues = new(lazyTable[*LVal])
		pkg.baseValues.initFlat(make([]*LVal, n))
		return
	}
	first := new(struct {
		values [1 << packagePageBits]*LVal
		table  lazyTable[*LVal]
	})
	t := &first.table
	t.init(n, packagePageBits)
	t.one[0] = first.values[:]
	t.pairPages = true
	pkg.baseValues = t
}

// fillBaseValue resolves a miss from baseValue. Only private values
// count as pending, so caching a shared pointer must not settle a slot.
//
//go:noinline
func (pkg *Package) fillBaseValue(i int) *LVal {
	ref := pkg.unfilledRef(i)
	if ref.index == 0 {
		// A non-nil shared value misses only on an existing page.
		// Cache it there for later reads. A Go nil may have no page.
		// Lisp's Nil() is a pointer, so a rebind to it never misses.
		//
		// Cache only while the package still has a lazy instance: reads
		// already write slots in that phase (fills), so a VM in it is not
		// shared across goroutines.  Once every binding has settled, a
		// read must not write, because a host may share the settled
		// package between goroutines (#397); those rare misses take this
		// out-of-line path each time instead.
		if ref.shared != nil && pkg.lazy.inst != nil {
			pkg.baseValues.set(i, ref.shared)
		}
		return ref.shared
	}
	lazy := &pkg.lazy
	v := lazy.inst.ref(ref)
	pkg.ensureBaseValues()
	pkg.baseValues.set(i, v)
	lazy.settle(pkg)
	return v
}

// settle records one materialized binding and drops the link to the lazy
// instance after the last, so the embedded link retains no VM state.
func (lazy *lazyPackage) settle(pkg *Package) {
	lazy.pending--
	if lazy.pending == 0 {
		pkg.lazy = lazyPackage{}
	}
}

// symbol is the only read of an unfrozen table entry: it replaces a pending
// binding left by thaw. The check is small enough to inline into lookup; the
// fill is kept out of line.
func (pkg *Package) symbol(name string) (*LVal, bool) {
	v, ok := pkg.symbols[name]
	if v == lazyPending {
		v = pkg.fillSymbol(name)
	}
	return v, ok
}

// fillSymbol materializes one pending binding left by thaw.
//
//go:noinline
func (pkg *Package) fillSymbol(name string) *LVal {
	v := pkg.symbols[name]
	if v == lazyPending {
		lazy := &pkg.lazy
		v = lazy.inst.ref(pkg.pendingSymbolRef(name))
		pkg.symbols[name] = v
		lazy.settle(pkg)
	}
	return v
}

// materializeSymbols replaces every pending binding, before a caller that
// reads the whole table.
func (pkg *Package) materializeSymbols() {
	if pkg.lazy.inst == nil || pkg.base != nil {
		return
	}
	for name, v := range pkg.symbols {
		if v == lazyPending {
			pkg.symbol(name)
		}
	}
}

// ensureWritable is the single write gate every Package mutator passes. For
// a frozen package it thaws first; otherwise it does nothing.
func (pkg *Package) ensureWritable() {
	if pkg.base != nil {
		pkg.thaw()
	}
}

// thaw gives a frozen package private tables built from the shared base and
// this VM's slot values, then detaches the base. It copies this one package
// only; the base, other VMs and the template are untouched. It is the only
// function that builds private tables from a base.
func (pkg *Package) thaw() {
	base := pkg.base
	if base.onThaw != nil {
		base.onThaw(pkg.Name)
	}
	symbols := make(map[string]*LVal, base.index.Len()+len(pkg.slots.bound()))
	for name, i := range base.index.All() {
		// An export must not force pending bindings. Only a plan index
		// needs a marker, since the descriptor can hold a shared nil.
		if v := pkg.slotValue(i); v != nil {
			symbols[name] = v
		} else if ref := pkg.unfilledRef(i); ref.index == 0 {
			symbols[name] = ref.shared
		} else {
			symbols[name] = lazyPending
		}
	}
	// The overlay holds only names the base does not, so it adds to the
	// copy and replaces nothing.
	maps.Copy(symbols, pkg.slots.bound())
	funNames := base.funNames.Copy()
	if funNames == nil {
		funNames = make(map[string]string)
	}
	pkg.symbols = symbols
	maps.Copy(funNames, pkg.slots.funs())
	pkg.funNames = funNames
	// The FID index keeps reading the shared base, under this VM's
	// overlay, so a thaw copies none of it.
	pkg.fids = &fidIndex{base: base.fidNames, over: pkg.slots.fids(), spare: pkg.slots.spare()}
	docs := base.symbolDocs.Copy()
	if len(pkg.slots.docs()) > 0 {
		if docs == nil {
			docs = make(map[string]string, len(pkg.slots.docs()))
		}
		maps.Copy(docs, pkg.slots.docs())
	}
	pkg.symbolDocs = docs
	pkg.slots = nil
	pkg.externals = base.externals.Copy()
	pkg.externalsSortedLen = 0
	if pkg.baseValues != nil {
		// An eager package shares its allocation with the header. Clear
		// both slice references so it releases the old slots after thaw.
		*pkg.baseValues = lazyTable[*LVal]{}
		pkg.baseValues = nil
	}
	pkg.unfrozenBase = false
	pkg.base = nil
}

// lookup is the raw symbol read.
func (pkg *Package) lookup(name string) (*LVal, bool) {
	v, ok := pkg.lookupRaw(name)
	if v == lazyPending {
		v = pkg.lookupFill(name)
	}
	return v, ok
}

// Keep the map read small enough to inline into get, getName and lookup.
// Each caller passes a thawed table's lazyPending marker to lookupFill.
func (pkg *Package) lookupRaw(name string) (v *LVal, ok bool) { //nolint:nonamedreturns // one result pair keeps the cost under the inline budget (78 vs 89); get, getName and lookup call it on every symbol read
	if pkg.base == nil {
		v, ok = pkg.symbols[name]
	} else {
		v, ok = pkg.lookupBase(name)
	}
	return v, ok
}

// Resolve a pending slot here while we have its index. Deferring the
// fill to lookupFill would hash the name twice.
func (pkg *Package) lookupBase(name string) (*LVal, bool) {
	i, ok := pkg.base.index.Lookup(name)
	if !ok {
		v, ok := pkg.slots.bound()[name]
		return v, ok
	}
	return pkg.baseValue(i).resolve(), true
}

// lookupFill materializes the thawed binding lookupRaw found pending.
//
//go:noinline
func (pkg *Package) lookupFill(name string) *LVal {
	return pkg.fillSymbol(name)
}

// symbolTable returns a copy of the binding table. Values retain their identity;
// changing a binding in the returned map cannot change the package.
func (pkg *Package) symbolTable() map[string]*LVal {
	if pkg.base == nil {
		pkg.materializeSymbols()
		return maps.Clone(pkg.symbols)
	}
	m := make(map[string]*LVal, pkg.base.index.Len()+len(pkg.slots.bound()))
	for name, i := range pkg.base.index.All() {
		m[name] = pkg.baseValue(i).resolve()
	}
	maps.Copy(m, pkg.slots.bound())
	return m
}

// funNameTable and symbolDocTable return private copies for inventory and
// admission. Single-name reads use GetFunName and SymbolDoc without copying.
func (pkg *Package) funNameTable() map[string]string {
	if pkg.base == nil {
		return maps.Clone(pkg.funNames)
	}
	m := pkg.base.funNames.Copy()
	if len(pkg.slots.funs()) > 0 {
		if m == nil {
			m = make(map[string]string, len(pkg.slots.funs()))
		}
		maps.Copy(m, pkg.slots.funs())
	}
	return m
}

func (pkg *Package) symbolDocTable() map[string]string {
	if pkg.base == nil {
		return maps.Clone(pkg.symbolDocs)
	}
	m := pkg.base.symbolDocs.Copy()
	if len(pkg.slots.docs()) > 0 {
		if m == nil {
			m = make(map[string]string, len(pkg.slots.docs()))
		}
		maps.Copy(m, pkg.slots.docs())
	}
	return m
}

// reserve sizes a fresh package's tables for n bindings, so a bulk
// registration or import fills them without growing them step by step: each
// growth allocates a larger table and discards the old one.  It leaves any
// package that already has a binding, a base or a lazy plan untouched, so it
// never changes what a package holds -- only how much room it starts with.
func (pkg *Package) reserve(n int) {
	if pkg.base != nil || pkg.lazy.inst != nil || len(pkg.symbols) != 0 || len(pkg.funNames) != 0 {
		return
	}
	pkg.symbols = make(map[string]*LVal, n)
	pkg.funNames = make(map[string]string, n)
}

// appendExternal appends one name to the export list.
func (pkg *Package) appendExternal(name string) {
	pkg.Export(name)
}

// checkLispPackageBinding checks a Lisp assignment's destination without
// allocating on the ordinary user-package path. A qualified name is checked
// against the package it names; set (PutGlobalFromLisp) and qualified set!
// (updateQualified) both call it before resolving that package.  update is
// true for set!, which only rebinds a bound name.
func (env *LEnv) checkLispPackageBinding(name string, update bool) *LVal {
	pkg := env.Runtime.Package
	if ns, local, qualified := strings.Cut(name, ":"); qualified {
		pkg = env.Runtime.Registry.packages[ns]
		name = local
	}
	if pkg == nil || pkg.seal == nil {
		return nil
	}
	if pkg.seal != langSeal {
		// A host seal's policy may only record the write, so it must see
		// only writes that would happen.  Leave a write the caller refuses
		// anyway (a constant, a malformed name, set! of an unbound name)
		// to the caller, which reports it as it does in an unsealed package.
		if name == TrueSymbol || name == FalseSymbol || strings.Contains(name, ":") {
			return nil
		}
		if _, bound := pkg.Symbol(name); update && !bound {
			return nil
		}
	}
	return env.checkSealedWrite(pkg, name, SealBind)
}

// NewPackage initializes and returns a package with the given name. Direct
// table initialization is safe here: the package is unfrozen and unpublished.
func NewPackage(name string) *Package {
	return &Package{
		Name:     name,
		symbols:  make(map[string]*LVal),
		funNames: make(map[string]string),
	}
}

// Get takes an LSymbol k and returns the LVal it is bound to in pkg.
//
// Get is a pure read.  It used to record FunNames[fid] = k.Str on every
// successful function lookup, so that the name the caller used won over the
// name the binding was created with.  That made a read method write a map
// that is shared by pointer across goroutines — embedders hand the same
// *Package to concurrent requests — with no synchronisation.  Under -race it
// is a data race; without -race the Go runtime kills the process outright
// with "fatal error: concurrent map read and map write", which is a runtime
// throw that neither recover() nor handler-bind can intercept.  See issue
// #397.
//
// FunNames is maintained on the write path instead: put records the name for
// every LFun that enters Symbols, so the map is already populated by the time
// anything reads it.  The one behaviour that goes away is the "last lookup
// wins" preference when a single function value is bound under several names
// in the same package: GetFunName now reports the name most recently *bound*
// rather than the name most recently *looked up*.  That is cosmetic — it
// affects the function name rendered in stack traces and error messages only.
func (pkg *Package) Get(k *LVal) *LVal {
	return pkg.get(k)
}

func (pkg *Package) get(k *LVal) *LVal {
	if k.Type != LSymbol {
		return Nil()
	}
	if k.Str == TrueSymbol {
		return Symbol(TrueSymbol)
	}
	if k.Str == FalseSymbol {
		return Symbol(FalseSymbol)
	}
	v, ok := pkg.lookupRaw(k.Str)
	if v == lazyPending {
		v = pkg.lookupFill(k.Str)
	}
	if ok {
		return v
	}
	return unboundSymbolError(k)
}

// unboundSymbolError is the error a lookup of the unbound symbol k returns.
func unboundSymbolError(k *LVal) *LVal {
	lerr := Errorf("unbound symbol: %v", k)
	// Copied, not aliased: the error escapes to the evaluator (and possibly
	// the embedder) while k remains live program state, so the two must not
	// share a *token.Location (cold error path; the copy is free in
	// practice).  Copy preserves nil.
	lerr.setPlainLoc(k.loc().Copy())
	return lerr
}

// getName is get for the symbol named name.  A qualified symbol is looked up
// by the name after its colon, and building a symbol for that name cost an
// allocation on every evaluation of the symbol.  A bound name reads the table
// directly; true, false and an unbound name take get itself, so the result and
// the error are get's.
func (pkg *Package) getName(name string) *LVal {
	if name != TrueSymbol && name != FalseSymbol {
		v, ok := pkg.lookupRaw(name)
		if v == lazyPending {
			v = pkg.lookupFill(name)
		}
		if ok {
			return v
		}
	}
	return pkg.get(Symbol(name))
}

// Symbol returns the value bound to name in pkg and reports whether name is
// bound.  Unlike Get, Symbol performs a raw table lookup: it does not resolve
// the true/false constants, does not record function names, and returns
// (nil, false) instead of an error LVal when name is unbound.
func (pkg *Package) Symbol(name string) (*LVal, bool) {
	return pkg.lookup(name)
}

// SymbolNames returns the names of all symbols bound in pkg in sorted order.
// SymbolNames allocates a new slice on every call.
func (pkg *Package) SymbolNames() []string {
	if pkg.base != nil {
		names := pkg.base.index.Keys()
		if len(pkg.slots.bound()) == 0 {
			return names
		}
		for name := range pkg.slots.bound() {
			names = append(names, name)
		}
		slices.Sort(names)
		return names
	}
	names := make([]string, 0, len(pkg.symbols))
	for name := range pkg.symbols {
		names = append(names, name)
	}
	slices.Sort(names)
	return names
}

// SymbolDoc returns the documentation string bound to name in pkg, or the
// empty string when name has no documentation.
func (pkg *Package) SymbolDoc(name string) string {
	if pkg.base != nil {
		if doc, ok := pkg.slots.docs()[name]; ok {
			return doc
		}
		doc, _ := pkg.base.symbolDocs.Lookup(name)
		return doc
	}
	return pkg.symbolDocs[name]
}

// setSymbolDoc records doc as the documentation string for name, allocating
// the package's doc table on first use.  It is the ONLY writer of
// symbolDocs; the field's doc comment states why that matters (a nil table
// is the common case, and only a writer may not assume the map exists).
// A frozen package records the doc in this VM's slotOverlay.symbolDocs overlay instead of
// thawing (see slotOverlay.symbolDocs).
func (pkg *Package) setSymbolDoc(name, doc string) {
	if pkg.base != nil {
		o := pkg.slotsForWrite()
		if o.symbolDocs == nil {
			o.symbolDocs = make(map[string]string, 1)
		}
		o.symbolDocs[name] = doc
		return
	}
	if pkg.symbolDocs == nil {
		pkg.symbolDocs = make(map[string]string, 1)
	}
	pkg.symbolDocs[name] = doc
}

// Externals returns the package's exported symbol names in declaration
// order.  Externals allocates and returns a copy on every call so callers
// cannot modify the package's export list.
func (pkg *Package) Externals() []string {
	if pkg.base != nil {
		return pkg.base.externals.Copy()
	}
	externals := make([]string, len(pkg.externals))
	copy(externals, pkg.externals)
	return externals
}

// NumExternals returns the number of exported symbol names without copying
// the export list.
func (pkg *Package) NumExternals() int {
	if pkg.base != nil {
		return pkg.base.externals.Len()
	}
	return len(pkg.externals)
}

// externalNames iterates exports without lending out their backing slice.
func (pkg *Package) externalNames() iter.Seq[string] {
	if pkg.base != nil {
		return pkg.base.externals.All()
	}
	return slices.Values(pkg.externals)
}

// exports reports whether pkg exports name.  It scans the export list, so
// it costs time linear in the number of exports.  A nil package exports
// nothing.
func (pkg *Package) exports(name string) bool {
	if pkg == nil {
		return false
	}
	for n := range pkg.externalNames() {
		if n == name {
			return true
		}
	}
	return false
}

// Export appends names to the package's export list verbatim, preserving
// existing order and without deduplicating (matching historical append
// semantics on the package's export list).  Use Exports for the
// deduplicating, sorting variant.
func (pkg *Package) Export(names ...string) {
	pkg.ensureWritable()
	pkg.externals = append(pkg.externals, names...)
}

// Exports declares symbols exported by the package.  The symbols are not
// required to be bound at the time Exports is called.
//
// The result is always the sorted union of the package's existing export
// list with the names in sym that it did not already contain -- names
// repeated WITHIN one call are appended once each, matching the historical
// implementation, which tested membership against the pre-call list only.
//
// The single-name case has its own path, exportSorted, which splices the
// name into its sorted position.  The interpreter does not call Exports:
// `(export ...)` gathers its names and adds them with exportAll
// (exportArgs, lisp/builtins.go).  Exports stays for Go callers.
func (pkg *Package) Exports(sym ...string) {
	pkg.ensureWritable()
	if len(sym) == 1 {
		pkg.exportSorted(sym[0])
		return
	}
	// Copy sym before sorting to avoid mutating the caller's backing
	// array (e.g., a package-level var passed via ...).
	sorted := make([]string, len(sym))
	copy(sorted, sym)
	slices.Sort(sorted)
	externs := pkg.externals
addloop:
	for _, symnew := range sorted {
		for _, s := range pkg.externals {
			if s == symnew {
				continue addloop
			}
		}
		externs = append(externs, symnew)
	}
	slices.Sort(externs)
	pkg.externals = externs
	pkg.externalsSortedLen = len(externs)
}

// exportSorted adds one name to the export list, leaving it sorted.  It is
// equivalent to Exports(name): the old implementation finished by sorting
// the whole list, so the result is fully determined as the sorted union and
// an insertion at the searched position reproduces it byte for byte.
func (pkg *Package) exportSorted(name string) {
	pkg.ensureWritable()
	if pkg.externalsSortedLen != len(pkg.externals) {
		slices.Sort(pkg.externals)
		pkg.externalsSortedLen = len(pkg.externals)
	}
	i := sort.SearchStrings(pkg.externals, name)
	if i < len(pkg.externals) && pkg.externals[i] == name {
		return
	}
	pkg.externals = slices.Insert(pkg.externals, i, name)
	pkg.externalsSortedLen = len(pkg.externals)
}

// exportAll adds names to the export list, leaving it sorted.  It is
// equivalent to calling exportSorted for each name in turn, which is what
// `(export 'a 'b ...)` did, but that spliced each name into the sorted list,
// moving every name after it: exporting n names cost O(n^2).  This sorts the
// new names once and merges them in one pass instead.  Like exportSorted it
// leaves a name that is already exported, and any duplicate Export put in the
// list, as it was, and adds a name repeated in names once.
func (pkg *Package) exportAll(names []string) {
	if len(names) == 0 {
		return
	}
	if len(names) == 1 {
		pkg.exportSorted(names[0])
		return
	}
	pkg.ensureWritable()
	if pkg.externalsSortedLen != len(pkg.externals) {
		slices.Sort(pkg.externals)
		pkg.externalsSortedLen = len(pkg.externals)
	}
	add := slices.Clone(names) // the caller keeps its slice
	slices.Sort(add)
	add = slices.Compact(add)
	n := 0
	for _, name := range add {
		if _, found := slices.BinarySearch(pkg.externals, name); !found {
			add[n] = name
			n++
		}
	}
	if n == 0 {
		return
	}
	add = add[:n]
	// Merge from the back into the grown list, so a package that exports in
	// many small calls does not copy its whole list on each one.
	m := len(pkg.externals)
	ext := slices.Grow(pkg.externals, n)[:m+n]
	i, j := m-1, n-1
	for k := m + n - 1; j >= 0; k-- {
		if i >= 0 && ext[i] > add[j] {
			ext[k] = ext[i]
			i--
		} else {
			ext[k] = add[j]
			j--
		}
	}
	pkg.externals = ext
	pkg.externalsSortedLen = len(ext)
}

// GetFunName returns the function name (if any) known to be bound to the given
// FID.
func (pkg *Package) GetFunName(fid string) string {
	if pkg.base != nil {
		if name, ok := pkg.slots.funs()[fid]; ok {
			return name
		}
		name, _ := pkg.base.funNames.Lookup(fid)
		return name
	}
	return pkg.funNames[fid]
}

// Put takes an LSymbol k and binds it to v in pkg.
// Use Nil() for the empty list. Binding a nil Go pointer panics.
//
// Put stores v as given: it takes no admission walk (see AddPackage and
// lisp/package_admit.go).  It is the write path every `set` reaches through
// LEnv.PutGlobal, where the value being bound belongs to the environment
// that is already evaluating it and LEnv.Put/PutGlobal have already taken
// the checked-mode ownership sighting — so a per-binding walk here would
// tax the interpreter's hot path to guard a transfer that is not happening.
// A Go caller that reaches around the environment to Put into a package
// another Runtime is serving is doing the cross-Runtime sharing AddPackage's
// snapshot exists to prevent, and owns the consequences.
func (pkg *Package) Put(k, v *LVal) *LVal {
	if k.Type != LSymbol {
		return Errorf("key is not a symbol: %v", k.Type)
	}
	if k.Str == TrueSymbol || k.Str == FalseSymbol {
		return Errorf("cannot rebind constant: %v", k.Str)
	}
	pkg.put(k, v)
	return Nil()
}

// Update takes an LSymbol k and updates the binding of k in pkg so that k is
// bound v.  If k is not bound in package an error is returned.
func (pkg *Package) Update(k, v *LVal) *LVal {
	if k.Type != LSymbol {
		return Errorf("key is not a symbol: %v", k.Type)
	}
	if k.Str == TrueSymbol || k.Str == FalseSymbol {
		return Errorf("cannot rebind constant: %v", k.Str)
	}
	_, ok := pkg.lookup(k.Str)
	if !ok {
		return Errorf("symbol not bound: %v (set! only mutates existing bindings; use set to create new ones)", k)
	}
	pkg.put(k, v)
	return Nil()
}

func (pkg *Package) put(k, v *LVal) {
	pkg.putName(k.Str, v)
}

// putName binds v to name without requiring the caller to allocate a symbol
// LVal for the key.  It is the registration fast path used by the LEnv.Add*
// methods and by UsePackage's import loop, which bind hundreds of names per
// environment; Put and Update funnel through it too, so the LFun name
// bookkeeping stays in one place.  Callers are responsible for the
// constant-rebind check Put performs — the Add* methods and UsePackage guard
// TrueSymbol/FalseSymbol explicitly before calling.
func (pkg *Package) putName(name string, v *LVal) {
	if pkg.base != nil {
		// A frozen package never thaws for a binding: a name the base
		// holds is a slot write, and any other name goes to the overlay.
		if !pkg.putSlot(name, v) {
			pkg.putNew(name, v)
		}
		return
	}
	pkg.ensureWritable()
	if idx := pkg.fids; idx != nil {
		var oldFID string
		var hadFun bool
		if old, ok := pkg.symbols[name]; ok {
			oldFID, hadFun = pkg.symbolFID(name, old)
		}
		if v.Type == LFun {
			fid := v.FID()
			if !hadFun || oldFID != fid {
				if hadFun {
					idx.record(fidWrite{fid: oldFID, name: name})
				}
				idx.record(fidWrite{fid: fid, name: name, add: true})
			}
		} else if hadFun {
			idx.record(fidWrite{fid: oldFID, name: name})
		}
	}
	if v.Type == LFun {
		pkg.funNames[v.FID()] = name
		if v.Package() == pkg.Name {
			pkg.setFunName(v, name)
		}
	}
	if pkg.lazy.inst != nil && pkg.symbols[name] == lazyPending {
		pkg.lazy.settle(pkg)
	}
	pkg.symbols[name] = v
}

// putSlot rebinds a name a frozen package ALREADY binds by writing only this
// VM's baseValues slot, without thawing, and reports whether it did.  It
// reports false, leaving the package untouched, for a name the shared index
// does not hold; the caller (putName) then binds it in this VM's slotOverlay.bindings
// overlay through putNew, which keeps the base too.  A function value's FID->name entry goes to this VM's slotOverlay.funNames
// overlay unless the shared base already records exactly that entry.  The
// observable effect is the thawed path's: the binding, the function's own
// name and GetFunName all read as they would after putName on a thawed copy.
// Docs, exports and the index stay shared, and so do other VMs' slots.
func (pkg *Package) putSlot(name string, v *LVal) bool {
	i, ok := pkg.base.index.Lookup(name)
	if !ok {
		return false
	}
	oldFID, hadFun := pkg.slotFID(i)
	pkg.slotFunWrite(name, v, oldFID, hadFun)
	pkg.ensureBaseValues()
	slot := pkg.baseValues.slot(i)
	// An overwrite settles the same pending binding as a first read.
	// Check its descriptor before the write can hide a lost instance.
	if *slot == nil && pkg.unfilledRef(i).index != 0 {
		pkg.lazy.settle(pkg)
	}
	*slot = v
	return true
}

// putNew binds a name the shared index of a frozen package does not hold,
// in this VM's slotOverlay.bindings overlay, without thawing (see slotOverlay.bindings).  As with
// putSlot, the observable effect is the thawed path's: the binding, the
// function's own name and GetFunName read as they would after putName on a
// thawed copy, and the base, other VMs' overlays and the template are
// untouched.
func (pkg *Package) putNew(name string, v *LVal) {
	var oldFID string
	var hadFun bool
	if old, ok := pkg.slots.bound()[name]; ok {
		oldFID, hadFun = identityFID(funIdentity(old))
	}
	pkg.slotFunWrite(name, v, oldFID, hadFun)
	o := pkg.slotsForWrite()
	if o.bindings == nil {
		o.bindings = make(map[string]*LVal, 1)
	}
	o.bindings[name] = v
}

// slotFunWrite records, in this VM's overlays of a frozen package, the
// function-name effects of binding v to name, where the old binding held a
// function with FID oldFID when hadFun is true.  It is putName's FID and
// function-name bookkeeping for a package that keeps its base: putSlot and
// putNew share it so a rebound name and a new name record the same entries.
func (pkg *Package) slotFunWrite(name string, v *LVal, oldFID string, hadFun bool) {
	if v.Type != LFun {
		if hadFun {
			pkg.setSlotFIDNames(fidWrite{fid: oldFID, name: name})
		}
		return
	}
	fid := v.FID()
	if !hadFun || oldFID != fid {
		if hadFun {
			pkg.setSlotFIDNames(fidWrite{fid: oldFID, name: name})
		}
		pkg.setSlotFIDNames(fidWrite{fid: fid, name: name, add: true})
	}
	if prev, ok := pkg.base.funNames.Lookup(fid); ok && prev == name {
		if o := pkg.slots; o != nil {
			delete(o.funNames, fid)
		}
	} else {
		o := pkg.slotsForWrite()
		if o.funNames == nil {
			o.funNames = make(map[string]string, 1)
		}
		o.funNames[fid] = name
	}
	if v.Package() == pkg.Name {
		pkg.setFunName(v, name)
	}
}

// setFunName records name as the display name of function v, which this
// package defines and has just bound to name (see funData.name).  The
// function data of a builtin a template shares with every VM is read by
// all of them, so its name goes to this package's sharedFunNames instead,
// which pkgFunName reads first; every VM then names the function as it would
// have with a private copy.
func (pkg *Package) setFunName(v *LVal, name string) {
	fd := v.funData()
	if !fd.shared {
		fd.name = name
		return
	}
	if pkg.sharedFunNames == nil {
		pkg.sharedFunNames = make(map[*funData]string, 1)
	}
	pkg.sharedFunNames[fd] = name
	sharedFunRenamed.Store(true)
}

// sharedFunRenamed is set, for the life of the process, the first time any
// VM renames a builtin that a template shares (setFunName).  pkgFunName runs
// on every function call, to name the stack frame, and until then it can
// read a shared builtin's name from its funData with no lookup in the
// package's sharedFunNames, which would cost a hash of the package name on
// every call.  Such a rename takes rebinding a kernel builtin in its own
// package, which programs almost never do; a process where one happens pays
// that lookup on calls of shared builtins from then on.
var sharedFunRenamed atomic.Bool
