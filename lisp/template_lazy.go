// Copyright © 2026 The ELPS authors

package lisp

import (
	"cmp"
	"errors"
	"math/bits"
	"slices"
	"sync/atomic"
)

// Lazy template instantiation.
//
// Template.NewVM does not rebuild the plan's value graph. It creates the
// runtime, the package shells and the root environment; every other object is
// created the first time something reaches it:
//
//   - a package slot, through Package.baseValue (unfrozen packages as well as
//     frozen ones get a plan base when the plan is lazy, so every package
//     binding starts unmaterialized);
//   - a sorted-map entry, through sortedmap.lookup/forceAll; and
//   - everything a materialized object points at (its cells, function data,
//     closure environment chain, map backing), because LVal, LEnv and funData
//     hold direct pointers.
//
// Each plan object is materialized at most once per VM: lazyInstance memoizes
// by plan index, so pointer identity is stable and objects shared between
// slots are shared in the VM exactly as in the source. Objects are allocated
// and memoized before any is filled, and fills run from an explicit work
// queue, so cycles close and arbitrarily deep values need no Go recursion.
//
// The plan is immutable after publication, so materializing late observes the
// same state as materializing at NewVM.
//
// Concurrency: materialization writes VM state from what look like reads
// (a symbol lookup, a sorted-map get). A VM is single-goroutine: the
// Template.NewVM contract. Checked builds (-tags elpscheck) detect an
// overlapping fill and panic; see lazyGuard.
//
// Retention: a package with unfilled slots, a sorted map with pending
// entries, the registered builtins and a runtime's unbuilt VM values
// (vmValueTable) keep their lazyInstance and therefore the plan and every
// object this VM has materialized alive. Packages and maps drop the
// reference once their last pending entry is filled, the VM values at the
// first VM value call, which builds their map, and the registered builtins
// never. A slot is filled only when it is read or written,
// even when prewarm built its value. A map entry is filled when it is read,
// written or deleted. When the map is built, fillBacking also fills each
// entry that needs no build and, in a VM that does not count its root reads,
// each entry whose value is already built.
// Package shells have independent allocations, with embedded lazy state and
// no slot storage until their first fill or write. A shared shell or slab of
// private slots would let one escaped package retain other packages' VM state.

// lazyPending marks a sorted-map entry or package binding that still needs
// materialization. The filling accessors replace it before a program can see it.
var lazyPending = &LVal{Type: LInvalid, Str: "lazy-pending"} //elpsvet:allow identity-only marker never returned to a program; the elpslazyread rule confines every table read that could see it

type lazyTask struct {
	kind uint8
	idx  int
}

const (
	lazyFillValue uint8 = iota
	lazyFillCells
	lazyFillEnv
	lazyFillFunction
	lazyFillBacking
)

type lazyInstance struct {
	p     *templatePlan
	rt    *Runtime
	queue []lazyTask
	// seen is non-nil in a VM that counts its root reads for the template's
	// hot set: one bit per plan value, set when the VM first reads the value
	// as a root.
	seen         []uint64
	values       lazyTable[*LVal]
	envs         lazyTable[*LEnv]
	functions    lazyTable[*funData]
	maps         lazyTable[*MapData]
	mapBackings  lazyTable[Map]
	bytes        lazyTable[*[]byte]
	cells        lazyTable[[]*LVal]
	byteBackings lazyTable[[]byte]
	mapsDone     lazyTable[bool]
	guard        lazyGuard
	reader       bool // the VM has counted a root read
	count        int
}

// noCopy lets go vet flag copies of a table, including its enclosing struct.
type noCopy struct{}

func (*noCopy) Lock()   {}
func (*noCopy) Unlock() {}

// lazyTable stores a VM's objects by plan index or package slot. Most
// requests touch few pages of a large plan (luthersystems/elps#944).
// Keep the first page's slice in the table. Only a second distinct page
// needs a page list sized for the whole plan.
//
// Do not copy a lazyTable by value. While it holds one page, pages points
// into one, so a copy would still read the original table's slice header.
type lazyTable[T any] struct {
	_     noCopy
	pages [][]T
	// When pages does not point here, one can hold a spare package page.
	// Keeping it here avoids another slice header in every VM table.
	one       [1][]T
	n         int
	firstSlot int // slot at pages[0][0], zero once the full list exists
	bits      uint8
	pairPages bool
}

// The VM object tables have one, two or three words per slot. These
// shifts keep their pages at 512 bytes or less. Go keeps the pointer
// map of a larger object in a header that pushes a power-of-two page into
// the next size class, about one eighth more memory. Larger pages also lose
// more when a VM's reads are spread over the plan.
const (
	lazyPageBits1 = 6
	lazyPageBits2 = 5
	lazyPageBits3 = 4
)

// init sizes the table for n slots. An untouched table needs no storage.
func (t *lazyTable[T]) init(n int, bits uint8) {
	t.n, t.bits = n, bits
}

// Eager and small packages have all their slots in one array. Use the
// full index as the offset so they never need a second page.
func (t *lazyTable[T]) initFlat(values []T) {
	t.init(len(values), bits.UintSize-1)
	t.one[0] = values
	t.pages = t.one[:]
}

func (t *lazyTable[T]) page(i int) []T {
	// Store the first slot so Package.slotValue can index a single
	// page with one subtraction and stay within Go's inlining budget.
	p := (i - t.firstSlot) >> t.bits
	if uint(p) >= uint(len(t.pages)) {
		return nil
	}
	return t.pages[p]
}

// A missing page only means zero inside the table. Check before looking
// up the page so a bad plan index cannot read as an unbuilt object.
func (t *lazyTable[T]) get(i int) T {
	if uint(i) >= uint(t.n) {
		panic("lazy table index out of range")
	}
	if page := t.page(i); page != nil {
		return page[i&(1<<t.bits-1)]
	}
	var zero T
	return zero
}

// slot returns the address of slot i, allocating its page on first use.
func (t *lazyTable[T]) slot(i int) *T {
	// Reject bad indices before addPage can change the page list.
	if uint(i) >= uint(t.n) {
		panic("lazy table index out of range")
	}
	page := t.page(i)
	if page == nil {
		page = t.addPage(i)
	}
	return &page[i&(1<<t.bits-1)]
}

func (t *lazyTable[T]) addPage(i int) []T {
	size := 1 << t.bits
	start := i &^ (size - 1)
	switch len(t.pages) {
	case 0:
		t.firstSlot = start
		t.pages = t.one[:]
	case 1:
		// The first page can be anywhere in the plan. Keep its slots
		// at the same addresses when the VM needs a second page.
		t.pages = make([][]T, (t.n+size-1)>>t.bits)
		t.pages[t.firstSlot>>t.bits] = t.one[0]
		t.one[0] = nil
		t.firstSlot = 0
	}
	n := min(size, t.n-start)
	var page []T
	switch {
	case t.one[0] != nil:
		// The package supplies the first page with the table. After
		// promotion a spare can serve any page, including the short last one.
		page = t.one[0][:n:n]
		t.one[0] = nil
	case t.pairPages && len(t.pages) > 2:
		// Scattered reads rarely hit adjacent pages. Save the second
		// half for the next page the VM actually touches.
		pair := make([]T, 2*size)
		page, t.one[0] = pair[:n:n], pair[size:]
	default:
		page = make([]T, n)
	}
	t.pages[(start-t.firstSlot)>>t.bits] = page
	return page
}

func (t *lazyTable[T]) set(i int, v T) { *t.slot(i) = v }

// lazyPackage is embedded in its package shell. The base describes its slots
// and resolves pending bindings by name after a thaw. All fields are cleared
// when the last binding settles, including the link to the VM's lazy instance.
type lazyPackage struct {
	inst    *lazyInstance
	base    *packageBase
	pending int
}

// lazySorted is a sorted map's link to the lazy instance.
type lazySorted struct {
	inst    *lazyInstance
	entries []templateBinding // sorted by name
	pending int
}

// ref returns the VM object for r, materializing it and everything it reaches.
// It is the read of a root (a package binding, a sorted-map entry or a
// registered builtin), so it is where a counting VM records what it read.
func (l *lazyInstance) ref(r templateRef) *LVal {
	if r.index == 0 {
		return r.shared
	}
	l.guard.enter()
	if l.seen != nil {
		l.readRoot(r.index - 1)
	}
	v := l.value(r.index - 1)
	l.drain()
	l.guard.leave()
	return v
}

func (l *lazyInstance) rootEnv(i int) *LEnv {
	l.guard.enter()
	e := l.env(i)
	l.drain()
	l.guard.leave()
	return e
}

func (l *lazyInstance) allocRef(r templateRef) *LVal {
	if r.index == 0 {
		return r.shared
	}
	return l.value(r.index - 1)
}

func (l *lazyInstance) drain() {
	for len(l.queue) > 0 {
		task := l.queue[len(l.queue)-1]
		l.queue = l.queue[:len(l.queue)-1]
		switch task.kind {
		case lazyFillValue:
			l.fillValue(task.idx)
		case lazyFillCells:
			c := l.cells.get(task.idx)
			for k, r := range l.p.cells[task.idx] {
				c[k] = l.allocRef(r)
			}
		case lazyFillEnv:
			l.fillEnv(task.idx)
		case lazyFillFunction:
			tf := &l.p.functions[task.idx]
			data := l.functions.get(task.idx)
			data.env = l.env(tf.env)
			if tf.captures != 0 {
				data.captures.values = l.allocRef(tf.values)
			}
		case lazyFillBacking:
			l.fillBacking(task.idx)
		}
	}
}

func (l *lazyInstance) value(i int) *LVal {
	slot := l.values.slot(i)
	if *slot != nil {
		return *slot
	}
	out := new(LVal)
	*slot = out
	l.count++
	l.queue = append(l.queue, lazyTask{lazyFillValue, i})
	return out
}

// fillValue writes the header of a destination value allocates for this VM.
func (l *lazyInstance) fillValue(i int) {
	tv := &l.p.values[i]
	header := tv.header
	if tv.hasView {
		v := tv.view
		header.Cells = l.cellGroup(v.storage)[v.offset : v.offset+v.length : v.offset+v.capacity]
	}
	switch tv.kind {
	case templateFunction:
		header.Native = l.function(tv.payload)
	case templateMapPayload:
		header.Native = l.mapData(tv.payload)
	case templateBytePayload:
		header.Native = l.byteData(tv.payload)
	case templateNativePayload:
		//elpsvet:allow-native lazy instantiation replays a payload the PLAN already holds: templateInventory.native admitted it at publication and checkNativeAffinity re-checked it at NewVM, so this store opens no channel the audit did not take
		header.Native = l.p.natives[tv.payload]
	}
	*l.values.get(i) = header //elps:mutates value allocated this private destination for this VM; only the fill queue has seen it before this store
}

func (l *lazyInstance) cellGroup(g int) []*LVal {
	slot := l.cells.slot(g)
	if *slot != nil {
		return *slot
	}
	c := make([]*LVal, len(l.p.cells[g]))
	*slot = c
	l.queue = append(l.queue, lazyTask{lazyFillCells, g})
	return c
}

func (l *lazyInstance) env(i int) *LEnv {
	if i == 0 {
		return nil
	}
	slot := l.envs.slot(i - 1)
	if *slot != nil {
		return *slot
	}
	te := &l.p.envs[i-1]
	e := &LEnv{ID: te.id, Runtime: l.rt, scopeHint: te.scopeHint}
	*slot = e
	l.queue = append(l.queue, lazyTask{lazyFillEnv, i - 1})
	return e
}

func (l *lazyInstance) fillEnv(i int) {
	te := &l.p.envs[i]
	e := l.envs.get(i)
	e.parent = l.env(te.parent)
	if len(te.bindings) > 0 {
		e.scope = newScopeTable(len(te.bindings))
		for _, b := range te.bindings {
			e.scope.appendNew(b.name, l.allocRef(b.value))
		}
	}
}

func (l *lazyInstance) function(i int) *funData {
	slot := l.functions.slot(i)
	if *slot != nil {
		return *slot
	}
	tf := &l.p.functions[i]
	data := new(funData)
	*data = tf.header
	*slot = data
	if tf.captures != 0 {
		captures := &builtinCaptures{code: tf.code, name: tf.name}
		data.captures = captures
		data.builtin = captures.call
	}
	l.queue = append(l.queue, lazyTask{lazyFillFunction, i})
	return data
}

func (l *lazyInstance) mapData(i int) *MapData {
	if l.mapsDone.get(i) {
		return l.maps.get(i)
	}
	l.mapsDone.set(i, true)
	m := l.p.maps[i]
	if m.nilData {
		return nil
	}
	out := new(MapData)
	l.maps.set(i, out)
	if m.backing != 0 {
		out.mapBacking = l.mapBacking(m.backing - 1)
	}
	return out
}

func (l *lazyInstance) mapBacking(i int) Map {
	if b := l.mapBackings.get(i); b != nil {
		return b
	}
	backing := &l.p.mapBackings[i]
	var m Map
	if backing.json {
		m = make(jsonMap, len(backing.entries))
	} else {
		sm := sortedmap{m: make(map[string]*LVal, len(backing.entries)), kt: backing.keyTables()}
		if backing.indexed {
			sm.lz = &lazySorted{}
		}
		m = sm
	}
	l.mapBackings.set(i, m)
	l.queue = append(l.queue, lazyTask{lazyFillBacking, i})
	return m
}

// fillBacking fills a map backing. JSON maps are filled eagerly (their entry
// storage is an interface map the decoder owns); sorted-map entries whose
// value is not yet materialized are left pending. A VM that counts its root
// reads (seen) leaves every per-VM entry pending, so that its read of an
// entry is counted even when prewarm, or another root, built the value.
func (l *lazyInstance) fillBacking(i int) {
	backing := &l.p.mapBackings[i]
	if backing.json {
		m, ok := l.mapBackings.get(i).(jsonMap)
		if !ok {
			panic("template: JSON map backing is not a jsonMap")
		}
		for _, entry := range backing.entries {
			m[entry.name] = l.allocRef(entry.value)
		}
		return
	}
	sm, ok := l.mapBackings.get(i).(sortedmap)
	if !ok {
		panic("template: sorted-map backing is not a sortedmap")
	}
	for _, kind := range backing.types {
		sm.kt.types[kind.key] = kind.kind
	}
	// Int-keyed entries are filled eagerly, as JSON maps are: the lazy
	// resolver (lazySorted) is keyed by string.
	for _, entry := range backing.ints {
		sm.kt.ints[entry.key] = l.allocRef(entry.value)
	}
	pending := 0
	for _, entry := range backing.entries {
		switch {
		case entry.value.index == 0:
			sm.m[entry.name] = entry.value.shared
		case l.values.get(entry.value.index-1) != nil && l.seen == nil:
			sm.m[entry.name] = l.values.get(entry.value.index - 1)
		default:
			sm.m[entry.name] = lazyPending
			pending++
		}
	}
	if pending > 0 && sm.lz != nil {
		// sortedmap is a value type; the lz pointer is shared by every copy.
		*sm.lz = lazySorted{inst: l, entries: backing.entries, pending: pending}
	}
}

func (l *lazyInstance) byteData(i int) *[]byte {
	if b := l.bytes.get(i); b != nil {
		return b
	}
	b := new([]byte)
	l.bytes.set(i, b)
	tb := l.p.bytes[i]
	if tb.backed {
		v := tb.view
		if l.byteBackings.get(v.storage) == nil {
			l.byteBackings.set(v.storage, append([]byte(nil), l.p.byteBackings[v.storage]...))
		}
		*b = l.byteBackings.get(v.storage)[v.offset : v.offset+v.length : v.offset+v.capacity]
	} else if tb.nonnil {
		*b = []byte{}
	}
	return b
}

// resolve returns the materialized value for a pending sorted-map key.
func (z *lazySorted) resolve(key string) *LVal {
	i, ok := slices.BinarySearchFunc(z.entries, key, func(b templateBinding, k string) int { return cmp.Compare(b.name, k) })
	if !ok {
		return nil
	}
	inst, ref := z.inst, z.entries[i].value
	z.pending--
	if z.pending == 0 {
		z.inst, z.entries = nil, nil
	}
	return inst.ref(ref)
}

func (p *templatePlan) instantiateLazy(config vmConfig) *LEnv {
	rt := p.runtime.newRuntime(config, len(p.packages))
	for _, payload := range p.natives {
		checkNativeAffinity(rt, payload)
	}
	l := &lazyInstance{p: p, rt: rt}
	l.values.init(len(p.values), lazyPageBits1)
	l.envs.init(len(p.envs), lazyPageBits1)
	l.functions.init(len(p.functions), lazyPageBits1)
	l.maps.init(len(p.maps), lazyPageBits1)
	l.mapsDone.init(len(p.maps), lazyPageBits1)
	l.mapBackings.init(len(p.mapBackings), lazyPageBits2)
	l.bytes.init(len(p.bytes), lazyPageBits1)
	l.cells.init(len(p.cells), lazyPageBits3)
	l.byteBackings.init(len(p.byteBackings), lazyPageBits3)
	if p.hot.counts() {
		l.seen = make([]uint64, len(p.hot.bits))
	}
	for i := range p.packages {
		pkg := &p.packages[i]
		var lazy lazyPackage
		if pkg.base.pending > 0 {
			lazy = lazyPackage{inst: l, base: pkg.base, pending: pkg.base.pending}
		}
		rt.Registry.packages[pkg.name] = &Package{Name: pkg.name, Doc: pkg.doc, seal: pkg.seal,
			base: pkg.base, lazy: lazy, unfrozenBase: pkg.unfrozen}
	}
	if p.builtins != nil {
		// Each registered builtin is built on its first lookup.
		rt.Registry.builtins.plan = p.builtins
		rt.Registry.builtins.lazy = l
	}
	if p.hasVMValues {
		// The map of VM values is built on the first VM value call.
		rt.vmValues = &vmValueTable{lazy: l, ref: p.vmValues}
	}
	if p.runtime.hasCurrentPackage {
		rt.Package = rt.Registry.packages[p.runtime.currentPackage]
	}
	root := l.rootEnv(p.root)
	if config.prewarm {
		l.prewarm()
	}
	if config.ctx != nil {
		root.evalCtx = config.ctx
	}
	return root
}

func (p *templatePlan) instantiate(opts []VMOption) (*LEnv, error) {
	var config vmConfig
	for _, opt := range opts {
		if opt == nil {
			return nil, errors.New("template: nil VM option")
		}
		opt(&config)
	}
	var env *LEnv
	if p.eager {
		env = p.instantiateEager(config)
	} else {
		env = p.instantiateLazy(config)
	}
	env.Runtime.SetStepBudget(config.stepBudget)
	return env, nil
}

// templateHotSet learns, across the VMs of one template, which plan values
// the VMs read, so that VMWithPrewarm builds ahead of time only what most VMs
// read. It is the only template state lazy VMs write. It holds counts and
// bits, never a pointer, and is written only through atomics, so VMs on
// different goroutines share it safely and no VM keeps another VM's memory
// alive.
//
// A VM reads template values through roots: a package binding, a sorted-map
// entry or a registered builtin, each read through lazyInstance.ref, which
// builds the root and everything it reaches. The set counts root reads, not
// built values, so prewarm cannot teach itself: a root that prewarm built
// counts only when the VM reads it. A counting VM counts each root once, and
// becomes a reader at its first root read. Prewarm builds a root that at
// least half of the readers read, so a VM that is made and never used (a
// pool's spare) does not lower the share. The first hotCountAll VMs count,
// then about one VM in hotCountEvery, chosen by a hash of the VM's number (see
// hotSample). So most VMs write only the count of VMs made, not the read
// counts.
//
// The counts halve each time the readers reach 2*hotWindow (decay). So a
// reader weighs half as much for each hotWindow readers after it, and when
// the VMs start to read other roots, the set follows within about hotWindow
// readers. The halving also bounds the counts, so counting never stops.
type templateHotSet struct {
	reads   []atomic.Uint32 // per plan value: counting VMs that read it as a root, decayed
	bits    []atomic.Uint64 // the roots VMWithPrewarm builds
	made    atomic.Uint64   // lazy VMs instantiated
	readers atomic.Uint64   // counting VMs that have read a root, decayed
	rebuilt atomic.Uint64   // readers when bits were last rebuilt
	busy    atomic.Bool     // a goroutine is rebuilding bits
}

const (
	// The first hotCountAll VMs count, so the set is learned from the start.
	hotCountAll = 64
	// After them, about one VM in hotCountEvery counts (see hotSample).
	hotCountEvery = 16
	// Bits are rebuilt when a VM is made and the readers have reached the
	// next power of two or the next multiple of hotRebuildEvery since the
	// last rebuild.
	hotRebuildEvery = 16
	// The counts halve when the readers reach 2*hotWindow. It is a multiple
	// of hotRebuildEvery, so the halving comes with a rebuild.
	hotWindow = 512
)

func newTemplateHotSet(n int) *templateHotSet {
	return &templateHotSet{reads: make([]atomic.Uint32, n), bits: make([]atomic.Uint64, (n+63)/64)}
}

// counts is called once per lazy VM, before its prewarm. It rebuilds bits
// when a rebuild is due, and reports whether the VM counts its root reads.
func (h *templateHotSet) counts() bool {
	h.maybeRebuild()
	made := h.made.Add(1)
	return made <= hotCountAll || hotSample(made)
}

// hotSample reports whether VM number made, after the first hotCountAll,
// counts: about one VM in hotCountEvery. It hashes made (the splitmix64
// finalizer), because a workload often repeats in the order the VMs are
// made. With made%hotCountEvery, a pool whose consumers cycle through 4
// endpoints gives every counting VM after the first hotCountAll the same
// endpoint.
func hotSample(made uint64) bool {
	made ^= made >> 30
	made *= 0xbf58476d1ce4e5b9
	made ^= made >> 27
	made *= 0x94d049bb133111eb
	made ^= made >> 31
	return made%hotCountEvery == 0
}

// maybeRebuild rebuilds bits when the readers have reached the next rebuild
// point, and first halves the counts when the readers have reached
// 2*hotWindow. A rebuild already running on another goroutine makes it
// return at once; a later VM rebuilds instead.
func (h *templateHotSet) maybeRebuild() {
	if h.readers.Load() < hotNextRebuild(h.rebuilt.Load()) || !h.busy.CompareAndSwap(false, true) {
		return
	}
	if readers := h.readers.Load(); readers >= hotNextRebuild(h.rebuilt.Load()) {
		if readers >= 2*hotWindow {
			readers = h.decay(readers)
		}
		h.rebuild(readers)
		h.rebuilt.Store(readers)
	}
	h.busy.Store(false)
}

// decay halves every count and returns the readers it leaves. VMs add to the
// counts while it runs, so it subtracts half of each count it loaded, and no
// read is lost. Only the goroutine that holds busy calls it.
func (h *templateHotSet) decay(readers uint64) uint64 {
	for i := range h.reads {
		if half := h.reads[i].Load() / 2; half > 0 {
			h.reads[i].Add(^(half - 1))
		}
	}
	return h.readers.Add(^(readers/2 - 1))
}

// hotNextRebuild returns the first number of readers after at that is a
// power of two or a multiple of hotRebuildEvery.
func hotNextRebuild(at uint64) uint64 {
	return min(uint64(1)<<bits.Len64(at), at/hotRebuildEvery*hotRebuildEvery+hotRebuildEvery)
}

// rebuild sets bits to the roots that at least half of the readers read.
// Only the goroutine that holds busy calls it.
func (h *templateHotSet) rebuild(readers uint64) {
	for w := range h.bits {
		var word uint64
		reads := h.reads[w*64 : min(w*64+64, len(h.reads))]
		for b := range reads {
			if n := uint64(reads[b].Load()); n > 0 && 2*n >= readers {
				word |= 1 << uint(b)
			}
		}
		if h.bits[w].Load() != word {
			h.bits[w].Store(word)
		}
	}
}

// readRoot counts a read of plan value i as a root, once per VM. The VM's
// first root read makes it a reader.
func (l *lazyInstance) readRoot(i int) {
	word, bit := &l.seen[i/64], uint64(1)<<(uint(i)%64)
	if *word&bit != 0 {
		return
	}
	*word |= bit
	if !l.reader {
		l.reader = true
		l.p.hot.readers.Add(1)
	}
	l.p.hot.reads[i].Add(1)
}

// prewarm builds every root in the hot set, and all they reach, in one queue
// drain (VMWithPrewarm).
func (l *lazyInstance) prewarm() {
	l.guard.enter()
	for w := range l.p.hot.bits {
		word := l.p.hot.bits[w].Load()
		for word != 0 {
			i := w*64 + bits.TrailingZeros64(word)
			word &= word - 1
			l.value(i)
		}
	}
	l.drain()
	l.guard.leave()
}
