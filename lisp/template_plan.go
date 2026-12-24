// Copyright © 2026 The ELPS authors

package lisp

import (
	"cmp"
	"errors"
	"fmt"
	"reflect"
	"slices"

	"github.com/luthersystems/elps/internal/packagetable"
)

// A template plan represents mutable VM state with immutable descriptors.
// Mutable references are one-based indices; only admitted immutable values
// have shared pointers. Destinations are allocated before references are fixed,
// so aliases and cycles need no discovery during instantiation.
type templateRef struct {
	shared *LVal
	index  int
}
type templateBinding struct {
	name  string
	value templateRef
}
type templateValue struct {
	header  LVal
	view    templateView
	payload int
	kind    uint8
	hasView bool
}

const (
	templatePlain uint8 = iota
	templateFunction
	templateMapPayload
	templateBytePayload
	templateNativePayload
)

type templateEnv struct {
	bindings  []templateBinding
	parent    int
	id        uint
	scopeHint int
}
type templateFunctionData struct {
	values   templateRef
	code     func(*LEnv, *LVal, *LVal) *LVal
	name     string
	header   funData
	env      int
	captures int
}
type templateMap struct {
	backing int // one-based; zero is a nil implementation
	nilData bool
}
type templateKeyType struct {
	key  string
	kind keytype
}
type templateMapBacking struct {
	entries []templateBinding
	// ints are a stock map's int-keyed entries, sorted by key (#733).  They
	// are never left pending by a lazy instance: see keyTables.ints.
	ints    []templateIntBinding
	types   []templateKeyType
	json    bool
	indexed bool // some entry is a per-VM value (index != 0)
}
type templateMapIdentity struct {
	values, types uintptr
	json          bool
}

// keyTables returns fresh side tables sized for the backing's symbol-key
// types and int entries; a table the source never allocated stays nil.
func (b *templateMapBacking) keyTables() *keyTables {
	kt := &keyTables{}
	if len(b.types) != 0 {
		kt.types = make(typemap, len(b.types))
	}
	if len(b.ints) != 0 {
		kt.ints = make(map[int]*LVal, len(b.ints))
	}
	return kt
}

// templateIntBinding is one int-keyed entry of a stock sorted map.
type templateIntBinding struct {
	value templateRef
	key   int
}
type templateBytes struct {
	view           templateView
	nonnil, backed bool
}

type templateStringPair struct{ key, value string }

// templatePackage describes one package.  An unfrozen package is rebuilt per
// VM from bindings, funNames, symbolDocs and externals.  A frozen package
// (TemplateWithFrozenPackages) instead has a base, built once at publication
// and SHARED by every VM the plan instantiates; base.bindings describes its
// slot values, resolved per VM into Package.baseValues on first fill or write.
type templatePackage struct {
	base                 *packageBase
	seal                 *packageSeal
	name, doc            string
	bindings             []templateBinding
	funNames, symbolDocs []templateStringPair
	// fidNames is an eager unfrozen package's FID index, which each VM's
	// index reads under its own overlay.
	fidNames  packagetable.Lists
	externals []string
	unfrozen  bool // a lazy plan's base for a package not named frozen
}
type templatePlan struct {
	hot               *templateHotSet // what the plan's lazy VMs read, for VMWithPrewarm; nil for an eager plan
	values            []templateValue
	envs              []templateEnv
	functions         []templateFunctionData
	maps              []templateMap
	mapBackings       []templateMapBacking
	bytes             []templateBytes
	byteBackings      [][]byte
	natives           []any
	cells             [][]templateRef
	packages          []templatePackage
	builtins          *templateBuiltins // the builtin registry; nil when empty
	vmValues          templateRef       // the runtime's map of VM values
	runtime           templateRuntime
	root, numCaptures int
	eager             bool // TemplateWithEagerInstantiation
	hasVMValues       bool // the runtime has a map of VM values
}
type templateCompiler struct {
	err         error
	onThaw      func(pkg string)
	storage     *templateStorage
	values      map[*LVal]int
	envs        map[*LEnv]int
	sealed      map[*LVal]bool
	functions   map[*funData]int
	maps        map[*MapData]int
	mapBackings map[templateMapIdentity]int
	bytes       map[*[]byte]int
	natives     map[any]int
	// shared holds the plan's own copy of each builtin every VM shares,
	// indexed as the inventory's sharedQueue (templateSharesBuiltin).
	shared []*LVal
	// packages is the source's registry, read for the names its VM bound
	// to builtins it shares (publishedName).
	packages   map[string]*Package
	cellsReady []bool
	plan       templatePlan
}

// compileTemplate consumes the quiescent source and temporary storage inventory.
// No source identity maps, queues, environments, packages or mutable backings
// escape this call. storage.bytes already owns independent byte-group copies.
func compileTemplate(env *LEnv, inventory *templateInventory) (templatePlan, error) {
	storage := inventory.storage()
	// Admission assigned every private identity before compilation. Reuse that
	// closed index: compilation cannot discover an unvalidated graph edge.
	c := templateCompiler{storage: storage, values: inventory.values, envs: inventory.envs, sealed: inventory.sealed,
		functions: make(map[*funData]int), maps: make(map[*MapData]int, len(inventory.maps)), bytes: make(map[*[]byte]int, len(inventory.byteSeen)), natives: make(map[any]int),
		mapBackings: make(map[templateMapIdentity]int), cellsReady: make([]bool, len(storage.cells))}
	c.packages = env.Runtime.Registry.packages
	c.shared = c.sharedBuiltins(inventory)
	c.plan.values = make([]templateValue, len(inventory.valueQueue))
	c.plan.envs = make([]templateEnv, len(inventory.envQueue))
	c.plan.maps = make([]templateMap, 0, len(inventory.maps))
	c.plan.bytes = make([]templateBytes, 0, len(inventory.byteSeen))
	c.plan.packages = make([]templatePackage, 0, len(env.Runtime.Registry.packages))
	c.plan.runtime = snapshotTemplateRuntime(env.Runtime)
	c.plan.eager = inventory.config.eager
	c.onThaw = inventory.config.thawHook
	if !c.plan.eager {
		// Only lazy VMs count root reads and prewarm.
		c.plan.hot = newTemplateHotSet(len(inventory.valueQueue))
	}
	c.plan.cells = make([][]templateRef, len(storage.cells))
	c.plan.byteBackings = storage.bytes
	c.plan.root = c.env(env)
	for _, name := range sortedTemplateKeys(env.Runtime.Registry.packages) {
		pkg := env.Runtime.Registry.packages[name]
		c.plan.packages = append(c.plan.packages, c.packageDescriptor(pkg, inventory.config.frozen[name]))
	}
	if len(inventory.builtins) > 0 {
		entries := make([]templateBuiltin, len(inventory.builtins))
		for i, fn := range inventory.builtins {
			entries[i] = templateBuiltin{rec: fn.funData().reg, value: c.ref(fn)}
		}
		c.plan.builtins = &templateBuiltins{entries: entries, unbound: env.Runtime.Registry.builtins.mayHaveUnbound()}
	}
	if inventory.vmValues != nil {
		c.plan.vmValues, c.plan.hasVMValues = c.ref(inventory.vmValues), true
	}
	for index, env := range inventory.envQueue {
		c.plan.envs[index] = templateEnv{id: env.ID, parent: c.env(env.parent), bindings: c.scopeBindings(env.scope), scopeHint: env.scopeHint}
	}
	for index, source := range inventory.valueQueue {
		value, err := c.value(source)
		if err != nil {
			return templatePlan{}, err
		}
		c.plan.values[index] = value
	}
	if c.err != nil {
		return templatePlan{}, c.err
	}
	return c.plan, nil
}

func templateStringPairs(values map[string]string) []templateStringPair {
	if len(values) == 0 {
		return nil
	}
	out := make([]templateStringPair, 0, len(values))
	for key, value := range values {
		out = append(out, templateStringPair{key: key, value: value})
	}
	slices.SortFunc(out, func(a, b templateStringPair) int { return cmp.Compare(a.key, b.key) })
	return out
}

// packageDescriptor describes one package.  For a frozen package every map
// and slice in its base is freshly allocated here and never written again:
// the base is published with the plan and read concurrently by every VM.
func (c *templateCompiler) packageDescriptor(pkg *Package, frozen bool) templatePackage {
	// Borrow unfrozen source maps only for construction. Every descriptor and
	// base below takes its own snapshot before publication.
	symbols, funNames, symbolDocs := pkg.symbols, pkg.funNames, pkg.symbolDocs
	if pkg.base != nil || pkg.lazy.inst != nil {
		symbols, funNames, symbolDocs = pkg.symbolTable(), pkg.funNameTable(), pkg.symbolDocTable()
	}
	fidNames := pkg.fidNameLists()
	// A lazy plan gives every package a base, so each binding can start
	// unmaterialized; an eager plan rebuilds unfrozen packages per VM.
	if !frozen && c.plan.eager {
		return templatePackage{
			name: pkg.Name, doc: pkg.Doc, bindings: c.bindings(symbols),
			funNames: templateStringPairs(funNames), symbolDocs: templateStringPairs(symbolDocs),
			fidNames:  fidNames,
			externals: pkg.Externals(),
			seal:      pkg.seal,
		}
	}
	bindings := c.bindings(symbols)
	index := make(map[string]int, len(bindings))
	pending := 0
	for i, binding := range bindings {
		index[binding.name] = i
		if binding.value.index != 0 {
			pending++
		}
	}
	base := &packageBase{
		bindings:   bindings,
		pending:    pending,
		index:      packagetable.AdoptMap(index), // built above, referenced nowhere else
		funNames:   packagetable.NewMap(funNames),
		fidNames:   fidNames, // built for this publication, referenced nowhere else
		symbolDocs: packagetable.NewMap(symbolDocs),
		externals:  packagetable.AdoptStrings(pkg.Externals()), // Externals returns a private copy
		onThaw:     c.onThaw,
	}
	base.publish()
	return templatePackage{base: base, name: pkg.Name, doc: pkg.Doc, seal: pkg.seal, unfrozen: !frozen}
}

func (c *templateCompiler) ref(v *LVal) templateRef {
	if v == nil || isSingleton(v) {
		return templateRef{shared: v}
	}
	if v.sealed && sealableNodeType(v.Type) {
		if c.sealed[v] {
			return templateRef{shared: v}
		}
	} else if index, ok := c.values[v]; index > 0 && index <= len(c.plan.values) {
		return templateRef{index: index}
	} else if ok && index < 0 && -index <= len(c.shared) {
		return templateRef{shared: c.shared[-index-1]}
	}
	if c.err == nil {
		c.err = errors.New("template: value missing admitted identity")
	}
	return templateRef{}
}

// templateSharesBuiltin reports whether a template gives every VM one
// shared copy of the function value v instead of a copy per VM
// (luthersystems/elps#1039).  It is true for a Go builtin, special operator
// or macro that captured no environment and no explicit captures, and whose
// formals and body cells are all sealed with no hidden capacity.
//
// Such a value holds no VM state: its funData is fixed at construction (the
// ownership checker exempts the same values for the same reason, allowlist
// entry 3 in ownership_check_elpscheck.go), its Go function is already shared
// with every VM once the builtin policy approves it, and its cells are
// already shared program storage.  The one field a VM writes is the display
// name a binding records (funData.name); a shared copy records it in the VM
// instead (Package.sharedFunNames).  Copying such a value into each VM bought
// nothing, and it was most of what a substrate VM copied: in a ui-core
// phylum transaction, 16 of the 21 function values a VM built.
//
// A captured builtin with frozen captures (freezeCaptures) holds no VM state
// either, and every header of it is shared, whoever built the header's cells.
// So sharedBuiltins never demotes one.
//
// Admission (valNode) and compilation (ref) both ask it, so a value it
// accepts is never given a per-VM index.
func templateSharesBuiltin(v *LVal) bool {
	if v.Type != LFun {
		return false
	}
	if v.frozenCaptures() {
		return true
	}
	fd, ok := v.Native.(*funData)
	if !ok || fd == nil || fd.builtin == nil || fd.env != nil || fd.captures != nil {
		return false
	}
	// The same test as valNode's fast path for shared function cells: the
	// copy keeps the source's cell slice, so every cell must already be
	// immutable program storage and a Go caller must not be able to append
	// into a capacity tail.
	if cap(v.Cells) != len(v.Cells) {
		return false
	}
	for _, cell := range v.Cells {
		if cell != nil && !cell.sealed {
			return false
		}
	}
	return true
}

// sharedBuiltins returns the plan's own copies of the builtins in the
// inventory's sharedQueue, which templateSharesBuiltin accepted, in the same
// order.  The copies, not the source values, are shared, so that the plan
// does not alias the source VM, which may keep running and rebind them.  Each
// is copied as a per-VM copy would be (the header without its macro
// expansion record, and the function data with a private definition
// location) and its funData is marked shared, so that bindings record its
// display name per VM.  Headers that shared a funData in the source share its
// copy, as per-VM copies do.
//
// A funData is shared whole or not at all.  When the source also reaches it
// through a header that is copied per VM (one whose cells are not all sealed,
// which a Copy of a builtin can be), every header of it is demoted to a
// per-VM copy here, before the plan's value table is sized, so that all its
// headers keep one funData in each VM and a rename through one names them
// all, as before.
//
// The copies are carved from two slabs, so that publication pays a fixed
// number of allocations however many builtins the source binds.  The slabs
// live as long as the plan or any VM that still holds one of the builtins.
func (c *templateCompiler) sharedBuiltins(s *templateInventory) []*LVal {
	if len(s.sharedQueue) == 0 {
		return nil
	}
	copies := make(map[*funData]*funData, len(s.sharedQueue))
	for _, v := range s.sharedQueue {
		fd, _ := v.Native.(*funData) // templateSharesBuiltin checked the type
		copies[fd] = nil
	}
	var demoted *funData // marks, in copies, a funData also reached per VM
	for _, v := range s.valueQueue {
		// Only a function value carries a *funData payload.
		if fd, ok := v.Native.(*funData); ok {
			if _, shared := copies[fd]; shared {
				if demoted == nil {
					demoted = new(funData)
				}
				copies[fd] = demoted
			}
		}
	}
	demote := demoted != nil
	if demote {
		kept := s.sharedQueue[:0]
		for _, v := range s.sharedQueue {
			fd, _ := v.Native.(*funData)
			if copies[fd] != nil {
				s.values[v] = len(s.valueQueue) + 1
				s.valueQueue = append(s.valueQueue, v)
				continue
			}
			kept = append(kept, v)
			s.values[v] = -len(kept)
		}
		s.sharedQueue = kept
		for fd, d := range copies {
			if d != nil {
				delete(copies, fd)
			}
		}
	}
	out := make([]*LVal, len(s.sharedQueue))
	headers := make([]LVal, len(s.sharedQueue))
	data := make([]funData, 0, len(s.sharedQueue))
	for i, v := range s.sharedQueue {
		fd, _ := v.Native.(*funData)
		d := copies[fd]
		if d == nil {
			data = append(data, *fd)
			d = &data[len(data)-1]
			d.loc = fd.loc.Copy()
			d.name = c.publishedName(fd)
			d.shared = true
			copies[fd] = d
		}
		headers[i] = *v
		headers[i].Native = d //elps:mutates the plan's own header in the slab allocated above, before publication; no VM or source holds it yet
		headers[i].setMacroExp(nil)
		out[i] = &headers[i]
	}
	// Captures refer to other shared copies, so they are filled in once all
	// the copies exist.
	for i := range data {
		if d := &data[i]; d.captures != nil {
			d.captures = &builtinCaptures{
				values: frozenCapturesCopy(d.captures.values, s, out),
				code:   d.captures.code, name: d.captures.name, frozen: true,
			}
			d.builtin = d.captures.call
		}
	}
	return out
}

// frozenCapturesCopy returns the captures v of a frozen builtin with each
// builtin among them replaced by its shared copy in out, so that the plan
// does not reach the source VM through them.  Sealed values stay as they are.
// freezeCaptures accepts one capture or a flat list of them, so there is
// nothing deeper to copy.
func frozenCapturesCopy(v *LVal, s *templateInventory, out []*LVal) *LVal {
	shared := func(capture *LVal) *LVal {
		if capture.frozenCaptures() {
			return out[-s.values[capture]-1]
		}
		return capture
	}
	if v == nil {
		return nil
	}
	if frozenCapture(v) {
		return shared(v)
	}
	return &LVal{Type: LSExpr, quoted: v.quoted, Cells: Cells(v.Cells).Map(shared)}
}

// publishedName returns the display name (funData.name) to publish for
// function data fd.  It is fd.name, unless the source is itself a VM of a
// template that shares fd and has renamed it since: that VM recorded the
// name in the defining package instead (Package.setFunName).
func (c *templateCompiler) publishedName(fd *funData) string {
	if fd.shared {
		if pkg := c.packages[fd.pkg]; pkg != nil {
			if name, ok := pkg.sharedFunNames[fd]; ok {
				return name
			}
		}
	}
	return fd.name
}

func (c *templateCompiler) env(env *LEnv) int {
	if env == nil {
		return 0
	}
	if index := c.envs[env]; index > 0 && index <= len(c.plan.envs) {
		return index
	}
	if c.err == nil {
		c.err = errors.New("template: environment missing admitted identity")
	}
	return 0
}
func (c *templateCompiler) bindings(values map[string]*LVal) []templateBinding {
	// Sort the final descriptors, avoiding temporary keys and a second map
	// lookup per entry. Preserve the existing lexicographic descriptor order,
	// and therefore the order in which each instance populates its maps.
	out := make([]templateBinding, 0, len(values))
	for name, value := range values {
		out = append(out, templateBinding{name: name, value: c.ref(value)})
	}
	sortTemplateBindings(out)
	return out
}

// scopeBindings is bindings for a lexical scope.  The descriptors are sorted
// by name like every other, so each instance builds its scopes in the same
// order however the source scope was populated.
func (c *templateCompiler) scopeBindings(values scopeTable) []templateBinding {
	out := make([]templateBinding, 0, values.len())
	values.each(func(name string, v *LVal) bool {
		out = append(out, templateBinding{name: name, value: c.ref(v)})
		return true
	})
	sortTemplateBindings(out)
	return out
}

func sortTemplateBindings(bindings []templateBinding) {
	slices.SortFunc(bindings, func(a, b templateBinding) int { return cmp.Compare(a.name, b.name) })
}
func (c *templateCompiler) function(fd *funData) int {
	if index, ok := c.functions[fd]; ok {
		return index
	}
	index := len(c.plan.functions)
	c.functions[fd] = index
	function := templateFunctionData{header: *fd, env: c.env(fd.env)}
	function.header.env = nil
	// Definition locations affect errors at function-body entry. Unlike the
	// transient environment register, retain an owned immutable snapshot (#624).
	function.header.loc = fd.loc.Copy()
	function.header.captures = nil
	// A shared funData reached here was demoted (sharedBuiltins): each VM
	// gets its own copy again, which it may write, under the name the source
	// VM last gave it.
	function.header.name = c.publishedName(fd)
	function.header.shared = false
	if fd.captures != nil {
		c.plan.numCaptures++
		function.captures = c.plan.numCaptures
		function.values = c.ref(fd.captures.values)
		function.code = fd.captures.code
		function.name = fd.captures.name
		function.header.builtin = nil
	}
	c.plan.functions = append(c.plan.functions, function)
	return index
}
func (c *templateCompiler) value(v *LVal) (templateValue, error) {
	header := &LVal{}
	*header = *v
	header.Native = nil
	header.setMacroExp(nil)
	out := templateValue{}
	switch v.Type {
	case LFun:
		out.kind = templateFunction
		fd, ok := v.Native.(*funData)
		if !ok {
			return out, errors.New("template: function has no function data")
		}
		out.payload = c.function(fd)
	case LNative:
		out.kind = templateNativePayload
		out.payload = c.native(v.Native)
	default:
		switch payload := v.Native.(type) {
		case nil:
		case *MapData:
			out.kind = templateMapPayload
			index, err := c.mapData(payload)
			if err != nil {
				return out, err
			}
			out.payload = index
		case *[]byte:
			out.kind = templateBytePayload
			out.payload = c.byteData(payload)
		default:
			out.kind = templateNativePayload
			out.payload = c.native(payload)
		}
	}
	if view, ok := c.storage.cellViews[v]; ok {
		out.hasView = true
		out.view = view
		header.Cells = nil
		if !c.cellsReady[view.storage] {
			c.cellsReady[view.storage] = true
			source := c.storage.cells[view.storage]
			refs := make([]templateRef, len(source))
			for i, value := range source {
				refs[i] = c.ref(value)
			}
			c.plan.cells[view.storage] = refs
		}
	} else if cap(v.Cells) > 0 {
		// Only a function's immutable body/formals have unindexed backing.
		if v.Type != LFun || cap(v.Cells) != len(v.Cells) {
			return out, errors.New("template: cells missing admitted storage identity")
		}
		for _, value := range v.Cells {
			if ref := c.ref(value); ref.index != 0 {
				return out, errors.New("template: mutable cells missing storage identity")
			}
		}
		header.Cells = v.Cells[:len(v.Cells):len(v.Cells)]
	} else if v.Cells != nil {
		// Preserve nil-versus-empty observations by host callbacks without
		// retaining a source array hidden behind a zero-capacity view.
		header.Cells = Cells{}
	} else {
		header.Cells = nil
	}
	out.header = *header
	return out, nil
}
func (c *templateCompiler) native(payload any) int {
	memo := payload != nil && reflect.TypeOf(payload).Kind() == reflect.Pointer
	if memo {
		if index, ok := c.natives[payload]; ok {
			return index
		}
	}
	index := len(c.plan.natives)
	c.plan.natives = append(c.plan.natives, payload)
	if memo {
		c.natives[payload] = index
	}
	return index
}
func (c *templateCompiler) byteData(payload *[]byte) int {
	if index, ok := c.bytes[payload]; ok {
		return index
	}
	index := len(c.plan.bytes)
	c.bytes[payload] = index
	view, backed := c.storage.byteViews[payload]
	if cap(*payload) > 0 && !backed {
		if c.err == nil {
			c.err = errors.New("template: bytes missing admitted storage identity")
		}
		return 0
	}
	c.plan.bytes = append(c.plan.bytes, templateBytes{view: view, backed: backed, nonnil: *payload != nil})
	return index
}
func (c *templateCompiler) mapData(source *MapData) (int, error) {
	if index, ok := c.maps[source]; ok {
		return index, nil
	}
	index := len(c.plan.maps)
	c.maps[source] = index
	c.plan.maps = append(c.plan.maps, templateMap{})
	if source == nil {
		c.plan.maps[index].nilData = true
		return index, nil
	}
	if source.mapBacking == nil {
		return index, nil
	}
	var id templateMapIdentity
	var backing templateMapBacking
	switch sourceMap := source.mapBacking.(type) {
	case sortedmap:
		id = templateMapIdentity{values: reflect.ValueOf(sourceMap.m).Pointer(), types: reflect.ValueOf(sourceMap.kt).Pointer()}
		if existing := c.mapBackings[id]; existing != 0 {
			c.plan.maps[index].backing = existing
			return index, nil
		}
		sourceMap.forceAll()
		backing.entries = c.bindings(sourceMap.m)
		for _, entry := range backing.entries {
			backing.indexed = backing.indexed || entry.value.index != 0
		}
		if im := sourceMap.ints(); len(im) != 0 {
			backing.ints = make([]templateIntBinding, 0, len(im))
			for _, key := range sortedIntKeys(im) {
				backing.ints = append(backing.ints, templateIntBinding{key: key, value: c.ref(im[key])})
			}
		}
		backing.types = make([]templateKeyType, 0, len(sourceMap.typemap()))
		for key, kind := range sourceMap.typemap() {
			backing.types = append(backing.types, templateKeyType{key: key, kind: kind})
		}
		slices.SortFunc(backing.types, func(a, b templateKeyType) int { return cmp.Compare(a.key, b.key) })
	case jsonMap:
		id = templateMapIdentity{values: reflect.ValueOf(sourceMap).Pointer(), json: true}
		if existing := c.mapBackings[id]; existing != 0 {
			c.plan.maps[index].backing = existing
			return index, nil
		}
		backing.json = true
		backing.entries = make([]templateBinding, 0, len(sourceMap))
		for key, value := range sourceMap {
			backing.entries = append(backing.entries, templateBinding{name: key, value: c.ref(jsonMapLVal(value))})
		}
		sortTemplateBindings(backing.entries)
	default:
		return index, fmt.Errorf("template: map backing %T is not interpreter-owned", source.mapBacking)
	}
	c.plan.mapBackings = append(c.plan.mapBackings, backing)
	c.mapBackings[id] = len(c.plan.mapBackings)
	c.plan.maps[index].backing = len(c.plan.mapBackings)
	return index, nil
}

type templateInstance struct {
	values       []*LVal
	envs         []*LEnv
	functions    []*funData
	captures     []*builtinCaptures
	maps         []*MapData
	bytes        []*[]byte
	cells        [][]*LVal
	byteBackings [][]byte
}

// Individual objects preserve ordinary escape lifetimes. In particular, a
// scalar does not retain function headers or environments from a shared slab.
func templateObjects[T any](n int) []*T {
	refs := make([]*T, n)
	for i := range refs {
		refs[i] = new(T)
	}
	return refs
}
func (i *templateInstance) ref(ref templateRef) *LVal {
	if ref.index == 0 {
		return ref.shared
	}
	return i.values[ref.index-1]
}
func (i *templateInstance) env(index int) *LEnv {
	if index == 0 {
		return nil
	}
	return i.envs[index-1]
}

// instantiateEager rebuilds the whole value graph (TemplateWithEagerInstantiation).
func (p *templatePlan) instantiateEager(config vmConfig) *LEnv {
	rt := p.runtime.newRuntime(config, len(p.packages))
	instance := templateInstance{
		values: templateObjects[LVal](len(p.values)), envs: templateObjects[LEnv](len(p.envs)),
		functions: templateObjects[funData](len(p.functions)), captures: templateObjects[builtinCaptures](p.numCaptures),
		maps: templateObjects[MapData](len(p.maps)), bytes: templateObjects[[]byte](len(p.bytes)),
		cells: make([][]*LVal, len(p.cells)), byteBackings: make([][]byte, len(p.byteBackings)),
	}
	for group, refs := range p.cells {
		instance.cells[group] = make([]*LVal, len(refs))
		for slot, ref := range refs {
			instance.cells[group][slot] = instance.ref(ref)
		}
	}
	for group, source := range p.byteBackings {
		instance.byteBackings[group] = append([]byte(nil), source...)
	}
	for index, bytes := range p.bytes {
		if bytes.backed {
			v := bytes.view
			*instance.bytes[index] = instance.byteBackings[v.storage][v.offset : v.offset+v.length : v.offset+v.capacity]
		} else if bytes.nonnil {
			*instance.bytes[index] = []byte{}
		}
	}
	// Admission accepts only immutable native payloads. Even a payload also
	// implementing NativeCloner is shared; construction runs no host clone code.
	for _, payload := range p.natives {
		checkNativeAffinity(rt, payload)
	}
	for index, env := range p.envs {
		instance.envs[index].ID = env.id
		instance.envs[index].Runtime = rt
		instance.envs[index].parent = instance.env(env.parent)
		instance.envs[index].scopeHint = env.scopeHint
		if len(env.bindings) > 0 {
			instance.envs[index].scope = newScopeTable(len(env.bindings))
		}
		for _, binding := range env.bindings {
			instance.envs[index].scope.appendNew(binding.name, instance.ref(binding.value))
		}
	}
	for index, function := range p.functions {
		data := instance.functions[index]
		*data = function.header
		data.env = instance.env(function.env)
		if function.captures != 0 {
			captures := instance.captures[function.captures-1]
			*captures = builtinCaptures{values: instance.ref(function.values), code: function.code, name: function.name}
			data.captures = captures
			data.builtin = captures.call
		}
	}
	mapBackings := make([]Map, len(p.mapBackings))
	for index, backing := range p.mapBackings {
		if backing.json {
			m := make(jsonMap, len(backing.entries))
			mapBackings[index] = m
			for _, entry := range backing.entries {
				m[entry.name] = instance.ref(entry.value)
			}
		} else {
			m := sortedmap{m: make(map[string]*LVal, len(backing.entries)), kt: backing.keyTables()}
			mapBackings[index] = m
			for _, kind := range backing.types {
				m.kt.types[kind.key] = kind.kind
			}
			for _, entry := range backing.entries {
				m.m[entry.name] = instance.ref(entry.value)
			}
			for _, entry := range backing.ints {
				m.kt.ints[entry.key] = instance.ref(entry.value)
			}
		}
	}
	for index, m := range p.maps {
		if m.nilData {
			instance.maps[index] = nil
		} else if m.backing != 0 {
			instance.maps[index].mapBacking = mapBackings[m.backing-1]
		}
	}
	// Every identity already exists; patching these headers closes all cycles.
	for index, value := range p.values {
		out := &LVal{}
		*out = value.header
		if value.hasView {
			v := value.view
			out.Cells = instance.cells[v.storage][v.offset : v.offset+v.length : v.offset+v.capacity]
		}
		switch value.kind {
		case templateFunction:
			out.Native = instance.functions[value.payload]
		case templateMapPayload:
			out.Native = instance.maps[value.payload]
		case templateBytePayload:
			out.Native = instance.bytes[value.payload]
		case templateNativePayload:
			//elpsvet:allow-native instantiation replays a payload the PLAN already holds: templateInventory.native admitted it at publication (a marked immutable struct value, a scalar, or one the embedder approved), and checkNativeAffinity re-checks it above, so this store opens no channel the audit did not already take
			out.Native = p.natives[value.payload]
		}
		*instance.values[index] = *out //elps:mutates templateObjects allocated these private destinations for this instance; no source or published VM points to them
	}
	// A frozen package's tables are not copied: it reads the plan's shared
	// base, and only its slot values are per VM, one table per package so
	// a retained package cannot keep another package's values alive. Every
	// other package is rebuilt unfrozen and unpublished; only these
	// constructors may initialize its tables without the write gate.
	for _, pkg := range p.packages {
		if pkg.base != nil {
			values := make([]*LVal, len(pkg.base.bindings))
			for slot, binding := range pkg.base.bindings {
				values[slot] = instance.ref(binding.value)
			}
			// Coallocate the header only for eager frozen packages. Lazy
			// packages need no table at all until their first fill or write.
			out := new(struct {
				pkg   Package
				table lazyTable[*LVal]
			})
			out.table.initFlat(values)
			out.pkg = Package{Name: pkg.name, Doc: pkg.doc, seal: pkg.seal, base: pkg.base, baseValues: &out.table}
			rt.Registry.packages[pkg.name] = &out.pkg
			continue
		}
		out := &Package{Name: pkg.name, Doc: pkg.doc, symbols: make(map[string]*LVal, len(pkg.bindings)), funNames: make(map[string]string, len(pkg.funNames))}
		out.seal = pkg.seal
		for _, binding := range pkg.bindings {
			out.symbols[binding.name] = instance.ref(binding.value)
		}
		for _, name := range pkg.funNames {
			out.funNames[name.key] = name.value
		}
		out.fids = &fidIndex{base: pkg.fidNames}
		if len(pkg.symbolDocs) > 0 {
			out.symbolDocs = make(map[string]string, len(pkg.symbolDocs))
			for _, doc := range pkg.symbolDocs {
				out.symbolDocs[doc.key] = doc.value
			}
		}
		if len(pkg.externals) > 0 {
			out.externals = append([]string(nil), pkg.externals...)
		}
		rt.Registry.packages[out.Name] = out
	}
	if p.builtins != nil {
		rt.Registry.builtins.plan = p.builtins
		rt.Registry.builtins.values = make([]*LVal, len(p.builtins.entries))
		for i, b := range p.builtins.entries {
			rt.Registry.builtins.values[i] = instance.ref(b.value)
		}
	}
	if p.hasVMValues {
		rt.vmValues = &vmValueTable{m: instance.ref(p.vmValues)}
	}
	if p.runtime.hasCurrentPackage {
		rt.Package = rt.Registry.packages[p.runtime.currentPackage]
	}
	root := instance.env(p.root)
	if config.ctx != nil {
		root.evalCtx = config.ctx
	}
	return root
}
