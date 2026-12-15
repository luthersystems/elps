// Copyright © 2026 The ELPS authors

package lisp

import "unsafe"

// Slot cache for package lookups (luthersystems/elps#1030).
//
// A VM minted from a template reads its packages through a shared base: an
// immutable index from name to slot, and a slot array per VM.  Every
// evaluation of a global name hashed the name into that index again, and the
// answer never changes while the package keeps its base.  The slot cache
// remembers the answer per call site, so a repeated evaluation reads the slot
// without hashing the name.
//
// The cache belongs to one Runtime, so one VM.  It is never shared, and a VM
// is single-goroutine (the Template.NewVM contract), so it needs no
// synchronization.  It is keyed by the address of the symbol node in the
// program.  It writes nothing to that node: parsed code is shared by every VM
// of a template, and by every template that reuses a parse, so a per-node
// field would be a write to shared memory from many goroutines.
//
// An entry is (symbol node, base, slot).  It is used only when the package's
// base is the entry's base and the node is the entry's node.  That makes a
// hit exact:
//
//   - A base is never written after publication, so name to slot is fixed
//     for the life of the base.
//   - Only sealed nodes are cached.  A sealed node is never written (see
//     seal.go), so its name is fixed.  The entry also keeps the node alive,
//     so its address cannot be reused by another node.
//   - The entry holds a slot, not a value, and every hit reads the slot.
//     A rebind of a bound name (set, set!, defun) writes this VM's slot and
//     keeps the base, so the next hit reads the new value.  A write that
//     adds a name thaws the package: base becomes nil, and the package no
//     longer reaches the cache.
//
// The cache changes only how the slot is found.  The value read from the
// slot, the fill of a lazy slot, the error for an unbound name and the step
// count are the same as without the cache.
//
// The table is direct-mapped: one entry per hash index, and a miss replaces
// the entry.  A VM makes the table only after symSlotWarmup lookups, so a VM
// that serves a short transaction does not pay for a table it would not
// reuse.  The table starts small and doubles when misses keep replacing live
// entries.  A table at its largest size stops growing, which bounds the
// memory it holds.

// symSlotEntry is one cached lookup: sym resolved to slot in base.
type symSlotEntry struct {
	sym  *LVal
	base *packageBase
	slot int
}

// symSlotCache is a VM's slot cache.  len(entries) is 1<<(64-shift).
type symSlotCache struct {
	// first is the storage of the first table, so that making the cache
	// is one allocation.
	first   [1 << symSlotMinBits]symSlotEntry
	entries []symSlotEntry
	// shift turns the 64-bit hash of a node address into a table index.
	shift uint
	// evictions counts the misses that replaced a live entry of another
	// node since the table last grew.
	evictions int
}

const (
	// symSlotWarmup is the number of package lookups a VM makes before it
	// makes its table.  A table of the first size costs about as much as
	// that many lookups to allocate and clear.
	symSlotWarmup = 64
	// symSlotMinBits sizes a new table: 32 entries, 768 bytes on 64-bit
	// platforms.  A template VM that serves one short transaction makes
	// this allocation and little more.
	symSlotMinBits = 5
	// symSlotMaxBits caps the table: 1024 entries, 24 KiB.  A hot loop
	// rarely evaluates more global names than that, and the cap bounds the
	// memory and the symbol nodes a long-lived VM retains.
	symSlotMaxBits = 10
)

func newSymSlotCache() *symSlotCache {
	c := &symSlotCache{shift: 64 - symSlotMinBits}
	c.entries = c.first[:]
	return c
}

// grow doubles the table.  The new table starts empty, so each call site
// misses once more.  It clears first, which the cache no longer uses, so the
// old entries do not keep their symbol nodes alive.
func (c *symSlotCache) grow() {
	c.shift--
	c.entries = make([]symSlotEntry, 1<<(64-c.shift))
	c.first = [len(c.first)]symSlotEntry{}
	c.evictions = 0
}

// entry returns the table entry for node k.  Symbol nodes are allocated in a
// fixed size class, so the low bits of their addresses repeat.  The
// Fibonacci multiplier spreads every bit of the address into the high bits
// that the shift keeps.
func (c *symSlotCache) entry(k *LVal) *symSlotEntry {
	h := uint64(uintptr(unsafe.Pointer(k))) * 0x9E3779B97F4A7C15 //nolint:gosec // G103: the address is only hashed into a table index; the entry keeps k alive
	// The cache always has at least two entries. The mask lets the
	// compiler omit a check for shifts of 64 or more on every hit.
	return &c.entries[h>>(c.shift&63)]
}

// Keep cache creation, name lookup and growth here so the cache hit and
// the private slot read both inline into packageGet.
func (rt *Runtime) packageSlotMiss(pkg *Package, k *LVal, e *symSlotEntry) *LVal {
	c := rt.symSlots
	if c == nil {
		if rt.symSlotLookups < symSlotWarmup {
			rt.symSlotLookups++
			return pkg.get(k)
		}
		c = newSymSlotCache()
		rt.symSlots = c
		e = c.entry(k)
	}
	b := pkg.base
	i, ok := b.index.Lookup(k.Str)
	if !ok {
		// A name this VM bound after it was minted lives in the overlay,
		// not the shared index (slotOverlay.bindings).  It gets no cache entry:
		// an entry holds a base slot.
		if v, ok := pkg.slots.bound()[k.Str]; ok {
			checkSymSlot(pkg, k, v)
			return v
		}
		return unboundSymbolError(k)
	}
	// The same node under another base is not a collision: a larger table
	// would put both in one entry again.
	if e.sym != nil && e.sym != k {
		c.evictions++
		if c.evictions > len(c.entries) && 64-c.shift < symSlotMaxBits {
			c.grow()
			e = c.entry(k)
		}
	}
	*e = symSlotEntry{sym: k, base: b, slot: i}
	v := pkg.baseValue(i).resolve()
	checkSymSlot(pkg, k, v)
	return v
}
