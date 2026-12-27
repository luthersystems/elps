// Copyright © 2026 The ELPS authors

package lisp

import (
	"context"
	"fmt"
	"strconv"
	"strings"
	"testing"
)

// TestCopyMapDataStructuralClone pins LVal.copyMapData -- what assoc, dissoc
// and LVal.Copy build on every call -- against the contract of the
// enumerate-and-reinsert path it replaced for the stock sorted map: the same
// entries in the same order with the same key types, the value pointers
// SHARED (it copies the map's structure, not its values), and no storage
// shared with the source in either direction, the key-type map included.
func TestCopyMapDataStructuralClone(t *testing.T) {
	m := SortedMap()
	inner := Array(nil, []*LVal{Int(1), Int(2)})
	for _, kv := range []struct {
		k, v *LVal
	}{
		{String("b-string"), inner},
		{Symbol("a-symbol"), String("sym-val")},
		{String("c-string"), Int(3)},
	} {
		if lerr := m.Map().Set(kv.k, kv.v); lerr.Type == LError {
			t.Fatalf("map set: %v", lerr)
		}
	}

	md, err := m.copyMapData()
	if err != nil {
		t.Fatalf("copyMapData: %v", err)
	}
	if md == m.Map() {
		t.Fatalf("copy returned the source MapData")
	}
	if _, ok := md.mapBacking.(sortedmap); !ok {
		t.Fatalf("copy of the stock map is backed by %T, want sortedmap", md.mapBacking)
	}
	cp := SortedMapFromData(md)

	// Same entries, same order, same key types, same value pointers.
	oe, ne := sortedMapEntries(m.Map()), sortedMapEntries(cp.Map())
	if len(oe.Cells) != len(ne.Cells) {
		t.Fatalf("entry count differs: source %d, copy %d", len(oe.Cells), len(ne.Cells))
	}
	for i := range oe.Cells {
		ok, nk := oe.Cells[i].Cells[0], ne.Cells[i].Cells[0]
		if ok.Type != nk.Type || ok.Str != nk.Str {
			t.Errorf("entry %d key: source %v (%v), copy %v (%v)", i, ok, ok.Type, nk, nk.Type)
		}
		if oe.Cells[i].Cells[1] != ne.Cells[i].Cells[1] {
			t.Errorf("entry %d value: copy holds %p, want the source's %p (values are shared, not copied)", i, ne.Cells[i].Cells[1], oe.Cells[i].Cells[1])
		}
	}

	// Independence in both directions.
	if lerr := cp.Map().Set(String("copy-only"), Int(1)); lerr.Type == LError {
		t.Fatalf("copy map set: %v", lerr)
	}
	if _, found := m.Map().Get(String("copy-only")); found {
		t.Errorf("a key set in the copy appeared in the source")
	}
	if lerr := m.Map().Set(String("source-only"), Int(1)); lerr.Type == LError {
		t.Fatalf("source map set: %v", lerr)
	}
	if _, found := cp.Map().Get(String("source-only")); found {
		t.Errorf("a key set in the source appeared in the copy")
	}
	if lerr := cp.Map().Del(String("c-string")); lerr.Type == LError {
		t.Fatalf("copy map del: %v", lerr)
	}
	if _, found := m.Map().Get(String("c-string")); !found {
		t.Errorf("a key deleted from the copy disappeared from the source")
	}

	// The key-type map is independent too (see TestForkSortedMapClone for
	// why this probe is the one that sees a shared typemap).
	if lerr := cp.Map().Set(Symbol("k"), Int(1)); lerr.Type == LError {
		t.Fatalf("copy map set: %v", lerr)
	}
	if lerr := m.Map().Set(String("k"), Int(2)); lerr.Type == LError {
		t.Fatalf("source map set: %v", lerr)
	}
	for _, p := range sortedMapEntries(m.Map()).Cells {
		if p.Cells[0].Str == "k" && p.Cells[0].Type != LString {
			t.Errorf("source key %q enumerates as %v, want string: copy and source share a typemap", p.Cells[0].Str, p.Cells[0].Type)
		}
	}
}

// TestCopyMapDataIsRightSized is the copyMapData twin of
// TestForkSortedMapClonePrunedMapIsRightSized: assoc on a map with far more
// room than entries must not pay for the room.  clone copies a map whose
// tables are near their lengths in size with maps.Clone, which copies a
// table's room along with its entries, so each case here is a map clone
// must instead copy entry by entry: a string table filled to 100k entries
// and pruned to 3, the same for the int table, and a map made with a 100k
// hint (SortedMapSized) that holds 3.
func TestCopyMapDataIsRightSized(t *testing.T) {
	const highWater = 100_000
	set := func(t *testing.T, m *LVal, k *LVal) {
		t.Helper()
		if lerr := m.Map().Set(k, Int(1)); lerr.Type == LError {
			t.Fatalf("map set: %v", lerr)
		}
	}
	for _, tc := range []struct {
		name  string
		build func(t *testing.T) *LVal
	}{
		{"pruned string table", func(t *testing.T) *LVal {
			m := SortedMap()
			for i := range highWater {
				set(t, m, String(strconv.Itoa(i)))
			}
			for i := 3; i < highWater; i++ {
				m.Map().Del(String(strconv.Itoa(i)))
			}
			return m
		}},
		{"pruned int table", func(t *testing.T) *LVal {
			m := SortedMap()
			for i := range highWater {
				set(t, m, Int(i))
			}
			for i := 3; i < highWater; i++ {
				m.Map().Del(Int(i))
			}
			return m
		}},
		{"hinted", func(t *testing.T) *LVal {
			m := SortedMapSized(highWater)
			for i := range 3 {
				set(t, m, String(strconv.Itoa(i)))
			}
			return m
		}},
	} {
		t.Run(tc.name, func(t *testing.T) {
			m := tc.build(t)
			if n := m.Map().Len(); n != 3 {
				t.Fatalf("map holds %d entries, want 3", n)
			}
			res := testing.Benchmark(func(b *testing.B) {
				b.ReportAllocs()
				for b.Loop() {
					if _, err := m.copyMapData(); err != nil {
						b.Fatal(err)
					}
				}
			})
			const limit = 64 << 10
			if got := res.AllocedBytesPerOp(); got > limit {
				t.Errorf("copy of a 3-entry map with room for %d allocates %d B/op, want at most %d: the copy kept the source's room", highWater, got, limit)
			}
		})
	}
}

// TestCopyMapDataCloneArms pins that clone's two arms build the same map.
// A map whose tables are near their lengths in size is cloned whole with
// maps.Clone, and a map with much spare room is copied entry by entry into
// right-sized tables (TestCopyMapDataIsRightSized).  Either way the copy
// holds the same entries under the same key types, int keys included, and
// owns all three of its tables: a write to either map does not show in the
// other.
func TestCopyMapDataCloneArms(t *testing.T) {
	for _, tc := range []struct {
		name  string
		spare int
		whole bool
	}{
		{"near sized", 0, true},
		{"spare room", 1000, false},
	} {
		t.Run(tc.name, func(t *testing.T) {
			m := SortedMap()
			set := func(m *LVal, k, v *LVal) {
				t.Helper()
				if lerr := m.Map().Set(k, v); lerr.Type == LError {
					t.Fatalf("map set: %v", lerr)
				}
			}
			for i := range tc.spare {
				set(m, String(fmt.Sprintf("spare-%d", i)), Nil())
			}
			for i := range tc.spare {
				m.Map().Del(String(fmt.Sprintf("spare-%d", i)))
			}
			set(m, String("s"), Int(1))
			set(m, Symbol("sym"), Int(2))
			set(m, Int(3), String("three"))
			// The key type is that of the last write, so "x" is a string.
			set(m, Symbol("x"), Int(4))
			set(m, String("x"), Int(5))
			sm, ok := m.Map().mapBacking.(sortedmap)
			if !ok {
				t.Fatalf("the map is backed by %T, not sortedmap", m.Map().mapBacking)
			}
			if got := sm.kt.nearSized(len(sm.m), len(sm.kt.ints)); got != tc.whole {
				t.Fatalf("nearSized is %v, want %v: the map does not reach the arm this case is for", got, tc.whole)
			}

			md, err := m.copyMapData()
			if err != nil {
				t.Fatalf("copyMapData: %v", err)
			}
			cp := SortedMapFromData(md)
			const want = `(sorted-map 3 "three" "s" 1 'sym 2 "x" 5)`
			if got := cp.String(); got != want {
				t.Fatalf("copy is %s, want %s", got, want)
			}

			// A write through each table of the copy: a symbol key over a
			// string key (the key types) and a new int key.  Then a delete
			// from the source's int table and a new string key in it.
			set(cp, Symbol("s"), Int(9))
			set(cp, Int(8), String("eight"))
			if lerr := m.Map().Del(Int(3)); lerr.Type == LError {
				t.Fatalf("map del: %v", lerr)
			}
			set(m, String("new"), Int(6))
			if got, want := m.String(), `(sorted-map "new" 6 "s" 1 'sym 2 "x" 5)`; got != want {
				t.Errorf("source after the writes is %s, want %s", got, want)
			}
			if got, want := cp.String(), `(sorted-map 3 "three" 8 "eight" 's 9 'sym 2 "x" 5)`; got != want {
				t.Errorf("copy after the writes is %s, want %s", got, want)
			}
		})
	}
}

// TestCopyKeepsKeyTypes is TestCopyMapDataCloneArms for LVal.Copy, whose
// walk copies a stock map's values itself but takes its key types from
// keyTables.withTypes: cloned whole when the table is near its length in
// size, key by key into a right-sized table when it has much spare room.
// Either way the copy enumerates every key with the type of its last write,
// and the two maps do not share the key-type table.  Int keys are left out:
// a map holding one takes the copier's Entries arm instead.
func TestCopyKeepsKeyTypes(t *testing.T) {
	for _, tc := range []struct {
		name  string
		spare int
		whole bool
	}{
		{"near sized", 0, true},
		{"spare room", 1000, false},
	} {
		t.Run(tc.name, func(t *testing.T) {
			m := SortedMap()
			set := func(m *LVal, k, v *LVal) {
				t.Helper()
				if lerr := m.Map().Set(k, v); lerr.Type == LError {
					t.Fatalf("map set: %v", lerr)
				}
			}
			for i := range tc.spare {
				set(m, Symbol(fmt.Sprintf("spare-%d", i)), Nil())
			}
			for i := range tc.spare {
				m.Map().Del(Symbol(fmt.Sprintf("spare-%d", i)))
			}
			set(m, String("s"), Int(1))
			set(m, Symbol("sym"), Int(2))
			set(m, Symbol("x"), Int(4))
			set(m, String("x"), Int(5))
			sm, ok := m.Map().mapBacking.(sortedmap)
			if !ok {
				t.Fatalf("the map is backed by %T, not sortedmap", m.Map().mapBacking)
			}
			if got := nearRoom(sm.kt.peakStr, len(sm.m)); got != tc.whole {
				t.Fatalf("nearRoom is %v, want %v: the map does not reach the arm this case is for", got, tc.whole)
			}

			cp := m.Copy()
			const want = `(sorted-map "s" 1 'sym 2 "x" 5)`
			if got := cp.String(); got != want {
				t.Fatalf("copy is %s, want %s", got, want)
			}
			set(cp, Symbol("s"), Int(9))
			set(m, Symbol("x"), Int(6))
			if got, want := m.String(), `(sorted-map "s" 1 'sym 2 'x 6)`; got != want {
				t.Errorf("source after the writes is %s, want %s", got, want)
			}
			if got, want := cp.String(), `(sorted-map 's 9 'sym 2 "x" 5)`; got != want {
				t.Errorf("copy after the writes is %s, want %s", got, want)
			}
		})
	}
}

// TestCopySymbolKeyedMapIsRightSized is TestCopyMapDataIsRightSized for
// LVal.Copy's key-type table: a map filled to 100k symbol keys and pruned to
// 3 has a key-type table with room for 100k, and maps.Clone would copy that
// room on every copy.
func TestCopySymbolKeyedMapIsRightSized(t *testing.T) {
	const highWater = 100_000
	m := SortedMap()
	for i := range highWater {
		if lerr := m.Map().Set(Symbol(strconv.Itoa(i)), Int(i)); lerr.Type == LError {
			t.Fatalf("map set: %v", lerr)
		}
	}
	for i := 3; i < highWater; i++ {
		m.Map().Del(Symbol(strconv.Itoa(i)))
	}
	res := testing.Benchmark(func(b *testing.B) {
		b.ReportAllocs()
		for b.Loop() {
			if cp := m.Copy(); cp.Type == LError {
				b.Fatal(cp)
			}
		}
	})
	const limit = 64 << 10
	if got := res.AllocedBytesPerOp(); got > limit {
		t.Errorf("copy of a pruned 3-entry map allocates %d B/op, want at most %d: the copy kept the source's %d-entry key-type table", got, limit, highWater)
	}
}

// TestCopyMapDataIsStructural is the assertion the contract tests above
// cannot make: they pass on the entries path too.  The entries path costs
// one pair list, its cells and a key per entry plus the sort, so a copy of a
// 1000-entry map made about 1030 allocations; the structural clone makes
// under ten.  A regression back to per-entry boxing fails this.
func TestCopyMapDataIsStructural(t *testing.T) {
	m := SortedMap()
	for i := range 1000 {
		if lerr := m.Map().Set(String(fmt.Sprintf("key-%04d", i)), Int(i)); lerr.Type == LError {
			t.Fatalf("map set: %v", lerr)
		}
	}
	res := testing.Benchmark(func(b *testing.B) {
		b.ReportAllocs()
		for b.Loop() {
			if _, err := m.copyMapData(); err != nil {
				b.Fatal(err)
			}
		}
	})
	const limit = 16
	if got := res.AllocsPerOp(); got > limit {
		t.Errorf("copy of a 1000-entry map makes %d allocations, want at most %d: the copy is boxing entries again", got, limit)
	}
}

// entriesOnlyMap is an embedder-style Map that offers nothing but the Map
// interface, so copyMapData has to take the entries path for it.
type entriesOnlyMap struct{ m map[string]*LVal }

func (e *entriesOnlyMap) Len() int { return len(e.m) }
func (e *entriesOnlyMap) Get(k *LVal) (*LVal, bool) {
	v, ok := e.m[k.Str]
	if !ok {
		return Nil(), false
	}
	return v, true
}
func (e *entriesOnlyMap) Set(k, v *LVal) *LVal { e.m[k.Str] = v; return Nil() }
func (e *entriesOnlyMap) Del(k *LVal) *LVal    { delete(e.m, k.Str); return Nil() }
func (e *entriesOnlyMap) Keys() *LVal          { return sortedMapEntries(e) }
func (e *entriesOnlyMap) Entries(buf []*LVal) *LVal {
	i := 0
	for k, v := range e.m {
		buf[i] = QExpr([]*LVal{String(k), v})
		i++
	}
	return Int(i)
}

// TestCopyMapDataEmbedderMapKeepsEntriesPath pins that a map with a custom
// backing is still copied through its entries into a stock sorted map, as
// before, with the same entries and shared values.
func TestCopyMapDataEmbedderMapKeepsEntriesPath(t *testing.T) {
	v1, v2 := Int(1), Array(nil, []*LVal{Int(2)})
	src := SortedMapFromData(NewMapData(&entriesOnlyMap{m: map[string]*LVal{"x": v1, "y": v2}}))
	md, err := src.copyMapData()
	if err != nil {
		t.Fatalf("copyMapData: %v", err)
	}
	if _, ok := md.mapBacking.(sortedmap); !ok {
		t.Fatalf("copy is backed by %T, want the stock sortedmap", md.mapBacking)
	}
	if md.Len() != 2 {
		t.Fatalf("copy has %d entries, want 2", md.Len())
	}
	if got, _ := md.Get(String("x")); got != v1 {
		t.Errorf("x: copy holds %p, want the source's %p", got, v1)
	}
	if got, _ := md.Get(String("y")); got != v2 {
		t.Errorf("y: copy holds %p, want the source's %p", got, v2)
	}
}

// largeStringKeyedMap binds m to a 1000-entry string-keyed sorted map.
func largeStringKeyedMap(b *testing.B, env *LEnv) {
	b.Helper()
	m := SortedMap()
	for i := range 1000 {
		if lerr := m.Map().Set(String(fmt.Sprintf("key-%04d", i)), Int(i)); lerr.Type == LError {
			b.Fatalf("map set: %v", lerr)
		}
	}
	env.PutGlobal(Symbol("m"), m)
}

// BenchmarkAssocLargeMap measures the non-mutating assoc on a 1000-entry
// map: its cost is the map copy, which is what copyMapData's structural
// clone pins.
func BenchmarkAssocLargeMap(b *testing.B) {
	env := newForkTestEnv(b)
	largeStringKeyedMap(b, env)
	b.ReportAllocs()
	for b.Loop() {
		v := env.Eval(SExpr([]*LVal{Symbol("assoc"), Symbol("m"), String("new-key"), Int(1)}))
		if v.Type == LError {
			b.Fatalf("assoc: %v", v)
		}
	}
}

// BenchmarkDissocLargeMap is the dissoc twin of BenchmarkAssocLargeMap.
func BenchmarkDissocLargeMap(b *testing.B) {
	env := newForkTestEnv(b)
	largeStringKeyedMap(b, env)
	b.ReportAllocs()
	for b.Loop() {
		v := env.Eval(SExpr([]*LVal{Symbol("dissoc"), Symbol("m"), String("key-0500")}))
		if v.Type == LError {
			b.Fatalf("dissoc: %v", v)
		}
	}
}

// BenchmarkSortedMapLiteral measures building a small string-keyed map,
// the shape of most map literals in a phylum; it pins the construction
// cost of the stock map (in particular that a string-keyed map allocates no
// key-type map).
func BenchmarkSortedMapLiteral(b *testing.B) {
	env := newForkTestEnv(b)
	expr := SExpr([]*LVal{Symbol("sorted-map"), String("a"), Int(1), String("b"), Int(2), String("c"), Int(3)})
	b.ReportAllocs()
	for b.Loop() {
		if v := env.Eval(expr); v.Type == LError {
			b.Fatalf("sorted-map: %v", v)
		}
	}
}

// TestCopyMap pins what a caller of CopyMap relies on when it changes keys of
// a map it does not own: every entry is there with its key type, the values
// are the source's own, and a Set or Del on either map stays out of the other.
func TestCopyMap(t *testing.T) {
	src := SortedMap()
	inner := MapOf("n", 1)
	for _, kv := range [][2]*LVal{
		{Int(7), String("int")}, {Symbol("sym"), String("symbol")}, {String("str"), inner}, {String("nil"), Nil()},
	} {
		if lerr := src.Map().Set(kv[0], kv[1]); lerr.IsError() {
			t.Fatal(lerr)
		}
	}
	before := src.String()
	cp, err := src.CopyMap()
	if err != nil {
		t.Fatal(err)
	}
	if got := cp.String(); got != before {
		t.Fatalf("copy is %s, want %s", got, before)
	}
	if got, _ := cp.Map().Get(String("str")); got != inner {
		t.Errorf("the copy holds %p, want the source's own value %p", got, inner)
	}

	cp.Map().Set(String("str"), Int(2))
	cp.Map().Set(String("new"), Int(3))
	cp.Map().Del(Int(7))
	if got := src.String(); got != before {
		t.Errorf("writes to the copy changed the source: %s, want %s", got, before)
	}
	changed := cp.String()
	src.Map().Set(String("later"), Int(4))
	src.Map().Del(Symbol("sym"))
	if got := cp.String(); got != changed {
		t.Errorf("writes to the source changed the copy: %s, want %s", got, changed)
	}
}

// TestCopyMapMakesNoRuntimeCheck pins the reason CopyMap exists beside
// MapAssoc: it copies where MapAssoc refuses, so a write that must not stop
// halfway needs no second copy loop.
func TestCopyMapMakesNoRuntimeCheck(t *testing.T) {
	ctx, cancel := context.WithCancel(context.Background())
	cancel()
	for name, env := range map[string]*LEnv{"cancelled": NewEnv(nil), "over the allocation limit": NewEnv(nil)} {
		t.Run(name, func(t *testing.T) {
			if name == "cancelled" {
				env.evalCtx = ctx
			} else {
				env.Runtime.MaxAlloc = 1
			}
			m := MapOf("a", 1, "b", 2)
			if _, err := env.MapAssoc(m, String("a"), Int(1)); err == nil {
				t.Fatal("MapAssoc did not refuse, so this case tests nothing")
			}
			cp, err := m.CopyMap()
			if err != nil {
				t.Fatal(err)
			}
			if got, want := cp.String(), m.String(); got != want {
				t.Errorf("copy is %s, want %s", got, want)
			}
		})
	}
}

// failingMap is a custom Map whose entries cannot be listed.
type failingMap struct{ entriesOnlyMap }

func (*failingMap) Entries([]*LVal) *LVal { return Errorf("listing failed") }

// collidingMap is a custom Map that lists a string and a symbol of one
// spelling, which a sorted-map holds as one key.
type collidingMap struct{ entriesOnlyMap }

func (*collidingMap) Len() int { return 2 }
func (*collidingMap) Entries(buf []*LVal) *LVal {
	buf[0] = QExpr([]*LVal{String("a"), Int(1)})
	buf[1] = QExpr([]*LVal{Symbol("a"), Int(2)})
	return Int(2)
}

// TestCopyMapOfNilBacking pins that the copy of a map with no backing takes
// writes: a caller of CopyMap writes to the copy next.
func TestCopyMapOfNilBacking(t *testing.T) {
	for name, m := range map[string]*LVal{"nil data": SortedMapFromData(nil), "nil Map": SortedMapFromData(NewMapData(nil))} {
		t.Run(name, func(t *testing.T) {
			cp, err := m.CopyMap()
			if err != nil {
				t.Fatal(err)
			}
			if lerr := cp.Map().Set(String("a"), Int(1)); lerr.IsError() || cp.Len() != 1 {
				t.Errorf("Set on the copy returned %s and left %d entries, want 1", lerr, cp.Len())
			}
		})
	}
}

// TestCopyMapErrors pins that CopyMap reports what it cannot copy.  A loop
// over LVal.All ends early on a failing custom map and leaves a partial copy.
func TestCopyMapErrors(t *testing.T) {
	failing := SortedMapFromData(NewMapData(&failingMap{entriesOnlyMap{m: map[string]*LVal{"x": Int(1)}}}))
	for name, tc := range map[string]struct {
		v    *LVal
		want string
	}{
		"nil value":          {Nil(), "value is not a sorted-map: list"},
		"string":             {String("x"), "value is not a sorted-map: string"},
		"failing custom map": {failing, "listing failed"},
		"colliding keys":     {SortedMapFromData(NewMapData(&collidingMap{})), "2 entries have only 1 distinct keys"},
	} {
		t.Run(name, func(t *testing.T) {
			cp, err := tc.v.CopyMap()
			if err == nil || !strings.Contains(err.Error(), tc.want) {
				t.Errorf("error is %v, want one that contains %q", err, tc.want)
			}
			if cp != nil {
				t.Errorf("got a map %s with the error", cp)
			}
		})
	}
}
