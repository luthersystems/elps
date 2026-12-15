package lisp

type LVal struct{ Str string }

type lazyTable[T any] struct{ values []T }

func (t *lazyTable[T]) get(i int) T    { return t.values[i] }
func (t *lazyTable[T]) set(i int, v T) { t.values[i] = v }
func (t *lazyTable[T]) slot(i int) *T  { return &t.values[i] }

type Package struct {
	symbols    map[string]*LVal
	baseValues *lazyTable[*LVal]
	Name       string
}

type sortedmap struct {
	m  map[string]*LVal
	tm map[string]int
}

type mirror Package

type embedded struct{ *Package }

type unrelated struct {
	symbols map[string]*LVal
	m       map[string]*LVal
}

func bad(p *Package, s sortedmap, mp *mirror, e embedded) *LVal {
	_ = p.symbols["x"]        // want "direct access to lazily materialized table Package.symbols"
	_ = p.baseValues.get(0)   // want "direct access to lazily materialized table Package.baseValues"
	p.baseValues.set(0, nil)  // want "direct access to lazily materialized table Package.baseValues"
	_ = mp.baseValues.slot(0) // want "direct access to lazily materialized table Package.baseValues"
	for range s.m {           // want "direct access to lazily materialized table sortedmap.m"
	}
	p.symbols["x"] = nil       // want "direct access to lazily materialized table Package.symbols"
	_ = &s.m                   // want "direct access to lazily materialized table sortedmap.m"
	_ = mp.symbols             // want "direct access to lazily materialized table Package.symbols"
	return e.baseValues.get(1) // want "direct access to lazily materialized table Package.baseValues"
}

type rawMap struct {
	m  map[string]*LVal
	tm map[string]int
}

type rawPackage struct {
	symbols    map[string]*LVal
	baseValues *lazyTable[*LVal]
	Name       string
}

func converted(s sortedmap, p *Package, pv Package) {
	_ = rawMap(s).m["k"]          // want "conversion of lazily materialized type sortedmap"
	_ = (*rawPackage)(p).symbols  // want "conversion of lazily materialized type Package"
	_ = rawPackage(pv).baseValues // want "conversion of lazily materialized type Package"
	_ = sortedmap(rawMap{})       // converting TO the type reads nothing
	_ = (*mirror)(p)              // want "conversion of lazily materialized type Package"
}

type lazyConstraint interface{ sortedmap | rawMap }

func leak[T sortedmap](s T) *LVal {
	return rawMap(s).m["x"] // want "conversion of lazily materialized type sortedmap"
}

func leakUnion[T lazyConstraint](s T) {
	_ = rawMap(s) // want "conversion of lazily materialized type sortedmap"
}

func leakPkg[T Package](p T) {
	_ = rawPackage(p) // want "conversion of lazily materialized type Package"
}

func harmless[T ~int](v T) int { return int(v) }

func good(u unrelated, s sortedmap, p *Package) {
	_ = u.symbols["x"]
	_ = u.m["x"]
	_ = s.tm["x"]
	_ = p.Name
}

// Allowlisted accessors.
func (pkg *Package) baseValue(i int) *LVal { return pkg.baseValues.get(i) }
func (pkg *Package) slotValue(i int) *LVal { return pkg.baseValues.get(i) }
func (pkg *Package) ensureBaseValues()     { pkg.baseValues = new(lazyTable[*LVal]) }
func (m sortedmap) entry(k string) *LVal   { return m.m[k] }
