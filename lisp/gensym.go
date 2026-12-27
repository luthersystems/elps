// Copyright © 2026 The ELPS authors

package lisp

import (
	"strconv"
	"strings"
)

// GenSyms generates deterministic temporary symbols for one Go macro expansion.
// Its names contain @, which the ELPS reader cannot produce in a symbol, and
// have a level greater than any generated symbol in the argument forms.
// Names are not globally unique: independent expansions may reuse them. Use
// them for bindings scoped to the expansion, not persistent package names.
// See docs/internals/gensym.md for the capture argument and its limits.
type GenSyms struct {
	args  *LVal
	level uint64
	index uint64
}

// NewGenSyms creates a generator for args, the macro's argument list as received
// by its LBuiltin. It does not inspect args until the first Symbol call.
// Create one generator per expansion and keep args unchanged while using it.
func NewGenSyms(args *LVal) *GenSyms {
	return &GenSyms{args: args}
}

// Symbol returns a fresh, unquoted symbol named hint@level@index. The index
// starts at one and increases on every call, regardless of hint. A hint must
// not contain ':', which would turn the name into a package-qualified symbol.
// Symbol panics on such a hint or if a level or index would overflow uint64.
// It charges no evaluation steps and allocates only the symbol and its name.
func (g *GenSyms) Symbol(hint string) *LVal {
	if strings.ContainsRune(hint, ':') {
		panic("lisp.GenSyms.Symbol: hint contains ':'")
	}
	if g.level == 0 {
		level, _ := genSymLevel(g.args)
		if level == ^uint64(0) {
			panic("lisp.GenSyms.Symbol: level overflow")
		}
		g.level = level + 1
		g.args = nil
	}
	if g.index == ^uint64(0) {
		panic("lisp.GenSyms.Symbol: index overflow")
	}
	g.index++
	var buf [42]byte // two separators and the decimal range of two uint64s
	name := append(buf[:0], '@')
	name = strconv.AppendUint(name, g.level, 10)
	name = append(name, '@')
	name = strconv.AppendUint(name, g.index, 10)
	return Symbol(hint + string(name))
}

// macroTemp returns the temporary of a core macro, named as
// NewGenSyms(args).Symbol(hint) names it, or a Lisp error.
//
// elps expands a macro call each time a function body runs, so the walk of
// args is a cost of every call.  Forms written in source are far below
// genSymWalkBudget and stay free, but a curry-function over a large quoted
// list would do work that no step limit sees, so each node past the budget
// costs a step.  And args may hold a symbol of the highest level: source
// cannot spell one, but typed JSON can load it, so that is an error a
// program can handle, not the panic Symbol raises for a mistake in Go code.
func (env *LEnv) macroTemp(args *LVal, hint string) *LVal {
	level, nodes := genSymLevel(args)
	if charge := nodes - genSymWalkBudget; charge > 0 {
		if lerr := env.chargeSteps(int64(charge)); lerr.IsError() {
			return lerr
		}
	}
	if level == ^uint64(0) {
		return env.Errorf("an argument holds a generated symbol of the highest level")
	}
	return (&GenSyms{level: level + 1}).Symbol(hint)
}

// genSymWalkBudget is how many nodes genSymLevel visits as a plain tree walk
// before it restarts with a seen set.  Argument forms written in source are
// trees far below it and cost no allocation for the set.
const genSymWalkBudget = 1024

// genSymLevel returns the highest generated-symbol level in v and how many
// nodes it visited to find it.  A cyclic or heavily shared argument built at
// runtime exceeds the walk budget and is rewalked visiting each container
// once, so its cost is linear in its distinct nodes, never in its paths.
func genSymLevel(v *LVal) (uint64, int) {
	level, nodes := genSymLevelWalk(v, nil)
	if nodes > genSymWalkBudget {
		level, nodes = genSymLevelWalk(v, make(map[*LVal]struct{}))
	}
	return level, nodes
}

// genSymLevelWalk is one walk of genSymLevel.  Without a seen set it stops
// just past the budget, and the node count then says the level is not known.
func genSymLevelWalk(v *LVal, seen map[*LVal]struct{}) (uint64, int) {
	var level uint64
	var buf [32]*LVal
	stack := append(buf[:0], v)
	nodes := 0
	for len(stack) > 0 {
		nodes++
		if seen == nil && nodes > genSymWalkBudget {
			break
		}
		v = stack[len(stack)-1]
		stack = stack[:len(stack)-1]
		if v == nil {
			continue
		}
		if v.Type == LSymbol {
			level = max(level, genSymNameLevel(v.Str))
		}
		if len(v.Cells) == 0 {
			continue
		}
		if seen != nil {
			if _, ok := seen[v]; ok {
				continue
			}
			seen[v] = struct{}{}
		}
		stack = append(stack, v.Cells...)
	}
	return level, nodes
}

func genSymNameLevel(name string) uint64 {
	parts, _ := splitGenSym(name)
	return parts.level
}

// expansionName is what splitGenSym reads from a hint@level@index name.
type expansionName struct {
	hint  string
	level uint64
}

// splitGenSym splits a hint@level@index name, and reports whether name is
// one.  Level 0 counts: NewGenSyms never writes it, but the testing macros'
// fixed names use it (expected@0@1).
func splitGenSym(name string) (expansionName, bool) {
	last := strings.LastIndexByte(name, '@')
	if last < 0 || genSymDecimal(name[last+1:]) == 0 {
		return expansionName{}, false
	}
	prefix := name[:last]
	sep := strings.LastIndexByte(prefix, '@')
	if sep < 0 {
		return expansionName{}, false
	}
	level := genSymDecimal(prefix[sep+1:])
	if level == 0 && prefix[sep+1:] != "0" {
		return expansionName{}, false
	}
	return expansionName{hint: prefix[:sep], level: level}, true
}

// genSymDecimal recognizes only the positive, canonical decimal fields Symbol
// writes. Parse invalid foreign spellings without allocating an error value.
func genSymDecimal(s string) uint64 {
	if len(s) == 0 || s[0] == '0' {
		return 0
	}
	var n uint64
	for i := range len(s) {
		c := s[i]
		if c < '0' || c > '9' || n > (^uint64(0)-uint64(c-'0'))/10 {
			return 0
		}
		n = 10*n + uint64(c-'0')
	}
	return n
}

// genSymCounterHint and genSymCounterZeros spell the names of Runtime.GenSym:
// the hint, then the counter padded with zeros to at least eight digits.
// They are here, and not in GenSym, so that the code that writes the names
// and the code that recognizes them (ParseGenSym) cannot drift apart.
const (
	genSymCounterHint  = "gen"
	genSymCounterZeros = "00000000"
)

// GenSymKind says which of elps's generators has the spelling of a name.
// The kinds are apart because the names depend on different things, which is
// what decides whether a host can save one or compare it.
type GenSymKind uint8

const (
	// NotGenSym is a name that no elps generator writes.
	NotGenSym GenSymKind = iota
	// CounterGenSym is genNNNNNNNN, from the Lisp gensym builtin,
	// LEnv.GenSym and Runtime.GenSym.  The number counts every such call in
	// the runtime, so unrelated code that runs earlier changes it.
	CounterGenSym
	// ExpansionGenSym is hint@level@index, from GenSyms and elps's own
	// macros.  It depends only on the macro call, so two expansions can
	// share one.
	ExpansionGenSym
)

// ParseGenSym returns the hint that name starts with and which of elps's
// generators spells its names that way.  The hint is "gen" for a
// CounterGenSym, the one given to GenSyms.Symbol (possibly empty) for an
// ExpansionGenSym, and "" for NotGenSym.
//
// It exists for a host that saves or compares macro-expanded code and must
// treat generated names apart from those an author chose.  Such a host would
// otherwise copy these rules and miss a change to them.
//
// It reads only the spelling.  The reader accepts gen00000001 in source, so
// a CounterGenSym can be a name an author wrote.  Where that matters, ask
// only about a name that a macro is known to have introduced.
func ParseGenSym(name string) (string, GenSymKind) {
	if d, ok := strings.CutPrefix(name, genSymCounterHint); ok && isGenSymCounter(d) {
		return genSymCounterHint, CounterGenSym
	}
	// Symbol refuses a hint with a colon, so pkg:tmp@1@1 is not its name.
	if parts, ok := splitGenSym(name); ok && strings.IndexByte(parts.hint, ':') < 0 {
		return parts.hint, ExpansionGenSym
	}
	return "", NotGenSym
}

// isGenSymCounter reports whether d is a counter as Runtime.GenSym writes
// it.  The counter starts at one, and only a short number is padded.
func isGenSymCounter(d string) bool {
	switch {
	case len(d) < len(genSymCounterZeros):
		return false
	case len(d) == len(genSymCounterZeros):
		d = strings.TrimLeft(d, "0")
	}
	return genSymDecimal(d) != 0
}
