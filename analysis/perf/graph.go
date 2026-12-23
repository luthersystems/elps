// Copyright © 2024 The ELPS authors

package perf

import (
	"slices"
	"strings"
)

// dynamicCallee is the callee of a call edge whose function is a runtime
// value.
const dynamicCallee = "<dynamic>"

// definition identifies a function by its package and name.
type definition struct{ pkg, name string }

// BuildGraph performs Pass 2: aggregates per-function summaries into a
// CallGraph.
//
// Two packages can each define a function of one name, so a function is
// identified by package and name. Its key in the graph is still the bare name
// while no other package defines that name: reports then read as the source
// does, and the names and fingerprints of existing reports do not change.
// Functions that share a name are keyed package:name. A second definition of
// one function replaces the first, as it does at load.
//
// The callee of each edge is resolved to a key here, where every definition
// is known. The summaries passed in are not modified.
func BuildGraph(summaries []*FunctionSummary) *CallGraph {
	return buildGraph(summaries, newPackageTable())
}

// buildGraph is BuildGraph with what the files say about their packages, which
// settles a call to a name that several packages define.
func buildGraph(summaries []*FunctionSummary, table *packageTable) *CallGraph {
	g := &CallGraph{
		Functions: make(map[string]*FunctionSummary, len(summaries)),
	}
	packages := make(map[string][]string, len(summaries))
	for _, s := range summaries {
		if !slices.Contains(packages[s.Name], s.Package) {
			packages[s.Name] = append(packages[s.Name], s.Package)
		}
	}
	key := func(d definition) string {
		if len(packages[d.name]) > 1 {
			return d.pkg + ":" + d.name
		}
		return d.name
	}
	resolve := func(callerPkg, callee string) string {
		if pkg, name, ok := strings.Cut(callee, ":"); ok && pkg != "" {
			if slices.Contains(packages[name], pkg) {
				return key(definition{pkg: pkg, name: name})
			}
			return callee
		}
		// A call by bare name reaches the caller's own package first, then a
		// package it uses. Failing both, the file that defines it may have no
		// in-package form, so that its package is not known here. One
		// candidate is then the callee. With several, any choice would be a
		// guess, and a wrong edge puts a false score on the caller.
		candidates := packages[callee]
		if slices.Contains(candidates, callerPkg) || len(candidates) == 1 {
			return key(definition{pkg: callerPkg, name: callee})
		}
		var used []string
		for _, pkg := range table.imports[callerPkg] {
			// use-package brings in the exported names only.
			if slices.Contains(candidates, pkg) && table.exports[definition{pkg: pkg, name: callee}] {
				used = append(used, pkg)
			}
		}
		if len(used) == 1 {
			return key(definition{pkg: used[0], name: callee})
		}
		return callee
	}
	for _, s := range summaries {
		fn := *s
		fn.Name = key(definition{pkg: s.Package, name: s.Name})
		fn.Calls = make([]CallEdge, len(s.Calls))
		for i, edge := range s.Calls {
			edge.Caller = fn.Name
			edge.Callee = resolve(s.Package, edge.Callee)
			fn.Calls[i] = edge
		}
		g.Functions[fn.Name] = &fn
		g.Edges = append(g.Edges, fn.Calls...)
	}
	return g
}
