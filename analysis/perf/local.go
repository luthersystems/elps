// Copyright © 2024 The ELPS authors

package perf

import (
	"path/filepath"
	"slices"
	"strings"

	"github.com/luthersystems/elps/astutil"
	"github.com/luthersystems/elps/internal/codewalk"
	"github.com/luthersystems/elps/lisp"
	"github.com/luthersystems/elps/parser/token"
)

// scanContext bundles the immutable configuration threaded through the scan.
type scanContext struct {
	loopSet           map[string]bool
	expensivePatterns []string
	expensiveCost     int
	loopMultiplier    int
	functionCosts     map[string]int
}

// ScanFile performs Pass 1: a local scan of parsed expressions from a
// single file, producing FunctionSummary values for each defun/defmacro.
func ScanFile(exprs []*lisp.LVal, filename string, cfg *Config) []*FunctionSummary {
	return scanFile(exprs, filename, cfg, newPackageTable())
}

// packageTable records what the files analyzed together say about packages.
// It tells which package a bare name comes from. It is apart from the function
// summaries because a file can set up a package and define no function.
type packageTable struct {
	// imports maps a package to the packages it uses.
	imports map[string][]string
	// exports holds the names each package exports.
	exports map[definition]bool
}

func newPackageTable() *packageTable {
	return &packageTable{imports: make(map[string][]string), exports: make(map[definition]bool)}
}

// add records a top-level package form of pkg.
func (t *packageTable) add(pkg string, expr *lisp.LVal) {
	if expr.Type != lisp.LSExpr || expr.IsQuoted() {
		return
	}
	switch astutil.HeadSymbol(expr) {
	case "use-package", "lisp:use-package":
		for _, arg := range expr.Cells[1:] {
			if name := astutil.PackageNameArg(arg); name != "" && !slices.Contains(t.imports[pkg], name) {
				t.imports[pkg] = append(t.imports[pkg], name)
			}
		}
	}
	// An export inside a progn or let exports from the package too.
	for _, form := range astutil.PackageForms([]*lisp.LVal{expr}) {
		switch astutil.HeadSymbol(form) {
		case "export", "lisp:export":
			for _, name := range astutil.ExportNames(form.Cells[1:]) {
				t.exports[definition{pkg: pkg, name: name}] = true
			}
		}
	}
}

// scanFile is ScanFile, and adds the package forms of the file to packages.
func scanFile(exprs []*lisp.LVal, filename string, cfg *Config, packages *packageTable) []*FunctionSummary {
	ctx := &scanContext{
		loopSet:           makeSet(cfg.LoopKeywords),
		expensivePatterns: cfg.ExpensiveFunctions,
		expensiveCost:     cfg.ExpensiveCost,
		loopMultiplier:    cfg.LoopMultiplier,
		functionCosts:     cfg.FunctionCosts,
	}

	var summaries []*FunctionSummary
	pkg := lisp.DefaultUserPackage

	visit := func(sexpr, _ *lisp.LVal, op string, _ int) bool {
		if op == codewalk.OpQuasiquote {
			return false
		}
		if sexpr.Type != lisp.LSExpr || sexpr.IsQuoted() || len(sexpr.Cells) == 0 {
			return true
		}
		head := astutil.HeadSymbol(sexpr)
		if head != op || (op != codewalk.OpDefun && op != codewalk.OpDefmacro) {
			return true
		}
		if astutil.ArgCount(sexpr) < 2 {
			return true
		}

		nameNode := sexpr.Cells[1]
		if nameNode.Type != lisp.LSymbol {
			return true
		}

		funcName := nameNode.Str
		src := astutil.SourceOf(sexpr)

		summary := &FunctionSummary{
			Name:    funcName,
			Package: pkg,
			Source:  astutil.SourceLoc(src),
			File:    filename,
		}
		applySuppression(summary, parseSuppression(sexpr, cfg.SuppressionPrefix))

		// Walk the function body (skip name and formals)
		bodyStart := 3 // Cells[0]=head, Cells[1]=name, Cells[2]=formals
		if bodyStart > len(sexpr.Cells) {
			bodyStart = len(sexpr.Cells)
		}
		// Skip docstring if present
		if bodyStart < len(sexpr.Cells) && sexpr.Cells[bodyStart].Type == lisp.LString {
			bodyStart++
		}

		body := sexpr.Cells[bodyStart:]
		scanBody(body, funcName, bodyScan{loopDepth: 0, ctx: ctx, summary: summary})

		summaries = append(summaries, summary)
		return true
	}
	for _, expr := range exprs {
		if name := inPackageName(expr); name != "" {
			pkg = name
		}
		packages.add(pkg, expr)
		codewalk.Syntax(expr, codewalk.SyntaxContext{Parent: nil, Depth: 0}, visit)
	}
	return summaries
}

// inPackageName returns the package a top-level in-package form selects, or
// "" for any other form.
func inPackageName(expr *lisp.LVal) string {
	switch astutil.HeadSymbol(expr) {
	case "in-package", "lisp:in-package":
		if !expr.IsQuoted() && astutil.ArgCount(expr) >= 1 {
			return astutil.PackageNameArg(expr.Cells[1])
		}
	}
	return ""
}

// bodyScan holds loop context and the function summary.
type bodyScan struct {
	// loopDepth is the enclosing loop depth.
	loopDepth int
	// ctx contains traversal context.
	ctx *scanContext
	// summary receives the function summary.
	summary *FunctionSummary
}

// scanBody recursively walks body expressions, tracking loop depth and
// collecting call edges and cost.
func scanBody(exprs []*lisp.LVal, caller string, opts bodyScan) {
	loopDepth, ctx, summary := opts.loopDepth, opts.ctx, opts.summary

	s := bodyScanner{caller: caller, loopDepth: loopDepth, ctx: ctx, summary: summary}
	for _, expr := range exprs {
		s.walk(expr, loopDepth)
	}
}

type bodyScanner struct {
	ctx       *scanContext
	summary   *FunctionSummary
	caller    string
	loopDepth int
	// lambdaDepth is the least loop depth of a function's body (walkOnce).
	lambdaDepth int
}

func (s *bodyScanner) walk(expr *lisp.LVal, loopDepth int) {
	previous := s.loopDepth
	s.loopDepth = loopDepth
	codewalk.Syntax(expr, codewalk.SyntaxContext{Parent: nil, Depth: 0}, s.scanExpr)
	s.loopDepth = previous
}

func (s *bodyScanner) scanExpr(expr, _ *lisp.LVal, op string, _ int) bool {
	caller, loopDepth, ctx, summary := s.caller, s.loopDepth, s.ctx, s.summary
	// Only process unquoted s-expressions (calls/forms)
	if expr.Type != lisp.LSExpr || expr.IsQuoted() || len(expr.Cells) == 0 {
		return false
	}

	head := astutil.HeadSymbol(expr)
	if head == "" {
		// Dynamic dispatch — can't resolve callee
		if expr.Cells[0].Type == lisp.LSExpr {
			s.addDynamicCall(astutil.SourceLoc(astutil.SourceOf(expr)))
		}
		s.walkEvaluated(expr, loopDepth)
		return false
	}

	// A form that builds a function runs its body at the depth of the loop
	// that can call it (walkOnce).  #^(f %) reads as (lisp:expr (f %)).
	if buildsFunction(head) {
		loopDepth = max(loopDepth, s.lambdaDepth)
	}

	// Check if this is a loop form
	if ctx.loopSet[head] {
		newDepth := loopDepth + 1
		if newDepth > summary.MaxLoopDepth {
			summary.MaxLoopDepth = newDepth
		}
		s.walkLoop(head, expr, loopDepth, newDepth)
		return false
	}

	// Skip nested defun/defmacro — they define separate top-level functions
	// that will be scanned independently.
	// Only bare spellings were structural in the original cost scan.
	if head != op {
		op = ""
	}
	switch op {
	case codewalk.OpDefun, codewalk.OpDefmacro:
		return false
	case codewalk.OpQuote, codewalk.OpQuasiquote:
		return false
	case codewalk.OpLambda:
		// Lambda bodies execute inline (often as callbacks to map/foldl),
		// so scan the body at the current loop depth.
		s.walkEvaluated(expr, loopDepth)
		return false
	}
	if head == "funcall" || head == "apply" {
		// Dynamic dispatch — callee is a runtime value.
		s.addDynamicCall(callSource(expr))
		// Scan arguments (skip head + function arg). The form may have no
		// function argument: an editor's server analyzes files while the
		// author is still typing them.
		for _, child := range expr.Cells[min(2, len(expr.Cells)):] {
			s.walk(child, loopDepth)
		}
		return false
	}

	// Record call edge for named function calls (skip special forms)
	if callableOperator(head, op) {
		expensive := matchesAnyPattern(head, ctx.expensivePatterns)
		cost := 1
		if override, ok := ctx.functionCosts[head]; ok {
			cost = override
		}
		if expensive {
			cost = saturatingAdd(cost, ctx.expensiveCost)
		}
		// Apply loop amplification to local cost
		amplifiedCost := amplify(cost, ctx.loopMultiplier, loopDepth)
		summary.LocalCost = saturatingAdd(summary.LocalCost, amplifiedCost)

		summary.Calls = append(summary.Calls, CallEdge{
			Caller:      caller,
			Callee:      head,
			Source:      callSource(expr),
			Context:     CallContext{LoopDepth: loopDepth, InLoop: loopDepth > 0},
			IsExpensive: expensive,
		})
	}

	s.walkEvaluated(expr, loopDepth)
	return false
}

// walkLoop scans a loop form: what runs once per iteration at depth inner,
// and what runs one time, before or after the loop, at depth outer.  That is
// the sequence of a map, the starting value of a fold and the count of a
// dotimes.  Counting them as inside the loop reported
// (select 'list f (map 'list g xs)), two passes over xs, as O(N^2)
// (luthersystems/elps#1097).
//
// A missed nested loop costs more than a warning too many, so what is not
// certain to run once is at depth inner: a function argument that a call
// builds, a form with fewer arguments than its function takes (thread-first
// and thread-last add one, so the positions are not known), and all of a
// loop keyword that the configuration adds.
func (s *bodyScanner) walkLoop(head string, form *lisp.LVal, outer, inner int) {
	args := form.Cells[1:]
	fn := -1
	switch head {
	case "map", "select", "reject": // TYPE FN SEQ
		fn = 1
	case "foldl", "foldr": // FN INIT SEQ
		fn = 0
	case "dotimes": // (VAR COUNT [RESULT]) BODY...
		if len(args) > 0 && args[0].Type == lisp.LSExpr && len(args[0].Cells) > 0 {
			// The control list is not a call of VAR.
			for _, once := range args[0].Cells[1:] {
				s.walkOnce(once, outer, inner)
			}
			for _, body := range args[1:] {
				s.walk(body, inner)
			}
			return
		}
	}
	if fn < 0 || len(args) < 3 {
		s.walkEvaluated(form, inner)
		return
	}
	for i, arg := range args {
		if i == fn {
			s.walk(arg, inner)
		} else {
			s.walkOnce(arg, outer, inner)
		}
	}
}

// walkOnce scans an argument that a loop evaluates one time.  A function in
// it is only built once: the loop can call it at each iteration, as a fold does
// with a function it starts from, so its body is at least at depth inner.
func (s *bodyScanner) walkOnce(expr *lisp.LVal, outer, inner int) {
	previous := s.lambdaDepth
	s.lambdaDepth = max(previous, inner)
	s.walk(expr, outer)
	s.lambdaDepth = previous
}

// buildsFunction reports whether a form's body is that of a function it
// builds.  The qualified spellings count too: the walker reads those as
// calls, but they build a function all the same.
func buildsFunction(head string) bool {
	switch strings.TrimPrefix(head, "lisp:") {
	case codewalk.OpLambda, codewalk.OpExpr, codewalk.OpFlet, codewalk.OpLabels:
		return true
	}
	return false
}

// walkEvaluated scans the children that form evaluates. It asks codewalk
// which cells those are, because the cells of a binding list or a clause
// list look like calls and are not (luthersystems/elps#1080).
func (s *bodyScanner) walkEvaluated(form *lisp.LVal, loopDepth int) {
	codewalk.EvaluatedChildren(form, func(child *lisp.LVal) {
		s.walk(child, loopDepth)
	})
}

// addDynamicCall records a call whose callee is a runtime value.
func (s *bodyScanner) addDynamicCall(source *token.Location) {
	s.summary.Calls = append(s.summary.Calls, CallEdge{
		Caller:  s.caller,
		Callee:  dynamicCallee,
		Source:  source,
		Context: CallContext{LoopDepth: s.loopDepth, InLoop: s.loopDepth > 0},
	})
}

// isCallable preserves the standalone classification used by drift probes.
// Production scans already have the walker's Op and use callableOperator.
func isCallable(name string) bool {
	head := lisp.LVal{Type: lisp.LSymbol, Str: name}
	cells := [1]*lisp.LVal{&head}
	form := lisp.LVal{Type: lisp.LSExpr, Cells: cells[:]}
	callable := true
	codewalk.Syntax(&form, codewalk.SyntaxContext{Parent: nil, Depth: 0}, func(_, _ *lisp.LVal, op string, _ int) bool {
		callable = callableOperator(name, op)
		return false
	})
	return callable
}

func callableOperator(name, op string) bool {
	if op == codewalk.OpUnquote || op == codewalk.OpUnquoteSplicing {
		return true // template markers are ordinary calls outside a template
	}
	if name == op && op != "" {
		// These forms are intercepted by scanExpr, which also redirects or
		// stops traversal. Historically isCallable itself returned true.
		return op == codewalk.OpLambda || op == codewalk.OpQuote || op == codewalk.OpQuasiquote
	}
	// Package-writing calls and macros outside the walker's structural
	// registry do not contribute call edges either.
	switch name {
	case "set", "in-package", "use-package", "export", "defconst",
		"curry-function", "trace", "benchmark-simple":
		return false
	}
	return true
}

// callSource returns the best source location for a call expression.
func callSource(expr *lisp.LVal) *token.Location {
	return astutil.SourceLoc(astutil.SourceOf(expr))
}

// matchesAnyPattern checks if name matches any of the glob patterns.
func matchesAnyPattern(name string, patterns []string) bool {
	for _, pattern := range patterns {
		if matched, _ := filepath.Match(pattern, name); matched {
			return true
		}
	}
	return false
}

// makeSet converts a string slice to a set for O(1) lookup.
func makeSet(items []string) map[string]bool {
	s := make(map[string]bool, len(items))
	for _, item := range items {
		s[item] = true
	}
	return s
}
