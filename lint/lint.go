// Copyright © 2024 The ELPS authors

// Package lint provides static analysis for ELPS lisp source files.
//
// The linter is modeled after go vet: each check is an independent Analyzer
// that receives a parsed AST and reports diagnostics. The framework handles
// parsing, running analyzers, collecting results, and formatting output.
//
// Analyzers are composable and extensible — embedders can define custom
// checks alongside the built-in set.
package lint

import (
	"bytes"
	"context"
	"encoding/json"
	"errors"
	"fmt"
	"io"
	"log/slog"
	"os"
	"slices"
	"sort"
	"strings"
	"sync"
	"time"

	"github.com/luthersystems/elps/analysis"
	"github.com/luthersystems/elps/astutil"
	"github.com/luthersystems/elps/internal/fmtraw"
	"github.com/luthersystems/elps/lisp"
	"github.com/luthersystems/elps/lisp/lisplib"
	"github.com/luthersystems/elps/parser"
	"github.com/luthersystems/elps/parser/rdparser"
	"github.com/luthersystems/elps/parser/token"
)

// Severity indicates the severity level of a lint diagnostic.
type Severity int

const (
	// severityUnset is the unexported zero sentinel used for default
	// detection: a Diagnostic that never had a severity assigned holds it,
	// and Pass.Report fills it in from the analyzer's default.
	//
	// It is not a value in the severity vocabulary — it never leaves this
	// package under a name of its own. Every renderer resolves it to
	// "warning": String and MarshalJSON below, MaxSeverity, and outside this
	// package lsp.mapLintSeverity and cmd's diagnostic bridge, both of which
	// already fall back to warning. An embedder that constructs a custom
	// Analyzer and omits Severity therefore gets one answer everywhere
	// rather than two (#461).
	severityUnset Severity = iota
	SeverityError
	SeverityWarning
	SeverityInfo
)

// String renders the severity in the same vocabulary MarshalJSON emits and
// ParseSeverity/UnmarshalJSON accept: "error", "warning" or "info".
//
// The unset zero value renders as "warning", the documented default (#461).
// It used to render as "unknown" — a word MarshalJSON never emitted and
// UnmarshalJSON and ParseSeverity both refuse — so the same diagnostic was a
// "warning" down the JSON path and an "unknown" down every path that called
// String (mcpserver builds its wire struct from String), and "unknown" could
// not be filtered for or read back under either name.
//
// A value outside the enum still renders as "unknown": that is a corrupt
// Severity rather than an unset one, and there is no default it could be
// taken to mean.
func (s Severity) String() string {
	switch s {
	case SeverityError:
		return "error"
	case severityUnset, SeverityWarning:
		return "warning"
	case SeverityInfo:
		return "info"
	default:
		return "unknown"
	}
}

// MarshalJSON serializes the severity as a JSON string.
// An unset severity (zero value) is marshaled as "warning".
//
// This delegates to String rather than repeating the unset default, so the
// two cannot drift apart again the way they did in #461.
func (s Severity) MarshalJSON() ([]byte, error) {
	return json.Marshal(s.String())
}

// UnmarshalJSON deserializes a severity from a JSON string.
func (s *Severity) UnmarshalJSON(data []byte) error {
	var str string
	if err := json.Unmarshal(data, &str); err != nil {
		return err
	}
	switch str {
	case "error":
		*s = SeverityError
	case "warning":
		*s = SeverityWarning
	case "info":
		*s = SeverityInfo
	default:
		return fmt.Errorf("unknown severity: %q", str)
	}
	return nil
}

// ParseSeverity converts a string to a Severity value.
// Valid inputs: "error", "warning", "info".
func ParseSeverity(s string) (Severity, error) {
	switch s {
	case "error":
		return SeverityError, nil
	case "warning":
		return SeverityWarning, nil
	case "info":
		return SeverityInfo, nil
	default:
		return 0, fmt.Errorf("unknown severity: %q (valid: error, warning, info)", s)
	}
}

// MaxSeverity returns the most severe level found in the given diagnostics.
// Returns SeverityInfo if diags is empty (i.e., least severe / no problems).
// Severity ordering: SeverityError > SeverityWarning > SeverityInfo.
func MaxSeverity(diags []Diagnostic) Severity {
	if len(diags) == 0 {
		return SeverityInfo
	}
	maxSev := SeverityInfo // start at least severe
	for _, d := range diags {
		sev := d.Severity
		if sev == severityUnset {
			sev = SeverityWarning // matches MarshalJSON behavior
		}
		if sev < maxSev {
			maxSev = sev // lower numeric value = more severe
		}
	}
	return maxSev
}

// ShouldFail returns true if the diagnostics contain at least one finding
// at or above the given severity threshold.
func ShouldFail(diags []Diagnostic, threshold Severity) bool {
	if len(diags) == 0 {
		return false
	}
	return MaxSeverity(diags) <= threshold // lower numeric = more severe
}

// Analyzer defines a single lint check.
type Analyzer struct {
	// Name is a short identifier for this check (e.g. "set-usage").
	Name string

	// Doc is a human-readable description. The first line is a short summary.
	Doc string

	// Severity is the default severity for diagnostics from this analyzer.
	Severity Severity

	// Semantic indicates that this analyzer requires semantic analysis
	// (pass.Semantics != nil) to produce diagnostics. When true and
	// semantic analysis is not available, nolint directives targeting
	// this analyzer are treated as conditionally valid rather than unused.
	Semantic bool

	// Run executes the check. It should call pass.Report() for each finding.
	Run func(pass *Pass) error
}

// Pass provides context to a running analyzer.
type Pass struct {
	// Analyzer is the currently running check.
	Analyzer *Analyzer

	// Filename is the source file being analyzed.
	Filename string

	// Exprs are the top-level parsed expressions.
	Exprs []*lisp.LVal

	// Semantics holds the result of semantic analysis, if available.
	// Nil when semantic analysis has not been run (e.g. no --workspace flag).
	// Semantic analyzers should check for nil and return early.
	Semantics *analysis.Result

	// diagnostics collects reported findings.
	diagnostics []Diagnostic

	// shared is state every analyzer's Pass over one file shares: the
	// file's macro-expanded forms, computed once.
	shared *passShared
}

// Report records a diagnostic finding.
func (p *Pass) Report(d Diagnostic) {
	d.Analyzer = p.Analyzer.Name
	if d.Severity == severityUnset {
		d.Severity = p.Analyzer.Severity
	}
	p.diagnostics = append(p.diagnostics, d)
}

// ReportWithNotes records a diagnostic with additional hint text.
func (p *Pass) ReportWithNotes(d Diagnostic, notes ...string) {
	d.Analyzer = p.Analyzer.Name
	if d.Severity == severityUnset {
		d.Severity = p.Analyzer.Severity
	}
	d.Notes = append(d.Notes, notes...)
	p.diagnostics = append(p.diagnostics, d)
}

// ReportNode records a diagnostic spanning a node's source range. It
// extracts both start and end positions from the node. If the node
// lacks end position information, it falls back to using the symbol
// name length as a heuristic.
func (p *Pass) ReportNode(node *lisp.LVal, format string, args ...any) {
	d := Diagnostic{
		Message: fmt.Sprintf(format, args...),
	}
	if loc, ok := node.Source(); ok {
		d.Pos = Position{File: loc.File, Line: loc.Line, Col: loc.Col}
		if loc.EndLine > 0 && loc.EndCol > 0 {
			d.EndPos = Position{File: loc.File, Line: loc.EndLine, Col: loc.EndCol}
		} else if node.Type == lisp.LSymbol && len(node.Str) > 0 && loc.Col > 0 {
			d.EndPos = Position{File: loc.File, Line: loc.Line, Col: loc.Col + len(node.Str)}
		}
	}
	p.Report(d)
}

// Reportf is a convenience for reporting a diagnostic at a position.
func (p *Pass) Reportf(source *token.Location, format string, args ...any) {
	d := Diagnostic{
		Message: fmt.Sprintf(format, args...),
	}
	if source != nil {
		d.Pos = Position{File: source.File, Line: source.Line, Col: source.Col}
	}
	p.Report(d)
}

// Diagnostic is a single reported problem.
type Diagnostic struct {
	// Pos is the source location of the problem.
	Pos Position `json:"pos"`

	// EndPos is the end of the diagnostic range. When zero, editors
	// treat the diagnostic as zero-width (a single point). When set,
	// the range [Pos, EndPos) is highlighted.
	EndPos Position `json:"end_pos,omitempty"`

	// Message is a human-readable description of the problem.
	Message string `json:"message"`

	// Analyzer is the name of the check that found this problem.
	Analyzer string `json:"analyzer"`

	// Symbol is the name the problem is about, as the source spells it.
	// undefined-symbol sets it, and most checks leave it empty. A tool that
	// acts on the name (the language server offers a use-package for it)
	// reads it here rather than out of Message, whose wording can change.
	Symbol string `json:"symbol,omitempty"`

	// Severity is the severity level of the diagnostic.
	Severity Severity `json:"severity"`

	// Notes are optional hint text lines for the user.
	Notes []string `json:"notes,omitempty"`

	// Related points to additional source locations that help explain the
	// diagnostic, such as the original definition that conflicts with the
	// current one.
	Related []RelatedInformation `json:"related,omitempty"`

	// Unnecessary marks the diagnostic as "unnecessary" code (e.g., unused
	// variables). Editors may render these with faded text.
	Unnecessary bool `json:"unnecessary,omitempty"`

	// Deprecated marks the diagnostic as a use of deprecated code. Editors
	// may render the flagged range with strikethrough text.
	Deprecated bool `json:"deprecated,omitempty"`
}

// RelatedInformation describes an additional source location associated with a
// diagnostic.
type RelatedInformation struct {
	Location Position `json:"location"`
	Message  string   `json:"message"`
}

// Position identifies a location in source code.
type Position struct {
	File string `json:"file"`
	Line int    `json:"line"`
	Col  int    `json:"col,omitempty"`
}

// String returns the position in file:line format.
func (p Position) String() string {
	if p.Line == 0 {
		return p.File
	}
	if p.Col > 0 {
		return fmt.Sprintf("%s:%d:%d", p.File, p.Line, p.Col)
	}
	return fmt.Sprintf("%s:%d", p.File, p.Line)
}

// String returns the diagnostic in go vet style: file:line: message (analyzer)
// with optional note lines appended.
func (d Diagnostic) String() string {
	var sb strings.Builder
	fmt.Fprintf(&sb, "%s: %s (%s)", d.Pos, d.Message, d.Analyzer)
	for _, n := range d.Notes {
		sb.WriteString("\n  = note: " + n)
	}
	return sb.String()
}

// Linter runs a set of analyzers over source files.
type Linter struct {
	// Analyzers are the checks this linter runs.
	Analyzers []*Analyzer

	// Known are further checks that exist but may not run here. An embedder
	// with checks of its own passes all of them, also on a run it narrowed
	// to a few. DefaultAnalyzers are always known.
	//
	// unused-nolint needs them. Without them it cannot tell a "; nolint:"
	// that names an embedder's check which did not run from one that names
	// a check which does not exist, and reports both as a typo.
	Known []*Analyzer
}

// known returns every check the linter knows of, whether or not it runs:
// DefaultAnalyzers, l.Known and l.Analyzers. A check can appear twice.
func (l *Linter) known() []*Analyzer {
	return slices.Concat(DefaultAnalyzers(), l.Known, l.Analyzers)
}

// LintConfig configures the linter for a single run.
type LintConfig struct {
	// Workspace is the root directory for cross-file scanning.
	// Empty string disables workspace scanning.
	Workspace string

	// Registry provides Go-registered symbols (builtins, special ops, macros)
	// from an embedder's environment. These are merged with stdlib and
	// workspace symbols for semantic analysis. When nil, only stdlib symbols
	// are used.
	Registry *lisp.PackageRegistry

	// Excludes are glob patterns for files to skip during workspace scanning.
	Excludes []string

	// IncludeDirs are directory names that override ShouldSkipDir during
	// workspace scanning. A directory matching any entry will be walked
	// even if it would normally be skipped (e.g. "_examples").
	IncludeDirs []string

	// StdlibExports provides pre-extracted stdlib package exports. When nil,
	// LintFiles uses the default stdlib (loaded via lisplib.LoadLibrary).
	// Embedders that already have a configured env can pass
	// analysis.ExtractPackageExports(env.Runtime.Registry) here to avoid
	// the overhead of creating a temporary environment.
	//
	// The map and its slices are copied before use, so a map shared across
	// several runs is neither mutated nor read after the call returns.
	StdlibExports map[string][]analysis.ExternalSymbol

	// MacroExpander optionally expands user-macro calls at analysis time.
	// Embedders that boot a full environment can pass
	// &analysis.EnvMacroExpander{Env: env} to enable accurate symbol
	// resolution inside macro bodies.
	//
	// For most embedders, setting Env is simpler — it automatically creates
	// the expander and loads workspace macros. Use MacroExpander only when
	// you need a custom implementation.
	MacroExpander analysis.MacroExpander

	// Env is an optional runtime environment for macro expansion. When set
	// alongside a Workspace, workspace-defined macros are loaded into the
	// env and a MacroExpander is created automatically. This is the
	// recommended way for embedders to enable macro expansion — just pass
	// the env and elps handles the rest.
	//
	// If MacroExpander is also set, it takes precedence over Env.
	Env *lisp.LEnv

	// MacroLoadTimeout, when positive, bounds the load of the workspace
	// macros into Env as the editor bounds it
	// (analysis.LoadWorkspaceMacrosContext): each preamble form has a
	// budget of analysis.PreambleFormMaxSteps steps, and no form starts
	// after the timeout. Zero loads without a bound.
	//
	// The load evaluates the in-package, use-package, export, defmacro,
	// defun and set forms of every workspace file, so a set whose value
	// never finishes stops an unbounded lint run. The elps lint command
	// sets a bound: it evaluated no code before it loaded macros, and a
	// lint run in CI must end.
	MacroLoadTimeout time.Duration
}

// LintFiles analyzes source files with full workspace + embedder context.
// It handles workspace scanning, stdlib/registry symbol extraction, and
// semantic analysis configuration. The files slice contains resolved file
// paths (no glob expansion — callers handle that).
//
// When cfg is nil, checks run without workspace context. The let-recursion
// check still resolves local bindings within each file.
//
// A file that cannot be linted, because it cannot be read or does not
// parse, does not stop the run. LintFiles returns the diagnostics of the
// other files together with an error that joins the error of each such
// file, so the diagnostics are valid when the error is not nil. A workspace
// that cannot be scanned stops the run with no diagnostics.
func (l *Linter) LintFiles(cfg *LintConfig, files []string) ([]Diagnostic, error) {
	var analysisCfg *analysis.Config
	if cfg != nil && cfg.Workspace != "" {
		acfg, err := BuildAnalysisConfig(cfg)
		if err != nil {
			return nil, err
		}
		analysisCfg = acfg
	}

	var allDiags []Diagnostic
	var fileErrs []error
	for _, path := range files {
		src, err := os.ReadFile(path) //nolint:gosec // linter reads user-specified files
		if err != nil {
			fileErrs = append(fileErrs, fmt.Errorf("%s: %w", path, err))
			continue
		}
		var diags []Diagnostic
		if analysisCfg != nil {
			diags, err = l.LintFileWithAnalysis(src, path, analysisCfg)
		} else {
			diags, err = l.LintFile(src, path)
		}
		if err != nil {
			// A file that does not parse must not hide what the other files
			// have.
			fileErrs = append(fileErrs, err)
			continue
		}
		allDiags = append(allDiags, diags...)
	}
	return allDiags, errors.Join(fileErrs...)
}

// BuildAnalysisConfig constructs an analysis.Config from a LintConfig.
// It scans the workspace, extracts stdlib exports, and merges embedder
// registry symbols. This is exported for callers (like the CLI stdin path)
// that need to build the config separately from file linting.
func BuildAnalysisConfig(cfg *LintConfig) (*analysis.Config, error) {
	scanCfg := &analysis.ScanConfig{
		Excludes:    cfg.Excludes,
		IncludeDirs: cfg.IncludeDirs,
	}

	scan, err := analysis.ScanWorkspaceFiles(cfg.Workspace, scanCfg)
	if err != nil {
		return nil, fmt.Errorf("scanning workspace %s: %w", cfg.Workspace, err)
	}
	prescan := scan.Prescan()

	// Start with stdlib exports (either provided or extracted fresh).
	//
	// A caller-supplied map is copied, keys and slices both, before anything is
	// merged into it. Issue #437: this used to alias cfg.StdlibExports, so the
	// registry and workspace merges below wrote registry and workspace symbols
	// into the embedder's map — which the field's doc comment invites embedders
	// to build once and reuse — and two calls with the same map appended each
	// symbol twice. The inner copy matters as much as the outer one: appending
	// to a borrowed slice with spare capacity writes into the caller's backing
	// array (cf. #364). defaultStdlibExports() returns a map this function
	// owns, so that path needs no copy.
	var pkgExports map[string][]analysis.ExternalSymbol
	var stdlibEnv *lisp.LEnv
	if cfg.StdlibExports == nil {
		stdlibEnv = newStdlibEnv()
		pkgExports = analysis.ExtractPackageExports(stdlibEnv.Runtime.Registry)
	} else {
		pkgExports = make(map[string][]analysis.ExternalSymbol, len(cfg.StdlibExports))
		for pkg, syms := range cfg.StdlibExports {
			pkgExports[pkg] = append([]analysis.ExternalSymbol(nil), syms...)
		}
	}

	// Merge embedder registry exports
	if cfg.Registry != nil {
		regExports := analysis.ExtractPackageExports(cfg.Registry)
		for pkg, regSyms := range regExports {
			pkgExports[pkg] = append(pkgExports[pkg], regSyms...)
		}
	}

	// The workspace package exports are merged below, once the macros
	// have loaded: the macro calls of a file can define and export names.
	stdlibExports := pkgExports

	// Set up macro expansion. Explicit MacroExpander takes precedence;
	// otherwise, if Env is provided, load workspace macros and create one.
	expander := cfg.MacroExpander
	if expander == nil && cfg.Env != nil {
		// Unbounded unless MacroLoadTimeout is set: an embedder's lint is a
		// one-shot process that evaluates the preamble as the program
		// would, and the user can stop it.
		var errs []error
		if cfg.MacroLoadTimeout > 0 {
			ctx, cancel := context.WithTimeout(context.Background(), cfg.MacroLoadTimeout)
			load := analysis.LoadWorkspaceMacrosContext(ctx, cfg.Env, prescan.Preamble)
			cancel()
			errs = load.Errors
			if load.Unfinished < len(prescan.Preamble) {
				slog.Warn("workspace macro load stopped at its deadline; later forms did not load",
					"timeout", cfg.MacroLoadTimeout)
			}
		} else {
			errs = analysis.LoadWorkspaceMacros(cfg.Env, prescan.Preamble)
		}
		for _, err := range errs {
			slog.Warn("failed to load workspace macro", "error", err)
		}
		expander = &analysis.EnvMacroExpander{Env: cfg.Env}
	}
	var syntax analysis.MacroExpander
	if expander == nil {
		// Expand the standard library macros whose expansions bind names
		// (a method's receiver and formals).  Without an expansion those
		// names read as undefined.  It is a SyntaxExpander, so the analysis
		// of a file that calls none of them does not change.
		syntax = &bindingMacroExpander{env: stdlibEnv}
	}

	acfg := workspaceConfig(prescan, stdlibExports)
	acfg.MacroExpander, acfg.SyntaxExpander = expander, syntax
	if expander != nil {
		// A call of a workspace macro, such as (defhelper foo), defines
		// foo only when it expands. Add what the macro calls of each file
		// define to the tables, so the other files resolve those names
		// too (luthersystems/elps#953).
		if withGenerated, changed := scan.WithGeneratedDefinitions(acfg, nil, nil); changed {
			acfg = workspaceConfig(withGenerated.Prescan(), stdlibExports)
			acfg.MacroExpander, acfg.SyntaxExpander = expander, syntax
		}
	}

	// Build workspace refs so lint analyzers (e.g. unused-function) can check
	// cross-file references. This re-parses workspace files — acceptable for
	// CLI lint runs (typically <1s for ~100 files).
	acfg.WorkspaceRefs = analysis.ScanWorkspaceRefs(cfg.Workspace, acfg, scanCfg)

	return acfg, nil
}

// workspaceConfig returns the analysis config with the workspace tables of
// prescan and the package exports of the standard library and the
// registry, stdlib, which it does not write.
func workspaceConfig(prescan *analysis.WorkspacePrescan, stdlib map[string][]analysis.ExternalSymbol) *analysis.Config {
	pkgExports := make(map[string][]analysis.ExternalSymbol, len(stdlib)+len(prescan.PkgExports))
	for pkg, syms := range stdlib {
		pkgExports[pkg] = syms
	}
	for pkg, wsSyms := range prescan.PkgExports {
		// The full slice expression makes append copy, so a slice of
		// stdlib is not written.
		have := pkgExports[pkg]
		pkgExports[pkg] = append(have[:len(have):len(have)], wsSyms...)
	}
	return &analysis.Config{
		ExtraGlobals: prescan.AllDefs,
		// One index for every file this run analyzes, and for the
		// workspace scan below (luthersystems/elps#944).
		GlobalIndex:         analysis.NewGlobalIndex(prescan.AllDefs),
		PackageExports:      pkgExports,
		PackageSymbols:      prescan.PkgAllSymbols,
		DefForms:            prescan.DefForms,
		PackageImports:      prescan.PackageImports,
		DefaultPackage:      prescan.DefaultPackage,
		FilePackages:        prescan.FilePackages,
		RecordMethodsByFile: prescan.RecordMethodsByFile,
	}
}

// bindingMacros are the standard library macros that bind names in their
// arguments.  They are pure syntax: their expansion reads no state of the
// env that expands them.
var bindingMacros = map[string]bool{
	"s:make-record": true,
	"s:defmethod":   true,
	// s:make-interface quotes its method specs; without an expansion
	// their names read as calls.
	"s:make-interface": true,
}

// bindingMacroExpander expands only bindingMacros, with the standard
// library.  It boots a standard library env on its first expansion when it
// was given none, so a run whose files never call a binding macro pays
// nothing.
type bindingMacroExpander struct {
	env  *lisp.LEnv
	once sync.Once
	exp  analysis.MacroExpander
}

func (b *bindingMacroExpander) ExpandMacro(form *lisp.LVal, pkg string) *lisp.LVal {
	if !bindingMacros[astutil.HeadSymbol(form)] {
		return nil
	}
	b.once.Do(func() {
		if b.env == nil {
			b.env = newStdlibEnv()
		}
		b.exp = &analysis.EnvMacroExpander{Env: b.env}
	})
	return b.exp.ExpandMacro(form, pkg)
}

// newStdlibEnv creates a temporary ELPS env with the standard library
// loaded.
func newStdlibEnv() *lisp.LEnv {
	env := lisp.NewEnv(nil)
	env.Runtime.Reader = parser.NewReader()
	env.Runtime.Library = &lisp.RelativeFileSystemLibrary{}
	lisp.InitializeUserEnv(env)
	lisplib.LoadLibrary(env)
	return env
}

// LintFile analyzes a single source file and returns all diagnostics.
// Semantic analyzers are no-ops because no analysis.Result is provided.
func (l *Linter) LintFile(source []byte, filename string) ([]Diagnostic, error) {
	return l.LintFileWithContext(source, filename, nil)
}

// LintFileWithContext analyzes a source file with optional semantic analysis results.
// When semantics is nil, semantic analyzers (undefined-symbol, unused-variable, etc.)
// are no-ops. When non-nil, they use the scope and reference data for deeper checks.
func (l *Linter) LintFileWithContext(source []byte, filename string, semantics *analysis.Result) ([]Diagnostic, error) {
	s := token.NewScanner(filename, bytes.NewReader(source))
	p := rdparser.NewFormatting(s)

	exprs, err := p.ParseProgram()
	if err != nil {
		return nil, fmt.Errorf("%s: %w", filename, err)
	}

	var all []Diagnostic

	shared := &passShared{}
	for _, analyzer := range l.Analyzers {
		pass := &Pass{
			Analyzer:  analyzer,
			Filename:  filename,
			Exprs:     exprs,
			Semantics: semantics,
			shared:    shared,
		}
		if err := analyzer.Run(pass); err != nil {
			return nil, fmt.Errorf("%s: analyzer %s: %w", filename, analyzer.Name, err)
		}
		// Set file on diagnostics that don't have one
		for i := range pass.diagnostics {
			if pass.diagnostics[i].Pos.File == "" {
				pass.diagnostics[i].Pos.File = filename
			}
		}
		all = append(all, pass.diagnostics...)
	}

	// Filter suppressed diagnostics (;nolint comments)
	all, nolintMap := filterSuppressed(all, exprs)

	// Build set of all known analyzer names for unknown-analyzer detection.
	// Use every known analyzer, not only l.Analyzers, so that --checks
	// filtering does not cause valid analyzer names to be flagged as unknown.
	known := l.known()
	knownAnalyzers := make(map[string]bool, len(known)+1)
	for _, a := range known {
		knownAnalyzers[a.Name] = true
	}
	// unused-nolint is synthetic (not a registered Analyzer) but valid in directives.
	knownAnalyzers["unused-nolint"] = true

	// Build set of semantic-only analyzer names for conditional nolint handling.
	semanticAnalyzers := make(map[string]bool)
	for _, a := range known {
		if a.Semantic {
			semanticAnalyzers[a.Name] = true
		}
	}

	// Build the set of analyzers that actually ran, and detect whether this
	// run was narrowed (e.g. by --checks). A directive naming an analyzer
	// that was not run is not stale — the check simply never had a chance to
	// fire — so reporting it as unused is a false positive.
	enabledAnalyzers := make(map[string]bool, len(l.Analyzers))
	for _, a := range l.Analyzers {
		enabledAnalyzers[a.Name] = true
	}
	enabledAnalyzers["unused-nolint"] = true
	narrowedRun := false
	for _, a := range known {
		if !enabledAnalyzers[a.Name] {
			narrowedRun = true
			break
		}
	}

	// Emit unused-nolint diagnostics for stale directives.
	var unusedNolints []Diagnostic
	for _, info := range nolintMap {
		if info.used {
			continue
		}

		// In syntactic mode, skip nolint directives that exclusively target
		// semantic-only analyzers. These are valid when running with --workspace
		// but the underlying analyzers produce no diagnostics without it.
		if semantics == nil && info.directive != "" {
			allSemantic := true
			for _, name := range strings.Split(info.directive, ",") {
				name = strings.TrimSpace(name)
				if name != "" && !semanticAnalyzers[name] {
					allSemantic = false
					break
				}
			}
			if allSemantic {
				continue
			}
		}

		// On a narrowed run (--checks), a directive is only stale if at
		// least one analyzer it names actually ran. A bare directive
		// suppresses every analyzer, so on a narrowed run it can never be
		// shown to be stale at all.
		if narrowedRun {
			if info.directive == "" {
				continue
			}
			anyEnabled := false
			for _, name := range strings.Split(info.directive, ",") {
				name = strings.TrimSpace(name)
				// An unknown name is still worth reporting: it is a typo
				// regardless of which analyzers ran.
				if name != "" && (enabledAnalyzers[name] || !knownAnalyzers[name]) {
					anyEnabled = true
					break
				}
			}
			if !anyEnabled {
				continue
			}
		}

		msg := "nolint directive does not suppress any diagnostic"
		// Check for unknown analyzer names in specific directives.
		if info.directive != "" {
			var unknown []string
			for _, name := range strings.Split(info.directive, ",") {
				name = strings.TrimSpace(name)
				if name != "" && !knownAnalyzers[name] {
					unknown = append(unknown, name)
				}
			}
			if len(unknown) > 0 {
				msg = "nolint directive references unknown analyzer(s): " + strings.Join(unknown, ", ")
			}
		}
		unusedNolints = append(unusedNolints, Diagnostic{
			Pos:      Position{File: filename, Line: info.source.Line, Col: info.source.Col},
			Message:  msg,
			Analyzer: "unused-nolint",
			Severity: SeverityWarning,
			Notes:    []string{"remove the nolint directive or fix the analyzer name", "; nolint:unused-nolint"},
		})
	}

	// Allow ; nolint:unused-nolint to self-suppress. Only explicit mentions
	// of "unused-nolint" suppress the diagnostic — a bare ; nolint that didn't
	// suppress anything is still reported as unused.
	for i := len(unusedNolints) - 1; i >= 0; i-- {
		d := unusedNolints[i]
		info, ok := nolintMap[d.Pos.Line]
		if !ok || info.directive == "" {
			continue
		}
		for _, name := range strings.Split(info.directive, ",") {
			if strings.TrimSpace(name) == "unused-nolint" {
				unusedNolints = append(unusedNolints[:i], unusedNolints[i+1:]...)
				break
			}
		}
	}

	all = append(all, unusedNolints...)

	// Sort by file, then line
	sort.Slice(all, func(i, j int) bool {
		if all[i].Pos.File != all[j].Pos.File {
			return all[i].Pos.File < all[j].Pos.File
		}
		return all[i].Pos.Line < all[j].Pos.Line
	})

	return all, nil
}

// LintFileWithAnalysis parses, analyzes, and lints a source file in one call.
// This is a convenience that runs semantic analysis and passes the result to
// all analyzers.
//
// cfg is not modified. The filename is stamped on a shallow copy
// (analysis.ConfigForFile), so one config may be reused across files and
// shared between goroutines. Issue #444: this used to assign cfg.Filename in
// place, which left the caller's config naming whichever file ran last and
// raced two goroutines linting different files through one config. A nil cfg
// is analysed as a zero config.
func (l *Linter) LintFileWithAnalysis(source []byte, filename string, cfg *analysis.Config) ([]Diagnostic, error) {
	s := token.NewScanner(filename, bytes.NewReader(source))
	p := rdparser.New(s)

	exprs, err := p.ParseProgram()
	if err != nil {
		return nil, fmt.Errorf("%s: %w", filename, err)
	}

	// ConfigForFile handles a nil cfg, so there is no nil branch here.
	result := analysis.Analyze(exprs, analysis.ConfigForFile(cfg, filename))

	return l.LintFileWithContext(source, filename, result)
}

// nolintInfo tracks a nolint directive and its source location.
type nolintInfo struct {
	directive string         // "" for suppress-all, or "analyzer1,analyzer2"
	source    token.Location // location of the nolint comment itself
	used      bool           // whether this directive suppressed at least one diagnostic
}

// filterSuppressed removes diagnostics on lines with ;nolint comments and
// returns the filtered diagnostics plus a map of all nolint entries (with
// usage tracking). Callers can inspect entries where used==false to emit
// unused-nolint warnings.
func filterSuppressed(diags []Diagnostic, exprs []*lisp.LVal) ([]Diagnostic, map[int]*nolintInfo) {
	// Build a map of line -> nolint directives from trailing comments
	nolintLines := make(map[int]*nolintInfo)
	walkForNolint(exprs, nolintLines)

	var filtered []Diagnostic
	for _, d := range diags {
		info, ok := nolintLines[d.Pos.Line]
		if !ok {
			filtered = append(filtered, d)
			continue
		}
		// Empty directive = suppress all
		if info.directive == "" {
			info.used = true
			continue
		}
		// Check if this specific analyzer is suppressed
		suppressed := false
		for _, name := range strings.Split(info.directive, ",") {
			if directiveSuppresses(strings.TrimSpace(name), d.Analyzer) {
				suppressed = true
				break
			}
		}
		if suppressed {
			info.used = true
		} else {
			filtered = append(filtered, d)
		}
	}
	return filtered, nolintLines
}

// nolintFamilies maps a directive name to the other analyzers it also
// suppresses.  shadowing is the family name for hiding a name: its own
// local-binding diagnostics and builtin-shadowing's top-level ones, so one
// "; nolint:shadowing" silences either (issue #736).  The narrower name
// still works on its own.
var nolintFamilies = map[string][]string{
	"shadowing": {"builtin-shadowing"},
}

// directiveSuppresses reports whether a nolint directive naming name
// suppresses a diagnostic from analyzer.
func directiveSuppresses(name, analyzer string) bool {
	if name == analyzer {
		return true
	}
	for _, member := range nolintFamilies[name] {
		if member == analyzer {
			return true
		}
	}
	return false
}

// walkForNolint finds ;nolint comments and maps them to line numbers.
func walkForNolint(exprs []*lisp.LVal, lines map[int]*nolintInfo) {
	for _, expr := range exprs {
		walkNodeForNolint(expr, lines)
	}
}

func walkNodeForNolint(v *lisp.LVal, lines map[int]*nolintInfo) {
	if v == nil {
		return
	}
	if m := fmtraw.Meta(v); m != nil {
		checkNolintToken(m.TrailingComment, lines)
		for _, c := range m.LeadingComments {
			checkNolintToken(c, lines)
		}
		for _, c := range m.InnerTrailingComments {
			checkNolintToken(c, lines)
		}
	}
	for _, child := range v.Cells {
		walkNodeForNolint(child, lines)
	}
}

func checkNolintToken(tok *token.Token, lines map[int]*nolintInfo) {
	if tok == nil || tok.Source == nil {
		return
	}
	text := strings.TrimSpace(tok.Text)
	// Strip comment prefix
	text = strings.TrimLeft(text, ";")
	text = strings.TrimSpace(text)

	if !strings.HasPrefix(text, "nolint") {
		return
	}
	rest := strings.TrimPrefix(text, "nolint")
	if rest == "" {
		lines[tok.Source.Line] = &nolintInfo{
			source: *tok.Source,
		}
		return
	}
	if strings.HasPrefix(rest, ":") {
		lines[tok.Source.Line] = &nolintInfo{
			directive: strings.TrimPrefix(rest, ":"),
			source:    *tok.Source,
		}
	}
}

// FormatText writes diagnostics in go vet text format.
func FormatText(w io.Writer, diags []Diagnostic) {
	for _, d := range diags {
		fmt.Fprintln(w, d.String()) //nolint:errcheck // best-effort output to writer
	}
}

// FormatJSON writes diagnostics as JSON.
func FormatJSON(w io.Writer, diags []Diagnostic) error {
	enc := json.NewEncoder(w)
	enc.SetIndent("", "  ")
	return enc.Encode(diags)
}

// DefaultAnalyzers returns the built-in set of lint checks.
func DefaultAnalyzers() []*Analyzer {
	return []*Analyzer{
		AnalyzerSetUsage,
		AnalyzerInPackageToplevel,
		AnalyzerPackageBuiltins,
		AnalyzerLispPackageSeal,
		AnalyzerBuiltinShadowing,
		AnalyzerIfArity,
		AnalyzerLetBindings,
		AnalyzerLetRecursion,
		AnalyzerDefunStructure,
		AnalyzerLambdaList,
		AnalyzerDuplicateBinding,
		AnalyzerBlankRead,
		AnalyzerDuplicateKeyword,
		AnalyzerCondStructure,
		AnalyzerBuiltinArity,
		AnalyzerQuoteCall,
		AnalyzerCondMissingElse,
		AnalyzerRethrowContext,
		AnalyzerLoopVariableCapture,
		AnalyzerTestOutsideTestFile,
		AnalyzerComparatorMutation,
		AnalyzerIterationMutation,
		AnalyzerStableMutation,
		AnalyzerStableMutableGlobal,
		AnalyzerIgnoredResult,
		AnalyzerUnnecessaryProgn,
		AnalyzerWithCleanupForms,
		AnalyzerUndefinedSymbol,
		AnalyzerUnusedVariable,
		AnalyzerUnusedFunction,
		AnalyzerShadowing,
		AnalyzerUserArity,
		AnalyzerDuplicateDefinition,
		AnalyzerDeprecated,
		AnalyzerRemovedBuiltin,
		AnalyzerHandlerOrder,
		AnalyzerRecordSetOutsideMethod,
		AnalyzerRecordTypeBinding,
		AnalyzerRecordFieldMutation,
		AnalyzerRecordUnknownMember,
		AnalyzerRecordCheckWrites,
		AnalyzerRecordMethodArity,
		AnalyzerRecordDefmethodType,
		AnalyzerRecordPlainSet,
		AnalyzerRecordCapturedSet,
		AnalyzerRecordDefmethodNotToplevel,
		AnalyzerNestedDefun,
		AnalyzerSchemaTypeUnion,
		AnalyzerMatchUnreachable,
		AnalyzerUsePackageHidesLisp,
		AnalyzerMacroQuotedHead,
	}
}
