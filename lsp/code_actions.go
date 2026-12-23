// Copyright © 2024 The ELPS authors

package lsp

import (
	"fmt"
	"slices"
	"strings"

	"github.com/luthersystems/elps/analysis"
	"github.com/tliron/glsp"
	protocol "github.com/tliron/glsp/protocol_3_16"
)

// textDocumentCodeAction handles the textDocument/codeAction request.
// It returns quick-fix actions for diagnostics in the requested range.
func (s *Server) textDocumentCodeAction(_ *glsp.Context, params *protocol.CodeActionParams) (any, error) {
	doc := s.docs.Get(params.TextDocument.URI)
	if doc == nil {
		return nil, nil
	}
	// An over-limit document has no AST or analysis (see Document.parse), so
	// unresolvedRefActions has nothing to offer -- but the lint quick fixes
	// below do not need one. They act on the diagnostics the CLIENT sent, and
	// a client that received a diagnostic while the document was small keeps
	// sending it: the debounce republishes 300ms after the edit that crossed
	// the limit, and nothing invalidates what the client already holds. So a
	// stale-but-genuine diagnostic reaches this handler routinely, and both
	// suppressLintAction and fixUndefinedSymbol split the WHOLE content to
	// place their edit -- linear allocation over a document the size limit
	// exists to keep off the hot path, exactly as in hover and the rest.
	// Nothing to fix.
	if doc.OverLimit() {
		return nil, nil
	}

	// If the client only wants specific kinds, check we support them.
	if len(params.Context.Only) > 0 {
		if !slicesContains(params.Context.Only, protocol.CodeActionKindQuickFix) {
			return nil, nil
		}
	}

	s.ensureAnalysis(doc)

	doc.mu.Lock()
	content := doc.Content
	docAnalysis := doc.analysis
	cachedDiags := doc.publishedDiagnostics
	doc.mu.Unlock()

	s.analysisCfgMu.RLock()
	cfg := s.analysisCfg
	s.analysisCfgMu.RUnlock()

	var actions []protocol.CodeAction

	for _, diag := range params.Context.Diagnostics {
		// Only handle diagnostics from our lint source.
		if diag.Source == nil {
			continue
		}

		switch *diag.Source {
		case "elps-lint":
			analyzerName := diagnosticAnalyzerName(diag)
			if analyzerName == "" {
				// Workaround for glsp v0.2.2 bug: IntegerOrString.UnmarshalJSON
				// uses a value receiver, so Code.Value is always nil after JSON
				// round-trip from the client. Look up the original diagnostic we
				// published (which has the correct Code) by matching position
				// and message.
				analyzerName = lookupCachedAnalyzerName(cachedDiags, diag)
			}

			switch analyzerName {
			case "undefined-symbol":
				actions = append(actions,
					fixUndefinedSymbol(params.TextDocument.URI, packageAction{symName: diagnosticSymbol(cachedDiags, diag), content: content, cfg: cfg, diag: &diag})...)
			case "unused-variable", "unused-function":
				// Offer nolint suppression for unused warnings.
				actions = append(actions,
					suppressLintAction(params.TextDocument.URI, diag, analyzerName, content))
			default:
				// All lint diagnostics can be suppressed with nolint.
				if analyzerName != "" {
					actions = append(actions,
						suppressLintAction(params.TextDocument.URI, diag, analyzerName, content))
				}
			}
		case "elps":
			// Parse errors — no quick fixes available.
		}
	}

	// Also offer "add use-package" for unresolved refs from analysis
	// that overlap with the requested range.
	actions = append(actions,
		unresolvedRefActions(params.TextDocument.URI, params.Range, referenceAction{res: docAnalysis, content: content, cfg: cfg})...)

	if len(actions) == 0 {
		return nil, nil
	}
	return actions, nil
}

// fixUndefinedSymbol creates code actions to add use-package for the
// undefined symbol opts.symName, which opts.diag reports.
func fixUndefinedSymbol(uri string, opts packageAction) []protocol.CodeAction {
	if opts.cfg == nil || opts.symName == "" {
		return nil
	}
	return usePackageActions(uri, opts.diag.Range, opts)
}

// referenceAction holds reference analysis and source configuration.
type referenceAction struct {
	// res contains reference analysis.
	res *analysis.Result
	// content contains document text.
	content string
	// cfg contains analysis configuration.
	cfg *analysis.Config
}

// unresolvedRefActions creates code actions for unresolved references that
// overlap with the requested range.
func unresolvedRefActions(uri string, rng protocol.Range, opts referenceAction) []protocol.CodeAction {
	res, content, cfg := opts.res, opts.content, opts.cfg

	if res == nil || cfg == nil {
		return nil
	}
	var actions []protocol.CodeAction
	for _, ref := range res.Unresolved {
		if ref.Source == nil || ref.Source.Line == 0 {
			continue
		}
		refLine := safeUint(ref.Source.Line - 1)
		if refLine < rng.Start.Line || refLine > rng.End.Line {
			continue
		}
		actions = append(actions,
			usePackageActions(uri, elpsToLSPRange(ref.Source, len(ref.Name)), packageAction{symName: ref.Name, content: content, cfg: cfg, diag: nil})...)
	}
	return actions
}

// packageAction holds the unresolved symbol and package action context.
type packageAction struct {
	// symName is the unresolved symbol name.
	symName string
	// content contains document text.
	content string
	// cfg contains analysis configuration.
	cfg *analysis.Config
	// diag is the unresolved reference diagnostic.
	diag *protocol.Diagnostic
}

// usePackageActions searches all package exports for a symbol name and returns
// code actions that insert (use-package 'pkg) at the top of the file.
func usePackageActions(uri string, _ protocol.Range, opts packageAction) []protocol.CodeAction {
	symName, content, cfg, diag := opts.symName, opts.content, opts.cfg, opts.diag

	packages := make([]string, 0, len(cfg.PackageExports))
	for pkg := range cfg.PackageExports {
		packages = append(packages, pkg)
	}
	slices.Sort(packages)

	var actions []protocol.CodeAction
	for _, pkg := range packages {
		exports := cfg.PackageExports[pkg]
		for _, sym := range exports {
			if sym.Name == symName {
				title := fmt.Sprintf("Add (use-package '%s)", pkg)
				insertText := fmt.Sprintf("(use-package '%s)\n", pkg)
				insertPos := usePackageInsertPosition(content)
				kind := protocol.CodeActionKindQuickFix
				action := protocol.CodeAction{
					Title: title,
					Kind:  &kind,
					Edit: &protocol.WorkspaceEdit{
						Changes: map[string][]protocol.TextEdit{
							uri: {
								{
									Range:   protocol.Range{Start: insertPos, End: insertPos},
									NewText: insertText,
								},
							},
						},
					},
				}
				if diag != nil {
					action.Diagnostics = []protocol.Diagnostic{*diag}
				}
				actions = append(actions, action)
				break // one action per package
			}
		}
	}
	if len(actions) == 1 {
		actions[0].IsPreferred = boolPtr(true)
	}
	return actions
}

func diagnosticAnalyzerName(diag protocol.Diagnostic) string {
	if analyzer := diagnosticCodeString(diag.Code); analyzer != "" {
		return analyzer
	}
	if analyzer := diagnosticDataAnalyzer(diag.Data); analyzer != "" {
		return analyzer
	}
	return ""
}

// diagnosticCodeString extracts the analyzer name from a diagnostic Code field.
// The glsp library (v0.2.2) has a bug where IntegerOrString.UnmarshalJSON uses
// a value receiver, so Value is always nil after JSON round-trip from the client.
// We work around this by also checking if Value is a float64 (JSON number
// deserialized via encoding/json into any) and by looking at the raw interface.
func diagnosticCodeString(code *protocol.IntegerOrString) string {
	if code == nil {
		return ""
	}
	switch v := code.Value.(type) {
	case string:
		return v
	case float64:
		// JSON numbers deserialize as float64 into any — not a valid analyzer name.
		return ""
	default:
		return ""
	}
}

func diagnosticDataAnalyzer(data any) string {
	return diagnosticDataString(data, "analyzer")
}

// diagnosticDataString returns the string diagnosticData stored under key,
// or "".
func diagnosticDataString(data any, key string) string {
	m, _ := data.(map[string]any)
	s, _ := m[key].(string)
	return s
}

// diagnosticSymbol returns the name diag is about (lint.Diagnostic.Symbol),
// or "". The client normally sends back the data the server published with
// the diagnostic. A client without data support (it is optional in LSP)
// drops it, so the published diagnostic is the fallback.
//
// "" costs the user nothing they can see: unresolvedRefActions offers the
// same use-package for each unresolved name in the requested range.
func diagnosticSymbol(cached []protocol.Diagnostic, diag protocol.Diagnostic) string {
	if name := diagnosticDataString(diag.Data, "symbol"); name != "" {
		return name
	}
	if c := lookupCachedDiagnostic(cached, diag); c != nil {
		return diagnosticDataString(c.Data, "symbol")
	}
	return ""
}

// lookupCachedAnalyzerName finds a matching diagnostic in the cached list
// and returns its Code as a string. This works around the glsp bug where
// Code.Value is lost during JSON round-trip.
func lookupCachedAnalyzerName(cached []protocol.Diagnostic, diag protocol.Diagnostic) string {
	if c := lookupCachedDiagnostic(cached, diag); c != nil {
		return diagnosticCodeString(c.Code)
	}
	return ""
}

// lookupCachedDiagnostic returns the published diagnostic with diag's start
// and message, or nil.
func lookupCachedDiagnostic(cached []protocol.Diagnostic, diag protocol.Diagnostic) *protocol.Diagnostic {
	for i := range cached {
		c := &cached[i]
		if c.Range.Start == diag.Range.Start && c.Message == diag.Message {
			return c
		}
	}
	return nil
}

// suppressLintAction creates a code action that adds a ; nolint:analyzer-name
// comment to the end of the diagnostic line.
func suppressLintAction(uri string, diag protocol.Diagnostic, analyzer, content string) protocol.CodeAction {
	line := int(diag.Range.Start.Line)
	lines := strings.Split(content, "\n")
	lineEnd := 0
	if line >= 0 && line < len(lines) {
		lineEnd = len(lines[line])
	}

	kind := protocol.CodeActionKindQuickFix
	insertPos := protocol.Position{Line: diag.Range.Start.Line, Character: safeUint(lineEnd)}
	return protocol.CodeAction{
		Title:       "Suppress with ; nolint:" + analyzer,
		Kind:        &kind,
		Diagnostics: []protocol.Diagnostic{diag},
		Edit: &protocol.WorkspaceEdit{
			Changes: map[string][]protocol.TextEdit{
				uri: {
					{
						Range:   protocol.Range{Start: insertPos, End: insertPos},
						NewText: " ; nolint:" + analyzer,
					},
				},
			},
		},
	}
}

// usePackageInsertPosition finds the best position to insert a use-package form.
// It inserts after the last existing use-package or in-package at the top of
// the file, or at the very beginning if none exist.
func usePackageInsertPosition(content string) protocol.Position {
	lines := strings.Split(content, "\n")
	lastPkgLine := -1
	for i, line := range lines {
		trimmed := strings.TrimSpace(line)
		if strings.HasPrefix(trimmed, "(in-package ") ||
			strings.HasPrefix(trimmed, "(use-package ") {
			lastPkgLine = i
		}
	}
	if lastPkgLine >= 0 {
		// Insert after the last package-related form.
		return protocol.Position{
			Line:      safeUint(lastPkgLine + 1),
			Character: 0,
		}
	}
	// Insert at the very beginning.
	return protocol.Position{Line: 0, Character: 0}
}

// slicesContains checks if a string slice contains a value.
func slicesContains(ss []string, v string) bool {
	for _, s := range ss {
		if s == v {
			return true
		}
	}
	return false
}
