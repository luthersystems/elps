// Copyright © 2026 The ELPS authors

package minifier

import (
	"bytes"
	"encoding/json"
	"os"
	"path/filepath"
	"testing"

	"github.com/luthersystems/elps/analysis"
	"github.com/luthersystems/elps/lisp"
	"github.com/luthersystems/elps/parser"
	"github.com/luthersystems/elps/parser/rdparser"
	"github.com/luthersystems/elps/parser/token"
	"github.com/stretchr/testify/assert"
	"github.com/stretchr/testify/require"
)

func TestMinifySource_DeterministicAndScopeAware(t *testing.T) {
	src := []byte(`(defun outer (value)
  (let ((value value))
    value))
`)

	out1, map1, err := MinifySource(src, "test.lisp", nil)
	require.NoError(t, err)

	out2, map2, err := MinifySource(src, "test.lisp", nil)
	require.NoError(t, err)

	assert.Equal(t, string(out1), string(out2))
	assert.Equal(t, map1.Entries, map2.Entries)
	assert.Equal(t, "(defun x1 (x2) (let ((x3 x2)) x3))\n", string(out1))
	require.Len(t, map1.Entries, 3)
	assert.Equal(t, "outer", map1.MinifiedToOriginal["x1"])
	assert.Equal(t, "value", map1.MinifiedToOriginal["x2"])
	assert.Equal(t, "value", map1.MinifiedToOriginal["x3"])
}

// _ binds nothing and reading it is an error, so the minifier keeps it: a
// new name would bind it and make a failing read work.
func TestMinifySource_KeepsBlank(t *testing.T) {
	src := []byte(`(defun a2 (x) (let ((_ x)) _))
(defun a3 (x) (let* ((_ x) (_ 2)) (list _)))
(defun a4 (_ _ x) (flet ((_ (y) y)) (_ x)))
`)
	out, _, err := MinifySource(src, "blank.lisp", nil)
	require.NoError(t, err)
	assert.Equal(t, "(defun x1 (x2) (let ((_ x2)) _))\n"+
		"(defun x3 (x4) (let* ((_ x4) (_ 2)) (list _)))\n"+
		"(defun x5 (_ _ x6) (flet ((_ (x7) x7)) (_ x6)))\n", string(out))
}

func TestMinifySource_PreservesQuotedDataAndQualifiedSymbols(t *testing.T) {
	src := []byte(`(defun demo (value)
  '(value pkg:qualified :kw)
  pkg:qualified
  value)
`)

	out, symMap, err := MinifySource(src, "quoted.lisp", nil)
	require.NoError(t, err)

	assert.Equal(t, "(defun x1 (value) '(value pkg:qualified :kw) pkg:qualified value)\n", string(out))
	assert.Len(t, symMap.Entries, 1)
}

func TestMinifySource_ExportedSymbolsPreservedByDefault(t *testing.T) {
	src := []byte(`(export 'public)
(defun public (arg)
  arg)
`)

	out, symMap, err := MinifySource(src, "exports.lisp", nil)
	require.NoError(t, err)

	assert.Equal(t, "(export 'public)\n(defun public (x1) x1)\n", string(out))
	assert.Len(t, symMap.Entries, 1)
	assert.Equal(t, "arg", symMap.MinifiedToOriginal["x1"])
}

func TestMinifySource_RenameExportsOptionPreservesQuotedNames(t *testing.T) {
	src := []byte(`(export 'public)
(defun public (arg)
  arg)
`)

	out, symMap, err := MinifySource(src, "exports.lisp", &Config{RenameExports: true})
	require.NoError(t, err)

	assert.Equal(t, "(export 'public)\n(defun public (x1) x1)\n", string(out))
	assert.Len(t, symMap.Entries, 1)
	assert.NotContains(t, symMap.OriginalToMinified, "public")
}

func TestMinifySource_PreserveParams(t *testing.T) {
	src := []byte(`(defun greet (name greeting)
  (format-string "%s, %s!" greeting name))
`)

	cfg := &Config{PreserveParams: true}
	out, symMap, err := MinifySource(src, "test.lisp", cfg)
	require.NoError(t, err)

	// Exact output: function name renamed, params and body refs preserved.
	assert.Equal(t, "(defun x1 (name greeting) (format-string \"%s, %s!\" greeting name))\n", string(out))
	assert.Equal(t, "greet", symMap.MinifiedToOriginal["x1"])
	assert.Len(t, symMap.Entries, 1, "only the function name should be renamed")
}

func TestMinifySource_PreserveParams_Lambda(t *testing.T) {
	src := []byte(`(set handler (lambda (request response) response))
`)

	cfg := &Config{PreserveParams: true}
	out, symMap, err := MinifySource(src, "test.lisp", cfg)
	require.NoError(t, err)

	// handler is an unresolved computed target, so its spelling is unchanged.
	// Lambda params are preserved by PreserveParams.
	assert.Equal(t, "(set handler (lambda (request response) response))\n", string(out))
	assert.Empty(t, symMap.Entries, "nothing should be renamed")
}

func TestMinifySource_PreserveParams_Defmacro(t *testing.T) {
	src := []byte(`(defmacro with-retry (retries body)
  (list 'dotimes (list retries) body))
`)

	cfg := &Config{PreserveParams: true}
	out, symMap, err := MinifySource(src, "test.lisp", cfg)
	require.NoError(t, err)

	result := string(out)
	// Macro name preserved (global macros are not renamed by default).
	// Params should be preserved.
	assert.Contains(t, result, "(retries body)")
	assert.NotContains(t, symMap.OriginalToMinified, "retries")
	assert.NotContains(t, symMap.OriginalToMinified, "body")
}

func TestMinify_ExclusionsAndMultiFileSession(t *testing.T) {
	inputs := []InputFile{
		{
			Path: "a.lisp",
			Source: []byte(`(defun keep-name (first)
  first)
`),
		},
		{
			Path: "b.lisp",
			Source: []byte(`(defun helper (second)
  second)
`),
		},
	}

	result, err := Minify(inputs, &Config{
		Exclusions: map[string]bool{"keep-name": true},
	})
	require.NoError(t, err)
	require.Len(t, result.Files, 2)

	assert.Equal(t, "(defun keep-name (x1) x1)\n", string(result.Files[0].Output))
	assert.Equal(t, "(defun x2 (x3) x3)\n", string(result.Files[1].Output))
	assert.Equal(t, "first", result.SymbolMap.MinifiedToOriginal["x1"])
	assert.Equal(t, "helper", result.SymbolMap.MinifiedToOriginal["x2"])
	assert.Equal(t, "second", result.SymbolMap.MinifiedToOriginal["x3"])
}

func TestMinify_MultiFileRewritesCrossFileReferences(t *testing.T) {
	inputs := []InputFile{
		{
			Path:   "a.lisp",
			Source: []byte("(defun helper () 42)\n"),
		},
		{
			Path:   "b.lisp",
			Source: []byte("(defun outer () (helper))\n"),
		},
	}

	result, err := Minify(inputs, &Config{})
	require.NoError(t, err)
	require.Len(t, result.Files, 2)

	assert.Equal(t, "(defun x1 () 42)\n", string(result.Files[0].Output))
	assert.Equal(t, "(defun x2 () (x1))\n", string(result.Files[1].Output))
	assert.Equal(t, "helper", result.SymbolMap.MinifiedToOriginal["x1"])
	assert.Equal(t, "outer", result.SymbolMap.MinifiedToOriginal["x2"])
}

// TestMinify_QuotedDefNameCrossFileReferencePreserved pins the cross-file
// half of elps#577.
//
// The minifier resolves a reference in b.lisp to a definition in a.lisp by
// POSITION: buildAssignments keys the winning new name by symbolLookupKey, and
// applyAssignments looks the reference's symbol up under the same key.  The two
// sides of that key are produced by different code -- the definition side by
// this package's scanProgramSymbols, the reference side by analysis, which
// rebuilds an ExtraGlobals entry into a fresh *Symbol -- so they agree only for
// as long as both measure a name's span the same way.
//
// They stopped agreeing when analysis moved to astutil.SymbolLoc and this
// package still used astutil.SourceLoc: for a QUOTED name the two differ by
// exactly the one byte the reader quote occupies, the lookup missed, and the
// minifier renamed the definition while leaving every other file calling the
// old name -- a program that no longer loads, emitted with no diagnostic.  An
// unquoted name was unaffected, which is why the existing
// TestMinify_MultiFileRewritesCrossFileReferences stayed green throughout.
func TestMinify_QuotedDefNameCrossFileReferencePreserved(t *testing.T) {
	inputs := []InputFile{
		{
			Path:   "a.lisp",
			Source: []byte("(in-package 'p)\n(defun 'helper () 42)\n"),
		},
		{
			Path:   "b.lisp",
			Source: []byte("(in-package 'p)\n(defun outer () (helper))\n"),
		},
	}

	result, err := Minify(inputs, &Config{})
	require.NoError(t, err)
	require.Len(t, result.Files, 2)

	a := string(result.Files[0].Output)
	b := string(result.Files[1].Output)

	assert.Contains(t, a, "(defun 'helper", "quoted names must be preserved")
	assert.Contains(t, b, "(helper)", "cross-file calls must match the preserved name")
}

// TestScannerAndAnalysisAgreeOnDefinitionSource is the drift guard for the
// class of defect elps#577's cross-file half belongs to.
//
// symbolLookupKey is a byte-POSITION identity, and it has two independent
// producers: scanProgramSymbols here, which walks top-level forms to build the
// ExternalSymbol records other files are analysed against, and analysis, which
// records Symbol.Source while analysing a file.  Nothing in the type system
// ties them together; a change to how either one measures a name silently
// turns every cross-file lookup for the affected shape into a miss, and the
// minifier then renames a definition while every other file keeps calling the
// old name.
//
// So compare them directly, over every shape the scanner handles -- defun,
// defmacro, deftype, set and a custom DefForm -- with the name written both
// quoted and unquoted.
func TestScannerAndAnalysisAgreeOnDefinitionSource(t *testing.T) {
	const src = "(in-package 'p)\n" +
		"(defun fn-plain () 1)\n" +
		"(defun 'fn-quoted () 2)\n" +
		"(defmacro mac-plain () 3)\n" +
		"(defmacro 'mac-quoted () 4)\n" +
		"(deftype ty-plain () 5)\n" +
		"(deftype 'ty-quoted () 6)\n" +
		"(set var-plain 7)\n" +
		"(set 'var-quoted 8)\n" +
		"(custom-def cus-plain (a) 9)\n" +
		"(custom-def 'cus-quoted (a) 10)\n" +
		"(set '(lst-a lst-b) 11)\n"

	// Names the scanner reports and analysis is expected to record too.  Every
	// one of these must agree on the span, or its cross-file rename breaks.
	wantShared := []string{
		"fn-plain", "fn-quoted",
		"mac-plain", "mac-quoted",
		"ty-plain", "ty-quoted",
		"var-quoted",
		"cus-plain",
	}

	// The one shape where the two producers disagree about EXISTENCE rather
	// than about a span: analysis.validDefFormSpec refuses a quoted name on a
	// custom DefForm, so no local definition is recorded and the minifier
	// leaves the name alone.  That is inert (nothing is renamed, so nothing
	// can be renamed inconsistently) and it is not what elps#577 was about,
	// but it is stated here rather than left silent -- this list may shrink,
	// never grow.
	wantScannerOnly := []string{"cus-quoted"}

	// Names neither side may record: set takes a symbol, so (set '(a b) 1)
	// binds nothing.  Both producers used to reach into the quoted list and
	// invent a definition of its first element carrying the LIST's span.
	// An unquoted target is evaluated, not a static definition of its name.
	wantNeither := []string{"lst-a", "lst-b", "var-plain"}

	defForms := []analysis.DefFormSpec{{
		Head:         "custom-def",
		FormalsIndex: 2,
		BindsName:    true,
		NameIndex:    1,
		NameKind:     analysis.SymFunction,
	}}

	// Parse exactly as parseFile does, so the tree under test is the one the
	// real pipeline hands to BOTH producers.
	exprs, err := rdparser.NewFormatting(
		token.NewScanner("drift.lisp", bytes.NewReader([]byte(src)))).ParseProgram()
	require.NoError(t, err)

	symbols := scanProgramSymbols(exprs, &Config{
		Analysis: &analysis.Config{DefForms: defForms},
	})
	globals, _, _ := symbols.globals, symbols.exports, symbols.packages
	require.NotEmpty(t, globals)

	res := analysis.Analyze(exprs, &analysis.Config{
		Filename: "drift.lisp",
		DefForms: defForms,
	})
	require.NotNil(t, res)

	scanned := make(map[string]*token.Location, len(globals))
	for i := range globals {
		scanned[globals[i].Name] = globals[i].Source
	}
	analysed := make(map[string]*token.Location, len(res.Symbols))
	for _, sym := range res.Symbols {
		if sym.External {
			continue
		}
		analysed[sym.Name] = sym.Source
	}

	for _, name := range wantShared {
		scanLoc, ok := scanned[name]
		require.True(t, ok, "the scanner did not report %q; the guard is not covering it", name)
		anaLoc, ok := analysed[name]
		require.True(t, ok, "analysis did not record %q; the guard is not covering it", name)
		require.NotNil(t, scanLoc, "scanner recorded no source for %q", name)
		require.NotNil(t, anaLoc, "analysis recorded no source for %q", name)
		assert.Equal(t, *anaLoc, *scanLoc,
			"scanner and analysis disagree on the source span of %q; symbolLookupKey "+
				"is built from it, so every cross-file reference to %q silently stops "+
				"being rewritten", name, name)
	}

	for _, name := range wantScannerOnly {
		_, ok := scanned[name]
		assert.True(t, ok, "the scanner no longer reports %q", name)
		_, ok = analysed[name]
		assert.False(t, ok,
			"analysis now records %q; move it into wantShared so its span is compared", name)
	}

	for _, name := range wantNeither {
		_, ok := scanned[name]
		assert.False(t, ok, "the scanner invented a definition of %q", name)
		_, ok = analysed[name]
		assert.False(t, ok, "analysis invented a definition of %q", name)
	}
}

func TestMinifySource_StripsCommentsByDefault(t *testing.T) {
	src := []byte(`;; comment
(defun demo (value)
  ; lead
  (let ((value (+ value 1))) ; trailing
    value))
`)

	out, _, err := MinifySource(src, "comments.lisp", nil)
	require.NoError(t, err)

	assert.Equal(t, "(defun x1 (x2) (let ((x3 (+ x2 1))) x3))\n", string(out))
}

func TestMinifySource_WithWorkspacePreservesImportedSymbols(t *testing.T) {
	dir := t.TempDir()
	libPath := filepath.Join(dir, "lib.lisp")
	mainPath := filepath.Join(dir, "main.lisp")
	require.NoError(t, os.WriteFile(libPath, []byte("(in-package 'lib)\n(export 'helper)\n(defun helper (value) value)\n"), 0o600))
	require.NoError(t, os.WriteFile(mainPath, []byte("(use-package 'lib)\n(defun outer (value) (helper value))\n"), 0o600))

	wsGlobals, wsPkgs, err := analysis.ScanWorkspaceFull(dir)
	require.NoError(t, err)

	out, symMap, err := MinifySource([]byte("(use-package 'lib)\n(defun outer (value) (helper value))\n"), mainPath, &Config{
		Analysis: &analysis.Config{
			ExtraGlobals:   wsGlobals,
			PackageExports: wsPkgs,
		},
	})
	require.NoError(t, err)

	assert.Equal(t, "(use-package 'lib)\n(defun x1 (x2) (helper x2))\n", string(out))
	require.Len(t, symMap.Entries, 2)
	assert.Equal(t, "outer", symMap.MinifiedToOriginal["x1"])
	assert.Equal(t, "value", symMap.MinifiedToOriginal["x2"])
}

func TestMinifySource_PreservesMacroTemplateHelperReferences(t *testing.T) {
	src := []byte(`(defun helper (value)
  (+ value 1))

(defmacro wrap (expr)
  (quasiquote
    (helper (unquote expr))))

(defun outer (value)
  (wrap value))

(outer 41)
`)

	out, symMap, err := MinifySource(src, "macro-helper.lisp", nil)
	require.NoError(t, err)

	result := evalMinifiedProgram(t, []InputFile{{Path: "macro-helper.lisp", Source: out}})
	require.Equal(t, lisp.LInt, result.Type)
	assert.Equal(t, 42, result.Int)

	assert.Contains(t, string(out), "(defun helper")
	assert.Contains(t, string(out), "(helper (unquote expr")
	assert.NotContains(t, symMap.MinifiedToOriginal, "helper")
	assert.Contains(t, symMap.OriginalToMinified, "outer")
}

func TestMinifySource_PreservesMacroTemplateQuotedSetSymbols(t *testing.T) {
	src := []byte(`(set 'counter 0)

(defmacro bump-counter ()
  (quasiquote
    (set 'counter (+ counter 1))))

(defun run ()
  (bump-counter)
  counter)

(run)
`)

	out, symMap, err := MinifySource(src, "macro-set.lisp", nil)
	require.NoError(t, err)

	result := evalMinifiedProgram(t, []InputFile{{Path: "macro-set.lisp", Source: out}})
	require.Equal(t, lisp.LInt, result.Type)
	assert.Equal(t, 1, result.Int)

	assert.Contains(t, string(out), "(set 'counter")
	assert.NotContains(t, symMap.MinifiedToOriginal, "counter")
}

func TestMinifySource_PreservesMacroGeneratedLocalRecursion(t *testing.T) {
	src := []byte(`(defmacro sum-down (n)
  (quasiquote
    (labels ([loop (x acc)
              (if (<= x 0)
                acc
                (loop (- x 1) (+ acc x)))])
      (loop (unquote n) 0))))

(defun run (value)
  (sum-down value))

(run 4)
`)

	out, symMap, err := MinifySource(src, "macro-labels.lisp", nil)
	require.NoError(t, err)

	result := evalMinifiedProgram(t, []InputFile{{Path: "macro-labels.lisp", Source: out}})
	require.Equal(t, lisp.LInt, result.Type)
	assert.Equal(t, 10, result.Int)

	assert.Contains(t, string(out), "[loop (x acc)")
	assert.NotContains(t, symMap.MinifiedToOriginal, "loop")
}

func TestMinifySource_MacroTemplateBindersPreserveNamesAcrossScopes(t *testing.T) {
	src := []byte(`(defmacro m ()
  (quasiquote
    (let ((x 1))
      x)))

(defun f (x)
  (+ x 1))
`)

	out, symMap, err := MinifySource(src, "macro-binder.lisp", nil)
	require.NoError(t, err)

	assert.Contains(t, string(out), "(let ((x 1)) x)")
	assert.Equal(t, "(defmacro m () (quasiquote (let ((x 1)) x)))\n(defun x1 (x) (+ x 1))\n", string(out))
	assert.Equal(t, "f", symMap.MinifiedToOriginal["x1"])
	assert.NotContains(t, symMap.OriginalToMinified, "x")
	assert.NotContains(t, symMap.OriginalToMinified, "m")
}

func TestMinifySource_DefaultCallDoesNotProduceInconsistentOptionalRename(t *testing.T) {
	src := []byte(`(defun outer ()
  (labels ([register (id name &optional ctx)
            (let* ([body (default ctx (sorted-map))])
              (assoc! body "id" id)
              (assoc! body "name" name)
              body)])
    (register "a" "b")))
`)

	out, symMap, err := MinifySource(src, "default-optional.lisp", nil)
	require.NoError(t, err)

	// Square brackets are quoted lists too; the conservative exclusion
	// includes all names inside the labels definition.
	assert.Equal(t, "(defun x1 () (labels ([register (id name &optional ctx) (let* ([body (default ctx (sorted-map))]) (assoc! body \"id\" id) (assoc! body \"name\" name) body)]) (register \"a\" \"b\")))\n", string(out))
	assert.NotContains(t, symMap.OriginalToMinified, "ctx")
	result := evalMinifiedProgram(t, []InputFile{{Path: "default-optional.lisp", Source: out}})
	require.NotNil(t, result)
	assert.NotEqual(t, lisp.LError, result.Type)
	// Keep the original optional-parameter rename regression exercised with
	// unquoted binding syntax as well as the quoted bracket spelling above.
	unquoted := bytes.ReplaceAll(bytes.ReplaceAll(src, []byte("["), []byte("(")), []byte("]"), []byte(")"))
	out, symMap, err = MinifySource(unquoted, "default-optional.lisp", nil)
	require.NoError(t, err)
	assert.Equal(t, "ctx", symMap.MinifiedToOriginal["x5"])
	assert.Contains(t, string(out), "(default x5 (sorted-map))")
	result = evalMinifiedProgram(t, []InputFile{{Path: "default-optional.lisp", Source: out}})
	assert.NotEqual(t, lisp.LError, result.Type)

}

func TestMinifySource_DefaultCallOutsideLabelsFallsBackToNormalCall(t *testing.T) {
	src := []byte(`(defun fallback (ctx)
  (default ctx (sorted-map)))
`)

	out, symMap, err := MinifySource(src, "default-call.lisp", nil)
	require.NoError(t, err)

	assert.Equal(t, "(defun x1 (x2) (default x2 (sorted-map)))\n", string(out))
	assert.Equal(t, "fallback", symMap.MinifiedToOriginal["x1"])
	assert.Equal(t, "ctx", symMap.MinifiedToOriginal["x2"])
}

func TestMinifySource_WithCustomDefFormConfig(t *testing.T) {
	src := []byte(`(endpoint handler (req)
  (+ req 1))
`)

	out, symMap, err := MinifySource(src, "custom-def-form.lisp", &Config{
		Analysis: &analysis.Config{
			DefForms: []analysis.DefFormSpec{
				{Head: "endpoint", FormalsIndex: 2, BindsName: true, NameIndex: 1, NameKind: analysis.SymFunction},
			},
		},
	})
	require.NoError(t, err)

	assert.Equal(t, "(endpoint x1 (x2) (+ x2 1))\n", string(out))
	assert.Equal(t, "handler", symMap.MinifiedToOriginal["x1"])
	assert.Equal(t, "req", symMap.MinifiedToOriginal["x2"])
}

func TestMinifySource_WithCustomPackageSurfaceFormPreservesCustomDefName(t *testing.T) {
	src := []byte(`(endpoint handler (req)
  (+ req 1))
`)

	out, symMap, err := MinifySource(src, "custom-surface-form.lisp", &Config{
		Analysis: &analysis.Config{
			DefForms: []analysis.DefFormSpec{
				{Head: "endpoint", FormalsIndex: 2, BindsName: true, NameIndex: 1, NameKind: analysis.SymFunction},
			},
		},
		PackageSurfaceForms: []PackageSurfaceFormSpec{
			{Head: "endpoint", NameIndex: 1},
		},
	})
	require.NoError(t, err)

	assert.Equal(t, "(endpoint handler (x1) (+ x1 1))\n", string(out))
	assert.Equal(t, "req", symMap.MinifiedToOriginal["x1"])
	assert.NotContains(t, symMap.OriginalToMinified, "handler")
}

func TestMinifySource_WithCustomQuotedPackageSurfaceFormPreservesName(t *testing.T) {
	src := []byte(`(define-surface 'handler (lambda (value) value))

(defun use-value (value)
  (+ value 1))
`)

	out, symMap, err := MinifySource(src, "custom-quoted-surface-form.lisp", &Config{
		PackageSurfaceForms: []PackageSurfaceFormSpec{
			{Head: "define-surface", NameIndex: 1, QuotedName: true},
		},
	})
	require.NoError(t, err)

	assert.Equal(t, "(define-surface 'handler (lambda (x1) x1))\n(defun x2 (x3) (+ x3 1))\n", string(out))
	assert.Equal(t, "value", symMap.MinifiedToOriginal["x1"])
	assert.Equal(t, "use-value", symMap.MinifiedToOriginal["x2"])
	assert.Equal(t, "value", symMap.MinifiedToOriginal["x3"])
	assert.NotContains(t, symMap.OriginalToMinified, "handler")
}

func TestMinifySource_TopLevelSetNamesPreservedByDefault(t *testing.T) {
	src := []byte(`(set 'counter 0)

(defun use-counter (value)
  (+ counter value))
`)

	out, symMap, err := MinifySource(src, "set-preserve.lisp", nil)
	require.NoError(t, err)

	assert.Equal(t, "(set 'counter 0)\n(defun x1 (x2) (+ counter x2))\n", string(out))
	assert.Equal(t, "use-counter", symMap.MinifiedToOriginal["x1"])
	assert.Equal(t, "value", symMap.MinifiedToOriginal["x2"])
	assert.NotContains(t, symMap.OriginalToMinified, "counter")
}

func TestMinifySource_QualifiedInternalSetReferencePreservedSafely(t *testing.T) {
	inputs := []InputFile{
		{
			Path: "router.lisp",
			Source: []byte(`(in-package 'router)
(set 'add-init-pre-hook (lambda (callback) callback))
`),
		},
		{
			Path: "batch.lisp",
			Source: []byte(`(in-package 'batch)
(use-package 'router)
(defun handler ()
  (router:add-init-pre-hook (lambda () true)))

(handler)
`),
		},
	}

	result, err := Minify(inputs, &Config{})
	require.NoError(t, err)
	require.Len(t, result.Files, 2)

	assert.Contains(t, string(result.Files[0].Output), "(set 'add-init-pre-hook (lambda (")
	assert.Contains(t, string(result.Files[0].Output), ") ")
	assert.Contains(t, string(result.Files[1].Output), "(router:add-init-pre-hook (lambda () true))")
	assert.Contains(t, string(result.Files[1].Output), "(defun x")
	assert.NotContains(t, result.SymbolMap.OriginalToMinified, "add-init-pre-hook")

	evalResult := evalMinifiedProgram(t, []InputFile{
		{Path: result.Files[0].Path, Source: result.Files[0].Output},
		{Path: result.Files[1].Path, Source: result.Files[1].Output},
	})
	require.NotNil(t, evalResult)
	assert.NotEqual(t, lisp.LError, evalResult.Type)
}

func TestMinifySource_RenameExportsPreservesQuotedQualifiedReferences(t *testing.T) {
	inputs := []InputFile{
		{
			Path: "router.lisp",
			Source: []byte(`(in-package 'router)
(export 'helper)
(defun helper (value) value)
`),
		},
		{
			Path: "batch.lisp",
			Source: []byte(`(in-package 'batch)
(defun handler ()
  (router:helper 42))

(handler)
`),
		},
	}

	result, err := Minify(inputs, &Config{RenameExports: true})
	require.NoError(t, err)
	require.Len(t, result.Files, 2)

	assert.Contains(t, string(result.Files[0].Output), "(export 'helper)")
	assert.Contains(t, string(result.Files[0].Output), "(defun helper (")
	assert.Contains(t, string(result.Files[1].Output), "(router:helper 42)")
	assert.NotContains(t, result.SymbolMap.OriginalToMinified, "helper")

	evalResult := evalMinifiedProgram(t, []InputFile{
		{Path: result.Files[0].Path, Source: result.Files[0].Output},
		{Path: result.Files[1].Path, Source: result.Files[1].Output},
	})
	require.Equal(t, lisp.LInt, evalResult.Type)
	assert.Equal(t, 42, evalResult.Int)
}

func TestMinify_PrivateQualifiedReferencePreservedRegardlessOfFileOrder(t *testing.T) {
	inputs := []InputFile{
		{
			Path: "router.lisp",
			Source: []byte(`(in-package 'router)
(defun helper (value)
  value)
`),
		},
		{
			Path: "batch.lisp",
			Source: []byte(`(in-package 'batch)
(defun run ()
  (router:helper 42))

(run)
`),
		},
	}

	result, err := Minify(inputs, &Config{})
	require.NoError(t, err)
	require.Len(t, result.Files, 2)

	assert.Contains(t, string(result.Files[0].Output), "(defun helper ")
	assert.Contains(t, string(result.Files[1].Output), "(router:helper 42)")
	assert.NotContains(t, result.SymbolMap.OriginalToMinified, "helper")

	evalResult := evalMinifiedProgram(t, []InputFile{
		{Path: result.Files[0].Path, Source: result.Files[0].Output},
		{Path: result.Files[1].Path, Source: result.Files[1].Output},
	})
	require.Equal(t, lisp.LInt, evalResult.Type)
	assert.Equal(t, 42, evalResult.Int)
}

func TestMinify_ImportedExportedSymbolBeatsUnrelatedPrivateHelper(t *testing.T) {
	inputs := []InputFile{
		{
			Path: "utils.lisp",
			Source: []byte(`(in-package 'utils)
(export 'string-starts-with?)
(defun string-starts-with? (corpus prefix)
  true)
`),
		},
		{
			Path: "appctrl.lisp",
			Source: []byte(`(in-package 'appctrl)
(defun string-starts-with? (corpus prefix)
  false)
`),
		},
		{
			Path: "validations.lisp",
			Source: []byte(`(in-package 'validations)
(use-package 'utils)
(defun validate (value)
  (string-starts-with? value "+44"))

(validate "demo")
`),
		},
	}

	result, err := Minify(inputs, &Config{})
	require.NoError(t, err)
	require.Len(t, result.Files, 3)

	// A quoted export excludes this spelling in every package, including
	// the unrelated private helper. The imported call still selects utils.
	assert.NotContains(t, result.SymbolMap.OriginalToMinified, "string-starts-with?")
	assert.Contains(t, string(result.Files[1].Output), "(defun string-starts-with? ")
	assert.Contains(t, string(result.Files[2].Output), "(string-starts-with? x")

	evalResult := evalMinifiedProgram(t, []InputFile{
		{Path: result.Files[0].Path, Source: result.Files[0].Output},
		{Path: result.Files[1].Path, Source: result.Files[1].Output},
		{Path: result.Files[2].Path, Source: result.Files[2].Output},
	})
	require.Equal(t, lisp.LSymbol, evalResult.Type)
	assert.Equal(t, "true", evalResult.Str)
}

func TestMinify_SamePackagePrivateCrossFileReferenceStillRewrites(t *testing.T) {
	inputs := []InputFile{
		{
			Path: "helpers.lisp",
			Source: []byte(`(in-package 'shared)
(defun helper (value)
  value)
`),
		},
		{
			Path: "consumer.lisp",
			Source: []byte(`(in-package 'shared)
(defun outer (value)
  (helper value))
`),
		},
	}

	result, err := Minify(inputs, &Config{})
	require.NoError(t, err)
	require.Len(t, result.Files, 2)

	var helperMinified string
	for _, entry := range result.SymbolMap.Entries {
		if entry.Original == "helper" {
			helperMinified = entry.Minified
			break
		}
	}
	require.NotEmpty(t, helperMinified)
	assert.Contains(t, string(result.Files[0].Output), "(defun "+helperMinified+" ")
	assert.Contains(t, string(result.Files[1].Output), "("+helperMinified+" x")
}

func TestMinify_CustomDefForm_MultiFileReferencesRewriteAndExportsPreserve(t *testing.T) {
	inputs := []InputFile{
		{
			Path: "api.lisp",
			Source: []byte(`(in-package 'svc)
(export 'handler)
(endpoint handler (req)
  req)
`),
		},
		{
			Path: "app.lisp",
			Source: []byte(`(in-package 'svc)
(endpoint caller ()
  (handler 42))

(caller)
`),
		},
	}

	result, err := Minify(inputs, &Config{
		Analysis: &analysis.Config{
			DefForms: []analysis.DefFormSpec{
				{Head: "endpoint", FormalsIndex: 2, BindsName: true, NameIndex: 1, NameKind: analysis.SymFunction},
			},
		},
	})
	require.NoError(t, err)
	require.Len(t, result.Files, 2)

	assert.Contains(t, string(result.Files[0].Output), "(export 'handler)")
	assert.Contains(t, string(result.Files[0].Output), "(endpoint handler (x1) x1)")
	assert.Contains(t, string(result.Files[1].Output), "(endpoint x2 () (handler 42))")
}

func TestMinify_MultiFileMacroTemplateReferencesRemainExecutable(t *testing.T) {
	inputs := []InputFile{
		{
			Path: "lib.lisp",
			Source: []byte(`(defun helper (value)
  (+ value 1))

(defmacro wrap (expr)
  (quasiquote
    (helper (unquote expr))))
`),
		},
		{
			Path: "main.lisp",
			Source: []byte(`(defun outer (value)
  (wrap value))

(outer 41)
`),
		},
	}

	result, err := Minify(inputs, &Config{})
	require.NoError(t, err)
	require.Len(t, result.Files, 2)

	evalResult := evalMinifiedProgram(t, []InputFile{
		{Path: result.Files[0].Path, Source: result.Files[0].Output},
		{Path: result.Files[1].Path, Source: result.Files[1].Output},
	})
	require.Equal(t, lisp.LInt, evalResult.Type)
	assert.Equal(t, 42, evalResult.Int)

	assert.Contains(t, string(result.Files[0].Output), "(defun helper")
	assert.NotContains(t, result.SymbolMap.MinifiedToOriginal, "helper")
}

func TestReadExcludeFile(t *testing.T) {
	dir := t.TempDir()
	path := filepath.Join(dir, "symbols.spec")
	require.NoError(t, os.WriteFile(path, []byte("; comment\nkeep\n\nstay\n"), 0o600))

	names, err := ReadExcludeFile(path)
	require.NoError(t, err)
	assert.Equal(t, []string{"keep", "stay"}, names)
}

func TestSymbolMapJSON(t *testing.T) {
	symMap := SymbolMap{
		Entries:            []SymbolMapEntry{{Minified: "x1", Original: "foo", Kind: "function"}},
		MinifiedToOriginal: map[string]string{"x1": "foo"},
		OriginalToMinified: map[string][]string{"foo": []string{"x1"}},
	}

	data, err := symMap.JSON()
	require.NoError(t, err)

	var parsed SymbolMap
	require.NoError(t, json.Unmarshal(data, &parsed))
	assert.Equal(t, symMap.Entries, parsed.Entries)
	assert.Equal(t, symMap.MinifiedToOriginal, parsed.MinifiedToOriginal)
	assert.Equal(t, symMap.OriginalToMinified, parsed.OriginalToMinified)
}

func evalMinifiedProgram(t *testing.T, files []InputFile) *lisp.LVal {
	t.Helper()

	env := lisp.NewEnv(nil)
	lerr := lisp.InitializeUserEnv(env)
	require.Truef(t, lerr.IsNil(), "InitializeUserEnv failed: %v", lerr)
	env.Runtime.Reader = parser.NewReader()
	lerr = env.InPackage(lisp.String(lisp.DefaultUserPackage))
	require.Truef(t, lerr.IsNil(), "InPackage failed: %v", lerr)

	var result *lisp.LVal
	for _, file := range files {
		program := env.LoadString(file.Path, string(file.Source))
		require.NotNil(t, program)
		result = env.Eval(program)
		require.NotNil(t, result)
		require.NotEqualf(t, lisp.LError, result.Type, "program %s failed: %v", file.Path, result)
	}

	return result
}

func TestMinify_NestedRedefinitionExecutionEquivalence(t *testing.T) {
	src := []byte(`(defun helper () 1)
(debug-print (helper))
(let () (defun helper () 2))
(debug-print (helper))`)
	out, symMap, err := MinifySource(src, "redefinition.lisp", nil)
	require.NoError(t, err)
	original, originalErr := evalDebugOutput(t, src)
	require.NoError(t, originalErr)
	require.Equal(t, "1\n2\n", original)
	minified, minifiedErr := evalDebugOutput(t, out)
	require.NoError(t, minifiedErr, "minified source: %s", out)
	assert.Equal(t, original, minified)
	assert.Len(t, symMap.OriginalToMinified["helper"], 1)
}

func TestMinify_QualifiedQuoteExecutionEquivalence(t *testing.T) {
	for _, form := range []string{"lisp:quote", "lisp:quasiquote"} {
		t.Run(form, func(t *testing.T) {
			src := []byte("(defun twice (x) (* 2 x)) (debug-print (" + form + " twice))")
			out, symMap, err := MinifySource(src, "qualified-quote.lisp", nil)
			require.NoError(t, err)
			original, originalErr := evalDebugOutput(t, src)
			require.NoError(t, originalErr)
			require.Equal(t, "'twice\n", original)
			minified, minifiedErr := evalDebugOutput(t, out)
			require.NoError(t, minifiedErr)
			assert.Equal(t, original, minified)
			assert.NotContains(t, symMap.OriginalToMinified, "twice")
			assert.Contains(t, symMap.Excluded, SymbolExclusion{Original: "twice", Reason: "quoted-reference"})
		})
	}
}

func evalDebugOutput(t *testing.T, src []byte) (string, error) {
	t.Helper()
	env := lisp.NewEnv(nil)
	require.True(t, lisp.InitializeUserEnv(env).IsNil())
	env.Runtime.Reader = parser.NewReader()
	var stderr bytes.Buffer
	env.Runtime.Stderr = &stderr
	result := env.LoadString("execution.lisp", string(src))
	return stderr.String(), lisp.GoError(result)
}

func TestMinify_PreservedBindingCollisionExecutionEquivalence(t *testing.T) {
	for _, tt := range []struct {
		name string
		src  string
		want string
		cfg  *Config
	}{
		{"type", `(deftype x1 () 9) (defun other () 2) (debug-print (new x1))`, "#{user:x1 9}\n", nil},
		{"macro", `(defmacro x1 () 9) (defun other () 2) (debug-print (x1))`, "9\n", nil},
		{"type_lexical_capture", `(deftype x1 () 9) (let ((other 2)) (debug-print (new x1)))`, "#{user:x1 9}\n", nil},
		{"preserved_parameter_lexical_capture", `((lambda (x1) (let ((other 2)) (debug-print x1))) 9)`, "9\n", &Config{PreserveParams: true}},
		{"exported", `(export 'x1) (defun x1 () 9) (defun other () 2) (debug-print (x1))`, "9\n", nil},
		{"quoted_reference_lexical_capture", `(let ((x1 9)) 'x1 (let ((other 2)) (debug-print x1)))`, "9\n", nil},
	} {
		t.Run(tt.name, func(t *testing.T) {
			original, err := evalDebugOutput(t, []byte(tt.src))
			require.NoError(t, err)
			require.Equal(t, tt.want, original)
			out, _, err := MinifySource([]byte(tt.src), "collision.lisp", tt.cfg)
			require.NoError(t, err)
			minified, err := evalDebugOutput(t, out)
			require.NoError(t, err, "minified source: %s", out)
			assert.Equal(t, original, minified, "minified source: %s", out)
		})
	}
}

func TestMinify_DotimesResultExecutionEquivalence(t *testing.T) {
	src := []byte(`(let ((total 0))
  (debug-print (dotimes (i 4 (list i total))
                 (set! total (+ total i)))))`)
	original, err := evalDebugOutput(t, src)
	require.NoError(t, err)
	require.Equal(t, "'(4 6)\n", original)

	out, _, err := MinifySource(src, "dotimes.lisp", nil)
	require.NoError(t, err)
	minified, err := evalDebugOutput(t, out)
	require.NoError(t, err, "minified source: %s", out)
	assert.Equal(t, original, minified)
}

func TestMinify_ComputedSetTargetExecutionEquivalence(t *testing.T) {
	for _, target := range []string{"target", "(identity target)"} {
		t.Run(target, func(t *testing.T) {
			src := []byte("(let ((target 'answer)) (set " + target + " 42)) (debug-print answer)")
			original, err := evalDebugOutput(t, src)
			require.NoError(t, err)
			require.Equal(t, "42\n", original)
			out, _, err := MinifySource(src, "computed-set.lisp", nil)
			require.NoError(t, err)
			minified, err := evalDebugOutput(t, out)
			require.NoError(t, err, "minified source: %s", out)
			assert.Equal(t, original, minified, "minified source: %s", out)
		})
	}
}

// A generated name must not equal a name that stays in the output
// (luthersystems/elps#938).  The analysis does not see every binding: a
// macro can define a global, and a host can bind one.  A symbol that the
// minifier does not rewrite keeps its name, so that name is not free.
func TestMinifySource_GeneratedNamesAvoidNamesThatStay(t *testing.T) {
	src := []byte(`(defmacro defglobal (name val)
  (quasiquote (set (quote (unquote name)) (unquote val))))
(defglobal x1 10)
(defun foo () (+ x1 1))
(debug-print (foo) host:x3 (x4))
`)
	out, symMap, err := MinifySource(src, "test.lisp", nil)
	require.NoError(t, err)
	// x1 is the macro's global, x3 the unqualified part of a qualified
	// name, and x4 a function the source does not define.
	for short, orig := range symMap.MinifiedToOriginal {
		assert.NotContains(t, []string{"x1", "x3", "x4"}, short, "generated for %s", orig)
	}
	assert.Contains(t, string(out), "(+ x1 1)")
	assert.NotContains(t, string(out), "(defun x1 ")

	// A name that the minifier does rewrite is free again: the output of a
	// run is a fixed point of the next run.
	again, _, err := MinifySource(out, "test.lisp", nil)
	require.NoError(t, err)
	assert.Equal(t, string(out), string(again))
}

// defconst evaluates its value and exports its name, so the value is code
// and the name is public.  Analysis used to read (add a b) in a defconst
// with a docstring as a formals list, and minify renamed add there to a
// fresh parameter and renamed the exported constant
// (luthersystems/elps#977).
func TestMinify_DefconstExecutionEquivalence(t *testing.T) {
	for _, form := range []string{"defconst", "lisp:defconst"} {
		t.Run(form, func(t *testing.T) {
			src := []byte(`(defun add (x y) (+ x y))
(set 'a 10)
(set 'b 32)
(` + form + ` total (add a b) "sum of a and b")
(defun show () (debug-print total))
(show)`)
			out, symMap, err := MinifySource(src, "defconst.lisp", nil)
			require.NoError(t, err)
			original, originalErr := evalDebugOutput(t, src)
			require.NoError(t, originalErr)
			require.Equal(t, "42\n", original)
			minified, minifiedErr := evalDebugOutput(t, out)
			require.NoError(t, minifiedErr, "minified source: %s", out)
			assert.Equal(t, original, minified)
			assert.NotContains(t, symMap.OriginalToMinified, "total", "minified source: %s", out)
		})
	}
}

// TestMinify_KeyFormalExecutionEquivalence checks that the minifier keeps the
// name of each formal after &key. A keyword argument finds its formal by name
// at run time, so a renamed formal breaks every call that passes it
// (luthersystems/elps#990).
func TestMinify_KeyFormalExecutionEquivalence(t *testing.T) {
	for _, tt := range []struct {
		name string
		src  string
		want string
	}{
		{"defun", `(defun greet (name &key greeting)
  (list name greeting))
(debug-print (greet "world" :greeting "hello"))`, "'(\"world\" \"hello\")\n"},
		{"lambda", `(let ((f (lambda (x &key scale) (* x scale))))
  (debug-print (f 6 :scale 7)))`, "42\n"},
		{"flet", `(flet ((scaled (x &key by) (* x by)))
  (debug-print (scaled 3 :by 5)))`, "15\n"},
		{"labels", `(labels ((down (n &key acc) (if (= n 0) acc (down (- n 1) :acc (+ acc n)))))
  (debug-print (down 4 :acc 0)))`, "10\n"},
		{"two keys and a nested lambda", `(defun outer (a &key b c)
  (let ((inner (lambda (&key d) (list a b c d))))
    (inner :d 4)))
(debug-print (outer 1 :c 3 :b 2))`, "'(1 2 3 4)\n"},
	} {
		t.Run(tt.name, func(t *testing.T) {
			src := []byte(tt.src)
			original, originalErr := evalDebugOutput(t, src)
			require.NoError(t, originalErr)
			require.Equal(t, tt.want, original)
			out, _, err := MinifySource(src, "key-formal.lisp", nil)
			require.NoError(t, err)
			minified, minifiedErr := evalDebugOutput(t, out)
			require.NoError(t, minifiedErr, "minified source: %s", out)
			assert.Equal(t, original, minified, "minified source: %s", out)
		})
	}
}

// TestMinify_QuotedKeySymbolIsData: a quoted &key is data, not a lambda
// list marker, so the symbols after it are still renamed.
func TestMinify_QuotedKeySymbolIsData(t *testing.T) {
	src := []byte(`(defun pick (value) (list '&key value))
(debug-print (pick 1))`)
	original, originalErr := evalDebugOutput(t, src)
	require.NoError(t, originalErr)
	out, symMap, err := MinifySource(src, "quoted-key.lisp", &Config{PreserveParams: false})
	require.NoError(t, err)
	minified, minifiedErr := evalDebugOutput(t, out)
	require.NoError(t, minifiedErr, "minified source: %s", out)
	assert.Equal(t, original, minified, "minified source: %s", out)
	assert.Contains(t, symMap.OriginalToMinified, "value", "minified source: %s", out)
}
