// Copyright © 2026 The ELPS authors

package analysis

import (
	"testing"

	"github.com/stretchr/testify/assert"
	"github.com/stretchr/testify/require"
)

// The workspace scan and the analysis of one file must agree on what a file
// defines (luthersystems/elps#1085).
func TestScanFileFull_NestedDefinitions(t *testing.T) {
	scan := scanFileFull([]byte(`(in-package 'lib)
(let ((k 1))
  (export 'helper)
  (defun helper (x) (+ x k))
  (defmacro twice (x) x)
  (set 'counter k))
(progn (defun plain (x) x))
'(defun quoted (x) x)
(in-package 'other)
(when true (defun late (x) x))`), "lib.lisp")
	got := map[string]string{}
	for _, def := range scan.defs {
		got[def.Name] = def.Package
	}
	assert.Equal(t, map[string]string{
		"helper": "lib", "twice": "lib", "counter": "lib", "plain": "lib", "late": "other",
	}, got)
	require.Len(t, scan.globals, 1)
	assert.Equal(t, "helper", scan.globals[0].Name, "an export inside the let counts")
}

// The body of a function runs late or never, so what it sets must not hide
// the definition a reader of the file would point at.
func TestScanFileFull_OneDefinitionPerName(t *testing.T) {
	const lib = `(in-package 'lib)
(defun reset-cache () (set 'cache 2))
(set 'cache 1)
(defun hook (a b) "Hooks." (list a b))
(defun install (f) (set 'hook f))
(defun register (dyn-name f) (set dyn-name f))
(set (quote long) 1)
(test "t" (set 'leaked 1) (defun leaked-too () 1))
(defun lazy () (set 'only-here 1) (set 'only-here 2))
(set 'on-event (lambda (a b) (set 'inner 1) a))
(defun install-debug () (defun on-event (x) x))
(defun late () (set 'at-load 2))
(progn (set 'at-load 1))
(defun twice (a) a)
(progn (defun twice (a b) (list a b)))`
	got := map[string]ExternalSymbol{}
	for _, def := range scanFileFull([]byte(lib), "lib.lisp").defs {
		got[def.Name] = def
	}
	assert.Equal(t, 3, got["cache"].Source.Line, "the set at top level")
	assert.Equal(t, SymFunction, got["hook"].Kind)
	assert.Equal(t, "Hooks.", got["hook"].DocString)
	assert.NotContains(t, got, "dyn-name", "the name is a runtime value")
	assert.Contains(t, got, "long")
	assert.Contains(t, got, "only-here")
	assert.NotContains(t, got, "leaked", "only the test runner runs a test body")
	assert.NotContains(t, got, "leaked-too")
	assert.Equal(t, SymVariable, got["on-event"].Kind, "what the load leaves in force")
	assert.Equal(t, 13, got["at-load"].Source.Line, "a progn runs at load")
	require.NotNil(t, got["twice"].Signature)
	assert.Len(t, got["twice"].Signature.Params, 2, "the last definition is in force")
}

// A definition in the arguments of a macro call is found in the text and
// again in the expansion. It is one definition, also when another one of the
// same name hides it.
func TestWorkspaceScan_HiddenDefinitionIsNotGenerated(t *testing.T) {
	scan, cfg, _ := generatedWorkspace(t, map[string]string{
		"macros.lisp": `(defmacro with-logging (form) (quasiquote (progn (unquote form))))`,
		"lib.lisp": `(with-logging (defun h (x) x))
(defun h (a b) (list a b))`,
		"lib_test.lisp": `(test "t" (with-logging (defun leaked () 1)) (set 'leaked-var 1))`,
	})
	scan, _ = scan.WithGeneratedDefinitions(cfg, nil, nil)
	count := map[string]int{}
	for _, def := range scan.Prescan().AllDefs {
		count[def.Name]++
	}
	assert.Equal(t, 1, count["h"])
	assert.Zero(t, count["leaked"])
	assert.Zero(t, count["leaked-var"])
}

// Code that runs only when it is called, or only under the test runner, is
// found in every form that can hold it.
func TestScanFileFull_FormsThatDoNotRunAtLoad(t *testing.T) {
	for _, src := range []string{
		"(lisp:defun reset () (set 'cache 1))",
		"(labels ((reset () (set 'cache 1))) (register reset))",
		"(flet ((reset () (set 'cache 1))) (register reset))",
		"(register (lambda () (set 'cache 1)))",
		"(let ((n 1)) (test \"t\" (set 'cache n) (export 'cache)))",
	} {
		scan := scanFileFull([]byte(src+"\n(set 'cache 0)"), "lib.lisp")
		require.Len(t, scan.defs, 1, src)
		assert.Equal(t, 2, scan.defs[0].Source.Line, src)
		assert.Len(t, scan.hiddenDefs, 1, src)
		assert.Empty(t, scan.globals, src)
	}
}
