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
(defun lazy () (set 'only-here 1) (set 'only-here 2))`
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
}
