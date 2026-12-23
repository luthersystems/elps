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
