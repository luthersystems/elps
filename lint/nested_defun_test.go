// Copyright © 2026 The ELPS authors

package lint

import (
	"testing"

	"github.com/stretchr/testify/assert"
)

func TestNestedDefun_Positive(t *testing.T) {
	cases := []struct {
		name, src, msg string
		line           int
	}{
		{"defun in defun", "(defun outer (x)\n  (defun inner (y) (+ x y))\n  (inner 1))", "defun inner inside defun rebinds the package global inner", 2},
		{"defun in let in defun", "(defun outer ()\n  (let ([s 0])\n    (defun visit (o) o)\n    (visit s)))", "defun visit inside defun", 3},
		{"defmacro in defun", "(defun f ()\n  (defmacro m () 1))", "defmacro m inside defun", 2},
		{"deftype in defun", "(defun f ()\n  (deftype t1 () 1))", "deftype t1 inside defun", 2},
		{"defun in lambda", "(set 'f (lambda ()\n  (defun g () 1)))", "defun g inside lambda", 2},
		{"defun in labels function", "(labels ([h () (defun g () 1)]) (h))", "defun g inside", 1},
		{"defun in macro call in defun", "(defun f ()\n  (my-macro (defun g () 1)))", "defun g inside defun", 2},
		{"qualified lisp:defun in defun", "(defun f ()\n  (lisp:defun g () 1))", "defun g inside defun", 2},
		{"defun in unquote hole", "(defun f ()\n  (quasiquote (a (unquote (defun g () 1)))))", "defun g inside defun", 2},
		{"defun in benchmark-simple", "(benchmark-simple \"b\"\n  (defun g () 1))", "defun g inside benchmark-simple", 2},
		{"defun in benchmark", "(benchmark \"b\" (n)\n  (defun g () 1))", "defun g inside benchmark", 2},
		{"defun in nested defun", "(defun a ()\n  (defun b ()\n    (defun c () 1)))", "defun c inside defun", 3},
	}
	for _, c := range cases {
		t.Run(c.name, func(t *testing.T) {
			diags := lintCheck(t, AnalyzerNestedDefun, c.src)
			assertHasDiag(t, diags, c.msg)
			assertDiagOnLine(t, diags, c.line, c.msg)
		})
	}
	// Each nested level is reported once, against its own definition.
	diags := lintCheck(t, AnalyzerNestedDefun, "(defun a ()\n  (defun b ()\n    (defun c () 1)))")
	assert.Len(t, diags, 2)
}

func TestNestedDefun_Negative(t *testing.T) {
	for _, src := range []string{
		"(defun f () 1)",
		"(let ([x 1]) (defun f () x))",
		"(progn (defun f () 1))",
		"(when true (defun f () 1))",
		"(defun f () (flet ([g () 1]) (g)))",
		"(defun f () (labels ([g (n) (if (> n 0) (g (- n 1)) 0)]) (g 3)))",
		"(defun f () (let ([g (lambda () 1)]) (g)))",
		"(defun f () '(defun g () 1))",
		"(defmacro m () (quasiquote (defun g () 1)))",
		"(test \"t\" (defun helper () 1) (assert= 1 (helper)))",
		// A top-level macro call: the lint does not know where the macro
		// puts its arguments.
		"(defendpoint \"x\" () (defun g () 1))",
		"(lisp:defun f () 1)",
	} {
		t.Run(src, func(t *testing.T) {
			assertNoDiags(t, lintCheck(t, AnalyzerNestedDefun, src))
		})
	}
}

func TestNestedDefun_Nolint(t *testing.T) {
	diags := lintCheck(t, AnalyzerNestedDefun, "(defun f ()\n  (defun g () 1)) ; nolint:nested-defun")
	assertNoDiags(t, diags)
	diags = lintCheck(t, AnalyzerNestedDefun, "(defun f ()\n  (defun g () 1) ; nolint:nested-defun\n  (g))")
	assertNoDiags(t, diags)
}
