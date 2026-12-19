// Copyright © 2026 The ELPS authors

package lint

import (
	"testing"

	"github.com/stretchr/testify/assert"
	"github.com/stretchr/testify/require"
)

// Every read the runtime refuses is reported: through a single _, a repeated
// one, a let binding and a package-qualified name.
func TestBlankRead_Positive(t *testing.T) {
	for _, tc := range []struct {
		src  string
		line int
	}{
		{"(handler-bind ((condition (lambda (c &rest _) (car _)))) 1)", 1},
		{"(defun f (_ _ id)\n  (list _ id))", 2},
		{"(let ((_ 5)) (+ _ 1))", 1},
		{"(flet ((g (_) _)) (g 1))", 1},
		{"(defun-traced handler (_ e) (list _ e))", 1},
		{"(defun-traced handler (c _) (car _))", 1},
		// Only a def form's formals are skipped.
		{"(with-foo (c _) 1)", 1},
		{"(defconst y (list _))", 1},
		{"(flet ((_ (y) y)) (_ 1))", 1},
		{"(defun h () (_ 1))", 1},
		{"(defun g2 () (car _) (list 1))", 1},
		{"(defmacro mm () (car _) 1)", 1},
		{"(defun-traced g3 () (car _) (list 1))", 1},
		{"(defun f (x) (default-to (car _) x))", 1},
		{"(defun g (x) (define-route x (list _)))", 1},

		{"user:_", 1},
	} {
		t.Run(tc.src, func(t *testing.T) {
			diags := lintCheck(t, AnalyzerBlankRead, tc.src)
			assert.Len(t, diags, 1)
			assertDiagOnLine(t, diags, tc.line, "cannot use _ as value")
		})
	}
}

// _ as a name that is never read, as data, as a match wildcard and as a
// set! target (which discards the value) is fine.
func TestBlankRead_Negative(t *testing.T) {
	for _, src := range []string{
		"(defun f (_ _ id) id)",
		"(lambda (c &rest _) c)",
		"(let* ((_ (f)) (_ (g)) (x 1)) x)",
		"(dotimes (_ 3) 1)",
		"(match 1 ((list a _) a) (_ 2))",
		"(let ([(list a _) (list 1 2)]) a)",
		"'_",
		"(set '_ 1)",
		"(set! _ 3)",
		":_",
		"(set! x foo:_bar)",
		// An unexpanded user definer macro: its formals look like a call
		// of _, and are not a read.
		"(defun-traced handler (_ e) e)",
		"(defun-traced handler (_ _ e) e)",
		"(defun-traced handler (c _) c)",
		"(defun-traced on-error (c &rest _) c)",
		"(mylib:defendpoint handler (c _) (print c) c)",
		"(s:defmethod point area (x _) (print x))",
	} {
		t.Run(src, func(t *testing.T) {
			assertNoDiags(t, lintCheck(t, AnalyzerBlankRead, src))
		})
	}
}

func TestBlankRead_Nolint(t *testing.T) {
	assertNoDiags(t, lintCheck(t, AnalyzerBlankRead, "(lambda (&rest _) (car _)) ; nolint:blank-read"))
}

// In a call of a user macro, a _ may be one the macro binds, so it is a
// warning there.  The same read outside a macro call is an error.
func TestBlankRead_MacroCall(t *testing.T) {
	src := "(defmacro route (name formals &rest body) (quasiquote (defun (unquote name) (unquote formals) (unquote-splicing body))))\n" +
		"(route p (req _) (print req))\n" +
		"(defun f (c &rest _) (car _))"
	diags := lintCheck(t, AnalyzerBlankRead, src)
	require.Len(t, diags, 2)
	assert.Equal(t, SeverityWarning, diags[0].Severity)
	assert.Equal(t, 2, diags[0].Pos.Line)
	assert.Equal(t, SeverityError, diags[1].Severity)
	assert.Equal(t, 3, diags[1].Pos.Line)
}

// With semantic analysis, a read is still reported and a set! target is
// still not.
func TestBlankRead_Semantic(t *testing.T) {
	diags := lintCheckSemantic(t, AnalyzerBlankRead, "(defun f (c &rest _) (car _))\n(set! _ 1)\n(defun g (_ _ id) id)")
	assert.Len(t, diags, 1)
	assertDiagOnLine(t, diags, 1, "cannot use _ as value")
}
