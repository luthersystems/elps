// Copyright © 2026 The ELPS authors

package lint

import (
	"testing"

	"github.com/stretchr/testify/assert"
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
	} {
		t.Run(src, func(t *testing.T) {
			assertNoDiags(t, lintCheck(t, AnalyzerBlankRead, src))
		})
	}
}

func TestBlankRead_Nolint(t *testing.T) {
	assertNoDiags(t, lintCheck(t, AnalyzerBlankRead, "(lambda (&rest _) (car _)) ; nolint:blank-read"))
}
