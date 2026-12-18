package lint

import (
	"testing"

	"github.com/stretchr/testify/assert"
)

func TestStableMutation_InlineLambda(t *testing.T) {
	diags := lintCheck(t, AnalyzerStableMutation, `(set 'f (stable (lambda (m) (assoc! m "k" 1) m)))`)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "assoc! mutates, so a stable function may not call it")
}

func TestStableMutation_NamedDefun(t *testing.T) {
	diags := lintCheck(t, AnalyzerStableMutation, `(defun members (m)
  (set 'last m)
  (lisp:dissoc! m "k"))
(set 'members-stable (stable members))`)
	assert.Len(t, diags, 2)
	assertHasDiag(t, diags, "set writes")
	assertHasDiag(t, diags, "dissoc! mutates")
	assertDiagOnLine(t, diags, 2, "set writes")
}

func TestStableMutation_Gensym(t *testing.T) {
	diags := lintCheck(t, AnalyzerStableMutation, `(set 'f (stable (lambda () (gensym))))`)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "gensym takes a name from the symbol counter")
}

func TestStableMutation_Negative(t *testing.T) {
	// Building new values, reading, and mutating outside the stable body
	// are all fine; so is a quoted form, which is data.
	diags := lintCheck(t, AnalyzerStableMutation, `(defun ok (m) (assoc m "k" (get m "j")))
(defun not-marked (m) (assoc! m "k" 1))
(set 'f (stable ok))
(set 'g (stable (lambda (x) (debug-print '(set! x 1)) (+ x 1))))`)
	assertNoDiags(t, diags)
}

func TestStableMutation_Nolint(t *testing.T) {
	diags := lintCheck(t, AnalyzerStableMutation, `(set 'f (stable (lambda (m) (assoc! m "k" 1)))) ; nolint:stable-mutation`)
	assertNoDiags(t, diags)
}

func TestStableMutableGlobal_SetBang(t *testing.T) {
	diags := lintCheck(t, AnalyzerStableMutableGlobal, `(set 'rate 2)
(defun price (x) (* x rate))
(set 'price-stable (stable price))
(defun bump () (set! rate 3))`)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "stable function reads global rate, which this file changes")
	assertDiagOnLine(t, diags, 2, "rate")
}

func TestStableMutableGlobal_SetTwiceOrNested(t *testing.T) {
	diags := lintCheck(t, AnalyzerStableMutableGlobal, `(set 'a 1)
(set 'b 1)
(set 'a 2)
(defun reset () (set 'b 0))
(set 'f (stable (lambda (x) (+ x a b))))`)
	assert.Len(t, diags, 2)
	assertHasDiag(t, diags, "global a")
	assertHasDiag(t, diags, "global b")
}

func TestStableMutableGlobal_Negative(t *testing.T) {
	// A global set once is a constant.  A parameter of the same name is
	// the function's own.  A changed global the stable body never reads
	// is not reported.
	diags := lintCheck(t, AnalyzerStableMutableGlobal, `(set 'rate 2)
(set 'n 0)
(defun tick () (set! n (+ n 1)))
(set 'f (stable (lambda (x) (* x rate))))
(set 'g (stable (lambda (n) (+ n 1))))`)
	assertNoDiags(t, diags)
}

func TestStableMutableGlobal_Nolint(t *testing.T) {
	diags := lintCheck(t, AnalyzerStableMutableGlobal, `(set 'rate 2)
(set! rate 3)
(set 'f (stable (lambda (x) (* x rate)))) ; nolint:stable-mutable-global`)
	assertNoDiags(t, diags)
}
