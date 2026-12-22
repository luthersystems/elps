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

// Binding lists, formals and local functions that share a builtin's name are
// not calls of the builtin.  The check used to walk raw s-expressions and
// reported all three as errors, which failed lint on correct code.
func TestStableMutation_LocalNames(t *testing.T) {
	diags := lintCheck(t, AnalyzerStableMutation, `(set 'f (stable (lambda (doc) (let* ((load-string (get doc "trace")) (x 1)) (+ load-string x)))))
(set 'g (stable (lambda (doc) (let ((h (lambda (set x) (set x)))) (h doc 1)))))
(set 'h (stable (lambda (doc) (flet ((load-string (x) x)) (load-string doc)))))
(set 'i (stable (lambda (stable-sort) (stable-sort 1))))`)
	assertNoDiags(t, diags)
	// The builtin is still reported where it is not shadowed, including
	// after the scope that shadowed it ends.
	diags = lintCheck(t, AnalyzerStableMutation, `(set 'f (stable (lambda (doc) (flet ((load-string (x) x)) (load-string doc)) (load-string doc))))`)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "load-string writes")
}

// Quoted data and a nested lambda's parameter of the same name are not
// reads of the global.
func TestStableMutableGlobal_QuotedAndShadowed(t *testing.T) {
	diags := lintCheck(t, AnalyzerStableMutableGlobal, `(set 'rate 2)
(set! rate 3)
(set 'i (stable (lambda (x) (member? x '(rate cost)))))
(set 'j (stable (lambda (x) (equal? x (quote rate)))))
(set 'k (stable (lambda (x) (map 'list (lambda (rate) (+ rate x)) '(1 2)))))
(set 'l (stable (lambda (x) (let ((rate 1)) (+ rate x)))))`)
	assertNoDiags(t, diags)
	diags = lintCheck(t, AnalyzerStableMutableGlobal, `(set 'rate 2)
(set! rate 3)
(set 'm (stable (lambda (x) (let ((y 1)) (+ rate y x)))))`)
	assert.Len(t, diags, 1)
	assertDiagOnLine(t, diags, 3, "reads global rate")
}

// A let initializer and a flet function's body run in the scope around the
// let or flet, so its own names do not shadow a call or read there.
func TestStableOuterScopes(t *testing.T) {
	diags := lintCheck(t, AnalyzerStableMutation, `(set 'f (stable (lambda (doc) (flet ((load-string (x) (load-string x))) (load-string doc)))))`)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "load-string writes")
	diags = lintCheck(t, AnalyzerStableMutation, `(set 'f (stable (lambda (doc) (let ((load-string 1) (y (load-string doc))) y))))`)
	assert.Len(t, diags, 1)
	diags = lintCheck(t, AnalyzerStableMutableGlobal, `(set 'rate 2)
(set! rate 3)
(set 'm (stable (lambda (x) (let ((rate 1) (y rate)) (+ rate y x)))))`)
	assert.Len(t, diags, 1)
	assertDiagOnLine(t, diags, 3, "reads global rate")
	// let* initializers do see the earlier names.
	diags = lintCheck(t, AnalyzerStableMutableGlobal, `(set 'rate 2)
(set! rate 3)
(set 'm (stable (lambda (x) (let* ((rate 1) (y rate)) (+ rate y x)))))`)
	assertNoDiags(t, diags)
}

// A set! of a local that shares the global's name does not change it.
func TestStableMutableGlobal_LocalSetBang(t *testing.T) {
	diags := lintCheck(t, AnalyzerStableMutableGlobal, `(set 'rate 2)
(defun bump (rate) (set! rate 3) rate)
(defun bump2 () (let ((rate 1)) (set! rate 3) rate))
(set 'm (stable (lambda (x) (+ rate x))))`)
	assertNoDiags(t, diags)
}

// A call of a local named stable marks nothing, so its lambda is not
// checked.
func TestStableMutation_LocalStable(t *testing.T) {
	diags := lintCheck(t, AnalyzerStableMutation, `(defun f (xs) (let* ((stable (lambda (x) (set! x 1) x))) (map 'list stable xs)))
(defun g (stable) (stable (lambda (x) (set! x 1) x)))`)
	assertNoDiags(t, diags)
}

// An inline stable lambda sees the locals around the stable form, so a
// parameter or let binding of the enclosing code shadows a builtin or a
// global there.  A symbol the stable form marks that a local binds is the
// local, not a defun of the same name.
func TestStableEnclosingScope(t *testing.T) {
	diags := lintCheck(t, AnalyzerStableMutableGlobal, `(set 'rate 2)
(set! rate 3)
(defun mk (rate) (stable (lambda (x) (* x rate))))`)
	assertNoDiags(t, diags)
	diags = lintCheck(t, AnalyzerStableMutation, `(defun mk () (let ((load-string (lambda (x) x))) (stable (lambda (d) (load-string d)))))
(defun mk2 () (flet ((load-string (x) x)) (stable (lambda (d) (load-string d)))))
(defun f (x) (set! x 1) x)
(defun outer (f) (stable f))`)
	assertNoDiags(t, diags)
	// A defun named by the stable form does not see the form's locals.
	diags = lintCheck(t, AnalyzerStableMutation, `(defun g (d) (load-string d))
(defun mk () (flet ((load-string (x) x)) (stable g)))`)
	assert.Len(t, diags, 1)
}

// Every nested lambda is checked, including a let-bound one the function
// calls and a handler.  A closure the function only returns is reported
// too, since the source cannot tell it apart, and takes a nolint comment.
func TestStableNestedLambdas(t *testing.T) {
	for _, src := range []string{
		`(set 'f (stable (lambda (xs) (map 'list (lambda (m) (assoc! m "k" 1)) xs))))`,
		`(set 'f (stable (lambda (xs) (let ((g (lambda (m) (assoc! m "k" 1)))) (map 'list g xs)))))`,
		`(set 'h (stable (lambda (m) (handler-bind ((error (lambda (c &rest _) (assoc! m "err" 1)))) (get m "x")))))`,
		`(set 'mk (stable (lambda (k) (lambda (m) (assoc! m k 1)))))`,
	} {
		diags := lintCheck(t, AnalyzerStableMutation, src)
		assert.Len(t, diags, 1, src)
	}
	diags := lintCheck(t, AnalyzerStableMutation, `(set 'mk (stable (lambda (k) (lambda (m) (assoc! m k 1))))) ; nolint:stable-mutation`)
	assertNoDiags(t, diags)
}
