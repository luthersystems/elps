// Copyright © 2026 The ELPS authors

package lint

import (
	"os"
	"path/filepath"
	"testing"

	"github.com/stretchr/testify/assert"
	"github.com/stretchr/testify/require"

	"github.com/luthersystems/elps/lisp"
)

func TestIgnoredResult_Positive(t *testing.T) {
	for _, src := range []string{
		`(defun f (m) (assoc m "k" 1) m)`,
		`(defun f (m) (lisp:assoc m "k" 1) m)`,
		`(defun f (m) "Doc." (assoc m "k" (g)) m)`,
		`(defmacro f (m) (concat 'list m ()) m)`,
		`(set 'f (lambda (m) (assoc m "k" 1) m))`,
		`(defun f (m) (let ((x 1)) (+ x 1) m))`,
		`(defun f (m) (let* ((x 1)) (+ x 1) m))`,
		`(defun f (m) (flet ((g (x) x)) (car m) m))`,
		`(defun f (m) (when m (assoc m "k" 1)) m)`,
		`(defun f (m) (unless m (assoc m "k" 1)) m)`,
		`(defun f (m) (if m (assoc m "k" 1) ()) m)`,
		`(defun f (m) (if m () (assoc m "k" 1)) m)`,
		`(defun f (m) (cond (m (assoc m "k" 1)) (:else ())) m)`,
		`(defun f (m) (cond (m (get m "k") 1) (:else 2)))`,
		`(defun f (m) (when m (let ((x 1)) (progn (assoc m "k" x)))) m)`,
		`(defun f (m) (dotimes (i 3) (assoc m i 1)) m)`,
		`(defun f (m) (while m (assoc m "k" 1)))`,
		`(defun f (m) (list m 1) m)`,
		`(defun f (a b) (cond ((nil? a) 1) (cond (not (g b)) 2)))`, // a clause missing its parentheses
		// Brackets parse as a quoted list.
		`(defun f (m) (let ([g (lambda (x) (assoc x "k" 1) x)]) (g m)))`,
		`(defun f (m) (let* ([x 1]) (+ x 1) m))`,
		`(defun f (m) (cond [m (get m "k") 1] [:else 2]))`,
		`(defun f (m) (flet ([g (x) (car x) x]) (g m)))`,
		`(defun f (m) (labels ((g (x) (car x) x)) (g m)))`,
		`(defun f (m) (match m [_ (progn (get m "k") 1)]))`,
		`(test-let "x" ([a (progn (get 1 "k") 1)]) a)`,
		// A parameter hides a builtin only in its own function.
		`(defun g (list) list) (defun f (m) (list m 1) m)`,
		`(s:defmethod order total (self m) (assoc m "k" 1)) (defun f (m) (assoc m "k" 1) m)`,
		`(use-package 'json) (defun f (m) (assoc m "k" 1) m)`,
		`(defconst total (+ 1 2) "Doc.") (defun f (m) (+ m 1) m)`,
		`(defun g (m k) (default m (get k m))) (defun f (m k) (get m k) m)`,
		`(defun get (a b) (lisp:get a b)) (defun f (m) (lisp:get m "k") m)`,
		`(defmacro def-route (name args &rest body) (quasiquote (defun (unquote name) (unquote args) (unquote-splicing body)))) (def-route "x" (m) (when m (get m "k") 1))`,
		`(use-package 'lisp) (defun f (m) (when m (assoc m "k" 1) m))`,
		`(defun f (cb) (cb (lambda (m) (assoc m "k" 1) m)))`,
		`(g (lambda (m) (append 'vector m 1) m))`,
	} {
		diags := lintCheck(t, AnalyzerIgnoredResult, src)
		if assert.Len(t, diags, 1, src) {
			assertHasDiag(t, diags, "is ignored, so")
		}
	}
}

func TestIgnoredResult_Negative(t *testing.T) {
	for _, src := range []string{
		// The value is used.
		`(defun f (m) (assoc m "k" 1))`,
		`(defun f (m) (when m (assoc m "k" 1)))`,
		`(defun f (m) (if (get m "k") (assoc m "k" 1) (cond ((get m "j") (get m "j")) (:else 1))))`,
		`(defun f (m) (let ((x (assoc m "k" 1))) x))`,
		`(defun f (m) (progn (let () (assoc m "k" 1))))`,
		`(defun f (m) (dotimes (i (length m)) (g i)) m)`,
		`(defun f (m) (while (get m "k") (g m)))`,
		// The call has an effect, or may have one.
		`(defun f (m) (assoc! m "k" 1) m)`,
		`(defun f (m) (map () g m) m)`,
		`(defun f (m) (funcall m) m)`,
		`(defun f (m) (foldl g () m) m)`,
		`(defun f (m) (error 'bad "x") m)`,
		`(defun f (m) (new point 1) m)`,
		`(defun f (m) (list (g m) (h m)) m)`,
		`(defun f (m) (assert (nil? m)) m)`,
		`(defun f (m) (g m) m)`,
		// Called for its error.
		`(defun f (m) (to-int m) m)`,
		`(defun f (m) (ignore-errors (get m "k") true))`,
		`(defun f (m) (handler-bind ((condition g)) (get m "k") true))`,
		`(defun f (m) (ignore-errors (let ([n 9]) (nth m n) true)))`,
		`(defun f (m) (handler-bind ((condition g)) (when m (get m "k") true)))`,
		// Timed, not used.
		`(benchmark "b" (n) (dotimes (i n) (+ 1 1)))`,
		`(testing:benchmark-simple "b" (progn (+ 1 1) 2))`,
		// Not the builtin.
		`(defun f (get m) (get m "k") m)`,
		`(defun f (m) (flet ((get (a b) (g a b))) (get m "k") m))`,
		`(defun get (a b) (g a b)) (defun f (m) (get m "k") m)`,
		`(defmacro first (x) (quasiquote (g (unquote x)))) (defun f (m) (first m) m)`,
		`(set 'first (lambda (x) (g x))) (defun f (m) (first m) m)`,
		`(defconst first (lambda (x) (g x)) "Doc.") (defun f (m) (first m) m)`,
		`(defmacro when (c &rest body) (quasiquote (g (list (unquote-splicing body))))) (defun f (m) (when m (get m "k") (get m "j")))`,
		`(s:defmethod counter visit (self first) (when first (first self) 2))`,
		`(set 'c (s:make-record "c" (s:method visit (self first) (when first (first self) 2))))`,
		`(s:defmethod c visit (self [first fn-type]) (when first (first self) 2))`,
		`(use-package 's) (set 'v (make-validator "x" sorted-map (when "a" (not (in "x")) "b" (positive))))`,
		`(use-package "s") (set 'v (make-validator "x" sorted-map (when "a" (not (in "x")) "b" (positive))))`,
		`(use-package 'math 's) (set 'v (make-validator "x" sorted-map (when "a" (not (in "x")) "b" (positive))))`,
		`(defun f (m) (lisp:macrolet ((first (x) (quasiquote (g (unquote x))))) (when m (first m) 1)))`,
		`(defmacro for-each (b &rest body) (g b body)) (for-each (first fs) (progn (first 1) 2))`,
		`(defmacro query (x) (g x)) (query (when active (= status "x") (> age 3)))`,
		`(let ([r (s:make-record "c" (s:method visit (self first) (when first (first self) 2)))]) r)`,
		`(cond [m (set 'rest (lambda (x) (g x)))]) (defun f (m) (rest m) m)`,
		`(lisp:deftype pt2 (second y) (progn (second y) (sorted-map "a" y)))`,
		`(testing:test-let "x" ((keys (lambda (x) x))) (progn (keys 1) 2))`,
		`(defun f (m) (macrolet ((q (x) (g x))) (q (when m (get m "k") 1))))`,
		`(set! first (lambda (x) (g x))) (defun f (m) (first m) m)`,
		`(set (quote first) (lambda (x) (g x))) (defun f (m) (first m) m)`,
		`(defhandler save (first m) (when m (first m) 1))`,
		`(lisp:defun f (first m) (first m) m)`,
		`(in-package 'app) (defun app:first (x) (g x)) (defun f (m) (first m) m)`,
		`(defun f (m) (other:get m "k") m)`,
		// Data and templates.
		`(defun f (m) '(progn (get m "k") m))`,
		`(defmacro f (m) (quasiquote (progn (get m "k") m)))`,
		// A top-level form's value may be shown.
		`(+ 1 2) (+ 3 4)`,
	} {
		assert.Empty(t, lintCheck(t, AnalyzerIgnoredResult, src), src)
	}
}

func TestIgnoredResult_Nolint(t *testing.T) {
	assertNoDiags(t, lintCheck(t, AnalyzerIgnoredResult,
		"(defun f (m)\n  (nth m 3) ; nolint:ignored-result\n  m)"))
}

// TestIgnoredResult_WorkspaceStdlibMacro checks that --workspace, which knows
// test-let is a macro, does not lose what the check reports without it.
func TestIgnoredResult_WorkspaceStdlibMacro(t *testing.T) {
	file := filepath.Join(t.TempDir(), "a_test.lisp")
	require.NoError(t, os.WriteFile(file, []byte(`(use-package 'testing)
(test-let "y" ((m (sorted-map))) (progn (assoc m "k" 1) (assert-equal m m)))
(test "z" (assert-equal 1 (progn (get (sorted-map) 1) 1)))
`), 0o600))
	l := &Linter{Analyzers: []*Analyzer{AnalyzerIgnoredResult}}
	diags, err := l.LintFiles(&LintConfig{Workspace: filepath.Dir(file)}, []string{file})
	require.NoError(t, err)
	assert.Len(t, diags, 2)
}

func TestIgnoredResult_NoSemanticConfig(t *testing.T) {
	l := &Linter{Analyzers: []*Analyzer{AnalyzerIgnoredResult}}
	diags, err := l.LintFileWithAnalysis([]byte(`(use-package 's) (set 'v (make-validator "x" sorted-map (when "a" (not (in "x")) "b" (positive))))`), "a.lisp", nil)
	require.NoError(t, err)
	assert.Empty(t, diags)
}

func TestIgnoredResult_AppendNote(t *testing.T) {
	list := lintCheck(t, AnalyzerIgnoredResult, `(defun f (m) (append 'list m 1) m)`)
	require.Len(t, list, 1)
	assert.NotContains(t, list[0].Notes[0], "append!")
	vector := lintCheck(t, AnalyzerIgnoredResult, `(defun f (m) (append 'vector m 1) m)`)
	require.Len(t, vector, 1)
	assert.Contains(t, vector[0].Notes[0], "append!")
}

func TestIgnoredResult_Notes(t *testing.T) {
	diags := lintCheck(t, AnalyzerIgnoredResult, "(defun f (m)\n  (assoc m \"k\" 1)\n  (get m \"k\")\n  m)")
	require.Len(t, diags, 2)
	assertDiagOnLine(t, diags, 2, "result of assoc is ignored")
	assert.Contains(t, diags[0].Notes[0], "assoc! to change the value in place")
	assert.NotContains(t, diags[1].Notes[0], "get!")
}

// TestIgnoredResult_OtherFile checks a builtin's name that another file of
// the package defines, which only the workspace scan can see.
func TestIgnoredResult_OtherFile(t *testing.T) {
	dir := t.TempDir()
	a, b := filepath.Join(dir, "a.lisp"), filepath.Join(dir, "b.lisp")
	require.NoError(t, os.WriteFile(a, []byte("(in-package 'app)\n(defun first (x) (debug-print x))\n"), 0o600))
	require.NoError(t, os.WriteFile(b, []byte("(in-package 'app)\n(defun f (m) (first m) (second m) m)\n"), 0o600))
	l := &Linter{Analyzers: []*Analyzer{AnalyzerIgnoredResult}}
	diags, err := l.LintFiles(&LintConfig{Workspace: dir}, []string{a, b})
	require.NoError(t, err)
	require.Len(t, diags, 1)
	assert.Contains(t, diags[0].Message, "result of second is ignored")
}

// TestIgnoredResult_GoPackage checks a builtin's name that a package written
// in Go exports, which use-package copies over the builtin.
func TestIgnoredResult_GoPackage(t *testing.T) {
	env := lisp.NewEnv(nil)
	require.NoError(t, lisp.GoError(lisp.InitializeUserEnv(env)))
	store := env.Runtime.Registry.DefinePackage("store")
	store.Put(lisp.Symbol("get"), lisp.Fun("store:get", lisp.Formals("k"), func(*lisp.LEnv, *lisp.LVal) *lisp.LVal { return lisp.Nil() }))
	store.Exports("get")
	file := filepath.Join(t.TempDir(), "a.lisp")
	require.NoError(t, os.WriteFile(file, []byte("(use-package 'store)\n(defun f (m) (get m) (first m) m)\n"), 0o600))
	l := &Linter{Analyzers: []*Analyzer{AnalyzerIgnoredResult}}
	diags, err := l.LintFiles(&LintConfig{Workspace: filepath.Dir(file), Registry: env.Runtime.Registry}, []string{file})
	require.NoError(t, err)
	require.Len(t, diags, 1)
	assert.Contains(t, diags[0].Message, "result of first is ignored")
}

// TestIgnoredResult_CallArgument checks that the advice never says to delete
// a call whose arguments may do something.
func TestIgnoredResult_CallArgument(t *testing.T) {
	diags := lintCheck(t, AnalyzerIgnoredResult, `(defun f (m) (not (save! m)) m)`)
	require.Len(t, diags, 1)
	assert.Contains(t, diags[0].Message, "only the calls in its arguments")
	assert.NotContains(t, diags[0].Notes[0], "remove the call")
}

// TestIgnoredResult_FunctionArguments makes whoever classes a new builtin
// as pure decide whether this check may report it.  A builtin that calls a
// function it is given can have effects through it, and its class does not
// say so.
func TestIgnoredResult_FunctionArguments(t *testing.T) {
	callable := map[string]bool{"f": true, "g": true, "fn": true, "fun": true, "predicate": true, "key-fun": true, "binary-function": true}
	// These only build a function and call nothing.
	builds := map[string]bool{"compose": true, "flip": true, "stable": true, "curry-function": true}
	for _, defs := range [][]lisp.LBuiltinDef{lisp.DefaultBuiltins(), lisp.DefaultMacros()} {
		for _, def := range defs {
			if e, _ := lisp.LangEffect(def.Name()); e != lisp.EffectPure || builds[def.Name()] {
				continue
			}
			for _, formal := range def.Formals().Cells {
				if callable[formal.Str] {
					assert.True(t, runsCallersCode[def.Name()], "%s takes %s: add it to runsCallersCode", def.Name(), formal.Str)
				}
			}
		}
	}
	for name := range runsCallersCode {
		_, ok := lisp.LangEffect(name)
		assert.True(t, ok, "%s is not a builtin", name)
	}
}
