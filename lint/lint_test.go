// Copyright © 2024 The ELPS authors

package lint

import (
	"bytes"
	"encoding/json"
	"errors"
	"fmt"
	"os"
	"path/filepath"
	"sort"
	"strconv"
	"strings"
	"testing"

	"github.com/luthersystems/elps/analysis"
	"github.com/luthersystems/elps/elpsutil"
	"github.com/luthersystems/elps/lisp"
	"github.com/luthersystems/elps/lisp/lisplib"
	"github.com/luthersystems/elps/parser/rdparser"
	"github.com/luthersystems/elps/parser/token"
	"github.com/stretchr/testify/assert"
	"github.com/stretchr/testify/require"
)

// lintSource runs all default analyzers on the given source and returns diagnostics.
func lintSource(t *testing.T, source string) []Diagnostic {
	t.Helper()
	l := &Linter{Analyzers: DefaultAnalyzers()}
	diags, err := l.LintFile([]byte(source), "test.lisp")
	require.NoError(t, err)
	return diags
}

// parseTestSource parses source the way the linter does, returning the
// top-level expressions.
func parseTestSource(t *testing.T, source string) []*lisp.LVal {
	t.Helper()
	sc := token.NewScanner("test.lisp", bytes.NewReader([]byte(source)))
	exprs, err := rdparser.NewFormatting(sc).ParseProgram()
	require.NoError(t, err)
	require.NotEmpty(t, exprs)
	return exprs
}

// lintCheck runs a single analyzer on the given source.
func lintCheck(t *testing.T, analyzer *Analyzer, source string) []Diagnostic {
	t.Helper()
	l := &Linter{Analyzers: []*Analyzer{analyzer}}
	diags, err := l.LintFile([]byte(source), "test.lisp")
	require.NoError(t, err)
	return diags
}

// assertHasDiag checks that at least one diagnostic contains the given substring.
func assertHasDiag(t *testing.T, diags []Diagnostic, substr string) {
	t.Helper()
	for _, d := range diags {
		if strings.Contains(d.Message, substr) {
			return
		}
	}
	var msgs []string
	for _, d := range diags {
		msgs = append(msgs, d.String())
	}
	t.Errorf("expected diagnostic containing %q, got: %v", substr, msgs)
}

// assertNoDiags checks that there are no diagnostics.
func assertNoDiags(t *testing.T, diags []Diagnostic) {
	t.Helper()
	if len(diags) > 0 {
		var msgs []string
		for _, d := range diags {
			msgs = append(msgs, d.String())
		}
		t.Errorf("expected no diagnostics, got %d: %v", len(diags), msgs)
	}
}

// assertDiagOnLine checks that a diagnostic exists on the given line with the given substring.
func assertDiagOnLine(t *testing.T, diags []Diagnostic, line int, substr string) {
	t.Helper()
	for _, d := range diags {
		if d.Pos.Line == line && strings.Contains(d.Message, substr) {
			return
		}
	}
	var msgs []string
	for _, d := range diags {
		msgs = append(msgs, fmt.Sprintf("line %d: %s", d.Pos.Line, d.Message))
	}
	t.Errorf("expected diagnostic on line %d containing %q, got: %v", line, substr, msgs)
}

// --- Position.String() ---

func TestPosition_String_FileOnly(t *testing.T) {
	p := Position{File: "test.lisp"}
	assert.Equal(t, "test.lisp", p.String())
}

func TestPosition_String_FileLine(t *testing.T) {
	p := Position{File: "test.lisp", Line: 10}
	assert.Equal(t, "test.lisp:10", p.String())
}

func TestPosition_String_FileLineCol(t *testing.T) {
	p := Position{File: "test.lisp", Line: 10, Col: 5}
	assert.Equal(t, "test.lisp:10:5", p.String())
}

// --- Diagnostic.String() ---

func TestDiagnostic_String(t *testing.T) {
	d := Diagnostic{
		Pos:      Position{File: "test.lisp", Line: 10},
		Message:  "use set!",
		Analyzer: "set-usage",
	}
	assert.Equal(t, "test.lisp:10: use set! (set-usage)", d.String())
}

// --- Analyzer error propagation ---

func TestLintFile_AnalyzerError(t *testing.T) {
	errAnalyzer := &Analyzer{
		Name: "fail",
		Doc:  "Always fails.",
		Run: func(pass *Pass) error {
			return errors.New("intentional failure")
		},
	}
	l := &Linter{Analyzers: []*Analyzer{errAnalyzer}}
	_, err := l.LintFile([]byte("(+ 1 2)"), "test.lisp")
	require.Error(t, err)
	assert.Contains(t, err.Error(), "intentional failure")
	assert.Contains(t, err.Error(), "fail")
}

// --- set-usage ---

func TestSetUsage_Positive_RepeatedSet(t *testing.T) {
	// Second set on the same symbol should be set!
	source := "(set 'x 1)\n(set 'x 2)"
	diags := lintCheck(t, AnalyzerSetUsage, source)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "already bound")
	assert.Equal(t, 2, diags[0].Pos.Line)
}

func TestSetUsage_Positive_RepeatedInBody(t *testing.T) {
	// Sequential set on the same symbol inside a function body
	source := `(defun foo () (set 'x 1) (set 'x 2))`
	diags := lintCheck(t, AnalyzerSetUsage, source)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "already bound")
}

func TestSetUsage_Negative_FirstSet(t *testing.T) {
	// First set creating a new binding is fine
	diags := lintCheck(t, AnalyzerSetUsage, `(set 'x 42)`)
	assertNoDiags(t, diags)
}

func TestSetUsage_Negative_DifferentSymbols(t *testing.T) {
	// Different symbols are fine
	source := `(set 'x 1) (set 'y 2)`
	diags := lintCheck(t, AnalyzerSetUsage, source)
	assertNoDiags(t, diags)
}

func TestSetUsage_Negative_SetBang(t *testing.T) {
	diags := lintCheck(t, AnalyzerSetUsage, `(set! x 42)`)
	assertNoDiags(t, diags)
}

func TestSetUsage_Negative_Let(t *testing.T) {
	diags := lintCheck(t, AnalyzerSetUsage, `(let ((x 42)) x)`)
	assertNoDiags(t, diags)
}

func TestSetUsage_Negative_DataList(t *testing.T) {
	// A quoted list containing the symbol "set" should not trigger
	diags := lintCheck(t, AnalyzerSetUsage, `'(set x 42)`)
	assertNoDiags(t, diags)
}

func TestSetUsage_Negative_DifferentPackages(t *testing.T) {
	// Same symbol set in different packages is fine — each package
	// has its own namespace so these are independent bindings.
	source := `(in-package 'pkg-a) (set 'x 1) (in-package 'pkg-b) (set 'x 2)`
	diags := lintCheck(t, AnalyzerSetUsage, source)
	assertNoDiags(t, diags)
}

func TestSetUsage_Positive_SamePackageRepeated(t *testing.T) {
	// Repeated set within the same package should still be flagged.
	source := `(in-package 'pkg-a) (set 'x 1) (set 'x 2)`
	diags := lintCheck(t, AnalyzerSetUsage, source)
	assert.Len(t, diags, 1)
}

// --- in-package-toplevel ---

func TestInPackageToplevel_Positive_InDefun(t *testing.T) {
	source := "(defun foo ()\n  (in-package \"my-pkg\")\n  (+ 1 2))"
	diags := lintCheck(t, AnalyzerInPackageToplevel, source)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "top level")
	assert.Equal(t, 2, diags[0].Pos.Line)
}

func TestInPackageToplevel_Positive_InLet(t *testing.T) {
	source := "(let ((x 1))\n  (in-package \"other\"))"
	diags := lintCheck(t, AnalyzerInPackageToplevel, source)
	assert.Len(t, diags, 1)
	assert.Equal(t, 2, diags[0].Pos.Line)
}

func TestInPackageToplevel_Negative_TopLevel(t *testing.T) {
	diags := lintCheck(t, AnalyzerInPackageToplevel, `(in-package "user")`)
	assertNoDiags(t, diags)
}

func TestInPackageToplevel_Negative_MultipleTopLevel(t *testing.T) {
	source := "(in-package \"user\")\n(defun foo () 42)\n(in-package \"other\")"
	diags := lintCheck(t, AnalyzerInPackageToplevel, source)
	assertNoDiags(t, diags)
}

// --- if-arity ---

func TestIfArity_Positive_TooFew(t *testing.T) {
	diags := lintCheck(t, AnalyzerIfArity, `(if true 1)`)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "too few")
	assertHasDiag(t, diags, "2")
}

func TestIfArity_Positive_TooMany(t *testing.T) {
	diags := lintCheck(t, AnalyzerIfArity, `(if true 1 2 3)`)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "too many")
	assertHasDiag(t, diags, "4")
}

func TestIfArity_Positive_OnlyCondition(t *testing.T) {
	diags := lintCheck(t, AnalyzerIfArity, `(if true)`)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "too few")
	assertHasDiag(t, diags, "1")
}

func TestIfArity_Negative(t *testing.T) {
	diags := lintCheck(t, AnalyzerIfArity, `(if (= x 1) "yes" "no")`)
	assertNoDiags(t, diags)
}

func TestIfArity_Negative_Nested(t *testing.T) {
	source := "(if true\n  (if false \"a\" \"b\")\n  (if true \"c\" \"d\"))"
	diags := lintCheck(t, AnalyzerIfArity, source)
	assertNoDiags(t, diags)
}

// --- let-bindings ---

func TestLetBindings_Positive_MissingOuterParens(t *testing.T) {
	// (let (x 42) x) — binds x to nil and 42 to nil
	diags := lintCheck(t, AnalyzerLetBindings, `(let (x 42) x)`)
	assert.Len(t, diags, 2) // both x and 42 are "not a list"
	assertHasDiag(t, diags, "not a list")
}

func TestLetBindings_Positive_EmptyBinding(t *testing.T) {
	diags := lintCheck(t, AnalyzerLetBindings, `(let (()) x)`)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "empty")
}

func TestLetBindings_Positive_TooManyElements(t *testing.T) {
	diags := lintCheck(t, AnalyzerLetBindings, `(let ((x 1 2)) x)`)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "expected 2 elements")
}

func TestLetBindings_Positive_NonSymbolBinding(t *testing.T) {
	diags := lintCheck(t, AnalyzerLetBindings, `(let ((42 1)) x)`)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "must be a symbol")
}

// A list in a binding's name position is a match pattern
// (luthersystems/elps#910).
func TestLetBindings_Negative_Pattern(t *testing.T) {
	for _, src := range []string{
		`(let (((list a b) v)) a)`,
		`(let* ([(sorted-map "k" k) m] [[s s:string] k] [(point :x x) p]) x)`,
		`(let ([() v]) 1)`,
		`(let* ([(vector a &rest r) v] [(lisp:vector (list b) _) r]) b)`,
	} {
		assert.Empty(t, lintCheck(t, AnalyzerLetBindings, src), src)
	}
	diags := lintCheck(t, AnalyzerLetBindings, `(let (((list a) :when b v)) a)`)
	assertHasDiag(t, diags, "(list a)): a binding pattern takes no :when guard")
	diags = lintCheck(t, AnalyzerLetBindings, `(let (((list a) v w)) a)`)
	assertHasDiag(t, diags, "let binding 1 ((list a)): expected 2 elements (pattern value), got 3")
	// A pattern that let always refuses when it runs is reported with
	// lisp's own message.
	for _, tc := range []struct{ src, want string }{
		{`(let (((f x) 1)) x)`, "needs key and pattern pairs"},
		{`(let (((point :x) p)) 1)`, "needs key and pattern pairs"},
		{`(let (((point x y) p)) 1)`, "a record pattern is (type :field pattern ...)"},
		{`(let (('(a b c) v)) a)`, "bad pattern"},
		{`(let (((list a a) v)) a)`, "pattern binds a twice"},
		{`(let (((list &rest) v)) 1)`, "&rest must come before"},
		{`(let (((vector a a) v)) a)`, "pattern binds a twice"},
		{`(let (((vector &rest) v)) 1)`, "&rest must come before the last pattern of a vector"},
		{`(let (((vector &rest a b) v)) 1)`, "&rest must come before the last pattern of a vector"},
	} {
		diags := lintCheck(t, AnalyzerLetBindings, tc.src)
		require.Len(t, diags, 1, tc.src)
		assertHasDiag(t, diags, "let binding 1: ")
		assertHasDiag(t, diags, tc.want)
	}
	// A macro template's pattern is known only after expansion.
	assert.Empty(t, lintCheck(t, AnalyzerLetBindings,
		`(defmacro m (a) (quasiquote (let (((list (unquote a) (unquote a)) v)) 1)))`))
}

// let-recursion walks the initializer of a pattern binding and checks
// the names the pattern binds (luthersystems/elps#910).
func TestLetRecursion_Pattern(t *testing.T) {
	diags := lintCheck(t, AnalyzerLetRecursion,
		`(defun a1 () (let ([(list f) (list (let ((g (lambda () (g)))) g))]) f))`)
	assertHasDiag(t, diags, "cannot refer to its own binding 'g'")
	diags = lintCheck(t, AnalyzerLetRecursion,
		`(defun a2 () (let ([(list g) (list (lambda () (g)))]) g))`)
	assertHasDiag(t, diags, "cannot refer to its own binding 'g'")
}

// duplicate-binding counts the names a let pattern binds
// (luthersystems/elps#910).
func TestDuplicateBinding_Pattern(t *testing.T) {
	diags := lintCheck(t, AnalyzerDuplicateBinding, `(let ([(list a) (list 1)] [a 2]) a)`)
	assertHasDiag(t, diags, "duplicate let binding: a")
	diags = lintCheck(t, AnalyzerDuplicateBinding, `(let ([a 2] [(list b a) (list 1 2)]) a)`)
	assertHasDiag(t, diags, "duplicate let binding: a")
	assert.Empty(t, lintCheck(t, AnalyzerDuplicateBinding, `(let* ([(list a) (list 1)] [a 2]) a)`))
}

// _ is never bound, so a set! of it is legal (it discards the value) and
// not an undefined symbol.
func TestUndefinedSymbol_Blank(t *testing.T) {
	diags := lintCheckSemantic(t, AnalyzerUndefinedSymbol, "(defun g () (set! _ (list 1)) 2)\n(set! _ 3)")
	assertNoDiags(t, diags)
	// A read of _ that nothing binds is still an error: it always fails.
	diags = lintCheckSemantic(t, AnalyzerUndefinedSymbol, "(defun f () (car _))")
	assertDiagOnLine(t, diags, 1, "undefined symbol: _")
}

// _ binds nothing, so repeating it in one binding list is not a duplicate
// (the blank-read check covers reading it).
func TestDuplicateBinding_Blank(t *testing.T) {
	assert.Empty(t, lintCheck(t, AnalyzerDuplicateBinding, `(let ((_ (f)) (_ (g)) (x 1)) x)`))
	assert.Empty(t, lintCheck(t, AnalyzerDuplicateBinding, `(flet ((_ () 1) (_ () 2)) 3)`))
	assertHasDiag(t, lintCheck(t, AnalyzerDuplicateBinding, `(let ((_ 1) (a 1) (a 2)) a)`), "duplicate let binding: a")
}

func TestLetBindings_Positive_LetStar(t *testing.T) {
	diags := lintCheck(t, AnalyzerLetBindings, `(let* (x 42) x)`)
	assert.Len(t, diags, 2) // both x and 42 are "not a list"
	assertHasDiag(t, diags, "not a list")
}

func TestLetBindings_Positive_NoBody(t *testing.T) {
	diags := lintCheck(t, AnalyzerLetBindings, `(let)`)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "requires a binding list")
}

func TestLetBindings_Positive_NonListBindings(t *testing.T) {
	// Bindings must be a list, not a string
	diags := lintCheck(t, AnalyzerLetBindings, `(let "bindings" x)`)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "bindings must be a list")
}

func TestLetBindings_Positive_SingleElement(t *testing.T) {
	// (let ((x)) ...) — binding has only 1 element
	diags := lintCheck(t, AnalyzerLetBindings, `(let ((x)) x)`)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "expected 2 elements")
}

func TestLetBindings_Negative_UnquoteInBindingName(t *testing.T) {
	// (unquote sym) in binding position expands to a symbol at macro time
	source := `(let (((unquote mysym) 42)) x)`
	diags := lintCheck(t, AnalyzerLetBindings, source)
	assertNoDiags(t, diags)
}

func TestLetBindings_Negative(t *testing.T) {
	diags := lintCheck(t, AnalyzerLetBindings, `(let ((x 42) (y 0)) (+ x y))`)
	assertNoDiags(t, diags)
}

func TestLetBindings_Negative_LetStar(t *testing.T) {
	diags := lintCheck(t, AnalyzerLetBindings, `(let* ((x 1) (y (+ x 1))) y)`)
	assertNoDiags(t, diags)
}

func TestLetBindings_Negative_Empty(t *testing.T) {
	diags := lintCheck(t, AnalyzerLetBindings, `(let () 42)`)
	assertNoDiags(t, diags)
}

// --- defun-structure ---

func TestDefunStructure_Positive_TooFew(t *testing.T) {
	diags := lintCheck(t, AnalyzerDefunStructure, `(defun foo)`)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "at least a name and formals")
}

func TestDefunStructure_Positive_NoArgs(t *testing.T) {
	// (defun) — no args at all
	diags := lintCheck(t, AnalyzerDefunStructure, `(defun)`)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "at least a name and formals")
}

func TestDefunStructure_Positive_NonSymbolName(t *testing.T) {
	diags := lintCheck(t, AnalyzerDefunStructure, `(defun 42 (x) x)`)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "name must be a symbol")
}

func TestDefunStructure_Positive_NonListFormals(t *testing.T) {
	diags := lintCheck(t, AnalyzerDefunStructure, `(defun foo x x)`)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "formals must be a list")
}

func TestDefunStructure_Positive_Defmacro(t *testing.T) {
	diags := lintCheck(t, AnalyzerDefunStructure, `(defmacro 42 (x) x)`)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "name must be a symbol")
}

func TestDefunStructure_Negative(t *testing.T) {
	diags := lintCheck(t, AnalyzerDefunStructure, `(defun foo (x) (+ x 1))`)
	assertNoDiags(t, diags)
}

func TestDefunStructure_Negative_WithDocstring(t *testing.T) {
	diags := lintCheck(t, AnalyzerDefunStructure, `(defun foo (x) "Add one." (+ x 1))`)
	assertNoDiags(t, diags)
}

func TestDefunStructure_Negative_NoFormals(t *testing.T) {
	diags := lintCheck(t, AnalyzerDefunStructure, `(defun foo () 42)`)
	assertNoDiags(t, diags)
}

func TestDefunStructure_Negative_EmptyBody(t *testing.T) {
	// Empty-body defuns are valid no-ops
	diags := lintCheck(t, AnalyzerDefunStructure, `(defun noop (x y))`)
	assertNoDiags(t, diags)
}

func TestDefunStructure_Negative_InsideQuasiquote(t *testing.T) {
	// defun inside a quasiquote template is data, not a real definition.
	// (defun (unquote name) ...) should not be flagged.
	source := `(defmacro wrap (name) (quasiquote (defun (unquote name) (x) x)))`
	diags := lintCheck(t, AnalyzerDefunStructure, source)
	assertNoDiags(t, diags)
}

// --- cond-structure ---

func TestCondStructure_Positive_NonListClause(t *testing.T) {
	diags := lintCheck(t, AnalyzerCondStructure, `(cond true "yes")`)
	// both `true` and `"yes"` are non-list clauses
	assert.Len(t, diags, 2)
	assertHasDiag(t, diags, "not a list")
}

func TestCondStructure_Positive_EmptyClause(t *testing.T) {
	diags := lintCheck(t, AnalyzerCondStructure, `(cond ())`)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "empty")
}

func TestCondStructure_Positive_MisplacedElse(t *testing.T) {
	source := "(cond\n  (else \"default\")\n  ((= x 1) \"one\"))"
	diags := lintCheck(t, AnalyzerCondStructure, source)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "else clause must be last")
	assert.Equal(t, 2, diags[0].Pos.Line)
}

func TestCondStructure_Positive_NoClauses(t *testing.T) {
	// (cond) — zero clauses, should produce no diagnostics (valid but useless)
	diags := lintCheck(t, AnalyzerCondStructure, `(cond)`)
	assertNoDiags(t, diags)
}

func TestCondStructure_Negative(t *testing.T) {
	source := "(cond\n  ((= x 1) \"one\")\n  ((= x 2) \"two\")\n  (else \"other\"))"
	diags := lintCheck(t, AnalyzerCondStructure, source)
	assertNoDiags(t, diags)
}

func TestCondStructure_Negative_NoElse(t *testing.T) {
	source := "(cond\n  ((= x 1) \"one\")\n  ((= x 2) \"two\"))"
	diags := lintCheck(t, AnalyzerCondStructure, source)
	assertNoDiags(t, diags)
}

func TestCondStructure_Negative_TrueDefault(t *testing.T) {
	source := "(cond\n  ((= x 1) \"one\")\n  (true \"default\"))"
	diags := lintCheck(t, AnalyzerCondStructure, source)
	assertNoDiags(t, diags)
}

// --- builtin-arity ---

func TestBuiltinArity_Positive_TooFew(t *testing.T) {
	diags := lintCheck(t, AnalyzerBuiltinArity, `(car)`)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "requires at least 1")
}

func TestBuiltinArity_Positive_TooMany(t *testing.T) {
	diags := lintCheck(t, AnalyzerBuiltinArity, `(car a b)`)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "accepts at most 1")
}

func TestBuiltinArity_Positive_ComparisonTooFew(t *testing.T) {
	diags := lintCheck(t, AnalyzerBuiltinArity, `(= 1)`)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "requires at least 2")
}

func TestBuiltinArity_Positive_ComparisonTooMany(t *testing.T) {
	diags := lintCheck(t, AnalyzerBuiltinArity, `(= 1 2 3)`)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "accepts at most 2")
}

func TestBuiltinArity_Positive_Cons(t *testing.T) {
	diags := lintCheck(t, AnalyzerBuiltinArity, `(cons 1)`)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "requires at least 2")
}

func TestBuiltinArity_Positive_NotTooMany(t *testing.T) {
	diags := lintCheck(t, AnalyzerBuiltinArity, `(not x y z)`)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "accepts at most 1")
}

func TestBuiltinArity_Positive_Gensym(t *testing.T) {
	diags := lintCheck(t, AnalyzerBuiltinArity, `(gensym "x")`)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "accepts at most 0")
}

func TestBuiltinArity_Negative_Car(t *testing.T) {
	diags := lintCheck(t, AnalyzerBuiltinArity, `(car my-list)`)
	assertNoDiags(t, diags)
}

func TestBuiltinArity_Negative_Variadic(t *testing.T) {
	// Variadic functions should accept any number of args
	diags := lintCheck(t, AnalyzerBuiltinArity, `(+ 1 2 3 4 5)`)
	assertNoDiags(t, diags)
}

func TestBuiltinArity_Negative_VariadicZero(t *testing.T) {
	diags := lintCheck(t, AnalyzerBuiltinArity, `(+)`)
	assertNoDiags(t, diags)
}

func TestBuiltinArity_Negative_UnknownFunction(t *testing.T) {
	diags := lintCheck(t, AnalyzerBuiltinArity, `(my-custom-func a b c)`)
	assertNoDiags(t, diags)
}

func TestBuiltinArity_Negative_SetBang(t *testing.T) {
	diags := lintCheck(t, AnalyzerBuiltinArity, `(set! x 42)`)
	assertNoDiags(t, diags)
}

func TestBuiltinArity_Negative_Lambda(t *testing.T) {
	diags := lintCheck(t, AnalyzerBuiltinArity, `(lambda (x) (+ x 1))`)
	assertNoDiags(t, diags)
}

// --- builtin-arity: user-defined shadow ---

func TestBuiltinArity_Negative_ShadowedByDefun(t *testing.T) {
	// User redefines map with 2 args — should not flag calls with 2 args
	source := "(defun map (fn seq) (cons (fn (car seq)) ()))\n(map #^(* 2 %) '(1 2 3))"
	diags := lintCheck(t, AnalyzerBuiltinArity, source)
	assertNoDiags(t, diags)
}

func TestBuiltinArity_Negative_ShadowedByDefmacro(t *testing.T) {
	source := "(defmacro get (key) (list 'car key))\n(get x)"
	diags := lintCheck(t, AnalyzerBuiltinArity, source)
	assertNoDiags(t, diags)
}

func TestBuiltinArity_Negative_ShadowedByParam(t *testing.T) {
	// Parameter name "reverse" shadows the builtin — calls should not be flagged
	source := "(defun get-pos (entity-id get-entity-func reverse)\n  (reverse max-date))"
	diags := lintCheck(t, AnalyzerBuiltinArity, source)
	assertNoDiags(t, diags)
}

func TestBuiltinArity_Negative_ShadowedByLambdaParam(t *testing.T) {
	// Lambda parameter shadowing a builtin
	source := "(lambda (get) (get x))"
	diags := lintCheck(t, AnalyzerBuiltinArity, source)
	assertNoDiags(t, diags)
}

func TestBuiltinArity_Positive_NotShadowed(t *testing.T) {
	// A defun for a different name should not prevent checking map
	source := "(defun my-map (fn seq) ())\n(map fn seq)"
	diags := lintCheck(t, AnalyzerBuiltinArity, source)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "map requires at least 3")
}

// --- builtin-arity: formals list exclusion ---

func TestBuiltinArity_Negative_DefunFormals(t *testing.T) {
	// (expr) in defmacro formals is a parameter name, not a call
	source := `(defmacro delay (expr) expr)`
	diags := lintCheck(t, AnalyzerBuiltinArity, source)
	assertNoDiags(t, diags)
}

func TestBuiltinArity_Negative_LambdaFormals(t *testing.T) {
	// (not) in lambda formals is a parameter name, not a call
	source := `(lambda (not) not)`
	diags := lintCheck(t, AnalyzerBuiltinArity, source)
	assertNoDiags(t, diags)
}

func TestBuiltinArity_Positive_NotInFormals(t *testing.T) {
	// (car) in defun body IS a call and should be checked
	source := `(defun foo (x) (car))`
	diags := lintCheck(t, AnalyzerBuiltinArity, source)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "car requires at least 1")
}

// --- builtin-arity: thread-first/thread-last exclusion ---

func TestBuiltinArity_Negative_ThreadFirst(t *testing.T) {
	// (get "key") inside thread-first gets v inserted: (get v "key")
	source := `(thread-first v (get "key") (nth 0))`
	diags := lintCheck(t, AnalyzerBuiltinArity, source)
	assertNoDiags(t, diags)
}

func TestBuiltinArity_Negative_ThreadLast(t *testing.T) {
	source := `(thread-last v (get "key"))`
	diags := lintCheck(t, AnalyzerBuiltinArity, source)
	assertNoDiags(t, diags)
}

func TestBuiltinArity_Positive_ThreadFirstBadArity(t *testing.T) {
	// The initial value (first arg) is still checked normally
	source := `(thread-first (car) (get "key"))`
	diags := lintCheck(t, AnalyzerBuiltinArity, source)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "car requires at least 1")
}

// --- builtin-arity: deduplication with specific analyzers ---

func TestBuiltinArity_IfNotDuplicated(t *testing.T) {
	// `if` is checked by if-arity, should not also be in builtin-arity table
	_, ok := builtinArityTable["if"]
	assert.False(t, ok, "if should be removed from builtin arity table")
}

func TestBuiltinArity_CondNotDuplicated(t *testing.T) {
	// `cond` is checked by cond-structure, should not also be in builtin-arity table
	_, ok := builtinArityTable["cond"]
	assert.False(t, ok, "cond should be removed from builtin arity table")
}

// TestBuiltinArity_Negative_BindingForms pins that binding entries in
// let/let*/flet/labels/macrolet are not mistaken for calls.
//
// (let ((map (sorted-map))) ...) contains the s-expression (map (sorted-map)),
// whose head happens to name the builtin `map` (min arity 3). A naive walk
// reported "map requires at least 3 argument(s), got 1" at SeverityError, so
// `elps lint` exited 1 on correct code. The same applied to any local name
// colliding with a builtin — first, rest, get, nth, assoc, reverse, set, ...
func TestBuiltinArity_Negative_BindingForms(t *testing.T) {
	for _, tt := range []struct {
		name   string
		source string
	}{
		{"let value binding", `(let ((map (sorted-map 'a 1))) (get map 'a))`},
		{"let* value binding", `(let* ((nth 1) (m (+ nth 1))) m)`},
		{"flet function binding", `(flet ((rest (xs) (cdr xs))) (rest '(1 2 3)))`},
		{"labels function binding", `(labels ((first (xs) (car xs))) (first '(1 2 3)))`},
		{"macrolet binding", `(macrolet ((get (x) x)) 1)`},
		{"multiple bindings", `(let ((get 1) (assoc 2) (reverse 3)) (+ get assoc reverse))`},
	} {
		t.Run(tt.name, func(t *testing.T) {
			diags := lintCheck(t, AnalyzerBuiltinArity, tt.source)
			assertNoDiags(t, diags)
		})
	}
}

// TestAritySkipNodes_BindingEntries pins the node-level half of the fix
// directly. A binding entry is not a call, independently of whether the name
// it binds happens to be recorded as shadowing a builtin — the two mechanisms
// (skip the entry; treat the bound name as shadowed at call sites) overlap in
// practice, so this test isolates the first one.
func TestAritySkipNodes_BindingEntries(t *testing.T) {
	for _, tt := range []struct {
		name    string
		source  string
		formals bool // the binding also carries a formals list to skip
	}{
		{name: "let", source: `(let ((map (sorted-map))) map)`},
		{name: "let*", source: `(let* ((nth 1)) nth)`},
		{name: "flet", source: `(flet ((rest (xs) xs)) 1)`, formals: true},
		{name: "labels", source: `(labels ((first (xs) xs)) 1)`, formals: true},
		{name: "macrolet", source: `(macrolet ((get (x) x)) 1)`, formals: true},
	} {
		t.Run(tt.name, func(t *testing.T) {
			exprs := parseTestSource(t, tt.source)
			skip := aritySkipNodes(exprs)

			// exprs[0] is the binding form; Cells[1] is its binding list.
			binds := exprs[0].Cells[1]
			assert.True(t, skip[binds], "the binding list itself must be skipped")
			require.NotEmpty(t, binds.Cells)
			entry := binds.Cells[0]
			assert.True(t, skip[entry], "the binding entry must be skipped")
			if tt.formals {
				assert.True(t, skip[entry.Cells[1]], "the binding's formals list must be skipped")
			}
		})
	}
}

// TestBuiltinArity_Negative_LocallyShadowedCalls pins that a call to a
// locally bound function that shadows a builtin is not checked against the
// builtin's arity: (flet ((get (x) x)) (get 1)) calls the local one-argument
// `get`, not the two-argument builtin.
func TestBuiltinArity_Negative_LocallyShadowedCalls(t *testing.T) {
	for _, tt := range []struct {
		name   string
		source string
	}{
		{"flet", `(flet ((get (x) x)) (get 1))`},
		{"labels", `(labels ((get (x) x)) (get 1))`},
		{"flet formals shadow", `(flet ((f (nth) (+ nth 1))) (f 1))`},
	} {
		t.Run(tt.name, func(t *testing.T) {
			diags := lintCheck(t, AnalyzerBuiltinArity, tt.source)
			assertNoDiags(t, diags)
		})
	}
}

// TestBuiltinArity_Positive_StillCatchesRealErrors pins that the binding-form
// exemption did not turn the check off: a genuine arity error in a file with
// no shadowing binding is still reported.
func TestBuiltinArity_Positive_StillCatchesRealErrors(t *testing.T) {
	diags := lintCheck(t, AnalyzerBuiltinArity, `(let ((x 1)) (nth x))`)
	assertHasDiag(t, diags, "nth requires at least 2 argument(s)")

	diags = lintCheck(t, AnalyzerBuiltinArity, `(defun f () (get 1))`)
	assertHasDiag(t, diags, "get requires at least 2 argument(s)")
}

// TestBuiltinArity_ShadowingIsScopedToTheBindingForm pins that a local
// binding suppresses the check only inside the form that binds it.
//
// The first version of the binding-form fix collected bound names into a
// file-global set, so one unrelated (let ([map ...]) ...) anywhere in a file
// silently disabled builtin-arity for `map` across the whole file. That
// matters: builtin-arity is a SeverityError check that gates the build, and
// in substrate's shirocore corpus 8 of 20 files bind a name that collides
// with a builtin (`key`, `min`, `get`, `max`, `map`).
func TestBuiltinArity_ShadowingIsScopedToTheBindingForm(t *testing.T) {
	source := `(map 'list)
(defun unrelated ()
  (let ([map (sorted-map 'a 1)])
    (get map 'a)))`

	diags := lintCheck(t, AnalyzerBuiltinArity, source)
	assertHasDiag(t, diags, "map requires at least 3 argument(s)")
	assert.Len(t, diags, 1, "only the out-of-scope call should be reported")

	// The same shape with a local function binding.
	source = `(get 1)
(defun unrelated ()
  (flet ((get (x) x))
    (get 2)))`
	diags = lintCheck(t, AnalyzerBuiltinArity, source)
	assertHasDiag(t, diags, "get requires at least 2 argument(s)")
	assert.Len(t, diags, 1, "the in-scope shadowed call must not be reported")
}

// --- quote-call ---

func TestQuoteCall_Positive_UnquotedSet(t *testing.T) {
	diags := lintCheck(t, AnalyzerQuoteCall, `(set x 42)`)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "should be quoted")
	assert.NotEmpty(t, diags[0].Notes)
}

// TestQuoteCall_Negative_UnquotedDefconst pins that defconst is NOT flagged.
// defconst is a macro that quotes its own name argument — (defconst x 42)
// expands to (progn (set 'x 42) (export 'x) ()) — so the unquoted spelling is
// the correct one. quote-call used to flag every correct defconst, and its
// suggested fix, (defconst 'x 42), fails at runtime with
// "lisp:set: first argument is not a symbol: quote" (see
// TestDefconstQuotedNameIsARuntimeError in lisp).
func TestQuoteCall_Negative_UnquotedDefconst(t *testing.T) {
	diags := lintCheck(t, AnalyzerQuoteCall, `(defconst x 42 "doc")`)
	assertNoDiags(t, diags)
}

func TestQuoteCall_Negative_QuotedSet(t *testing.T) {
	diags := lintCheck(t, AnalyzerQuoteCall, `(set 'x 42)`)
	assertNoDiags(t, diags)
}

func TestQuoteCall_Negative_SetBang(t *testing.T) {
	// set! takes unquoted symbols by design
	diags := lintCheck(t, AnalyzerQuoteCall, `(set! x 42)`)
	assertNoDiags(t, diags)
}

func TestQuoteCall_Negative_DynamicName(t *testing.T) {
	// An s-expression as the name arg is intentional (dynamic binding)
	diags := lintCheck(t, AnalyzerQuoteCall, `(set (compute-name) 42)`)
	assertNoDiags(t, diags)
}

// --- cond-missing-else ---

func TestCondMissingElse_Positive_NoDefault(t *testing.T) {
	source := "(cond\n  ((= x 1) \"one\")\n  ((= x 2) \"two\"))"
	diags := lintCheck(t, AnalyzerCondMissingElse, source)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "no default")
	assert.NotEmpty(t, diags[0].Notes)
}

func TestCondMissingElse_Negative_HasElse(t *testing.T) {
	source := "(cond\n  ((= x 1) \"one\")\n  (else \"default\"))"
	diags := lintCheck(t, AnalyzerCondMissingElse, source)
	assertNoDiags(t, diags)
}

func TestCondMissingElse_Negative_HasTrue(t *testing.T) {
	source := "(cond\n  ((= x 1) \"one\")\n  (true \"default\"))"
	diags := lintCheck(t, AnalyzerCondMissingElse, source)
	assertNoDiags(t, diags)
}

func TestCondMissingElse_Negative_EmptyCond(t *testing.T) {
	diags := lintCheck(t, AnalyzerCondMissingElse, `(cond)`)
	assertNoDiags(t, diags)
}

func TestCondMissingElse_Negative_SingleElse(t *testing.T) {
	source := "(cond (else \"only\"))"
	diags := lintCheck(t, AnalyzerCondMissingElse, source)
	assertNoDiags(t, diags)
}

func TestCondMissingElse_Negative_KeywordElse(t *testing.T) {
	source := "(cond\n  ((= x 1) \"one\")\n  (:else \"default\"))"
	diags := lintCheck(t, AnalyzerCondMissingElse, source)
	assertNoDiags(t, diags)
}

func TestCondMissingElse_Negative_KeywordTrue(t *testing.T) {
	source := "(cond\n  ((= x 1) \"one\")\n  (:true \"default\"))"
	diags := lintCheck(t, AnalyzerCondMissingElse, source)
	assertNoDiags(t, diags)
}

func TestCondStructure_Negative_KeywordElseLast(t *testing.T) {
	source := "(cond\n  ((= x 1) \"one\")\n  (:else \"default\"))"
	diags := lintCheck(t, AnalyzerCondStructure, source)
	assertNoDiags(t, diags)
}

func TestCondStructure_Positive_MisplacedKeywordElse(t *testing.T) {
	source := "(cond\n  (:else \"default\")\n  ((= x 1) \"one\"))"
	diags := lintCheck(t, AnalyzerCondStructure, source)
	assert.Len(t, diags, 1)
	assert.Contains(t, diags[0].Message, "else clause must be last")
}

// --- rethrow-context ---

func TestRethrowContext_Positive_TopLevel(t *testing.T) {
	diags := lintCheck(t, AnalyzerRethrowContext, `(rethrow)`)
	assert.Len(t, diags, 1)
	assertDiagOnLine(t, diags, 1, "outside handler-bind")
}

func TestRethrowContext_Positive_InDefun(t *testing.T) {
	source := "(defun my-handler (c &rest args)\n  (rethrow))"
	diags := lintCheck(t, AnalyzerRethrowContext, source)
	assert.Len(t, diags, 1)
	assertDiagOnLine(t, diags, 2, "outside handler-bind")
}

func TestRethrowContext_Positive_InLet(t *testing.T) {
	source := "(let ((x 1))\n  (rethrow))"
	diags := lintCheck(t, AnalyzerRethrowContext, source)
	assert.Len(t, diags, 1)
	assertDiagOnLine(t, diags, 2, "outside handler-bind")
}

func TestRethrowContext_Negative_InHandlerBind(t *testing.T) {
	source := `(handler-bind ((condition (lambda (c &rest args) (rethrow)))) (error 'test "data"))`
	diags := lintCheck(t, AnalyzerRethrowContext, source)
	assertNoDiags(t, diags)
}

func TestRethrowContext_Negative_InNestedHandlerBind(t *testing.T) {
	source := `(handler-bind ((condition (lambda (c &rest args)
                 (handler-bind ((condition (lambda (c2 &rest a2)
                                  (rethrow))))
                   (rethrow)))))
  (error 'test "data"))`
	diags := lintCheck(t, AnalyzerRethrowContext, source)
	assertNoDiags(t, diags)
}

func TestRethrowContext_Negative_InHandlerBindBody(t *testing.T) {
	// The linter deliberately permits (rethrow) anywhere inside a
	// handler-bind form, including the body. At runtime, a body-level
	// rethrow would fail unless an outer handler-bind is actively handling
	// an error, but static analysis cannot determine that — so the linter
	// avoids false positives by treating the entire handler-bind form as
	// a valid context.
	source := `(handler-bind ((condition (lambda (c &rest args) "caught")))
  (progn (do-stuff) (rethrow)))`
	diags := lintCheck(t, AnalyzerRethrowContext, source)
	assertNoDiags(t, diags)
}

// error-stack, like rethrow, reads the error a handler-bind handler is
// handling and raises outside one.
func TestRethrowContext_ErrorStack(t *testing.T) {
	t.Run("top level", func(t *testing.T) {
		diags := lintCheck(t, AnalyzerRethrowContext, `(error-stack)`)
		require.Len(t, diags, 1)
		assertDiagOnLine(t, diags, 1, "error-stack used outside handler-bind")
		assert.Contains(t, diags[0].Notes[0], "error-stack can only be called")
	})
	t.Run("in defun", func(t *testing.T) {
		// A helper a handler calls: only known at run time, so not reported.
		assertNoDiags(t, lintCheck(t, AnalyzerRethrowContext,
			"(defun frames () (length (error-stack)))\n(defun on-err (c &rest _) (frames))\n(handler-bind ((condition on-err)) (error 'boom \"x\"))"))
		assertNoDiags(t, lintCheck(t, AnalyzerRethrowContext, "(set 'f (lambda () (error-stack)))"))
	})
	t.Run("rethrow in defun still reported", func(t *testing.T) {
		require.Len(t, lintCheck(t, AnalyzerRethrowContext, "(defun f () (rethrow))"), 1)
	})
	t.Run("in handler", func(t *testing.T) {
		diags := lintCheck(t, AnalyzerRethrowContext,
			`(handler-bind ((condition (lambda (c &rest _) (error-stack)))) (error 'boom "x"))`)
		assertNoDiags(t, diags)
	})
	t.Run("quoted", func(t *testing.T) {
		assertNoDiags(t, lintCheck(t, AnalyzerRethrowContext, `'(error-stack)`))
	})
	t.Run("rethrow message unchanged", func(t *testing.T) {
		diags := lintCheck(t, AnalyzerRethrowContext, `(rethrow)`)
		require.Len(t, diags, 1)
		assert.Equal(t, "rethrow used outside handler-bind", diags[0].Message)
	})
}

// error-message is checked as error-stack is (luthersystems/elps#831).
func TestRethrowContext_ErrorMessage(t *testing.T) {
	diags := lintCheck(t, AnalyzerRethrowContext, `(error-message)`)
	require.Len(t, diags, 1)
	assertDiagOnLine(t, diags, 1, "error-message used outside handler-bind")
	assertNoDiags(t, lintCheck(t, AnalyzerRethrowContext, "(defun msg () (error-message))"))
	assertNoDiags(t, lintCheck(t, AnalyzerRethrowContext,
		`(handler-bind ((condition (lambda (c &rest _) (rethrow :context (error-message))))) (error 'boom "x"))`))
	require.Len(t, lintCheck(t, AnalyzerRethrowContext, `(rethrow :context "x")`), 1)
}

func TestRethrowContext_Positive_HasNotes(t *testing.T) {
	diags := lintCheck(t, AnalyzerRethrowContext, `(rethrow)`)
	require.Len(t, diags, 1)
	assert.NotEmpty(t, diags[0].Notes)
	assert.Contains(t, diags[0].Notes[0], "handler-bind")
}

func TestRethrowContext_Nolint(t *testing.T) {
	source := "(rethrow) ; nolint:rethrow-context\n"
	diags := lintSource(t, source)
	assertNoDiags(t, diags)
}

// --- comparator-mutation ---

func TestComparatorMutation_Positive_InlineLambda(t *testing.T) {
	source := `(stable-sort (lambda (a b) (assoc! m 'k 1) (< a b)) xs)`
	diags := lintCheck(t, AnalyzerComparatorMutation, source)
	require.Len(t, diags, 1)
	assert.Equal(t,
		"stable-sort predicate mutates state: assoc! is called inside a comparator",
		diags[0].Message)
	assert.Equal(t, SeverityError, diags[0].Severity)
	assertDiagOnLine(t, diags, 1, "assoc!")
}

// TestComparatorMutation_Positive_EveryMutatingBuiltin walks the whole
// mutation vocabulary through the check, stable-sort included: it carries no
// `!` but sorts in place, so a comparator that sorts is as nondeterministic
// as one that assoc!s.
func TestComparatorMutation_Positive_EveryMutatingBuiltin(t *testing.T) {
	for _, tt := range []struct {
		name string
		call string
	}{
		{"assoc", "(assoc! m 'k 1)"},
		{"dissoc", "(dissoc! m 'k)"},
		{"append", "(append! acc a)"},
		{"append-bytes", "(append-bytes! buf a)"},
		{"set", "(set! seen true)"},
		{"stable-sort", "(stable-sort < inner)"},
	} {
		t.Run(tt.name, func(t *testing.T) {
			source := fmt.Sprintf("(stable-sort (lambda (a b) %s (< a b)) xs)", tt.call)
			diags := lintCheck(t, AnalyzerComparatorMutation, source)
			require.Len(t, diags, 1)
			assert.Contains(t, diags[0].Message,
				"stable-sort predicate mutates state:")
			assert.Equal(t, SeverityError, diags[0].Severity)
		})
	}
}

// TestComparatorMutation_Positive_InsertSorted pins the predicate position:
// insert-sorted takes it THIRD, after the type specifier and the list, so a
// check that assumed stable-sort's layout would read the list instead.
func TestComparatorMutation_Positive_InsertSorted(t *testing.T) {
	source := `(insert-sorted 'list xs (lambda (a b) (append! log a) (< a b)) item)`
	diags := lintCheck(t, AnalyzerComparatorMutation, source)
	require.Len(t, diags, 1)
	assert.Equal(t,
		"insert-sorted predicate mutates state: append! is called inside a comparator",
		diags[0].Message)
}

func TestComparatorMutation_Positive_NestedLambda(t *testing.T) {
	source := "(stable-sort\n" +
		"  (lambda (a b)\n" +
		"    (map 'list (lambda (x) (assoc! m x 1)) '(1 2))\n" +
		"    (< a b))\n" +
		"  xs)"
	diags := lintCheck(t, AnalyzerComparatorMutation, source)
	require.Len(t, diags, 1)
	assertDiagOnLine(t, diags, 3, "assoc! is called inside a comparator")
}

func TestComparatorMutation_Positive_SameFileDefun(t *testing.T) {
	source := "(defun bad-less (a b)\n" +
		"  (append! acc a)\n" +
		"  (< a b))\n" +
		"(stable-sort bad-less xs)"
	diags := lintCheck(t, AnalyzerComparatorMutation, source)
	require.Len(t, diags, 1)
	assertDiagOnLine(t, diags, 2, "append! is called inside a comparator")
}

func TestComparatorMutation_Positive_HasNotes(t *testing.T) {
	diags := lintCheck(t, AnalyzerComparatorMutation,
		`(stable-sort (lambda (a b) (assoc! m 'k 1)) xs)`)
	require.Len(t, diags, 1)
	require.NotEmpty(t, diags[0].Notes)
	assert.Contains(t, diags[0].Notes[0], "unspecified order")
	assert.Contains(t, diags[0].Notes[0], "list's own elements")
}

func TestComparatorMutation_Negative_PurePredicate(t *testing.T) {
	diags := lintCheck(t, AnalyzerComparatorMutation,
		`(stable-sort (lambda (a b) (< a b)) xs)`)
	assertNoDiags(t, diags)
}

func TestComparatorMutation_Negative_BuiltinPredicate(t *testing.T) {
	diags := lintCheck(t, AnalyzerComparatorMutation, `(stable-sort < xs)`)
	assertNoDiags(t, diags)
}

func TestComparatorMutation_Negative_LetWithoutMutation(t *testing.T) {
	source := `(stable-sort (lambda (a b) (let ([x a] [y b]) (< x y))) xs)`
	diags := lintCheck(t, AnalyzerComparatorMutation, source)
	assertNoDiags(t, diags)
}

// TestComparatorMutation_Negative_MutationOutsideComparator is the boundary
// the check has to hold: a mutating function in the same file is only a
// finding when the sort actually passes it as its predicate.
func TestComparatorMutation_Negative_MutationOutsideComparator(t *testing.T) {
	source := "(defun helper (m k)\n" +
		"  (assoc! m k 1))\n" +
		"(stable-sort (lambda (a b) (< a b)) xs)\n" +
		"(append! xs 4)"
	diags := lintCheck(t, AnalyzerComparatorMutation, source)
	assertNoDiags(t, diags)
}

// TestComparatorMutation_Negative_QuotedData checks a quoted subtree is
// skipped whole: '(assoc! a b) is a list of three symbols, not a call.
func TestComparatorMutation_Negative_QuotedData(t *testing.T) {
	source := `(stable-sort (lambda (a b) (nil? '(assoc! a b)) (< a b)) xs)`
	diags := lintCheck(t, AnalyzerComparatorMutation, source)
	assertNoDiags(t, diags)
}

// TestComparatorMutation_Negative_TwoHops documents the blind spot the Doc
// names: the symbol hop is one level deep, so a comparator whose mutation
// lives in a function it calls is not reported.
func TestComparatorMutation_Negative_TwoHops(t *testing.T) {
	source := "(defun inner (m) (assoc! m 'k 1))\n" +
		"(defun outer-less (a b) (inner m) (< a b))\n" +
		"(stable-sort outer-less xs)"
	diags := lintCheck(t, AnalyzerComparatorMutation, source)
	assertNoDiags(t, diags)
}

func TestComparatorMutation_Nolint(t *testing.T) {
	source := "(stable-sort (lambda (a b) (assoc! m 'k 1)) xs) ; nolint:comparator-mutation\n"
	diags := lintCheck(t, AnalyzerComparatorMutation, source)
	assertNoDiags(t, diags)
}

// --- iteration-mutation ---

func TestIterationMutation_Positive_MutatesCollection(t *testing.T) {
	source := `(map 'list (lambda (x) (append! xs x)) xs)`
	diags := lintCheck(t, AnalyzerIterationMutation, source)
	require.Len(t, diags, 1)
	assert.Equal(t, "append! mutates xs while map iterates over it", diags[0].Message)
	assert.Equal(t, SeverityWarning, diags[0].Severity)
	assertDiagOnLine(t, diags, 1, "append!")
}

func TestIterationMutation_Positive_MutatesElement(t *testing.T) {
	source := `(map 'list (lambda (x) (assoc! x 'seen true)) xs)`
	diags := lintCheck(t, AnalyzerIterationMutation, source)
	require.Len(t, diags, 1)
	assert.Equal(t, "assoc! mutates the element x of map", diags[0].Message)
	assert.Equal(t, SeverityWarning, diags[0].Severity)
}

// TestIterationMutation_Positive_EveryForm pins the argument layout of each
// covered builtin: the callback comes first in foldl, foldr, all? and any?,
// and second in map, select and reject, so a single assumed position would
// silently check the wrong cell for half of them.
func TestIterationMutation_Positive_EveryForm(t *testing.T) {
	for _, tt := range []struct {
		name   string
		source string
		want   string
	}{
		{
			name:   "map",
			source: `(map 'list (lambda (x) (append! xs x)) xs)`,
			want:   "append! mutates xs while map iterates over it",
		},
		{
			name:   "select",
			source: `(select 'list (lambda (x) (dissoc! xs 'k)) xs)`,
			want:   "dissoc! mutates xs while select iterates over it",
		},
		{
			name:   "reject",
			source: `(reject 'list (lambda (x) (dissoc! x 'k)) xs)`,
			want:   "dissoc! mutates the element x of reject",
		},
		{
			name:   "foldl",
			source: `(foldl (lambda (acc x) (append! xs x)) (list) xs)`,
			want:   "append! mutates xs while foldl iterates over it",
		},
		{
			name:   "foldr",
			source: `(foldr (lambda (x acc) (append! xs x)) (list) xs)`,
			want:   "append! mutates xs while foldr iterates over it",
		},
		{
			name:   "all?",
			source: `(all? (lambda (x) (append! xs x)) xs)`,
			want:   "append! mutates xs while all? iterates over it",
		},
		{
			name:   "any?",
			source: `(any? (lambda (x) (append-bytes! xs x)) xs)`,
			want:   "append-bytes! mutates xs while any? iterates over it",
		},
		{
			// stable-sort mutates its SECOND argument, not its first --
			// the first is the comparator.
			name:   "stable-sort-as-mutator",
			source: `(map 'list (lambda (x) (stable-sort < xs)) xs)`,
			want:   "stable-sort mutates xs while map iterates over it",
		},
	} {
		t.Run(tt.name, func(t *testing.T) {
			diags := lintCheck(t, AnalyzerIterationMutation, tt.source)
			require.Len(t, diags, 1)
			assert.Equal(t, tt.want, diags[0].Message)
		})
	}
}

func TestIterationMutation_Positive_NestedLambda(t *testing.T) {
	source := "(map 'list\n" +
		"  (lambda (x)\n" +
		"    (map 'list (lambda (y) (append! xs y)) '(1 2)))\n" +
		"  xs)"
	diags := lintCheck(t, AnalyzerIterationMutation, source)
	require.Len(t, diags, 1)
	assertDiagOnLine(t, diags, 3, "append! mutates xs while map iterates over it")
}

func TestIterationMutation_Positive_SameFileDefun(t *testing.T) {
	source := "(defun visit (x)\n" +
		"  (assoc! x 'seen true))\n" +
		"(map 'list visit xs)"
	diags := lintCheck(t, AnalyzerIterationMutation, source)
	require.Len(t, diags, 1)
	assertDiagOnLine(t, diags, 2, "assoc! mutates the element x of map")
}

func TestIterationMutation_Positive_HasNotes(t *testing.T) {
	diags := lintCheck(t, AnalyzerIterationMutation,
		`(map 'list (lambda (x) (append! xs x)) xs)`)
	require.Len(t, diags, 1)
	require.NotEmpty(t, diags[0].Notes)
	assert.Contains(t, diags[0].Notes[0], "copy")
	assert.Contains(t, diags[0].Notes[0], "new collection")
}

// TestIterationMutation_Negative_AccumulatorIdiom is the shape the check
// exists to leave alone: the fold's accumulator is threaded by the fold
// itself, so mutating it is correct code and is not a collection write.
func TestIterationMutation_Negative_AccumulatorIdiom(t *testing.T) {
	source := `(foldl (lambda (acc x) (assoc! acc x 1)) (sorted-map) xs)`
	diags := lintCheck(t, AnalyzerIterationMutation, source)
	assertNoDiags(t, diags)
}

// TestIterationMutation_Negative_SetRebindsNotMutates keeps set! off this
// check's list. It rebinds a NAME rather than writing through the value the
// name held: (set! x 1) gives the callback's own parameter a new value and
// leaves the element alone, and (set! xs ...) rebinds the caller's variable
// while the builtin goes on walking the sequence it was already handed.
// Neither changes anything underneath the traversal.
//
// comparator-mutation still reports set!, because there any side effect is a
// finding whatever it writes to.
func TestIterationMutation_Negative_SetRebindsNotMutates(t *testing.T) {
	t.Run("element", func(t *testing.T) {
		diags := lintCheck(t, AnalyzerIterationMutation,
			`(map 'list (lambda (x) (set! x 1)) xs)`)
		assertNoDiags(t, diags)
	})
	t.Run("collection", func(t *testing.T) {
		diags := lintCheck(t, AnalyzerIterationMutation,
			`(map 'list (lambda (x) (set! xs ())) xs)`)
		assertNoDiags(t, diags)
	})
	t.Run("comparator-check-still-reports-it", func(t *testing.T) {
		diags := lintCheck(t, AnalyzerComparatorMutation,
			`(stable-sort (lambda (a b) (set! seen true) (< a b)) xs)`)
		require.Len(t, diags, 1)
		assert.Equal(t,
			"stable-sort predicate mutates state: set! is called inside a comparator",
			diags[0].Message)
	})
}

func TestIterationMutation_Negative_UnrelatedSymbol(t *testing.T) {
	source := `(map 'list (lambda (x) (assoc! out x 1)) xs)`
	diags := lintCheck(t, AnalyzerIterationMutation, source)
	assertNoDiags(t, diags)
}

func TestIterationMutation_Negative_PureCallback(t *testing.T) {
	source := `(map 'list (lambda (x) (+ x 1)) xs)`
	diags := lintCheck(t, AnalyzerIterationMutation, source)
	assertNoDiags(t, diags)
}

func TestIterationMutation_Negative_LetWithoutMutation(t *testing.T) {
	source := `(map 'list (lambda (x) (let ([y x]) (+ y 1))) xs)`
	diags := lintCheck(t, AnalyzerIterationMutation, source)
	assertNoDiags(t, diags)
}

// TestIterationMutation_Negative_MutationOutsideCallback keeps the check
// inside the callback body: the same file mutating the same collection before
// or after the traversal is ordinary code.
func TestIterationMutation_Negative_MutationOutsideCallback(t *testing.T) {
	source := "(map 'list (lambda (x) (+ x 1)) xs)\n" +
		"(append! xs 4)\n" +
		"(assoc! m 'k 1)"
	diags := lintCheck(t, AnalyzerIterationMutation, source)
	assertNoDiags(t, diags)
}

// TestIterationMutation_Negative_QuotedData checks a quoted subtree is
// skipped whole: '(assoc! xs k) is data, not a call.
func TestIterationMutation_Negative_QuotedData(t *testing.T) {
	source := `(map 'list (lambda (x) (nil? '(assoc! xs x))) xs)`
	diags := lintCheck(t, AnalyzerIterationMutation, source)
	assertNoDiags(t, diags)
}

// TestIterationMutation_Negative_CollectionNotASymbol documents the blind
// spot the Doc names: a collection built inline has no name to match against.
func TestIterationMutation_Negative_CollectionNotASymbol(t *testing.T) {
	source := `(map 'list (lambda (x) (append! xs x)) (list 1 2))`
	diags := lintCheck(t, AnalyzerIterationMutation, source)
	assertNoDiags(t, diags)
}

// TestIterationMutation_ShadowedParameterIsStillReported documents the other
// blind spot: the walk keeps no scope of its own, so a parameter rebound by
// an inner let is still treated as the element.
func TestIterationMutation_ShadowedParameterIsStillReported(t *testing.T) {
	source := `(map 'list (lambda (x) (let ([x m]) (assoc! x 'k 1))) xs)`
	diags := lintCheck(t, AnalyzerIterationMutation, source)
	require.Len(t, diags, 1)
	assert.Equal(t, "assoc! mutates the element x of map", diags[0].Message)
}

func TestIterationMutation_Nolint(t *testing.T) {
	source := "(map 'list (lambda (x) (append! xs x)) xs) ; nolint:iteration-mutation\n"
	diags := lintCheck(t, AnalyzerIterationMutation, source)
	assertNoDiags(t, diags)
}

// --- mutation checks: qualified lisp: spellings ---

// TestMutationChecks_QualifiedSpellings pins the HAZARD side of both checks
// against the package-qualified spelling of every operator they match on.
//
// `lisp:` is the only package that exports these -- stable-sort,
// insert-sorted, map, foldl, assoc!, append! and set! come from
// lisp.DefaultBuiltins, lambda and defun from the special operators -- and the
// interpreter resolves the qualified symbol to exactly the same function.
// Each source below runs and mutates; a check matching only the bare name
// saw none of them.
func TestMutationChecks_QualifiedSpellings(t *testing.T) {
	for _, tt := range []struct {
		name     string
		source   string
		analyzer *Analyzer
		want     []string
	}{
		{
			name:     "qualified sort form",
			source:   `(lisp:stable-sort (lambda (a b) (assoc! a "k" 1) (< a b)) xs)`,
			analyzer: AnalyzerComparatorMutation,
			want:     []string{"stable-sort predicate mutates state: assoc! is called inside a comparator"},
		},
		{
			name:     "qualified lambda",
			source:   `(stable-sort (lisp:lambda (a b) (assoc! a "k" 1) (< a b)) xs)`,
			analyzer: AnalyzerComparatorMutation,
			want:     []string{"stable-sort predicate mutates state: assoc! is called inside a comparator"},
		},
		{
			name:     "qualified mutator",
			source:   `(stable-sort (lambda (a b) (lisp:assoc! a "k" 1) (< a b)) xs)`,
			analyzer: AnalyzerComparatorMutation,
			want:     []string{"stable-sort predicate mutates state: assoc! is called inside a comparator"},
		},
		{
			// Every layer qualified at once: the sort form, the predicate
			// spelling and the mutator.
			name:     "qualified throughout",
			source:   `(lisp:stable-sort (lisp:lambda (a b) (lisp:assoc! a "k" 1) (< a b)) xs)`,
			analyzer: AnalyzerComparatorMutation,
			want:     []string{"stable-sort predicate mutates state: assoc! is called inside a comparator"},
		},
		{
			name:     "qualified insert-sorted",
			source:   `(lisp:insert-sorted 'list xs (lambda (a b) (append! log a) (< a b)) item)`,
			analyzer: AnalyzerComparatorMutation,
			want:     []string{"insert-sorted predicate mutates state: append! is called inside a comparator"},
		},
		{
			name: "qualified defun resolves as a predicate",
			source: "(lisp:defun bad-less (a b)\n" +
				"  (lisp:append! acc a)\n" +
				"  (< a b))\n" +
				"(lisp:stable-sort bad-less xs)",
			analyzer: AnalyzerComparatorMutation,
			want:     []string{"stable-sort predicate mutates state: append! is called inside a comparator"},
		},
		{
			// set! is on the comparator check's list, qualified or not.
			name:     "qualified set! in a comparator",
			source:   `(stable-sort (lambda (a b) (lisp:set! seen true) (< a b)) xs)`,
			analyzer: AnalyzerComparatorMutation,
			want:     []string{"stable-sort predicate mutates state: set! is called inside a comparator"},
		},
		{
			name:     "qualified iteration form",
			source:   `(lisp:map 'list (lambda (x) (assoc! x "k" 1) x) xs)`,
			analyzer: AnalyzerIterationMutation,
			want:     []string{`assoc! mutates the element x of map`},
		},
		{
			name:     "qualified iteration collection write",
			source:   `(lisp:map 'list (lisp:lambda (x) (lisp:append! xs x)) xs)`,
			analyzer: AnalyzerIterationMutation,
			want:     []string{"append! mutates xs while map iterates over it"},
		},
		{
			name:     "qualified foldl element write",
			source:   `(lisp:foldl (lambda (acc x) (assoc! x "k" 1)) (sorted-map) xs)`,
			analyzer: AnalyzerIterationMutation,
			want:     []string{"assoc! mutates the element x of foldl"},
		},
		{
			// The accumulator exemption survives the qualified spelling:
			// the fold threads this value, so writing it is correct code.
			name:     "qualified foldl accumulator idiom stays clean",
			source:   `(lisp:foldl (lambda (acc x) (lisp:assoc! acc x 1)) (sorted-map) xs)`,
			analyzer: AnalyzerIterationMutation,
		},
		{
			// set! stays OFF the iteration list whichever way it is spelled:
			// it rebinds the parameter, it does not write through the element.
			name:     "qualified set! on an element is exempt",
			source:   `(map 'list (lambda (x) (lisp:set! x 1)) xs)`,
			analyzer: AnalyzerIterationMutation,
		},
		{
			name:     "qualified set! on the collection is exempt",
			source:   `(lisp:map 'list (lambda (x) (lisp:set! xs ())) xs)`,
			analyzer: AnalyzerIterationMutation,
		},
		{
			name: "qualified defun resolves as an iteration callback",
			source: "(lisp:defun visit (x)\n" +
				"  (lisp:assoc! x \"k\" 1))\n" +
				"(lisp:map 'list visit xs)",
			analyzer: AnalyzerIterationMutation,
			want:     []string{"assoc! mutates the element x of map"},
		},
	} {
		t.Run(tt.name, func(t *testing.T) {
			diags := lintCheck(t, tt.analyzer, tt.source)
			require.Len(t, diags, len(tt.want))
			for _, want := range tt.want {
				assertHasDiag(t, diags, want)
			}
		})
	}
}

// TestMutationChecks_QualifiedNamesReportCanonically pins the wording: the
// message names the canonical operator whichever spelling the source used, so
// the two spellings of one hazard read as one finding rather than two.
func TestMutationChecks_QualifiedNamesReportCanonically(t *testing.T) {
	diags := lintCheck(t, AnalyzerComparatorMutation,
		`(lisp:stable-sort (lisp:lambda (a b) (lisp:assoc! a "k" 1)) xs)`)
	require.Len(t, diags, 1)
	assert.Equal(t,
		"stable-sort predicate mutates state: assoc! is called inside a comparator",
		diags[0].Message)
	assert.NotContains(t, diags[0].Message, "lisp:")
}

// TestMutationChecks_OtherPackageQualifierIsNotStripped keeps the helper to
// the one package that exports these operators. A `foo:map` is somebody
// else's function and its callback is not this check's business.
func TestMutationChecks_OtherPackageQualifierIsNotStripped(t *testing.T) {
	assertNoDiags(t, lintCheck(t, AnalyzerIterationMutation,
		`(foo:map 'list (lambda (x) (assoc! x "k" 1)) xs)`))
	assertNoDiags(t, lintCheck(t, AnalyzerComparatorMutation,
		`(stable-sort (lambda (a b) (foo:assoc! a "k" 1) (< a b)) xs)`))
}

// --- mutation checks: duplicated defuns ---

// TestMutationChecks_DuplicateDefunLastWins pins callback resolution to the
// definition the interpreter actually runs.
//
// ELPS `defun` overwrites: a second definition of a name replaces the first,
// and every later call reaches the second body. Verified with the built
// binary on a two-defun file whose bodies print which one ran -- only
// "SECOND body ran" appears. Indexing the FIRST definition therefore made a
// clean-first/dirty-second duplicate a silent false negative, and a
// dirty-first/clean-second duplicate a false positive against a body no call
// reaches.
func TestMutationChecks_DuplicateDefunLastWins(t *testing.T) {
	for _, tt := range []struct {
		name     string
		source   string
		analyzer *Analyzer
		line     int
		want     string
	}{
		{
			name: "comparator dirty definition second is reported",
			source: "(defun dup (a b) (< a b))\n" +
				"(defun dup (a b) (assoc! a \"second\" 1) (< a b))\n" +
				"(stable-sort dup xs)",
			analyzer: AnalyzerComparatorMutation,
			line:     2,
			want:     "assoc! is called inside a comparator",
		},
		{
			name: "comparator dirty definition first is not",
			source: "(defun dup (a b) (assoc! a \"first\" 1) (< a b))\n" +
				"(defun dup (a b) (< a b))\n" +
				"(stable-sort dup xs)",
			analyzer: AnalyzerComparatorMutation,
		},
		{
			name: "iteration dirty definition second is reported",
			source: "(defun visit (x) x)\n" +
				"(defun visit (x) (assoc! x \"second\" 1))\n" +
				"(map 'list visit xs)",
			analyzer: AnalyzerIterationMutation,
			line:     2,
			want:     "assoc! mutates the element x of map",
		},
		{
			name: "iteration dirty definition first is not",
			source: "(defun visit (x) (assoc! x \"first\" 1))\n" +
				"(defun visit (x) x)\n" +
				"(map 'list visit xs)",
			analyzer: AnalyzerIterationMutation,
		},
		{
			// Three definitions: only the last one is live, whichever of the
			// earlier two mutates.
			name: "the last of three definitions wins",
			source: "(defun dup (a b) (assoc! a \"first\" 1) (< a b))\n" +
				"(defun dup (a b) (append! log a) (< a b))\n" +
				"(defun dup (a b) (dissoc! a \"third\") (< a b))\n" +
				"(stable-sort dup xs)",
			analyzer: AnalyzerComparatorMutation,
			line:     3,
			want:     "dissoc! is called inside a comparator",
		},
	} {
		t.Run(tt.name, func(t *testing.T) {
			diags := lintCheck(t, tt.analyzer, tt.source)
			if tt.want == "" {
				assertNoDiags(t, diags)
				return
			}
			require.Len(t, diags, 1)
			assertDiagOnLine(t, diags, tt.line, tt.want)
		})
	}
}

// TestMutationChecks_DuplicateDefunStillDedupes keeps the memo intact: one
// live definition referenced by many forms is still scanned once and reported
// once per distinct finding, not once per reference.
func TestMutationChecks_DuplicateDefunStillDedupes(t *testing.T) {
	source := "(defun cb (x) x)\n" +
		"(defun cb (x) (assoc! x \"k\" 1))\n" +
		"(map 'list cb xs)\n" +
		"(select 'list cb xs)\n" +
		"(map 'list cb xs)"
	diags := lintCheck(t, AnalyzerIterationMutation, source)
	require.Len(t, diags, 2)
	assertHasDiag(t, diags, "assoc! mutates the element x of map")
	assertHasDiag(t, diags, "assoc! mutates the element x of select")
}

// --- mutation checks: fan-out and rescanning ---

// diagCount is len, named so a count assertion reads as a count rather than
// as assert.Len -- which prints every diagnostic in the slice when it fails,
// and these fixtures fail with thousands of them.
func diagCount(diags []Diagnostic) int { return len(diags) }

// mutationFanoutSource builds the shape that made the two mutation checks
// quadratic: ONE defun carrying mutations mutation sites, named as the
// callback of refs separate higher-order forms.
//
// The defun's body is scanned once per reference on a naive implementation,
// and every mutation in it is reported again at the same source location, so
// the diagnostic count is refs*mutations rather than mutations. A 24.7 KB
// file of this shape measured ~360,000 diagnostics and ~713 MB of allocation
// before the memo and the dedup landed.
func mutationFanoutSource(refs, mutations int, head string) string {
	var b strings.Builder
	if head == "stable-sort" {
		b.WriteString("(defun cb (a b)\n")
	} else {
		b.WriteString("(defun cb (x)\n")
	}
	for i := range mutations {
		if head == "stable-sort" {
			fmt.Fprintf(&b, "  (assoc! m 'k%d %d)\n", i, i)
		} else {
			fmt.Fprintf(&b, "  (append! x %d)\n", i)
		}
	}
	if head == "stable-sort" {
		b.WriteString("  (< a b))\n")
	} else {
		b.WriteString("  x)\n")
	}
	for range refs {
		if head == "stable-sort" {
			b.WriteString("(stable-sort cb xs)\n")
		} else {
			b.WriteString("(map 'list cb xs)\n")
		}
	}
	return b.String()
}

// mutationNestSource builds depth callback bodies nested one inside the next,
// each level a traversal over the value the level above handed it and each
// body mutating one thing. A naive walk rescans an inner body once per
// enclosing form, so the work -- and, for comparator-mutation, the diagnostic
// count -- grows with the square of the depth.
func mutationNestSource(depth int, head string) string {
	var b strings.Builder
	indent := func(n int) { b.WriteString(strings.Repeat("  ", n)) }
	for i := 1; i <= depth; i++ {
		indent(i - 1)
		if head == "stable-sort" {
			fmt.Fprintf(&b, "(stable-sort (lambda (a%d b%d)\n", i, i)
			indent(i)
			fmt.Fprintf(&b, "(assoc! m 'k%d %d)\n", i, i)
		} else {
			fmt.Fprintf(&b, "(map 'list (lambda (x%d)\n", i)
			indent(i)
			fmt.Fprintf(&b, "(append! x%d %d)\n", i, i)
		}
	}
	for i := depth; i >= 1; i-- {
		indent(i - 1)
		if head == "stable-sort" {
			fmt.Fprintf(&b, "(< a%d b%d))", i, i)
		} else {
			fmt.Fprintf(&b, "x%d)", i)
		}
		if i == 1 {
			b.WriteString(" xs)\n")
		} else if head == "stable-sort" {
			fmt.Fprintf(&b, " ys%d)\n", i)
		} else {
			fmt.Fprintf(&b, " x%d)\n", i-1)
		}
	}
	return b.String()
}

// TestComparatorMutation_FanoutReportsEachSiteOnce is the regression test for
// the diagnostic explosion: 300 references to one 20-mutation predicate must
// yield 20 diagnostics, not 6000.
func TestComparatorMutation_FanoutReportsEachSiteOnce(t *testing.T) {
	source := mutationFanoutSource(300, 20, "stable-sort")
	diags := lintCheck(t, AnalyzerComparatorMutation, source)
	// Counted into a variable rather than asserted with assert.Len: a failing
	// Len prints all 6000 diagnostics, which is 70 KB of test output.
	assert.Equal(t, 20, diagCount(diags))
}

// TestIterationMutation_FanoutReportsEachSiteOnce is the same shape for the
// iteration check.
func TestIterationMutation_FanoutReportsEachSiteOnce(t *testing.T) {
	source := mutationFanoutSource(300, 20, "map")
	diags := lintCheck(t, AnalyzerIterationMutation, source)
	assert.Equal(t, 20, diagCount(diags))
}

// TestComparatorMutation_NestedCallbacksScannedOnce pins the nesting half:
// five comparators nested one inside the next, each mutating once. An inner
// body runs when the outer comparator runs, so every level really is a
// finding for every sort enclosing it -- but always at the SAME source
// location with the same message, so the whole truth is nine diagnostics:
// the five assoc! calls, plus the four nested stable-sort calls, which are
// themselves mutating builtins sitting inside a comparator. A naive walk
// rescans each inner body once per enclosing sort and reports 25.
func TestComparatorMutation_NestedCallbacksScannedOnce(t *testing.T) {
	source := mutationNestSource(5, "stable-sort")
	diags := lintCheck(t, AnalyzerComparatorMutation, source)
	require.Equal(t, 9, diagCount(diags))
	for i := 1; i <= 5; i++ {
		assertDiagOnLine(t, diags, 2*i, "assoc! is called inside a comparator")
	}
	for i := 2; i <= 5; i++ {
		assertDiagOnLine(t, diags, 2*i-1, "stable-sort is called inside a comparator")
	}
}

// TestIterationMutation_NestedCallbacksScannedOnce is the iteration form of
// the same fixture: each level maps over the element the level above handed
// it and mutates its own element, so each level is exactly one finding.
func TestIterationMutation_NestedCallbacksScannedOnce(t *testing.T) {
	source := mutationNestSource(5, "map")
	diags := lintCheck(t, AnalyzerIterationMutation, source)
	require.Equal(t, 5, diagCount(diags))
	for i := 1; i <= 5; i++ {
		assertDiagOnLine(t, diags, 2*i,
			fmt.Sprintf("append! mutates the element x%d of map", i))
	}
}

// TestComparatorMutation_SameDefunTwoForms keeps the dedup from swallowing a
// real second finding: one predicate used by both sorting forms names each
// form in its own message, so the two are distinct diagnostics at the same
// position rather than one.
func TestComparatorMutation_SameDefunTwoForms(t *testing.T) {
	source := "(defun cb (a b) (assoc! m 'k 1) (< a b))\n" +
		"(stable-sort cb xs)\n" +
		"(insert-sorted 'list ys cb z)"
	diags := lintCheck(t, AnalyzerComparatorMutation, source)
	require.Len(t, diags, 2)
	assertHasDiag(t, diags, "stable-sort predicate mutates state")
	assertHasDiag(t, diags, "insert-sorted predicate mutates state")
}

// TestMutationChecks_FanoutAllocationBound is the guard against a silent
// return to quadratic behaviour. The bound is deliberately generous -- it is
// there to catch an order-of-magnitude regression, not to pin an allocation
// count. Before the memo and dedup this fixture allocated well over a
// million times.
func TestMutationChecks_FanoutAllocationBound(t *testing.T) {
	for _, tt := range []struct {
		analyzer *Analyzer
		head     string
	}{
		{AnalyzerComparatorMutation, "stable-sort"},
		{AnalyzerIterationMutation, "map"},
	} {
		t.Run(tt.analyzer.Name, func(t *testing.T) {
			source := []byte(mutationFanoutSource(300, 400, tt.head))
			l := &Linter{Analyzers: []*Analyzer{tt.analyzer}}
			allocs := testing.AllocsPerRun(1, func() {
				if _, err := l.LintFile(source, "test.lisp"); err != nil {
					t.Fatal(err)
				}
			})
			t.Logf("%s: %.0f allocations", tt.analyzer.Name, allocs)
			assert.Less(t, allocs, 200000.0)
		})
	}
}

// --- mutation checks: quoting ---

// TestComparatorMutation_Negative_ExplicitQuoteForm covers the spelling the
// reader's quote flag does not: (quote (assoc! ...)) is the same data as
// '(assoc! ...), but the flag sits on nothing, so the list has to be
// recognised by its head.
func TestComparatorMutation_Negative_ExplicitQuoteForm(t *testing.T) {
	source := `(stable-sort (lambda (a b) (quote (assoc! a 1 2)) (< a b)) xs)`
	diags := lintCheck(t, AnalyzerComparatorMutation, source)
	assertNoDiags(t, diags)
}

func TestIterationMutation_Negative_ExplicitQuoteForm(t *testing.T) {
	source := `(map 'list (lambda (x) (quote (append! xs x))) xs)`
	diags := lintCheck(t, AnalyzerIterationMutation, source)
	assertNoDiags(t, diags)
}

// TestComparatorMutation_Negative_FormInsideQuotedData is the other half:
// the sort form itself is data. Both spellings are checked, because only the
// second one used to reach the check -- the reader's flag lands on the outer
// list of '(stable-sort ...), while a (quote (stable-sort ...)) form leaves
// its operand unflagged.
func TestComparatorMutation_Negative_FormInsideQuotedData(t *testing.T) {
	t.Run("reader quote", func(t *testing.T) {
		source := `'(stable-sort (lambda (a b) (assoc! a 1 2)) xs)`
		assertNoDiags(t, lintCheck(t, AnalyzerComparatorMutation, source))
	})
	t.Run("quote form", func(t *testing.T) {
		source := `(quote (stable-sort (lambda (a b) (assoc! a 1 2)) xs))`
		assertNoDiags(t, lintCheck(t, AnalyzerComparatorMutation, source))
	})
}

func TestIterationMutation_Negative_FormInsideQuotedData(t *testing.T) {
	t.Run("reader quote", func(t *testing.T) {
		source := `'(map 'list (lambda (x) (append! xs x)) xs)`
		assertNoDiags(t, lintCheck(t, AnalyzerIterationMutation, source))
	})
	t.Run("quote form", func(t *testing.T) {
		source := `(quote (map 'list (lambda (x) (append! xs x)) xs))`
		assertNoDiags(t, lintCheck(t, AnalyzerIterationMutation, source))
	})
}

// TestMutationChecks_DefunInsideQuotedDataIsNotACallback keeps the callback
// index off data: a defun spelled inside a quote never runs, so a symbol
// naming it resolves to nothing and the sort is clean.
func TestMutationChecks_DefunInsideQuotedDataIsNotACallback(t *testing.T) {
	source := "(quote (defun cb (a b) (assoc! a 1 2)))\n" +
		"(stable-sort cb xs)\n" +
		"(map 'list cb xs)"
	assertNoDiags(t, lintCheck(t, AnalyzerComparatorMutation, source))
	assertNoDiags(t, lintCheck(t, AnalyzerIterationMutation, source))
}

// TestComparatorMutation_Negative_QuasiquoteTemplate treats a quasiquote
// template as the data it is: the mutation is spelled into a list the macro
// returns, and whether it ever runs is the expansion site's business.
func TestComparatorMutation_Negative_QuasiquoteTemplate(t *testing.T) {
	source := `(stable-sort (lambda (a b) (quasiquote ((assoc! a 1 2))) (< a b)) xs)`
	diags := lintCheck(t, AnalyzerComparatorMutation, source)
	assertNoDiags(t, diags)
}

func TestIterationMutation_Negative_QuasiquoteTemplate(t *testing.T) {
	source := `(map 'list (lambda (x) (quasiquote ((append! xs x)))) xs)`
	diags := lintCheck(t, AnalyzerIterationMutation, source)
	assertNoDiags(t, diags)
}

// TestComparatorMutation_Positive_QuasiquoteUnquote is the exception that
// keeps the template rule honest: an unquote subtree is evaluated where it
// stands, so a mutation inside one runs every time the comparator does.
func TestComparatorMutation_Positive_QuasiquoteUnquote(t *testing.T) {
	source := `(stable-sort (lambda (a b) (quasiquote ((unquote (assoc! a 1 2)))) (< a b)) xs)`
	diags := lintCheck(t, AnalyzerComparatorMutation, source)
	require.Len(t, diags, 1)
	assertHasDiag(t, diags, "assoc! is called inside a comparator")
}

func TestIterationMutation_Positive_QuasiquoteUnquote(t *testing.T) {
	source := `(map 'list (lambda (x) (quasiquote ((unquote-splicing (append! xs x))))) xs)`
	diags := lintCheck(t, AnalyzerIterationMutation, source)
	require.Len(t, diags, 1)
	assertHasDiag(t, diags, "append! mutates xs while map iterates over it")
}

// TestComparatorMutation_Positive_UnquotedFormInTemplate is the same rule
// applied to the OUTER traversal rather than to a callback body: the sort
// form itself sits in an unquote, so it is a call the macro definition makes,
// not a shape the macro emits.
func TestComparatorMutation_Positive_UnquotedFormInTemplate(t *testing.T) {
	source := "(defmacro m ()\n" +
		"  (quasiquote (list (unquote (stable-sort (lambda (a b) (assoc! a 1 2)) xs)))))"
	diags := lintCheck(t, AnalyzerComparatorMutation, source)
	require.Len(t, diags, 1)
	assertDiagOnLine(t, diags, 2, "assoc! is called inside a comparator")
}

// ELPS evaluates unquote even under a nested quasiquote. Unlike some Lisps,
// nesting quasiquotes does not add a barrier to unquote evaluation.
func TestComparatorMutation_Positive_NestedQuasiquote(t *testing.T) {
	source := `(stable-sort (lambda (a b) (quasiquote (quasiquote ((unquote (assoc! a 1 2))))) (< a b)) xs)`
	diags := lintCheck(t, AnalyzerComparatorMutation, source)
	require.Len(t, diags, 1)
	assertHasDiag(t, diags, "assoc! is called inside a comparator")
}

// --- unnecessary-progn ---

func TestUnnecessaryProgn_Positive_Lambda(t *testing.T) {
	source := `(lambda (x) (progn (print x) (+ x 1)))`
	diags := lintCheck(t, AnalyzerUnnecessaryProgn, source)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "progn is unnecessary in lambda body")
}

func TestUnnecessaryProgn_Positive_Defun(t *testing.T) {
	source := `(defun foo (x) (progn (print x) (+ x 1)))`
	diags := lintCheck(t, AnalyzerUnnecessaryProgn, source)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "progn is unnecessary in defun body")
}

func TestUnnecessaryProgn_Positive_Let(t *testing.T) {
	source := `(let ((x 1)) (progn (print x) x))`
	diags := lintCheck(t, AnalyzerUnnecessaryProgn, source)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "progn is unnecessary in let body")
}

func TestUnnecessaryProgn_Positive_LetStar(t *testing.T) {
	source := `(let* ((x 1)) (progn (print x) x))`
	diags := lintCheck(t, AnalyzerUnnecessaryProgn, source)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "progn is unnecessary in let* body")
}

func TestUnnecessaryProgn_Positive_HandlerBind(t *testing.T) {
	source := `(handler-bind ((condition (lambda (c &rest a) "caught"))) (progn (do-a) (do-b)))`
	diags := lintCheck(t, AnalyzerUnnecessaryProgn, source)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "progn is unnecessary in handler-bind body")
}

func TestUnnecessaryProgn_Positive_IgnoreErrors(t *testing.T) {
	source := `(ignore-errors (progn (do-a) (do-b)))`
	diags := lintCheck(t, AnalyzerUnnecessaryProgn, source)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "progn is unnecessary in ignore-errors body")
}

func TestUnnecessaryProgn_Positive_Dotimes(t *testing.T) {
	source := `(dotimes (i 10) (progn (print i) (do-stuff)))`
	diags := lintCheck(t, AnalyzerUnnecessaryProgn, source)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "progn is unnecessary in dotimes body")
}

func TestUnnecessaryProgn_Positive_NestedProgn(t *testing.T) {
	source := `(progn (progn (do-a) (do-b)))`
	diags := lintCheck(t, AnalyzerUnnecessaryProgn, source)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "nested progn is redundant")
}

func TestUnnecessaryProgn_Positive_CondClause(t *testing.T) {
	source := "(cond\n  ((= x 1) (progn (print x) x))\n  (else \"default\"))"
	diags := lintCheck(t, AnalyzerUnnecessaryProgn, source)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "progn is unnecessary in cond clause body")
}

func TestUnnecessaryProgn_Positive_Flet(t *testing.T) {
	source := `(flet ((helper (x) (+ x 1))) (progn (helper 1) (helper 2)))`
	diags := lintCheck(t, AnalyzerUnnecessaryProgn, source)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "progn is unnecessary in flet body")
}

func TestUnnecessaryProgn_Positive_Labels(t *testing.T) {
	source := `(labels ((helper (x) (+ x 1))) (progn (helper 1) (helper 2)))`
	diags := lintCheck(t, AnalyzerUnnecessaryProgn, source)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "progn is unnecessary in labels body")
}

func TestUnnecessaryProgn_Positive_Macrolet(t *testing.T) {
	source := `(macrolet ((helper (x) x)) (progn (helper 1) (helper 2)))`
	diags := lintCheck(t, AnalyzerUnnecessaryProgn, source)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "progn is unnecessary in macrolet body")
}

// --- unnecessary-progn: negative cases ---

func TestUnnecessaryProgn_Negative_IfThenBranch(t *testing.T) {
	// progn IS needed in if branches
	source := `(if true (progn (print "yes") 1) 0)`
	diags := lintCheck(t, AnalyzerUnnecessaryProgn, source)
	assertNoDiags(t, diags)
}

func TestUnnecessaryProgn_Negative_IfElseBranch(t *testing.T) {
	source := `(if true 1 (progn (print "no") 0))`
	diags := lintCheck(t, AnalyzerUnnecessaryProgn, source)
	assertNoDiags(t, diags)
}

func TestUnnecessaryProgn_Positive_Defmacro(t *testing.T) {
	// defmacro now supports multiple body expressions, so progn is redundant
	source := `(defmacro m (x) (progn (print x) x))`
	diags := lintCheck(t, AnalyzerUnnecessaryProgn, source)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "progn is unnecessary in defmacro body")
}

func TestUnnecessaryProgn_Negative_MultipleBodyExprs(t *testing.T) {
	// If there are multiple body expressions (not just a single progn), no warning
	source := `(defun foo (x) (print x) (+ x 1))`
	diags := lintCheck(t, AnalyzerUnnecessaryProgn, source)
	assertNoDiags(t, diags)
}

func TestUnnecessaryProgn_Negative_SingleNonProgn(t *testing.T) {
	// A single body expression that's not progn is fine
	source := `(defun foo (x) (+ x 1))`
	diags := lintCheck(t, AnalyzerUnnecessaryProgn, source)
	assertNoDiags(t, diags)
}

func TestUnnecessaryProgn_Negative_TopLevelProgn(t *testing.T) {
	// A top-level progn is fine (not nested)
	source := `(progn (do-a) (do-b))`
	diags := lintCheck(t, AnalyzerUnnecessaryProgn, source)
	assertNoDiags(t, diags)
}

func TestUnnecessaryProgn_Negative_CondClauseMultipleBody(t *testing.T) {
	// cond clause with multiple body expressions (no wrapping progn) is fine
	source := "(cond\n  ((= x 1) (print x) x)\n  (else \"default\"))"
	diags := lintCheck(t, AnalyzerUnnecessaryProgn, source)
	assertNoDiags(t, diags)
}

func TestUnnecessaryProgn_HasNotes(t *testing.T) {
	source := `(defun foo (x) (progn (print x) x))`
	diags := lintCheck(t, AnalyzerUnnecessaryProgn, source)
	require.Len(t, diags, 1)
	assert.NotEmpty(t, diags[0].Notes)
	assert.Contains(t, diags[0].Notes[0], "remove the progn")
}

func TestUnnecessaryProgn_Nolint(t *testing.T) {
	source := "(defun foo (x) (progn (print x) x)) ; nolint:unnecessary-progn\n"
	diags := lintSource(t, source)
	// Filter only unnecessary-progn diagnostics
	var prognDiags []Diagnostic
	for _, d := range diags {
		if d.Analyzer == "unnecessary-progn" {
			prognDiags = append(prognDiags, d)
		}
	}
	assert.Empty(t, prognDiags)
}

// --- nolint suppression ---

func TestNolint_SuppressAll(t *testing.T) {
	source := "(if true 1) ; nolint\n"
	diags := lintSource(t, source)
	assertNoDiags(t, diags)
}

func TestNolint_SuppressSpecific(t *testing.T) {
	source := "(if true 1) ; nolint:if-arity\n"
	diags := lintSource(t, source)
	assertNoDiags(t, diags)
}

func TestNolint_DifferentCheck(t *testing.T) {
	// Suppressing a different check should not suppress if-arity.
	// The nolint:set-usage is also unused (no set-usage finding on this line).
	source := "(if true 1) ; nolint:set-usage\n"
	diags := lintSource(t, source)
	assert.Len(t, diags, 2)
	assertHasDiag(t, diags, "too few")
	assertHasDiag(t, diags, "does not suppress any diagnostic")
}

func TestNolint_MultipleNames(t *testing.T) {
	// Suppressing a comma-separated list including the right check
	source := "(if true 1) ; nolint:set-usage,if-arity\n"
	diags := lintSource(t, source)
	assertNoDiags(t, diags)
}

func TestNolint_MultipleNames_NotMatched(t *testing.T) {
	// Comma-separated list that doesn't include the triggered check.
	// The nolint directive is also unused (no set-usage or let-bindings finding).
	source := "(if true 1) ; nolint:set-usage,let-bindings\n"
	diags := lintSource(t, source)
	assert.Len(t, diags, 2)
	assertHasDiag(t, diags, "too few")
	assertHasDiag(t, diags, "does not suppress any diagnostic")
}

func TestNolint_SuppressSetUsage(t *testing.T) {
	// A "; nolint" comment should work for set-usage findings, not just if-arity
	source := "(set 'x 1)\n(set 'x 2) ; nolint:set-usage\n"
	diags := lintSource(t, source)
	assertNoDiags(t, diags)
}

func TestNolint_MultipleNamesWithSpaces(t *testing.T) {
	// Spaces after commas in the check list should be handled
	source := "(if true 1) ; nolint:set-usage, if-arity\n"
	diags := lintSource(t, source)
	assertNoDiags(t, diags)
}

func TestNolint_SuppressAll_NoErrorOnLine(t *testing.T) {
	// A line with ; nolint that has no actual finding should warn about unused nolint
	source := "(+ 1 2) ; nolint\n"
	diags := lintSource(t, source)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "does not suppress any diagnostic")
	assert.Equal(t, "unused-nolint", diags[0].Analyzer)
}

func TestNolint_SuppressSpecific_NoErrorOnLine(t *testing.T) {
	// A line with ; nolint:check-name that has no matching finding should warn about unused nolint
	source := "(+ 1 2) ; nolint:if-arity\n"
	diags := lintSource(t, source)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "does not suppress any diagnostic")
	assert.Equal(t, "unused-nolint", diags[0].Analyzer)
}

// --- output formatting ---

func TestFormatText(t *testing.T) {
	diags := []Diagnostic{
		{Pos: Position{File: "test.lisp", Line: 10}, Message: "use set!", Analyzer: "set-usage"},
		{Pos: Position{File: "test.lisp", Line: 20}, Message: "bad if", Analyzer: "if-arity"},
	}
	var buf bytes.Buffer
	FormatText(&buf, diags)
	output := buf.String()
	assert.Contains(t, output, "test.lisp:10: use set! (set-usage)")
	assert.Contains(t, output, "test.lisp:20: bad if (if-arity)")
}

func TestFormatJSON(t *testing.T) {
	diags := []Diagnostic{
		{Pos: Position{File: "test.lisp", Line: 10}, Message: "use set!", Analyzer: "set-usage", Severity: SeverityWarning},
	}
	var buf bytes.Buffer
	err := FormatJSON(&buf, diags)
	require.NoError(t, err)

	// Verify round-trip: unmarshal and compare
	var parsed []Diagnostic
	err = json.Unmarshal(buf.Bytes(), &parsed)
	require.NoError(t, err)
	assert.Equal(t, diags, parsed)
}

// --- integration test: multiple checks ---

func TestIntegration_MultipleFindings(t *testing.T) {
	source := "(set 'x 1)\n(set 'x 2)\n(if true 1)\n(defun foo (x) (in-package \"bad\") x)\n(let (y 1) y)\n(cond true)"
	diags := lintSource(t, source)
	// Should find: set-usage, if-arity, in-package-toplevel, let-bindings, cond-structure
	assert.GreaterOrEqual(t, len(diags), 5)

	analyzers := make(map[string]bool)
	for _, d := range diags {
		analyzers[d.Analyzer] = true
	}
	assert.True(t, analyzers["set-usage"], "expected set-usage finding")
	assert.True(t, analyzers["if-arity"], "expected if-arity finding")
	assert.True(t, analyzers["in-package-toplevel"], "expected in-package-toplevel finding")
	assert.True(t, analyzers["let-bindings"], "expected let-bindings finding")
	assert.True(t, analyzers["cond-structure"], "expected cond-structure finding")

	// Verify findings are on correct lines
	assertDiagOnLine(t, diags, 2, "already bound")
	assertDiagOnLine(t, diags, 3, "too few")
	assertDiagOnLine(t, diags, 4, "top level")
}

func TestIntegration_CleanCode(t *testing.T) {
	source := "(in-package \"user\")\n\n(defun add (a b)\n  \"Add two numbers.\"\n  (+ a b))\n\n(defun classify (x)\n  (cond\n    ((< x 0) \"negative\")\n    ((= x 0) \"zero\")\n    (true \"positive\")))\n\n(let ((result (add 1 2)))\n  (if (= result 3)\n    \"correct\"\n    \"wrong\"))\n"
	diags := lintSource(t, source)
	assertNoDiags(t, diags)
}

func TestIntegration_SortedByLine(t *testing.T) {
	// Diagnostics should be sorted by file then line
	// Line 1: if-arity, Line 2: first set (ok), Line 3: set-usage (repeated), Line 4: builtin-arity
	source := "(if true 1)\n(set x 1)\n(set x 2)\n(car)"
	diags := lintSource(t, source)
	assert.GreaterOrEqual(t, len(diags), 3)
	for i := 1; i < len(diags); i++ {
		assert.LessOrEqual(t, diags[i-1].Pos.Line, diags[i].Pos.Line,
			"diagnostics should be sorted by line")
	}
}

// --- edge cases ---

func TestEmptyFile(t *testing.T) {
	diags := lintSource(t, "")
	assertNoDiags(t, diags)
}

func TestCommentOnly(t *testing.T) {
	diags := lintSource(t, "; just a comment\n")
	assertNoDiags(t, diags)
}

func TestParseError(t *testing.T) {
	l := &Linter{Analyzers: DefaultAnalyzers()}
	_, err := l.LintFile([]byte("(unclosed"), "test.lisp")
	assert.Error(t, err)
}

func TestQuotedFormsIgnored(t *testing.T) {
	// Quoted forms should not be checked (they're data, not code)
	diags := lintSource(t, `'(set x 42)`)
	assertNoDiags(t, diags)
}

func TestBracketListIgnored(t *testing.T) {
	// Bracket lists [set x 42] are quoted and should not be checked
	diags := lintSource(t, `[set x 42]`)
	assertNoDiags(t, diags)
}

func TestDefaultAnalyzers(t *testing.T) {
	analyzers := DefaultAnalyzers()
	assert.Len(t, analyzers, 51)
	names := AnalyzerNames()
	assert.Equal(t, []string{
		"blank-read",
		"builtin-arity",
		"builtin-shadowing",
		"comparator-mutation",
		"cond-missing-else",
		"cond-structure",
		"defun-structure",
		"deprecated",
		"duplicate-binding",
		"duplicate-definition",
		"duplicate-keyword",
		"handler-order",
		"if-arity",
		"ignored-result",
		"in-package-toplevel",
		"iteration-mutation",
		"lambda-list",
		"let-bindings",
		"let-recursion",
		"lisp-package-seal",
		"loop-variable-capture",
		"macro-quoted-head",
		"match-unreachable",
		"nested-defun",
		"package-builtins",
		"quote-call",
		"record-captured-set",
		"record-check-writes",
		"record-defmethod-not-toplevel",
		"record-defmethod-type",
		"record-field-mutation",
		"record-method-arity",
		"record-plain-set",
		"record-set-outside-method",
		"record-type-binding",
		"record-unknown-member",
		"removed-builtin",
		"rethrow-context",
		"schema-type-union",
		"set-usage",
		"shadowing",
		"stable-mutable-global",
		"stable-mutation",
		"test-outside-test-file",
		"undefined-symbol",
		"unnecessary-progn",
		"unused-function",
		"unused-variable",
		"use-package-hides-lisp",
		"user-arity",
		"with-cleanup-forms",
	}, names)
}

// Issue #657: a local closure created in a let initializer cannot capture
// the binding being introduced. Diagnose the migration without evaluating it.
func TestLetRecursion_Positive(t *testing.T) {
	for _, tc := range []struct{ name, source, binding string }{
		{"let", `(let ((f (lambda (n) (if (= n 0) 0 (f (- n 1)))))) (f 1))`, "f"},
		{"let star", `(let* ((f (lambda (n) (if (= n 0) 0 (f (- n 1)))))) (f 1))`, "f"},
		{"qualified forms", `(lisp:let* ((f (lisp:lambda (n) (f n)))) f)`, "f"},
		{"prefix lambda", `(let* ((f #^(f %))) f)`, "f"},
		{"closure inside vector", `(let* ((f (vector (lambda () (f))))) f)`, "f"},
		{"recursive traversal under when", `(defun sum-inputs (values)
  (let* ([total 0]
         [visit (lambda (remaining)
           (when (not (empty? remaining))
             (let ([next (rest remaining)])
               (set! total (+ total (first remaining)))
               (visit next))))])
    (visit values)
    total))`, "visit"},
	} {
		t.Run(tc.name, func(t *testing.T) {
			for _, semantic := range []bool{false, true} {
				diags := lintLetRecursion(t, tc.source, semantic, nil)
				require.Len(t, diags, 1)
				assert.Equal(t, "let-recursion", diags[0].Analyzer)
				assert.Equal(t, SeverityWarning, diags[0].Severity)
				assert.Contains(t, diags[0].Message, "'"+tc.binding+"'")
				assert.Contains(t, diags[0].Message, "labels")
				assert.NotEmpty(t, diags[0].Notes)
				assert.NotEmpty(t, diags[0].Related)
			}
		})
	}
}

func TestLetRecursion_Negative(t *testing.T) {
	for _, tc := range []struct{ name, source string }{
		{"labels", `(labels ((f (n) (if (= n 0) 0 (f (- n 1))))) (f 1))`},
		{"qualified labels", `(let* ((f (lambda () (lisp:labels ((f () 7)) (f))))) f)`},
		{"qualified outer let", `(lisp:let ((f (lambda (n) 7))) (let* ((f (lambda (n) (f n)))) (f 1)))`},
		{"qualified outer flet", `(lisp:flet ((f (n) 7)) (let* ((f (lambda (n) (f n)))) (f 1)))`},
		{"parallel outer function", `(let ((f (lambda (n) 7))) (let ((f (lambda (n) (f n)))) (f 1)))`},
		{"sequential outer function", `(let ((f (lambda (n) 7))) (let* ((f (lambda (n) (f n)))) (f 1)))`},
		{"earlier sequential function", `(let* ((f (lambda () 7)) (f (lambda () (f)))) (f))`},
		{"global function", `(defun f (n) n) (let* ((f (lambda (n) (f n)))) (f 1))`},
		{"lambda parameter", `(let* ((f (lambda (f) (f 1)))) f)`},
		{"nested parameter", `(let* ((f (lambda () (lambda (f) (f))))) f)`},
		{"nested local function", `(let* ((f (lambda () (labels ((f () 7)) (f))))) f)`},
		{"immediate self call", `(let* ((f (f 1))) f)`},
		{"immediate value reference", `(let* ((f f)) f)`},
		{"quoted function", `(let* ((f '(lambda () (f)))) f)`},
		{"quoted body", `(let* ((f (lambda () '(f)))) f)`},
		{"quasiquote", `(quasiquote (let* ((f (lambda () (f)))) f))`},
		{"template in closure", `(let* ((f (lambda () (quasiquote (f))))) f)`},
		{"opaque macro", `(defmacro with-f (&rest body) (quasiquote ())) (let* ((f (lambda () (with-f (f))))) f)`},
		{"local special form shadow", `(let ((let* (lambda (bindings body) body))) (let* ((f (lambda () (f)))) f))`},
		{"global special form shadow", `(defun let* (bindings body) body) (let* ((f (lambda () (f)))) f)`},
		{"lambda form shadow", `(let ((lambda (lambda (args body) body))) (let* ((f (lambda () (f)))) f))`},
	} {
		t.Run(tc.name, func(t *testing.T) {
			for _, semantic := range []bool{false, true} {
				assertNoDiags(t, lintLetRecursion(t, tc.source, semantic, nil))
			}
		})
	}
}

func TestLetRecursion_WorkspaceOuterFunction(t *testing.T) {
	source := `(let* ((f (lambda (n) (f n)))) (f 1))`
	config := &analysis.Config{ExtraGlobals: []analysis.ExternalSymbol{{Name: "f", Kind: analysis.SymFunction}}}
	assertNoDiags(t, lintLetRecursion(t, source, true, config))
}

func TestLetRecursion_LocationAndSuppression(t *testing.T) {
	source := "(let* ((f (lambda ()\n             (f))))\n  f)"
	diags := lintLetRecursion(t, source, false, nil)
	require.Len(t, diags, 1)
	assert.Equal(t, 2, diags[0].Pos.Line)
	assert.Equal(t, 15, diags[0].Pos.Col)
	require.Len(t, diags[0].Related, 1)
	assert.Equal(t, 1, diags[0].Related[0].Location.Line)
	assertNoDiags(t, lintLetRecursion(t, strings.Replace(source, "(f))))", "(f)))) ; nolint:let-recursion", 1), false, nil))
}

// Look up by registered name so the red fixture proves an absent diagnostic,
// rather than failing to compile before the new analyzer exists.
func lintLetRecursion(t *testing.T, source string, semantic bool, cfg *analysis.Config) []Diagnostic {
	t.Helper()
	var analyzers []*Analyzer
	for _, analyzer := range DefaultAnalyzers() {
		if analyzer.Name == "let-recursion" {
			analyzers = append(analyzers, analyzer)
		}
	}
	linter := &Linter{Analyzers: analyzers}
	var diags []Diagnostic
	var err error
	if semantic {
		diags, err = linter.LintFileWithAnalysis([]byte(source), "test.lisp", cfg)
	} else {
		diags, err = linter.LintFile([]byte(source), "test.lisp")
	}
	require.NoError(t, err)
	return diags
}

func TestAnalyzerDoc(t *testing.T) {
	doc := AnalyzerDoc()
	assert.Contains(t, doc, "set-usage")
	assert.Contains(t, doc, "builtin-arity")
	assert.NotEmpty(t, doc)
}

// --- walk helpers ---

func TestHeadSymbol_Empty(t *testing.T) {
	v := &lisp.LVal{Type: lisp.LSExpr}
	assert.Empty(t, HeadSymbol(v))
}

func TestUserDefined(t *testing.T) {
	// defun and defmacro for builtin names — calls should not be flagged
	source := "(defun map (fn seq) ())\n(defmacro get (key) ())\n(map inc '(1 2))\n(get x)"
	diags := lintCheck(t, AnalyzerBuiltinArity, source)
	assertNoDiags(t, diags)
}

func TestUserDefined_NestedDefun(t *testing.T) {
	// defun inside a let — should still be detected
	source := "(let ((x 1))\n  (defun map (fn seq) ())\n  (map inc '(1 2 3)))"
	diags := lintCheck(t, AnalyzerBuiltinArity, source)
	assertNoDiags(t, diags)
}

func TestHeadSymbol_NonSExpr(t *testing.T) {
	v := &lisp.LVal{Type: lisp.LInt}
	assert.Empty(t, HeadSymbol(v))
}

func TestHeadSymbol_NonSymbolHead(t *testing.T) {
	v := &lisp.LVal{
		Type:  lisp.LSExpr,
		Cells: []*lisp.LVal{{Type: lisp.LInt}},
	}
	assert.Empty(t, HeadSymbol(v))
}

func TestArgCount_Empty(t *testing.T) {
	v := &lisp.LVal{Type: lisp.LSExpr}
	assert.Equal(t, 0, ArgCount(v))
}

func TestArgCount_HeadOnly(t *testing.T) {
	v := &lisp.LVal{
		Type:  lisp.LSExpr,
		Cells: []*lisp.LVal{{Type: lisp.LSymbol, Str: "foo"}},
	}
	assert.Equal(t, 0, ArgCount(v))
}

func TestSourceOf_PreferOwnSource(t *testing.T) {
	v := &lisp.LVal{
		Cells: []*lisp.LVal{{}},
	}
	v.SetSource(&token.Location{File: "test.lisp", Line: 5})
	v.Cells[0].SetSource(&token.Location{File: "test.lisp", Line: 10})
	result := SourceOf(v)
	loc, ok := result.Source()
	assert.True(t, ok)
	assert.Equal(t, 5, loc.Line)
}

func TestSourceOf_FallbackToChild(t *testing.T) {
	v := &lisp.LVal{
		Cells: []*lisp.LVal{{}},
	}
	v.Cells[0].SetSource(&token.Location{File: "test.lisp", Line: 10})
	result := SourceOf(v)
	loc, ok := result.Source()
	assert.True(t, ok)
	assert.Equal(t, 10, loc.Line)
}

func TestSourceOf_FallbackToSelf(t *testing.T) {
	// No source, no children — falls back to self
	v := &lisp.LVal{}
	result := SourceOf(v)
	assert.Same(t, v, result)
}

func TestSourceOf_FallbackZeroLine(t *testing.T) {
	// Source exists but line is 0 — should fall back to child
	v := &lisp.LVal{
		Cells: []*lisp.LVal{{}},
	}
	v.SetSource(&token.Location{File: "test.lisp", Line: 0})
	v.Cells[0].SetSource(&token.Location{File: "test.lisp", Line: 7})
	result := SourceOf(v)
	loc, ok := result.Source()
	assert.True(t, ok)
	assert.Equal(t, 7, loc.Line)
}

// --- bindingSource fallback ---

func TestBindingSource_UsesBinding(t *testing.T) {
	binding := &lisp.LVal{}
	binding.SetSource(&token.Location{File: "a.lisp", Line: 3})
	fallback := &lisp.LVal{}
	fallback.SetSource(&token.Location{File: "b.lisp", Line: 1})
	loc := bindingSource(binding, fallback)
	assert.Equal(t, 3, loc.Line)
	assert.Equal(t, "a.lisp", loc.File)
}

func TestBindingSource_FallbackNilSource(t *testing.T) {
	binding := &lisp.LVal{}
	fallback := &lisp.LVal{}
	fallback.SetSource(&token.Location{File: "b.lisp", Line: 1})
	loc := bindingSource(binding, fallback)
	assert.Equal(t, 1, loc.Line)
	assert.Equal(t, "b.lisp", loc.File)
}

func TestBindingSource_FallbackZeroLine(t *testing.T) {
	binding := &lisp.LVal{}
	binding.SetSource(&token.Location{File: "a.lisp", Line: 0})
	fallback := &lisp.LVal{}
	fallback.SetSource(&token.Location{File: "b.lisp", Line: 5})
	loc := bindingSource(binding, fallback)
	assert.Equal(t, 5, loc.Line)
	assert.Equal(t, "b.lisp", loc.File)
}

// --- buildArityTable ---

// --- LintFile edge cases ---

func TestLintFile_FileNameBackfill(t *testing.T) {
	// A custom analyzer that reports a diagnostic without setting Pos.File
	noFileAnalyzer := &Analyzer{
		Name: "no-file",
		Doc:  "Reports without file info.",
		Run: func(pass *Pass) error {
			if len(pass.Exprs) > 0 {
				pass.Report(Diagnostic{Message: "custom finding"})
			}
			return nil
		},
	}
	l := &Linter{Analyzers: []*Analyzer{noFileAnalyzer}}
	diags, err := l.LintFile([]byte("(+ 1 2)"), "backfill.lisp")
	require.NoError(t, err)
	require.Len(t, diags, 1)
	assert.Equal(t, "backfill.lisp", diags[0].Pos.File, "LintFile should backfill missing file")
}

func TestReportf_NilSource(t *testing.T) {
	// Reportf with nil source should produce a zero-position diagnostic
	pass := &Pass{
		Analyzer: &Analyzer{Name: "test"},
	}
	pass.Reportf(nil, "no location")
	require.Len(t, pass.diagnostics, 1)
	assert.Equal(t, Position{}, pass.diagnostics[0].Pos)
	assert.Equal(t, "no location", pass.diagnostics[0].Message)
}

// --- nolint edge cases ---

func TestNolint_RegularCommentDoesNotSuppress(t *testing.T) {
	// A regular trailing comment (non-nolint) should not suppress diagnostics
	source := "(if true 1) ; this is a regular comment\n"
	diags := lintSource(t, source)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "too few")
}

func TestNolint_LeadingCommentDoesNotSuppress(t *testing.T) {
	// A "; nolint" in a leading comment is on a different line than the expression,
	// so it does not suppress the if-arity finding. The nolint itself is unused.
	source := "; nolint\n(if true 1)\n"
	diags := lintSource(t, source)
	assert.Len(t, diags, 2)
	assertDiagOnLine(t, diags, 1, "does not suppress any diagnostic")
	assertDiagOnLine(t, diags, 2, "too few")
}

// --- buildArityTable ---

func TestBuildArityTable_HasEntries(t *testing.T) {
	table := buildArityTable()
	// Verify exact arity for known builtins
	assert.Equal(t, aritySpec{min: 1, max: 1}, table["car"])
	assert.Equal(t, aritySpec{min: 2, max: 2}, table["cons"])
	assert.Equal(t, aritySpec{min: 1, max: 1}, table["not"])
	// Variadic function should have max == -1
	plus, hasPlus := table["+"]
	assert.True(t, hasPlus, "arity table should include +")
	assert.Equal(t, -1, plus.max, "+ should be variadic (max == -1)")
}

// --- Notes ---

func TestDiagnostic_String_WithNotes(t *testing.T) {
	d := Diagnostic{
		Pos:      Position{File: "test.lisp", Line: 10},
		Message:  "use set!",
		Analyzer: "set-usage",
		Notes:    []string{"set creates a new binding; set! mutates an existing one"},
	}
	s := d.String()
	assert.Contains(t, s, "use set!")
	assert.Contains(t, s, "= note: set creates a new binding")
}

func TestSetUsage_HasNotes(t *testing.T) {
	source := "(set 'x 1)\n(set 'x 2)"
	diags := lintCheck(t, AnalyzerSetUsage, source)
	require.Len(t, diags, 1)
	assert.NotEmpty(t, diags[0].Notes, "set-usage should provide hint notes")
}

func TestIfArity_TooFew_HasNotes(t *testing.T) {
	diags := lintCheck(t, AnalyzerIfArity, `(if true 1)`)
	require.Len(t, diags, 1)
	assert.NotEmpty(t, diags[0].Notes, "if-arity should provide hint notes")
}

func TestBuiltinArity_HasNotes(t *testing.T) {
	diags := lintCheck(t, AnalyzerBuiltinArity, `(car)`)
	require.Len(t, diags, 1)
	assert.NotEmpty(t, diags[0].Notes, "builtin-arity should provide hint notes")
	assert.Contains(t, diags[0].Notes[0], "help")
}

func TestFormatJSON_WithNotes(t *testing.T) {
	diags := []Diagnostic{
		{
			Pos:      Position{File: "test.lisp", Line: 1},
			Message:  "test msg",
			Analyzer: "test",
			Notes:    []string{"hint 1", "hint 2"},
		},
	}
	var buf bytes.Buffer
	err := FormatJSON(&buf, diags)
	require.NoError(t, err)
	assert.Contains(t, buf.String(), "hint 1")
	assert.Contains(t, buf.String(), "hint 2")
}

// --- severity ---

func TestSeverity_String(t *testing.T) {
	assert.Equal(t, "error", SeverityError.String())
	assert.Equal(t, "warning", SeverityWarning.String())
	assert.Equal(t, "info", SeverityInfo.String())
	// severityUnset: the documented default, the same answer MarshalJSON has
	// always given for it (#461). It read "unknown" before.
	assert.Equal(t, "warning", Severity(0).String())
	// Out of range is a corrupt value, not an unset one — still "unknown".
	assert.Equal(t, "unknown", Severity(99).String())
}

// TestSeverity_UnsetRendersTheSameEverywhere is the #461 repro, written in the
// shape the issue says is the only way to reach an unset severity: an embedder
// constructing a custom Analyzer — an exported struct with an exported field —
// and omitting Severity. All 17 in-tree analyzers set it, and Pass.Report fills
// an unset diagnostic severity from the analyzer, so only an unset *analyzer*
// gets here.
//
// Before the fix String() answered "unknown" while MarshalJSON answered
// "warning", so the same diagnostic had two names: mcpserver builds its wire
// Severity from String(), `elps lint --format=json` from the marshaller. And
// "unknown" is in neither UnmarshalJSON's nor ParseSeverity's vocabulary, so
// the String() rendering could not be read back or filtered for.
func TestSeverity_UnsetRendersTheSameEverywhere(t *testing.T) {
	// An analyzer as an embedder would write it: no Severity field.
	custom := &Analyzer{
		Name: "embedder-check",
		Doc:  "reports without setting a severity",
		Run: func(pass *Pass) error {
			pass.Reportf(&token.Location{File: "test.lisp", Line: 1, Col: 1}, "unset severity")
			return nil
		},
	}
	diags := lintCheck(t, custom, "(set 'x 1)\n")
	require.Len(t, diags, 1)
	d := diags[0]
	require.Equal(t, severityUnset, d.Severity,
		"precondition: an analyzer with no Severity leaves the diagnostic unset")

	// 1. String() and MarshalJSON agree.
	marshaled, err := json.Marshal(d.Severity)
	require.NoError(t, err)
	assert.Equal(t, `"warning"`, string(marshaled))
	assert.Equal(t, "warning", d.Severity.String(),
		"String() must not name the diagnostic differently from the marshaller")
	assert.JSONEq(t, string(marshaled), strconv.Quote(d.Severity.String()))

	// 2. The rendered name is in the accepted vocabulary, both ways in.
	parsed, err := ParseSeverity(d.Severity.String())
	require.NoError(t, err, "a rendered severity must be one ParseSeverity accepts")
	assert.Equal(t, SeverityWarning, parsed)
	var back Severity
	require.NoError(t, json.Unmarshal(marshaled, &back))
	assert.Equal(t, SeverityWarning, back)

	// 3. And the whole diagnostic still round-trips through the JSON output
	//    CI reads, resolving to the same severity MaxSeverity ranks it at.
	var buf bytes.Buffer
	require.NoError(t, FormatJSON(&buf, diags))
	var reparsed []Diagnostic
	require.NoError(t, json.Unmarshal(buf.Bytes(), &reparsed))
	require.Len(t, reparsed, 1)
	assert.Equal(t, SeverityWarning, reparsed[0].Severity)
	assert.Equal(t, MaxSeverity(diags), reparsed[0].Severity,
		"MaxSeverity already resolved unset to warning; the renderers must match it")
}

func TestSeverity_AnalyzerDefaults(t *testing.T) {
	// Table-driven: verify each analyzer has the expected severity.
	expected := map[string]Severity{
		"set-usage":                     SeverityWarning,
		"in-package-toplevel":           SeverityWarning,
		"package-builtins":              SeverityError,
		"lisp-package-seal":             SeverityError,
		"builtin-shadowing":             SeverityWarning,
		"if-arity":                      SeverityError,
		"let-bindings":                  SeverityError,
		"let-recursion":                 SeverityWarning,
		"defun-structure":               SeverityError,
		"lambda-list":                   SeverityError,
		"duplicate-binding":             SeverityWarning,
		"blank-read":                    SeverityWarning,
		"duplicate-keyword":             SeverityWarning,
		"handler-order":                 SeverityWarning,
		"record-set-outside-method":     SeverityWarning,
		"record-type-binding":           SeverityWarning,
		"record-field-mutation":         SeverityWarning,
		"record-unknown-member":         SeverityWarning,
		"record-check-writes":           SeverityWarning,
		"record-method-arity":           SeverityWarning,
		"record-defmethod-type":         SeverityWarning,
		"record-plain-set":              SeverityWarning,
		"record-captured-set":           SeverityWarning,
		"record-defmethod-not-toplevel": SeverityWarning,
		"nested-defun":                  SeverityWarning,
		"schema-type-union":             SeverityWarning,
		"match-unreachable":             SeverityWarning,
		"cond-structure":                SeverityError,
		"builtin-arity":                 SeverityError,
		"quote-call":                    SeverityWarning,
		"cond-missing-else":             SeverityInfo,
		"rethrow-context":               SeverityError,
		"test-outside-test-file":        SeverityError,
		"unnecessary-progn":             SeverityInfo,
		// Error: a comparator with a side effect does not merely read
		// oddly, it makes the sort's result depend on how many times the
		// runtime happened to call the predicate.
		"comparator-mutation":   SeverityError,
		"stable-mutation":       SeverityError,
		"stable-mutable-global": SeverityWarning,
		"ignored-result":        SeverityWarning,
		// Warning, not error: a callback that writes to the collection it is
		// walking is sometimes deliberate, and unlike a comparator it runs a
		// defined number of times in a defined order.
		"iteration-mutation":     SeverityWarning,
		"undefined-symbol":       SeverityError,
		"unused-variable":        SeverityWarning,
		"use-package-hides-lisp": SeverityWarning,
		"macro-quoted-head":      SeverityWarning,
		"unused-function":        SeverityWarning,
		"shadowing":              SeverityInfo,
		"user-arity":             SeverityError,
		"duplicate-definition":   SeverityWarning,
		"deprecated":             SeverityWarning,
		"removed-builtin":        SeverityError,
		// Warning, not info: unlike unnecessary-progn neither shape is a
		// style preference -- one guarantees nothing, the other silently
		// drops the cleanup entirely.
		"with-cleanup-forms": SeverityWarning,
		// A stored closure that sees the wrong value is a bug, but a
		// closure that is only ever called in its own turn is fine.
		"loop-variable-capture": SeverityWarning,
	}
	for _, a := range DefaultAnalyzers() {
		want, ok := expected[a.Name]
		if !ok {
			t.Errorf("analyzer %q has no expected severity in test", a.Name)
			continue
		}
		assert.Equal(t, want, a.Severity, "analyzer %s severity", a.Name)
	}
}

func TestSeverity_PropagatedToDiagnostic(t *testing.T) {
	// Verify that Report() sets the severity from the analyzer default.
	diags := lintCheck(t, AnalyzerIfArity, `(if true 1)`)
	require.Len(t, diags, 1)
	assert.Equal(t, SeverityError, diags[0].Severity)
}

func TestSeverity_PropagatedWarning(t *testing.T) {
	source := "(set 'x 1)\n(set 'x 2)"
	diags := lintCheck(t, AnalyzerSetUsage, source)
	require.Len(t, diags, 1)
	assert.Equal(t, SeverityWarning, diags[0].Severity)
}

func TestSeverity_PropagatedInfo(t *testing.T) {
	source := "(cond\n  ((= x 1) \"one\")\n  ((= x 2) \"two\"))"
	diags := lintCheck(t, AnalyzerCondMissingElse, source)
	require.Len(t, diags, 1)
	assert.Equal(t, SeverityInfo, diags[0].Severity)
}

func TestSeverity_PropagatedViaReportf(t *testing.T) {
	// Reportf delegates to Report which propagates the analyzer's default severity.
	pass := &Pass{
		Analyzer: &Analyzer{Name: "test-reportf", Severity: SeverityError},
	}
	pass.Reportf(&token.Location{File: "test.lisp", Line: 1, Col: 1}, "test %s", "msg")
	require.Len(t, pass.diagnostics, 1)
	assert.Equal(t, SeverityError, pass.diagnostics[0].Severity)
	assert.Equal(t, "test msg", pass.diagnostics[0].Message)
}

func TestSeverity_JSONRoundTrip(t *testing.T) {
	diags := []Diagnostic{
		{Pos: Position{File: "a.lisp", Line: 1}, Message: "err", Analyzer: "test", Severity: SeverityError},
		{Pos: Position{File: "a.lisp", Line: 2}, Message: "warn", Analyzer: "test", Severity: SeverityWarning},
		{Pos: Position{File: "a.lisp", Line: 3}, Message: "info", Analyzer: "test", Severity: SeverityInfo},
	}
	var buf bytes.Buffer
	err := FormatJSON(&buf, diags)
	require.NoError(t, err)

	var parsed []Diagnostic
	err = json.Unmarshal(buf.Bytes(), &parsed)
	require.NoError(t, err)
	assert.Equal(t, diags, parsed)

	// Verify the JSON contains string severity values
	output := buf.String()
	assert.Contains(t, output, `"error"`)
	assert.Contains(t, output, `"warning"`)
	assert.Contains(t, output, `"info"`)
}

// --- ParseSeverity ---

func TestParseSeverity(t *testing.T) {
	tests := []struct {
		name  string
		input string
		want  Severity
		err   bool
	}{
		{"error", "error", SeverityError, false},
		{"warning", "warning", SeverityWarning, false},
		{"info", "info", SeverityInfo, false},
		{"bogus", "bogus", 0, true},
		{"empty", "", 0, true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			got, err := ParseSeverity(tt.input)
			if tt.err {
				require.Error(t, err)
				assert.Contains(t, err.Error(), tt.input)
			} else {
				require.NoError(t, err)
				assert.Equal(t, tt.want, got)
			}
		})
	}
}

// --- MaxSeverity ---

func TestMaxSeverity_Empty(t *testing.T) {
	assert.Equal(t, SeverityInfo, MaxSeverity(nil))
}

func TestMaxSeverity_OnlyInfo(t *testing.T) {
	diags := []Diagnostic{{Severity: SeverityInfo}}
	assert.Equal(t, SeverityInfo, MaxSeverity(diags))
}

func TestMaxSeverity_OnlyWarning(t *testing.T) {
	diags := []Diagnostic{{Severity: SeverityWarning}}
	assert.Equal(t, SeverityWarning, MaxSeverity(diags))
}

func TestMaxSeverity_OnlyError(t *testing.T) {
	diags := []Diagnostic{{Severity: SeverityError}}
	assert.Equal(t, SeverityError, MaxSeverity(diags))
}

func TestMaxSeverity_Mixed(t *testing.T) {
	diags := []Diagnostic{
		{Severity: SeverityInfo},
		{Severity: SeverityWarning},
		{Severity: SeverityError},
	}
	assert.Equal(t, SeverityError, MaxSeverity(diags))
}

func TestMaxSeverity_MostSevereLast(t *testing.T) {
	// Error at end — guards against return diags[0] or return diags[len-1] mutations
	diags := []Diagnostic{
		{Severity: SeverityWarning},
		{Severity: SeverityInfo},
		{Severity: SeverityError},
	}
	assert.Equal(t, SeverityError, MaxSeverity(diags))
}

func TestMaxSeverity_WarningAndInfo(t *testing.T) {
	diags := []Diagnostic{
		{Severity: SeverityInfo},
		{Severity: SeverityWarning},
	}
	assert.Equal(t, SeverityWarning, MaxSeverity(diags))
}

func TestMaxSeverity_UnsetDefaultsToWarning(t *testing.T) {
	diags := []Diagnostic{{Severity: severityUnset}}
	assert.Equal(t, SeverityWarning, MaxSeverity(diags))
}

// --- ShouldFail ---

func TestShouldFail_NoDiags(t *testing.T) {
	assert.False(t, ShouldFail(nil, SeverityError))
}

func TestShouldFail_ErrorThreshold_OnlyInfo(t *testing.T) {
	diags := []Diagnostic{{Severity: SeverityInfo}}
	assert.False(t, ShouldFail(diags, SeverityError))
}

func TestShouldFail_ErrorThreshold_HasError(t *testing.T) {
	diags := []Diagnostic{{Severity: SeverityError}}
	assert.True(t, ShouldFail(diags, SeverityError))
}

func TestShouldFail_WarningThreshold_OnlyInfo(t *testing.T) {
	diags := []Diagnostic{{Severity: SeverityInfo}}
	assert.False(t, ShouldFail(diags, SeverityWarning))
}

func TestShouldFail_WarningThreshold_HasWarning(t *testing.T) {
	diags := []Diagnostic{{Severity: SeverityWarning}}
	assert.True(t, ShouldFail(diags, SeverityWarning))
}

func TestShouldFail_WarningThreshold_HasError(t *testing.T) {
	diags := []Diagnostic{{Severity: SeverityError}}
	assert.True(t, ShouldFail(diags, SeverityWarning))
}

func TestShouldFail_InfoThreshold_HasInfo(t *testing.T) {
	diags := []Diagnostic{{Severity: SeverityInfo}}
	assert.True(t, ShouldFail(diags, SeverityInfo))
}

func TestShouldFail_InfoThreshold_HasWarning(t *testing.T) {
	diags := []Diagnostic{{Severity: SeverityWarning}}
	assert.True(t, ShouldFail(diags, SeverityInfo))
}

func TestShouldFail_InfoThreshold_HasError(t *testing.T) {
	diags := []Diagnostic{{Severity: SeverityError}}
	assert.True(t, ShouldFail(diags, SeverityInfo))
}

func TestShouldFail_ErrorThreshold_HasWarning(t *testing.T) {
	diags := []Diagnostic{{Severity: SeverityWarning}}
	assert.False(t, ShouldFail(diags, SeverityError))
}

func TestFormatText_WithNotes(t *testing.T) {
	diags := []Diagnostic{
		{Pos: Position{File: "test.lisp", Line: 10}, Message: "use set!", Analyzer: "set-usage", Notes: []string{"hint text"}},
	}
	var buf bytes.Buffer
	FormatText(&buf, diags)
	output := buf.String()
	assert.Contains(t, output, "use set!")
	assert.Contains(t, output, "= note: hint text")
}

// --- semantic analysis helpers ---

// lintCheckSemantic runs a single analyzer with semantic analysis enabled.
func lintCheckSemantic(t *testing.T, analyzer *Analyzer, source string) []Diagnostic {
	t.Helper()
	l := &Linter{Analyzers: []*Analyzer{analyzer}}
	diags, err := l.LintFileWithAnalysis([]byte(source), "test.lisp", nil)
	require.NoError(t, err)
	return diags
}

// --- LintFileWithContext ---

func TestLintFileWithContext_NilSemantics(t *testing.T) {
	// With nil semantics, semantic analyzers should be no-ops
	l := &Linter{Analyzers: []*Analyzer{AnalyzerUndefinedSymbol}}
	diags, err := l.LintFileWithContext([]byte(`(foo 1 2)`), "test.lisp", nil)
	require.NoError(t, err)
	assertNoDiags(t, diags)
}

// --- LintFileWithAnalysis ---

func TestLintFileWithAnalysis_Basic(t *testing.T) {
	l := &Linter{Analyzers: DefaultAnalyzers()}
	diags, err := l.LintFileWithAnalysis([]byte(`(+ 1 2)`), "test.lisp", nil)
	require.NoError(t, err)
	assertNoDiags(t, diags)
}

func TestLintFileWithAnalysis_NilConfig(t *testing.T) {
	l := &Linter{Analyzers: DefaultAnalyzers()}
	diags, err := l.LintFileWithAnalysis([]byte(`(+ 1 2)`), "test.lisp", nil)
	require.NoError(t, err)
	assertNoDiags(t, diags)
}

func TestLintFileWithAnalysis_ExternalSymbols(t *testing.T) {
	l := &Linter{Analyzers: []*Analyzer{AnalyzerUndefinedSymbol}}
	cfg := &analysis.Config{
		ExtraGlobals: []analysis.ExternalSymbol{
			{Name: "external-fn", Kind: analysis.SymFunction},
		},
	}
	diags, err := l.LintFileWithAnalysis([]byte(`(external-fn 1 2)`), "test.lisp", cfg)
	require.NoError(t, err)
	assertNoDiags(t, diags)
}

// --- undefined-symbol ---

func TestUndefinedSymbol_Positive_UnknownFunction(t *testing.T) {
	diags := lintCheckSemantic(t, AnalyzerUndefinedSymbol, `(unknown-fn 1 2)`)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "undefined symbol: unknown-fn")
}

func TestUndefinedSymbol_Positive_UnknownVariable(t *testing.T) {
	diags := lintCheckSemantic(t, AnalyzerUndefinedSymbol, `(+ x 1)`)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "undefined symbol: x")
}

func TestUndefinedSymbol_Negative_Builtin(t *testing.T) {
	diags := lintCheckSemantic(t, AnalyzerUndefinedSymbol, `(+ 1 2)`)
	assertNoDiags(t, diags)
}

func TestUndefinedSymbol_Negative_Defun(t *testing.T) {
	source := "(defun foo (x) (+ x 1))\n(foo 42)"
	diags := lintCheckSemantic(t, AnalyzerUndefinedSymbol, source)
	assertNoDiags(t, diags)
}

func TestUndefinedSymbol_Negative_ForwardRef(t *testing.T) {
	source := "(defun bar () (foo))\n(defun foo () 42)"
	diags := lintCheckSemantic(t, AnalyzerUndefinedSymbol, source)
	assertNoDiags(t, diags)
}

func TestUndefinedSymbol_Negative_Keyword(t *testing.T) {
	diags := lintCheckSemantic(t, AnalyzerUndefinedSymbol, `(list :key :value)`)
	assertNoDiags(t, diags)
}

func TestUndefinedSymbol_Negative_Qualified(t *testing.T) {
	diags := lintCheckSemantic(t, AnalyzerUndefinedSymbol, `(math:floor 1.5)`)
	assertNoDiags(t, diags)
}

func TestUndefinedSymbol_Negative_SetDefines(t *testing.T) {
	source := "(set 'x 42)\n(+ x 1)"
	diags := lintCheckSemantic(t, AnalyzerUndefinedSymbol, source)
	assertNoDiags(t, diags)
}

func TestUndefinedSymbol_Negative_Let(t *testing.T) {
	diags := lintCheckSemantic(t, AnalyzerUndefinedSymbol, `(let ((x 1)) (+ x 1))`)
	assertNoDiags(t, diags)
}

func TestUndefinedSymbol_Negative_Lambda(t *testing.T) {
	diags := lintCheckSemantic(t, AnalyzerUndefinedSymbol, `(lambda (x) (+ x 1))`)
	assertNoDiags(t, diags)
}

func TestUndefinedSymbol_Negative_TrueFalse(t *testing.T) {
	diags := lintCheckSemantic(t, AnalyzerUndefinedSymbol, `(if true 1 2)`)
	assertNoDiags(t, diags)
}

func TestUndefinedSymbol_Negative_UnqualifiedExpr(t *testing.T) {
	// (expr body) is the unqualified form of the prefix lambda — % should
	// not be flagged as undefined.
	source := `(defun remove-string (type-specifier lis s)
  (reject type-specifier (expr (string= s %)) lis))`
	diags := lintCheckSemantic(t, AnalyzerUndefinedSymbol, source)
	for _, d := range diags {
		assert.NotContains(t, d.Message, "%",
			"% should not be flagged as undefined in (expr ...) form")
	}
}

func TestUndefinedSymbol_Negative_NoSemantics(t *testing.T) {
	// Without semantic analysis, should be a no-op
	diags := lintCheck(t, AnalyzerUndefinedSymbol, `(unknown-fn 1 2)`)
	assertNoDiags(t, diags)
}

func TestUndefinedSymbol_HasNotes(t *testing.T) {
	diags := lintCheckSemantic(t, AnalyzerUndefinedSymbol, `(unknown-fn)`)
	require.Len(t, diags, 1)
	assert.NotEmpty(t, diags[0].Notes)
}

func TestUndefinedSymbol_Negative_HandlerBindConditionType(t *testing.T) {
	// Condition types in handler-bind clauses are not variable references.
	source := `(defun safe-op ()
  (handler-bind
    ((condition (lambda (&rest e) (debug-print "caught" e) ())))
    (/ 1 0)))`
	diags := lintCheckSemantic(t, AnalyzerUndefinedSymbol, source)
	for _, d := range diags {
		assert.NotContains(t, d.Message, "condition",
			"condition type in handler-bind should not be flagged")
	}
}

func TestUndefinedSymbol_Negative_LabelsSelfRecursion(t *testing.T) {
	// Labels-defined functions that call themselves should not be flagged.
	source := `(labels ([f (x) (if (= x 0) 1 (f (- x 1)))]) (f 5))`
	diags := lintCheckSemantic(t, AnalyzerUndefinedSymbol, source)
	assertNoDiags(t, diags)
}

func TestUndefinedSymbol_Negative_LabelsSelfRecursion_WithRegistry(t *testing.T) {
	// Simulates the LintFiles API path with PackageRegistry (issue #90).
	source := `(labels ([f (x) (if (= x 0) 1 (f (- x 1)))]) (f 5))`
	l := &Linter{Analyzers: []*Analyzer{AnalyzerUndefinedSymbol}}
	cfg := &analysis.Config{
		PackageExports: map[string][]analysis.ExternalSymbol{
			"testing": {
				{Name: "assert-equal", Kind: analysis.SymMacro, Package: "testing"},
			},
		},
	}
	diags, err := l.LintFileWithAnalysis([]byte(source), "test.lisp", cfg)
	require.NoError(t, err)
	assertNoDiags(t, diags)
}

func TestUndefinedSymbol_Negative_LabelsMutualRecursion(t *testing.T) {
	source := `(labels ((even? (n) (if (= n 0) true (odd? (- n 1))))
                  (odd? (n) (if (= n 0) false (even? (- n 1)))))
              (even? 4))`
	diags := lintCheckSemantic(t, AnalyzerUndefinedSymbol, source)
	assertNoDiags(t, diags)
}

// --- unused-variable ---

func TestUnusedVariable_Positive_LetBinding(t *testing.T) {
	source := `(let ((x 1)) (+ 1 2))`
	diags := lintCheckSemantic(t, AnalyzerUnusedVariable, source)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "unused variable: x")
}

func TestUnusedVariable_Positive_Parameter(t *testing.T) {
	source := `(defun foo (x y) (+ y 1))`
	diags := lintCheckSemantic(t, AnalyzerUnusedVariable, source)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "unused parameter: x")
}

func TestUnusedVariable_Negative_Used(t *testing.T) {
	source := `(let ((x 1)) (+ x 1))`
	diags := lintCheckSemantic(t, AnalyzerUnusedVariable, source)
	assertNoDiags(t, diags)
}

func TestUnusedVariable_Negative_UnderscorePrefix(t *testing.T) {
	source := `(let ((_x 1)) (+ 1 2))`
	diags := lintCheckSemantic(t, AnalyzerUnusedVariable, source)
	assertNoDiags(t, diags)
}

func TestUnusedVariable_Negative_GlobalScope(t *testing.T) {
	// Top-level set bindings should not be flagged
	source := `(set 'x 42)`
	diags := lintCheckSemantic(t, AnalyzerUnusedVariable, source)
	assertNoDiags(t, diags)
}

func TestUnusedVariable_Negative_NoSemantics(t *testing.T) {
	diags := lintCheck(t, AnalyzerUnusedVariable, `(let ((x 1)) (+ 1 2))`)
	assertNoDiags(t, diags)
}

func TestUnusedVariable_HasNotes(t *testing.T) {
	source := `(let ((x 1)) (+ 1 2))`
	diags := lintCheckSemantic(t, AnalyzerUnusedVariable, source)
	require.Len(t, diags, 1)
	assert.NotEmpty(t, diags[0].Notes)
	assert.Contains(t, diags[0].Notes[0], "_")
}

// --- unused-function ---

func TestUnusedFunction_Positive_NeverCalled(t *testing.T) {
	source := `(defun helper () 42)`
	diags := lintCheckSemantic(t, AnalyzerUnusedFunction, source)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "unused function: helper")
}

func TestUnusedFunction_Positive_UnusedMacro(t *testing.T) {
	source := `(defmacro my-macro (x) x)`
	diags := lintCheckSemantic(t, AnalyzerUnusedFunction, source)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "unused macro: my-macro")
}

func TestUnusedFunction_Negative_Called(t *testing.T) {
	source := "(defun helper () 42)\n(helper)"
	diags := lintCheckSemantic(t, AnalyzerUnusedFunction, source)
	assertNoDiags(t, diags)
}

func TestUnusedFunction_Negative_Exported(t *testing.T) {
	source := "(defun helper () 42)\n(export 'helper)"
	diags := lintCheckSemantic(t, AnalyzerUnusedFunction, source)
	assertNoDiags(t, diags)
}

func TestUnusedFunction_Negative_ExportBeforeDefun(t *testing.T) {
	// export before defun is a common ELPS convention — should not produce
	// unused-function diagnostic.
	source := "(export 'greet)\n(defun greet (name) name)"
	diags := lintCheckSemantic(t, AnalyzerUnusedFunction, source)
	assertNoDiags(t, diags)
}

func TestUnusedFunction_Negative_UnderscorePrefix(t *testing.T) {
	source := `(defun _internal () 42)`
	diags := lintCheckSemantic(t, AnalyzerUnusedFunction, source)
	assertNoDiags(t, diags)
}

func TestUnusedFunction_Negative_NoSemantics(t *testing.T) {
	diags := lintCheck(t, AnalyzerUnusedFunction, `(defun helper () 42)`)
	assertNoDiags(t, diags)
}

func TestUnusedFunction_HasNotes(t *testing.T) {
	source := `(defun helper () 42)`
	diags := lintCheckSemantic(t, AnalyzerUnusedFunction, source)
	require.Len(t, diags, 1)
	assert.NotEmpty(t, diags[0].Notes)
	assert.Contains(t, diags[0].Notes[0], "export")
}

func TestUnusedFunction_Negative_CrossFileRef(t *testing.T) {
	// Function with 0 local refs but a cross-file ref should NOT be flagged.
	source := `(defun helper () 42)`
	l := &Linter{Analyzers: []*Analyzer{AnalyzerUnusedFunction}}
	// The symbol ends up in "user" package (default for bare source).
	helperKey := analysis.SymbolKey{Package: "user", Name: "helper", Kind: analysis.SymFunction}.String()
	cfg := &analysis.Config{
		ExtraGlobals: []analysis.ExternalSymbol{
			{Name: "helper", Kind: analysis.SymFunction},
		},
		WorkspaceRefs: map[string][]analysis.FileReference{
			helperKey: {
				{File: "/other/file.lisp"}, // referenced from another file
			},
		},
	}
	diags, err := l.LintFileWithAnalysis([]byte(source), "test.lisp", cfg)
	require.NoError(t, err)
	assertNoDiags(t, diags)
}

func TestUnusedFunction_Positive_OnlySameFileRef(t *testing.T) {
	// Workspace refs exist but only from the same file — still unused.
	source := `(defun helper () 42)`
	l := &Linter{Analyzers: []*Analyzer{AnalyzerUnusedFunction}}
	helperKey := analysis.SymbolKey{Package: "user", Name: "helper", Kind: analysis.SymFunction}.String()
	cfg := &analysis.Config{
		ExtraGlobals: []analysis.ExternalSymbol{
			{Name: "helper", Kind: analysis.SymFunction},
		},
		WorkspaceRefs: map[string][]analysis.FileReference{
			helperKey: {
				{File: "test.lisp"}, // same file — doesn't count
			},
		},
	}
	diags, err := l.LintFileWithAnalysis([]byte(source), "test.lisp", cfg)
	require.NoError(t, err)
	assert.Len(t, diags, 1, "same-file refs don't count as cross-file usage")
}

func TestUnusedFunction_Positive_NoWorkspaceRefs(t *testing.T) {
	// Without workspace refs, still flagged (existing behavior).
	source := `(defun helper () 42)`
	diags := lintCheckSemantic(t, AnalyzerUnusedFunction, source)
	assert.Len(t, diags, 1)
}

func TestUnusedFunction_Negative_UsedInQuasiquoteTemplate(t *testing.T) {
	// A function referenced inside a defmacro's quasiquote template is
	// used — the macro generates code that calls it. Must not be flagged.
	source := `
(defun get-valid-me () 42)

(export 'my-macro)
(defmacro my-macro (x)
  (quasiquote
    (begin
      (get-valid-me)
      (unquote x))))`
	diags := lintCheckSemantic(t, AnalyzerUnusedFunction, source)
	assertNoDiags(t, diags)
}

func TestUnusedFunction_Positive_NotInQuasiquoteTemplate(t *testing.T) {
	// A function that coexists with a defmacro but is NOT referenced in
	// its quasiquote template should still be flagged as unused.
	source := `
(defun unused-helper () 99)

(export 'my-macro)
(defmacro my-macro (x)
  (quasiquote
    (begin
      (other-fn)
      (unquote x))))`
	diags := lintCheckSemantic(t, AnalyzerUnusedFunction, source)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "unused function: unused-helper")
}

func TestUnusedFunction_Negative_CrossFileRef_QuasiquoteTemplate(t *testing.T) {
	// A function defined in one file, referenced via qualified symbol in
	// another file's defmacro quasiquote template, should NOT be flagged.
	// This simulates the app:get-valid-me pattern.
	source := `(in-package 'helpers)
(export 'get-valid-me)
(defun get-valid-me () 42)`
	l := &Linter{Analyzers: []*Analyzer{AnalyzerUnusedFunction}}
	key := analysis.SymbolKey{Package: "helpers", Name: "get-valid-me", Kind: analysis.SymFunction}.String()
	cfg := &analysis.Config{
		ExtraGlobals: []analysis.ExternalSymbol{
			{Name: "get-valid-me", Kind: analysis.SymFunction, Package: "helpers"},
		},
		PackageExports: map[string][]analysis.ExternalSymbol{
			"helpers": {
				{Name: "get-valid-me", Kind: analysis.SymFunction, Package: "helpers"},
			},
		},
		WorkspaceRefs: map[string][]analysis.FileReference{
			key: {
				{File: "/other/macro.lisp"}, // cross-file ref from quasiquote template
			},
		},
	}
	diags, err := l.LintFileWithAnalysis([]byte(source), "helpers.lisp", cfg)
	require.NoError(t, err)
	assertNoDiags(t, diags)
}

// --- shadowing ---

func TestUnusedFunction_Negative_CrossFileRef_WithDefaultPackage(t *testing.T) {
	// Bare file with DefaultPackage set — symbol ends up in "svc" package.
	// WorkspaceRefs key must match the "svc" package for cross-file check.
	source := `(defun helper () 42)`
	l := &Linter{Analyzers: []*Analyzer{AnalyzerUnusedFunction}}
	helperKey := analysis.SymbolKey{Package: "svc", Name: "helper", Kind: analysis.SymFunction}.String()
	cfg := &analysis.Config{
		DefaultPackage: "svc",
		ExtraGlobals: []analysis.ExternalSymbol{
			{Name: "helper", Kind: analysis.SymFunction, Package: "svc"},
		},
		WorkspaceRefs: map[string][]analysis.FileReference{
			helperKey: {
				{File: "/other/file.lisp"},
			},
		},
	}
	diags, err := l.LintFileWithAnalysis([]byte(source), "test.lisp", cfg)
	require.NoError(t, err)
	assertNoDiags(t, diags)
}

func TestShadowing_Negative_ParamShadowsBuiltin(t *testing.T) {
	// Parameters shadowing builtins should not be reported — names like
	// car, map, expr are commonly used as parameter names.
	source := `(defun foo (car) (+ car 1))`
	diags := lintCheckSemantic(t, AnalyzerShadowing, source)
	assertNoDiags(t, diags)
}

func TestShadowing_Negative_ParamShadowsSpecialOp(t *testing.T) {
	// Parameters shadowing special-ops should not be reported — expr is
	// a special-op but also the most common macro parameter name.
	source := `(defmacro foo (&rest expr) expr)`
	diags := lintCheckSemantic(t, AnalyzerShadowing, source)
	assertNoDiags(t, diags)
}

func TestShadowing_Positive_LetShadowsBuiltin(t *testing.T) {
	// Let-binding shadowing a builtin should still be reported — the
	// suppression only applies to parameters, not all inner symbol kinds.
	source := `(defun foo () (let ((car 1)) car))`
	diags := lintCheckSemantic(t, AnalyzerShadowing, source)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "shadows")
	assertHasDiag(t, diags, "car")
}

func TestShadowing_Positive_LetShadowsParam(t *testing.T) {
	source := `(defun foo (x) (let ((x 2)) (+ x 1)))`
	diags := lintCheckSemantic(t, AnalyzerShadowing, source)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "shadows")
	assertHasDiag(t, diags, "x")
}

func TestShadowing_Negative_NoShadow(t *testing.T) {
	source := `(defun foo (x) (let ((y 2)) (+ x y)))`
	diags := lintCheckSemantic(t, AnalyzerShadowing, source)
	assertNoDiags(t, diags)
}

func TestShadowing_Negative_TopLevel(t *testing.T) {
	// Top-level defun redefining a builtin is OK (not shadowing)
	source := `(defun map (f l) (cons (f (car l)) ()))`
	diags := lintCheckSemantic(t, AnalyzerShadowing, source)
	assertNoDiags(t, diags)
}

func TestShadowing_Negative_NoSemantics(t *testing.T) {
	diags := lintCheck(t, AnalyzerShadowing, `(defun foo (car) car)`)
	assertNoDiags(t, diags)
}

func TestShadowing_HasNotes(t *testing.T) {
	// Use let-shadows-param instead of param-shadows-builtin (now suppressed).
	source := `(defun foo (x) (let ((x 2)) (+ x 1)))`
	diags := lintCheckSemantic(t, AnalyzerShadowing, source)
	require.Len(t, diags, 1)
	assert.NotEmpty(t, diags[0].Notes)
	assert.Contains(t, diags[0].Notes[0], "rename")
}

func TestShadowing_DiagnosticPosition(t *testing.T) {
	// Verify the diagnostic position points to "x" in the let binding.
	source := `(defun foo (x) (let ((x 2)) x))`
	diags := lintCheckSemantic(t, AnalyzerShadowing, source)
	require.Len(t, diags, 1)
	// let binding "x" starts at col 23: "(defun foo (x) (let ((" = 22 chars, then "x"
	assert.Equal(t, 1, diags[0].Pos.Line)
	assert.Equal(t, 23, diags[0].Pos.Col)
	assert.Equal(t, 1, diags[0].EndPos.Line)
	assert.Equal(t, 24, diags[0].EndPos.Col) // 23 + len("x") = 24
}

func TestShadowing_DiagnosticPosition_NestedLambda(t *testing.T) {
	// Verify position for a lambda param that shadows an outer param.
	source := "(defun foo (x) (lambda (x) x))"
	diags := lintCheckSemantic(t, AnalyzerShadowing, source)
	require.Len(t, diags, 1)
	// lambda "x" at col 25: "(defun foo (x) (lambda (" = 24 chars, then "x"
	assert.Equal(t, 1, diags[0].Pos.Line)
	assert.Equal(t, 25, diags[0].Pos.Col)
	assert.Equal(t, 1, diags[0].EndPos.Line)
	assert.Equal(t, 26, diags[0].EndPos.Col) // 25 + len("x") = 26
}

func TestUndefinedSymbol_HasEndPos(t *testing.T) {
	source := `(defun f () (unknown-fn 42))`
	diags := lintCheckSemantic(t, AnalyzerUndefinedSymbol, source)
	require.Len(t, diags, 1)
	// "unknown-fn" starts at col 14: "(defun f () (" = 13 chars, then "unknown-fn"
	assert.Equal(t, 1, diags[0].Pos.Line)
	assert.Equal(t, 14, diags[0].Pos.Col)
	assert.Equal(t, 1, diags[0].EndPos.Line)
	assert.Equal(t, 24, diags[0].EndPos.Col) // 14 + len("unknown-fn") = 24
}

func TestUserArity_HasEndPos(t *testing.T) {
	// "(add 1)" on line 2 — SourceOf returns the s-expression starting at col 1.
	source := "(defun add (x y) (+ x y))\n(add 1)"
	diags := lintCheckSemantic(t, AnalyzerUserArity, source)
	require.Len(t, diags, 1)
	assert.Equal(t, 2, diags[0].Pos.Line)
	assert.Equal(t, 1, diags[0].Pos.Col)
	assert.Equal(t, 2, diags[0].EndPos.Line)
	assert.Equal(t, 8, diags[0].EndPos.Col) // end of "(add 1)"
}

func TestUndefinedSymbol_Warning_InsideMacroBody(t *testing.T) {
	// Unresolved symbols inside user-defined macro bodies should be
	// warnings, not errors — the macro may introduce bindings.
	source := `(my-macro (+ x 1))`
	l := &Linter{Analyzers: []*Analyzer{AnalyzerUndefinedSymbol}}
	cfg := &analysis.Config{
		ExtraGlobals: []analysis.ExternalSymbol{
			{Name: "my-macro", Kind: analysis.SymMacro, Package: "user",
				Source: &token.Location{File: "macros.lisp", Line: 1, Col: 1, Pos: 0}},
		},
	}
	diags, err := l.LintFileWithAnalysis([]byte(source), "test.lisp", cfg)
	require.NoError(t, err)
	// x is unresolved but inside a user-macro call → warning not error
	var xDiag *Diagnostic
	for i := range diags {
		for _, note := range diags[i].Notes {
			if strings.Contains(note, "macro") {
				xDiag = &diags[i]
				break
			}
		}
	}
	require.NotNil(t, xDiag, "should have a diagnostic for x inside macro body")
	assert.Equal(t, SeverityWarning, xDiag.Severity, "inside macro body should be warning, not error")
}

func TestUndefinedSymbol_Error_InsideBuiltinMacro(t *testing.T) {
	// Unresolved symbols inside builtin macro bodies (defun) should
	// still be errors — builtin macros have known semantics.
	source := `(defun f () (unknown-fn 42))`
	diags := lintCheckSemantic(t, AnalyzerUndefinedSymbol, source)
	require.Len(t, diags, 1)
	assert.Equal(t, SeverityError, diags[0].Severity)
}

func TestUndefinedSymbol_Error_InsideFunctionCall(t *testing.T) {
	// Unresolved symbols inside regular function calls should still be errors.
	source := `(my-fn (+ x 1))`
	l := &Linter{Analyzers: []*Analyzer{AnalyzerUndefinedSymbol}}
	cfg := &analysis.Config{
		ExtraGlobals: []analysis.ExternalSymbol{
			{Name: "my-fn", Kind: analysis.SymFunction, Package: "user",
				Source: &token.Location{File: "funcs.lisp", Line: 1, Col: 1, Pos: 0}},
		},
	}
	diags, err := l.LintFileWithAnalysis([]byte(source), "test.lisp", cfg)
	require.NoError(t, err)
	for _, d := range diags {
		assert.Equal(t, SeverityError, d.Severity,
			"undefined symbol inside function call should be error, not warning")
	}
}

func TestDiagnosticRanges_IssueExample(t *testing.T) {
	// Reproduce issue #251: multiple diagnostics on nearby lines.
	// Each diagnostic's Pos must point to its own token, and EndPos
	// must produce a valid non-zero-width range.
	source := `(in-package 'myapp)
(use-package 'testing)

(defun run-test ()
  (let* ((unused-var (+ 1 2)))
    (some-macro
      (sorted-map "result" (equal? binding-a "expected")))))`

	l := &Linter{Analyzers: DefaultAnalyzers()}
	cfg := &analysis.Config{
		ExtraGlobals: []analysis.ExternalSymbol{
			{Name: "some-macro", Kind: analysis.SymMacro, Package: "myapp",
				Source: &token.Location{File: "macros.lisp", Line: 1, Col: 1, Pos: 0}},
		},
		PackageExports: map[string][]analysis.ExternalSymbol{
			"testing": {{Name: "assert-equal", Kind: analysis.SymFunction, Package: "testing"}},
		},
		PackageImports: map[string][]string{
			"myapp": {"testing"},
		},
	}
	diags, err := l.LintFileWithAnalysis([]byte(source), "test.lisp", cfg)
	require.NoError(t, err)

	// Log all diagnostics for debugging.
	for _, d := range diags {
		t.Logf("[%s] %s at line=%d col=%d endLine=%d endCol=%d: %s",
			d.Severity, d.Analyzer, d.Pos.Line, d.Pos.Col,
			d.EndPos.Line, d.EndPos.Col, d.Message)
	}

	// Every diagnostic must have a valid position.
	for _, d := range diags {
		assert.Positive(t, d.Pos.Line,
			"diagnostic %q should have Pos.Line > 0", d.Message)
		assert.Positive(t, d.Pos.Col,
			"diagnostic %q should have Pos.Col > 0", d.Message)
	}

	// Every diagnostic with EndPos set must have EndPos >= Pos (not inverted).
	for _, d := range diags {
		if d.EndPos.Line > 0 {
			if d.EndPos.Line == d.Pos.Line {
				assert.GreaterOrEqual(t, d.EndPos.Col, d.Pos.Col,
					"diagnostic %q has inverted range: Pos.Col=%d > EndPos.Col=%d",
					d.Message, d.Pos.Col, d.EndPos.Col)
			}
			assert.GreaterOrEqual(t, d.EndPos.Line, d.Pos.Line,
				"diagnostic %q has inverted range: Pos.Line=%d > EndPos.Line=%d",
				d.Message, d.Pos.Line, d.EndPos.Line)
		}
	}

	// No two diagnostics should have exactly the same Pos (they'd overlap in VS Code).
	seen := make(map[string]string)
	for _, d := range diags {
		key := fmt.Sprintf("%d:%d", d.Pos.Line, d.Pos.Col)
		if prev, ok := seen[key]; ok {
			t.Errorf("diagnostics overlap at %s: %q and %q", key, prev, d.Message)
		}
		seen[key] = d.Message
	}

	// Verify each diagnostic points to the correct token in the source.
	lines := strings.Split(source, "\n")
	for _, d := range diags {
		if d.Pos.Line > 0 && d.Pos.Line <= len(lines) && d.EndPos.Line > 0 && d.EndPos.Line <= len(lines) {
			line := lines[d.Pos.Line-1]
			if d.Pos.Col > 0 && d.EndPos.Col > 0 && d.Pos.Line == d.EndPos.Line {
				startCol := d.Pos.Col - 1
				endCol := d.EndPos.Col - 1
				if endCol <= len(line) {
					token := line[startCol:endCol]
					t.Logf("  → token at range: %q", token)
				}
			}
		}
	}
}

func TestShadowing_Negative_ExternalSymbol(t *testing.T) {
	// Parameters should not trigger shadowing when the outer symbol
	// is from an external source (workspace scan / package import).
	source := `(defun foo (x) (+ x 1))`
	l := &Linter{Analyzers: []*Analyzer{AnalyzerShadowing}}
	cfg := &analysis.Config{
		ExtraGlobals: []analysis.ExternalSymbol{
			{Name: "x", Kind: analysis.SymVariable},
		},
	}
	diags, err := l.LintFileWithAnalysis([]byte(source), "test.lisp", cfg)
	require.NoError(t, err)
	assertNoDiags(t, diags)
}

// --- user-arity ---

func TestUserArity_Positive_TooFew(t *testing.T) {
	source := "(defun add (a b) (+ a b))\n(add 1)"
	diags := lintCheckSemantic(t, AnalyzerUserArity, source)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "requires at least 2")
}

func TestUserArity_Positive_TooMany(t *testing.T) {
	source := "(defun add (a b) (+ a b))\n(add 1 2 3)"
	diags := lintCheckSemantic(t, AnalyzerUserArity, source)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "accepts at most 2")
}

func TestUserArity_Negative_Correct(t *testing.T) {
	source := "(defun add (a b) (+ a b))\n(add 1 2)"
	diags := lintCheckSemantic(t, AnalyzerUserArity, source)
	assertNoDiags(t, diags)
}

func TestUserArity_SameNameInDifferentPackages(t *testing.T) {
	const source = `(in-package 'metric)
(defun scale (n) (* n 1000))
(scale 2)
(in-package 'custom)
(defun scale (n factor) (* n factor))
(scale 2 3)`
	assertNoDiags(t, lintCheckSemantic(t, AnalyzerUserArity, source))

	diags := lintCheckSemantic(t, AnalyzerUserArity, source+"\n(in-package 'metric)\n(scale 2 3)")
	require.Len(t, diags, 1)
	assertDiagOnLine(t, diags, 8, "scale accepts at most 1")
	require.Len(t, diags[0].Related, 1)
	assert.Equal(t, 2, diags[0].Related[0].Location.Line)
}

// Calls that analysis does not resolve to the local definition (through
// use-package, or a package-qualified head) must still be checked: resolving
// calls per site fixed cross-package false positives, and must not drop these.
func TestUserArity_CallsNotResolvedToLocalDef(t *testing.T) {
	for _, tc := range []struct{ name, source string }{
		{"use-package", "(in-package 'a)\n(export 'scale)\n(defun scale (n) n)\n(in-package 'b)\n(use-package 'a)\n(scale 1 2)"},
		{"qualified", "(in-package 'a)\n(defun scale (n) n)\n(in-package 'b)\n(a:scale 1 2)"},
	} {
		t.Run(tc.name, func(t *testing.T) {
			diags := lintCheckSemantic(t, AnalyzerUserArity, tc.source)
			require.Len(t, diags, 1)
			assert.Contains(t, diags[0].Message, "accepts at most 1 argument(s), got 2")
		})
	}
}

// A call that may reach another package's put (a qualified host-package
// call, a call from a package that does not use app, or one that also uses
// statedb) is not checked against app's put, and quoted lists are data.
func TestUserArity_Negative_OtherPackageAndQuoted(t *testing.T) {
	source := "(in-package 'app)\n(defun put (k) k)\n(statedb:put 1 2)\n(def table '((put 1 2 3)))\n(def t2 ''((put 1 2 3)))\n(put 1)" +
		"\n(in-package 'b)\n(put 1 2)\n(in-package 'c)\n(use-package 'statedb)\n(use-package 'app)\n(put 1 2)"
	assertNoDiags(t, lintCheckSemantic(t, AnalyzerUserArity, source))
}

// A call that analysis resolves to another file's app:put is not checked
// against this file's app:put, whose signature differs.
func TestUserArity_Negative_ImportFromOtherFile(t *testing.T) {
	dir := t.TempDir()
	other := "(in-package 'app)\n(export 'put)\n(defun put (a b c) a)\n"
	require.NoError(t, os.WriteFile(filepath.Join(dir, "0c.lisp"), []byte(other), 0o600))
	source := "(in-package 'app)\n(export 'put)\n(defun put (k) k)\n(in-package 'b)\n(use-package 'app)\n(put 1 2 3)\n"
	path := filepath.Join(dir, "a.lisp")
	require.NoError(t, os.WriteFile(path, []byte(source), 0o600))
	globals, pkgs, err := analysis.ScanWorkspaceFull(dir)
	require.NoError(t, err)
	l := &Linter{Analyzers: []*Analyzer{AnalyzerUserArity}}
	diags, err := l.LintFileWithAnalysis([]byte(source), path,
		&analysis.Config{ExtraGlobals: globals, PackageExports: pkgs, Filename: path})
	require.NoError(t, err)
	assertNoDiags(t, diags)
}

func TestUserArity_Negative_Variadic(t *testing.T) {
	source := "(defun my-list (&rest items) items)\n(my-list 1 2 3 4 5)"
	diags := lintCheckSemantic(t, AnalyzerUserArity, source)
	assertNoDiags(t, diags)
}

func TestUserArity_Negative_Optional(t *testing.T) {
	source := "(defun greet (name &optional greeting) name)\n(greet \"Alice\")"
	diags := lintCheckSemantic(t, AnalyzerUserArity, source)
	assertNoDiags(t, diags)
}

func TestUserArity_Negative_Builtin(t *testing.T) {
	// Builtins should not be checked by user-arity (no Source)
	diags := lintCheckSemantic(t, AnalyzerUserArity, `(car)`)
	assertNoDiags(t, diags)
}

func TestUserArity_Negative_NoSemantics(t *testing.T) {
	source := "(defun add (a b) (+ a b))\n(add 1)"
	diags := lintCheck(t, AnalyzerUserArity, source)
	assertNoDiags(t, diags)
}

func TestUserArity_Negative_ThreadFirst(t *testing.T) {
	// thread-first inserts an extra arg — should not flag arity mismatch
	source := "(defun get-val (a b) (+ a b))\n(thread-first x (get-val 1))"
	diags := lintCheckSemantic(t, AnalyzerUserArity, source)
	assertNoDiags(t, diags)
}

func TestUserArity_Negative_ThreadLast(t *testing.T) {
	source := "(defun get-val (a b) (+ a b))\n(thread-last x (get-val 1))"
	diags := lintCheckSemantic(t, AnalyzerUserArity, source)
	assertNoDiags(t, diags)
}

func TestUserArity_HasNotes(t *testing.T) {
	source := "(defun add (a b) (+ a b))\n(add 1)"
	diags := lintCheckSemantic(t, AnalyzerUserArity, source)
	require.Len(t, diags, 1)
	assert.NotEmpty(t, diags[0].Notes)
	assert.Contains(t, diags[0].Notes[0], "defined at")
}

func TestUserArity_Negative_ExternalSymbol(t *testing.T) {
	// An external symbol (imported from workspace/package) that shadows a
	// local function name should not cause user-arity checks. This prevents
	// false positives when e.g. transient:get (1 arg) shadows builtin get (2 args).
	source := "(get rep \"key\")"
	l := &Linter{Analyzers: []*Analyzer{AnalyzerUserArity}}
	cfg := &analysis.Config{
		PackageExports: map[string][]analysis.ExternalSymbol{
			"transient": {
				{Name: "get", Kind: analysis.SymFunction, Package: "transient",
					Signature: &analysis.Signature{
						Params: []lisp.ParamInfo{{Name: "key", Kind: lisp.ParamRequired}},
					}},
			},
		},
	}
	// Simulate use-package to import the external symbol
	source = "(use-package 'transient)\n" + source
	diags, err := l.LintFileWithAnalysis([]byte(source), "test.lisp", cfg)
	require.NoError(t, err)
	assertNoDiags(t, diags)
}

func TestUserArity_Negative_LetStarShadow(t *testing.T) {
	// When let* shadows a defun with a variable binding, user-arity should
	// not check the call against the defun's signature (issue #91).
	source := `(defun register (name) name)
(defun call-handler ()
  (let* ([register (lambda (a b c) (list a b c))])
    (register 1 2 3)))`
	diags := lintCheckSemantic(t, AnalyzerUserArity, source)
	assertNoDiags(t, diags)
}

func TestUserArity_Negative_LetShadow(t *testing.T) {
	// Same as above but with let (not let*).
	source := `(defun foo (x) (+ x 1))
(let ([foo (lambda (a b) (+ a b))])
  (foo 1 2))`
	diags := lintCheckSemantic(t, AnalyzerUserArity, source)
	assertNoDiags(t, diags)
}

func TestUserArity_Negative_LambdaParamShadow(t *testing.T) {
	// Lambda parameter shadows a defun — should skip arity check.
	source := `(defun register (name) name)
(lambda (register) (register 1 2 3))`
	diags := lintCheckSemantic(t, AnalyzerUserArity, source)
	assertNoDiags(t, diags)
}

// --- duplicate-definition ---

func TestDuplicateDefinition_Positive_SameFileDefun(t *testing.T) {
	source := "(defun foo () 1)\n(defun foo () 2)"
	diags := lintCheckSemantic(t, AnalyzerDuplicateDefinition, source)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "duplicate definition")
	assertHasDiag(t, diags, "foo")
	assert.Equal(t, 2, diags[0].Pos.Line, "diagnostic should point to the second definition")
}

func TestDuplicateDefinition_Positive_SameFileDefmacro(t *testing.T) {
	source := "(defmacro bar () 1)\n(defmacro bar () 2)"
	diags := lintCheckSemantic(t, AnalyzerDuplicateDefinition, source)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "duplicate definition")
	assertHasDiag(t, diags, "bar")
	assert.Equal(t, 2, diags[0].Pos.Line, "diagnostic should point to the second definition")
}

func TestDuplicateDefinition_Negative_SameFileDeftype(t *testing.T) {
	// deftype prescan skips duplicates (scope.LookupLocalInPackage guard),
	// so only one symbol ends up in result.Symbols. This is a known
	// limitation — deftype duplicates are caught at runtime instead.
	source := "(deftype my-type () (list 'string))\n(deftype my-type () (list 'int))"
	diags := lintCheckSemantic(t, AnalyzerDuplicateDefinition, source)
	assertNoDiags(t, diags)
}

func TestDuplicateDefinition_Positive_TripleDuplicate(t *testing.T) {
	source := "(defun foo () 1)\n(defun foo () 2)\n(defun foo () 3)"
	diags := lintCheckSemantic(t, AnalyzerDuplicateDefinition, source)
	assert.Len(t, diags, 2, "should report on 2nd and 3rd definitions")
}

func TestDuplicateDefinition_Negative_DifferentNames(t *testing.T) {
	source := "(defun foo () 1)\n(defun bar () 2)"
	diags := lintCheckSemantic(t, AnalyzerDuplicateDefinition, source)
	assertNoDiags(t, diags)
}

func TestDuplicateDefinition_Negative_DifferentPackages(t *testing.T) {
	source := `(in-package "a")
(defun foo () 1)
(in-package "b")
(defun foo () 2)`
	diags := lintCheckSemantic(t, AnalyzerDuplicateDefinition, source)
	assertNoDiags(t, diags)
}

func TestDuplicateDefinition_Negative_NilSemantics(t *testing.T) {
	diags := lintCheck(t, AnalyzerDuplicateDefinition, "(defun foo () 1)\n(defun foo () 2)")
	assertNoDiags(t, diags)
}

func TestDuplicateDefinition_Negative_SetNotFlagged(t *testing.T) {
	// Repeated set is handled by set-usage, not duplicate-definition.
	source := "(set 'x 1)\n(set 'x 2)"
	diags := lintCheckSemantic(t, AnalyzerDuplicateDefinition, source)
	assertNoDiags(t, diags)
}

func TestDuplicateDefinition_Nolint(t *testing.T) {
	source := "(defun foo () 1)\n(defun foo () 2) ; nolint:duplicate-definition"
	l := &Linter{Analyzers: []*Analyzer{AnalyzerDuplicateDefinition}}
	diags, err := l.LintFileWithAnalysis([]byte(source), "test.lisp", nil)
	require.NoError(t, err)
	assertNoDiags(t, diags)
}

func TestDuplicateDefinition_CrossFile(t *testing.T) {
	// A local defun that matches an external symbol from workspace scan.
	source := "(defun helper () 42)"
	l := &Linter{Analyzers: []*Analyzer{AnalyzerDuplicateDefinition}}
	cfg := &analysis.Config{
		ExtraGlobals: []analysis.ExternalSymbol{
			{
				Name:   "helper",
				Kind:   analysis.SymFunction,
				Source: &token.Location{File: "other.lisp", Line: 5},
			},
		},
	}
	diags, err := l.LintFileWithAnalysis([]byte(source), "test.lisp", cfg)
	require.NoError(t, err)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "also defined externally")
	assertHasDiag(t, diags, "helper")
	require.NotEmpty(t, diags[0].Notes)
	assert.Contains(t, diags[0].Notes[0], "other.lisp:5")
	require.Len(t, diags[0].Related, 1)
	assert.Equal(t, "also defined here", diags[0].Related[0].Message)
	assert.Equal(t, "other.lisp", diags[0].Related[0].Location.File)
	assert.Equal(t, 5, diags[0].Related[0].Location.Line)
}

func TestDuplicateDefinition_CrossFile_DifferentPackage(t *testing.T) {
	// An external symbol in a different package should NOT trigger a warning.
	source := "(defun helper () 42)"
	l := &Linter{Analyzers: []*Analyzer{AnalyzerDuplicateDefinition}}
	cfg := &analysis.Config{
		ExtraGlobals: []analysis.ExternalSymbol{
			{
				Name:    "helper",
				Kind:    analysis.SymFunction,
				Package: "other-pkg",
				Source:  &token.Location{File: "other.lisp", Line: 5},
			},
		},
	}
	diags, err := l.LintFileWithAnalysis([]byte(source), "test.lisp", cfg)
	require.NoError(t, err)
	assertNoDiags(t, diags)
}

func TestDuplicateDefinition_CrossFile_UserPackageNormalization(t *testing.T) {
	// External symbol with explicit Package:"user" should be detected as
	// a cross-file duplicate. The analyzer now checks ExtraGlobals directly
	// instead of relying on scope lookups (which can be overwritten by
	// local definitions during prescan).
	source := "(defun helper () 42)"
	l := &Linter{Analyzers: []*Analyzer{AnalyzerDuplicateDefinition}}
	cfg := &analysis.Config{
		ExtraGlobals: []analysis.ExternalSymbol{
			{
				Name:    "helper",
				Kind:    analysis.SymFunction,
				Package: "user",
				Source:  &token.Location{File: "other.lisp", Line: 3},
			},
		},
	}
	diags, err := l.LintFileWithAnalysis([]byte(source), "test.lisp", cfg)
	require.NoError(t, err)
	require.Len(t, diags, 1)
	assert.Contains(t, diags[0].Message, "duplicate definition")
	assert.Contains(t, diags[0].Message, "helper")
}

func TestDuplicateDefinition_CrossFile_SameFileSelfReference(t *testing.T) {
	// When ExtraGlobals contains a definition from the same file being
	// linted (self-reference from workspace scanning), it should be
	// skipped — not reported as a cross-file duplicate.
	source := "(defun helper () 42)"
	l := &Linter{Analyzers: []*Analyzer{AnalyzerDuplicateDefinition}}
	cfg := &analysis.Config{
		ExtraGlobals: []analysis.ExternalSymbol{
			{
				Name:    "helper",
				Kind:    analysis.SymFunction,
				Package: "user",
				Source:  &token.Location{File: "test.lisp", Line: 1, Col: 7},
			},
		},
	}
	diags, err := l.LintFileWithAnalysis([]byte(source), "test.lisp", cfg)
	require.NoError(t, err)
	assertNoDiags(t, diags)
}

func TestDuplicateDefinition_CrossFile_SameFilePathNormalization(t *testing.T) {
	// Self-file filtering should work even when one path is relative and
	// the other has extra components (e.g. "./dir/../file.lisp").
	source := "(defun helper () 42)"
	l := &Linter{Analyzers: []*Analyzer{AnalyzerDuplicateDefinition}}
	cfg := &analysis.Config{
		ExtraGlobals: []analysis.ExternalSymbol{
			{
				Name:    "helper",
				Kind:    analysis.SymFunction,
				Package: "user",
				Source:  &token.Location{File: "dir/../test.lisp", Line: 1, Col: 7},
			},
		},
	}
	diags, err := l.LintFileWithAnalysis([]byte(source), "test.lisp", cfg)
	require.NoError(t, err)
	assertNoDiags(t, diags)
}

func TestDuplicateDefinition_CrossFile_SameFileSymlinkNormalization(t *testing.T) {
	source := "(defun helper () 42)"
	l := &Linter{Analyzers: []*Analyzer{AnalyzerDuplicateDefinition}}

	dir := t.TempDir()
	realPath := filepath.Join(dir, "real.lisp")
	aliasPath := filepath.Join(dir, "alias.lisp")
	require.NoError(t, os.WriteFile(realPath, []byte(source), 0o600))
	if err := os.Symlink(realPath, aliasPath); err != nil {
		t.Skipf("symlinks unavailable: %v", err)
	}

	cfg := &analysis.Config{
		ExtraGlobals: []analysis.ExternalSymbol{
			{
				Name:    "helper",
				Kind:    analysis.SymFunction,
				Package: "user",
				Source:  &token.Location{File: realPath, Line: 1, Col: 7},
			},
		},
	}
	diags, err := l.LintFileWithAnalysis([]byte(source), aliasPath, cfg)
	require.NoError(t, err)
	assertNoDiags(t, diags)
}

func TestDuplicateDefinition_HasNotes(t *testing.T) {
	source := "(defun foo () 1)\n(defun foo () 2)"
	diags := lintCheckSemantic(t, AnalyzerDuplicateDefinition, source)
	require.Len(t, diags, 1)
	require.NotEmpty(t, diags[0].Notes)
	assert.Contains(t, diags[0].Notes[0], "first defined at")
}

// --- deprecated ---

func TestDeprecated_Positive_Call(t *testing.T) {
	source := "(defun old-fn (x) \"Deprecated: use new-fn instead.\" x)\n(old-fn 1)\n"
	diags := lintCheckSemantic(t, AnalyzerDeprecated, source)
	require.Len(t, diags, 1)
	assertHasDiag(t, diags, "use of deprecated function 'old-fn': use new-fn instead.")
	// The call, not the definition.
	assertDiagOnLine(t, diags, 2, "use of deprecated function 'old-fn'")
	assert.Equal(t, 2, diags[0].Pos.Line, "the definition line must never be flagged")
	assert.True(t, diags[0].Deprecated,
		"the diagnostic must carry Deprecated so editors can strike the range through")
	assert.Equal(t, SeverityWarning, diags[0].Severity)
}

func TestDeprecated_Positive_ValueReference(t *testing.T) {
	// Passing the function as a value is a use too, not only calling it.
	source := "(defun old-fn (x) \"Deprecated: use new-fn instead.\" x)\n(map 'list old-fn '(1 2))\n"
	diags := lintCheckSemantic(t, AnalyzerDeprecated, source)
	require.Len(t, diags, 1)
	assertDiagOnLine(t, diags, 2, "use of deprecated function 'old-fn'")
}

func TestDeprecated_Positive_Macro(t *testing.T) {
	source := "(defmacro old-mac (x) \"Deprecated: use new-mac instead.\" x)\n(old-mac 1)\n"
	diags := lintCheckSemantic(t, AnalyzerDeprecated, source)
	// A macro call resolves twice inside the analyzer (analyzeCall records the
	// head, then resolveSymbol records it again); the check reports it once.
	require.Len(t, diags, 1)
	assertHasDiag(t, diags, "use of deprecated macro 'old-mac': use new-mac instead.")
}

func TestDeprecated_Positive_Shouting(t *testing.T) {
	source := "(defun old-fn (x) \"Blend.\\n\\nDEPRECATED: use new-fn instead.\" x)\n(old-fn 1)\n"
	diags := lintCheckSemantic(t, AnalyzerDeprecated, source)
	require.Len(t, diags, 1)
	assertHasDiag(t, diags, "use of deprecated function 'old-fn': use new-fn instead.")
}

func TestDeprecated_Positive_LaterParagraph(t *testing.T) {
	source := "(defun old-fn (x) \"Blend two paths.\\n\\nDeprecated: use join-paths instead.\" x)\n(old-fn 1)\n"
	diags := lintCheckSemantic(t, AnalyzerDeprecated, source)
	require.Len(t, diags, 1)
	assertHasDiag(t, diags, "use of deprecated function 'old-fn': use join-paths instead.")
}

// TestDeprecated_Positive_ParagraphStyle is the shape the language guide
// teaches: ELPS strings hold no raw line break, so a second paragraph is
// written as its own string literal. The runtime joins the run of leading
// strings and analysis now does the same, so the marker is seen.
func TestDeprecated_Positive_ParagraphStyle(t *testing.T) {
	source := "(defun blend-paths (a b)\n" +
		"  \"Combines two paths.\"\n" +
		"  \"\"\n" +
		"  \"Deprecated: use join-paths instead.\"\n" +
		"  (join-paths a b))\n" +
		"(blend-paths 1 2)\n"
	diags := lintCheckSemantic(t, AnalyzerDeprecated, source)
	require.Len(t, diags, 1)
	assertHasDiag(t, diags, "use of deprecated function 'blend-paths': use join-paths instead.")
	assertDiagOnLine(t, diags, 6, "use of deprecated function 'blend-paths'")
}

// TestDeprecated_Negative_ParagraphStyleInsideDeprecated exercises the
// suppression walk against the same shape: isDeprecatedDefinition has to read
// the whole string run, or a paragraph-style deprecated function would report
// against its own body.
func TestDeprecated_Negative_ParagraphStyleInsideDeprecated(t *testing.T) {
	source := "(defun old-fn (x) \"Deprecated: use new-fn instead.\" x)\n" +
		"(defun blend-paths (a b)\n" +
		"  \"Combines two paths.\"\n" +
		"  \"\"\n" +
		"  \"Deprecated: use join-paths instead.\"\n" +
		"  (old-fn a))\n"
	assertNoDiags(t, lintCheckSemantic(t, AnalyzerDeprecated, source))
}

// TestDeprecated_Positive_ParagraphStyleAcrossFiles runs the same definition
// through the workspace scanner (LintFiles) rather than same-file analysis, so
// the ExternalSymbol path is covered too.
func TestDeprecated_Positive_ParagraphStyleAcrossFiles(t *testing.T) {
	dir := t.TempDir()
	writeTempLisp(t, dir, "lib.lisp", "(defun blend-paths (a b)\n"+
		"  \"Combines two paths.\"\n"+
		"  \"\"\n"+
		"  \"Deprecated: use join-paths instead.\"\n"+
		"  (list a b))\n"+
		"(export 'blend-paths)\n")
	caller := writeTempLisp(t, dir, "main.lisp", "(blend-paths 1 2)\n")

	l := &Linter{Analyzers: []*Analyzer{AnalyzerDeprecated}}
	diags, err := l.LintFiles(&LintConfig{Workspace: dir}, []string{caller})
	require.NoError(t, err)
	require.Len(t, diags, 1)
	assertDiagOnLine(t, diags, 1,
		"use of deprecated function 'blend-paths': use join-paths instead.")
}

func TestDeprecated_Positive_NoticeOmittedWhenEmpty(t *testing.T) {
	source := "(defun old-fn (x) \"Deprecated:\" x)\n(old-fn 1)\n"
	diags := lintCheckSemantic(t, AnalyzerDeprecated, source)
	require.Len(t, diags, 1)
	assert.Equal(t, "use of deprecated function 'old-fn'", diags[0].Message,
		"an empty notice must not leave a dangling colon")
}

func TestDeprecated_Positive_EveryUseReported(t *testing.T) {
	source := "(defun old-fn (x) \"Deprecated: use new-fn.\" x)\n" +
		"(defun caller () (old-fn 1))\n" +
		"(defun caller2 () (old-fn 2))\n"
	diags := lintCheckSemantic(t, AnalyzerDeprecated, source)
	require.Len(t, diags, 2)
	assertDiagOnLine(t, diags, 2, "use of deprecated function 'old-fn'")
	assertDiagOnLine(t, diags, 3, "use of deprecated function 'old-fn'")
}

func TestDeprecated_Negative_NormalDocstring(t *testing.T) {
	source := "(defun ok-fn (x) \"Return x unchanged.\" x)\n(ok-fn 1)\n"
	assertNoDiags(t, lintCheckSemantic(t, AnalyzerDeprecated, source))
}

func TestDeprecated_Negative_MidParagraphMention(t *testing.T) {
	// "Deprecated:" that does not start a paragraph is prose, not a marker.
	source := "(defun ok-fn (x) \"Blend two paths.\\nDeprecated: is a word.\" x)\n(ok-fn 1)\n"
	assertNoDiags(t, lintCheckSemantic(t, AnalyzerDeprecated, source))
}

func TestDeprecated_Negative_DefinitionOnly(t *testing.T) {
	// The declaration is not a use. A file that only defines the deprecated
	// function is clean.
	source := "(defun old-fn (x) \"Deprecated: use new-fn instead.\" x)\n"
	assertNoDiags(t, lintCheckSemantic(t, AnalyzerDeprecated, source))
}

func TestDeprecated_Negative_ExportIsNotAUse(t *testing.T) {
	source := "(defun old-fn (x) \"Deprecated: use new-fn instead.\" x)\n(export 'old-fn)\n"
	assertNoDiags(t, lintCheckSemantic(t, AnalyzerDeprecated, source))
}

func TestDeprecated_Negative_StringBodyIsNotADocstring(t *testing.T) {
	// A string in the docstring position with no body after it is the body,
	// exactly as analysis.prescanDefun reads it.
	source := "(defun old-fn (x) \"Deprecated: use new-fn instead.\")\n(old-fn 1)\n"
	assertNoDiags(t, lintCheckSemantic(t, AnalyzerDeprecated, source))
}

func TestDeprecated_Negative_AllStringBodyIsNotADocstring(t *testing.T) {
	// Several strings and no executable form is still a constant function, so
	// the marker is a return value, not documentation.
	source := "(defun old-fn (x) \"Deprecated: use new-fn instead.\" \"result\")\n(old-fn 1)\n"
	assertNoDiags(t, lintCheckSemantic(t, AnalyzerDeprecated, source))
}

func TestDeprecated_Negative_InsideDeprecatedFunction(t *testing.T) {
	// Go's rule: deprecated code may use deprecated code.
	source := "(defun old-fn (x) \"Deprecated: use new-fn instead.\" x)\n" +
		"(defun also-old (y) \"Deprecated: going away too.\" (old-fn y))\n"
	assertNoDiags(t, lintCheckSemantic(t, AnalyzerDeprecated, source))
}

func TestDeprecated_Negative_RecursiveDeprecatedFunction(t *testing.T) {
	source := "(defun old-fn (x) \"Deprecated: use new-fn instead.\" (old-fn x))\n"
	assertNoDiags(t, lintCheckSemantic(t, AnalyzerDeprecated, source))
}

func TestDeprecated_Negative_InsideDeprecatedMacroTemplate(t *testing.T) {
	// A quasiquote template inside a deprecated macro is still that macro's
	// body. astutil.Walk stops at quasiquote but the analyzer resolves
	// template symbols, so suppression has to reach in here too.
	source := "(defun old-fn (x) \"Deprecated: use new-fn instead.\" x)\n" +
		"(defmacro old-mac (y) \"Deprecated: going away too.\" (quasiquote (old-fn (unquote y))))\n"
	assertNoDiags(t, lintCheckSemantic(t, AnalyzerDeprecated, source))
}

func TestDeprecated_TemplateReferenceIsFlagged(t *testing.T) {
	// The deliberate counterpart to the test above: a quasiquote template in a
	// macro that is NOT deprecated expands into real calls at every use site,
	// so the reference analysis.resolveTemplateSymbol records is reported.
	source := "(defun old-fn (x) \"Deprecated: use new-fn instead.\" x)\n" +
		"(defmacro live-mac (y) (quasiquote (old-fn (unquote y))))\n"
	diags := lintCheckSemantic(t, AnalyzerDeprecated, source)
	require.Len(t, diags, 1)
	assertDiagOnLine(t, diags, 2, "use of deprecated function 'old-fn'")
}

func TestDeprecated_Nolint(t *testing.T) {
	source := "(defun old-fn (x) \"Deprecated: use new-fn instead.\" x)\n(old-fn 1) ; nolint:deprecated\n"
	assertNoDiags(t, lintCheckSemantic(t, AnalyzerDeprecated, source))
}

func TestDeprecated_NotesAndRelated(t *testing.T) {
	source := "(defun old-fn (x) \"Deprecated: use new-fn instead.\" x)\n(old-fn 1)\n"
	diags := lintCheckSemantic(t, AnalyzerDeprecated, source)
	require.Len(t, diags, 1)
	// The nolint hint is appended by the CLI renderer for every diagnostic,
	// so the analyzer itself contributes only the declaration note.
	require.Len(t, diags[0].Notes, 1)
	assert.Contains(t, diags[0].Notes[0], "deprecated at test.lisp:1:8")
	require.Len(t, diags[0].Related, 1)
	assert.Equal(t, "deprecated declaration here", diags[0].Related[0].Message)
	assert.Equal(t, 1, diags[0].Related[0].Location.Line)
}

func TestDeprecated_NilSemantics(t *testing.T) {
	// Without semantic analysis the check reports nothing at all.
	source := "(defun old-fn (x) \"Deprecated: use new-fn instead.\" x)\n(old-fn 1)\n"
	assertNoDiags(t, lintCheck(t, AnalyzerDeprecated, source))
}

func TestDeprecated_KindWords(t *testing.T) {
	// The kind word comes from the symbol's Kind. Builtins and special
	// operators cannot be deprecated from lisp source, so they are injected
	// the way an embedder's registry would supply them.
	tests := []struct {
		name string
		kind analysis.SymbolKind
		want string
	}{
		{"function", analysis.SymFunction, "use of deprecated function 'ext-sym'"},
		{"macro", analysis.SymMacro, "use of deprecated macro 'ext-sym'"},
		{"builtin", analysis.SymBuiltin, "use of deprecated builtin 'ext-sym'"},
		{"special op", analysis.SymSpecialOp, "use of deprecated special operator 'ext-sym'"},
		{"variable falls back to symbol", analysis.SymVariable, "use of deprecated symbol 'ext-sym'"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			l := &Linter{Analyzers: []*Analyzer{AnalyzerDeprecated}}
			cfg := &analysis.Config{
				ExtraGlobals: []analysis.ExternalSymbol{{
					Name:      "ext-sym",
					Kind:      tt.kind,
					DocString: "Deprecated: use the new one.",
				}},
			}
			diags, err := l.LintFileWithAnalysis([]byte("(ext-sym 1)\n"), "test.lisp", cfg)
			require.NoError(t, err)
			require.Len(t, diags, 1)
			assert.Equal(t, tt.want+": use the new one.", diags[0].Message)
		})
	}
}

func TestDeprecated_MarshalsAsJSON(t *testing.T) {
	source := "(defun old-fn (x) \"Deprecated: use new-fn instead.\" x)\n(old-fn 1)\n"
	diags := lintCheckSemantic(t, AnalyzerDeprecated, source)
	require.Len(t, diags, 1)

	var buf bytes.Buffer
	require.NoError(t, FormatJSON(&buf, diags))
	assert.Contains(t, buf.String(), `"deprecated": true`)

	var round []Diagnostic
	require.NoError(t, json.Unmarshal(buf.Bytes(), &round))
	require.Len(t, round, 1)
	assert.True(t, round[0].Deprecated)
	assert.Equal(t, "deprecated", round[0].Analyzer)
}

// TestDeprecated_RegistryBuiltin is the driving use case: an embedder registers
// a Go builtin through elpsutil, marks it deprecated in its docstring, and runs
// the linter over its own sources with LintConfig.Registry set. Both spellings
// of the use -- qualified and imported with use-package -- must be flagged, and
// the qualified one must be named as it is written.
func TestDeprecated_RegistryBuiltin(t *testing.T) {
	reg := deprecatedTestRegistry(t)

	dir := t.TempDir()
	source := "(use-package 'substrate)\n" +
		"(substrate:blend-paths 1 2)\n" +
		"(blend-paths 3 4)\n" +
		"(substrate:join-paths 5 6)\n"
	file := writeTempLisp(t, dir, "phylum.lisp", source)

	l := &Linter{Analyzers: []*Analyzer{AnalyzerDeprecated}}
	diags, err := l.LintFiles(&LintConfig{Workspace: dir, Registry: reg}, []string{file})
	require.NoError(t, err)
	require.Len(t, diags, 2, "both the qualified and the imported use must be flagged")

	assertDiagOnLine(t, diags, 2,
		"use of deprecated function 'substrate:blend-paths': use join-paths instead.")
	assertDiagOnLine(t, diags, 3,
		"use of deprecated function 'blend-paths': use join-paths instead.")
	for _, d := range diags {
		assert.True(t, d.Deprecated)
		assert.NotEqual(t, 4, d.Pos.Line, "join-paths is not deprecated")
		// A Go builtin has no lisp declaration to point at.
		assert.Empty(t, d.Related, "a registered builtin has no source location")
		assert.Empty(t, d.Notes, "no declaration note, and the CLI adds the nolint hint")
	}
}

// TestDeprecated_ExpanderForeignRefsSkipped: with a macro expander configured
// (LintConfig.Env), analysis records references for expanded forms too, and
// those nodes come from the macro's defining file. Linting a file that merely
// calls such a macro must not leak the template's foreign positions into this
// file's diagnostics — and a foreign byte offset must never be tested against
// this file's exemption spans, where it could silently cancel a real finding.
func TestDeprecated_ExpanderForeignRefsSkipped(t *testing.T) {
	dir := t.TempDir()
	lib := writeTempLisp(t, dir, "lib.lisp",
		"(defun old-fn (x) \"Deprecated: gone.\" x)\n"+
			"(defmacro use-old (y) (quasiquote (old-fn (unquote y))))\n")
	caller := writeTempLisp(t, dir, "main.lisp", "(use-old 1)\n(use-old 2)\n")

	l := &Linter{Analyzers: []*Analyzer{AnalyzerDeprecated}}

	// The deprecated use lives in lib.lisp's macro template, not in the
	// calling file: calling a live macro is not itself a deprecated use.
	env, err := newLintEnv()
	require.NoError(t, err)
	diags, err := l.LintFiles(&LintConfig{Workspace: dir, Env: env}, []string{caller})
	require.NoError(t, err)
	for _, d := range diags {
		assert.Equal(t, caller, d.Pos.File, "diagnostic must point at the linted file")
	}
	assertNoDiags(t, diags)

	// Linting the template's own file reports the use there, exactly once.
	env2, err := newLintEnv()
	require.NoError(t, err)
	diags, err = l.LintFiles(&LintConfig{Workspace: dir, Env: env2}, []string{lib})
	require.NoError(t, err)
	require.Len(t, diags, 1)
	assertDiagOnLine(t, diags, 2, "use of deprecated function 'old-fn'")
}

// TestDeprecated_ExpanderDeprecatedMacroCallSites guards the boundary of the
// foreign-reference filter: when the macro itself is deprecated, the use is
// the call site, and analysis records that head reference in the linted file
// before expansion runs. The filter must drop only the expansion's foreign
// nodes, never the call-site references.
func TestDeprecated_ExpanderDeprecatedMacroCallSites(t *testing.T) {
	dir := t.TempDir()
	writeTempLisp(t, dir, "lib.lisp",
		"(defmacro old-mac (y) \"Deprecated: use new-mac.\" (quasiquote (list (unquote y))))\n")
	caller := writeTempLisp(t, dir, "main.lisp", "(old-mac 1)\n(old-mac 2)\n")

	env, err := newLintEnv()
	require.NoError(t, err)
	l := &Linter{Analyzers: []*Analyzer{AnalyzerDeprecated}}
	diags, err := l.LintFiles(&LintConfig{Workspace: dir, Env: env}, []string{caller})
	require.NoError(t, err)
	require.Len(t, diags, 2, "every call site of a deprecated macro is a use")
	assertDiagOnLine(t, diags, 1, "use of deprecated macro 'old-mac'")
	assertDiagOnLine(t, diags, 2, "use of deprecated macro 'old-mac'")
	for _, d := range diags {
		assert.Equal(t, caller, d.Pos.File)
	}
}

// TestDeprecated_ExpanderSameFileDedup: when the macro is defined in the file
// being linted, the template reference and the references the expander
// re-derives at every call site are distinct nodes that all share the
// template's byte offset. One use, one diagnostic — keyed by position, since
// node identity cannot merge nodes from two parses.
func TestDeprecated_ExpanderSameFileDedup(t *testing.T) {
	dir := t.TempDir()
	f := writeTempLisp(t, dir, "main.lisp",
		"(defun old-fn (x) \"Deprecated: gone.\" x)\n"+
			"(defmacro use-old (y) (quasiquote (old-fn (unquote y))))\n"+
			"(use-old 1)\n(use-old 2)\n(use-old 3)\n")

	env, err := newLintEnv()
	require.NoError(t, err)
	l := &Linter{Analyzers: []*Analyzer{AnalyzerDeprecated}}
	diags, err := l.LintFiles(&LintConfig{Workspace: dir, Env: env}, []string{f})
	require.NoError(t, err)
	require.Len(t, diags, 1)
	assertDiagOnLine(t, diags, 2, "use of deprecated function 'old-fn'")
}

// TestDeprecated_RegistryBuiltin_NoDocstring guards the other half of the
// elpsutil change: a builtin built with Function (no docs) must stay clean.
func TestDeprecated_RegistryBuiltin_NoDocstring(t *testing.T) {
	reg := deprecatedTestRegistry(t)
	dir := t.TempDir()
	file := writeTempLisp(t, dir, "phylum.lisp", "(substrate:undocumented 1)\n")

	l := &Linter{Analyzers: []*Analyzer{AnalyzerDeprecated}}
	diags, err := l.LintFiles(&LintConfig{Workspace: dir, Registry: reg}, []string{file})
	require.NoError(t, err)
	assertNoDiags(t, diags)
}

// deprecatedTestRegistry builds the registry an embedder would pass in
// LintConfig.Registry: a package of Go builtins, one of them deprecated
// through its elpsutil docstring.
func deprecatedTestRegistry(t *testing.T) *lisp.PackageRegistry {
	t.Helper()
	nop := func(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal { return lisp.Nil() }

	env := lisp.NewEnv(nil)
	env.Runtime.Reader = rdparser.NewReader()
	env.Runtime.Stderr = &bytes.Buffer{}
	require.NotEqual(t, lisp.LError, lisp.InitializeUserEnv(env).Type)
	require.NotEqual(t, lisp.LError, lisplib.LoadLibrary(env).Type)

	require.True(t, env.DefinePackage(lisp.Symbol("substrate")).IsNil())
	require.True(t, env.InPackage(lisp.Symbol("substrate")).IsNil())
	env.AddBuiltins(true,
		elpsutil.FunctionDoc("blend-paths", lisp.Formals("a", "b"), nop,
			"Blend two paths.\n\nDeprecated: use join-paths instead."),
		elpsutil.FunctionDoc("join-paths", lisp.Formals("a", "b"), nop,
			"Join two paths."),
		elpsutil.Function("undocumented", lisp.Formals("a"), nop),
	)
	require.True(t, env.InPackage(lisp.String(lisp.DefaultUserPackage)).IsNil())
	return env.Runtime.Registry
}

// TestDeprecated_SpanHelpers covers the degenerate shapes the fuzzer reaches
// but well-formed source does not: a definition whose source offsets were
// never tracked, a quoted list that only looks like a definition, and a
// reference with no offset of its own.
func TestDeprecated_SpanHelpers(t *testing.T) {
	const doc = "Deprecated: use new-fn instead."

	// A defun assembled without any source location. It is deprecated, but it
	// contributes no span, so uses inside it are reported rather than
	// suppressed — the conservative direction.
	untracked := lisp.SExpr([]*lisp.LVal{
		lisp.Symbol("defun"), lisp.Symbol("old-fn"),
		lisp.SExpr([]*lisp.LVal{lisp.Symbol("x")}),
		lisp.String(doc), lisp.Symbol("x"),
	})
	assert.True(t, isDeprecatedDefinition(untracked))
	assert.Empty(t, deprecatedBodySpans([]*lisp.LVal{untracked}),
		"a definition with untracked offsets must contribute no span")

	// Shapes that are not definitions at all.
	quoted := lisp.QExpr([]*lisp.LVal{
		lisp.Symbol("defun"), lisp.Symbol("old-fn"),
		lisp.SExpr([]*lisp.LVal{lisp.Symbol("x")}),
		lisp.String(doc), lisp.Symbol("x"),
	})
	assert.False(t, isDeprecatedDefinition(quoted), "quoted data is not a definition")
	assert.False(t, isDeprecatedDefinition(nil))
	assert.False(t, isDeprecatedDefinition(lisp.String(doc)))
	assert.False(t, isDeprecatedDefinition(lisp.SExpr([]*lisp.LVal{lisp.Symbol("defun")})),
		"a truncated defun must not index past its cells")
	assert.False(t, isDeprecatedDefinition(lisp.SExpr([]*lisp.LVal{
		lisp.Symbol("defun"), lisp.Symbol("f"),
		lisp.SExpr([]*lisp.LVal{}), lisp.Int(1), lisp.Int(2),
	})), "a non-string in the docstring position is not a docstring")

	spans := byteSpans{{start: 10, end: 20}, {start: 30, end: 40}}
	assert.False(t, spans.contains(-1), "an untracked offset is inside nothing")
	assert.False(t, spans.contains(9))
	assert.True(t, spans.contains(10))
	assert.True(t, spans.contains(19))
	assert.False(t, spans.contains(20), "spans are half-open")
	assert.False(t, spans.contains(25))
	assert.True(t, spans.contains(39))
	assert.False(t, spans.contains(100))
	assert.False(t, byteSpans(nil).contains(5))
}

// --- unused-nolint ---

func TestUnusedNolint_Unused(t *testing.T) {
	// "; nolint:set-usage" on a line with no set-usage finding
	source := "(+ 1 2) ; nolint:set-usage\n"
	diags := lintSource(t, source)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "does not suppress any diagnostic")
	assert.Equal(t, "unused-nolint", diags[0].Analyzer)
	assert.Equal(t, SeverityWarning, diags[0].Severity)
}

func TestUnusedNolint_Used(t *testing.T) {
	// "; nolint:set-usage" that actually suppresses a finding — no warning
	source := "(set 'x 1)\n(set 'x 2) ; nolint:set-usage\n"
	diags := lintSource(t, source)
	// Should have no diagnostics: set-usage is suppressed, nolint is used
	assertNoDiags(t, diags)
}

func TestUnusedNolint_UnknownAnalyzer(t *testing.T) {
	// The "; nolint" directive references a non-existent analyzer
	source := "(+ 1 2) ; nolint:nonexistent\n"
	diags := lintSource(t, source)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "unknown analyzer")
	assertHasDiag(t, diags, "nonexistent")
	assert.Equal(t, "unused-nolint", diags[0].Analyzer)
}

func TestUnusedNolint_SuppressAllUnused(t *testing.T) {
	// bare ; nolint on a clean line
	source := "(+ 1 2) ; nolint\n"
	diags := lintSource(t, source)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "does not suppress any diagnostic")
	assert.Equal(t, "unused-nolint", diags[0].Analyzer)
}

func TestUnusedNolint_SuppressAllUsed(t *testing.T) {
	// bare ; nolint that actually suppresses something — no warning
	source := "(if true 1) ; nolint\n"
	diags := lintSource(t, source)
	assertNoDiags(t, diags)
}

func TestUnusedNolint_SelfSuppression(t *testing.T) {
	// ; nolint:unused-nolint should suppress itself
	source := "(+ 1 2) ; nolint:unused-nolint\n"
	diags := lintSource(t, source)
	assertNoDiags(t, diags)
}

func TestUnusedNolint_HasNotes(t *testing.T) {
	source := "(+ 1 2) ; nolint:set-usage\n"
	diags := lintSource(t, source)
	require.Len(t, diags, 1)
	require.Len(t, diags[0].Notes, 2)
	assert.Contains(t, diags[0].Notes[0], "remove")
	assert.Contains(t, diags[0].Notes[1], "unused-nolint")
}

func TestUnusedNolint_MixedKnownUnknown(t *testing.T) {
	// Directive with a real analyzer that suppresses nothing + an unknown name
	source := "(+ 1 2) ; nolint:set-usage,bogus-check\n"
	diags := lintSource(t, source)
	assert.Len(t, diags, 1)
	// Should mention unknown because bogus-check doesn't exist
	assertHasDiag(t, diags, "unknown analyzer")
	assertHasDiag(t, diags, "bogus-check")
	// Known analyzer should NOT appear in the unknown message
	assert.NotContains(t, diags[0].Message, "set-usage")
}

// An embedder's check that did not run is not a typo, and a directive that
// names only such checks is not stale: the check had no chance to fire.
func TestUnusedNolint_KnownAnalyzers(t *testing.T) {
	mine := &Analyzer{Name: "mine", Run: func(*Pass) error { return nil }}
	other := &Analyzer{Name: "other", Run: func(*Pass) error { return nil }}
	const unused = "nolint directive does not suppress any diagnostic"
	for _, tt := range []struct {
		name      string
		directive string
		analyzers []*Analyzer
		want      []string
	}{
		{"it did not run", "nolint:mine", append(DefaultAnalyzers(), other), nil},
		{"it ran", "nolint:mine", append(DefaultAnalyzers(), mine, other), []string{unused}},
		{"another named check ran", "nolint:mine,other", append(DefaultAnalyzers(), other), []string{unused}},
		{"a typo beside it", "nolint:mine,typo", append(DefaultAnalyzers(), other),
			[]string{"nolint directive references unknown analyzer(s): typo"}},
		// A bare directive may have suppressed the check that did not run.
		{"bare", "nolint", append(DefaultAnalyzers(), other), nil},
		{"bare, all ran", "nolint", append(DefaultAnalyzers(), mine, other), []string{unused}},
	} {
		t.Run(tt.name, func(t *testing.T) {
			l := &Linter{Analyzers: tt.analyzers, Known: []*Analyzer{mine, other}}
			diags, err := l.LintFile([]byte("(+ 1 2) ; "+tt.directive), "test.lisp")
			require.NoError(t, err)
			var got []string
			for _, d := range diags {
				got = append(got, d.Message)
			}
			assert.Equal(t, tt.want, got)
		})
	}
}

func TestUnusedNolint_PartiallyUsed(t *testing.T) {
	// Directive suppresses if-arity but also lists a non-existent check.
	// The directive IS used (it suppresses if-arity), so no warning.
	// This is a deliberate design choice: when a directive successfully
	// suppresses at least one diagnostic, we don't warn about unused names
	// in the same directive. This avoids noise when an analyzer is only
	// sometimes triggered (e.g., a nolint that covers two checks but only
	// one fires on any given run).
	source := "(if true 1) ; nolint:if-arity,bogus-check\n"
	diags := lintSource(t, source)
	assertNoDiags(t, diags)
}

func TestUnusedNolint_MalformedDirective(t *testing.T) {
	// "; nolint-if-arity" is NOT a valid nolint directive (missing colon separator).
	// It should be ignored, so the if-arity finding is not suppressed.
	source := "(if true 1) ; nolint-if-arity\n"
	diags := lintSource(t, source)
	assertHasDiag(t, diags, "too few")
}

func TestUnusedNolint_Position(t *testing.T) {
	// Verify the reported position points to the nolint comment, not the expression
	source := "(+ 1 2) ; nolint:set-usage\n"
	diags := lintSource(t, source)
	require.Len(t, diags, 1)
	assert.Equal(t, 1, diags[0].Pos.Line)
	assert.Positive(t, diags[0].Pos.Col, "should point to the nolint comment, not column 0")
}

func TestUnusedNolint_MultipleDirectives_MixedUsage(t *testing.T) {
	// Used nolint on line 1, unused nolint on line 2
	source := "(if true 1) ; nolint:if-arity\n(+ 1 2) ; nolint:set-usage\n"
	diags := lintSource(t, source)
	assert.Len(t, diags, 1)
	assert.Equal(t, 2, diags[0].Pos.Line) // only the unused one
	assert.Equal(t, "unused-nolint", diags[0].Analyzer)
}

// --- unused-nolint: semantic mode handling ---

func TestUnusedNolint_SemanticNolintInSyntacticMode(t *testing.T) {
	// "; nolint:unused-function" in syntactic mode (no semantics) should NOT
	// produce an unused-nolint warning — the analyzer is semantic-only.
	source := "(defun incr (x) (+ x 1)) ; nolint:unused-function\n"
	diags := lintSource(t, source)
	assertNoDiags(t, diags)
}

func TestUnusedNolint_AllSemanticAnalyzersInSyntacticMode(t *testing.T) {
	// Derive names dynamically from DefaultAnalyzers() to prevent drift.
	for _, a := range DefaultAnalyzers() {
		if !a.Semantic {
			continue
		}
		t.Run(a.Name, func(t *testing.T) {
			source := fmt.Sprintf("(+ 1 2) ; nolint:%s\n", a.Name)
			diags := lintSource(t, source)
			assertNoDiags(t, diags)
		})
	}
}

func TestUnusedNolint_MultipleSemanticNamesInSyntacticMode(t *testing.T) {
	// "; nolint:unused-function,user-arity" — both semantic, should be tolerated
	source := "(+ 1 2) ; nolint:unused-function,user-arity\n"
	diags := lintSource(t, source)
	assertNoDiags(t, diags)
}

func TestUnusedNolint_MixedSemanticSyntacticInSyntacticMode(t *testing.T) {
	// "; nolint:unused-function,set-usage" in syntactic mode — set-usage is
	// a syntactic analyzer that didn't fire, so the directive is not
	// purely semantic. Should still warn.
	source := "(+ 1 2) ; nolint:unused-function,set-usage\n"
	diags := lintSource(t, source)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "does not suppress any diagnostic")
}

func TestUnusedNolint_BareNolintInSyntacticModeStillWarns(t *testing.T) {
	// Bare ; nolint on a clean line should still warn — it's not targeted
	// at a specific semantic analyzer.
	source := "(+ 1 2) ; nolint\n"
	diags := lintSource(t, source)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "does not suppress any diagnostic")
}

// TestUnusedNolint_ChecksFilterDoesNotFlagKnown pins that narrowing the
// analyzer set (--checks) does not turn every other file's nolint directives
// into "unused" warnings. if-arity is a valid name; it simply never ran, so
// the directive cannot be shown to be stale.
func TestUnusedNolint_ChecksFilterDoesNotFlagKnown(t *testing.T) {
	source := "(+ 1 2) ; nolint:if-arity\n"
	l := &Linter{Analyzers: []*Analyzer{AnalyzerSetUsage}}
	diags, err := l.LintFile([]byte(source), "test.lisp")
	require.NoError(t, err)
	assertNoDiags(t, diags)
}

// TestUnusedNolint_ChecksFilterDoesNotFlagBare pins the same for a bare
// ; nolint directive: it suppresses every analyzer, so on a narrowed run it
// can never be shown to be stale.
func TestUnusedNolint_ChecksFilterDoesNotFlagBare(t *testing.T) {
	source := "(+ 1 2) ; nolint\n"
	l := &Linter{Analyzers: []*Analyzer{AnalyzerSetUsage}}
	diags, err := l.LintFile([]byte(source), "test.lisp")
	require.NoError(t, err)
	assertNoDiags(t, diags)
}

// TestUnusedNolint_FullRunStillFlagsStale pins that the narrowed-run
// exemption does not weaken the check on a normal, full run.
func TestUnusedNolint_FullRunStillFlagsStale(t *testing.T) {
	source := "(+ 1 2) ; nolint:if-arity\n"
	l := &Linter{Analyzers: DefaultAnalyzers()}
	diags, err := l.LintFile([]byte(source), "test.lisp")
	require.NoError(t, err)
	assertHasDiag(t, diags, "does not suppress any diagnostic")
}

// TestUnusedNolint_ChecksFilterFlagsPartiallyEnabled pins that a directive
// naming at least one analyzer that DID run is still evaluated normally.
func TestUnusedNolint_ChecksFilterFlagsPartiallyEnabled(t *testing.T) {
	source := "(+ 1 2) ; nolint:set-usage,if-arity\n"
	l := &Linter{Analyzers: []*Analyzer{AnalyzerSetUsage}}
	diags, err := l.LintFile([]byte(source), "test.lisp")
	require.NoError(t, err)
	assertHasDiag(t, diags, "does not suppress any diagnostic")
}

func TestUnusedNolint_ChecksFilterStillFlagsUnknown(t *testing.T) {
	// A truly unknown analyzer name should still be flagged with --checks.
	source := "(+ 1 2) ; nolint:totally-fake\n"
	l := &Linter{Analyzers: []*Analyzer{AnalyzerSetUsage}}
	diags, err := l.LintFile([]byte(source), "test.lisp")
	require.NoError(t, err)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "unknown analyzer")
}

func TestDefaultAnalyzers_SemanticField(t *testing.T) {
	semanticNames := map[string]bool{
		"unused-variable":      true,
		"unused-function":      true,
		"undefined-symbol":     true,
		"shadowing":            true,
		"user-arity":           true,
		"duplicate-definition": true,
		"deprecated":           true,
	}
	for _, a := range DefaultAnalyzers() {
		if semanticNames[a.Name] {
			assert.True(t, a.Semantic, "%s should have Semantic: true", a.Name)
		} else {
			assert.False(t, a.Semantic, "%s should have Semantic: false", a.Name)
		}
	}
}

// --- LintFiles ---

// writeTempLisp creates a .lisp file in dir and returns its path.
func writeTempLisp(t *testing.T, dir, name, content string) string {
	t.Helper()
	path := filepath.Join(dir, name)
	err := os.WriteFile(path, []byte(content), 0o600)
	require.NoError(t, err)
	return path
}

func TestLintFiles_NilConfig_SyntacticOnly(t *testing.T) {
	dir := t.TempDir()
	f := writeTempLisp(t, dir, "test.lisp", "(if true 1)")

	l := &Linter{Analyzers: DefaultAnalyzers()}
	diags, err := l.LintFiles(nil, []string{f})
	require.NoError(t, err)
	// if-arity should fire (syntactic check)
	assertHasDiag(t, diags, "if")
}

func TestLintFiles_EmptyWorkspace_SyntacticOnly(t *testing.T) {
	dir := t.TempDir()
	f := writeTempLisp(t, dir, "test.lisp", "(if true 1)")

	l := &Linter{Analyzers: DefaultAnalyzers()}
	// Empty workspace string means no semantic analysis
	diags, err := l.LintFiles(&LintConfig{}, []string{f})
	require.NoError(t, err)
	assertHasDiag(t, diags, "if")
}

func TestLintFiles_WithWorkspace_SemanticChecks(t *testing.T) {
	dir := t.TempDir()
	// File A defines and exports a function
	writeTempLisp(t, dir, "a.lisp", `(in-package 'mylib)
(defun helper (x) (+ x 1))
(export 'helper)`)
	// File B uses the function from mylib
	b := writeTempLisp(t, dir, "b.lisp", `(use-package 'mylib)
(helper 42)`)

	l := &Linter{Analyzers: []*Analyzer{AnalyzerUndefinedSymbol}}
	diags, err := l.LintFiles(&LintConfig{Workspace: dir}, []string{b})
	require.NoError(t, err)
	// helper should resolve via workspace scanning — no undefined-symbol
	assertNoDiags(t, diags)
}

func TestLintFiles_Registry_ResolvesEmbedderSymbols(t *testing.T) {
	dir := t.TempDir()
	// File calls a function that only exists in the embedder registry
	f := writeTempLisp(t, dir, "test.lisp", `(use-package 'embedder)
(embedder-fn 1 2 3)`)

	// Build a registry with the embedder package
	env := lisp.NewEnv(nil)
	lisp.InitializeUserEnv(env)
	pkg := env.Runtime.Registry.DefinePackage("embedder")
	pkg.Put(lisp.Symbol("embedder-fn"), lisp.Fun("embedder-fn",
		lisp.Formals("a", "b", "c"),
		func(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
			return lisp.Nil()
		}))
	pkg.Export("embedder-fn")

	l := &Linter{Analyzers: []*Analyzer{AnalyzerUndefinedSymbol}}
	diags, err := l.LintFiles(&LintConfig{
		Workspace: dir,
		Registry:  env.Runtime.Registry,
	}, []string{f})
	require.NoError(t, err)
	// embedder-fn should resolve via registry — no undefined-symbol
	assertNoDiags(t, diags)
}

func TestLintFiles_Registry_WithoutWorkspace_NoSemanticAnalysis(t *testing.T) {
	dir := t.TempDir()
	f := writeTempLisp(t, dir, "test.lisp", `(unknown-fn 1 2)`)

	env := lisp.NewEnv(nil)
	lisp.InitializeUserEnv(env)

	l := &Linter{Analyzers: []*Analyzer{AnalyzerUndefinedSymbol}}
	// Registry is set but workspace is empty — semantic analysis is disabled
	diags, err := l.LintFiles(&LintConfig{
		Registry: env.Runtime.Registry,
	}, []string{f})
	require.NoError(t, err)
	// No semantic analysis → undefined-symbol is a no-op
	assertNoDiags(t, diags)
}

func TestLintFiles_MultipleFiles(t *testing.T) {
	dir := t.TempDir()
	f1 := writeTempLisp(t, dir, "a.lisp", "(if true 1)")
	f2 := writeTempLisp(t, dir, "b.lisp", "(if true 1)")

	l := &Linter{Analyzers: []*Analyzer{AnalyzerIfArity}}
	diags, err := l.LintFiles(nil, []string{f1, f2})
	require.NoError(t, err)
	assert.Len(t, diags, 2, "should report one diagnostic per file")
}

func TestLintFiles_FileNotFound(t *testing.T) {
	l := &Linter{Analyzers: DefaultAnalyzers()}
	_, err := l.LintFiles(nil, []string{"/nonexistent/file.lisp"})
	require.Error(t, err)
}

func TestLintFiles_UnusedFunction_CrossFileQuasiquoteTemplate(t *testing.T) {
	// End-to-end: a non-exported function referenced via qualified symbol
	// in another file's quasiquote template must not be flagged as unused.
	// This is the def-app-route pattern where the helper is internal.
	dir := t.TempDir()

	writeTempLisp(t, dir, "macro.lisp", `(in-package 'myapp)
(use-package 'helpers)
(export 'my-macro)
(defmacro my-macro (name)
  (quasiquote
    (begin
      (helpers:do-work)
      (unquote name))))`)

	// do-work is NOT exported — forces reliance on cross-file WorkspaceRefs.
	helpers := writeTempLisp(t, dir, "helpers.lisp", `(in-package 'helpers)
(defun do-work () 42)`)

	l := &Linter{Analyzers: []*Analyzer{AnalyzerUnusedFunction}}
	diags, err := l.LintFiles(&LintConfig{Workspace: dir}, []string{helpers})
	require.NoError(t, err)
	assertNoDiags(t, diags)
}

func TestLintFiles_UnusedFunction_CrossFileBareFile(t *testing.T) {
	// End-to-end: the real phylum pattern — helpers.lisp is a bare file
	// (no in-package) that inherits the package from DefaultPackage.
	// main.lisp's macro references myapp:do-work in its quasiquote template.
	dir := t.TempDir()

	writeTempLisp(t, dir, "main.lisp", `(in-package 'myapp)
(load-file "helpers.lisp")

(export 'my-macro)
(defmacro my-macro (name)
  (quasiquote
    (begin
      (myapp:do-work)
      (unquote name))))`)

	// Bare file — no (in-package). Inherits 'myapp via load-file from main.lisp.
	helpers := writeTempLisp(t, dir, "helpers.lisp", `(defun do-work () 42)`)

	l := &Linter{Analyzers: []*Analyzer{AnalyzerUnusedFunction}}
	diags, err := l.LintFiles(&LintConfig{Workspace: dir}, []string{helpers})
	require.NoError(t, err)
	assertNoDiags(t, diags)
}

// TestLintFiles_UndefinedSymbol_BareFileLoadContext covers #811: a file
// without in-package runs in the package of the file that loads it, so its
// definitions must resolve there. Each case runs with relative paths (as
// "elps lint --workspace=. main.lisp b.lisp" gives them) and with absolute
// paths, and both must give the same result.
func TestLintFiles_UndefinedSymbol_BareFileLoadContext(t *testing.T) {
	tests := []struct {
		name  string
		files map[string]string
		// undefined lists the names that must be reported as undefined.
		undefined []string
	}{
		{
			name: "bare file used from loader",
			files: map[string]string{
				"main.lisp": "(in-package 'app)\n(load-file \"b.lisp\")\n(defun f () (g))\n",
				"b.lisp":    "(defun g () 1)\n",
			},
		},
		{
			name: "loader used from bare file",
			files: map[string]string{
				"main.lisp": "(in-package 'app)\n(defun f () 1)\n(load-file \"b.lisp\")\n",
				"b.lisp":    "(defun g () (f))\n",
			},
		},
		{
			name: "nested load of bare files",
			files: map[string]string{
				"main.lisp": "(in-package 'app)\n(load-file \"b.lisp\")\n(defun f () (h))\n",
				"b.lisp":    "(load-file \"c.lisp\")\n(defun g () (h))\n",
				"c.lisp":    "(defun h () 1)\n",
			},
		},
		{
			name: "own in-package overrides loader",
			files: map[string]string{
				"main.lisp": "(in-package 'app)\n(load-file \"b.lisp\")\n(defun f () (g))\n",
				"b.lisp":    "(in-package 'other)\n(defun g () 1)\n",
			},
			undefined: []string{"g"},
		},
		{
			name: "bare file loaded from another package",
			files: map[string]string{
				"main.lisp": "(in-package 'app)\n(load-file \"sub.lisp\")\n",
				"sub.lisp":  "(in-package 'other)\n(defun k () 1)\n(load-file \"c.lisp\")\n(defun s () (h))\n",
				"c.lisp":    "(defun h () (k))\n",
			},
		},
		{
			name: "bare file loaded from another package does not see main package",
			files: map[string]string{
				"main.lisp": "(in-package 'app)\n(defun f () 1)\n(load-file \"sub.lisp\")\n",
				"sub.lisp":  "(in-package 'other)\n(load-file \"c.lisp\")\n",
				"c.lisp":    "(defun h () (f))\n",
			},
			undefined: []string{"f"},
		},
		{
			name: "bare file not in load tree falls back to main package",
			files: map[string]string{
				"main.lisp": "(in-package 'app)\n(defun f () (g))\n",
				"b.lisp":    "(defun g () 1)\n",
			},
		},
		{
			name: "unknown name is still reported",
			files: map[string]string{
				"main.lisp": "(in-package 'app)\n(load-file \"b.lisp\")\n(defun f () (missing))\n",
				"b.lisp":    "(defun g () 1)\n",
			},
			undefined: []string{"missing"},
		},
	}
	for _, tc := range tests {
		for _, relative := range []bool{true, false} {
			t.Run(fmt.Sprintf("%s/relative=%v", tc.name, relative), func(t *testing.T) {
				dir := t.TempDir()
				var files []string
				for name, src := range tc.files {
					writeTempLisp(t, dir, name, src)
					files = append(files, name)
				}
				sort.Strings(files)
				workspace := "."
				if relative {
					t.Chdir(dir)
				} else {
					workspace = dir
					for i, f := range files {
						files[i] = filepath.Join(dir, f)
					}
				}

				l := &Linter{Analyzers: []*Analyzer{AnalyzerUndefinedSymbol}}
				diags, err := l.LintFiles(&LintConfig{Workspace: workspace}, files)
				require.NoError(t, err)
				var got []string
				for _, d := range diags {
					got = append(got, strings.TrimPrefix(d.Message, "undefined symbol: "))
				}
				assert.ElementsMatch(t, tc.undefined, got, "diagnostics: %v", diags)
			})
		}
	}
}

func TestBuildAnalysisConfig_Basic(t *testing.T) {
	dir := t.TempDir()
	writeTempLisp(t, dir, "lib.lisp", `(defun my-fn () 42)
(export 'my-fn)`)

	cfg, err := BuildAnalysisConfig(&LintConfig{Workspace: dir})
	require.NoError(t, err)
	require.NotNil(t, cfg)

	// Should have workspace globals
	assert.NotEmpty(t, cfg.ExtraGlobals)

	// Should have stdlib package exports
	assert.NotNil(t, cfg.PackageExports)
}

func TestBuildAnalysisConfig_WithRegistry(t *testing.T) {
	dir := t.TempDir()
	writeTempLisp(t, dir, "lib.lisp", `(defun my-fn () 42)
(export 'my-fn)`)

	env := lisp.NewEnv(nil)
	lisp.InitializeUserEnv(env)
	ccPkg := env.Runtime.Registry.DefinePackage("cc")
	ccPkg.Put(lisp.Symbol("storage-put"), lisp.Fun("storage-put",
		lisp.Formals("key", "value"),
		func(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
			return lisp.Nil()
		}))
	ccPkg.Export("storage-put")

	cfg, err := BuildAnalysisConfig(&LintConfig{
		Workspace: dir,
		Registry:  env.Runtime.Registry,
	})
	require.NoError(t, err)

	// cc package should appear in PackageExports from the registry
	ccSyms, ok := cfg.PackageExports["cc"]
	require.True(t, ok, "cc package should be in PackageExports")
	var names []string
	for _, s := range ccSyms {
		names = append(names, s.Name)
	}
	assert.Contains(t, names, "storage-put")
}

func TestBuildAnalysisConfig_StdlibExportsOverride(t *testing.T) {
	dir := t.TempDir()
	writeTempLisp(t, dir, "lib.lisp", "(+ 1 2)")

	custom := map[string][]analysis.ExternalSymbol{
		"custom-pkg": {
			{Name: "custom-fn", Kind: analysis.SymFunction},
		},
	}

	cfg, err := BuildAnalysisConfig(&LintConfig{
		Workspace:     dir,
		StdlibExports: custom,
	})
	require.NoError(t, err)

	// Should use custom exports, not load stdlib
	_, ok := cfg.PackageExports["custom-pkg"]
	assert.True(t, ok, "custom-pkg should be in PackageExports")
}

func TestBuildAnalysisConfig_Excludes(t *testing.T) {
	dir := t.TempDir()

	// File A exports "helper".
	writeTempLisp(t, dir, "lib.lisp", `
(defun helper () 1)
(export 'helper)
`)
	// File B (generated) also exports "helper" — would cause duplicate-definition.
	writeTempLisp(t, dir, "generated.lisp", `
(defun helper () 1)
(export 'helper)
`)

	// Without excludes: both files contribute symbols.
	cfgAll, err := BuildAnalysisConfig(&LintConfig{
		Workspace:     dir,
		StdlibExports: map[string][]analysis.ExternalSymbol{},
	})
	require.NoError(t, err)
	countAll := 0
	for _, sym := range cfgAll.ExtraGlobals {
		if sym.Name == "helper" {
			countAll++
		}
	}

	// With excludes: generated.lisp is excluded.
	cfgExcluded, err := BuildAnalysisConfig(&LintConfig{
		Workspace:     dir,
		Excludes:      []string{"generated.lisp"},
		StdlibExports: map[string][]analysis.ExternalSymbol{},
	})
	require.NoError(t, err)
	countExcluded := 0
	for _, sym := range cfgExcluded.ExtraGlobals {
		if sym.Name == "helper" {
			countExcluded++
		}
	}

	assert.Greater(t, countAll, countExcluded, "excluding a file should reduce symbols")
	assert.Equal(t, 1, countExcluded, "only one helper should remain after excluding generated.lisp")
}

// TestBuildAnalysisConfig_DoesNotMutateStdlibExports is the regression test for
// issue #437. BuildAnalysisConfig aliased the caller's LintConfig.StdlibExports
// map and appended registry and workspace exports straight into it, so a map an
// embedder kept around — which the field's doc comment explicitly invites —
// silently acquired symbols from whatever workspace was last linted, and
// accumulated a fresh duplicate of each on every call.
func TestBuildAnalysisConfig_DoesNotMutateStdlibExports(t *testing.T) {
	dir := t.TempDir()
	writeTempLisp(t, dir, "ws.lisp", `
(in-package 'mypkg)
(export 'my-workspace-fn)
(defun my-workspace-fn () 1)
`)

	shared := map[string][]analysis.ExternalSymbol{
		"custom-pkg": {{Name: "custom-fn", Kind: analysis.SymFunction}},
	}

	cfg1, err := BuildAnalysisConfig(&LintConfig{Workspace: dir, StdlibExports: shared})
	require.NoError(t, err)
	// The workspace symbol must reach the analysis config...
	require.Contains(t, cfg1.PackageExports, "mypkg",
		"workspace exports should be merged into the returned config")

	// ...without reaching the caller's map.
	assert.NotContains(t, shared, "mypkg",
		"workspace exports leaked into the caller's StdlibExports map")
	assert.Len(t, shared, 1, "caller's StdlibExports map gained packages")
	assert.Len(t, shared["custom-pkg"], 1, "caller's slice gained symbols")

	cfg2, err := BuildAnalysisConfig(&LintConfig{Workspace: dir, StdlibExports: shared})
	require.NoError(t, err)
	assert.Len(t, cfg2.PackageExports["mypkg"], len(cfg1.PackageExports["mypkg"]),
		"repeated calls accumulated duplicate workspace symbols")
	assert.Len(t, shared["custom-pkg"], 1,
		"repeated calls accumulated symbols in the caller's map")
}

// TestBuildAnalysisConfig_DoesNotMutateStdlibExportsBackingArray covers the
// inner half of issue #437: even with the map copied, appending to a borrowed
// slice that has spare capacity writes through into the caller's backing array
// — the same shape as #364.
func TestBuildAnalysisConfig_DoesNotMutateStdlibExportsBackingArray(t *testing.T) {
	dir := t.TempDir()
	writeTempLisp(t, dir, "ws.lisp", `
(in-package 'mypkg)
(export 'my-workspace-fn)
(defun my-workspace-fn () 1)
`)

	// Length 1, capacity 4: an append targets the caller's spare slots.
	syms := make([]analysis.ExternalSymbol, 1, 4)
	syms[0] = analysis.ExternalSymbol{Name: "caller-fn", Kind: analysis.SymFunction}
	shared := map[string][]analysis.ExternalSymbol{"mypkg": syms}

	_, err := BuildAnalysisConfig(&LintConfig{Workspace: dir, StdlibExports: shared})
	require.NoError(t, err)

	for i, sym := range syms[0:cap(syms)] {
		if i == 0 {
			continue // the caller's own symbol, asserted below
		}
		assert.Empty(t, sym.Name,
			"BuildAnalysisConfig wrote into the caller's spare slice capacity at index %d", i)
	}
	assert.Equal(t, "caller-fn", syms[0].Name, "caller's own symbol was overwritten")
}

// with-cleanup-forms catches the two degenerate spec lists.  The bare-symbol
// case is the more valuable: it is the missing-paren mistake, and unlike the
// empty list it produces a program that looks correct and behaves correctly
// right up until the body signals.

func TestWithCleanupForms_EmptySpec(t *testing.T) {
	diags := lintCheck(t, AnalyzerWithCleanupForms, `(with-cleanup () (do-work))`)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "no cleanup forms")
	assertDiagOnLine(t, diags, 1, "no cleanup forms")
}

// (with-cleanup (release h) ...) parses as a spec list of two BARE SYMBOLS,
// neither of which does anything -- so the release silently never happens.
func TestWithCleanupForms_MissingParens(t *testing.T) {
	diags := lintCheck(t, AnalyzerWithCleanupForms, `(with-cleanup (release h) (do-work))`)
	assert.Len(t, diags, 2, "both bare symbols should be reported")
	assertHasDiag(t, diags, "bare symbol")
	assertHasDiag(t, diags, "missing parentheses?")
}

func TestWithCleanupForms_Negative(t *testing.T) {
	assertNoDiags(t, lintCheck(t, AnalyzerWithCleanupForms,
		`(with-cleanup ((release h)) (do-work))`))
	assertNoDiags(t, lintCheck(t, AnalyzerWithCleanupForms,
		`(with-cleanup ((release h) (log 'done)) (acquire h) (work) (more))`))
}

// Zero arguments is an arity error, which builtin-arity already reports.
// This analyzer stays quiet rather than double-reporting the same line.
func TestWithCleanupForms_LeavesArityToArityCheck(t *testing.T) {
	assertNoDiags(t, lintCheck(t, AnalyzerWithCleanupForms, `(with-cleanup)`))
	assertHasDiag(t, lintCheck(t, AnalyzerBuiltinArity, `(with-cleanup)`),
		"requires at least 1 argument")
}

func TestWithCleanupForms_Nolint(t *testing.T) {
	assertNoDiags(t, lintCheck(t, AnalyzerWithCleanupForms,
		`(with-cleanup () (do-work)) ; nolint:with-cleanup-forms`))
}

// --- shadowing: refinement vs. a second meaning (elps#559) ---

func TestShadowing_Negative_RefinesShadowedParam(t *testing.T) {
	// The defaulting idiom: the local is computed FROM the parameter it
	// shadows, so the name keeps one meaning, progressively narrowed. ELPS
	// gives no other way to default an &optional argument.
	source := `(defun foo (&optional ctx) (let* ([ctx (or ctx 1)]) ctx))`
	diags := lintCheckSemantic(t, AnalyzerShadowing, source)
	assertNoDiags(t, diags)
}

func TestShadowing_Negative_RefinesShadowedNested(t *testing.T) {
	// Same shape one level deeper, and through a call rather than `or`.
	source := `(defun foo (xs) (let ([xs (map 'list to-string xs)]) xs))`
	diags := lintCheckSemantic(t, AnalyzerShadowing, source)
	assertNoDiags(t, diags)
}

func TestShadowing_Positive_UnrelatedInitStillReported(t *testing.T) {
	// The refinement carve-out must NOT swallow a binding that gives the
	// name an unrelated value -- this is the shape that actually hides
	// something, and it is what substrate's `[min (determine-min)]` looks
	// like.
	source := `(defun foo (&optional ctx) (let* ([ctx (sorted-map)]) ctx))`
	diags := lintCheckSemantic(t, AnalyzerShadowing, source)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "ctx")
}

func TestShadowing_Positive_ParamIsNeverRefinement(t *testing.T) {
	// Parameters carry no initialiser, so the carve-out cannot reach them:
	// an inner lambda parameter shadowing an outer one is still reported.
	source := `(defun foo (x) (lambda (x) x))`
	diags := lintCheckSemantic(t, AnalyzerShadowing, source)
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "x")
}

func TestShadowing_Severity_HidingABuiltinIsAWarning(t *testing.T) {
	// While this binding is in scope a call to (car ...) resolves to the
	// local, which is a different category of problem from shadowing a
	// local name -- so it is a warning, not info.
	source := `(defun foo () (let ([car 1]) car))`
	diags := lintCheckSemantic(t, AnalyzerShadowing, source)
	require.Len(t, diags, 1)
	assert.Equal(t, SeverityWarning, diags[0].Severity,
		"hiding a builtin should outrank shadowing a local")
	require.NotEmpty(t, diags[0].Notes)
	assert.Contains(t, diags[0].Notes[0], "resolves to it rather than to the builtin",
		"the note should say what actually goes wrong, not just 'rename it'")
}

func TestShadowing_Severity_HidingALocalStaysInfo(t *testing.T) {
	source := `(defun foo (x) (let ([x 2]) x))`
	diags := lintCheckSemantic(t, AnalyzerShadowing, source)
	require.Len(t, diags, 1)
	assert.Equal(t, SeverityInfo, diags[0].Severity)
}

// --- shadowing: the carve-out must not reach the hazards (review of #560) ---

func TestShadowing_Positive_RefinementDoesNotSilenceABuiltin(t *testing.T) {
	// The refinement carve-out is only coherent for a VALUE. Here nothing is
	// narrowed: the body's (car xs) applies an element as a function. An
	// earlier revision of #560 ran the carve-out before the severity split
	// and silenced exactly this.
	source := `(defun foo (xs) (let ([car (car xs)]) (car xs)))`
	diags := lintCheckSemantic(t, AnalyzerShadowing, source)
	require.Len(t, diags, 1)
	assert.Equal(t, SeverityWarning, diags[0].Severity)
	assertHasDiag(t, diags, "car")
}

func TestShadowing_Positive_QuotedIsNotARefinement(t *testing.T) {
	// 'x is data, not a narrowed value -- the binding gives the name a second
	// meaning and must still be reported.
	//
	// The shadowed name here is a PARAMETER on purpose. With a callable the
	// carve-out is skipped wholesale, so a builtin-shadowing case would pass
	// this test without the quote logic ever running.
	source := `(defun foo (x) (let ([x 'x]) x))`
	diags := lintCheckSemantic(t, AnalyzerShadowing, source)
	require.Len(t, diags, 1)
	assert.Equal(t, SeverityInfo, diags[0].Severity)
	assertHasDiag(t, diags, "x")
}

func TestShadowing_Severity_HidingAUserFunctionIsAWarning(t *testing.T) {
	// (helper 1) applies the integer 2. Nothing about that is milder because
	// the callee is user-defined rather than a builtin.
	source := `(defun helper (x) x)
(defun foo () (let ([helper 2]) (helper 1)))`
	diags := lintCheckSemantic(t, AnalyzerShadowing, source)
	require.Len(t, diags, 1)
	assert.Equal(t, SeverityWarning, diags[0].Severity,
		"hiding a user-defined function is the same hazard as hiding a builtin")
}

func TestPackageBuiltinsMigration(t *testing.T) {
	var analyzer *Analyzer
	for _, candidate := range DefaultAnalyzers() {
		if candidate.Name == "package-builtins" {
			analyzer = candidate
		}
	}
	require.NotNil(t, analyzer, "package-builtins migration diagnostic must be registered")
	for _, tc := range []struct{ source, message string }{
		{`(export '(a 1 b))`, "export expects"},
		{`(export 'a '(b (1)))`, "export expects"},
		{`(export 'qe:f)`, "unqualified"},
		{`(lisp:export "qe:f")`, "unqualified"},
		{`(export (quote (a qe:f)))`, "unqualified"},
		{`(in-package (quote 1))`, "package name"},
		{`(in-package (lisp:quote 1))`, "package name"},
		{`(let ((quote (lambda (x) "valid-name"))) (in-package (lisp:quote 1)))`, "package name"},
		{`(in-package 'p 1)`, "documentation arguments must be strings"},
		{`(in-package "")`, "package name"},
		{`(in-package "a:b")`, "package name"},
		{`(in-package ':kw)`, "package name"},
		{`(use-package ':kw)`, "package name"},
		{`(use-package "1abc")`, "package name"},
	} {
		t.Run(tc.source, func(t *testing.T) {
			diags := lintCheck(t, analyzer, tc.source)
			require.Len(t, diags, 1)
			assertDiagOnLine(t, diags, 1, tc.message)
		})
	}
	for _, source := range []string{
		`(export '(a b))`, `(export "a")`, `(export '(a (b)))`,
		`(export 'never-defined)`, `(in-package 'p "doc")`, `(in-package "valid-name")`,
		`(in-package "+1")`, `(in-package "--")`, `(in-package "éλ")`,
		`(export names)`, `(in-package name doc)`, `(use-package (get config "package"))`,
		`(defun export (x) x) (export 1)`, `(let ((export identity)) (export 1))`,
		`(lambda (export) (export 1))`, `(other:export 1)`,
		`(let ((quote (lambda (x) "valid-name"))) (in-package (quote 1)))`,
		`(defun quote (x) "valid-name") (in-package (quote 1))`,
		`'(export '(a 1))`, `(quote (export '(a 1)))`, `(lisp:quote (export 1))`,
		`(quasiquote (export 1))`, `(lisp:quasiquote (export 1))`,
		`(thread-first 'p (in-package "doc"))`,
	} {
		t.Run(source, func(t *testing.T) {
			assertNoDiags(t, lintCheck(t, analyzer, source))
		})
	}
	t.Run("nolint", func(t *testing.T) {
		assertNoDiags(t, lintCheck(t, analyzer, `(export '(a 1 b)) ; nolint:package-builtins`))
	})
}

func TestLispBindingDiagnostics(t *testing.T) {
	for _, check := range []struct {
		name               string
		severity           Severity
		positive, negative []string
	}{
		{"lisp-package-seal", SeverityError, []string{
			`(set 'lisp:if 1)`, `(set! lisp:if 1)`, `(lisp:set! lisp:if 1)`,
			`(set! 'lisp:lambda 1)`,
			`(defun lisp:car (x) x)`, `(defmacro lisp:car (x) x)`,
			`(lisp:set (quote lisp:if) 1)`, `(set (lisp:quote lisp:if) 1)`,
			`(defun f () (set 'lisp:if 1))`,
			`(in-package 'lisp) (set 'if 1)`,
			`(in-package 'lisp) (set! if 1)`, `(in-package 'lisp) (lisp:set! if 1)`,
			`(in-package "lisp") (defun car (x) x)`,
		}, []string{
			// s:make-validator never binds anything itself (elps#736): a
			// prefixed library builtin must never write into the caller's
			// package. Passing it a name that collides with a sealed lisp
			// binding is therefore harmless -- only the caller's own set
			// could make that a seal violation.
			`(s:make-validator "lisp:if" s:int)`,
			`(set 'mypkg:x 1)`, `(get m 'lisp:car)`, `(set 'car 1)`,
			`(set name 1)`, `(set (get m "name") 1)`,
			`(set! (quote lisp:if) 1)`, `(lisp:set! (lisp:quote lisp:if) 1)`,
			`'(set 'lisp:if 1)`, `(quote (set 'lisp:if 1))`,
			`(lisp:quasiquote (set 'lisp:if 1))`,
			`(defun set (x y) y) (set 'lisp:if 1)`,
			`(let ((set list)) (set 'lisp:if 1))`,
			`(lambda (set) (set 'lisp:if 1))`, `(other:set 'lisp:if 1)`,
			`(in-package 'lisp) (in-package 'user) (set 'car 1)`,
			`(lambda (set lisp:if x) x)`,
		}},
		{"builtin-shadowing", SeverityWarning, []string{
			`(set 'if 1)`, `(set! if 1)`, `(lisp:set! if 1)`,
			`(set! user:if 1)`, `(lisp:set! user:if 1)`, `(set 'quote 1)`,
			`(set! 'lambda 1)`,
			`(defun car (x) x)`, `(defmacro list (x) x)`,
			`(lisp:set (quote if) 1)`, `(lisp:defun car (x) x)`,
			`(in-package 'other) (defun car (x) x)`,
		}, []string{
			`(set 'mypkg:x 1)`, `(get m 'lisp:car)`, `(set 'lisp:if 1)`,
			`(defun my-car (x) (car x))`, `(let ((list 1)) list)`,
			`(defun f () (set 'if 1))`, `(set name 1)`,
			`(set! (quote if) 1)`, `(lisp:set! (lisp:quote if) 1)`,
			`(quote (set 'if 1))`, `(quasiquote (defun car (x) x))`,
			`(in-package 'lisp) (set 'if 1)`,
		}},
	} {
		t.Run(check.name, func(t *testing.T) {
			var analyzer *Analyzer
			for _, candidate := range DefaultAnalyzers() {
				if candidate.Name == check.name {
					analyzer = candidate
				}
			}
			require.NotNil(t, analyzer, "%s must be registered", check.name)
			for _, source := range check.positive {
				t.Run(source, func(t *testing.T) {
					diags := lintCheck(t, analyzer, source)
					require.Len(t, diags, 1)
					assert.Equal(t, check.severity, diags[0].Severity)
					assertDiagOnLine(t, diags, 1, "lisp")
				})
			}
			for _, source := range check.negative {
				t.Run(source, func(t *testing.T) { assertNoDiags(t, lintCheck(t, analyzer, source)) })
			}
			assertNoDiags(t, lintCheck(t, analyzer, check.positive[0]+" ; nolint:"+check.name))
		})
	}
}

func TestLambdaListDiagnostics(t *testing.T) {
	for _, check := range []struct {
		name               string
		severity           Severity
		positive, negative []string
	}{
		{"lambda-list", SeverityError, []string{
			`(defun f (&rest a &rest b) a)`, `(lambda (&rest) 1)`,
			`(lambda (&rest a &optional b) a)`, `(lambda (&rest a &key b) a)`,
			`(lambda (&rest a b) a)`, `(lambda (&bogus a) a)`,
			`(lambda (&optional a &optional b) a)`, `(lambda (&key a &key b) a)`,
			`(lambda (&optional) 1)`, `(lambda (&key) 1)`, `(lambda (&key (a 1)) a)`,
			// A marker group closed by the next marker names nothing.
			`(lambda (a &optional &rest b) a)`, `(lambda (a &optional &key b) a)`,
			`(lambda (a &optional) a)`, `(lambda (a &key) a)`, `(lambda (&key &rest b) b)`,
			`(lambda (x x) x)`, `(lambda (x &rest x) x)`, `(lambda (x &key x) x)`,
			`(defmacro m (x x) x)`, `(labels ((f (x x) x)) 1)`, `(flet ((f (&rest) 1)) 1)`,
			`(lisp:lambda (x x) x)`, `(lisp:labels ((f (x x) x)) 1)`,
			`(lambda (:x) 1)`, `(lambda (a &optional :x) 1)`, `(defun f (true) 1)`,
			`(defmacro m (false) 1)`, `(flet ((f (:x) 1)) 1)`,
		}, []string{
			`(lambda (a &optional b) b)`, `(lambda (a &rest r) r)`, `(lambda (a &key k) k)`,
			`(lambda (&optional a &rest r) r)`, `(lambda (&key a b) a)`,
			`(lambda (a &optional b &rest r) r)`, `(lambda (&optional a b) a)`,
			`(lambda () 1)`, `(lambda (x) (lambda (x) x))`,
			`(labels ((f (x) x) (g (x) x)) (f 1))`,
			`'(lambda (x x) x)`, `(quote (lambda (x x) x))`, `(lisp:quote (lambda (x x) x))`,
			`(quasiquote (lambda (x x) x))`, `(lisp:quasiquote (lambda (x x) x))`,
			`(defun lambda (x y) x) (lambda '(x x) 1)`, `(other:lambda (x x) x)`,
			`(let ((lambda list)) (lambda '(x x) 1))`,
			`(lambda (lambda) (lambda '(x x) 1))`,
		}},
		{"duplicate-binding", SeverityWarning, []string{
			`(let ((x 1) (x 2)) x)`, `(labels ((f (x) 1) (f (x) 2)) (f 0))`,
			`(flet ((f (x) 1) (f (x) 2)) (f 0))`, `(lisp:let ((x 1) (x 2)) x)`,
		}, []string{
			`(let* ((x 1) (x (+ x 1))) x)`, `(let ((x 1)) (let ((x 2)) x))`,
			`(labels ((f (x) x) (g (x) x)) (f 0))`,
			`(labels ((f (x) (labels ((f (x) x)) (f x)))) (f 0))`,
			`'(let ((x 1) (x 2)) x)`, `(quasiquote (let ((x 1) (x 2)) x))`,
		}},
		{"duplicate-keyword", SeverityWarning, []string{
			`(kf 1 :b 2 :b 3)`, `((lambda (&key b) b) :b 2 :b 3)`,
			`(kf :b :value :b 3)`, `(kf :a 1 :b 2 :a 3)`,
		}, []string{
			`(kf :a 1 :b 2)`, `(kf :a :b :c :b)`, `(kf key1 1 key2 2)`,
			`'(kf :b 2 :b 3)`, `(quote (kf :b 2 :b 3))`, `(lisp:quasiquote (kf :b 2 :b 3))`,
			`(lambda (x :b x :b) x)`, `(let ((x :b) (y :b)) x)`,
			`(labels ((f (:b x :b y) x)) 1)`,
		}},
	} {
		t.Run(check.name, func(t *testing.T) {
			var analyzer *Analyzer
			for _, candidate := range DefaultAnalyzers() {
				if candidate.Name == check.name {
					analyzer = candidate
				}
			}
			require.NotNil(t, analyzer, "%s must be registered", check.name)
			for _, source := range check.positive {
				t.Run(source, func(t *testing.T) {
					diags := lintCheck(t, analyzer, source)
					require.Len(t, diags, 1)
					assert.Equal(t, check.severity, diags[0].Severity)
					if check.name == "lambda-list" {
						assert.Regexp(t, "lambda list|formal argument", diags[0].Message)
					} else {
						assertDiagOnLine(t, diags, 1, "duplicate")
					}
					assert.Equal(t, 1, diags[0].Pos.Line)
				})
			}
			for _, source := range check.negative {
				t.Run(source, func(t *testing.T) { assertNoDiags(t, lintCheck(t, analyzer, source)) })
			}
			assertNoDiags(t, lintCheck(t, analyzer, check.positive[0]+" ; nolint:"+check.name))
		})
	}
}

// Issue #686: a keyword formal stays a lambda-list ERROR, and its diagnostic
// points at the &key rewrite rather than the generic lambda-list advice.
func TestLambdaListKeywordFormalHint(t *testing.T) {
	for _, tc := range []struct{ source, name string }{
		{`(defun f (:a a :b b) a)`, "a"},
		{`(lambda (a &optional :x) 1)`, "x"},
		{`(flet ((f (:x) 1)) 1)`, "x"},
	} {
		t.Run(tc.source, func(t *testing.T) {
			diags := lintCheck(t, AnalyzerLambdaList, tc.source)
			require.Len(t, diags, 1)
			assert.Equal(t, SeverityError, diags[0].Severity)
			assert.Contains(t, diags[0].Message, "contains a keyword: :"+tc.name)
			assert.Contains(t, diags[0].Message, "use &key for keyword arguments, e.g. (&key "+tc.name+" ...)")
			assertNoDiags(t, lintCheck(t, AnalyzerLambdaList, tc.source+" ; nolint:lambda-list"))
		})
	}
}

// elps#757 removed time:utc-now, time:time-elapsed and time:sleep; a
// program still naming them gets a migration diagnostic.
func TestRemovedBuiltin_Positive(t *testing.T) {
	for _, tc := range []struct{ name, src, want string }{
		{"qualified call", `(defun f () (time:utc-now))`, "'time:utc-now' is removed"},
		{"elapsed", `(time:time-elapsed start)`, "'time:time-elapsed' is removed"},
		{"sleep", `(time:sleep (time:parse-duration "1s"))`, "'time:sleep' is removed"},
		{"function value", `(map 'list time:utc-now '())`, "'time:utc-now' is removed"},
		{"quoted", `(funcall 'time:sleep d)`, "'time:sleep' is removed"},
		{"use-package unqualified", "(use-package 'time)\n(utc-now)", "'time:utc-now' is removed"},
		{"in-package unqualified", "(in-package 'time)\n(sleep d)", "'time:sleep' is removed"},
	} {
		t.Run(tc.name, func(t *testing.T) {
			diags := lintCheck(t, AnalyzerRemovedBuiltin, tc.src)
			require.Len(t, diags, 1)
			assertHasDiag(t, diags, tc.want)
			// A removed builtin fails at runtime, so the lint is a hard error.
			assert.Equal(t, SeverityError, diags[0].Severity)
		})
	}
}

func TestRemovedBuiltin_Negative(t *testing.T) {
	for _, tc := range []struct{ name, src string }{
		{"surviving time builtin", `(time:time-from a b)`},
		{"unqualified without use-package", `(utc-now)`},
		{"other package", `(cc:now)`},
		{"user redefinition", "(use-package 'time)\n(defun sleep (d) d)\n(sleep 1)"},
		{"unqualified data", "(use-package 'time)\n(list 'utc-now)"},
		{"string", `"time:utc-now"`},
		// Another imported package may supply the name (substrate's cc
		// registers a sleep); the unqualified call is then ambiguous, so
		// only a qualified reference is reported.
		{"another use-package supplies it", "(use-package 'time)\n(use-package 'cc)\n(sleep d)"},
		{"another use-package first", "(use-package 'cc)\n(use-package 'time)\n(sleep d)"},
	} {
		t.Run(tc.name, func(t *testing.T) {
			assertNoDiags(t, lintCheck(t, AnalyzerRemovedBuiltin, tc.src))
		})
	}
}

// An own package plus use-package of lisp and time still reaches time's
// removed names unqualified.
func TestRemovedBuiltin_OwnPackageStillReported(t *testing.T) {
	diags := lintCheck(t, AnalyzerRemovedBuiltin,
		"(in-package 'my-app)\n(use-package 'lisp)\n(use-package 'time)\n(sleep d)")
	assert.Len(t, diags, 1)
	assertHasDiag(t, diags, "'time:sleep' is removed")
}

// A host that provides the name from another package (semantic info) wins
// over the time import; a host symbol from time itself does not.
func TestRemovedBuiltin_HostSuppliesName(t *testing.T) {
	src := []byte("(use-package 'time)\n(sleep d)")
	l := &Linter{Analyzers: []*Analyzer{AnalyzerRemovedBuiltin}}
	diags, err := l.LintFileWithAnalysis(src, "test.lisp", &analysis.Config{
		ExtraGlobals: []analysis.ExternalSymbol{{Name: "sleep", Kind: analysis.SymFunction, Package: "cc"}},
	})
	require.NoError(t, err)
	assertNoDiags(t, diags)

	diags, err = l.LintFileWithAnalysis(src, "test.lisp", &analysis.Config{
		ExtraGlobals: []analysis.ExternalSymbol{{Name: "now", Kind: analysis.SymFunction, Package: "cc"}},
	})
	require.NoError(t, err)
	assertHasDiag(t, diags, "'time:sleep' is removed")
}

func TestRemovedBuiltin_Nolint(t *testing.T) {
	assertNoDiags(t, lintCheck(t, AnalyzerRemovedBuiltin,
		`(time:utc-now) ; nolint:removed-builtin`))
}

// A file that does not parse must not hide the diagnostics of the other
// files (luthersystems/elps#942).  LintFiles stopped at the first such file
// and returned no diagnostic at all.  It now returns the diagnostics of each
// file that parses, with an error that names each file that does not.
func TestLintFiles_ParseErrorKeepsOtherDiagnostics(t *testing.T) {
	dir := t.TempDir()
	before := writeTempLisp(t, dir, "a.lisp", "(if true 1)\n")
	broken1 := writeTempLisp(t, dir, "b.lisp", "(defun f (x\n")
	after := writeTempLisp(t, dir, "c.lisp", "(if false 2)\n")
	broken2 := writeTempLisp(t, dir, "d.lisp", "(list 1 2))\n")
	// A file that cannot be read is skipped in the same way.
	missing := filepath.Join(dir, "missing.lisp")
	files := []string{before, broken1, missing, after, broken2}

	for name, cfg := range map[string]*LintConfig{
		"no workspace": nil,
		"workspace":    {Workspace: dir},
	} {
		t.Run(name, func(t *testing.T) {
			l := &Linter{Analyzers: []*Analyzer{AnalyzerIfArity}}
			diags, err := l.LintFiles(cfg, files)
			require.Error(t, err)
			require.ErrorContains(t, err, "b.lisp")
			require.ErrorContains(t, err, "d.lisp")
			require.ErrorContains(t, err, "missing.lisp")
			var got []string
			for _, d := range diags {
				got = append(got, filepath.Base(d.Pos.File))
			}
			assert.Equal(t, []string{"a.lisp", "c.lisp"}, got)
		})
	}
}

// TestLintFiles_UnusedFunction_ExportInOtherFileIsNotAUse pins that an
// export form in another file is not a use of a function.
//
// The workspace reference index (analysis.Config.WorkspaceRefs) holds the
// names in export forms, for the rename and find-references of the
// language server. unused-function reads the same index to find callers
// in other files. An export is not a caller: the function below has none,
// so the check reports it, as it did before the index held exports.
func TestLintFiles_UnusedFunction_ExportInOtherFileIsNotAUse(t *testing.T) {
	dir := t.TempDir()
	defs := writeTempLisp(t, dir, "defs.lisp", "(in-package 'helpers)\n(defun do-work () 42)\n(defun used () 1)\n")
	writeTempLisp(t, dir, "exports.lisp", "(in-package 'helpers)\n(export 'do-work)\n(export 'used)\n")
	writeTempLisp(t, dir, "consumer.lisp", "(in-package 'consumer)\n(defun run () (helpers:used))\n")

	l := &Linter{Analyzers: []*Analyzer{AnalyzerUnusedFunction}}
	diags, err := l.LintFiles(&LintConfig{Workspace: dir}, []string{defs})
	require.NoError(t, err)
	require.Len(t, diags, 1)
	assert.Equal(t, "unused function: do-work", diags[0].Message)
}

// TestUnusedFunction_Positive_OnlyExportRef is the unit form of the test
// above: an index entry marked Export from another file does not count.
func TestUnusedFunction_Positive_OnlyExportRef(t *testing.T) {
	source := `(defun helper () 42)`
	l := &Linter{Analyzers: []*Analyzer{AnalyzerUnusedFunction}}
	helperKey := analysis.SymbolKey{Package: "user", Name: "helper", Kind: analysis.SymFunction}.String()
	cfg := &analysis.Config{
		WorkspaceRefs: map[string][]analysis.FileReference{
			helperKey: {{File: "/other/exports.lisp", Export: true}},
		},
	}
	diags, err := l.LintFileWithAnalysis([]byte(source), "test.lisp", cfg)
	require.NoError(t, err)
	assert.Len(t, diags, 1, "an export in another file is not a use")
}
