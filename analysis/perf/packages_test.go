// Copyright © 2026 The ELPS authors

package perf

import (
	"fmt"
	"math"
	"os"
	"path/filepath"
	"strings"
	"testing"

	"github.com/stretchr/testify/assert"
	"github.com/stretchr/testify/require"
)

func analyzeSource(t *testing.T, src string) *Result {
	t.Helper()
	return Analyze(parseSource(t, src), "test.lisp", DefaultConfig())
}

func issuesOf(r *Result, rule RuleID) []Issue {
	var out []Issue
	for _, issue := range r.Issues {
		if issue.Rule == rule {
			out = append(out, issue)
		}
	}
	return out
}

// An editor's server analyzes files while the author is still typing them, so
// a call with its arguments missing must not panic (luthersystems/elps#1079).
func TestAnalyze_CallWithoutFunctionArgument(t *testing.T) {
	for _, src := range []string{
		"(defun f () (funcall))", "(defun f () (apply))",
		"(defun f () (map))", "(defun f () (dotimes))", "(defun f () (let))",
		"(defun f () (cond ()))", "(defun f () (let (())))", "(defun f () (match))",
		"(defun f () (lambda))", "(defun f () (handler-bind (())))", "(defun f () (labels ((g))))",
	} {
		assert.NotPanics(t, func() { analyzeSource(t, src) }, src)
	}
}

// Binding lists and clauses look like calls and are not
// (luthersystems/elps#1080).
func TestAnalyze_StructureIsNotACall(t *testing.T) {
	r := analyzeSource(t, `
(defun total (xs)
  (let ((total 0) (other 1)) (+ total other)))
(defun lookup (xs)
  (map 'list (lambda (x) (let* ((db-put x) [y x]) (list db-put y))) xs))
(defun pick (x)
  (cond ((nil? x) 1) (:else 2)))
(defun guarded (x)
  (handler-bind ((condition (lambda (c &rest _) c))) x))`)
	assert.Empty(t, r.Issues)
}

// The code inside bindings and clauses is still code, in either bracket.
func TestAnalyze_CodeInsideStructureCounts(t *testing.T) {
	r := analyzeSource(t, `
(defun f (xs)
  (map 'list
       (lambda (x)
         (let* ([a (db-put "k" x)] (b (db-get "k")))
           (cond ((nil? (db-del "k")) a)
                 (:else (labels ((g (y) (db-range y))) (g b))))))
       xs))`)
	var callees []string
	for _, edge := range r.Graph.Functions["f"].Calls {
		if strings.HasPrefix(edge.Callee, "db-") {
			callees = append(callees, edge.Callee)
			assert.Equal(t, 1, edge.Context.LoopDepth, edge.Callee)
		}
	}
	assert.Equal(t, []string{"db-put", "db-get", "db-del", "db-range"}, callees)
}

// Functions of two packages can share a name (luthersystems/elps#1081).
func TestAnalyze_SameNameInTwoPackages(t *testing.T) {
	r := analyzeSource(t, `
(in-package 'aa)
(defun work (xs) (map 'list (lambda (x) (bb:work x)) xs))
(in-package 'bb)
(defun work (x) (dotimes (i 10) (db-put i x)))
(defun local (x) (work x))
(in-package 'cc)
(defun go (x) (bb:work x))
(defun imported (x) (work x))`)
	fns := r.Graph.Functions
	require.Contains(t, fns, "aa:work")
	require.Contains(t, fns, "bb:work")
	require.Contains(t, fns, "go", "a name only one package defines stays bare")
	assert.Equal(t, "bb:work", fns["go"].Calls[0].Callee)
	assert.Equal(t, "bb:work", fns["local"].Calls[0].Callee, "a bare name reaches the caller's own package")
	assert.Equal(t, "work", fns["imported"].Calls[0].Callee, "two candidates and no own definition: no guess")
	assert.Empty(t, issuesOf(r, PERF004), "aa:work calls bb:work, not itself")

	scaling := map[string]int{}
	for _, sf := range r.Solved {
		scaling[sf.Name] = sf.ScalingOrder
	}
	assert.Equal(t, 2, scaling["aa:work"])
	assert.Equal(t, 1, scaling["go"])
}

// BuildGraph resolves names in its own copies: a caller may build a second
// graph from the same summaries.
func TestBuildGraph_DoesNotModifySummaries(t *testing.T) {
	summaries := ScanFile(parseSource(t, `
(in-package 'aa) (defun work (x) x)
(in-package 'bb) (defun work (x) (aa:work x))`), "test.lisp", DefaultConfig())
	BuildGraph(summaries)
	require.Len(t, summaries, 2)
	assert.Equal(t, "work", summaries[1].Name)
	assert.Equal(t, "work", summaries[1].Calls[0].Caller)
}

// A wrapped score is negative, which is below every threshold
// (luthersystems/elps#1081).
func TestAnalyze_ScoresSaturate(t *testing.T) {
	var src strings.Builder
	const depth = 40
	for i := range depth {
		fmt.Fprintf(&src, "(defun f%d () (dotimes (i 9) (dotimes (j 9) (f%d))))\n", i, i+1)
	}
	fmt.Fprintf(&src, "(defun f%d () 1)\n", depth)
	r := analyzeSource(t, src.String())
	last := math.MaxInt
	scores := map[string]int{}
	for _, sf := range r.Solved {
		scores[sf.Name] = sf.TotalScore
	}
	for i := range depth {
		score := scores[fmt.Sprintf("f%d", i)]
		assert.Positive(t, score)
		assert.LessOrEqual(t, score, last, "a caller costs at least what its callee does")
		last = score
	}
	assert.Equal(t, math.MaxInt, scores["f0"])
}

func TestSaturatingArithmetic(t *testing.T) {
	assert.Equal(t, 7, saturatingAdd(3, 4))
	assert.Equal(t, math.MaxInt, saturatingAdd(math.MaxInt, 1))
	assert.Equal(t, math.MinInt, saturatingAdd(math.MinInt, -1))
	assert.Equal(t, -12, saturatingMul(3, -4))
	assert.Equal(t, 0, saturatingMul(math.MinInt, 0))
	assert.Equal(t, math.MaxInt, saturatingMul(math.MaxInt, 2))
	assert.Equal(t, math.MinInt, saturatingMul(math.MaxInt, -2))
	assert.Equal(t, math.MaxInt, saturatingMul(math.MinInt, -1))
	assert.Equal(t, math.MinInt, saturatingMul(math.MinInt, 1))
}

func TestAnalyze_FingerprintsAreUnique(t *testing.T) {
	r := analyzeSource(t, `
(defun f (x) (dotimes (i 10) (db-put i x) (db-put x i)))`)
	issues := issuesOf(r, PERF003)
	require.Len(t, issues, 2)
	assert.Equal(t, fingerprint(issues[0]), issues[0].Fingerprint, "the first keeps the value recorded baselines hold")
	assert.NotEqual(t, issues[0].Fingerprint, issues[1].Fingerprint)
}

// The file's use-package forms say which of two functions a bare name means.
func TestAnalyze_ImportedNameInTwoPackages(t *testing.T) {
	const defs = `
(in-package 'app)
(progn (export 'save))
(defun save (x) (map 'list (lambda (y) (db-put y)) x))
(in-package 'store)
(export 'save)
(defun save (x) x)
(in-package 'private)
(defun save (x) x)
(in-package 'web)
%s
(defun handler (xs) (save xs))`
	for uses, want := range map[string]string{
		"(use-package 'app)":   "app:save",
		"(use-package 'store)": "store:save",
		"":                     "save",
		"(use-package 'app) (use-package 'store)": "save", // a guess either way
		"(use-package 'app 'store)":               "save",
		"(use-package 'string 'app)":              "app:save",
		"(use-package 'private)":                  "save", // it does not export the name
		"(use-package 'app 'private)":             "app:save",
	} {
		r := analyzeSource(t, fmt.Sprintf(defs, uses))
		calls := r.Graph.Functions["handler"].Calls
		require.Len(t, calls, 1)
		assert.Equal(t, want, calls[0].Callee, uses)
	}
}

// The file that sets up a package need not define a function.
func TestAnalyzeFiles_ImportsOfAnotherFile(t *testing.T) {
	dir := t.TempDir()
	var files []string
	for _, f := range [][2]string{
		{"main.lisp", "(in-package 'web) (use-package 'app)"},
		{"handlers.lisp", "(in-package 'web) (defun handler (xs) (save xs))"},
		{"app.lisp", "(in-package 'app) (export 'save) (defun save (x) x)"},
		{"store.lisp", "(in-package 'store) (export 'save) (defun save (x) x)"},
	} {
		path := filepath.Join(dir, f[0])
		require.NoError(t, os.WriteFile(path, []byte(f[1]), 0o600))
		files = append(files, path)
	}
	r, err := AnalyzeFiles(files, nil)
	require.NoError(t, err)
	assert.Equal(t, "app:save", r.Graph.Functions["handler"].Calls[0].Callee)
}
