// Copyright © 2024 The ELPS authors

package perf

import (
	"bytes"
	"slices"
	"testing"

	"github.com/luthersystems/elps/lisp"
	"github.com/luthersystems/elps/parser/rdparser"
	"github.com/luthersystems/elps/parser/token"
	"github.com/stretchr/testify/assert"
	"github.com/stretchr/testify/require"
)

func parseSource(t *testing.T, src string) []*lisp.LVal {
	t.Helper()
	s := token.NewScanner("test.lisp", bytes.NewReader([]byte(src)))
	p := rdparser.NewFormatting(s)
	exprs, err := p.ParseProgram()
	require.NoError(t, err)
	return exprs
}

func TestScanFile_SimpleFunction(t *testing.T) {
	src := `(defun greet (name) "hello" (concat 'string "hi " name))`
	exprs := parseSource(t, src)
	cfg := DefaultConfig()
	summaries := ScanFile(exprs, "test.lisp", cfg)

	require.Len(t, summaries, 1)
	assert.Equal(t, "greet", summaries[0].Name)
	assert.Equal(t, "test.lisp", summaries[0].File)
	assert.False(t, summaries[0].SuppressAll)
	assert.Empty(t, summaries[0].SuppressedRules)
}

func TestScanFile_ExpensiveCall(t *testing.T) {
	src := `(defun save (item) (db-put item))`
	exprs := parseSource(t, src)
	cfg := DefaultConfig()
	summaries := ScanFile(exprs, "test.lisp", cfg)

	require.Len(t, summaries, 1)
	// Should have a call edge to db-put marked as expensive
	var found bool
	for _, edge := range summaries[0].Calls {
		if edge.Callee == "db-put" {
			found = true
			assert.True(t, edge.IsExpensive)
			assert.False(t, edge.Context.InLoop)
		}
	}
	assert.True(t, found, "expected call edge to db-put")
}

func TestScanFile_ExpensiveInLoop(t *testing.T) {
	// map is a real ELPS iteration builtin: (map 'list fn seq)
	src := `(defun process (items) (map 'list (lambda (item) (db-put item)) items))`
	exprs := parseSource(t, src)
	cfg := DefaultConfig()
	summaries := ScanFile(exprs, "test.lisp", cfg)

	require.Len(t, summaries, 1)
	assert.Equal(t, 1, summaries[0].MaxLoopDepth)

	var found bool
	for _, edge := range summaries[0].Calls {
		if edge.Callee == "db-put" {
			found = true
			assert.True(t, edge.IsExpensive)
			assert.True(t, edge.Context.InLoop)
			assert.Equal(t, 1, edge.Context.LoopDepth)
		}
	}
	assert.True(t, found, "expected call edge to db-put inside loop")
}

func TestScanFile_NestedLoops(t *testing.T) {
	// dotimes is a real ELPS special operator, map is a real builtin
	src := `(defun process (items n) (map 'list (lambda (item) (dotimes (i n) (db-put item))) items))`
	exprs := parseSource(t, src)
	cfg := DefaultConfig()
	summaries := ScanFile(exprs, "test.lisp", cfg)

	require.Len(t, summaries, 1)
	assert.Equal(t, 2, summaries[0].MaxLoopDepth)

	var found bool
	for _, edge := range summaries[0].Calls {
		if edge.Callee == "db-put" {
			found = true
			assert.Equal(t, 2, edge.Context.LoopDepth)
		}
	}
	assert.True(t, found)
}

func TestScanFile_MultipleFunctions(t *testing.T) {
	src := `
(defun foo () (bar))
(defun bar () (concat 'string "x"))
`
	exprs := parseSource(t, src)
	cfg := DefaultConfig()
	summaries := ScanFile(exprs, "test.lisp", cfg)

	assert.Len(t, summaries, 2)
	names := make(map[string]bool)
	for _, s := range summaries {
		names[s.Name] = true
	}
	assert.True(t, names["foo"])
	assert.True(t, names["bar"])
}

func TestScanFile_FuncallDynamic(t *testing.T) {
	// funcall should generate a <dynamic> edge
	src := `(defun dispatch (f x) (funcall f x))`
	exprs := parseSource(t, src)
	cfg := DefaultConfig()
	summaries := ScanFile(exprs, "test.lisp", cfg)

	require.Len(t, summaries, 1)
	var found bool
	for _, edge := range summaries[0].Calls {
		if edge.Callee == "<dynamic>" {
			found = true
		}
	}
	assert.True(t, found, "expected <dynamic> edge for funcall")
}

func TestScanFile_ApplyDynamic(t *testing.T) {
	// apply should generate a <dynamic> edge
	src := `(defun run-all (f args) (apply f args))`
	exprs := parseSource(t, src)
	cfg := DefaultConfig()
	summaries := ScanFile(exprs, "test.lisp", cfg)

	require.Len(t, summaries, 1)
	var found bool
	for _, edge := range summaries[0].Calls {
		if edge.Callee == "<dynamic>" {
			found = true
		}
	}
	assert.True(t, found, "expected <dynamic> edge for apply")
}

func TestScanFile_SpecialFormsNotCallable(t *testing.T) {
	// Special forms should not produce call edges
	src := `(defun example (x)
		(let* ([a 1] [b 2])
		  (if (= a b) true false)))`
	exprs := parseSource(t, src)
	cfg := DefaultConfig()
	summaries := ScanFile(exprs, "test.lisp", cfg)

	require.Len(t, summaries, 1)
	for _, edge := range summaries[0].Calls {
		assert.NotEqual(t, "let*", edge.Callee, "let* should not produce a call edge")
		assert.NotEqual(t, "if", edge.Callee, "if should not produce a call edge")
	}
}

func TestScanFile_FunctionCostOverride(t *testing.T) {
	src := `(defun example () (custom-op))`
	exprs := parseSource(t, src)
	cfg := DefaultConfig()
	cfg.FunctionCosts = map[string]int{"custom-op": 100}
	summaries := ScanFile(exprs, "test.lisp", cfg)

	require.Len(t, summaries, 1)
	assert.Equal(t, 100, summaries[0].LocalCost)
}

func TestMatchesAnyPattern(t *testing.T) {
	patterns := []string{"db-*", "http-*", "put-state"}
	assert.True(t, matchesAnyPattern("db-put", patterns))
	assert.True(t, matchesAnyPattern("db-get", patterns))
	assert.True(t, matchesAnyPattern("http-request", patterns))
	assert.True(t, matchesAnyPattern("put-state", patterns))
	assert.False(t, matchesAnyPattern("concat", patterns))
	assert.False(t, matchesAnyPattern("get-state", patterns)) // no glob match for get-state
}

// TestScanFile_EvaluatedOnce: a loop form evaluates its sequence, starting
// value or count one time, so a call there is not in the loop
// (luthersystems/elps#1097).  Only what runs per element is.
func TestScanFile_EvaluatedOnce(t *testing.T) {
	for name, tc := range map[string]struct {
		body  string
		depth int // of the call to db-put
	}{
		"sequence of map":            {`(map 'list f (db-put xs))`, 0},
		"sequence of select":         {`(select 'list f (db-put xs))`, 0},
		"sequence of reject":         {`(reject 'list f (db-put xs))`, 0},
		"sequence of foldl":          {`(foldl f 0 (db-put xs))`, 0},
		"start of foldr":             {`(foldr f (db-put xs) xs)`, 0},
		"count of dotimes":           {`(dotimes (i (db-put xs)) (f i))`, 0},
		"result of dotimes":          {`(dotimes (i 3 (db-put xs)) (f i))`, 0},
		"loop in a sequence":         {`(select 'list f (map 'list (lambda (x) (db-put x)) xs))`, 1},
		"sequence in a loop":         {`(dotimes (i 3) (map 'list f (db-put xs)))`, 1},
		"loop in a function":         {`(select 'list (lambda (x) (map 'list (lambda (y) (db-put y)) x)) xs)`, 2},
		"function a call builds":     {`(map 'list (db-put f) xs)`, 1},
		"test of while":              {`(while (db-put xs) (f))`, 1},
		"body of dotimes":            {`(dotimes (i 3) (db-put i))`, 1},
		"unfinished map":             {`(map (db-put xs))`, 1},
		"threaded map":               {`(thread-first 'list (map (lambda (x) (db-put x)) xs))`, 1},
		"fold of functions":          {`(foldl (lambda (acc x) (funcall acc x)) (lambda (x) (db-put x)) xs)`, 1},
		"start is a short function":  {`(foldl (lambda (acc x) (funcall acc x)) #^(db-put %) xs)`, 1},
		"start is lisp:lambda":       {`(foldl (lambda (acc x) (funcall acc x)) (lisp:lambda (x) (db-put x)) xs)`, 1},
		"start is from flet":         {`(foldl (lambda (acc x) (funcall acc x)) (flet ((g (x) (db-put x))) g) xs)`, 1},
		"functions as a sequence":    {`(map 'list (lambda (g) (funcall g)) (list (lambda () (db-put xs))))`, 1},
		"dotimes without a control":  {`(dotimes i (db-put xs))`, 1},
		"custom keyword is all loop": {`(each-row (db-put xs) f)`, 1},
	} {
		t.Run(name, func(t *testing.T) {
			cfg := DefaultConfig()
			cfg.LoopKeywords = append(cfg.LoopKeywords, "each-row")
			got := ScanFile(parseSource(t, "(defun process (f xs) "+tc.body+")"), "test.lisp", cfg)
			require.Len(t, got, 1)
			i := slices.IndexFunc(got[0].Calls, func(e CallEdge) bool { return e.Callee == "db-put" })
			require.GreaterOrEqual(t, i, 0, "expected a call edge to db-put")
			assert.Equal(t, tc.depth, got[0].Calls[i].Context.LoopDepth)
		})
	}
}

// TestScanFile_DotimesControlIsNotACall: (i n) binds i, and was recorded as
// a call of a function named i.
func TestScanFile_DotimesControlIsNotACall(t *testing.T) {
	got := ScanFile(parseSource(t, `(defun process (n) (dotimes (i n) (db-put i)))`), "test.lisp", DefaultConfig())
	require.Len(t, got, 1)
	require.Len(t, got[0].Calls, 1)
	assert.Equal(t, "db-put", got[0].Calls[0].Callee)
}

// TestSolve_LoopOrder: two passes over a list are O(N), and a pass inside a
// pass is O(N^2) also when nothing in the inner one is a recorded call.
func TestSolve_LoopOrder(t *testing.T) {
	for body, order := range map[string]int{
		`(select 'list (lambda (x) x) (map 'list (lambda (x) x) xs))`: 1,
		`(map 'list f (g xs))`: 1,
		`(select 'list (lambda (x) (map 'list (lambda (y) y) x)) xs)`:               2,
		`(map 'list (lambda (row) (foldl + 0 (get row "items"))) xs)`:               2,
		`(dotimes (i n) (dotimes (j m) (set! x j)))`:                                2,
		`(select 'list f (map 'list (lambda (x) (map 'list (lambda (y) y) x)) xs))`: 2,
	} {
		cfg := DefaultConfig()
		solved, _ := Solve(BuildGraph(ScanFile(parseSource(t, "(defun process (xs) "+body+")"), "test.lisp", cfg)), cfg)
		require.Len(t, solved, 1)
		assert.Equal(t, order, solved[0].ScalingOrder, body)
	}
}

// TestSolve_RecursionInLoop: a tree walk calls itself in its own loop, and
// that loop counts one time and not twice.
func TestSolve_RecursionInLoop(t *testing.T) {
	for src, order := range map[string]int{
		`(defun walk (tree) (map 'list (lambda (c) (walk c)) tree))`: 1,
	} {
		cfg := DefaultConfig()
		solved, issues := Solve(BuildGraph(ScanFile(parseSource(t, src), "test.lisp", cfg)), cfg)
		require.Len(t, solved, 1)
		assert.Equal(t, order, solved[0].ScalingOrder, src)
		for _, is := range issues {
			assert.NotEqual(t, PERF002, is.Rule, src)
		}
	}
}
