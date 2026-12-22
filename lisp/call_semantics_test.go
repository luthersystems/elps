// Copyright © 2026 The ELPS authors

package lisp_test

import (
	"fmt"
	"testing"

	"github.com/luthersystems/elps/elpsutil"
	"github.com/luthersystems/elps/lisp"
	"github.com/luthersystems/elps/parser"
	"github.com/stretchr/testify/assert"
	"github.com/stretchr/testify/require"
)

func newCallSemanticsEnv(t *testing.T) *lisp.LEnv {
	t.Helper()
	env := lisp.NewEnv(nil)
	env.Runtime.Reader = parser.NewReader()
	require.NoError(t, lisp.GoError(lisp.InitializeUserEnv(env)))
	return env
}

func TestFunctionRejectsNonSymbolFormals(t *testing.T) {
	for _, tc := range []struct {
		name string
		expr string
	}{
		{"lambda", `((lambda (123) (set! ran true)) 9)`},
		{"defun required", `(progn (defun bad (123) (set! ran true)) (bad 9))`},
		{"defun optional", `(progn (defun bad (&optional 123) (set! ran true)) (bad))`},
		{"defun rest", `(progn (defun bad (&rest 123) (set! ran true)) (bad 1 2))`},
		{"defun key", `(progn (defun bad (&key 123) (set! ran true)) (bad))`},
		{"defmacro", `(progn (defmacro bad (123) (set! ran true) 42) (bad 9))`},
		{"flet", `(flet ((bad (123) (set! ran true))) (bad 9))`},
		{"labels", `(labels ((bad (123) (set! ran true))) (bad 9))`},
		{"macrolet", `(macrolet ((bad (123) (set! ran true) 42)) (bad 9))`},
	} {
		t.Run(tc.name, func(t *testing.T) {
			env := newCallSemanticsEnv(t)
			require.NoError(t, lisp.GoError(env.LoadString("formals.lisp", `(set 'ran false)`)))
			result := env.LoadString("formals.lisp", tc.expr)
			assert.Equal(t, "false", env.LoadString("formals.lisp", "ran").String(), "invalid formals must prevent the function or macro body from running")
			require.Equal(t, lisp.LError, result.Type)
			assert.Contains(t, result.String(), "non-symbol")
			assert.False(t, lisp.IsInternalPanic(result))
		})
	}
}

// A constant formal is refused when the function is CREATED: Put would
// refuse to bind it, so such a function could never be called.  The body
// must not run either way.
func TestFunctionPropagatesConstantBindingErrors(t *testing.T) {
	for _, tc := range []struct {
		name     string
		formals  string
		args     string
		constant string
	}{
		{"required true", "true", "false", "true"},
		{"required false", "false", "true", "false"},
		{"optional supplied", "&optional true", "false", "true"},
		{"optional omitted", "&optional false", "", "false"},
		{"rest supplied", "&rest true", "1 2", "true"},
		{"rest empty", "&rest false", "", "false"},
		{"key supplied", "&key true", ":true false", "true"},
		{"key omitted", "&key false", "", "false"},
	} {
		t.Run(tc.name, func(t *testing.T) {
			env := newCallSemanticsEnv(t)
			require.NoError(t, lisp.GoError(env.LoadString("formals.lisp", `(set 'ran false)`)))
			src := fmt.Sprintf(`((lambda (%s) (set! ran true) 42) %s)`, tc.formals, tc.args)
			result := env.LoadString("formals.lisp", src)
			assert.Equal(t, "false", env.LoadString("formals.lisp", "ran").String(), "binding errors must abort before the body")
			require.Equal(t, lisp.LError, result.Type)
			assert.Contains(t, result.String(), "contains the constant "+tc.constant)
			assert.False(t, lisp.IsInternalPanic(result))
		})
	}
}

// A host registration does not bypass formal symbol validation either.  It is
// checked once, at registration, rather than on every call (issue #666): the
// binder no longer looks at formals, so a malformed host list is refused where
// the embedder wrote it, and loudly -- registration is Go API an embedder
// drives, and it already panics on a duplicate name (#367).  An embedder that
// wants an error instead has elpsutil.PackageLoader, which validates the whole
// package before registering anything.
func TestFunctionRejectsMalformedHostFormals(t *testing.T) {
	for _, formals := range []*lisp.LVal{
		lisp.QExpr([]*lisp.LVal{lisp.Int(123)}),
		lisp.QExpr([]*lisp.LVal{lisp.Symbol(lisp.OptArgSymbol), lisp.Int(123)}),
		lisp.QExpr([]*lisp.LVal{lisp.Symbol(lisp.VarArgSymbol), lisp.Int(123)}),
		lisp.QExpr([]*lisp.LVal{lisp.Symbol(lisp.KeyArgSymbol), lisp.Int(123)}),
	} {
		t.Run(formals.String(), func(t *testing.T) {
			env := newCallSemanticsEnv(t)
			called := false
			def := elpsutil.Function("invalid-host-formals", formals,
				func(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
					called = true
					return lisp.Int(42)
				})
			assert.PanicsWithValue(t,
				"builtin invalid-host-formals cannot be registered: first argument contains a non-symbol: int",
				func() { env.AddBuiltins(true, def) })
			assert.False(t, called, "host registrations must not bypass formal symbol validation")
			// The name never became bound, so a call is an ordinary unbound
			// symbol error rather than a call into the unregistered function.
			result := env.LoadString("formals.lisp", `(invalid-host-formals)`)
			require.Equal(t, lisp.LError, result.Type)
			assert.Contains(t, result.String(), "unbound symbol")
			assert.False(t, lisp.IsInternalPanic(result))
		})
	}
}

func TestLexicalBindingsRejectKeywords(t *testing.T) {
	// A keyword FORMAL is refused when the function is created; a keyword
	// used as any other binding name is refused by the binding itself.
	const formal = "function formal argument list contains a keyword: :k"
	const bound = "value cannot be assigned to a keyword: :k"
	for _, tc := range []struct{ expr, want string }{
		{`(let ((:k 1)) (set! ran true))`, bound},
		{`(let* ((:k 1)) (set! ran true))`, bound},
		{`((lambda (:k) (set! ran true)) 1)`, formal},
		{`((lambda (&optional :k) (set! ran true)))`, formal},
		{`((lambda (&optional :k) (set! ran true)) 1)`, formal},
		{`((lambda (&rest :k) (set! ran true)) 1 2)`, formal},
		{`((lambda (&rest :k) (set! ran true)))`, formal},
		{`((lambda (&key :k) (set! ran true)))`, formal},
		{`(dotimes (:k 1) (set! ran true))`, bound},
		{`(flet ((:k () 1)) (set! ran true))`, bound},
		{`(labels ((:k () 1)) (set! ran true))`, bound},
	} {
		t.Run(tc.expr, func(t *testing.T) {
			env := newCallSemanticsEnv(t)
			require.NoError(t, lisp.GoError(env.LoadString("keyword-bind.lisp", `(set 'ran false)`)))
			result := env.LoadString("keyword-bind.lisp", tc.expr)
			assert.Equal(t, "false", env.LoadString("keyword-bind.lisp", "ran").String())
			require.Equal(t, lisp.LError, result.Type)
			assert.Contains(t, result.String(), tc.want)
			assert.False(t, lisp.IsInternalPanic(result))
		})
	}
}

func TestThreadEvaluatesInitialValueBeforeSteps(t *testing.T) {
	for _, thread := range []string{"thread-first", "thread-last"} {
		t.Run(thread, func(t *testing.T) {
			env := newCallSemanticsEnv(t)
			require.NoError(t, lisp.GoError(env.LoadString("thread.lisp", `(set 'events (vector))`)))
			src := fmt.Sprintf(`(%s
				(progn (append! events "initial") 1)
				((progn (append! events "function") +)
				 (progn (append! events "argument") 2))
				((progn (append! events "next-function") +)
				 (progn (append! events "next-argument") 4)))`, thread)
			result := env.LoadString("thread.lisp", src)
			require.Equal(t, "7", result.String())
			assert.Equal(t, `(vector "initial" "function" "argument" "next-function" "next-argument")`, env.LoadString("thread.lisp", "events").String())
		})
	}
}

func TestThreadInitialErrorPreventsStepSideEffects(t *testing.T) {
	for _, thread := range []string{"thread-first", "thread-last"} {
		t.Run(thread, func(t *testing.T) {
			env := newCallSemanticsEnv(t)
			require.NoError(t, lisp.GoError(env.LoadString("thread.lisp", `(set 'events (vector))`)))
			result := env.LoadString("thread.lisp", fmt.Sprintf(`(%s (error 'abort "initial")
				((progn (append! events "function") list) (append! events "argument")))`, thread))
			assert.Equal(t, "(vector)", env.LoadString("thread.lisp", "events").String())
			require.Equal(t, lisp.LError, result.Type)
			assert.Equal(t, "abort", result.Str)
			require.Len(t, result.Cells, 1)
			assert.Equal(t, "initial", result.Cells[0].Str)
		})
	}
}

func TestThreadStepErrorPreventsFollowingSteps(t *testing.T) {
	for _, thread := range []string{"thread-first", "thread-last"} {
		t.Run(thread, func(t *testing.T) {
			env := newCallSemanticsEnv(t)
			result := env.LoadString("thread.lisp", fmt.Sprintf(`
				(set 'ran false)
				(defun fail (x) (error 'step-error "original"))
				(%s 1 (identity) (fail) ((progn (set! ran true) identity)))`, thread))
			assert.Equal(t, "false", env.LoadString("thread.lisp", "ran").String())
			require.Equal(t, lisp.LError, result.Type)
			assert.Equal(t, "step-error", result.Str)
			require.Len(t, result.Cells, 1)
			assert.Equal(t, "original", result.Cells[0].Str)
		})
	}
}

func TestThreadStepErrorLocation(t *testing.T) {
	for _, tc := range []struct{ src, where string }{
		{"(thread-first 7\n  (mod\n    (if true 0 1))\n  (identity))", "thread.lisp:2:3"},
		{"(thread-last 0\n  (mod\n    (+ 3 4)))", "thread.lisp:2:3"},
		// An error in the explicit argument keeps its own location.
		{"(thread-last 7\n  (mod\n    (mod 2 0)))", "thread.lisp:3:5"},
	} {
		t.Run(tc.src, func(t *testing.T) {
			got := newCallSemanticsEnv(t).LoadString("thread.lisp", tc.src)
			require.Equal(t, lisp.LError, got.Type)
			assert.Equal(t, tc.where+": lisp:mod: second argument is zero", got.String())
			assert.Equal(t, tc.where, got.CallStack().Top().Source.String())
		})
	}
}

func TestThreadPreservesReturnedData(t *testing.T) {
	for _, thread := range []string{"thread-first", "thread-last"} {
		for _, value := range []string{
			`(car '(unbound-name))`,
			`(car '((progn (set! ran true) 7)))`,
			`'(1 2)`,
			`''(1 2)`,
			`(vector 1 2)`,
		} {
			t.Run(thread+"/"+value, func(t *testing.T) {
				env := newCallSemanticsEnv(t)
				require.NoError(t, lisp.GoError(env.LoadString("thread.lisp", `(set 'ran false)`)))
				baseline := env.LoadString("thread.lisp", value)
				require.NoError(t, lisp.GoError(baseline))
				result := env.LoadString("thread.lisp", fmt.Sprintf(`(%s %s (identity) (identity))`, thread, value))
				assert.Equal(t, "false", env.LoadString("thread.lisp", "ran").String(), "returned list data must never execute as code")
				assert.Equal(t, baseline.Type, result.Type)
				assert.Equal(t, baseline.String(), result.String(), "threading must preserve quote depth and data exactly")
			})
		}
	}
}

func TestThreadPreservesClosureScope(t *testing.T) {
	for _, thread := range []string{"thread-first", "thread-last"} {
		t.Run(thread, func(t *testing.T) {
			env := newCallSemanticsEnv(t)
			result := env.LoadString("thread.lisp", fmt.Sprintf(`
				(let ((x 10))
				  (let ((capture (%s 1 ((lambda (n) (lambda () (+ x n)))))))
				    (set! x 20)
				    (funcall capture)))`, thread))
			assert.Equal(t, "21", result.String(), "thread callbacks must capture the caller's live lexical scope")
		})
	}
}

func TestThreadEmptyAndTailCalls(t *testing.T) {
	for _, thread := range []string{"thread-first", "thread-last"} {
		t.Run(thread, func(t *testing.T) {
			env := newCallSemanticsEnv(t)
			result := env.LoadString("thread.lisp", fmt.Sprintf(`
				(set 'calls 0)
				(%s (progn (set! calls (+ calls 1)) '(1 2)))`, thread))
			assert.Equal(t, "'(1 2)", result.String())
			assert.Equal(t, "1", env.LoadString("thread.lisp", "calls").String())
			// A small stack bound makes loss of final-step tail-call
			// optimization visible without a large or expensive recursion.
			env.Runtime.Stack.MaxHeightPhysical = 40
			result = env.LoadString("thread.lisp", fmt.Sprintf(`
				(defun countdown (n)
				  (if (= n 0) 'done (%s (- n 1) (countdown))))
				(countdown 100)`, thread))
			assert.Equal(t, "'done", result.String())
		})
	}
}

func TestThreadRejectsNonFunctions(t *testing.T) {
	for _, thread := range []string{"thread-first", "thread-last"} {
		for _, step := range []string{
			`(42 (set! ran true))`,
			`("f" (set! ran true))`,
			`((quote f) (set! ran true))`,
		} {
			t.Run(thread+"/"+step, func(t *testing.T) {
				env := newCallSemanticsEnv(t)
				require.NoError(t, lisp.GoError(env.LoadString("thread.lisp", `(set 'ran false)`)))
				result := env.LoadString("thread.lisp", fmt.Sprintf(`(%s true %s)`, thread, step))
				assert.Equal(t, "false", env.LoadString("thread.lisp", "ran").String(), "invalid steps must be rejected before evaluating their arguments")
				require.Equal(t, lisp.LError, result.Type)
				assert.Contains(t, result.String(), "thread step is not a function")
				assert.False(t, lisp.IsInternalPanic(result))
			})
		}
	}
}

// Macro and special operator steps work as they did before v1.62
// (luthersystems/elps#820).  The step gets the value as a quoted datum, so
// the value is evaluated once and never runs as code.
func TestThreadMacroAndOperatorSteps(t *testing.T) {
	const defs = `
		(defmacro my-default (x d)
		  (quasiquote (if (nil? (unquote x)) (unquote d) (unquote x))))
		(defmacro last-default (d x)
		  (quasiquote (if (nil? (unquote x)) (unquote d) (unquote x))))
		(defun add1 (x) (+ x 1))`
	for _, tc := range []struct{ expr, want string }{
		// The examples of the issue.
		{`(thread-first () (my-default 0) (+ 1))`, "1"},
		{`(thread-last () (default 0) (+ 1))`, "1"},
		{`(thread-first () (default 0) (+ 1))`, "1"},
		{`(thread-last () (my-default 0) (+ 1))`, "1"},
		// A macro or operator step at the first, a middle and the last
		// position.
		{`(thread-first () (my-default 1) (add1) (add1))`, "3"},
		{`(thread-first 1 (add1) (my-default 0) (add1))`, "3"},
		{`(thread-first 1 (add1) (add1) (my-default 0))`, "3"},
		{`(thread-last () (last-default 1) (add1) (add1))`, "3"},
		{`(thread-last 1 (add1) (last-default 0) (add1))`, "3"},
		{`(thread-last 1 (add1) (add1) (last-default 0))`, "3"},
		{`(thread-last 1 (add1) (default 0) (add1))`, "1"},
		{`(thread-last () (default 1) (add1) (add1))`, "3"},
		{`(thread-last 1 (add1) (add1) (default ()))`, "3"},
		{`(thread-first () (default 2) (my-default 0) (default 9))`, "2"},
		// The argument position of the value.
		{`(thread-first 10 (if 'yes 'no))`, "'yes"},
		{`(thread-last () (if 'yes 'no))`, "'no"},
		{`(thread-first 1 (and 2))`, "2"},
		{`(thread-last 1 (or ()))`, "1"},
		{`(thread-first 3 (when))`, "()"},
		// A list or symbol value is data: it is not executed or looked up.
		{`(thread-first '(unbound-name) (default 0) (car))`, "unbound-name"},
		{`(thread-last '(unbound-name) (last-default 0) (car))`, "unbound-name"},
		{`(thread-last '(unbound-name) (default ()) (car))`, "unbound-name"},
		{`(thread-first '(unbound-name) (car) (default 0) (symbol?))`, "true"},
		{`(thread-first '(unbound-name) (car) (my-default 0) (symbol?))`, "true"},
		{`(thread-first '((no-such-fn 1)) (car) (default 0) (car))`, "no-such-fn"},
		{`(thread-last '(1 2) (last-default 0) (map 'list add1))`, "'(2 3)"},
		// A quoted value keeps its quote depth.
		{`(thread-first '(1 2) (default 0))`, "'(1 2)"},
		{`(thread-first ''a (default 0))`, "''a"},
		{`(thread-first 'a (default 0))`, "'a"},
		// Nil stays unquoted nil.
		{`(thread-last () (default ()) (default ()))`, "()"},
		{`(thread-first () (when true))`, "()"},
		{`(thread-first () (my-default ()))`, "()"},
	} {
		t.Run(tc.expr, func(t *testing.T) {
			env := newCallSemanticsEnv(t)
			require.NoError(t, lisp.GoError(env.LoadString("thread.lisp", defs)))
			result := env.LoadString("thread.lisp", tc.expr)
			assert.Equal(t, tc.want, result.String())
		})
	}
}

func TestThreadMacroStepEvaluatesOnce(t *testing.T) {
	for _, thread := range []string{"thread-first", "thread-last"} {
		t.Run(thread, func(t *testing.T) {
			env := newCallSemanticsEnv(t)
			step := "default"
			if thread == "thread-last" {
				step = "last-default"
			}
			result := env.LoadString("thread.lisp", fmt.Sprintf(`
				(defmacro last-default (d x)
				  (quasiquote (default (unquote x) (unquote d))))
				(set 'calls 0)
				(set 'fallback false)
				(%s (progn (set! calls (+ calls 1)) 5)
				    (%s (set! fallback true))
				    (+ 1))`, thread, step))
			assert.Equal(t, "6", result.String())
			assert.Equal(t, "1", env.LoadString("thread.lisp", "calls").String(), "the initial expression must be evaluated once")
			assert.Equal(t, "false", env.LoadString("thread.lisp", "fallback").String(), "the default fallback must not run for a non-nil value")
		})
	}
}

func TestThreadMacroStepErrorStopsPipeline(t *testing.T) {
	for _, thread := range []string{"thread-first", "thread-last"} {
		t.Run(thread, func(t *testing.T) {
			env := newCallSemanticsEnv(t)
			result := env.LoadString("thread.lisp", fmt.Sprintf(`
				(set 'ran false)
				(%s () (default (error 'boom "fallback")) ((progn (set! ran true) identity)))`, thread))
			require.Equal(t, lisp.LError, result.Type)
			assert.Equal(t, "boom", result.Str)
			assert.Equal(t, "false", env.LoadString("thread.lisp", "ran").String(), "an error must stop the pipeline")
		})
	}
}

func TestThreadOperatorFinalStepIsTailCall(t *testing.T) {
	env := newCallSemanticsEnv(t)
	// A small stack bound makes loss of final-step tail-call optimization
	// visible without a large or expensive recursion.
	env.Runtime.Stack.MaxHeightPhysical = 40
	result := env.LoadString("thread.lisp", `
		(defun countdown (n)
		  (thread-last 'done (if (> n 0) (countdown (- n 1)))))
		(countdown 100)`)
	assert.Equal(t, "'done", result.String())
}

func TestLambdaListCreationValidation(t *testing.T) {
	for _, constructor := range []string{
		`(lambda (%s) 1)`, `(defun bad (%s) 1)`, `(defmacro bad (%s) 1)`,
		`(labels ((bad (%s) 1)) 42)`, `(flet ((bad (%s) 1)) 42)`,
	} {
		for _, tc := range []struct{ formals, message string }{
			{"&rest a &rest b", "function formal argument list contains a control symbol at an invalid location: &rest"},
			{"&rest", "function formal argument list contains a control symbol at an invalid location: &rest"},
			{"&rest a &optional b", "function formal argument list contains a control symbol at an invalid location: &rest"},
			{"&rest a &key b", "function formal argument list contains a control symbol at an invalid location: &rest"},
			{"&rest a b", "function formal argument list contains a control symbol at an invalid location: &rest"},
			{"&bogus a", "function formal argument list contains invalid control symbol ``&bogus''"},
			{"&optional", "function formal argument list: &optional must be followed by at least one parameter name"},
			{"&key", "function formal argument list: &key must be followed by at least one parameter name"},
			{"a &optional", "function formal argument list: &optional must be followed by at least one parameter name"},
			{"a &key", "function formal argument list: &key must be followed by at least one parameter name"},
			// A marker group closed by the NEXT marker declares nothing;
			// these lists used to be accepted, and the optional they seem
			// to offer never existed.
			{"a &optional &rest b", "function formal argument list: &optional must be followed by at least one parameter name"},
			{"a &optional &key b", "function formal argument list: &optional must be followed by at least one parameter name"},
			{"&key &rest b", "function formal argument list: &key must be followed by at least one parameter name"},
			{"&key a &optional b", "function formal argument list contains a control symbol at an invalid location: &key"},
			{"&key a &key b", "function formal argument list contains a control symbol at an invalid location: &key"},
			{"&optional a &optional b", "function formal argument list contains a control symbol at an invalid location: &optional"},
			{"&key (a 1)", "first argument contains a non-symbol: list"},
			{"x x", "duplicate formal argument name: x"},
			{"x &optional x", "duplicate formal argument name: x"},
			{"x &rest x", "duplicate formal argument name: x"},
			{"x &key x", "duplicate formal argument name: x"},
		} {
			source := fmt.Sprintf(constructor, tc.formals)
			t.Run(source, func(t *testing.T) {
				result := newCallSemanticsEnv(t).LoadString("formals.lisp", source)
				require.Equal(t, lisp.LError, result.Type, "creation accepted %s: %s", source, result)
				require.Len(t, result.Cells, 1)
				assert.Equal(t, tc.message, result.Cells[0].Str)
			})
		}
	}
}

func TestLambdaListValidAndDuplicateCompatibility(t *testing.T) {
	for _, tc := range []struct{ source, want string }{
		{`((lambda (a &optional b) (list a b)) 1)`, "'(1 ())"},
		{`((lambda (a &optional b) (list a b)) 1 2)`, "'(1 2)"},
		{`((lambda (a &rest r) (list a r)) 1 2 3)`, "'(1 '(2 3))"},
		{`((lambda (a &key k) (list a k)) 1 :k 2)`, "'(1 2)"},
		{`((lambda (&optional a &rest r) (list a r)))`, "'(() '())"},
		{`((lambda (&optional a &rest r) (list a r)) 1 2)`, "'(1 '(2))"},
		{`((lambda (&key a b) (list a b)) :b 2 :a 1)`, "'(1 2)"},
		{`((lambda (a &optional b &key k) (list a b k)) 1 2 :k 3)`, "'(1 2 3)"},
		{`(let ((x 1) (x 2)) x)`, "2"},
		{`(let* ((x 1) (x (+ x 1))) x)`, "2"},
		{`(labels ((f (x) 1) (f (x) 2)) (f 0))`, "2"},
		{`(flet ((f (x) 1) (f (x) 2)) (f 0))`, "2"},
		{`((lambda (a &key b) (list a b)) 1 :b 2 :b 3)`, "'(1 3)"},
	} {
		t.Run(tc.source, func(t *testing.T) {
			result := newCallSemanticsEnv(t).LoadString("formals.lisp", tc.source)
			assert.Equal(t, tc.want, result.String())
		})
	}
}

func TestLambdaListLarge(t *testing.T) {
	// Exercise generated lists beyond the validator's small-list fast path.
	env := newCallSemanticsEnv(t)
	names := make([]string, 0, 21)
	for i := range 20 {
		names = append(names, fmt.Sprintf("x%d", i))
	}
	require.Equal(t, lisp.LFun, env.Lambda(lisp.Formals(names...), nil).Type)
	names = append(names, "x0")
	result := env.Lambda(lisp.Formals(names...), nil)
	require.Equal(t, lisp.LError, result.Type)
	assert.Equal(t, "duplicate formal argument name: x0", result.Cells[0].Str)
}

// The blank formal _ works like Go's blank identifier: a lambda list may
// repeat it, it binds nothing, and reading it is an error.  Phyla written
// before the duplicate-name check take ignored arguments as (_ _ id).
func TestBlankFormal(t *testing.T) {
	const blankRead = "cannot use _ as value: _ binds nothing; give the argument or variable a name to read it"
	for _, constructor := range []string{
		`((lambda (%s) id) 1 2 3)`,
		`(defun f (%s) id) (f 1 2 3)`,
		`(defmacro m (%s) id) (m 1 2 3)`,
		`(labels ((f (%s) id)) (f 1 2 3))`,
		`(flet ((f (%s) id)) (f 1 2 3))`,
		`(macrolet ((m (%s) id)) (m 1 2 3))`,
	} {
		source := fmt.Sprintf(constructor, "_ _ id")
		t.Run(source, func(t *testing.T) {
			result := newCallSemanticsEnv(t).LoadString("blank.lisp", source)
			assert.Equal(t, "3", result.String())
		})
	}
	for _, tc := range []struct{ source, want string }{
		// Every lambda-list group may hold _, more than once.
		{`((lambda (_ &optional _ &rest _) 'ok) 1 2 3 4)`, "'ok"},
		{`((lambda (_ &key _ a) a) 1 :_ 2 :a 3)`, "3"},
		{`((lambda (&rest _) 'ok))`, "'ok"},
		// A repeated real name is still refused, next to blanks too.
		{`(lambda (_ a _ a) a)`, "duplicate formal argument name: a"},
		// Reading _ is an error wherever it was written, and with any
		// number of _ formals: a single _ binds nothing either.
		{`((lambda (_ _) _) 1 2)`, blankRead},
		{`((lambda (_) _) 1)`, blankRead},
		{`((lambda (c &rest _) (car _)) 1 2)`, blankRead},
		{`(let ((_ 1)) _)`, blankRead},
		{`(dotimes (_ 2) _)`, blankRead},
		// A package binding of _ cannot be read, so no outer _ leaks into
		// a function that ignored its argument.
		{`(set '_ 1) ((lambda (_ _) _) 2 3)`, blankRead},
		{`(set '_ 1) user:_`, blankRead},
		{`(set '_ 1) _`, blankRead},
		// A function designator resolves through the package too.
		{`(defun _ (x) x) (funcall '_ 1)`, blankRead},
		{`(defun _ (x) x) (map 'list '_ '(1))`, blankRead},
		// set returns the value it was given, as for any other name.
		{`(set '_ 1)`, "1"},
		{`(set 'user:_ 1)`, "1"},
		// Assigning _ discards the value, as Go's _ = v does.
		{`(set! _ 1)`, "()"},
		{`(let* ((_ 1) (_ 2) (x 3)) x)`, "3"},
		// :_ is a keyword, not the blank name.
		{`:_`, ":_"},
		{`(set ':_ 1)`, "value cannot be assigned to a keyword: :_"},
	} {
		t.Run(tc.source, func(t *testing.T) {
			result := newCallSemanticsEnv(t).LoadString("blank.lisp", tc.source)
			if result.Type == lisp.LError {
				require.Len(t, result.Cells, 1)
				assert.Equal(t, tc.want, result.Cells[0].Str)
				return
			}
			assert.Equal(t, tc.want, result.String())
		})
	}
	t.Run("large list", func(t *testing.T) {
		// Past the validator's small-list scan, blanks may still repeat.
		env := newCallSemanticsEnv(t)
		names := make([]string, 0, 21)
		for range 20 {
			names = append(names, "_")
		}
		names = append(names, "id")
		require.Equal(t, lisp.LFun, env.Lambda(lisp.Formals(names...), nil).Type)
	})
	t.Run("Get", func(t *testing.T) {
		// The Go API refuses the read too, with the error's source at the
		// symbol.
		env := newCallSemanticsEnv(t)
		result := env.Get(lisp.Symbol("_"))
		require.Equal(t, lisp.LError, result.Type)
		assert.Equal(t, blankRead, result.Cells[0].Str)
	})
}

func TestLambdaListCallBackstop(t *testing.T) {
	for _, tc := range []struct{ formals, message string }{
		{"&rest", "function formal argument list contains a control symbol at an invalid location: &rest"},
		{"&bogus a", "function formal argument list contains invalid control symbol ``&bogus''"},
	} {
		t.Run(tc.formals, func(t *testing.T) {
			env := newCallSemanticsEnv(t)
			formals := env.LoadString("formals.lisp", "'("+tc.formals+")")
			require.NoError(t, lisp.GoError(formals))
			called := false
			env.AddBuiltins(true, elpsutil.Function("bad-formals", formals,
				func(*lisp.LEnv, *lisp.LVal) *lisp.LVal {
					called = true
					return lisp.Nil()
				}))
			result := env.LoadString("formals.lisp", "(bad-formals)")
			require.Equal(t, lisp.LError, result.Type)
			assert.Equal(t, tc.message, result.Cells[0].Str)
			assert.False(t, called)
		})
	}
}

// Function-only pipelines keep their step count (luthersystems/elps#820).
// The counts were measured before macro and operator steps were accepted.
func TestThreadFunctionStepCount(t *testing.T) {
	for _, tc := range []struct {
		expr  string
		steps int64
	}{
		{`(thread-first 1 (+ 2) (* 3) (- 1))`, 12},
		{`(thread-last 1 (+ 2) (* 3) (- 1))`, 12},
	} {
		t.Run(tc.expr, func(t *testing.T) {
			env := newLimitTestEnv(t, lisp.WithMaxSteps(1<<40))
			result := env.LoadString("thread.lisp", tc.expr)
			require.NoError(t, lisp.GoError(result))
			assert.Equal(t, tc.steps, env.Runtime.Steps())
		})
	}
}
