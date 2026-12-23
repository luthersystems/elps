// Copyright © 2026 The ELPS authors

package lisplib_test

import (
	"context"
	"go/ast"
	"go/parser"
	"go/token"
	"io/fs"
	"path/filepath"
	"strings"
	"testing"

	"github.com/stretchr/testify/assert"
	"github.com/stretchr/testify/require"

	"github.com/luthersystems/elps/lisp"
	"github.com/luthersystems/elps/lisp/lisplib"
	"github.com/luthersystems/elps/lisp/lisplib/libjson"
	elpsparser "github.com/luthersystems/elps/parser"
)

func newInternalNamesEnv(t *testing.T) *lisp.LEnv {
	t.Helper()
	env := lisp.NewEnv(nil)
	env.Runtime.Reader = elpsparser.NewReader()
	require.True(t, lisp.InitializeUserEnv(env).IsNil())
	require.True(t, lisplib.LoadLibrary(env).IsNil())
	require.True(t, env.InPackage(lisp.String(lisp.DefaultUserPackage)).IsNil())
	require.False(t, env.LoadString("use", `(use-package 'testing)`).IsError())
	return env
}

// TestLibraryLeavesGensymAlone checks that only the program's own gensym
// moves the counter gensym reads.  A program can print or store those
// names, so elps using the counter for its own names made each change to
// how many it takes (elps#992, elps#994) visible to programs, and to peers
// that must agree on output.
func TestLibraryLeavesGensymAlone(t *testing.T) {
	for _, form := range []string{
		`(s:make-validator "a" s:int (s:gt 1))`,
		`(s:validate (s:has-key "x" s:int) (sorted-map "x" 1))`,
		`(s:make-record "p" (s:has-key "x" s:int))`,
		`(assert (= 5 ((curry-function + 2) 3)))`,
		`(assert (= 6 ((curry-function (curry-function + 1) 2) 3)))`,
		`(assert (= 1 (trace (trace 1))))`,
		`(progn (deftype box (x) x) (assert (= 3 (user-data (new box 3)))))`,
		`(benchmark-simple "b" (+ 1 2))`,
		`(assert-string= "a" "a")`, `(assert= 1 1)`, `(assert-equal 1 1)`,
		`(assert-nil ())`, `(assert-not-nil 1)`, `(assert-not false)`,
	} {
		t.Run(form, func(t *testing.T) {
			env := newInternalNamesEnv(t)
			r := env.LoadString("form", form)
			require.False(t, r.IsError(), "%v", r)
			assert.Equal(t, "gen00000001", env.LoadString("g", `(gensym)`).String())
		})
	}
}

// TestInternalNamesInStableCode checks what taking the names off the
// counter allows: each of these is an ordinary computation in stable code.
func TestInternalNamesInStableCode(t *testing.T) {
	env := newInternalNamesEnv(t)
	require.False(t, env.LoadString("setup", `(set 'point (s:make-record "point" (s:has-key "x" s:int)))`).IsError())
	call := func(src string) *lisp.LVal {
		return lisp.ValueOrError(env.CallStable(env.LoadString("test", src)))
	}
	for src, want := range map[string]string{
		`(stable (lambda () (s:validate (s:has-key "x" s:int) (sorted-map "x" 1))))`:      `"x"`,
		`(stable (lambda () (funcall (curry-function + 2) 3)))`:                           `5`,
		`(stable (lambda () (trace 7)))`:                                                  `7`,
		`(stable (lambda () (equal? (macroexpand '(trace 1)) (macroexpand '(trace 1)))))`: `true`,
	} {
		assert.Equal(t, want, call(src).String(), src)
	}
	for _, form := range []string{
		`(s:make-validator "a" s:int (s:gt 1) (s:lt 9))`, `(s:in 1 2)`,
		`(s:gt 1)`, `(s:gte 1)`, `(s:lt 1)`, `(s:lte 1)`, `(s:positive)`, `(s:negative)`,
		`(s:len 1)`, `(s:lengt 1)`, `(s:lengte 1)`, `(s:lenlt 1)`, `(s:lenlte 1)`,
		`(s:of s:int)`, `(s:has-key "x" s:int)`, `(s:may-have-key "x" s:int)`,
		`(s:no-other-keys (s:has-key "x" s:int))`, `(s:when "x" (s:is-true) "y" (s:is-true))`,
		`(s:is-true)`, `(s:is-false)`, `(s:is-truthy)`, `(s:is-falsy)`,
		`(s:not (s:gt 1))`, `(s:regexp "a")`, `(s:map-of s:string s:int)`, `(s:ref point)`,
	} {
		v := call(`(stable (lambda () ` + form + `))`)
		assert.Equal(t, lisp.LFun, v.Type, "%s: %v", form, v)
	}
	assert.Equal(t, "gen00000001", env.LoadString("g", `(gensym)`).String())
}

// TestInternalNamesHygiene checks that the core macros' temporaries, which
// equal arguments make equal, do not capture each other: when one macro's
// call holds another's, when the inner call comes from a Lisp macro and so
// expands later, and when a Lisp macro takes the temporary out of one
// expansion and passes it to another.
func TestInternalNamesHygiene(t *testing.T) {
	env := newInternalNamesEnv(t)
	require.False(t, env.LoadString("setup", `
		(defmacro add-to (n) (quasiquote (curry-function + (unquote n))))
		(defmacro traced (x) (quasiquote (trace (unquote x))))
		(defmacro reuse-rest ()
			(let ([r (second (second (macroexpand-1 '(curry-function + 1))))])
				(quasiquote (lambda (&rest (unquote r)) (funcall (curry-function list (unquote r)) (apply + 1 (unquote r)))))))`).IsError())
	for src, want := range map[string]string{
		`((curry-function (curry-function list 1) 2) 3)`:                                           `'(1 2 3)`,
		`((reuse-rest) 2 3)`:                                                                       `'('(2 3) 6)`,
		`((curry-function (add-to 1) 2) 3)`:                                                        `6`,
		`((curry-function list ((add-to 1) 2)) ((add-to 3) 4))`:                                    `'(3 7)`,
		`(map 'list (curry-function (lambda (a b) (funcall (add-to a) b)) 10) '(1 2))`:             `'(11 12)`,
		`(+ (trace (+ (traced 1) (trace 2))) (traced (trace 3)))`:                                  `6`,
		`(progn (deftype pair (a b) (list (traced a) ((add-to b) 1))) (user-data (new pair 1 2)))`: `'(1 3)`,
	} {
		assert.Equal(t, want, env.LoadString("test", src).String(), src)
	}
}

// TestMacroTempCost checks that naming a temporary from large arguments
// costs steps, so a step limit bounds it, and that ordinary ones cost none.
func TestMacroTempCost(t *testing.T) {
	env := newInternalNamesEnv(t)
	steps := func(n int) int64 {
		form := "(curry-function list '(" + strings.Repeat("a ", n) + "))"
		before := env.Runtime.TotalSteps()
		v := env.LoadStringContext(context.Background(), "test", form)
		require.False(t, v.IsError(), "%v", v)
		return env.Runtime.TotalSteps() - before
	}
	small := steps(1)
	require.Positive(t, small)
	assert.Equal(t, small, steps(900))
	assert.Equal(t, steps(5000)+1000, steps(6000))
}

// TestMacroTempHighestLevel checks that an argument symbol of the highest
// level, which typed JSON can load though source cannot spell it, is an
// error the program can handle.  NewGenSyms panics on it.
func TestMacroTempHighestLevel(t *testing.T) {
	env := newInternalNamesEnv(t)
	require.False(t, env.LoadString("setup",
		`(set 'top (json:load-string "\"~$a@18446744073709551615@1\"" :typed true))`).IsError())
	for _, form := range []string{
		`(trace (quote (unquote top)))`,
		`(curry-function identity (quote (unquote top)))`,
	} {
		v := env.LoadString("test", "(handler-bind ((condition (lambda (c &rest _) 'handled))) (eval (quasiquote "+form+")))")
		assert.Equal(t, "'handled", v.String(), form)
	}
}

// TestOnlyGensymMovesTheCounter reads elps's own source: nothing but the
// gensym builtin may call GenSym.  The test above covers what elps does
// today; this one stops a new macro from bringing the coupling back.
func TestOnlyGensymMovesTheCounter(t *testing.T) {
	allowed := map[string]bool{"builtinGensym": true, "GenSym": true}
	root := filepath.Join("..", "..")
	found := 0
	require.NoError(t, filepath.WalkDir(root, func(path string, d fs.DirEntry, err error) error {
		if err != nil {
			return err
		}
		// A dot directory may hold another checkout (.claude/worktrees).
		if d.IsDir() && path != root && (strings.HasPrefix(d.Name(), ".") || d.Name() == "node_modules" || d.Name() == "testdata") {
			return filepath.SkipDir
		}
		if !strings.HasSuffix(path, ".go") || strings.HasSuffix(path, "_test.go") {
			return nil
		}
		f, err := parser.ParseFile(token.NewFileSet(), path, nil, 0)
		if err != nil {
			return err
		}
		for _, decl := range f.Decls {
			fn, ok := decl.(*ast.FuncDecl)
			if !ok {
				continue
			}
			ast.Inspect(fn, func(n ast.Node) bool {
				call, ok := n.(*ast.CallExpr)
				if !ok {
					return true
				}
				if sel, ok := call.Fun.(*ast.SelectorExpr); ok && sel.Sel.Name == "GenSym" {
					found++
					assert.True(t, allowed[fn.Name.Name], "%s: %s calls GenSym; use NewGenSyms for a macro's temporaries and GenInternalID for a value's name", path, fn.Name.Name)
				}
				return true
			})
		}
		return nil
	}))
	assert.Equal(t, 2, found, "the scan should see gensym's own calls")
}

// TestUnnamedFunctionNames checks that text a program or a person reads
// does not depend on how many environments, validators or names came
// before.  It runs each failing program after different amounts of such
// work: a release that makes one environment fewer looks the same to a
// program as less work before it.
func TestUnnamedFunctionNames(t *testing.T) {
	for _, tc := range []struct{ src, message, functions string }{
		{`((lambda (x) x))`, "lambda: invalid number of arguments: 0", `'("user:lambda")`},
		{`(funcall (lambda (x) (+ x "y")) 1)`, "lisp:+: argument is not a number: string", `'("lisp:+" "user:lambda" "lisp:funcall")`},
		{`(funcall (s:gt 5) 1 2)`, "s:validator: invalid number of arguments: 2", `'("s:validator" "lisp:funcall")`},
		{`(funcall (s:make-validator "small" s:int) 1 2)`, "s:validator: invalid number of arguments: 2", `'("s:validator" "lisp:funcall")`},
		{`(map 'list (curry-function + 1) '("x"))`, "lisp:+: argument is not a number: string", `'("lisp:+" "lisp:apply" "user:lambda" "lisp:map")`},
		{`(new lisp:typedef 1 identity)`, "lisp:typedef: first argument is not a symbol: 'int", `'("lisp:typedef" "lisp:new")`},
	} {
		var first string
		for _, work := range []int{0, 1, 7} {
			env := newInternalNamesEnv(t)
			for range work {
				require.False(t, env.LoadString("work", `(let ((a 1)) (s:gt a) (gensym) (lambda () a))`).IsError())
			}
			err := lisp.GoError(env.LoadString("p.lisp", tc.src))
			require.Error(t, err, tc.src)
			var ev *lisp.ErrorVal
			require.ErrorAs(t, err, &ev)
			var trace strings.Builder
			_, werr := ev.WriteTrace(&trace)
			require.NoError(t, werr)
			functions := env.LoadString("p.lisp", `(handler-bind ((condition (lambda (c &rest _)
				(map 'list (lambda (f) (get f "function")) (error-stack))))) `+tc.src+`)`).String()

			assert.Contains(t, err.Error(), tc.message, tc.src)
			// The innermost frames are the program's; handler-bind is below.
			assert.Equal(t, strings.TrimSuffix(tc.functions, ")")+` "lisp:handler-bind")`, functions, tc.src)
			for _, f := range (*lisp.LVal)(ev).CallStack().Frames {
				trace.WriteString(f.String() + "\n")
			}
			text := err.Error() + "\n" + trace.String()
			assert.NotContains(t, text, "_fun", tc.src)
			if first == "" {
				first = text
			}
			assert.Equal(t, first, text, "%s after %d rounds of other work", tc.src, work)
		}
	}
}

// TestSavedCurryBytes pins the bytes of a saved curry-function closure.  A
// host may store them where peers compare them, so a new name for the
// parameter is a breaking change even though the closure works the same.
func TestSavedCurryBytes(t *testing.T) {
	reg, err := libjson.NewFrozenDurableRegistry()
	require.NoError(t, err)
	for _, before := range []string{`()`, `(progn (gensym) (curry-function + 9) (s:gt 1))`} {
		env := newInternalNamesEnv(t)
		require.False(t, env.LoadString("before", before).IsError())
		b, err := libjson.DumpDurable(env, env.LoadString("c", `(curry-function + 1)`), reg)
		require.NoError(t, err)
		assert.Equal(t, `["~#durable",[1,["~#closure",["user",null,["~#code",[`+
			`["~#list",["~$\u0026rest","~$args@1@1"]],`+
			`["~#list",["~$lisp:apply","~$+",1,"~$args@1@1"]]]]]]]]`, string(b))
	}
}
