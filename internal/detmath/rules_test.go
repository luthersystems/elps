// Copyright © 2026 The ELPS authors

package detmath

import (
	"go/ast"
	"go/importer"
	"go/parser"
	"go/printer"
	"go/token"
	"go/types"
	"path/filepath"
	"slices"
	"strconv"
	"strings"
	"testing"
)

// The tests in this file check how the package is written, not what it
// computes: each rule in the package doc that keeps a result the same on
// every CPU.  A golden test can only catch a broken rule on a CPU that CI
// runs and for an input it tries; these fail on any machine.

// exactMath are the math functions whose results are exact, or defined to
// the last bit by IEEE 754 (FMA and Sqrt), on every CPU.  Go's math.FMA
// rounds once on every CPU: it is one instruction where the CPU has one,
// and exact software where it does not.  The package may call no other
// math function: the others are assembly on some CPUs, or Go code that
// the compiler may fuse.
var exactMath = map[string]bool{
	"Abs":             true,
	"Copysign":        true,
	"FMA":             true,
	"Float64bits":     true,
	"Float64frombits": true,
	"Frexp":           true,
	"Inf":             true,
	"IsInf":           true,
	"IsNaN":           true,
	"Modf":            true,
	"NaN":             true,
	"Signbit":         true,
	"Sqrt":            true,
}

// loadPackage parses and type-checks the package's own files, without its
// tests.
func loadPackage(t *testing.T) (*token.FileSet, []*ast.File, *types.Info) {
	t.Helper()
	names, err := filepath.Glob("*.go")
	if err != nil {
		t.Fatal(err)
	}
	fset := token.NewFileSet()
	var files []*ast.File
	for _, name := range names {
		if strings.HasSuffix(name, "_test.go") {
			continue
		}
		f, err := parser.ParseFile(fset, name, nil, parser.SkipObjectResolution)
		if err != nil {
			t.Fatal(err)
		}
		files = append(files, f)
	}
	info := &types.Info{
		Types: map[ast.Expr]types.TypeAndValue{},
		Uses:  map[*ast.Ident]types.Object{},
	}
	conf := types.Config{Importer: importer.ForCompiler(fset, "source", nil)}
	if _, err := conf.Check("detmath", fset, files, info); err != nil {
		t.Fatal(err)
	}
	return fset, files, info
}

// TestEveryProductIsRounded fails a float product that is not the operand
// of a float64 conversion, and a float x *= y.  The compiler may fuse any
// other product into an add or a subtract, even one in a later statement or
// in a function the product is inlined into, and a CPU that fuses can then
// give a different result.  Where Go's arm64 build fuses, the package
// calls math.FMA, which has no product for a compiler to fuse.
func TestEveryProductIsRounded(t *testing.T) {
	fset, files, info := loadPackage(t)
	isFloat := func(e ast.Expr) bool {
		tv, ok := info.Types[e]
		if !ok || tv.Value != nil {
			// A constant product is computed exactly by the compiler and
			// rounded once, the same on every machine.
			return false
		}
		b, ok := tv.Type.Underlying().(*types.Basic)
		return ok && b.Info()&types.IsFloat != 0
	}
	isFloat64Conversion := func(n ast.Node) bool {
		call, ok := n.(*ast.CallExpr)
		if !ok || len(call.Args) != 1 {
			return false
		}
		tv, ok := info.Types[call.Fun]
		return ok && tv.IsType() && types.Identical(tv.Type, types.Typ[types.Float64])
	}
	text := func(n ast.Node) string {
		var b strings.Builder
		if err := printer.Fprint(&b, fset, n); err != nil {
			t.Fatal(err)
		}
		return b.String()
	}
	products := 0
	for _, f := range files {
		var stack []ast.Node
		ast.Inspect(f, func(n ast.Node) bool {
			if n == nil {
				stack = stack[:len(stack)-1]
				return false
			}
			var parent ast.Node
			if len(stack) > 0 {
				parent = stack[len(stack)-1]
			}
			switch x := n.(type) {
			case *ast.BinaryExpr:
				if x.Op == token.MUL && isFloat(x) {
					products++
					if !isFloat64Conversion(parent) {
						t.Errorf("%s: write float64(%s), so that the product is rounded on its own", fset.Position(x.Pos()), text(x))
					}
				}
			case *ast.AssignStmt:
				if x.Tok == token.MUL_ASSIGN && isFloat(x.Lhs[0]) {
					t.Errorf("%s: write x = float64(x * y) for %s, so that the product is rounded on its own", fset.Position(x.Pos()), text(x))
				}
			}
			stack = append(stack, n)
			return true
		})
	}
	// A check that finds nothing to check passes for the wrong reason, for
	// example if the files stopped parsing as the package.
	if products < 40 {
		t.Errorf("found %d float products, want the package's 50 or so", products)
	}
}

// TestOnlyExactMath fails a use of a math function outside exactMath, an
// import of any package but math and math/bits (which works on integers),
// and an assembly file.
func TestOnlyExactMath(t *testing.T) {
	fset, files, info := loadPackage(t)
	var errs []string
	for _, f := range files {
		for _, imp := range f.Imports {
			path, err := strconv.Unquote(imp.Path.Value)
			if err != nil {
				t.Fatal(err)
			}
			if path != "math" && path != "math/bits" {
				errs = append(errs, fset.Position(imp.Pos()).String()+": imports "+path+"; the package may import only math and math/bits")
			}
		}
	}
	for id, obj := range info.Uses {
		fn, ok := obj.(*types.Func)
		if !ok || fn.Pkg() == nil || fn.Pkg().Path() != "math" {
			continue
		}
		if !exactMath[fn.Name()] {
			errs = append(errs, fset.Position(id.Pos()).String()+": math."+fn.Name()+" can give a different result on another CPU; copy its Go code here instead")
		}
	}
	asm, err := filepath.Glob("*.s")
	if err != nil {
		t.Fatal(err)
	}
	for _, name := range asm {
		errs = append(errs, name+": the package has no assembly, so that every CPU runs the same code")
	}
	slices.Sort(errs)
	for _, e := range errs {
		t.Error(e)
	}
}
