// Copyright © 2026 The ELPS authors

package lisp

import (
	"testing"

	"github.com/stretchr/testify/assert"
	"github.com/stretchr/testify/require"
)

// TestCanonicalTextHostOperator: a host can register its own operator under
// a name elps uses, in package lisp.  What it does with its arguments is not
// known, so it can read the name of a local.
func TestCanonicalTextHostOperator(t *testing.T) {
	form := func() *LVal {
		return SExpr([]*LVal{Symbol("lambda"), SExpr([]*LVal{Symbol("x")}),
			SExpr([]*LVal{Symbol("when"), Symbol("x"), Int(2)})})
	}
	env := NewEnv(nil)
	require.True(t, InitializeUserEnv(env).IsNil())
	text, err := env.CanonicalText(form(), nil)
	require.NoError(t, err)
	assert.Equal(t, `(lambda (#1) (when #1 2))`, text)

	pkg := env.Runtime.Package
	env.Runtime.Package = env.Runtime.Registry.Package(DefaultLangPackage)
	env.AddSpecialOps(true, &hostNameOp{})
	env.Runtime.Package = pkg
	require.True(t, env.UsePackage(Symbol(DefaultLangPackage)).IsNil())
	text, err = env.CanonicalText(form(), nil)
	require.NoError(t, err)
	assert.Equal(t, `(lambda (x) (when x 2))`, text)
}

type hostNameOp struct{}

func (*hostNameOp) Name() string                   { return "when" }
func (*hostNameOp) Formals() *LVal                 { return Formals("name", "value") }
func (*hostNameOp) Eval(_ *LEnv, args *LVal) *LVal { return String(args.Cells[0].Str) }
