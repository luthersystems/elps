// Copyright © 2018 The ELPS authors

package libmath

import (
	"math"

	"github.com/luthersystems/elps/internal/detmath"
	"github.com/luthersystems/elps/lisp"
	"github.com/luthersystems/elps/lisp/lisplib/internal/libutil"
)

// DefaultPackageName is the package name used by LoadPackage.
const DefaultPackageName = "math"

// LoadPackage adds the math package to env
func LoadPackage(env *lisp.LEnv) *lisp.LVal {
	prevPkg := env.Runtime.Package.Name
	defer env.InPackage(lisp.Symbol(prevPkg))
	name := lisp.Symbol(DefaultPackageName)
	e := env.DefinePackage(name)
	if !e.IsNil() {
		return e
	}
	e = env.InPackage(name)
	if !e.IsNil() {
		return e
	}
	env.SetPackageDoc(`Mathematical functions: trigonometry, logarithms, exponents, absolute
		value, floor/ceiling, and mathematical constants (pi, inf). Each
		function gives the same result on every CPU.`)
	env.PutGlobal(lisp.Symbol("pi"), lisp.Float(math.Pi))
	env.SetSymbolDoc("pi", "The ratio of a circle's circumference to its diameter (3.14159...).")
	env.PutGlobal(lisp.Symbol("inf"), lisp.Float(math.Inf(1)))
	env.SetSymbolDoc("inf", "Positive infinity (IEEE 754).")
	env.PutGlobal(lisp.Symbol("-inf"), lisp.Float(math.Inf(-1)))
	env.SetSymbolDoc("-inf", "Negative infinity (IEEE 754).")
	env.Runtime.Package.Exports("pi", "inf", "-inf")
	for _, fn := range builtins {
		env.AddBuiltins(true, fn)
	}
	return lisp.Nil()
}

//elpsvet:allow package builtin table; formals are sealed by libutil at construction and shared via registrationFormals (lisp.LEnv.AddBuiltins)
var builtins = []lisp.LBuiltinDef{
	lisp.DropsArgList(libutil.FunctionDoc("nan?", lisp.Formals("number"), builtinIsNaN,
		`Returns true if number is IEEE 754 NaN (not-a-number). Integers
		always return false. Returns an error if the argument is not
		a number.`)),
	lisp.DropsArgList(libutil.FunctionDoc("abs", lisp.Formals("number"), builtinAbs,
		`Returns the absolute value of number. Preserves the type: an int
		argument returns an int, a float returns a float. Returns an
		error on integer overflow (min-int).`)),
	lisp.DropsArgList(libutil.FunctionDoc("ceil", lisp.Formals("number"), builtinCeil,
		`Returns the smallest float not less than number (rounds toward
		positive infinity). Integers are returned unchanged. The result
		is always a float for float input.`)),
	lisp.DropsArgList(libutil.FunctionDoc("floor", lisp.Formals("number"), builtinFloor,
		`Returns the largest float not greater than number (rounds toward
		negative infinity). Integers are returned unchanged. The result
		is always a float for float input.`)),
	libutil.FunctionDoc("sqrt", lisp.Formals("number"), builtinSqrt,
		`Returns the square root of number as a float. Accepts int or
		float arguments.`),
	libutil.FunctionDoc("exp", lisp.Formals("number"), builtinExp,
		`Returns e raised to the power of number (e^x) as a float.
		Accepts int or float arguments.`),
	libutil.FunctionDoc("ln", lisp.Formals("number"), builtinLn,
		`Returns the natural logarithm (base e) of number as a float.
		Accepts int or float arguments.`),
	libutil.FunctionDoc("log", lisp.Formals("base", "number"), builtinLog,
		`Returns the logarithm of number in the given base as a float.
		Both arguments must be numbers. Computed as ln(number)/ln(base).`),
	libutil.FunctionDoc("sin", lisp.Formals("radians"), builtinSin,
		`Returns the sine of radians as a float.`),
	libutil.FunctionDoc("sinh", lisp.Formals("radians"), builtinSinh,
		`Returns the hyperbolic sine of radians as a float.`),
	libutil.FunctionDoc("asin", lisp.Formals("radians"), builtinAsin,
		`Returns the arcsine (inverse sine) in radians as a float.
		The argument must be in the range [-1, 1].`),
	libutil.FunctionDoc("asinh", lisp.Formals("radians"), builtinAsinh,
		`Returns the inverse hyperbolic sine as a float.`),
	libutil.FunctionDoc("cos", lisp.Formals("radians"), builtinCos,
		`Returns the cosine of radians as a float.`),
	libutil.FunctionDoc("cosh", lisp.Formals("radians"), builtinCosh,
		`Returns the hyperbolic cosine of radians as a float.`),
	libutil.FunctionDoc("acos", lisp.Formals("radians"), builtinAcos,
		`Returns the arccosine (inverse cosine) in radians as a float.
		The argument must be in the range [-1, 1].`),
	libutil.FunctionDoc("acosh", lisp.Formals("radians"), builtinAcosh,
		`Returns the inverse hyperbolic cosine as a float. The argument
		must be >= 1.`),
	libutil.FunctionDoc("tan", lisp.Formals("radians"), builtinTan,
		`Returns the tangent of radians as a float.`),
	libutil.FunctionDoc("tanh", lisp.Formals("radians"), builtinTanh,
		`Returns the hyperbolic tangent of radians as a float.`),
	lisp.DropsArgList(libutil.FunctionDoc("atan", lisp.Formals("radians", lisp.OptArgSymbol, "quotient"), builtinAtan,
		`Returns the arctangent as a float. With one argument, returns
		atan(radians). With two arguments, returns atan2(radians,
		quotient), computing the angle in the correct quadrant.`)),
	libutil.FunctionDoc("atanh", lisp.Formals("radians"), builtinAtanh,
		`Returns the inverse hyperbolic tangent as a float. The argument
		must be in the range (-1, 1).`),
}

func builtinIsNaN(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
	x := args.Cells[0]
	switch x.Type {
	case lisp.LInt:
		return lisp.Bool(false)
	case lisp.LFloat:
		return lisp.Bool(math.IsNaN(x.Float))
	default:
		// Umm.. This is a strange error message.  Should this be true??
		return env.Errorf("argument is not a number: %v", x.Type)
	}
}

func builtinAbs(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
	x := args.Cells[0]
	switch x.Type {
	case lisp.LFloat:
		return lisp.Float(math.Abs(x.Float))
	case lisp.LInt:
		if x.Int > 0 {
			return x
		}
		abs := -x.Int
		if abs < 0 {
			return env.Errorf("integer overflow: absolute value overflows int")
		}
		return lisp.SharedInt(abs)
	default:
		return env.Errorf("argument is not a number: %v", x.Type)
	}
}

func builtinCeil(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
	x := args.Cells[0]
	if !x.IsNumeric() {
		return env.Errorf("argument is not a number: %v", x.Type)
	}
	if x.Type == lisp.LInt {
		return x
	}
	return lisp.Float(math.Ceil(x.Float))
}

func builtinFloor(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
	x := args.Cells[0]
	if !x.IsNumeric() {
		return env.Errorf("argument is not a number: %v", x.Type)
	}
	if x.Type == lisp.LInt {
		return x
	}
	return lisp.Float(math.Floor(x.Float))
}

// The functions below that round their result call internal/detmath, not
// Go's math package.  Go's math gives a different last bit on amd64 and on
// arm64 for some inputs, and an ELPS program can run on machines that must
// agree to the bit: substrate's endorsing peers, for one.  detmath gives
// every CPU the result Go's math gives on arm64.  Sqrt, ceil, floor and abs
// are exact on every CPU, so they stay on math.

var builtinLog = lisp.Func2E(func(_ *lisp.LEnv, b, x float64) (float64, error) {
	return detmath.Log(x) / detmath.Log(b), nil
})

var builtinSqrt = realFunc(math.Sqrt).builtin()

var builtinExp = realFunc(detmath.Exp).builtin()

var builtinLn = realFunc(detmath.Log).builtin()

var builtinSin = realFunc(detmath.Sin).builtin()

var builtinSinh = realFunc(detmath.Sinh).builtin()

var builtinAsin = realFunc(detmath.Asin).builtin()

var builtinAsinh = realFunc(detmath.Asinh).builtin()

var builtinCos = realFunc(detmath.Cos).builtin()

var builtinCosh = realFunc(detmath.Cosh).builtin()

var builtinAcos = realFunc(detmath.Acos).builtin()

var builtinAcosh = realFunc(detmath.Acosh).builtin()

var builtinTan = realFunc(detmath.Tan).builtin()

var builtinTanh = realFunc(detmath.Tanh).builtin()

// builtinAtan does not have the same signature as other trigonometric
// functions and must be implemented specially.
func builtinAtan(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
	x, q := args.ReqArg(env, 0), args.KeyArg(1)
	if x.IsError() {
		return x
	}
	if !x.IsNumeric() {
		return env.Errorf("argument is not a number: %v", x.Type)
	}
	if q.IsNil() {
		return lisp.Float(detmath.Atan(toFloat(x)))
	}
	if !q.IsNumeric() {
		return env.Errorf("second argument is not a number: %v", q.Type)
	}
	return lisp.Float(detmath.Atan2(toFloat(x), toFloat(q)))
}

var builtinAtanh = realFunc(detmath.Atanh).builtin()

// realFunc is a function of the real number line (potentially with special
// cases for NaN and -Inf/+Inf)
type realFunc func(float64) float64

// builtin returns fn as a builtin of one number.  An integer argument is
// converted to a float.
func (fn realFunc) builtin() lisp.LBuiltin {
	return lisp.Func1E(func(_ *lisp.LEnv, x float64) (float64, error) {
		return fn(x), nil
	})
}

func toFloat(x *lisp.LVal) float64 {
	if x.Type == lisp.LFloat {
		return x.Float
	}
	return float64(x.Int)
}
