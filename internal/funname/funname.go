// Copyright © 2026 The ELPS authors

// Package funname turns a function's identity into the name that programs
// and people read.
//
// A function that no name was given still needs an identity: tail calls and
// the name tables compare it, so it holds a number that is unique in its
// runtime.  That number counts how many environments or validators elps made
// before, so it moves when elps makes one more or one fewer.  Text that
// showed it changed with unrelated releases, and peers that must agree on
// output had to upgrade together.  So text shows a fixed word instead, and
// only the identity keeps the number.
//
// The package is internal and separate because lisp and libschema each make
// such identities, and one place has to know both.
package funname

import "strings"

// Prefixes of numbered identities.  Digits follow, and nothing else.
const (
	// LambdaPrefix starts the identity of a function Lisp code made.
	LambdaPrefix = "_fun"
	// ValidatorPrefix starts the identity of a schema validator.
	ValidatorPrefix = "_validation_fun_"
)

// Display returns the name to show for the identity fid of a function with
// no name of its own: "lambda", "validator", or fid when it holds no number
// of elps's.  The words tell the reader what the function is; the frame's
// source location tells two of them apart.
//
// It works on the identity, when text is made, rather than storing a name
// in each function: a call then costs what it did, and code that asks
// whether a function has a name still gets the right answer.
func Display(fid string) string {
	switch {
	case numbered(fid, LambdaPrefix):
		return "lambda"
	case numbered(fid, ValidatorPrefix):
		return "validator"
	}
	return fid
}

func numbered(fid, prefix string) bool {
	digits, ok := strings.CutPrefix(fid, prefix)
	return ok && digits != "" && strings.Trim(digits, "0123456789") == ""
}
