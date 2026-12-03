// Copyright © 2026 The ELPS authors

package libjson

import "github.com/luthersystems/elps/lisp"

// LoadIndirectForTest exposes the original two-step decode so the fuzz
// differential can compare it with the direct decoder (elps#689).
func LoadIndirectForTest(b []byte, opts LoadOpts) *lisp.LVal {
	return (&Serializer{}).loadIndirect(b, opts)
}

// LoadStringForTest exposes the loader of json:load-string, whose direct
// decoder reads the string in place (elps#1026), for the same differential.
func LoadStringForTest(src string, opts LoadOpts) *lisp.LVal {
	return (&Serializer{}).loadString(src, opts)
}
