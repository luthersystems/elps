// Copyright © 2026 The ELPS authors

package lisp_test

import (
	"strings"
	"testing"

	"github.com/luthersystems/elps/lisp"
	"github.com/luthersystems/elps/parser"
)

// BenchmarkConcatString measures (concat 'string ...) building a 4 KiB
// result from three strings, the shape of a phylum assembling a key or a
// CSV line.  The timed loop evaluates one parsed call, so it measures the
// builtin and not the reader.
func BenchmarkConcatString(b *testing.B) {
	env := lisp.NewEnv(nil)
	env.Runtime.Reader = parser.NewReader()
	if rc := lisp.InitializeUserEnv(env); rc.Type == lisp.LError {
		b.Fatal(rc)
	}
	if rc := env.InPackage(lisp.String(lisp.DefaultUserPackage)); rc.Type == lisp.LError {
		b.Fatal(rc)
	}
	line := strings.Repeat("account,", 512)
	if rc := env.Put(lisp.Symbol("line"), lisp.String(line)); rc.Type == lisp.LError {
		b.Fatal(rc)
	}
	exprs, err := env.Runtime.Reader.Read("concat", strings.NewReader(`(concat 'string "head" line "tail")`))
	if err != nil || len(exprs) != 1 {
		b.Fatal(err, len(exprs))
	}
	want := len("head") + len(line) + len("tail")
	b.ReportAllocs()
	for b.Loop() {
		v := env.Eval(exprs[0])
		if v.Type != lisp.LString || len(v.Str) != want {
			b.Fatal(v)
		}
	}
}
