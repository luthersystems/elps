// Copyright © 2026 The ELPS authors

package libjson

import (
	"fmt"
	"strings"
	"testing"

	"github.com/stretchr/testify/assert"
	"github.com/stretchr/testify/require"

	"github.com/luthersystems/elps/lisp"
)

// The direct decoder checks the JSON grammar itself (elps#1026), so these
// tests pin the line between the documents it decodes and the ones it
// declines.  FuzzLoadJSON checks the rule that matters for correctness over
// generated input: whatever the direct decoder does, the result is the one
// the two-step decode gives.  It cannot see a decoder that declines too
// much, which loses the speed and nothing else, so the first test checks
// that the decoder takes the documents it is for.

// directLoads runs both direct decoders on doc.
func directLoads(doc string, opts LoadOpts) map[string]func() (*lisp.LVal, bool) {
	return map[string]func() (*lisp.LVal, bool){
		"bytes":  func() (*lisp.LVal, bool) { return (&Serializer{}).loadDirect([]byte(doc), opts) },
		"string": func() (*lisp.LVal, bool) { return loadDirectString(doc, opts) },
	}
}

// Force several text blocks, then overwrite the input. Keys, string values
// and the spellings of numbers must survive both operations.
func TestDirectDecoderOwnsText(t *testing.T) {
	var doc strings.Builder
	doc.WriteByte('{')
	for i := range 80 {
		fmt.Fprintf(&doc, `"field-%d":["café-%d",%d.250,"line\n%d"],`, i, i, i, i)
	}
	// Exercise both sides of the cutoff for sharing a text block.
	fmt.Fprintf(&doc, `"end":["%s","%s"]}`, strings.Repeat("a", 16), strings.Repeat("b", 17))
	s := &Serializer{}
	for _, opts := range directOptSets {
		src := []byte(doc.String())
		want := s.loadIndirect(src, opts)
		require.False(t, want.IsError())
		got, ok := s.loadDirect(src, opts)
		require.True(t, ok)
		clear(src)
		require.Equal(t, want.String(), got.String(), "opts %+v", opts)
	}
}

var directOptSets = []LoadOpts{{}, {StringNumbers: true}, {ExactIntegers: true}}

func TestDirectDecoderDecodesValidJSON(t *testing.T) {
	docs := []string{
		`null`, `true`, `false`,
		`0`, `-0`, `1`, `-1`, `1.5`, `1e2`, `1E+2`, `1.5e-3`, `0.0`, `-0.0e-0`, `1e-400`,
		`9007199254740993`, `123456789012345678`,
		`""`, `"a"`, `"aé😀"`, "\"\x7f\"", `"\""`, `"\\"`, `"\/"`, `"\b\f\n\r\t"`,
		`"é"`, `"😀"`,
		// encoding/json decodes these two, with U+FFFD for the bad bytes or
		// the lone surrogate; the direct decoder hands them to it.
		"\"a\xffb\"", `"\ud800"`,
		`[]`, `{}`, `[1,2,3]`, `{"a":1}`, `{"":""}`, `{"a":{"b":[1,{"c":null}]}}`,
		// The last of a repeated key wins, as in encoding/json.
		`{"a":1,"a":2}`,
		" \t\n\r[ 1 , { \"a\" : [ true , null ] } , \"x\" ] \r\n",
		strings.Repeat("[", maxDirectDepth) + strings.Repeat("]", maxDirectDepth),
	}
	for _, doc := range docs {
		for _, opts := range directOptSets {
			want := (&Serializer{}).loadIndirect([]byte(doc), opts)
			require.False(t, want.IsError(), "%q: %v", doc, want)
			for input, load := range directLoads(doc, opts) {
				got, ok := load()
				require.True(t, ok, "the %s decoder declined %q (opts %+v)", input, doc, opts)
				assert.Equal(t, want.String(), got.String(), "%s, %q, opts %+v", input, doc, opts)
			}
		}
	}
}

// TestDirectDecoderDeclines checks that the direct decoder declines what
// encoding/json refuses, and what the two-step decode reports.
func TestDirectDecoderDeclines(t *testing.T) {
	docs := []struct {
		doc  string
		opts LoadOpts
	}{
		{doc: ``}, {doc: " \t"}, {doc: `nul`}, {doc: `nulll`}, {doc: `tru`}, {doc: `True`},
		{doc: `fals`}, {doc: `falsey`},
		{doc: `+1`}, {doc: `01`}, {doc: `-01`}, {doc: `-`}, {doc: `1.`}, {doc: `.5`}, {doc: `1e`},
		{doc: `1e+`}, {doc: `1.e2`}, {doc: `0x1`}, {doc: `NaN`}, {doc: `Infinity`}, {doc: `1 2`},
		{doc: `[`}, {doc: `]`}, {doc: `{`}, {doc: `}`}, {doc: `[1,]`}, {doc: `[,1]`}, {doc: `[1 2]`},
		{doc: `[1}`}, {doc: `{"a":1]`}, {doc: `{"a":1,}`}, {doc: `{"a" 1}`}, {doc: `{a:1}`},
		{doc: `{"a":1 "b":2}`}, {doc: `{"a"}`}, {doc: `{1:2}`}, {doc: `[1]]`},
		{doc: `"abc`}, {doc: "\"a\x01b\""}, {doc: "\"a\nb\""}, {doc: `"\x"`}, {doc: `"\u12"`},
		{doc: `"\u12g4"`}, {doc: `"\`}, {doc: "\ufeff1"}, {doc: "\x00"}, {doc: "1\x00"},
		// The two-step decode reports these.
		{doc: `1e400`},
		{doc: `9223372036854775808`, opts: LoadOpts{ExactIntegers: true}},
		{doc: `[1,2,3,4]`, opts: LoadOpts{MaxAlloc: 3}},
		{doc: `{"a":1,"b":2,"c":3,"d":4}`, opts: LoadOpts{MaxAlloc: 3}},
		{doc: strings.Repeat("[", maxDirectDepth+1) + strings.Repeat("]", maxDirectDepth+1)},
		{doc: strings.Repeat(`{"a":`, maxDirectDepth+1) + "1" + strings.Repeat("}", maxDirectDepth+1)},
	}
	for _, c := range docs {
		want := (&Serializer{}).loadIndirect([]byte(c.doc), c.opts)
		require.True(t, want.IsError(), "%q decodes: %v", c.doc, want)
		for input, load := range directLoads(c.doc, c.opts) {
			_, ok := load()
			assert.False(t, ok, "the %s decoder took %q (opts %+v)", input, c.doc, c.opts)
		}
	}
}
