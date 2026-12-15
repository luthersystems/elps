// Copyright © 2026 The ELPS authors

package libjson_test

import (
	"fmt"
	"runtime"
	"strings"
	"testing"

	"github.com/luthersystems/elps/lisp"
	"github.com/luthersystems/elps/lisp/lisplib/libjson"
)

// The package had benchmarks for the ENCODE direction only (BenchmarkEncode,
// BenchmarkEncode_stringNumbers). Decode had none, which is why the cost of
// the :exact-integers option could not be stated before it was added.
//
// The option matters here specifically: it replaces json.Unmarshal's
// float64 fast path with json.Decoder in UseNumber mode, which materialises
// every number as a json.Number -- a string -- before it is parsed. That is a
// different allocation profile on a path that decodes replicated state on
// every read.
//
// The "default" arm is the one to watch across a base/PR comparison: it is the
// path every existing caller is on, and it must not move.

const benchLoadDocument = `{
	"id": 9007199254740993,
	"seq": 421,
	"name": "a record with a few fields",
	"active": true,
	"score": 1.5,
	"tags": ["alpha", "beta", "gamma"],
	"counts": [1, 2, 3, 4, 5, 6, 7, 8, 9, 10],
	"nested": {
		"a": {"b": {"c": 9223372036854775807}},
		"list": [{"x": 1, "y": 2}, {"x": 3, "y": 4}],
		"null": null
	}
}`

func benchLoad(b *testing.B, load func([]byte) *lisp.LVal) {
	b.Helper()
	doc := []byte(benchLoadDocument)
	if v := load(doc); v.Type == lisp.LError {
		b.Fatalf("benchmark document does not load: %s", v)
	}
	b.ReportAllocs()
	b.ResetTimer()
	for range b.N {
		if v := load(doc); v.Type == lisp.LError {
			b.Fatal(v)
		}
	}
}

func BenchmarkLoad(b *testing.B) {
	b.Run("default", func(b *testing.B) {
		benchLoad(b, func(doc []byte) *lisp.LVal { return libjson.Load(doc, false) })
	})
	b.Run("stringNumbers", func(b *testing.B) {
		benchLoad(b, func(doc []byte) *lisp.LVal { return libjson.Load(doc, true) })
	})
	b.Run("exactIntegers", func(b *testing.B) {
		benchLoad(b, func(doc []byte) *lisp.LVal {
			return libjson.LoadWith(doc, libjson.LoadOpts{ExactIntegers: true})
		})
	})
}

// BenchmarkLoadIntegers isolates the number path from the container walk, so a
// change in the cost of decoding a number is visible rather than diluted.
func BenchmarkLoadIntegers(b *testing.B) {
	doc := `[1,2,3,4,5,6,7,8,9,10,9007199254740993,9223372036854775807,-9223372036854775808]`
	b.Run("default", func(b *testing.B) {
		benchLoad(b, func(_ []byte) *lisp.LVal { return libjson.Load([]byte(doc), false) })
	})
	b.Run("exactIntegers", func(b *testing.B) {
		benchLoad(b, func(_ []byte) *lisp.LVal {
			return libjson.LoadWith([]byte(doc), libjson.LoadOpts{ExactIntegers: true})
		})
	})
}

// benchRecords builds a deterministic array of n realistic records: nested
// objects, arrays of strings and numbers, escapes, nulls and booleans.
func benchRecords(n int) []byte {
	var sb strings.Builder
	sb.WriteByte('[')
	for i := range n {
		if i > 0 {
			sb.WriteByte(',')
		}
		fmt.Fprintf(&sb, `{"id":%d,"account":"acct-%06d","amount":%d.%02d,"active":%t,`+
			`"memo":"line \"%d\"\nnext","tags":["t%d","t%d","t%d"],`+
			`"owner":{"name":"owner %d","roles":["admin","user"],"limits":{"daily":%d,"monthly":%d}},`+
			`"history":[{"seq":1,"ok":true},{"seq":2,"ok":false,"err":null}],"note":null}`,
			int64(9007199254740000)+int64(i), i, i*37%100000, i%100, i%2 == 0, i, i%7, i%11, i%13, i, i*10, i*300)
	}
	sb.WriteByte(']')
	return []byte(sb.String())
}

// BenchmarkJSONRecords measures each direction on the same nested records.
// Dump starts with a decoded Lisp value and returns bytes the caller owns.
func BenchmarkJSONRecords(b *testing.B) {
	for _, n := range []int{20, 200, 1000} {
		doc := benchRecords(n)
		b.Run(fmt.Sprintf("Load/%d", n), func(b *testing.B) {
			b.SetBytes(int64(len(doc)))
			b.ReportAllocs()
			for b.Loop() {
				if v := libjson.Load(doc, false); v.Type != lisp.LArray || v.Len() != n {
					b.Fatalf("expected %d records, got %v", n, v)
				}
			}
		})
		b.Run(fmt.Sprintf("Dump/%d", n), func(b *testing.B) {
			benchDumpRecords(b, doc, false)
		})
	}
}

// BenchmarkDumpPlainLargeGC measures a 300 KB dump when the next request
// cannot reuse the buffer. A copy then costs a full extra document.
func BenchmarkDumpPlainLargeGC(b *testing.B) {
	benchDumpRecords(b, benchRecords(1000), true)
}

func benchDumpRecords(b *testing.B, doc []byte, cold bool) {
	b.Helper()
	v := libjson.Load(doc, false)
	if v.IsError() {
		b.Fatal(v)
	}
	want, err := libjson.Dump(v, false)
	if err != nil {
		b.Fatal(err)
	}
	b.SetBytes(int64(len(want)))
	b.ReportAllocs()
	for b.Loop() {
		if cold {
			// sync.Pool can serve an entry from the previous GC cycle.
			// Run two collections outside the timer to measure only Dump.
			b.StopTimer()
			runtime.GC()
			runtime.GC()
			b.StartTimer()
		}
		if got, err := libjson.Dump(v, false); err != nil || len(got) != len(want) {
			b.Fatalf("dump returned %d bytes and %v, want %d bytes", len(got), err, len(want))
		}
	}
}

// BenchmarkLoadSizes measures load across document sizes: small (the record
// above), medium (~5 KB) and large (~1 MB), in each number mode.
func BenchmarkLoadSizes(b *testing.B) {
	docs := []struct {
		name string
		doc  []byte
	}{
		{"small", []byte(benchLoadDocument)},
		{"medium", benchRecords(20)},
		{"large", benchRecords(4000)},
	}
	for _, d := range docs {
		b.Run(d.name+"/default", func(b *testing.B) {
			b.SetBytes(int64(len(d.doc)))
			benchLoad(b, func([]byte) *lisp.LVal { return libjson.Load(d.doc, false) })
		})
		b.Run(d.name+"/stringNumbers", func(b *testing.B) {
			b.SetBytes(int64(len(d.doc)))
			benchLoad(b, func([]byte) *lisp.LVal { return libjson.Load(d.doc, true) })
		})
		b.Run(d.name+"/exactIntegers", func(b *testing.B) {
			b.SetBytes(int64(len(d.doc)))
			benchLoad(b, func([]byte) *lisp.LVal {
				return libjson.LoadWith(d.doc, libjson.LoadOpts{ExactIntegers: true})
			})
		})
	}
}

// BenchmarkLoadString measures the loader of json:load-string, which reads a
// document of up to 32 KiB in place and decodes its strings as substrings of
// it (elps#1026), and copies a larger one to bytes first.
func BenchmarkLoadString(b *testing.B) {
	docs := []struct {
		name string
		doc  string
	}{
		{"small", benchLoadDocument},
		{"medium", string(benchRecords(20))},
		{"large", string(benchRecords(4000))},
	}
	for _, d := range docs {
		for _, m := range []struct {
			name string
			opts libjson.LoadOpts
		}{
			{"default", libjson.LoadOpts{}},
			{"stringNumbers", libjson.LoadOpts{StringNumbers: true}},
			{"exactIntegers", libjson.LoadOpts{ExactIntegers: true}},
		} {
			b.Run(d.name+"/"+m.name, func(b *testing.B) {
				b.SetBytes(int64(len(d.doc)))
				benchLoad(b, func([]byte) *lisp.LVal { return libjson.LoadStringForTest(d.doc, m.opts) })
			})
		}
	}
}
