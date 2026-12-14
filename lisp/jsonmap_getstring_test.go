// Copyright © 2026 The ELPS authors

package lisp

import "testing"

// TestJSONMapGetStringMatchesGet pins that the spelling-keyed read a path
// step uses on a decoded JSON map answers exactly as Get with a String key
// does, for present values of each JSON kind, a present null and a missing
// key.  getString exists only to skip building the key value, so any
// difference in its answers would be a bug.
func TestJSONMapGetStringMatchesGet(t *testing.T) {
	md := NewMapData(jsonMap(map[string]any{
		"s":    "x",
		"n":    1.5,
		"b":    true,
		"null": nil,
		"obj":  map[string]any{"k": "v"},
		"arr":  []any{"a", 2.0},
	}))
	for _, k := range []string{"s", "n", "b", "null", "obj", "arr", "missing"} {
		want, wantOK := md.Get(String(k))
		got, gotOK := md.GetString(k)
		if gotOK != wantOK {
			t.Fatalf("%q: GetString ok=%v, Get ok=%v", k, gotOK, wantOK)
		}
		if !wantOK {
			if got != nil {
				t.Fatalf("%q: GetString returned %v for a missing key", k, got)
			}
			continue
		}
		if got.Type != want.Type || got.String() != want.String() {
			t.Fatalf("%q: GetString = %v, Get = %v", k, got, want)
		}
	}
}
