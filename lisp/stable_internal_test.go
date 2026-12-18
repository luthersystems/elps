// Copyright © 2026 The ELPS authors

package lisp

import "testing"

// TestHostDefaultIsUnclassified checks that a definition a host adds with a
// RegisterDefault function is unclassified even when it takes a core name,
// so a host's own when or help cannot inherit lisp's class.  It builds the
// definition the way the RegisterDefault functions do without calling one,
// which would add it to the default set of the whole test binary.
func TestHostDefaultIsUnclassified(t *testing.T) {
	def := &langBuiltin{"when", Formals(), nil, ""}
	if got := def.Effect(); got != EffectPure {
		t.Fatalf("a core-named definition: got %v, want %v", got, EffectPure)
	}
	hostDefaults[def] = true
	t.Cleanup(func() { delete(hostDefaults, def) })
	if got := def.Effect(); got != EffectUnclassified {
		t.Fatalf("a host default named when: got %v, want %v", got, EffectUnclassified)
	}
}
