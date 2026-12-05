// Copyright © 2026 The ELPS authors

package lisp_test

import (
	"strings"
	"sync"
	"testing"

	"github.com/luthersystems/elps/lisp"
)

// newBindingWrites bind names a frozen package did not hold when the template
// was published, in the ways request code does: a nested defun that runs each
// time its outer function is called, a set of a global the load never bound,
// a documented set, a macro, and a lambda bound under a new name.
var newBindingWrites = []string{
	`(in-package 'frozen-lib) (defun outer (x) (defun inner (y) (+ x y)) (inner 1)) (in-package 'user) (frozen-lib:outer 2)`,
	`(in-package 'frozen-lib) (set 'now 1) (set 'now 2) (in-package 'user) frozen-lib:now`,
	`(set 'frozen-lib:fresh 5 "fresh doc") frozen-lib:fresh`,
	`(in-package 'frozen-lib) (defmacro mac () 7) (in-package 'user) (frozen-lib:mac)`,
	`(in-package 'frozen-lib) (set 'f (lambda () 1)) (set 'g f) (set 'f 0) (in-package 'user) (frozen-lib:g)`,
	`(in-package 'frozen-lib) (defun twice () 1) (defun twice () 2) (in-package 'user) (frozen-lib:twice)`,
}

// A binding of a new name in a frozen package does not thaw it: the name goes
// to the VM's overlay (slotOverlay.bindings).  The VM still matches a cold
// environment that ran the same code, in values, docs, function names and
// SymbolNames order, and no other VM or the template sees the binding.
func TestFrozenPackageNewBindingDoesNotThaw(t *testing.T) {
	for _, mode := range []struct {
		name string
		opts []lisp.TemplateOption
	}{{"lazy", nil}, {"eager", []lisp.TemplateOption{lisp.TemplateWithEagerInstantiation()}}} {
		t.Run(mode.name, func(t *testing.T) {
			for _, src := range newBindingWrites {
				t.Run(src, func(t *testing.T) {
					tmpl, thaws := thawCountingTemplate(t, mode.opts...)
					vm, sibling := frozenVM(t, tmpl), frozenVM(t, tmpl)
					pristine := packageView(sibling)
					cold := templateTestEnv(t)
					frozenEval(t, cold, frozenProgram)
					if got, want := vm.LoadString("w.lisp", src).String(), cold.LoadString("w.lisp", src).String(); got != want {
						t.Fatalf("result %s, cold env %s", got, want)
					}
					if n := thaws("frozen-lib"); n != 0 {
						t.Fatalf("new binding thawed frozen-lib %d times, want 0", n)
					}
					if !vm.Runtime.Registry.Package("frozen-lib").Frozen() {
						t.Fatal("frozen-lib reports thawed")
					}
					if got, want := packageView(vm), packageView(cold); got != want {
						t.Fatalf("VM differs from cold env:\n%s\nwant\n%s", got, want)
					}
					if got := packageView(sibling); got != pristine {
						t.Fatalf("sibling observed the write:\n%s", got)
					}
					if got := packageView(frozenVM(t, tmpl)); got != pristine {
						t.Fatalf("later VM observed the write:\n%s", got)
					}
					// A thaw after new bindings (an export changes a shared
					// table) must carry the overlay into the private copy.
					const more = `(in-package 'frozen-lib) (export 'counter) (set 'late 1 "late doc") (in-package 'user)`
					frozenEval(t, vm, more)
					frozenEval(t, cold, more)
					if n := thaws("frozen-lib"); n != 1 {
						t.Fatalf("export thawed frozen-lib %d times, want 1", n)
					}
					if got, want := packageView(vm), packageView(cold); got != want {
						t.Fatalf("thawed VM differs from cold env:\n%s\nwant\n%s", got, want)
					}
				})
			}
		})
	}
}

// A function bound under a new name in a frozen package is named by that name
// in an error trace, as in a cold environment.
func TestFrozenPackageNewBindingTraceNames(t *testing.T) {
	tmpl, _ := thawCountingTemplate(t)
	vm := frozenVM(t, tmpl)
	cold := templateTestEnv(t)
	frozenEval(t, cold, frozenProgram)
	const src = `(in-package 'frozen-lib) (defun outer () (defun inner () (error 'boom "x")) (inner)) (in-package 'user) (frozen-lib:outer)`
	trace := func(env *lisp.LEnv) string {
		v := env.LoadString("t.lisp", src)
		if v.Type != lisp.LError {
			t.Fatalf("want an error, got %v", v)
		}
		var b strings.Builder
		_, _ = (*lisp.ErrorVal)(v).WriteTrace(&b)
		return b.String()
	}
	got, want := trace(vm), trace(cold)
	if got != want {
		t.Fatalf("trace %q, cold env %q", got, want)
	}
	if !strings.Contains(got, "frozen-lib:inner") {
		t.Fatalf("trace does not name the new function: %q", got)
	}
}

// thawCountingTemplate publishes frozenProgram with lisp and frozen-lib frozen
// and returns a counter of each package's thaws.
func thawCountingTemplate(t *testing.T, opts ...lisp.TemplateOption) (*lisp.Template, func(string) int) {
	t.Helper()
	env := templateTestEnv(t)
	if rc := env.LoadString("frozen.lisp", frozenProgram); rc.Type == lisp.LError {
		t.Fatal(rc)
	}
	var mu sync.Mutex
	thaws := map[string]int{}
	opts = append([]lisp.TemplateOption{
		templateCorePolicy(),
		lisp.TemplateWithFrozenPackages("lisp", "frozen-lib"),
		lisp.TemplateWithThawHook(func(pkg string) {
			mu.Lock()
			thaws[pkg]++
			mu.Unlock()
		}),
	}, opts...)
	tmpl, err := lisp.NewTemplate(env, opts...)
	if err != nil {
		t.Fatal(err)
	}
	return tmpl, func(pkg string) int {
		mu.Lock()
		defer mu.Unlock()
		return thaws[pkg]
	}
}
