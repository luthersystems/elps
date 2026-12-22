// Copyright © 2026 The ELPS authors

package libjson_test

import (
	"testing"

	"github.com/luthersystems/elps/lisp"
	"github.com/luthersystems/elps/lisp/lisplib/libjson"
	"github.com/stretchr/testify/assert"
	"github.com/stretchr/testify/require"
)

// A function that (stable f) marked loads marked.  The mark is on the
// function's header, and a load rebuilds the header from a name or from
// closure data, so without the ~#stable wrapper a host that calls the
// loaded function through CallStable would refuse it.
func TestDurableStableKeepsMark(t *testing.T) {
	env := newTypedTestEnv(t)
	evalString(t, env, `(defun add2 (x) (+ x 2))`)
	for _, c := range []struct{ name, src, doc, want string }{
		{"builtin", `(stable +)`, `["~#durable",[1,["~#stable",["~#builtin",["lisp","+"]]]]]`, "1"},
		{"named", `(stable add2)`, `["~#durable",[1,["~#stable",["~#fn","user:add2"]]]]`, "3"},
		{"closure", `(let ((n 1)) (stable (lambda (x) (+ x n))))`, "", "2"},
	} {
		t.Run(c.name, func(t *testing.T) {
			f := env.LoadString("test", c.src)
			require.NoError(t, lisp.GoError(f))
			require.True(t, lisp.IsStable(f))
			doc, back := roundTrip(t, env, f, nil)
			if c.doc != "" {
				assert.Equal(t, c.doc, doc)
			}
			assert.Contains(t, doc, `["~#stable",`)
			assert.True(t, lisp.IsStable(back), doc)
			r, err := env.CallStable(back, lisp.Int(1))
			require.NoError(t, err)
			assert.Equal(t, c.want, r.String())
		})
	}
}

// An unmarked function loads unmarked, and its document has no wrapper:
// documents written before ~#stable existed read as they did.
func TestDurableUnmarkedHasNoWrapper(t *testing.T) {
	env := newTypedTestEnv(t)
	f := env.LoadString("test", `(let ((n 1)) (lambda (x) (+ x n)))`)
	require.NoError(t, lisp.GoError(f))
	doc, back := roundTrip(t, env, f, nil)
	assert.NotContains(t, doc, "~#stable")
	assert.False(t, lisp.IsStable(back))
}

// A stable copy and the unmarked closure it was made from share their
// function data.  They load as one closure with two headers: the mark
// stays on the copy, and state the closure keeps is shared.
func TestDurableStableSharesWithUnmarked(t *testing.T) {
	env := newTypedTestEnv(t)
	pair := env.LoadString("test", `(let* ((n 0) (f (lambda () (set! n (+ n 1)) n))) (list f (stable f)))`)
	require.NoError(t, lisp.GoError(pair))
	doc, back := roundTrip(t, env, pair, nil)
	assert.Contains(t, doc, `["~#stable",["~#ref",0]]`)
	require.Len(t, back.Cells, 2)
	assert.False(t, lisp.IsStable(back.Cells[0]))
	assert.True(t, lisp.IsStable(back.Cells[1]))
	require.NoError(t, lisp.GoError(env.PutGlobal(lisp.Symbol("pair"), back)))
	assert.Equal(t, "2", evalString(t, env, `(funcall (first pair)) (funcall (first pair))`))
	// The stable copy reads the count the unmarked one raised.
	assert.Equal(t, "3", evalString(t, env, `(funcall (second pair))`))
}

// A ~#stable wrapper around anything but a regular function is refused:
// the encoder never writes one, so it is a corrupt or forged document.
func TestDurableStableRejectsNonFunction(t *testing.T) {
	env := newTypedTestEnv(t)
	for _, doc := range []string{
		`["~#durable",[1,["~#stable",1]]]`,
		`["~#durable",[1,["~#stable","~$x"]]]`,
		`["~#durable",[1,["~#stable",["~#fn","lisp:defun"]]]]`,
		`["~#durable",[1,["~#stable",["~#stable",["~#builtin",["lisp","+"]]]]]]`,
		`["~#durable",[1,["~#list",[["~#obj",[0,["~#stable",["~#closure",["user",null,["~#code",[null,1]]]]]]],["~#ref",0]]]]]`,
	} {
		_, err := libjson.LoadDurable(env, []byte(doc), nil)
		assert.Error(t, err, doc)
	}
}

// An unmarked function whose name the encoder takes from a global holding
// its stable copy loads unmarked: only the ~#stable wrapper gives a mark.
// "a-visible" sorts before "visible", so the encoder names the function
// by the stable global.
func TestDurableUnmarkedNamedByStableGlobal(t *testing.T) {
	env := newTypedTestEnv(t)
	evalString(t, env, `(defun visible (d) d) (set 'a-visible (stable visible))`)
	f := env.LoadString("test", `visible`)
	require.NoError(t, lisp.GoError(f))
	require.False(t, lisp.IsStable(f))
	doc, back := roundTrip(t, env, f, nil)
	assert.Contains(t, doc, `"user:a-visible"`, "the case needs the stable global's name")
	assert.NotContains(t, doc, "~#stable")
	assert.False(t, lisp.IsStable(back), doc)

	g := env.LoadString("test", `a-visible`)
	doc, back = roundTrip(t, env, g, nil)
	assert.Contains(t, doc, "~#stable")
	assert.True(t, lisp.IsStable(back), doc)
}

// A stable closure that calls itself through a binding of its own frame
// saves the wrapper inside the closure it wraps.  The decoder reads that
// inner wrapper while the closure's header is still empty, so it fills the
// marked copy once the closure is complete (stableFunction, closureValue).
// Mutual recursion takes the same path through a second closure.
func TestDurableRecursiveStableClosure(t *testing.T) {
	env := newTypedTestEnv(t)
	for _, c := range []struct{ name, src, want string }{
		{"self", `(let ((self ())) (set! self (stable (lambda (n) (if (= n 0) 0 (+ 1 (self (- n 1))))))) self)`, "4"},
		{"mutual", `(let ((ev ()) (od ()))
		   (set! ev (stable (lambda (n) (if (= n 0) true (od (- n 1))))))
		   (set! od (stable (lambda (n) (if (= n 0) false (ev (- n 1))))))
		   ev)`, "true"},
	} {
		t.Run(c.name, func(t *testing.T) {
			f := env.LoadString("test", c.src)
			require.NoError(t, lisp.GoError(f))
			doc, back := roundTrip(t, env, f, nil)
			assert.True(t, lisp.IsStable(back), doc)
			r, err := env.CallStable(back, lisp.Int(4))
			require.NoError(t, err, doc)
			assert.Equal(t, c.want, r.String())
		})
	}
}
