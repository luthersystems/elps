package libelpspath

import (
	"fmt"
	"testing"

	"github.com/luthersystems/elps/lisp"
	"github.com/stretchr/testify/assert"
	"github.com/stretchr/testify/require"
)

// viaPath runs the operation the builtins ran before getPlain and setPlain,
// so the tests below can compare the short way with the Path it replaces.
func viaPath(env *lisp.LEnv, steps []*lisp.LVal, run func(Path) (*lisp.LVal, error)) string {
	path, err := ArgsToPath(steps)
	if err != nil {
		return outcome(env.Error(err))
	}
	v, err := run(path)
	if err != nil {
		return outcome(env.Error(err))
	}
	return v.String()
}

func outcome(v *lisp.LVal) string {
	if v.Type == lisp.LError {
		return "error: " + lisp.GoError(v).Error()
	}
	return v.String()
}

// TestPlainStepsMatchPath checks that a read or a mutating write that takes
// the short way gives the value, the error text and the document that the
// Path gives.  The short way exists only for speed, so any difference a
// program could see is a bug in it.
func TestPlainStepsMatchPath(t *testing.T) {
	newDoc := func() *lisp.LVal {
		inner := lisp.SortedMap()
		inner.MapSetString("k", lisp.Int(7))
		inner.MapSetString("empty", lisp.Nil())
		doc := lisp.SortedMap()
		doc.MapSetString("m", inner)
		doc.MapSetString("list", lisp.QExpr([]*lisp.LVal{lisp.Int(1), inner, lisp.Int(3)}))
		doc.MapSetString("arr", lisp.Array(nil, []*lisp.LVal{lisp.Int(4), inner.Copy(), lisp.Int(6)}))
		doc.MapSetString("grid", lisp.Array(lisp.QExpr([]*lisp.LVal{lisp.Int(1), lisp.Int(2)}), []*lisp.LVal{lisp.Int(1), lisp.Int(2)}))
		doc.MapSetString("s", lisp.String("text"))
		return doc
	}
	options := []*lisp.LVal{
		lisp.String("m"), lisp.String("list"), lisp.String("arr"), lisp.String("grid"),
		lisp.String("s"), lisp.String("k"), lisp.String("empty"), lisp.String("missing"),
		lisp.Int(0), lisp.Int(1), lisp.Int(-1), lisp.Int(-3), lisp.Int(-4), lisp.Int(3),
		lisp.Symbol("*"), lisp.Symbol("bad"), lisp.Float(1), lisp.Nil(),
	}
	// The first path, of no steps, only seeds the longer ones: ? with no
	// steps is the whole-document gate, which has its own tests.
	paths := [][]*lisp.LVal{nil}
	for from, depth := 0, 0; depth < 3; depth++ {
		to := len(paths)
		for _, prefix := range paths[from:to] {
			for _, step := range options {
				paths = append(paths, append(prefix[:len(prefix):len(prefix)], step))
			}
		}
		from = to
	}
	env := lisp.NewEnv(nil)
	require.NoError(t, lisp.GoError(lisp.InitializeUserEnv(env)))
	call := func(fn func(*lisp.LEnv, *lisp.LVal) *lisp.LVal, doc *lisp.LVal, rest ...*lisp.LVal) string {
		return outcome(fn(env, lisp.QExpr(append([]*lisp.LVal{doc}, rest...))))
	}
	doc := newDoc()
	fresh := doc.String()
	short := 0
	for _, steps := range paths[1:] {
		if _, ok := getPlain(doc, steps, false); ok {
			short++
		}
		if hasIterStep(steps) {
			continue // Both ways are the Path's.
		}
		name := fmt.Sprint(steps)
		assert.Equal(t, viaPath(env, steps, func(p Path) (*lisp.LVal, error) { return p.Get(doc) }),
			call(BuiltinQueryGet, doc, steps...), "? %s", name)
		assert.Equal(t, viaPath(env, steps, func(p Path) (*lisp.LVal, error) {
			return getPath(p, doc, &copyOp{checkReadCells: true, nilSafe: true})
		}), call(BuiltinQueryGetNilSafe, doc, steps...), "?? %s", name)

		wantDoc, gotDoc := newDoc(), newDoc()
		assert.Equal(t, viaPath(env, steps, func(p Path) (*lisp.LVal, error) { return p.SetMutate(wantDoc, lisp.Int(99)) }),
			call(BuiltinQuerySetMutate, gotDoc, append(steps[:len(steps):len(steps)], lisp.Int(99))...), "?set! %s", name)
		assert.Equal(t, wantDoc.String(), gotDoc.String(), "document after ?set! %s", name)
	}
	assert.Equal(t, fresh, doc.String(), "a read changed the document")
	assert.Greater(t, short, 30, "too few paths took the short way for this test to mean anything")
}

// TestPlainReadsDoNotAllocate pins the reason getPlain exists.
func TestPlainReadsDoNotAllocate(t *testing.T) {
	env := lisp.NewEnv(nil)
	doc := lisp.SortedMap()
	doc.MapSetString("a", lisp.Array(nil, []*lisp.LVal{lisp.Int(1000)}))
	args := lisp.QExpr([]*lisp.LVal{doc, lisp.String("a"), lisp.Int(0)})
	for name, fn := range map[string]lisp.LBuiltin{"?": BuiltinQueryGet, "??": BuiltinQueryGetNilSafe} {
		assert.Zero(t, testing.AllocsPerRun(100, func() { fn(env, args) }), name)
	}
}
