// Copyright © 2026 The ELPS authors

package lisp

import (
	"errors"
	"strconv"
	"strings"

	"github.com/luthersystems/elps/internal/lambdalist"
)

// The limits of CanonicalForm.  Shared structure is written out once for
// each place it is used, as printing it does, so a small value can have a
// form of any size.
const (
	maxCanonicalNodes = 1 << 20
	maxCanonicalDepth = 10000
)

var errCanonicalSize = errors.New("canonical form: the code is too large or too deeply nested")

// CanonicalForm returns a copy of form in which each name that form binds
// (with let, lambda, flet, match and the like) is a number: #1, #2 and so
// on, in the order the names first appear.  Two forms that differ only in
// the names of their locals have one canonical form, and forms that do
// different things have different ones.  So a host can hash its String to
// ask whether code changed.
//
// It exists because the name of a local can change when the code does not.
// A macro names its locals with gensym, which counts over the whole load:
// a gensym added in one file renames locals in every later one.  Printed
// text does not say which names are locals, so a host that hashed text had
// to guess from how a name looks, and could miss that a call of one
// function became a call of another.
//
// Where a name could matter, it stays as written, so a doubt shows as a
// change and never hides one.  These names stay:
//
//   - a free name, such as a global function that form calls;
//   - a &key parameter, which callers write;
//   - a local whose name is also in form where its meaning is not known: in
//     quoted data, a quasiquote template, a macro call, or a special
//     operator that a host registered.  A macro can turn such a symbol into
//     a use of the local.  Expand form with MacroExpandAll first to have
//     fewer of these.
//
// local, which may be nil, reports further names to number, wherever they
// are in form.  It is for a form cut out of a larger one, which uses locals
// of the code around it that a tool named.  form alone cannot tell those
// from globals.  Uses of one such name get one number.
//
// Heads resolve in env, as the evaluator resolves them, so env must be in
// the package that form runs in.  A function value made by lambda or defun
// is read as its lambda form; the values it captured are not part of it.
// Code that builds a symbol from a string and evaluates it is not seen.
//
// CanonicalForm does not evaluate or modify form.  The result is for
// comparing and printing: # cannot be in a symbol, so it does not read
// back.  It returns an error when form is too large or too deeply nested.
func (env *LEnv) CanonicalForm(form *LVal, local func(name string) bool) (*LVal, error) {
	c := &canonicalizer{
		local:   local,
		uses:    make(map[*LVal]*canonicalBinding),
		kept:    map[string]bool{lambdalist.Blank: true},
		written: make(map[string]bool),
		names:   make(map[string]string),
	}
	quoted := false
	if form.Type == LFun && form.Builtin() == nil && len(form.Cells) > 0 {
		quoted = form.quoted
		head := Cells{Symbol(DefaultLangPackage + ":lambda"), SExpr(form.Cells[0].Cells)}
		form = head.Append(form.Cells[1:]...).SExpr()
	}
	out, err := c.copy(form, 0)
	if err != nil {
		return nil, err
	}
	w := &CodeWalker{
		SpecialOp: env.resolveSpecialOp,
		Visit: func(n *WalkNode) bool {
			// The arguments of a macro call are the macro's to read.
			if n.Event == WalkForm && n.Op == "" && c.callsMacro(env, n.Node) {
				return false
			}
			c.visit(n)
			return true
		},
		MaxDepth:  maxCanonicalDepth,
		KeepGoing: true,
	}
	w.Walk(out)
	eachSymbol(out, func(sym *LVal) {
		if _, ok := c.uses[sym]; !ok {
			c.written[sym.Str] = true
		}
	})
	eachSymbol(out, func(sym *LVal) {
		sym.Str = c.canonicalName(sym) //elps:mutates sym is a node that copy allocated for this call
	})
	if quoted {
		out = Quote(out)
	}
	return out, nil
}

// canonicalBinding is one binding of a name.  Its address is its identity.
type canonicalBinding struct {
	name string
	// number is the canonical name, or "" until the binding has one.
	number string
}

// canonicalizer holds the state of one CanonicalForm call.  It works on a
// copy in which each node is in one place, so a node says which occurrence
// of a name it is.
type canonicalizer struct {
	local func(string) bool
	// uses maps each symbol node the walk resolved to its binding, or to
	// nil when it is free.
	uses map[*LVal]*canonicalBinding
	// kept holds the names that are never numbered: &key parameters and _.
	kept map[string]bool
	// written holds the names of the symbols the walk did not resolve.
	written map[string]bool
	// names holds the numbers of the names local reports.
	names  map[string]string
	scopes []map[string]*canonicalBinding
	nodes  int
	count  int
}

// copy returns form with a node of its own for each occurrence of a list or
// a symbol.  Every other value is shared, and not written.
func (c *canonicalizer) copy(v *LVal, depth int) (*LVal, error) {
	c.nodes++
	if c.nodes > maxCanonicalNodes || depth > maxCanonicalDepth {
		return nil, errCanonicalSize
	}
	switch v.Type {
	case LSymbol:
		return &LVal{Type: LSymbol, Str: v.Str, quoted: v.quoted}, nil
	case LSExpr, LQuote:
	case LFun:
		return v, nil // a function's code has scopes of its own
	default:
		// Data, such as an array a macro put in the code.
		for _, cell := range v.Cells {
			if err := c.keepData(cell, depth+1); err != nil {
				return nil, err
			}
		}
		return v, nil
	}
	cells := make([]*LVal, len(v.Cells))
	keys := false
	for i, cell := range v.Cells {
		var err error
		if cells[i], err = c.copy(cell, depth+1); err != nil {
			return nil, err
		}
		switch {
		case cell.IsSymbol(KeyArgSymbol):
			keys = true
		case keys && cell.Type == LSymbol:
			c.kept[cell.Str] = true
		case keys && cell.Type == LSExpr && len(cell.Cells) > 0 && cell.Cells[0].Type == LSymbol:
			c.kept[cell.Cells[0].Str] = true // (name default)
		}
	}
	return &LVal{Type: v.Type, Cells: cells, quoted: v.quoted}, nil
}

// keepData records the names in v, a value that is not code.
func (c *canonicalizer) keepData(v *LVal, depth int) error {
	c.nodes++
	if c.nodes > maxCanonicalNodes || depth > maxCanonicalDepth {
		return errCanonicalSize
	}
	if v.Type == LSymbol {
		c.written[v.Str] = true
	}
	if v.Type == LFun {
		return nil
	}
	for _, cell := range v.Cells {
		if err := c.keepData(cell, depth+1); err != nil {
			return err
		}
	}
	return nil
}

// callsMacro reports whether the head of a call names a macro in env.  A
// head that form binds is not looked up: a local function is no macro, and
// the walker does not walk the arguments of a local macro.
func (c *canonicalizer) callsMacro(env *LEnv, call *LVal) bool {
	if len(call.Cells) == 0 {
		return false
	}
	head := call.Cells[0]
	if head.Type != LSymbol || head.quoted || c.lookup(head.Str) != nil {
		return false
	}
	fn := env.Get(head)
	return fn.Type == LFun && fn.FunType == LFunMacro
}

func (c *canonicalizer) lookup(name string) *canonicalBinding {
	for i := len(c.scopes) - 1; i >= 0; i-- {
		if b := c.scopes[i][name]; b != nil {
			return b
		}
	}
	return nil
}

func (c *canonicalizer) visit(n *WalkNode) {
	switch n.Event {
	case WalkEnter:
		c.scopes = append(c.scopes, make(map[string]*canonicalBinding))
	case WalkLeave:
		c.scopes = c.scopes[:len(c.scopes)-1]
	case WalkBind:
		if len(c.scopes) == 0 || strings.Contains(n.Node.Str, ":") {
			return // not a local; the name stays
		}
		b := &canonicalBinding{name: n.Node.Str}
		if n.Op == "expr" {
			// #^(f %1) has no binder: the names say what it takes.
			b.number = n.Node.Str
		}
		c.scopes[len(c.scopes)-1][n.Node.Str] = b
		c.uses[n.Node] = b
	case WalkRef, WalkSet:
		b := c.lookup(n.Node.Str)
		if n.Bound == (b != nil) {
			c.uses[n.Node] = b
		}
	case WalkDefine:
		c.uses[n.Node] = nil
	case WalkForm, WalkLiteral, WalkData, walkEnd, walkFormalsOccurrence:
	}
}

// eachSymbol calls fn with each symbol node of v, a tree that copy made.
func eachSymbol(v *LVal, fn func(*LVal)) {
	if v.Type == LSymbol {
		fn(v)
		return
	}
	if v.Type == LSExpr || v.Type == LQuote {
		for _, cell := range v.Cells {
			eachSymbol(cell, fn)
		}
	}
}

// canonicalName returns the name of symbol v in the canonical form.
func (c *canonicalizer) canonicalName(v *LVal) string {
	name := v.Str
	switch b := c.uses[v]; {
	case c.kept[name]:
	case c.local != nil && c.local(name):
		if c.names[name] == "" {
			c.names[name] = c.next()
		}
		return c.names[name]
	case b != nil && !c.written[name]:
		if b.number == "" {
			b.number = c.next()
		}
		return b.number
	}
	if strings.HasPrefix(name, "#") {
		// Go code can build a symbol of any text.  This one must not read
		// as a number.
		return "#" + name
	}
	return name
}

func (c *canonicalizer) next() string {
	c.count++
	return "#" + strconv.Itoa(c.count)
}
