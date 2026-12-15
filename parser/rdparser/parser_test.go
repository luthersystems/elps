// Copyright © 2018 The ELPS authors

package rdparser

import (
	"errors"
	"fmt"
	"strings"
	"testing"

	"github.com/luthersystems/elps/internal/fmtraw"
	"github.com/luthersystems/elps/lisp"
	"github.com/luthersystems/elps/parser/token"
	"github.com/stretchr/testify/assert"
	"github.com/stretchr/testify/require"
)

func TestParseChildBatches(t *testing.T) {
	for _, pair := range []string{"()", "[]"} {
		for _, n := range []int{0, 1, 7, 8, 9, 16, 17} {
			var src strings.Builder
			src.WriteByte(pair[0])
			for i := range n {
				fmt.Fprintf(&src, "%d ", i)
			}
			src.WriteByte(pair[1])
			expr := parseOne(t, src.String())
			require.Len(t, expr.Cells, n)
			if n == 0 {
				assert.Nil(t, expr.Cells)
			}
			for i, child := range expr.Cells {
				assert.Equal(t, i, child.Int)
				assert.True(t, child.IsSealed())
			}
			assert.Equal(t, src.Len(), mustSourceLoc(expr).EndPos)
		}

		// The first comment follows a full batch. The second follows a
		// nested form still waiting in the next batch.
		src := pair[:1] + "1 2 3 4 5 6 7 8 ; eight\n(foo) ; nine\n" + pair[1:]
		expr, err := NewFormatting(token.NewScannerString("test", src)).Parse()
		require.NoError(t, err)
		require.Len(t, expr.Cells, 9)
		for i, want := range []string{"; eight", "; nine"} {
			meta := fmtraw.Meta(expr.Cells[7+i])
			require.NotNil(t, meta)
			require.NotNil(t, meta.TrailingComment)
			assert.Equal(t, want, meta.TrailingComment.Text)
		}
	}
}

func TestComments(t *testing.T) {
	tests := []struct {
		source string
		output string
	}{
		{`(1 2 3) ; A comment`, `(1 2 3)`},
		{`	; A comment
			(1 "abc" '(x y z))`, `(1 "abc" '(x y z))`},
		{`(1 "abc" ; A comment
			'(x y z))`, `(1 "abc" '(x y z))`},
		{`(1 "abc" ; A comment
			)`, `(1 "abc")`},
	}

	for i, test := range tests {
		name := fmt.Sprintf("test%d", i)
		p := New(token.NewScanner(name, strings.NewReader(test.source)))
		exprs, err := p.ParseProgram()
		if err != nil {
			t.Errorf("test %d: parse error: %v", i, err)
			continue
		}
		for _, expr := range exprs {
			t.Log(expr)
		}
		if len(exprs) != 1 {
			t.Errorf("test %d: parsed %d expressions", i, len(exprs))
			continue
		}
		if exprs[0].String() != test.output {
			t.Errorf("test %d: expected output: %s", i, test.output)
		}
	}
}

func TestParser(t *testing.T) {
	tests := []struct {
		source string
		output string
	}{
		{`0`, `0`},
		{`12`, `12`},
		{`0.3`, `0.3`},
		{`-1`, `-1`},
		{`abc`, `abc`},
		{`abc?`, `abc?`},
		{`xyz:abc?`, `xyz:abc?`},
		{`x`, `x`},
		{`'xyz`, `'xyz`},
		{`"xyz"`, `"xyz"`},
		{`"x\nyz"`, `"x\nyz"`},
		{`"x\tyz"`, `"x\tyz"`},
		{`"x	yz"`, `"x\tyz"`},
		{`""`, `""`},
		{`""""""`, `""`},
		{`"""\n"""`, `"\\n"`},
		{`()`, `()`},
		{`'()`, `'()`},
		{`(1 2 3)`, `(1 2 3)`},
		{`(1 "abc" '(x y z))`, `(1 "abc" '(x y z))`},
		{`(1 "abc" [x y z])`, `(1 "abc" '(x y z))`},
		{`(abc :def)`, `(abc :def)`},
		{`#^"abc"`, `(lisp:expr "abc")`},
		{`#^'%`, `(lisp:expr '%)`},
		{`#^%1`, `(lisp:expr %1)`},
		{`#^"abc"`, `(lisp:expr "abc")`},
		{`#^12.25`, `(lisp:expr 12.25)`},
		{`#^()`, `(lisp:expr ())`},
		{`#^(cons %1 %&rest)`, `(lisp:expr (cons %1 %&rest))`},
		{`#'myfun`, `(lisp:function myfun)`},
		{`#'mypkg:myfun`, `(lisp:function mypkg:myfun)`},
	}

	for i, test := range tests {
		name := fmt.Sprintf("test%d", i)
		t.Log(name)
		s := token.NewScanner(name, strings.NewReader(test.source))
		p := New(s)
		exprs, err := p.ParseProgram()
		if err != nil {
			t.Errorf("test %d: parse error: %v", i, err)
			continue
		}
		for _, expr := range exprs {
			t.Log(expr)
		}
		if len(exprs) != 1 {
			t.Errorf("test %d: parsed %d expressions", i, len(exprs))
			continue
		}
		testLValLocation(t, exprs[0])
		if exprs[0].String() != test.output {
			t.Errorf("test %d: expected output: %s", i, test.output)
		}
	}
}

func testLValLocation(t *testing.T, v *lisp.LVal) {
	if _, ok := v.Source(); !ok {
		t.Errorf("value missing source location: %v", v)
	}
	for _, v := range v.Cells {
		testLValLocation(t, v)
	}
}

// --- End positions ---

func parseOne(t *testing.T, source string) *lisp.LVal {
	t.Helper()
	p := New(token.NewScanner("test", strings.NewReader(source)))
	exprs, err := p.ParseProgram()
	if err != nil {
		t.Fatalf("parse error: %v", err)
	}
	if len(exprs) != 1 {
		t.Fatalf("expected 1 expression, got %d", len(exprs))
	}
	return exprs[0]
}

func TestEndPos_Symbol(t *testing.T) {
	v := parseOne(t, "foo")
	assert.Equal(t, 1, mustSourceLoc(v).Line)
	assert.Equal(t, 1, mustSourceLoc(v).Col)
	assert.Equal(t, 1, mustSourceLoc(v).EndLine)
	assert.Equal(t, 4, mustSourceLoc(v).EndCol)
}

func TestEndPos_Int(t *testing.T) {
	v := parseOne(t, "42")
	assert.Equal(t, 1, mustSourceLoc(v).EndLine)
	assert.Equal(t, 3, mustSourceLoc(v).EndCol) // "42" is 2 chars, end col is 3
}

func TestRadixLiteralSpan(t *testing.T) {
	for _, literal := range []string{"#x2a", "#X2A", "#o52", "#O52", "'#x2a"} {
		t.Run(literal, func(t *testing.T) {
			src := "\n  " + literal
			for _, newParser := range []func(*token.Scanner) *Parser{New, NewFormatting} {
				p := newParser(token.NewScannerString("test", src))
				n, err := p.Parse()
				require.NoError(t, err)
				assert.Equal(t, 42, n.Int)
				loc := mustSourceLoc(n)
				assert.Equal(t, literal, src[loc.Pos:loc.EndPos])
				assert.Equal(t, 2, loc.Line)
				assert.Equal(t, 3, loc.Col)
				assert.Equal(t, 3+len(literal), loc.EndCol)

				// The cursor still points to the digits, even under a quote.
				digits := p.Location()
				assert.Equal(t, p.TokenText(), src[digits.Pos:digits.EndPos])
			}
		})
	}
}

func TestEndPos_String(t *testing.T) {
	v := parseOne(t, `"hello"`)
	assert.Equal(t, 1, mustSourceLoc(v).EndLine)
	assert.Equal(t, 8, mustSourceLoc(v).EndCol) // 7 chars including quotes, end col is 8
}

func TestEndPos_SExpr(t *testing.T) {
	v := parseOne(t, "(+ 1 2)")
	assert.Equal(t, 1, mustSourceLoc(v).Line)
	assert.Equal(t, 1, mustSourceLoc(v).Col)
	assert.Equal(t, 1, mustSourceLoc(v).EndLine)
	assert.Equal(t, 8, mustSourceLoc(v).EndCol) // 7 chars, end col is 8
}

func TestEndPos_SExpr_MultiLine(t *testing.T) {
	v := parseOne(t, "(foo\n  bar)")
	assert.Equal(t, 1, mustSourceLoc(v).Line)
	assert.Equal(t, 1, mustSourceLoc(v).Col)
	assert.Equal(t, 2, mustSourceLoc(v).EndLine)
	assert.Equal(t, 7, mustSourceLoc(v).EndCol) // ")" is at col 6, EndCol is 7
}

func TestEndPos_BracketList(t *testing.T) {
	v := parseOne(t, "[a b c]")
	assert.Equal(t, 1, mustSourceLoc(v).EndLine)
	assert.Equal(t, 8, mustSourceLoc(v).EndCol)
}

func TestEndPos_Nested(t *testing.T) {
	// ((a b) c)
	v := parseOne(t, "((a b) c)")
	assert.Equal(t, 1, mustSourceLoc(v).EndLine)
	assert.Equal(t, 10, mustSourceLoc(v).EndCol) // 9 chars, end col is 10
	// Inner s-expr (a b)
	inner := v.Cells[0]
	assert.Equal(t, 1, mustSourceLoc(inner).EndLine)
	assert.Equal(t, 7, mustSourceLoc(inner).EndCol) // "(a b)" is 5 chars starting at col 2, end col is 7
}

func TestEndPos_Quote(t *testing.T) {
	// 'foo — the quote wrapper Source starts at the ' prefix token.
	v := parseOne(t, "'foo")
	assert.Equal(t, 1, mustSourceLoc(v).Line)
	assert.Equal(t, 1, mustSourceLoc(v).Col) // ' starts at col 1
	assert.Equal(t, 1, mustSourceLoc(v).EndLine)
	assert.Equal(t, 5, mustSourceLoc(v).EndCol) // "foo" ends at col 4, EndCol is 5
}

func TestEndPos_FunRef(t *testing.T) {
	// #'myfun — the fun-ref wrapper Source starts at the #' prefix token.
	v := parseOne(t, "#'myfun")
	assert.Equal(t, 1, mustSourceLoc(v).Line)
	assert.Equal(t, 1, mustSourceLoc(v).Col) // #' starts at col 1
	assert.Equal(t, 1, mustSourceLoc(v).EndLine)
	assert.Equal(t, 8, mustSourceLoc(v).EndCol) // "myfun" ends at col 7, EndCol is 8
}

func TestEndPos_Float(t *testing.T) {
	v := parseOne(t, "3.14")
	assert.Equal(t, 1, mustSourceLoc(v).EndLine)
	assert.Equal(t, 5, mustSourceLoc(v).EndCol) // "3.14" is 4 chars, end col is 5
}

func TestEndPos_ExprPrefix(t *testing.T) {
	// #^(+ 1 2) — the expr prefix wrapper Source starts at the #^ prefix token.
	v := parseOne(t, "#^(+ 1 2)")
	assert.Equal(t, 1, mustSourceLoc(v).Line)
	assert.Equal(t, 1, mustSourceLoc(v).Col) // #^ starts at col 1
	assert.Equal(t, 1, mustSourceLoc(v).EndLine)
	assert.Equal(t, 10, mustSourceLoc(v).EndCol) // inherited from inner expr: ")" at col 9, EndCol is 10
}

func TestEndPos_Empty(t *testing.T) {
	v := parseOne(t, "()")
	assert.Equal(t, 1, mustSourceLoc(v).EndLine)
	assert.Equal(t, 3, mustSourceLoc(v).EndCol)
}

func TestEndPos_TokenEnd(t *testing.T) {
	// Test the TokenEnd helper directly
	tok := &token.Token{
		Text:   "hello",
		Source: &token.Location{Line: 1, Col: 1, Pos: 0},
	}
	endLine, endCol, endPos := token.TokenEnd(tok)
	assert.Equal(t, 1, endLine)
	assert.Equal(t, 6, endCol) // 5 chars, end col is 6
	assert.Equal(t, 5, endPos)
}

func TestEndPos_TokenEnd_MultiLine(t *testing.T) {
	tok := &token.Token{
		Text:   "ab\ncd",
		Source: &token.Location{Line: 1, Col: 1, Pos: 0},
	}
	endLine, endCol, endPos := token.TokenEnd(tok)
	assert.Equal(t, 2, endLine)
	assert.Equal(t, 3, endCol)
	assert.Equal(t, 5, endPos)
}

func TestEndPos_TokenEnd_NilToken(t *testing.T) {
	endLine, endCol, endPos := token.TokenEnd(nil)
	assert.Equal(t, 0, endLine)
	assert.Equal(t, 0, endCol)
	assert.Equal(t, 0, endPos)
}

// --- Parse error conditions ---

func parseErrorCondition(t *testing.T, source string) string {
	t.Helper()
	p := New(token.NewScanner("test", strings.NewReader(source)))
	_, err := p.ParseProgram()
	if err == nil {
		t.Fatal("expected parse error")
	}
	var ev *lisp.ErrorVal
	ok := errors.As(err, &ev)
	if !ok {
		t.Fatalf("expected *ErrorVal, got %T: %v", err, err)
	}
	return ev.Condition()
}

func TestCondition_UnmatchedSyntax(t *testing.T) {
	assert.Equal(t, lisp.CondUnmatchedSyntax, parseErrorCondition(t, "(foo"))
}

func TestCondition_MismatchedSyntax(t *testing.T) {
	assert.Equal(t, lisp.CondMismatchedSyntax, parseErrorCondition(t, "(foo]"))
}

func TestCondition_MismatchedSyntax_Bracket(t *testing.T) {
	assert.Equal(t, lisp.CondMismatchedSyntax, parseErrorCondition(t, "[foo)"))
}

func TestCondition_ScanError(t *testing.T) {
	assert.Equal(t, lisp.CondScanError, parseErrorCondition(t, "134."))
}

func TestCondition_InvalidOctalLiteral(t *testing.T) {
	assert.Equal(t, lisp.CondInvalidOctalLiteral, parseErrorCondition(t, "#o9"))
}

func TestCondition_InvalidHexLiteral(t *testing.T) {
	assert.Equal(t, lisp.CondInvalidHexLiteral, parseErrorCondition(t, "#xG"))
}

// A float literal the lexer accepts but strconv.ParseFloat rejects (out of
// range) reports invalid-float.  Pinned as a companion to
// TestCondition_InvalidString: the string path used to report this same
// condition, so the fix for issue #317 has to leave THIS path alone.
func TestCondition_InvalidFloat(t *testing.T) {
	assert.Equal(t, lisp.CondInvalidFloat, parseErrorCondition(t, "1e999"))
}

// A string literal the lexer accepts but strconv.Unquote rejects (bad escape)
// reports invalid-string.  Regression test for issue #317: ParseLiteralString
// raised invalid-float here, copy-pasted from the neighbouring float path.
//
// The lexer deliberately defers escape validation to the parser ("Wait until
// parsing to check the escaped character" in lexer.go), which is what makes
// this path reachable at all.
func TestCondition_InvalidString(t *testing.T) {
	assert.Equal(t, lisp.CondInvalidString, parseErrorCondition(t, `"\q"`))
}

func TestCondition_ParseError(t *testing.T) {
	assert.Equal(t, lisp.CondParseError, parseErrorCondition(t, "#!/usr/bin/env elps\n#!/usr/bin/env foo\n"))
}

func TestErrors(t *testing.T) {
	tests := []struct {
		source string
		errmsg string
	}{
		{`(1 2 3`, `test0:1:1: unmatched-syntax: unclosed ( opened at test0:1:1`},
		{`(1 2 3)
		0
		#xABC
		#xabc
		#o123
		#o9
`, `test1:6:5: invalid-octal-literal: invalid octal literal character: '9'`},
		{`(1 2 3)
		0
		#xABC
		#xDEADBEEG
		#o123
		#o9
`, `test2:4:5: invalid-hex-literal: invalid numeric literal "#xDEADBEEG" (separate values with whitespace)`},
		{`(1 2 3)
		134.
		"abc"`, `test3:2:3: scan-error: invalid floating point literal starting: 134.`},
		{`#!/usr/bin/env elps
		(1 2 3)
		0
		#xABC
		#!/usr/bin/env foo
		#o123
		#o9
`, `test4:5:3: parse-error: unexpected token: #!`},
		// Bracket mismatch errors
		{`(1 2 3]`, `test5:1:7: mismatched-syntax: expected ) to close ( opened at test5:1:1, but found ]`},
		{`[1 2 3)`, `test6:1:7: mismatched-syntax: expected ] to close [ opened at test6:1:1, but found )`},
		{`[1 2 3`, `test7:1:1: unmatched-syntax: unclosed [ opened at test7:1:1`},
		{`(let ([x 1) y)`, `test8:1:11: mismatched-syntax: expected ] to close [ opened at test8:1:7, but found )`},
		// Empty bracket mismatch
		{`(]`, `test9:1:2: mismatched-syntax: expected ) to close ( opened at test9:1:1, but found ]`},
		// Multi-line unclosed bracket points to opening location
		{`(foo
bar
baz`, `test10:1:1: unmatched-syntax: unclosed ( opened at test10:1:1`},
		// Multi-line mismatch reports both locations across lines
		{`(foo
bar
baz]`, `test11:3:4: mismatched-syntax: expected ) to close ( opened at test11:1:1, but found ]`},
		// Nested: innermost unclosed bracket is reported
		{`(((`, `test12:1:3: unmatched-syntax: unclosed ( opened at test12:1:3`},
		// Second expression has the mismatch
		{`(foo) (bar]`, `test13:1:11: mismatched-syntax: expected ) to close ( opened at test13:1:7, but found ]`},
	}

	for i, test := range tests {
		name := fmt.Sprintf("test%d", i)
		p := New(token.NewScanner(name, strings.NewReader(test.source)))
		_, err := p.ParseProgram()
		if err == nil {
			t.Errorf("test %d: did not produce an error", i)
			continue
		}
		msg := err.Error()
		assert.Equal(t, test.errmsg, msg)
	}
}

// --- Fault-tolerant parsing ---

func TestFaultTolerant_NoErrors(t *testing.T) {
	t.Parallel()
	source := "(a 1)\n(b 2)\n(c 3)"
	p := New(token.NewScanner("test", strings.NewReader(source)))
	result := p.ParseProgramFaultTolerant()
	assert.Empty(t, result.Errors)
	assert.Len(t, result.Exprs, 3)
	// Should produce identical output to ParseProgram.
	p2 := New(token.NewScanner("test", strings.NewReader(source)))
	exprs, err := p2.ParseProgram()
	require.NoError(t, err)
	assert.Len(t, exprs, len(result.Exprs))
	for i := range exprs {
		assert.Equal(t, exprs[i].String(), result.Exprs[i].String())
	}
}

func TestFaultTolerant_ErrorInMiddle(t *testing.T) {
	t.Parallel()
	// Mismatched bracket terminates the broken expr, allowing recovery.
	source := "(a 1)\n(broken]\n(b 2)"
	p := New(token.NewScanner("test", strings.NewReader(source)))
	result := p.ParseProgramFaultTolerant()
	assert.Len(t, result.Errors, 1, "should have one error for the mismatched bracket")
	var ev *lisp.ErrorVal
	ok := errors.As(result.Errors[0], &ev)
	assert.True(t, ok, "error should be *lisp.ErrorVal")
	assert.Equal(t, lisp.CondMismatchedSyntax, ev.Condition())
	assert.Len(t, result.Exprs, 2, "should recover (a 1) and (b 2)")
	assert.Equal(t, "(a 1)", result.Exprs[0].String())
	assert.Equal(t, "(b 2)", result.Exprs[1].String())
}

func TestFaultTolerant_ErrorAtStart(t *testing.T) {
	t.Parallel()
	// Mismatched bracket at start, valid expression after.
	source := "(broken]\n(a 1)"
	p := New(token.NewScanner("test", strings.NewReader(source)))
	result := p.ParseProgramFaultTolerant()
	assert.Len(t, result.Errors, 1)
	assert.Len(t, result.Exprs, 1, "should recover (a 1)")
	assert.Equal(t, "(a 1)", result.Exprs[0].String())
}

func TestFaultTolerant_ErrorAtEnd(t *testing.T) {
	t.Parallel()
	// Unclosed bracket at end — only the prior valid expression is recovered.
	source := "(a 1)\n(broken"
	p := New(token.NewScanner("test", strings.NewReader(source)))
	result := p.ParseProgramFaultTolerant()
	assert.Len(t, result.Errors, 1)
	var ev *lisp.ErrorVal
	ok := errors.As(result.Errors[0], &ev)
	assert.True(t, ok, "error should be *lisp.ErrorVal")
	assert.Equal(t, lisp.CondUnmatchedSyntax, ev.Condition())
	assert.Len(t, result.Exprs, 1, "should recover (a 1)")
	assert.Equal(t, "(a 1)", result.Exprs[0].String())
}

func TestFaultTolerant_StrayCloser(t *testing.T) {
	t.Parallel()
	source := ") (a 1)"
	p := New(token.NewScanner("test", strings.NewReader(source)))
	result := p.ParseProgramFaultTolerant()
	assert.Len(t, result.Errors, 1, "stray ) should produce exactly one error")
	assert.Len(t, result.Exprs, 1, "should recover (a 1)")
	assert.Equal(t, "(a 1)", result.Exprs[0].String())
}

func TestFaultTolerant_MismatchedBrackets(t *testing.T) {
	t.Parallel()
	source := "(foo] (bar)"
	p := New(token.NewScanner("test", strings.NewReader(source)))
	result := p.ParseProgramFaultTolerant()
	assert.Len(t, result.Errors, 1)
	assert.Len(t, result.Exprs, 1, "should recover (bar)")
	assert.Equal(t, "(bar)", result.Exprs[0].String())
}

func TestFaultTolerant_MultipleErrors(t *testing.T) {
	t.Parallel()
	// Two mismatched brackets with valid expressions between and after.
	source := "(a 1)\n(broken1]\n(b 2)\n(broken2]\n(c 3)"
	p := New(token.NewScanner("test", strings.NewReader(source)))
	result := p.ParseProgramFaultTolerant()
	assert.Len(t, result.Errors, 2, "should collect both errors")
	assert.Len(t, result.Exprs, 3, "should recover (a 1), (b 2), and (c 3)")
	assert.Equal(t, "(a 1)", result.Exprs[0].String())
	assert.Equal(t, "(b 2)", result.Exprs[1].String())
	assert.Equal(t, "(c 3)", result.Exprs[2].String())
}

func TestFaultTolerant_OnlyErrors(t *testing.T) {
	t.Parallel()
	// Two stray closers with nothing valid.
	source := ") ]"
	p := New(token.NewScanner("test", strings.NewReader(source)))
	result := p.ParseProgramFaultTolerant()
	assert.Len(t, result.Errors, 1, "stray ) is consumed by parser, ] is consumed by skip")
	assert.Empty(t, result.Exprs, "no valid expressions to recover")
}

func TestFaultTolerant_EmptyInput(t *testing.T) {
	t.Parallel()
	p := New(token.NewScanner("test", strings.NewReader("")))
	result := p.ParseProgramFaultTolerant()
	assert.Empty(t, result.Errors)
	assert.Empty(t, result.Exprs)
}

func TestFaultTolerant_ErrorPositions(t *testing.T) {
	t.Parallel()
	// Mismatched bracket on line 2: "(broken]" at col 8.
	source := "(ok 1)\n(broken]\n(ok 2)"
	p := New(token.NewScanner("test", strings.NewReader(source)))
	result := p.ParseProgramFaultTolerant()
	assert.Len(t, result.Errors, 1)
	var ev *lisp.ErrorVal
	ok := errors.As(result.Errors[0], &ev)
	assert.True(t, ok, "error should be *lisp.ErrorVal")
	evLoc, evOK := ev.Source()
	assert.True(t, evOK, "error should have source location")
	assert.Equal(t, 2, evLoc.Line, "error should be on line 2")
	assert.Equal(t, lisp.CondMismatchedSyntax, ev.Condition())
}

func TestFaultTolerant_ErrorLimit(t *testing.T) {
	t.Parallel()
	// Generate more than maxRecoveryErrors mismatched bracket expressions.
	// Each (x] produces one error; skip finds the next ( to continue.
	var parts []string
	for i := range maxRecoveryErrors + 10 {
		parts = append(parts, fmt.Sprintf("(err%d]", i))
	}
	parts = append(parts, "(ok 1)")
	source := strings.Join(parts, "\n")
	p := New(token.NewScanner("test", strings.NewReader(source)))
	result := p.ParseProgramFaultTolerant()
	assert.Len(t, result.Errors, maxRecoveryErrors, "errors should be capped at maxRecoveryErrors")
	assert.Empty(t, result.Exprs, "no valid expressions when limit is hit before (ok 1)")
}

func TestFaultTolerant_UnclosedBracketConsumesFollowing(t *testing.T) {
	t.Parallel()
	// An unclosed bracket at EOF consumes subsequent expressions because the
	// parser greedily reads children. This is expected behavior — only the
	// expressions before the unclosed bracket are recovered.
	source := "(a 1)\n(broken\n(b 2)"
	p := New(token.NewScanner("test", strings.NewReader(source)))
	result := p.ParseProgramFaultTolerant()
	assert.Len(t, result.Errors, 1)
	assert.Len(t, result.Exprs, 1, "(a 1) is recovered; (b 2) was consumed by (broken")
	assert.Equal(t, "(a 1)", result.Exprs[0].String())
}

func TestFaultTolerant_ScanError(t *testing.T) {
	t.Parallel()
	// A scan error (invalid float) doesn't consume following expressions.
	source := "(a 1)\n134.\n(b 2)"
	p := New(token.NewScanner("test", strings.NewReader(source)))
	result := p.ParseProgramFaultTolerant()
	assert.Len(t, result.Errors, 1)
	assert.Len(t, result.Exprs, 2, "should recover (a 1) and (b 2)")
	assert.Equal(t, "(a 1)", result.Exprs[0].String())
	assert.Equal(t, "(b 2)", result.Exprs[1].String())
}

func TestFaultTolerantTerminalScanErrorReportedOnce(t *testing.T) {
	t.Parallel()
	for _, middle := range []string{"\xff", "(broken \xff)", "; comment \xff", "#'\xff"} {
		t.Run(fmt.Sprintf("%q", middle), func(t *testing.T) {
			p := New(token.NewScanner("invalid.lisp", strings.NewReader("(a 1)\n"+middle+"\n(b 2)")))
			result := p.ParseProgramFaultTolerant()
			var scanErrors int
			for _, err := range result.Errors {
				if strings.Contains(err.Error(), "scan-error:") {
					scanErrors++
				}
			}
			require.Equal(t, 1, scanErrors, "terminal scan-error diagnostic count")
			require.Len(t, result.Errors, 1)
			require.Contains(t, result.Errors[0].Error(), "invalid utf-8 sequence")
			require.Len(t, result.Exprs, 1, "retain only the expression before the terminal failure")
			require.Equal(t, "(a 1)", result.Exprs[0].String())
		})
	}
}

func TestFaultTolerant_BareTokenRecovery(t *testing.T) {
	t.Parallel()
	// After a bracket error, recovery finds a bare symbol at top level.
	source := "(err] my-symbol (ok 1)"
	p := New(token.NewScanner("test", strings.NewReader(source)))
	result := p.ParseProgramFaultTolerant()
	assert.Len(t, result.Errors, 1)
	assert.Len(t, result.Exprs, 2, "should recover my-symbol and (ok 1)")
	assert.Equal(t, "my-symbol", result.Exprs[0].String())
	assert.Equal(t, "(ok 1)", result.Exprs[1].String())
}

func TestParseDepthLimit(t *testing.T) {
	t.Parallel()

	t.Run("exceeds limit by one", func(t *testing.T) {
		t.Parallel()
		// N parens = N calls to ParseExpression.  The check triggers when
		// depth > maxDepth, so maxDepth+1 parens is the first to fail.
		depth := DefaultMaxParseDepth + 1
		input := strings.Repeat("(", depth) + strings.Repeat(")", depth)
		p := New(token.NewScanner("deep", strings.NewReader(input)))
		_, err := p.ParseProgram()
		if err == nil {
			t.Fatal("expected parse error for deeply nested input")
		}
		assert.Contains(t, err.Error(), fmt.Sprintf("expression nesting exceeds maximum depth (%d)", DefaultMaxParseDepth))
	})

	t.Run("at exact limit succeeds", func(t *testing.T) {
		t.Parallel()
		// N parens = depth N.  The check is depth > maxDepth, so exactly
		// maxDepth parens is the deepest that succeeds.
		depth := DefaultMaxParseDepth
		input := strings.Repeat("(", depth) + strings.Repeat(")", depth)
		p := New(token.NewScanner("ok", strings.NewReader(input)))
		exprs, err := p.ParseProgram()
		if err != nil {
			t.Fatalf("unexpected error at depth %d parens: %v", depth, err)
		}
		assert.Len(t, exprs, 1)
	})

	t.Run("bracket list nesting exceeds limit", func(t *testing.T) {
		t.Parallel()
		depth := DefaultMaxParseDepth + 1
		input := strings.Repeat("[", depth) + strings.Repeat("]", depth)
		p := New(token.NewScanner("deep-bracket", strings.NewReader(input)))
		_, err := p.ParseProgram()
		if err == nil {
			t.Fatal("expected parse error for deeply nested bracket lists")
		}
		assert.Contains(t, err.Error(), fmt.Sprintf("expression nesting exceeds maximum depth (%d)", DefaultMaxParseDepth))
	})
}

// mustSourceLoc returns v's source location, or a zero Location when v has
// none.
func mustSourceLoc(v *lisp.LVal) token.Location {
	loc, _ := v.Source()
	return loc
}
