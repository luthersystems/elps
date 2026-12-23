# Language Reference

## Basics

Lisp code interpreted by elps is given as a sequence of expressions encoded as
utf-8 text.

A single UTF-8 byte-order mark (BOM, bytes `EF BB BF`) is accepted only at
offset zero, including before a shebang. `run`, `lint`, `fmt`, `minify`, and
`analyze` accept it; formatting and minification remove it. A BOM anywhere
else in the source produces `unexpected byte-order mark`. To include U+FEFF
as string data, write the escape `\uFEFF` instead of the literal codepoint.

### Comments

A semicolon `;` outside a string starts a comment that continues to the end of
the line (or the end of the file). A `#!` shebang at the beginning of a file
also consumes the rest of its line. Parentheses and other source text within
either kind of comment are never evaluated:

```lisp
#!/usr/bin/env elps
; (debug-print "not evaluated" 1)
(debug-print "normal" 2) ; prints "normal" 2
```

Comments have no fixed line-length limit; even a comment longer than 128 KiB
continues to the end of its line. The formatter preserves the entire comment.
Source must still be valid utf-8, including comments.

Other tokens must fit in the reader's 128 KiB scanner window. A token that
fills the window before its end can be determined produces a `scan-error`
containing `token exceeds maximum allowable size (131072 bytes)`, rather than being split
into separate tokens. `elps lint` reports this parse error as the migration
diagnostic for oversized tokens; split large values into smaller literals.

## Expressions

An expression is either an atom or a sequence of expressions delimited by
parenthesis `(...)`.  An environment evaluates one expression at a time,
evaluating each sub-expression before evaluating the main expression.
Expressions may also be *quoted* by prefixing it with an single quote `'`.
Quoted expressions are discussed in depth along with [expression
evaluation](#expression-evaluation).

## Atoms

Atoms can be symbols, numbers, and strings.

### Symbols

Symbols (identifiers) may consist of utf-8 letters, numbers, and many symbols
(symbols not used for language syntax).  Identifiers cannot start with a
number.

Symbols are currently case sensitive although this may change.

A symbol must leave room in the 131072-byte scanner window to determine its
end: 131071 ASCII characters followed by whitespace are accepted, while
131072 or more produce the size error at the symbol's start. Formatting never
splits an oversized identifier into separate symbols.

A symbol may also be written in its package-qualified form, `pkg:name` (see
[Packages](#packages)).  Both halves are identifiers and the rule above applies
to each of them independently, so `a:1` is not a symbol: the reader rejects it
with an `invalid-symbol` condition rather than producing a symbol named `1` in
package `a`, a name no other part of the language can write.  Note that `+1`
and `.1` *are* identifiers — `+` and `.` are ordinary symbol characters — so
`a:+1` and `a:.1` are both fine.

Dotted-pair notation is not supported. A standalone `.` is an ordinary
symbol, so `'(1 . 2)` is a three-element list, and
`(length '(a . b . c))` evaluates to `5`.

### Keywords

A symbol written with a leading colon and no package, `:name`, is a *keyword*.

Keywords are values, not identifiers.  A keyword evaluates to itself, is never
looked up in a package, and cannot be assigned to — `(set ':k 1)` is an error.
Because a keyword names no binding, the "identifiers cannot start with a
number" rule does not apply to it: `:1` is an ordinary keyword whose name is
`1`, in the same way that `:foo` is one whose name is `foo`.

Keywords are used to label [keyword arguments](#keyword-arguments), and a
keyword only matches a formal argument spelled the same way.  A keyword whose
name is not also a legal identifier therefore cannot match any formal argument,
so `:1` is only useful as data.

### Numbers

Numbers can be either int or floating point and will be converted between the
two forms as necessary.

Decimal examples include `42`, `-1`, `1.5`, and `1e5` (also `1E+5` or
`1.5e-2`). A leading dot is a symbol character: `.5` and `.3` are symbols,
not floating-point literals; write `0.5` for the number.

Integer literals may use `#x` (hexadecimal) or `#o` (octal), with uppercase
`#X` and `#O` also accepted: `#x10` is 16 and `#o17` is 15. Digits must
immediately follow the prefix. A `#x` or `#o` literal has no sign. A lone `-`
or `+` joined to the prefix (`-#x10`, `+#o17`) is an `invalid-hex-literal` or
`invalid-octal-literal` error that names the joined text, and so is a sign
after the prefix (`#x-10`). Write `(- #x10)` for the negative value. Decimal,
hexadecimal, and octal integer literals that overflow the platform's `int` produce
`integer-overflow-error`; they do not wrap silently like integer arithmetic.
There is no `#b` binary prefix. An unsupported dispatch prefix reports the
supported set: `#!`, `#'`, `#^`, `#o`, `#O`, `#x`, and `#X`.

A number immediately followed by a symbol or number constituent without a
delimiter is a `scan-error` naming the whole malformed literal. For example,
`0x10`, `1_000`, `1.2.3`, and `1e5x` are rejected even inside quoted lists.
Use `#x10` for hexadecimal, `1000` without digit separators, or whitespace
between separate values. Valid look-alikes such as `x10` and `(1 .3)` retain
their meaning. `elps lint` reports these scan errors as migration diagnostics;
it checks source text, including quoted data, before evaluation.

A float carries only 53 bits of integer precision, which matters when numbers
arrive from outside the program: `json:load-string` and its siblings decode
every JSON number as a float by default and silently round integers above
2^53.  See [JSON numbers and integer
precision](#json-numbers-and-integer-precision).

`+`, `-`, and `*` use integer arithmetic when all operands are ints. If any
operand is a float, they convert all operands to floats before doing the
arithmetic. In particular, an integer prefix of a multiplication must not
overflow before a later float is considered:

```lisp
(* 4611686018427387904 4 0.5)  ; 9.223372036854776e+18 (64-bit platform)
```

These all-integer operations use Go's native-width `int` and wrap on overflow;
they do not signal an overflow condition. Introducing a float prevents integer
wraparound, but floating-point rounding and IEEE infinities/NaN still apply.

`pow` uses integer arithmetic when both operands are ints and the exponent is
non-negative, but raises an `error` condition containing `integer overflow`
if the result does not fit the platform's `int`, just as `math:abs` does for
an overflowing absolute value. For example, `(pow 2 64)` errors on a 64-bit
platform, while `(pow 2 62)` and `(pow -2 63)` fit. A zero exponent returns
1, including `(pow 0 0)`. Negative exponents or any float operand use
floating-point arithmetic.

A float result of `pow`, and of the `math` functions that round (`exp`,
`ln`, `log`, and the trigonometric and hyperbolic functions and their
inverses), is the same on every CPU. It is the result Go 1.27's `math`
package gives on arm64. Go's `math` package does not give one result on
every CPU. Some of its functions are assembly on some CPUs, and the compiler
may fuse a multiply and an add into one instruction that rounds once, as it
does on arm64. So elps computes these with its own copy of Go's code, which
fuses where Go's arm64 build fuses, on every CPU. A program run on several
machines that must agree, such as a phylum on substrate's endorsing peers,
gets the same bits on each. On a CPU other than arm64, a result can differ
from Go's `math` package on that machine, most often in the last bit. A few
differ more, where Go's amd64 `math` is wrong: for example `ln` of a number
below 2.2e-308, and `exp` of a number near 709.6, which it gives as
infinity.

`max` and `min` propagate NaN regardless of its argument position. If all
arguments are ints, the result remains an int. Comparisons such as `<` over
NaN do not form a strict weak ordering. Passing such a comparator to
`stable-sort` produces an unspecified order and no error; stability does
not make an invalid comparator valid.

Division by zero uses IEEE floating-point results rather than raising an
error: `(/ 1 0)` returns `+Inf`, `(/ -1 0)` returns `-Inf`, and
`(/ 0.0 0.0)` returns `NaN`. Thus `(/ total count)` can silently produce
infinity or NaN when `count` is zero. Guard the denominator explicitly:

```lisp
(if (= count 0)
  (error 'error "count must be non-zero")
  (/ total count))
```

`mod` requires integer operands and raises an error with the message
`second argument is zero` for `(mod 1 0)`.

The external representation of a float may omit the decimal point: `100.0`
prints as `100`, `(to-string 1.0)` returns `"1"`, and
`(json:dump-string 100.0)` returns `"100"`. Printed text therefore does not
preserve the distinction between ints and floats. Use `to-float` to recover
the float type explicitly, for example `(to-float "100")` or `(to-float 100)`;
both produce a float, which still prints as `100`.

`to-float` converts a string that holds a decimal number: an optional sign,
digits with an optional point, and an optional exponent. `"-12.75"`, `".5"`,
`"5."`, `"+1.5"` and `"1e5"` convert. Every other string is an error:

| String | Result |
|--------|--------|
| `"nan"`, `"inf"`, `"infinity"` (any case, any sign) | error |
| A hexadecimal float such as `"0x1p3"` | error |
| Digits separated by `_`, such as `"1_000"` | error |
| Text with a space, such as `" 1"` | error |
| A number too large for a float, such as `"1e999"` | error |
| A number too small for a float, such as `"1e-999"` | `0` |

So `to-float` never returns NaN or an infinity for a string.

`to-int` truncates a finite float toward zero, then checks whether that integer
fits the platform's `int`. NaN, either infinity, and out-of-range results are
ordinary errors. They never saturate to a boundary value or silently become
zero. On a 64-bit platform, the valid truncated range is -2^63 inclusive to
2^63 exclusive. Checking after truncation matters on a 32-bit platform, where
`2147483647.9` truncates to the valid maximum integer `2147483647`.

```lisp
(to-int -42.9)  ; -42
(handler-bind ((condition (lambda (&rest _) 'rejected)))
  (to-int (/ 1 0)))  ; 'rejected
```

### Strings

Strings are a sequence of utf-8 text delimited by double quotes `"`.  Strings
cannot contain line breaks.  A codepoint in a string may be escaped with a
preceding backslash `\`.

Raw strings use triple double quotes (`"""text"""`), may span lines, and do
not interpret backslash escapes. Both ordinary and raw string tokens must
fit the reader's fixed 131072-byte (128 KiB) scanner window, including their
opening and closing quotes and all bytes used to spell escapes. A string
that cannot fit produces `scan-error: token exceeds maximum allowable size
(131072 bytes)` at its opening quote. The scanner does not accumulate string
tokens across windows. Split larger data into smaller literals or load it
from an external file. This is a source-token limit, not a limit on the size
of string values constructed at runtime.

String `length` and `slice` indices count bytes. Slicing through a multi-byte
rune can produce invalid UTF-8: `(slice 'string "José" 0 4)` contains the
bytes `4a 6f 73 c3` (printed as `"Jos\xc3"`). Unicode operations such as
`string:uppercase` and JSON encoding with `json:dump-string` replace the incomplete
rune with U+FFFD. For rune-safe slicing, use the empty-separator form of
`string:split`, slice the resulting list, and join it again:

```lisp
(string:split "José" "")                           ; '("J" "o" "s" "é")
(string:join (slice 'list (string:split "José" "") 0 4) "") ; "José"
```

`string:split` takes exactly two arguments, the string and separator; it has
no limit argument. Its runtime allocation limit is described under
[Allocation Limits](#allocation-limits).

`format-string` replaces `{}` placeholders in order or uses zero-based
positional indices such as `{0}`. Whitespace around an index is accepted:
`(format-string "{ 0 }" "hello")` returns `"hello"`. Use `{{` and `}}` for
literal braces; sequential and positional placeholders cannot be mixed.
Surplus values are ignored: `(format-string "{}" "one" "two")` returns
`"one"`. Too few values for the placeholders raise an error, including a
positional index outside the supplied values.

## Expression Evaluation

### Nil

The empty expression `()` is a special expression called "nil" and evaluates to
itself.  The value nil is used in the language to represent a false boolean
value (while anything non-nil represents a true boolean value).

### Atomic Expressions

Symbols evaluate to the last value bound to that symbol at the deepest
[scope](#scope) at which that symbol is bound.  Numbers and
strings evaluate to themselves.

### Quoted Expressions

Quoted expressions evaluate to themselves.  Quoted numbers and strings are
equivalent to their unquoted counterparts.  But a quoted nil value is not
equivalent to nil.

The reader spelling `'x` and the list spelling `(quote x)` both evaluate to
the quoted value `x`, but their unevaluated representations are distinct.
The reader uses a quote value for an additional quote layer, whereas the
explicit `quote` form is a list:

```lisp
(type ''a)                  ; 'quote
(type '(quote a))           ; 'list
(equal? ''a '(quote a))     ; false
(equal? ''a ''a)            ; true
```

`equal?` compares a reader quote by the value it quotes, and a bytes value by
its content: `(equal? (to-bytes "ab") (to-bytes "ab"))` is true.

Functions, errors and native values cannot be walked, so `equal?` compares
them another way:

- A function is `equal?` to the same function: `(equal? car car)` is true, and
  so is a list holding one closure compared with itself. Two evaluations of
  one `lambda` form make two functions, which are not `equal?`.
- An error is `equal?` only to itself.
- A native value compares by its Go payload. Times at the same instant are
  `equal?`, as `time:time=` decides it, and durations of the same length are
  `equal?`. A host package can define equality for its own payloads (see
  `NativeEqualer` in the embedding guide). Without it, a payload of a scalar
  Go type is `equal?` to one of the same type and value, a Go pointer is
  `equal?` to the same pointer, and any other payload is `equal?` only to
  itself.

Before luthersystems/elps#997, `equal?` returned false for all three, even for
a value compared with itself.

A macro receives unevaluated forms. A macro that inspects `(car form)` to
recognize `(quote x)` must also handle the reader-quote representation of
`'x`; it cannot assume both spellings arrive as a list headed by `quote`.

### Compound Expressions (Function Calls)

An expression containing sub-expressions is typically evaluated by evaluating
all its sub-expressions from left to right (top-down).  And then evaluating the
main expression by invoking the function resulting from the first
sub-expression with arguments bound the results of remaining sub-expressions.

```lisp
(expr1 expr2 expr3)
```

In evaluating the above expression expr1 is evaluated first (and must evaluate
to a function).  Then expr2 is evaluated, followed by expr3.  A new scope is
created, binding expr1's function arguments to the values of expr2 and expr3,
and then the expr1's function in that scope.

## Functions

A function is a symbolic expression that utilizes some number of unbound
argument symbols.

Parameter lists contain symbols, including any `&optional`, `&rest`, or
`&key` markers. Non-symbol parameters are rejected when a function or macro
is defined. The entire lambda list is validated at creation in `lambda`,
`defun`, `defmacro`, `labels`, and `flet` (also local macros in `macrolet`).
Unknown `&` markers, repeated markers, and duplicate parameter names within
one lambda list are errors. Each marker may appear at most once. `&key`
must be followed by one or more names and no further markers; `&rest` must
be followed by exactly one name at the end of the list. `&optional` cannot
end the list and may precede `&key` or `&rest`. A marker must name at least
one parameter: a group closed by the end of the list or by the next marker
declares nothing, so `(lambda (a &optional &rest b) b)` is an error at
creation rather than a list whose `&optional` quietly means nothing. For
example, `(lambda (x x) x)` and `(lambda (&rest a b) a)` fail immediately,
without being called.

The blank name `_` is the exception to the duplicate rule. It works like Go's
blank identifier:

- A lambda list may repeat `_`, as in `(lambda (_ _ id) id)`.
- `_` binds nothing, in a lambda list, `let`, `let*`, `dotimes` or anywhere
  else.
- Reading `_` is an error: `cannot use _ as value`. This applies to a single
  `_` too, so `(lambda (c &rest _) (car _))` fails when it reads `_`. Give the
  argument a name, such as `rest`, to read it.
- `(set! _ v)` discards `v`. A package binding made by `(set '_ v)` cannot be
  read: not as `_`, not as `pkg:_` and not through a function designator such
  as `(funcall '_ x)`.

The `blank-read` lint check reports each read of `_` before the program runs.

Duplicate binding names in `let`, `let*`, `labels`, and `flet` remain legal;
the last binding wins. Lint warns about duplicates within one `let`,
`labels`, or `flet` binding list. Sequential rebinding in `let*` is idiomatic
and does not produce this warning. Reusing a parameter name in different
functions or a variable name in nested scopes is also legal.

A parameter named `true`, `false`, or a keyword cannot be bound, so naming
one is an error at creation, alongside the other lambda list errors above:
`(lambda (:x) 1)` fails without being called. The `lambda-list` lint check
reports the same mistake in a literal definition. A host-registered function
declaring such a formal is refused when it is registered -- `LEnv.AddBuiltins`,
`AddSpecialOps` and `AddMacros` fail loudly on it, as they already do on a
duplicate name -- and `elpsutil.Validate` and `elpsutil.PackageLoader` report
it as an error rather than a panic.

A keyword parameter name is almost always a misspelt keyword-argument list:
`(defun f (:a a :b b) ...)` declares four *positional* parameters, and `:a`
inside the body still evaluates to `:a`. Write `(defun f (&key a b) ...)`
instead; callers that pass `:a 1 :b 2` are unchanged. ELPS v1.61.0 and earlier
accepted such definitions. An embedder that needs time to migrate can restore
that behavior exactly with the `lisp.WithLegacyKeywordFormals(true)` runtime
option (off by default; a template published from such an environment carries
it into each VM). The `lambda-list` lint check still reports every affected
definition as an error.

```lisp
(lambda (x) (- x))
```

The above expression evaluates to an anonymous function (a lambda function)
which has one argument `x` and evaluates to the expression `(- x)` when x is
bound to a value through [expression
evaluation](#expression-evaluation).

```lisp
((lambda (x) (- x)) 3)  ; evaluates to -3
```

The built-in macro `defun` is provided to bind names to functions.

```lisp
(defun neg (x) (- x))
(neg 3)                 ; evaluates to -3
```

If the complete list of arguments for a function cannot be known ahead of time
there are functions which you can use to assist in calling other functions.

```lisp
(defun sum-list (xs)
    (apply + xs))

(defun negative-sum? (&rest xs)
    (> 0
       (funcall sum-list xs)))

(negative-sum? 1 2 -2)  ; evaluates to false
```

Let's decompose the call to `negative-sum?`. The function negative sum has its
argument bound to `'(1 2 -2)`.  When funcall calls sum-list, it passes this
list verbatim.  When sum-list passes this list to `apply`, the list is unpacked
as if the list contents had been passed to `+` as its arguments.  Other than
this distinction the two functions, `apply` and `funcall` operate the same way.

`funcall`, `apply`, and `map` also accept a quoted symbol naming a function.
They resolve that symbol in the global package environment (including
package-qualified names), rather than looking up a local function binding:

```lisp
(funcall '+ 1 2)       ; 3
(apply '+ '(1 2 3))    ; 6
(map 'list '- '(1 2))  ; '(-1 -2)
```

Pass the function value itself when using a local binding.

### Optional function arguments

If a function's formal argument list contains the special symbol `&optional`
the following arguments are not required to call the function.

```lisp
(defun add1 (&optional x) (+ 1 (or x 0)))
```

The above function may be called with either zero or one argument.  If the
function is called without any arguments the optional argument x is bound to
the value nil.

```lisp
(add1)    ; evaluates to 1
(add1 2)  ; evaluates to 3
```

Functions can have multiple optional arguments.  Arguments are bound to
optional arguments in the order the arguments are defined and any left over
symbols are bound to the value nil.

```lisp
(defun add (&optional x y) (+ (or x 1) (or y 2)))
(add)     ; evaluates to 3
(add 2)   ; evaluates to 4
(add 2 0) ; evaluates to 2
```

There is no limit to the number of optional arguments a function can have. But
if the number of optional arguments is too large it may be better to use
keyword arguments instead.

### Variable argument (variadic) functions

A function's formal argument list may use the special symbol `&rest` before
the final argument to denote that the final argument should be bound to a list
containing all arguments not bound by previous argument symbols.

```lisp
(defun cons-reverse (x &rest xs) (cons x (reverse 'list xs)))
```

The above function can evaluate with one or more arguments.  The symbol `x`
will be bound to the first argument and `xs` will be bound to the remaining
(possibly empty) list of arguments.

```lisp
(cons-reverse 1)      ; evaluates to '(1)
(cons-reverse 1 2 3)  ; evaluates to '(1 3 2)
```

Variadic functions are prohibited from having keyword arguments due to
confusing semantics when mixing the two styles.  When keyword arguments are
needed avoid using `&rest` and just pass the variable argument as an
additional keyword argument.

### Keyword arguments

If a function's formal argument list contains the special symbol `&key` the
following symbols are keyword arguments.  Keyword arguments are like optional
arguments, in that they are not required to invoke the function.  Furthermore
they are bound to nil values when not provided.  However, keyword arguments
are unordered and when passed must be preceded by a keyword symbol indicating
which are follows.

```lisp
(defun point2d (&key x y) (list (or x 0) (or y 0)))
```

The above function defines two keyword arguments and may be called specifying
values for both, one, or neither.

```lisp
(point2d)           ; evaluates to '(0 0)
(point2d :y 1)      ; evaluates to '(0 1)
(point2d :x 1)      ; evaluates to '(1 0)
(point2d :y 1 :x 1) ; evaluates to '(1 1)
```

Duplicate keyword arguments at a call site use the **rightmost** value in
ELPS. This differs from Common Lisp, which uses the leftmost value. For
example, `(point2d :x 1 :x 2)` evaluates to `'(2 0)`. The
`duplicate-keyword` lint check warns about repeated literal keyword/value
pairs; remove the earlier pair to make the intended value clear.

The `lambda-list` and `duplicate-binding` checks diagnose recognizable
literal definitions and binding lists. These checks exclude quoted data
and macro templates, and conservatively omit shadowed constructors.
Dynamic keywords and macro-generated code may escape static checks. A
keyword/value suffix can also be positional data for its callee, so a
`duplicate-keyword` warning does not prove that the call uses keyword binding.

Keyword arguments are useful but they can also lead to some confusing errors.
Keywords are values.  And as values keywords can be passed to functions as
normal, required arguments.

```lisp
(defun single (x) (cons x ()))
(single :foo)  ; evaluates to '(:foo)
```

This unavoidable property of keyword arguments can lead to confusing runtime
errors when accidentally omitting required arguments or mixing keyword arguments
and optional arguments.

**NOTE**: Due to the properties of keyword arguments it follows that a
function utilizing both optional and keyword arguments may only have values
bound to their keyword arguments once values have been bound to *all* optional
arguments.

`(compose f g)` creates an ordinary function with `g`'s required, optional,
rest or keyword parameters. It calls `g` once with the bound values, then
passes that result to `f` once. Keyword labels are forwarded, and omitted
optional or keyword parameters retain their nil defaults. Argument values
remain data, including symbols and lists.

```lisp
(funcall (compose identity (lambda (&key x) x)) :x 42) ; evaluates to 42
```

### Unbound expressions

The built-in `expr` function allows for compact construction of simple
functions.

```lisp
(expr (+ % 1))      ; evaluates to (lambda (%) (+ % 1))

; or equivalently

#^(+ % 1)
```

The special symbol `%` indicates an anonymous function argument.  Functions of
multiple arguments can be defined by using the anonymous argument symbols `%1`,
`%2`, ... or the variadic anonymous argument `%&rest`.

```lisp
(expr (+ %1 %2))         ; evaluates to (lambda (%1 %2) (+ %1 %2))
(expr (reverse 'list %&rest))  ; evaluates to (lambda (&rest %&rest) (reverse 'list %&rest))
```

### Stable functions

`(stable f)` marks a function as one that changes nothing. A host that sees
the mark may call the function more than once in one transaction and reuse
the answers, for example to filter a page of results once per element. The
mark is checked when the host calls the function through `LEnv.CallStable`
(see `docs/embed.md`, "Stable callbacks"), and when a builtin calls it as a
callback (see "Stable callbacks of the builtins" below). Called directly, a
stable function behaves as `f` does.

```lisp
(set 'visible? (stable (lambda (doc) (not (get doc "deleted")))))
(stable? visible?)  ; true
```

Inside a stable call, these are allowed:

| Allowed | Examples |
|---------|----------|
| Computing a new value | `+`, `assoc`, `map`, `sorted-map`, `concat` |
| Reading state, the ledger included | `get`, a host's read builtin |
| Logging and tracing | `debug-print`, a host's log builtin |
| Raising an error | `error`, a failed `assert` |

These raise `impure-call`, and the builtin does not run:

| Refused | Examples |
|---------|----------|
| Mutating any value or binding | `assoc!`, `append!`, `set!`, `stable-sort`, `elpspath:?set!` |
| Changing global or host state | `set`, `defun`, `json:use-string-numbers`, a ledger write |
| Taking a name from the runtime's symbol counter | `gensym` (except while a macro expands) |
| A host builtin the host has not classified | |

A macro used inside a stable function may call `gensym` while it expands,
to name a temporary of its expansion. The code the expansion runs may not.
The name comes from the runtime's counter, as it does anywhere, because only
that keeps each expansion's names apart. So a stable call moves the counter,
and a host that reuses an answer instead of calling again leaves later
generated names different. They are temporaries the program does not keep,
so the answer is the same.

The exception is an expansion the program returns as data. `macroexpand`,
`macroexpand-1` and `macroexpand-all` inside a stable call refuse a macro's
`gensym` with `impure-call`, because the generated names would be part of
the answer. A macro that quotes a generated name into its expansion, as
`(quote <gensym>)`, or uses one as the parameter of a `lambda` the function
returns, makes the same kind of answer, and nothing refuses it: do not
return such a value from a stable function.

`macroexpand` of a defining form, such as `(macroexpand '(defun f () 1))`,
is refused too, though expanding it defines nothing. A stable call refuses
a macro classed as a write before the macro runs, whoever calls it, which
keeps the check in one place.

The rule is strict. A stable function may not mutate even a value it made
itself. Use the copying form instead: `assoc` for `assoc!`, `append` for
`append!`, and a `let` binding for `set!`.

```lisp
;; refused: assoc! changes the document the caller passed in
(stable (lambda (doc) (assoc! doc "seen" true) doc))

;; allowed: assoc returns a new map
(stable (lambda (doc) (assoc doc "seen" true)))
```

The check follows calls. A Lisp function that a stable function calls, and
the callback of a `map` or `foldl` inside it, are checked call by call, so
neither needs its own mark. Composing stable functions gives a stable
function.

`impure-call` reports a broken promise, so the forms that swallow errors let
it through: `ignore-errors`, `try` and a catch-all `condition` handler do not
catch it, and an error from a `with-cleanup` cleanup form does not replace
it. That holds outside the stable call too, for example around a `map` whose
stable callback was refused. An `impure-call` a program raises itself with
`error` is an ordinary error outside a stable call. A `handler-bind` binding that names `impure-call` catches it. The
refused builtin did not run, so nothing needs undoing. `define-condition`
cannot name `impure-call`.

#### Stable callbacks of the builtins

A comparator, key function or predicate that changes state breaks the
builtin that calls it, and without an error. A comparator that counts its
calls, or appends to a list, gives a sort order that depends on how many
comparisons the sort made. Mark the callback stable and the builtin checks
it: a call it makes to a refused builtin raises `impure-call` at that call.

These builtins check a stable callback: `map`, `foldl`, `foldr`, `select`,
`reject`, `all?`, `any?`, `stable-sort` (the comparator and the key
function), `insert-sorted` (the same two) and `search-sorted`. A record's
`:check` function is checked too (see the schema package), so a check
cannot change the object or anything else while it checks.

```lisp
;; impure-call: set! in a stable comparator
(stable-sort (stable (lambda (a b) (set! n (+ n 1)) (< a b))) xs)

;; unmarked: runs as before, with no check
(stable-sort (lambda (a b) (set! n (+ n 1)) (< a b)) xs)
```

The builtin still calls the callback every time. elps reuses no answers:
only the host knows when the data a callback reads has changed. An unmarked
callback runs exactly as before. `funcall`, `apply` and a direct call run a
stable function unchecked, as the call form does.

#### Stable is not pure

A pure function gives the same answer for the same arguments, always. A
stable function does not promise that. It may read the ledger, so its answer
can change when the data it reads changes. What it promises is narrower: a
call changes nothing that outlives it. So calling it twice, or once and
reusing the answer, leaves the program in the same state.

That is why reusing an answer is the host's decision, not elps's. elps
cannot tell when the data a stable function read has changed. The host can.
substrate, for example, keeps the answers of `utils:memoize-wrap` over a
stable function until the transaction writes, and then starts again.

The host sees ledger writes. It does not see Lisp globals change. A stable
function that reads a global the program later sets gives a reused answer
that is out of date, with no error. Pass such a value as an argument instead,
so it is part of what the host keys the answer on:

```lisp
;; risky: a cached answer keeps the old rate after (set! rate ...)
(defun price (x) (* x rate))
(set 'price-cached (stable price))

;; safe: the rate is an argument
(defun price (x rate) (* x rate))
```

#### When to mark a function stable

Mark a function stable when all of these hold:

- it is called often with the same arguments, so reusing answers saves work;
- it only reads and computes: it builds new values rather than changing
  the ones it was given;
- it reads no global that the program changes.

Permission checks, lookups and filters fit. A function that writes, records
an audit entry or counts calls does not, and its mark would only make every
such call fail with `impure-call`.

To make an existing function stable, replace each mutating call with its
copying form. The most common change is `assoc!` to `assoc`:

```lisp
;; before: refused in a stable call
(defun add-flag (doc) (assoc! doc "flag" true) doc)

;; after
(defun add-flag (doc) (assoc doc "flag" true))
```

A stable function keeps its mark when a host saves it and loads it again,
for example across a defflow await.

#### Mistakes the linter finds

Two lint checks find the stable mistakes in source, before the code runs:

| Check | Finds |
|-------|-------|
| `stable-mutation` (error) | A call inside a stable function that a stable call refuses, such as `assoc!` or `set` |
| `stable-mutable-global` (warning) | A stable function that reads a global the file changes with `set!` |

A host can add checks for its own builtins. See `docs/lint-checks.md`.

## Macros

A macro is a special function which receives unevaluated arguments (values are
not quoted, they just aren't evaluated). A macro function returns a quoted
expression which is subsequently evaluated in the scope of the original call.

When writing macros the `macroexpand` and `macroexpand-1` functions help debug
macro behavior.  The arguments to these functions is a quoted s-expression (a
quoted macro invocation).  The result of these functions is the quoted
expansion of the macro.

```lisp
(defmacro m (&rest xs) (quasiquote (+ (unquote-splicing xs))))

(macroexpand '(m 1 2 3)) ; evaluates to '(+ 1 2 3)
```

Build an expansion with `quasiquote`, not with `list` or `cons` and a quoted
symbol. A symbol written `'+` keeps its quote inside a list, so the expansion
of `(defmacro add (a b) (list '+ a b))` has the quoted head `'+`. Calling
`(add 1 2)` fails with "first element of expression is not a function: '+",
although the result of `macroexpand` is `equal?` to `'(+ 1 2)`. A list built that way and inserted
with `unquote` evaluates to data, with no error. `elps lint` reports these
forms with its `macro-quoted-head` check (luthersystems/elps#999).

The macroexpand-1 function is just like macroexpand except it will not
recursively expand macros when the result of the argument macro form is itself
a macro form.

`macroexpand` only expands the head of a form. `macroexpand-all` expands every
macro call in the form, the way the evaluator would meet them: the head until
it is no longer a macro, then each nested form in code position.

```lisp
(defmacro swap! (a b)
  (let ((tmp (gensym)))
    (quasiquote (let (((unquote tmp) (unquote a)))
                  (set! (unquote a) (unquote b))
                  (set! (unquote b) (unquote tmp))))))
(defmacro unless-nil (x &rest body)
  (quasiquote (if (nil? (unquote x)) () (progn (unquote-splicing body)))))

(macroexpand '(unless-nil p (swap! a b)))
; '(if (nil? p) () (progn (swap! a b)))           -- inner call untouched
(macroexpand-all '(unless-nil p (swap! a b)))
; '(if (nil? p) () (progn (let ((gen00000001 a)) (set! a b) (set! b gen00000001))))
```

`macroexpand-all` knows the syntax of every special form, so it only expands
code:

- Quoted data is never entered: `(quote (swap! a b))`, `'(swap! a b)`,
  condition types in `handler-bind`, and the parts of a `quasiquote` template
  outside `unquote` / `unquote-splicing`.
- A local binding of a macro's name hides the macro in its scope, exactly as
  at run time: `(flet ((swap! (x y) (list y x))) (swap! 1 2))` is a function
  call and stays one. The same holds for `let`, `let*`, `labels`, `lambda`
  parameters and `dotimes` variables.
- `macrolet` macros are expanded inside their body, and may use enclosing
  local macros. A local macro whose expander reads a local variable cannot
  be expanded ahead of time, since the value only exists at run time: that
  signals an error instead of reading a global of the same name.
- An `expr` whose pattern changes is returned as a `lambda` with the
  parameters `expr` inferred from the original pattern, so the function's
  arity does not change.
- Special operators a host package registers are left alone: their
  arguments are neither walked nor expanded.
- `defun` and `defmacro` are kept as written with their bodies expanded;
  their own expansion embeds a compiled function rather than source.

`(macroexpand-all form :lower true)` also expands `get-default` as the macro
it replaced expanded it. Today `get-default` is the only special operator with
such a lowering; other operators, such as `when`, stay as they are. A tool
that compiles ELPS code and models the macro's expansion (a `let` and an
`if`), and not the newer operator, asks for this form. The lowered code
evaluates to the same value. Quoted data and local shadowing work as above.
`(macroexpand-all-lowered form)` is the same call with one argument, for an
embedder that counts evaluation steps and must not pay for the two extra
arguments.

```lisp
(macroexpand-all '(get-default m "k" 0) :lower true)
; '(lisp:let ((map@1@1 m) (key@1@2 "k"))
;    (lisp:if (lisp:if (lisp:nil? map@1@1) lisp:false (lisp:key? map@1@1 key@1@2))
;             (lisp:get map@1@1 key@1@2)
;             0))
```

The input form is never modified. The result evaluates to the same value as
the input. Code that shares structure is walked once per shared node, and each
list walked costs one step, so a step budget or deadline bounds the walk. Like `macroexpand`, it runs macros (which may call `gensym`), so it
is meant for load time, tooling and debugging, not for hot paths.

The `gensym` builtin is used to generate a new symbol, which is most often used
with macros to avoid naming collisions. The symbol is named `gen` followed by
at least eight digits taken from a counter that belongs to the runtime, so
names are unique within a runtime and a fresh runtime running the same program
generates the same names every time (templates rely on this; a VM made from a
template continues the template's counter rather than restarting it). It is an ordinary symbol, not an
uninterned one: `(gensym)` can be `equal?` to a symbol a program spells the
same way, so do not name your own variables `genNNNNNNNN`. Only `gensym`
moves the counter: a built-in macro such as `trace` or a validator such as
`(s:gt 1)` takes no number from it.

`curry-function`, `trace`, `deftype` and `benchmark-simple` name their
temporaries from their arguments instead, as `args@1@1`. Two things follow.
The reader does not accept `@` in a symbol, so a printed expansion, or a
printed `curry-function` closure, is not source you can read back; save a
closure with durable JSON. And equal arguments give equal names, so a macro
that takes the temporaries out of two expansions must rename them before it
binds both in one scope.

### Quasiquote traversal

`quasiquote` searches the entire list template for bare `unquote` and
`unquote-splicing` forms. Nested `quasiquote`, `quote` and reader-quote
wrappers do not delay those evaluations. For example, both unquotes below
run during the outer quasiquote:

```lisp
(let ((x 7)) (quasiquote (quasiquote (unquote x)))) ; '(quasiquote 7)
(let ((x 7)) (quasiquote (quote (unquote x))))      ; '(quote 7)
```

The markers are recognized by their bare spelling: `lisp:unquote` inside a
template is ordinary data. `unquote` inserts its value while preserving
existing quote depth. `unquote-splicing` requires a list and a list-element
position; it cannot be the whole template or a quoted splicing form.

## Parens () and braces []

Matching braces produce a quoted list.  As with parens, an open brace `[`
must be closed using a close brace `]`. Using parens with braces can improve
readability. Conventionally, braces are used with `let` to define the bindings.

```lisp
(let ([x 1]
      [y 2])
  (+ x y))      ; evaluates to 3
```

## Special Operators

A special operator is like a macro, in that it receives unevaluated arguments,
but the result of a special operator will not be subsequently evaluated.
Examples of special operators are `if`, `lambda`, and `quasiquote`.  There is
no facility within the language for defining special operators.

### cond
`cond` takes an arbitrary number of arguments called clauses. A clause is a
nonempty list whose first expression is a condition. Any expressions following
the condition form a body wrapped by an implicit `progn`. A matching clause
with no body returns `()`, not the value of its condition.

For example,

```lisp
(cond (condition1 result1)
	(condition2 result2)
	...
	(:else resultN))
```

The value returned by `cond` is computed as follows: if condition1 is `true?`,
then return result1; else if condition2 is `true?` then return result2; else
if ...; else return resultN.

If none of the conditions are true (and there is no :else), then `()` is
returned.

Both bare `else` and keyword `:else` are supported unconditional defaults.
Either must be the final clause; reaching a non-final default raises
`invalid syntax: else`. This includes the formerly accepted non-final
`:else`: move it to the end. The `cond-structure` linter reports misplaced
defaults in source; dynamically constructed forms still need runtime checks.

### match

`match` tests a value against patterns. It evaluates its first argument
once, then tries each clause in order. A clause is a pattern, an optional
`:when` guard, and a body. The body of the first clause whose pattern
matches, and whose guard is truthy, runs with the names the pattern binds.
A final `(:else body...)` clause matches anything. With no match, `match`
returns `()`.

```lisp
(match v
  (0 'zero)
  ((list x y) (+ x y))
  ((list x &rest more) :when (> x 9) more)
  ((vector x y) (* x y))
  ((sorted-map "id" id) id)
  ([s s:string] (concat 'string "str:" s))
  ((point :x 0 :y y) y)
  (_ 'other))
```

| Pattern | Matches |
|---------|---------|
| `_` | Any value. Binds nothing. |
| `name` | Any value. Binds `name`. |
| `1`, `1.5`, `"s"`, `:kw`, `true`, `false`, `()` | A value `equal?` to it. |
| `'sym`, `(quote datum)` | A value `equal?` to the symbol or datum. |
| `(list p... [&rest r])` | A list of that length (at least that length with `&rest`). `r` gets the rest as a new list. |
| `(vector p... [&rest r])` | A vector (a 1-D array) of that length (at least that length with `&rest`). `r` gets the rest as a new vector. |
| `(sorted-map key p ...)` | A sorted map that has each key, with values that match. A key is a string, an int or a keyword. |
| `[name T]` | A value of type `T`. Binds `name` (`_` binds nothing). |
| `(T :field p ...)` | A record object of type `T` whose fields match. A field that is not set reads as `()`. `(T)` tests the type only. |

Rules:

- `T` is evaluated each time its pattern is tried, in the scope around
  the `match`. It is any type `s:is?` takes: a record type, an
  interface, a validator or a type name. Type patterns need package `s`;
  without it they are an error.
- The reader reads `[x T]` and `'(x T)` as the same value, so a quoted
  list in a pattern is always `[name T]`. Match a literal list with
  `(list 'a 'b)` or `(quote (a b))`.
- `(list ...)` matches only a list, and `(vector ...)` matches only a
  vector. Neither converts the value, so the pattern also tests the type.
  An array of another rank (0-D, 2-D) is not a vector.
- `&rest r` copies the remaining items, so a change to `r` does not change
  the value. `&rest _` binds nothing and copies nothing.
- An unqualified `list`, `vector` or `sorted-map` head is always that
  pattern, whatever the symbol is bound to. To match a record type named
  `vector`, qualify the head, for example `(user:vector :x a)`.
- A pattern that binds the same name twice, or has a bad shape, is an
  error when its clause is reached.
- A guard that is false goes on to the next clause. An error in a guard,
  a type test or a field read stops the match.
- Each pattern node that is tried costs one step.
- The `match-unreachable` linter reports a clause after a catch-all clause.

### when, unless, while and default

These four one-liners are special operators rather than macros, so using one
costs no macro expansion per evaluation.

```lisp
(when test body...)      ; if test is truthy, the last body value, else ()
(unless test body...)    ; if test is falsey, the last body value, else ()
(while test body...)     ; loop while test is truthy; always returns ()
(default value fallback) ; value unless it is (), else fallback
```

`when` and `unless` return `()` when the body does not run or is empty, and
leave their last body form in tail position, like `if` and `progn`. `default`
evaluates `value` exactly once and evaluates `fallback` only when `value` is
`()` -- `false`, `0` and `""` are returned as-is. `while` is an iterative loop:
its body shares the enclosing scope, an error in the test or body propagates,
and every turn counts against the execution limits (the step limit and
context deadline when configured, and the tail-iteration limit, which is on
by default), so a `while` that never ends stops the way a tail-recursive loop
would.

They were added to `lisp` after many programs had defined their own. A
package that defines or imports its own `when`, `unless`, `while` or
`default` keeps using it: a symbol resolves through the current package's
table, and `use-package` copies an exporting package's bindings into it, so
the package's own definition shadows the operator there (`lisp:when` still
reaches the operator). `elps lint` reports such a definition as
`builtin-shadowing`; if its behavior matches the operator, deleting it makes
the package's calls cheaper.

A Go host that registers its own `when`, `unless`, `while` or `default`
(`RegisterDefaultSpecialOp`, or `AddBuiltins`/`AddMacros`/`AddSpecialOps`
into package `lisp`) replaces the operator instead of colliding with it.
Because these are operators, not macros, `macroexpand` leaves them unchanged,
and they do not depend on the caller's bindings of `if`, `progn`, `not` or
`nil?` the way an expansion does. A `while` body runs in the caller's frame,
with no hidden lambda, so it has no frame of its own in stack traces. With a
debugger attached, or with the tail-iteration limit disabled, the runaway
backstop falls back to the physical (debugger) or logical stack-height limit,
mirroring what stopped the old recursive macro in the same configuration.

### let vs let\*

`let` and `let*` create local bindings. Both evaluate their initializer
expressions from left to right and return the value of the last body expression.

`let` evaluates every initializer in the enclosing scope, then establishes
all bindings for the body. An initializer cannot see the new bindings, even
through a closure that runs later.

`let*` behaves like nested single-binding `let` forms. Each initializer can
see earlier bindings. A closure retains the scopes available when it was
created: a later binding with the same name shadows an earlier binding
without changing what that closure sees. Neither form makes a function
initializer recursive; use `labels` for local recursive functions.
The default `elps lint` check `let-recursion` warns about recognizable
self-references in initializer-created closures. Use `--workspace` to resolve
outer functions from other files and `--fail-on=warning` to enforce migration
in CI. Dynamic code and opaque macros limit static detection; see the
`let-recursion` section of `docs/lint-checks.md` in the repository.

```lisp
(let ((variable1 result1)
      (variable2 result2) ; result2 cannot reference variable1
      ...
      (variable3 result3))
  expr1 ; some expression that can use bound variables
  ...
  exprN ; exprN evaluation is returned
  )
```

```lisp
(set 'x 0)
(let ([x (+ x 1)]
      [x (+ x 1)])
  x)                ; evaluates to 1
```

```lisp
(set 'x 0)
(let* ([x (+ x 1)]
       [x (+ x 1)])
  x)                ; evaluates to 2
```

```lisp
(let ((x 1))
  (let ((x 2) (f (lambda () x)))
    (f)))                         ; evaluates to 1

(let* ((x 1) (f (lambda () x)) (x 2))
  (list (f) x))                   ; evaluates to '(1 2)
```

Captured bindings remain live: `set!` in a closure updates its captured
binding, not a later binding that happens to have the same name.

#### Binding patterns

A `let` or `let*` binding can give a `match` pattern in place of its name.
The value must match the pattern, and the pattern's names are bound.

```lisp
(let* ([(list a b) (lookup k)]
       [(sorted-map "total" total) row]
       [(point :x x :y y) p]
       [[s s:string] name])
  (list a b total x y s))
```

A vector pattern takes a vector apart in the same way. Use it for a
value that `vector` or a JSON array gives, because a list pattern does
not match a vector.

```lisp
(let ([(vector first &rest others) (vector 1 2 3)])
  (list first others))            ; evaluates to '(1 (vector 2 3))
```

Rules:

- A symbol is a name, as before. `_` binds nothing (see Functions). Any other value in the
  name position is a pattern, so `[x 1]` binds `x` and `[(list x) v]`
  matches `v`.
- The reader reads `[x T]` and `'(x T)` as the same value, so a binding
  `[[s s:string] v]` has the typed pattern `[s s:string]` as its name.
- Patterns are the ones `match` takes, with the same rules. A `:when` guard
  is an error: a binding has no other clause to try.
- A value that does not match raises `match-error`, a child of `error`.
  Its message names the pattern and the value's type.
- `let` evaluates every initializer first, then matches the patterns and
  binds their names. A pattern's type expressions see the scope around the
  `let`. In `let*`, an initializer and a type expression see the bindings
  before them.
- A pattern binding costs what `match` costs for the same pattern: one step
  for each pattern node tried. A symbol binding costs what it cost before
  patterns.

### dotimes and captured loop variables

`dotimes` evaluates its count once in the enclosing scope. It reuses one
loop-variable binding for successive values from zero to count minus one.
After normal completion that binding holds the number of iterations (zero
for a nonpositive count), including when the optional result expression runs.

Closures created by the body share this live binding. To retain an individual
iteration's value, introduce a fresh `let` binding inside the body:

```lisp
(let ((fs (vector)))
  (dotimes (i 3) (append! fs (lambda () i)))
  (map 'list (lambda (f) (funcall f)) fs))       ; '(3 3 3)

(let ((fs (vector)))
  (dotimes (i 3)
    (let ((saved i)) (append! fs (lambda () saved))))
  (map 'list (lambda (f) (funcall f)) fs))       ; '(0 1 2)
```

`elps lint` reports the first shape (`loop-variable-capture`).

### flet vs labels

`flet` and `labels` are used to create bindings for local functions within a
new scope.  `flet` bindings are not recursive and cannot refer to each other.
`labels` bindings can be recursive and can refer to each other (left-to-right,
top-to-bottom).

```lisp
(flet ((func1 (arg1 ... argn) expr1 ... exprN)
       ...
       (func2 (arg1 ... argn) expr1 ... exprN))
  expr1 ; some expression that can use bound functions
  ...
  exprN
  ) ; exprN evaluated and returned
```

```lisp
(defun count () 0)
(flet ([count () (+ (count) 1)]
       [count () (+ (count) 1)])
  (count)) ; evaluates to 1
```

```lisp
(defun count () 0)
(labels ([count0 () (+ (count) 1)]
	 [count1 () (+ (count0) 1)])
  (count1)) ;  to 2
```

### macrolet

`macrolet` is used to create bindings for local macros within a new scope, in
an analogous way as `flet` and `labels`.

### assert

`assert` evaluates its test expression exactly once. It uses the original
runtime values, so mutations have their usual effects and quoted literals
remain protected. A truthy result returns `()`. A falsey result raises an
assertion error; the optional message and formatting arguments are evaluated
only on that failure path. An error from the test propagates unchanged,
including an internal-panic marker, without evaluating the message.

The message is an expression that must produce a string. On failure, it is
evaluated before the formatting arguments, which run left to right. A
message error or non-string result stops evaluation before those arguments;
an error from any formatting argument also propagates immediately.

```lisp
(assert true (error 'must-not-run))            ; ()
(let ((message "invalid amount"))
  (assert false message))                     ; error: invalid amount
```

### progn

`progn` causes each of its arguments to be evaluated in sequence and then
returns the value of the last one. The preceding expressions are evaluated
only for the side effects they perform. The values produced by them are
discarded.

```lisp
(progn
  expr1
  expr2
  ...
  exprN) ; exprN evaluation is returned
```

### thread-first, thread-last

`thread-first` and `thread-last` help make nested function calls more readable.
They are value pipelines with first-argument and last-argument insertion.

The word "thread" in this context (meaning passing a value through a pipeline
of functions) is unrelated to the concept of concurrent threads of execution.

`thread-first` takes the first argument and passes it as an argument to the
function defined in the second argument. The result of evaluating this
expression is then passed to the function defined in the third argument, and
so on.

The initial expression is evaluated exactly once, before any step's function
expression or other arguments. Steps then run in order. Within a step, the
function expression is evaluated first, followed by its explicit arguments
from left to right. An error stops the pipeline immediately, so later
arguments or steps do not run after that error.

The intermediate result is passed as data without another evaluation. A
returned symbol stays a symbol; a returned list is not executed as code, and
its quote depth is preserved. A step whose head is not a function is an
error, and its arguments are not evaluated. With no steps, the initial result
is returned. The final step remains eligible for tail-call optimization.

```lisp
(thread-first '(unbound-name) (car) (symbol?))  ; true, no name lookup
```

A step can be a macro or a special operator, such as `default`, `when`, `and`
or `or`. The step gets the value as a quoted datum, and its other arguments
stay unevaluated, as in a direct call:

| Form | Step that runs |
|------|----------------|
| `(thread-first v (default 0))` | `(default 'v 0)` |
| `(thread-last v (or ()))` | `(or () 'v)` |

```lisp
(thread-first () (default 0) (+ 1))                ; 1
(thread-first '(unbound-name) (default 0) (car))   ; unbound-name, no lookup
```

When a macro or operator evaluates the datum, it gets the value itself. The
fallback of `default` runs only when the value is nil. A macro that reads its
argument as syntax sees a quoted datum, not the expression that made the
value. Nil stays nil. A symbol or non-empty list that is not quoted, such as
an element taken from a list, is quoted for the step. If the step returns that value, the value is
quoted data.

```lisp
(defun add1 (x) (+ x 1))
(add1 (add1 2))                ; evaluates to 4
(thread-first 2 (add1) (add1)) ; evaluates to 4
```

`thread-first` passes the threaded value as the first argument in the chain of
functions, for example:

```lisp
(defun add1 (x) (+ x 1))
(defun addXY (x y) (+ (* 2 x) y))
(thread-first 10 (add1) (addXY 2)) ; evalutes to 24
```

`thread-last` passes the threaded value as the last argument in the chain of
functions, for example:

```lisp
(defun add1 (x) (+ x 1))
(defun addXY (x y) (+ (* 2 x) y))
(thread-last 10 (add1) (addXY 2)) ; evalutes to 15
```

## Scope

Unqualified symbol expressions are lexically scoped and resolve to the deepest binding
of that symbol.  Functions naturally create a lexical scope that binds their
argument symbols.  The other way to create a lexical scope is through the use
of `let` and `let*` which take as their first argument a list of bindings
following by expressions which are executed in a nested scope containing those
bindings.

Keywords cannot be local binding names. Package-qualified references such as
`user:x` always look in that package, bypassing lexical scopes. A local
declaration spelled `user:x` is still accepted for compatibility, but does
not shadow the package binding and cannot be read through `user:x`. Writes
follow the same rule: `(set! user:x v)` always rebinds `x` in package `user`,
never a local binding. Use unqualified names for local variables and
parameters:

```lisp
(set 'x 10)
(let ((user:x 99)) user:x)  ; 10: qualified lookup reads the package
(let ((x 99)) x)           ; 99: unqualified lookup reads the local binding
(let ((x 99)) (set! user:x 11) x)  ; 99: the package's x is now 11
```

```lisp
(defun foo (x)
    (+ x 1))        ; x evaluates to the value bound in foo's scope

(let ((x 1))
    (+ x 1))        ; x evaluates to the value bound in the let's scope

(let ((x 1))
    (let ((x 2))
        (+ x 1)))   ; x evaluates to the value bound in the inner let
```

If a function or `let` expression binds a symbol which was already bound in a
higher scope the symbol will be *shadowed* inside the `let` expression.

```lisp
(let ((x 1) (y 2))
    (defun add-y (x)    ; the argument x shadows the value bound by the let
        (+ x y))
    (defun add-x (y)    ; the argument y shadows the value bound by the let
        (+ x y))

(add-y 3)               ; evaluates to 5
(add-x 3)               ; evaluates to 4
```

The scope of a function is created when the function itself is created.  In the
above example the functions `add-y` and `add-x` always use values bound by
their arguments or by the let which contains the function definition

```lisp
(let ((x 10))
    (add-x 3))      ; still evaluates to 4
```

Macros must take care if they directly evaluate an argument that contains a
lambda (outside of quasiquote/unquote) because the resulting function will
inherit the scope of the macro and not the scope of the caller, which is
probably not desired.

## Data Structures

### Lists

The most primitive data structure is a list, a quoted s-expression.

`reverse` accepts a list or vector as its second argument and returns the
type selected by its first argument (`'list` or `'vector`). Strings are not
supported: `(reverse 'list "hello")` reports
`second argument is not a proper sequence: string`.

```lisp
'(1 2 3 4 "hello" ok)
```

Lists can be nested (it is not necessary to quote inner lists).

```lisp
'(1 2 (3 4 ()))
```

An empty list is equivalent to nil.

```lisp
(assert (nil? '()))
```

### Arrays

Arrays are references to continuous memory ranges.  The most common kind of
array is a vector -- a one dimensional array.  Zero dimensional arrays are a
reference to a single value.

```lisp
(vector 1 2 3)
```

Generally, functions in the standard library allow the programmer to specify
whether the output should be a vector or a list.

```lisp
(defun double (x) (* 2 x)
(map 'vector double '(1 2 3))      ; evaluates to (vector 2 4 6)
(map 'list double (vector 1 2 3))  ; evaluates to '(2 4 6)
```

The Go `lisp.Array` constructor also supports other shapes. Every dimension
must be a nonnegative integer. A shape containing a zero dimension has no
elements, even when multiplying its other dimensions would overflow. All
dimensions are validated, so a zero does not make a negative dimension valid.
For a nonempty shape, both the element count and the pointer backing's byte
count must fit the host integer range; otherwise construction returns an
ordinary error. This representability check does not guarantee that an
arbitrarily large array fits in available memory.

A shape with no dimensions is different: it holds exactly one scalar.
`(aref scalar-array)` returns that scalar itself, preserving its identity.
For other shapes, `aref` requires one in-range index per dimension and uses
row-major order.

`make-sequence` constructs an increasing list with an exclusive stop:
`(make-sequence 1 6 2)` returns `'(1 3 5)`. The step must be positive.
Integer addition that would overflow completes the sequence when the stop
is an integer. With a floating stop beyond the integer range, the successor
is promoted to floating point before addition; earlier integer elements
remain integers. Comparisons involving floats use the usual floating-point
promotion and rounding. If a step cannot advance to a greater value below
the stop (for example, adding `1.0` to `1e20`), construction returns an
ordinary error instead of repeating the same value until a limit is reached.

### Sharing, copying and mutation

Lists and arrays are *references*.  Binding one to a second name does not copy
it, and neither does taking a sub-sequence: `slice`, `cdr` and `rest` return
**views** that share their elements with the source, much as slices of a Go
array do.

The library divides cleanly into functions that mutate and functions that do
not, and the mutating ones are spelled with a trailing `!`:

| Non-mutating (returns a new value) | Mutating (changes its argument) |
| ---------------------------------- | ------------------------------- |
| `append`, `append-bytes`           | `append!`, `append-bytes!`      |
| `assoc`, `dissoc`                  | `assoc!`, `dissoc!`             |
| `concat`, `insert-index`, `reverse`, `map`, `select` | `stable-sort` |

`stable-sort` is the exception to the naming rule: it has no `!` but it sorts
in place and returns the sequence it sorted.

`append` allocates independent top-level storage even when no values are
added. `append-bytes` likewise copies when its added byte sequence is empty.
For lists and vectors this is a shallow copy: nested lists, maps, and other
mutable values remain shared. Use `copy` when those must be independent too.

```lisp
(let* ((source (vector 20 10))
       (snapshot (append 'vector source)))
  (stable-sort < snapshot)
  source)  ; (vector 20 10)
```

Two rules follow, and together they cover essentially every surprise in this
area:

1. **Appending to a view never disturbs its source.**  A view cannot grow into
   the memory behind it; `append` and `append!` allocate instead.

   ```lisp
   (set 'v (vector 10 20 30 40))
   (append! (slice 'vector v 0 2) 999)
   v  ; still (vector 10 20 30 40)
   ```

2. **Mutating a view's own elements *is* visible through its source**, because
   those are the same elements.

   ```lisp
   (set 'v (vector 5 4 3 2 1))
   (stable-sort < (slice 'vector v 0 3))
   v  ; (vector 3 4 5 2 1) -- the source was sorted too
   ```

When you need a value nothing else can write through, copy it: `copy` takes
a deep copy with fresh backing at every level, and `concat` takes a one-level
copy of a single sequence.

```lisp
(set 'snapshot (concat 'vector (slice 'vector v 0 3)))
(set 'mine (copy some-nested-structure))
```

This matters most for **quoted literals**.  A literal is part of the program
text, not a fresh value made on each evaluation, so writing through one would
edit the program itself — permanently, for every later evaluation.  The
runtime refuses the write instead: `stable-sort` on a quoted literal (or on a
view sharing its storage), and the `(slice 'vector ...)` and
`(append 'vector ...)` forms that would wrap or write a literal's backing
array, raise the **`modify-literal-error`** condition:

```lisp
(stable-sort < '(3 1 2))
; error: cannot modify a program literal; take a (copy ...) first
```

It is an ordinary condition — `handler-bind` can name it, and
`ignore-errors` swallows it:

```lisp
(handler-bind ((modify-literal-error (lambda (c &rest args) 'refused)))
    (stable-sort < '(3 1 2)))  ; evaluates to 'refused
```

The remedy is the one the message names — take ownership with `copy` (or
build the value with `(list ...)` instead of quoting it) whenever
literal-derived data is going to be mutated:

```lisp
(stable-sort < (copy '(3 1 2)))          ; '(1 2 3)
(slice 'vector (copy '(1 2 3)) 0 2)      ; (vector 1 2)
(append 'vector (copy '(1 2 3)) 4)       ; (vector 1 2 3 4)
```

The empty list is the deliberate exception: functions like `cdr`, `rest` and
`keys` return the shared empty list, so the guarded functions accept an
empty literal-derived input — there is nothing in it to modify — and hand
back fresh storage.  `(stable-sort < (rest xs))` therefore behaves the same
however short `xs` is.

#### What `copy` does not do

**It does not copy functions, so it does not copy an object's methods.** A
lambda captures *bindings*, not values, so a lambda carried into the copy keeps
reading and writing the containers its defining scope holds. Copying a
map-of-lambdas "object" produces a copy whose methods operate on the original:

```lisp
(defun make-obj ()
  (let ([state (vector 0)])
    (sorted-map "bump"  (lambda () (append! state 1))
                "state" state)))

(set 'm (make-obj))
(set 'c (copy m))
((get c "bump"))        ; the COPY's method...
(get c "state")         ; => (vector 0)    ...did not touch the copy
(get m "state")         ; => (vector 0 1)  ...it mutated the original
```

To get an independent object, call its constructor again (`(make-obj)`); there
is no primitive that copies a captured environment.

**It does not preserve backing-array sharing.** The alias between a list and
its `cdr`, `rest` or `(slice 'list ...)` view does not survive a copy; the two
land on separate backing arrays:

```lisp
(set 'l2 (list 9 3 1 2))
(set 'c (copy (list l2 (cdr l2))))
(stable-sort < (nth c 1)) ; => '(1 2 3)     in the copy they are independent
(nth c 0)                 ; => '(9 3 1 2)   the head does NOT see it
```

That is the safe direction, but code must not rely on such an alias surviving
`copy`.

There is deliberately no `sealed?` predicate to pair with `copy`. Whether a
value came from program text is not the same question as whether you own it:
an unsealed value can still be aliased by another binding, a container, or a
closure. Code that intends to mutate data it did not construct takes a `copy`
unconditionally.

#### The predicate must be pure

`stable-sort` and `insert-sorted` call their predicate an unspecified number
of times, in an unspecified order, and hand it the list's **own** elements —
not copies.  A side effect inside a comparator therefore has no defined
schedule, and writing through an element it was handed writes through to the
list being sorted, while it is being sorted.

`all?`, `any?`, `stable-sort`, and `insert-sorted` pass elements directly to
their callbacks as **data**. They do not evaluate a list element as a call or
look up a symbol element as a variable. Key functions receive the original
elements too, and their results are passed directly to the comparator.
`search-sorted` hands its predicate each probed index the same way.  These
callbacks must be ordinary functions; macros and special operators such as
`quote` are rejected, even when the input sequence is empty.

```lisp
(all? list? '((1) (2)))       ; true
(any? symbol? '(alice bob))  ; true, without looking up alice or bob
(stable-sort < (copy '((2) (1))) first)  ; '((1) (2))
```

This is shallow reference passing: a callback can still mutate a mutable
element it receives. Executing element data requires an explicit `eval` in
the program.

If a predicate or key function signals an error, `stable-sort`, `insert-sorted`
and `search-sorted` propagate that first error without invoking another
callback. This stops further evaluation; it does not undo changes already
made by a callback or by an in-place sort. Because `stable-sort` sorts a
mutable sequence in place, a predicate error leaves that sequence in an
unspecified order — neither the original order nor a sorted one — and the
first error is what propagates; sort a `copy` if the input must survive a
failing predicate intact.

```lisp
;; BAD -- runs an unknown number of times, in an unknown order
(stable-sort
  (lambda (a b) (assoc! a 'visited true) (< (get a 'n) (get b 'n)))
  records)

;; GOOD -- compares, and does nothing else
(stable-sort (lambda (a b) (< (get a 'n) (get b 'n))) records)
```

The `comparator-mutation` lint check reports a mutating call anywhere inside a
comparator, whatever that call writes to:

```
$ elps lint sort.lisp
error: stable-sort predicate mutates state: assoc! is called inside a comparator (comparator-mutation)
```

The higher-order functions carry a milder version of the same hazard: a `map`,
`foldl`, `foldr`, `select`, `reject`, `all?` or `any?` callback that writes
through the sequence it is walking — or through an element that sequence handed
it — is traversing a value that changes underneath it.  The
`iteration-mutation` check reports that shape, leaving a fold's own accumulator
alone, since threading it is the point of the fold.  `set!` is not a write of
this kind and is not reported: it rebinds a name rather than the value the name
held, so the traversal goes on walking exactly the sequence it was handed.

```lisp
(map 'list (lambda (x) (append! xs x)) xs)
; lint: append! mutates xs while map iterates over it
(foldl (lambda (acc x) (assoc! acc x 1)) (sorted-map) xs)  ; fine
```

### Sorted Maps

A sorted map is a mapping between keys and values which ensures that key
traversal is always done in sorted, increasing order.  Sorted maps can contain
integer, string and symbol keys (including keywords); other types, such as
floats, produce an "unhashable type" error. Looking up values by a string or
symbol key can be done with either a string or a symbol, regardless which type
was used to insert/set the value originally.

```lisp
(let ((m (sorted-map 'alice 0 'bob 1 'carol 2)))
    (get m "carol"))    ; evaluates to 2
```

Maps are mutable values and can be updated with the `assoc!` function to
add/update a key-value pair to the map.

```lisp
(let ((m (sorted-map 'alice 0 'bob 1)))
    (assoc! m 'carol 2)
    (get m 'carol))     ; evaluates to 2
```

Analogously, the `dissoc!` function can be used to remove a key (and its
associated value) from the map.

```lisp
(let ((m (sorted-map 'alice 0 'bob 1)))
    (dissoc! m 'alice)
    (dissoc! m 'gary)   ; no-op
    m)      ; evaluates to (sorted-map 'bob 1)
```

There are also non-mutating versions of these functions, `assoc` and `dissoc`,
which merely return new sorted-map objects without modifying their arguments.

```lisp
(let* ((m0 (sorted-map 'alice 0 'bob 1))
       (m1 (dissoc m0 'alice))      ; does not change m0
       (m2 (assoc m1 'carol 2)))    ; does not change m1
    m2)      ; evaluates to (sorted-map 'bob 1 'carol 2)
```

It is a peculiarity of elps that `assoc` on `()` will return a new sorted-map
with the corresponding key and value set.
Similarly, `get` on `()` will return `()`, and `(get-default () "k" 42)`
returns `42`. `get-default` evaluates its default expression only when the
map is nil or the key is absent; a present key whose value is `()` still
returns `()`.

`get-default` is a special operator, not a function or a macro. It evaluates
the map expression, then the key expression, once each. The default
expression is in tail position. `macroexpand` leaves a `get-default` form
unchanged, and passing `get-default` to `funcall` or `map` is an error, as it
was when `get-default` was a macro. A lookup that `key?` refuses (a value
that is not a map, or a key of a type a map cannot hold) raises the error of
`key?`.

A map remembers whether a key was written as a symbol or a string:
**last write wins** for both the value and the spelling returned by `keys`
and printing. This applies to repeated constructor keys and to `assoc` and
`assoc!`. That spelling is presentation only: it is not part of the key's
identity. `get`, `key?`, `get-default`, `assoc`/`assoc!` and `dissoc`/`dissoc!`
all treat `'alice` and `"alice"` as the same key, and `equal?` follows the
same rule. JSON-decoded maps accept the same keys but always retain, print,
and dump string keys, including after symbol writes with `assoc!`.

```lisp
(equal? (sorted-map 'alice 0) (sorted-map "alice" 0))  ; evaluates to true
(keys (sorted-map 'alice 0))                           ; evaluates to '('alice)
(keys (sorted-map "alice" 0))                          ; evaluates to '("alice")
(keys (assoc (sorted-map 'alice 0) "alice" 1))          ; evaluates to '("alice")
(keys (assoc (sorted-map "alice" 0) 'alice 1))          ; evaluates to '('alice)
```

#### Integer keys

An integer key is its own key: the integer `1` is **not** the same key as the
string `"1"` (or a symbol spelled `1`), and nothing is converted between them.
Floats are not accepted as keys.

Every integer key sorts before every string and symbol key, in numeric order;
the string and symbol keys then follow in their usual order. `keys`, printing,
`json:dump` and every other traversal use this order.

```lisp
(sorted-map "b" 1 10 2 -3 3 'a 4)     ; evaluates to (sorted-map -3 3 10 2 'a 4 "b" 1)
(get (sorted-map 1 "int") "1")        ; evaluates to ()
(get (sorted-map "1" "str") 1)        ; evaluates to ()
(keys (sorted-map "1" "str" 1 "int")) ; evaluates to '(1 "1")
(json:dump-string (sorted-map 10 "a" 2 "b" "c" 3))
                                      ; evaluates to "{\"2\":\"b\",\"10\":\"a\",\"c\":3}"
```

`json:dump` writes an integer key as its decimal string. A map in which an
integer key and a string or symbol key would produce the same JSON member name,
such as `(sorted-map 1 "int" "1" "str")`, cannot be dumped and signals an error
rather than writing a duplicate member. JSON object keys are always strings, so
`json:load` never produces an integer key. A map decoded by `json:load` keeps
its string-only key policy for in-place `assoc!`; `copy` and `assoc` return an
ordinary sorted map, which accepts integer keys. A read of a decoded map with
an integer key (`get`, `key?`, `get-default`) reports the key absent, and
`dissoc!` with an integer key does nothing, as on an ordinary sorted map that
lacks the key.

```lisp
(equal? (sorted-map 1 0) (sorted-map "1" 0))           ; evaluates to false
```

### Paths through nested data (`elpspath`)

The `elpspath` package reads and updates nested sorted maps, lists and vectors.
Each path step is an argument: a string selects a map key, an integer selects
an element, `'*` visits every element, and `'(range from to)` selects a slice
with an exclusive end. Omit `to` to select through the end. Negative indexes
count backward from the end (`-1` is the last element). Because an integer step
always indexes a sequence, a path cannot select a map entry that has an int
key; read such an entry with `get`.

```lisp
(set 'order (sorted-map "lines" (vector "a" "b") "id" 7))
(elpspath:? order "lines" -1)          ; evaluates to "b"
(elpspath:?set order "lines" 0 "c")    ; new order with lines = (vector "c" "b")
(elpspath:?del order "lines" 0)        ; new order with lines = (vector "b")
(elpspath:?nil order "lines" 0)        ; new order with lines = (vector () "b")
(elpspath:? order "lines")             ; still (vector "a" "b")
```

`?del` removes a map key or a sequence element; `?nil` keeps the key or position
and replaces its value with `()`. `?set` takes its replacement as the last
argument. Without path steps, `?` returns the document, `?set` returns the
replacement, and `?del` and `?nil` return `()`.

The three copying writes rebuild the document's maps, lists and vectors,
including those inside tagged values and quote wrappers.
Their `!` counterparts update in place and return the original document.
In-place edits of list elements are refused to protect shared program
literals; use the copying form or a vector. `?` reads without copying, so its
results can share storage with the document. A range replacement for `?set`
or `?set!` must be a list or vector; its elements are spliced into the range.

A path that ends in `'*` writes each element of the sequence it reaches. `?set`
and `?set!` store the replacement in each element. `?del`, `?nil` and their `!`
forms store `()` in each element and keep the length. The `!` forms need a
vector there: a list is refused, like any other in-place list edit.

```lisp
(set 'v (vector 1 2 3))
(elpspath:?set v '* 0)                 ; evaluates to (vector 0 0 0)
(elpspath:?nil! v '*)                  ; v is now (vector () () ())
(elpspath:?set! (list 1 2 3) '* 0)     ; error: in-place path operations require an array or sorted-map; got list
```

An out-of-range **integer index** is a no-op for writes: copying forms return
an unchanged copy and mutating forms leave the original unchanged (the list
mutation restriction still applies). No enclosing container is removed.
Reads return `()` for a missing key or out-of-range index. Slice endpoints
must be in bounds; an invalid range raises an error.

For quoted lists, `?set`, `?del` and `?nil` preserve quoting on an
out-of-range integer no-op but return an unquoted list after an in-range
integer edit; this existing asymmetry also applies to lists nested in a
document.

```lisp
(elpspath:?set '(1 2 3) 0 9)           ; evaluates to (9 2 3)
(elpspath:?set '(1 2 3) 99 9)          ; evaluates to '(1 2 3)
(elpspath:?set order "lines" 5 "c")    ; unchanged copy of order
(elpspath:?del order "lines" -99)      ; unchanged copy of order
(elpspath:?nil order "lines" 99)       ; unchanged copy of order
(elpspath:? order "lines" 5)           ; evaluates to ()
```

A later step into that `()` raises an error with `?`. `??` is the nil-safe
read: it is `?`, but a step into `()` returns `()`. A step into a leaf of the
wrong type still raises an error, so `??` does not hide a fault in the data
or the path.

```lisp
(elpspath:? order "missing" 0)         ; error: first argument is nil
(elpspath:?? order "missing" 0)        ; evaluates to ()
(elpspath:?? order "id" 0)             ; error: cannot index into int at path id
(or (elpspath:?? order "missing" 0) "default")  ; evaluates to "default"
```

Keywords, other symbols, bytes, functions and native values are opaque
leaves. Reading a leaf or an unrelated field succeeds regardless of the
leaf's type. A further step into a leaf raises an error naming its type and
location. Tagged values and quote wrappers also refuse indexing, but copying
writes rebuild their wrapped values recursively, including any containers.

```lisp
(set 'job (sorted-map "status" ':pending "id" 7))
(elpspath:? job "status")              ; evaluates to :pending
(elpspath:? job "id")                  ; evaluates to 7
(elpspath:?set job "status" ':done)    ; new job with status = :done
(elpspath:? job "status" "name")       ; error: cannot index into symbol at path status
```

Opaque leaves are shared by reference even in copying writes. For example,
changing a shared bytes buffer outside `elpspath` affects both documents.
Functions remain opaque: their bodies and captured environments are shared
and are not walked for copying or cycle checks. The replacement supplied to
`?set` or `?set!` is also stored by reference.

The copying writes (`?set`, `?del`, `?nil`) check for cyclic containers and
arrays with other than one dimension throughout the document, including
containers outside the path and inside tagged values or quote wrappers,
because they copy all of them. Replacement values pass the same check.
Reads (`elpspath:?`) with a path and the mutating writes (`?set!`, `?del!`,
`?nil!`) do not: they visit only the containers on the path and never walk
into the value they return, so their cost follows the path, not the
document. Under iterators the cost follows the elements visited, which a
cyclic or shared value makes exponential in the number of iterators; that
work is charged in evaluation steps. A fault off the path does not affect them. Stepping into one still
fails: indexing an array with other than one dimension, or stepping into a
tagged value or quote wrapper, raises an error. A read or a mutating write
whose path runs through a cyclic value acts on what it finds there. The new
value of `?set!` is still checked in full. Opaque leaf internals are not
walked.

A read with no path, `(elpspath:? v)`, still checks the whole document, since
there is no path to scope it to and embedders have used it as a write gate.
New embedder code should call `libelpspath.ValidateDocument` for that check
instead. Under nested iterators (`'* '*`), an element the inner iterator
cannot step into contributes `()` at its position, as under a single `'*`.

An iterator keeps its per-element error handling: a failed read contributes
`()` and a failed write leaves that element unchanged.

An iterator does its work inside one call, so one call can visit far more
elements than the program built: a vector holding the same vector twice,
nested 30 deep, has 2^30 paths through it, and 30 `'*` steps visit every one
of them. Iterators therefore count their work -- one unit per element they
visit and per path step they take below it, plus the containers they copy or
shift. Past about a million units in
one call (2^20), each further unit is charged as one evaluation step, so a
`WithMaxSteps` or step budget stops the call with the usual
`step-limit-exceeded` or `step-budget-exceeded` condition. The call also
checks the evaluation's deadline as it goes, and stops with
`context-cancelled` once it has passed. Neither stop is an element failure:
it ends the whole call, and a mutating form keeps the changes it already
made. A call below the allowance -- every ordinary query -- costs exactly the
steps it always did.

See `elps doc elpspath` for the package reference
and `parse-path`, which converts a jq-style selector string to path arguments.

### User-Defined Types

Programs can define new types with the `deftype` macro and instantiate types
with the `new` function.  New types have their names bound within the current
package.  User-defined types are represented as a "tagged-value" which
associates the type symbol with user data which can be any value.

```lisp
(deftype rect (height width)
    (sorted-map :height height
                :width width))
(set 'r (new rect 100 50))
(type r)           ; evaluates to 'user:rect
(type? rect r)     ; evaluates to true
(sorted-map? r)    ; evaluates to false
(tagged-value? r)  ; evaluates to true
(user-data r)      ; evaluates to (sorted-map :height 100 :width 50)
```

When `type?` is given a symbol rather than the descriptor, a user-defined type
must be named with its package qualifier; an unqualified symbol only matches
built-in types:

```lisp
(type? 'user:rect r)  ; true
(type? 'rect r)       ; false -- user types must be package-qualified
```

The core language only provides low-level functionality for defining and
working with custom types.  For the time being it is left it up to the
application to create more powerful abstractions over typed data.

A type descriptor is tagged `lisp:typedef` and contains a two-element list:
a symbol naming the type and an ordinary constructor function. Macros and
special operators cannot serve as constructors. The tag alone does not make
arbitrary user data a valid descriptor. Both `new` and `type?` validate the
descriptor before using it; malformed descriptors raise an ordinary error,
and `new` does not invoke their constructors. Validation happens on each use
because descriptor data can be changed through `user-data`.

### JSON null

`json:null` is an output-only serialization sentinel. `json:dump-string`,
`json:dump-bytes`, and `json:dump-message` encode both `json:null` and `()` as
JSON `null`, at the top level or as a value in a map, list, or vector,
including nested containers.

```lisp
(json:dump-string json:null)                       ; => "null"
(json:dump-string (sorted-map "k" json:null))      ; => "{\"k\":null}"
(json:dump-string (list json:null ()))             ; => "[null,null]"
(json:load-string "null")                         ; => ()
(json:load-string (json:dump-string json:null))    ; => ()
```

All three load functions (`json:load-string`, `json:load-bytes`, and
`json:load-message`) decode JSON `null` as `()`, including inside containers;
they never produce the `json:null` symbol. A dump/load round trip therefore
does not preserve the distinction between the sentinel and `()`. The Lisp
string `"json:null"` still encodes as a JSON string; use that string explicitly
if you need the text instead of JSON `null`.

### JSON dump limits and native values

`json:dump-string`, `json:dump-bytes` and `json:dump-message` charge one step
per whole KiB of output while they write it. So a step budget stops a large
dump partway with `step-budget-exceeded`. The output also stops at
`Runtime.MaxAlloc` with `allocation size exceeds maximum (N)`.

The dump writes a native Go value as Go's `encoding/json` v1 engine writes
it. It walks the native twice. The first walk measures it and refuses a
native it cannot write, with the error `unable to encode native value: ` and
one of the reasons below. It stops at the first problem it meets, and
nothing in the native is marshalled.

| Native | Reason |
|--------|--------|
| A channel, function or complex number, or a map whose keys are not strings, integers or `encoding.TextMarshaler` values. Float and bool keys are refused, in an empty or nil map too | `unsupported type T` |
| A NaN or infinite float | `unsupported number NaN` |
| A value that contains itself, through a pointer, map or slice | `value of type T contains itself` |
| JSON output nested more than 10,000 levels, the limit of the load functions | `JSON nests more than 10000 levels deep` |
| More than 50,000 levels, counting each pointer and interface | `value nests more than 50000 levels deep` |
| A `json.Number` that is not a JSON number. An empty one writes `0` | `invalid json.Number "1x"` |
| A `time.Time` with no RFC 3339 form | `time.Time has year 10000, outside of 0 to 9999`, or `time.Time has a zone 86400 seconds from UTC, which is 24 hours or more` |
| A map key whose `MarshalText` fails | `map key MarshalText failed: ` and the method's error |
| A string that is not valid UTF-8, also in a struct field | `a string is not valid UTF-8` |
| A map key that is not valid UTF-8, also one a key's `MarshalText` returns | `a map key is not valid UTF-8` |
| A struct with a `json` tag that has a `format:` option. The struct types it embeds count too | `struct field T.F has a json tag with a format option` |
| A struct with a `json` tag name that has a character other than a letter, a digit, a space or one of ``!#$%&()*+-./:;<=>?@[]^_{|}~`` | `struct field T.F has the json tag name "a'b", which encoding/json does not accept` |

The walk also refuses a native whose output cannot fit in what `MaxAlloc`
leaves. That error is the allocation error above.

The first walk calls no `MarshalJSON` method and no `MarshalText` method of
a value. A `math/big` number whose decimal form cannot fit is refused before
it is converted. The second walk then writes the native, once per dump,
however many times the value refers to it. It calls each marshal method of a
value once. It quotes the text of a `MarshalText` method itself, and gives a
`MarshalJSON` value to encoding/json, which checks and compacts its JSON.
Three errors come after the first walk, with the same prefix:

| Problem | Reason |
|---------|--------|
| A `MarshalJSON` or `MarshalText` method returns an error | `a marshal method failed: ` and the method's error |
| A `MarshalJSON` method returns bytes that are not valid JSON, or JSON that nests past 10,000 levels where it sits. A `json.RawMessage` that is not valid JSON is this case | `a marshal method returned JSON that is not valid or nests more than 10000 levels deep` |
| A number in the output does not fit a float, and `:string-numbers` is off | `json: cannot unmarshal number 1e400 into Go value of type float64` |

When a native has both a problem the walk sees and a failing marshal method,
the dump reports the walk's problem, wherever the two sit in the value.

The walk refuses invalid UTF-8 and the two kinds of tag because Go 1.27's
two JSON engines write them differently: v2, the default, and v1, with
`GOEXPERIMENT=nojsonv2`. For a bad byte the v1 engine writes the escape
`\ufffd` and the v2 engine a raw U+FFFD. The v1 engine ignores a `format:`
option and uses the Go field name in place of a tag name it does not accept;
the v2 engine refuses the first and uses the second. A `[]byte` is written
as base64, so its bytes need not be UTF-8.

The bytes libjson writes for lisp values are the same on both engines. A
lisp string with invalid UTF-8 writes each bad byte as the escape `\ufffd`.
A `MarshalText` method of a value that returns invalid UTF-8 writes the same
escape, because the dump quotes the text itself (luthersystems/elps#950).
The v2 engine alone would write a raw U+FFFD, which a valid text can hold
too. The results in the tables above are the same on both engines too
(luthersystems/elps#928). No result of a dump depends on the engine the
program is built with.

The load functions do not depend on the engine: not the values they decode,
and not their errors. A number that does not fit a float gives
`json: cannot unmarshal number 1e400 into Go value of type float64`, wherever
it sits.

A document that is not JSON raises `json:syntax-error`. Its message is
`json: invalid JSON at offset N: ` and a reason, where N is the byte offset
of the first fault. The message is the same with `:string-numbers` and
`:exact-integers`.

| Reason | Example, with the offset |
|--------|--------------------------|
| `unexpected end of input` | `{"a":[1,2` at 9, and an empty document at 0 |
| `expected a value` | `[1,]` at 3 |
| `invalid literal` | `trux` at 3 |
| `invalid number` | `[1.x]` at 3 |
| `control character in string` | a raw newline in a string |
| `invalid escape in string` | `"\x"` at 2 |
| `expected a string key` | `{"a":1,}` at 7 |
| `expected ':' after the key` | `{"a" 1}` at 5 |
| `expected ',' or '}' in object` | `{"a":1 "b":2}` at 7 |
| `expected ',' or ']' in array` | `[1 2]` at 3 |
| `unexpected data after the top-level value` | `1 2` at 2 |
| `nests more than 10000 levels deep` | at the bracket that opens level 10,001 |

### JSON object keys

JSON objects decode to sorted maps, including nested objects. Their keys
are stored as strings. Reads (`get`, `key?`, `get-default`) and mutations
(`assoc!`, `dissoc!`) also accept symbols by their full name. These decoded
maps always return string keys from `keys` and print/dump keys as strings,
even after a symbol write. `copy` and non-mutating `assoc`/`dissoc` produce
ordinary sorted maps with the usual last-write-wins spelling rule.

Keywords keep their leading colon: `:height` names the key `":height"`,
not `"height"`. For example, `(json:dump-string (sorted-map :height 1))`
produces the JSON text `{":height":1}`. Loading it back yields the string
key `":height"`, also accessible with `:height`; it does not recover a
keyword key spelling. Use string keys for JSON interchange to make the
intended property names explicit.

### JSON numbers and integer precision

**By default `json:load-string`, `json:load-bytes` and `json:load-message`
decode every JSON number as a float, and silently round any integer larger
than 2^53.**  This is the single sharpest edge in the standard library, so it
gets a section of its own.

A float carries 53 bits of integer precision.  Above that the nearest
representable float is not the integer in the document, and the difference is
not reported anywhere:

```lisp
elps> (json:dump-string (json:load-string "9007199254740993"))
"9007199254740992"
elps> (json:dump-string (json:load-string "9223372036854775807"))
"9223372036854776000"
```

The first has drifted by 1.  The second — an int64 maximum, the shape of a
great many machine-generated identifiers — has drifted by 193, and is no
longer even an int64.

What makes this a footgun rather than a rounding error is that **nothing
signals**.  The corrupted value still compares `=` to the integer it was
supposed to be, so a program can read a corrupted identifier, check it against
the value it expected, match, and carry on:

```lisp
elps> (= 9007199254740993 (json:load-string "9007199254740993"))
true
elps> (= (json:load-string "9007199254740993") (json:load-string "9007199254740992"))
true
```

Two *different* documents are indistinguishable once loaded.  The only thing
that gives it away is the type, and only if you go looking:

```lisp
elps> (type (json:load-string "1"))
'float
```

#### Opting in with `:exact-integers`

Every `json:load*` function takes an `:exact-integers` keyword.  With it, a
JSON number **written as an integer** — no `.`, no exponent — decodes to a
lisp int holding its exact value:

```lisp
elps> (json:dump-string (json:load-string "9007199254740993" :exact-integers true))
"9007199254740993"
elps> (json:dump-string (json:load-string "9223372036854775807" :exact-integers true))
"9223372036854775807"
elps> (= (json:load-string "9007199254740993" :exact-integers true)
         (json:load-string "9007199254740992" :exact-integers true))
false
elps> (json:dump-string
        (json:load-string "{\"id\": 9007199254740993}" :exact-integers true))
"{\"id\":9007199254740993}"
```

The rule is **syntactic**: it looks at how the number is written, never at the
value it denotes.  That is deliberate.  A rule that depends only on the bytes
of a document gives every reader of those bytes the same answer, without
depending on shared floating-point behaviour — which is the property that
matters where this package decodes replicated state.

#### It changes more than the large numbers

`:exact-integers` is not a fix that applies only to the values that were
broken.  *Every* integer-shaped number in the document becomes an int, down to
`3`:

```lisp
elps> (type (get (json:load-string "{\"count\": 3}") "count"))
'float
elps> (type (get (json:load-string "{\"count\": 3}" :exact-integers true) "count"))
'int
```

So `(type x)`, `int?`, `float?`, `to-string` and anything that requires an
integer all change with it:

```lisp
elps> (int? (json:load-string "3" :exact-integers true))
true
elps> (float? (json:load-string "3" :exact-integers true))
false
elps> (to-string (json:load-string "9007199254740993"))
"9.007199254740992e+15"
elps> (to-string (json:load-string "9007199254740993" :exact-integers true))
"9007199254740993"
```

Some of that is code that starts working.  `nth` rejects a float index, so an
index read out of a JSON document is unusable today and usable under the
option:

```lisp
elps> (nth (vector "a" "b" "c") (json:load-string "1"))
error: lisp:nth: second argument is not an integer: float
elps> (nth (vector "a" "b" "c") (json:load-string "1" :exact-integers true))
"b"
```

Some of it is code that starts failing, which is the point of the next
section.

#### Oversized literals fail loudly

Under the option an integer literal too large for a lisp int is an error —
the catchable condition `json:integer-range-error` — instead of a rounded
float.  A document that loaded before can now fail:

```lisp
elps> (json:dump-string (json:load-string "9223372036854775808"))
"9223372036854776000"
elps> (json:load-string "9223372036854775808" :exact-integers true)
error: json:integer-range-error: json:load-string: json integer does not fit in a lisp int: 9223372036854775808
```

That is deliberate: a value elps cannot hold should say so rather than become
a different value.  Handle it like any other condition:

```lisp
elps> (handler-bind ([json:integer-range-error (lambda (c &rest args) (list c args))])
        (json:load-string "{\"id\": 9223372036854775808}" :exact-integers true))
'('json:integer-range-error '("json integer does not fit in a lisp int: 9223372036854775808"))
```

Malformed input is still catchable as `json:syntax-error` under the option, so
an existing `handler-bind` does not quietly stop firing.  The same holds under
`:string-numbers` and `json:use-string-numbers`.

#### Numbers with a fraction or an exponent are unchanged

The syntactic rule means anything written with a `.` or an `e` is untouched
and still decodes as a float, exactly as it does by default:

```lisp
elps> (type (json:load-string "1.5" :exact-integers true))
'float
elps> (type (json:load-string "1.0" :exact-integers true))
'float
elps> (type (json:load-string "1e2" :exact-integers true))
'float
elps> (json:dump-string (json:load-string "-0" :exact-integers true))
"-0"
```

`-0` is excluded on purpose so that it keeps re-serializing as `-0` rather
than as `0`.

#### Two edges worth knowing

**Exponent form normalizes on a dump.**  Because the rule is syntactic and
`json:dump` renders float text in its own normal form, a number written as
`100e7` loads as a float, dumps as plain digits, and a *re-read* of that
output makes it an int:

```lisp
elps> (type (json:load-string "100e7" :exact-integers true))
'float
elps> (json:dump-string (json:load-string "100e7" :exact-integers true))
"1000000000"
elps> (type (json:load-string "1000000000" :exact-integers true))
'int
```

The value is correct at every step and stable from the second read onwards;
what changed is the document, not the value, and every node reading the same
bytes still agrees.  Machine-generated JSON does not hit this — Go,
JavaScript and Python all render `1e9` as plain digits — so it is a footgun
for hand-written JSON in an application, not a data-loss risk.

**An oversized literal is accepted when it is already canonical float text.**
This is the one exception to the range error above:

```lisp
elps> (type (json:load-string "10000000000000000000" :exact-integers true))
'float
elps> (json:dump-string (json:load-string "10000000000000000000" :exact-integers true))
"10000000000000000000"
elps> (json:dump-string 1e19)
"10000000000000000000"
```

elps renders every float between 2^63 and 1e21 as plain digits, so without
this exception a program holding an ordinary float of `1e19` could dump its
state and then be unable to read it back.  Nothing is discarded, so nothing is
hidden.  A literal that is *not* canonical float text still fails loudly —
`9223372036854775808` is rejected, as shown above.

#### `:string-numbers` still wins

When both keywords are given, `:string-numbers` takes precedence, so a caller
already using it sees no change at all:

```lisp
elps> (type (json:load-string "9007199254740993" :string-numbers true :exact-integers true))
'string
elps> (json:load-string "9007199254740993" :string-numbers true :exact-integers true)
"9007199254740993"
```

#### Why it is opt-in

Turning this on by default would change `(type x)` for every integer in every
document at once.  Two nodes running different elps versions would then
disagree about what the same bytes *mean* — one seeing `'float` where the
other sees `'int` — which is exactly the kind of divergence a replicated
system cannot absorb.  A per-call-site keyword lets a program migrate one call
at a time and observe each change; `json:use-exact-integers` flips the default
for a whole process once that migration is done.

**Practical advice.**  If a document can carry a number above 2^53 — an
account number, a nanosecond timestamp, a snowflake id — either turn
`:exact-integers` on at that call site, or carry the value as a JSON *string*
and convert it explicitly:

```lisp
elps> (to-int (get (json:load-string "{\"id\": \"9007199254740993\"}") "id"))
9007199254740993
```

### Typed JSON

The output is plain JSON, readable by standard JSON tools such as `jq` and
when retrieved from a database or file system.

`json:canonize` makes a fresh plain JSON image for canonical hashing. It
converts symbols/keywords to strings, lists to vectors, bytes to base64
strings, whole-number floats to ints, and map keys to strings; nil and booleans
keep their plain meaning. For every success `c`, plain dumping `c` and typed
dumping `c` give identical bytes, and those bytes equal the original plain dump
of `v`. Canonize is idempotent. Plain loading with `:exact-integers true` and
typed loading both return exactly `c`, including its numeric types. Default
plain loading returns floats and is outside this exact-type invariant.

For `c = (json:canonize v)`, in explicit numeric JSON mode:

```text
(json:load-string (json:dump-string c) :exact-integers true)
  == c == (json:load-string (json:dump-string c :typed true) :typed true)
(json:dump-string c) == (json:dump-string c :typed true)
(json:dump-string c) == (json:dump-string v)
```

Use `(json:dump-string (json:canonize payload))`, or the shorter
`(json:dump-string payload :canonize true)`.
Hashes, cache keys and state keys should be computed over canonical bytes:
`(json:dump-string (json:canonize v))`. The canonical byte form is frozen:
for a given canonical value, every future elps version produces the same
bytes, on every platform. Changing it is a breaking change. The same freeze
applies to typed bytes from `(json:dump-string v :typed true)`: a given value
always produces the same bytes across versions and platforms, and changing
them is a breaking change. CI pins both forms with cross-platform goldens;
changes or removals need a reviewed `golden` API break override.

Existing hashes and keys keep the same bytes on success. `:typed true` on
any of dump-string, dump-bytes, dump-message or their matching load functions
selects the typed encoder or decoder. Canonical and typed modes ignore
package number defaults. Canonical dumping permits explicit :string-numbers;
typed mode rejects that keyword and permits :exact-integers on loads.

Canonize raises `json:canonize-error` with the offending value and path for
leading `~` strings or keys, invalid UTF-8/surrogates, ints beyond +/-2^53,
NaN/Inf, negative zero,
whole-number floats beyond 2^53 or the platform int range, int map keys,
converted key collisions/order changes, unsupported plain values and opaque
native encodings/numbers. Distinct mixed string/symbol/keyword keys are allowed.
It enforces the shared 1024 depth limit, cycles, allocation and step budgets.
Keys sort by UTF-8 bytes; differences from UTF-16 order are allowed.
The condition is catchable with `handler-bind` and `ignore-errors`; its data
is `(message case path)`, with a keyword case such as `:leading-tilde`.
See [typed-json.md](typed-json.md) for all cases, handlers and adoption rules.

<!-- typedjson:eval -->
```lisp
(json:dump-string (json:canonize '(a :b 1.0 ())))
; => "[\"a\",\":b\",1,null]"
(json:dump-string '(a :b 1.0 ()) :canonize true)
; => "[\"a\",\":b\",1,null]"
(equal? (json:dump-bytes '(a 1.0) :canonize true) (json:dump-bytes (json:canonize '(a 1.0)) :typed true))
; => true
```

Plain JSON (`json:dump-bytes`) loses types: `5` and `5.0` have the same bytes,
`:kw` and `'sym` come back as strings, and a list comes back as a vector.
`(json:dump-bytes v :typed true)` writes JSON that reads back as exactly the
value you wrote with `(json:load-bytes b :typed true)`.

`json:tag`, `json:untag` and `json:canonize` define typed JSON, and the flags
are short forms of their compositions:

| Short form | Composition |
|---|---|
| `(json:dump-bytes v :typed true)` | `(json:dump-bytes (json:tag v) :string-numbers false)` |
| `(json:dump-bytes v :canonize true)` | `(json:dump-bytes (json:canonize v) :string-numbers false)` |
| `(json:load-bytes b :typed true)` | `(json:untag (json:load-bytes b :strict true :exact-integers true :string-numbers false))` |

A short form gives the same result as its composition and rejects the same
inputs, without building the intermediate value. `json:tag` returns a plain
JSON value that spells each type with a tag. `json:untag` restores the types
and rejects unknown or malformed tags. `:strict true` on a load rejects
whitespace, duplicate keys, and non-canonical key order, escapes or number
text. Plain load keeps its current behavior when `:strict` is omitted.

Ordinary values stay ordinary JSON. Sequences are Transit-aligned: vectors
are JSON arrays, nonempty lists use Transit's `"~#list"` tag, and the empty
list / nil is `null`, matching plain `json:dump-string`. Only the cases plain JSON
cannot tell apart get a short tag, a string beginning with `~`:

<!-- typedjson:table elps=1 plain=2 typed=3 -->
| elps value | plain `json:dump-bytes` | `json:dump-bytes` with `:typed true` |
|---|---|---|
| `5` | `5` | `5` |
| `5.0` | `5` | `"~d5"` |
| `"s"` | `"s"` | `"s"` |
| `"<>&"` | `"\u003c\u003e\u0026"` | `"\u003c\u003e\u0026"` |
| `:kw` | `":kw"` | `"~:kw"` |
| `'sym` | `"sym"` | `"~$sym"` |
| `true` | `true` | `true` |
| `'(1 2)` | `[1,2]` | `["~#list",[1,2]]` |
| `(vector 1 2)` | `[1,2]` | `[1,2]` |
| `(vector)` | `[]` | `[]` |
| `()` | `null` | `null` |
| `(to-bytes "hi")` | `"aGk="` | `"~baGk="` |
| `"~x"` | `"~x"` | `"~~x"` |
| `"^x"` | `"^x"` | `"^x"` |
| `` "`x" `` | `` "`x" `` | `` "`x" `` |
| `(/ 0.0 0.0)` | error | `"~zNaN"` |
| `9007199254740993` | `9007199254740993` | `"~n9007199254740993"` |
| `(sorted-map "a" 1)` | `{"a":1}` | `{"a":1}` |
| `(sorted-map 'a 1)` | `{"a":1}` | `{"~$a":1}` |

Only `~` is reserved as the escape marker. String values and string map keys
beginning with `~` get one extra `~`; leading `^` and `` ` `` stay unchanged.
The decoder rejects `~^...` and `` ~`... `` as unknown tags.

Integer values with magnitude > 2^53 use Transit's arbitrary-precision `~n`
tag; values at or below that boundary are JSON numbers. Integer map keys always use Transit's
signed 64-bit `~i` tag. The decoder rejects alternate spellings, including
`~i` values and `~n` map keys, and integers that do not fit the platform's Go
`int`.

A whole record, both ways:

<!-- typedjson:record -->
```lisp
(sorted-map 'id "ord-7" 'amount 125000 'rate 0.0375 'status :pending
            'steps '(:kyc :fund) 'sig (to-bytes "hi") 'meta (sorted-map "source" "web"))
```

Typed (first line) and plain (second line):

```json
{"~$amount":125000,"~$id":"ord-7","~$meta":{"source":"web"},"~$rate":0.0375,"~$sig":"~baGk=","~$status":"~:pending","~$steps":["~#list",["~:kyc","~:fund"]]}
{"amount":125000,"id":"ord-7","meta":{"source":"web"},"rate":0.0375,"sig":"aGk=","status":":pending","steps":[":kyc",":fund"]}
```

Reading it back gives the same value, and nothing but typed JSON is accepted:

<!-- typedjson:eval -->
```lisp
(json:load-string "{\"~$status\":\"~:pending\",\"~$steps\":[\"~#list\",[\"~:kyc\",\"~:fund\"]]}" :typed true)
; => (sorted-map 'status :pending 'steps '(:kyc :fund))
(type (json:load-string "[1,2]" :typed true))
; => 'array
(json:load-string "null" :typed true)
; => ()
(json:load-string (json:dump-string "<>&") :typed true)
; => "<>&"
(float? (json:load-string "\"~d5\"" :typed true))
; => true
(json:load-string "\"^x\"" :typed true)
; => "^x"
(json:load-string "\"`x\"" :typed true)
; => "`x"
(json:load-string "\"~^x\"" :typed true)
; => json:load-string: typed json: offset 5: invalid tagged string
(json:load-string "\"~`x\"" :typed true)
; => json:load-string: typed json: offset 5: invalid tagged string
(json:load-string "[1, 2]" :typed true)
; => json:load-string: typed json: offset 3: invalid value
```

The format is **elps canonical JSON**: shortest round-trip number text,
UTF-8 byte key order and the plain encoder's escape set. Keys sort by UTF-8 bytes after Transit prefixes,
before JSON escaping, matching plain string-key order. Strings use Go JSON
escapes, with `<`, `>`, `&`, U+2028 and U+2029 always written as `\u003c`,
`\u003e`, `\u0026`, `\u2028` and `\u2029`. The decoder requires this exact
escape set and rejects unnecessary escapes. Whole floats use `~d` plus plain
float text: `"~d5"`, `"~d-0"`, and `"~d1e+21"`. Other floats remain JSON numbers.

These rules are chosen for byte compatibility with existing stored JSON and
hashes and cache/state keys built from `json:dump-bytes` and
`json:dump-string` output. It is **not strict RFC 8785**: UTF-8 instead of
UTF-16 order, the five extra Unicode escapes, float type/signed-zero
preservation and Transit tags are deliberate differences. Outside JCS
verifiers will not match when those differences apply.

Typed bytes are frozen and preserve types: `1` and `1.0` encode differently.
For hashing and cache/state keys use `(json:dump-string v :canonize true
:string-numbers false)` and let a canonize error fail the operation; see
[Hashing guidance](typed-json.md#hashing-guidance).
Functions, native values, error values, nested quotes
and values that contain themselves raise an error. See the [typed JSON cheat sheet](typed-json.md)
for every tag and `jq` examples, and
[internals/typed-json.md](internals/typed-json.md) for the exact rules and
limits.

## Packages

Packages allow namespace isolation for components of a code base as its
complexity increases.

### The Default Package

When the ELPS interpreter starts, all code executes in the `user` package.
This is the default package for any file that does not contain an
`(in-package ...)` form.  Files loaded via `load-file` inherit the
caller's current package context at the point of the load call.

### Loading Files (`load-file`)

`(load-file "path.lisp")` loads and evaluates a source file and returns the
value of its last expression. File access follows the host runtime's source
library policy.

With `elps run`, `elps debug`, and `elps repl`, file arguments and `load-file`
calls are confined to `--root-dir` (the working directory by default) through
an open root directory handle. Confinement is enforced at open time, including
when a directory component is replaced by a symlink. Relative symlinks within
the root are allowed. Escaping paths and absolute symlinks (even those pointing
inside the root) produce ordinary, catchable errors. Use a relative symlink
for an internal dependency; move an escaping dependency inside the root or
choose a root that contains it. This depends on filesystem state at runtime,
so static linting cannot establish whether a load will be allowed.

Initial relative file arguments and relative `load-file` calls in `-e`
expressions start at the root directory. Nested loads are relative to the
calling file's resolved directory, including when it was loaded through a
symlink. Absolute paths outside the root and `..` paths escaping it are also
refused.

### Basics

Packages are created/modified using the `in-package`
function, which changes the environment's working package.  Symbols bound using
`set`, `defun`, `defmacro`, etc will be bound in the working package.

`in-package` is an ordinary evaluated form, not a file-level declaration.
Calling it inside a helper can change the caller's current package for all
following top-level forms. Libraries must not use it in helpers:

```lisp
(in-package 'user)
(set 'gv 42)
(defun switcher () (in-package 'otherpkg) 'ok)
(switcher)  ; 'ok; the current package is now otherpkg
gv          ; error: symbol not bound: gv
```

Only loads guarantee automatic restoration: `load-file` and `load-string`
(also `load-bytes`) restore the caller's package when the load returns,
including on error. A function return is not a general restoration boundary.

The core `lisp` package is sealed against binding changes from Lisp code once
`InitializeUserEnv` finishes registering the language, before application
configuration runs. The seal remains in effect after `LoadLibrary` and in
VMs instantiated from a template. `set`, `set!`, `defun`, and `defmacro`
cannot write a `lisp:`-qualified name, or an unqualified name while the current
package is `lisp`. For example, `(set 'lisp:if 1)` raises the ordinary error
`cannot rebind lisp package binding: if` at the assignment, leaving later
packages' `if` intact. The seal protects package bindings only: `set!` on a
lexical binding introduced by `let`, `lambda`, or a handler is always allowed,
including in package `lisp` and including a name that shadows a core symbol, as
such a write cannot reach the sealed namespace. This also rejects new names in
`lisp`; exporting a name first does not bypass the seal. Lisp code cannot add new exports or import
replacement bindings into `lisp`. Re-exporting an existing export is a no-op.
Go registration APIs remain available to the host. A package an embedder
defines stays mutable unless the embedder seals it with `Package.Seal` (see
`docs/embed.md`, "Sealing a host package"); a write to a sealed host package
raises `cannot rebind sealed package binding: pkg:name`, or whatever error the
host's policy chooses.
Go builtins that accept binding names from Lisp must use
`LEnv.PutGlobalFromLisp` or `LEnv.UpdateFromLisp`; `PutGlobal` and `Update`
are trusted host APIs. `LEnv.Put` only writes lexical bindings.

ELPS is a Lisp-1: builtin and special-operator names are ordinary symbols in
the same namespace as variables. Unqualified shadowing in your own package
remains legal: `(defun car (x) x)`, `(set 'if 1)`, `(set 'lambda 1)`, and
`(set 'quote 1)` all replace that package's binding. Later calls in that
package use the replacement, which can break subsequent evaluation, including
error handlers. Use a distinct name or a qualified core call such as
`(lisp:car xs)` when that is what you intend.

Shadowing is per-package. Imports copy bindings at import time; packages
that already imported a name retain its old value if the source package
later rebinds it. The changed value appears in subsequent imports. Before
the core seal, changing `lisp:if` could therefore leave the current user
package working while breaking packages created later, which automatically
import `lisp`. Legal shadowing in a user package does not change `lisp` or
the core bindings imported by newly created packages.

The `lisp-package-seal` lint check diagnoses literal binding writes to `lisp`,
including unqualified writes after a top-level `(in-package 'lisp)`.
The `builtin-shadowing` check warns when a top-level `set`, `set!`, `defun`,
or `defmacro` shadows a core export, even in another package with no explicit
`use-package`. Local shadowing is covered by the existing `shadowing` check.
These checks skip dynamic binding names, macro templates, and conservatively
identified shadowed calls. They do not prove compatibility for runtime data
or opaque macro expansions; the runtime seal also checks computed names.

`in-package` takes a symbol or string naming the package, followed by zero or
more documentation strings. The name must spell a non-empty [symbol
identifier](#symbols), without a colon; keywords are not package names.
For example, `(in-package 'p "doc")` and `(in-package "valid-name")` are valid.
Empty names, qualified names such as `"a:b"`, keywords such as `:kw`, and names
that do not read as identifiers (such as `"1abc"` or `"a b"`) cause ordinary
errors. All arguments are validated before creating a package, switching the
current package, or changing its documentation. In particular,
`(in-package 'p 1)` leaves the current package and registry unchanged.

These name checks apply to the Lisp builtins. Go embedding APIs
(`PackageRegistry.DefinePackage`, `AddPackage`, and `LEnv.InPackage` /
`UsePackage`) continue to accept arbitrary registered names.

```lisp
(in-package 'my-new-package)
(export 'my-special-function)
(defun my-special-function () (debug-print "something special"))
(set 'thing "something else")
(defun my-other-function () (debug-print thing))
```

`export` accepts symbols, strings naming symbols, and lists (including nested
lists) of those values: `(export '(a b))` and `(export "a")` are valid.
It validates the entire call before exporting anything. An invalid element,
such as the integer in `(export '(a 1 b))`, causes an ordinary error and leaves
the export list unchanged. Qualified names are rejected at export time,
whether supplied as symbols or strings: `(export 'qe:f)` is an error. Export
an unqualified name from the package that provides it instead.

The `package-builtins` lint check diagnoses invalid literal arguments to
`export`, `in-package`, and `use-package`, and suggests valid replacements.
It skips dynamic arguments, macro templates, and conservatively identified
shadowed calls. A clean lint result cannot prove that dynamically computed
arguments are valid or that deferred exports will be bound at import time.

Exporting a name does not require it to be bound yet. The example above
exports `my-special-function` before defining it; the binding must exist by
the time another package imports it with `use-package`.

Outside of the `my-new-package` package, the symbol `my-special-function` may
be bound to other values.  Any symbol defined inside a package may be
explicitly accessed by qualifying the symbol using the package name, regardless
of whether it was exported.

```lisp
(my-new-package:my-special-function)  ; prints "something special"
(my-new-package:my-other-function)    ; prints "something else"
```

NOTE:  Qualified access (`pkg:sym`) works for all symbols in a package, not
just exported ones.  Exports only control what `use-package` imports into the
caller's namespace — they do not restrict visibility.  This holds for writes
too: `(set 'pkg:sym v)` binds and `(set! pkg:sym v)` rebinds `sym` in `pkg`
whether or not it is exported, subject to the [`lisp` package seal](#packages).
`set!` still requires an existing binding, and an unknown `pkg` is an error.
Because imports copy bindings, rebinding `pkg:sym` does not change a copy
already imported into another package.

NOTE:  Both halves of a qualified symbol must be [identifiers](#symbols).
Qualified access is another way to spell a name, not a way to introduce one
that could not be written unqualified, so `a:1` is rejected by the reader.

Scheme-like symbol bindings and assignment are also possible using the `define`
and `set!` operators.

```lisp
(define counter 0)  ; bind symbol 'counter to 0 initially
(define (count)
    (define old counter)
    (set! counter (+ counter 1))  ; increment the counter
    old)
(count)  ; evaluates to 0
(count)  ; evaluates to 1
```

NOTE:  While scheme-style function definitions are allowed using `define` the
argument declaration syntax is the same for all function definitions.

### Importing symbols

Symbols exported within a package may be imported to another package with the
`use-package` function. Each argument must be a symbol or string naming an
existing package, with the same identifier rules as `in-package`.

If an exported symbol is still unbound at import time, `use-package` raises an
ordinary error naming the exporting package and symbol. For example, after
`(in-package 'deferred)` and `(export 'never-defined)`, importing `deferred`
reports `package deferred: exported symbol is unbound: never-defined`, together
with the source location and `use-package` call context. Define the exported
symbol before importing the package; exporting before defining remains valid.

```lisp
(in-package 'my-other-package)
(use-package 'my-new-package)
(my-special-function)           ; prints "something special"
```

In the above example, `my-special-function` becomes bound in
`my-other-package`.  But the symbol `my-other-function` remains unbound because
it was never exported.  If you really wanted to bind `my-other-function` it
would be possible by using a qualified symbol.

```lisp
(set 'my-other-function my-new-package:my-other-function)
```

**NOTE:** All packages use the "lisp" package, which defines all of the
language built-in functions and macros.  It is not currently possible to change
this behavior for packages defined by lisp code.  Embedded lisp instances are
able change this behavior globally -- something outside the scope of this
document.

### Standard library

A default lisp instance will have a standard set of packages available outside
of the language base "lisp" package.  There are packages for working with time,
json, stream encodings, math, etc.  These packages generally have simple, short
names.

```lisp
(set 'start (time:parse-rfc3339 "2023-01-15T10:30:00Z"))
(debug-print (time:format-rfc3339 (time:time-add start (time:parse-duration "1h"))))
```

The standard library is deterministic: no builtin reads the wall clock or
waits on a timer, so the same program gives the same result on every run.
`time:utc-now`, `time:time-elapsed` and `time:sleep` were removed for that
reason.  A host that needs the current time or a sleep registers its own
builtin (for example a transaction timestamp) and Lisp code measures with
`time:time-from`.  `libtime.BuiltinSleep` remains exported for hosts that
register a sleep themselves.

A duration counts nanoseconds in a 64-bit integer, so it holds at most about
292 years in either direction.  `time:time-from` returns an error when the
difference between its two times is larger.

The `string` package follows the names of Go's `strings` package. Besides
case conversion, `split`, `join`, `repeat` and the cutset trims (`trim`,
`trim-left`, `trim-right`, `trim-space`), it tests and removes whole
prefixes and suffixes:

```lisp
(string:has-prefix? "user:alice" "user:") ; true
(string:has-suffix? "report.csv" ".csv")  ; true
(string:contains? "a,b,c" ",b,")          ; true
(string:trim-prefix "user:alice" "user:") ; "alice"
(string:trim-suffix "report.csv" ".txt")  ; "report.csv" (no match, unchanged)
(string:trim-prefix "ababab" "ab")        ; "abab" (one occurrence only)
```

An empty prefix, suffix or substring matches every string. Arguments must be
strings; bytes values are rejected, as with the other `string` functions.
Matching compares bytes; when both strings are valid UTF-8 this equals
comparing runes. No Unicode normalization is applied. Unlike `trim-left` and
`trim-right`, whose second argument is a set of characters, `trim-prefix` and
`trim-suffix` remove the exact string once.

The `golang` package reads native Go values supplied by the host.
`golang:string` requires a native value containing a Go string (including
defined types with underlying kind string); passing an ELPS string or any
other non-native value returns an error. Use `to-string` for general string
conversion.

`(golang:struct-field native-value "X")` reads an exported Go struct field
and returns its value as a native value. The field name may also be a symbol.
Promoted fields through embedded structs and pointers are supported. If the
path to `X` crosses a nil embedded pointer, the call returns the ordinary,
catchable error `field X is reached through a nil embedded pointer`. A nil
pointer stored in the requested field itself is returned as a native value.
Nil top-level pointers, non-struct payloads, missing fields and unexported
field names return ordinary errors as well. These checks depend on the host's
runtime payload; static Lisp analysis cannot determine whether an embedded
pointer is nil.

The `s` package (libschema) builds validators with `s:make-validator`, which
returns the validator without binding it anywhere; bind it yourself with the
core `set`. Its arguments are evaluated like any function's, so constraints
are written unquoted and a defined type is referenced by its bare symbol:

```lisp
(set 'small (s:make-validator "small" s:int (s:gt 1) (s:lte 9)))
(set 'rec (s:make-validator "rec" s:sorted-map (s:has-key "n" small)))
(s:validate rec (sorted-map "n" 5)) ; ()
```

A quoted constraint such as `'(s:gt 1)` or `'small` is data, not a
constraint, and is refused with `bad-arguments` when the validator is built.
(Before elps#737 libschema evaluated such arguments a second time and
accepted them.) libschema previously also offered `s:deftype`, which bound
its validator as a global under the caller's own name; it was removed
(elps#736), since a prefixed library builtin must never write into the
caller's package. See `lisp/lisplib/libschema/README.md` for the full list of
types and constraints.

A validator applies the constraints it holds inside one call, and each of
them applies the ones it holds, so one call can apply far more constraints
than the program built: a validator that holds the one before it twice,
nested 30 deep, applies 2^30 of them, and so does `(s:of (s:of ...))` over a
vector that holds one vector twice at each level. Every check that applies a
validator (`s:validate`, `s:is?`, `s:as`, a typed argument, a record's
fields) therefore counts one unit for each constraint it applies. Past 2^20
units in one call, each further unit is charged as one evaluation step, so a
`WithMaxSteps` or step budget stops the call with `step-limit-exceeded` or
`step-budget-exceeded`. The call also checks the evaluation's deadline as it
goes, and stops with `context-cancelled` once it has passed. A call below
the allowance, which is every ordinary one, costs exactly the steps it
always did. Each constraint applied is also a level of evaluation nesting
(see Stack Height, Nesting and Tail-Call Limits below), so a validator nested
deeper than `MaxEvalNesting` raises `eval-nesting-exceeded` instead of
overflowing the Go stack. `s:describe` counts its levels the same way, and
once it has built 4096 descriptions it builds each constraint's description
only once: the description of a validator that holds one constraint along
many paths shares that part, as the validator does (elps#1025).

### User packages

For packages outside of the standard library it in recommended that names use a
URL format for organizational clarity and to avoid package name collisions.

```lisp
(in-package 'example.com/faster-json)
(use-package 'example.com/faster-json/utils)
```

### Where a name resolves

**A name resolves in the package of the code doing the lookup.**

- **Core `lisp` acts in your package.** Its builtins, macros and special
  operators — `set`, `defun`, `lambda`, `funcall`, `apply`, `map`, `eval`,
  `in-package`, `help`, `test`, … — are the language, so they bind and look
  up names in the package that is current where you call them.
- **A prefixed library runs in its own package**, as if the same code were
  Lisp written in that package. That holds for a library function
  written in Lisp and, since elps#736, for one written in Go (`string:`,
  `json:`, `s:`, an embedder's packages): while it runs, its own package is
  current, and yours is restored when it returns, fails or panics.

```lisp
(in-package 'app)
(defun shout () "SHOUT")
(set 'greeting "hi")                          ; core set binds app:greeting
(funcall 'shout)                              ; core funcall finds app's shout
(map 'list 'string:uppercase '("a" "b"))      ; '("A" "B")
```

A quoted name you pass *into* a library is resolved by the library, in the
library's package — the same as any other name its code looks up:

```lisp
(in-package 'lib)
(lisp:defun call-it (f) (lisp:funcall f))
(lisp:export 'call-it)

(in-package 'app)
(lib:call-it shout)            ; "SHOUT": the function value, resolved here
(lib:call-it (function shout)) ; "SHOUT": the same, spelled #'shout
(lib:call-it 'shout)           ; error: unbound symbol: 'shout (looked up in lib)
```

**Pass function values, not quoted names.** A function value is resolved in
your package before the call, so it means the same thing wherever the library
calls it. A Go library that needs one of your names takes a value, or is a
macro whose expansion uses core forms (a macro's expansion is evaluated where
you wrote it).

#### How ELPS differs from other Lisps

| Language | What a symbol is | When and where a name is resolved |
|----------|------------------|-----------------------------------|
| Common Lisp | Interned at read time into a package; it carries its package and compares by identity (`shop::get` ≠ `utils::get` unless inherited) | At read time; `*package*` matters only for reading and interning |
| Clojure | A name; definitions live in namespaces | At compile time, through the namespace; `*ns*` is used only by `eval` and the reader |
| Scheme (R7RS) | A name | Lexically, by library scope |
| **ELPS** | **Its name**: compared by name across packages | **At run time**, in the package of the code doing the lookup |

The consequences in practice:

- **`'get` equals `'get` across packages**, so symbols work as message tags
  and map keys between packages:

  ```lisp
  (in-package 'a) (set 'tag 'get)
  (in-package 'b) (equal? a:tag 'get)   ; true
  ```

- **A quoted name passed into a library resolves in the library**, as above.
  Pass the function value instead.
- **`defun` is `set` plus a `lambda`.** `(defun f (x) x)` binds `f` in the
  current package like `(set 'f (lambda (x) x))`, and the function records
  that package, so its body resolves names there wherever it is called from.
- **Library definers do not write into your package.** They return a value
  and you bind it with core `set`: `s:make-validator` plus `set` replaced
  `s:deftype`, which used to bind a global under your name.

  ```lisp
  (set 'small (s:make-validator "small" s:int (s:gt 1)))
  ```

- **`help` and `test` are core for the same reason.** `(help my-fn)`
  documents the `my-fn` your code sees, and a `test` body is written in your
  package like a `defun` body (see [Testing](#testing)).

### Builtins as registered

`(builtin 'PKG:NAME)` returns the builtin registered as `PKG:NAME`, whatever
that name is bound to now. `(builtin-name f)` returns `"PKG:NAME"` when `f`
is a registered builtin, and `()` otherwise. Both live in the sealed `lisp`
package, so no program can rebind them.

```lisp
(in-package 'math)
(lisp:set 'floor (lisp:lambda (x) 0))   ; rebind math:floor
(lisp:in-package 'user)
(math:floor 2.5)                        ; 0, the new binding
(funcall (builtin 'math:floor) 2.5)     ; 2, the registered builtin
(builtin-name (builtin 'math:floor))    ; "math:floor"
(builtin-name math:floor)               ; (): a lambda is not registered
(builtin-name car)                      ; "lisp:car"
```

- A builtin is registered when the host or a library installs it: every
  builtin, macro and special operator of the standard library, and every Go
  builtin of an embedder's packages. A `defun` registers nothing.
- `set`, `set!`, `defun` and a shadowing definition in another package
  never change what `builtin` returns.
- `builtin` takes a quoted, qualified symbol. It raises an error for an
  unqualified symbol (`name must be qualified (PKG:NAME)`), for a name no
  builtin is registered under, and for any other argument. It never
  returns `()`.
- `builtin` finds only names their package exports. A registered name the
  package does not export raises the same error as an unregistered name.
- `builtin-name` names any registered builtin, exported or not: the caller
  already holds the value.
- One `builtin` call costs one evaluation step, plus one step per started
  64 names the package exports (the export check). Look a builtin up once
  at load scope and reuse the value:

  ```lisp
  (set 'native-floor (builtin 'math:floor))   ; once, when the file loads
  (defun round-down (x) (funcall native-floor x))
  ```
- `builtin-name` returns `()` for a lambda, a schema validator, a native, a
  non-function, and any function whose printed name only looks like a
  builtin's. The answer comes from the registration, never from how the
  function prints.

## Documentation

ELPS has built-in support for attaching documentation to functions, macros,
variables, and packages. The `elps doc` command queries this documentation
at the command line.

### Function and macro docstrings

Place one or more string literals at the beginning of a `defun` or `defmacro`
body, before any executable expressions. Consecutive strings are joined with
spaces. An empty string `""` inserts a paragraph break.

```lisp
(defun factorial (n)
  "Computes the factorial of a non-negative integer n."
  (if (<= n 1) 1 (* n (factorial (- n 1)))))

(defmacro when (test &rest body)
  "Evaluates body forms when test is truthy."
  ""
  "Like if but with no else branch and an implicit progn."
  (quasiquote (if (unquote test) (progn (unquote-splicing body)) ())))
```

A body consisting entirely of strings (no executable expression after them)
is treated as a constant function returning a string, not as a docstring.

### Deprecating functions

A docstring paragraph beginning with `Deprecated:` marks a function or macro
as deprecated, the same convention Go doc comments use. The rest of that
paragraph tells callers what to use instead. `DEPRECATED:` is accepted too.

```lisp
(defun blend-paths (a b)
  "Combines two paths into one."
  ""
  "Deprecated: use join-paths instead."
  (join-paths a b))
```

A string literal cannot contain a line break, so the empty string above is what
opens the second paragraph — the same paragraph break docstrings use everywhere
else. Writing the whole docstring as one string with a `\n\n` escape works
identically:

```lisp
(defun blend-paths (a b)
  "Combines two paths into one.\n\nDeprecated: use join-paths instead."
  (join-paths a b))
```

Both forms read the same to `elps doc`, the linter and the language server: a
definition's documentation is the run of leading strings, joined.

The `deprecated` lint check reports every use of a deprecated symbol and quotes
the notice. It requires semantic analysis, so run the linter over a workspace:

```
$ elps lint --workspace . paths.lisp
warning: use of deprecated function 'blend-paths': use join-paths instead. (deprecated)
```

The declaration itself is never flagged, and neither is a use inside the body
of a definition that is itself deprecated — deprecated code may call deprecated
code. Suppress an individual use with a trailing comment:

```lisp
(blend-paths a b) ; nolint:deprecated
```

Editors connected to the language server strike deprecated uses through, show
a **Deprecated.** banner with the notice on hover, and mark the symbol
deprecated in completion lists.

### Variable and constant documentation

The `set` special operator accepts optional trailing strings after the value.
These are stored as the symbol's documentation in the current package.

```lisp
(set 'max-retries 3 "Maximum number of retry attempts.")
```

The `defconst` macro combines `set` and `export` in one step:

```lisp
(defconst pi-approx 3.14159
  "Approximate value of pi."
  "Good enough for most uses.")
```

### Package documentation

Pass trailing strings to `in-package` after the package name:

```lisp
(in-package 'my-utils
  "Utility functions for string and list manipulation.")
```

### Missing documentation

All builtins, macros, and exported symbols are required to have
documentation. The `elps doc -m` command checks for missing docstrings
and is typically run in CI. Builtins implemented in Go carry their docstring
in their Go definition; see the embedding guide (`docs/embed.md` in the repository).

### Viewing documentation

```
elps doc map              # Look up a single symbol
elps doc -p math          # List all exports in a package
elps doc --list-packages  # List all loaded packages
elps doc --guide          # Print this language reference
elps doc -m               # Check for missing documentation
```

From the REPL or within lisp code, use core `help` for a single name and the
`help` package's registry functions for packages:

```lisp
(help map)                     ; Show docs for a symbol (the name is not evaluated)
(help my-fn)                   ; Any name your code sees: yours, imported, or local
(help-package 'math)           ; Show all exports in a package
(help-packages)                ; List all loaded packages
```

`help` is core (`lisp:help`, elps#736), so it resolves the name where you call
it, like `set` or `function`; it used to be `help:help`. `help-package`,
`help-package-symbols` and `help-packages` look packages up by name and stay
in package `help` (the REPL imports it; elsewhere write `help:help-package`).

### Errors

Sometimes an improper invocation of a function will cause an error at runtime.
Programmers can also trigger errors from lisp code by using the `error`
built-in.

```lisp
(error 'my-type-of-error "Things are messed up right now")
```

The above code will unwind the function call stack, prematurely terminating any
functions executing or awaiting execution.  If there is no code to handle the
error it will eventually be returned to the application embedding the lisp
interpreter.  However lisp code has a few built-in ways to detect and deal with
errors before the entire pending evaluation is terminated.

An error-valued element supplied by a host remains the same error when
extracted with `aref`: its condition, data, existing stack and internal-panic
marker are preserved. Invalid array indices produce ordinary errors.
Host map-enumeration failures also produce ordinary errors when copying a map;
printing such a map uses a `#<map-error ...>` diagnostic instead of panicking.

When a function call is understood to trigger non-fatal error conditions of a
certain kind it may use the `handler-bind` built-in to intercept and correct
that type of error.  For an example, consider the above error in a broader
context.

```lisp
(defun double (x)
    (if (number? x)
        (* x 2)
        (error 'double-not-number "value to double is not a number")))

(handler-bind ((double-not-number (lambda (&rest e) e)))
    (double "abc"))
; handler-bind evaluates to '('double-not-number "value to double is not a number")
```

The handler-bind function works quite a bit like the concepts of raising
exceptions and handling/catching exceptions in other languages.  When the
expression inside handler-bind calls double, it raises an error condition.  The
error inside double terminates the function call as it unwinds the stack until
it hits the handler-bind.  The list of condition handlers in handler-bind
specifies a function to call when a 'double-not-number error is found.  That
handler function receives the arguments passed to the `error` built-in and
returns them in this scenario, producing the result `'('double-not-number
"value to double is not a number")` which is returned by handler-bind.

Handlers must be ordinary functions, not macros or special operators. The
first argument is the quoted condition symbol; the remaining arguments are
copies of the condition data, passed as values without evaluation. A list in
error data does not become a function call, and a symbol is not looked up:

```lisp
(handler-bind ((condition (lambda (c data) data)))
  (error 'example (car '(unbound-data))))
; returns the symbol unbound-data, without looking up its value
```

Errors from Go libraries supply their message as a string, so a handler can
use `to-string` or string functions on it just like an interpreter error:

```lisp
(handler-bind ((condition (lambda (c &rest data)
                            (string:join (map 'list to-string data) " "))))
  (json:load-string "{"))
; returns "json: invalid JSON at offset 1: unexpected end of input"
```

`rethrow` preserves such an error and its original stack. How these errors
look from Go (`GoError`, `errors.As`, `ErrorCondition`) is described in
the embedding guide (`docs/embed.md` in the repository).

If copying the condition data for a handler fails — the data nests past the
value-depth limit, or the allocation budget is exhausted — the handler is not
called and the copier's own error propagates instead, prefixed with `handler
data cannot be copied`. It keeps that error's condition name and its Go error,
so an outer `handler-bind` can match it by name and `errors.As` still reaches
`lisp.ValueDepthError`.

Source errors from `load-string` and `load-file` retain the parser's condition
name, message and source location, including when loading through Go APIs or
`eval`. They can be handled by name:

```lisp
(handler-bind ((unmatched-syntax (lambda (c &rest data)
                                 (list c (type (car data))))))
  (load-string "("))
; returns '('unmatched-syntax 'string)
```

Other parser conditions, such as `mismatched-syntax` and `invalid-symbol`, work
the same way. No previously valid source syntax is rejected by this change.

Copies follow the ordinary `copy` rules: the handler can mutate copied lists,
maps and bytes without changing the original error data; closure environments
and native payloads without a host copier remain shared. `rethrow` returns
the original error, including its original data and stack, even if a handler
has changed its copy.

Each copied data container must fit `MaxAlloc`. If copying fails, the handler
is not called and the copy error propagates. The limit does not meter native
clone hooks or count the combined size of many smaller containers.

With no body forms, `handler-bind` returns `()`. It still validates the
binding list, but does not evaluate any handler expression:

```lisp
(handler-bind ())  ; ()
```

If a particular piece of lisp code should handle every kind of error with the
same handler function, the handler-bind function allows callers to specify a
handler for a special symbol `condition` which will match any error symbol.
From an object oriented it is a reasonable analogy to think of all error types
inheriting from the `condition` type.

```lisp
(handler-bind ( (double-not-number (lambda (&rest e) 0))
                (condition (lambda (&rest e) "ERROR DETECTED")))
    (double x))
```

In the above code double-not-number is handled by replacing the `(double x)`
function call with the value 0, while any other error (like an unbound symbol)
will be replaced with the string "ERROR DETECTED".

#### Condition hierarchy

A condition can have a parent. A `handler-bind` binding for the parent then
catches the child, as a Go `errors.Is` check matches a wrapped error. elps
gives three built-in conditions a parent, `error`, and all three render as
`error` does:

- `argument-error`: a builtin built with elps's Go argument helpers raises
  it for a bad argument.
- `match-error`: a `let` or `let*` binding pattern raises it for a value
  that does not match (see "Binding patterns").
- `record-error`: a libschema record type raises it when a program breaks
  a record rule: `s:set-field!` with no method of the object's type running
  on the object, `s:set-field!` while the object's `:check` runs, and
  `s:defmethod` after the load ends (see `lisp/lisplib/libschema/README.md`).

`define-condition` adds more:

```lisp
(define-condition 'storage-error 'error)
(define-condition 'not-found 'storage-error)

(condition-is? 'not-found 'error)          ; true
(condition-is? 'not-found 'argument-error) ; false
(condition-is? 'not-found 'condition)      ; true: every condition is one
```

`condition-is?` sees only names, so it answers true for `internal-panic` and
`condition` too, though a `condition` binding never catches a recovered Go
panic (see "Host Panics").

When several bindings of one `handler-bind` match, **the most specific one
runs**: the binding for the condition itself, else the binding for its
nearest ancestor, with the catch-all `condition` last. The order the bindings
are written in decides only between bindings for the same type, where the
first one runs.

```lisp
(handler-bind ((condition     (lambda (c &rest _) 'any))
               (error         (lambda (c &rest _) 'error))
               (storage-error (lambda (c &rest _) 'storage)))
  (error 'not-found "no such key"))
; returns 'storage
```

A condition has at most one parent, and gets it before its children, so
define a hierarchy from the root down: `(define-condition 'storage-error
'error)` before `(define-condition 'not-found 'storage-error)`. Defining the
parent a condition already has does nothing. Giving it a different one is an
error, as are giving a parent to a condition that already has children
(`error` has `argument-error`, `match-error` and `record-error`), a chain more than 64 deep, and any definition
that names `condition`, `internal-panic` or `impure-call`. The hierarchy belongs to the runtime: a definition made
while a template is built is in every VM forked from the template, and one
made in a VM is seen by no other VM. A definition does not change how an
error renders.

Before luthersystems/elps#831, the first matching binding in source order ran.
The two rules differ only for a `handler-bind` that lists a binding before a
more specific one, such as `condition` before `error`, or `error` before
`argument-error`. The later binding used to be dead code and now runs for its
conditions. The `handler-order` lint check reports these.

An error raised while evaluating or calling a handler propagates past that
`handler-bind`. Its other bindings do not catch the new error. An outer
`handler-bind` can catch it:

```lisp
(handler-bind ((secondary (lambda (c message) message)))
  (handler-bind ((initial (lambda (&rest _) (error 'secondary "handler failed")))
                 (secondary (lambda (&rest _) "not reached")))
    (error 'initial "body failed")))
; returns "handler failed"
```

Without the outer handler, the `secondary` error propagates to the caller.

#### A note on the name

elps's `handler-bind` has Common Lisp's name but Common Lisp's `handler-case`
semantics, and the difference explains a piece of this chapter that otherwise
looks arbitrary.

In Common Lisp the two forms are a deliberate pair. A `handler-bind` handler
runs *at the signal point* with the stack still intact, and returning normally
**declines** — the condition keeps searching for another handler. A
`handler-case` handler runs *after* unwinding, and its value becomes the value
of the whole form. (The same pairing exists for `restart-bind` and
`restart-case`; the `-bind` suffix means the form binds handlers in dynamic
scope, parallel to `let` binding variables.)

elps has only the second behaviour:

```lisp
(handler-bind ((condition (lambda (c &rest _) 'handler-returned-this)))
    (error 'boom "x"))
; evaluates to 'handler-returned-this
```

In Common Lisp that would not return `'handler-returned-this` — the handler
would decline and `'boom` would keep propagating. There is no `handler-case`
in elps.

**This is why `rethrow` exists.** With Common Lisp's `handler-bind` you never
need it: a handler that returns normally already declines. Because elps's
handler captures instead, declining has to be requested explicitly, which is
what `rethrow` does and what the `rethrow-context` lint check polices. The
three are one design decision, not three independent features.

The name is kept for compatibility with existing code rather than because it
is accurate.

### Rethrowing Errors

Sometimes a handler needs to perform a side effect (such as logging or
recording metrics) but still allow the error to propagate.  Using `(apply
error c args)` to re-raise the error will lose the original stack trace.  The
`rethrow` function re-raises the current error being handled, preserving the
original stack trace and condition data.

```lisp
(handler-bind ((condition (lambda (c &rest args)
                            (debug-print "error detected:" c)
                            (rethrow))))
    (double "abc"))
; The error propagates with its original stack trace intact.
```

The `rethrow` function can only be called from within a handler-bind handler.
Calling `rethrow` outside a handler signals an error.

Rethrown errors can be caught by outer handler-bind forms, allowing layered
error handling:

```lisp
(handler-bind ((condition (lambda (c &rest args) (list 'recovered c))))
    (handler-bind ((condition (lambda (c &rest args)
                                (debug-print "inner handler logging")
                                (rethrow))))
        (error 'my-error "data")))
; Evaluates to '('recovered 'my-error)
```

#### Adding context to an error

`(rethrow :context string)` re-raises the error with `string` and `": "` in
front of its message, as Go's `fmt.Errorf("...: %w", err)` adds context. The
condition, the data and the stack are unchanged, so every handler that would
have matched the error still matches it, and a handler still receives the
original data.  Each wrap goes in front of the earlier ones.  Inside a
handler, `error-message` returns the error's message as a string, context
included:

```lisp
(defun load-user (id) (error 'not-found "no user" id))

(defun get-profile (id)
  (handler-bind ((not-found
                   (lambda (c &rest _)
                     (rethrow :context (format-string "loading user {}" id)))))
    (load-user id)))

(handler-bind ((not-found (lambda (c &rest data) (list data (error-message)))))
  (get-profile 42))
; returns '('("no user" 42) "loading user 42: no user 42")

(handler-bind ((condition (lambda (c &rest _) (error-message))))
  (handler-bind ((not-found (lambda (c &rest _) (rethrow :context "rendering page"))))
    (get-profile 7)))
; returns "rendering page: loading user 7: no user 7"
```

Uncaught, the error renders with the context too:
`not-found: loading user 9: no user 9`.  `:context` must be a string;
anything else raises `argument-error`, and an empty string or `()` re-throws
the error unchanged.  Go code wraps an error with
`lisp.WrapError` (see docs/embed.md).

`:context` never changes the condition.  To give the error a new type, or to
place the original message somewhere other than the end, raise a new
condition explicitly with the old message:

```lisp
(define-condition 'profile-error 'error)

(handler-bind ((not-found
                 (lambda (c &rest _)
                   (error 'profile-error
                          (format-string "profile failed ({})" (error-message))))))
  (get-profile 5))
; raises profile-error with "profile failed (loading user 5: no user 5)"
```

The new error has its own condition, data and stack and keeps no link to the
original: a `not-found` handler outside does not catch it.  elps has no cause
chain, unlike Go's `errors.As` through a custom wrapper type, because a
handler would then match through two hierarchies at once with no single most
specific binding.  Use the hierarchy instead when callers should catch a
family of errors: a handler on a parent catches every child.

### Inspecting an Error's Call Stack

Every error records the call stack at the point it was raised. Inside a
`handler-bind` handler, `error-stack` returns that stack as a list of
sorted-maps, innermost frame first. Each map has the key `"function"` (the
package-qualified name) and, when the frame has a source location, `"file"`,
`"line"` and `"column"` of the call that entered the function:

```lisp
(defun inner (x) (error 'boom x))
(defun outer (x) (+ 1 (inner x)))

(handler-bind ((condition (lambda (c &rest _)
                            (map 'list (lambda (f) (get f "function"))
                                 (error-stack)))))
  (outer 3))
; returns '("lisp:error" "user:inner" "user:outer" "lisp:handler-bind")
```

The `"file"` value is the source name the library reported when the file was
loaded, not a host path: for the built-in libraries it is the bare file name
(`"main.lisp"`, not `"/srv/app/main.lisp"`), and an embedder's own library
decides it (see "Source names in error stacks" in docs/embed.md).

A function with no name shows as what it is: `user:lambda` for a lambda made
in package `user`, `s:validator` for a schema validator. Tell two of them
apart by the frame's source location. Error messages and stack traces use the
same words. They hold no number, because a number would depend on what ran
before and on the elps version, and a program can return or store this list.

Frames removed by tail-call optimization are not in the list. Like
`rethrow`, `error-stack` signals an error when called outside a handler.
`error-stack` charges one evaluation step per started 64 frames.

### Guaranteed Cleanup (`with-cleanup`)

`handler-bind`, `rethrow`, `ignore-errors` and `try` all *catch*.  None of them can
promise that a form runs on the way out.  `with-cleanup` is that promise:

```lisp
(with-cleanup (cleanup-form ...) body-form ...)
```

It evaluates the body forms, then **always attempts** the cleanup forms —
whether the body returned normally or signalled.  It returns the last body
value; cleanup values are discarded.

Cleanup remains subject to the active execution limits. An already cancelled
context or exhausted step budget prevents cleanup code from running; cleanup
does not get a fresh budget. Error handlers have the same restriction. A host
must release resources outside Lisp when release must survive those limits.
Per-frame stack and tail-iteration limits can regain headroom while unwinding;
use a step limit or context deadline for a ceiling across body and cleanup.

If you know `try`/`finally` from another language, this is `finally` with no
`catch` clause.  If you know Go, it is `defer`.

```lisp
(with-cleanup ((release handle))
  (acquire handle)
  (do-some-work handle)
  (do-more-work handle))
```

Without it the release leaks whenever the body signals and something upstream
recovers, and the *next* caller sees state left behind by a call that already
failed.

The argument shape is `handler-bind`'s: a list of cleanup forms first, then the
body as the remaining arguments.  Both halves are implicit `progn`s, so neither
a multi-form body nor a multi-form cleanup needs a wrapper.

Common Lisp spells the equivalent operator `unwind-protect`, with the opposite
split — one protected form followed by the cleanup forms.  elps does not
provide it under that name, deliberately: the roles are reversed, and a form
that parses under both spellings while protecting different things is the worst
kind of incompatibility.

#### Watch the parentheses

The cleanup argument is a **list** of forms.  Dropping its parentheses is legal
and silent:

```lisp
(with-cleanup (release handle) (work))   ; WRONG — nothing is released
```

That parses as a cleanup list of two bare symbols, `release` and `handle`,
neither of which does anything.  The program behaves correctly right up until
the body signals.  The `with-cleanup-forms` lint check reports it.

#### It does not catch

The error is still live once the cleanup has run:

```lisp
(handler-bind ((condition (lambda (c &rest args) (list 'caught c))))
    (with-cleanup ((debug-print "cleanup ran"))
      (error 'my-error "data")))
; prints "cleanup ran", then evaluates to '('caught 'my-error)
```

Cleanup runs *before* any enclosing handler, innermost first, so a handler that
retries or inspects state sees a released resource rather than a half-open one.

This is the difference from the `handler-bind` + `rethrow` workaround, which
needs the cleanup written twice — once in the handler and once on the success
path — and still misses `internal-panic`, which the catch-all `condition`
specifier does not match.

#### When a cleanup form itself signals

| body | cleanup form | what propagates |
| --- | --- | --- |
| returns normally | returns normally | the last body value |
| returns normally | signals | the **cleanup's** error |
| signals | returns normally | the **body's** error |
| signals | signals | the **cleanup's** error; the original is abandoned |
| signals `internal-panic` | either | the **`internal-panic`**, always |

A signalling cleanup form abandons the cleanup forms after it, the way an
error abandons the rest of a `progn`.

The first four rows are Common Lisp's behaviour for `unwind-protect`, which
Go's `defer` shares — a panic raised inside a deferred function replaces the
one already in flight.  The last row is the deliberate exception, and the next
section explains it.

There is one final form of error handling, though its use is highly
discouraged.  If one finds themselves handling all errors and inserting a nil
value with an expression that looks like the following:

```lisp
(handler-bind ((condition (lambda (&rest e) ())))
    (call-function x y z))
```

The function `ignore-errors` will perform the same task.

```lisp
(ignore-errors (call-function x y z))  ; evaluates to () if any error occurs.
```

Like `try`, it never drops a condition that stops an evaluation:
`internal-panic`, `step-limit-exceeded`, `step-budget-exceeded` and
`context-cancelled` propagate.

It is worth saying again, and louder, that **the use of ignore-errors is
greatly discouraged in general**.  If you must attempt to handle errors in lisp
code try to use handler-bind.

### Fallbacks (`try`)

`try` evaluates its forms in order and returns the value of the first form
that does not signal. The last form is not guarded, so its error propagates.

```lisp
(try (get (aref (get config "api") 0) "target") ())  ; () when the path is missing
(try (parse-v2 x)
     (parse-v1 x)
     (error 'bad-input "no parser matched"))
```

Use `try` where a fallback is the normal way to handle a failure. It
replaces two older spellings:

| Spelling | Problem that `try` removes |
|---|---|
| `(or (ignore-errors a) b)` | A result of `()` or `false` from `a` falls through to `b`. `try` returns it. |
| A catch-all `handler-bind` for each fallback | Each fallback needs a nested lambda. |

Rules:

* `(try)` returns `()`. `(try x)` is `x`.
* `try` drops the errors that `ignore-errors` drops. The same warning
  applies: it also drops a typo such as an unbound symbol. Run `elps lint`,
  and keep each guarded form small.
* Neither drops `internal-panic`, `step-limit-exceeded`,
  `step-budget-exceeded` or `context-cancelled`. These conditions stop an
  evaluation, and a fallback does not turn a stop into a value.
* The side effects of a form that signals stay.
* Like `ignore-errors`, it blocks tail-call optimization across the form.

For a deep read of data that can be missing, prefer `elpspath:??`. It
returns `()` when a step meets `()`, and still raises an error for a wrong
type, which `try` would drop.

### Host Panics (`internal-panic`)

If Go code called during evaluation — a builtin or special operator supplied
by the application embedding the interpreter — panics, the interpreter
recovers the panic and returns an error with the condition `internal-panic`.

That condition is deliberately **not** treated as an ordinary error.  A panic
means the host's Go code hit a bug (a nil dereference, an out-of-range index,
a failed invariant) and left its own data structures in an unknown state.
Letting a catch-all handler swallow it would make a genuine defect look
exactly like `(error 'my-condition "...")` and let the program keep running
on top of it.  So:

* `ignore-errors` does **not** suppress `internal-panic`; it propagates.
* `try` does **not** drop `internal-panic`; it propagates.
* the catch-all `condition` handler specifier does **not** match
  `internal-panic`.
* an error raised by a `with-cleanup` cleanup form does **not** mask an
  `internal-panic` from the body, even though it would replace any ordinary
  error there.  The cleanup still runs; the panic still wins.

The carve-out keys off a Go stack snapshot the interpreter attaches when it
recovers the panic — not off the condition name — so `(error 'internal-panic
"...")` written in lisp is an ordinary, containable condition.  Only a
genuine recovered panic escapes.

A handler that genuinely wants to intercept host panics must name the
condition explicitly:

```lisp
(handler-bind ((internal-panic (lambda (c &rest args)
                                 (debug-print "host code panicked:" args))))
    (risky-builtin))
```

The error also carries the Go stack captured at the panic site. Which Go
entry points and callbacks are recovered this way, how a host detects a
genuine panic, and how `elpscheck` builds differ are described in
the embedding guide (`docs/embed.md` in the repository).

### The Condition-System Contract

Macros that expand into `handler-bind` or `with-cleanup`, and hosts that embed
elps, can rely on the following guarantees. They are pinned by spec tests
(`lisp/condition_contract_test.go`), so changing any of them is a language
change.

1. **A handler's value is the form's value.** When a body form signals, the
   rest of the body is abandoned and the matching handler's return value
   becomes the value of the `handler-bind` form. With no error, the last body
   value is returned.
2. **Matching order.** Inner `handler-bind` forms are searched before outer
   ones. Within one form, the binding nearest the raised condition in the
   hierarchy runs: the condition itself, then its parent and so on, with
   `condition` last; bindings for the same type run in the order written (see
   "Condition hierarchy").
3. **Handler arguments.** A handler receives the condition symbol followed by
   copies of the values passed to `error`. `error` evaluates its arguments
   like any function; the handler receives the resulting values and does not
   evaluate them again. Mutating those copies
   never changes the error, so `rethrow` always re-raises the original data,
   with or without `:context`.
4. **Handler errors escape.** An error raised by a handler is not caught by the
   same `handler-bind`, only by an enclosing one.
5. **Custom conditions carry data.** Any symbol names a condition, and any
   value can be its payload. A structured payload (a sorted map, a list)
   reaches the handler intact, and an uncaught condition reaches the host with
   its name as the error's condition and its data as the error's cells.
6. **`ignore-errors` returns `()`** on any ordinary error, the last value
   otherwise, and `()` with no body. A caught error and a body that returned
   `()` look the same. A condition that stops an evaluation is not ordinary:
   `internal-panic`, `step-limit-exceeded`, `step-budget-exceeded` and
   `context-cancelled` propagate.
   **`try` returns the first value that does not signal**, and lets the last
   form's error propagate. A returned `()` is a success.
7. **`with-cleanup` never catches.** It returns the body value, runs its
   cleanup forms after the body (innermost `with-cleanup` first, before any
   enclosing handler), and lets the error keep propagating. A signalling
   cleanup form replaces an ordinary error.
8. **Error text is not stable.** An error's message may change in any
   release. Its condition is stable, and changing it is a documented breaking
   change. Code that must react to an error catches its condition and never
   compares its text.
9. **`internal-panic` is never swallowed by accident.** The catch-all
   `condition` does not match it, `ignore-errors` does not suppress it, `try`
   does not drop it, and `with-cleanup` never masks it. Only a handler that names `internal-panic`
   explicitly intercepts it. A condition forged with
   `(error 'internal-panic ...)` is ordinary.
10. **Deterministic.** Signalling and handling a condition gives the same value
   and the same step count in every fresh environment.

A macro can rely on these rules. For example, this one substitutes a default value for any ordinary error:

```lisp
(defmacro with-default (default &rest body)
  (quasiquote
    (handler-bind ((condition (lambda (&rest _) (unquote default))))
      (unquote-splicing body))))

(with-default 0 (parse-count "twelve"))
; returns 0 for any ordinary error, but an internal-panic still propagates
```

## Testing

Test files are named `*_test.lisp`. The Go runner `elpstest.Runner` runs
each registered test in a fresh environment.

The forms that define tests — `test`, `test-let`, `test-let*`, `benchmark`
and `benchmark-simple` — are core (`lisp:test`, …, elps#736). A test body is
code written in your package, like a `defun` body, so it sees your package's
names without qualification. The assertions (`assert=`, `assert-equal`,
`assert-nil`, …) stay in package `testing`: qualify them, or
`(use-package 'testing)` for the short names.

```lisp
(in-package 'my-app)
(defun add (a b) (+ a b))
(test "adds" (testing:assert= 2 (add 1 1)))
```

`(use-package 'testing)` and `testing:test` keep working: package `testing`
re-exports the core forms as the same functions.

Tests can only be defined while tests are running. The test harness installs
a test suite (the `testing` package, which `elps run`, the REPL and the test
runners load); where there is none — an embedding that does not load
`testing`, such as a production environment — evaluating a test form signals
`no test suite: test can only be used while running tests`. The forms cost
nothing to code that never evaluates one.

### Shared test helpers

Helpers shared by several test files go in files named `*_testhelpers.lisp`
in the same directory (the prefix must be non-empty: a file named exactly
`_testhelpers.lisp` is ignored, as are directories). The runner loads every
helper file, in sorted file-name order, into each environment it builds for a
test file, immediately before loading the test file. Every test gets a fresh
environment, so helpers load once per test environment: after the runner's
loader and setup when running a test or benchmark, and after the loader alone
in the discovery pass that lists a file's tests (that pass does not run
setup). The package in effect before each helper is restored after it, so a
helper may use `in-package` without changing the package the test file loads
in.

```lisp
; common_testhelpers.lisp
(defun double (x) (* 2 x))

; math_test.lisp
(use-package 'testing)
(test "double" (assert= 4 (double 2)))
```

If a helper file fails to load, every test in the directory fails and the
error names the helper's path. Helper files do not match `*_test.lisp`, so
test discovery skips them, and ordinary (production) loads never include them.
Go runners other than `elpstest.Runner` can apply the same rule with
`elpstest.TestHelperFiles(dir)` and `elpstest.LoadTestHelpers(env, testPath)`.

## Execution Limits

ELPS bounds evaluation with **context cancellation**, **step limits**,
**macro expansion limits**, **stack height limits**, an **evaluation
nesting limit** and a **tail-iteration limit**.  Context cancellation and step
limits are optional and impose negligible overhead when not configured; the
physical stack limit, the evaluation nesting limit and the tail-iteration
limit are on by default, as is the macro expansion limit.

None of them bound *total* memory: `Runtime.MaxAlloc` caps the sizes of data
containers constructed by builtin operations, not the sum across calls, so a loop that allocates many
smaller values is bounded only by whatever stops the loop.  A host that must
bound total memory has to do it outside the interpreter.

This section describes the limits as a Lisp program experiences them: what
each one bounds, its default, and the condition it raises. How a Go host
configures them (the `lisp.With*` options, `Runtime` fields and the `*Context`
evaluation methods) is described in the "Execution Limits" section of
the embedding guide (`docs/embed.md` in the repository).

### Command-Line Limits and Signals

`elps run --timeout 1s --max-steps 100000 file.lisp` sets a context deadline
and an evaluation step budget. Both flags default to **0 (unlimited)** for
compatibility; negative values are rejected. The timeout spans all file or
`-e` expression arguments, while each argument gets a fresh step budget.
Nested `load-file` calls share their enclosing argument's budget. Existing
stack, nesting, allocation and tail-iteration defaults still apply.

In `elps run` and `elps repl`, SIGINT (Ctrl-C during evaluation) or SIGTERM
cancels the evaluation context. The interpreter reports a one-line
`context-cancelled: context canceled` error, finishes output and exits with
status 1. A timeout reports `context-cancelled: context deadline exceeded`.
REPL JSON mode emits a single JSON error object. A second signal force-exits
if evaluation or cleanup cannot finish (status 130 for SIGINT, 143 for
SIGTERM). Cancellation is cooperative: native code must observe the context
to return promptly. Output already written to stdout/stderr is retained.

The separate `elps debug` runner does not use these flags or signal handling.

### Rendering Limits

Printing a value with `debug-print`, `format-string`, the CLI/REPL, error
reporting, or Go's `LVal.String`
renders at most **1024 nested values** along a path. A deeper subtree is
replaced by `#<depth-limit>`; a scalar at the boundary still renders normally.
Lists, vectors, sorted-maps, quoted values, error data and tagged values all
share this limit. Surrounding delimiters and later siblings are retained.
The outermost quote prefix does not consume a level.

```lisp
(set 'x 7)
(dotimes (i 1025) (set 'x (list x)))
(format-string "{}" x) ; 1024 list wrappers around #<depth-limit>
```

Cycles render as `#<cycle>`-style markers. Cycle detection runs before the
depth marker is substituted; cycles beyond that boundary can still be omitted
with the deeper subtree. Shared acyclic graphs (DAGs) render in full, including
each repeated occurrence, up to the output cap. A total work budget also bounds
traversal, cycle discovery, and retries, including work that emits no bytes.

All these render paths honour `Runtime.MaxAlloc` (10,485,760 bytes by default)
and evaluation context cancellation. `debug-print` (including separators and
its newline) and `format-string` raise an ordinary allocation error when the
output or work budget is exhausted, or a context cancellation condition when
cancelled. Error reporting (including condition data in error lines and stack
traces), top-level printing, and REPL output use `#<truncated>` on exhaustion.
Text that describes a failure (error messages, stack traces, CLI and REPL
diagnostics) renders under `max(MaxAlloc, 65536)` bytes: `MaxAlloc` caps the
data a program builds, and a small cap chosen for data must not blank the
sentence that explains why something failed. Values rendered for the program
itself keep `MaxAlloc` exactly. The marker is never printed in part; a cap too
small to hold it prints nothing. Error
condition data remains available unchanged to handlers.

`to-string` accepts only scalar strings, symbols, bytes, and numbers; it never
walks a container graph. Existing strings and symbols reuse their storage;
byte conversions and numeric output are allocation-checked. Both it and
`format-string` are subject to evaluation cancellation. Host callbacks such as
a native Go error's `Error` method remain host code and must cooperate with
cancellation themselves.

The markers are diagnostic output, not source that can be read back. The depth
and work limits remain active when evaluator limits are disabled. No source
form is rejected by this rule; sharing and cycles assembled at runtime cannot
be determined reliably by a static migration diagnostic.

### Allocation Limits

`WithMaxAlloc(n)` sets a size cap in **bytes** for newly built strings and
byte buffers, and in **elements** for newly built sequences and map entries.
A non-positive setting selects the default of 10,485,760. The cap measures
logical lengths, not Go heap usage. Object headers, spare capacity,
implementation scratch/conversion buffers, interpreter bookkeeping and
storage retained by existing values are not counted. For example, Base64
decoding limits the decoded result, not a possible temporary copy of its
encoded input. Hosts must bound input sizes and total memory separately.

The cap applies when an operation creates new backing storage. Returning an
existing string or bytes value, or a `slice` view of existing storage, can
return a value larger than the cap. A `slice` conversion that builds a new
string, bytes buffer or byte-element sequence must fit the cap. String lengths
and slice indices count UTF-8 bytes, not characters.

`cons`, `insert-index` and `insert-sorted` check the new sequence length;
`insert-sorted` rejects an oversized result before calling its comparator or
key function. `select` and `reject` count retained elements, so a large input
may produce a small allowed result. They stop when retaining another element
would exceed the cap; earlier predicate side effects are not rolled back.
`map` with a nil result type discards its results and has no output sequence
to cap, but its callbacks still consume evaluation steps.

Map construction counts distinct keys; repeated keys replace values without
adding entries. `assoc!` can replace an existing entry at the cap, but cannot
add one. `assoc` and `dissoc` copy the source map first, so that full copy must
fit even if `dissoc` would then remove an entry. `keys` checks its result
length. `copy` checks each backing container in the copied graph separately;
many small nested containers can still exceed the cap in aggregate. Immutable
string storage is shared. Allocation inside native copy hooks is the host's
responsibility.

`quasiquote` checks the final size of every list it constructs, including
nested lists and lists produced by splicing. Empty splices can make a large
template produce a small allowed result; staging slots are scratch, not
retained output. A whole-template `unquote` that returns an existing list
does not create new backing and may return a list above the cap. Unquotes
run left to right and stop at the first error or oversized output; earlier
side effects are not rolled back. A host-specific cap or dynamically
generated template cannot in general be checked by a source-only linter.

`format-string` checks the bytes emitted after substitution and brace
escaping, including the printed representation of nested values. With a cap
of 8, `(format-string "{0}{0}" "abcde")` signals an allocation error;
`(format-string "{{{{{{{{{{{{{{{{")` returns eight opening braces.
Allocation errors are ordinary catchable errors; checks occur before growing
the result beyond its cap.

For standard string helpers, `string:join` counts result bytes including
separators, and `string:split` counts output pieces. An empty separator splits
by UTF-8 rune; an empty input then produces no pieces. Unicode case conversion
can grow or shrink the byte length, so `string:uppercase` and
`string:lowercase` check the converted length. Unchanged strings reuse their
storage. Base64 encoding counts encoded bytes including padding; decoding
counts decoded bytes, excluding padding and ignored CR/LF in the input.
`string:repeat` with count zero returns an empty string; count one reuses the
input string storage. These cases do not allocate a repeated buffer and can
succeed even when the input is larger than the cap.

`json:dump-string`, `json:dump-bytes` and `json:dump-message` check the bytes
of the JSON document they build, after escaping and Base64 encoding, and
signal the same allocation error as `format-string` when it would exceed the
cap. A value that appears several times is serialized once per appearance, so
a list holding many references to one value counts each copy; this is what
bounds a document built by repeated doubling. The check runs before each
value, so the encoder stops within one value of the cap; that value's own
output (a string whose characters escape to `\u003c`-style sequences can grow
sixfold) may pass the cap briefly before the error is raised. The Go function
`libjson.Dump` has no runtime and is not capped.

### Context Cancellation

A host can bind an evaluation to a Go context, and `elps run --timeout` does
so with a deadline.

If the context is cancelled or its deadline expires during evaluation, a
`context-cancelled` condition is raised. The cancelled context also prevents
evaluation of a matching `handler-bind` handler or cleanup form, and
`ignore-errors` and `try` let the condition propagate. Handle this
failure at the Go entry point; naming the condition in Lisp does not restore
the context or reserve time for recovery code.

Cancellation is checked again before entering a function, macro or special
operator, including native callbacks. If evaluating the function position
or an argument cancels the context, the pending body does not run. This check
does not charge an additional evaluation step.
Cancellation first observed at the call boundary reports the caller's source
location. If first observed on entry to an interpreted body, it reports the
function's definition location.

The context is normally observed *between* evaluation steps, so a builtin
that blocks for a long time inside a single step can outlive the deadline.
A host sleep built on `libtime.BuiltinSleep` is the exception that is checked
explicitly: it waits on the context as well as on its timer, so it wakes on
cancellation and never sleeps past the deadline, raising `context-cancelled`
instead of returning nil when it is cut short.  With no context configured it
sleeps for the full duration it was given, up to the sleep length limit.  The `json:dump-*`
functions also poll the context while they serialize a value, so a large
document cannot outlive the deadline either.

### Step Limits

A step limit caps the number of evaluation steps in a **single top-level
evaluation**. Each entry to `Eval`, tail-recursion iteration, macro
re-expansion, and `dotimes` turn counts as one step. Each callback invocation
in `map`, `foldl`, `foldr`, `select`, `reject`, `all?`, `any?`, `stable-sort`,
and `insert-sorted`, each selected error-handler invocation, and each function
invocation in a threading pipeline also counts one step and checks
cancellation before running. This includes native callbacks that do not
evaluate any Lisp; expressions in a Lisp callback's body consume their own
steps as usual.

When the limit is reached, a `step-limit-exceeded` condition is raised.
An error handler or cleanup form shares that exhausted budget and cannot
continue evaluating Lisp until the host starts a new top-level evaluation.
`ignore-errors` and `try` let the condition propagate, as they do
`step-budget-exceeded` (below).

A step limit also bounds loops which neither recurse nor tail-call; stack
limits cannot see such loops. Cancellation is checked at their evaluation
and callback checkpoints.

It is not a time bound: a single step may run an arbitrary amount of work
inside a builtin.  (A host-provided builtin may charge the budget for its own
work, several steps per call; its overrun raises the same
`step-limit-exceeded` condition.)  **Context cancellation with a deadline is the only limit
here that measures elapsed time**, and it is what you want if the real
requirement is "give up after N seconds".

A host may also install a **shared step budget** that spans several top-level
evaluations (for example every request of one transaction). Steps are counted
exactly as above, the budget does not refill between evaluations, and
exhausting it raises a distinct `step-budget-exceeded` condition. When a step
exceeds both the per-evaluation limit and the shared budget,
`step-limit-exceeded` is reported.

### Macro Expansion Limits

When a macro expands into another macro call, ELPS limits the successive
expansions. This applies during ordinary evaluation and to `macroexpand`.
The default limit is 1,000 successive expansions. A self-expanding or
mutually expanding macro eventually returns an ordinary `macro expansion depth
exceeded` error.

`macroexpand-1` performs at most one outer expansion. `macroexpand` continues
while the outer result is another macro call; it does not recursively expand
every nested subexpression. `macroexpand-all` does; the successive-expansion
limit applies to each form's head chain, and its nesting is bounded by the
evaluator's nesting limit. Each actual expansion in its loop consumes one
step, including a Go-defined macro whose body does not call the evaluator.
A non-macro input adds no expansion step; `macroexpand-1` and direct Go
`MacroCall` retain their ordinary one-call accounting.
A macro that returns an ordinary function call
containing a new macro call starts nested evaluation when that result is run.
The evaluation nesting, stack and step limits bound that different shape.

The expansion limit counts a successive chain, not all macro calls in a
transaction, and does not measure the total size of generated code. Use a
step budget and context deadline to bound work across those chains; the
allocation limit remains a per-container cap.

### Stack Height, Nesting and Tail-Call Limits

ELPS distinguishes four things that a naive "stack limit" conflates.

**Physical stack height** is the number of frames actually on the call
stack.  This is the memory guard: unbounded *non-tail* recursion exhausts the
Go goroutine stack, which aborts the whole process with a stack overflow that
no `handler-bind` can catch.  It is bounded by default
(`DefaultMaxPhysicalStackHeight`, 25000) at roughly an order of magnitude
below the measured crash threshold, and exceeding it produces an ordinary,
catchable ELPS error.

It bounds *frames*, not evaluation depth — see below.

**Value nesting** is independent of evaluator nesting. Copying (`copy` and
Go's `LVal.Copy`), detachment, JSON dumping, Go conversion, structural equality,
quasiquote, macro stamping, package classification and template admission use
explicit heap stacks. Their default limit is **1,000,000 levels**
(`lisp.MaxValueDepth`), checked by a depth counter. A 100k-deep value completes;
a 3M-deep value raises an ordinary error containing
`value nesting depth exceeds maximum: 1000000`, catchable with `handler-bind`.
Copies and conversions return no partial result. Existing cycle handling still
applies; a long cycle may reach the depth limit before its back edge is discovered.

Depth counts traversed value edges, including internal array storage and
captured environments where visited, rather than printed delimiters alone.
A host can change the limit.

`format-string` does not check the value nesting depth: like `debug-print` and
every other render path, it truncates at the separate fixed 1024 levels and
writes `#<depth-limit>` for what lies below. Formatting a 100k-deep value and a
3M-deep value both succeed with the same bounded text. Printing a value is
never a depth error; the byte and work budgets still apply. Reader admission
and JSON parsing retain their existing input-depth limits. Copying elpspath
subtrees uses the default value limit; recursive path composition retains its
separate limit of 1024 iterator steps or copying-chain steps.

These limits concern values constructed at runtime, so source linting cannot
reliably determine whether a walk will exceed them; check dynamically built
inputs and handle the condition.

**Evaluation nesting** is how deeply the evaluator recurses into itself, which
is the true measure of Go stack consumed.  It is not the same as stack height
and is not implied by it: a call's arguments are evaluated *before* the call's
frame is pushed, so

```lisp
(identity (identity (identity ... 1)))
```

recurses through the whole evaluator while the physical stack height stays at
**zero**.  That is the exact shape the physical limit exists to stop and the
one shape it cannot see.  Nesting does not have to be written out by hand
either — a recursive macro generates it at expansion time from an integer, so
neither the parser's depth limit nor the source size bounds it:

```lisp
(defmacro nest (n)
  (if (<= n 0) 1 (quasiquote (identity (nest (unquote (- n 1)))))))
(nest 800000)   ; without the nesting limit: fatal error: stack overflow
```

Nesting is bounded by default (`DefaultMaxEvalNesting`, 100000), several times
below the measured crash threshold and well above the nesting an ordinary
recursion reaches before it hits the 25000-frame physical limit.  Exceeding it
raises a catchable `eval-nesting-exceeded` condition:

```lisp
(handler-bind ((eval-nesting-exceeded (lambda (c &rest args) 'too-deep)))
    (nest 800000))
```

A builtin that recurses in Go through the values it holds counts each level
against the same limit, because its levels use the same Go stack: a schema
validator counts each constraint it applies, and Lisp code that a validator
calls (a record's `:check`) nests on top of those levels.

**Tail-call iterations** count turns per **contiguous tail-call sequence**
at a single stack frame. The counter resets when that call returns; a new
call starts a fresh sequence, and nested calls have their own counters.
The default (`DefaultMaxTailIterations`, 1,000,000) bounds a runaway
sequence running in constant stack space.

Repeated calls that each return within that limit can still perform
unbounded aggregate work. **MaxSteps is the total-work bound** across such
calls within one top-level evaluation: nested returns do not reset its
budget. Neither limit is a time bound.

It is **not** a time bound.  A million turns of a trivial body costs a few
seconds, but turns say nothing about the work done per turn — a body that
conses onto a list or calls any O(n) builtin can run for minutes inside the
same turn budget:

```lisp
(defun grow (n acc) (if (= n 0) (length acc) (grow (- n 1) (cons n acc))))
(grow 60000 ())   ; 60,000 turns — well under the backstop — but ~17s
```

A step limit does not help here either, since an O(n) builtin call is one
step.  To bound elapsed time, use a context deadline (below).

**Logical (virtual) stack height** is the physical height plus every frame
elided by tail-call optimization.  It is a useful stack-trace diagnostic but
a poor limit, because its unit is *elided frames*, not loop turns: one turn
of a tail loop adds the length of the elided terminal chain, which is 2 for a
trivial body and more when the body nests terminal forms more deeply.  The
same numeric bound therefore permits a different number of iterations
depending on the shape of the loop.  It is **disabled by default**
(`DefaultMaxLogicalStackHeight`, 0); a host can opt in.

**Sleep length** is the one limit whose unit is wall clock rather than work.
Every limit above counts something the interpreter *does* — steps, frames,
turns, bytes, nesting — and a sleeping goroutine does none of them, so
a sleep was bounded by none of them at once and
`"9223372036854775807ns"` blocked for roughly 292 years.

A single sleep is capped at one hour (`lisp.DefaultMaxSleep`).  Over that
raises `sleep-limit-exceeded` **immediately**, without sleeping.  The standard
library no longer registers a sleep (see Standard library); these limits
apply to a host that registers `libtime.BuiltinSleep`, shown here as
`time:sleep`:

```lisp
(time:sleep (time:parse-duration "2h"))
; sleep-limit-exceeded: sleep of 2h0m0s exceeds the maximum 1h0m0s

(time:sleep (time:parse-duration "2h") :max (time:parse-duration "3h"))
; sleeps, because the caller said so explicitly
```

`:max` makes an unusually long sleep visible at the call site instead of
being an accident of arithmetic.  A host that does not trust the program can
set a ceiling `:max` cannot exceed with `lisp.WithMaxSleep(d)` — program
source may relax the default, only the host may relax the ceiling.

A sleep that would outlast the context deadline is also refused immediately,
with `context-cancelled`, rather than blocking until the deadline first: it
could not have completed, so waiting would only burn the budget the caller
has left to react in.  A sleep already under way is still interrupted if the
context is cancelled.

Note this bounds one call, not their sum — N sleeps just under the cap still
block for N times the cap.  A context deadline is what bounds total elapsed
time.

Tail calls run in constant stack space, subject to the tail-iteration and
execution limits above. When a form is itself in tail position, these parts
preserve tail position:

| Form | Tail position |
| --- | --- |
| `if` | The selected `then` or `else` expression. |
| `progn` | The last body expression, including a body of one expression. |
| `cond` | The last body expression of the selected clause. Tests are not tail positions; a matching bodyless clause returns `()`. |
| `let`, `let*` | The last body expression. Binding initializers are not tail positions. |
| `or`, `and` | The final argument, if evaluation reaches it. Earlier arguments are not tail positions. |

`and` still stops at the first falsey value and returns that value unchanged:
`(and)` returns `true`, `(and 42)` returns `42`, and `(and 1 ())` returns `()`.
Its final argument can call the enclosing function without growing the stack:

```lisp
(defun spin (n) (if (= n 0) 'done (spin (- n 1))))
(spin 500000)   ; constant stack space; evaluates to 'done

(defun process (n acc)
  (and (> n 0) (process (- n 1) (+ acc 1))))
(process 1000000 0)   ; constant stack space; evaluates to false
```

`when` and `unless` are special operators whose last body expression is in
tail position, like `if`'s branches. A `when` macro that expands into `if`
and `progn`, like the example in this guide, preserves tail position too.

**A tail call that CROSSES a `with-cleanup` is not optimized.** A frame that
still owes cleanup forms cannot be elided, so a recursion routed through the
bracket consumes stack per iteration:

```lisp
(defun crossing (n)
  (if (= n 0) 'done (with-cleanup ((release)) (crossing (- n 1)))))
(crossing 5000)     ; fine
(crossing 100000)   ; physical stack height exceeded maximum: 25001
```

This is inherent rather than a limitation of the implementation — the cleanup
has to run after the recursive call returns, so the frame must survive it — and
Common Lisp's `unwind-protect` behaves the same way. It matters because the
per-iteration acquire/release loop is the shape the operator most invites. Put
the bracket *outside* the loop where the resource allows it.

The block is scoped to that **one frame** and is not inherited by anything the
body calls. A tail-recursive function invoked from inside the body still runs
in constant stack:

```lisp
(defun spin (n) (if (= n 0) 'done (spin (- n 1))))
(with-cleanup ((release)) (spin 500000))   ; 'done — constant stack
```

**A tail call that crosses `handler-bind` is also not optimized**, even with
an empty binding list. Its frame remains available to handle errors from
the recursive call:

```lisp
(defun loop1 (n)
  (if (= n 0) 'done (handler-bind () (loop1 (- n 1)))))
(loop1 1000000)   ; physical stack height exceeded maximum: 25001
```

Keep the loop's recursive call outside the handler; handle each iteration's
work inside it, then let that handler frame return before recurring:

```lisp
(defun loop1 (n)
  (if (= n 0)
      'done
      (progn
        (handler-bind ((condition (lambda (&rest _) ())))
          (work n))
        (loop1 (- n 1)))))
```

As with `with-cleanup`, this restriction applies to the frame crossed by the
tail call: `(handler-bind () (spin 500000))` still uses constant stack.

Note also that the cleanup forms run under their own fresh per-frame budgets:
`MaxTailIterations` and `MaxHeightPhysical` are counted per frame and recover
as the stack unwinds, so cleanup work on an error path adds to what the
protected form already spent rather than drawing from the same allowance. Only
`WithMaxSteps` bounds the whole evaluation monotonically.

## Source minification

`elps minify file.lisp --map symbols.json` shortens identifiers with
deterministic, scope-aware renaming and records the renames in a JSON symbol
map. For its flags and the rules that decide which names are kept, see
`elps minify --help` and `docs/minify.md` in the repository.
