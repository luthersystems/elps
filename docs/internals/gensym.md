# Deterministic temporary symbols for Go macros

`lisp.NewGenSyms(args)` creates a generator for one Go macro expansion.
`args` is the argument list delivered to the macro's `LBuiltin`, containing
unevaluated forms. Each `Symbol(hint)` call returns a fresh, unquoted `LVal`
whose name is `hint@level@index`. The index starts at one and increases for
every call, including calls with different hints.

## Reserved namespace

The lexer in `parser/lexer/lexer.go` accepts Unicode letters, ASCII digits,
and `._+-*/=<>!&~%?$` in symbol words. Package qualification adds `:`.
It never includes `@` in a symbol. There is no escaped-symbol reader syntax
that bypasses this alphabet. Thus a symbol written by the user cannot have
the spelling of a generated name.

`@` is separate from `:`, so generated names take the ordinary lexical
lookup path. Hints containing `:` are rejected rather than creating package
qualifiers or keywords. Other hints, including empty hints and hints that
contain `@`, work; recognition reads the final two fields. The binding
operators accept these programmatically built symbols without applying the
reader's alphabet. Tests exercise `let`, `set`, lambda parameters and lookup,
as well as rejection by both ordinary and format-preserving readers.

These are ordinary symbols identified by spelling, not uninterned symbols.
Their rendered names can be inspected in expansions and errors, but are not
reader syntax. Printed expansions containing them cannot be read back as
source.

## Level and determinism

The constructor retains `args` without walking it. On the first `Symbol`
call, the generator computes:

```text
level = 1 + max(level of every reserved gensym in the argument forms)
```

The maximum is zero when none is present. Recognition accepts positive,
canonical decimal level and index fields, exactly the fields the generator
writes. Quoting does not hide a symbol: the walk follows the syntax's `Cells`
through lists, repeated quotes and other cell-bearing values. String contents
are text rather than symbol references. The walk is iterative, with a
stack-resident buffer. It first walks the arguments as a tree; argument forms
written in source are far below its 1024-node budget and allocate nothing.
An argument built at runtime that is cyclic or heavily shared exceeds the
budget, and the walk restarts with a seen set, visiting each container once,
so its cost is linear in the distinct nodes, never in the number of paths
(`TestGenSymsSharedArgumentIsLinear`). The walk charges no steps: it is Go
work bounded by the size of forms the program already holds.

The level stays fixed after the first call, and the argument pointer is
released. Keep argument forms unchanged while using the generator. Level
and index overflow panic instead of wrapping and reusing names. A generator
local to a macro needs no heap allocation itself; each `Symbol` allocates
only its name and `LVal`. No call reads or changes a runtime counter or
charges an evaluation step.

For a deterministic macro, the argument syntax and the order and hints of
its `Symbol` calls determine the expansion. Earlier evaluations, template
publication and VM forks do not affect those names. Tests compare rendered
expansions, evaluation results, errors and step counts in two fresh
environments with different histories and a template VM with yet another
history. `get-default` was the first macro to use this generator. Its
recorded results and step counts stayed the same, and its `macroexpand-1`
golden changed only `gen00000001`/`gen00000002` to `map@1@1`/`key@1@2`.
`get-default` has since become a special operator (luthersystems/elps#944),
so it has no expansion and binds no temporary names. The examples below
describe it as the macro it was.

## Capture argument and lazy expansion

Suppose an expansion B binds a temporary that could capture a reference to
a gensym g from another expansion. A reference to g must appear within B's
binding scope to make that capture observable. B builds that scope from its
own template, including its fresh temporary names, and its argument forms.
If its arguments mention g, B's level is greater than g's level, so B's
temporary names differ. If its arguments do not mention g, shadowing g in
that scope has no observable effect. Within one expansion, indices
distinguish its temporary names. Reader-produced user symbols cannot match
the reserved namespace.

ELPS expands macros lazily during evaluation. A call introduced by an
expansion is expanded later, as a separate expansion. There is no temporal
expansion-depth counter. For the user-written call:

```lisp
(get-default m k (get-default m2 k2 d))
```

both calls use level 1. Neither call's original argument forms contain a
reserved gensym. On a miss, the inner call may bind the same temporary
spellings as the outer call. Its arguments `m2`, `k2` and `d` reference none
of those outer temporaries, so the shadowing is unobservable and evaluation
is correct. The regression test checked both expansions and the result
while `get-default` was a macro, and still checks the result.

When a Go macro explicitly passes its own `tmp@1@1` reference into a nested
Go macro, that reference is present in the nested macro's arguments. Its
generator therefore starts at level 2. The test macros bind 42 in the outer
scope and -1 in the inner scope using the same hint; the passed reference
still evaluates to 42, proving that the levels prevent capture.

## Limits and compatibility

Use one generator per expansion, with temporary bindings and their
references scoped to that expansion. Separate generators can mint equal
names for equal inputs. These names are unsuitable as globally unique
identifiers, persistent package bindings or freshness tokens compared
across independent expansions.

The capture argument concerns explicit syntax references. It does not make
macros hygienic when they manufacture references from strings, retrieve
reserved names from hidden runtime data, or inject code whose free
references are absent from the argument syntax. Native payloads, including
sorted-map backing data and captured environments, are not syntax cells
and are not inspected. Go code can construct any symbol spelling, so the
namespace reservation is a macro-authoring contract, not a security
boundary. Qualify generated core operator names and bind generated
temporaries before referencing them; this generator does not resolve other
free names in a macro's template.

The Lisp `gensym` builtin, `LEnv.GenSym` and `Runtime.GenSym` keep their
existing `genNNNNNNNN` scheme, but the numbers they return change. Each call
still advances one runtime counter, but `get-default` no longer draws from it
(it took two names per expansion), so any `gensym` after a `get-default`
expansion now returns a lower number than before: `(gensym)
(get-default (sorted-map) "a" 0) (gensym)` returned `gen00000004` and now
returns `gen00000002` (`TestGetDefaultLeavesGenSymCounter`). A program that
prints or stores gensym names sees the difference, so peers that must agree
on output take this change together. The change was chosen over fake counter
calls that would keep the old numbers. Lisp macros, and Go macros still using that API,
can still collide with a user symbol of the same spelling. Changing the Lisp
API is outside this change.

## Core macros

`trace`, `curry-function`, `deftype` and `benchmark-simple` name their
temporaries as `NewGenSyms` does, through `LEnv.macroTemp`, which differs in
two ways. It charges one step for each argument node past the 1024-node
budget, because elps expands a macro call each time a function body runs, and
a `curry-function` over a large quoted list would otherwise do work that no
step limit bounds. And it returns an ordinary error, not a panic, for an
argument symbol of the highest level, which typed JSON can load.

A fixed name would be cheaper, but it is wrong for these macros. Each puts
forms the caller wrote inside the scope of its temporary. A Lisp macro can
take the temporary out of one expansion and use it in the arguments of
another, and the second expansion would capture it
(`TestInternalNamesHygiene`). The `testing` asserts evaluate the caller's
forms outside the `let` that binds their temporaries, so they do use fixed
names, `expected@0@1` and `actual@0@1`. `NewGenSyms` never writes level 0, so
the two kinds of name cannot meet.

The limits of `NewGenSyms` apply to these macros too: separate expansions can
share a name, and a printed expansion cannot be read back. The runtime
counter gave neither limit, at the price below.

## Recognizing a generated name

`lisp.ParseGenSym(name)` says whether a name is spelled as one of elps's
generators spells it, which generator, and its hint. It exists for a host that
saves or compares macro-expanded code. Such a host must treat a generated name
apart from one an author chose: the number in `gen00000012` changes when
unrelated code calls `gensym` first, so a saved copy stops matching. Substrate
kept its own copy of the spelling rules for this, and a change here would have
broken that copy with no error. `ParseGenSym` uses the constants and the parser
that write and read the names in elps.

The two kinds are apart because a host does different things with them. A
`CounterGenSym` depends on what ran before, so its number means nothing outside
the runtime. An `ExpansionGenSym` depends only on the macro call, so it is the
same in each run, but two expansions can share it.

`ParseGenSym` reads only the spelling, which has two limits:

- An author can write `gen00000001` in source. Only the `@` names are
  reserved. If a host ignores the number in each `CounterGenSym`, it also
  misses an edit that changes only that number, such as a call of
  `gen00000001` that becomes a call of `gen00000002`.
- A Go macro can build a temporary by hand under any name. `ParseGenSym` does
  not know those.

Comparing code by its bindings, and not by its spelling, would remove the first
limit. That was built and dropped (luthersystems/elps#1099): it took about 500
lines to catch an edit that needs a name nobody is likely to choose.

## Who may move the gensym counter

Only the Lisp `gensym` builtin. A program can print or store what `gensym`
returns, so every internal use of the counter is visible to programs: when
elps took one name more or fewer, later names changed, and peers that must
agree on output had to upgrade together. That happened for `get-default` and
for `s:bool`, and it happened once more, for every macro and validator, when
this rule was made. A Go macro names its temporaries with `NewGenSyms`. A value elps
builds, such as a validator, takes its number from `Runtime.GenInternalID`.
`TestOnlyGensymMovesTheCounter` checks the
source, because a behavior test cannot see a macro nobody has written yet.

## Names of unnamed functions

A lambda's identity is `_fun12` and a validator's is
`_validation_fun_00000002`. Tail calls and the name tables compare these, so
each must be unique in its runtime, and a count is the cheapest way. But the
lambda's count is the environment ID, which every call and every `let`
advances. While error text and `error-stack` showed it, no release could make
one environment more or fewer without changing output. `get-default` took an
ID it did not need to avoid that.

Text now shows `lambda` or `validator`, from `internal/funname`. The
alternatives were worse: a name from the source position changes when someone
edits the file and repeats on one line, and a name from the code repeats for
equal functions and costs a hash of each one. `TestUnnamedFunctionNames`
runs a program after different amounts of other work and compares its text.
The debugger and the profiler still show the number. They need to tell two
lambdas apart, and a program cannot read their output.
