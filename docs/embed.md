# Embedding lisp

The elps project is intended to be used as an embedded language, allowing
programs to be extended easily and dynamically.

**API stability.** elps keeps a Go or Lisp API backward compatible once a
tagged release (`vX.Y.Z`) contains it. An API on `main` that no tag contains
can still change or be removed without notice, so pin a tagged release.

## Usage

To initialize a new environment set its Reader and load the packages you that
want to be accessible.

```go
env := lisp.NewEnv(nil)
env.Reader = parser.NewReader()
lerr := lisp.InitializeUserEnv(env)
if !lerr.IsNil() {
   log.Panicf("initialization error: %v", lerr) 
}
lerr = lisplib.LoadLibrary(env)
if !lerr.IsNil() {
    log.Panicf("stdlib error: %v", lerr)
}
```

InitializeUserEnv loads the base language package, lisp.  The remaining
packages in the standard library are loaded through the
`lisplib.LoadLibrary(env)` function call.  If there are packages in the
standard library which should not be accessible use an alternative function or
write your own library loader using the LoadLibrary source code as a reference.

### Evaluating expressions

Lisp code can be 'loaded' (parsed and evaluated) using the `env.Load` family of
functions.

```go
ret := env.LoadString("code.lisp", lispcode)
if ret.Type == lisp.LError {
    // handle an error
}
```

Instead of repeatedly parsing code, the TextLoader function can return a
function that efficiently loads parsed expressions multiple times.

```go
fn, err := lisp.TextLoader(parser.NewReader(), "code.lisp", strings.NewReader(lispcode))
if err != nil {
    // handle parse error
}
lerr := fn(env)
if lerr.Type != LError {
    // handle execution error
}
```

### Parse once, load many: sealed Programs

An embedder that caches parse results (for example, keyed by a hash of the
source) should cache `lisp.Program` values rather than raw `[]*lisp.LVal`
slices.  A `Program` is an opaque handle produced where the parse happens —
`env.ParseProgram`, `lisp.ReadProgram`, or `lisp.ReadLocationProgram` — and
consumed by `env.LoadProgram` / `env.LoadProgramContext`:

```go
p, err := env.ParseProgram("code.lisp", "code.lisp", strings.NewReader(lispcode))
if err != nil {
    // handle parse error
}
ret := env.LoadProgram(p)
if ret.Type == lisp.LError {
    // handle execution error
}
```

Because `Program` exposes no accessor for its expressions, a cache built on
it cannot hand raw AST nodes to callers — the aliasing bugs that come from
sharing `*lisp.LVal` pointers between caches and environments are ruled out
at compile time, at zero runtime cost.  Deep-copy machinery for code that
genuinely needs the AST (tooling, serialization, transfer between runtimes)
exists in-kernel (`detach`, returning hermetic deep copies) but is
unexported until a real embedder consumer materializes.

The guarantee runs in both directions.  Outward, `Program` seals the
parse/cache boundary so AST nodes cannot *escape* to the embedder.  Inward,
the constructors establish the hermetic seal (`docs/internals/sealed-ast.md`) on the
expressions they admit: reader output that is not already sealed throughout
— a format-preserving parser, a caller-written `Reader` — is privately
copied and sealed, and output the seal cannot protect (reference types,
function values) is rejected with an error (elps#394).  A cached `Program`
is therefore always safe to load from many environments — see the `Program`
godoc for details.

### Caching `load-file`: `Runtime.LoadCache`

`Program` covers the parse/load path an embedder drives *directly*.  It does
not cover `load-file`, which is how a lisp program loads its own sources: that
path runs through `Runtime.Reader`, and before elps#368 the only place to put
a cache in front of it was a custom `lisp.Reader` — which means taking custody
of `[]*lisp.LVal` and handing the same nodes to every environment.

`Runtime.LoadCache` is the elps-owned hook for that.  The embedder supplies
policy; elps keeps the data:

```go
type LoadCache interface {
        Load(key string) (*lisp.CachedSource, bool)
        Store(key string, src *lisp.CachedSource)
}
```

A `*lisp.CachedSource` is opaque in the same way a `Program` is: only elps
mints one, and no exported member yields a `*lisp.LVal`.  A minimal cache is a
map behind a mutex; a real one is usually bounded by size or age.  Install it
before loading anything:

```go
env.Runtime.LoadCache = myCache // any type implementing lisp.LoadCache
```

Every `Load*` entry point then consults it — `LoadFile`, `Load`, `LoadString`,
`LoadLocation` and their `Context` variants, which is to say the `load-file`
builtin as well.  On a miss elps reads the stream, derives the key, parses,
**seals** the result through the same admission `Program`'s constructors use,
stores it, and hands the sealed tree to the load.  On a hit elps hands that
same sealed tree to the next environment **by reference** — no copy, no walk.

What makes the alias legal is that elps owns the AST type: the cached tree is
sealed throughout, lisp-level writes through it raise `modify-literal-error`,
the evaluator's own metadata writes skip sealed nodes (so an attached debugger
needs no private copy), and checked builds re-verify the tree's fingerprint
after every load.  See `docs/internals/sealed-ast.md` §2.9.

Notes for implementers:

- **The key is elps's.**  It is derived from the source bytes *and* the
  stream's name and location.  Keying on content alone — which an embedder
  cache typically does — makes two files with identical text share an entry,
  and the served tree carries the first file's parse locations, so errors
  raised from the second name the wrong file.
- **`Load` must be honest.**  An entry returned under a key it was not stored
  under is treated as a miss, not trusted.
- **`Store` may refuse.**  elps never assumes a stored entry is later
  loadable, so eviction needs no coordination.
- **Concurrency.**  A cache shared by `Runtime`s on more than one goroutine
  must have concurrency-safe `Load`/`Store`.  The entries themselves are
  immutable, so nothing else needs locking.
- **The key binds the producer, not just the input.**  Besides the bytes,
  name and location, the key folds in the identity of the `Reader` that parses
  them (its Go type, or `ReaderIdentity()` if the reader implements it) and
  which method — `Read` vs `ReadLocation` — is in use.  Without this, two
  Runtimes with different `Reader`s sharing one cache served each other's
  parses, a swapped `Runtime.Reader` re-served the stale parse, and `Load`
  (`Read`) and `LoadLocation` (`ReadLocation`) collided on the same
  `(name, "", src)` tuple.  Reader identity defaults to the Go type, so many
  Runtimes each holding their own `parser.NewReader()` of the same type still
  share entries; a reader that varies its parse behind one Go type distinguishes
  itself by implementing `lisp.ReaderIdentity`.
- **`ReaderIdentity`/`Load`/`Store` must not re-enter the load path.**  A cache that warms
  itself by loading is defended against — the re-entrant load is treated as a
  miss and parses without the cache — but relying on that gives up caching for
  the warmed load, so do the warming outside the hook.
- **Cache-hook panics fall back to uncached work.** A failing identity hook
  skips lookup and storage for that load. A failing lookup is a miss; a
  failing store leaves the parsed program usable. Diagnostic writes to
  `Stderr` are best effort and a panicking writer is not retried. Reader,
  input-stream and library panics instead return a marked `internal-panic`
  error with the Go stack. Checked-build ownership and seal violations
  remain hard failures throughout these paths.
- **A `Reader` must not retain and later mutate the nodes it returned.**  On
  the zero-copy fast path (a reader whose output is already sealed throughout)
  admission stores the reader's own nodes, so a reader that keeps a reference
  and writes through it (in Go — the seal stops lisp-level writes, not
  `v.Cells[0] = x`) corrupts the shared cached tree.  This is the same residual
  the seal design carries for all embedder Go code; checked builds
  (`-tags elpscheck`) re-verify each cached tree's fingerprint after every load
  and catch it, production builds do not.
- **The `[]*lisp.LVal` a `Reader` returns is not retained**, so reusing one
  output slice per call is safe.  Admission clones the slice header (and
  clamps its capacity) before an entry keeps it.  Without that clone a reader
  that refilled its buffer on the next parse silently rewrote the *previous*
  file's cache entry — every root in it still sealed and still matching its
  own fingerprint, so only an entry-level check can see it.
- **A `Reader` that returns `""` from `ReaderIdentity()` disables the cache**
  for its own loads: they parse every time.  An empty token states nothing,
  and two readers returning it would be declared interchangeable producers and
  would serve each other's parses.
- **A nil `LoadCache` changes nothing.**  With no cache installed the load
  path is exactly what it was before the hook existed — the reader receives
  the caller's own `io.Reader`, unbuffered, and admission allocates nothing.
  (`BenchmarkReadProgramAdmit` and `BenchmarkTextLoaderAdmit` hold that to
  account; the claim is about the `Load*` family *and* about the
  `lisp.Program` constructors, which share the same admission walk.  What
  those constructors newly *reject* is a separate matter — see below.)
- **Not every parse is cacheable, and un-cacheable is not a load failure.**
  A `Reader` that returns a reference type, a `nil` node, a node the seal
  cannot cover, a literal carrying a `Native` payload the seal cannot vouch
  for, or simply more nodes than the cache admission's budget (counted both
  as distinct nodes and as unfolded size), produces a parse that is
  handed to that one load and never stored.  The load itself behaves exactly
  as it would with no cache installed — a cache is an optimization and must
  never turn a working program into a broken one.
- **Node sharing is admitted.**  A `Reader` that interns symbols, constants or
  whole subexpressions returns a DAG, which is an ordinary memory
  optimization; it is cached and aliased normally.  What the cache measures is
  not whether anything is shared but the **unfolded** size — the number of
  nodes an evaluation walks, counting a shared subtree once per path — which
  admission computes exactly, in time linear in the *distinct* nodes.  A
  heavily interned very large source is simply over budget (above), so it
  loads uncached.
- **Two shapes are a hard load error instead**, because they are unsafe to
  *evaluate* rather than merely unshareable: reader output containing a cycle,
  and sharing whose unfolded size is astronomical (4.3e9 node evaluations —
  reachable only by sharing that multiplies, and never by a program that
  finishes).  Both are refused with "reader output is not a finite tree".
- **The node budget is the cache's alone.**  `lisp.ReadProgram`,
  `lisp.ParseProgram` and `lisp.TextLoader` impose no limit on how many nodes
  a `Reader` may return, and never did; only cache admission does, because
  only a cache entry is aliased into unboundedly many environments.

#### What `ReadProgram` / `ParseProgram` / `TextLoader` newly reject

The bullet above says a nil `LoadCache` changes nothing, and for the
`Load*` family that is exact.  The `lisp.Program` constructors are the other
half of the same admission, and they are **not** unchanged: they run the same
walk with no cache installed, so a few `Reader` outputs that used to be
accepted now return an error.  Every one of them was a latent crash or a
silently-shared mutable node; none can be produced by a parser in this
repository.  Migrating an embedder `Reader` means checking this list:

| Reader output | before | `ReadProgram` / `ParseProgram` | `TextLoader` |
|---|---|---|---|
| a `nil` node (root or cell) | panic (nil dereference) | error: *reader output contains a nil expression* | same |
| a cycle | unbounded recursion, Go stack overflow | error: *not a finite tree* | same |
| nesting past 100,000 | Go stack overflow | error: *not a finite tree* | same |
| a `Native` payload on a sealable node (`LInt`, `LString`, `LSymbol`, `LSExpr`, …) | accepted | error: *cannot admit … carrying a native payload* | **accepted** |
| a reference type (bytes, map, array, native) | error | error (unchanged) | error (unchanged) |
| node sharing (interning), any size | accepted | accepted | accepted |
| one very large expression | accepted | accepted | accepted |

The `Native` row is the only one where a previously *working* program
changes, and it is confined to the two constructors that hand every
environment the **same** tree.  `TextLoader` gives each load `expr.Copy()`, so
nothing is newly shared there and the payload is tolerated: `Native` is the
only exported per-node slot an embedder's `Reader` has (`source` and the
tooling record it carries are unexported), so a `Reader` that annotates nodes has
nowhere else to go.  A `Program` cannot make the same allowance — the seal is
the only thing standing between environments, and the seal cannot vouch for
what is on the other end of an `interface{}`.

On the cache path none of these is a load failure except the cycle and the
unbounded-sharing case: an un-admissible parse is handed to that one load and
never stored.
- **The guest can mint entries.**  `load-string` and `load-bytes` are builtins,
  so semi-trusted phylum source populates the cache too — retention bounds must
  account for guest-driven loads, not only host call sites.

### Migration hazard: installing a cache can change lisp semantics

Installing a `LoadCache` in front of a **non-sealing** `Reader` can change the
behaviour of previously-working lisp code, so treat it as a migration step, not
a transparent optimization:

- Admission's copy path runs `SealAST`, so a guarded in-place mutation —
  `(stable-sort < <literal>)`, `(append 'vector <literal>)`,
  `(slice 'vector <literal>)` — that succeeded against a reader that did not
  seal begins raising `modify-literal-error` once the cache is installed.  The
  standard parser already seals, so its callers see no change; a
  format-preserving parser or a hand-written `Reader` are the ones affected.
- The zero-copy hit is **conditional**: a wrapping `Reader` that synthesizes
  even one node forces the whole file down the copy-and-seal path.
- With a cache installed the stream is drained with `io.ReadAll` before parsing,
  so a streaming `Reader` that delivers a full program and then a non-EOF error
  succeeds cache-less but fails with a cache.

### Sealing a host package

A host that ports part of a package to Go reads that package's globals and
calls its helpers in Go. A Lisp program that then rebinds one of those names,
with `(set 'router:x ...)` or a `defun` inside `(in-package 'router)`, changes
what later Lisp sees but not what the Go code does, so the package stops
agreeing with itself. elps seals its own `lisp` package against such writes
for the same reason; `Package.Seal` gives a host that seal for its packages:

```go
pkg := env.Runtime.Registry.Package("router")
if err := pkg.Seal(nil); err != nil { // nil policy: refuse every Lisp write
	return err
}
```

After the call, `set`, `set!`, `defun` and `defmacro` of a `router:` name (or
of an unqualified name while `router` is the current package), a new export
from `router`, and a `use-package` into `router` all fail with
`cannot rebind sealed package binding: router:name`. Go writes (`PutGlobal`,
`Update`, `Package.Put`, `BindBuiltins` with `Shadow`) still succeed: the host
owns the package. Lexical bindings that share a name, a user package's own
copy of an imported name, and re-exporting an existing export are not writes
to the package and are not affected. The package's own Lisp functions are
not exempt: a function runs with its package current, so a `defun` in
`router` that does `(set 'counter ...)` fails once `router` is sealed; keep
such state in Go or in an unsealed package. A package is sealed once:
`Seal` returns `ErrPackageSealed` on a sealed package, the `lisp` package
included, so no later caller can loosen a seal.

A non-nil `SealPolicy` decides each write instead. elps calls it before the
write with a `SealViolation` (package, unqualified name, and whether the write
binds, exports or uses a package); an error result refuses the write and is
returned to the Lisp caller, and any other result lets the write go ahead.
elps asks the policy only about writes that would happen: a `set!` of an
unbound name, a write to `true` or `false`, a malformed name, an `export` with
an invalid argument, and a `use-package` that changes no binding never reach
it, and a `use-package` of several packages asks about all of them before it
uses any. A checker can so record every rebind of a program and still let it
load:

```go
pkg.Seal(func(env *lisp.LEnv, v lisp.SealViolation) *lisp.LVal {
	_, bound := env.Runtime.Registry.Package(v.Package).Symbol(v.Symbol)
	report(v, !bound) // !bound: the write adds a name
	return nil
})
```

The seal is part of the package: a template keeps it, policy included, in
every VM it makes, and so does package admission. One policy therefore serves
VMs on several goroutines; it must keep any state per VM (`Runtime.SetVMValue`)
or synchronize it. It charges no step.

## Writing Functions

Programs embedding elps can write functions in Go which can be loaded into
packages, bound under a given symbol.

### Go functions run in their own package

**Breaking change (elps#736).** A Go builtin or Go macro registered in any
package other than `lisp` now runs with **its own package current**, like a
Lisp function defined in that package. Before, it ran in whatever package its
caller had current. The caller's package is restored when the builtin returns,
fails, panics, or hands back a terminal expression, so a library builtin
cannot change the caller's package or resolve a global name in it. Core `lisp`
builtins, macros and all special operators are unchanged: they are the
language and act in the caller's package. There are no exceptions.

Only the **package** switches. A builtin still receives the caller's `env`,
so a lexical lookup still sees the caller's lexical scope: `env.Get` of a
`let`-bound name the caller passed finds the caller's binding, while a
global name resolves in the library's package — a mix no Lisp function can
produce. Likewise an expression a builtin hands back with `env.Terminal` is
evaluated in the caller, after the switch is undone, exactly like a macro
expansion. Both are reported by `elpsownpkg` (below); avoid them in favour of
values.

The rule is the one ELPS applies to every name: **a name resolves in the
package of the code doing the lookup** (see "Where a name resolves" in
`docs/lang.md`). ELPS symbols are plain names resolved at run time, unlike
Common Lisp's interned, package-carrying symbols or Clojure's compile-time
namespace resolution, so where the lookup happens decides what a name means.

What this means for a builtin you write:

- **Any global name it resolves resolves in its own package.** `env.Get`,
  `env.GetFun`, `env.GetFunGlobal`, `env.PutGlobal`, `env.Eval*`,
  `env.Load*` and `env.Lambda` all act in the builtin's package, not the
  caller's (lexical names excepted, as above). A package created with `DefinePackage` or `elpsutil.PackageLoader`
  does not import `lisp`, so an unqualified `set` or `+` evaluated there is
  unbound: qualify it (`lisp:set`).
- **Take values, not names.** Accept a function value rather than a quoted
  symbol; the caller evaluates it in its own package. `env.FunCall` on a
  caller's function is fine — that function runs in its own package.
- **To bind or evaluate in the caller, write a Go macro.** The macro runs in
  its own package, but its expansion is evaluated where the caller wrote it,
  so an expansion built from qualified core forms (`lisp:set`, `lisp:lambda`)
  acts in the caller's package. Use `elpsutil.MustTemplate` and
  `elpsutil.FunctionDoc` as shown in [Writing a Go macro](#writing-a-go-macro).
- **Name a fixed package explicitly.** A builtin that must work in some
  package (a loader that starts in `user`, say) switches to it by name with
  `env.InPackage` and restores it itself.
- **Calling another builtin's Go code directly** (`LBuiltinDef.Eval`, or a
  builtin value's `Builtin()`) bypasses the switch; it runs in whatever
  package is current at that point.
- **Special operators are syntax.** They receive the caller's unevaluated
  forms and lexical environment and never switch. Define them only in `lisp`;
  a library should use a function or a macro. elps itself defines none
  outside `lisp` (`TestNoLibrarySpecialOps`).

What moved as a result: `help` is core (`lisp:help`; `help:help` is gone, with
no alias; the `help` package keeps `help-package`, `help-package-symbols` and
`help-packages`, now ordinary functions, so their argument is evaluated: the
documented `(help-package 'math)` is unchanged, but an unquoted
`(help-package math)` now evaluates `math`), and `test`, `benchmark`, `test-let`, `test-let*` and
`benchmark-simple` are core forms that raise `no test suite` where the
`testing` package is not loaded. Package `testing` re-exports them, so
`(use-package 'testing)` and `testing:test` keep working.
`libtesting.TestSuite.Ops` is deprecated (it returns lisp's definitions), and
`Ops`/`Macros` now return `[]lisp.LBuiltinDef`.

**Enforcement.** The `elpsownpkg` analyzer (package
`github.com/luthersystems/elps/elpsvet/ownpkg`, importable into your own
`go/analysis` multichecker) reports package-sensitive operations inside a
library builtin: `Eval*`, `Load*`, `Lambda`, `Terminal`, `InPackage`, reads
of `Runtime.Package`, and symbol lookups that are not literal qualified names.
Suppress an intended one with `//elpsvet:allow-ownpkg <justification>`.

### Native payload analyzers

Package `github.com/luthersystems/elps/elpsvet/nativepayload` holds two
analyzers for your own `go/analysis` multichecker. Build them with your
module's settings:

```go
analyzers := []*analysis.Analyzer{
	nativepayload.New(nativepayload.Config{
		Name:         "nativepayload",
		AllowMarker:  "mytool:allow",
		AllowedTypes: map[string]string{"example.com/dec.Decimal": "<audited reason>"},
		ExemptCalls:  []string{"example.com/m/rpc.ProbeContextCapture"},
		HideDynamic:  true,
	}),
	nativepayload.NewDurable(nativepayload.DurableConfig{
		Name:            "durablenative",
		Module:          "example.com/m",
		TransientMarker: "mytool:transient",
	}),
}
```

| Analyzer | Reports | Your settings |
|---|---|---|
| `New` (`elpsnativepayload`) | A native payload that a template cannot publish safely | Extra audited types, calls that exempt a builtin, the allow marker (justification of `AllowMinWords` words, default 3), the fix text, and whether interface-typed payloads are reported (`-anypayload`) |
| `NewDurable` (`elpsdurablenative`) | A native payload type with no `libjson.DurableCodec[T]` value and no transient mark, and a `libjson.NewFrozenDurableRegistry` call that leaves out a codec of your module | The module path and the site marker |

A codec counts only when your module declares it. To use an elps codec,
re-declare it in your module, for example
`var TimeCodec = libtime.DurableTimeCodec.WithName("m:time")`, and list it in
your registry. Mark a type transient with a documented `TransientNative()`
method on the type. For a type of another module, put `//<TransientMarker> <reason>` at
the construction. Each analyzer sees only the natives your module builds.

### Per-VM settings

A builtin keeps Lisp-controlled modes and per-VM metadata in runtime
settings. It must not keep them in Go closure or receiver state. A template
shares each approved builtin's Go function with every VM it mints, so state
hidden there leaks between VMs (luthersystems/elps#678). `Serializer.setMode`
(`lisp/lisplib/libjson/json.go:720`) is the in-repository example: it stores
the JSON modes on the calling VM's runtime.

| Method | Purpose |
| --- | --- |
| `Runtime.Setting(name) (bool, bool)` | Reads a boolean setting and whether it is set. |
| `Runtime.SetSetting(name, value bool)` | Sets a boolean setting. |
| `Runtime.SettingValue(name) (any, bool)` | Reads a value setting and whether it is set. |
| `Runtime.SetSettingValue(name, v any) error` | Sets a value setting. Returns an error for a type that is not allowed. |
| `Runtime.DeleteSettingValue(name)` | Removes a value setting. Removing an unset name does nothing. |

Boolean and value settings are separate namespaces, so one name can hold
both. Settings are Go API only. Lisp code reaches a setting only through a
builtin that reads or writes it.

All settings follow the same template rules:

- `NewTemplate` publishes the source runtime's settings.
- Every VM that `Template.NewVM` mints starts from the published settings.
- A write in one VM is seen by no other VM, by the template, or by the source.
- A write to the source after `NewTemplate` returns does not change the template.
- A cold runtime has no settings.

VMs share stored values without copying them, so a value setting must be
immutable. `SetSettingValue` accepts the payloads that template publication
shares without a host policy, plus a copied byte slice:

| Go type of `v` | Treatment |
| --- | --- |
| A scalar kind: `bool`, `string`, an integer, float or complex kind, named types included | Stored as given. `SettingValue` returns the same dynamic type. |
| Exactly `[]byte` | Copied on set and on every read. Nil and empty slices read back with length zero. |
| A struct value that embeds `templatepolicy.Marker` | Stored as given. Embedders cannot mark their own structs. They can store a marked value that an ELPS API returns, such as the payload of `libtime.Time`. |
| Anything else: nil, any pointer, unmarked structs, maps, slices other than `[]byte`, arrays, channels, functions, `uintptr`, `unsafe.Pointer` | Rejected. The setting is unchanged. |

A payload that only `TemplateWithNativePolicy` admits cannot be a value
setting. Store an immutable scalar form of it instead, such as an id or
encoded bytes.

A VM reads the template's value map until its first value write copies it,
so `NewVM` does no per-VM work for value settings.

Record a string while the program loads, and read it in a VM:

```go
if err := source.Runtime.SetSettingValue("program:id", "example-v1"); err != nil {
    return err
}
tmpl, err := lisp.NewTemplate(source, lisp.TemplateWithBuiltinPolicy(approveAuditedBuiltin))
if err != nil {
    return err
}
vm, err := tmpl.NewVM()
if err != nil {
    return err
}
v, ok := vm.Runtime.SettingValue("program:id")
id, _ := v.(string) // "example-v1"; ok is false in a cold runtime
```

### Per-VM Lisp values

Keep per-VM state that holds Lisp values in VM values. A VM value can hold
any Lisp value: a function, a closure, a list or a sorted map that Lisp code
changes in place with `assoc!`. A package global can hold the same values,
but Lisp code can then reach it by a qualified symbol. Lisp code has no
symbol for a VM value. Only Go code that you provide reads or writes it.

| Method | Purpose |
| --- | --- |
| `Runtime.VMValue(name) (*LVal, bool)` | Reads a VM value and whether it is set. An unset name reads `()` and `false`. |
| `Runtime.SetVMValue(name string, v *LVal)` | Sets a VM value. Stores `v` itself, not a copy. A nil `v` stores `()`. |
| `Runtime.DeleteVMValue(name)` | Removes a VM value. Removing an unset name does nothing. |

VM values use the template rules of package global values:

- `NewTemplate` admits each VM value as it admits a global value. A value
  that a template cannot publish as a global makes `NewTemplate` fail, and
  the error names the VM value. Examples are a native payload with no
  immutability declaration and a builtin that no builtin policy approves.
- Every VM that `Template.NewVM` mints gets its own copy of each published
  value. A lazy VM builds the copy on the first `VMValue` call for the name.
- A write, a delete or an in-place change in one VM is seen by no other VM,
  by the template, or by the source.
- A write to the source after `NewTemplate` returns does not change the
  template.
- A value that a VM value shares with a package global, or with another VM
  value, stays shared in each VM.
- A template published from a VM carries that VM's values.
- A cold runtime has no VM values.

The single-goroutine rule of `Template.NewVM` applies: in a lazy VM a
`VMValue` call can build a value.

Keep a table of handlers in a VM value, and call a handler from Go:

```go
handlers := source.LoadString("init.lisp", `(sorted-map "ping" (lambda () "pong"))`)
if err := lisp.GoError(handlers); err != nil {
    return err
}
source.Runtime.SetVMValue("app:handlers", handlers)
tmpl, err := lisp.NewTemplate(source, lisp.TemplateWithBuiltinPolicy(approveAuditedBuiltin))
if err != nil {
    return err
}
vm, err := tmpl.NewVM()
if err != nil {
    return err
}
table, ok := vm.Runtime.VMValue("app:handlers") // this VM's copy
if !ok {
    return errors.New("no handler table")
}
fn, err := vm.MapLookup(table, lisp.String("ping"))
if err != nil {
    return err
}
result := vm.FunCallContext(ctx, fn, lisp.SExpr(nil)) // "pong"
```

### Per-VM Go caches

A builtin must not keep state in its receiver, a closure or a package
variable, because a template shares one builtin with every VM. A builtin that
wants to remember work it already did keeps it on its own VM with
`Runtime.VMCache(key)` and `Runtime.SetVMCache(key, v)` (a nil `v` deletes the
entry). Use a key of an unexported type, so no other package can read or
overwrite the entry.

The cache is for Go values only. Templates do not publish it, and `NewVM` and
a fork start with it empty, so a builtin's result must never depend on whether
an entry is there: the cache may only save time. libregexp uses it to keep
each pattern's compiled matcher and program size, so that only the first
match of a pattern on a VM compiles it.

### Go function objects

A Lisp library often returns an object as a closure over its state, and
callers send it messages: `(obj 'put k v)`. To dispatch in Go instead,
return a function value made with `lisp.NewCapturedFun`:

```go
func newCounter(state *lisp.LVal) *lisp.LVal {
    return lisp.NewCapturedFun(lisp.CapturedFun{
        Package: "mylib", FID: "counter", Name: "mylib:counter",
        Formals:  lisp.Formals("op", lisp.VarArgSymbol, "args"),
        Captures: state,
        Eval: func(env *lisp.LEnv, args, state *lisp.LVal) *lisp.LVal {
            // Dispatch on args.Cells[0] and read or change state.
            return lisp.Nil()
        },
    })
}
```

| Property | Rule |
|---|---|
| State | Keep every mutable value `Eval` uses in `Captures`. `Template.NewVM` remaps the graph, so each VM gets its own copy of the state, as it does for a closure. A template admits the value with no builtin policy. |
| Calls | The value is a function: `funcall`, `apply`, `map` and `handler-bind` work as for a closure. A call with the wrong number of arguments fails as a closure's call does. |
| Printing | The value prints as `#<Name>`, or `#<builtin>` when `Name` is empty. `NewCapturedFun` refuses a `Name` with a space, a control character or a `>`, or that is not valid UTF-8. |
| Privacy | Lisp code cannot read `Captures`. |
| Durable dumps | With a `libjson.DurableFunCodec` registered for its `Package` and `FID`, a dump saves the value and its state. With none, a dump saves a value that a global of its package binds as a reference to that global, which loads as the global's current value, not this object's state; any other value is refused. Register a codec for every object a dump can reach. See [durable typed JSON](internals/durable-json.md#go-function-objects). |

### Stable callbacks

`LEnv.CallStable` calls a Lisp function that `(stable f)` marked, and refuses
every builtin call inside it that may change state. A host uses it where it
calls the same callback many times in one transaction and wants to reuse the
answers, such as a filter run once per element of a page. Without the check,
reusing an answer is unsafe: a callback that wrote to the ledger or mutated a
shared value would run fewer times than the program says.

```go
if lisp.IsStable(filter) {
	ok, err := env.CallStable(filter, element)
	// The answer for element can be cached for the rest of the transaction.
}
```

`CallStable` returns an error, without calling, when the function is not
stable. Inside the call, a builtin whose effect class is not `Pure`, `Reads`
or `Logs` does not run: the call raises the `impure-call` condition instead.
`Runtime.InStable` reports whether a stable call is running.

Each builtin carries an effect class:

| Class | Meaning | Allowed in a stable call |
|-------|---------|--------------------------|
| `EffectUnclassified` | Nobody has classified the builtin | No |
| `EffectPure` | Computes a result from its arguments | Yes |
| `EffectReads` | Reads state that other code can change, such as the ledger | Yes |
| `EffectLogs` | Writes a log or trace only | Yes |
| `EffectMutates` | Mutates a value or binding | No |
| `EffectWrites` | Changes global, runtime or host state | No |
| `EffectChecked` | Refuses its own state changes while `Runtime.InStable` is true | Yes |

Every core and standard library builtin is classified. A host classifies its
own builtins with `lisp.WithEffect` before it registers them, or with
`PackageRegistry.SetBuiltinEffect` after:

```go
env.AddBuiltins(true,
	lisp.WithEffect(elpsutil.Function("get-doc", lisp.Formals("id"), getDoc), lisp.EffectReads),
	lisp.WithEffect(elpsutil.Function("put-doc", lisp.Formals("id", "doc"), putDoc), lisp.EffectWrites),
)
```

A builtin the host does not classify is refused, so a forgotten builtin
fails safe. `PackageRegistry.EachBuiltinEffect` lists every registration and
its class, so a host test can find the ones left unclassified. The class is
a promise about the Go code, and elps cannot check it: a builtin classed
`Reads` that writes to the ledger breaks the guarantee.

A host builtin that returns a macro expansion to Lisp (`LEnv.MacroCall`,
`LEnv.MacroExpandAll`, `LEnv.MacroExpandAllLowered`) must be `EffectWrites` or
stay unclassified, so that stable code cannot call it: the expansion can hold
names from the runtime's symbol counter, so two calls give different answers.
One that evaluates the expansion and returns only the result needs no such
class.

`WithEffect` wraps the definition, as `DropsArgList` and `FreeKeywords` do,
and composes with both in any order. The outermost class wins.

A Go function value made at run time is never registered, so it needs its
class where it is made. Set `CapturedFun.Effect`, or call `lisp.FunEffect`
on a value from `FunInPackage` before it is shared. A host validator from
`libschema.NewValidator` is unclassified for the same reason. `s:validate`
and the other schema builtins apply a validator without going through the
evaluator, so they check its class themselves with `lisp.EffectOf`. Do the
same in a host builtin that calls a Go function value directly.

The objects of a Go record type (`libschema.NewRecordType`) let a stable
function read a field and call the type. A method runs only when its
`MethodSpec.Effect` is stable, and `Default` only when
`RecordSpec.DefaultEffect` is. Both default to refusing, because a method
is Go code that may set a field.

Use `EffectChecked` for an object whose one function value both reads and
writes, chosen by a message, such as a storage index that answers `'get`
and `'put`. A class per builtin cannot tell those calls apart, so the object
checks the message itself:

```go
case "put":
	if env.Runtime.InStable() {
		return env.ImpureCall("store 'put")
	}
```

`LEnv.ImpureCall` returns the guard's own error, so the catch forms let it
through in the same way. The error keeps its condition when a host wraps it
in a Go error, for example `env.Error(fmt.Errorf("filter: %w", err))` after a
failed `CallStable`, so a wrapper cannot turn the refusal into a plain error.

The durable JSON codec keeps the mark: a stable function saves inside a
`~#stable` wrapper and loads marked (see `docs/internals/durable-json.md`).
A function saved without the wrapper loads unmarked.

### Writing a Go macro

A Go macro receives unevaluated forms and returns an expansion for the caller
to evaluate. Build an `elpsutil.Template` once at package initialization, then
substitute the argument forms on each call. For example, this `unless` macro
runs its body only when the condition is falsey:

```go
var unlessForm = elpsutil.MustTemplate(
    `(lisp:if (unquote condition) () (lisp:progn (unquote-splicing body)))`,
    "condition", "body")

func macroUnless(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
    return unlessForm.Expand(args.Cells[0], lisp.SExpr(args.Cells[1:]))
}
```

Register it in your package with `elpsutil.FunctionDoc`, which carries the
docstring through registration; registering the definition as a macro is what
makes it one. The definition belongs in `AddMacros` or your package's
`Macros() []lisp.LBuiltinDef` method:

```go
// With your package current (for example, inside its PackageInit):
env.AddMacros(true, elpsutil.FunctionDoc("unless",
    lisp.Formals("condition", lisp.VarArgSymbol, "body"), macroUnless,
    "Evaluates body only when condition is falsey."))
```

`MustTemplate` reads its source with the elps reader, once, so a template is
one ordinary elps form: symbols, lists, `()`, strings, numbers and `'form` are
copied as written. Placeholders are the forms elps quasiquote uses, naming a
declared parameter: `(unquote name)` inserts that argument and
`(unquote-splicing name)` splices an **unquoted** list's cells (or nothing for
nil) into the enclosing list; `lisp.SExpr(args.Cells[1:])` above wraps the
unevaluated body for that purpose. A placeholder is recognised anywhere,
including under a quote, so `'(unquote name)` quotes the argument;
`unquote-splicing` must sit directly inside a list. Because every unquote
form is a placeholder, a template cannot contain a literal `unquote` form or
a nested `quasiquote`: in `(quasiquote (a (unquote x)))` the inner unquote is
substituted. Build such a form in Go and pass it as an argument. Parameter names declare
argument order. `MustTemplate` panics if the source is not exactly one form or
fails to parse, and on undeclared, duplicate or unused parameters or a
malformed placeholder; `Expand` panics on an argument count mismatch or an
invalid splice argument. libtesting's assert macros are built this way.

`Expand` makes none of the checks that quasiquote makes. When a Go macro
replaces a `defmacro` whose body was a quasiquote, call
`ExpandChecked(env, args...)` instead. It runs quasiquote's own walk
(`LEnv.QuasiquoteWith`) under env's limits, so a form deeper than the value
depth limit, an expansion over the allocation limit, a splice of a non-list
and a cancelled context return the error the `defmacro` returned, with the
same condition and message. When no check of the walk can fail, as for a
small template under the default limits, it skips the walk, checks the
context once and costs what `Expand` costs. Otherwise it builds the form and
walks it, about twice `Expand`'s cost.

Each expansion allocates fresh, unlocated syntax, shares the inserted
argument forms, and uses the immutable nil singleton for `()`; it never
parses or evaluates. This follows the Go macro contract: the evaluator
locates new syntax at the macro call site, in place. Reuse the template, never
a previously returned expansion or a binding looked up by the macro. Qualify
generated core names (`lisp:if`, `lisp:progn`), and use `lisp.NewGenSyms(args)`
for temporary bindings. For example, `pair-once` evaluates a form once and
returns its value twice:

```go
var pairOnceForm = elpsutil.MustTemplate(
    `(lisp:let (((unquote value) (unquote form))) (lisp:list (unquote value) (unquote value)))`,
    "value", "form")

func macroPairOnce(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
    syms := lisp.NewGenSyms(args)
    return pairOnceForm.Expand(syms.Symbol("value"), args.Cells[0])
}
```

Register it with `elpsutil.FunctionDoc`, formals `lisp.Formals("form")`, and a
docstring. Create one generator per expansion and reuse each returned symbol
where that binding is referenced. `Symbol(hint)` returns a fresh symbol on
every call; hints must not contain `:`. Names such as `value@1@1` use a
namespace the source reader cannot produce and depend only on argument forms
and the order of `Symbol` calls. Generation is lazy, charges no steps, and
allocates only the symbol and its name when the generator stays local.
Keep its temporary bindings within the expansion: independent expansions
may reuse names. The [design and limits](internals/gensym.md) explain why
this prevents capture and why ordinary source nesting can reuse a level.
The Lisp `gensym` builtin and `env.GenSym()` retain their history-dependent
`genNNNNNNNN` names. A program can print or store them, so no elps macro or
validator takes one: elps can then change how many names it uses without
changing a program's output. Do the same in host code. A Go macro that calls
`env.GenSym()` moves the numbers later `gensym` calls print. Use
`NewGenSyms` for a macro's temporaries.

Give a function your Go code builds a constant FID, one per constructor, as
`CapturedFun` describes. A call frame of a function that no symbol is bound to
shows the FID, so a number in it, even one from `Runtime.GenInternalID`,
reaches error text and `error-stack` and depends on what ran before.
`CapturedFun.Name` does not help: it sets only how the value prints.

Use `env.ErrorfAt(form, format, values...)` for argument validation so an
error points at the offending form. For example, this macro binds a name to
a pair of values:

```go
var definePairForm = elpsutil.MustTemplate(
    `(lisp:set '(unquote name) (lisp:list (unquote left) (unquote right)))`,
    "name", "left", "right")

func macroDefinePair(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
    name := args.Cells[0]
    if name.Type != lisp.LSymbol || name.IsQuoted() {
        return env.ErrorfAt(name, "first argument is not a symbol: %v", name)
    }
    return definePairForm.Expand(name, args.Cells[1], args.Cells[2])
}
```

Register it with formals `lisp.Formals("name", "left", "right")`. The
template quotes the name itself, so the check also rejects a quoted name:
`(define-pair 'q 1 2)` gets the macro's own error, located at `'q`. In this
call the error reports line 2, column 3, where `42` starts:

```lisp
(define-pair
  42 1 2)
```

`ErrorfAt` copies the form's location; nil forms and forms without a valid
source position fall back to the evaluator's current location, as `Errorf`
does. The captured call stack
still describes the macro call, and debugger error notifications see the
error with its chosen location.

### Toolkit for replacing Lisp with Go builtins

A Go builtin that replaces a Lisp definition must behave exactly as the Lisp
did: same results, same error conditions and messages, same writes and, for a
host that meters steps, the same step count. Error text and steps are program
output: a host that runs the same program on several machines (substrate's
endorsing peers, for one) needs every machine to produce the same bytes. The
helpers below make that the easy path (luthersystems/elps#745). None of them
charges a step, so adopting one changes no step count.

Two return conventions run through them. A helper that computes something
(`CallBuiltin`, `CallGlobal`, `SortedMapOf`) returns `(*LVal, error)`, and a
check (`CheckAlloc`, `CheckContext`, `CheckCallable`, the step helpers)
returns `error`. The error is the builtin's own `*ErrorVal`, so
`return lisp.Error(err)` hands the condition, data and stack back to Lisp
unchanged. A helper that a package loader calls (`BindBuiltins`,
`ExtendPackage`, `ArgReader.Err`) returns `lisp.Nil()` on success and the
`LError` otherwise, like package loaders, so a loader can return the result
directly.

**Calling a language builtin: `lisp.BuiltinFunc` and `LEnv.CallBuiltin`.**
Reuse a builtin for its exact errors and guards (sealed maps, `MaxAlloc`,
typed keys) rather than copying its checks. Resolve the handle once, at
package initialization, where a misspelled name panics at start-up:

```go
var builtinAssocMut = lisp.BuiltinFunc("assoc!")

func builtinRemember(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
	return lisp.ValueOrError(env.CallBuiltin(builtinAssocMut, args.Cells[0], lisp.String("seen"), lisp.True()))
}
```

`CallBuiltin` binds the arguments against the builtin's formals as a Lisp call
does (arity and keyword errors included; the caller's slice is never
written), checks the context like the evaluator's call boundary, evaluates a
terminal expression the builtin returns (`funcall`, `apply`), and pushes no
frame, so an error is attributed to your builtin.

**Building a sorted map: `LEnv.SortedMapOf`.** Use
`env.SortedMapOf(k1, v1, k2, v2)` to build a map from alternating keys and
values. It returns what `env.CallBuiltin(lisp.BuiltinFunc("sorted-map"), ...)`
returns: the same map, or the same error from the same check. It checks the
context, refuses an odd number of arguments and checks `MaxAlloc` before each
new key. It charges no step, pushes no frame and does not write its arguments.
`lisp.SortedMap()` followed by `MapSet` skips the context and `MaxAlloc`
checks.

**Calling a Lisp function: `LEnv.CallGlobal`.** For a callee that exists
only in Lisp, `env.CallGlobal("utils:set-exception-business", args...)`
resolves the (qualified) name at call time, as a Lisp call site would, and
calls it. The callee costs what its body evaluates; a Lisp call form would
also charge the form and each argument expression.

**Registering: `elpsutil.ExtendPackage` and `LEnv.BindBuiltins`.**
`ExtendPackage(env, name)` enters a package with `in-package` semantics: it
creates the package if needed, and a package it creates uses the language
package. `BindBuiltins(lisp.BindOpts{Export: true, Shadow: true}, defs...)`
then binds the builtins. `Shadow` lets a native rebind a name the package
imports, as the `defun` it replaces did (a native `statedb:get` shadowing
`lisp:get`); `AddBuiltins` refuses such a name by panicking. `BindBuiltins`
checks every definition before binding any and returns an error rather than
panicking.

```go
func LoadPackage(env *lisp.LEnv) *lisp.LVal {
	if lerr := elpsutil.ExtendPackage(env, "statedb"); lerr.Type == lisp.LError {
		return lerr
	}
	return env.BindBuiltins(lisp.BindOpts{Export: true, Shadow: true}, builtins...)
}
```

`elpsutil.PackageLoader` packages do not use the language package; keep them
as they are unless `in-package` semantics are what the package had.

**Decoding arguments: `lisp.ReadArgs`.** An `ArgReader` decodes the
argument list into Go values with the usual `"<what> is not a string: <type>"`
messages. You pass the subject exactly as your hand-written `Errorf` spelled
it, or a whole format to `Typed`, so the text stays byte-identical. The first
failure wins, so check `Err` once at the end, reading arguments in the order
the checks ran:

```go
a := lisp.ReadArgs(env, args)
key := a.String(0, "first argument")
m := a.Typed(1, lisp.LSortMap, "second argument is not a map: %s")
limit := a.OptInt(2, "limit", 100) // &optional or &key; nil means the default
if lerr := a.Err(); lerr.Type == lisp.LError {
	return lerr
}
```

It does not allocate unless a check fails. The reads are `Value`, `String`,
`Int`, `Bytes`, `Map`, `Fun`, `Seq`, `Typed`, `Opt`, `OptString` and
`OptInt`. `Int`, `Bytes`, `Map` and `Fun` record "<what> is not an integer",
"is not bytes", "is not a map" or "is not a function". `Seq` returns the
cells of a list or a one-dimensional vector and records "<what> is not a
proper sequence". The `[]byte` and cells results share the argument's
storage. In a `FuncE` body, `lisp.GoError(a.Err())` gives the failure as an
`error`. For a check that is not a type
test, `a.Check(ok, format, args...)` records a failure (and reports whether
the reader is still clean) and keeps the first failure, so a decoder of your
own is ordinary Go:

```go
func dateArg(a *lisp.ArgReader, i int) cctime.Date {
	s := a.Typed(i, lisp.LString, "argument is not a date: %v").Str
	d, err := cctime.Parse(s)
	a.Check(err == nil, "invalid date: %q", s)
	return d
}
```

**Typed builtins: `lisp.Func1` and `lisp.Func2`.** For a builtin of one or two
arguments, list one decoder per formal, in order, and write the body against
Go types. The decoders are the `ArgReader` reads above, so the check order and
the messages are fixed at compile time and match the hand-written checks.
Generics do this with no reflection. A call allocates what the equivalent
hand-written builtin allocates, and nothing more:

```go
var builtinRepeat = lisp.Func2(
	lisp.StringArg("first argument"),                              // "first argument is not a string: <type>"
	lisp.TypedArg(lisp.LInt, "second argument is not an int: %v"), // any other wording, verbatim
	func(env *lisp.LEnv, s string, n *lisp.LVal) *lisp.LVal { /* ... */ })
```

Decoders: `ValueArg`, `TypedArg` and `StringArg` for required arguments, and
`OptArg`, `OptStringArg` and `OptIntArg` for `&optional` or `&key` arguments.
Each one is the `ArgReader` read of the same name. For a function of your own
like `dateArg` above, use `lisp.CustomArg(dateArg)`. A custom decoder is an
indirect call, so each call of the builtin allocates one `ArgReader` copy.
`lisp.Func3` takes three decoders. Beyond three arguments, or with `&rest`,
use `ArgReader` directly: Go has no variadic type parameters, which is where
generics stop. `string:split` and `string:repeat`
are written this way.

**Maps.** `env.MapRange(m, func(k lisp.MapKey, val *lisp.LVal) bool)` walks a
sorted-map in its documented order (int keys by value, then string and symbol
keys by spelling). Keys arrive by value, and for the interpreter's own map
backings it allocates nothing in the steady state, unlike `MapKeys` and
`MapEntries`, which build lists.
Where `(keys m)` would fail (m not a map, or larger than `MaxAlloc`),
`MapRange` returns that error, an `*ErrorVal` with the same message, and
calls `fn` for nothing; otherwise it returns nil. It charges no step and makes no context check.

**Steps and cancellation.** See "Charging steps from a Go builtin" below:
`env.Step()`, `lisp.ChargeStartedKiB`, `lisp.ChargeRecord` and
`env.CheckContext()`.

**Keyword arguments that cost no steps: `lisp.FreeKeywords`.** Every argument
of a call form is evaluated, and evaluating the keyword literal `:k` (which
only returns `:k`) is one step. So `(f x :a 1 :b 2)` costs two steps more than
a positional `(f x 1 2)`, which has pushed embedders into adding positional
twins of keyword builtins. Register a new builtin as
`lisp.FreeKeywords(def)` and the evaluator passes a keyword literal written
at one of its key-name positions as itself, unevaluated and uncharged. The
builtin receives the same value it would have received, so only the step
count changes:

```go
env.AddBuiltins(true, lisp.FreeKeywords(elpsutil.FunctionDoc("open",
	lisp.Formals("name", lisp.KeyArgSymbol, "order", "cache"), builtinOpen, "...")))
// (open "t" :order 32 :cache 8) costs what (open "t" 32 8) would.
```

The rules are exact, so step counts stay deterministic:

- Only bare, unquoted keyword literals (`:k`) in a direct call form, at
  argument index r, r+2, ..., where r is the number of required formals, are
  skipped. Values, keywords in required positions, a variable holding a
  keyword, `':k`, and every argument of a call through `funcall` or `apply`
  are evaluated and charged as always.
- The flag lives on the function value, so every binding and copy of it, and
  every template VM (lazy, eager, prewarmed), counts identically.
- The formals must be required names, then `&key` and at least one key: no
  `&optional` or `&rest`. `AddBuiltins` panics and `BindBuiltins` returns an
  error otherwise.
- Nothing else changes. A builtin without `FreeKeywords`, any Lisp function,
  and every existing program count exactly the steps they counted before
  (`TestKeywordStepsGolden` pins them against the counts measured before the
  feature existed).
- `FreeKeywords(def)` returns a wrapper, not `def`: a type assertion to your
  definition's concrete type fails on it, and reflection that walks
  definitions sees one more level (the wrapped definition is an embedded
  field). `Name`, `Formals`, `Eval` and `Docstring` forward to `def`.
- Wrapping an **existing** builtin with `FreeKeywords` changes the step count
  of every program that calls it with keywords. For a host that meters steps,
  that is a coordinated upgrade like any other step change. A new builtin can
  adopt it freely.

**Reuse of the argument list: `lisp.DropsArgList`.** The evaluator builds a
list for each call form: a header and the cells of the evaluated arguments.
A builtin may keep that list, so the evaluator allocates a new one for each
call. Register a builtin that keeps neither the list nor a slice of its
`Cells` as `lisp.DropsArgList(def)`, and the evaluator gives the list back to
the VM when the call returns. The next call uses the same storage. This saves
one allocation for each call and changes no result, step count or error text:

```go
env.AddBuiltins(true, lisp.DropsArgList(elpsutil.FunctionDoc("second",
	lisp.Formals("a", "b"), builtinSecond, "...")))

func builtinSecond(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
	return args.Cells[1] // a single cell may go anywhere
}
```

- The builtin may read, evaluate, return or store single cells. It must not
  return the list, store the list or a slice of its cells, capture either in
  a closure, or pass either to code that may keep it. `lisp.ReadArgs` keeps
  the list in the `ArgReader` it returns, so the typed bindings
  (`lisp.Func1` to `lisp.Func3E`) cannot carry the mark.
- elpsvet's `elpscalllist` rule checks each builtin that elps marks. Your
  own mark is your promise. Run your tests under the `elpscheck` build tag:
  that build fills each returned list with invalid values, so a builtin that
  kept its list reads them.
- The mark works through `AddBuiltins`, `BindBuiltins`, `RegisterBuiltins`
  and `AddSpecialOps`. A macro's list is never reused.
- `DropsArgList(def)` returns a wrapper, as `FreeKeywords` does, and the two
  compose in either order.

### Go-style helpers for ports

These helpers let a Go builtin read like ordinary Go. Each helper that
mirrors a builtin makes that builtin's checks: the allocation cap, the
context check and the same error condition. None of them charges a step.

**`v.IsError()`** reports whether `v` is an `LError`. It is the same compare
as `v != nil && v.Type == lisp.LError`. **`v.IsSymbol(name)`** reports whether
`v` is the symbol `name`. It is the same compare as
`v != nil && v.Type == lisp.LSymbol && v.Str == name`. Both return false for a
nil `v`.

**Errors as Go errors: `lisp.Error`, `lisp.ValueOrError`, `lisp.Result`, `lisp.GoError` and `lisp.ConditionOf`.**
A Go form returns its error as a Go `error`, and a check returns only the
error:

```go
v, err := env.CallFunction(h) // (v, nil) or (nil, *ErrorVal)
if err != nil {
	return lisp.Error(err) // the same LError, for a builtin's *LVal result
}
if err := env.CheckContext(); err != nil {
	return lisp.Error(err)
}
```

`lisp.ValueOrError(env.CallFunction(h))` gives a form's result as one
`*LVal`, the value or the `LError`, for a builtin that returns it as is. For
an `*LVal` that can be an `LError` (an evaluation's result, a builtin
called directly), `lisp.Result(v)` returns `(v, nil)` or
`(nil, *ErrorVal)`, and `lisp.GoError(v)` returns only the error.

The error is the `*ErrorVal` itself, so `return nil, err` keeps the
condition, the data and the stack. A wrap changes what Lisp sees:

| Code | What Lisp sees |
|---|---|
| `return nil, err` | The same value: condition, data and stack. |
| `fmt.Errorf("load: %w", err)` | A new error with condition `error` and the full text. `handler-bind` no longer catches the inner condition. `errors.As` still finds the inner value. |
| `fmt.Errorf("load: %v", err)` | The same as `%w`, and the inner value is gone. |

To add context, raise a new error with `env.Errorf`. `lisp.ConditionOf(err)`
returns the condition Lisp sees for `err`: the condition of a bare
`*ErrorVal`, the condition of a wrapped internal panic, and `error` for any
other error. It does not look through wraps, because `handler-bind` does not.

**A builtin body in (value, error) form: `lisp.FuncE`.**

```go
var builtinMerge = lisp.FuncE(func(env *lisp.LEnv, args *lisp.LVal) (*lisp.LVal, error) {
	keys, err := env.MapKeys(args.Cells[0])
	if err != nil {
		return nil, err
	}
	return keys, nil
})
```

A `*ErrorVal` error is returned as itself, so the debugger does not see it a
second time. Any other error becomes `env.Error(err)`, with condition
`error`. A nil value with a nil error becomes `()`. elpsvet's `elpsownpkg` and
`elpsbuiltinstate` read the body like any other builtin, and so do the bodies
passed to `Func1` and `Func2`.

**Lists from Go: `lisp.Cells`.** `lisp.Cells` is `[]*LVal` with three
methods. `lisp.Cells{a, b}.List()` is `lisp.QExpr([]*lisp.LVal{a, b})`,
`SExpr()` is `lisp.SExpr` and `Vector()` is `lisp.Vector`. Go assigns
`Cells` to and from `[]*lisp.LVal` with no conversion. The three methods use the receiver as the new value's storage, so
`lisp.Cells(v.Cells).List()` shares `v`'s cells. elpsvet's `elpsfreshness`
counts their results as fresh values. `lisp.StringList([]string{"a", "b"})`
returns a fresh list of strings.

Four more methods return `Cells`, so a call chains into `List`, `SExpr` or
`Vector`. Each returns fresh storage whose length and capacity are equal, so
a later `append` to it always copies:

| Method | Result |
|---|---|
| `c.Map(f)` | `f(x)` for each cell. `nil` gives `nil`. |
| `c.MapIfChanged(f)` | `(c, false)` with no allocation when `f` returns every cell itself; otherwise a fresh mapped slice and `true`. The input is never written. |
| `c.Clone()` | A copy of the cell pointers. `nil` gives `nil`; an empty slice gives an empty one. |
| `c.Append(xs...)` | `c` followed by `xs`, in one allocation. It never writes `c`'s spare capacity. |

```go
out, changed := lisp.Cells(form.Cells).MapIfChanged(rewrite)
if !changed {
	return form
}
return out.SExpr()
```

`slices.Clone` and `append([]*lisp.LVal(nil), s...)` may round the capacity
up; `Clone` does not. `elpsidiom` rewrites the hand-written loops into these
methods (see [lint checks](lint-checks.md)).

`c.Strings()` returns the text of every cell as a `[]string` of exact
length, or `nil` and the first cell that is not a string, so the caller
writes its own message:

```go
parts, bad := lisp.Cells(args.Cells[1:]).Strings()
if bad != nil {
	return env.Errorf("docstring argument is not a string: %v", bad.Type)
}
```

**Reading arguments in order: `Cells.Read`.** `lisp.Cells(args.Cells).Read(env)`
returns a `CellReader`. Each read takes the next argument, with no index and
no subject string. The subject of a failure comes from the position, as
`Func*E` names it. The first failure sticks, and later reads return zero
values:

```go
r := lisp.Cells(args.Cells).Read(env)
collection, key := r.Name(), r.Name()
limit := r.OptInt(100)
if lerr := r.Err(); lerr.IsError() {
	return lerr
}
```

| Read | Accepts | Returns |
|---|---|---|
| `Str()` | a string | `string` |
| `Name()` | a string or a symbol | `string` |
| `Text()` | a string (copied) or bytes | `[]byte` |
| `Int()`, `Float()` | an integer; any number | `int`, `float64` |
| `Bytes()`, `Map()`, `Fun()`, `Seq()` | bytes; a sorted-map; a function; a list or vector | `[]byte`, `*LVal`, `*LVal`, `Cells` |
| `Value()` | anything | `*LVal` |
| `OptStr(d)`, `OptName(d)`, `OptInt(d)`, `OptFloat(d)`, `OptValue()` | the type, or an absent or `()` argument | the value, or `d` |
| `Rest()` | what is left | `Cells` |

The string read is `Str`, not `String`, so a `CellReader` is not a
`fmt.Stringer`: printing one must not consume an argument. A read allocates
nothing and charges no step unless it fails. Use `Func1E`..`Func3E` for one
to three required typed arguments, `Cells.Read` for optional or rest
arguments, a raw `*LVal` or a receiver method, and `ArgReader` when each
argument needs its own message.

**Arrays from Go: `ArrayParts`, `SetArrayData` and `SetArrayCells`.** An
array stores a dimension list and a data list. Read them with
`dims, data := v.ArrayParts()`. It returns the stored lists, not copies;
`v.ArrayDims()` returns a copy of the dimension list. `v.SetArrayData(data,
dims...)` replaces the data list and sets the dimensions in place, and `v`
keeps its pointer. With no dims, `v` becomes a vector of `len(data.Cells)`
cells. `v.SetArrayCells(cells, dims...)` does the same, but writes `cells`
into `v`'s own data list, so it builds no new list. Use `SetArrayData` when
the data list is shared with another value. None of these methods makes a
check; `lisp.Array` is the checked constructor. `lisp.Vector(nil)` is an
empty vector, the same value as `lisp.Array(nil, nil)`. A decoder that must
give out an array before it reads the contents (a back-reference) builds
`lisp.Vector(nil)` first and calls `SetArrayCells` last. Code outside package `lisp` does not index an
array's `Cells`.

**Typed builtins in (value, error) form: `lisp.Func1E`, `Func2E` and
`Func3E`.** Go infers the argument and result types from the body, and elps
picks each argument's decoder from its type:

```go
var builtinEncode = lisp.Func1E(func(env *lisp.LEnv, in lisp.Text) ([]byte, error) {
	return hex.AppendEncode(nil, in), nil
})
// (encode 3) raises "argument is not a string or bytes: int"
```

| Argument type | Accepts | Message on a mismatch |
|---|---|---|
| `string` | a string | "<position> is not a string: <type>" |
| `int` | an integer | "is not an integer" |
| `float64` | any number | "is not a number" |
| `bool` | any value, by truthiness | never fails |
| `lisp.Text` | a string (copied, one allocation) or bytes (shared) | "is not a string or bytes" |
| `lisp.Name` | a string or a symbol, its text | "is not a string or symbol" |
| `*lisp.LVal` | any value | never fails |
| any other type | a native payload, through `NativeValue[T]` | "is not a native <type>" |

The position is "argument" for a builtin of one argument, else "first
argument", "second argument" or "third argument". These messages are for
ports that keep only the error condition of the Lisp they replace. A few elps
builtins use them too (`math:sqrt`, `math:log`, `base64:encode`, ...).

**Argument failures raise `argument-error`.** Every argument failure found by
these helpers (`ArgReader`'s reads, `Typed` and `Check`, `Cells.Read`, and
`Func*E`'s decoding and arity check) raises condition `argument-error`
(`lisp.CondArgumentError`), a child of `error`. A Lisp `handler-bind` on
`error` still catches it, and it renders as an `error` does, so its message
text is unchanged. A builtin that checks by hand with `env.Errorf` raises
`error`. Go code that must react to an argument failure tests
`lisp.ConditionIsA(lisp.ConditionOf(err), lisp.CondArgumentError)`.

**A program can define its own hierarchy.** `Runtime.DefineCondition(child,
parent)` is the Go form of Lisp's `define-condition`, and
`Runtime.ConditionIsA(c, ancestor)` tests a condition against the runtime's
built-in and defined parents. The package function `lisp.ConditionIsA` sees
only the built-in parents. A template publishes the runtime's hierarchy, and
every VM forked from it starts with it. `handler-bind` runs the binding
nearest the raised condition in the hierarchy (see "Condition hierarchy" in
lang.md).

**Adding context to an error.** `lisp.WrapError(lerr, "loading user %d",
id)` returns a copy of `lerr` whose message has that line and `": "` in front,
as `fmt.Errorf("...: %w", err)` does for a Go error. The copy keeps `lerr`'s
condition, data, source and stack, so every handler that matched `lerr`
matches it; `lerr` is not changed. An error with no stack yet gets one when the
evaluator associates it. `(*lisp.ErrorVal).ErrorContext()` returns the lines,
outermost first. Lisp code does the same with `(rethrow :context ...)`.

**Error text is not a stable API.** An error's message may change in any
elps release. Its condition is stable: changing it is a documented breaking
change. A new child condition is not a break for a handler on its parent,
but a handler that reads the condition symbol sees the child. Code that must
react to an error catches or tests its condition and does not compare its
text.

The result type is one of `*lisp.LVal`, `string`, `int`, `float64`, `bool`,
`[]byte`, `[]*lisp.LVal` or `lisp.Cells`; any other type does not compile. A
nil `*LVal` becomes `()`. A `[]byte`, `[]*LVal` or `Cells` result becomes the
new value's storage, so it must be fresh: `elpsfreshness` reports a body that
returns an argument's storage. A native goes out as an `*LVal` from
`lisp.NativeOf`. An error is returned as `FuncE` returns it.

`Func*E` checks types only. Limits, steps and context checks stay the body's
job. It takes required positional arguments only: register a `Func2E` builtin
with exactly two required formals. With other formals the call fails with
"invalid number of arguments: N", and `elpsidiom` reports the registration.
For `&optional` or `&key`, keep `Func1`, `Func2` or `Func3` with the `Opt`
decoders; for `&rest`, keep a plain `LBuiltin`. A call allocates nothing
beyond the body, except the copy of a string into a `lisp.Text`.

**Values as Go types: `lisp.ResultAs[T]`, `lisp.AsMap` and `lisp.Lookup[T]`.**
`lisp.ResultAs[T](env.MapKeys(m))` takes a Go form's `(*LVal, error)` and
converts the value to `T`; it returns the form's error first, unchanged. For
a value with no error, pass a nil error: `lisp.ResultAs[string](v, nil)`.
`lisp.AsMap(v)` checks once that `v` is a sorted-map and returns it as a
`lisp.MapView`, a struct that holds one pointer. A function that takes a
`MapView` needs no type check of its own. `lisp.Lookup[T](m, key)` reads one
value of a `MapView` with the conversions below, and returns `ok=false` for
a missing key, an error value or a value of another type. The key is a
`string` (which also finds a symbol key with that spelling), an `int`, a
`lisp.MapKey` from `Keys` or `All`, or an `*LVal`. A string or int key
allocates nothing. `Lookup[lisp.MapView]` reads a nested map, and
`Lookup[*lisp.LVal]` reads the value as it is.

```go
keys, err := lisp.ResultAs[lisp.Cells](env.MapKeys(m))
desc, ok := lisp.AsMap(v)
if !ok {
	return env.Errorf("argument is not a sorted-map: %v", v.Type)
}
status, _ := lisp.Lookup[string](desc, "status")
def, ok := lisp.Lookup[*flowdef.Def](desc, "def") // a native payload
inner, ok := lisp.Lookup[lisp.MapView](desc, "response")
```

A `MapView` also has `Len`, `Keys`, `All` and `LVal`, which returns the
sorted-map value it views. `lisp.MapView` is also an argument type for
`Func1E`..`Func3E` and a `CellReader` read (`r.Map()`).

| T | Accepts |
|---|---|
| `string` | a string only (use `lisp.SymbolName` for a symbol) |
| `int` | an integer only; a float is not truncated |
| `float64` | any number |
| `bool` | any value, by truthiness; it never fails |
| `[]byte` | bytes |
| `[]*LVal`, `Cells` | a list's cells |
| `*LVal` | any value |
| `MapView` | a sorted-map |
| any other type | a native payload, through `lisp.NativeValue[T]` |

A named type such as `type Status string` reads a native, not a string. A
`[]byte`, `[]*LVal` or `Cells` result shares the value's storage, so treat it
as read-only. Use `ResultAs` only where the value always has type `T`. A
mismatch returns an error with condition `error`. Both `ResultAs` and
`Lookup` make no check, charge
no step and use no reflection.

`lisp.SeqOf[T](v)` converts a list or a one-dimensional vector to a `[]T`
with the same conversions, and returns `ok=false` when any element has
another type. It allocates the slice it returns. It reads one level only,
unlike `GoSliceOf`, which converts nested values and reads lists only.

**Structs as sorted maps: `lisp.Decode[T]`, `lisp.DecodeInto` and
`lisp.Encode`** (#874). `Decode[T](v)` reads a value into a Go type, and a
sorted map into a struct, field by field. `DecodeInto(v, &dst)` does the same
into an existing value, so a field the map does not name keeps its default.
`Encode(x)` is the reverse: a struct becomes a sorted map with string keys.
Package `elpstag` holds the field rules, so a WASM guest that cannot link the
interpreter matches fields the same way. A field maps to the key in its
`elps` tag, or to its Go name; `elps:"-"` and unexported fields map to none;
`omitempty` leaves a zero field out of `Encode`. A key matches ignoring case,
and a keyword key without its colon.

```go
type openArgs struct {
	Prefix    string     `elps:"prefix"`
	HDK       int        `elps:"hdk,omitempty"`
	Compare   *lisp.LVal `elps:"compare"`
	Autoflush bool       `elps:"autoflush"`
}
o := openArgs{HDK: 50}
if err := lisp.DecodeInto(m, &o); err != nil {
	return nil, err
}
saved, err := lisp.Encode(o)
```

A `*lisp.LVal` field takes any value as it is, and a native converts to a
field its payload is assignable to. The error is a `*lisp.CodecError` that
names the path of the value, such as `items[1].name`, and never renders the
value. All three make no check, charge no step and use reflection; the doc
comment of `DecodeInto` lists every conversion.

**Values without the interpreter: package `lval`.** Go code that exchanges
values with an ELPS program but cannot link package `lisp`, such as a
WebAssembly guest, holds them as `lval.Value` and passes them as typed JSON.
`lval.Marshal` writes the bytes `libjson.DumpTyped` writes for the same
value, and `lval.Unmarshal` reads every input `libjson.LoadTyped` reads, as
the same value. `lval.Decode` and `lval.Encode` convert to and from Go
values by the `elpstag` rules above. The package imports neither `lisp` nor
`encoding/json`. Its tests compare it with libjson on oracle's values and in
a fuzz target, so a change to typed JSON fails there first.

**The allocation check: `env.CheckAlloc(n)`.** It returns the error
builtins raise when `n` exceeds `MaxAlloc` ("allocation size N exceeds
maximum (M)"), as an `*ErrorVal`, and nil otherwise. `Runtime.CheckAlloc`
returns the message as a string instead. `env.CheckAlloc` makes no context
check.

```go
if err := env.CheckAlloc(len(cells)); err != nil {
	return lisp.Error(err)
}
```

**Go forms return a Go value and an `error`.** Every Go form returns its
value and the builtin's error as an `error`. A form whose result always has
one type returns that type as a Go value (`Length` an `int`, `ToString` a
`string`); a form whose result can be any value returns `*LVal`. The error is
the builtin's own `*lisp.ErrorVal`, so a `FuncE` or `Func*E` body that
returns it raises the same condition, message and stack. On success the
error is an untyped nil, so `err != nil` is false, and the value is never an
`LError`. A builtin that returns `*LVal` returns `lisp.Error(err)`, which
gives back the `*ErrorVal` itself, or `lisp.ValueOrError(...)` around the
call to return the form's result as it is.

```go
n, err := env.Length(seq)
if err != nil {
	return lisp.Error(err)
}
keys, err := env.MapKeys(m)
if err != nil {
	return lisp.Error(err)
}
```

Upgrading from elps v1.90.0 (luthersystems/elps#883): the forms that
returned `*LVal` (`CallBuiltin`, `CallGlobal`, `CallFunction`, `CallValue`,
`MapLookup`, `MapPut`, `MapKeys`, `MapOf`, `SortedMapOf`, `First`, `MapSeq`
and the forms in the table below) return `(*LVal, error)`, and the checks
(`CheckAlloc`, `CheckContext`, `CheckCallable`, `Step`, `StepEach`,
`ChargeSteps`, `ChargeStartedKiB`, `ChargeRecord`) return `error`. Replace
`v := env.F(...); if v.IsError() { return v }` with
`v, err := env.F(...); if err != nil { return lisp.Error(err) }`, a
`lisp.Result(env.F(...))` with `env.F(...)`, and a
`lisp.GoError(env.CheckAlloc(n))` with `env.CheckAlloc(n)`.
`lisp.ResultAs[T]` takes `(v, err)`: pass the form's call, or `v, nil`.
`MapSeqFunc`'s `f` returns `(*LVal, error)`, `MapRange` returns `error`,
`MapSeqCells` returns `([]*LVal, error)`, `RequireNative[T]` returns
`(T, error)`, `NewLambdaCode` returns `(*LambdaCode, error)` and
`CheckClosure` returns `([]ClosureIssue, error)`. The values and errors are
the same as before, and no step count changes.

**`env.ToString(v)` and `env.FormatString(format, values...)`** share the
bodies of the `to-string` and `format-string` builtins, so they return the
same string or the same error, the `MaxAlloc` checks included. Each returns
`(string, error)` and checks the context first, as `CallBuiltin` does. The
format is a Go string:

```go
msg, err := env.FormatString("unknown type: {}", k)
if err != nil {
	return nil, err
}
```

**`libstring.Join(env, parts, sep)`** is `string:join` for a `[]string`. It
returns `(string, error)`. It shares the builtin's body after the element
type check, so it makes the same allocation check, raises the same error and
charges the same steps (one per complete KiB of the result). It checks the
context first.

**`env.MapPut(m, k, v)` and `env.MapLookup(m, k)`** share the bodies of
`assoc!` and `get`. `MapPut` refuses a nil or non-map `m`, makes `assoc!`'s
allocation check for a new key and returns the map's error for a refused key.
`MapLookup` returns `()` for a missing key or a nil map and raises "first
argument is not a map" otherwise. Both check the context first. Use them only
where the Lisp called `assoc!` or `get`. Code that fills a map it just built
keeps `MapSetLVal`, and `env.MapRange` makes the checks of `keys` without
building a list.

**`env.MapKeys(m)`, `env.Length(seq)`, `env.IsEmpty(seq)`, `env.First(seq)`
and `env.Second(seq)`** share the bodies of `keys`, `length`, `empty?`,
`first` and `second`, so each returns the same value or the same error.
`Length` and `IsEmpty` return a Go `int` and `bool` with a nil `error`, or
the builtin's error for a value with no length. `First` and `Second` return a
stored error element as the error, as the evaluator raises it. Each checks the context
first and charges no step. `LVal.MapKeys`, `LVal.Len` and `v.SeqCells()` make
none of these checks.

**Go forms of more builtins.** Each form below shares the body of its builtin,
so it returns the same value, or the same error condition and message, with
the same allocation checks. Each checks the context first, as `CallBuiltin`
does, and charges no step of its own. Each returns its value with an
`error`, as above; a form shown without a result type returns
`(*LVal, error)`.

| Builtin | Go form |
|---------|---------|
| `assoc` | `env.MapAssoc(m, k, v) (*LVal, error)` (copies `m`; `MapPut` is `assoc!`) |
| `dissoc`, `dissoc!` | `env.MapDissoc(m, k)` (copies `m`), `env.MapDelete(m, k) (*LVal, error)` (changes `m`) |
| `car`, `cdr`, `rest` | `env.Car(seq)`, `env.Cdr(seq)`, `env.Rest(seq) (*LVal, error)` (`cdr` and `rest` return a view of `seq`, as the builtins do) |
| `key?` | `env.MapHasKey(m, k) (bool, error)` |
| `nth` | `env.Nth(seq, n) (*LVal, error)` |
| `map` | `env.MapSeq(kind, fn, seq) (*LVal, error)`; `env.MapSeqFunc(kind, seq, f)` for a Go `f` |
| `concat` | `env.Concat(kind, seqs...) (*LVal, error)` |
| `zip` | `env.Zip(kind, list, lists...) (*LVal, error)` |
| `slice` | `env.Slice(kind, seq, start, end) (*LVal, error)` |
| `append` | `env.Append(kind, seq, vals...) (*LVal, error)` (a new sequence; `seq` is unchanged) |
| `append!` | `env.AppendInPlace(seq, vals...) (*LVal, error)` |
| `make-sequence` | `env.MakeSequence(start, stop, step...) (*LVal, error)` |
| `copy` | `env.DeepCopy(v) (*LVal, error)` |
| `to-int` | `env.ToInt(v) (int, error)` |
| `to-bytes` | `env.ToBytes(v) ([]byte, error)` (for bytes `v`, the result is `v`'s own storage: read-only) |
| `+`, `-`, `*` | `env.Add(xs...)`, `env.Sub(xs...)`, `env.Mul(xs...) (*LVal, error)` |
| `mod` | `env.Mod(a, b) (*LVal, error)` |
| `=`, `<`, `<=`, `>`, `>=` | `env.NumEqual`, `NumLess`, `NumLessEqual`, `NumGreater`, `NumGreaterEqual(a, b) (bool, error)` |
| `string=`, `string<`, `string>` | `env.StringEqual`, `StringLess`, `StringGreater(a, b) (bool, error)` |
| `debug-stack` | `env.DebugStack() (*LVal, error)` |

The sequence forms take the type specifier as a `lisp.SeqKind` constant, so
the compiler checks it. The index and the bounds are `*LVal` values, as the
builtins take them.

| `SeqKind` | Type specifier | Accepted by |
|-----------|----------------|-------------|
| `SeqList` | `'list` | `MapSeq`, `Concat`, `Zip`, `Slice`, `Append` |
| `SeqVector` | `'vector` | `MapSeq`, `Concat`, `Zip`, `Slice`, `Append` |
| `SeqString` | `'string` | `Concat`, `Slice` |
| `SeqBytes` | `'bytes` | `Concat`, `Slice`, `Append` |
| `SeqNil` | `()` | `MapSeq` (calls `fn` for its effects and returns `()`) |

A form given a kind its builtin refuses returns the builtin's error for that
type specifier. The zero `SeqKind`, and any value outside the constants,
returns the builtin's error for an unknown symbol, printed as `SeqKind(n)`.

Upgrade from v1.82.0: pass `lisp.SeqList` in place of `lisp.Symbol("list")`,
and so on for each row above. Pass `lisp.SeqNil` in place of `lisp.Nil()`.

`MapSeq` calls `fn` as `map` does: each call checks the
context and charges one step. `Add` and `Sub` take every operand at once,
because a float anywhere makes the builtin sum in float from the start.
`DeepCopy` honours the runtime's value-depth limit, which `LVal.Copy` does
not. `list` and `vector` need no form: `lisp.Cells(xs).Clone().List()` and
`lisp.Cells(xs).Clone().Vector()` return the same values. Clone `xs` for both.
Without the clone the result shares the backing array and spare capacity of
`xs`, so a later write to `xs` changes it.

**Which builtins have a Go form: `lisp.BuiltinGoHelper(name)`.** It returns
a `lisp.GoHelper` for a builtin that has one: `Method` names the `LEnv`
method above, or `Note` names the Go to write when there is no method (a type
test for `list?`, `lisp.Cells{...}.Vector()` for `vector`; these make no
context check). Every method whose doc says it "returns what the X builtin
returns" is in the table, and a test checks each method against
`CallBuiltin` of its builtin on values of every type. `elpsvet`'s `elpsidiom`
analyzer reads it: it rewrites a `CallBuiltin` whose method takes the
builtin's arguments as `*LVal` values, and gives a hint on each
`lisp.BuiltinFunc("x")` outside a test file when `x` has a Go form. Keep
`CallBuiltin` where the form does not fit, such as a spread argument list for
a method with fixed arguments.

**`env.CallFunction(fn, args...)` and `env.ApplyFunction(fn, args)`** return
what `(funcall fn args...)` and `(apply fn args)` return, with the same checks
in the same order: a symbol resolves to its global function, and a macro or a
special operator raises the builtin's error. Each checks the context first,
charges no step of its own and does not write its arguments. Use them from a
Go builtin in place of `env.CallBuiltin` of `funcall` or `apply`. The
builtins mark the calling frame terminal so that the callee's tail call can
reuse it; a Go frame cannot be unwound, so these make every call a plain call
(luthersystems/elps#852).

**`env.CallValue(fn, args...)`** returns what the evaluator returns for the
call form `(f args...)` when `f` is a variable that holds `fn`, as when the
Lisp called a callback it was handed. It differs from `CallFunction` in one
check: the evaluator calls only a function value, so a symbol raises instead
of naming a global function. An error value `fn` comes back as it is. Any
other value that is not a function raises "first element of expression is
not a function: TYPE"; the message names the type, where the evaluator prints
the value, so its size is bounded. A macro or special operator raises
`error`, since Go cannot expand it over the unevaluated arguments.
**`env.CheckCallable(fn)`** is that check alone, with the context check first,
for a port that must refuse `fn` before it does the work of the arguments; it
returns the error, or nil. Neither charges a step of its own.

**`env.MapSeqFunc(kind, seq, f)`** returns what `MapSeq` returns when `fn` is
the Go function `f`, which returns `(*LVal, error)` like a form:
`MapSeqCells`'s check of `seq`, the allocation check
(not for `SeqNil`), and one step and context check before each call of `f`,
in `map`'s order. Use it where the Lisp mapped a lambda whose body the port
writes in Go, in place of a hand-written loop over `MapSeqCells`.

**Testing a Go copy of a builtin: `elpstest/oracle`.** The package compares
Go code with the builtin it copies, with the builtin as the oracle.
`oracle.Values()` returns fresh inputs of every type a builtin can be handed,
`oracle.Same` requires the same value (floats bit for bit) or the same error
condition, and `oracle.Sweep` cancels the context at each check the builtin
makes and requires the Go code to stop at the same checks. `elpstest.ParityCheck`
compares a native with the Lisp source it replaces; use `oracle` where the
reference is a builtin called from Go.

**`env.MapOf(kv ...)`** is `SortedMapOf` with Go keys and values. A key is a
`string` or an `*LVal`. A value is an `*LVal` (a nil `*LVal` becomes `()`), a
`string`, `int`, `float64`, `bool`, `[]byte`, `[]*LVal` (a list) or `Cells`
(a list). It converts each pair and returns what `SortedMapOf` returns for
the converted arguments, so the checks, the map and the error are the same.
It panics on a key or value of another type, because that is a programming
error; `elpsidiom` reports one at build time. Use `lisp.NativeOf` for a
native value and `lisp.StringList` for a `[]string`.

```go
return env.MapOf("id", id, "type", typ, "count", n)
```

**`lisp.MapOf(kv ...)`** builds the same map with no checks: no context
check and no allocation check. `env.MapOf` is the checked form; use it where
the Lisp called `sorted-map`. `lisp.MapOf` converts keys and values as
`env.MapOf` does and panics on an odd count. Its result is the result of
`lisp.SortedMap()` followed by `MapSetLVal` for each pair, so a later
duplicate key replaces an earlier one. Use it where Go code fills a map it
just built.

**`v.SeqCells()`** returns the cells of a list or a one-dimensional vector
and `true`, or `nil, false` for any other value, a multi-dimensional array
included. The cells are the value's own storage, so treat them as read-only.

**`lisp.FunInPackageDoc(pkg, fid, formals, fn, doc)`** is `FunInPackage`
with a docstring, in the layout registered builtins use, so `Docstring`
returns `doc`. Do not write `fun.Cells[1]` after `FunInPackage`.

**Iterating a map: `m.All()`, `m.Keys()` and `k.Name()`.** `All` is an
`iter.Seq2[lisp.MapKey, *lisp.LVal]` and `Keys` an `iter.Seq[lisp.MapKey]`,
in `MapRange`'s order. `k.Name()` returns the spelling of a string or symbol
key.

```go
for k := range in.Keys() {
	if name, ok := k.Name(); ok && strings.HasPrefix(name, "$") {
		return nil, reject(name)
	}
}
```

Both yield nothing for a value that is not a map, where `MapKeys` panics, so
use them after a map check. Neither makes a check or charges a step; where
the Lisp called `keys`, use `env.MapRange`. `Keys` reads keys only: it loads
no lazy value of a template map and builds no list. `All` loads every lazy
value, as `MapRange` does. Breaking out of the loop early is safe.

**Static checks for ports: `elpsvet/idiom`.** Add `idiom.Analyzer`
(`elpsidiom`) to your module's vet tool. With category `info` it reports
code that a helper above states more plainly, and `-fix` applies the
mechanical rewrites: `v.Type == lisp.LError`, `lisp.GoError(v) != nil` and
`v != nil && v.Type == lisp.LError` to `v.IsError()`, a symbol compare (with
or without a `v != nil` test before it) to `v.IsSymbol(name)`,
`lisp.QExpr`, `lisp.SExpr` and `lisp.Vector` over a slice literal to
`lisp.Cells{...}.List()`, `.SExpr()` and `.Vector()`, `lisp.Array(nil, x)`
to `lisp.Vector(x)`, the `Runtime.CheckAlloc` pattern to `env.CheckAlloc`,
a `CallBuiltin` of `sorted-map` to `env.MapOf` or `env.SortedMapOf`, and
of any builtin whose `lisp.BuiltinGoHelper` method takes `*LVal` arguments
and returns what `CallBuiltin` returns, `(*LVal, error)` (`assoc!`, `get`,
`first`, `car`, `dissoc`, ...) to that method, and a
`lisp.SortedMap()` and `MapSetString` chain to `lisp.MapOf`. Each rewrite
keeps behaviour identical for a non-nil value; the package doc of
`elpsvet/idiom` lists the limits. The hints, which have no fix, suggest `Keys`, `All`, `AsMap` and `Lookup`, an
`ArgReader` read, `FunInPackageDoc`, `SeqCells`, `NativeValue`, `FuncE`,
`Func1E`..`Func3E`, `MapRange`, `StringList`, and `ArrayParts`,
`lisp.Vector(nil)` and `SetArrayCells` for code that indexes an array's
`Cells`. With category `error` it reports these mistakes:

- `fmt.Errorf` or `errors.New(err.Error())` over a Lisp error in a `FuncE` or
  `Func*E` body, or in a function whose error such a body returns.
- A `*lisp.ErrorVal` in a result list, which makes a typed nil.
- `lisp.ResultAs[T]` over `get`, `funcall`, `apply`, `nth`, `first`,
  `second`, `aref`, or their helpers `env.MapLookup`, `env.First`,
  `env.Second`, `env.CallFunction`, `env.CallValue` and `env.ApplyFunction`, whose result type
  varies.
- A `Func*E` builtin registered with formals other than its required
  arguments.
- An `env.MapOf` key or value of a type that `MapOf` does not accept.

`elpsvet/builtinstate` and `elpsvet/ownpkg` read `FuncE`, `Func1`..`Func3`
and `Func1E`..`Func3E` bodies, so add them too.

### Inspecting local variables

`env.Locals()` returns the local variables visible from an environment,
sorted by name, as `[]lisp.Binding{Name, Value}`. A Go builtin's `env` has
the caller's lexical scopes as parents, so inside a builtin it reports the
variables in scope at the call site: function parameters, `let` bindings and
`flet`/`labels` local functions (the function is the value) of every
enclosing scope, the innermost binding winning when a name
is shadowed. Package globals are not included (read them with `env.Get`).
The debugger's variables pane uses the same walk.

```go
// (trace-locals) prints the caller's local variables to the runtime's Stderr.
func builtinTraceLocals(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
	for _, b := range env.Locals() {
		fmt.Fprintf(env.Runtime.Stderr, "%s = %v\n", b.Name, b.Value)
	}
	return lisp.Nil()
}
```

```lisp
(defun area (width height)
  (let ((result (* width height)))
    (trace-locals)   ; prints height = 3, result = 6, width = 2
    result))
(area 2 3)
```

The values are the live bound values, not copies: never mutate them, and
`Copy` any value kept after the builtin returns.

### Names a closure captured

`lisp.CapturedNames(fn)` returns the names bound in the frames a lambda
captured, sorted and with each name once. It walks from the lambda's
innermost captured frame up to and including the root environment's own
scope. A host can bind a name in the root with `Put`, and evaluation finds
it before a package global, so the lambda captures it. Package globals are
not included: they live in package tables, not in any environment's scope.

```go
names, ok := lisp.CapturedNames(env.Get(lisp.Symbol("f")))
// (set 'f (let ((n 1) (b 2)) (lambda (x) (+ n b x))))
// names = ["b" "n"], ok = true
```

- It lists every name the frames bind, including names the lambda's code
  never reads.
- A lambda with no captured bindings, such as a top-level `defun` under a
  root that binds nothing, returns an empty slice and `true`.
- A template fork keeps the root's bindings. A closure restored by
  `LoadDurable` hangs off the loading environment's root, so it lists that
  root's names, not the dumping root's: the document never saves the root.
- It returns `nil, false` for anything that is not a lambda: builtins,
  macros, special operators and non-function values.
- It returns names only. The captured environment stays unexported
  (luthersystems/elps#382), so the result gives no way to read or rebind
  the captured values.
- It evaluates nothing and charges no steps, so a host can call it outside
  any step budget, and the answer does not depend on one.

### Builtins as registered

Each runtime records every builtin as it was registered, keyed by package
and name (luthersystems/elps#800). Rebinding the name does not change the
record. Use it to ask whether a function value is a particular builtin:

```go
reg := env.Runtime.Registry

// The builtin registered as lisp:car, whatever lisp:car holds now.
car := reg.RegisteredBuiltin("lisp", "car")

// Which registered builtin is fn?
if pkg, name, ok := reg.RegisteredBuiltinName(fn); ok {
	fmt.Println(pkg + ":" + name) // for example lisp:car
}
```

| Method | Returns |
|---|---|
| `(*PackageRegistry).RegisteredBuiltin(pkg, name)` | The function, macro or special operator registered as `pkg:name`, or nil. |
| `(*PackageRegistry).RegisteredBuiltinName(fn)` | The package and name `fn` was registered under, and `ok`. |

- Registration is `LEnv.AddBuiltins`, `LEnv.BindBuiltins`, `LEnv.AddMacros`,
  `LEnv.AddSpecialOps` and `LEnv.RegisterBuiltins`, and the `elpsutil`
  loaders that call them.
- `set`, `set!`, `defun`, `Put` and a shadowing binding in another package
  change no entry. Only a later registration of the same package and name
  replaces it. The replaced builtin then answers `ok == false`.
- `ok` is true only for a value registration created, or a header that
  shares its function data (a symbol lookup returns such a copy). A lambda,
  a builtin made by `lisp.FunInPackage`, a captured builtin (a libschema
  validator, for one), a native and a non-function answer `ok == false`.
- The answer comes from a registration record stored with the function,
  never from its `FID`. Any code can construct a function with any `FID`.
- A registered function's header is immutable. Writing its fields from Go
  (`Str` included) is undefined, as for any value elps owns.
- A template publishes the whole registry, also a builtin no name binds
  any more, so a builtin policy is asked about it too. Cold environments,
  eager and lazy template VMs and prewarmed VMs give the same answers. Each
  VM shares the source's records and has its own function values. In a lazy
  VM, the first `RegisteredBuiltin` call for a name builds that value.
- An unknown package or name returns nil, and a nil registry answers
  nothing. Neither method evaluates code or charges steps.
- `RegisteredBuiltin` and `RegisteredBuiltinName` see every registration,
  exported or not.
- A builtin built at run time without registration, for example a Go
  closure passed to `lisp.FunInPackage` and bound with `Put`, stays
  unregistered: `RegisteredBuiltinName` answers `ok == false` for it.

#### Builtins without a name

`LEnv.RegisterBuiltins(defs...)` registers builtins in the current package
and binds no name (luthersystems/elps#907). It returns the function values.
Use it for a helper that only Go calls, such as the target of a Go macro's
expansion. An expansion can hold the function value as the head of a call,
so the helper needs no name that Lisp can reach, and a phylum cannot call it
or come to depend on it.

```go
env.InPackage(lisp.String("utils"))
env.RegisterBuiltins(elpsutil.Function("step-enter", lisp.Formals("id"), stepEnter))

// In the Go macro, which runs in every VM of a template:
fn := env.Runtime.Registry.RegisteredBuiltin("utils", "step-enter")
return lisp.SExpr([]*lisp.LVal{fn, id})
```

- The registry knows it as any other builtin: `RegisteredBuiltin`,
  `RegisteredBuiltinName`, a template's builtin policy (approve the value
  `RegisterBuiltins` returned, by identity) and durable dumps.
- Stack frames name it, as they name a bound builtin.
- Lisp lookup, qualified or after `use-package`, `(builtin 'PKG:NAME)`, the
  export list, `elps doc` and completion do not see it.
- A Go macro gets the value with `RegisteredBuiltin` in the env it runs in.
  Each template VM has its own value, so the macro must not hold the value
  `RegisterBuiltins` returned.
- It panics on a name the package binds or a builtin is registered under. A
  later `AddBuiltins`, `AddMacros` or `AddSpecialOps` of the name replaces
  the registration.

Lisp code reads the same registry through `(builtin 'PKG:NAME)` and
`(builtin-name f)` in the `lisp` package (see the language reference).
`builtin` finds only exported names, and refuses an unexported one with
the error of an unregistered name. `builtin-name` names any registered
builtin.

`(*Package).FirstNameOf(fn)` returns the first name, in sorted order, under
which a package binds `fn` itself (its function data, not its `FID`), and
builds no binding of a lazy template VM. `(*Package).FunNameByFID(fid)`
returns the first name, in sorted order, under which a package binds a
regular function of its own with that `FID`. Both read only the names bound
to that `FID`, not the whole package (luthersystems/elps#847).
`FirstNameOf` also returns how many bindings it read.

`libjson.DumpDurable` uses the registration record to save every registered
builtin by its registration, whatever its names bind. See [durable typed JSON](internals/durable-json.md#functions).

## Testing Functions

Use go package github.com/luthersystems/elps/elpstest and the lisp package
`testing` to write tests for custom packages.  See the standard library's tests
for examples of how to use these packages together.  The test definition
forms (`test`, `test-let`, `benchmark`, ...) are core `lisp` forms; they
register into the suite the `testing` package installs, which `elpstest`
loads for you.

`elpstest` piggybacks on the Go `testing` standard library: each lisp `test`
form in a file becomes a Go subtest.

```go
func TestMyPackage(t *testing.T) {
	r := &elpstest.Runner{
		// Load your package into each fresh test env (optional).
		LoaderFn: mypackage.LoadPackage,
	}
	defer r.Close()
	r.RunTestFile(t, "mypackage_test.lisp")
}
```

```lisp
; mypackage_test.lisp
(use-package 'testing)

(test "adds numbers"
  (assert= 3 (+ 1 2)))
```

### Measuring a builtin's step charge

A builtin's step charges decide whether an evaluation fits a step limit, so
an embedder pins them in tests. Call the builtin directly from Go: no form is
evaluated, so every step the runtime records is the builtin's own charge.

```go
env := elpstest.NewStepEnv() // counts steps, no limit
out, steps := elpstest.CallBuiltinFunc(t, env, mypackage.BuiltinSum, lisp.Int(1), lisp.Int(2))
require.Equal(t, 3, out.Int)
require.Equal(t, int64(2), steps)

// An error path: CallBuiltinFunc fails the test on an error, so measure by hand.
var res *lisp.LVal
steps = elpstest.StepsCharged(env, func() { res = mypackage.BuiltinSum(env, lisp.QExpr(nil)) })
require.True(t, res.IsError())
require.Equal(t, int64(0), steps)
```

`CallBuiltinFunc` calls the Go function as is: it binds no formals, so pass
the argument list in the shape the function reads.

The runtime counts steps only while it has a step limit or a context, so an
env from `lisp.NewEnv` measures 0. `NewStepEnv` and `elpstest.EnableSteps`
give the runtime a background context.

### Parity tests for a Lisp-to-Go migration

`elpstest.ParityCheck` runs a native and the verbatim Lisp definition it
replaces, each in a fresh environment, over fixed and seeded generated
argument lists. It reports every difference in the result, the error
condition and message, the step count, and the writes (an `Observe`
expression evaluated after the call):

```go
elpstest.ParityCheck{
	Runner:   &elpstest.Runner{LoaderFn: loadWithNatives}, // registers cc:incr-key
	Legacy:   `(defun incr-key (m k n) (assoc! m k (+ (let ([x (get m k)]) (if (nil? x) 0 x)) n)))`,
	LegacyFn: "incr-key",
	NativeFn: "cc:incr-key",
	Setup:    `(set 'm (sorted-map "a" 1))`,
	Observe:  `m`,
	Cases:    [][]string{{"m", `"a"`, "1"}, {"m", `"b"`, "2.5"}, {"3", `"a"`, "1"}},
	Gen:      genIncrArgs, N: 200, Seed: 1,
}.Run(t)
```

Arguments are Lisp source evaluated on each side, so each side gets its own
fresh values. With `StepBudget` set, both sides run under that budget and must
fail (or succeed) alike; step counts are not compared then, because a native
that charges in bulk overshoots the budget where the Lisp stopped one step
past it. `Diff` returns the differences without failing the test.

`Extra` takes `elpstest.ParityCase` values for what source text cannot say:
`GoArgs` builds Go-valued arguments per side (a map with a custom backing,
say), `Setup` runs after the check's own, and `StepDelta` is the step
difference a native is meant to have (negative when it charges less). For
`Cases` and `Gen`, `StepDelta func(args []string) int64` does the same, so a
native with an intended difference keeps its step check instead of setting
`IgnoreSteps`.

## Working with lisp types

All lisp values are represented in Go as the LVal type.  The lisp type of a
value can determined by checking the LType value stored in the LVal.Type field.

In general, a function **MUST NOT** modify fields of an LVal.  There are cases
where functions are "destructive" and modify storage referenced by certain data
types.  However even these functions **MUST NOT** modify top-level top level
LVal fields in order to maintain soundness of computation.  For example, a
destructive function may be defined that modifies LVal.Cells[0] by re-assigning
it to a new value.

```go
v.Cells[0] = Int(-v.Cells[0].Int)
```

On the other hand, it would be invalid behavior to instead set the value of
`v.Cells[0].Int` to a new value.  Such a modification may cause side effects in
unexpected places.

### Primitive types

String values (those with Type equal to `LString`) and Symbols (those with Type
`LSymbol`) store their data in the LVal.Str field.  Floats and Ints store their
data in the LVal.Float and LVal.Int fields respectively.

Lists are stores as SExpr types. Though typically, when returning a list from a
function, a quoted SExpr is desired.  Quoted SExprs can be conveniently created
using the `QExpr()` function.

```go
return QExpr([]*lisp.LVal{lisp.Int(1), lisp.Int(2), lisp.Float(3.0)})
```

A quoted symbol (`'sym`) is an `LSymbol` whose quoted flag is set: build one
with `lisp.Quote(lisp.Symbol("sym"))` and test for one with
`v.Type == lisp.LSymbol && v.IsQuoted()`.

**API change (#732).** The `lisp.LQSymbol` type tag and the `lisp.QSymbol`
constructor are removed. Nothing in the interpreter produced an `LQSymbol`;
replace `lisp.QSymbol(s)` with `lisp.Quote(lisp.Symbol(s))` (it renders the
same, `'s`) and drop `lisp.LQSymbol` from `switch` statements. Every `LType`
declared after it is one lower numerically, so do not persist `LType` numbers.

### Boolean values

The only false value in the elps language is nil `()`, an empty expression.  An
LVal can be checked as nil by calling its `IsNil()` method.  Instead of calling
`IsNil()` to determine the falsehood of a value the `True` function will
determine a value's truth value.

```go
ok := env.Eval(lisp.SExpr([]*lisp.LVal{"ok?"}))
if lisp.True(ok) {  // equivalent to !ok.IsNil()
    fmt.Println("ok")
}
```

### Maps

Use `l := lisp.SortedMap()` to construct an empty sorted map LVal. In a
builtin, use `env.SortedMapOf(k1, v1, ...)` to build a map with the checks of
the `sorted-map` builtin (see "Building a sorted map" above). Keys may be
ints, strings or symbols; floats are not supported. Symbol keys are coerced to
string to avoid programming errors causing symbol and string keys with equal
string values from existing in the same map. An int key is distinct from the
string spelling the same digits (`lisp.Int(1)` and `lisp.String("1")` are two
keys), and int keys sort before string and symbol keys, in numeric order.
`GoMap` converts an int key to a Go `int`.

**Compatibility note for embedders (int keys, #733).** Three behaviours Go
code can observe changed when int keys were added:

- `MapSetLVal(lisp.Int(n), v)` on a stock map used to return an
  `unhashable type` error; it now stores the entry.
- `Keys()`, `Entries()`, `MapKeys()` and `MapEntries()` of a stock map can now
  return `LInt` keys (first, in numeric order). Code that assumed every key is
  an `LString` or `LSymbol` and read `key.Str` must handle `LInt`.
- `json:dump` of a map whose keys include an int -- a stock map or your own
  `Map` implementation -- used to fail with an invalid key type error; it now
  writes the int as its decimal string (`{"7":...}`), and fails only when that
  spelling is also one of the map's string keys. `json:load` still produces
  string keys only, so such a map does not round-trip to int keys.

Use `l.MapSetString(k,v)` (string key) or `l.MapSetLVal(k,v)` (LVal key) to
set keys on the map, which returns the mutated map. `v` must be an LVal.

Use `lisp.AsMap(l)` and then `lisp.Lookup[T](m, k)` to read the value of `k`
(see "Values as Go types" above). `MapGetString`, `MapGetLVal` and `MapGet`
are gone: `MapGetString` read as if it returned a string, and all three
returned an error value for a missing key.

`MapSet`, which takes the key as `interface{}` and rejects any other key type
only at run time, is deprecated in favour of the typed forms.

Use `l.MapKeys()` to return the LVal list of keys in hte map.

### Conversion functions

Additionally, types can be converted from an LVal into a native Go type using
the functions GoString, GoInt, GoFloat, etc.

```lisp
(set 'data "hello")
```

An application could extract the string "hello" using the following code.

```go
s, _ := GoString(env.GetGlobal(lisp.Symbol("data")))
if s != "hello" {
    panic(s)
}
```

These functions for converting types to native values are experimental in
nature and their semantics could change.

### Typed JSON

`libjson.DumpTyped` and `libjson.LoadTyped` implement `:typed true` on the
`json:dump-bytes`, `json:dump-string`, `json:dump-message` and matching load
family. Typed JSON preserves elps types with Transit-verbose tag spellings on
the elps canonical byte form: shortest round-trip number text, UTF-8 byte key
order and the plain encoder's escape set, with float types preserved. A host
can store values and read them back with the same types in another process or
release. `libjson.Tag`, `libjson.Untag` and `libjson.Canonize` define the
format: `DumpTyped(v)` writes the bytes of `Dump(Tag(v), false)`.

```go
v := lisp.QExpr([]*lisp.LVal{lisp.Int(1), lisp.String("a"), lisp.Symbol(":k")})
b, err := libjson.DumpTyped(v) // ["~#list",[1,"a","~:k"]]
if err != nil {
    return err // a function, native, error or cyclic value cannot be stored
}

back, err := libjson.LoadTyped(b)
if err != nil {
    return err // bytes DumpTyped could not have produced
}
```

`libjson.Tag(v)` returns a plain JSON value. `libjson.Untag(v)` restores its types.
`DumpTyped(v)` writes exactly `Dump(Tag(v), false)` without building the transformed value.
`LoadOpts{Strict: true, ExactIntegers: true}` accepts canonical plain bytes for composition with `Untag`.
Whole floats use `~d` plus plain float text, including `~d1`, `~d-0`, and `~d1e+21`.

For hashing and cache/state keys, use canonical output and let errors fail the
operation. An explicit string-number mode fixes the numeric representation:

```go
key, err := libjson.DumpWith(v, libjson.DumpOpts{Canonize: true, StringNumbers: false})
if err != nil {
    return err
}
sum := sha256.Sum256(key)
```

Canonical bytes are frozen and equal plain dump with the same explicit number
mode whenever canonize succeeds. See [Hashing guidance](typed-json.md#hashing-guidance).

The encoding is finer than `equal?`: `1` and `1.0` encode differently, so do
a string and a symbol of one spelling. `DumpTyped` returns an error, never a
lossy encoding, for any value it cannot represent. `LoadTyped` is safe on
untrusted input: it never panics, accepts only canonical bytes, and stops at
the limits set by `WithTypedMaxDepth`, `WithTypedMaxBytes` and
`WithTypedMaxValues` (defaults `DefaultTypedMaxDepth`, `DefaultTypedMaxBytes`,
`DefaultTypedMaxValues`); a limit error wraps `ErrTypedLimit`.
`WithTypedCharge` meters an encode as its output grows. Every value
`LoadTyped` returns is freshly allocated, so the caller owns it.

## Operating on Go types

To pass a native Go value to lisp code wrap it in a call to `lisp.Native()` so
the value can be put into an S-expression.

```go
    lisptime := libtime.Time(time.Now())
    expr := lisp.SExpr([]*lisp.LVal{lisp.Symbol("my-function"), lisptime})
```

For the standard time library, use `libtime.Time` and `libtime.Get` rather
than asserting the native payload to `time.Time`. The payload is private;
both boundaries isolate timezone objects while preserving their calendar
rules. `Get` returns an independent Go time that the caller can freely use.
Other host-native types can use `lisp.NativeValue[T]` to check the value header
and unbox their own payloads.

```go
func builtinPrintTime(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
    lisptime := args.Cells[0]
    if lisptime.Type != lisp.LNative {
        return env.Errorf("argument is not a time: %v", lisptime.Type)
    }
    t, ok := libtime.Get(lisptime)
    if !ok {
        return env.Errorf("argument is not a time: %v", lisptime)
    }
    fmt.Println(t.Format(time.RFC3339))
    return lisp.Nil()
}
```

Lisp code can operate on primitive Go types and structs using the golang
package.

```go
type AppData struct {
    Person struct {
        Name string
    }
}
```

Given the above struct definition, when an AppData object is wrapped with
`lisp.Native()` lisp code can extract exported struct fields using functions in
the golang package.

```lisp
(defun print-name (app-data)
    (let* ( (person (golang:struct-field app-data "Person"))
            (go-name (golang:struct-field app-data "Name"))
            (name (golang:string go-name)))
        (debug-print (string:format "My name is {}" name))))
```

### Equality of native values

`equal?` cannot look inside a Go payload, so a native value compares in one
of three ways (luthersystems/elps#997):

- A payload that implements `lisp.NativeEqualer` decides. `equal?` calls
  `EqualNative` on the first operand's payload, or on the second's when only
  that one implements it, and passes the other payload. When both implement
  it with different types, both calls must return true. Two payloads that
  are the same pointer are equal without a call.
- A payload of a scalar Go type (a bool, number or string kind, such as
  `time.Duration`) is `equal?` to a payload of the same type and value. Two
  `time.Time` payloads compare with `Time.Equal`. A pointer, unsafe pointer
  or channel payload compares by address, except that a pointer to a
  zero-size type is equal only to the same LVal (Go leaves the address
  comparison of distinct zero-size variables unspecified).
- Any other payload is `equal?` only to the same LVal.

```go
type Money struct{ Cents int64 }

func (m Money) EqualNative(other any) bool {
	o, ok := other.(Money)
	return ok && o.Cents == m.Cents
}
```

`EqualNative` must be an equivalence (reflexive, symmetric and transitive),
deterministic, and must not change either payload. Every endorser of a
transaction must compute the same answer. libtime's time payload implements
it with `time.Time.Equal`.

## Errors and Host Panics

The language reference (`elps doc --guide`, "Errors" and "Host Panics")
describes how Lisp code raises, handles and rethrows conditions, and why
`internal-panic` escapes catch-all handlers. This section covers the Go side.

### Go errors

For Go embedders, `GoError` still returns an `*ErrorVal`; `errors.Unwrap`,
`errors.Is` and `errors.As` can recover the original Go error. `rethrow`
preserves that error and its original stack. Host errors implementing
`NativeCloner` retain their usual copy behavior.

Passing an `*ErrorVal` back into `Error` or `ErrorCondition` returns that
same value, condition and stack intact, so a handler can hand back exactly
what it was given. Passing a Go error that merely *wraps* an `*ErrorVal`
(`fmt.Errorf` with `%w`) is a request to reclassify: the result carries the
condition you asked for and the wrapper's text as its message, and
`errors.As` still reaches the inner value. The one exception is a wrapped
`internal-panic`, which keeps its identity so the marker of a host fault
survives a host wrapper.

### Host panics

If Go code called during evaluation — a builtin or special operator supplied
by the host — panics, the interpreter recovers the panic and returns an error
with the condition `internal-panic`.
This also applies to direct Go calls through `FunCall`, `FunCallContext`,
`EvalSExpr`, `MacroCall`, `SpecialOpCall` and `New`, and to source reader,
input stream and library callbacks used by the `Load*` methods. Debugger and
profiler callback panics are recovered at these evaluation/call boundaries.

The carve-out that stops `ignore-errors`, `try` and the catch-all `condition`
handler from swallowing the panic keys off a Go stack snapshot the interpreter attaches
when it recovers the panic, not off the condition name. Embedders testing for
one should use `lisp.IsInternalPanic(v)` rather than comparing the condition
name.

The resulting error also carries the Go stack captured at the panic site, so
an embedder can identify the offending Go function.

Recovery does not invoke debugger error hooks: the debugger may itself have
failed while holding a lock. Ordinary errors still notify the debugger.
Panic diagnostics preserve primitive values and Go runtime fault messages;
other payloads are described by type without calling application
`String`, `Error` or `Format` methods, which could re-enter the failed object.

Optional cache hooks have a different fallback: a panic in `ReaderIdentity`,
`LoadCache.Load` or `LoadCache.Store` disables that operation and the source
is parsed or evaluated without it. Diagnostics to `Stderr` are best effort;
a panicking diagnostic writer is not retried. Nested loads from these hooks
bypass identity and cache hooks on the same runtime.

### Source names in error stacks

The `"file"` key of each frame `error-stack` returns, like the file in a
rendered stack trace, is the `name` your `SourceLibrary.LoadSource` returned
for that file -- not a host path. `RelativeFileSystemLibrary` and the other
built-in libraries return the bare file name (`filepath.Base`).

A custom `SourceLibrary` should return names that do not depend on the host:
no absolute paths, home directories, temporary directories or machine names.
Lisp code can read these names through `error-stack` and fold them into
results, so where several peers must compute identical results from the same
program (a replicated ledger, for example), a name that differs between
machines makes their results differ.

`lisp.Int(x)` returns a new value that the caller owns, as `lisp.Float(x)`
does. `lisp.SharedInt(x)` is a variant that allocates nothing: when `x` is
small (-16 to 1023) it returns a shared, immutable value, as `lisp.Nil()`
and `lisp.Bool()` do. The kernel builtins use it. Do not write the fields of
a value `lisp.SharedInt` returned, and do not rely on two calls returning
different pointers. `SetSource` on it does nothing. If you are not sure,
call `lisp.Int`. The `elpsfreshness` analyzer reports a field write on the
result of `lisp.SharedInt`.

In `elpscheck` builds, detected ownership, sealed-program and singleton
corruption deliberately remain hard Go panics so recovery cannot hide a
failed invariant. These developer checks are distinct from language errors.

## Execution Limits

The language reference (`elps doc --guide`, "Execution Limits") describes each
limit as a Lisp program experiences it: what it bounds, its default, and the
condition it raises. This section covers how a Go host configures and
observes them.

### Configuring limits

Limits are set with `lisp.Config` options passed to `lisp.InitializeUserEnv`:

```go
env := lisp.NewEnv(nil)
lisp.InitializeUserEnv(env, lisp.WithMaxSteps(1000000))
```

| Option | Default | Notes |
| --- | --- | --- |
| `WithMaxSteps(n)` | unlimited | Steps per top-level evaluation (see below). |
| `WithMaxAlloc(n)` | 10,485,760 (`DefaultMaxAlloc`) | Per-container size cap in bytes or elements; non-positive selects the default. Stored in `Runtime.MaxAlloc`. |
| `WithMaxMacroExpansionDepth(n)` | 1,000 (`DefaultMaxMacroExpansionDepth`) | Successive macro expansions; nonpositive selects the default. |
| `WithMaximumPhysicalStackHeight(n)` | 25,000 (`DefaultMaxPhysicalStackHeight`) | 0 disables the check. |
| `WithMaxEvalNesting(n)` | 100,000 (`DefaultMaxEvalNesting`) | A negative value disables the check. |
| `WithMaxTailIterations(n)` | 1,000,000 (`DefaultMaxTailIterations`) | 0 disables the check. |
| `WithMaximumLogicalStackHeight(n)` | 0, disabled (`DefaultMaxLogicalStackHeight`) | Opt-in logical (virtual) stack limit. |
| `WithMaxValueDepth(n)` | 1,000,000 (`lisp.MaxValueDepth`) | Must be at least 1024. |
| `WithMaxSleep(d)` | one hour (`DefaultMaxSleep`) | Ceiling that the `:max` of a host sleep built on `libtime.BuiltinSleep` cannot exceed. |

`WithMaxMacroExpansionDepth(n)` selects the limit; a nonpositive value uses
the default of 1,000.

The physical stack limit can be overridden with
`lisp.WithMaximumPhysicalStackHeight(n)`; 0 disables the check, which is not
recommended.

Override the evaluation nesting limit with `lisp.WithMaxEvalNesting(n)`; a
negative value disables the check, which re-exposes the host process to an
unrecoverable stack overflow.

Override the tail-iteration limit with `lisp.WithMaxTailIterations(n)`; 0
disables the check.

The logical stack height limit is disabled by default. Callers who
specifically want it can opt in with `lisp.WithMaximumLogicalStackHeight(n)`.

`lisp.WithMaxValueDepth(n)` sets the runtime limit to any value **at least 1024**.
Both lowering and raising the default are supported because these traversals
are iterative. Invalid options return an error. Copying (including condition
data), equality, JSON dumping, quasiquote, macro stamping
and template admission honor the runtime setting. Templates retain it in their
VMs. Depth counts traversed value edges, including internal array storage and
captured environments where visited, rather than printed delimiters alone.
APIs without a runtime, including `lisp.GoValue`, use the default limit.
`GoValue` returns an `*lisp.ErrorVal` implementing Go's `error` interface on
excessive depth; `GoSlice` and `GoMap` return `(nil, false)`. The deprecated
JSON serializer conversion methods use the same convention.

`GoValue`, `GoSlice`, `GoMap` and their `WithRuntime`/`Of` forms may return
results that share Go containers where the lisp value shared them: a list or
map reached along several paths can appear as one `[]any` or `map[any]any` in
each place. This keeps a value with nested sharing, such as one built by
`(set! x (list x x))` repeated many times, linear to convert rather than
exponential. The deprecated JSON serializer's `GoValue`, `GoSlice` and `GoMap`
follow the same rule, sharing `[]any` and `map[string]any` values the same
way. Treat converted results as read-only, or deep-copy them before mutating.

Sealing and source-location assignment use explicit stacks throughout; these
metadata-only APIs cannot return an error and finish the graph.

### Context cancellation

Pass a Go `context.Context` to any of the `*Context` methods on `LEnv`:

```go
ctx, cancel := context.WithTimeout(context.Background(), 5*time.Second)
defer cancel()

result := env.EvalContext(ctx, expr)
```

A direct Go `FunCallContext` rejects an already cancelled context before
invoking a native body.

Native callbacks temporarily expose the active context through their
environment so nested evaluations inherit it. The previous context is
restored after the callback and any terminal expression, including ordinary
errors and recovered host panics. Finishing a request must not install its
cancelled context on an environment that previously had none.

Embedded REPL callers can pass `repl.WithContext(ctx)` to bind evaluation
and input waits to a context, without installing process signal handlers.
Cancellation closes a pending REPL input wait and stops the session.

### Available Context Methods

| Method | Purpose |
|--------|---------|
| `EvalContext` | Evaluate an expression |
| `LoadContext` | Load from an `io.Reader` |
| `LoadFileContext` | Load a source file |
| `LoadStringContext` | Load from a string |
| `LoadLocationContext` | Load with explicit name/location |
| `FunCallContext` | Invoke a function |

Each method threads the context through the internal evaluation chain.
The older non-context methods (`Eval`, `Load`, etc.) continue to work
but are deprecated.  Builtins can access the current context via
`env.Context()`.

### Step accounting

The counter is reset each time an exported entry point (`Eval`,
`EvalContext`, `EvalSExpr`, `FunCall`, `FunCallContext`, `SpecialOpCall`,
`MacroCall`, or any `Load*`) is entered from outside an evaluation.  Nested evaluation — a
builtin calling back into `Eval`, a tail-call loop, the forms evaluated by a
single `Load` — shares the enclosing budget and does not refill it.  Without
that reset, `WithMaxSteps(n)` would be a *lifetime* quota: once a long-lived
runtime had executed `n` steps in total, every later evaluation would fail
however small it was.

Use `Runtime.Steps()` to read the current evaluation's usage,
`Runtime.TotalSteps()` for the lifetime total, and `Runtime.ResetSteps()`
to reset the current counter explicitly.

Steps are counted only while a step budget or an evaluation context is
configured; with neither, both counters stay at zero. Both saturate at
`math.MaxInt64` instead of wrapping.

### Charging steps from a Go builtin

The evaluator charges a native builtin's call like any other (the call form
and its arguments), but nothing for the work inside it. When a native
builtin replaces a Lisp loop — a fold over a map, say — work that cost
hundreds of steps now costs a handful, which silently loosens a
`WithMaxSteps` budget. `LEnv.ChargeSteps(n int64) error` lets the builtin
charge its work to the same budget. How many steps a unit of work costs is
the host's choice: one per element is the simplest bound on work; to keep
an existing budget's behaviour close to the Lisp it replaces, measure that
Lisp's `Runtime.Steps()` per element and charge that instead.

```go
func builtinSumValues(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
	sum := 0
	for _, x := range args.Cells[0].Cells {
		// One step per element: a host-chosen cost for the work done.
		if err := env.ChargeSteps(1); err != nil {
			return lisp.Error(err)
		}
		sum += x.Int
	}
	return lisp.Int(sum)
}
```

`ChargeSteps` returns nil when evaluation may continue and the error, an
`*ErrorVal`, otherwise; return it unchanged (`lisp.Error(err)` in a builtin
that returns `*LVal`). It applies the evaluator's own
accounting `n` times at once:

- With neither a step budget nor a context configured it counts nothing and
  returns nil, exactly as the evaluator counts nothing.
- Otherwise `Steps()` and `TotalSteps()` grow by `n`, saturating at
  `math.MaxInt64`. The whole `n` is recorded even when it overruns the budget.
- Past the budget it returns the evaluator's `step-limit-exceeded` condition
  (`lisp.CondStepLimitExceeded`) with the same message, so `handler-bind` and
  Go callers cannot tell a native overrun from an evaluator overrun. Every
  later charge or step in the same top-level evaluation fails the same way.
- Otherwise, if the evaluation's context is done, it returns
  `context-cancelled`, so a long native loop that charges per element also
  stops at a deadline.
- `n == 0` is a no-op that checks nothing. A negative `n` returns an ordinary
  error and changes no counter; charges cannot be refunded.
- A count that saturates exceeds every budget, including
  `WithMaxSteps(math.MaxInt64)`.

The charge lands on the current top-level evaluation and follows the reset
rules above. It is per-`Runtime` state: a VM created from a `Template`
charges only its own budget, and, like evaluation itself, `ChargeSteps` must
only be called from the goroutine evaluating on that runtime.

The standard library charges this way for work proportional to value size.
`json` (`load-string`, `load-bytes`, `load-message`, `dump-string`,
`dump-bytes`, `dump-message`, `message-bytes`), `base64` (`encode`,
`decode`), `string` (`split`, `join`, `repeat`, `lowercase`, `uppercase`,
`trim`, `trim-left`, `trim-right`, `trim-space`, `contains?`) and `regexp`
(`regexp-compile`, `regexp-match?`, and a string pattern compiled on demand)
charge one step per complete KiB of the input they scan, or of the output
they build (`join`, `repeat`, and the JSON encoders, which charge after
encoding). Values under 1 KiB add nothing, so step counts change only for
programs that handle larger values. A match by a very large regexp program is
the one exception; see below. The charge depends only on the values'
sizes, so it is deterministic.

Limits and choices worth knowing:

- **JSON dumps are charged after encoding.** The encoded size is not known
  until the walk finishes, so a budget cannot stop a huge dump part way. The
  value's size is still bounded by the steps that built it and by
  `WithMaxAlloc`, and the charge makes the dump fail the evaluation right
  after. The charge is deterministic because the encoded bytes are a function
  of the value alone: sorted-map entries are emitted in key order, native Go
  values go through `encoding/json` (which sorts Go map keys), and floats are
  formatted by `strconv.AppendFloat` with shortest round-trip precision. The
  one exception is a sorted-map backed by an embedder's own `Map`
  implementation, which is emitted in the order that implementation returns.
- **A regexp match charges the input text times the program size.** Go's
  RE2 engine matches in time linear in the input for one compiled program,
  but that time grows with the size of the program. The charge is one step
  per complete KiB of text x (1 + instructions / 256), where instructions is
  the size of the compiled program. A program of fewer than 256 instructions
  pays for the text only; a pattern written by hand is almost always that
  small, and counted repetition (`x{1000}`) is what makes a program large.
  The size is a function of the pattern text, so the charge is
  deterministic. The pattern text is also charged when it is compiled from a
  string, by `regexp-compile` or by a string-pattern argument compiled on
  demand.
- **`string:trim`, `trim-left` and `trim-right` charge the cutset too.** They
  charge one step per complete KiB of the text and one per complete KiB of
  the cutset.
- **Rounding.** The stdlib charges complete KiB, floor(n/1024), because the
  call's own evaluation step covers the first KiB. An embedder's builtins may
  round differently. For example, luthersystems/substrate's storage builtins
  charge every started KiB, ceil(n/1024).

Helpers for the common charges return nil to continue, or the error to
return unchanged, as `ChargeSteps` does; check a result with `err != nil`.
For n steps at once, call `env.ChargeSteps(n)`.
They charge exactly what their names say, so replacing a hand-written
`ChargeSteps` call with one changes no count:

| Helper | Charge | Use |
|--------|--------|-----|
| `env.Step()` | 1 | once per element of a native loop that replaces a Lisp loop |
| `env.StepEach(n)` | n, one at a time | n steps that stand for n evaluated forms; an overrun limit stops at the step that overran it, as the evaluator does |
| `lisp.ChargeStartedKiB(env, n)` | ceil(n/1024) | every started KiB (substrate's storage convention) |
| `lisp.ChargeRecord(env, n)` | max(1, ceil(n/1024)) | per record handed to a reducer, empty records included |
| `env.CheckContext()` | 0 | the evaluator's `context-cancelled` check, between charges |

`env.StepEach(n)` and `env.ChargeSteps(n)` fail at the same call with the
same error. They differ in the usage they record when a limit runs out part of
the way: with 2 steps left, `ChargeSteps(5)` records 5 and `StepEach(5)`
records 3, what 5 evaluated forms would record. Use `StepEach` when Go code
replaces forms the evaluator would have stepped through and a host reads the
usage of a failed evaluation; use `ChargeSteps` for a cost such as one step
per KiB, which no form ever counted step by step. `StepEach` does not loop, so
its cost does not depend on n.

There is no public floor(n/1024) helper: the stdlib's is internal. Which
convention a builtin uses is observable in its step counts, so keep the one
the code you replace used.

### Shared step budgets

`WithMaxSteps` refills at every top-level evaluation. A host that runs several
top-level evaluations for one unit of work (a transaction, a JSON-RPC batch)
bounds their total with a shared budget instead:

```go
env.Runtime.SetStepBudget(1_000_000) // n <= 0 clears it (unlimited, the default)
env.LoadString("a", srcA)            // both draw from the same budget
env.LoadString("b", srcB)
budget, used := env.Runtime.StepBudget()
env.Runtime.ResetStepBudget()        // zero the usage, keep the budget

vm, err := tmpl.NewVM(lisp.VMWithStepBudget(1_000_000))
```

It counts the same steps as `WithMaxSteps`, including every `ChargeSteps`
charge, so a program's usage is deterministic and identical on a cold
environment and a template VM. Exhaustion raises `CondStepBudgetExceeded`
(`step-budget-exceeded`), and every later step or charge fails the same way
until the budget is reset or changed. If one step exceeds both limits,
`step-limit-exceeded` wins. `NewTemplate` never publishes a source runtime's
budget; each VM gets its own.

### Rendering from Go

Go's `LVal.String`
uses the default cap without an evaluation context; `LEnv.Render` uses the
environment's cap and context. Errors retain the output cap captured when they
were created, but no context: an error outlives the request that produced it,
so cancellation comes from the context the caller hands a reader such as
`ErrorMessageContext` or `WriteTraceContext`. A context that is already dead
bounds nothing and is ignored, so a diagnostic logged after its request ended
still renders in full under the byte cap.

## Tooling for Embedders

ELPS ships three CLI tools (`lint`, `doc`, `fmt`). The `lint` and `doc` tools
expose Go APIs so embedders can wire in their own runtime environment, making
Go-provided bindings visible to static analysis and documentation.

### Sharing packages and registries

Several of the APIs below take a `*lisp.PackageRegistry` from a booted
environment (`cmd.WithRegistry`, `mcpserver.WithRegistry`,
`lsp.WithRegistry`). The doc paths merge that registry's packages into the
environment they build, and those merges — like any embedder that installs a
hand-built package — go through `PackageRegistry.AddPackage`, which is an
**admission point** rather than a store (elps#524):

- What gets registered is a private **snapshot** of the package. Binding into
  your own `*Package` after `AddPackage` does not change what the runtime
  serves — bind through the environment, or finish the package before
  registering it.
- A binding that is a **code-like tree** (a list, symbol, string or number
  built at runtime rather than produced by the parser) is copied privately
  and sealed, so the registry cannot rewrite what you still hold and you
  cannot rewrite what it evaluates.
- **Functions, natives, sorted-maps, arrays and byte strings are admitted by
  reference** — no seal covers those classes. `AddPackage` transfers custody
  of them: stop mutating them once they are registered, and remember that a
  lisp closure carries its captured environment, so sharing one between
  runtimes is still sharing mutable state.
- The snapshot reads the package's maps on the calling goroutine, so no other
  goroutine may be writing that package while `AddPackage` runs.

[docs/internals/sealed-ast.md §2.8](internals/sealed-ast.md) states the rule per value class and
the reasoning behind it.

### Linting

The `lint` package provides `LintConfig` and `LintFiles` for running the linter
with embedder-provided symbols. Pass the embedder's `PackageRegistry` to make
Go-registered builtins visible to semantic analysis (undefined-symbol,
builtin-arity, etc.).

```go
import (
    "github.com/luthersystems/elps/lint"
)

// env is the embedder's configured *lisp.LEnv with custom packages loaded.
l := &lint.Linter{Analyzers: lint.DefaultAnalyzers()}
diags, err := l.LintFiles(&lint.LintConfig{
    Workspace: workspaceDir,
    Registry:  env.Runtime.Registry,
}, files)
```

Without the `Registry` field, the linter only knows about stdlib symbols and
will report false positives for embedder-provided bindings.

#### Macro-generated definitions

A macro that expands into definitions (`defun`, `defmacro`, `set`,
`deftype`) is invisible to name-based analysis: the analyzer sees the call,
not the names it creates. Give `analysis.Config` a `MacroExpander` and the
analyzer expands macro calls and analyzes the expanded code. The usual
expander is `&analysis.EnvMacroExpander{Env: env}`, which expands only macros
already defined in `env`: load the workspace's macros into it first with
`expander.LoadWorkspaceMacros(forms)`. `LintFiles` does both itself when
given `LintConfig.Env`.

- Top-level macro calls are expanded before the deep walk, so a generated name
  resolves even where it is used before the call, like an ordinary `defun`.
- Each generated package-level definition records the call that produced it in
  `Symbol.GeneratedBy` (`*analysis.MacroOrigin`: the macro's name, the package
  it was expanded in and the call site). Nested macros record the outermost
  call, the one written in the source.
- `Result.GeneratedDefinitions()` returns those definitions as
  `[]analysis.ExternalSymbol` with `GeneratedBy` set. They are plain data, so
  an embedder can index them and pass them as `Config.ExtraGlobals` when
  analyzing other files, much as `go/analysis` passes facts between packages.

```lisp
; counters.lisp
(defmacro defcounter (name getter bumper)
  (quasiquote
    (progn
      (set (quote (unquote name)) 0)
      (defun (unquote getter) () (unquote name))
      (defun (unquote bumper) () (set! (unquote name) (+ 1 (unquote name)))))))

(defcounter hits hits-value bump-hits)
```

```go
// forms is the parsed source of counters.lisp. Loading it defines
// defcounter in env, so the expander can expand the call below it.
expander := &analysis.EnvMacroExpander{Env: env}
expander.LoadWorkspaceMacros(forms) // returns one error per form that failed
lib := analysis.AnalyzeFile(src, "counters.lisp", &analysis.Config{
    MacroExpander: expander,
})
facts := lib.GeneratedDefinitions() // hits, hits-value, bump-hits; GeneratedBy.Macro == "defcounter"
other := analysis.AnalyzeFile(otherSrc, "report.lisp", &analysis.Config{ExtraGlobals: facts})
```

With an expander, a call whose head starts with `def` is analyzed through its
expansion instead of the name-based guess. A `Config.DefForms` entry that an
embedder writes still takes priority. The workspace scan also makes an entry
for each workspace macro whose name starts with `def`
(`WorkspacePrescan.DefForms`). These entries have `Inferred` set, because
they are a guess from the name. A call of such a macro is still expanded, so
its definitions carry `GeneratedBy` and reach the other files of the
workspace (luthersystems/elps#984). Keep `Inferred` when you copy them. When
expansion fails (the macro is not loaded in the env, or
it signals), the analyzer falls back to that name-based guess, and a name it
guesses has `GeneratedBy` nil. Each call site is expanded at most once per
analysis.

A tool that analyzes many files with the same `Config.ExtraGlobals` should
also set `Config.GlobalIndex` to `analysis.NewGlobalIndex(globals)`, built one
time. Without it, the analysis of each file copies every global into its root
scope, so a workspace costs files times globals. `LintFiles` and the language
server set it. Results are the same. With an index, `RootScope.PackageSymbols`
holds only the package-qualified globals the file looked up, so find a global
with the `Scope` lookup methods, and list a package's symbols with
`Scope.EachPackageSymbol`, not by ranging over the maps. A check that searches
`Result.ExtraGlobals` for a name in each file can ask `Result.GlobalIndex`
instead: `GlobalIndex.Named(name)` yields the same globals in the same order.

### Walking and expanding code

Tools that analyze ELPS source need to know which parts of a form are code.
`lisp.CodeWalker` walks a form as code: it knows the binding shape of every
special form, never descends into quoted data, tracks lexical bindings, and
optionally expands macros as it goes. It reports what it sees to a visitor as
`lisp.WalkNode` events: `WalkForm` (a compound form, after expansion),
`WalkRef` (a symbol evaluated as a reference; `Bound` says whether a binding
inside the walked form introduces it), `WalkSet` (`set!` targets), `WalkBind`
and `WalkDefine` (names introduced), `WalkEnter` / `WalkLeave` (scopes;
`Function` marks function bodies), `WalkLiteral` and `WalkData`.

```go
import (
    "github.com/luthersystems/elps/astutil"
    "github.com/luthersystems/elps/lisp"
)

// Collect the global functions a form calls, ignoring local functions.
calls := map[string]bool{}
astutil.ExpandAll(form, nil, "user", func(n *lisp.WalkNode) bool {
    if n.Event == lisp.WalkRef && n.Head && !n.Bound {
        calls[n.Node.Str] = true
    }
    return true
})
```

Two entry points share one walker:

- `astutil.ExpandAll(form, expander, pkg, visit)` expands every macro call an
  `astutil.MacroExpander` can expand (an `*analysis.EnvMacroExpander` is one),
  then visits the expanded code (with a nil expander it only walks). Calls
  to local macros are not entered.
- `(*lisp.LEnv).MacroExpandAll(form)` resolves heads in a live environment and
  expands `macrolet` macros too. It is what `macroexpand-all` calls.
  `(*lisp.LEnv).MacroExpandAllLowered(form)` also expands each special
  operator that has a lowering (`lisp.HasLowering`), as `macroexpand-all
  :lower true` does. A `CodeWalker` gets the same with its `Lower` field.

None of them writes to the input. A list on the path to an expansion is
rebuilt as a fresh, unsealed list carrying the original's source location;
every untouched subtree is returned as the same node, so positions in the
result still point into the original file. A special operator an embedder
registers has no known shape, and the walker treats a form headed by one as
opaque: its arguments are neither walked nor expanded.

### Checking a closure against the current globals

`(*lisp.LEnv).CheckClosure(fn)` checks the code of a lambda against the
globals `env` binds now. It returns sorted `lisp.ClosureIssue` values:

| Kind | Finding |
|---|---|
| `ClosureUnbound` | The code reads, calls, names with `function` or sets with `set!` a global that is not defined. |
| `ClosureNotFunction` | The code calls a global bound to a value that is not a function. |
| `ClosureArity` | The code calls a global function or macro with an argument count its formals refuse. |

A symbol resolves as it does when `fn` runs. A name the code binds, or a
name the closure's frames bind, is a local. Any other name is a global of
`fn`'s package, or of the package that qualifies it. The error is the walk's
own: a step limit, a cancelled context or a builtin macro that fails. The walk is
`lisp.CodeWalker`, with heads classified as the evaluator classifies them.
It expands builtin macros (implemented in Go) and checks their expansions.
It does not run a macro written in Lisp: it checks the call's argument
count and skips its arguments. It is an evaluation of its own, and it
charges one step per list and per expansion, as `MacroExpandAll` does. Like
`MacroExpandAll`, it advances the gensym counter when a host's Go macro it
expands calls `GenSym`. Use it with
`libjson.DurableSharing` to check the old closures that migrated values
keep (see `docs/internals/durable-json.md`).

### Asking whether code changed

`(*lisp.LEnv).CanonicalText(form, local)` returns a form as text in which each
name the form binds is a number. Two forms that differ only in the names of
their locals have one text, so a host can hash it to tell whether code
changed:

```go
text, err := env.CanonicalText(form, nil)
// (lambda (a b) (f b a)) and (lambda (x y) (f y x)) both give
// (lambda (#1 #2) (f #2 #1)).
```

Hashing the printed code does not work for expanded macros. A macro names its
locals with `gensym`, which counts over the whole load, so adding a macro call
in one file changes the text of code in another. The names cannot be told
apart by how they look either: a global function can be called `gen00000001`.
`CanonicalText` uses the scope rules of `CodeWalker`, so it numbers a local
and leaves a global as it is. Printed code also shows `1` and `1.0` alike and
cuts off deep lists. This text does neither.

Expand the form with `MacroExpandAll` first. A macro can use a local that its
call does not name, and `eval` can too, because it runs its argument in the
scope of its caller. So a form that still uses a macro, `eval`, `builtin` or a
special operator that a host registered keeps all its names. It is then
compared as written: a renamed local shows as a change, and no change is
missed. Expand and compare the form in the package it runs in, because its
heads are looked up there.

These names also stay as written: a `&key` parameter, which callers write, a
parameter of `expr`, and a local whose name is also in quoted data or in a
quasiquote template.

`local` is for a form cut out of a larger one. It reports the names that the
code around the form binds and a tool made, which the form alone cannot tell
from globals. Pass nil when there are none.

The text does not say what a global name is bound to, so a caller that needs
to know whether a called function changed must compare that function too. It is
for comparing within one elps version. A new version can write or number it
another way, so a host that stores hashes must also store which version made
them. A form that holds a native Go value or a lambda has no text, and gives an
error.

### Asking where a node is

Two queries in `astutil` are built on the same walker:

- `astutil.ClassifyNodes(form)` gives each node a `Role`. `RoleData` means
  quoted data, including anything inside it. `RoleSyntax` means structure a
  form reads but does not evaluate. The reader turns `[x (f)]` in a `let` and
  `'(x (f))` into the same kind of value; `Role` tells them apart.
- `astutil.FindCalls(form, names...)` returns each call to one of `names` in
  code position, skipping local functions that shadow those names. Each
  result lists the special forms and function bodies on the call's path, as
  `Enclosure`s. A macro that must reject a call inside a `lambda`, handler or
  `quasiquote` can inspect them.

Scope questions (what a name refers to, what a closure captures) go to the
`analysis` package. Its resolver walks code with `lisp.CodeWalker` too, so
the repository has one walker that knows special-form syntax and one scope
resolver.

### Documenting Go builtins

Go-implemented builtins provide documentation through their definition.
Use `libutil.FunctionDoc` (for library packages) or the `langBuiltin`
struct (for core builtins) and pass a docstring as the last argument:

```go
// Library package function
libutil.FunctionDoc("my-fn", lisp.Formals("x", "y"), myFnImpl,
    `Computes something useful from x and y.`)

// Core builtin (an entry in langBuiltins, lisp/builtins.go)
{"my-builtin", Formals("arg"), builtinMyBuiltin,
    `Returns something useful from arg.`},
```

`RegisterDefaultBuiltin` takes no docstring, so a builtin registered through
it is undocumented; prefer the forms above.

`libutil` is internal to the standard library; code outside this module uses
`elpsutil.FunctionDoc`, which takes the same arguments (see "Deprecating a
builtin" below). For Go macros, use `elpsutil.FunctionDoc` and register through
`AddMacros` or `PackageMacros` (see [Writing a Go macro](#writing-a-go-macro)).

All builtins, macros, and exported symbols are required to have
documentation. The `elps doc -m` command checks for missing docstrings
and is typically run in CI.

### Deprecating a builtin

An embedder retires a Go builtin the way Go retires an identifier: a docstring
paragraph beginning `Deprecated:` (or `DEPRECATED:`) marks the function, and
the rest of that paragraph says what to call instead. Register the builtin with
`elpsutil.FunctionDoc` so the docstring reaches the runtime — any definition
type with a `Docstring() string` method carries it the same way.

```go
import (
    "github.com/luthersystems/elps/elpsutil"
    "github.com/luthersystems/elps/lisp"
)

env.AddBuiltins(true,
    elpsutil.FunctionDoc("blend-paths", lisp.Formals("a", "b"), blendPaths,
        "Combines two paths into one.\n\nDeprecated: use join-paths instead."),
    elpsutil.FunctionDoc("join-paths", lisp.Formals("a", "b"), joinPaths,
        "Combines two paths into one."),
)
```

Lint the embedded lisp sources with that environment's registry — the same
`LintConfig` as above — and the `deprecated` check reports every call site,
quoting the notice:

```go
diags, err := l.LintFiles(&lint.LintConfig{
    Workspace: workspaceDir,
    Registry:  env.Runtime.Registry,
}, files)
// paths.lisp:1:2: use of deprecated function 'substrate:blend-paths':
// use join-paths instead.
```

The check needs the registry: without it the builtin has no docstring to read
and its call sites go unreported. Passing the same registry to the language
server (`lsp.WithRegistry`) or the MCP server (`mcpserver.WithRegistry`) gives
authors the same treatment in the editor — struck-through call sites, a
**Deprecated.** banner on hover, and a deprecated tag in completion lists.

### Documentation

The `libhelp` package provides rendering functions that accept any `*lisp.LEnv`.
Embedders that have their own configured environment can use these directly:

```go
import (
    "github.com/luthersystems/elps/lisp/lisplib/libhelp"
)

// env is the embedder's configured *lisp.LEnv with custom packages loaded.

// Look up documentation for an embedder-provided symbol.
libhelp.RenderVar(os.Stdout, env, "cc:storage-put")

// List all exports in an embedder package.
libhelp.RenderPkgExported(os.Stdout, env, "cc")

// List all packages including embedder packages.
libhelp.RenderPackageList(os.Stdout, env)

// Check for missing documentation across all packages.
missing := libhelp.CheckMissing(env)
for _, m := range missing {
    fmt.Printf("  %-10s  %s\n", m.Kind, m.Name)
}
```

For convenience, `lisplib.NewDocEnv()` creates a standard environment with the
stdlib loaded. Embedders can use this as a starting point or create their own
environment from scratch.

### MCP Server Environments

The `mcpserver` package exposes ELPS language tooling over MCP. Its `doc`,
`eval`, and `test` tools each need an environment, which the embedder supplies
with `mcpserver.WithRequestEnvFactory`:

```go
srv := mcpserver.New(
    mcpserver.WithRegistry(env.Runtime.Registry),
    mcpserver.WithWorkspaceRoot(root),
    mcpserver.WithRequestEnvFactory(func(ctx context.Context) (*lisp.LEnv, func(), error) {
        env, closeEnv, err := NewRuntime(ctx) // embedder runtime, may own a DB, files, goroutines
        if err != nil {
            return nil, nil, err // the factory cleans up after its own failure
        }
        return env, closeEnv, nil
    }),
)
```

The server calls `release` exactly once, as soon as it is finished with the
environment — before the tool handler returns, and per environment in batch
`eval`, so peak usage stays at one environment rather than one per expression.
Do not tie the environment's lifetime to `ctx` alone: the request context is
cancelled only after the response is written, and it outlives every individual
environment a batch request builds. The context is there for the request's
deadline and for correlating an environment with its request.

An environment that owns nothing beyond memory can return a `nil` release; the
server treats it as a no-op.

`WithEnvFactory(func() (*lisp.LEnv, error))` is the older form of the same
option and is deprecated: it has no way to signal that an environment is
finished with, so environments backed by OS resources or background goroutines
accumulate for the life of the process.

Two related options control which environment a tool sees:

| Option | Effect |
|--------|--------|
| `mcpserver.WithDocEnv(env)` | One shared, reusable environment for the read-only `doc` tool. Documentation lookup is a symbol query, so it needs no per-request isolation. Never released by the server. |
| `mcpserver.WithEnv(env)` | Backs `doc` *and* the diagnostics path (workspace macro loading and expansion). Use `WithDocEnv` when only the `doc` tool should be redirected. |

For the `doc` tool the precedence is `WithDocEnv`, then `WithEnv`, then the
request env factory, then a default stdlib documentation environment.

### Reusing the CLI Commands (Recommended)

The `cmd` package exports `LintCommand()` and `DocCommand()` factory functions
that return fully configured `*cobra.Command` values with all flags, output
modes, and diagnostic rendering built in. Pass `cmd.WithRegistry` or
`cmd.WithEnv` to inject embedder symbols so that semantic analysis and
documentation queries see Go-registered builtins. Prefer `cmd.WithEnv`
for `LintCommand`, `LSPCommand` and `MCPCommand`: they load the workspace macros into
the env, so the analysis expands a call of a workspace macro and sees the
functions it defines. With `cmd.WithRegistry` alone no workspace macro is
expanded, because a registry cannot evaluate one. With neither option the
commands build a standard library env and expand the macros with it.

```go
package main

import (
    "github.com/luthersystems/elps/cmd"
    "github.com/spf13/cobra"
)

func main() {
    // Assume NewRuntime() creates an *lisp.LEnv with embedder packages
    // (cc:*, app:*, etc.) already registered.
    env := NewRuntime()

    root := &cobra.Command{Use: "mytool"}
    root.AddCommand(
        // Lint: injects the registry so semantic analysis recognises
        // embedder builtins (no false-positive undefined-symbol).
        cmd.LintCommand(cmd.WithRegistry(env.Runtime.Registry)),

        // Doc: injects the full env so documentation queries cover
        // all embedder packages and their docstrings.
        cmd.DocCommand(cmd.WithEnv(env)),
    )
    root.Execute()
}
```

This gives embedders the full `elps lint` and `elps doc` experience — all
flags (`--json`, `--workspace`, `--checks`, `-p`, `-m`, `--guide`, etc.),
diagnostic rendering, and exit codes — with accurate analysis of custom
builtins.

**Option functions:**

| Option | Effect |
|--------|--------|
| `cmd.WithRegistry(reg)` | Merges Go-registered symbols into semantic analysis (lint) or the doc environment. |
| `cmd.WithEnv(env)` | Uses the given `*lisp.LEnv` directly. For lint, `env.Runtime.Registry` is extracted. For doc, the env is used for queries. |

When both options are provided, `WithEnv` takes precedence for registry
resolution (the env's registry is used).

### Low-Level APIs

For more control, the underlying packages can be used directly.

#### Linting

```go
import "github.com/luthersystems/elps/lint"

l := &lint.Linter{Analyzers: lint.DefaultAnalyzers()}
diags, err := l.LintFiles(&lint.LintConfig{
    Workspace: workspaceDir,
    Registry:  env.Runtime.Registry,
}, files)
```

#### Documentation

```go
import "github.com/luthersystems/elps/lisp/lisplib/libhelp"

libhelp.RenderVar(os.Stdout, env, "cc:storage-put")
libhelp.RenderPkgExported(os.Stdout, env, "cc")
libhelp.RenderPackageList(os.Stdout, env)
missing := libhelp.CheckMissing(env)
```
