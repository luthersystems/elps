// Copyright © 2018 The ELPS authors

package lisp

import (
	"bytes"
	"fmt"
	"math"
	"sort"
	"strconv"
	"strings"

	"github.com/luthersystems/elps/internal/detmath"
	"github.com/luthersystems/elps/internal/lambdalist"
)

// LBuiltin is a function that executes a lisp function.
//
// When the evaluator or LEnv.CallBuiltin calls a builtin, args is a new list
// header, marked as data.  The builtin may keep or return it.  A builtin
// function must not write the cells of args: CallBuiltin passes its caller's
// slice as the cells.  A special operator gets cells that nothing else reads.
type LBuiltin func(env *LEnv, args *LVal) *LVal

// LBuiltinDef is a built-in function
type LBuiltinDef interface {
	Name() string
	Formals() *LVal
	Eval(env *LEnv, args *LVal) *LVal
}

type builtinDocumented interface {
	Docstring() string
}

func builtinDocstring(defn LBuiltinDef) string {
	if doc, ok := defn.(builtinDocumented); ok {
		return doc.Docstring()
	}
	return ""
}

type langBuiltin struct {
	name    string
	formals *LVal
	fun     LBuiltin
	docs    string
}

func (fun *langBuiltin) Name() string {
	return fun.name
}

func (fun *langBuiltin) Formals() *LVal {
	return fun.formals
}

func (fun *langBuiltin) Eval(env *LEnv, args *LVal) *LVal {
	return fun.fun(env, args)
}

func (fun *langBuiltin) Docstring() string {
	return fun.docs
}

var (
	//elpsvet:allow user-registered builtin table; formals are sealed at registration (RegisterDefaultBuiltin) and shared via registrationFormals (env.go AddBuiltins)
	userBuiltins []*langBuiltin
	//elpsvet:allow default builtin table; formals are sealed at package init (sealDefaultFormals) and shared via registrationFormals (env.go AddBuiltins)
	langBuiltins = []*langBuiltin{
		{"load-string", Formals("source-code", KeyArgSymbol, "name"), builtinLoadString,
			`Parses and evaluates source-code (a string) as ELPS source. The
			optional :name keyword provides a label for error messages.
			Returns the result of the last evaluated expression.`},
		{"load-bytes", Formals("source-code", KeyArgSymbol, "name"), builtinLoadBytes,
			`Parses and evaluates source-code (a bytes value) as ELPS source.
			The optional :name keyword provides a label for error messages.
			Returns the result of the last evaluated expression.`},
		{"load-file", Formals("source-location"), builtinLoadFile,
			`Loads and evaluates the ELPS source file at source-location.
			File access follows the runtime's source library policy. In elps run,
			debug, and repl, loads are confined to --root-dir (default: working
			directory) at open time. Relative symlinks within the root are allowed;
			escaping paths and absolute symlinks return ordinary errors.
			Returns the result of the last evaluated expression.`},
		{"in-package", Formals("package-name", VarArgSymbol, "docstring"), builtinInPackage,
			`Switches the current package to package-name, creating it if it
			does not exist. The name must be a symbol or string spelling a
			non-empty symbol identifier, without colons or a keyword prefix.
			Optional trailing strings set the package documentation. All
			arguments are validated before creating or switching packages.
			This is an ordinary evaluated form: calling it from a helper can
			change the caller's package for subsequent forms. Only loads
			guarantee automatic restoration of the caller's package.
			Returns nil.`},
		{"use-package", Formals(VarArgSymbol, "package-name"), builtinUsePackage,
			`Imports all exported symbols from the named packages into the
			current package. Names must be symbols or strings spelling non-empty
			symbol identifiers, without colons or a keyword prefix. An export
			that is still unbound causes an error naming its package and symbol.
			Cannot import bindings into the sealed lisp package.
			Returns nil.`},
		{"export", Formals(VarArgSymbol, "symbol"), builtinExport,
			`Marks symbols as exported from the current package, making them
			available to other packages via use-package. Accepts unqualified
			symbols, strings, or nested lists of these; qualified names are
			rejected. All arguments are validated before exporting anything.
			Symbols may be defined later, but must be bound when use-package
			imports them. Cannot add exports to the sealed lisp package.
			Returns nil.`},
		{"set", Formals("sym", "val", VarArgSymbol, "docstring"), builtinSet,
			`Binds val to the quoted symbol sym in the current package scope,
			creating or overwriting the binding. Optional trailing strings set
			the symbol's documentation (concatenated; empty strings produce
			paragraph breaks). Returns the bound value. This is the primary
			way to create top-level bindings. Use set! to mutate an existing
			binding without risk of accidental creation. After initialization,
			writes to lisp: names or names in package lisp signal an error:
			cannot rebind lisp package binding: name. Unqualified builtin
			shadowing in your own package remains legal.`},
		{"gensym", Formals(), builtinGensym,
			`Returns a new symbol named genNNNNNNNN, unique within the
			runtime: each call takes the next number from a per-runtime
			counter. Useful in macros to avoid variable name collisions.
			The result is an ordinary symbol, not an uninterned one, so it
			is equal? to a symbol spelled the same way; do not give your
			own variables names of that form.`},
		{"identity", Formals("value"), builtinIdentity,
			`Returns its argument unchanged.`},
		{"macroexpand", Formals("quoted-form"), builtinMacroExpand,
			`Repeatedly expands the macro call in quoted-form until the head
			is no longer a macro. Returns the fully expanded form. Recursive
			value walks exceeding 1000000 levels raise an ordinary depth error.`},
		{"macroexpand-1", Formals("quoted-form"), builtinMacroExpand1,
			`Performs a single macro expansion step on quoted-form and returns
			the result. Useful for debugging macro expansion. Recursive
			value walks exceeding 1000000 levels raise an ordinary depth error.`},
		{"macroexpand-all", Formals("quoted-form", KeyArgSymbol, "lower"), builtinMacroExpandAll,
			`Expands every macro call in quoted-form, not just the head: the
			head is expanded until it is no longer a macro, then each nested
			form in code position is expanded the same way. Knows the binding
			shape of every special form, so a local variable or function that
			shadows a macro name is left alone, macrolet macros are expanded,
			and quoted data (quote, the non-unquoted parts of quasiquote,
			condition types) is never entered. defun and defmacro are kept as
			written with their bodies expanded. The input is not modified.
			Nesting deeper than the evaluator's nesting limit, or a head that
			keeps expanding past the macro expansion limit, is an error.
			With :lower true, get-default (today the only special operator
			with a lowering) is expanded as the macro it replaced expanded
			it, for tools that model the macro's expansion and not the
			operator.`},
		{"macroexpand-all-lowered", Formals("quoted-form"), builtinMacroExpandAllLowered,
			`Is (macroexpand-all quoted-form :lower true) with one argument, so
			a caller that counts evaluation steps pays the same as for
			macroexpand-all without :lower.`},
		{"builtin", Formals("name"), builtinRegisteredBuiltin,
			`Returns the builtin registered as name, a quoted qualified symbol
			such as 'math:floor, whatever that name is bound to now.
			Rebinding, shadowing or set never change the result. Raises an
			error when name is not a qualified symbol, when no builtin is
			registered under it (a defun is not registered), or when its
			package does not export it; the last two raise the same error.
			Never returns (). One call costs one step plus one per started 64
			exports of the package: look a builtin up once at load scope and
			reuse the value.`},
		{"builtin-name", Formals("value"), builtinRegisteredBuiltinName,
			`Returns "PKG:NAME", a string, when value is the builtin
			registered as PKG:NAME, whatever that name is bound to now.
			Returns () for every other value: a lambda, a builtin no
			registration created (such as a schema validator), a builtin a
			later registration of its name replaced, a native and a
			non-function. The answer comes from the registration, never from
			how the function prints.`},
		{"funcall", Formals("fun", VarArgSymbol, "args"), builtinFunCall,
			`Calls fun with the given args and returns the result. fun may be
			a function value or a quoted symbol resolved in the global package
			environment. Cannot be used with special operators or macros.`},
		{"apply", Formals("fun", VarArgSymbol, "args"), builtinApply,
			`Calls fun with arguments formed by appending the last argument
			(which must be a list) to any preceding arguments. For example,
			(apply f 1 2 '(3 4)) calls f with arguments 1 2 3 4. fun may be a
			function value or a quoted symbol resolved in the global package
			environment.`},
		{"to-string", Formals("value"), builtinToString,
			`Converts value to its string representation. Accepts strings,
			symbols, bytes, integers, and floats.`},
		{"to-bytes", Formals("value"), builtinToBytes,
			`Converts value to a bytes value. Accepts strings (encoded as
			UTF-8) and bytes (returned as-is).`},
		{"to-int", Formals("value"), builtinToInt,
			`Converts value to an integer. Accepts strings (parsed as
			decimal), integers (returned as-is), and floats (truncated toward
			zero). Non-finite floats and truncated values outside the int
			range return an error.`},
		{"to-float", Formals("value"), builtinToFloat,
			`Converts value to a float. Accepts floats (returned as-is),
			integers (widened) and strings. A string must be a decimal
			number: an optional sign, digits with an optional point, and
			an optional exponent, as in "-12.75", ".5" or "1e5". The
			strings "nan", "inf" and "infinity", hexadecimal floats and
			digits separated by "_" are errors, as is text with spaces.
			A number too large for a float is an error. A number too
			small for one converts to zero.`},
		{"eval", Formals("expr"), builtinEval,
			`Evaluates expr in the current environment and returns the result.
			Quoted values are unquoted one level before evaluation.`},
		{"error", Formals("condition", VarArgSymbol, "args"), builtinError,
			`Signals an error with the given condition name (a symbol) and
			optional data arguments. The condition can be caught
			by handler-bind. Rendering error data and stack-trace messages honours
			the runtime output/work limit and cancellation, using #<truncated>
			on exhaustion without changing the condition data.`},
		{"rethrow", Formals(KeyArgSymbol, "context"), builtinRethrow,
			`Re-throws the current error being handled by handler-bind,
			preserving the original stack trace. Can only be called from
			within a handler-bind handler. Use this instead of (apply error
			condition args) when you want to perform side effects (such as
			logging) but still propagate the original error unchanged.

			With :context, a string, the error is re-thrown with that string
			and ": " in front of its message, as Go's fmt.Errorf with %w
			adds context: (rethrow :context (format-string "loading user {}"
			id)) turns "no user 42" into "loading user 42: no user 42". The
			condition, data and stack are unchanged, so every handler that
			matched the error still matches it. Each wrap puts its context in
			front of the earlier ones. An empty string or () re-throws the
			error unchanged.`},
		{"error-message", Formals(), builtinErrorMessage,
			`Returns the message of the error being handled by handler-bind,
			as a string, with any context added by (rethrow :context ...).
			It is the text an uncaught error renders after its condition.
			Can only be called from within a handler-bind handler.`},
		{"define-condition", Formals("child", "parent"), builtinDefineCondition,
			`Makes condition parent the parent of condition child, so a
			handler-bind binding for parent, or for an ancestor of parent,
			catches child, and condition-is? sees the link. Both arguments
			are symbols or strings. A condition has at most one parent, and
			gets it before its children, so define a hierarchy from the root
			down: defining the parent it already has does nothing, and any
			other parent is an error. Giving a parent to a condition that
			has children (error has argument-error, match-error and
			record-error), a
			chain more than 64
			deep, or a definition that names condition or internal-panic is
			an error. The hierarchy belongs to the runtime: a template
			publishes it and every VM forked from it starts with it. A
			definition does not change how an error renders. Returns
			child as a symbol.`},
		{"condition-is?", Formals("condition", "ancestor"), builtinConditionIsP,
			`Returns true when condition is ancestor or one of its
			descendants, walking the parents define-condition and elps
			declare, as Go's errors.Is does. Both arguments are symbols or
			strings, such as the condition symbol a handler-bind handler
			receives. Every condition is a 'condition, internal-panic
			included, though a handler-bind binding for 'condition never
			catches a recovered Go panic: condition-is? sees only the name.`},
		{"error-stack", Formals(), builtinErrorStack,
			`Returns the call stack recorded when the error being handled by
			handler-bind was raised, as a list of sorted-maps ordered
			innermost frame first. Each map has the string key "function"
			(the package-qualified function name) and, when the frame has a
			source location, "file", "line" and "column" of the call that
			entered it; "file" is the source name the library reported (a
			bare file name for the built-in libraries), not a host path.
			Can only be called from within a handler-bind
			handler. Charges one evaluation step per started 64 frames.`},
		{"car", Formals("lis"), builtinCAR,
			`Returns the first element of a list, or nil if empty.`},
		{"cdr", Formals("lis"), builtinCDR,
			`Returns a list of all elements except the first, or nil if the
			list has fewer than two elements. Like slice, the result is a
			view sharing elements with lis.`},
		{"rest", Formals("lis"), builtinRest,
			`Returns a list of all elements except the first. Accepts lists
			and vectors. Returns nil if fewer than two elements. Like slice,
			the result is a view sharing elements with lis.`},
		{"first", Formals("seq"), builtinFirst,
			`Returns the first element of a sequence (list or vector), or nil
			if empty.`},
		{"second", Formals("seq"), builtinSecond,
			`Returns the second element of a sequence (list or vector), or nil
			if fewer than two elements.`},
		{"nth", Formals("seq", "n"), builtinNth,
			`Returns the element at zero-based index n in a sequence, or nil
			if n is out of bounds.`},
		{
			"map", Formals("type-specifier", "fn", "seq"), builtinMap,
			`Returns a sequence containing values returned by applying unary
			function fn to elements of seq in order. The type-specifier
			('list or 'vector) determines the return type. fn may be a function
			value or a quoted symbol resolved in the global package environment.`,
		},
		{"foldl", Formals("fn", "z", "seq"), builtinFoldLeft,
			`Left-folds seq with binary function fn starting from accumulator
			z. Calls (fn acc elem) for each element left to right, threading
			the result. Returns z if seq is empty.`},
		{"foldr", Formals("fn", "z", "seq"), builtinFoldRight,
			`Right-folds seq with binary function fn starting from accumulator
			z. Calls (fn elem acc) for each element right to left, threading
			the result. Returns z if seq is empty.`},
		{"compose", Formals("f", "g"), builtinCompose,
			`Returns a new function that applies g to its arguments, then
			applies f to the result. (compose f g) is equivalent to
			(lambda (...) (f (g ...))).`},
		{"unpack", Formals("f", "lis"), builtinUnpack,
			`Calls f with the elements of lis as individual arguments.
			Equivalent to (apply f lis).`},
		{"stable", Formals("f"), builtinStable,
			`Returns function f marked stable: a promise that f changes
			nothing, so a host may call it several times in one transaction
			and reuse the answers. A stable function may read state, log and
			raise errors. When a host relies on the mark (for example a
			filter it calls once per element), f may not call a builtin that
			mutates any value or binding, even one f made (assoc!, append!,
			set!), or that changes global or host state (set, defun, gensym,
			a ledger write). Such a call does not run: it raises impure-call,
			which ignore-errors, try and a catch-all handler do not catch.
			Lisp functions f calls, and the callbacks of map and foldl, are
			checked the same way. f itself is not changed; called directly,
			the result behaves as f does. Returns f when it is already stable.

			Stable is not pure. f may read host state such as a ledger, so
			its answer can change when what it reads changes; the host
			decides when a saved answer is out of date (substrate clears its
			cache when the transaction writes). A host cannot see Lisp globals change, so f
			should not read a global the program changes: pass the value as
			an argument. Mark a function stable when it is called often with
			the same arguments and only reads, such as a permission check or
			a lookup. The lint checks stable-mutation and
			stable-mutable-global find the two mistakes in source. See
			"Stable functions" in the language guide.

			    (set 'visible? (stable (lambda (doc) (not (get doc "deleted")))))`},
		{"stable?", Formals("value"), builtinStableP,
			`Returns true if value is a function that stable marked.`},
		{"flip", Formals("binary-function"), builtinFlip,
			`Returns a new function that calls binary-function with its two
			arguments swapped.`},
		{"assoc", Formals("map", "key", "value"), builtinAssoc,
			`Returns a new sorted-map with key set to value, without
			modifying the original. If map is nil, creates a new map.
			Keys must be ints, strings or symbols. A string and a symbol
			with the same name are interchangeable, and last write wins for
			key spelling and value; an int is never the same key as a
			string or symbol.`},
		{"assoc!", Formals("map", "key", "value"), builtinAssocMutate,
			`Sets key to value in map, mutating it in place, and returns the
			modified map. Keys must be ints, strings or symbols. Last write wins
			for key spelling and value; JSON-decoded maps always retain
			string keys, using a symbol's name when supplied.`},
		{"dissoc", Formals("map", "key"), builtinDissoc,
			`Returns a new sorted-map with key removed, without modifying the
			original.`},
		{"dissoc!", Formals("map", "key"), builtinDissocMutate,
			`Removes key from map, mutating it in place, and returns the
			modified map. String and symbol keys with the same name are
			interchangeable, including in JSON-decoded maps.`},
		{"get", Formals("map", "key"), builtinGet,
			`Returns the value associated with key in a sorted-map, or nil if
			the key is not present or map is nil. String and symbol keys
			with the same name are interchangeable, including in
			JSON-decoded maps.`},
		{"keys", Formals("map"), builtinKeys,
			`Returns a list of all keys in a sorted-map in sorted order.
			Key spelling follows the last write; JSON-decoded maps always
			return string keys.`},
		{"key?", Formals("map", "key"), builtinIsKey,
			`Returns true if key exists in the sorted-map, false otherwise.
			String and symbol keys with the same name are interchangeable,
			including in JSON-decoded maps.`},
		{"sorted-map", Formals(VarArgSymbol, "args"), builtinSortedMap,
			`Creates a new sorted-map from alternating key-value pairs. For
			example, (sorted-map :a 1 :b 2). Keys must be integers, strings
			or symbols; other types are unhashable. Integer keys come first,
			in numeric order, then string and symbol keys in sorted order.
			An integer key is distinct from the string or symbol spelling
			the same digits. String and symbol keys with the same name are
			interchangeable; last write wins for key spelling and value.`},
		{"concat", Formals("type-specifier", VarArgSymbol, "args"), builtinConcat,
			`Concatenates sequences into one of the specified type. Accepts
			'list, 'vector, 'string, or 'bytes as type-specifier.`},
		{"copy", Formals("value"), builtinCopy,
			`Returns a deep copy of value that shares no storage with it:
			lists, vectors, sorted-maps and bytes are rebuilt with fresh
			backing, recursively, so mutating the copy at any depth cannot
			be observed through the original. Function values are shared by
			reference, not copied: a lambda carried into the copy still
			reads and writes the bindings it captured, so calling one can
			be observed through the original. Native values are also shared
			by reference, unless the Go payload declares its own clone
			protocol (lisp.NativeCloner), in which case the copy holds an
			independent clone of the payload. Strings and
			numbers are immutable values. Sharing between values inside the
			input is preserved in the copy, including cycles; sharing of a
			backing array between distinct values -- what cdr, rest and
			slice produce -- is not. Use copy to take ownership of data
			whose provenance you do not control:
			the result is always mutable, even when the input is (or came
			from) a quoted program literal.
			Raises an ordinary error if a value walk exceeds 1000000 levels
			(or the configured WithMaxValueDepth setting).`},
		{"insert-index", Formals("type-specifier", "seq", "index", "item"), builtinInsertIndex,
			`Returns a new sequence with item inserted at the given index.
			The type-specifier ('list or 'vector) determines the return type.`},
		{"stable-sort", Formals("less-predicate", "list", VarArgSymbol, "key-fun"), builtinSortStable,
			`Sorts list using the binary less-predicate and returns the
			sorted list. The sort is stable. An optional key-fun extracts
			comparison keys from elements. key-fun runs once per element, in
			list order, before any comparison, and does not run for a list
			of fewer than two elements. Both callbacks must be regular
			functions; elements and keys are passed as data without evaluation.
			A mutable list is sorted in
			place, so sorting a slice view also sorts that region of its
			source; sort (concat 'list x) when x is a view you do not own.
			A quoted program literal is never modified: sorting a non-empty
			literal (or a view sharing its storage) raises the catchable
			modify-literal-error condition -- sort (copy lit) instead.`},
		{"insert-sorted", Formals("type-specifier", "list", "predicate", "item", VarArgSymbol, "key-fun"), builtinInsertSorted,
			`Returns a new sequence with item inserted at its sorted position
			according to predicate. An optional key-fun extracts comparison
			keys from elements. Predicate and key-fun must be regular functions;
			elements and keys are passed as data without evaluation.`},
		{"search-sorted", Formals("n", "predicate"), builtinSearchSorted,
			`Returns the smallest index i in [0, n) for which predicate
			returns true, using binary search. Equivalent to Go's
			sort.Search. Predicate must be a regular function and receives
			each probed index as data without evaluation.`},
		{"select", Formals("type-specifier", "predicate", "seq"), builtinSelect,
			`Returns a new sequence containing only elements for which
			predicate returns truthy. The type-specifier ('list or 'vector)
			determines the return type.`},
		{"reject", Formals("type-specifier", "predicate", "seq"), builtinReject,
			`Returns a new sequence containing only elements for which
			predicate returns falsey. The type-specifier ('list or 'vector)
			determines the return type.`},
		{"zip", Formals("type-specifier", "list", VarArgSymbol, "lists"), builtinZip,
			`Returns a sequence of sequences, where the i-th inner sequence
			contains the i-th element from each input list. Truncated to the
			shortest input.`},
		{"make-sequence", Formals("start", "stop", VarArgSymbol, "step"), builtinMakeSequence,
			`Returns a list of numbers from start (inclusive) to stop
			(exclusive), incrementing by step (default 1).`},
		{"format-string", Formals("format", VarArgSymbol, "values"), builtinFormatString,
			`Returns a string by replacing placeholders in the format string
			with corresponding values. Use {} for sequential substitution or
			{0}, {1}, etc. for positional. Strings are interpolated without
			quotes. Use {{ and }} for literal braces. Cannot mix sequential
			and positional styles. Whitespace around positional indices is
			accepted: { 0 } means {0}. Surplus values are ignored; a placeholder
			without a corresponding value raises an error.
			Nested values deeper than 1024 levels render
			as #<depth-limit>, however deeply the value itself nests: printing
			a value is never a depth error, and debug-print agrees.
			Cycles render as #<cycle>. Shared DAGs render in full up to the runtime
			output/work limit; exceeding it raises an allocation error. Rendering
			honours context cancellation.`},
		{"reverse", Formals("type-specifier", "seq"), builtinReverse,
			`Returns a new sequence with elements in reverse order. The
			type-specifier ('list or 'vector) determines the return type.
			seq must be a list or vector; strings are not supported.`},
		{"slice", Formals("type-specifier", "seq", "start", "end"), builtinSlice,
			`Returns a subsequence from index start (inclusive) to end
			(exclusive). Accepts lists, vectors, strings, and bytes. String
			indices count bytes, so slicing through a rune can produce invalid
			UTF-8: (slice 'string "José" 0 4) ends with the byte 0xc3.
			For rune-safe slicing, split with (string:split str ""), slice the
			resulting list, then join with (string:join pieces ""). For
			lists, vectors and bytes the result is a view sharing elements
			with seq: appending to it cannot disturb seq, but sorting it in
			place also sorts that region of seq. Use concat to take a copy.
			String slices are always independent. A vector is mutable, so
			(slice 'vector ...) over a non-empty quoted program literal
			raises the catchable modify-literal-error condition -- slice
			(copy lit) instead.`},
		{"list", Formals(VarArgSymbol, "args"), builtinList,
			`Returns a new list containing all the given arguments.`},
		{"vector", Formals(VarArgSymbol, "args"), builtinVector,
			`Returns a new one-dimensional array (vector) containing all the
			given arguments.`},
		{"append!", Formals("vec", VarArgSymbol, "values"), builtinAppendMutate,
			`Appends values to vec, mutating it in place. Returns the
			modified vector. When the values do not fit in vec's capacity,
			the capacity grows to max(2c, n, 4) for capacity c and new
			length n, on every platform; a new vector's capacity is its
			length.`},
		{"append", Formals("type-specifier", "vec", VarArgSymbol, "values"), builtinAppend,
			`Returns a new sequence with values appended to vec. The
			type-specifier ('list, 'vector, or 'bytes) determines the return
			type. Does not mutate vec and never shares top-level storage with it, so
			appending to the same source twice yields independent results.
			This also applies when no values are added. Nested values remain shared.
			This costs a copy, making append O(n); use append! to accumulate
			in a loop. (append 'vector ...) over a non-empty quoted program
			literal raises the catchable modify-literal-error condition --
			append to (copy lit) instead.`},
		{"append-bytes!", Formals("bytes", "values"), builtinAppendBytesMutate,
			`Appends values to bytes, mutating it in place. Values can be a
			string, bytes, or list of integers. Returns the modified bytes.`},
		// NOTE:  ``append-bytes'' does not accept a type-specifier argument
		// because 'string would be equivalent to (concat 'string ...)
		{"append-bytes", Formals("bytes", "byte-sequence"), builtinAppendBytes,
			`Returns new bytes with byte-sequence appended. The byte-sequence
			can be a string, bytes, or list of integers. Does not mutate
			bytes and never shares storage with it; use append-bytes! to
			accumulate in a loop.`},
		{"aref", Formals("a", VarArgSymbol, "indices"), builtinARef,
			`Returns the element at the given indices in an array. Multiple
			indices access multi-dimensional arrays.`},
		{"length", Formals("seq"), builtinLength,
			`Returns the number of elements in a sequence. Accepts lists,
			vectors, sorted-maps, strings, and bytes.`},
		{"empty?", Formals("seq"), builtinIsEmpty,
			`Returns true if the sequence has zero elements, false otherwise.`},
		{"cons", Formals("head", "tail"), builtinCons,
			`Returns a new list with head prepended to the list tail.`},
		{"not", Formals("expr"), builtinNot,
			`Returns true if expr is falsey (nil or false), false otherwise.`},
		// true? is potentially needed as a boolean conversion function (for json)
		{"true?", Formals("expr"), builtinIsTrue,
			`Returns true if expr is truthy (not nil and not false), false
			otherwise. Useful as an explicit boolean conversion.`},
		{"type", Formals("value"), builtinType,
			`Returns a symbol naming the type of value (e.g. 'int, 'float,
			'string, 'list, 'sorted-map, 'array, 'bytes, 'fun).`},
		{"type?", Formals("type-specifier", "value"), builtinIsType,
			`Returns true if value matches the type-specifier symbol. Also
			accepts a tagged typedef for user-defined types.`},
		{"tagged-value?", Formals("value"), builtinIsTaggedVal,
			`Returns true if value is a tagged value (user-defined type
			instance), false otherwise.`},
		{"user-data", Formals("value"), builtinUserData,
			`Returns the user data associated with a tagged value.`},
		{"new", Formals("type-specifier", VarArgSymbol, "arguments"), builtinNew,
			`Creates a new instance of the type named by type-specifier,
			passing additional arguments to the type's constructor.`},
		{"nil?", Formals("expr"), builtinIsNil,
			`Returns true if expr is nil (the empty list), false otherwise.`},
		{"list?", Formals("expr"), builtinIsList,
			`Returns true if expr is a list (including nil), false otherwise.`},
		{"sorted-map?", Formals("expr"), builtinIsSortedMap,
			`Returns true if expr is a sorted-map, false otherwise.`},
		{"array?", Formals("expr"), builtinIsArray,
			`Returns true if expr is an array, false otherwise.`},
		{"vector?", Formals("expr"), builtinIsVector,
			`Returns true if expr is a one-dimensional array (vector), false
			otherwise.`},
		{"bool?", Formals("expr"), builtinIsBool,
			`Returns true if expr is a boolean (true or false), false
			otherwise.`},
		{"number?", Formals("expr"), builtinIsNumber,
			`Returns true if expr is numeric (int or float), false otherwise.`},
		{"int?", Formals("expr"), builtinIsInt,
			`Returns true if expr is an integer, false otherwise.`},
		{"float?", Formals("expr"), builtinIsFloat,
			`Returns true if expr is a float, false otherwise.`},
		{"symbol?", Formals("expr"), builtinIsSymbol,
			`Returns true if expr is a symbol, false otherwise.`},
		{"string?", Formals("expr"), builtinIsString,
			`Returns true if expr is a string, false otherwise.`},
		{"bytes?", Formals("expr"), builtinIsBytes,
			`Returns true if expr is a bytes value, false otherwise.`},
		{"equal?", Formals("a", "b"), builtinEqual,
			`Returns true if a and b are structurally equal, performing deep
			comparison across all value types. Bytes values compare by
			content, and a reader quote (''a) by its quoted value.
			Sorted-map keys compare by name, matching how get and key?
			identify them, so a map keyed by 'a is equal? to a map keyed by
			"a". A function is equal? to the same function, such as car to
			car, but two evaluations of one lambda form are not. An error
			is equal? only to itself. A native value, such as a time or a
			duration, compares by its payload: times at the same instant
			and durations of the same length are equal?. Raises an ordinary
			depth error if comparison exceeds the configured value depth
			(default 1000000).`},
		{"all?", Formals("predicate", "seq"), builtinAllP,
			`Returns true if predicate returns truthy for every element in
			seq. Returns true for an empty sequence. Short-circuits on the
			first falsey result. Predicate must be a regular function and
			receives each element as data without evaluation.`},
		{"any?", Formals("predicate", "seq"), builtinAnyP,
			`Returns the first truthy result of applying predicate to
			elements of seq, or false if none match. Short-circuits on the
			first truthy result. Predicate must be a regular function and
			receives each element as data without evaluation.`},
		{"max", Formals("real", VarArgSymbol, "rest"), builtinMax,
			`Returns the largest of the given numeric arguments. Returns NaN
			if any argument is NaN, regardless of position. All-int arguments
			produce an int result.`},
		{"min", Formals("real", VarArgSymbol, "rest"), builtinMin,
			`Returns the smallest of the given numeric arguments. Returns NaN
			if any argument is NaN, regardless of position. All-int arguments
			produce an int result.`},
		{"string>=", Formals("a", "b"), builtinStringGEq,
			`Returns true if string a is lexicographically >= string b.`},
		{"string>", Formals("a", "b"), builtinStringGT,
			`Returns true if string a is lexicographically > string b.`},
		{"string<=", Formals("a", "b"), builtinStringLEq,
			`Returns true if string a is lexicographically <= string b.`},
		{"string<", Formals("a", "b"), builtinStringLT,
			`Returns true if string a is lexicographically < string b.`},
		{"string=", Formals("a", "b"), builtinStringEq,
			`Returns true if strings a and b are equal.`},
		{"symbol=", Formals("a", "b"), builtinSymbolEq,
			`Returns true if symbols a and b are equal.`},
		{">=", Formals("a", "b"), builtinGEq,
			`Returns true if a >= b. Accepts ints and floats.`},
		{">", Formals("a", "b"), builtinGT,
			`Returns true if a > b. Accepts ints and floats.`},
		{"<=", Formals("a", "b"), builtinLEq,
			`Returns true if a <= b. Accepts ints and floats.`},
		{"<", Formals("a", "b"), builtinLT,
			`Returns true if a < b. Accepts ints and floats.`},
		{"=", Formals("a", "b"), builtinEqNum,
			`Returns true if numeric values a and b are equal.`},
		{"pow", Formals("a", "b"), builtinPow,
			`Returns a raised to the power b. Returns int when both args are
			ints and b >= 0; otherwise returns float, the same on every CPU.
			Raises an error containing "integer overflow" if the integer
			result does not fit int. A zero exponent returns 1, including
			(pow 0 0).`},
		{"mod", Formals("a", "b"), builtinMod,
			`Returns the remainder of integer division a mod b. Both
			arguments must be ints. A zero b raises an error with the message
			"second argument is zero"; unlike /, mod does not return infinity
			or NaN for a zero divisor.`},
		{"+", Formals(VarArgSymbol, "x"), builtinAdd,
			`Returns the sum of all arguments, or 0 with no arguments.
			Returns int if all args are ints; otherwise float.`},
		{"-", Formals(VarArgSymbol, "x"), builtinSub,
			`With one argument, returns its negation. With two or more,
			subtracts subsequent arguments from the first. Returns 0 with
			no arguments.`},
		{"/", Formals(VarArgSymbol, "x"), builtinDiv,
			`With one argument, returns 1/x. With two or more, divides
			the first by all subsequent. Returns int when all divisions are
			exact; otherwise float. Division by zero returns IEEE infinity or
			NaN, not an error: (/ 1 0) is +Inf and (/ 0.0 0.0) is NaN.
			Guard count against zero before computing (/ total count).`},
		{"*", Formals(VarArgSymbol, "x"), builtinMul,
			`Returns the product of all arguments, or 1 with no arguments.
			Returns int if all args are ints; otherwise converts all args to
			float before multiplying. Integer arithmetic wraps on overflow.`},
		{"debug-print", Formals(VarArgSymbol, "args"), builtinDebugPrint,
			`Prints all arguments to stderr followed by a newline. Returns
			nil. Nested values deeper than 1024 levels render as #<depth-limit>;
			cycles render as #<cycle>. Shared DAGs render in full up to the runtime
			output/work limit; exceeding it raises an allocation error. Rendering
			honours context cancellation.`},
		{"debug-stack", Formals(), builtinDebugStack,
			`Prints the current call stack to stderr for debugging. Returns
			nil.`},
	}
)

// sealDefaultFormals seals the formals of every definition in the package's
// shared builtin, macro and special-op tables.  The tables are constructed
// once at Go program initialization and consulted by every Runtime in the
// process; sealing their formals here — package init is single-threaded and
// runs before any environment can exist — makes that sharing explicit and
// safe.  Registration (registrationFormals in env.go) aliases a sealed list
// instead of deep-copying it per environment, and the seal's write guards
// (lisp/seal.go) catch any code path that would mutate the shared
// cells, exactly as they do for the sealed parser output that lisp-defined
// functions alias as their formals.
func init() { sealDefaultFormals() }

func sealDefaultFormals() {
	for _, table := range [][]*langBuiltin{langBuiltins, langMacros, langSpecialOps} {
		for _, def := range table {
			def.formals.SealAST()
		}
	}
}

// RegisterDefaultBuiltin adds the given function to the list returned by
// DefaultBuiltins.
func RegisterDefaultBuiltin(name string, formals *LVal, fn LBuiltin) {
	def := &langBuiltin{name, sealedFormalsCopy(formals), fn, ""}
	hostDefaults[def] = true
	userBuiltins = append(userBuiltins, def)
}

// sealedFormalsCopy deep-copies a caller-supplied formals list for entry
// into one of the RegisterDefault* tables and seals the copy.  The copy
// keeps the caller's own value mutable and unaliased (the caller may reuse
// or modify it after registration); the seal marks the table's private copy
// as shared-immutable so registrationFormals (env.go) can alias it into
// every environment without a further per-env copy.
func sealedFormalsCopy(formals *LVal) *LVal {
	c := formals.Copy()
	c.SealAST()
	return c
}

// DefaultBuiltins returns the default set of LBuiltinDefs added to LEnv
// objects when LEnv.AddBuiltins is called without arguments.
func DefaultBuiltins() []LBuiltinDef {
	ops := make([]LBuiltinDef, len(langBuiltins)+len(userBuiltins))
	for i := range langBuiltins {
		ops[i] = langBuiltins[i]
	}
	offset := len(langBuiltins)
	for i := range userBuiltins {
		ops[offset+i] = userBuiltins[i]
	}
	return ops
}

func builtinLoadString(env *LEnv, args *LVal) *LVal {
	a := ReadArgs(env, args)
	source := a.Typed(0, LString, "first argument is not a string: %v")
	_name := a.OptString(1, "name", "")
	if lerr := a.Err(); lerr.IsError() {
		return lerr
	}
	if _name == "" {
		_name = "load-string"
	}

	// Load the source in the root environment so the loaded code does not
	// share the current lexical environment.  The loaded source will share a
	// stack but the stack frame TROBlock will prevent tail recursion
	// optimization from unwinding the stack to/beyond this point.
	env.Runtime.Stack.setTopTROBlock()
	v := env.root().loadLisp(env.root().read(_name, strings.NewReader(source.Str)))
	if v.IsError() && v.CallStack() == nil {
		v.SetCallStack(env.Runtime.Stack.Copy())
	}
	return v
}

func builtinLoadBytes(env *LEnv, args *LVal) *LVal {
	a := ReadArgs(env, args)
	source := a.Typed(0, LBytes, "first argument is not bytes: %v")
	_name := a.OptString(1, "name", "")
	if lerr := a.Err(); lerr.IsError() {
		return lerr
	}
	if _name == "" {
		_name = "load-bytes"
	}

	// Load the source in the root environment so the loaded code does not
	// share the current lexical environment.  The loaded source will share a
	// stack but the stack frame TROBlock will prevent tail recursion
	// optimization from unwinding the stack to/beyond this point.
	env.Runtime.Stack.setTopTROBlock()
	v := env.root().loadLisp(env.root().read(_name, bytes.NewReader(source.Bytes())))
	if v.IsError() && v.CallStack() == nil {
		v.SetCallStack(env.Runtime.Stack.Copy())
	}
	return v
}

func builtinLoadFile(env *LEnv, args *LVal) *LVal {
	loc := args.Cells[0]
	if loc.Type != LString {
		return env.Errorf("first argument is not a string: %v", loc.Type)
	}

	// Load the source in the root environment so the loaded code does not
	// share the current lexical environment.  The loaded source will share a
	// stack but the stack frame TROBlock will prevent tail recursion
	// optimization from unwinding the stack to/beyond this point.
	env.Runtime.Stack.setTopTROBlock()
	v := env.root().loadLisp(env.root().readFile(loc.Str))
	if v.IsError() && v.CallStack() == nil {
		v.SetCallStack(env.Runtime.Stack.Copy())
	}
	return v
}

func builtinInPackage(env *LEnv, args *LVal) *LVal {
	if args.Cells[0].Type != LSymbol && args.Cells[0].Type != LString {
		return env.Errorf("first argument is not a symbol or a string: %v", args.Cells[0].Type)
	}
	name := args.Cells[0].Str
	if !validPackageName(name) {
		return env.Errorf("invalid package name %q: expected a non-empty, unqualified symbol identifier", name)
	}
	// Validate every argument before changing the registry, package, or docs.
	parts, bad := Cells(args.Cells[1:]).Strings()
	if bad != nil {
		return env.Errorf("docstring argument is not a string: %v", bad.Type)
	}
	pkg := env.Runtime.Registry.packages[name]
	newpkg := false
	if pkg == nil {
		newpkg = true
		env.Runtime.Registry.DefinePackage(name)
		pkg = env.Runtime.Registry.packages[name]
	}
	env.Runtime.Package = pkg
	if newpkg && env.Runtime.Registry.Lang != "" {
		// For now, all packages use the lisp package.  The ``in-package''
		// builtin doesn't provide syntax to simply use lisp (calling
		// ``lisp:use-package'' from a package that doesn't use lisp hard to
		// remember).
		env.UsePackage(Symbol(env.Runtime.Registry.Lang))
	}
	// Optional trailing doc strings
	if len(args.Cells) > 1 {
		pkg.Doc = JoinDocStrings(parts)
	}
	return Nil()
}

func builtinUsePackage(env *LEnv, args *LVal) *LVal {
	into := env.Runtime.Package
	if into.seal != nil && into.seal != langSeal {
		// A host seal's policy decides every name before any package is
		// used, so a refusal leaves the sealed package as it was.
		for i, pkg := range args.Cells {
			if lerr := validateUsePackageArg(env, i, pkg); lerr != nil {
				return lerr
			}
		}
		for _, pkg := range args.Cells {
			if err := env.checkSealedUse(into, pkg.Str); err != nil {
				return err
			}
		}
	}
	for i, pkg := range args.Cells {
		if lerr := validateUsePackageArg(env, i, pkg); lerr != nil {
			return lerr
		}
		if into.seal == langSeal {
			if err := env.checkSealedUse(into, pkg.Str); err != nil {
				return err
			}
		}
		lerr := env.UsePackage(pkg)
		if lerr.IsError() {
			return lerr
		}
	}
	return Nil()
}

func validateUsePackageArg(env *LEnv, i int, pkg *LVal) *LVal {
	if pkg.Type != LSymbol && pkg.Type != LString {
		return env.Errorf("argument %d is not a symbol or a string: %v", i+1, pkg.Type)
	}
	if !validPackageName(pkg.Str) {
		return env.Errorf("invalid package name %q: expected a non-empty, unqualified symbol identifier", pkg.Str)
	}
	return nil
}

// checkSealedUse applies into's seal to a use-package of the package named
// from.  The lisp package refuses any export of from.  A host seal is asked
// only about the names whose binding the use would change: a use that binds
// a name to the value it already has (a repeated use-package, or one of lisp
// in a package in-package already made use lisp) changes nothing.
func (env *LEnv) checkSealedUse(into *Package, from string) *LVal {
	source := env.Runtime.Registry.packages[from]
	if source == nil {
		return nil
	}
	for name := range source.externalNames() {
		if name == TrueSymbol || name == FalseSymbol {
			continue
		}
		if into.seal != langSeal {
			v, _ := source.Symbol(name)
			if cur, ok := into.Symbol(name); ok && cur == v {
				continue
			}
		}
		if err := env.checkSealedWrite(into, name, SealUse); err != nil {
			return err
		}
	}
	return nil
}

func builtinExport(env *LEnv, args *LVal) *LVal {
	pkg := env.Runtime.Package
	var fresh []string // names pkg does not export yet, for a host seal
	if err := validateExportArgs(env, args, &fresh); err.IsError() {
		return err
	}
	if pkg.seal != nil && pkg.seal != langSeal {
		// A host seal's policy sees a new export only once every argument
		// is valid, so it never records an export that does not happen.
		// Re-exporting an existing name is a no-op. A new export could
		// poison future imports even without assigning a value.
		for _, name := range fresh {
			if err := env.checkSealedWrite(pkg, name, SealExport); err != nil {
				return err
			}
		}
	}
	pkg.exportAll(exportArgs(nil, args))
	return Nil()
}

// validateExportArgs checks every argument of export.  It appends to fresh
// each name a sealed current package does not export yet.
func validateExportArgs(env *LEnv, args *LVal, fresh *[]string) *LVal {
	for _, arg := range args.Cells {
		switch arg.Type {
		case LSymbol, LString:
			if strings.Contains(arg.Str, ":") {
				return env.Errorf("cannot export qualified name: %s (use an unqualified name in the exporting package)", arg.Str)
			}
			// The lisp package refuses a new export as it meets it; a host
			// seal is asked after validation (builtinExport).
			if pkg := env.Runtime.Package; pkg.seal != nil && !pkg.exports(arg.Str) {
				if pkg.seal == langSeal {
					if err := env.checkSealedWrite(pkg, arg.Str, SealExport); err != nil {
						return err
					}
				}
				*fresh = append(*fresh, arg.Str)
			}
		case LSExpr:
			if err := validateExportArgs(env, arg, fresh); err.IsError() {
				return err
			}
		default:
			return env.Errorf("argument is not a symbol, a string, or a list of valid types: %v", arg.Type)
		}
	}
	return Nil()
}

// exportArgs appends the names in args, nested lists included, to names in
// argument order.  It runs only after the entire call validates, and the
// caller adds the names in one exportAll, because adding them one at a time
// cost O(n^2) for n names.
func exportArgs(names []string, args *LVal) []string {
	for _, arg := range args.Cells {
		if arg.Type == LSExpr {
			names = exportArgs(names, arg)
		} else {
			names = append(names, arg.Str)
		}
	}
	return names
}

func builtinSet(env *LEnv, v *LVal) *LVal {
	if v.Cells[0].Type != LSymbol {
		return env.Errorf("first argument is not a symbol: %v", v.Cells[0].Type)
	}
	// Validate every docstring before anything is written.
	parts, bad := Cells(v.Cells[min(2, len(v.Cells)):]).Strings()
	if bad != nil {
		return env.Errorf("docstring argument is not a string: %v", bad.Type)
	}
	lerr := env.PutGlobalFromLisp(v.Cells[0], v.Cells[1])
	if lerr.IsError() {
		return lerr
	}
	// The doc belongs to the package the binding went to, under the
	// unqualified name.  A frozen target keeps its base: the doc goes to
	// this VM's slotOverlay.symbolDocs overlay (Package.setSymbolDoc).
	if len(v.Cells) > 2 {
		pkg, name := env.Runtime.Package, v.Cells[0].Str
		if ns, local, qualified := strings.Cut(name, ":"); qualified {
			pkg, name = env.Runtime.Registry.packages[ns], local
		}
		if pkg != nil {
			pkg.setSymbolDoc(name, JoinDocStrings(parts))
		}
	}
	if _, name, _ := strings.Cut(v.Cells[0].Str, ":"); v.Cells[0].Str == lambdalist.Blank || (name == lambdalist.Blank && !isKeyword(v.Cells[0].Str)) {
		// _ cannot be read back (LEnv.GetGlobal refuses it), so set
		// returns the value it was given, as it does for any other name.
		return v.Cells[1]
	}
	return env.GetGlobal(v.Cells[0])
}

// builtinGensym is (gensym).  It returns the next name from the runtime's
// symbol counter.
//
// Inside a stable call the counter is off limits.  A host that reused a
// stable answer instead of calling again would leave the counter, and every
// later generated name, different from a run without reuse.  So a stable
// function's own code may not call gensym: it raises impure-call.
//
// The exception is a macro expanding inside the stable call.  A macro that
// makes a hygienic temporary with gensym is ordinary, and refusing it made
// every stable function that used one fail.  The name still comes from the
// runtime's counter, because only that counter keeps it apart from every
// other expansion's name.  A count of the stable call's own was tried: it
// repeated names across calls, so a closure one stable call built, run in
// another, had its temporary shadowed by the other call's (a gen@0@1 in
// both).  A name made this way is a variable of the expansion's code, which
// the program does not keep, and every endorser runs the same calls with the
// same reuse, so the counter still agrees between them.
//
// An expansion that macroexpand, macroexpand-1 or macroexpand-all start
// is different: they return the expansion as data, so its names would be
// part of the stable answer, and a reused answer would hold names a new
// call does not give.  gensym is refused there (Runtime.stableDataExpand).
// A macro that quotes a gensym name into its expansion, as
// (quote <gensym>), makes the same leak; the lint checks do not catch it,
// and docs/lang.md names it.
func builtinGensym(env *LEnv, args *LVal) *LVal {
	if r := env.Runtime; r.InStable() && (r.stableExpanding == 0 || r.stableDataExpand != 0) {
		return env.ImpureCall("lisp:gensym")
	}
	return env.GenSym()
}

func builtinIdentity(env *LEnv, args *LVal) *LVal {
	return args.Cells[0]
}

func builtinMacroExpand(env *LEnv, args *LVal) *LVal {
	defer env.Runtime.exitDataExpansion(env.Runtime.enterDataExpansion())
	form := args.Cells[0]
	if form.Type != LSExpr {
		return env.Errorf("first argument is not a list: %v", form.Type)
	}
	maxDepth := env.Runtime.MaxMacroExpansions()
	for depth := 0; ; depth++ {
		if depth > maxDepth {
			return env.Errorf("macro expansion depth exceeded (%d expansions)", depth)
		}
		if form.IsNil() {
			return form
		}
		macsym := form.Cells[0]
		if macsym.Type != LSymbol {
			return form
		}
		mac := env.Get(macsym)
		// Ordinary lookup failures mean no expansion; a recovered host fault
		// must propagate before arguments are cloned or another call runs.
		if IsInternalPanic(mac) {
			return mac
		}
		if mac.Type != LFun || !mac.IsMacro() {
			return form
		}
		// A native macro can re-expand without evaluating any Lisp. Charge
		// each actual expansion before cloning its arguments or invoking it;
		// no-op forms and the one-shot APIs retain their existing accounting.
		if lerr := env.checkLimits(env.evalCtx); lerr != nil {
			return lerr
		}
		r, ok := macroExpand1(env, mac, macroArgList(form))
		if !ok {
			return form
		}
		if r.Type != LSExpr {
			return r
		}
		form = r
	}
}

func builtinMacroExpand1(env *LEnv, args *LVal) *LVal {
	defer env.Runtime.exitDataExpansion(env.Runtime.enterDataExpansion())
	form := args.Cells[0]
	if form.Type != LSExpr {
		return env.Errorf("first argument is not a list: %v", form.Type)
	}
	if form.IsNil() {
		return form
	}
	macsym := form.Cells[0]
	if macsym.Type != LSymbol {
		return form
	}
	mac := env.Get(macsym)
	if IsInternalPanic(mac) {
		return mac
	}
	r, ok := macroExpand1(env, mac, macroArgList(form))
	if !ok {
		return form
	}
	return r
}

// macroArgList builds the argument list for expanding the macro call `form`,
// over storage this call owns rather than over form's own backing array
// (elps#396).
//
// SExpr does not copy — it wraps the slice it is handed — so SExpr(form.Cells[1:])
// produces a header carrying the CALLER'S backing array. Macro arguments are
// not evaluated, so that array arrives at the macro's parameters untouched:
// LEnv.bindFormalNext binds a variadic parameter to QExpr(args.Rest()), and
// argParser.Rest returns p.args[p.i:], one more window onto the same storage.
// Any destructive builtin in the macro body (stable-sort, append!) then
// writes through into `form`. For (macroexpand form) called from lisp, `form`
// is the evaluated first argument — typically the caller's own quoted literal,
// a node of the source program — so expanding a form silently rewrote it.
//
// This is the discipline the evaluator already has. LEnv.evalSExprCells is the
// runtime's normal route to a macro, and on its IsSpecialFun branch it builds
// the argument list over a FRESH array (`make([]*LVal, 1, len(s.Cells))` then
// `append(newCells, cells...)`) holding the caller's element pointers. This
// reproduces that exactly, so (macroexpand form) now perturbs form neither more
// nor less than evaluating it does. Before the fix the introspective operation
// was strictly MORE destructive than the one that actually runs the macro.
//
// The copy is shallow for the same reason the runtime's is. The ELEMENTS must
// stay the caller's nodes: the expansion splices them into its result and
// callers read source positions off exactly those nodes, so deep-copying would
// both diverge from eval and change what the language means. What must not be
// shared is the ARRAY — the only thing an in-place mutator applied to the &rest
// list itself can reach.
//
// Sealing raises the stakes rather than changing the argument. `form` is
// typically a SEALED program literal, so the aliased array above was the
// literal's own backing, handed to a macro's &rest parameter as an UNSEALED
// header — the one path that laundered a sealed node into mutable-looking
// storage and so slipped past every sealed-write guard in lisp/seal.go. The
// fresh array here is what closes it (commit 8d18071 on the sealing line;
// TestMacroexpandRestDoesNotLaunderSealedBacking in lisp/cow_seal_test.go).
func macroArgList(form *LVal) *LVal {
	margs := make([]*LVal, len(form.Cells)-1)
	copy(margs, form.Cells[1:])
	return SExpr(margs)
}

func macroExpand1(env *LEnv, mac *LVal, args *LVal) (*LVal, bool) {
	if mac.Type != LFun {
		return nil, false
	}
	if !mac.IsMacro() {
		return nil, false
	}
	// NOTE:  Any return from this point on should return a true second value
	// because mac is a macro.

	mark := env.MacroCall(mac, args)
	if mark.IsError() {
		return mark, true
	}
	if mark.Type != LMarkMacExpand {
		return env.Errorf("internal error: macro did not return expansion marker: %v", mark.Type), true
	}
	// MacroCall unquotes its result so that it can work properly in normal
	// evaluation cycle.  So we need to re-quote the value here.
	return Quote(mark.Cells[0]), true
}

func builtinFunCall(env *LEnv, args *LVal) *LVal {
	fun, fargs := args.Cells[0], args.Cells[1:]
	fun = funcallTarget(env, fun)
	if fun.IsError() {
		return fun
	}
	// Because funcall and apply do not actually call env.Eval they cannot use
	// the standard method of signaling a terminal expression to the LEnv.  We
	// need to set the flag explicitly before env.funCall is invoked
	env.Runtime.Stack.setTopTerminal(true)
	return env.FunCall(fun, SExpr(fargs))
}

func builtinApply(env *LEnv, args *LVal) *LVal {
	fun, fargs := args.Cells[0], args.Cells[1:]
	if len(fargs) == 0 {
		return env.Errorf("last argument must be a list")
	}
	argtail := fargs[len(fargs)-1]
	fargs = fargs[:len(fargs)-1]

	fun = applyTarget(env, fun, argtail)
	if fun.IsError() {
		return fun
	}

	// Because funcall and apply do not actually call env.Eval they cannot use
	// the standard method of signaling a terminal expression to the LEnv.  We
	// need to set the flag explicitly before FunCall is invoked.
	env.Runtime.Stack.setTopTerminal(true)

	argcells := make([]*LVal, 0, len(fargs)+argtail.Len())
	argcells = append(argcells, fargs...)
	argcells = append(argcells, argtail.Cells...)
	return env.FunCall(fun, SExpr(argcells))
}

// funcallTarget resolves the function funcall calls: a symbol to its global
// function, as GetFunGlobal does.  It refuses a special operator or a macro.
// It is the check of the funcall builtin and of LEnv.CallFunction, so the two
// cannot differ.
func funcallTarget(env *LEnv, fun *LVal) *LVal {
	fun = env.GetFunGlobal(fun)
	if fun.IsError() {
		return fun
	}
	if fun.IsSpecialFun() {
		return env.Errorf("not a regular function: %v", fun.FunType)
	}
	return fun
}

// applyTarget resolves the function apply calls with the argument list
// argtail and makes apply's checks in apply's order.  It is the check of the
// apply builtin and of LEnv.ApplyFunction, so the two cannot differ.
func applyTarget(env *LEnv, fun, argtail *LVal) *LVal {
	fun = env.GetFunGlobal(fun)
	if fun.IsError() {
		return fun
	}
	if argtail == nil {
		return env.Errorf("last argument is not a list: nil")
	}
	if argtail.Type != LSExpr {
		return env.Errorf("last argument is not a list: %v", argtail.Type)
	}
	if fun.Type != LFun {
		return env.Errorf("first argument is not a function: %v", fun.Type)
	}
	if fun.IsSpecialFun() {
		return env.Errorf("first argument is not a regular function: %v", fun.FunType)
	}
	return fun
}

// CallFunction returns what (funcall fn args...) returns: the function's
// value, or the same error from the same check.  It checks the evaluation's
// context first, as CallBuiltin does.  A symbol fn resolves to its global
// function in the current package, as funcall resolves it, and a special
// operator or a macro raises funcall's error.  It charges no step of its own;
// the call costs what it costs from Lisp.  It neither writes args nor keeps
// the slice: a &rest list in the callee is a copy.
//
// Use it from a Go builtin where the Lisp called funcall.  Unlike the funcall
// builtin, it does not mark the calling frame terminal: a Go frame cannot be
// unwound, so every call it makes is a plain call, whatever the callee's
// last form is (luthersystems/elps#852).
func (env *LEnv) CallFunction(fn *LVal, args ...*LVal) (*LVal, error) {
	if lerr := env.checkContext(); lerr.IsError() {
		return valueOf(lerr)
	}
	fun := funcallTarget(env, fn)
	if fun.IsError() {
		return valueOf(fun)
	}
	return valueOf(env.plainCall(fun, SExpr(Cells(args).Clone())))
}

// ApplyFunction returns what (apply fn args) returns for the list args (pass
// lisp.Nil() for no arguments; a Go nil raises apply's error): the
// function's value, or the same error from the same check, in apply's order
// (fn first, then a non-list args).  It checks the evaluation's context first,
// as CallBuiltin does, and charges no step of its own.  It neither writes nor
// keeps args.
//
// Use it from a Go builtin where the Lisp called apply.  Like CallFunction, it
// does not mark the calling frame terminal.
func (env *LEnv) ApplyFunction(fn, args *LVal) (*LVal, error) {
	if lerr := env.checkContext(); lerr.IsError() {
		return valueOf(lerr)
	}
	fun := applyTarget(env, fn, args)
	if fun.IsError() {
		return valueOf(fun)
	}
	return valueOf(env.plainCall(fun, SExpr(Cells(args.Cells).Clone())))
}

// CallValue returns what the evaluator returns for the call form (f args...)
// when f is a variable that holds fn: a Go port calls it where the Lisp
// called a function it was handed, such as a callback argument or a closure
// read from a map.  It differs from CallFunction, which is funcall, in one
// check: the evaluator calls only a function value, so a symbol fn raises
// instead of naming a global function.
//
// It makes CheckCallable's check, the context check included, then calls fn
// as CallFunction does.  It charges no step of its own.  It neither
// writes args nor keeps the slice.
func (env *LEnv) CallValue(fn *LVal, args ...*LVal) (*LVal, error) {
	if err := env.CheckCallable(fn); err != nil {
		return nil, err
	}
	return valueOf(env.plainCall(fn, SExpr(Cells(args).Clone())))
}

// CheckCallable returns the error the evaluator returns for the call form
// (f args...) when f holds fn and fn is not a function, and Nil() otherwise.
// The evaluator makes this check before it evaluates the arguments, so a
// port whose arguments cost work (a decode, a ledger read) calls it first and
// CallValue after.  It checks the evaluation's context first, as the
// evaluator does before each form, and charges no step.
//
// An error value fn is returned as it is, as the evaluator returns the error
// its head evaluated to.  For any other value the condition is "error".  The
// message names fn's type, never fn, so its
// size is bounded; the evaluator's message prints fn.  The evaluator expands
// a macro or special operator in the head over the unevaluated argument
// forms, which Go cannot do, so CheckCallable refuses one with "error".
func (env *LEnv) CheckCallable(fn *LVal) error {
	if lerr := env.checkContext(); lerr.IsError() {
		return errorOf(lerr)
	}
	if fn.IsError() {
		return errorOf(fn)
	}
	if fn.Type != LFun {
		return errorOf(env.Errorf("first element of expression is not a function: %v", fn.Type))
	}
	if fn.IsSpecialFun() {
		return errorOf(env.Errorf("first element of expression is not a regular function: %v", fn.FunType))
	}
	return nil
}

// plainCall calls the regular function fun with args from Go as a plain call:
// no tail call in fun can return through the calling frame, because a Go
// frame cannot be unwound.  It keeps the calling frame non-terminal while fun
// runs, as CallBuiltin does, holding the frame's index rather than a pointer
// (a push can move the frames).  A tail-call mark that still comes back is
// called plainly, as a non-tail call from Lisp would be.
func (env *LEnv) plainCall(fun, args *LVal) *LVal {
	stack := env.Runtime.Stack
	if top, terminal := stack.holdNonTerminal(); top >= 0 {
		defer stack.restoreTerminal(top, terminal)
	}
	val := env.FunCall(fun, args)
	if val.Type == LMarkTailRec {
		markFun, markArgs := extractMarkTailRec(val)
		env.Runtime.releaseTailRecMark(val)
		return env.FunCall(markFun, markArgs)
	}
	return val
}

func builtinToString(env *LEnv, args *LVal) *LVal {
	s, lerr := toStringValue(env, args.Cells[0])
	if lerr != nil {
		return lerr
	}
	return String(s)
}

// ToString returns the string the to-string builtin returns for val, or the
// same error from the same check, the allocation check included.  It checks
// the evaluation's context first, as CallBuiltin does.  It charges no step.
// The error is the builtin's own *ErrorVal, so a FuncE body that returns it
// raises the same condition.
//
//	s, err := env.ToString(v)
func (env *LEnv) ToString(val *LVal) (string, error) {
	if lerr := env.checkContext(); lerr.IsError() {
		return "", (*ErrorVal)(lerr)
	}
	return goError(toStringValue(env, val))
}

// toStringValue is the body of the to-string builtin and of LEnv.ToString,
// so the two cannot differ.  The error is nil when there is none.
func toStringValue(env *LEnv, val *LVal) (string, *LVal) {
	if val.Type == LBytes {
		if lerr := env.checkAlloc(val.Len()); lerr.IsError() {
			return "", lerr
		}
	}
	s, err := toString(val)
	if err != nil {
		return "", env.Error(err)
	}
	// Numbers render into a fixed-size temporary. Strings and symbols
	// reuse immutable storage; the bytes conversion was checked above.
	if val.IsNumeric() {
		if lerr := env.checkAlloc(len(s)); lerr.IsError() {
			return "", lerr
		}
	}
	return s, nil
}

func builtinToBytes(env *LEnv, args *LVal) *LVal {
	val := args.Cells[0]
	// The builtin returns a bytes val itself, so no second value shares
	// its storage.
	if val.Type == LBytes {
		return val
	}
	b, lerr := toBytesValue(env, val)
	if lerr != nil {
		return lerr
	}
	return Bytes(b)
}

// ToBytes returns the bytes the to-bytes builtin returns for val, or the same
// error from the same check, the allocation check included.  It checks the
// evaluation's context first, as CallBuiltin does.  It charges no step.  For
// a bytes val the result is val's own storage, as the builtin returns val
// itself, so treat it as read-only.  lisp.Bytes of it makes a second value
// over the same storage, which append! on either can change: return val
// itself, or a copy, when the result is a Lisp value.  The error is the
// builtin's own *ErrorVal.
func (env *LEnv) ToBytes(val *LVal) ([]byte, error) {
	if lerr := env.checkContext(); lerr.IsError() {
		return nil, (*ErrorVal)(lerr)
	}
	return goError(toBytesValue(env, val))
}

// toBytesValue is the body of the to-bytes builtin and of LEnv.ToBytes, so
// the two cannot differ.  The error is nil when there is none.
func toBytesValue(env *LEnv, val *LVal) ([]byte, *LVal) {
	if val.Type == LBytes {
		return val.Bytes(), nil
	}
	if val.Type == LString {
		if lerr := env.checkAlloc(len(val.Str)); lerr.IsError() {
			return nil, lerr
		}
		return []byte(val.Str), nil
	}
	return nil, env.Errorf("cannot convert type to bytes: %v", val.Type)
}

func toString(val *LVal) (string, error) {
	switch val.Type {
	case LString:
		return val.Str, nil
	case LSymbol:
		return val.Str, nil
	case LBytes:
		return string(val.Bytes()), nil
	case LInt:
		i := strconv.Itoa(val.Int)
		return i, nil
	case LFloat:
		f := strconv.FormatFloat(val.Float, 'g', -1, 64)
		return f, nil
	default:
		return "", fmt.Errorf("cannot convert type to string: %v", val.Type)
	}
}

func builtinToInt(env *LEnv, args *LVal) *LVal {
	val := args.Cells[0]
	if val.Type == LInt {
		return val
	}
	n, lerr := toIntValue(env, val)
	if lerr != nil {
		return lerr
	}
	return SharedInt(n)
}

// ToInt returns the int the to-int builtin returns for val, or the same error
// from the same check.  It checks the evaluation's context first, as
// CallBuiltin does.  It charges no step.  The error is the builtin's own
// *ErrorVal.
func (env *LEnv) ToInt(val *LVal) (int, error) {
	if lerr := env.checkContext(); lerr.IsError() {
		return 0, (*ErrorVal)(lerr)
	}
	return goError(toIntValue(env, val))
}

// toIntValue is the body of the to-int builtin and of LEnv.ToInt, so the two
// cannot differ.  The error is nil when there is none.
func toIntValue(env *LEnv, val *LVal) (int, *LVal) {
	switch val.Type {
	case LString:
		x, err := strconv.Atoi(val.Str)
		if err != nil {
			return 0, env.Error(err)
		}
		return x, nil
	case LInt:
		return val.Int, nil
	case LFloat:
		truncated := math.Trunc(val.Float)
		limit := math.Ldexp(1, strconv.IntSize-1)
		// Go leaves out-of-range float-to-int conversion implementation
		// dependent. Reject it before conversion so ELPS never invents an
		// integer from NaN, infinity, or an unrepresentable finite value.
		if math.IsNaN(truncated) || truncated < -limit || truncated >= limit {
			return 0, env.Errorf("float cannot be represented as an int: %v", val.Float)
		}
		return int(truncated), nil
	default:
		return 0, env.Errorf("cannot convert type to int: %v", val.Type)
	}
}

func builtinToFloat(env *LEnv, args *LVal) *LVal {
	val := args.Cells[0]
	switch val.Type {
	case LString:
		if !isDecimalFloatText(val.Str) {
			// The error ParseFloat itself returns for text that is not a
			// number, so every refused spelling reads the same.
			return env.Error(&strconv.NumError{Func: "ParseFloat", Num: val.Str, Err: strconv.ErrSyntax})
		}
		x, err := strconv.ParseFloat(val.Str, 64)
		if err != nil {
			return env.Error(err)
		}
		return Float(x)
	case LInt:
		return Float(float64(val.Int))
	case LFloat:
		return val
	default:
		return env.Errorf("cannot convert type to float: %v", val.Type)
	}
}

// isDecimalFloatText reports whether every byte of s can occur in a decimal
// float: a digit, a sign, a point or an exponent mark.  to-float asks it
// before strconv.ParseFloat, which also takes "nan", "inf", "infinity",
// hexadecimal floats and underscores between digits.  Each of those needs a
// byte outside this set.  The reader and to-int refuse them, and text from a
// user must not become NaN or an infinity.  ParseFloat still judges the
// grammar of what passes.
func isDecimalFloatText(s string) bool {
	for i := range len(s) {
		switch c := s[i]; {
		case c >= '0' && c <= '9', c == '+', c == '-', c == '.', c == 'e', c == 'E':
		default:
			return false
		}
	}
	return true
}

func builtinEval(env *LEnv, args *LVal) *LVal {
	v := args.Cells[0]
	if v.Type == LQuote {
		return v.Cells[0]
	}
	return env.Eval(shallowUnquote(v))
}

func builtinError(env *LEnv, args *LVal) *LVal {
	condition, rest := args.Cells[0], args.Cells[1:]
	if condition.Type != LSymbol {
		return env.Errorf("condition type is not a symbol: %v", condition.Type)
	}

	iargs := make([]any, len(rest))
	for i, arg := range rest {
		iargs[i] = arg
	}
	return env.ErrorCondition(condition.Str, iargs...)
}

func builtinDefineCondition(env *LEnv, args *LVal) *LVal {
	r := Cells(args.Cells).Read(env)
	child, parent := r.Name(), r.Name()
	if lerr := r.Err(); lerr.IsError() {
		return lerr
	}
	if err := env.Runtime.DefineCondition(child, parent); err != nil {
		return env.Error(err)
	}
	return Symbol(child)
}

func builtinConditionIsP(env *LEnv, args *LVal) *LVal {
	r := Cells(args.Cells).Read(env)
	c, ancestor := r.Name(), r.Name()
	if lerr := r.Err(); lerr.IsError() {
		return lerr
	}
	return Bool(ancestor == CondCatchAll || env.Runtime.ConditionIsA(c, ancestor))
}

func builtinRethrow(env *LEnv, args *LVal) *LVal {
	a := ReadArgs(env, args)
	line := a.OptString(0, "context", "")
	if lerr := a.Err(); lerr.IsError() {
		return lerr
	}
	cond := env.Runtime.CurrentCondition()
	if cond == nil {
		return env.Errorf("rethrow: not inside a handler-bind handler")
	}
	return wrapError(cond, line)
}

func builtinErrorMessage(env *LEnv, args *LVal) *LVal {
	cond := env.Runtime.CurrentCondition()
	if cond == nil {
		return env.Errorf("not inside a handler-bind handler")
	}
	// No context: the text must not depend on when a cancellation lands.
	msg := (*ErrorVal)(cond).ErrorMessage()
	// One step per complete KiB, as the stdlib's string builtins charge.
	if lerr := env.chargeSteps(int64(len(msg) / 1024)); lerr.IsError() {
		return lerr
	}
	return String(msg)
}

func builtinErrorStack(env *LEnv, args *LVal) *LVal {
	cond := env.Runtime.CurrentCondition()
	if cond == nil {
		return env.Errorf("not inside a handler-bind handler")
	}
	stack, _ := cond.Native.(*CallStack)
	if stack == nil {
		return Nil()
	}
	// One step per started 64 frames: the result is a map per frame, so its
	// cost grows with the stack's depth rather than with the call count.
	if lerr := env.chargeSteps(int64((len(stack.Frames) + 63) / 64)); lerr.IsError() {
		return lerr
	}
	frames := make([]*LVal, 0, len(stack.Frames))
	for i := len(stack.Frames) - 1; i >= 0; i-- {
		f := &stack.Frames[i]
		m := SortedMap()
		data := m.Map()
		data.Set(String("function"), String(f.QualifiedFunName()))
		if f.Source != nil && f.Source.Line > 0 {
			data.Set(String("file"), String(f.Source.File))
			data.Set(String("line"), SharedInt(f.Source.Line))
			if f.Source.Col > 0 {
				data.Set(String("column"), SharedInt(f.Source.Col))
			}
		}
		frames = append(frames, m)
	}
	return QExpr(frames)
}

func builtinCAR(env *LEnv, args *LVal) *LVal {
	return builtinValue(listCar(env, args.Cells[0]))
}

// Car returns what the car builtin returns for (car lis): the first element
// of a list, () for an empty list, or the same error from the same check.
// It checks the evaluation's context first, as CallBuiltin does, and
// charges no step.  A stored error value comes back as the error, as the
// evaluator raises the builtin's result.
func (env *LEnv) Car(lis *LVal) (*LVal, error) {
	if lerr := env.checkContext(); lerr.IsError() {
		return valueOf(lerr)
	}
	return valueOf(builtinValue(listCar(env, lis)))
}

// listCar is the body of the car builtin and of LEnv.Car, so the two cannot
// differ.
func listCar(env *LEnv, v *LVal) (*LVal, *LVal) {
	if v.Type != LSExpr {
		return nil, env.Errorf("argument is not a list: %v", v.Type)
	}
	if len(v.Cells) == 0 {
		return Nil(), nil
	}

	return v.Cells[0], nil
}

func builtinCDR(env *LEnv, args *LVal) *LVal {
	return listCdr(env, args.Cells[0])
}

// Cdr returns what the cdr builtin returns for (cdr lis): a view of a list
// after its first element, () when it has fewer than two, or the same error
// from the same check.  It checks the evaluation's context first, as
// CallBuiltin does, and charges no step.  The view shares lis's elements,
// as the builtin's does.
func (env *LEnv) Cdr(lis *LVal) (*LVal, error) {
	if lerr := env.checkContext(); lerr.IsError() {
		return valueOf(lerr)
	}
	return valueOf(listCdr(env, lis))
}

// listCdr is the body of the cdr builtin and of LEnv.Cdr, so the two cannot
// differ.
func listCdr(env *LEnv, v *LVal) *LVal {
	if v.Type != LSExpr {
		return env.Errorf("argument is not a list: %v", v.Type)
	}
	if len(v.Cells) < 2 {
		return Nil()
	}
	// The reslice is three-index so the tail's capacity stops at its length
	// (issue #373).  A two-index `v.Cells[1:]` inherits whatever spare
	// capacity v carries, and a later append to the tail grows into it,
	// writing through this view into memory the caller never named.  The
	// tail still SHARES its elements with v -- that is what a view is -- but
	// it can no longer reach past its own end.
	//
	// NOTE:  The elements are still shared, so this is not a copy.  See the
	// note on builtinSlice.
	r := QExpr(clampCap(v.Cells[1:]))
	// The clamp stops an append reaching PAST the view; it does not stop a
	// write WITHIN it, which for a sealed v is still a write to shared
	// program storage.  So the constraint travels with the backing array the
	// view still shares (lisp/seal.go), and the guarded mutation sites
	// (stable-sort, slice 'vector) see it on the view exactly as they would
	// on v itself.
	r.sealed = v.sealed
	return r
}

// clampCap returns cells with its capacity cut down to its length, so that a
// subsequent append is forced to reallocate rather than write into whatever
// spare capacity the backing array carries.
//
// This is the core of the luthersystems/elps#373 fix.  Every sequence view
// that escapes into lisp is clamped where it is produced.  Non-mutating
// append copies lists and vectors into fresh storage (Cells.Append) and
// clamps bytes where it reads them.  Together those make it impossible for
// an append to write through one value into another.  Clamping is free -- no
// allocation, no copy -- and is a no-op for exact-capacity slices.  What it
// costs is that an append which could grow into a source's spare capacity
// must reallocate.  That is the point of the change, not an accident of it.
func clampCap(cells []*LVal) []*LVal {
	return cells[:len(cells):len(cells)]
}

// clampCapBytes is clampCap for byte slices.
func clampCapBytes(b []byte) []byte {
	return b[:len(b):len(b)]
}

func builtinRest(env *LEnv, args *LVal) *LVal {
	return seqRest(env, args.Cells[0])
}

// Rest returns what the rest builtin returns for (rest seq): a view of a
// list or a vector after its first element, as a list, () when it has fewer
// than two, or the same error from the same check.  It checks the
// evaluation's context first, as CallBuiltin does, and charges no step.
func (env *LEnv) Rest(seq *LVal) (*LVal, error) {
	if lerr := env.checkContext(); lerr.IsError() {
		return valueOf(lerr)
	}
	return valueOf(seqRest(env, seq))
}

// seqRest is the body of the rest builtin and of LEnv.Rest, so the two cannot
// differ.
func seqRest(env *LEnv, v *LVal) *LVal {
	if !isSeq(v) {
		return env.Errorf("argument is not a proper sequence: %v", v.Type)
	}
	cells := seqCells(v)
	if len(cells) < 2 {
		return Nil()
	}
	// Three-index reslice -- see builtinCDR (issue #373).
	r := QExpr(clampCap(cells[1:]))
	// The sealed constraint travels with the shared backing -- see builtinCDR.
	r.sealed = v.sealed
	return r
}

func builtinFirst(env *LEnv, args *LVal) *LVal {
	return builtinValue(seqElem(env, args.Cells[0], 0))
}

func builtinSecond(env *LEnv, args *LVal) *LVal {
	return builtinValue(seqElem(env, args.Cells[0], 1))
}

// First returns what the first builtin returns for (first seq): the first
// element of a list or a vector, () when it has none, or the same error from
// the same check.  It checks the evaluation's context first, as CallBuiltin
// does, and charges no step.  A stored error value comes back as the error,
// as the evaluator raises the builtin's result.
func (env *LEnv) First(seq *LVal) (*LVal, error) {
	if lerr := env.checkContext(); lerr.IsError() {
		return valueOf(lerr)
	}
	return valueOf(builtinValue(seqElem(env, seq, 0)))
}

// Second returns what the second builtin returns for (second seq), as First
// does for first.
func (env *LEnv) Second(seq *LVal) (*LVal, error) {
	if lerr := env.checkContext(); lerr.IsError() {
		return valueOf(lerr)
	}
	return valueOf(builtinValue(seqElem(env, seq, 1)))
}

// seqElem is the body of first (i 0) and second (i 1) and of LEnv.First and
// LEnv.Second, so they cannot differ.
func seqElem(env *LEnv, list *LVal, i int) (*LVal, *LVal) {
	if !isSeq(list) {
		return nil, env.Errorf("argument is not a proper sequence: %v", list.Type)
	}
	cells := seqCells(list)
	if len(cells) <= i {
		return Nil(), nil
	}
	return cells[i], nil
}

func builtinNth(env *LEnv, args *LVal) *LVal {
	return builtinValue(seqNth(env, args.Cells[0], args.Cells[1]))
}

// Nth returns what the nth builtin returns for (nth seq n): the element at
// index n of a list or a vector, () when n is past its end, or the same error
// from the same check.  It checks the evaluation's context first, as
// CallBuiltin does, and charges no step.  A stored error value comes back as
// the error, as the evaluator raises the builtin's result.
func (env *LEnv) Nth(seq, n *LVal) (*LVal, error) {
	if lerr := env.checkContext(); lerr.IsError() {
		return valueOf(lerr)
	}
	return valueOf(builtinValue(seqNth(env, seq, n)))
}

// seqNth is the body of the nth builtin and of LEnv.Nth, so the two cannot
// differ.
func seqNth(env *LEnv, list, n *LVal) (*LVal, *LVal) {
	if !isSeq(list) {
		return nil, env.Errorf("first argument is not a proper sequence: %v", list.Type)
	}
	if n.Type != LInt {
		return nil, env.Errorf("second argument is not an integer: %v", n.Type)
	}
	if n.Int < 0 {
		return nil, env.Errorf("index cannot be negative: %d", n.Int)
	}
	cells := seqCells(list)
	if len(cells) <= n.Int {
		return Nil(), nil
	}
	return cells[n.Int], nil
}

func builtinMap(env *LEnv, args *LVal) *LVal {
	return mapSeq(env, parseSeqSpec(args.Cells[0]), args.Cells[1], args.Cells[2])
}

// MapSeq returns what the map builtin returns for (map typespec fn seq),
// where typespec is the type specifier kind stands for: a list or a vector
// of fn's results for the elements of seq, or the same error from the same
// check.  kind is SeqList or SeqVector, or SeqNil, which stands for (), to
// call fn for its effects and return ().  Any other kind returns "type
// specifier is invalid: K" after the checks of fn and seq and the allocation
// check, as map does (see SeqKind).  A symbol fn resolves to its global
// function, as map resolves it.
//
// It checks the evaluation's context first, as CallBuiltin does.  Each call
// of fn checks the context and charges one step, as map's calls do, and fn
// charges its own steps.  MapSeq charges no other step.  As CallBuiltin
// does, it keeps the calling frame non-terminal while fn runs, so no tail
// call in fn returns through the Go caller.
func (env *LEnv) MapSeq(kind SeqKind, fn, seq *LVal) (*LVal, error) {
	if lerr := env.checkContext(); lerr.IsError() {
		return valueOf(lerr)
	}
	stack := env.Runtime.Stack
	if top, terminal := stack.holdNonTerminal(); top >= 0 {
		defer stack.restoreTerminal(top, terminal)
	}
	return valueOf(mapSeq(env, goSeqSpec(kind), fn, seq))
}

// MapSeqCells returns the cells of seq as map reads its sequence argument:
// the cells of a list or of a one-dimensional vector, and a nil error.  For
// any other value it returns nil and the error map returns for that value.
// The message names the value's type, never the value, so its size is
// bounded.  A Go port of Lisp code that mapped over a value calls it, so the
// port refuses each value that map refused, with the same message.
//
// The cells are the value's own storage, so treat them as read-only.
// MapSeqCells charges no step and makes no allocation check; map checks the
// allocation for its result after this check.
func (env *LEnv) MapSeqCells(seq *LVal) ([]*LVal, error) {
	return goError(mapSeqCells(env, seq))
}

// mapSeqCells is MapSeqCells with its error as an error value.
func mapSeqCells(env *LEnv, seq *LVal) ([]*LVal, *LVal) {
	cells, ok := seq.SeqCells()
	if !ok {
		return nil, env.Errorf("third argument is not a proper sequence: %s", seq.Type)
	}
	return cells, nil
}

// MapSeqFunc returns what MapSeq returns when fn is the Go function f: a
// list or a vector of f's results for the elements of seq, or () for SeqNil,
// with map's check of seq (MapSeqCells) and its allocation check, in map's
// order.  A Go port calls it where the Lisp mapped a lambda whose body the
// port writes in Go, so it need not repeat those checks.
//
// It checks the evaluation's context first.  Before each call of f it charges
// one step and checks the context, as each of map's calls does, and f
// charges its own steps.  The first error f returns stops the map and is
// returned; lisp.Error(err) gives it to the map, so a *ErrorVal comes back as
// itself.  On success f must return a value, never a Go nil.  Any kind but SeqList,
// SeqVector and SeqNil returns "type specifier is invalid: K" after the
// checks of seq, as MapSeq does.  As MapSeq does, it keeps the calling frame
// non-terminal while f runs, so no tail call that f evaluates returns
// through the Go caller.
func (env *LEnv) MapSeqFunc(kind SeqKind, seq *LVal, f func(*LVal) (*LVal, error)) (*LVal, error) {
	if lerr := env.checkContext(); lerr.IsError() {
		return valueOf(lerr)
	}
	stack := env.Runtime.Stack
	if top, terminal := stack.holdNonTerminal(); top >= 0 {
		defer stack.restoreTerminal(top, terminal)
	}
	return valueOf(mapSeqCalls(env, goSeqSpec(kind), seq, func(c *LVal) *LVal {
		if lerr := env.step(); lerr.IsError() {
			return lerr
		}
		return ValueOrError(f(c)) // a nil value with a nil error is ()
	}))
}

// mapSeq is the body of the map builtin and of LEnv.MapSeq, so the two
// cannot differ.
func mapSeq(env *LEnv, spec seqSpec, f, lis *LVal) *LVal {
	nilReturn := spec.kind == SeqNil
	if !nilReturn && !spec.isSymbol() {
		return env.Errorf("first argument is not a valid type specification: %v", spec.typ())
	}
	f = env.GetFunGlobal(f)
	if f.IsError() {
		return f
	}
	if f.Type != LFun {
		return env.Errorf("second argument is not a function: %s", f.Type)
	}
	if f.IsSpecialFun() {
		return env.Errorf("second argument is not a regular function: %v", f.FunType)
	}
	return mapSeqCalls(env, spec, lis, func(c *LVal) *LVal {
		return env.callValueFunction1(f, c)
	})
}

// mapSeqCalls is the part of map after its check of fn: the check of lis,
// the allocation check, the result's kind, and one call per element, where
// call charges the call's step and makes it.  It is the body of mapSeq and of
// LEnv.MapSeqFunc, so the two cannot differ.
func mapSeqCalls(env *LEnv, spec seqSpec, lis *LVal, call func(c *LVal) *LVal) *LVal {
	nilReturn := spec.kind == SeqNil
	seq, lerr := mapSeqCells(env, lis)
	if lerr != nil {
		return lerr
	}
	if !nilReturn {
		if lerr := env.checkAlloc(lis.Len()); lerr.IsError() {
			return lerr
		}
	}
	var v *LVal
	var cells []*LVal
	if nilReturn {
		v = Nil()
	} else {
		switch spec.kind {
		case SeqVector:
			v = MakeVector(lis.Len())
			cells = seqCells(v)
		case SeqList:
			cells = make([]*LVal, lis.Len())
			v = QExpr(cells)
		default:
			return env.Errorf("type specifier is invalid: %v", spec)
		}
	}
	for i, c := range seq {
		fret := call(c)
		if fret.IsError() {
			return fret
		}
		if !nilReturn {
			cells[i] = fret
		}
	}
	return v
}

func builtinFoldLeft(env *LEnv, args *LVal) *LVal {
	f := args.Cells[0]
	f = env.GetFunGlobal(f)
	if f.IsError() {
		return f
	}
	if f.Type != LFun {
		return env.Errorf("first argument is not a function: %s", f.Type)
	}
	if f.IsSpecialFun() {
		return env.Errorf("first argument is not a regular function: %v", f.FunType)
	}
	acc := args.Cells[1]
	lis := args.Cells[2]
	if !isSeq(lis) {
		return env.Errorf("third argument is not a proper sequence: %s", lis.Type)
	}
	for _, c := range seqCells(lis) {
		// args reversed from foldr function invocation
		fret := env.callValueFunction2(f, acc, c)
		if fret.IsError() {
			return fret
		}
		acc = fret
	}
	return acc
}

func builtinFoldRight(env *LEnv, args *LVal) *LVal {
	f := args.Cells[0]
	f = env.GetFunGlobal(f)
	if f.IsError() {
		return f
	}
	if f.Type != LFun {
		return env.Errorf("first argument is not a function: %s", f.Type)
	}
	if f.IsSpecialFun() {
		return env.Errorf("first argument is not a regular function: %v", f.FunType)
	}
	acc := args.Cells[1]
	lis := args.Cells[2]
	if !isSeq(lis) {
		return env.Errorf("third argument is not a proper sequence: %s", lis.Type)
	}
	cells := seqCells(lis)
	for i := len(cells) - 1; i >= 0; i-- {
		// args reversed from foldl function invocation
		fret := env.callValueFunction2(f, cells[i], acc)
		if fret.IsError() {
			return fret
		}
		acc = fret
	}
	return acc
}

// NOTE: Compose requires concat and unpack in order to work with varargs.
func builtinCompose(env *LEnv, args *LVal) *LVal {
	f, g := args.Cells[0], args.Cells[1]
	f = env.GetFunGlobal(f)
	if f.IsError() {
		return f
	}
	if f.Type != LFun {
		return env.Errorf("first argument is not a function: %s", f.Type)
	}
	if f.IsSpecialFun() {
		return env.Errorf("first argument is not a regular function: %v", f.FunType)
	}
	g = env.GetFunGlobal(g)
	if g.IsError() {
		return g
	}
	if g.Type != LFun {
		return env.Errorf("second argument is not a function: %s", g.Type)
	}
	if g.IsSpecialFun() {
		return env.Errorf("second argument is not a regular function: %v", g.FunType)
	}
	formals := g.Cells[0].Copy()
	gcall := SExpr(make([]*LVal, 0, len(formals.Cells)+1))
	body := Cells{Symbol("lisp:funcall"), f, gcall}.SExpr()
	gcall.Cells = append(gcall.Cells, Symbol("lisp:apply"), g)
	var restSym *LVal
	keywords := false
	for i, argSym := range formals.Cells {
		if argSym.Type != LSymbol {
			// This should not happen.  The list of formals should be checked
			// when the g function was created.
			return env.Errorf("invalid list of formals: %s", formals)
		}
		if argSym.Str == OptArgSymbol {
			continue
		}
		if argSym.Str == KeyArgSymbol {
			keywords = true
			continue
		}
		if argSym.Str == VarArgSymbol {
			if len(formals.Cells) != i+2 {
				// This should not happen.  The list of formals should be checked
				// when the g function was created.
				return env.Errorf("invalid list of formals: %s", formals)
			}
			restSym = formals.Cells[i+1]
			break
		}
		if keywords {
			// The wrapper binds keyword values locally, but g still needs
			// their labels. See docs/lang.md#keyword-arguments.
			gcall.Cells = append(gcall.Cells, Symbol(":"+argSym.Str))
		}
		gcall.Cells = append(gcall.Cells, argSym)
	}
	if restSym != nil {
		gcall.Cells = append(gcall.Cells, restSym)
	} else {
		gcall.Cells = append(gcall.Cells, Nil())
	}
	// The nodes above are synthesized: SExpr/Symbol produce them with no
	// location, which renders as "unknown" in a stack note.  Give them the
	// location of the (compose f g) form that built them, one Location
	// object owned by this function (never env.loc itself -- issue #431).
	//
	// f, g and the formals' own head symbols are the only nodes here compose
	// did not construct; f and g are deliberately absent from the list
	// because a builtin reached through Get carries no location and writing
	// one onto it corrupts a live global binding.  formals is a Copy, so its
	// cells are compose's to locate.
	loc := env.loc.Copy()
	setSynthesizedSource(loc, formals, gcall, gcall.Cells[0], body, body.Cells[0])
	setSynthesizedSource(loc, formals.Cells...)
	setSynthesizedSource(loc, gcall.Cells[2:len(gcall.Cells)-1]...)
	newfun := env.Lambda(formals, []*LVal{body})
	return newfun
}

func builtinUnpack(env *LEnv, args *LVal) *LVal {
	return builtinApply(env, args)
}

func builtinFlip(env *LEnv, args *LVal) *LVal {
	fun := args.Cells[0]
	fun = env.GetFunGlobal(fun)
	if fun.IsError() {
		return fun
	}
	if fun.Type != LFun {
		return env.Errorf("argument is not a function: %s", fun.Type)
	}
	if fun.IsSpecialFun() {
		return env.Errorf("first argument is not a regular function: %v", fun.FunType)
	}
	formals := fun.Cells[0]
	if len(formals.Cells) < 2 {
		return env.Errorf("argument is not a function of two arguments: %s", formals)
	}
	call := Cells{fun, Symbol("y"), Symbol("x")}.SExpr()
	newFormals := Formals("x", "y")
	// Locate the synthesized nodes at the (flip fun) form -- see the same
	// step in builtinCompose.  call.Cells[0] is fun, a value flip was handed,
	// and is deliberately not in the list.
	loc := env.loc.Copy()
	setSynthesizedSource(loc, call, call.Cells[1], call.Cells[2], newFormals)
	setSynthesizedSource(loc, newFormals.Cells...)
	return env.Lambda(newFormals, []*LVal{call})
}

func builtinAssoc(env *LEnv, args *LVal) *LVal {
	return assocCopy(env, args.Cells[0], args.Cells[1], args.Cells[2])
}

// MapAssoc returns what the assoc builtin returns for (assoc m k v): a new
// sorted-map that holds m's entries and k set to v, or the same error from
// the same check.  It does not change m.  A nil m gives a new map with the
// one entry.  It checks the evaluation's context first, as CallBuiltin does,
// and makes assoc's allocation checks.  It charges no step.
//
// Use it where the Lisp called assoc.  MapPut changes m in place, as assoc!
// does.
func (env *LEnv) MapAssoc(m, k, v *LVal) (*LVal, error) {
	if lerr := env.checkContext(); lerr.IsError() {
		return valueOf(lerr)
	}
	return valueOf(assocCopy(env, m, k, v))
}

// assocCopy is the body of the assoc builtin and of LEnv.MapAssoc, so the
// two cannot differ.
func assocCopy(env *LEnv, m, k, v *LVal) *LVal {
	if m.IsNil() {
		m = SortedMap()
	} else if m.Type != LSortMap {
		return env.Errorf("first argument is not a map: %s", m.Type)
	} else {
		if lerr := env.checkAlloc(m.Len()); lerr.IsError() {
			return lerr
		}
		mdata, err := m.copyMapData()
		if err != nil {
			return env.Error(err)
		}
		m = SortedMapFromData(mdata)
	}
	// Copying an embedder map can change its key-identity rules. Check
	// growth against the resulting map, where Set below will insert.
	if lerr := checkMapInsertAlloc(env, m.Map(), k); lerr != nil {
		return lerr
	}
	err := m.Map().Set(k, v)
	if !err.IsNil() {
		return env.Error(env.Render(err))
	}
	return m
}

func builtinAssocMutate(env *LEnv, args *LVal) *LVal {
	return assocMutate(env, args.Cells[0], args.Cells[1], args.Cells[2])
}

// MapPut returns what the assoc! builtin returns for (assoc! m k v): m after
// it sets k to v, or the same error from the same check.  It checks the
// evaluation's context first, as CallBuiltin does.  Then it refuses a nil or
// non-map m, makes assoc!'s allocation check for a new key, and returns the
// map's own error for a key the map refuses.  It charges no step.
//
// Use it where the Lisp called assoc!.  A Go builtin that fills a map it
// just built keeps MapSetLVal, which makes none of these checks.
func (env *LEnv) MapPut(m, k, v *LVal) (*LVal, error) {
	if lerr := env.checkContext(); lerr.IsError() {
		return valueOf(lerr)
	}
	return valueOf(assocMutate(env, m, k, v))
}

// assocMutate is the body of the assoc! builtin and of LEnv.MapPut, so the
// two cannot differ.
func assocMutate(env *LEnv, m, k, v *LVal) *LVal {
	if m.IsNil() {
		return env.Errorf("first argument is nil: %v", m.Type)
	} else if m.Type != LSortMap {
		return env.Errorf("first argument is not a map: %s", m.Type)
	}
	if lerr := checkMapInsertAlloc(env, m.Map(), k); lerr != nil {
		return lerr
	}
	err := m.Map().Set(k, v)
	if !err.IsNil() {
		return env.Error(env.Render(err))
	}
	return m
}

// checkMapInsertAlloc permits replacements, which need no new entry.
// Get also preserves the map's own
// key validation and identity rules, including equivalent string/symbol keys.
//
// The probe reports allocation growth and nothing else. A key Get rejects
// cannot be inserted at all, so its rejection is left to the caller's own
// Set, which refuses the same key and wraps the refusal however that builtin
// wraps it. Returning Get's error from here instead made the rendered message
// depend on how close the map happened to be to MaxAlloc: the very same
// insert reported "lisp:assoc!: <native code>: unhashable type: int" below
// the cap and a bare "unhashable type: int" at it.
func checkMapInsertAlloc(env *LEnv, m *MapData, key *LVal) *LVal {
	if m.Len() < env.Runtime.MaxAllocBytes() {
		return nil
	}
	v, exists := m.Get(key)
	if v.IsError() {
		return nil
	}
	if _, decoded := m.mapBacking.(jsonMap); decoded && key.Type == LInt {
		// A decoded map reads an int key as absent and refuses to store
		// one.  Leave the refusal to Set, as for a key Get rejects.
		return nil
	}
	if !exists {
		if lerr := env.checkAlloc(m.Len() + 1); lerr.IsError() {
			return lerr
		}
	}
	return nil
}

func builtinDissoc(env *LEnv, args *LVal) *LVal {
	return dissocCopy(env, args.Cells[0], args.Cells[1])
}

// MapDissoc returns what the dissoc builtin returns for (dissoc m k): a new
// sorted-map that holds m's entries but k, or the same error from the same
// check.  It does not change m.  A nil m gives a new empty map.  It checks
// the evaluation's context first, as CallBuiltin does, and makes dissoc's
// allocation check.  It charges no step.
//
// Use it where the Lisp called dissoc.  MapDelete changes m in place, as
// dissoc! does.
func (env *LEnv) MapDissoc(m, k *LVal) (*LVal, error) {
	if lerr := env.checkContext(); lerr.IsError() {
		return valueOf(lerr)
	}
	return valueOf(dissocCopy(env, m, k))
}

// dissocCopy is the body of the dissoc builtin and of LEnv.MapDissoc, so the
// two cannot differ.
func dissocCopy(env *LEnv, m, k *LVal) *LVal {
	if m.IsNil() {
		m = SortedMap()
	} else if m.Type != LSortMap {
		return env.Errorf("first argument is not a map: %s", m.Type)
	} else {
		// dissoc copies before deleting, so even its temporary full map
		// must fit the allocation cap (docs/lang.md#allocation-limits).
		if lerr := env.checkAlloc(m.Len()); lerr.IsError() {
			return lerr
		}
		mdata, err := m.copyMapData()
		if err != nil {
			return env.Error(err)
		}
		m = SortedMapFromData(mdata)
	}
	err := m.Map().Del(k)
	if !err.IsNil() {
		return env.Errorf("%s", err)
	}
	return m
}

func builtinDissocMutate(env *LEnv, args *LVal) *LVal {
	return dissocMutate(env, args.Cells[0], args.Cells[1])
}

// MapDelete returns what the dissoc! builtin returns for (dissoc! m k): m
// after it removes k, or the same error from the same check.  It checks the
// evaluation's context first, as CallBuiltin does, then refuses a nil or
// non-map m and returns the map's own error for a key the map refuses.  It
// charges no step.
//
// Use it where the Lisp called dissoc!.  MapDissoc returns a copy, as dissoc
// does.
func (env *LEnv) MapDelete(m, k *LVal) (*LVal, error) {
	if lerr := env.checkContext(); lerr.IsError() {
		return valueOf(lerr)
	}
	return valueOf(dissocMutate(env, m, k))
}

// dissocMutate is the body of the dissoc! builtin and of LEnv.MapDelete, so
// the two cannot differ.
func dissocMutate(env *LEnv, m, k *LVal) *LVal {
	if m.IsNil() {
		return env.Errorf("first argument is nil: %v", m.Type)
	} else if m.Type != LSortMap {
		return env.Errorf("first argument is not a map: %s", m.Type)
	}
	err := m.Map().Del(k)
	if !err.IsNil() {
		return env.Error(env.Render(err))
	}
	return m
}

func builtinGet(env *LEnv, args *LVal) *LVal {
	return builtinValue(mapGet(env, args.Cells[0], args.Cells[1]))
}

// MapLookup returns what the get builtin returns for (get m k): the value,
// () for a missing key or a nil m, or the same error from the same check.
// It checks the evaluation's context first, as CallBuiltin does.  A non-map
// m raises "first argument is not a map: <type>", and a key the map refuses
// returns the map's own error.  A stored error value comes back as the error,
// as the evaluator raises the builtin's result.  It charges no step.
//
// Use it where the Lisp called get.  Lookup makes none of these checks.
func (env *LEnv) MapLookup(m, k *LVal) (*LVal, error) {
	if lerr := env.checkContext(); lerr.IsError() {
		return valueOf(lerr)
	}
	return valueOf(builtinValue(mapGet(env, m, k)))
}

// mapGet is the body of the get builtin and of LEnv.MapLookup, so the two
// cannot differ.
func mapGet(env *LEnv, m, k *LVal) (*LVal, *LVal) {
	if m.IsNil() {
		return Nil(), nil
	}
	if m.Type != LSortMap {
		return nil, env.Errorf("first argument is not a map: %s", m.Type)
	}
	v, ok := m.Map().Get(k)
	if !ok && v.IsError() { // the map refused k
		return nil, v
	}
	return v, nil
}

func builtinKeys(env *LEnv, args *LVal) *LVal {
	return mapKeys(env, args.Cells[0])
}

// MapKeys returns what the keys builtin returns for (keys m): the list of
// m's keys in key order, or the same error from the same check.  It checks the
// evaluation's context first, as CallBuiltin does.  A value that is not a
// sorted-map raises "first argument is not a map: <type>", and a map with more
// entries than the allocation limit raises the allocation error.  It charges
// no step.
//
// Use it where the Lisp called keys.  LVal.MapKeys makes none of these checks.
func (env *LEnv) MapKeys(m *LVal) (*LVal, error) {
	if lerr := env.checkContext(); lerr.IsError() {
		return valueOf(lerr)
	}
	return valueOf(mapKeys(env, m))
}

// mapKeys is the body of the keys builtin and of LEnv.MapKeys, so the two
// cannot differ.
func mapKeys(env *LEnv, m *LVal) *LVal {
	if m.Type != LSortMap {
		return env.Errorf("first argument is not a map: %s", m.Type)
	}
	if lerr := env.checkAlloc(m.Len()); lerr.IsError() {
		return lerr
	}
	return m.Map().Keys()
}

func builtinIsKey(env *LEnv, args *LVal) *LVal {
	ok, lerr := mapHasKey(env, args.Cells[0], args.Cells[1])
	if lerr != nil {
		return lerr
	}
	return Bool(ok)
}

// MapHasKey returns what the key? builtin returns for (key? m k): whether m
// has the key k, or the same error from the same check.  A value that is not
// a sorted-map raises "first argument is not a map: <type>", and a key the
// map refuses returns the map's own error.  The error is the builtin's own
// *ErrorVal, and nil when there is none.  It checks the evaluation's context
// first, as CallBuiltin does.  It charges no step.
func (env *LEnv) MapHasKey(m, k *LVal) (bool, error) {
	if lerr := env.checkContext(); lerr.IsError() {
		return false, (*ErrorVal)(lerr)
	}
	return goError(mapHasKey(env, m, k))
}

// mapHasKey is the body of the key? builtin and of LEnv.MapHasKey, so the
// two cannot differ.
func mapHasKey(env *LEnv, m, k *LVal) (bool, *LVal) {
	if m.Type != LSortMap {
		return false, env.Errorf("first argument is not a map: %s", m.Type)
	}
	v, ok := m.Map().Get(k)
	if v.IsError() {
		v.SetCallStack(env.Runtime.Stack.Copy())
		return false, v
	}
	return ok, nil
}

func builtinSortedMap(env *LEnv, args *LVal) *LVal {
	return sortedMapFromPairs(env, args.Cells)
}

// SortedMapOf returns a new sorted map built from kv, which holds alternating
// keys and values.  It returns what env.CallBuiltin(BuiltinFunc("sorted-map"),
// kv...) returns for every input: the same value, or the same error condition
// and message from the same check.
//
// It checks the evaluation's context first, as CallBuiltin does.  Then it
// refuses an odd number of arguments ("uneven number of arguments: N").  For
// each key that is not yet in the map it checks the allocation cap
// (Runtime.MaxAlloc) before the insert.  A key the map refuses (a float, for
// example) returns the map's own error.  A later duplicate key replaces the
// value and needs no new entry.
//
// It charges no evaluation step, pushes no stack frame and does not write kv.
// The map stores the values in kv themselves, not copies, so a later in-place
// change to one of those values also changes the map's entry.  Use it from a Go builtin in place of lisp.SortedMap and MapSet, which skip
// the allocation and context checks.
func (env *LEnv) SortedMapOf(kv ...*LVal) (*LVal, error) {
	if lerr := env.checkContext(); lerr.IsError() {
		return valueOf(lerr)
	}
	return valueOf(sortedMapFromPairs(env, kv))
}

// sortedMapFromPairs is the body of the sorted-map builtin and of
// LEnv.SortedMapOf, so the two cannot differ.  It reads kv and does not write
// it.
func sortedMapFromPairs(env *LEnv, kv []*LVal) *LVal {
	if len(kv)%2 != 0 {
		return env.Errorf("uneven number of arguments: %d", len(kv))
	}
	m := SortedMap()
	data := m.Map()
	for i := 0; i+1 < len(kv); i += 2 {
		k, v := kv[i], kv[i+1]
		if lerr := checkMapInsertAlloc(env, data, k); lerr != nil {
			return lerr
		}
		err := data.Set(k, v)
		if !err.IsNil() {
			return err
		}
	}
	return m
}

func builtinConcat(env *LEnv, args *LVal) *LVal {
	return concatValues(env, parseSeqSpec(args.Cells[0]), args.Cells[1:])
}

// Concat returns what the concat builtin returns for (concat typespec
// seqs...), where typespec is the type specifier kind stands for: one value
// of that type (SeqList, SeqVector, SeqString or SeqBytes) that holds the
// elements of seqs in order, or the same error from the same check, the
// allocation check included.  SeqNil, which stands for (), returns "first
// argument is not a valid type specification: list" before any other check.
// Any other kind returns "type specifier is not valid: K" before it checks
// seqs (see SeqKind).  It checks the evaluation's context first, as
// CallBuiltin does.  It charges no step.  It neither writes seqs nor keeps
// the slice.
func (env *LEnv) Concat(kind SeqKind, seqs ...*LVal) (*LVal, error) {
	if lerr := env.checkContext(); lerr.IsError() {
		return valueOf(lerr)
	}
	return valueOf(concatValues(env, goSeqSpec(kind), seqs))
}

// concatValues is the body of the concat builtin and of LEnv.Concat, so the
// two cannot differ.
func concatValues(env *LEnv, spec seqSpec, rest []*LVal) *LVal {
	if !spec.isSymbol() {
		return env.Errorf("first argument is not a valid type specification: %v", spec.typ())
	}
	switch spec.kind {
	case SeqVector, SeqList:
		return concatSeq(env, spec, rest)
	case SeqString:
		return concatString(env, rest)
	case SeqBytes:
		return concatBytes(env, rest)
	default:
		return env.Errorf("type specifier is not valid: %v", spec)
	}
}

// concatString is concat's 'string arm.
func concatString(env *LEnv, rest []*LVal) *LVal {
	size := 0
	for _, v := range rest {
		n := v.Len()
		if n < 0 {
			// A type with no length cannot be a byte-sequence.
			return env.Errorf("argument is not sequence of bytes: %v", v.Type)
		}
		size += n
	}
	if lerr := env.checkAlloc(size); lerr.IsError() {
		return lerr
	}
	// A strings.Builder grown to the exact size hands its storage to the
	// result string.  bytes.Buffer.String copied the whole result a second
	// time, which was a third of the builtin's time on a 4 KiB result.  The
	// builder copies each input as it writes, so a mutable bytes argument
	// changed later does not reach the result.
	var buf strings.Builder
	buf.Grow(size)
	for _, v := range rest {
		switch v.Type {
		case LBytes:
			buf.Write(v.Bytes())
		case LString:
			buf.WriteString(v.Str)
		default:
			err := appendBytes(env, v, func(x byte) {
				buf.WriteByte(x)
			})
			if err != nil {
				return env.Error(err)
			}
		}
	}
	return String(buf.String())
}

// concatBytes is concat's 'bytes arm.
func concatBytes(env *LEnv, rest []*LVal) *LVal {
	size := 0
	for _, v := range rest {
		n := v.Len()
		if n < 0 {
			// A type with no length cannot be a byte-sequence.
			return env.Errorf("argument is not sequence of bytes: %v", v.Type)
		}
		size += n
	}
	if lerr := env.checkAlloc(size); lerr.IsError() {
		return lerr
	}
	buf := make([]byte, 0, size)
	for _, v := range rest {
		switch v.Type {
		case LBytes:
			buf = append(buf, v.Bytes()...)
		case LString:
			buf = append(buf, v.Str...)
		default:
			err := appendBytes(env, v, func(x byte) {
				buf = append(buf, x)
			})
			if err != nil {
				return env.Error(err)
			}
		}
	}
	return Bytes(buf)
}

func appendBytes(_ *LEnv, seq *LVal, fn func(x byte)) error {
	if !isSeq(seq) {
		return fmt.Errorf("argument is not a sequence of bytes: %v", seq.Type)
	}
	cells := seqCells(seq)
	// Check all cells before appending any bytes.
	for _, v := range cells {
		if v.Type != LInt {
			return fmt.Errorf("value not a byte: %v", v.Type)
		}
		if v.Int < 0 || v.Int > 0xFF {
			return fmt.Errorf("value overflows byte: %v", v)
		}
	}
	for _, v := range cells {
		fn(byte(v.Int)) //nolint:gosec // G115: the loop above rejected every cell outside 0..0xFF
	}
	return nil
}

// concatSeq is concat's 'list and 'vector arm.
func concatSeq(env *LEnv, spec seqSpec, rest []*LVal) *LVal {
	size := 0
	for _, v := range rest {
		if !isSeq(v) {
			return env.Errorf("argument is not a proper sequence: %v", v.Type)
		}
		size += v.Len()
	}
	if env != nil {
		if lerr := env.checkAlloc(size); lerr.IsError() {
			return lerr
		}
	}
	if size == 0 {
		switch spec.kind {
		case SeqVector:
			return MakeVector(0)
		case SeqList:
			return Nil()
		default:
			// The check below refuses every other kind.
		}
	}
	if spec.kind != SeqVector && spec.kind != SeqList {
		return env.Errorf("type specifier is not valid: %v", spec)
	}
	// The result's storage is filled BEFORE it is wrapped in an LVal, rather
	// than allocating the container first and writing through it.  Both orders
	// cost one allocation, but this one never observes the container in a
	// half-built state -- the previous order left the cells holding the slice's
	// zero value, a Go nil *LVal, until the appends below overwrote them, and a
	// Go nil is not a value the interpreter can hold (issue #367).  It also
	// avoids paying for Array's nil-initialization of storage this function is
	// about to overwrite in full (measured: ~8% of BenchmarkAliasConcatCopy).
	//
	// Capacity is exactly size, so the appends cannot outgrow the slice and the
	// result is clamped in the sense clampCap means: appending to the returned
	// value allocates rather than writing into a neighbour (issue #373).
	cells := make([]*LVal, 0, size)
	for _, v := range rest {
		cells = append(cells, seqCells(v)...)
	}
	if spec.kind == SeqVector {
		// len(cells) is exactly size -- the appends above copy every element
		// of every input and the slice was made with that capacity -- so the
		// dims Vector derives are the dims this site used to spell out, and
		// deriving them costs no copy (issue #544's dims == nil path).
		// Spelling them out carried an implicit dims-vs-cells consistency
		// check that deriving drops; that divergence is unconstructible
		// in-tree, because every cardinality writer updates the dims header
		// and the backing cells together.
		return Vector(cells)
	}
	return QExpr(cells)
}

func builtinSortStable(env *LEnv, args *LVal) *LVal {
	less, list, optArgs := args.Cells[0], args.Cells[1], args.Cells[2:]
	var keyFun *LVal
	less = env.GetFunGlobal(less)
	if less.IsError() {
		return less
	}
	if less.Type != LFun {
		return env.Errorf("first argument is not a function: %v", less.Type)
	}
	if less.IsSpecialFun() {
		return env.Errorf("first argument is not a regular function: %v", less.FunType)
	}
	if !isSeq(list) {
		return env.Errorf("second argument is not a proper list: %v", list.Type)
	}
	if len(optArgs) > 1 {
		return env.Errorf("too many optional arguments provided")
	}
	if len(optArgs) > 0 {
		keyFun = optArgs[0]
		keyFun = env.GetFunGlobal(keyFun)
		if keyFun.IsError() {
			return keyFun
		}
		if keyFun.Type != LFun {
			return env.Errorf("third argument is not a function: %v", keyFun.Type)
		}
		if keyFun.IsSpecialFun() {
			return env.Errorf("third argument is not a regular function: %v", keyFun.FunType)
		}
	}
	if list.sealed {
		// list is (or shares storage with) a parsed program literal —
		// (stable-sort < '(3 1 2)) — and sorting it in place would rewrite
		// the program for every environment sharing the parse (the
		// substrate#378 class; see lisp/seal.go).  Raise the catchable
		// modify-literal-error condition instead of the silent
		// copy-on-write this site used to perform: a census over this
		// repository and the production phylum corpus found zero
		// non-test programs reaching this path (issue #378), and a silent
		// copy masks code that believed it owned the value.  The remedy is
		// (stable-sort < (copy lit)).
		if len(seqCells(list)) > 0 {
			return errModifyLiteral(env)
		}
		// The empty carve-out (see CondModifyLiteral): cdr, rest, keys and
		// friends return the shared sealed empty list, so erroring here
		// would make (stable-sort < (rest xs)) fail only for short xs.
		// There are no cells to sort and no storage to protect; return a
		// fresh, mutable header so the caller never holds sealed storage
		// as a sort result (in particular, never the Nil() singleton).
		cp := &LVal{}
		*cp = *list
		cp.sealed = false
		cp.Cells = nil
		list = cp
	}
	cells := seqCells(list)
	sortCells := &lvalByFun{
		env:   env,
		fun:   less,
		cells: cells,
	}
	// With fewer than two cells nothing is compared, so key-fun does not
	// run, as before #980.
	if keyFun != nil && len(cells) > 1 {
		keys, err := sortKeys(env, keyFun, cells)
		if err != nil {
			return err
		}
		sortCells.keys = keys
	}
	sort.Stable(sortCells)
	if sortCells.err != nil {
		return sortCells.err
	}
	return list
}

// sortKeys calls keyFun once on each cell, in order, and returns the keys.
// Keying inside Less ran key-fun twice per comparison, about 2*n*log(n)
// calls in all (luthersystems/elps#980).  On an error it returns the error
// before the sort moves any element.
func sortKeys(env *LEnv, keyFun *LVal, cells []*LVal) ([]*LVal, *LVal) {
	if lerr := env.checkAlloc(len(cells)); lerr.IsError() {
		return nil, lerr
	}
	keys := make([]*LVal, len(cells))
	for i, c := range cells {
		k := env.callValueFunction1(keyFun, c)
		if k.IsError() {
			return nil, k
		}
		keys[i] = k
	}
	return keys, nil
}

type lvalByFun struct {
	env *LEnv
	fun *LVal
	err *LVal
	// keys holds key-fun's result for each cell, in step with cells, or
	// nil when there is no key-fun.
	keys  []*LVal
	cells []*LVal
}

func (s *lvalByFun) Len() int {
	return len(s.cells)
}

func (s *lvalByFun) Swap(i, j int) {
	if s.err != nil {
		return
	}
	s.cells[i], s.cells[j] = s.cells[j], s.cells[i]
	if s.keys != nil {
		s.keys[i], s.keys[j] = s.keys[j], s.keys[i]
	}
}

func (s *lvalByFun) Less(i, j int) bool {
	if s.err != nil {
		return false
	}
	a, b := s.cells[i], s.cells[j]
	// The predicate and the key function receive the list's own elements,
	// as map, foldl, select and every other higher-order builtin hand
	// theirs over.  This site used to Copy a and b on every comparison
	// (since the initial import, with no contract behind it), which became
	// a deep walk of each element once Copy rebuilt map values (#604).  The
	// copy was never a complete isolation either: it gave the predicate a
	// private list or map structure, but map values and bytes were shared,
	// so a predicate writing through a map-valued element reached the
	// source.  A predicate or key function that mutates or retains its
	// argument now sees the element itself -- and a write to an element
	// that is a sealed program literal raises modify-literal-error where
	// the copy used to absorb it silently (the #378 policy);
	// TestSortComparatorArgumentsAreTheElements pins both. Pass those
	// elements as values: evaluating an S-expression here would execute
	// list data or resolve symbol data before the callback received it.
	if s.keys != nil {
		a, b = s.keys[i], s.keys[j]
	}
	ok := s.env.callValueFunction2(s.fun, a, b)
	if ok.IsError() {
		s.err = ok
		return false
	}
	return True(ok)
}

func builtinInsertIndex(env *LEnv, args *LVal) *LVal {
	typespec, list, index, item := args.Cells[0], args.Cells[1], args.Cells[2], args.Cells[3]
	if typespec.Type != LSymbol {
		return env.Errorf("first argument is not a valid type specifier: %v", typespec.Type)
	}
	if !isSeq(list) {
		return env.Errorf("second argument is not a proper sequence: %v", list.Type)
	}
	if index.Type != LInt {
		return env.Errorf("third argument is not an integer: %v", index.Type)
	}
	if index.Int < 0 || index.Int > list.Len() {
		return env.Errorf("index out of bounds")
	}
	if lerr := env.checkAlloc(list.Len() + 1); lerr.IsError() {
		return lerr
	}
	var v *LVal
	var cells []*LVal
	switch typespec.Str {
	case "vector":
		v = MakeVector(1 + list.Len())
		cells = seqCells(v)
	case "list":
		cells = make([]*LVal, 1+list.Len())
		v = QExpr(cells)
	default:
		return env.Errorf("type specifier is invalid: %v", typespec)
	}
	inCells := seqCells(list)
	copy(cells[:index.Int], inCells[:index.Int])
	copy(cells[index.Int+1:], inCells[index.Int:])
	cells[index.Int] = item
	return v
}

func builtinInsertSorted(env *LEnv, args *LVal) *LVal {
	typespec, list, p, item, optArgs := args.Cells[0], args.Cells[1], args.Cells[2], args.Cells[3], args.Cells[4:]
	var keyFun *LVal
	if typespec.Type != LSymbol {
		return env.Errorf("first argument is not a valid type specifier: %v", typespec.Type)
	}
	if typespec.Str != "list" && typespec.Str != "vector" {
		return env.Errorf("type specifier is invalid: %v", typespec)
	}
	if !isSeq(list) {
		return env.Errorf("second argument is not a proper sequence: %v", list.Type)
	}
	if p.Type != LFun {
		return env.Errorf("third argument is not a function: %v", p.Type)
	}
	if p.IsSpecialFun() {
		return env.Errorf("third argument is not a regular function: %v", p.FunType)
	}
	if len(optArgs) > 1 {
		return env.Errorf("too many optional arguments provided")
	}
	if len(optArgs) > 0 {
		keyFun = optArgs[0]
		keyFun = env.GetFunGlobal(keyFun)
		if keyFun.IsError() {
			return keyFun
		}
		if keyFun.Type != LFun {
			return env.Errorf("last argument is not a function: %v", keyFun.Type)
		}
		if keyFun.IsSpecialFun() {
			return env.Errorf("last argument is not a regular function: %v", keyFun.FunType)
		}
	}
	if lerr := env.checkAlloc(list.Len() + 1); lerr.IsError() {
		return lerr
	}
	sortErr := Nil()
	inCells := seqCells(list)
	i := sort.Search(len(inCells), func(i int) bool {
		// Errors terminate the call (docs/lang.md#errors), including a
		// recovered host panic. Never replace it or evaluate another probe.
		if !sortErr.IsNil() {
			return false
		}
		// item and the probed element are passed by reference, exactly as
		// lvalByFun.Less passes the elements it compares (see the comment
		// there); this probe used to Copy both on every step of the search.
		a, b := item, inCells[i]
		if keyFun != nil {
			a = env.callValueCallback(keyFun, Cells{a}.List())
			if a.IsError() {
				sortErr = a
				return false
			}
			b = env.callValueCallback(keyFun, Cells{b}.List())
			if b.IsError() {
				sortErr = b
				return false
			}
		}
		ok := env.callValueCallback(p, Cells{a, b}.List())
		if ok.IsError() {
			sortErr = ok
			return false
		}
		return True(ok)
	})
	if !sortErr.IsNil() {
		return sortErr
	}
	var v *LVal
	var cells []*LVal
	// Size the result from inCells, the snapshot the search read and the
	// copies below draw from -- never from list, which the callbacks have
	// had every opportunity to grow (a comparator or key function is free
	// to append! to the very sequence being inserted into).  Sizing from
	// the live sequence leaves the trailing slots with nothing copied into
	// them: Go-nil cells for a list, which panic the interpreter on first
	// use, and placeholder () cells for a vector, whose dimensions then
	// disagree with the elements it holds.
	switch typespec.Str {
	case "vector":
		v = MakeVector(1 + len(inCells))
		cells = seqCells(v)
	case "list":
		cells = make([]*LVal, 1+len(inCells))
		v = QExpr(cells)
	default:
		return env.Errorf("type specifier is invalid: %v", typespec)
	}
	copy(cells[:i], inCells[:i])
	copy(cells[i+1:], inCells[i:])
	cells[i] = item
	return v
}

func builtinSearchSorted(env *LEnv, args *LVal) *LVal {
	n, p := args.Cells[0], args.Cells[1]
	if n.Type != LInt {
		return env.Errorf("first argument is not an integer: %v", n.Type)
	}
	p = env.GetFunGlobal(p)
	if p.IsError() {
		return p
	}
	if p.Type != LFun {
		return env.Errorf("second argument is not a function: %v", p.Type)
	}
	if p.IsSpecialFun() {
		return env.Errorf("second argument is not a regular function: %v", p.FunType)
	}
	sortErr := Nil()
	i := sort.Search(n.Int, func(i int) bool {
		// sort.Search cannot return an error itself; finish its Go probes
		// without further ELPS evaluation once the first probe has failed.
		if !sortErr.IsNil() {
			return false
		}
		// The index is handed over as a value, as every other higher-order
		// builtin hands its callback arguments over; evaluating an
		// S-expression here would call the predicate through a path that
		// charges no step of its own for a native callback.
		ok := env.callValueCallback(p, Cells{SharedInt(i)}.List())
		if ok.IsError() {
			sortErr = ok
			return false
		}
		return True(ok)
	})
	if !sortErr.IsNil() {
		return sortErr
	}
	return SharedInt(i)
}

// filterStartCapacity is where select and reject start their 'vector result.
// How much of the input a predicate keeps is not knowable before it runs, and
// presizing to the whole input made the cost of filtering proportional to what
// was REJECTED: a 100k-element vector filtered down to nothing still allocated
// the 100k-pointer backing. A small start plus append's growth pays the copies
// of a growing slice for a result that does grow large -- on that same 100k
// input, keeping everything costs about 4.5MB of result backing where the exact
// presize cost 800KB -- and nothing at all for one that stays small.  That is
// the direction worth paying for: filtering is asked for when much of the input
// is expected to go, and a caller who keeps everything already knows the size.
// The constant is above the width of the inputs the vector allocation fixtures
// measure, so those results are presized exactly as before.
const filterStartCapacity = 16

// filterResultCapacity picks that starting capacity for a filtered result. It
// never exceeds the input, so an empty or tiny input allocates nothing spare,
// and never exceeds the allocation budget, which the per-element check below
// enforces on every append in any case.
func filterResultCapacity(env *LEnv, list *LVal) int {
	return min(list.Len(), env.Runtime.MaxAllocBytes(), filterStartCapacity)
}

func builtinSelect(env *LEnv, args *LVal) *LVal {
	typespec, pred, list := args.Cells[0], args.Cells[1], args.Cells[2]
	if typespec.Type != LSymbol {
		return env.Errorf("first argument is not a valid type specifier: %v", typespec.Type)
	}
	pred = env.GetFunGlobal(pred)
	if pred.IsError() {
		return pred
	}
	if pred.Type != LFun {
		return env.Errorf("second argument is not a function: %v", pred.Type)
	}
	if pred.IsSpecialFun() {
		return env.Errorf("second argument is not a regular function")
	}
	if !isSeq(list) {
		return env.Errorf("third argument is not a proper sequence: %v", list.Type)
	}
	var v *LVal
	var cells []*LVal
	switch typespec.Str {
	case "vector":
		// MakeVector gives this result its own dimensions and backing.
		// Vector over a zero-length slice would lose its spare capacity
		// when Array constructs the backing (TestArrayDoesNotAliasCallerDims),
		// so start small and let append grow it.
		capacity := filterResultCapacity(env, list)
		v = MakeVector(capacity)
		cells = seqCells(v)
		cells = cells[:0]
	case "list":
		v = QExpr(nil)
	default:
		return env.Errorf("type specifier is invalid: %v", typespec)
	}
	for _, v := range seqCells(list) {
		ok := env.callValueFunction1(pred, v)
		if ok.IsError() {
			return ok
		}
		if True(ok) {
			if lerr := env.checkAlloc(len(cells) + 1); lerr.IsError() {
				return lerr
			}
			cells = append(cells, v)
		}
	}
	switch typespec.Str {
	case "list":
		v.Cells = cells
	case "vector":
		setArrayDim(v.Cells[0], 0, len(cells))
		// Go's append chose the capacity past the start; a new vector's
		// capacity is its length (see Array).
		v.Cells[1].Cells = cells[:len(cells):len(cells)]
	}
	return v
}

func builtinReject(env *LEnv, args *LVal) *LVal {
	typespec, pred, list := args.Cells[0], args.Cells[1], args.Cells[2]
	if typespec.Type != LSymbol {
		return env.Errorf("first argument is not a valid type specifier: %v", typespec.Type)
	}
	pred = env.GetFunGlobal(pred)
	if pred.IsError() {
		return pred
	}
	if pred.Type != LFun {
		return env.Errorf("second argument is not a function: %v", pred.Type)
	}
	if pred.IsSpecialFun() {
		return env.Errorf("second argument is not a regular function")
	}
	if !isSeq(list) {
		return env.Errorf("third argument is not a proper sequence: %v", list.Type)
	}
	var v *LVal
	var cells []*LVal
	switch typespec.Str {
	case "vector":
		// Array-derived dims, for the reason spelled out in builtinSelect:
		// the resize below writes this array's cardinality in place.
		capacity := filterResultCapacity(env, list)
		v = MakeVector(capacity)
		cells = seqCells(v)
		cells = cells[:0]
	case "list":
		v = QExpr(nil)
	default:
		return env.Errorf("type specifier is invalid: %v", typespec)
	}
	for _, v := range seqCells(list) {
		ok := env.callValueFunction1(pred, v)
		if ok.IsError() {
			return ok
		}
		if !True(ok) {
			if lerr := env.checkAlloc(len(cells) + 1); lerr.IsError() {
				return lerr
			}
			cells = append(cells, v)
		}
	}
	switch typespec.Str {
	case "list":
		v.Cells = cells
	case "vector":
		setArrayDim(v.Cells[0], 0, len(cells))
		// Go's append chose the capacity past the start; a new vector's
		// capacity is its length (see Array).
		v.Cells[1].Cells = cells[:len(cells):len(cells)]
	}
	return v
}

func builtinZip(env *LEnv, args *LVal) *LVal {
	return zipSeqs(env, parseSeqSpec(args.Cells[0]), args.Cells[1], args.Cells[2:])
}

// Zip returns what the zip builtin returns for (zip typespec list lists...),
// where typespec is the type specifier kind (SeqList or SeqVector) stands
// for: a list or a vector of sequences of that type, where the i-th holds the
// i-th element of each input, cut to the shortest input; or the same error
// from the same check, the allocation check included.  SeqNil, which stands
// for (), returns "first argument is not a valid type specifier: list"
// before any other check.  Any other kind returns "type specifier is
// invalid: K" after the checks of the lists and the allocation check (see
// SeqKind).  It checks the evaluation's context first, as CallBuiltin does.
// It charges no step.  It neither writes lists nor keeps the slice.
func (env *LEnv) Zip(kind SeqKind, list *LVal, lists ...*LVal) (*LVal, error) {
	if lerr := env.checkContext(); lerr.IsError() {
		return valueOf(lerr)
	}
	return valueOf(zipSeqs(env, goSeqSpec(kind), list, lists))
}

// zipSeqs is the body of the zip builtin and of LEnv.Zip, so the two cannot
// differ.  The inputs are first and then rest, so neither caller builds a
// slice of them.
func zipSeqs(env *LEnv, spec seqSpec, first *LVal, rest []*LVal) *LVal {
	if !spec.isSymbol() {
		return env.Errorf("first argument is not a valid type specifier: %v", spec.typ())
	}
	if !isSeq(first) {
		return env.Errorf("argument is not a proper list: %v", first.Type)
	}
	n := first.Len()
	for _, list := range rest {
		if !isSeq(list) {
			return env.Errorf("argument is not a proper list: %v", list.Type)
		}
		m := list.Len()
		if m < n {
			n = m
		}
	}
	width := 1 + len(rest)
	if lerr := env.checkAlloc(n * width); lerr.IsError() {
		return lerr
	}
	var v *LVal
	var cells []*LVal
	switch spec.kind {
	case SeqVector:
		v = MakeVector(n)
		cells = seqCells(v)
	case SeqList:
		cells = make([]*LVal, n)
		v = QExpr(cells)
	default:
		return env.Errorf("type specifier is invalid: %v", spec)
	}
	for i := range cells {
		var elem *LVal
		var elemCells []*LVal
		switch spec.kind {
		case SeqVector:
			elem = MakeVector(width)
			elemCells = seqCells(elem)
		case SeqList:
			elemCells = make([]*LVal, width)
			elem = QExpr(elemCells)
		default:
			return env.Errorf("type specifier is invalid: %v", spec)
		}
		elemCells[0] = seqCells(first)[i]
		for j, list := range rest {
			elemCells[j+1] = seqCells(list)[i]
		}
		cells[i] = elem
	}
	return v
}

// maxSequencePresize bounds the capacity make-sequence reserves up front,
// on top of the runtime's own allocation limit.
//
// The capacity is only ever a hint: the loop appends into it and grows past
// it exactly as it did before any of it was sized.  Past roughly a million
// elements the growth it saves has amortised to nothing -- append doubles,
// so a list of any size beyond this reaches its length in a handful of
// regrows -- which is why bounding here costs nothing measurable.
//
// What it buys is that the number handed to make is always derived from a
// real element count and never from MaxAlloc, which an embedder sets and
// which has no obligation to be a number of elements that can exist.  With
// the limit raised (WithMaxAlloc(1<<50), say) an unbounded clamp asked for a
// capacity beyond what any slice can address, and make rejected it: a huge
// forward range then failed as "internal-panic: makeslice: cap out of range"
// where it used to grow until it ran out of memory.  Different behaviour,
// and avoidable.
const maxSequencePresize = 1 << 20

// makeSequenceCap returns the capacity to reserve for the integer sequence
// [start, stop) by step, or 0 to reserve nothing.
//
// Only a forward range is sized.  The length is (stop-start) rounded up to a
// multiple of step, and that subtraction wraps NEGATIVE -- the signal an
// overflow is skipped on -- only when stop really is the larger of the two.
// Run backwards it wraps POSITIVE: (make-sequence 1 MinInt64) has a
// difference of MaxInt64, so sizing without checking the direction first
// would reserve for a sequence that has no elements at all.  Checking
// start < stop leaves the backwards and equal-endpoint shapes at 0, and
// makes any genuine overflow wrap negative and be skipped.
//
// The result is clamped to the runtime's allocation limit, because a
// sequence longer than that fails in the loop at the same element it always
// did, and to maxSequencePresize, because the limit is not a number of
// elements anyone promised can be allocated.
func makeSequenceCap(start, stop, step, limit int) int {
	if start >= stop {
		return 0
	}
	d := stop - start
	if d <= 0 {
		// The true difference is positive, so this is an overflow.
		return 0
	}
	n := (d-1)/step + 1
	if n > limit {
		n = limit
	}
	if n > maxSequencePresize {
		n = maxSequencePresize
	}
	return n
}

// maxSequenceWalk bounds the elements sequenceExceeds counts one by one.  An
// embedder can set an allocation limit of any size, and the count makes no
// check for a cancelled context.
const maxSequenceWalk = 1 << 26

// sequenceExceeds reports whether the range certainly has more than limit
// elements.  The loop of make-sequence checks the limit at each element, so
// it built a full limit's worth, about a gigabyte by default, before it
// refused a huge range (luthersystems/elps#1083).  False means "not known",
// and leaves the answer to the loop.
func sequenceExceeds(start, stop, step *LVal, limit int) bool {
	if limit == math.MaxInt {
		// The caller reports limit+1 elements, which would overflow, and no
		// list is longer than the largest int.
		return false
	}
	if start.Type == LInt && step.Type == LInt {
		if stop.Type == LInt {
			if start.Int >= stop.Int {
				return false
			}
			// The difference of two ints always fits a uint.
			span := uint(stop.Int) - uint(start.Int)
			return (span-1)/uint(step.Int) >= uint(limit)
		}
		// The element at index limit, if the ints reach it.  Past the
		// largest int the loop goes on in floats, where a step can be lost.
		if step.Int > (math.MaxInt-max(start.Int, 0))/limit {
			return false
		}
		return float64(start.Int+limit*step.Int) < stop.Float
	}
	x, end, by := toFloat(start), toFloat(stop), toFloat(step)
	if estimate := (end - x) / by; !(estimate > float64(limit)) || limit > maxSequenceWalk {
		return false
	}
	// A float step can stop making progress, which is a different error, so
	// count the elements without storing them.
	for range limit {
		next := x + by
		if !(x < next) || !(next < end) {
			return false
		}
		x = next
	}
	return true
}

func builtinMakeSequence(env *LEnv, args *LVal) *LVal {
	start, stop := args.Cells[0], args.Cells[1]
	if !start.IsNumeric() {
		return env.Errorf("first argument is not numeric: %v", start.Type)
	}
	if !stop.IsNumeric() {
		return env.Errorf("second argument is not numeric: %v", stop.Type)
	}
	var step *LVal
	if len(args.Cells) == 2 {
		if start.Type == LInt {
			step = SharedInt(1)
		} else {
			step = Float(1.0)
		}
	} else {
		if len(args.Cells) > 3 {
			return env.Errorf("too many arguments provided")
		}
		step = args.Cells[2]
		if !step.IsNumeric() {
			return env.Errorf("third argument is not numeric: %v", step.Type)
		}
		if !lessNumeric(Float(0), step) {
			return env.Errorf("third argument is not positive")
		}
	}
	if limit := env.Runtime.MaxAllocBytes(); sequenceExceeds(start, stop, step, limit) {
		return env.checkAlloc(limit + 1)
	}
	list := QExpr(nil)
	if start.Type == LInt && stop.Type == LInt && step.Type == LInt {
		if n := makeSequenceCap(start.Int, stop.Int, step.Int, env.Runtime.MaxAllocBytes()); n > 0 {
			list.Cells = make([]*LVal, 0, n)
		}
	}
	for x := start; lessNumeric(x, stop); {
		if lerr := env.checkAlloc(len(list.Cells) + 1); lerr.IsError() {
			return lerr
		}
		list.Cells = append(list.Cells, x.Copy())
		var next *LVal
		if bothInt(x, step) && x.Int > int(^uint(0)>>1)-step.Int {
			// The positive increment passes every possible integer stop.
			// Wrapping here would restart the range below its original start.
			if stop.Type == LInt {
				break
			}
			// A floating stop can lie beyond the integer domain. Promote
			// before adding, retaining the earlier integer-valued elements.
			next = Float(toFloat(x) + toFloat(step))
		} else {
			next = addNumeric(x, step)
		}
		if next.Type == LFloat && math.IsNaN(next.Float) {
			return env.Errorf("step does not advance sequence")
		}
		// Reaching the exclusive stop completes the range, including an
		// infinite successor. Otherwise the increment must make progress:
		// a small float step can round straight back to the current value.
		if !lessNumeric(next, stop) {
			break
		}
		if !lessNumeric(x, next) {
			return env.Errorf("step does not advance sequence")
		}
		x = next
	}
	return list
}

func builtinReverse(env *LEnv, args *LVal) *LVal {
	typespec, list := args.Cells[0], args.Cells[1]
	if typespec.Type != LSymbol {
		return env.Errorf("first argument is not a valid type specifier: %v", typespec.Type)
	}
	if !isSeq(list) {
		return env.Errorf("second argument is not a proper sequence: %v", list.Type)
	}
	if lerr := env.checkAlloc(list.Len()); lerr.IsError() {
		return lerr
	}
	var v *LVal
	var cells []*LVal
	switch typespec.Str {
	case "vector":
		v = MakeVector(list.Len())
		cells = seqCells(v)
	case "list":
		cells = make([]*LVal, list.Len())
		v = QExpr(cells)
	default:
		return env.Errorf("type specifier is invalid: %v", typespec)
	}
	for i, v := range seqCells(list) {
		cells[len(cells)-1-i] = v
	}
	return v
}

func builtinSlice(env *LEnv, args *LVal) *LVal {
	return env.sliceSeq(parseSeqSpec(args.Cells[0]), args.Cells[1], args.Cells[2], args.Cells[3])
}

// Slice returns what the slice builtin returns for (slice typespec seq start
// end), where typespec is the type specifier kind stands for: the elements of
// seq from index start up to end, as that type (SeqList, SeqVector,
// SeqString or SeqBytes), or the same error from the same check, the
// allocation check included.  SeqNil, which stands for (), returns "first
// argument is not a valid type specifier: list" before any other check.  Any
// other kind returns "type specifier is not valid: K" after the checks of
// seq, start and end (see SeqKind).  For a list, a vector or bytes the
// result shares elements with seq, as the builtin's does.  It checks the
// evaluation's context first, as CallBuiltin does.  It charges no step.
func (env *LEnv) Slice(kind SeqKind, seq, start, end *LVal) (*LVal, error) {
	if lerr := env.checkContext(); lerr.IsError() {
		return valueOf(lerr)
	}
	return valueOf(env.sliceSeq(goSeqSpec(kind), seq, start, end))
}

// sliceSeq is the body of the slice builtin and of LEnv.Slice, so the two
// cannot differ.
func (env *LEnv) sliceSeq(spec seqSpec, list, start, end *LVal) *LVal {
	if !spec.isSymbol() {
		return env.Errorf("first argument is not a valid type specifier: %v", spec.typ())
	}
	if !isSeq(list) && list.Type != LString && list.Type != LBytes {
		return env.Errorf("second argument is not a proper sequence: %v", list.Type)
	}
	if start.Type != LInt {
		return env.Errorf("third argument is not an integer: %v", start.Type)
	}
	if end.Type != LInt {
		return env.Errorf("fourth argument is not an integer: %v", end.Type)
	}
	n := list.Len()
	i := start.Int
	j := end.Int
	if i < 0 {
		return env.Errorf("index out of range")
	}
	if i > n {
		return env.Errorf("index out of range")
	}
	if j < 0 {
		return env.Errorf("index out of range")
	}
	if j > n {
		return env.Errorf("index out of range")
	}
	if i > j {
		return env.Errorf("end before start")
	}
	// Same-storage views need no new element backing. Conversions between
	// bytes/strings and sequences do; bound their window before allocation.
	allocates := false
	switch spec.kind {
	case SeqString:
		allocates = list.Type != LString
	case SeqBytes:
		allocates = list.Type != LBytes
	case SeqList, SeqVector:
		allocates = list.Type == LString || list.Type == LBytes
	default:
		// An invalid kind allocates nothing.  The conversion below refuses it.
	}
	if allocates {
		if lerr := env.checkAlloc(j - i); lerr.IsError() {
			return lerr
		}
	}

	// Create an intermediate sliced list with a similar type.
	//
	// The bytes and sequence reslices are THREE-index (issue #373).  A
	// two-index `cells[i:j]` keeps the source's capacity, so a later append
	// to the returned view had spare room and grew into it -- writing through
	// the view into source elements at index >= j, which the caller never
	// named and cannot see in the value they were handed:
	//
	//	(set 'v (vector 10 20 30 40))
	//	(append! (slice 'vector v 0 2) 999)
	//	v  ; => (vector 10 20 999 40) before the fix
	//
	// Clamping the capacity to the view's length forces that append to
	// reallocate instead.  The view still SHARES the elements in [i,j) with
	// the source -- slice returns a view, not a copy, and an in-place
	// mutation such as stable-sort is still visible through the source.  Use
	// (concat 'vector (slice ...)) when a snapshot is wanted.
	//
	// The string case needs no clamp: Go strings are immutable, so a string
	// view cannot be written through at all.
	switch list.Type {
	case LString:
		list = String(list.Str[i:j])
	case LBytes:
		list = Bytes(clampCapBytes(list.Bytes()[i:j]))
	default: // isSeq(list)
		sealed := list.sealed
		list = QExpr(clampCap(seqCells(list)[i:j]))
		// The clamp stops an append growing past the view (issue #373); the
		// view still shares the original backing WITHIN its own bounds, so a
		// sealed input's constraint travels with the intermediate value
		// (lisp/seal.go) and the 'vector arm below copies on it.
		list.sealed = sealed
	}

	// Convert the intermediate sliced value into the desired type
	switch spec.kind {
	case SeqString:
		switch list.Type {
		case LString:
			return list
		case LBytes:
			return String(string(list.Bytes()))
		default: // LSExpr
			// One byte per cell, so the slice is sized once.  An empty
			// window stays nil: libjson encodes a nil []byte as JSON null
			// and an empty non-nil one as "", a v1.13.0 compatibility
			// contract (encodeBytes in lisp/lisplib/libjson/encode.go), so
			// make([]byte, 0, 0) would change what the value serializes to.
			var b []byte
			if n := len(list.Cells); n > 0 {
				b = make([]byte, 0, n)
			}
			err := appendBytes(env, list, func(x byte) {
				b = append(b, x)
			})
			if err != nil {
				return env.Error(err)
			}
			return String(string(b))
		}
	case SeqBytes:
		switch list.Type {
		case LString:
			return Bytes([]byte(list.Str))
		case LBytes:
			return list
		default: // LSExpr
			// One byte per cell, so the slice is sized once.  An empty
			// window stays nil: libjson encodes a nil []byte as JSON null
			// and an empty non-nil one as "", a v1.13.0 compatibility
			// contract (encodeBytes in lisp/lisplib/libjson/encode.go), so
			// make([]byte, 0, 0) would change what the value serializes to.
			var b []byte
			if n := len(list.Cells); n > 0 {
				b = make([]byte, 0, n)
			}
			err := appendBytes(env, list, func(x byte) {
				b = append(b, x)
			})
			if err != nil {
				return env.Error(err)
			}
			return Bytes(b)
		}
	case SeqList:
		if list.Type == LString || list.Type == LBytes {
			list = makeByteSeq(list)
		}
		// list is now known to be LSExpr.  The intermediate above already
		// carries the sealed flag when the backing is shared with a sealed
		// input, so returning it directly keeps the constraint attached.
		return list
	case SeqVector:
		if list.Type == LString || list.Type == LBytes {
			list = makeByteSeq(list)
		}
		// list is now known to be LSExpr
		cells := list.Cells
		if list.sealed {
			// Vectors are mutable (append! writes their backing in place)
			// and are never sealed, so wrapping a sealed list's backing
			// array in a vector would hand the value domain a mutable
			// window onto the shared program (lisp/seal.go).  Raise the
			// catchable modify-literal-error condition instead of the
			// silent copy-on-write this site used to perform (issue #378);
			// the remedy is (slice 'vector (copy lit) ...).
			if len(cells) > 0 {
				return errModifyLiteral(env)
			}
			// The empty carve-out (see CondModifyLiteral): a zero-width
			// window over sealed backing — an empty slice of a literal, or
			// a slice of the shared sealed empty list cdr/rest return —
			// can neither write nor alias any sealed storage.  Drop the
			// window entirely so the vector owns (empty) fresh backing.
			cells = nil
		}
		// The dims are literally [len(cells)] on both branches above -- the
		// window's length, or zero for the sealed empty carve-out -- so
		// Vector derives the identical value without copying a dims list
		// this site would otherwise build only to have Array duplicate.
		return Vector(cells)
	default:
		return env.Errorf("type specifier is not valid: %v", spec)
	}
}

// builtinList returns its argument list as data.  bind gives a builtin a
// copy of the caller's list, and the evaluator hands over the list it built
// for the call form (bindOwned), which nothing else reads.  Both are marked
// as data, so list returns the list itself.  A new header over v.Cells would
// cost an allocation and, over the evaluator's list, still keep the call
// form's allocation (newSExprCap) alive with the result.  That allocation
// also holds the function slot.  For up to 7 elements, it holds 2, 4 or 8
// slots in all.  So a stored result keeps up to 32 bytes more than a list
// built directly.  With 8 or more elements, it keeps one slot more.  A Go
// caller that calls list's builtin directly can pass an s-expression; list
// then returns a new header over its cells, marked as data.
//
// NOTE (issue #373):  The list is deliberately NOT capacity-clamped.  Its
// spare capacity, if any, is reachable from no other live value, so there is
// nothing for an append to corrupt.
func builtinList(env *LEnv, v *LVal) *LVal {
	if !v.quoted {
		return QExpr(v.Cells)
	}
	return v
}

// builtinVector copies its arguments into cells of the vector's own.  A
// vector over the argument cells would keep the call form's whole allocation
// alive when the list is the evaluator's (bindOwned).  Array gives the vector
// a capacity equal to its length either way.
func builtinVector(env *LEnv, args *LVal) *LVal {
	return Vector(Cells(args.Cells).Clone())
}

// minGrowCap is the smallest capacity append! gives a vector it grows.
const minGrowCap = 4

// GrowCap is the capacity append! gives a vector's data when n cells do
// not fit in its capacity c: max(2c, n, 4).  append! lowers it to the
// runtime's allocation cap, never below n.  It is part of the language,
// not of the Go runtime, so a vector's capacity, and with it which later
// append! calls write in place, is the same on every platform and Go
// version.  A saved document records capacity (durable JSON views), so it
// must not depend on where it was computed.
func GrowCap(c, n int) int {
	return max(2*c, n, minGrowCap)
}

// appendGrow appends vals to cells in place when they fit in its capacity,
// and otherwise into a new backing of capacity GrowCap, at most limit (the
// runtime's allocation cap) and at least the new length.
func appendGrow(cells, vals []*LVal, limit int) []*LVal {
	n := len(cells) + len(vals)
	if n <= cap(cells) {
		return append(cells, vals...) //elps:mutates append! is the documented mutating variant: it extends its vector argument in place
	}
	grown := make([]*LVal, n, max(n, min(GrowCap(cap(cells), n), limit)))
	copy(grown, cells)
	copy(grown[len(cells):], vals)
	return grown
}

// builtinAppendMutate implements the append! builtin.
//
// NOTE (issue #373):  This is deliberately NOT capacity-clamped.  append! is
// the in-place accumulator -- it is documented to mutate its argument and
// return it -- so it keeps amortised growth (GrowCap) and stays O(1) per
// element.
// That is safe because the target's spare capacity is not reachable from any
// other value: every producer of a view (slice, cdr, rest) clamps what it
// hands out, and every non-mutating append returns fresh storage of exact
// length, so nothing else can be looking at the bytes past vec's length.
//
// The caller who reaches for append! has already said they want mutation.
// The bug in #373 was mutation nobody asked for.
func builtinAppendMutate(env *LEnv, args *LVal) *LVal {
	return appendMutate(env, args.Cells[0], args.Cells[1:])
}

// AppendInPlace returns what the append! builtin returns for (append! seq
// vals...): seq, a vector or bytes, after it appends vals to seq in place;
// or the same error from the same check, the allocation check included.  A
// vector grows its capacity as append! grows it (GrowCap).  It checks the
// evaluation's context first, as CallBuiltin does.  It charges no step.  It
// neither writes vals nor keeps the slice.
func (env *LEnv) AppendInPlace(seq *LVal, vals ...*LVal) (*LVal, error) {
	if lerr := env.checkContext(); lerr.IsError() {
		return valueOf(lerr)
	}
	return valueOf(appendMutate(env, seq, vals))
}

// appendMutate is the body of the append! builtin and of LEnv.AppendInPlace,
// so the two cannot differ.
func appendMutate(env *LEnv, vec *LVal, vals []*LVal) *LVal {
	if vec.Type == LBytes {
		return appendMutateBytes(env, vec, vals)
	}
	if !isVec(vec) {
		return env.Errorf("first argument is not a vector: %v", vec.Type)
	}
	if lerr := env.checkAlloc(len(vec.Cells[1].Cells) + len(vals)); lerr.IsError() {
		return lerr
	}
	dims := vec.Cells[0]
	setArrayDim(dims, 0, dims.Cells[0].Int+len(vals))
	vec.Cells[1].Cells = appendGrow(vec.Cells[1].Cells, vals, env.Runtime.MaxAllocBytes()) //elps:mutates append! is the documented mutating variant: it extends its vector argument in place
	return vec
}

// appendMutateBytes is the bytes path of append!.  Not capacity-clamped,
// for the reason given on builtinAppendMutate (issue #373).
func appendMutateBytes(env *LEnv, lbytes *LVal, xs []*LVal) *LVal {
	b := lbytes.Bytes()
	xsVal := QExpr(xs)
	if lerr := env.checkAlloc(len(b) + xsVal.Len()); lerr.IsError() {
		return lerr
	}
	err := appendBytes(env, xsVal, func(x byte) {
		b = append(b, x) //elps:mutates append! 'bytes is the documented mutating variant: b is written back into lbytes' backing below
	})
	if err != nil {
		return env.Error(err)
	}
	backing, ok := lbytes.Native.(*[]byte)
	if !ok {
		return env.Errorf("bytes value has no byte slice")
	}
	*backing = b
	return lbytes
}

// builtinAppendBytesMutate implements append-bytes!.  Not capacity-clamped,
// for the reason given on builtinAppendMutate (issue #373).
func builtinAppendBytesMutate(env *LEnv, args *LVal) *LVal {
	lbytes, byteseq := args.Cells[0], args.Cells[1]
	if lbytes.Type != LBytes {
		return env.Errorf("first argument is not bytes: %v", lbytes.Type)
	}
	b := lbytes.Bytes()
	if lerr := env.checkAlloc(len(b) + byteseq.Len()); lerr.IsError() {
		return lerr
	}
	switch byteseq.Type {
	case LString:
		b = append(b, byteseq.Str...) //elps:mutates append-bytes! is the documented mutating variant: b is written back into lbytes' backing below
	case LBytes:
		b = append(b, byteseq.Bytes()...) //elps:mutates append-bytes! is the documented mutating variant: b is written back into lbytes' backing below
	default:
		err := appendBytes(env, byteseq, func(x byte) {
			b = append(b, x) //elps:mutates append-bytes! is the documented mutating variant: b is written back into lbytes' backing below
		})
		if err != nil {
			return env.Error(err)
		}
	}
	backing, ok := lbytes.Native.(*[]byte)
	if !ok {
		return env.Errorf("bytes value has no byte slice")
	}
	*backing = b
	return lbytes
}

func builtinAppend(env *LEnv, args *LVal) *LVal {
	return appendValues(env, parseSeqSpec(args.Cells[0]), args.Cells[1], args.Cells[2:])
}

// appendValues is the body of the append builtin and of LEnv.Append, so the
// two cannot differ.
func appendValues(env *LEnv, spec seqSpec, seq *LVal, vals []*LVal) *LVal {
	if !spec.isSymbol() {
		return env.Errorf("first argument is not a valid type specification: %v", spec.typ())
	}
	if spec.kind == SeqBytes {
		return appendToBytes(env, seq, vals)
	}
	if !isSeq(seq) {
		return env.Errorf("second argument is not a proper sequence: %v", seq.Type)
	}
	cells := seqCells(seq)
	if lerr := env.checkAlloc(len(cells) + len(vals)); lerr.IsError() {
		return lerr
	}
	// The result never shares storage with seq, even when vals is empty.
	// append is the non-mutating constructor, so a shared backing array
	// would let one append rewrite a value an earlier one returned
	// (luthersystems/elps#373).  append! is the in-place accumulator.
	// Cells.Append copies both halves into one slice of exact length.
	// Exact length matters for vectors: Vector keeps only len cells, so
	// any spare capacity from growing would be wasted on every call.
	switch spec.kind {
	case SeqList:
		return Cells(cells).Append(vals...).List()
	case SeqVector:
		// A sealed, non-empty input raises the catchable
		// modify-literal-error (luthersystems/elps#378).  The caller most
		// likely meant to change the program's literal, which is shared.
		// The remedy is (append 'vector (copy lit) ...).  An empty sealed
		// input is allowed on purpose.  cdr, rest and friends return the
		// shared sealed empty list, so an error would make
		// (append 'vector (rest xs) v) fail only for short xs
		// (see CondModifyLiteral).
		if seq.sealed && len(cells) > 0 {
			return errModifyLiteral(env)
		}
		return Cells(cells).Append(vals...).Vector()
	default:
		return env.Errorf("type specifier is invalid: %v", spec)
	}
}

// builtinAppend_Bytes is (append 'bytes lbytes xs...), for the tests that
// call it with an argument list.
func builtinAppend_Bytes(env *LEnv, args *LVal) *LVal {
	return appendToBytes(env, args.Cells[1], args.Cells[2:])
}

// appendToBytes is append for the type specifier 'bytes.  It is not
// builtinAppendBytes, the append-bytes builtin, nor appendBytes, which reads
// a sequence of bytes.
func appendToBytes(env *LEnv, lbytes *LVal, xs []*LVal) *LVal {
	// The comment that used to sit here claimed the sequence "has already been
	// validated".  It had not been: builtinAppend validates the type
	// SPECIFIER (args.Cells[0] == 'bytes) and then dispatches here without
	// looking at args.Cells[1], so `(append 'bytes 0)` reached LVal.Bytes()
	// with an int and panicked ("not bytes: int").  Under an embedded
	// interpreter that surfaces as an internal-panic condition -- an error no
	// ordinary handler can contain -- and in a phylum it is a chaincode
	// crash.  This is the same guard append-bytes has always had.
	if lbytes.Type != LBytes {
		return env.Errorf("second argument is not bytes: %v", lbytes.Type)
	}
	// Clamped so this append cannot write into lbytes' spare capacity
	// (issue #373) -- `append 'bytes` is non-mutating and must not disturb
	// the source or any result it handed back earlier.
	b := clampCapBytes(lbytes.Bytes())
	xsVal := QExpr(xs)
	resultLen := len(b) + xsVal.Len()
	if lerr := env.checkAlloc(resultLen); lerr.IsError() {
		return lerr
	}
	err := appendBytes(env, xsVal, func(x byte) {
		b = append(b, x) //elps:mutates append to a cap==len input reallocates on the first byte
	})
	if err != nil {
		return env.Error(err)
	}
	if len(b) == lbytes.Len() {
		// No bytes were added, so the clamped append still aliases its input.
		b = bytes.Clone(b)
	}
	return Bytes(b)
}

func builtinAppendBytes(env *LEnv, args *LVal) *LVal {
	lbytes, byteseq := args.Cells[0], args.Cells[1]
	if lbytes.Type != LBytes {
		return env.Errorf("first argument is not bytes: %v", lbytes.Type)
	}
	if byteseq.Type != LString && byteseq.Type != LBytes && !isSeq(byteseq) {
		return env.Errorf("argument is not a sequence of bytes: %v", byteseq.Type)
	}
	// The result owns storage even for an empty addition, so the entire
	// result must fit the per-allocation limit before appending or cloning.
	if lerr := env.checkAlloc(lbytes.Len() + byteseq.Len()); lerr.IsError() {
		return lerr
	}
	// Clamped so this append cannot write into lbytes' spare capacity
	// (issue #373).  append-bytes! is the mutating variant.
	b := clampCapBytes(lbytes.Bytes())
	switch byteseq.Type {
	case LString:
		b = append(b, byteseq.Str...) //elps:mutates clamped append reallocates for nonempty data; empty results are cloned below
	case LBytes:
		b = append(b, byteseq.Bytes()...) //elps:mutates clamped append reallocates for nonempty data; empty results are cloned below
	default:
		err := appendBytes(env, byteseq, func(x byte) {
			b = append(b, x) //elps:mutates append to a cap==len input reallocates on the first byte
		})
		if err != nil {
			return env.Error(err)
		}
	}
	if len(b) == lbytes.Len() {
		b = bytes.Clone(b)
	}
	return Bytes(b)
}

func builtinARef(env *LEnv, args *LVal) *LVal {
	array, indices := args.Cells[0], args.Cells[1:]
	if array.Type != LArray {
		return env.Errorf("first argument is not an array: %v", array.Type)
	}
	v := array.ArrayIndex(indices...)
	if v.IsError() {
		// ArrayIndex can return an error-valued element. Associate fresh
		// index errors without replacing stored condition data or panic
		// markers (docs/lang.md#errors).
		if lerr := env.ErrorAssociate(v); lerr != nil {
			return lerr
		}
	}
	return v
}

func builtinLength(env *LEnv, args *LVal) *LVal {
	n, lerr := seqLength(env, args.Cells[0])
	if lerr != nil {
		return lerr
	}
	return SharedInt(n)
}

func builtinIsEmpty(env *LEnv, args *LVal) *LVal {
	n, lerr := seqLength(env, args.Cells[0])
	if lerr != nil {
		return lerr
	}
	return Bool(n == 0)
}

// Length returns what the length builtin returns for (length seq), as a Go
// int, or 0 and the same error from the same check: a value with no length
// (not a list, map, vector, bytes or string) raises the builtin's error.  It
// checks the evaluation's context first, as CallBuiltin does, and charges no
// step.  The error is the builtin's own *ErrorVal.  LVal.Len makes no check
// and returns -1 for such a value.
func (env *LEnv) Length(seq *LVal) (int, error) {
	if lerr := env.checkContext(); lerr.IsError() {
		return 0, (*ErrorVal)(lerr)
	}
	return goError(seqLength(env, seq))
}

// IsEmpty returns what the empty? builtin returns for (empty? seq), as a Go
// bool, or the same error from the same check, as Length does.
func (env *LEnv) IsEmpty(seq *LVal) (bool, error) {
	n, err := env.Length(seq)
	return n == 0 && err == nil, err
}

// seqLength is the body of length and empty? and of LEnv.Length, so they
// cannot differ.  The error is nil when seq has a length.
func seqLength(env *LEnv, seq *LVal) (int, *LVal) {
	n := seq.Len()
	if n < 0 {
		return 0, env.Errorf("first argument is not a list, map, vector, bytes, or a string: %v", seq.Type)
	}
	return n, nil
}

func builtinCons(env *LEnv, args *LVal) *LVal {
	head, tail := args.Cells[0], args.Cells[1]
	if tail.Type != LSExpr {
		return env.Errorf("second argument is not a list: %s", tail.Type)
	}
	if lerr := env.checkAlloc(tail.Len() + 1); lerr.IsError() {
		return lerr
	}
	cells := make([]*LVal, 0, 1+tail.Len())
	cells = append(cells, head)
	cells = append(cells, tail.Cells...)
	return QExpr(cells)
}

func builtinNot(env *LEnv, args *LVal) *LVal {
	return Bool(Not(args.Cells[0]))
}

func builtinIsTrue(env *LEnv, args *LVal) *LVal {
	return Bool(True(args.Cells[0]))
}

func builtinType(env *LEnv, args *LVal) *LVal {
	v := args.Cells[0]
	return GetType(v)
}

func builtinIsType(env *LEnv, args *LVal) *LVal {
	typespec := args.Cells[0]
	v := args.Cells[1]
	if typespec.Type != LSymbol && typespec.Type != LTaggedVal {
		return env.Errorf("first argument is not a valid type specifier: %v", typespec.Type)
	}
	typesym := typespec.Str
	if typespec.Type == LTaggedVal {
		if typesym != env.Runtime.Registry.Lang+":typedef" {
			return env.Errorf("first argument is not a valid type specifier: %v", typesym)
		}
		descriptor, descriptorErr := env.typedefFields(typespec)
		name, _, lerr := descriptor.name, descriptor.ctor, descriptorErr
		if lerr != nil {
			return lerr
		}
		typesym = name.Str
	}
	t := GetType(v)
	return Bool(t.Str == typesym)
}

func builtinIsTaggedVal(env *LEnv, args *LVal) *LVal {
	v := args.Cells[0]
	return Bool(v.Type == LTaggedVal)
}

func builtinUserData(env *LEnv, args *LVal) *LVal {
	v := args.Cells[0]
	if v.Type != LTaggedVal {
		return env.Errorf("argument is not a tagged value: %v", GetType(v))
	}
	return v.UserData()
}

func builtinNew(env *LEnv, args *LVal) *LVal {
	typespec := args.Cells[0]
	cargs := args.Cells[1:]
	if typespec.Type == LSymbol {
		typespec = env.GetGlobal(typespec)
		if typespec.IsError() {
			return typespec
		}
	}
	return env.New(typespec, SExpr(cargs))
}

func builtinIsNil(env *LEnv, args *LVal) *LVal {
	v := args.Cells[0]
	if v.IsNil() {
		return Bool(true)
	}
	return Bool(false)
}

func builtinIsList(env *LEnv, args *LVal) *LVal {
	v := args.Cells[0]
	return Bool(v.Type == LSExpr)
}

func builtinIsSortedMap(env *LEnv, args *LVal) *LVal {
	v := args.Cells[0]
	return Bool(v.Type == LSortMap)
}

func builtinIsArray(env *LEnv, args *LVal) *LVal {
	v := args.Cells[0]
	return Bool(v.Type == LArray)
}

func builtinIsVector(env *LEnv, args *LVal) *LVal {
	return Bool(args.Cells[0].IsVector())
}

func builtinIsBool(env *LEnv, args *LVal) *LVal {
	v := args.Cells[0]
	return Bool(v.Type == LSymbol && (v.Str == TrueSymbol || v.Str == FalseSymbol))
}

func builtinIsNumber(env *LEnv, args *LVal) *LVal {
	v := args.Cells[0]
	return Bool(v.IsNumeric())
}

func builtinIsInt(env *LEnv, args *LVal) *LVal {
	v := args.Cells[0]
	return Bool(v.Type == LInt)
}

func builtinIsFloat(env *LEnv, args *LVal) *LVal {
	v := args.Cells[0]
	return Bool(v.Type == LFloat)
}

func builtinIsSymbol(env *LEnv, args *LVal) *LVal {
	v := args.Cells[0]
	return Bool(v.Type == LSymbol)
}

func builtinIsString(env *LEnv, args *LVal) *LVal {
	v := args.Cells[0]
	return Bool(v.Type == LString)
}

func builtinIsBytes(env *LEnv, args *LVal) *LVal {
	v := args.Cells[0]
	return Bool(v.Type == LBytes)
}

func builtinEqual(env *LEnv, args *LVal) *LVal {
	a, b := args.Cells[0], args.Cells[1]
	return a.EqualWithEnv(b, env)
}

func builtinAllP(env *LEnv, args *LVal) *LVal {
	pred, list := args.Cells[0], args.Cells[1]
	pred = env.GetFunGlobal(pred)
	if pred.IsError() {
		return pred
	}
	if pred.Type != LFun {
		return env.Errorf("first argument is not a function: %v", pred.Type)
	}
	if pred.IsSpecialFun() {
		return env.Errorf("first argument is not a regular function: %v", pred.FunType)
	}
	if !isSeq(list) {
		return env.Errorf("second argument is not a proper sequence: %v", list.Type)
	}
	for _, v := range seqCells(list) {
		ok := env.callValueCallback(pred, Cells{v}.List())
		if ok.IsError() {
			return ok
		}
		if !True(ok) {
			return Bool(false)
		}
	}
	return Bool(true)
}

func builtinAnyP(env *LEnv, args *LVal) *LVal {
	pred, list := args.Cells[0], args.Cells[1]
	pred = env.GetFunGlobal(pred)
	if pred.IsError() {
		return pred
	}
	if pred.Type != LFun {
		return env.Errorf("first argument is not a function: %v", pred.Type)
	}
	if pred.IsSpecialFun() {
		return env.Errorf("first argument is not a regular function: %v", pred.FunType)
	}
	if !isSeq(list) {
		return env.Errorf("second argument is not a list: %v", list.Type)
	}
	for _, v := range seqCells(list) {
		ok := env.callValueCallback(pred, Cells{v}.List())
		if ok.IsError() {
			return ok
		}
		if True(ok) {
			return ok
		}
	}
	return Bool(false)
}

func builtinMax(env *LEnv, args *LVal) *LVal {
	maxVal := args.Cells[0]
	if !maxVal.IsNumeric() {
		return env.Errorf("argument is not a number: %s", maxVal.Type)
	}
	for _, x := range args.Cells[1:] {
		if !x.IsNumeric() {
			return env.Errorf("argument is not a number: %s", x.Type)
		}
		if (x.Type == LFloat && math.IsNaN(x.Float)) || lessNumeric(maxVal, x) {
			maxVal = x
		}
	}
	return maxVal
}

func builtinMin(env *LEnv, args *LVal) *LVal {
	minVal := args.Cells[0]
	if !minVal.IsNumeric() {
		return env.Errorf("argument is not a number: %s", minVal.Type)
	}
	for _, x := range args.Cells[1:] {
		if !x.IsNumeric() {
			return env.Errorf("argument is not a number: %s", x.Type)
		}
		if (x.Type == LFloat && math.IsNaN(x.Float)) || lessNumeric(x, minVal) {
			minVal = x
		}
	}
	return minVal
}

func builtinStringLEq(env *LEnv, args *LVal) *LVal {
	a, b := args.Cells[0], args.Cells[1]
	if a.Type != LString {
		return env.Errorf("first argument is not a string: %s", a.Type)
	}
	if b.Type != LString {
		return env.Errorf("second argument is not a string: %s", b.Type)
	}
	return Bool(a.Str <= b.Str)
}

func builtinStringLT(env *LEnv, args *LVal) *LVal {
	a, b := args.Cells[0], args.Cells[1]
	if a.Type != LString {
		return env.Errorf("first argument is not a string: %s", a.Type)
	}
	if b.Type != LString {
		return env.Errorf("second argument is not a string: %s", b.Type)
	}
	return Bool(a.Str < b.Str)
}

func builtinStringGEq(env *LEnv, args *LVal) *LVal {
	a, b := args.Cells[0], args.Cells[1]
	if a.Type != LString {
		return env.Errorf("first argument is not a string: %s", a.Type)
	}
	if b.Type != LString {
		return env.Errorf("second argument is not a string: %s", b.Type)
	}
	return Bool(a.Str >= b.Str)
}

func builtinStringGT(env *LEnv, args *LVal) *LVal {
	a, b := args.Cells[0], args.Cells[1]
	if a.Type != LString {
		return env.Errorf("first argument is not a string: %s", a.Type)
	}
	if b.Type != LString {
		return env.Errorf("second argument is not a string: %s", b.Type)
	}
	return Bool(a.Str > b.Str)
}

// builtinSymbolEq compares two symbols by their literal names.  Package
// qualification is not resolved, so lisp:set and set are distinct symbols
// here.  Existing programs depend on this, so it must not change.
func builtinSymbolEq(env *LEnv, args *LVal) *LVal {
	a, b := args.Cells[0], args.Cells[1]
	if a.Type != LSymbol {
		return env.Errorf("first argument is not a symbol: %s", a.Type)
	}
	if b.Type != LSymbol {
		return env.Errorf("second argument is not a symbol: %s", b.Type)
	}
	return Bool(a.Str == b.Str)
}

func builtinStringEq(env *LEnv, args *LVal) *LVal {
	ok, lerr := stringEqual(env, args.Cells[0], args.Cells[1])
	if lerr != nil {
		return lerr
	}
	return Bool(ok)
}

// StringEqual returns what the string= builtin returns for (string= a b):
// whether the strings a and b are equal, or the same error from the same
// check.  The error is the builtin's own *ErrorVal, and nil when there is
// none.  It checks the evaluation's context first, as CallBuiltin does.  It
// charges no step.
func (env *LEnv) StringEqual(a, b *LVal) (bool, error) {
	if lerr := env.checkContext(); lerr.IsError() {
		return false, (*ErrorVal)(lerr)
	}
	return goError(stringEqual(env, a, b))
}

// stringEqual is the body of the string= builtin and of LEnv.StringEqual, so
// the two cannot differ.
func stringEqual(env *LEnv, a, b *LVal) (bool, *LVal) {
	if a.Type != LString {
		return false, env.Errorf("first argument is not a string: %s", a.Type)
	}
	if b.Type != LString {
		return false, env.Errorf("second argument is not a string: %s", b.Type)
	}
	return a.Str == b.Str, nil
}

func builtinLEq(env *LEnv, args *LVal) *LVal {
	ok, lerr := numLessEqual(env, args.Cells[0], args.Cells[1])
	if lerr != nil {
		return lerr
	}
	return Bool(ok)
}

func builtinLT(env *LEnv, args *LVal) *LVal {
	ok, lerr := numLess(env, args.Cells[0], args.Cells[1])
	if lerr != nil {
		return lerr
	}
	return Bool(ok)
}

func builtinGEq(env *LEnv, args *LVal) *LVal {
	ok, lerr := numGreaterEqual(env, args.Cells[0], args.Cells[1])
	if lerr != nil {
		return lerr
	}
	return Bool(ok)
}

func builtinGT(env *LEnv, args *LVal) *LVal {
	ok, lerr := numGreater(env, args.Cells[0], args.Cells[1])
	if lerr != nil {
		return lerr
	}
	return Bool(ok)
}

func builtinEqNum(env *LEnv, args *LVal) *LVal {
	ok, lerr := numEqual(env, args.Cells[0], args.Cells[1])
	if lerr != nil {
		return lerr
	}
	return Bool(ok)
}

// NumEqual returns what the = builtin returns for (= a b): whether the
// numbers a and b are equal, or the same error from the same check.  An int
// and a float compare as floats.  The error is the builtin's own *ErrorVal,
// and nil when there is none.  It checks the evaluation's context first, as
// CallBuiltin does.  It charges no step.
func (env *LEnv) NumEqual(a, b *LVal) (bool, error) {
	if lerr := env.checkContext(); lerr.IsError() {
		return false, (*ErrorVal)(lerr)
	}
	return goError(numEqual(env, a, b))
}

// NumLess returns what the < builtin returns for (< a b), as NumEqual does
// for =.
func (env *LEnv) NumLess(a, b *LVal) (bool, error) {
	if lerr := env.checkContext(); lerr.IsError() {
		return false, (*ErrorVal)(lerr)
	}
	return goError(numLess(env, a, b))
}

// NumLessEqual returns what the <= builtin returns for (<= a b), as NumEqual
// does for =.
func (env *LEnv) NumLessEqual(a, b *LVal) (bool, error) {
	if lerr := env.checkContext(); lerr.IsError() {
		return false, (*ErrorVal)(lerr)
	}
	return goError(numLessEqual(env, a, b))
}

// NumGreater returns what the > builtin returns for (> a b), as NumEqual
// does for =.
func (env *LEnv) NumGreater(a, b *LVal) (bool, error) {
	if lerr := env.checkContext(); lerr.IsError() {
		return false, (*ErrorVal)(lerr)
	}
	return goError(numGreater(env, a, b))
}

// NumGreaterEqual returns what the >= builtin returns for (>= a b), as
// NumEqual does for =.
func (env *LEnv) NumGreaterEqual(a, b *LVal) (bool, error) {
	if lerr := env.checkContext(); lerr.IsError() {
		return false, (*ErrorVal)(lerr)
	}
	return goError(numGreaterEqual(env, a, b))
}

// numArgs returns the error the numeric comparisons raise for a non-number
// operand, or nil.
func numArgs(env *LEnv, a, b *LVal) *LVal {
	if !a.IsNumeric() {
		return env.Errorf("first argument is not a number: %s", a.Type)
	}
	if !b.IsNumeric() {
		return env.Errorf("second argument is not a number: %s", b.Type)
	}
	return nil
}

// numEqual, numLess, numLessEqual, numGreater and numGreaterEqual are the
// bodies of =, <, <=, > and >= and of their Go forms, so the two cannot
// differ.  Two ints compare as ints; otherwise both compare as floats, so a
// NaN operand makes every comparison false.
func numEqual(env *LEnv, a, b *LVal) (bool, *LVal) {
	if lerr := numArgs(env, a, b); lerr != nil {
		return false, lerr
	}
	return a.isEqualNum(b), nil
}

func numLess(env *LEnv, a, b *LVal) (bool, *LVal) {
	if lerr := numArgs(env, a, b); lerr != nil {
		return false, lerr
	}
	if bothInt(a, b) {
		return a.Int < b.Int, nil
	}
	return toFloat(a) < toFloat(b), nil
}

func numLessEqual(env *LEnv, a, b *LVal) (bool, *LVal) {
	if lerr := numArgs(env, a, b); lerr != nil {
		return false, lerr
	}
	if bothInt(a, b) {
		return a.Int <= b.Int, nil
	}
	return toFloat(a) <= toFloat(b), nil
}

func numGreater(env *LEnv, a, b *LVal) (bool, *LVal) {
	if lerr := numArgs(env, a, b); lerr != nil {
		return false, lerr
	}
	if bothInt(a, b) {
		return a.Int > b.Int, nil
	}
	return toFloat(a) > toFloat(b), nil
}

func numGreaterEqual(env *LEnv, a, b *LVal) (bool, *LVal) {
	if lerr := numArgs(env, a, b); lerr != nil {
		return false, lerr
	}
	if bothInt(a, b) {
		return a.Int >= b.Int, nil
	}
	return toFloat(a) >= toFloat(b), nil
}

func builtinPow(env *LEnv, args *LVal) *LVal {
	a, b := args.Cells[0], args.Cells[1]
	if !a.IsNumeric() {
		return env.Errorf("first argument is not a number: %s", a.Type)
	}
	if !b.IsNumeric() {
		return env.Errorf("second argument is not a number: %s", b.Type)
	}
	if bothInt(a, b) {
		v := powInt(a.Int, b.Int)
		if v.IsError() {
			// powInt is a pure helper with no env to raise through, so its
			// overflow error carries neither the captured stack nor the
			// function attribution rendered from it. Re-raise it here, where
			// there is an env, so overflow reports itself as lisp:pow like
			// every other arithmetic error in this file.
			return env.Errorf("%s", v.Cells[0].Str)
		}
		return v
	}
	// detmath.Pow, not math.Pow, so that a float result is the same on
	// every CPU (see internal/detmath).
	return Float(detmath.Pow(toFloat(a), toFloat(b)))
}

// powInt raises a to the b-th power, reporting overflow for integer results.
// Binary exponentiation halves b every iteration, so even MaxInt exponents
// terminate in at most 63 iterations. Do not use an exponent-doubling loop:
// its counter can overflow to zero and hang inside this uninterruptible builtin.
func powInt(a, b int) *LVal {
	if b == 0 {
		return SharedInt(1)
	}
	if b < 0 {
		return Float(detmath.Pow(float64(a), float64(b)))
	}
	atob := 1
	base := a
	for b > 0 {
		if b&1 == 1 {
			product, ok := checkedMulInt(atob, base)
			if !ok {
				return Errorf("integer overflow: power overflows int")
			}
			atob = product
		}
		b >>= 1
		if b > 0 {
			product, ok := checkedMulInt(base, base)
			if !ok {
				return Errorf("integer overflow: power overflows int")
			}
			base = product
		}
	}
	return SharedInt(atob)
}

// checkedMulInt detects overflow by reversing the multiplication. MinInt * -1
// needs an explicit check because Go's MinInt / -1 also wraps to MinInt.
func checkedMulInt(a, b int) (int, bool) {
	product := a * b
	if a != 0 && (product/a != b || (a == -1 && b == math.MinInt)) {
		return 0, false
	}
	return product, true
}

func builtinMod(env *LEnv, args *LVal) *LVal {
	a, b := args.Cells[0], args.Cells[1]
	if a.Type != LInt {
		return env.Errorf("first argument is not an int: %s", a.Type)
	}
	if b.Type != LInt {
		return env.Errorf("second argument is not an int: %s", b.Type)
	}
	if b.Int == 0 {
		return env.Errorf("second argument is zero")
	}
	return SharedInt(a.Int % b.Int)
}

func builtinAdd(env *LEnv, v *LVal) *LVal {
	return addNumbers(env, v.Cells)
}

// Add returns what the + builtin returns for (+ xs...): the sum of xs, 0 for
// no xs, or the same error from the same check.  The sum is an int when
// every x is an int, and otherwise a float summed in float from the start,
// so (env.Add a b c) can differ from adding pairwise.  It checks the
// evaluation's context first, as CallBuiltin does.  It charges no step.  It
// neither writes xs nor keeps the slice.
func (env *LEnv) Add(xs ...*LVal) (*LVal, error) {
	if lerr := env.checkContext(); lerr.IsError() {
		return valueOf(lerr)
	}
	return valueOf(addNumbers(env, xs))
}

// addNumbers is the body of the + builtin and of LEnv.Add, so the two cannot
// differ.
func addNumbers(env *LEnv, cells []*LVal) *LVal {
	if len(cells) == 0 {
		return SharedInt(0)
	}
	for _, c := range cells {
		if !c.IsNumeric() {
			return env.Errorf("argument is not a number: %v", c.Type)
		}
	}
	elemt := numericListType(cells)
	if elemt == LInt {
		sum := 0
		for _, c := range cells {
			sum += c.Int
		}
		return SharedInt(sum)
	}
	sum := 0.0
	for _, c := range cells {
		sum += toFloat(c)
	}
	return Float(sum)
}

func builtinSub(env *LEnv, v *LVal) *LVal {
	return subNumbers(env, v.Cells)
}

// Sub returns what the - builtin returns for (- xs...): the negation of one
// x, the first x less the others, 0 for no xs, or the same error from the
// same check.  As Add does, it works in float from the start when any x is a
// float.  It checks the evaluation's context first, as CallBuiltin does.  It
// charges no step.  It neither writes xs nor keeps the slice.
func (env *LEnv) Sub(xs ...*LVal) (*LVal, error) {
	if lerr := env.checkContext(); lerr.IsError() {
		return valueOf(lerr)
	}
	return valueOf(subNumbers(env, xs))
}

// subNumbers is the body of the - builtin and of LEnv.Sub, so the two cannot
// differ.
func subNumbers(env *LEnv, cells []*LVal) *LVal {
	for _, c := range cells {
		if !c.IsNumeric() {
			return env.Errorf("argument is not a number: %v", c.Type)
		}
	}

	if len(cells) == 0 {
		return SharedInt(0)
	}

	if len(cells) == 1 {
		x := cells[0]
		switch cells[0].Type {
		case LInt:
			return SharedInt(-x.Int)
		case LFloat:
			return Float(-x.Float)
		default:
			// indicates some bug in IsNumeric or this switch statement
			return env.Errorf("invalid numeric type: %v", x.Type)
		}
	}

	elemt := numericListType(cells)
	if elemt == LInt {
		diff := cells[0].Int
		for _, c := range cells[1:] {
			diff -= c.Int
		}
		return SharedInt(diff)
	}
	diff := toFloat(cells[0])
	for _, c := range cells[1:] {
		diff -= toFloat(c)
	}
	return Float(diff)
}

func builtinDiv(env *LEnv, v *LVal) *LVal {
	if len(v.Cells) == 0 {
		return SharedInt(1)
	}

	for _, c := range v.Cells {
		if !c.IsNumeric() {
			return env.Errorf("argument is not a number: %v", c.Type)
		}
	}

	if len(v.Cells) == 1 {
		// This is kind of dumb but it catches the case 1/1 which should return
		// an int.
		return divInt(SharedInt(1), v)
	}

	// Attempt to perform integer division when all operands are integers and
	// division is exact.
	if v.Cells[0].Type == LInt {
		return divInt(v.Cells[0], SExpr(v.Cells[1:]))
	}
	return divFloat(v.Cells[0], SExpr(v.Cells[1:]))
}

// divInt tries to perform division as int if all quotients divide the previous
// result.
func divInt(x, args *LVal) *LVal {
	if x.Type != LInt {
		return Errorf("internal error: divInt called with non-integer: %v", x.Type)
	}
	ys := args.Cells
	for i := range ys {
		y := ys[i]
		switch {
		case y.Type != LInt:
			return divFloat(x, SExpr(ys[i:]))
		case y.Int == 0:
			// The result should be NaN, +Inf, or -Inf depending on the
			// remaining ys.  These computations should be carried out in
			// IEEE754 floating point for accuracy.
			return divFloat(x, SExpr(ys[i:]))
		case x.Int%y.Int != 0:
			return divFloat(x, SExpr(ys[i:]))
		default:
			// y divides x
			x = SharedInt(x.Int / y.Int)
		}
	}
	return x
}

// divFloat performs float point division (the default).  divFloat assumes that
// there is at least one argument.
func divFloat(x, args *LVal) *LVal {
	div := x.Float
	if x.Type == LInt {
		div = float64(x.Int)
	}
	for _, c := range args.Cells {
		if c.Type == LInt {
			div /= float64(c.Int)
		} else {
			div /= c.Float
		}
	}
	return Float(div)
}

func builtinMul(env *LEnv, v *LVal) *LVal {
	if len(v.Cells) == 0 {
		return SharedInt(1)
	}
	for _, c := range v.Cells {
		if !c.IsNumeric() {
			return env.Errorf("argument is not a number: %v", c.Type)
		}
	}
	// Choose the arithmetic type before multiplying, as + does. Otherwise
	// an integer prefix can wrap before a later float promotes the result.
	if numericListType(v.Cells) == LFloat {
		return mulFloat(Float(1), v)
	}
	return mulInt(SharedInt(1), v)
}

// mulInt tries to perform multiplication as int if all arguments are int.
func mulInt(x, args *LVal) *LVal {
	if x.Type != LInt {
		return Errorf("internal error: mulInt called with non-integer: %v", x.Type)
	}
	ys := args.Cells
	for i := range ys {
		y := ys[i]
		switch {
		case y.Type != LInt:
			return mulFloat(x, SExpr(ys[i:]))
		default:
			x = SharedInt(x.Int * y.Int)
		}
	}
	return x
}

// mulFloat performs floating point multiplication.
func mulFloat(x, args *LVal) *LVal {
	// NOTE:  We can't short-circuit upon seeing the value 0 because of
	// interactions when multplying 0 by Inf.  It is possible that
	// short-circuiting on NaN is viable, though this is probably not common
	// and the benefits are unclear.
	prod := x.Float
	if x.Type == LInt {
		prod = float64(x.Int)
	}
	for _, c := range args.Cells {
		if c.Type == LInt {
			prod *= float64(c.Int)
		} else {
			prod *= c.Float
		}
	}
	return Float(prod)
}

func builtinDebugPrint(env *LEnv, args *LVal) *LVal {
	var out strings.Builder
	limit := env.Runtime.MaxAllocBytes()
	budget := newRenderBudget(limit, env.evalCtx)
	for i, v := range args.Cells {
		if i > 0 {
			if out.Len() >= limit {
				return env.renderError(nil)
			}
			out.WriteByte(' ')
		}
		s, ok := v.boundedWithBudget(limit-out.Len(), &budget)
		if !ok {
			return env.renderError(&budget)
		}
		out.WriteString(s)
	}
	if out.Len() >= limit {
		return env.renderError(nil)
	}
	out.WriteByte('\n')
	fmt.Fprint(env.Runtime.getStderr(), out.String()) //nolint:errcheck // best-effort debug output
	return Nil()
}

// renderError reports cancellation before output exhaustion without re-rendering
// the value that exceeded the limit.
//
// A rendering has two ways to fail and they are not the same failure. The byte
// cap is the allocation limit the program set, and naming it tells the author
// what to change. The traversal budget is the renderer's own guard against a
// value whose printed form expands without bound -- a cycle with fan-out, a
// deeply shared graph -- and reporting THAT as "allocation size exceeds
// maximum (10485760)" for a value whose rendering is 36 KB sends the reader
// after a limit that was never reached. A nil budget means the caller already
// knows the byte cap is what stopped it.
func (env *LEnv) renderError(budget *renderBudget) *LVal {
	if lerr := env.checkContext(); lerr.IsError() {
		return lerr
	}
	if budget != nil && budget.remaining <= 0 {
		return env.Errorf("value rendering exceeded the maximum traversal budget")
	}
	return env.Errorf("allocation size exceeds maximum (%d)", env.Runtime.MaxAllocBytes())
}

func builtinDebugStack(env *LEnv, args *LVal) *LVal {
	return debugStack(env)
}

// DebugStack does what the debug-stack builtin does: it prints the call stack
// to the runtime's stderr and returns (), or returns the same error from the
// same check.  The printing honours the allocation limit and stops when the
// context ends, as the builtin's does.  It checks the evaluation's context
// first, as CallBuiltin does.  It charges no step.
func (env *LEnv) DebugStack() (*LVal, error) {
	if lerr := env.checkContext(); lerr.IsError() {
		return valueOf(lerr)
	}
	return valueOf(debugStack(env))
}

// debugStack is the body of the debug-stack builtin and of LEnv.DebugStack,
// so the two cannot differ.
func debugStack(env *LEnv) *LVal {
	_, err := env.Runtime.Stack.debugPrintContext(env.evalCtx, env.Runtime.getStderr(), env.Runtime.MaxAllocBytes())
	if err != nil {
		return env.Error(err)
	}
	return Nil()
}

func addNumeric(a, b *LVal) *LVal {
	if bothInt(a, b) {
		return SharedInt(a.Int + b.Int)
	}
	return Float(toFloat(a) + toFloat(b))
}

func lessNumeric(a, b *LVal) bool {
	if bothInt(a, b) {
		return a.Int < b.Int
	}
	return toFloat(a) < toFloat(b)
}

func bothInt(a, b *LVal) bool {
	if a.Type == LInt && b.Type == LInt {
		return true
	}
	return false
}

func numericListType(cells []*LVal) LType {
	if len(cells) == 0 {
		return LInvalid
	}
	if !cells[0].IsNumeric() {
		return cells[0].Type
	}
	t := cells[0].Type
	for _, c := range cells[1:] {
		if t == c.Type {
			continue
		}
		if c.IsNumeric() {
			t = LFloat
		}
	}
	return t
}

func toFloat(x *LVal) float64 {
	if !x.IsNumeric() {
		// NOT LISP-REACHABLE (#367): toFloat is unexported and every caller --
		// builtinLEq/LT/GEq/GT/Pow, builtinAdd/Sub, addNumeric/lessNumeric and
		// equalNum -- rejects a non-numeric operand with an error before
		// reaching here, so a program cannot present one.  The panic marks a
		// hole in one of those guards, not bad input.
		panic("toFloat called with non-numeric argument: " + x.String())
	}
	if x.Type == LInt {
		return float64(x.Int)
	}
	return x.Float
}

func builtinFormatString(env *LEnv, args *LVal) *LVal {
	format := args.Cells[0]
	if format.Type != LString {
		return env.Errorf("first argument is not a string")
	}
	str, lerr := formatString(env, format.Str, args.Cells[1:])
	if lerr != nil {
		return lerr
	}
	return String(str)
}

// FormatString returns the string the format-string builtin returns for the
// format f and the values fvals, or the same error from the same check.  It
// checks the evaluation's context first, as CallBuiltin does.  It bounds the
// result by MaxAlloc and stops when the context ends, as the builtin does.
// It charges no step and does not write fvals.  The error is the builtin's
// own *ErrorVal.
//
//	msg, err := env.FormatString("unknown type: {}", k)
func (env *LEnv) FormatString(f string, fvals ...*LVal) (string, error) {
	if lerr := env.checkContext(); lerr.IsError() {
		return "", (*ErrorVal)(lerr)
	}
	return goError(formatString(env, f, fvals))
}

// formatString is the body of the format-string builtin and of
// LEnv.FormatString, so the two cannot differ.  The error is nil when there
// is none.
func formatString(env *LEnv, f string, fvals []*LVal) (string, *LVal) {
	// Fast path: no braces at all.
	if strings.IndexByte(f, '{') < 0 && strings.IndexByte(f, '}') < 0 {
		return f, nil
	}

	var buf strings.Builder
	limit := env.Runtime.MaxAllocBytes()
	budget := newRenderBudget(limit, env.evalCtx)
	// Reserve the usual small substitution allowance, capped before the
	// multiplication so neither large formats nor argument counts overflow.
	hint := min(len(f), limit)
	hint += 16 * min(len(fvals), (limit-hint)/16)
	buf.Grow(hint)
	write := func(s string) bool {
		if !budget.step() {
			return false
		}
		if len(s) > limit-buf.Len() {
			return false
		}
		buf.WriteString(s)
		return true
	}
	allocationError := func() *LVal {
		return env.renderError(&budget)
	}

	seqIndex := 0
	// mode: 0 = undecided, 1 = sequential, 2 = positional
	mode := 0
	i := 0
	n := len(f)

	for i < n {
		// Find the next '{' or '}'.
		j := i
		for j < n && f[j] != '{' && f[j] != '}' {
			j++
			if j%4096 == 0 && !budget.step() {
				return "", allocationError()
			}
		}
		// Write any literal text before the brace.
		if j > i {
			if !write(f[i:j]) {
				return "", allocationError()
			}
		}
		if j >= n {
			break
		}

		ch := f[j]
		if ch == '}' {
			// Must be a '}}' escape.
			if j+1 < n && f[j+1] == '}' {
				if !write("}") {
					return "", allocationError()
				}
				i = j + 2
				continue
			}
			return "", env.Errorf("unexpected closing brace '}' outside of formatting directive")
		}

		// ch == '{'
		// Check for '{{' escape.
		if j+1 >= n {
			return "", env.Errorf("unclosed '{' in format string")
		}
		if f[j+1] == '{' {
			if !write("{") {
				return "", allocationError()
			}
			i = j + 2
			continue
		}

		// Find the closing '}'.
		closeIdx := strings.IndexByte(f[j+1:], '}')
		if closeIdx < 0 {
			return "", env.Errorf("unclosed '{' in format string")
		}
		closeIdx += j + 1 // absolute index of '}'

		inner := f[j+1 : closeIdx]

		// Determine argument index.
		var argIdx int
		if len(inner) == 0 || isAllSpaces(inner) {
			// Sequential placeholder: {} or {  }
			if mode == 2 {
				return "", env.Errorf("cannot mix positional {N} and sequential {} placeholders")
			}
			mode = 1
			argIdx = seqIndex
			seqIndex++
		} else {
			// Positional placeholder: {0}, { 1 }, etc.
			inner = strings.TrimSpace(inner)
			idx, err := strconv.Atoi(inner)
			if err != nil {
				return "", env.Errorf("invalid format directive: {%s}", inner)
			}
			if idx < 0 {
				return "", env.Errorf("negative positional index: {%s}", inner)
			}
			if mode == 1 {
				return "", env.Errorf("cannot mix positional {N} and sequential {} placeholders")
			}
			mode = 2
			argIdx = idx
		}

		if argIdx >= len(fvals) {
			if mode == 2 {
				return "", env.Errorf("positional index %d out of range for %d supplied values", argIdx, len(fvals))
			}
			return "", env.Errorf("too many formatting directives for supplied values")
		}

		val := fvals[argIdx]
		if val.Type == LString && !val.quoted {
			if !write(val.Str) {
				return "", allocationError()
			}
		} else {
			// Bound rendering itself, not just the already-rendered string:
			// nested/shared data can have a very large printed expansion.
			s, ok := val.boundedWithBudget(limit-buf.Len(), &budget)
			if !ok || !write(s) {
				return "", allocationError()
			}
		}

		// No second walk against the value-depth limit: the renderer above
		// already bounded this substitution at its own fixed 1024 levels and
		// wrote #<depth-limit> for what lies below.  Re-walking the value and
		// raising made the same value printable through debug-print and an
		// error through format-string, which is the one difference neither
		// builtin's contract has a reason for.  The byte and work budgets
		// (write, budget.step) still bound this loop, and cancellation is
		// reported by the renderer itself.
		i = closeIdx + 1
	}

	return buf.String(), nil
}

// isAllSpaces returns true if s contains only spaces and tabs.
func isAllSpaces(s string) bool {
	for i := range len(s) {
		if s[i] != ' ' && s[i] != '\t' {
			return false
		}
	}
	return true
}
