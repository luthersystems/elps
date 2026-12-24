// Copyright © 2026 The ELPS authors

package lisp

import (
	"reflect"
	"strings"
	"testing"
)

// Issue #622: the closed publication compiler is the only owner of cross-VM
// field policy. Cover unexported fields too: a new hidden pointer must not ride
// through a header copy without an explicit ownership decision and a test.
func TestTemplatePlanFieldPolicy(t *testing.T) {
	types := []struct {
		typeOf reflect.Type
		fields map[string]string
	}{
		{reflect.TypeFor[LVal](), map[string]string{
			"Native":  "remapped: finite payload descriptors or admitted immutable native",
			"source":  "shared-immutable: frozen location, Source returns a value copy; for a node with a tooling record, the record's carrier (auxKind), which the header drops with the record",
			"auxKind": "reset: the record is formatting-only metadata, never evaluated or mutated by VMs, or debug state, which mutable headers drop and shared sealed headers reject; auxKind says what source points to and is written only with it",
			"Str":     "scalar: string value", "Cells": "remapped: indexed backing view or immutable function code",
			"Type": "scalar: value tag", "Int": "scalar: integer", "Float": "scalar: float",
			"FunType": "scalar: function tag", "quoted": "scalar: quotation flag",
			"spliced": "scalar: splice flag", "sealed": "scalar: immutable code flag",
			"stable": "scalar: the (stable f) mark, copied with the header so a VM's value is marked as the template's was (TestStableSurvivesTemplate)",
		}},
		{reflect.TypeFor[funData](), map[string]string{
			"builtin": "remapped: rebind explicit captures; otherwise admitted immutable callback",
			"env":     "remapped: environment index", "captures": "remapped: values index and immutable code",
			"loc": "shared-immutable: compiler-owned definition location snapshot (#624)",
			"fid": "scalar: function identifier", "pkg": "scalar: package name",
			"name":       "scalar: most recently bound display name memo; never written in a shared funData, whose later names go to Package.sharedFunNames (TestTemplateSharedBuiltinNames)",
			"shared":     "scalar: set only on the plan-owned copy of a builtin every VM shares, before publication (luthersystems/elps#1039; TestTemplateSharedBuiltinIdentity)",
			"freeKeys":   "scalar: free-keyword key-section start, copied with the header (#745; TestFreeKeywordsTemplateParity)",
			"positional": "scalar: cached positional shape of the formals, copied with the header (luthersystems/elps#944; TestPositionalShapeMatchesScan)",
			"core":       "scalar: elps defines the special operator, copied with the header; a copy that lost it would only make CanonicalText keep more names",
			"dropsList":  "scalar: the kernel operator or builtin drops its argument list, copied with the header; a copy that lost it would only allocate a list per call (lisp/calllist.go)",
			"effect":     "scalar: the builtin's effect class, set at registration or by SetBuiltinEffect before the template is built, and read by the CallStable guard (TestStableSurvivesTemplate)",
			"reg":        "shared-immutable: registration record, the header registration built; VMs read only its Str and package; shared so identity survives forks (#800; TestRegisteredBuiltinParity)",
		}},
		{reflect.TypeFor[builtinCaptures](), map[string]string{
			"values": "remapped: explicit capture graph", "code": "shared-immutable: stateless callback contract",
			"name": "scalar: display name, copied into each fork (TestCapturedFunForks)",
		}},
		{reflect.TypeFor[LEnv](), map[string]string{
			"loc": "reset: transient evaluation location", "scope": "remapped: binding descriptors; empty scopes stay nil",
			"scopeHint": "scalar: initial capacity for a lazily allocated scope",
			"parent":    "remapped: environment index", "Runtime": "remapped: fresh runtime configuration",
			"evalCtx": "reset: context supplied per instance", "ID": "scalar: inherited environment identity",
		}},
		{reflect.TypeFor[Package](), map[string]string{
			"Name": "scalar: package name", "Doc": "scalar: package documentation",
			"symbols": "remapped: binding descriptors; nil in a frozen package", "symbolDocs": "remapped: owned string pairs; nil in a frozen package",
			"funNames": "remapped: owned string pairs; nil in a frozen package", "externals": "remapped: owned string list; nil in a frozen package, which iterates the base through read-only accessors",
			"externalsSortedLen": "reset: a derived token over the export list; zero in a fresh package means the list is re-sorted before it is searched",
			"base":               "shared-immutable: frozen package tables built once at publication (TestTemplateFrozenPackageBaseImmutable)",
			"baseValues":         "remapped: nil until first fill/write, then private per-package slot storage (TestTemplateLazySlotStorage)",
			"fids":               "remapped: an eager VM starts with the plan's shared FID index under a fresh overlay; a lazy or frozen VM leaves it nil and reads base.fidNames until thaw; any other package builds it from its bindings on first lookup (TestFIDIndexMatchesScan)",
			"slots":              "reset: a frozen VM's per-VM overlay of new bindings, docs, function names and FID name lists (slotOverlay); a fresh VM package starts without one, a source package's overlay is folded into the base by symbolTable, funNameTable, symbolDocTable and fidNameLists at publication, and thaw merges it into the private tables (TestFrozenPackageNewBindingDoesNotThaw, TestFIDIndexUsePackageIntoFrozen)",
			"seal":               "shared-immutable: the package seal and its host policy, set once by Seal or InitializeUserEnv and never written after (TestPackageSealTemplateAndAdmission)",
			"lazy":               "remapped: embedded per-VM link to this VM's lazy instance, built by NewVM and never published; cleared once every binding is materialized (TestTemplateLazyRetention)",
			"sharedFunNames":     "reset: a VM starts with none; a source package's names are folded into the shared copy's funData.name by sharedBuiltins at publication (publishedName) (TestTemplateSharedBuiltinNames)",
			"unfrozenBase":       "scalar: a lazy plan's base for a package not named frozen; Frozen reports false",
		}},
		{reflect.TypeFor[PackageRegistry](), map[string]string{
			"packages": "remapped: name- and identity-validated package descriptors", "Lang": "scalar: language package name",
			"runtime":  "remapped: back pointer to the registry's own runtime, rebound to each VM's fresh runtime",
			"builtins": "remapped: plan entries shared read-only; per-VM values built at NewVM (eager) or on first lookup (lazy) (#800; TestRegisteredBuiltinParity)",
		}},
		{reflect.TypeFor[builtinRegistry](), map[string]string{
			"last":     "reset: chunks of registrations made in this runtime; a VM starts with none, and its inherited records live in plan",
			"slots":    "reset: slot index built only on shadowing; a VM starts with none",
			"ownIndex": "reset: index of the own chunks, built on the first lookup; a VM starts with none",
			"plan":     "shared-immutable: the plan's current registry entries, never written after publication; its index is built once under sync.Once",
			"values":   "remapped: this VM's value per plan entry, built from plan references",
			"lazy":     "remapped: this VM's lazy instance, built by NewVM and never published",
			"unbound":  "reset: set by RegisterBuiltins in this runtime; a VM reads the source's flag from plan.unbound (#907; TestRegisterBuiltinsReplacedByBinding)",
		}},
		{reflect.TypeFor[templateBuiltins](), map[string]string{
			"entries": "shared-immutable: one per current registration, written only at publication",
			"index":   "shared-immutable: built once under once on the first lookup in any VM, only read after",
			"once":    "shared-immutable: guards the one write of index",
			"unbound": "shared-immutable: whether the source may have held an unbound registration, written only at publication (#907; TestRegisterBuiltinsReplacedByBinding)",
		}},
		{reflect.TypeFor[templateBuiltin](), map[string]string{
			"rec":   "shared-immutable: the registration record, the source's registered header; VMs read only its Str and package (#800; TestRegistrationRecordSharedByForks)",
			"value": "remapped: plan reference to the registered function",
		}},
		{reflect.TypeFor[CallStack](), map[string]string{
			"renderLimit":      "reset: per-error output cap; instantiated runtimes capture their own policy",
			"impure":           "reset: marks the stack of an impure-call error the stable guard raised; a live stack never carries it (lisp/stable.go isImpureCall)",
			"wraps":            "reset: WrapError's lines, set only on a raised error's stack; retained diagnostic stacks are rejected (#629)",
			"termIdx":          "reset: live terminal-chain index built lazily during VM evaluation; never copied or published (luthersystems/elps#1009)",
			"termWork":         "reset: work counter of the terminal-chain index paths, read only by tests (luthersystems/elps#1009)",
			"Frames":           "reset: runtime starts empty; retained diagnostic stacks are rejected (#629)",
			"GoStack":          "reset: source must be nil; references to its live header are rejected (#629)",
			"MaxHeightLogical": "scalar: stack limit", "MaxHeightPhysical": "scalar: stack limit",
			"MaxTailIterations": "scalar: stack limit",
		}},
		{reflect.TypeFor[CallFrame](), map[string]string{
			"Source": "reset: frames are created only during VM evaluation (#629)", "FID": "reset: no frames are published",
			"Package": "reset: no frames are published", "Name": "reset: no frames are published",
			"HeightLogical": "reset: no frames are published", "Terminal": "reset: no frames are published",
			"TROBlock": "reset: no frames are published", "GoFunc": "reset: no frames are published",
			"TailIterations": "reset: no frames are published",
		}},
	}
	for _, tc := range types {
		t.Run(tc.typeOf.Name(), func(t *testing.T) {
			if len(tc.fields) != tc.typeOf.NumField() {
				t.Errorf("field count changed: classified %d, actual %d", len(tc.fields), tc.typeOf.NumField())
			}
			for index := range tc.typeOf.NumField() {
				field := tc.typeOf.Field(index)
				policy, ok := tc.fields[field.Name]
				if !ok {
					t.Errorf("%s needs an explicit template ownership policy and regression coverage", field.Name)
					continue
				}
				category, reason, ok := strings.Cut(policy, ": ")
				if !ok || reason == "" {
					t.Errorf("%s has an unexplained policy: %q", field.Name, policy)
				}
				switch category {
				case "scalar":
					if !templateScalarKind(field.Type.Kind()) {
						t.Errorf("%s changed from a scalar to %s; update the compiler and policy", field.Name, field.Type)
					}
				case "shared-immutable", "remapped", "reset":
				default:
					t.Errorf("%s has an unknown policy: %q", field.Name, category)
				}
			}
			for name := range tc.fields {
				if _, ok := tc.typeOf.FieldByName(name); !ok {
					t.Errorf("stale policy for removed field %s", name)
				}
			}
		})
	}
}

func templateScalarKind(kind reflect.Kind) bool {
	switch kind {
	case reflect.Bool, reflect.String, reflect.Int, reflect.Int8, reflect.Int16, reflect.Int32, reflect.Int64,
		reflect.Uint, reflect.Uint8, reflect.Uint16, reflect.Uint32, reflect.Uint64, reflect.Float32, reflect.Float64:
		return true
	default:
		return false
	}
}

// An error outlives the request that produced it, so the stack it carries must
// not retain anything with a lifetime: it once stored the evaluation context,
// which pinned that context's whole value chain for the error's life and was
// stale by the time the error was logged.  Every renderer is handed a context
// by its caller instead.  An interface-typed field is how such a reference
// would come back, so no CallStack field may have one.
func TestCallStackRetainsNoInterface(t *testing.T) {
	typ := reflect.TypeFor[CallStack]()
	for index := range typ.NumField() {
		field := typ.Field(index)
		if field.Type.Kind() == reflect.Interface {
			t.Errorf("CallStack.%s is %s: a stack attached to an error must retain"+
				" no interface value, whose lifetime it cannot reason about", field.Name, field.Type)
		}
	}
}
