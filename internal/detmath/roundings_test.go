// Copyright © 2026 The ELPS authors

package detmath

import (
	"bufio"
	"context"
	"fmt"
	"os"
	"os/exec"
	"path/filepath"
	"regexp"
	"sort"
	"strconv"
	"strings"
	"testing"
)

// roundingKind gives the kind of each arm64 instruction that rounds a
// float64.  The fused multiply-adds, with or without a negation, are one
// kind; so are the products, and so are the adds and subtracts.  The other
// float instructions, such as negation, absolute value, moves, compares
// and conversions, round nothing a function computes, so they are not
// counted.
var roundingKind = map[string]string{
	"FMADDD": "fma", "FMSUBD": "fma", "FNMADDD": "fma", "FNMSUBD": "fma",
	"FMULD": "mul", "FNMULD": "mul",
	"FADDD": "add", "FSUBD": "add",
	"FDIVD":  "div",
	"FSQRTD": "sqrt",
}

// sameRoundings pairs each function of the package with the function of
// Go's math that holds the same code on arm64.  On arm64, Go's exported
// functions call these: math.Log calls math.log, for one.  Exp is compared
// with Go's assembly instead.
var sameRoundings = [][2]string{
	{"Acos", "acos"}, {"Acosh", "acosh"}, {"Asin", "asin"}, {"Asinh", "asinh"},
	{"Atan", "atan"}, {"Atan2", "atan2"}, {"Atanh", "atanh"},
	{"Cos", "cos"}, {"Cosh", "cosh"}, {"Log", "log"}, {"Log1p", "log1p"},
	{"Pow", "pow"}, {"Sin", "sin"}, {"Sinh", "sinh"}, {"Tan", "tan"},
	{"Tanh", "tanh"}, {"isOddInt", "isOddInt"}, {"ldexp", "ldexp"},
	{"normalize", "normalize"}, {"satan", "satan"},
	{"trigReduce", "trigReduce"}, {"xatan", "xatan"},
}

// inlined are the package's helpers that the compiler inlines into Sin,
// Cos and Tan, whose counts hold their roundings.  If one stops being
// inlined, the counts of its callers fall, and the test fails.
var inlined = []string{"cosPoly", "reduce", "sinPoly"}

// TestSameRoundingsAsGo checks that each function rounds as many times, in
// each way, as Go's math on arm64.  It needs no arm64 machine.  It compiles
// Go's math package and this package for linux/arm64 with the go command,
// and reads each function's instructions from the compiler's listing
// (-gcflags=-S).  Each function must have as many fused multiply-adds,
// products, adds, divides and square roots as its pair in Go's math.  Exp
// must have as many as archExp in Go's exp_arm64.s.  The test compares the
// counts and not the order.  The compiler orders independent steps
// differently in the two copies of Sin, Cos and Asinh, and the assembly of
// Exp computes two independent steps in the other order.
//
// Each fused step of the package is written by hand, to fuse where Go's
// arm64 build fuses, so a step can be copied wrong.  TestSameAsGo and
// TestGolden compare results over many inputs, and a wrong step that
// changes the result for only a few inputs can pass them.  For one, the
// innermost fused step of Log's polynomial, written as a product and an
// add, changed no result that TestGolden pins.  That change has one fused
// step fewer, and one product and one add more, so this test fails it.
//
// The counts do not show which values a step takes.  A step that fuses
// the wrong one of two products, as in a*b + c*d, keeps the counts and
// passes this test, as does a sum taken in another order.  TestSameAsGo and
// TestGolden catch such a step where it changes results.  For one, with
// the two products of Log's s*(hfsq+R) + k*Ln2Lo swapped, TestGolden fails
// for Log, Pow, Asinh and Acosh.
//
// Another Go release can compile Go's math to other steps, so the test
// needs the go command of the release the package copies.  It skips
// without one, and fails instead under DETMATH_SAME_AS_GO=1.
func TestSameRoundingsAsGo(t *testing.T) {
	goCmd := copiedGoCommand(t)
	goroot, _ := mustRunGo(t, goCmd, "env", "GOROOT")
	_, goListing := mustRunGo(t, goCmd, "build", "-gcflags=-S", "math")
	_, detListing := mustRunGo(t, goCmd, "build", "-gcflags=-S", ".")
	goKinds := listingKinds(goListing, "math")
	detKinds := listingKinds(detListing, "github.com/luthersystems/elps/internal/detmath")

	compare := func(name string, det, std []string, stdName string) {
		if det == nil || std == nil {
			t.Errorf("%s: the listings have no %s (detmath: %t, Go: %t)", name, stdName, det != nil, std != nil)
			return
		}
		if countKinds(det) != countKinds(std) {
			t.Errorf("%s rounds at other steps than %s on arm64:\n  detmath: %s\n  Go:      %s", name, stdName, countKinds(det), countKinds(std))
			return
		}
		t.Logf("%s: %s, as %s", name, countKinds(det), stdName)
	}
	for _, p := range sameRoundings {
		compare(p[0], detKinds[p[0]], goKinds[p[1]], "math."+p[1])
	}
	asm := filepath.Join(strings.TrimSpace(goroot), "src", "math", "exp_arm64.s")
	compare("Exp", detKinds["Exp"], asmKinds(t, asm, "archExp"), "archExp in exp_arm64.s")

	// A function added to the package must be compared too.
	compared := map[string]bool{"Exp": true}
	for _, p := range sameRoundings {
		compared[p[0]] = true
	}
	for _, name := range inlined {
		compared[name] = true
	}
	for name, kinds := range detKinds {
		if len(kinds) > 0 && !compared[name] {
			t.Errorf("%s rounds, and the test compares it with nothing in Go's math: add it to sameRoundings", name)
		}
	}
}

// copiedGoCommand returns the path of the go command when it is the
// release the package copies.  Otherwise it skips the test, or fails it
// under DETMATH_SAME_AS_GO=1.
func copiedGoCommand(t *testing.T) string {
	t.Helper()
	skip := func(msg string) {
		t.Helper()
		if os.Getenv(requireEnv) == "1" {
			t.Fatal(msg + " (" + requireEnv + "=1)")
		}
		t.Skip(msg)
	}
	path, err := exec.LookPath("go")
	if err != nil {
		skip("this test needs the go command of " + copiedGo + ": " + err.Error())
		return ""
	}
	out, _, err := runGo(t.Context(), path, "env", "GOVERSION")
	if err != nil {
		skip("this test needs the go command of " + copiedGo + ": " + err.Error())
		return ""
	}
	// A go command built with a GOEXPERIMENT adds it after a space.
	version, _, _ := strings.Cut(strings.TrimSpace(out), " ")
	if version != copiedGo {
		skip("this test needs the go command of " + copiedGo + ", whose math the package copies, not " + version)
	}
	return path
}

// runGo runs the go command in the package directory, for linux/arm64, and
// returns what it writes to stdout and to stderr.  The go command writes a
// listing to stderr.  GOFLAGS is cleared, so that the flags of the go test
// that runs this test, such as -cover, do not reach the build.
func runGo(ctx context.Context, goCmd string, args ...string) (string, string, error) {
	cmd := exec.CommandContext(ctx, goCmd, args...) //nolint:gosec // G204: the go command found on PATH, with fixed arguments
	// A later value of a variable wins, so these override the environment.
	cmd.Env = append(os.Environ(), "GOOS=linux", "GOARCH=arm64", "GOFLAGS=", "CGO_ENABLED=0")
	var out, errOut strings.Builder
	cmd.Stdout, cmd.Stderr = &out, &errOut
	if err := cmd.Run(); err != nil {
		return "", "", fmt.Errorf("go %s: %w\n%s", strings.Join(args, " "), err, errOut.String())
	}
	return out.String(), errOut.String(), nil
}

// mustRunGo is runGo that fails the test on an error.
func mustRunGo(t *testing.T, goCmd string, args ...string) (string, string) {
	t.Helper()
	stdout, stderr, err := runGo(t.Context(), goCmd, args...)
	if err != nil {
		t.Fatal(err)
	}
	return stdout, stderr
}

var (
	// A listing starts each symbol on a line of its own, with its name and
	// its kind, STEXT for a function.  A function's instructions follow, one
	// per line, each with its offset, its source line and its text.
	listingSym  = regexp.MustCompile(`^(\S+) (S[A-Z]+) `)
	listingInst = regexp.MustCompile(`^\s+0x[0-9a-f]+ \d+ \([^)]*\)\s+(\S+)`)
)

// listingKinds reads a compiler listing and returns, for each function of
// package pkg, the kinds of its instructions that round, in order.
func listingKinds(listing, pkg string) map[string][]string {
	kinds := map[string][]string{}
	fn := ""
	sc := bufio.NewScanner(strings.NewReader(listing))
	sc.Buffer(make([]byte, 0, 64<<10), 1<<20)
	for sc.Scan() {
		line := sc.Text()
		if m := listingSym.FindStringSubmatch(line); m != nil {
			name, ok := strings.CutPrefix(m[1], pkg+".")
			if m[2] != "STEXT" || !ok || strings.Contains(name, ".") {
				fn = "" // data, another package's function, or a closure
				continue
			}
			fn = name
			kinds[fn] = []string{}
			continue
		}
		if m := listingInst.FindStringSubmatch(line); m != nil && fn != "" {
			if k, ok := roundingKind[m[1]]; ok {
				kinds[fn] = append(kinds[fn], k)
			}
		}
	}
	return kinds
}

// asmKinds returns the kinds of the instructions that round in the
// assembly function name of the file at path, in order.
func asmKinds(t *testing.T, path, name string) []string {
	t.Helper()
	src, err := os.ReadFile(path) //nolint:gosec // G304: a file of Go's own source tree
	if err != nil {
		t.Fatal(err)
	}
	kinds := []string{}
	in, found := false, false
	for _, line := range strings.Split(string(src), "\n") {
		f := strings.Fields(line)
		switch {
		case len(f) == 0:
		case f[0] == "TEXT":
			in = len(f) > 1 && strings.HasPrefix(f[1], "·"+name+"(")
			found = found || in
		case in:
			if k, ok := roundingKind[f[0]]; ok {
				kinds = append(kinds, k)
			}
		}
	}
	if !found {
		return nil
	}
	return kinds
}

// countKinds prints how many instructions of each kind kinds holds, as
// "add 4, div 1, fma 10, mul 5", or "none".
func countKinds(kinds []string) string {
	if len(kinds) == 0 {
		return "none"
	}
	n := map[string]int{}
	for _, k := range kinds {
		n[k]++
	}
	names := make([]string, 0, len(n))
	for k := range n {
		names = append(names, k)
	}
	sort.Strings(names)
	parts := make([]string, len(names))
	for i, k := range names {
		parts[i] = k + " " + strconv.Itoa(n[k])
	}
	return strings.Join(parts, ", ")
}
