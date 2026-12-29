// Copyright © 2026 The ELPS authors

// Package cigates tests the workflows in .github and the files that must agree
// with them.
//
// A mistake in a workflow seldom turns a run red. A job that no required check
// covers, a job that waits for a runner that does not exist and a manifest that
// Dependabot does not read all look green. So each rule here is a function that
// returns what is wrong, and each has a negative control: a copy of the real
// file with the mistake put in, for which the rule must report it. Without the
// control, a rule that has stopped looking would pass too.
//
// They are ordinary Go tests, not part of scripts/ci-gates-test.sh, so that
// `go test ./...` runs them, golangci-lint checks them and a YAML parser is
// always there. The scripts that the workflows call are tested in
// ci-gates-test.sh. `make ci-gates-test` runs both.
package cigates

import (
	"fmt"
	"os"
	"path/filepath"
	"strings"
	"testing"

	"github.com/stretchr/testify/require"
)

// problems is what a rule found wrong. It is a list and not a failed
// assertion, so that a negative control can ask for a certain one.
type problems []string

func (p *problems) add(format string, args ...any) {
	*p = append(*p, fmt.Sprintf(format, args...))
}

// unless adds a problem when ok is false.
func (p *problems) unless(ok bool, format string, args ...any) {
	if !ok {
		p.add(format, args...)
	}
}

// requireNone fails the test for each problem of the real tree.
func (p problems) requireNone(t *testing.T) {
	t.Helper()
	require.Empty(t, p, "%s", strings.Join(p, "\n"))
}

// requireOne is the check of a negative control: the rule must report the
// mistake that the control put in, and not only some other problem.
func (p problems) requireOne(t *testing.T, text string) {
	t.Helper()
	require.Contains(t, strings.Join(p, "\n"), text, "the rule did not report the mistake")
}

// repoPath returns the path of a file of this repository. go test starts a
// test in the directory of its package.
func repoPath(name string) string { return filepath.Join("..", "..", filepath.FromSlash(name)) }

// read returns the text of a file of this repository.
func read(t *testing.T, name string) string {
	t.Helper()
	b, err := os.ReadFile(repoPath(name))
	require.NoError(t, err)
	return string(b)
}

// replace puts a mistake into a text. It fails when the text to replace is not
// there, because the control would then test the unchanged file.
func replace(t *testing.T, text, old, with string) string {
	t.Helper()
	require.Contains(t, text, old, "the negative control has nothing to change")
	return strings.Replace(text, old, with, 1)
}
