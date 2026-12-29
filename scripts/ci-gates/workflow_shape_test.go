// Copyright © 2026 The ELPS authors

package cigates

import (
	"os"
	"path/filepath"
	"regexp"
	"slices"
	"strings"
	"testing"

	"github.com/stretchr/testify/assert"
	"github.com/stretchr/testify/require"
	"gopkg.in/yaml.v3"
)

// Two workflows with one name give their checks the same names, so one that
// always passes could stand in for a real gate.
func TestWorkflowNamesAreUnique(t *testing.T) {
	sameName(workflows(t)).requireNone(t)
	sameName([]*workflow{{file: "a.yml", Name: "x"}, {file: "b.yml", Name: "x"}}).requireOne(t, "a.yml and b.yml")
}

func sameName(all []*workflow) problems {
	var p problems
	files := map[string]string{}
	for _, w := range all {
		if other := files[w.Name]; other != "" && w.Name != "" {
			p.add("%s and %s have the same name %q", other, w.file, w.Name)
		}
		files[w.Name] = w.file
	}
	return p
}

// A tag of an action can move to other code. A commit cannot.
func TestActionsArePinned(t *testing.T) {
	for _, w := range workflows(t) {
		t.Run(w.file, func(t *testing.T) { unpinned(w).requireNone(t) })
	}
	unpinned(parse(t, "x.yml", "jobs:\n  a: {steps: [{uses: actions/checkout@v7}]}\n")).requireOne(t, "actions/checkout@v7")
	unpinned(parse(t, "x.yml", "jobs:\n  a: {steps: [{uses: actions/checkout}]}\n")).requireOne(t, "actions/checkout")
	unpinned(parse(t, "x.yml", "jobs:\n  a: {uses: o/r/.github/workflows/x.yml@main}\n")).requireOne(t, "x.yml@main")
	unpinned(parse(t, "x.yml", "jobs:\n  a: {uses: ./.github/workflows/y.yml}\n")).requireNone(t)
}

var pinned = regexp.MustCompile(`@[0-9a-f]{40}$`)

func unpinned(w *workflow) problems {
	var p problems
	for _, j := range w.jobs() {
		uses := []string{j.Uses}
		for _, s := range j.Steps {
			uses = append(uses, s.Uses)
		}
		for _, action := range uses {
			p.unless(action == "" || strings.HasPrefix(action, "./") || pinned.MatchString(action),
				"%s: job %s uses %s, which is not pinned to a commit", w.file, j.id, action)
		}
	}
	return p
}

// A workflow without a top-level `permissions:` runs with the default token of
// the repository, which can write. CodeQL reports it
// (actions/missing-workflow-permissions), but only after the merge. A job that
// needs more has its own `permissions:`.
func TestWorkflowsLimitTheirToken(t *testing.T) {
	for _, w := range workflows(t) {
		t.Run(w.file, func(t *testing.T) { permissions(w).requireNone(t) })
	}
	permissions(parse(t, "x.yml", "jobs: {}\n")).requireOne(t, "no top-level permissions")
	permissions(parse(t, "x.yml", "permissions: write-all\n")).requireOne(t, "write-all")
	permissions(parse(t, "x.yml", "permissions: bogus\n")).requireOne(t, "bogus")
	permissions(parse(t, "x.yml", "permissions: {contents: read}\n")).requireNone(t)
	permissions(parse(t, "x.yml", "permissions: {}\n")).requireNone(t)
}

func permissions(w *workflow) problems {
	var p problems
	switch w.Permissions.Kind {
	case yaml.MappingNode:
	case yaml.ScalarNode:
		p.unless(w.Permissions.Value == "read-all", "%s: the top-level permissions are %q", w.file, w.Permissions.Value)
	default:
		p.add("%s: no top-level permissions", w.file)
	}
	return p
}

// The benchmark gate passed for 473 runs because it searched the table of
// benchstat for a pattern that no line of it can match.
func TestTheDeadBenchmarkPatternStaysAway(t *testing.T) {
	for _, w := range workflows(t) {
		assert.False(t, deadPattern(w), "%s searches for ^\\S.*\\+$ again", w.file)
	}
	assert.True(t, deadPattern(parse(t, "x.yml", "jobs:\n  a:\n    steps:\n      - run: grep -E '^\\S.*\\+$' table\n")))
}

func deadPattern(w *workflow) bool {
	return anyJobRuns(w, regexp.MustCompile(`grep.*\^\\S\.\*\\\+\$`))
}

func anyJobRuns(w *workflow, command *regexp.Regexp) bool {
	return slices.ContainsFunc(w.jobs(), func(j *job) bool {
		return slices.ContainsFunc(j.Steps, func(s *step) bool {
			return slices.ContainsFunc(logicalLines(s.Run), command.MatchString)
		})
	})
}

// benchmark.yml measures both sides of its comparison in one job. It once
// restored the base from a cache that another machine had written. The machines
// have different CPUs, and then benchstat pairs nothing.
func TestBenchmarksUseNoCachedBase(t *testing.T) {
	bench := workflowNamed(t, "benchmark.yml")
	assert.False(t, cachedBase(bench))
	assert.True(t, cachedBase(parse(t, "x.yml", "jobs:\n  a: {steps: [{uses: actions/cache@x, with: {key: benchmark-baseline-1}}]}\n")))
	assert.True(t, cachedBase(parse(t, "x.yml", "jobs:\n  a: {steps: [{uses: actions/cache@x, with: {restore-keys: benchmark-baseline-}}]}\n")))
}

func cachedBase(w *workflow) bool {
	return slices.ContainsFunc(w.jobs(), func(j *job) bool {
		return slices.ContainsFunc(j.Steps, func(s *step) bool {
			return strings.Contains(s.With["key"]+s.With["restore-keys"], "benchmark-baseline")
		})
	})
}

// elpstest.RunBenchmark shares one sealed parse between the iterations of a
// benchmark. VerifySealedASTs reports a write to it, but does nothing without
// the elpscheck build tag. The benchmark run of benchmark.yml cannot have the
// tag, because the checks are in the time that it measures. So a run of one
// iteration each, with the tag, must exist beside it.
func TestBenchmarksRunOnceWithTheSealCheck(t *testing.T) {
	const target = "bench-elpscheck-smoke"
	recipe := makeRecipe(read(t, "Makefile"), target)
	// Without the tag it checks nothing, without -bench it runs nothing, and
	// without -benchtime it takes as long as a measurement.
	for _, flag := range []string{"-tags elpscheck", "-bench", "-benchtime"} {
		assert.Regexp(t, regexp.QuoteMeta(flag)+`[ =]|`+regexp.QuoteMeta(flag)+`$`, recipe, "make %s lost %s", target, flag)
	}
	assert.Empty(t, makeRecipe("other: "+target+"\n\tgo test\n", target))

	invokes := regexp.MustCompile(`\bmake\b.*\b` + target + `\b`)
	assert.True(t, slices.ContainsFunc(workflows(t), func(w *workflow) bool { return anyJobRuns(w, invokes) }),
		"no workflow runs make %s", target)

	tagged := regexp.MustCompile(`\bgo\s+test\b.*-tags`)
	bench := workflowNamed(t, "benchmark.yml")
	assert.False(t, anyJobRuns(bench, tagged), "benchmark.yml measures with a build tag")
	for _, script := range []string{"scripts/bench-run-arms.sh", "scripts/bench-run-parallel.sh"} {
		lines := logicalLines(read(t, script))
		assert.True(t, slices.ContainsFunc(lines, regexp.MustCompile(`\bgo\s+test\b.*-bench`).MatchString), "%s measures nothing", script)
		assert.False(t, slices.ContainsFunc(lines, tagged.MatchString), "%s measures with a build tag", script)
	}
}

// makeRecipe returns the commands of a target of a Makefile.
func makeRecipe(makefile, target string) string {
	m := regexp.MustCompile(`(?m)^` + regexp.QuoteMeta(target) + `\s*:.*\n((?:\t.*\n|\s*\n)*)`).FindStringSubmatch(makefile)
	if m == nil {
		return ""
	}
	return withoutComments(m[1])
}

// go test -fuzz has no time limit of its own: without -fuzztime it runs until
// something stops it.
func TestFuzzRunsAreBounded(t *testing.T) {
	files, err := filepath.Glob(repoPath("scripts/*.sh"))
	require.NoError(t, err)
	texts := map[string]string{"Makefile": read(t, "Makefile")}
	for _, path := range files {
		b, err := os.ReadFile(path) //nolint:gosec // G304: a script of this repository
		require.NoError(t, err)
		texts[path] = string(b)
	}
	for _, w := range workflows(t) {
		texts[w.file] = w.source
	}
	found := 0
	for name, text := range texts {
		runs, unbounded := fuzzRuns(text)
		found += runs
		assert.Empty(t, unbounded, "%s runs go test -fuzz without -fuzztime", name)
	}
	assert.Positive(t, found, "found no go test -fuzz at all, so the search is broken")

	_, unbounded := fuzzRuns("go test -run x \\\n  -fuzz=FuzzX ./lisp\n")
	assert.Len(t, unbounded, 1)
	_, unbounded = fuzzRuns("go test -fuzz FuzzX \\\n  -fuzztime 30s ./lisp\n# go test -fuzz=FuzzX\n")
	assert.Empty(t, unbounded)
}

// fuzzRuns counts the commands that fuzz, and returns those without a limit.
func fuzzRuns(text string) (int, []string) {
	fuzz := regexp.MustCompile(`\bgo\s+test\b.*\s-fuzz(\s|=|$)`)
	n := 0
	var unbounded []string
	for _, line := range logicalLines(text) {
		if fuzz.MatchString(line) {
			n++
			if !strings.Contains(line, "-fuzztime") {
				unbounded = append(unbounded, line)
			}
		}
	}
	return n, unbounded
}
