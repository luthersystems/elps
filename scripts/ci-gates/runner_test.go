// Copyright © 2026 The ELPS authors

package cigates

import (
	"regexp"
	"strconv"
	"strings"
	"testing"

	"github.com/stretchr/testify/assert"
)

// linuxRunner is the one Linux label of this repository. A job on another
// architecture has a cold setup-go cache, and benchstat cannot pair its
// benchmarks with those of the rest. Neither turns anything red, so a copied
// `runs-on: ubuntu-latest` would stay.
const linuxRunner = "ubuntu-24.04-arm"

var (
	// standardRunner matches the labels that GitHub always provides. It has no
	// room for a second hyphen on purpose: a label such as
	// ubuntu-arm-4core-150gb is reachable only when the settings of the
	// organization allow it.
	standardRunner = regexp.MustCompile(`^(ubuntu|windows|macos)-[0-9a-z.]+(-arm)?$`)
	quoted         = regexp.MustCompile(`'([^']*)'|"([^"]*)"`)
)

func TestRunners(t *testing.T) {
	for _, w := range workflows(t) {
		t.Run(w.file, func(t *testing.T) { runners(w).requireNone(t) })
	}

	elps, bench := workflowNamed(t, "elps.yml"), workflowNamed(t, "benchmark.yml")
	runners(elps.with(t, "\n    runs-on: "+linuxRunner+"\n", "\n    runs-on: ubuntu-latest\n")).
		requireOne(t, "runs on ubuntu-latest")
	// The default of an expression, which a search for ubuntu-latest misses.
	runners(bench.with(t, "|| '"+linuxRunner+"' }}", "|| '2vcpu-ubuntu-2204-arm' }}")).
		requireOne(t, "runs on 2vcpu-ubuntu-2204-arm")
	runners(bench.with(t, "vars.BENCH_RUNNER || '"+linuxRunner+"'", "vars.BENCH_RUNNER")).
		requireOne(t, "no literal")
	runners(bench.with(t, "WATCH_JOB: Benchmark Comparison", "WATCH_JOB: Benchmark")).
		requireOne(t, "nothing watches")
	runners(parse(t, "x.yml", "jobs:\n  a: {runs-on: {group: big}}\n")).requireOne(t, "runs on <group>")
	runners(parse(t, "x.yml", "jobs:\n  a: {runs-on: [windows-latest]}\n  b: {uses: x}\n")).requireNone(t)
}

func runners(w *workflow) problems {
	var p problems
	watched := map[string]bool{}
	for _, j := range w.jobs() {
		for _, s := range j.Steps {
			watched[s.Env["WATCH_JOB"]] = true
		}
	}
	for _, j := range w.jobs() {
		for _, label := range j.RunsOn {
			// A job whose label no runner has does not fail. It waits, and
			// reports no status, so the other checks look like a pass.
			// timeout-minutes starts to count when the job starts.
			p.unless(standardRunner.MatchString(label) || watched[j.Name],
				"%s: job %q runs on %s, which GitHub does not always provide, and nothing watches it (WATCH_JOB)", w.file, j.Name, label)
			if strings.HasPrefix(label, "windows-") || strings.HasPrefix(label, "macos-") {
				continue // it is there to test that platform
			}
			fleets := []string{label}
			if strings.Contains(label, "${{") {
				fleets = nil
				for _, m := range quoted.FindAllStringSubmatch(label, -1) {
					fleets = append(fleets, m[1]+m[2])
				}
				p.unless(len(fleets) > 0, "%s: job %q runs on %s, which has no literal default, so nobody can tell its runner", w.file, j.Name, label)
			}
			for _, fleet := range fleets {
				p.unless(fleet == linuxRunner, "%s: job %q runs on %s; every Linux job of this repository runs on %s", w.file, j.Name, fleet, linuxRunner)
			}
		}
	}
	return p
}

// A job without timeout-minutes gets GitHub's limit of 360 minutes. A step that
// hangs then keeps a required check pending for that long, which blocks the
// pull request and looks like a CI that is still starting (#468). The values in
// the workflows only have to end a job that hangs; they are not a budget.
func TestEveryJobHasATimeout(t *testing.T) {
	for _, w := range workflows(t) {
		t.Run(w.file, func(t *testing.T) { timeouts(w).requireNone(t) })
	}

	bench := workflowNamed(t, "benchmark.yml")
	timeouts(bench.with(t, "\n    timeout-minutes: 5\n", "\n")).requireOne(t, "has no timeout-minutes")
	for _, value := range []string{"0", "-1", "360", "soon"} {
		timeouts(bench.with(t, "\n    timeout-minutes: 5\n", "\n    timeout-minutes: "+value+"\n")).
			requireOne(t, "timeout-minutes: "+value)
	}
}

func timeouts(w *workflow) problems {
	const githubDefault = 360
	var p problems
	for _, j := range w.jobs() {
		if j.Uses != "" || strings.Contains(j.Timeout, "${{") {
			continue // the called workflow has the limit, or only a run knows it
		}
		if j.Timeout == "" {
			p.add("%s: job %q has no timeout-minutes", w.file, j.Name)
			continue
		}
		minutes, err := strconv.Atoi(j.Timeout)
		p.unless(err == nil && minutes > 0 && minutes < githubDefault,
			"%s: job %q has timeout-minutes: %s, which must be a number from 1 to %d", w.file, j.Name, j.Timeout, githubDefault-1)
	}
	return p
}

// A job has the files of the repository only where it checks them out. A script
// that is not there exits 127, and benchmark.yml once reported that as
// "Benchmark regressions detected".
func TestScriptsAreCheckedOut(t *testing.T) {
	for _, w := range workflows(t) {
		t.Run(w.file, func(t *testing.T) { checkedOut(w).requireNone(t) })
	}

	const job = "jobs:\n  a:\n    steps:\n"
	const script = "      - run: bash scripts/x.sh\n"
	const relocated = "      - {uses: actions/checkout@x, with: {path: pr}}\n"
	const inJS = "      - {uses: actions/github-script@x, with: {script: \"require('./scripts/x.cjs')\"}}\n"
	for _, c := range []struct{ name, steps, want string }{
		{"no checkout", script, "without a checkout"},
		{"no checkout, JavaScript", inJS, "without a checkout"},
		{"a checkout elsewhere", relocated + script, "not at the root"},
		{"a checkout elsewhere, JavaScript", relocated + inJS, "not at the root"},
	} {
		t.Run("control/"+c.name, func(t *testing.T) {
			checkedOut(parse(t, "x.yml", job+c.steps)).requireOne(t, c.want)
		})
	}
	assert.Empty(t, checkedOut(parse(t, "x.yml", job+relocated+"      - run: bash ${PR_TREE}/scripts/x.sh # not scripts/x.sh\n")))
	assert.Empty(t, checkedOut(parse(t, "x.yml", job+relocated+"      - uses: actions/checkout@x\n"+script)))
}

var (
	scriptPath = regexp.MustCompile("(?m)(?:^|[\\s;&|(\"'`/])(scripts/[\\w./-]+\\.(?:sh|cjs))")
	// rootScript is a path from the root of the workspace. In
	// ${PR_TREE}/scripts/x.sh a "/" is before it.
	rootScript = regexp.MustCompile("(?m)(?:^|[\\s;&|(\"'`])(?:\\./)?(scripts/[\\w./-]+)")
)

func checkedOut(w *workflow) problems {
	var p problems
	for _, j := range w.jobs() {
		checkouts, atRoot := j.checkouts(), false
		for _, s := range checkouts {
			atRoot = atRoot || strings.Trim(s.With["path"], "/") == ""
		}
		for _, s := range j.Steps {
			for _, body := range s.bodies() {
				if m := scriptPath.FindStringSubmatch(body); m != nil && len(checkouts) == 0 {
					p.add("%s: job %s runs %s without a checkout", w.file, j.id, m[1])
				}
				if m := rootScript.FindStringSubmatch(body); m != nil && len(checkouts) > 0 && !atRoot {
					p.add("%s: job %s runs %s, but its checkout is not at the root of the workspace", w.file, j.id, m[1])
				}
			}
		}
	}
	return p
}
