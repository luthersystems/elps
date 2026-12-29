// Copyright © 2026 The ELPS authors

package cigates

import (
	"fmt"
	"os"
	"os/exec"
	"regexp"
	"slices"
	"strconv"
	"strings"
	"testing"

	"github.com/stretchr/testify/assert"
	"github.com/stretchr/testify/require"
)

// Branch protection matches a required check by name. To require each job, one
// would have to edit the repository's settings for every job that is added,
// renamed or sharded. One that is forgotten is unguarded, and a required name
// that no longer reports blocks every pull request. So each workflow that runs
// on pull requests has one job with the fixed name "Required: <area>" that
// needs all the others, and only that name is in branch protection.
const (
	aggregatePrefix = "Required:"
	aggregateScript = "scripts/require-jobs-succeeded.sh"
	docsOnlyScript  = "scripts/docs-only-changes.sh"

	// heavyCondition is the only condition that a job of these workflows may
	// have. The aggregate excuses every skipped job on a docs-only pull request,
	// so another condition could skip a job for a reason that has nothing to do
	// with docs. With always() or ||, a job would run after `changes` failed.
	heavyCondition = "needs.changes.outputs.docs_only != 'true'"

	// minAggregates is the number of these workflows: elps.yml, fuzz.yml,
	// tree-sitter.yml and benchmark.yml. Fewer means that the search broke.
	minAggregates = 4
)

// calledAggregates are the workflows that only call a reusable workflow of the
// organization. Their required check is the aggregate in the called workflow,
// and one here would be a second required check over the same job. The files
// are listed, so that a new workflow cannot leave out its aggregate by being a
// call.
var calledAggregates = map[string]string{
	"quality.yml":  "quality / result",
	"security.yml": "security / result",
}

// dependabotAutomation approves and merges, and tests nothing. It runs on
// pull_request only because GitHub blocks pull_request_target on public
// repositories. Its job is skipped on every pull request but Dependabot's, so
// an aggregate there could only block the pull requests of people.
const dependabotAutomation = "dependabot-automerge.yml"

func (w *workflow) aggregates() []*job {
	var found []*job
	for _, j := range w.jobs() {
		if strings.HasPrefix(j.Name, aggregatePrefix) {
			found = append(found, j)
		}
	}
	return found
}

// aggregated returns the workflows that have the one aggregate they should.
func aggregated(all []*workflow) []*workflow {
	return slices.DeleteFunc(slices.Clone(all), func(w *workflow) bool {
		return !w.onPullRequest() || len(w.aggregates()) != 1
	})
}

func TestRequiredChecksCoverEveryJob(t *testing.T) {
	all := workflows(t)
	assert.GreaterOrEqual(t, len(aggregated(all)), minAggregates, "the search for aggregates is broken")
	for _, w := range all {
		t.Run(w.file, func(t *testing.T) { requiredCheck(w).requireNone(t) })
	}

	const header = "on: pull_request\njobs:\n  a: {steps: []}\n"
	const covered = "on: pull_request\njobs:\n  a: {steps: []}\n  r: {name: 'Required: x', if: always(), needs: a}\n"
	requiredCheck(parse(t, "x.yml", covered)).requireNone(t)
	requiredCheck(parse(t, "x.yml", "on: push\njobs:\n  a: {steps: []}\n")).requireNone(t)
	for _, c := range []struct{ name, file, source, want string }{
		{"no aggregate", "x.yml", header, "no fixed-name"},
		{"two aggregates", "x.yml", covered + "  s: {name: 'Required: y', if: always(), needs: [a, r]}\n", "more than one"},
		{"a job that it does not need", "x.yml", covered + "  b: {steps: []}\n", "does not need [b]"},
		{"not run after a failure", "x.yml", strings.Replace(covered, "if: always(), ", "", 1), "lacks `if: always()`"},
		{"a name that changes", "x.yml", strings.Replace(covered, "Required: x", "Required: ${{ matrix.x }}", 1), "must be fixed"},
		{"a path filter", "x.yml", strings.Replace(covered, "on: pull_request", "on: {pull_request: {paths: [a]}}", 1), "path-filtered"},
		{"steps beside a call", "quality.yml", header, "outside the called workflow's aggregate"},
	} {
		t.Run("control/"+c.name, func(t *testing.T) {
			requiredCheck(parse(t, c.file, c.source)).requireOne(t, c.want)
		})
	}
	automation := workflowNamed(t, dependabotAutomation)
	for _, c := range []struct{ name, key, value, want string }{
		{"an aggregate", "name", "Required: x", "is an aggregate"},
		{"any actor", "if", "always()", "does not require"},
		{"a checkout", "uses", "actions/checkout@x", "checks out"},
	} {
		t.Run("control/automation with "+c.name, func(t *testing.T) {
			requiredCheck(automation.changed(t, func(doc map[string]any) {
				for _, j := range doc["jobs"].(map[string]any) { //nolint:forcetypeassert // the file parsed as a workflow
					j := j.(map[string]any) //nolint:forcetypeassert // as above
					if c.key == "uses" {
						j["steps"] = []any{map[string]any{"uses": c.value}}
					} else {
						j[c.key] = c.value
					}
				}
			})).requireOne(t, c.want)
		})
	}
}

func requiredCheck(w *workflow) problems {
	var p problems
	if !w.onPullRequest() {
		return nil // only a check on a pull request can be a required one
	}
	if check, ok := calledAggregates[w.file]; ok {
		for _, j := range w.jobs() {
			p.unless(j.Uses != "", "%s: job %s runs steps here, outside the called workflow's aggregate %q", w.file, j.id, check)
		}
		return p
	}
	if w.file == dependabotAutomation {
		// The exemption holds only while the file stays safe to run with a
		// write token. A checkout would run the code of the new dependency
		// version with that token.
		for _, j := range w.jobs() {
			p.unless(!strings.HasPrefix(j.Name, aggregatePrefix), "%s: job %s is an aggregate", w.file, j.id)
			p.unless(strings.Contains(j.If, "github.actor == 'dependabot[bot]'"),
				"%s: the condition of job %s does not require github.actor == 'dependabot[bot]'", w.file, j.id)
			p.unless(len(j.checkouts()) == 0, "%s: job %s checks out the pull request", w.file, j.id)
		}
		return p
	}

	aggregates := w.aggregates()
	switch len(aggregates) {
	case 0:
		p.add("%s: no fixed-name %q job, so no required check covers its jobs", w.file, aggregatePrefix+" ...")
		return p
	case 1:
	default:
		p.add("%s: more than one %q job", w.file, aggregatePrefix+" ...")
		return p
	}
	a := aggregates[0]
	// A workflow with a path filter does not start on a pull request that
	// changes nothing in the filter. A required check that never reports blocks
	// the pull request for good.
	filters, _ := w.On["pull_request"].(map[string]any)
	p.unless(filters["paths"] == nil && filters["paths-ignore"] == nil,
		"%s: has an aggregate, but its pull_request trigger is path-filtered, so the required check does not always report", w.file)
	p.unless(!strings.Contains(a.Name, "${{"), "%s: the name %q is interpolated; the name of a required check must be fixed", w.file, a.Name)
	var missing []string
	for _, j := range w.jobs() {
		if j != a && !slices.Contains(a.Needs, j.id) {
			missing = append(missing, j.id)
		}
	}
	p.unless(len(missing) == 0, "%s: %q does not need %v, so they can fail while it passes", w.file, a.Name, missing)
	// Without always(), a failed job skips the aggregate, and GitHub counts a
	// skipped required check as passed.
	p.unless(strings.Contains(a.If, "always()"), "%s: %q lacks `if: always()`, so a failed job skips it", w.file, a.Name)
	return p
}

var (
	allResults = regexp.MustCompile(`(?i)join\s*\(\s*needs\.\*\.results?\b`)
	anyResult  = regexp.MustCompile(`(?i)needs\.[\w*-]+\.results?\b`)
)

// The decision of an aggregate must be the script that ci-gates-test.sh tests.
// Four workflows once had their own copy of it. When the script was fixed to
// fail on empty results, the three copies went on to pass (#485, #493).
func TestAggregatesUseTheTestedScript(t *testing.T) {
	all := aggregated(workflows(t))
	require.GreaterOrEqual(t, len(all), minAggregates, "the search for aggregates is broken")
	for _, w := range all {
		t.Run(w.file, func(t *testing.T) { delegates(t, w).requireNone(t) })
	}

	const call = "run: bash " + aggregateScript
	inline := func(body string) string { return "run: |\n          " + strings.ReplaceAll(body, "\n", "\n          ") }
	const loop = "rc=0\nfor r in ${RESULTS}; do [ \"$r\" = success ] || rc=1; done\nexit \"$rc\""
	const joined = "${{ join(needs.*.result, ' ') }}"
	elps, fuzz := workflowNamed(t, "elps.yml"), workflowNamed(t, "fuzz.yml")
	// The copy that #493 removed.
	delegates(t, elps.with(t, call, inline(loop))).requireOne(t, "inlines the check")
	// The same mistake without join(), which only running it can find.
	one := fuzz.with(t, joined, "${{ needs.fuzz.result }}")
	delegates(t, one.with(t, call, inline(loop))).requireOne(t, "passes with empty results")
	delegates(t, one.with(t, call, inline("[ \"${RESULTS-success}\" = success ]"))).requireOne(t, "passes with unset results")
	delegates(t, one.with(t, call, inline("exit 1"))).requireOne(t, "fails when every job succeeded")
	delegates(t, one.with(t, call, inline("[ \"$RESULTS\" = success ]"))).requireNone(t)
	// A comment that names the script does not run it.
	delegates(t, one.with(t, call, inline("# "+aggregateScript+"\n"+loop))).requireOne(t, "passes with empty results")
	delegates(t, elps.with(t, joined, "none").with(t, call, "run: true")).requireOne(t, "reads no result")
}

func delegates(t *testing.T, w *workflow) problems {
	t.Helper()
	var p problems
	for _, a := range w.aggregates() {
		decided := false
		for _, s := range a.Steps {
			if strings.Contains(withoutComments(s.Run), aggregateScript) {
				decided = true
				continue
			}
			var results []string
			all := false
			for name, value := range s.Env {
				if anyResult.MatchString(value) {
					results = append(results, name)
					all = all || allResults.MatchString(value)
				}
			}
			if s.Run == "" || len(results) == 0 {
				continue
			}
			decided = true
			if all {
				p.add("%s: %q inlines the check of every job's result; run %s instead", w.file, a.Name, aggregateScript)
				continue
			}
			passes := func(value *string) bool {
				env := map[string]*string{}
				for _, name := range results {
					env[name] = value
				}
				return bash(t, s.Run, env)
			}
			empty, success := "", "success"
			p.unless(!passes(&empty), "%s: %q passes with empty results, so it can pass and have checked nothing", w.file, a.Name)
			p.unless(!passes(nil), "%s: %q passes with unset results, so it can pass and have checked nothing", w.file, a.Name)
			p.unless(passes(&success), "%s: %q fails when every job succeeded", w.file, a.Name)
		}
		p.unless(decided, "%s: %q reads no result of another job", w.file, a.Name)
	}
	return p
}

// bash says whether a script exits 0. A nil value unsets the variable, also
// when the test itself runs with it.
func bash(t *testing.T, script string, env map[string]*string) bool {
	t.Helper()
	cmd := exec.CommandContext(t.Context(), "bash", "-c", script) //nolint:gosec // G204: a script of this repository
	cmd.Dir = repoPath("")
	cmd.Env = slices.DeleteFunc(os.Environ(), func(kv string) bool {
		name, _, _ := strings.Cut(kv, "=")
		_, ok := env[name]
		return ok
	})
	for name, value := range env {
		if value != nil {
			cmd.Env = append(cmd.Env, name+"="+*value)
		}
	}
	out, err := cmd.CombinedOutput()
	var exit *exec.ExitError
	if err != nil {
		require.ErrorAs(t, err, &exit)
		// 126 and up: bash could not run it, or a signal stopped it. That is
		// not a verdict of the script.
		require.Less(t, exit.ExitCode(), 126, "%s", out)
		require.NotEqual(t, -1, exit.ExitCode(), "%s", out)
	}
	return err == nil
}

// A pull request that changes only documentation skips the heavy jobs, and the
// aggregate accepts that skip. This is the one place where a skipped job counts
// as passed, so the test runs each aggregate's real script with what its step
// passes to it, for each way that a run can go.
func TestDocsOnlySkipsAreSafe(t *testing.T) {
	all := aggregated(workflows(t))
	require.GreaterOrEqual(t, len(all), minAggregates, "the search for aggregates is broken")
	for _, w := range all {
		t.Run(w.file, func(t *testing.T) { docsOnlyWiring(t, w).requireNone(t) })
	}

	elps := workflowNamed(t, "elps.yml")
	for _, c := range []struct{ name, old, with, want string }{
		{"a heavy job that always runs", "    if: " + heavyCondition, "    if: always() && " + heavyCondition, "has the condition"},
		{"a constant output", "docs_only: ${{ steps.classify.outputs.docs_only }}", "docs_only: 'true'", "docs_only output of the changes job"},
		{"no DOCS_ONLY", "DOCS_ONLY: ${{ needs.changes.outputs.docs_only }}\n", "OTHER: ${{ github.event_name }}\n", "docs-only pull request, heavy jobs skipped"},
		{"an unknown value", "DOCS_ONLY: ${{ needs.changes.outputs.docs_only }}\n", "DOCS_ONLY: ${{ inputs.docs }}\n", "does not know"},
		{"a shallow checkout", "fetch-depth: 2", "fetch-depth: 1", "fetch-depth"},
		{"no classifier", "run: bash " + docsOnlyScript, "run: true", "does not run " + docsOnlyScript},
		{"a condition on changes", "  changes:\n", "  changes:\n    if: github.event_name == 'push'\n", "changes job has a condition"},
		{"a heavy job that does not need changes", "needs: [changes]\n    if: " + heavyCondition, "if: " + heavyCondition, "does not need changes"},
	} {
		t.Run("control/"+c.name, func(t *testing.T) {
			docsOnlyWiring(t, elps.with(t, c.old, c.with)).requireOne(t, c.want)
		})
	}
}

func docsOnlyWiring(t *testing.T, w *workflow) problems {
	t.Helper()
	changes := w.Jobs["changes"]
	if changes == nil {
		return problems{w.file + ": no changes job"}
	}
	p := changesJob(w, changes)
	a := w.aggregates()[0]
	var heavy, others []string
	for _, j := range w.jobs() {
		if j == a || j == changes {
			continue
		}
		switch strings.TrimSpace(j.If) {
		case "":
			others = append(others, j.id)
		case heavyCondition:
			heavy = append(heavy, j.id)
			p.unless(slices.Contains(j.Needs, "changes"), "%s: job %s reads docs_only but does not need changes", w.file, j.id)
		default:
			others = append(others, j.id)
			p.add("%s: job %s has the condition %q; the only one allowed is %q", w.file, j.id, j.If, heavyCondition)
		}
	}
	deciding := a.running(aggregateScript)
	if len(deciding) != 1 {
		p.add("%s: %q does not run %s once", w.file, a.Name, aggregateScript)
		return p
	}

	for _, c := range []struct {
		name                     string
		changes, heavy, other    string
		docsOnly, event          string
		passes, needsHeavy, need bool
	}{
		{name: "docs-only pull request, heavy jobs skipped", heavy: "skipped", docsOnly: "true", passes: true},
		{name: "code pull request, every job passed", heavy: "success", docsOnly: "false", passes: true},
		{name: "code pull request, a heavy job failed", heavy: "failure", docsOnly: "false", needsHeavy: true},
		{name: "code pull request, a heavy job cancelled", heavy: "cancelled", docsOnly: "false", needsHeavy: true},
		{name: "docs-only pull request, another job failed", heavy: "skipped", other: "failure", docsOnly: "true", need: true},
		{name: "the changes job failed", changes: "failure", heavy: "skipped"},
		{name: "a push cannot skip", heavy: "skipped", docsOnly: "true", event: "push", needsHeavy: true},
	} {
		if c.needsHeavy && len(heavy) == 0 || c.need && len(others) == 0 {
			continue // there is no job that could fail like this
		}
		or := func(value, otherwise string) string {
			if value == "" {
				return otherwise
			}
			return value
		}
		results := map[string]string{"changes": or(c.changes, "success")}
		for _, id := range heavy {
			results[id] = c.heavy
		}
		for _, id := range others {
			results[id] = or(c.other, "success")
		}
		env, err := aggregateEnv(a, deciding[0], results, c.docsOnly, or(c.event, "pull_request"))
		if err != nil {
			p.add("%s: %v", w.file, err)
			break
		}
		p.unless(bash(t, read(t, aggregateScript), env) == c.passes, "%s: %s: %q must pass: %v", w.file, c.name, a.Name, c.passes)
	}
	return p
}

// changesJob checks the job that says whether a pull request changes only
// documentation. An output that did not come from the script could skip the
// heavy jobs on a code change.
func changesJob(w *workflow, changes *job) problems {
	var p problems
	p.unless(changes.If == "", "%s: the changes job has a condition; it must run on every event", w.file)
	classify := changes.running(docsOnlyScript)
	if len(classify) != 1 {
		p.add("%s: the changes job does not run %s once", w.file, docsOnlyScript)
	} else {
		want := fmt.Sprintf("${{ steps.%s.outputs.docs_only }}", classify[0].ID)
		got := strings.TrimSpace(changes.Outputs["docs_only"])
		p.unless(classify[0].ID != "" && got == want, "%s: the docs_only output of the changes job is %q, not that of the step that runs the script", w.file, got)
	}
	// The script compares the merge commit with its first parent.
	p.unless(len(changes.checkouts()) > 0, "%s: the changes job has no checkout", w.file)
	for _, s := range changes.checkouts() {
		depth, err := strconv.Atoi(s.With["fetch-depth"])
		p.unless(err == nil && (depth == 0 || depth >= 2), "%s: the checkout of the changes job needs a fetch-depth of 2 or more, or 0", w.file)
	}
	return p
}

// aggregateEnv returns the variables that the step of an aggregate sets, for a
// run with these results. It returns an error for an expression that it does
// not know, because a guess could make the simulation pass.
func aggregateEnv(a *job, s *step, results map[string]string, docsOnly, event string) (map[string]*string, error) {
	env := map[string]*string{"RESULTS": nil, "DOCS_ONLY": nil, "EVENT_NAME": nil}
	for name, text := range s.Env {
		inner := strings.TrimSpace(strings.TrimSuffix(strings.TrimPrefix(text, "${{"), "}}"))
		var value string
		switch inner {
		case "join(needs.*.result, ' ')":
			var all []string
			for _, id := range a.Needs {
				all = append(all, results[id])
			}
			value = strings.Join(all, " ")
		case "needs.changes.outputs.docs_only":
			value = docsOnly
		case "github.event_name":
			value = event
		default:
			return nil, fmt.Errorf("%q sets %s to %s, which this test does not know", a.Name, name, text)
		}
		env[name] = &value
	}
	return env, nil
}
