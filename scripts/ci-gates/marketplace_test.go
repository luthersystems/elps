// Copyright © 2026 The ELPS authors

package cigates

import (
	"maps"
	"os"
	"os/exec"
	"slices"
	"strings"
	"testing"

	"github.com/stretchr/testify/assert"
	"github.com/stretchr/testify/require"
)

const (
	onTag    = "github.event_name == 'push' && startsWith(github.ref, 'refs/tags/v')"
	onManual = "github.event_name == 'workflow_dispatch'"
)

// vscode-publish.yml publishes the VS Code extension for a version tag. A
// person can also start it by hand, but only to diagnose the Marketplace: that
// run must never build, publish or receive a secret (#638).
func TestManualRunCannotPublish(t *testing.T) {
	w := workflowNamed(t, "vscode-publish.yml")
	publishing(t, w).requireNone(t)

	publishJobs := []string{"publish-platform", "publish-universal"}
	tagJobs := append([]string{"tag-on-main", "build-binaries"}, publishJobs...)
	control := func(name string, change func(doc map[string]any)) {
		t.Run("control/"+name, func(t *testing.T) {
			require.NotEmpty(t, publishing(t, w.changed(t, change)), "the rule did not report the mistake")
		})
	}
	set := func(job, key string, value any) {
		control(job+" "+key, func(doc map[string]any) { put(at(t, doc, "jobs", job), key, value) })
	}
	secret := map[string]any{"VSCE_PAT": "${{ secrets.VSCE_PAT }}"}

	publishing(t, w.changed(t, func(map[string]any) {})).requireNone(t) // the change itself is not a problem
	for _, job := range tagJobs {
		for _, condition := range []any{nil, "always()", "startsWith(github.ref, 'refs/tags/v')"} {
			set(job, "if", condition)
		}
	}
	set("diagnose-marketplace", "env", secret)
	set("diagnose-marketplace", "permissions", map[string]any{"contents": "write"})
	set("diagnose-marketplace", "if", "always()")
	set("diagnose-marketplace", "needs", "publish-platform")
	for _, value := range []any{nil, map[string]any{"contents": "write"}, "write-all"} {
		control("workflow permissions", func(doc map[string]any) { put(doc, "permissions", value) })
	}
	for _, job := range tagJobs[1:] {
		set(job, "permissions", map[string]any{"contents": "write"})
		set(job, "permissions", map[string]any{"packages": "write"})
	}
	// Each job that publishes must wait for the check that the tag is on main.
	set("build-binaries", "needs", nil)
	for _, job := range publishJobs {
		set(job, "needs", "tag-on-main")
		set(job, "environment", nil)
		set(job, "permissions", map[string]any{"contents": "read"})
		set(job, "env", secret)
	}
	diagnostics := w.Jobs["diagnose-marketplace"].Concurrency
	for _, value := range []any{
		nil,
		map[string]any{"group": "${{ github.ref }}", "cancel-in-progress": true},
		map[string]any{"group": "elps-marketplace-readonly-diagnostics", "cancel-in-progress": false},
	} {
		set("diagnose-marketplace", "concurrency", value)
	}
	control("workflow concurrency", func(doc map[string]any) { doc["concurrency"] = diagnostics })
	for _, job := range tagJobs {
		set(job, "concurrency", diagnostics)
	}
	for job := range w.Jobs {
		set(job, "runs-on", "ubuntu-latest")
	}

	for _, c := range []struct{ name, old, with string }{
		{"publish without OIDC", "npx vsce publish --oidc", "npx vsce publish"},
		{"publish with a stored token", "npx vsce publish --oidc", `npx vsce publish -p "$VSCE_PAT"`},
		{"no check that the tag is on main", "git merge-base --is-ancestor", "true"},
		{"a loose check of the tag's name", "[1-9][0-9]*", "[0-9]+"},
		{"a diagnosis that publishes", "node scripts/marketplace-diagnostics.cjs", "npx vsce publish"},
	} {
		t.Run("control/"+c.name, func(t *testing.T) {
			require.NotEmpty(t, publishing(t, w.with(t, c.old, c.with)), "the rule did not report the mistake")
		})
	}
}

// put sets a key of a parsed file. nil removes the key.
func put(m map[string]any, key string, value any) {
	if value == nil {
		delete(m, key)
		return
	}
	m[key] = value
}

func publishing(t *testing.T, w *workflow) problems {
	t.Helper()
	var p problems
	readOnly := map[string]string{"contents": "read"}
	p.unless(assert.ObjectsAreEqual(triggers{"push": map[string]any{"tags": []any{"v*"}}, "workflow_dispatch": nil}, w.On),
		"it must start only for a version tag or by hand")
	ids := []string{"build-binaries", "diagnose-marketplace", "publish-platform", "publish-universal", "tag-on-main"}
	if got := slices.Sorted(maps.Keys(w.Jobs)); !slices.Equal(ids, got) {
		p.add("the jobs are %v, want %v", got, ids)
		return p
	}
	var token map[string]string
	p.unless(w.Permissions.Decode(&token) == nil && maps.Equal(token, readOnly), "the workflow's token must be read-only")
	p.unless(len(w.Env) == 0, "a variable of the workflow reaches every job")
	p.unless(w.Concurrency == nil, "a concurrency group of the workflow could cancel a release")
	for _, j := range w.jobs() {
		p.unless(slices.Equal(j.RunsOn, runner{linuxRunner}), "%s must run on %s", j.id, linuxRunner)
		for scope, level := range j.Permissions {
			// id-token is what Trusted Publishing signs in with.
			p.unless(level == "read" || level == "none" || scope == "id-token", "%s may write %s", j.id, scope)
		}
		if strings.HasPrefix(j.id, "publish-") {
			continue
		}
		_, signsIn := j.Permissions["id-token"]
		p.unless(!signsIn && j.Environment == "", "%s can sign in to the Marketplace", j.id)
	}
	for _, id := range []string{"tag-on-main", "build-binaries", "publish-platform", "publish-universal"} {
		p.unless(w.Jobs[id].If == onTag, "%s must run only for a version tag", id)
		p.unless(w.Jobs[id].Concurrency == nil, "a concurrency group could cancel %s", id)
	}
	p = append(p, tagOnMain(t, w)...)
	p = append(p, trustedPublishing(t, w)...)
	return append(p, diagnosis(t, w)...)
}

// tagOnMain: a tag publishes only when its commit is on main, and every job
// that publishes reaches that check through build-binaries.
func tagOnMain(t *testing.T, w *workflow) problems {
	t.Helper()
	var p problems
	gate := w.Jobs["tag-on-main"]
	p.unless(maps.Equal(gate.Permissions, map[string]string{"contents": "read"}), "tag-on-main must be read-only")
	p.unless(mentions(w.jobNode(t, gate.id), "secrets.") == 0, "tag-on-main receives a secret")
	p.unless(len(gate.checkouts()) == 1 && gate.checkouts()[0] == gate.Steps[0] && gate.Steps[0].With["fetch-depth"] == "0",
		"tag-on-main must first check out the whole history")
	script := gate.Steps[len(gate.Steps)-1].Run
	for _, command := range []string{
		`[[ "$GITHUB_REF" =~ ^refs/tags/v(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)$ ]]`,
		`git fetch origin main`,
		`git merge-base --is-ancestor "$GITHUB_SHA" origin/main`,
	} {
		p.unless(strings.Contains(script, command), "tag-on-main does not run %s", command)
	}
	for id, need := range map[string]string{
		"build-binaries": gate.id, "publish-platform": "build-binaries", "publish-universal": "build-binaries",
	} {
		p.unless(slices.Equal(w.Jobs[id].Needs, names{need}), "%s must need %s", id, need)
	}
	return p
}

// trustedPublishing: the Marketplace trusts this repository, this workflow and
// this environment (`vsce publish --oidc`). So no job needs a stored secret, and
// none may have one.
func trustedPublishing(t *testing.T, w *workflow) problems {
	t.Helper()
	var p problems
	for _, id := range []string{"publish-platform", "publish-universal"} {
		j := w.Jobs[id]
		p.unless(j.Environment == "vscode-marketplace", "%s must use the environment vscode-marketplace", id)
		p.unless(maps.Equal(j.Permissions, map[string]string{"contents": "read", "id-token": "write"}), "%s has other permissions", id)
		p.unless(mentions(w.jobNode(t, id), "secrets.") == 0, "%s receives a secret", id)
		p.unless(!anyUses(j, "azure/login@"), "%s signs in to Azure", id)
		publish := j.running("vsce publish")
		if len(publish) != 1 {
			p.add("%s must publish in one step", id)
			continue
		}
		run := publish[0].Run
		p.unless(strings.HasSuffix(strings.TrimSpace(run), " --oidc"), "%s must publish with --oidc", id)
		p.unless(!strings.Contains(run, " -p ") && !strings.Contains(run, "--pat"), "%s publishes with a stored token", id)
	}
	return p
}

// diagnosis compares the whole job: any step that is added to it runs with a
// person's click and no review.
func diagnosis(t *testing.T, w *workflow) problems {
	t.Helper()
	var p problems
	j := w.Jobs["diagnose-marketplace"]
	p.unless(j.If == onManual, "diagnose-marketplace must run only by hand")
	p.unless(maps.Equal(j.Permissions, map[string]string{"contents": "read"}), "diagnose-marketplace must be read-only")
	p.unless(j.Timeout == "3", "diagnose-marketplace must stop after 3 minutes")
	// A second diagnosis replaces the first. The group is its own, so that it
	// cannot cancel a release.
	p.unless(assert.ObjectsAreEqual(map[string]any{"group": "elps-marketplace-readonly-diagnostics", "cancel-in-progress": true}, j.Concurrency),
		"diagnose-marketplace has another concurrency group")
	p.unless(j.Strategy == nil && len(j.Env) == 0 && len(j.Needs) == 0, "diagnose-marketplace has a matrix, a variable or a needed job")
	p.unless(mentions(w.jobNode(t, j.id), "secrets.") == 0, "diagnose-marketplace receives a secret")
	want := []step{
		{Uses: "actions/checkout@", With: map[string]string{"persist-credentials": "false"}},
		{Uses: "actions/setup-node@", With: map[string]string{"node-version": "22"}},
		{Run: "npm ci --ignore-scripts --no-audit --no-fund", WorkingDirectory: "editors/vscode"},
		{Run: "node --test scripts/marketplace-sdk.test.cjs"},
		{Run: "node scripts/marketplace-diagnostics.cjs"},
	}
	if len(j.Steps) != len(want) {
		p.add("diagnose-marketplace has %d steps, want %d", len(j.Steps), len(want))
		return p
	}
	for i, s := range j.Steps {
		action, _, _ := strings.Cut(s.Uses, "@")
		p.unless((s.Uses == "" || action+"@" == want[i].Uses) && s.Run == want[i].Run && maps.Equal(s.With, want[i].With) &&
			s.WorkingDirectory == want[i].WorkingDirectory && len(s.Env) == 0, "step %d of diagnose-marketplace changed", i+1)
	}
	return p
}

// ci-gates-test.sh runs the tests of the diagnostic script only where Node is
// installed. The branch must say that it skipped them, and must not turn a
// failed run into a skip.
func TestDiagnosticsTestsSkipOnlyWithoutNode(t *testing.T) {
	source := read(t, "scripts/ci-gates-test.sh")
	helper := between(t, source, "assert_exit() {", "\n}\n")
	branch := between(t, source, "if command -v node >/dev/null 2>&1; then\n\tassert_exit 0 \"Marketplace diagnostics", "\nfi\n")
	require.Contains(t, branch, "marketplace-diagnostics.test.cjs")
	script := "fail=0\nok() { :; }\nbad() { fail=1; }\n" + helper + branch + "exit \"$fail\"\n"
	run := func(path, scripts string) (string, error) {
		bash, err := exec.LookPath("bash")
		require.NoError(t, err)
		cmd := exec.CommandContext(t.Context(), bash, "-c", script) //nolint:gosec // G204: a part of a script of this repository
		cmd.Env = append(os.Environ(), "PATH="+path, "SCRIPT_DIR="+scripts)
		out, err := cmd.CombinedOutput()
		return string(out), err
	}
	const skipped = "SKIP  node not installed"
	out, err := run("", repoPath("scripts"))
	require.NoError(t, err, out)
	assert.Contains(t, out, skipped)

	if _, err = exec.LookPath("node"); err != nil {
		t.Skip("node is not installed")
	}
	out, err = run(os.Getenv("PATH"), t.TempDir())
	require.Error(t, err, out)
	assert.NotContains(t, out, skipped)
}

// between returns the text from start up to and including end.
func between(t *testing.T, text, start, end string) string {
	t.Helper()
	_, after, ok := strings.Cut(text, start)
	require.True(t, ok, "%q is not there", start)
	body, _, ok := strings.Cut(after, end)
	require.True(t, ok, "%q does not follow %q", end, start)
	return start + body + end
}
