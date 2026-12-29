// Copyright © 2026 The ELPS authors

package cigates

import (
	"regexp"
	"strings"
	"testing"

	"github.com/stretchr/testify/assert"
	"github.com/stretchr/testify/require"
)

// The toolchain line of go.mod is the one place that names the Go version. The
// workflows (go-version-file) and the session-start hook read it. A second copy
// fails here even when it is right, because it would be forgotten in the next
// upgrade.
//
// scripts/cloud-web-setup.sh has the one copy that must exist: it runs before
// the repository is cloned.
func TestGoVersionIsOnlyInGoMod(t *testing.T) {
	version := toolchain(read(t, "go.mod"))
	require.NotEmpty(t, version, "go.mod must have exactly one toolchain line")
	for _, w := range workflows(t) {
		t.Run(w.file, func(t *testing.T) { goVersion(w).requireNone(t) })
	}
	hook := regexp.MustCompile(`(?m)^\s*GO_TOOLCHAIN="?go[0-9]`)
	assert.NotRegexp(t, hook, read(t, ".claude/hooks/session-start.sh"), "the hook has its own Go version; read go.mod")
	assert.Equal(t, []string{version}, setupVersions(read(t, "scripts/cloud-web-setup.sh")),
		"GO_VERSION in cloud-web-setup.sh is not the toolchain of go.mod")

	const step = "jobs:\n  a:\n    steps:\n      - with: "
	goVersion(parse(t, "x.yml", step+"{go-version: '1.26.8'}\n")).requireOne(t, "go-version: 1.26.8")
	goVersion(parse(t, "x.yml", step+"{go-version-file: .go-version}\n")).requireOne(t, "go-version-file: .go-version")
	goVersion(parse(t, "x.yml", "jobs:\n  a:\n    uses: x\n    with: {go-version: '1.26.8'}\n")).requireOne(t, "go-version: 1.26.8")
	goVersion(parse(t, "x.yml", "env: {GO_VERSION: '1.26.8'}\n")).requireOne(t, "GO_VERSION")
	goVersion(parse(t, "x.yml", step+"{go-version: stable}\n")).requireNone(t)
	goVersion(parse(t, "x.yml", step+"{go-version-file: pr/go.mod}\n")).requireNone(t)
	assert.Regexp(t, hook, "GO_TOOLCHAIN=\"go1.26.8\"\n")
	assert.Equal(t, []string{"1.99.0"}, setupVersions("GO_VERSION=1.99.0   # copy\n"))
	assert.Empty(t, toolchain("module x\n\ngo 1.26.0\n"))
}

func toolchain(gomod string) string {
	m := regexp.MustCompile(`(?m)^toolchain go([0-9][0-9.]*)`).FindAllStringSubmatch(gomod, -1)
	if len(m) != 1 {
		return ""
	}
	return m[0][1]
}

func setupVersions(script string) []string {
	var found []string
	for _, m := range regexp.MustCompile(`(?m)^GO_VERSION=(\S+)`).FindAllStringSubmatch(script, -1) {
		found = append(found, m[1])
	}
	return found
}

func goVersion(w *workflow) problems {
	var p problems
	p.unless(mentions(&w.root, "GO_VERSION") == 0, "%s has GO_VERSION; use go-version-file", w.file)
	for _, j := range w.jobs() {
		// A job that calls a reusable workflow gives it the version directly.
		inputs := []map[string]string{j.With}
		for _, s := range j.Steps {
			inputs = append(inputs, s.With)
		}
		for _, with := range inputs {
			version, file := with["go-version"], with["go-version-file"]
			p.unless(version == "" || version == "stable" || version == "oldstable",
				"%s: job %s has go-version: %s; use go-version-file", w.file, j.id, version)
			p.unless(file == "" || file == "go.mod" || strings.HasSuffix(file, "/go.mod"),
				"%s: job %s has go-version-file: %s, which is not a go.mod", w.file, j.id, file)
		}
	}
	return p
}

// CI tests elps on both JSON engines of Go (#928, "JSON engine" in AGENTS.md):
// v2, the default, everywhere, and v1 in one job. No other place may choose an
// engine, so that no job changes engine by accident and the v1 job cannot go
// away.
func TestOneJobRunsOnJSONv1(t *testing.T) {
	for _, w := range workflows(t) {
		t.Run(w.file, func(t *testing.T) { jsonEngine(t, w).requireNone(t) })
	}

	elps := workflowNamed(t, "elps.yml")
	const job = "jobs:\n  a:\n"
	for _, c := range []struct{ name, source string }{
		{"the workflow", "env: {GOEXPERIMENT: nojsonv2}\n"},
		{"the workflow, empty", "env: {GOEXPERIMENT: ''}\n"},
		{"a job", job + "    env: {GOEXPERIMENT: nojsonv2}\n"},
		{"a container", job + "    container: {image: x, env: {GOEXPERIMENT: nojsonv2}}\n"},
		{"a step", job + "    steps: [{run: x, env: {GOEXPERIMENT: nojsonv2}}]\n"},
		{"a script", job + "    steps: [{run: GOEXPERIMENT=nojsonv2 go test}]\n"},
		{"make", job + "    steps: [{run: make JSON_ENGINE=v1 fuzz}]\n"},
		{"the v1 job of another workflow", "jobs:\n  json-v1:\n    env: {GOEXPERIMENT: nojsonv2}\n"},
	} {
		t.Run("control/"+c.name, func(t *testing.T) {
			jsonEngine(t, parse(t, "x.yml", c.source)).requireOne(t, "chooses a JSON engine")
		})
	}
	jsonEngine(t, elps.with(t, "\n  json-v1:\n", "\n  other:\n")).requireOne(t, "no json-v1 job")
	jsonEngine(t, elps.with(t, "\n  build-windows:\n", "\n  build-windows:\n    env: {GOEXPERIMENT: nojsonv2}\n")).
		requireOne(t, "chooses a JSON engine")
	for name, change := range map[string]func(job map[string]any){
		"without the engine":     func(j map[string]any) { delete(j, "env") },
		"with the other engine":  func(j map[string]any) { j["env"] = map[string]any{"GOEXPERIMENT": "jsonv2"} },
		"without its test steps": func(j map[string]any) { j["steps"] = []any{map[string]any{"uses": "actions/setup-go@x"}} },
		"without Go":             func(j map[string]any) { j["steps"] = []any{map[string]any{"run": "make JSON_ENGINE=v1 test"}} },
	} {
		t.Run("control/v1 job "+name, func(t *testing.T) {
			jsonEngine(t, elps.changed(t, func(doc map[string]any) {
				change(at(t, doc, "jobs", "json-v1"))
			})).requireOne(t, "json-v1 must")
		})
	}
}

// at returns a map inside a parsed file.
func at(t *testing.T, doc map[string]any, path ...string) map[string]any {
	t.Helper()
	for _, key := range path {
		next, ok := doc[key].(map[string]any)
		require.True(t, ok, "%v is not there", path)
		doc = next
	}
	return doc
}

func jsonEngine(t *testing.T, w *workflow) problems {
	t.Helper()
	choices := func(text string) int { return mentions(&w.root, text) }
	experiment, engine := choices("GOEXPERIMENT"), choices("JSON_ENGINE=")
	var p problems
	if w.file == "elps.yml" {
		v1 := w.Jobs["json-v1"]
		if v1 == nil {
			p.add("elps.yml has no json-v1 job, so CI does not test the JSON v1 engine")
			return p
		}
		p.unless(v1.Env["GOEXPERIMENT"] == "nojsonv2", "json-v1 must set GOEXPERIMENT: nojsonv2")
		p.unless(anyUses(v1, "actions/setup-go@"), "json-v1 must set up Go")
		p.unless(len(v1.running("make JSON_ENGINE=v1 test")) > 0, "json-v1 must run make JSON_ENGINE=v1 test")
		// The variable of that job is the one allowed choice. Its steps may
		// pass JSON_ENGINE to make.
		if _, ok := v1.Env["GOEXPERIMENT"]; ok {
			experiment--
		}
		engine -= mentions(w.jobNode(t, "json-v1"), "JSON_ENGINE=")
	}
	p.unless(experiment == 0 && engine == 0, "%s chooses a JSON engine outside the job json-v1 of elps.yml", w.file)
	return p
}

func anyUses(j *job, action string) bool {
	for _, s := range j.Steps {
		if strings.HasPrefix(s.Uses, action) {
			return true
		}
	}
	return false
}
