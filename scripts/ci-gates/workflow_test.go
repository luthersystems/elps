// Copyright © 2026 The ELPS authors

package cigates

import (
	"maps"
	"os"
	"path/filepath"
	"regexp"
	"slices"
	"strings"
	"testing"

	"github.com/stretchr/testify/require"
	"gopkg.in/yaml.v3"
)

// workflow is what these tests read of a workflow file.
type workflow struct {
	On          triggers
	Permissions yaml.Node
	Concurrency any
	Env         map[string]string
	Jobs        map[string]*job
	file        string // its name under .github/workflows
	source      string
	Name        string
	root        yaml.Node
}

type job struct {
	Permissions map[string]string
	Concurrency any
	Strategy    any
	Env         map[string]string
	Outputs     map[string]string
	With        map[string]string // the inputs of a reusable workflow
	id          string
	Name        string
	If          string
	Uses        string // of a reusable workflow
	Environment string
	Timeout     string `yaml:"timeout-minutes"`
	Needs       names
	RunsOn      runner `yaml:"runs-on"`
	Steps       []*step
}

type step struct {
	Env              map[string]string
	With             map[string]string
	ID               string
	Name             string
	Uses             string
	Run              string
	WorkingDirectory string `yaml:"working-directory"`
}

// triggers are the events that start a workflow, with their filters.
type triggers map[string]any

// UnmarshalYAML reads the three forms of `on:`: an event, a list and a map.
func (on *triggers) UnmarshalYAML(node *yaml.Node) error {
	if node.Kind == yaml.MappingNode {
		return node.Decode((*map[string]any)(on))
	}
	var events names
	if err := node.Decode(&events); err != nil {
		return err
	}
	*on = triggers{}
	for _, event := range events {
		(*on)[event] = nil
	}
	return nil
}

// names is a list that YAML may write as one name.
type names []string

// UnmarshalYAML reads both forms.
func (n *names) UnmarshalYAML(node *yaml.Node) error {
	if node.Kind == yaml.ScalarNode {
		*n = names{node.Value}
		return nil
	}
	return node.Decode((*[]string)(n))
}

// runner is the labels of `runs-on:`.
type runner []string

// UnmarshalYAML reads a label, a list and the group form. A group without
// labels becomes a label that is not standard, because nothing here can say
// which runners the group has.
func (r *runner) UnmarshalYAML(node *yaml.Node) error {
	if node.Kind != yaml.MappingNode {
		return (*names)(r).UnmarshalYAML(node)
	}
	var group struct{ Labels names }
	if err := node.Decode(&group); err != nil {
		return err
	}
	*r = runner(group.Labels)
	if len(*r) == 0 {
		*r = runner{"<group>"}
	}
	return nil
}

// workflows returns every workflow. A file that does not parse fails the test,
// because a rule that left it out would pass.
func workflows(t *testing.T) []*workflow {
	t.Helper()
	files, err := filepath.Glob(repoPath(".github/workflows/*.y*ml"))
	require.NoError(t, err)
	require.NotEmpty(t, files, "no workflow files found")
	all := make([]*workflow, len(files))
	for i, path := range files {
		b, err := os.ReadFile(path) //nolint:gosec // G304: a workflow of this repository
		require.NoError(t, err)
		all[i] = parse(t, filepath.Base(path), string(b))
	}
	return all
}

// workflowNamed returns the workflow in a file.
func workflowNamed(t *testing.T, file string) *workflow {
	t.Helper()
	return parse(t, file, read(t, ".github/workflows/"+file))
}

func parse(t *testing.T, file, source string) *workflow {
	t.Helper()
	w := &workflow{file: file, source: source}
	require.NoError(t, yaml.Unmarshal([]byte(source), &w.root), file)
	require.NoError(t, w.root.Decode(w), file)
	for id, j := range w.Jobs {
		require.NotNil(t, j, "%s: job %s is empty", file, id)
		j.id = id
		if j.Name == "" {
			j.Name = id // as GitHub does
		}
	}
	return w
}

// with returns the workflow with one change to its text.
func (w *workflow) with(t *testing.T, old, text string) *workflow {
	t.Helper()
	return parse(t, w.file, replace(t, w.source, old, text))
}

// changed returns the workflow with a change to its parsed content, for a
// mistake that is easier to say as a key than as text.
func (w *workflow) changed(t *testing.T, change func(doc map[string]any)) *workflow {
	t.Helper()
	var doc map[string]any
	require.NoError(t, yaml.Unmarshal([]byte(w.source), &doc))
	change(doc)
	source, err := yaml.Marshal(doc)
	require.NoError(t, err)
	return parse(t, w.file, string(source))
}

// jobs returns the jobs in the order of their ids, so that problems have a
// fixed order.
func (w *workflow) jobs() []*job {
	all := make([]*job, 0, len(w.Jobs))
	for _, id := range slices.Sorted(maps.Keys(w.Jobs)) {
		all = append(all, w.Jobs[id])
	}
	return all
}

// onPullRequest says whether the workflow's checks report on a pull request.
func (w *workflow) onPullRequest() bool {
	_, ok := w.On["pull_request"]
	return ok
}

// checkouts returns the steps that check a repository out.
func (j *job) checkouts() []*step {
	var found []*step
	for _, s := range j.Steps {
		if strings.HasPrefix(s.Uses, "actions/checkout@") {
			found = append(found, s)
		}
	}
	return found
}

// running returns the steps whose script has a text outside its comments.
func (j *job) running(text string) []*step {
	var found []*step
	for _, s := range j.Steps {
		if strings.Contains(withoutComments(s.Run), text) {
			found = append(found, s)
		}
	}
	return found
}

// bodies returns the code of a step without its comments: its shell script, and
// the JavaScript of actions/github-script, which can require() a script of the
// repository.
func (s *step) bodies() []string {
	return []string{withoutComments(s.Run), withoutComments(s.With["script"])}
}

var comment = regexp.MustCompile(`(?m)(^|\s)#.*$`)

// withoutComments drops shell comments, so that a script that only names a
// command in a comment does not count as one that runs it. A "#" inside a
// string is taken for a comment too when a space is before it.
func withoutComments(script string) string { return comment.ReplaceAllString(script, "") }

// logicalLines returns the commands of a script, a Makefile or a workflow, one
// line each: without comments, and with the lines joined that a backslash
// continues.
func logicalLines(text string) []string {
	joined := regexp.MustCompile(`\\[ \t]*\n`).ReplaceAllString(withoutComments(text), " ")
	return strings.Split(joined, "\n")
}

// mentions counts the keys and values under a node that contain a text. YAML
// comments are not part of either.
func mentions(node *yaml.Node, text string) int {
	n := 0
	if node.Kind == yaml.ScalarNode && strings.Contains(node.Value, text) {
		n++
	}
	for _, child := range node.Content {
		n += mentions(child, text)
	}
	return n
}

// jobNode returns the YAML of a job, with the keys that the job type leaves out.
func (w *workflow) jobNode(t *testing.T, id string) *yaml.Node {
	t.Helper()
	var doc struct{ Jobs map[string]yaml.Node }
	require.NoError(t, w.root.Decode(&doc))
	node, ok := doc.Jobs[id]
	require.True(t, ok, "%s has no job %s", w.file, id)
	return &node
}
