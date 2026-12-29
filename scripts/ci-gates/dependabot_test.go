// Copyright © 2026 The ELPS authors

package cigates

import (
	"io/fs"
	"path"
	"path/filepath"
	"testing"

	"github.com/stretchr/testify/require"
	"gopkg.in/yaml.v3"
)

// Dependabot reads only the directories that its configuration names, and says
// nothing about the others. A manifest that is not listed gets no version
// updates and no security updates, and nothing shows it. tree-sitter-elps was
// left out like that from its first day. So the test looks for the manifests
// instead of listing them.
func TestDependabotReadsEveryManifest(t *testing.T) {
	config := read(t, ".github/dependabot.yml")
	found := manifests(t)
	require.Contains(t, found, manifest{"gomod", "/"}, "the search for manifests is broken")
	dependabot(t, config, found).requireNone(t)

	found[manifest{"npm", "/new"}] = true
	dependabot(t, config, found).requireOne(t, "npm /new has no entry")
	delete(found, manifest{"npm", "/new"})
	delete(found, manifest{"gomod", "/tree-sitter-elps"})
	dependabot(t, config, found).requireOne(t, "gomod /tree-sitter-elps, but it has no manifest")
}

type manifest struct{ ecosystem, dir string }

// ecosystems are the Dependabot names for the manifests of this repository.
var ecosystems = map[string]string{"go.mod": "gomod", "package.json": "npm"}

func manifests(t *testing.T) map[manifest]bool {
	t.Helper()
	root := repoPath("")
	found := map[manifest]bool{}
	require.NoError(t, filepath.WalkDir(root, func(file string, d fs.DirEntry, err error) error {
		if err != nil {
			return err
		}
		if d.IsDir() {
			switch d.Name() {
			case "node_modules", "vendor", ".git", "testdata", "build":
				return filepath.SkipDir // installed or generated, not ours
			}
			return nil
		}
		if ecosystem := ecosystems[d.Name()]; ecosystem != "" {
			dir, err := filepath.Rel(root, filepath.Dir(file))
			if err != nil {
				return err
			}
			found[manifest{ecosystem, path.Join("/", filepath.ToSlash(dir))}] = true
		}
		return nil
	}))
	return found
}

func dependabot(t *testing.T, config string, found map[manifest]bool) problems {
	t.Helper()
	var doc struct {
		Updates []struct {
			Ecosystem   string `yaml:"package-ecosystem"`
			Directory   string
			Directories []string
		}
	}
	require.NoError(t, yaml.Unmarshal([]byte(config), &doc))
	var p problems
	listed := map[manifest]bool{}
	for _, u := range doc.Updates {
		dirs := u.Directories
		if u.Directory != "" {
			dirs = append(dirs, u.Directory)
		}
		for _, dir := range dirs {
			m := manifest{u.Ecosystem, path.Join("/", dir)}
			listed[m] = true
			if u.Ecosystem == "gomod" || u.Ecosystem == "npm" {
				p.unless(found[m], "dependabot.yml lists %s %s, but it has no manifest", m.ecosystem, m.dir)
			}
		}
	}
	for m := range found {
		p.unless(listed[m], "%s %s has no entry in dependabot.yml", m.ecosystem, m.dir)
	}
	return p
}
