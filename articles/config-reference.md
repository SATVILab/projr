# Configuration key reference

This page lists every key that projr reads from its configuration files
and the values each key accepts. For explanations and worked examples,
see the [project configuration
guide](https://satvilab.github.io/projr/articles/configuration.md). Run
[`projr_yml_check()`](https://satvilab.github.io/projr/reference/projr_yml_check.md)
to validate the active configuration and
[`projr_yml_get()`](https://satvilab.github.io/projr/reference/projr_yml_get.md)
to see the merged result.

## Files and precedence

| File | Short name in `.projr/config/` | Role |
|----|----|----|
| `_projr.yml` | `default.yml` | Base configuration. Required: the first build writes a starter `_projr.yml` at the root if neither location has one. |
| `_projr-<profile>.yml` | `<profile>.yml` | Overrides for a named profile. |
| `_projr-local.yml` | `local.yml` | Machine-local overrides. Usually Git-ignored. |

Each file can live at the project root or in `.projr/config/`. A root
file takes precedence over a nested file of the same name. Inside
`.projr/config/`, use either the long or the short name for a file, not
both. Relative paths in every file start at the project root. Profile
names may contain letters, digits, `_` and `-`; `default` and `local`
are reserved.

The merged configuration takes each value from the highest layer that
sets it:

1.  `_projr-local.yml`
2.  Named profiles, in the order they are selected (the first wins)
3.  `always` profiles from `profile.projr.always` that are not also
    selected (the first wins)
4.  `_projr.yml`

Mappings merge key by key, so a profile can change one setting and keep
the rest. Scalars and lists, including lists of mappings, replace the
lower value. The following keys always replace lower layers whole,
including with an empty list (`[]`): `files.<group>.paths`,
`build.steps`, `dev.steps`, `pipelines.<name>.steps`,
`pipelines.<name>.stages.<stage>.steps`, `build.dest`, `build.source`,
`dev.clear-staging`, `build.restrictions.not_behind_remote`,
`comp.repos` and `comp.projects`. In the tables below, these keys are
marked **replaced whole**.

Profiles are selected by the build’s `profile` argument, then the
`PROJR_PROFILE` environment variable (comma- or semicolon-separated),
then the `profile` key in `_projr-local.yml`, then the `profile` key in
`_projr.yml`. See [the `profile` key](#profile) and [the project root
and
profiles](https://satvilab.github.io/projr/articles/configuration.html#the-project-root-and-profiles).

## Annotated skeleton

The skeleton below shows every top-level key and its main sub-keys.
Values are examples; the comments give the allowed values and defaults.
No project needs all of these keys. Names such as `raw-data`, `shared`
and `primary` are your own labels, remote titles and pipeline names.

``` yaml
profile: [site-a]                  # projr profiles, first listed wins
quarto-project:                  # optional native Quarto settings
  project: {type: website}
# or: profile: {always: [remotes, directories], default: [site-a], quarto: [print], renv: analysis}
# (same as profile: {projr: {always: [...], default: [...]}, quarto: [...], renv: analysis})

directories:
  raw-data:                        # label: raw*, cache*, output*, docs*, scripts*, or code
    path: _raw_data                # required for raw labels
    ignore: true                   # true | false | ignore | no-ignore | manual
    ignore-git: true               # as ignore, Git only
    ignore-rbuild: true            # as ignore, .Rbuildignore only
    ignore-even-if-inactive: true  # default true
    hash: true                     # default true; false for cache labels
    cache: false                   # opt out when a content cache is selected
    license: CC-BY                 # CC-BY | CC0 | Apache-2.0 | MIT | Proprietary
  cache:
    path: _tmp
    projr: false                   # one cache label only; default false
    cache-store: false             # relocate the content cache
  output:
    path: _output
    include: [raw-data, docs]      # output labels only; raw, docs or output labels
    package: false                 # output labels only; default false
    license:
      type: MIT
      authors: [Jo Doe]            # default: DESCRIPTION authors
      year: 2026                   # default: current year
  docs:
    path: docs
    documents: ["reports/*.qmd"]   # docs labels only; paths or globs
  scripts:
    path: analysis                 # opt-in; reference files as "@scripts/fit.R"

files:                             # raw* and output* groups of individual files
  raw: survey.csv                  # shorthand for paths: survey.csv
  output-model:                    # archive label files-output-model
    paths:                         # replaced whole, including named mappings
      results: results.csv
      plot: figures/model.png
    missing: error                 # error | warn | ignore (both build modes)
    ignore: true                   # defaults to true for Git and R packages
    ignore-git: true               # overrides ignore for Git
    ignore-rbuild: true            # overrides ignore for .Rbuildignore
    ignore-even-if-inactive: true  # default true

parameters:                        # free-form values for projr_par_get()
  seed: 42

build:
  steps:                           # replaced whole; [] skips all steps
    - prepare.R
    - exclude: scratch.R           # or "!scratch.R"
    - parallel:
        - fit-a.R
        - [fit-b.R, summarise-b.R]
        - steps: [fit-c.py]
          writes: [output]
    - pipeline: primary
    - report.qmd
  hooks:
    pre: hooks/check.R             # string or list; .R or .py
    post-output: hooks/tidy.R      # before outputs are hashed
    post: [hooks/record.R]
    both: hooks/log.R
  git:                             # or true | false
    commit: true                   # default true
    add-untracked: true            # default true
    push: true                     # default true
    tag: false                     # true | false | template string; default false
  r-packages: {restore: false, install: false, snapshot: true}
  python: false                   # opt in with {manager: uv, snapshot: pre-and-post}
  readme: true                     # default true
  docs-collect: true               # false leaves rendered files in place
  execute-notebooks: true          # default true
  clear-output: never              # pre | post | never; default never
  cite:                            # or true | false; default false
    cff: true
    inst-citation: false
    codemeta: false
  restrictions:
    branch: true                   # true | false | branch name(s); default true
    not_behind_git: true           # default true
    not_behind_remote: true        # replaced whole; true | false | remote names
    rule: base                     # base | target (long forms accepted); default base
  dest:                            # replaced whole; name, list or mapping
    cue: if-change                 # options for every listed remote
    shared:                        # a remote title or <type>:<title>
    reports:
      content: [output, docs]      # labels or globs; also code, package
      cue: always                  # if-change | always
      inspect: manifest            # manifest | file | none
      strategy: sync-diff          # sync-diff | sync-purge | upload-all | upload-missing
      split: {max-size: 1.9GB}     # GitHub and Zenodo; false or mapping
  source:                          # replaced whole; name, list or mapping
    codebook:                      # a remote title or <type>:<title>
      content:                     # raw labels or globs, {ours: theirs}, or a selection
        - raw-*
        - raw-data: {from: output, root: fcs, files: ["**/*.fcs", "!**/qc/**"]}
      version: latest              # latest | x | x.y | x.y.z
      cue: if-empty                # if-empty | if-change | always | never
      inspect: manifest            # manifest | file | none
      strategy: sync-diff          # sync-diff | sync-purge | download-all | download-missing
      conflict: error              # error | local | remote

dev:
  r-packages: {restore: false, install: false}
  steps: [prepare.R]               # replaced whole; default build.steps
  hooks:
    pre: hooks/dev-setup.R
  clear-old-builds: false          # default false
  clear-staging: true              # boolean or regex sequence; default true

pipelines:
  primary:
    steps: [summarise.R]           # replaced whole
    hooks: {pre: hooks/check.R}    # pre | post-output | post | both
  staged:
    stages:                        # instead of steps
      fit:
        steps: [fit.R]             # required; replaced whole
        raw:                       # or raw: raw-data for just the directory
          directories: [raw-data]
          files: [raw, R/helpers.R] # group labels, paths or globs
        output:                    # required for reuse
          directories: output
          files: output-model      # registered output group
        hooks: {post: hooks/check-fit.R}
        reuse: true                # default false

remotes:
  content: [raw-data, output]      # default content for selected remotes
  local:
    shared:
      path: ../archives/study      # required
      structure: archive           # archive | latest | cas; default archive
      path-append-label: true      # default true
      ignore: git                  # git | rbuild; default both
      content: [raw-data, output]  # labels the remote holds
      send: {cue: if-change, inspect: manifest, strategy: sync-diff}
      get: {cue: if-change}        # fetch settings, as under build.source
  github:
    reports:
      repo: owner/repo             # default: the producer's repository
      tag: "reports-@branch"       # default: the title
      branch: main                 # target branch for a new tag
      prefix: study                # asset name prefix; not with cas
      token: lab                   # token name, not the token
      structure: archive
  s3:
    bucket-archive:
      bucket: my-bucket            # required
      prefix: study                # default: bucket root
      endpoint: https://s3.example.org  # default: AWS
      region: us-east-1            # default us-east-1
      aws-profile: work
      path-style: true             # default true when endpoint is set
  hf:
    hub:
      repo: namespace/name         # required
      repo-type: dataset           # dataset | model; default dataset
      revision: main               # default main
      prefix: study                # default: repository root
      token: lab                   # token name, not the token
  zenodo:
    deposit:
      concept: 1234567             # exactly one of record, concept, draft
      files: ["*.csv"]             # reading only; default all files
      extract: false               # default false
      token: lab                   # uses ZENODO_TOKEN_LAB
      prefix: owner-repo           # publishing only
  url:
    codebook:
      url: https://example.org/codebook.csv  # https only; required
      path: codebook.csv           # default: last URL component
      sha256: 3f2a5c0e9b7d1a4f6e8c2b0d9a7f5e3c1b9d7f5a3e1c9b7d5f3a1e9c7b5d3f1a
      extract: false
  project:
    analysis:
      path: ../analysis            # exactly one of path, repo
      profile: [site-a]            # path only
      stage: output                # output | dev; default output

settings:
  cache-content: false             # enable the verified file cache
  r:
    version: ">= 4.3"             # optional
    packages:
      tool: auto                   # auto | renv | renvvv | pak
      restore: missing             # missing | exact
      install: missing
      snapshot: pre-and-post       # pre | post | pre-and-post
      must-work: auto              # auto | true | false, or a mapping
  python:
    version: ">= 3.10, < 3.13"   # optional
  version-format: major.minor.patch-dev  # default major.minor.patch-dev
  self-contained-html: true        # default true
  hashing:
    approach: cpp                  # cpp | legacy; default cpp
    cores: 1                       # positive whole number; default 1
    algorithm: blake3              # blake3 | sha256; default blake3
  parallel:
    enabled: false                 # default false
    workers: 2                     # positive whole number; default 2
  git:
    ignore-undeclared: true        # default true

metadata:
  title: Field survey
  description: Summarises field measurements.
  license: CC-BY-4.0
  url: https://example.org/survey
  authors:
    - given-name: Nandi
      family-name: Mokoena
      email: nandi@example.org
      role: [aut, cre]
      orcid: 0000-0000-0000-0000
      affiliation: Example University

comp:
  repos:                           # replaced whole; repos.list lines
    - owner/AnalysisPrimary
  projects:                        # replaced whole; run in order
    - project: AnalysisPrimary
      profile: site-a
      build: dev                   # dev | patch | minor | major; default dev
    - ReportPrimary
```

## Top-level keys

[`projr_yml_check()`](https://satvilab.github.io/projr/reference/projr_yml_check.md)
rejects any other top-level key.

| Key | Contents |
|----|----|
| [`directories`](#directories) | Directory labels and their paths. |
| [`files`](#files) | Individual raw and output files grouped under archive labels. |
| [`build`](#build) | Production build settings. Some also apply to development builds. |
| [`dev`](#dev) | Development build overrides. |
| [`remotes`](#remotes) | Named archives and input sources. |
| [`pipelines`](#pipelines) | Named script sequences and dependency-aware stages. |
| [`settings`](#settings) | Version format, hashing, parallel scripts and HTML output. |
| [`parameters`](#parameters) | Project-specific values for scripts. |
| [`metadata`](#metadata) | Project title, description and authors. |
| [`comp`](#comp) | Projects built together as a compendium. |
| [`quarto-project`](https://satvilab.github.io/projr/articles/configuration.html#quarto-projects) | Native Quarto mapping over `_quarto.yml` and active Quarto profiles. Sequences replace inherited sequences, including with `[]`. |
| [`profile`](#profile) | Select projr, Quarto and renv profiles. Named files can select Quarto and renv only. |

## `directories`

Each key under `directories` is a label. A label’s class comes from its
start, ignoring case, hyphens and underscores: `raw` (inputs), `cache`,
`output`, `docs` or `scripts`. `code` is also accepted. `data` is built
in and always refers to the package’s `data/` folder. `project` and
`projr` cannot be declared, labels must not end in `-empty`, and each
label must be a distinct directory name. `scripts` labels are opt-in
source directories. They are tracked in Git and ignored in
`.Rbuildignore` by default, and
[`projr_ignore_auto()`](https://satvilab.github.io/projr/reference/projr_ignore_auto.md)
scans them for document outputs and intermediates, including documents a
build does not run. projr never hashes, stages, clears or archives them,
and they cannot be stage inputs or outputs. Refer to a file in one as
`"@<label>/<path>"` (quoted, as it starts with `@`) in `build.steps`,
`dev.steps`, hooks, pipeline scripts and stage `steps`, `hooks` and
`raw.files`. See [directory
declarations](https://satvilab.github.io/projr/articles/configuration.html#directory-declarations).

| Key | Values | Default | Notes |
|----|----|----|----|
| `directories.<label>.path` | Path, relative to the project root or absolute | None | Required except for `data`. Accepts [templates](#templates). Raw, cache, output and scripts paths cannot be inside `R/`, `man/` or `tests/`. |
| `directories.<label>.ignore` | `true`, `false`, `ignore`, `no-ignore`, `manual` | `true`; `false` for `data` | Sets Git and R build ignore rules together. For `scripts`, `ignore-git` defaults to `false` and `ignore-rbuild` defaults to `true`. |
| `directories.<label>.ignore-git` | As `ignore` | As `ignore` | Git rule only. Must agree with `ignore` when both are set. |
| `directories.<label>.ignore-rbuild` | As `ignore` | As `ignore` | `.Rbuildignore` rule only. Must agree with `ignore` when both are set. |
| `directories.<label>.ignore-even-if-inactive` | `true`, `false` | `true` | Keeps this profile’s ignore rules while another profile is active. |
| `directories.<label>.hash` | `true`, `false` | `true`; `false` for cache labels | Records the directory in the version history. Not for `scripts` labels. |
| `directories.<label>.license` | License name, or a mapping of `type`, `authors`, `year` | None | `CC-BY`, `CC0`, `Apache-2.0`, `MIT` or `Proprietary`, plus lower-case variants such as `mit`. Not for `scripts` labels. See [`vignette("directory-licenses")`](https://satvilab.github.io/projr/articles/directory-licenses.md). |
| `directories.<label>.include` | List of raw, docs or output labels | None | Output labels only. Copies each label under a subdirectory of the same name. |
| `directories.<label>.output` | `true`, `false`, or output label(s) | None | Selects receiving outputs from the source directory. Not for `scripts` labels. |
| `directories.<label>.package` | `true`, `false` | `false` | Output labels only. Also builds the R source package into `pkg/`. |
| `directories.<label>.documents` | List of paths or globs | None | Docs labels only. Standalone documents to collect in this label. |
| `directories.<label>.projr` | `true`, `false` | `false` | Cache labels only, and at most one. Stages build folders in `<cache>/.projr/staging/<branch>-<checkout-id>/`. |
| `directories.<label>.cache` | `true`, `false` | `true` when a content cache is selected | Sets whether this label reads and writes verified cached objects. |
| `directories.<label>.cache-store` | `true`, `false` | `false` | Cache labels only, and at most one. Relocates the store to `<path>/.projr/cache/`. |

## `files`

Declare individual raw inputs and outputs where scripts already use
them. A project that only runs scripts can omit `directories`. Projects
that render documents need a docs directory unless `build.docs-collect`
is false.

``` yaml
files:
  raw:
    paths: [{survey: survey.csv}, metadata/codebook.csv]
  output-model: [results.csv, figures/model.png]
build:
  steps: analysis.R
```

Each group gets its own history and archive label, here `files-raw` and
`files-output-model`. Use these labels in `build.dest`, `build.source`,
manifest queries and
[`projr_restore()`](https://satvilab.github.io/projr/reference/projr_restore.md).
Archive entries keep their project-relative paths. For example,
restoring `files-output-model` puts `figures/model.png` back in
`figures/` alongside any unrelated files. Raw groups can receive files
through `build.source` at matching paths.

For a flat project, quote patterns in YAML and keep them relative to the
project root.

``` yaml
files:
  raw: ["survey-*.csv"]
  output: ["stats_*.csv"]
```

`*.csv` selects root files. `data/*.csv` selects files directly in
`data/`. Within a name, `*` matches any number of characters and `?`
matches one. Use `data/**/*.csv` to include subdirectories. Each pattern
expands in place in byte order. A file appears once per group, at its
first matching position.

A group accepts a single entry, a sequence or a mapping with `paths` and
settings. Name individual paths with a mapping or mix names and unnamed
patterns in a sequence such as `[{survey: survey.csv}, "wave-*.csv"]`.
`projr_path_get_files("files-raw")` retains literal paths and their
names even before they exist. It returns current matches relative to the
working directory. Use `format = "absolute"` for absolute paths.

| Key | Values | Default | Notes |
|----|----|----|----|
| `files.<group>.paths` | Project-relative path or pattern, sequence or named mapping | Required in the merged configuration | **Replaced whole**. A profile that sets only `missing` inherits the paths. |
| `files.<group>.missing` | `error`, `warn`, `ignore` | `error` in production, `warn` in development | An explicit value applies to both modes. |
| `files.<group>.ignore`, `ignore-git`, `ignore-rbuild` | Same values as [directory ignores](#directories) | Both ignore types enabled | Git and R package settings override the shared setting. |
| `files.<group>.ignore-even-if-inactive` | `true`, `false` | `true` | Include this group’s rules when its profile is inactive. |

Production builds error on missing raw inputs after retrieval and before
hooks, and on missing outputs after `post-output` hooks. Development
builds warn and can overwrite shared outputs where scripts write them. A
group can set `missing: error`, `missing: warn` or `missing: ignore` for
both build modes. A pattern with no eligible matches follows the same
policy. One match satisfies a pattern. List each file by name when all
of them are required.

Patterns skip hidden files and folders, `README.md` and `README.Rmd` in
any case, project configuration and environment files, managed metadata,
scripts, hooks and renderer products. They also skip local archives,
docs and caches at paths matching their configured templates, including
earlier versions. Keep literal paths inside the project and outside
protected paths. Use the applicable `docs` label for rendered documents.
A file can belong to two groups with compatible roles.

With `build.clear-output: never` (the default), even an unchanged
matching file can be published. The same clearing rules apply to
patterns and individual files. Development builds leave final files in
place when clearing staging. Check
`projr_path_get_files("files-output")` before enabling clearing.

If a production build fails before its final commit, automatic rollback
uses the output files saved in the recovery snapshot. Check for new
matches that scripts or hooks may have left behind. After an
interruption,
[`projr_build_recover()`](https://satvilab.github.io/projr/reference/projr_build_recover.md)
checks each saved name against current declarations and exclusions. A
file must still qualify as an output and pass input and path checks
before recovery can restore it.

For a raw group, projr matches incoming filenames after the source’s
`root` and `files` selection. With `cue: if-empty`, it keeps existing
files and fetches missing matches. A complete request at an unchanged
exact pin works offline. A new pattern can use a verified cached
manifest for that pin and matching source selection if the required
objects are available. Otherwise projr reads the source to discover
matches, including when requesting the latest version. `cue: never`
skips this lookup. Narrowing a pattern leaves old files on disk and
omits them from this group’s next manifest and archive. Restoring a
build uses its recorded members. Extra matches in the checkout stay in
place.

The `ignore`, `ignore-git`, `ignore-rbuild` and
`ignore-even-if-inactive` settings work as for directories. Both ignore
types default to enabled and produce rules for the named paths. A
generated rule leaves a committed file tracked in Git.

Top-level `files` describes build artefacts. Stage `files` describes
code and parameter dependencies. A source’s `files` selection filters a
remote label.

## `build`

These keys apply to production builds unless the notes say otherwise.

### Scripts, hooks and rendering

| Key | Values | Default | Notes |
|----|----|----|----|
| `build.r-packages.restore` | `true`, `false` | `false` | Restore locked R packages before analysis. |
| `build.r-packages.install` | `true`, `false` | `false` | Discover and install missing dependencies after any restore. |
| `build.steps` | List of entries (see below) | Automatic discovery | **Replaced whole.** `[]` skips all scripts, documents and pipelines. Use `"@quarto-project"` once without individual Quarto documents to render the configured project or a temporary default project. Also used by development builds without `dev.steps`. |
| `build.hooks.pre` | Path or list of `.R`/`.py` paths | None | Runs before the build. |
| `build.hooks.post-output` | As `pre` | None | Runs after scripts and renders, before outputs are hashed. Its output changes are part of the build. |
| `build.hooks.post` | As `pre` | None | Runs after the build is published, with the project at the completed build version. A failure here is reported but does not fail the build. |
| `build.hooks.both` | As `pre` | None | Runs in `pre` and `post`. |
| `build.docs-collect` | `true`, `false` | `true` | Set to `false` to keep native renderer paths in development and production. Skip collection, clearing, includes, hashes and publication for all docs labels. A `post-output` hook can copy selected files into a declared output. |
| `build.readme` | `true`, `false` | `true` | Renders the root `README.Rmd`. |
| `build.execute-notebooks` | `true`, `false` | `true` | Executes Jupyter notebooks. Applies to both build modes. |
| `build.clear-output` | `pre`, `post`, `never` | `never` | When production builds clear final `output` directories. `post` removes pre-existing files that are unchanged after scripts run. Ordinary `cache` directories persist. |
| `build.r-packages.snapshot` | `true`, `false` | `true` | Record R dependencies during production builds. Development builds skip snapshots. |
| `settings.r.packages.snapshot` | `pre`, `post`, `pre-and-post` | `pre-and-post` | Snapshot before rendering, after rendering or at both phases. |
| `build.python` | Mapping or `false` | Unset | Opts in to an existing project-local `.venv` for scripts and hooks. |
| `build.python.manager` | `uv`, `requirements` | Required when enabled | Uses `pyproject.toml` and `uv.lock`, or `requirements.txt` and `requirements.lock`, respectively. |
| `build.python.snapshot` | `pre`, `post`, `pre-and-post`, `never` | `pre-and-post` | Production snapshot phases. `never` requires an existing lock matching the installed dependencies. |

A step can be any of the following.

- a path or glob to an `.R`, `.py`, `.qmd`, `.Rmd` or `.ipynb` file
  (also `.typ`, `.tex` and `.md` by explicit path or extension-specific
  glob).
- `exclude: <path or glob>`, or a quoted string starting with `!`.
- `pipeline: <name or glob>` in build or dev lists only. Each
  [pipeline](#pipelines) runs at its first match.
- `parallel:` followed by a list of branches. Each branch is an
  `.R`/`.py` script or standalone `.Rmd`/`.qmd` document, a list of
  these run in order, or a mapping with `steps` and optional `writes`
  (output or cache labels the branch writes exclusively). Quarto and
  Bookdown project documents stay outside parallel groups.
- In build or dev lists, a `parallel` group can instead contain only
  `pipeline` entries. Each matched pipeline is an independent branch.
  Put shared producers before the group. All branches must finish before
  the next step. See [parallel
  pipelines](https://satvilab.github.io/projr/articles/scripts-and-hooks.html#parallel-pipelines).

Exclusions apply within their own list before pipeline expansion. An
exclusion-only list filters automatic discovery. A pipeline reference
alongside exclusions suppresses discovery.

See [build
scripts](https://satvilab.github.io/projr/articles/scripts-and-hooks.html#build-scripts)
and [build
hooks](https://satvilab.github.io/projr/articles/scripts-and-hooks.html#build-hooks).

### `build.git`

`build.git` accepts `true`, `false` or a mapping. Unset means `true`.

| Key | Values | Default | Notes |
|----|----|----|----|
| `build.git.commit` | `true`, `false` | `true` | `false` also disables `add-untracked` and `push`. |
| `build.git.add-untracked` | `true`, `false` | `true` | Commits untracked files. |
| `build.git.push` | `true`, `false` | `true` | Pushes to the upstream branch. |
| `build.git.tag` | `true`, `false`, or a template string | `false` | `true` tags `@version` on `main` and `@version-@branch` elsewhere. Requires push. A template cannot use `@git-tag`. |

### `build.restrictions`

Development builds skip these checks. See [archive version
checks](https://satvilab.github.io/projr/articles/configuration.html#archive-version-checks).

| Key | Values | Default | Notes |
|----|----|----|----|
| `build.restrictions.branch` | `true`, `false`, a branch name or list, `[]` | `true` | `true` allows any branch; `false` and `[]` allow none. |
| `build.restrictions.not_behind_git` | `true`, `false` | `true` | Stops when the branch is behind its upstream. |
| `build.restrictions.not_behind_remote` | `true`, `false`, or a list of remote names | `true` | **Replaced whole.** `true` checks the remotes the build publishes to. A list checks those remotes, including read-only ones. |
| `build.restrictions.rule` | `base_version_not_behind` (`base`), `target_version_not_behind` (`target`) | `base` | `base` also requires the last completed local build to be at least the archive’s version. |

### `build.cite`

`build.cite` accepts `true`, `false` or a mapping. Unset means no
citation files.

| Key                        | Values          | Default | Notes                    |
|----------------------------|-----------------|---------|--------------------------|
| `build.cite.cff`           | `true`, `false` | `false` | Updates `CITATION.cff`.  |
| `build.cite.inst-citation` | `true`, `false` | `false` | Updates `inst/CITATION`. |
| `build.cite.codemeta`      | `true`, `false` | `false` | Updates `codemeta.json`. |

### `build.dest`

`build.dest` selects the [remotes](#remotes) a production build
publishes to. It is **replaced whole**: a profile with `dest: []`
publishes nothing. It takes one of three forms:

- a remote name: `dest: shared`;
- a list of names, where each item may be a one-entry mapping with
  settings: `dest: [shared, {reports: {content: [docs]}}]`;
- a mapping whose keys are remote names or the options below. An option
  at the top level applies to every listed remote; an option under a
  remote’s name applies to that remote only.

Name a remote by its title, or as `<type>:<title>` when several types
use the title. Read-only `project` and `url` remotes, and `zenodo`
remotes without `concept` or `draft`, cannot be selected.

| Key | Values | Default | Notes |
|----|----|----|----|
| `build.dest.content`, `build.dest.<name>.content` | List of labels or globs; may include `code`, `package` and cache labels | Declared raw, output and docs labels | Falls back to `remotes.<type>.<title>.content`, then `remotes.content`. `code` and `package` must be named explicitly. |
| `build.dest.cue`, `build.dest.<name>.cue` | `if-change`, `always` | `if-change` | Whether to send unchanged directories. |
| `build.dest.inspect`, `build.dest.<name>.inspect` | `manifest`, `file`, `none` | `manifest` | How to compare with the remote. |
| `build.dest.strategy`, `build.dest.<name>.strategy` | `sync-diff`, `sync-purge`, `upload-all`, `upload-missing` | `sync-diff`; `upload-all` with `inspect: none` | How to transfer. |
| `build.dest.split`, `build.dest.<name>.split` | `false` or a mapping | Off | GitHub and Zenodo. See [`send.split`](#send-settings). |

A setting under the remote’s name takes precedence over the same setting
for the whole of `build.dest`, then `remotes.<type>.<title>.send`, then
the default. See [saving
artifacts](https://satvilab.github.io/projr/articles/configuration.html#saving-artifacts).

### `build.source`

`build.source` selects remotes that supply raw inputs before a build
runs. It takes the same three forms as `build.dest`, is **replaced
whole**, and can name any remote type.

| Key | Values | Default | Notes |
|----|----|----|----|
| `build.source.content`, `build.source.<name>.content` | List of raw labels or globs, or a mapping `ours: theirs` or `ours: {from, root, files}` | All declared raw labels | A mapping replaces a lower `content` whole. |
| `build.source.content.<label>.from` | Remote label | `<label>` | The remote’s label for ours. |
| `build.source.content.<label>.root` | Relative folder path, `/`-separated, no patterns | None | Only files under it are fetched, installed without the `root` prefix. |
| `build.source.content.<label>.files` | List of patterns | All files | Relative to `root`. `*` and `?` match within a folder, `**` across folders; `!` excludes; later patterns win. Each including pattern must match a file. See [selecting files](https://satvilab.github.io/projr/articles/configuration.html#selecting-files-within-a-remote-label). |
| `build.source.<name>.mode` | `copy`, `direct` | `copy` | Per source. `direct` requires a dev build and whole-directory mappings. It supports local `project` remotes with `stage: dev`, local archives, and local `latest` remotes with a directory for each label. See [reading development outputs in place](https://satvilab.github.io/projr/articles/configuration.html#reading-development-outputs-in-place). |
| `build.source.version`, `build.source.<name>.version` | `latest`, `x`, `x.y`, `x.y.z` | `latest` | Must be `latest` for `url`, `zenodo` and `stage: dev` project remotes. |
| `build.source.cue`, `build.source.<name>.cue` | `if-empty`, `if-change`, `always`, `never` | `if-empty` | `if-empty` skips populated directories and fills missing file group members. [`projr_source()`](https://satvilab.github.io/projr/reference/projr_source.md) defaults to `if-change`. Direct mode resolves paths at the start of every build unless `cue: never`. |
| `build.source.inspect`, `build.source.<name>.inspect` | `manifest`, `file`, `none` | `manifest` | For direct reads from local `archive` and `latest` remotes, `manifest` checks file names and `file` also verifies hashes in place. |
| `build.source.strategy`, `build.source.<name>.strategy` | `sync-diff`, `sync-purge`, `download-all`, `download-missing` | `sync-diff` |  |
| `build.source.conflict`, `build.source.<name>.conflict` | `error`, `local`, `remote` | `error` | What to do with locally edited files. |

For fetch settings other than `mode`, a setting under the remote’s name
takes precedence over the same setting for the whole of `build.source`,
then `remotes.<type>.<title>.get`, then the default. See [fetching raw
inputs](https://satvilab.github.io/projr/articles/configuration.html#fetching-raw-inputs).

## `dev`

| Key | Values | Default | Notes |
|----|----|----|----|
| `dev.r-packages.restore`, `dev.r-packages.install` | `true`, `false` | `false` | Select these operations independently of the production build. |
| `dev.steps` | As `build.steps` | `build.steps` | **Replaced whole.** Inheriting the production sequence skips pipeline and stage hooks. Explicit pipeline selections include them. |
| `dev.hooks.pre`, `dev.hooks.post-output`, `dev.hooks.post`, `dev.hooks.both` | As `build.hooks` | None | Development builds ignore `build.hooks`. |
| `dev.clear-old-builds` | `true`, `false` | `false` | Deletes earlier build folders after a successful development build. |
| `dev.clear-staging` | Boolean, regular expression string or sequence | `true` | Replaced whole by profiles. Selects directories in the current development staging folder to clear before running scripts. `false` or `[]` retains them. Positive expressions select subtrees; quoted `!` expressions protect subtrees, including nested exclusions. Only exclusions start with default eligible directories. |

## `remotes`

`remotes.<type>.<title>` defines a remote. Types are `local`, `github`,
`s3`, `hf` and `zenodo` (which can receive builds) and `project` and
`url` (read-only). A title cannot be `content`, `cue`, `inspect`,
`strategy`, `split`, `conflict` or `version`. Defining a remote does not
send anything: select it with [`build.dest`](#build-dest) or
[`build.source`](#build-source). See
[`vignette("send-to-remotes")`](https://satvilab.github.io/projr/articles/send-to-remotes.md).

| Key | Values | Default | Notes |
|----|----|----|----|
| `remotes.content` | List of labels | None | Content default for remotes selected in `build.dest`. |

### Shared fields

These fields apply to `local`, `github`, `s3` and `hf` remotes. Zenodo
remotes accept `structure`, `content`, `send` and `get`.

| Key | Values | Default | Notes |
|----|----|----|----|
| `remotes.<type>.<title>.structure` | `archive`, `latest`, `cas` | `archive` | `archive` keeps each version; `latest` keeps the current files; `cas` stores content-addressed objects. |
| `remotes.<type>.<title>.manifest` | `auto`, `remote`; also `project`, `both` for local | `auto` | `cas` only. Where recovery metadata is kept. |
| `remotes.<type>.<title>.manifest-style` | `tree` | `tree` | `cas` only. |
| `remotes.<type>.<title>.content` | List of labels or globs, `[]` | None | Labels the remote holds. Used as content when `build.dest` lists the remote without `content`, and by [`projr_source()`](https://satvilab.github.io/projr/reference/projr_source.md) and [`projr_restore()`](https://satvilab.github.io/projr/reference/projr_restore.md) to find a remote. |
| `remotes.<type>.<title>.path-append-label` | `true`, `false` | `true` | Local, S3 and Hugging Face. `false` omits the label subdirectory. |

#### Send settings

`remotes.<type>.<title>.send` holds defaults for publishing.
`build.dest` settings take precedence.

| Key | Values | Default | Notes |
|----|----|----|----|
| `remotes.<type>.<title>.send.cue` | `if-change`, `always` | `if-change` |  |
| `remotes.<type>.<title>.send.inspect` | `manifest`, `file`, `none` | `manifest` |  |
| `remotes.<type>.<title>.send.strategy` | `sync-diff`, `sync-purge`, `upload-all`, `upload-missing` | `sync-diff`; `upload-all` with `inspect: none` |  |
| `remotes.<type>.<title>.send.split` | `false` or a mapping | Off | GitHub and Zenodo. Keys `max-size` (such as `1.9GB`), `max-files` (positive whole number) and `mode` (`fixed` or `even`, default `fixed`). A label key holds `false` or its own `max-size`, `max-files` and `mode`. See [split](https://satvilab.github.io/projr/articles/send-to-remotes.html#split). |

#### Fetch settings

`remotes.<type>.<title>.get` holds defaults for fetching, for every type
including `project`, `url` and `zenodo`. It accepts `content`,
`version`, `cue`, `inspect`, `strategy` and `conflict`, with the values
listed under [`build.source`](#build-source). `build.source` settings
take precedence.

### `remotes.local`

| Key | Values | Default | Notes |
|----|----|----|----|
| `remotes.local.<title>.path` | Path | None | Required. Relative to the project root or absolute. Accepts [templates](#templates). A publishing destination must be outside configured non-cache directories, the cache-store directory and any cache directory hashed or sent by the build. Its payload and metadata paths must also be disjoint from analysis directories. |
| `remotes.local.<title>.ignore` | `git`, `rbuild` | Both | Limits the generated ignore rule for a path inside the checkout to `.gitignore` or `.Rbuildignore`. |

A one-off `archive_local` build registers `remotes.local.archive` with
`path: _archive`.

An archive with `path-append-label: false` reserves its root for
publication. With label prefixes, each payload directory and the
reserved metadata paths must have their own locations.

For an archive with a fixed path and label prefixes, see [retiring older
builds](https://satvilab.github.io/projr/articles/send-to-remotes.html#retire-builds-from-a-local-archive).

When `directories.docs.path` is `"."`, the final docs directory is the
entire checkout. To use an ordinary local archive inside that checkout,
set `directories.docs.hash: false` and omit `docs` from all selected
publication destinations. Use a dedicated docs directory to publish docs
while keeping the archive inside the checkout.

### `remotes.github`

| Key | Values | Default | Notes |
|----|----|----|----|
| `remotes.github.<title>.repo` | `owner/repo` | The producer’s repository |  |
| `remotes.github.<title>.tag` | String | The title | Release tag and title. Accepts [templates](#templates). |
| `remotes.github.<title>.branch` | Branch name or `@branch` | None | Target branch for a new tag. Must exist in the destination repository. |
| `remotes.github.<title>.prefix` | Letters, digits, `.`, `_`, `-` | None | Starts every asset name. Not with `structure: cas`. |
| `remotes.github.<title>.token` | Token name | None | Uses `GITHUB_PAT_<NAME>`, then Git’s credential store, then the usual token. Never the token itself. |

A one-off `archive_github` build registers `remotes.github.archive`.

### `remotes.s3`

| Key | Values | Default | Notes |
|----|----|----|----|
| `remotes.s3.<title>.bucket` | Bucket name | None | Required. |
| `remotes.s3.<title>.prefix` | Key prefix | Bucket root | Accepts [templates](#templates). |
| `remotes.s3.<title>.endpoint` | `https://` URL | AWS | `http://` only for `localhost`, `127.0.0.1` or `[::1]`. No query or fragment. |
| `remotes.s3.<title>.region` | Region | `us-east-1` |  |
| `remotes.s3.<title>.aws-profile` | AWS credentials profile | None | Takes precedence over `AWS_*` variables. |
| `remotes.s3.<title>.path-style` | `true`, `false` | `true` with `endpoint`, SDK default otherwise | `false` requests a bucket hostname where supported. See [`vignette("send-to-remotes")`](https://satvilab.github.io/projr/articles/send-to-remotes.md). |

### `remotes.hf`

| Key | Values | Default | Notes |
|----|----|----|----|
| `remotes.hf.<title>.repo` | `namespace/name` | None | Required. |
| `remotes.hf.<title>.repo-type` | `dataset`, `model`, `bucket` | `dataset` | Bucket remotes support `archive` and `latest`. |
| `remotes.hf.<title>.revision` | Branch | `main` | Omit for buckets. |
| `remotes.hf.<title>.prefix` | Path prefix | Repository or bucket root | Accepts [templates](#templates). |
| `remotes.hf.<title>.token` | Token name | None | Uses `HF_TOKEN_<NAME>`, then the stored token of that name, then `HF_TOKEN` or the active login. |

### `remotes.zenodo`

Give exactly one of `record`, `concept` or `draft`. A remote with
`concept` or `draft` can also receive builds through `build.dest`; projr
never publishes the record.

| Key | Values | Default | Notes |
|----|----|----|----|
| `remotes.zenodo.<title>.record` | Digits | None | One published version, for reading. |
| `remotes.zenodo.<title>.concept` | Digits | None | The latest version for reading; its new-version draft for publishing. |
| `remotes.zenodo.<title>.draft` | Digits | None | An unpublished deposition. Reading it needs a token. |
| `remotes.zenodo.<title>.files` | List of names or globs | All files | Reading only. Each entry must match a file. |
| `remotes.zenodo.<title>.extract` | `true`, `false` | `false` | Unzips downloaded ZIP files. |
| `remotes.zenodo.<title>.token` | Token name | None | Uses `ZENODO_TOKEN_<NAME>`. Without `token`, projr uses `ZENODO_TOKEN`. |
| `remotes.zenodo.<title>.prefix` | String | The project’s GitHub `owner-repo` | Publishing only. Starts every file name. |

### `remotes.url`

| Key | Values | Default | Notes |
|----|----|----|----|
| `remotes.url.<title>.url` | `https://` URL | None | Required. |
| `remotes.url.<title>.path` | File name | Last URL component | Name inside the raw directory. |
| `remotes.url.<title>.sha256` | 64 hexadecimal characters | None | Verifies the download and pins its version. |
| `remotes.url.<title>.extract` | `true`, `false` | `false` | Unzips a downloaded ZIP file. |

### `remotes.project`

| Key | Values | Default | Notes |
|----|----|----|----|
| `remotes.project.<title>.path` | Path to a local checkout | None | Exactly one of `path` and `repo`. |
| `remotes.project.<title>.repo` | `owner/repo` or `owner/repo@branch` | None | Exactly one of `path` and `repo`. |
| `remotes.project.<title>.profile` | Profile name or list | Producer’s default | Requires `path`. |
| `remotes.project.<title>.stage` | `output`, `dev` | `output` | `dev` requires `path` and reads the producer’s latest development outputs. The build source controls whether to copy or read in place. |

See [inputs from another projr
project](https://satvilab.github.io/projr/articles/configuration.html#inputs-from-another-projr-project)
and [inputs from a URL or
Zenodo](https://satvilab.github.io/projr/articles/configuration.html#inputs-from-a-url-or-zenodo).

## `pipelines`

`pipelines.<name>` defines a named pipeline. Names cannot contain `:` or
`,`. Define either `steps` or `stages`. Put `- pipeline: primary` in
`build.steps` or `dev.steps` to run `primary` at that position. Globs
expand in definition order. Unknown names and unmatched globs are
errors. See [named
pipelines](https://satvilab.github.io/projr/articles/scripts-and-hooks.html#named-pipelines)
and [dependency-aware
stages](https://satvilab.github.io/projr/articles/scripts-and-hooks.html#dependency-aware-stages).

| Key | Values | Default | Notes |
|----|----|----|----|
| `pipelines.<name>.steps` | Paths, globs, exclusions and parallel groups | None | **Replaced whole.** |
| `pipelines.<name>.hooks.pre`, `.post-output`, `.post`, `.both` | Path or list | None | Build-wide hooks, as under `build.hooks`. |
| `pipelines.<name>.stages.<stage>.steps` | Paths, globs, exclusions and parallel groups | None | Required. **Replaced whole.** Stage names cannot contain `:` or `,`. |
| `pipelines.<name>.stages.<stage>.raw` | Directory label, list of labels or mapping | None | A mapping accepts `directories` and/or `files`. Each takes a string or list. |
| `pipelines.<name>.stages.<stage>.raw.files` | File group labels, paths or globs | None | An exact group name selects every member. Prefix a path with `./` to bypass group lookup. Each entry must match at consumption. |
| `pipelines.<name>.stages.<stage>.output` | Directory label, list of labels or mapping | None | Use `directories` and/or `files` as for `raw`. Each label has one producing stage. |
| `pipelines.<name>.stages.<stage>.output.files` | Output file group label or list | None | Register each group under top-level `files`. |
| `pipelines.<name>.stages.<stage>.hooks.pre`, `.post`, `.both` | Path or list | None | Run around the stage. |
| `pipelines.<name>.stages.<stage>.reuse` | `true`, `false` | `false` | Opt in to skipping a stage when its signature and verified outputs match. Requires at least one declared output. |

Stages run in declaration order. Declare each producer before its
consumers. In each phase, build or dev hooks run first, then selected
pipeline hooks in selection order. Each hook runs once per phase.

## `settings`

| Key | Values | Default | Notes |
|----|----|----|----|
| `settings.r.packages.tool` | `auto`, `renv`, `renvvv`, `pak` | `auto` | Automatic restore follows the lockfile format. Install uses renv for renv projects and pak otherwise. |
| `settings.r.packages.restore` | `missing`, `exact` | `missing` | Keep installed versions and report differences, or also replace mismatched versions. |
| `settings.r.packages.install` | `missing` | `missing` | Only request packages absent from the analysis libraries. |
| `settings.r.packages.must-work` | `auto`, `true`, `false` or a mapping | `auto` | Apply one policy to all operations or set `restore`, `install` and `snapshot` individually. See [Preparing R analysis packages](https://satvilab.github.io/projr/articles/configuration.html#preparing-r-analysis-packages). |
| `settings.r.library` | Existing library path or `renv` | Unset | Keep the calling session for projr tools. Use the specified [separate analysis library](https://satvilab.github.io/projr/articles/scripts-and-hooks.html#separate-analysis-library) or the active renv profile’s library for study code, checks, preparation and snapshots. Keep local paths in Git-ignored `_projr-local.yml`. |
| `settings.r.session` | `isolated` or `shared` | `isolated` | Start a process for each R script, hook and standalone R Markdown document. Sharing keeps one process per sequence and disables stage reuse. See [R sessions](https://satvilab.github.io/projr/articles/scripts-and-hooks.html#r-sessions). |
| `settings.r.startup` | `normal` or `exclude-user` | `normal` | Use ordinary site, project and home startup files. To keep only site and project files, choose `exclude-user`. See [startup files](https://satvilab.github.io/projr/articles/scripts-and-hooks.html#startup-files). |
| `settings.r.version` | Quoted, comma-separated numeric version comparisons | Unset | Both the calling and child R must satisfy every comparison. `"4.4"` includes all 4.4 patches. `"4.4.0"` pins one patch. |
| `settings.r.path` | Path to Rscript | Calling R installation | Put in your Git-ignored `_projr-local.yml`. Selects the installation for child R sessions, including Bookdown and reproduction. |
| `settings.python.version` | Quoted, comma-separated numeric version comparisons | Unset | Checked for every build when set. Quote `"3.10"` to select any 3.10 patch. |
| `settings.python.path` | Path to Python | First working `python3` or `python` | Put in your Git-ignored `_projr-local.yml`. `PROJR_PYTHON` takes precedence. For a managed project, builds use `.venv` and replay uses this setting to select its base Python. |
| `settings.version-format` | `major.minor.patch-dev`, `major.minor-dev`, `major-dev`, and the forms with `.` before the last part or `1`/`9000` in place of `dev` | `major.minor.patch-dev` | For a stable version such as `1.2`, use `major.minor-dev`. The default requires a patch component, as in `1.2.0`. The separator must match the format. A final `1` or `9000` fixes the development suffix and is omitted for stable versions. |
| `settings.self-contained-html` | `true`, `false` | `true` | Embeds resources in standalone Quarto and R Markdown HTML. Set `false` to disable embedding (passes `self_contained: false` to standalone R Markdown HTML formats and leaves Quarto’s default); document YAML and `args_engine` take precedence, and Quarto/Bookdown projects are unaffected. |
| `settings.cache-content` | `true`, `false` | `false` | Enables verified file caching. Without a `cache-store` label, the store is `.projr/cache/` in the checkout. |
| `settings.hashing.approach` | `cpp`, `legacy` | `cpp` | Selects the file hashing implementation. |
| `settings.hashing.cores` | Positive whole number | `1` | Files hashed at once: C++ threads with `cpp`, R worker processes with `legacy`. |
| `settings.hashing.algorithm` | `blake3`, `sha256` | `blake3` | For new hashes, stored as `<algorithm>:<hex>`. Older bare MD5 hashes stay readable. |
| `settings.parallel.enabled` | `true`, `false` | `false` | Runs explicit script or pipeline branches concurrently. |
| `settings.parallel.workers` | Positive whole number | `2` | Maximum concurrent steps across pipelines and nested script groups. See [CPU limits](https://satvilab.github.io/projr/articles/scripts-and-hooks.html#choosing-worker-and-thread-limits). |
| `settings.git.ignore-undeclared` | `true`, `false` | `true` | Matches complete suffixes without regard to case on undeclared root files, so `data.csv` and `private.csv.gz` stay out of Git and `parse.csv.R` stays visible. Includes `.gz`, `.bz2`, `.xz`, `.zip` and `.zst` compression for CSV, TSV, JSON, JSON Lines, RDS and RData files. Exempts directories and file groups with Git ignores disabled. Builds check during preparation and again before each Git commit that stages new files. They report newly ignored, untracked files and list them in the detailed log. |

## `parameters`

`parameters` holds any values your scripts read with
[`projr_par_get()`](https://satvilab.github.io/projr/reference/projr_par_get.md).

## `metadata`

Project metadata for a new README and citation files. Existing R
packages use `DESCRIPTION`.

| Key | Values | Default | Notes |
|----|----|----|----|
| `metadata.title` | String | None |  |
| `metadata.description` | String | None |  |
| `metadata.license` | String | None | Recorded only; does not apply a licence. |
| `metadata.url` | String | None |  |
| `metadata.authors` | List of author mappings | None | Each author accepts `given-name`, `family-name`, `email`, `orcid`, `affiliation` (strings) and `role` (string or list). |

## `comp`

A compendium builds several projects in order. See [building several
projects in
order](https://satvilab.github.io/projr/articles/configuration.html#building-several-projects-in-order).

| Key | Values | Default | Notes |
|----|----|----|----|
| `comp.repos` | List of `repos.list` lines | None | **Replaced whole.** Passed to `repos clone` by [`projr_comp_clone()`](https://satvilab.github.io/projr/reference/projr_comp_clone.md). |
| `comp.projects` | List of directory names or mappings | None | **Replaced whole.** Built in order by [`projr_comp_run()`](https://satvilab.github.io/projr/reference/projr_comp_clone.md). |
| `comp.projects[].project` | Directory name | None | Required in the mapping form. |
| `comp.projects[].profile` | Profile name or list | None | That project’s projr profiles. |
| `comp.projects[].build` | `dev`, `patch`, `minor`, `major` | `dev` |  |

## `profile`

`profile` selects profiles when neither the build’s `profile` argument
nor an environment variable does. Only the default and local files can
select projr profiles. A named file can set `profile.quarto` and
`profile.renv` independently.

| Form | Meaning |
|----|----|
| `profile: site-a` or `profile: [site-a, cluster]` | Default projr profiles, earlier ones taking precedence. |
| `profile: {projr: [site-a], quarto: [print], renv: analysis}` | Default projr, Quarto and renv profiles separately. `renv` takes one profile name (or `"default"`). |
| `profile: {projr: {always: [remotes], default: [site-a]}}` | Always-merged projr profiles (overridden by selected profiles) alongside default profiles. |
| `profile: {always: [remotes], default: [site-a]}` | Shorthand for the line above; cannot be combined with `profile.projr`. |

In every list the first-listed profile wins where profiles overlap, as
in Quarto.

The local file’s value takes precedence over the default file’s
(`default` and `always` resolve independently, so a local `default`
keeps the base file’s `always` unless overridden, e.g. with
`always: []`). For Quarto, the `profile` option in `args_engine` and
`QUARTO_PROFILE` take precedence over `profile.quarto`. For renv,
`RENV_PROFILE` takes precedence over `profile.renv` in all files. For
either tool the local file takes precedence, followed by selected
profiles, always-loaded profiles and the default file. A layer can set
one tool’s profile and inherit the other. `profile.renv` selects one
renv profile (`renv/profiles/<name>/renv.lock`) for dependency checks,
snapshots, child R and render sessions, and
[`projr_reproduce()`](https://satvilab.github.io/projr/reference/projr_reproduce.md);
projr never initializes renv and errors before changing files if the
profile has no lockfile or activation. See [renv
profiles](https://satvilab.github.io/projr/articles/configuration.html#renv-profiles).

## Templates

Directory paths, local remote paths, GitHub release tags, S3 and Hugging
Face prefixes and `build.git.tag` can contain these placeholders. Quote
a YAML string that starts with `@`. A placeholder ends at the end of the
string or before `-`, `_`, `.`, a space or a path separator; anything
else stays literal. See [naming a destination for a branch or
build](https://satvilab.github.io/projr/articles/configuration.html#naming-a-destination-for-a-branch-or-build).

| Placeholder | Value |
|----|----|
| `@version` | The build version with one `v`, such as `v1.2.3`. Requires a project version. |
| `@branch` | The branch, encoded as one path component (`feature/foo` becomes `feature_2ffoo`). A detached checkout uses the commit SHA. |
| `@uuid` | One UUIDv4 per build. |
| `@git-tag` | The build’s Git tag, or `@version` without `build.git.tag`. Not allowed in `build.git.tag`. |

## Overrides outside the configuration

Build arguments and environment variables can override some keys for one
run. See
[`vignette("environment")`](https://satvilab.github.io/projr/articles/environment.md)
for the full list of environment variables.

| Setting | Overrides | Notes |
|----|----|----|
| `profile` build argument | `PROJR_PROFILE`, `profile` key |  |
| `PROJR_PROFILE` | `profile` key | Comma- or semicolon-separated. |
| `QUARTO_PROFILE` | `profile.quarto` | `args_engine` `profile` option takes precedence. |
| `PROJR_PYTHON` | `settings.python.path` | Path or command for one run. |
| `QUARTO_PATH` | Quarto CLI discovery | Path to the `quarto` executable when rendering or inspecting via the CLI fallback. |
| `RENV_PROFILE` | `profile.renv` | Single renv profile name (or `"default"`). |
| `pipeline` build argument | `dev.steps`, `build.steps` | Runs only the supplied pipeline names or globs. Cannot be combined with `steps`. |
| `steps` build argument | `dev.steps`, `build.steps` | Replaces the entire selection. [`character()`](https://rdrr.io/r/base/character.html) skips scripts, documents and pipelines. |
| `clear_output` build argument | `PROJR_CLEAR_OUTPUT`, `build.clear-output` | Production builds only. |
| `clear_staging` argument of [`projr_build_dev()`](https://satvilab.github.io/projr/reference/projr_build_dev.md) | `dev.clear-staging` | `NULL` uses the active configuration, falling back to `true`. |
| `PROJR_CLEAR_OUTPUT` | `build.clear-output` | `pre`, `post` or `never`; production builds only. |
| `archive_github`, `archive_local` build arguments | `build.dest` | Add a one-off archive for one build. |
| `force_stages` build argument | Stage reuse | `TRUE` or qualified stage names. |
| `GITHUB_PAT_<NAME>`, `HF_TOKEN_<NAME>`, `ZENODO_TOKEN_<NAME>` | Remote `token` names | Hold the tokens that `token: <name>` refers to. |
