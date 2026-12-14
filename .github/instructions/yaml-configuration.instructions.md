---
applyTo: "**/*.{yml,yaml}"
---

# YAML Configuration Guidelines for projr

## Purpose & Scope

Guidelines for working with YAML configuration files in projr, including `_projr.yml`, build scripts, hooks, and validation.

---

## YAML Configuration Structure

The package uses YAML configuration (`_projr.yml`) for project settings.

### Key Configuration Areas

- `settings.hashing.approach` selects `cpp` (default) or `legacy`.
- `settings.hashing.cores` is the maximum number of workers used for file hashing. It defaults to one.
- `directories` - Directory labels, paths, ignore settings
- `build.renv` - Snapshot mode for production builds. `auto` detects renv, `true` requests snapshots, and `false` disables them.
- `build.git` - Git commit, push, add-untracked settings
- `build.restrictions` - Build restrictions (e.g., branch restrictions)
- `build.steps` - Scripts to build (overrides auto-detection)
- `build.hooks` - Pre/post build hooks
- `dev.steps` - Development-specific build scripts
- `dev.hooks` - Development-specific hooks
- `metadata.version-format` - Version string format

---

## Build Steps Configuration

### Purpose

Explicitly specify which documents/scripts to build instead of relying on automatic detection.

### YAML Structure

```yaml
# Production build scripts
build:
  steps:
    - prepare.R
    - pipeline: study
    - report.qmd

pipelines:
  study:
    steps: [analysis.R]

# Development build scripts (exclusive override)
dev:
  steps:
    - quick-test.qmd
```

### Key Points

- Use ordered step lists for build, dev, pipeline and stage selections. Parallel branch mappings use `steps` and optional `writes`.
- Only build and dev lists may select pipelines. Expand each reference in place and each glob in definition order. Run a pipeline once at its first match. Apply exclusions only within their own list.
- `dev.steps` replaces `build.steps` whole. When omitted, dev inherits the production sequence and skips pipeline and stage hooks. Explicit dev pipeline selections include them.
- Run the mode's hooks first in each phase, then the selected pipelines' hooks in order.
- For one build pass `steps` to replace the whole sequence or `pipeline` to run only the named pipelines. An empty step list skips all scripts, documents and pipelines. Separately configured lifecycle hooks still run.

---

## Build Hooks Configuration

### Purpose

Run custom scripts before (pre) or after (post) the build process.

### YAML Structure

```yaml
build:
  hooks:
    pre:
      - setup.R
      - download-data.R
    post:
      - cleanup.R
      - send-notifications.R
    both:
      - log-timestamp.R

dev:
  hooks:
    pre: dev-setup.R
    both: dev-logger.R
```

### Key Points

- Hooks are stored as simple character vectors (no titles, no "path" keys)
- Three stage keys: `pre` (before build), `post` (after build), `both` (both stages)
- `build.hooks` are always ignored in dev runs
- `dev.hooks` are always ignored in production runs
- Hooks run in the order specified in `_projr.yml`
- Hooks are NOT run in the same environment as the build process

### Hook Execution Timing

- **Pre-build hooks**: Run after version bump, before Git commit
- **Post-build hooks**: Run after Git commit, before distributing artifacts

---

## Build Restrictions Configuration

### Purpose

Control which branches can perform production builds and whether to check if the branch is behind its remote upstream. Allows restricting builds to specific branches (e.g., `main`, `release`) while allowing development builds on any branch.

### YAML Structure

```yaml
build:
  restrictions:
    branch: main       # Only allow builds on main branch
    not_behind: true   # Check if branch is behind remote (default: true)
    # OR
    branch:            # Allow builds on multiple branches
      - main
      - release
      - hotfix
    not_behind: false  # Disable upstream check
    # OR
    branch: true       # Allow builds on any branch (default, can be omitted)
```

### Key Points

- Restrictions only apply to production builds (`projr_build_*()` functions), NOT dev builds (`projr_build_dev()`)
- **branch**:
  - `branch: true` (default) - Allows builds on any branch
  - `branch: c("main", "dev")` - Only allows builds on specified branches
  - `branch: false` - Restricts builds on all branches (rarely useful)
- **not_behind**:
  - `not_behind: true` (default) - Build fails if branch is behind remote upstream
  - `not_behind: false` - Disables the check for being behind remote
- If not in a Git repository, restrictions are not enforced
- Error messages clearly indicate current branch and allowed branches

### Setting Restrictions

```r
# Allow builds only on main branch
projr_yml_restrictions_set(branch = "main")

# Allow builds on multiple branches
projr_yml_restrictions_set(branch = c("main", "dev", "release"))

# Remove restrictions (allow on any branch)
projr_yml_restrictions_set(branch = TRUE)

# Disable check for being behind remote
projr_yml_restrictions_set(not_behind = FALSE)

# Set both branch and not_behind restrictions
projr_yml_restrictions_set(branch = "main", not_behind = FALSE)
```

---

## File Existence Validation

Validate the selected scripts, pipeline names and globs before hooks or
file changes. With no selection, use automatic discovery.

`.yml_hooks_check_exist()` validates the paths in `build.hooks` and `dev.hooks`.

---

## YAML Validation

The `projr_yml_check()` function validates the entire `_projr.yml` configuration.

### Validated Sections

- **Directories** - Directory labels, paths, ignore settings (labels must not end in `-empty`)
- **Build settings** - Git, dest, and label configurations
- **Build restrictions** - build.restrictions.branch is logical or character
- **Dev settings** - dev.steps and dev.hooks keys
- **Metadata** - metadata.version-format
- **Steps** - ordered paths, globs, exclusions, parallel groups and pipeline references
- **Hooks** - build.hooks and dev.hooks structure (pre/post/both stages)
- **Cite** - build.cite is either logical or list with valid keys

### When Adding New YAML Options

1. Add validation logic to appropriate check function in `R/yml-check.R`
2. Add the check function to `projr_yml_check()` if it's a new top-level category
3. Write tests in `tests/testthat/test-yml-check.R` covering valid and invalid configurations

---

## Code Examples

```yaml
# Ordered steps and phase hooks
build:
  steps:
    - analysis.qmd
    - report.Rmd
  hooks:
    pre:
      - setup.R
    post:
      - cleanup.R

```

The following example fails validation because both lists contain unsupported mappings.

```yaml
# Invalid path mapping
build:
  steps:
    - path: analysis.qmd  # Wrong!
      title: "Analysis"  # Wrong!
  hooks:
    pre:
      - path: setup.R  # Wrong!
        title: "Setup"  # Wrong!
```

---

## Common Pitfalls

- Use plain paths for script entries.
- Don't create nested structures for hooks - they're simple character vectors
- Distinguish omitted `dev.steps` from an explicit empty list.
- Remember `build.hooks` are ignored in dev runs; use `dev.hooks` for dev-specific hooks
- File paths in scripts/hooks are relative to project root
- Directory labels must not end in `-empty` (e.g., `output-empty` is invalid)

## Working with YAML in R

- Configuration is read and managed through `yml-*.R` files
- Functions like `.yml_dir_get_label_*()` retrieve configuration values
- Use existing YAML helper functions rather than reading files directly
