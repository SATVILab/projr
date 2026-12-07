# Collaboration

Suppose two people start from version `1.2.0`. One changes the analysis
and the other adds a figure. Their source edits may merge cleanly, but
if both run a patch build, both will call their result `1.2.1`. Decide
which branches publish versions and give each publishing branch its own
archive.

## Share one release branch

If everyone wants the same series of results, publish from one branch.
Add this setting to the existing `build` section of `_projr.yml` to
choose `main`.

``` yaml
build:
  restrictions:
    branch: main
```

1.  **Develop in your own checkout.** Run
    [`projr_build_dev()`](https://satvilab.github.io/projr/reference/projr_build_dev.md)
    on your working branch to inspect the results. Commit the scripts,
    documents, and configuration changes you want reviewed. A
    development build can set the local development version on a fresh
    clone of a release. Review `git diff` before committing.
2.  **Merge the reviewed changes.** When both contributions belong in
    the same release, merge both before building. This gives the build
    one set of inputs and one set of results to record.
3.  **Publish from an up-to-date checkout of `main`.** Use one
    designated publisher or queue production builds in CI. Start each
    build from the latest branch tip when its turn comes. In a clean
    release checkout, run
    `projr_build_patch(msg = "Update the analysis and add the figure")`.
    In an unattended job, pass `project = "."` from the checkout root.

Use a separate checkout for publishing if you have unfinished work. By
default, a production build can commit tracked edits and untracked files
outside the ignore rules. Setting `build.git.add-untracked: false` still
allows tracked edits into the build commit. Stage any new scripts or
documents the release needs. A production build also stages its required
release records, including its version, changelog, JSON build record and
manifest files. If a Git ignore rule excludes a required new record,
projr identifies the file before committing.

## Publish a version series on each branch

A maintenance branch may need to publish a correction while `main` is
already working on a new analysis. Put `@branch` in the archive address
so that each branch has its own series. This example allows both
branches to build and uses one GitHub release per branch.

``` yaml
remotes:
  github:
    results:
      tag: "results-@branch"
build:
  restrictions:
    branch: [main, maintenance]
  dest: results
```

The first patch from `1.2.0` on `main` goes to the GitHub release
`results-main`. A patch from the same version on `maintenance` goes to
`results-maintenance`. Both can be `1.2.1`. Give a colleague the branch,
release tag and build version when sharing a result. For example, to
retrieve the maintenance output from another checkout, replace
`owner/study` with your repository.

``` r

projr::projr_get_github(
  repo = "owner/study@maintenance", tag = "results-maintenance",
  version = "1.2.1", label = "output", out = "download"
)
```

For a shared filesystem, use `path: "/shared/study/archives/@branch"`
under `remotes.local.results`, replacing the example path with the
shared directory you use. In a tag or path, `feature/model` becomes
`feature_2fmodel`. In CI, check out the named branch because a detached
checkout expands `@branch` using the commit SHA. [Destination
templates](https://satvilab.github.io/projr/articles/configuration.html#naming-a-destination-for-a-branch-or-build)

When a maintenance fix also belongs on `main`, apply the source change
to `main` and build its next version there. Keeping the fix in its own
commit makes it easy to cherry-pick. The maintenance build’s changelog,
JSON build record and manifest rows describe the maintenance result and
stay on that branch.

## What happens to projr records when branches merge

Development builds
([`projr_build_dev()`](https://satvilab.github.io/projr/reference/projr_build_dev.md))
leave version numbers, build records, manifests and `CHANGELOG.md`
untouched once a branch is on a development version. Production builds
([`projr_build_patch()`](https://satvilab.github.io/projr/reference/projr_build.md),
[`projr_build_minor()`](https://satvilab.github.io/projr/reference/projr_build.md),
[`projr_build_major()`](https://satvilab.github.io/projr/reference/projr_build.md))
update four tracked bookkeeping surfaces:

| File | On a merge of two branches with production builds |
|----|----|
| `VERSION` (and `DESCRIPTION` `Version:`) | Single version string; always conflicts if both sides bumped. |
| `.projr/builds/v<version>.json` | One file per version. Merges cleanly when versions differ; conflicts directly when both branches built the same version. |
| `.projr/manifests/<label>/files-<sha256>.csv` | Content-addressed immutable file lists; never conflict. |
| `.projr/manifests/<label>/versions.csv` | Sorted by numeric version and records each snapshot’s earliest `directory_version`. Always conflicts when both sides built and hashed the same label. |
| `CHANGELOG.md` | Generated in descending version order from `.projr/builds/`. Always conflicts at the top when both sides ran production builds. |

How to reconcile depends on which branches ran production builds:

1.  **Stale branch with only development builds merging an advancing
    `main`.** Because the stale branch never ran a production build,
    `git merge main` (or `git rebase main`) fast-forwards `main`’s
    `VERSION`, `.projr/builds/`, `.projr/manifests/` and `CHANGELOG.md`
    without bookkeeping conflicts. You only resolve ordinary source-file
    conflicts, then build on `main`.
2.  **Two branches with *different* production versions (for example
    `1.2.1` and `1.3.0`).** Keep both `.projr/builds/v*.json` files,
    take the higher version in `VERSION` (and `DESCRIPTION`), combine
    each `.projr/manifests/<label>/versions.csv` so rows stay sorted by
    numeric version with valid `directory_version` values (do not use
    Git `merge=union`, which can leave rows unsorted or
    `directory_version` invalid), and rebuild `CHANGELOG.md` with
    `projr_changelog(regenerate = TRUE)`. While the merge is in
    progress,
    [`projr_reconcile()`](https://satvilab.github.io/projr/reference/projr_reconcile.md)
    does all of this for you.
3.  **Two branches with the *same* production version (for example both
    built `1.2.1`), or a stale branch with unpublished local builds.**
    Two different production builds cannot share one version number.
    Keep `main`’s bookkeeping (`VERSION`, `DESCRIPTION` `Version:`,
    `CHANGELOG.md`, `.projr/builds/` and `.projr/manifests/`), merge
    only the source and analysis changes from the other branch, and run
    a fresh production build (such as `1.2.2`) on the combined
    repository. `projr_reconcile(strategy = "ours")` keeps the current
    branch’s bookkeeping (`"theirs"` keeps the incoming branch’s).
    [`projr_reconcile()`](https://satvilab.github.io/projr/reference/projr_reconcile.md)
    stops without changing files when it finds two builds of the same
    version.

``` r

# After `git merge` reports conflicts in projr's bookkeeping files:
projr_reconcile()                  # different versions: combine histories
projr_reconcile(strategy = "ours") # same version: keep this branch's records
```

[`projr_reconcile()`](https://satvilab.github.io/projr/reference/projr_reconcile.md)
refuses to run while other files still have conflicts, and leaves the
merge commit to you unless `commit = TRUE`.

For `build.restrictions.branch` (`true` allows any branch by default;
`false` or `[]` allows none; a branch name or list restricts production
builds to those branches) and `not_behind_git`/`not_behind_remote`, see
the [configuration
reference](https://satvilab.github.io/projr/articles/config-reference.html#build.restrictions).

## Keep working files in each checkout

Keep writable caches, output, and documentation directories inside each
checkout. The default staging directory under `.projr/` already does
this. Two clones pointed at the same writable cache can both use the
same version folder, and a production build can clear that folder while
the other person is using it. Write results through
`projr_path_get("output", "result.csv")` so development builds use the
staged location. Share completed results through a named archive.

## Recover when a collaborator gets there first

If preflight reports that your checkout is behind Git upstream, run
`git pull --ff-only` from a clean checkout that can fast-forward. If
branches diverged, inspect
`git log --oneline --left-right 'HEAD...@{upstream}'` and integrate
upstream while preserving your edits. Use
[`projr_reconcile()`](https://satvilab.github.io/projr/reference/projr_reconcile.md)
for merge conflicts limited to projr bookkeeping. If an archive is
ahead, the preflight report names the version to integrate and includes
the publishing branch and commit when those are available.

A stuck checkout lock has its own recovery command. Preview it with
`projr_build_unlock(project = ".")` and check any saved recovery files
before confirming removal. See [Build
process](https://satvilab.github.io/projr/articles/build-process.md) for
the steps.

**The branch advanced during your build.** With Git pushing enabled,
projr pushes the build commit before uploading the results. If Git
rejects the push, your local build commit still holds your work. Fetch
the upstream branch and inspect both histories. To keep the attempted
build for comparison, give its commit a local branch name.

``` sh
git branch saved-build-attempt HEAD
git fetch
git log --oneline --left-right 'HEAD...@{upstream}'
```

Start a fresh checkout at the updated branch tip, bring across any
source changes that still need to land, then build the next version.
Choosing either side of a conflict in
`.projr/manifests/<label>/versions.csv` can associate a version with the
other person’s files. A fresh build records the hashes for the combined
analysis.

**An archive advanced during your build.** projr checks its publication
history again after claiming that destination and before sending files.
Inspect the branch and version that reached the archive. If two branches
share the same address by mistake, give them distinct destinations using
`@branch` before their next builds. A retry stops if another writer has
since changed the archive.

**The publisher was killed while updating a local, GitHub or S3
archive.** Keep the original checkout and its
`.projr/publication-recovery/` directory. A local archive also keeps its
backup under its own `.projr/`. For S3, the checkout keeps backups of
the objects the publication changed. The S3 publishing connection needs
read access to those objects, and the checkout needs disk space for
their previous bytes. On the same machine, confirm the writer and its
children have exited. If it left the checkout’s `.projr/build.lock`,
clear that checkout lock first. Leave the local or S3 archive’s
`.projr/build.lock` or the GitHub release asset `projr-manifest.lock` in
place. The archive claim protects the rollback. The next production
build or publication retry from the original checkout verifies the
backups and restores the previous payload and metadata under that claim.
Then it releases the claim and can publish again. Readers refuse the
archive while the claim is present.

A process killed between acquiring the archive claim and installing the
journal leaves a claim that needs operator review. This publication has
yet to change payload or metadata at that point. A legacy claim or a
missing recovery directory can look the same. Confirm the writer has
exited, then identify the last completed archive version and compare its
files and metadata to the recorded manifest. Restore from an independent
verified copy if they differ. Then remove the local or S3 archive’s
`.projr/build.lock` or the release’s `projr-manifest.lock` asset, set
aside any unusable recovery state, and retry. For a Hugging Face
repository, recover from a previously completed copy, such as its last
completed tag, before removing `.projr/publish.json`.

An ephemeral CI runner can lose the checkout, journal and publication
retry receipt when its job ends. Keep the original checkout and these
files if the runner must support automatic retry after an interruption.

**Git accepted the build, but an upload was interrupted.** Keep the
original checkout, including its Git-ignored
`.projr/pending-publications/` folder. Pushed builds temporarily store a
copy of the selected files there until publication succeeds, so allow
enough disk space in the publishing checkout. After fixing the cause of
the upload failure, run
`projr_publish_retry(project = ".", version = "1.2.1")` on the
publishing branch, substituting your build version. Keep the original
upstream and destination settings. projr verifies the saved files
against the accepted Git build and retries the outstanding destinations.
A retry skips scripts and hooks. If your workflow requires a post-build
hook, check whether it still needs to run after an interrupted upload.

**A CAS snapshot was published, but its locator commit could not be
pushed.** The locator is the Git record that connects this checkout to
the archived snapshot. Keep its local commit. If the upstream branch
advanced, merge the locator commit into that branch, preserving the
original commit in its history. Then retry publication from the original
checkout. projr skips the destinations already marked complete.
