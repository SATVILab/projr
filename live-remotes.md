# Manual workflow tests

From the project checkout, run:

``` sh
Rscript --vanilla .github/scripts/test-workflows.R smoke
```

Use a local R test library with the projr check dependencies. If you
already have `pak`, set up that library from this checkout with:

``` sh
Rscript --vanilla -e 'pak::local_install_dev_deps(upgrade = FALSE); pak::pkg_install("decor", upgrade = FALSE)'
```

In GitHub Actions, dispatch **live-remotes** with the default backend
`local`. Both routes use temporary projects and require no service
accounts, tokens or remote setup.

| Tier | Local fixtures | S3 and Hugging Face |
|----|----|----|
| `smoke` | A single checkout moves directories, then restores pinned and current inputs with an empty cache. Direct-input fixtures compare copy and direct reads. | Publish and restore one build |
| `standard` | Adds dependent compendium builds and broader local publishing and restore coverage. | Publish two versions and restore both the pinned and current version |
| `comprehensive` | Adds shared staging, stage reuse, renderer checks, interrupted publication and local versus cloned replay. | Check that restoration protects local changes until explicitly cleared |

Select the same tier on the command line or in Actions. Put Pandoc 2.8
or newer on `PATH` for the standard and comprehensive Bookdown checks,
and Quarto for the comprehensive renderer checks. The Actions job sets
up the renderers for the selected tier. The test output reports skipped
cases.

The optional backends below run real service I/O. Choose `all` in
Actions to run all four jobs, with inputs and credentials supplied for
the hosted services.

## S3 on a disposable local server

With Docker and the R package `paws.storage` installed, run:

``` sh
bash .github/scripts/test-s3.sh standard
```

This starts a fresh S3-compatible RustFS container on a free loopback
port and removes it at the end. It uses fixture credentials and a
temporary bucket. The Actions `s3` job runs the same command with the
tier selected at dispatch.

## Hugging Face Hub

Create a dedicated scratch dataset repo in your account and give a
fine-grained token write permission for that dataset. Install
`huggingface_hub[hf_xet]` in a Python environment and make its
interpreter available on `PATH` or through `PROJR_PYTHON`. With your
token set in `HF_TOKEN`, run:

``` sh
PROJR_SMOKE_HF_REPO=your-user/projr-smoke \
  Rscript --vanilla .github/scripts/smoke-remotes.R hf standard
```

Each invocation prints its unique `smoke-<id>` path before uploading.
After reviewing the results, you can remove that prefix from your
scratch dataset. In Actions, use `backend: hf` and
`hf_repo: <owner/repo>` with a token provided as the repository secret
`HF_TOKEN_TEST`.

## Zenodo Sandbox

Create a token with `deposit:write` in your [Zenodo Sandbox
account](https://sandbox.zenodo.org). With the token set in
`ZENODO_SANDBOX_TOKEN`, run:

``` sh
Rscript --vanilla .github/scripts/smoke-remotes.R zenodo
```

The smoke tier publishes projr artifacts into a new unpublished draft
and restores the sample from that draft. It prints the draft URL and ID.
Review and discard that specific draft in the Sandbox UI when finished.
Pass `PROJR_SMOKE_ZENODO_CONCEPT=<id>` to also check that an existing
published Sandbox concept resolves. Access to that concept is read-only.
Zenodo runs the smoke tier for any selected tier.

In Actions, use `backend: zenodo` with the token provided as the
repository secret `ZENODO_SANDBOX_TOKEN`. Set `zenodo_concept` for the
optional read check.

## GitHub Releases

The local tiers include GitHub Releases fixture coverage where
applicable. To test the live API in a separate scratch repository, see
the [GitHub Releases
fixture](https://satvilab.github.io/projr/live-release-fixture.md).
