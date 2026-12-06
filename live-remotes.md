# Manual live-remote smoke tests

All regular CI runs mock remote services offline. Use these short smoke
checks before a release or after touching a remote backend, either via
GitHub Actions (`live-remotes.yaml`, `workflow_dispatch` only) or
locally on your own machine.

## 1. S3 (via local MinIO or real bucket)

1.  Start a local MinIO container (no cloud account needed):

    ``` sh
    docker run --rm -p 9000:9000 \
      -e MINIO_ROOT_USER=minioadmin -e MINIO_ROOT_PASSWORD=minioadmin \
      minio/minio:latest server /data
    ```

2.  Create a bucket (`projr-smoke`) and run the round-trip smoke script:

    ``` sh
    export AWS_ACCESS_KEY_ID=minioadmin AWS_SECRET_ACCESS_KEY=minioadmin
    export AWS_REGION=us-east-1 AWS_ENDPOINT_URL=http://127.0.0.1:9000
    Rscript -e 'paws.storage::s3(config = list(region="us-east-1", endpoint="http://127.0.0.1:9000", s3_force_path_style=TRUE))$create_bucket(Bucket="projr-smoke")'
    Rscript .github/scripts/smoke-remotes.R s3
    ```

3.  **Check:** output ends with
    `PASS [s3]: built, uploaded, deleted local _raw_data/, restored, and matched payload`.

In CI: dispatch **live-remotes** with `backend: s3` (spins up MinIO
automatically, zero secrets needed).

## 2. Hugging Face Hub

1.  Create a scratch dataset repo (e.g. `your-user/projr-smoke`) and a
    fine-grained token with write access to **only** that repo.

2.  Ensure Python has `huggingface_hub[hf_xet]`, then run:

    ``` sh
    export HF_TOKEN="<your-scoped-token>"
    export PROJR_SMOKE_HF_REPO="your-user/projr-smoke"
    Rscript .github/scripts/smoke-remotes.R hf
    ```

3.  **Check:** output ends with `PASS [hf]: ...`, and the repo on
    Hugging Face shows the `smoke-<id>` prefix and restored `sample.txt`
    matches.

In CI: save the token as repo secret `HF_TOKEN_TEST`, then dispatch
**live-remotes** with `backend: hf` and `hf_repo: <owner/repo>`.

## 3. Zenodo Sandbox

1.  Create an account and personal access token (`deposit:write`,
    `deposit:actions`) on <https://sandbox.zenodo.org>, and publish one
    dummy record to get its **concept ID** (never use production
    `zenodo.org` for smoke tests).

2.  Run:

    ``` sh
    export ZENODO_TOKEN="<your-sandbox-token>"
    export PROJR_ZENODO_API="https://sandbox.zenodo.org/api"
    export PROJR_SMOKE_ZENODO_CONCEPT="<concept-id>"
    Rscript .github/scripts/smoke-remotes.R zenodo
    ```

3.  **Check:** output prints `PASS [zenodo]: uploaded draft ...`. Open
    <https://sandbox.zenodo.org/me/uploads>, verify
    `smoke-<id>-raw-data-v0.0.1.zip` and `smoke-<id>-projr.zip` appear
    on the new draft, then discard the draft.

In CI: save the token as repo secret `ZENODO_SANDBOX_TOKEN`, then
dispatch **live-remotes** with `backend: zenodo` and
`zenodo_concept: <concept-id>`.

## 4. GitHub Releases

1.  In a dedicated scratch GitHub repo (never `SATVILab/projr`), create
    a fresh folder with `_raw_data/sample.txt`, set `GITHUB_PAT`, and
    run in R:

    ``` r

    library(projr)
    projr_build_patch("gh smoke", archive_github = TRUE)
    unlink("_raw_data", recursive = TRUE)
    projr_restore()
    readLines("_raw_data/sample.txt")
    ```

2.  **Check:** [`readLines()`](https://rdrr.io/r/base/readLines.html)
    matches the original file, and the scratch repo’s `archive` release
    contains `raw-data-v0.0.1.zip` and `projr.zip`. Delete the test
    release and tag afterwards.

For automated CI checks of GitHub Releases, see
[live-release-fixture.md](https://satvilab.github.io/projr/live-release-fixture.md).
