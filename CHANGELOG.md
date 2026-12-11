# Technical changelog

## 0.23.3

- Run compendium builds with each checkout’s own R startup settings and
  exercise local workflows through credential-free test tiers (#1312).
- Recheck local archive generations after resolving direct inputs and
  before running consumer hooks or scripts (#1317).
- Stage and verify only planned writes during local dev `sync-diff`
  fetches. Retain the complete verified input snapshot for offline
  restore when content caching is enabled (#1312).
- Preserve the configured S3 client for signing and requests. Send the
  signed `Content-MD5` header on streamed uploads and close upload files
  when GitHub or Zenodo requests finish.
- Read GitHub CAS locators from the producer commit and shorten private
  reproduction worktree paths on Windows.
- Protect checkouts, raw inputs and CAS stores during build cleanup and
  local publication. Preserve unreadable old stages and keep fetch
  records aligned with versioned raw paths across rollback and retry
  (#1312).

## 0.23.2

- Bind development input labels to a local project’s completed output
  paths for the lifetime of a build, including its renderer sessions
  (#1305).
- Resolve whole-directory inputs from pinned local archives and
  per-label `latest` stores. Check file names against the manifest by
  default, or hash the payload in place with `inspect: file` (#1303).
- Exclude private source staging directories from input scans and
  package builds. Keep rollback backups through restore and exclude them
  from CAS publication (#1306).
- Preserve live checkout lock detection on macOS when serialized process
  start times lose precision.
- Reserve short, unique directories for local and Zenodo publication
  backups to reduce the risk of exceeding Windows path limits.

## 0.23.1

- Keep Quarto CLI arguments on older R wrappers through `pandoc_args`.
  When the wrapper cannot express a requested option, check CLI support
  before choosing a direct, synchronous render (#1297).
- Preserve older Git and S3 workflows with capability checks. Use
  Signature V4 for S3 presigned URLs, and require conditional uploads
  for S3 publication claims (#1297).
- Document the tested minimums for citation generation and Git-free
  fallbacks, and check uv script support before running the Hugging Face
  helper (#1297).
- Test historical dependencies on R 4.1 and current dependencies on
  current R (#1297).

## 0.23.0

- Preview and apply local archive retention with
  [`projr_remote_prune()`](https://satvilab.github.io/projr/reference/projr_remote_prune.md).
  Check the preview before confirming its token. The confirmed operation
  records retirement before deleting verified payloads and protects
  shared and inherited snapshots still needed by retained builds. Use
  `resume = TRUE` on the original host after an interruption. A later
  preview can reclaim a previously protected donor once its last
  retained reference is gone (#230, \#1290, \#1293).
- Local publication preflight rejects overlapping archive and analysis
  paths, including hashed cache directories and cache directories
  published by another selected destination (#1291).
- Preserve the standard cache directory exclusion when checking it
  outside a projr project (#1292).

### Retention limits

- Retention supports ordinary, fixed-path, label-prefixed local archives
  with modern publication histories and three-component build versions.
  S3, GitHub and content-addressed archive pruning remain open under
  \#230.
- Use retention-aware projr clients for online reads and writes to a
  pruned archive. A retired build can still be recovered from a verified
  offline cache or an independent archive that kept it.
- Keep the original archive claim and journal together for recovery. A
  kill before the journal was written can require manual claim recovery.

## 0.22.0

- Group titles that publish to the same archive under one claim. Publish
  completion metadata only after every selected title finishes. Use
  [`projr_publish_retry()`](https://satvilab.github.io/projr/reference/projr_publish_retry.md)
  to resume an accepted build from the original checkout. Use
  [`projr_build_unlock()`](https://satvilab.github.io/projr/reference/projr_build_unlock.md)
  to inspect an abandoned checkout lock.
- Publish to native Hugging Face Storage Buckets with Xet and transfer
  ordinary S3 payloads concurrently. With 250 files, 40 ms per Moto
  request and the same concurrent transfer code, batching S3 journal
  backups reduced a fresh complete publication from 22.1 to 6.4 seconds
  and a full latest replacement from 39.5 to 10.3 seconds. Both archives
  passed verification.
- Reproduce with verified archived cache inputs and report the replay
  mode and snapshot IDs. Set `settings.cache-content: true` to retain
  verified input objects in `.projr/cache/` for offline restores. A
  cache label with `cache-store: true` relocates the store without
  enabling retention.
- Check and record R and Python versions. Opt in to a project Python
  environment for local builds and reproduction, using uv or pinned
  requirements.
- Generate GitHub Actions workflows for production builds and isolated
  cold reproduction. Clarify the migration from legacy YAML script
  hooks.

### Recovery and validation limits

- Local, GitHub and S3 recovery requires the original checkout and a
  complete journal. A crash before journal creation, lost recovery
  state, or an unconfirmed writer requires operator verification. S3
  rollback assumes consistent endpoint listings under the publication
  claim. The performance and recovery tests used Moto. A live Hugging
  Face S3 gateway was outside these checks.
- An ephemeral Actions runner can discard the receipt and saved payloads
  needed to recover an interrupted publication, including an HF bucket
  close. Keep the original checkout and its recovery state on a
  persistent runner when automatic retry is required.
- Authenticated native HF bucket writes, restores and retries were
  tested with mocks. Live checks covered public Xet reads, including
  zero-byte files and rejection of a stale generation.
- The generated hosted workflows reject managed Python environments.
  Local replay verifies the requirements lock contents. Distribution
  artifact hashes, multi-platform requirements locks, and managed Python
  in notebooks and rendered documents are follow-up work.
- Linux Bubblewrap fixtures exercised both R dependency methods. A
  hosted end-to-end run and exact replay of a public cross-repository
  archive remain unverified. Some renv versions request Git repository
  metadata during the offline phase even after locked sources have been
  staged.

## 0.21.1

- Production builds no longer fail with “subscript out of bounds” after
  copying the built package when another output directory has no
  `package: true`.
- Production builds stop before running scripts if Git ignores a
  required build record path, naming the ignore rule (#1260).
- projr compiles on Windows with R 4.1 (Rtools40).
- Reading YAML configuration no longer warns “incomplete final line
  found”.
- The `CITATION.cff` version update handles files without a
  `preferred-citation` block and unquoted versions; a `DESCRIPTION`
  without a `Package` field no longer breaks package-name lookup.

## 0.21.0

- Production builds no longer bump to a development version afterwards;
  `post` hooks see the released version (#1234).
- `profile.renv` selects one renv profile for a build’s checks,
  snapshots, child sessions and
  [`projr_reproduce()`](https://satvilab.github.io/projr/reference/projr_reproduce.md)
  (#1232); `profile.always` and `profile.default` shorthand for
  `profile.projr.*`, first listed wins.
- `parallel` script groups accept standalone `.Rmd` and `.qmd` documents
  (#1233).
- Quarto renders through the Quarto CLI when the quarto R package is
  missing (#1237).
- `settings.self-contained-html: false` also applies to standalone R
  Markdown HTML (#1241).
- [`projr_restore_repo()`](https://satvilab.github.io/projr/reference/projr_restore_repo.md)
  and
  [`projr_restore_repo_wd()`](https://satvilab.github.io/projr/reference/projr_restore_repo.md)
  accept `version` (#1230).
- New
  [`projr_reconcile()`](https://satvilab.github.io/projr/reference/projr_reconcile.md)
  resolves Git merge conflicts in projr’s records.
- New
  [`projr_cache_clear()`](https://satvilab.github.io/projr/reference/projr_cache_clear.md);
  uv and GitHub metadata caches live under
  [`tools::R_user_dir()`](https://rdrr.io/r/tools/userdir.html) and are
  pruned. Runnable or `\donttest` examples on every help page;
  `options(projr.supervise = FALSE)` turns off the build session’s
  processx supervisor (CRAN preparation).
- `projr_init_prompt()` (deprecated since 0.16.0) is removed.
- Fixes: macOS builds (“missing value where TRUE/FALSE needed”), Windows
  path-length checks and `clear-output: post` on Windows, malformed
  UTF-8 filenames in hashing, the build session’s library paths, and
  leftover forked hashing workers.

## 0.20.0

- Build R scripts, hooks and R Markdown run in one separate R session
  per build, leaving the caller’s session unchanged; `PROJR_PROFILE` is
  restored exactly and
  [`projr_init_renviron()`](https://satvilab.github.io/projr/reference/projr_init_renviron.md)
  asks before writing (#146).
- New `post-output` hook phase; `post` hooks run after publication and
  the development version, and a failing `post` hook is reported after
  the build is recorded (#1174). Prerequisites and credentials are
  checked before `build.source` fetches, and help and citation files are
  generated before the output package is built (#1174).
- `clear-output: post` keeps files scripts write directly to final
  output folders (#1174).
- New opt-in `directories.scripts*` class with `@<label>/...`
  references.
- C++ speed-ups: one-pass directory walking (#1197), reflink recovery
  snapshots (#1195), threaded hashing with `settings.hashing.cores`
  (#1196), CAS copy-and-hash and concurrent S3 downloads (#1193,
  \#1194).
- Windows path-length checks before restores, fetches, extraction and
  copies (#1171); tracked files are listed with gert when Git is missing
  (#966).
- Fixes for Windows and macOS: Git index restore line endings, suffixed
  curl versions, resolved paths in
  [`projr_init()`](https://satvilab.github.io/projr/reference/projr_init.md)
  and
  [`projr_init_workspace()`](https://satvilab.github.io/projr/reference/projr_init_workspace.md),
  and carriage returns in
  [`projr_publish_retry()`](https://satvilab.github.io/projr/reference/projr_publish_retry.md)
  changelog checks (#1199).
- Website docs updated, including the configuration key reference;
  leftover OSF references removed.

## 0.19.0

- `build.source` and `get` content entries can select files within a
  remote label with `{from, root, files}` globs, across all remote
  types; change detection, fetch records and restores use only the
  selection, and
  [`projr_source()`](https://satvilab.github.io/projr/reference/projr_source.md)
  accepts one-off `from`, `root` and `files` (#1170). `.yml_merge()` no
  longer empties YAML sequences of mappings.
- Add a configuration key reference article (#1172).
- Record each production build in `.projr/builds/v<version>.json`,
  generate `CHANGELOG.md` from the records and add
  [`projr_buildlog()`](https://satvilab.github.io/projr/reference/projr_buildlog.md),
  [`projr_buildlog_render()`](https://satvilab.github.io/projr/reference/projr_buildlog_render.md)
  and
  [`projr_changelog()`](https://satvilab.github.io/projr/reference/projr_changelog.md);
  legacy Markdown moves to `.projr/legacy/` (#1117).
- Build recovery also restores `.projr/manifests/`, `man/`, `NAMESPACE`,
  citation files and `renv.lock`, and the pre-build commit runs before
  the version bump and output clearing (#1174).

## 0.18.1

- With `transport: zenodo`, treat `code` and `package` as ordinary
  labels rather than GitHub release items: skip the release-tag and push
  checks and upload them as `<prefix>-code-v<version>.zip` and
  `<prefix>-package-v<version>.zip` (#1168).

## 0.18.0

- Flat GitHub releases accept a `prefix` (#1160), keep projr metadata in
  one `<prefix>-projr.zip` bundle (#1161) and can split label archives
  into `-partNNofMM.zip` parts by size or file count (#1162).
- Send builds to Zenodo drafts through the GitHub release layer, with
  draft discovery by concept search, checksum comparison of copied
  files, a not-behind check, lock re-checks, HTTP 429 retries and a
  whole-build quota check before any upload (#303, \#1166).
- Check the Git upstream before `build.source` downloads, log transfer
  progress in the detailed build log, add `projr_source(log = TRUE)`,
  and add the `projr_auth_*()` token helpers and
  [`projr_devcontainer_auth_forward()`](https://satvilab.github.io/projr/reference/projr_devcontainer_auth_forward.md).

## 0.17.0

- Resolve one lightweight Git tag per production build with branch-aware
  `build.git.tag: true`, custom `build.git.tag` templates, `@git-tag`
  release matching, and saved-tag publication retries.
- Expand document rendering to `.ipynb`, `.typ`, `.tex`, and `.md`
  sources and allow standalone documents to route into multiple docs
  directories (#1156).

## 0.16.0

- Verify project paths, staged inputs, archive payloads and rollback
  copies before replacing files. Use the stored Git build to verify a
  publication retry.
- Restrict authenticated GitHub and Zenodo requests to trusted
  destinations, redact signed URLs from build records, and enforce
  download and extraction limits.
- Run package and website builds with read-only repository credentials.
  Separate jobs publish the resulting artifacts.
- Add project setup and workflow helpers, external path approval,
  publication retries, and authenticated Zenodo draft inputs. See
  `NEWS.md` for the public API.

## 0.15.0

- Read other projr projects’ outputs with a `project` remote, including
  a local producer’s dev build, and map labels between projects (#1118).
- Clone and build a compendium’s projects in order with
  [`projr_comp_clone()`](https://satvilab.github.io/projr/reference/projr_comp_clone.md)
  and
  [`projr_comp_run()`](https://satvilab.github.io/projr/reference/projr_comp_clone.md)
  (#1119).
- Download raw inputs from `url` and `zenodo` remotes with checksum
  verification (#1120).

## 0.14.0

- Reuse verified results in dependency-aware pipeline stages, and replay
  the recorded pipeline and profile for completed builds (#1112).
- Run explicit R and Python branches in parallel with a configurable
  worker limit. Scripts run in order by default (#1113).

## 0.13.0

- Publish content-addressed archives with shared BLAKE3 objects and
  verified restores. Local stores and GitHub release ZIPs use the
  projcli tree-v1 format (#1110).
- Reuse configuration and GitHub release metadata during builds and
  retrieval. Configure the renv snapshot phases independently of project
  initialization (#1109).

## 0.12.0

- Drop httr, glue and xfun from Imports (#1102); the recursive non-base
  dependencies go from 24 to 19 (httr, mime, openssl, glue, xfun).
  - httr -\> curl: every GitHub call goes through
    `.gh_request(method, url, headers, body_json, body_file, dest_file)`
    (`R/github-request.R`), returning `list(status, headers, body_raw)`;
    `.gh_response_json()` parses with `simplifyVector = FALSE` like
    `content(as = "parsed")`, `.gh_response_text()` gives text and
    `.gh_response_check()` keeps `stop_for_status()`’s message and
    `http_<status>` classes. JSON bodies drop NULL fields and encode
    with `auto_unbox = TRUE, digits = 22` as httr did. Asset uploads
    stream the file with httr’s `upload_file()` options (`post`,
    `readfunction`, `seekfunction`, `postfieldsize_large`);
    `followlocation` is on and `unrestricted_auth` is not set, so
    libcurl drops `Authorization` on GitHub’s cross-host asset
    redirects. The upload URL keeps `modify_url()`’s escaping of the
    already encoded asset name. Retries and upload recovery are
    unchanged.
  - Tests mock
    [`.gh_request()`](https://satvilab.github.io/projr/reference/dot-gh_request.md)
    (`.test_github_request()` in `helper-github.R`) instead of
    [`httr::set_callback()`](https://httr.r-lib.org/reference/get_callback.html).
  - glue:
    [`.cli_eval_message()`](https://satvilab.github.io/projr/reference/dot-cli_eval_message.md)
    uses `.cli_interpolate()` (glue’s `{expr}`, `{{`/`}}`, quoted-brace
    and recycling rules; no multi-line trimming).
  - xfun: `.set_envvar()` copies
    [`xfun::set_envvar()`](https://rdrr.io/pkg/xfun/man/set_envvar.html);
    `.rscript_call()` replaces
    [`xfun::Rscript_call()`](https://rdrr.io/pkg/xfun/man/Rscript_call.html)
    with [`callr::r()`](https://callr.r-lib.org/reference/r.html)
    (`libpath = NULL`, `show = TRUE`; `vanilla = TRUE` turns off the
    site and user profiles and points `R_ENVIRON`/`R_ENVIRON_USER` at a
    missing file, as `--vanilla` did).
  - `.build_check_packages_remote()` no longer lists httr for GitHub
    remotes.
- Remove usethis from `R/` (#1101). `projr_init*()` no longer calls
  `.dep_install_only("usethis")`; usethis stays in Suggests for the
  tests’
  [`usethis::with_project()`](https://usethis.r-lib.org/reference/proj_utils.html).
  - GitHub: `.init_github_create()` creates the repository with
    [`.gh_repo_create_httr()`](https://satvilab.github.io/projr/reference/dot-gh_repo_create_httr.md)
    (`POST /user/repos` or `POST /orgs/{org}/repos`,
    `private = !public`, description = package Title; request seam
    `.gh_api_post()`), then `.git_remote_add("origin", clone_url)` and
    `.git_push_set_upstream("origin", branch)` (new in `R/git.R`, git
    CLI or gert). The repository name is `.init_project_name()` (package
    name, else directory name), as usethis used, for both the existence
    check and creation. `.init_github_impl_org_old()`/`_new()` merged
    into `.init_github_impl_org()`. Not carried over from
    `use_github()`: the default-branch/clean-tree checks,
    `use_github_links()` (projr’s DESCRIPTIONs already have
    URL/BugReports, so it never changed them), setting the GitHub
    default branch and opening the browser.
  - Licences and READMEs: `R/init-template.R` renders usethis’s
    templates, copied to `inst/templates/`, with a small Mustache subset
    (`.init_template_render()`), and writes them like usethis
    (`.init_template_write()`: unchanged files are left alone, a
    different existing file is overwritten only on interactive
    confirmation; DESCRIPTION line endings; `.Rbuildignore` entries;
    `License` field for packages). Licence output is byte-identical to
    usethis 3.2.2 (`tests/testthat/test-init-template.R`).
  - READMEs: `R/init-readme.R` (setupmjr’s `repo readme` layout:
    `.init_readme_answers()` prompts with metadata defaults,
    `.init_readme_lines()`, `.init_readme_write()` never overwrites) for
    both
    [`projr_init()`](https://satvilab.github.io/projr/reference/projr_init.md)
    and `projr_init_prompt()`; the usethis README templates, the
    README.Rmd pre-commit hook, the “The purpose of … is to” prompt and
    `.init_readme_std_contents_*()` are gone.
  - `use_roxygen_md()` -\> `.init_desc_roxygen_md()` (desc);
    `proj_set()`/`proj_get()` dropped (`.init_usethis_std()` removed);
    `.usethis_use_scoped_path_r()` -\> `.path_scoped_r()`.
  - Help text links to <https://github.com/settings/tokens> instead of
    [`usethis::create_github_token()`](https://usethis.r-lib.org/reference/github-token.html).
- Add the `hf` remote type (`R/remote-hf.R`, mirroring `R/remote-s3.R`;
  transport in `R/remote-hf-client.R`). Every call goes through
  `.hf_helper_run()` -\> `.hf_helper_command()` (runner chosen once per
  session: a Python passing `.hf_runner_problem()`, else
  `uv run --script` via `.uv_ensure()`; `inst/python/projr_hf.py`, PEP
  723 header, JSON in on stdin and out on stdout); `.hf_helper_check()`
  runs in the pre-build history read and in readers. Reads are pinned to
  one `snapshot` (head oid + tree under the prefix) per
  `.with_hf_target()` scope. Writes stage in a session (`.hf_put()`
  metadata copies, `.hf_delete()`, `.hf_put_data()` capped data commits)
  chained by `parent_commit`; HTTP 412 becomes
  `projr_publication_conflict`. Outside a publication, each backend
  operation commits once (`.hf_writing()`).
- Publication hooks: `.pub_claim("hf")` is the opening commit
  (`.hf_publish_open()`, `publish.json`, archive tag collision check);
  new `.pub_finish(type, remote_pre)` after `.pub_write()` in
  `.dest_send_title()` makes the closing commit and tag
  (`.hf_publish_close()`), then refreshes other prepared reads of the
  same destination; the release function removes `publish.json` only if
  no data commit landed. `.hf_check_not_publishing()` guards
  `.pub_read()`, the remote version check and
  [`projr_get()`](https://satvilab.github.io/projr/reference/projr_get.md)/restore/source
  readers.
- Named tokens: `remotes.hf.<title>.token` is a name resolved inside the
  helper (`_resolve_token()`: `HF_TOKEN_<NAME>`,
  `get_stored_tokens()[name]`, then huggingface_hub’s default). Helper
  subcommands `whoami`, `access` (exists + write permission from
  `whoami().auth.accessToken`, classic role or fine-grained scoped
  `repo.write`), `save` (`_save_token()`, falling back to writing
  `stored_tokens`) and `create`. `.yml_check_remote_hf()` rejects a
  `token` that looks like a token (`hf_...`).
- Named GitHub tokens: `remotes.github.<title>.token`.
  `.auth_get_github_pat_find()` first tries
  `getOption("projr.github.token_name")` via
  `.auth_github_named_token()` (`GITHUB_PAT_<NAME>`, then
  `gitcreds_get("https://<name>@<host>", use_cache = FALSE)`). The
  option is scoped by `.with_github_repo(token =)` (publishing, via
  `.with_remote_target()` and `.dest_prepare_github_releases()`, whose
  strict token check is now per target),
  `.get_resolve()`/`.get_archive_version()` and `.with_github_token()`
  around `.get_github_label()`. `R/init-github-token.R`: default and
  per-remote token setup in
  [`projr_init_github()`](https://satvilab.github.io/projr/reference/projr_init.md),
  stored with `gitcreds_approve()`.
- [`projr_init_hf()`](https://satvilab.github.io/projr/reference/projr_init_hf.md)
  (`R/init-hf.R`): runner, remote registration, token (askpass prompt,
  stored by name), repository creation and write check. askpass and curl
  join Imports (both already installed with httr).
- `R/uv.R`:
  `.uv_find()`/`.uv_ensure()`/[`projr_uv_install()`](https://satvilab.github.io/projr/reference/projr_uv_install.md)
  (GitHub release archive verified against its `.sha256`, kept in
  `tools::R_user_dir("projr", "cache")/uv`).
- Tests: `tests/testthat/helper-hf.R` fakes the helper seam with an
  in-process repository (parents, 412/404, tags); live tests need
  `PROJR_TEST_HF_REPO` and `HF_TOKEN`.

## 0.11.0

- Add the `s3` remote type (`R/remote-s3.R`, transport in
  `R/remote-s3-client.R` via the optional `paws.storage`): the local
  hierarchical layout as object keys, zero-byte `.projr-empty` markers,
  staged manifests uploaded with `FORMAT` last, presigned streamed
  downloads, multipart uploads over 256 MiB, conditional `If-None-Match`
  claims, and `aws-profile` credentials read directly so they win over
  `AWS_*` variables. Add `s3` to `.opt_remote_get_type()` and every
  dispatcher; S3 readers in `.get_resolve()`/`.get_s3_label()`.
- Add
  [`projr_yml_remote_add_local()`](https://satvilab.github.io/projr/reference/projr_yml_remote_add.md)/`_github()`/`_s3()`,
  [`projr_yml_dest_add()`](https://satvilab.github.io/projr/reference/projr_yml_select_remote.md),
  [`projr_yml_source_add()`](https://satvilab.github.io/projr/reference/projr_yml_select_remote.md)
  and
  [`projr_yml_dest_add_s3()`](https://satvilab.github.io/projr/reference/projr_yml_dest_add_s3.md);
  registration qualifies a bare selection when a title becomes shared by
  two types.
- Hold `.projr/build.lock` for each build (C++ exclusive create,
  `src/claim.cpp`; shared by nested builds through `PROJR_BUILD_LOCK`).
  Claim each destination once per publication; read and check its
  history before the build (`.pub_check_destinations()`); stop on
  damaged history; compare before replacing; write local metadata
  atomically.
- Snapshot and restore managed files on a failed production build before
  the post-build commit (`R/build-recovery.R`).
- Add `build.clear-output` (default `never`), `dev.clear-old-builds`
  (replacing `old_dev_remove`), `settings.version-format`,
  `settings.self-contained-html` (`-M embed-resources:true` for
  standalone Quarto) and a development-version guard for released
  versions.
- Run `.py` scripts and hooks through `processx`, discovered like `.R`.
- Reject unknown top-level config keys; sort scripts in byte order; give
  all errors class `projr_error` (masked
  [`stop()`](https://rdrr.io/r/base/stop.html) in `R/errors.R`).
- Run the Windows CI check without tests while its test run hangs.

## 0.10.0

- Add `remotes.<type>.<title>.content` to declare the labels a remote
  holds. `.source_targets_discover()` trusts it instead of probing;
  [`projr_restore()`](https://satvilab.github.io/projr/reference/projr_restore.md)
  picks its default destination from it; `.yml_build_dest_resolve()`
  uses it when `build.dest` gives no content.
- Resolve the `project` label to the root in `.yml_dir_get_path()` and
  reject `directories.project`.
- Stage builds in `.projr/v<version>/` (`.projr/dev/`) via
  `.dir_get_build_root()`; `directories.<cache>.projr: true` restores
  `<cache>/projr/`. Old-build clearing removes only `v<version>`/`dev`
  folders, and replay protects only the `.projr` state paths.
- Record publications per destination (`R/publication.R`,
  `R/publication-render.R`): upsert `VERSION-history.csv` before
  `BUILD-history.csv`, then regenerate `VERSION`, keeping the `Project:`
  and `<label>:` lines. Add `.dest_check_overlap()` before rendering.
  Capture `PROJR_BUILD_STARTED`/`PROJR_BUILD_FINISHED` in the build
  context.
- Stop committing the post-build development version bump; remove the
  unused `.build_git_msg_get*()` helpers.
- [`projr_restore()`](https://satvilab.github.io/projr/reference/projr_restore.md)
  restores from registered local archives (#1080).
- [`projr_restore_repo()`](https://satvilab.github.io/projr/reference/projr_restore_repo.md)/[`projr_restore_repo_wd()`](https://satvilab.github.io/projr/reference/projr_restore_repo.md)
  take `remote`.
- Accept a GitHub upload that stored its asset despite a server error,
  else retry once. Make `.retry_with_backoff()` exponential and drop
  `exponential_base`.
- Use the running R’s `Rscript`, and fix script exclusions through
  symlinked or short-name paths on macOS and Windows.

## 0.9.0

- Add `build.source` and `remotes.<type>.<title>.get` (`version`, `cue`,
  `inspect`, `strategy`, `conflict`). Builds plan fetches into staging
  before any hook, stop on conflicts before local changes, and install
  verified files before hashing raw inputs. Fetch records live in the
  Git-ignored `.projr/source/`; production builds log sources in
  `BUILDLOG.md`.
- Add
  [`projr_source()`](https://satvilab.github.io/projr/reference/projr_source.md).
  Split `.get_content()` into `.get_resolve()` and `.get_install()`,
  shared by `projr_get_*()`,
  [`projr_source()`](https://satvilab.github.io/projr/reference/projr_source.md)
  and
  [`projr_restore()`](https://satvilab.github.io/projr/reference/projr_restore.md).
  Deprecate
  [`projr_content_update()`](https://satvilab.github.io/projr/reference/projr_content_update.md)
  and delete its internals.
- Add `build.dest` with `<type>:<title>` remote names and reserved
  option words. Remove inline `build.local`/`build.github`,
  `directories.<label>.source` and the remote `source:` field.
  `.yml_set()` refuses to save the expanded merged form.
- Register one-off archives under `remotes` before the pre-build commit.
- Add top-level `pipelines` with `build.pipeline`/`dev.pipeline` and a
  `pipeline` build argument (names, lists, globs, `FALSE`). Inline
  entries are ordered by key position in the highest-precedence file
  setting `pipeline`. Record the resolved plan in `BUILDLOG.md`.
- Add the `profile` configuration key and `<profile>.yml` names in
  `.projr/config/`. `profile.renv` is reserved for a later release.
- Rename `air.toml` to `.air.toml`, and move `codecov.yml` to `.github/`
  and `index.md` to `pkgdown/`.

## 0.8.0

- Add production archive version checks for configured and one-off
  destinations. Record the destination’s completed project version after
  its last upload. The Git upstream restriction now uses
  `not_behind_git` and accepts the historical `not_behind` key.

- Resolve `args_engine` against the selected build engines before
  rendering. Each engine uses its own options for rendering and output
  collection.

## 0.7.0

- Add
  [`projr_reproduce()`](https://satvilab.github.io/projr/reference/projr_reproduce.md)
  to select a build by branch, version or commit, restore its inputs and
  compare a fresh production render against its recorded output and
  documentation snapshots.
- Resolve registered GitHub and local destinations from `remotes`. A
  build selects a registered destination by name and can restrict its
  `content`. A GitHub destination can specify its own repository and
  release tag.
- Add
  [`projr_get()`](https://satvilab.github.io/projr/reference/projr_get.md),
  [`projr_get_local()`](https://satvilab.github.io/projr/reference/projr_get.md)
  and
  [`projr_get_github()`](https://satvilab.github.io/projr/reference/projr_get.md)
  for versioned reads into label-specific folders. Stage the files and
  verify the directory snapshot before replacing any local contents.

## 0.6.1

- Reserve version initialization, version transitions and rollback for
  production builds. Use a development cache when no version exists.
- Accept `exclude: pattern` items alongside paths in YAML script lists.
  Apply exclusions across the selection. An exclusion-only list filters
  the renderer’s automatic project inputs and the automatically
  discovered R scripts.
- Preserve manual ignore patterns and their line endings during managed
  updates. Seed editable ignore rules when initializing a project.
- Make `data` a reserved path for package datasets. Check a conflicting
  directory label only when
  [`projr_use_data()`](https://satvilab.github.io/projr/reference/projr_use_data.md)
  is called. Collect staged datasets into `data/` and `R/sysdata.rda`
  before building the package.
- Default configured package data to inclusion in Git and source
  packages. Migrate the ignore files to one outer block. Keep the
  published README’s linked figures and hand-written HTML trackable.
- Include the README renderer and, for a README that loads its own
  package, `pkgbuild` in the production prerequisite check.
- Use the checkout’s populated analysis library for render subprocesses
  when a late package DESCRIPTION redirects renv to an empty project
  library. Restore the caller’s library settings on exit.
- Migrate the root build log into `.projr/` using the same conflict
  checks as other project bookkeeping. Older checkouts support read-only
  lookups.
- Return the earliest version in the final run of matching file hashes
  from
  [`projr_manifest_file_last_change()`](https://satvilab.github.io/projr/reference/projr_manifest_file_query.md),
  including when a file has the same hash in every build.

## 0.6.0

- Development and production build functions accept `project`.
  Interactive approval is stored per canonical checkout path in the
  user’s projr configuration directory. An explicit root in an
  unattended build grants approval for that invocation. The check
  precedes the first project write.
- The build records input and output directory snapshots in separate
  phases. Each label’s `versions.csv` maps project versions to shared
  `files-<snapshot>.csv` lists. Empty directory versions are
  representable. Local archives store these histories in `manifests/`.
  GitHub releases store them together in `manifest.zip`.
- Script selection is applied to the merged active profile. Each glob
  expands alphabetically, and exclusions apply across the selection.
  Repeating an explicit R script or standalone document repeats its
  execution. The build temporarily updates the Quarto or Bookdown
  project YAML and restores it on completion or failure.
- Managed Git and R package ignore rules combine eligible directory
  paths across profiles. They are regenerated from current project
  configuration. Rendered documents and companion assets are collected
  together, including documents in nested directories.
- GitHub restore checks all selected directories against the requested
  build before installing downloaded files. Release templates resolve
  once per build.
- Directory indexes and file lists keep their original bytes when
  checked out with Git line-ending conversion enabled. Project-relative
  paths also work when the operating system uses an alias for a checkout
  directory.
