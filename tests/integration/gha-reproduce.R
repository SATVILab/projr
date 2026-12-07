# Run with Rscript --vanilla against an installed checkout on Linux with bwrap.
local({
  library(projr)
  root <- tempfile("projr-gha-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE))
  bwrap <- unname(Sys.which("bwrap"))
  stopifnot(nzchar(bwrap), .Platform$OS.type == "unix")
  port <- sample(20000:50000, 1)
  listener <- serverSocket(port)
  on.exit(close(listener), add = TRUE)
  close(socketConnection("127.0.0.1", port, open = "r+", timeout = 2))

  fixture <- file.path(root, "fixture")
  producer <- file.path(fixture, "producer")
  contrib <- file.path(fixture, "mirror", "src", "contrib")
  fs::dir_create(c(producer, contrib))
  old_wd <- setwd(fixture)
  on.exit(setwd(old_wd), add = TRUE, after = FALSE)
  fs::dir_create("isolationprobe/R")
  writeLines(
    c(
      "Package: isolationprobe",
      "Version: 1.0.0",
      "Title: Replay Probe",
      "Description: Tests installation inside the replay sandbox.",
      "Author: Test",
      "Maintainer: Test <test@example.org>",
      "License: MIT"
    ),
    "isolationprobe/DESCRIPTION"
  )
  writeLines("export(installation)", "isolationprobe/NAMESPACE")
  writeLines(
    c(
      "#!/bin/bash",
      "set -eu",
      'test -z "${GITHUB_TOKEN:-}" && test ! -e /run/projr-token || exit 1',
      sprintf(
        "if (echo probe > /dev/tcp/127.0.0.1/%d) 2>/dev/null; then exit 1; fi",
        port
      ),
      "echo 'installation <- function() \"offline installation\"' > R/configured.R"
    ),
    "isolationprobe/configure"
  )
  Sys.chmod("isolationprobe/configure", "0755")
  utils::tar(
    file.path(contrib, "isolationprobe_1.0.0.tar.gz"),
    "isolationprobe",
    compression = "gzip",
    tar = "internal"
  )
  # Bioconductor activation can require a bootstrap package omitted from renv.lock.
  fs::dir_create("BiocManager/R")
  description <- readLines("isolationprobe/DESCRIPTION")
  description[1:2] <- c("Package: BiocManager", "Version: 1.30.27")
  writeLines(description, "BiocManager/DESCRIPTION")
  writeLines(
    c("export(version)", "export(repositories)"),
    "BiocManager/NAMESPACE"
  )
  writeLines(
    c(
      'version <- function() package_version("3.20")',
      'repositories <- function(...) getOption("repos")'
    ),
    "BiocManager/R/repos.R"
  )
  utils::tar(
    file.path(contrib, "BiocManager_1.30.27.tar.gz"),
    "BiocManager",
    compression = "gzip",
    tar = "internal"
  )
  tools::write_PACKAGES(contrib, type = "source")

  setwd(producer)
  git <- function(...) processx::run("git", c(...))$stdout
  git("init", "-q", "-b", "main")
  git("config", "user.name", "Fixture")
  git("config", "user.email", "fixture@example.org")
  writeLines(
    c(
      "directories:",
      "  raw-data: {path: incoming}",
      "  output: {path: results}",
      "remotes: {local: {archive: {path: history}}}",
      "build: {scripts: analyze.R, hooks: {pre: hook.R}, git: false}"
    ),
    "_projr.yml"
  )
  writeLines("v1.0.0", "VERSION")
  jsonlite::write_json(
    list(
      R = list(
        Version = as.character(getRversion()),
        Repositories = list(list(Name = "CRAN", URL = "file:///fixture/mirror"))
      ),
      Bioconductor = list(Version = "3.20"),
      Packages = list(
        isolationprobe = list(
          Package = "isolationprobe",
          Version = "1.0.0",
          Source = "Repository",
          Repository = "CRAN",
          SystemRequirements = "GNU make"
        )
      )
    ),
    "renv.lock",
    auto_unbox = TRUE
  )
  writeLines(
    c(
      "stopifnot(Sys.getenv('GITHUB_TOKEN') == '', !file.exists('/run/projr-token'))",
      "stopifnot(file.exists('/etc/os-release'))",
      sprintf(
        "probe <- try(socketConnection('127.0.0.1', %d, open = 'r+', timeout = 2), silent = TRUE)",
        port
      ),
      "stopifnot(inherits(probe, 'try-error'))"
    ),
    "probe.R"
  )
  writeLines(
    c(
      "stopifnot(!dir.exists('/fixture/mirror'))",
      "source('probe.R')",
      "writeLines('startup', '.startup-ran')"
    ),
    ".Rprofile"
  )
  writeLines(
    c("source('probe.R')", "writeLines('hook', '.hook-ran')"),
    "hook.R"
  )
  writeLines(
    c(
      "source('probe.R')",
      "stopifnot(file.exists('.hook-ran'))",
      "rscript <- file.path(R.home('bin'), 'Rscript')",
      "stopifnot(system2(rscript, c('-e', shQuote('invisible(NULL)'))) == 0L)",
      "stopifnot(file.exists('.startup-ran'))",
      "stopifnot(identical(isolationprobe::installation(), 'offline installation'))",
      "writeLines(readLines('incoming/data.txt'), 'results/answer.txt')"
    ),
    "analyze.R"
  )
  fs::dir_create(c(
    "history/raw-data/v1.0.0",
    ".github/workflows",
    ".devcontainer"
  ))
  writeLines("not a workflow", ".github/workflows/target.yml")
  writeLines(
    '{"initializeCommand":"exit 77"}',
    ".devcontainer/devcontainer.json"
  )
  data <- "history/raw-data/v1.0.0/data.txt"
  writeLines("verified archive input", data)
  rows <- data.frame(
    label = c("raw-data", "output"),
    version = "v1.0.0",
    fn = c("data.txt", "answer.txt"),
    hash = unname(tools::md5sum(data))
  )
  manifest <- getFromNamespace(".manifest_store_write", "projr")
  manifest(rows)
  manifest(rows[1, ], "history/manifests")
  getFromNamespace(".buildlog_add", "projr")(
    "Archived fixture",
    "patch",
    list(desc = list(success = "1.0.0")),
    1,
    summary = character(),
    destinations = character()
  )
  git("add", ".")
  git("commit", "-qm", "Completed build")
  analysis <- readLines("analyze.R")
  cat(
    "writeLines('changed', 'results/answer.txt')\n",
    file = "analyze.R",
    append = TRUE
  )
  git("commit", "-qam", "Output mismatch")
  mismatch <- trimws(git("rev-parse", "HEAD"))
  writeLines(
    sprintf(
      "socketConnection('127.0.0.1', %d, open = 'r+', timeout = 2)",
      port
    ),
    "analyze.R"
  )
  git("commit", "-qam", "Requires network")
  needs_network <- trimws(git("rev-parse", "HEAD"))
  writeLines(analysis, "analyze.R")
  git("rm", "renv.lock")
  writeLines(
    c(
      "Package: replayfixture",
      "Version: 1.0.0",
      "Imports: isolationprobe (== 1.0.0)"
    ),
    "DESCRIPTION"
  )
  git("add", "DESCRIPTION", "analyze.R")
  git("commit", "-qm", "Resolve dependencies from DESCRIPTION")
  description_commit <- trimws(git("rev-parse", "HEAD"))
  setwd(root)

  # Redirect only online preparation to a local Git origin and package mirror.
  # The runner script itself and the offline bwrap invocations are unchanged.
  writeLines(
    c(
      '[url "file:///fixture/producer"]',
      '  insteadOf = https://github.com/local/fixture.git'
    ),
    file.path(fixture, "gitconfig")
  )
  fs::dir_create(c("bin", "runner"))
  writeLines(
    c(
      "#!/bin/bash",
      "args=()",
      'for arg in "$@"; do',
      '  args+=("$arg")',
      '  if [[ "$arg" == --share-net ]]; then',
      sprintf(
        '    args+=(--ro-bind %s /fixture --setenv GIT_CONFIG_NOSYSTEM 0 --setenv GIT_CONFIG_SYSTEM /fixture/gitconfig)',
        shQuote(fixture)
      ),
      '    args+=(--setenv PKG_CRAN_MIRROR file:///fixture/mirror --setenv PKG_USE_BIOCONDUCTOR false)',
      '    args+=(--setenv PKG_SYSREQS_DB_UPDATE false --setenv https_proxy http://127.0.0.1:9 --setenv http_proxy http://127.0.0.1:9)',
      "  fi",
      "done",
      sprintf('exec %s "${args[@]}"', shQuote(bwrap))
    ),
    "bin/bwrap"
  )
  Sys.chmod("bin/bwrap", "0755")
  runner_temp <- file.path(root, "runner")
  workflow <- yaml::read_yaml(projr_init_gha("reproduce", project = root))
  steps <- workflow$jobs$reproduce$steps
  upload <- tail(steps, 1L)[[1L]]
  stopifnot(identical(upload[["if"]], "always()"))
  report <- file.path(runner_temp, basename(upload$with$path))
  command <- steps[[length(steps) - 1L]]$run
  run <- function(commit = "") {
    withr::with_envvar(
      c(
        PATH = paste(file.path(root, "bin"), Sys.getenv("PATH"), sep = ":"),
        RUNNER_TEMP = runner_temp,
        GITHUB_TOKEN = "fixture-placeholder",
        PROJR_CI_REPOSITORY = "local/fixture",
        PROJR_CI_BRANCH = "main",
        PROJR_CI_VERSION = "1.0.0",
        PROJR_CI_DESTINATION = "archive",
        PROJR_CI_COMMIT = commit
      ),
      processx::run(
        "bash",
        c("-ec", command),
        error_on_status = FALSE,
        echo = TRUE
      )
    )
  }
  stopifnot(run()$status == 0L)
  result <- jsonlite::fromJSON(report)
  stopifnot(isTRUE(result$exact), identical(result$files$status, "identical"))
  stopifnot(
    identical(result$replay_mode, "cold"),
    length(result$restored_cache) == 0L
  )
  stopifnot(run(mismatch)$status == 1L)
  result <- jsonlite::fromJSON(report)
  stopifnot(
    identical(result$exact, FALSE),
    identical(result$files$status, "changed")
  )
  unlink(report)
  blocked <- run(needs_network)
  stopifnot(
    blocked$status == 1L,
    !file.exists(report),
    grepl("cannot open the connection", blocked$stderr, fixed = TRUE)
  )
  stopifnot(run(description_commit)$status == 0L)
  result <- jsonlite::fromJSON(report)
  stopifnot(
    isTRUE(result$exact),
    identical(result$files$status, "identical"),
    identical(result$code_commit, description_commit)
  )
  cat(
    "renv and DESCRIPTION replay installation, startup, hooks and scripts stayed inside the sandbox.\n"
  )
})
