test_that("local retention previews protect shared and inherited payloads", {
  skip_if(.is_test_select())
  skip_if(.is_test_cran())
  project <- normalizePath(withr::local_tempdir(), winslash = "/")
  archive <- normalizePath(withr::local_tempdir(), winslash = "/")
  withr::local_dir(project)
  config <- list(
    directories = list(
      "raw-data" = list(path = "inputs"),
      "raw-inherited" = list(path = "inherited"),
      output = list(path = "outputs"),
      "output-blank" = list(path = "empty")
    ),
    remotes = list(local = list(store = list(path = archive))),
    build = list(git = FALSE, scripts = list("analysis.R"), dest = "store")
  )
  yaml::write_yaml(config, "_projr.yml")
  writeLines("1.9.8", "VERSION")
  dir.create("inputs")
  dir.create("inherited")
  writeLines("shared", "inputs/data")
  writeLines("inherited", "inherited/data")
  writeLines(
    'writeLines(projr::projr_version_get(), projr::projr_path_get("output", "result"))',
    "analysis.R"
  )
  projr_build_patch(msg = "First", project = project)
  config$build$dest <- list(
    store = list(content = c("raw-data", "output", "output-blank"))
  )
  yaml::write_yaml(config, "_projr.yml")
  projr_build_minor(msg = "Second", project = project)
  projr_build_patch(msg = "Third", project = project)

  config$remotes$local$store$structure <- "latest"
  config$remotes$github <- list(other = list(repo = "example/project"))
  yaml::write_yaml(config, "_projr.yml")
  expect_error(projr_remote_prune("store", keep_last = 1L), "local:latest")
  expect_error(
    projr_remote_prune("github:other", keep_last = 1L),
    "github:archive"
  )
  config$remotes$local$store$structure <- NULL
  config$remotes$github <- NULL
  yaml::write_yaml(config, "_projr.yml")

  writeLines("unowned", file.path(archive, "output", "notes"))
  before <- .restore_build_hashes(archive)
  checkout <- .restore_build_hashes(project)
  plan <- projr_remote_prune("local:store", keep_last = 1L)
  expect_identical(plan$retained$build_version, "1.10.1")
  expect_identical(plan$retiring$build_version, c("1.10.0", "1.9.9"))
  expect_setequal(plan$removals$path, c("output/v1.9.9", "output/v1.10.0"))
  expect_true(all(
    c("raw-data/v1.9.9", "raw-inherited/v1.9.9") %in% plan$protected$path
  ))
  expect_false(any(grepl("^output-blank/", plan$removals$path)))
  expect_true("output/notes" %in% plan$skipped$path)
  expect_gt(plan$bytes, 0)
  expect_identical(
    plan$token,
    projr_remote_prune("store", keep = "v1.10.1")$token
  )
  expect_identical(.restore_build_hashes(archive), before)
  expect_identical(.restore_build_hashes(project), checkout)
  expect_equal(nrow(projr_remote_prune("store", keep_last = 3)$removals), 0L)
  expect_identical(
    projr_remote_prune("store", keep = c("1.9.9", "1.10.1"))$removals$path,
    "output/v1.10.0"
  )
  expect_error(projr_remote_prune("store", keep = "1.10.0"), "current build")
  expect_error(projr_remote_prune("store", keep = "1.2.3"), "unknown")
  expect_error(
    projr_remote_prune("store", keep = c("v1.10.1", "1.10.1")),
    "distinct"
  )
  expect_error(projr_remote_prune("store", keep_last = 0), "whole number")

  simulated <- withr::local_tempdir()
  fs::dir_copy(archive, simulated, overwrite = TRUE)
  unlink(file.path(simulated, plan$removals$path), recursive = TRUE)
  config$remotes$local$projected <- list(path = simulated)
  yaml::write_yaml(config, "_projr.yml")
  restored <- projr_get_local(
    remote = "projected",
    version = "1.10.1",
    label = c("raw-data", "output", "output-blank"),
    out = "verified"
  )
  expect_identical(
    readLines(file.path(restored[["output"]], "result")),
    "1.10.1"
  )
  expect_identical(
    readLines(file.path(restored[["raw-data"]], "data")),
    "shared"
  )
  expect_length(
    list.files(restored[["output-blank"]], all.files = TRUE, no.. = TRUE),
    0L
  )
  expect_true(
    projr_get_check(
      "local",
      remote = "projected",
      label = "output-blank",
      verify = TRUE
    )$ok
  )
  obstruction <- file.path(archive, "output-blank", "v1.10.1")
  fs::dir_create(obstruction)
  writeLines("unowned", file.path(obstruction, "blocked"))
  expect_error(
    projr_remote_prune("store", keep_last = 1L),
    "obstructed payload path"
  )
  expect_false(
    projr_get_check(
      "local",
      remote = "store",
      label = "output-blank",
      verify = TRUE
    )$ok
  )
  unlink(obstruction, recursive = TRUE)
  marker <- paste0(obstruction, "-empty")
  dir.create(marker)
  marked <- projr_remote_prune("store", keep_last = 1L)
  expect_true("output-blank/v1.10.1-empty" %in% marked$skipped$path)
  unlink(marker, recursive = TRUE)

  unlink("inherited/data")
  projr_source(
    label = "raw-inherited",
    remote = "projected",
    version = "1.10.1",
    conflict = "remote"
  )
  expect_identical(readLines("inherited/data"), "inherited")

  dir.create(file.path(archive, "output", "v1.9.9", "unowned"))
  changed <- projr_remote_prune("store", keep_last = 1L)
  expect_identical(changed$removals$path, "output/v1.10.0")
  expect_false(identical(changed$token, plan$token))

  writeLines("active", .build_lock_path(archive))
  expect_error(
    projr_remote_prune("store", keep_last = 1L),
    class = "projr_build_locked"
  )
  unlink(.build_lock_path(archive))

  writeLines("changed", file.path(archive, "raw-data", "v1.9.9", "data"))
  expect_error(
    projr_remote_prune("store", keep_last = 1L),
    "unverified payloads"
  )
  writeLines("shared", file.path(archive, "raw-data", "v1.9.9", "data"))
  unlink(file.path(archive, "output", "v1.9.9", "unowned"), recursive = TRUE)

  for (path in c(file.path(archive, "nested", "@version"), toupper(archive))) {
    config$remotes$local$overlap <- list(path = path)
    yaml::write_yaml(config, "_projr.yml")
    expect_error(projr_remote_prune("store", keep_last = 1L), "overlaps")
  }
  config$remotes$local$overlap <- NULL
  yaml::write_yaml(config, "_projr.yml")
  managed <- file.path(archive, ".projr", "cache")
  dir.create(managed)
  writeLines("projr-content-v1", file.path(managed, "FORMAT"))
  expect_error(
    projr_remote_prune("store", keep_last = 1L),
    "managed content cache"
  )
  unlink(managed, recursive = TRUE)

  config$settings <- list("cache-content" = TRUE)
  yaml::write_yaml(config, "_projr.yml")
  unlink("inputs/data")
  projr_source(
    "raw-data",
    remote = "store",
    version = "1.9.9",
    conflict = "remote"
  )
  expect_identical(readLines("inputs/data"), "shared")

  stale <- projr_remote_prune("store", keep_last = 2L)
  projr_build_patch(msg = "Fourth", project = project)
  expect_error(
    projr_remote_prune("store", keep_last = 2L, confirm = stale$token),
    "preview changed"
  )
  expect_true(file.exists(file.path(archive, "output", "v1.9.9", "result")))
  expect_false(file.exists(.build_lock_path(archive)))
  first <- projr_remote_prune("store", keep_last = 2L)
  history_paths <- file.path(archive, .pub_files())
  history_before <- lapply(history_paths, .pub_file_bytes)

  # Pause after moving a candidate and deleting one of its recorded files.
  # The original directory inode and approved subset survive in quarantine.
  original_remove <- .prune_remove_unit
  interrupted <- TRUE
  signal <- tempfile()
  fork <- .Platform$OS.type != "windows"
  local_mocked_bindings(
    .prune_remove_unit = function(
      root,
      asset,
      expected,
      identity,
      staged,
      hashing
    ) {
      if (interrupted) {
        expect_true(file.rename(
          file.path(root, asset),
          file.path(root, staged)
        ))
        unlink(file.path(root, staged, names(expected)[[1L]]))
        if (!fork) {
          stop("Injected interruption")
        }
        file.create(signal)
        repeat {
          Sys.sleep(0.1)
        }
      }
      original_remove(root, asset, expected, identity, staged, hashing)
    }
  )
  apply_first <- function() {
    projr_remote_prune("store", keep_last = 2L, confirm = first$token)
  }
  advance_generation <- .pub_advance_generation
  pause_generation <- TRUE
  local_mocked_bindings(.pub_advance_generation = function(...) {
    if (pause_generation) {
      stop("Injected failure before retirement")
    }
    advance_generation(...)
  })
  expect_error(apply_first(), "before retirement")
  expect_true(all(dir.exists(file.path(archive, first$removals$path))))
  expect_false(file.exists(file.path(archive, .prune_ledger_key)))
  pause_generation <- FALSE
  resume_first <- function() projr_remote_prune("store", resume = TRUE)
  if (fork) {
    child <- parallel::mcparallel(resume_first(), silent = TRUE)
    process <- ps::ps_handle(child$pid)
    withr::defer(
      if (ps::ps_is_running(process)) ps::ps_kill(process, grace = 0L)
    )
    deadline <- Sys.time() + 30
    while (!file.exists(signal) && Sys.time() < deadline) {
      result <- parallel::mccollect(child, wait = FALSE)
      if (!is.null(result)) {
        stop(as.character(result[[1L]]))
      }
      Sys.sleep(0.05)
    }
    expect_true(file.exists(signal))
    expect_error(projr_remote_prune("store", resume = TRUE), "already working")
    expect_error(
      projr_get_local(remote = "store", label = "output"),
      class = "projr_build_locked"
    )
    expect_true(tools::pskill(child$pid, 9L))
    suppressWarnings(parallel::mccollect(child))
    ps::ps_wait(process, timeout = 10000)
  } else {
    expect_error(resume_first(), "Injected interruption")
  }
  interrupted <- FALSE
  expect_error(
    projr_build_patch(msg = "Blocked", project = project),
    class = "projr_build_locked"
  )
  expect_error(
    projr_remote_prune("store", keep_last = 1L, resume = TRUE),
    "saved plan"
  )
  expect_identical(
    sort(.prune_retired(archive)$build_version),
    sort(first$retiring$build_version)
  )
  expect_false(identical(stale$token, first$token))
  projr_remote_prune("store", resume = TRUE)
  expect_false(any(dir.exists(file.path(archive, first$removals$path))))
  expect_identical(lapply(history_paths, .pub_file_bytes), history_before)
  expect_true(dir.exists(file.path(archive, "output", "v1.10.1")))
  expect_true(dir.exists(file.path(archive, "raw-data", "v1.9.9")))
  expect_false(file.exists(file.path(archive, .prune_journal_key)))
  expect_false(file.exists(.build_lock_path(archive)))
  expect_match(
    paste(readLines(file.path(archive, "VERSION")), collapse = "\n"),
    "Retired publications"
  )

  expect_error(
    projr_get_local(remote = "store", label = "raw-data", version = "1.9.9"),
    class = "projr_remote_pruned"
  )
  unlink("inputs/data")
  projr_source(
    "raw-data",
    remote = "store",
    version = "1.9.9",
    conflict = "remote"
  )
  expect_identical(readLines("inputs/data"), "shared")
  expect_error(
    projr_source(
      "raw-data",
      remote = "store",
      version = "1.9.9",
      cue = "always"
    ),
    class = "projr_remote_pruned"
  )
  expect_identical(
    projr_get_check(
      "local",
      remote = "store",
      label = "raw-data",
      version = "1.9.9"
    )$directories$status,
    "pruned"
  )
  expect_error(
    projr_remote_prune("store", keep = c("1.9.9", "1.10.2")),
    "already retired"
  )
  expect_error(
    .pub_prepare_target(
      "local",
      "store",
      .yml_dest_get_title_complete(
        "store",
        "local",
        NULL,
        FALSE,
        TRUE
      ),
      "raw-data",
      "1.9.9"
    ),
    class = "projr_remote_pruned"
  )

  intact <- projr_get_local(
    remote = "projected",
    label = "raw-data",
    version = "1.9.9",
    out = "intact"
  )
  expect_identical(readLines(file.path(intact, "data")), "shared")

  # Discover the version after assembling the sources. This producer has
  # no local payload and must fall back to the independent archive.
  consumer <- normalizePath(withr::local_tempdir(), winslash = "/")
  yaml::write_yaml(config, file.path(consumer, "_projr.yml"))
  archive_version <- .get_archive_version
  withr::with_dir(
    consumer,
    local({
      local_mocked_bindings(
        .get_archive_version = function(source, workspace) {
          if (identical(source$type, "project")) {
            return("v1.9.9")
          }
          archive_version(source, workspace)
        },
        .package = "projr"
      )
      resolved <- .get_resolve(
        "local",
        consumer,
        NULL,
        NULL,
        "raw-data",
        NULL,
        tempdir()
      )
      archives <- Filter(
        function(source) source$type == "local",
        resolved$sources
      )
      expect_identical(vapply(archives, `[[`, "", "key"), "projected")
      fallback <- projr_get_local(
        path = consumer,
        label = "raw-data",
        out = "fallback"
      )
      expect_identical(readLines(file.path(fallback, "data")), "shared")
    })
  )

  expect_identical(
    projr_restore_check(
      "raw-data",
      version = "1.9.9",
      destination = "store"
    )$directories$status,
    "pruned"
  )
  unlink("inputs/data")
  config$settings <- NULL
  yaml::write_yaml(config, "_projr.yml")
  expect_error(
    projr_restore("raw-data", version = "1.9.9", destination = "store"),
    class = "projr_remote_pruned"
  )
  writeLines("shared", "inputs/data")
  # The next publication produces the exact bytes of a removed output.
  writeLines(
    'writeLines("1.10.0", projr::projr_path_get("output", "result"))',
    "analysis.R"
  )
  projr_build_patch(msg = "Fifth", project = project)
  expect_true(dir.exists(file.path(archive, "raw-data", "v1.9.9")))
  expect_identical(
    readLines(file.path(archive, "output", "v1.10.3", "result")),
    "1.10.0"
  )

  junk <- file.path(archive, "output", "v1.10.1", "keep-me")
  writeLines("unowned", junk)
  second <- projr_remote_prune("store", keep_last = 1L)
  expect_true("raw-data/v1.9.9" %in% second$protected$path)
  expect_true("output/v1.10.1" %in% second$skipped$path)
  expect_identical(second$removals$path, "output/v1.10.2")

  # A reader stages bytes from an older generation. Prune finishes just
  # before the reader's final fence, leaving the reader's original output.
  check_generation <- .pub_check_source_generations
  atomic <- .prune_atomic
  journal_writes <- 0L
  checks <- 0L
  local_mocked_bindings(
    .prune_atomic = function(target, ...) {
      if (basename(target) == basename(.prune_journal_key)) {
        journal_writes <<- journal_writes + 1L
        if (journal_writes == 2L) stop("Injected failure after deletion")
      }
      atomic(target, ...)
    },
    .pub_check_source_generations = function(sources) {
      checks <<- checks + 1L
      if (checks == 2L) {
        expect_error(
          projr_remote_prune("store", keep_last = 1L, confirm = second$token),
          "after deletion"
        )
        expect_false(dir.exists(file.path(archive, "output", "v1.10.2")))
        resume_first()
      }
      check_generation(sources)
    }
  )
  fs::dir_create("reader/output")
  writeLines("local", "reader/output/result")
  expect_error(
    projr_get_local(
      remote = "store",
      label = "output",
      out = "reader",
      overwrite = TRUE
    ),
    class = "projr_publication_conflict"
  )
  expect_identical(readLines("reader/output/result"), "local")
  expect_false(dir.exists(file.path(archive, "output", "v1.10.2")))
  expect_true(file.exists(junk))
  later <- projr_remote_prune("store", keep_last = 1L)
  expect_identical(
    later$skipped$reason[later$skipped$path == "output/v1.10.1"],
    "Missing or unverified payload"
  )
  expect_equal(nrow(later$retiring), 0L)
  expect_equal(nrow(later$removals), 0L)
  expect_true(
    projr_get_check(
      "local",
      remote = "store",
      label = "raw-data",
      verify = TRUE
    )$ok
  )
  unlink("inherited/data")
  projr_source(
    "raw-inherited",
    remote = "store",
    version = "1.10",
    conflict = "remote"
  )
  expect_identical(readLines("inherited/data"), "inherited")
  # Replacing the inherited label frees its donor when the last build
  # that used it is retired.
  config$build$dest$store$content <- c(
    config$build$dest$store$content,
    "raw-inherited"
  )
  yaml::write_yaml(config, "_projr.yml")
  writeLines("replacement", "inherited/data")
  projr_build_patch(msg = "Replace inherited input", project = project)
  reclaim <- projr_remote_prune("store", keep_last = 1L)
  expect_true("raw-inherited/v1.9.9" %in% reclaim$removals$path)
  expect_true("raw-data/v1.9.9" %in% reclaim$protected$path)
  expect_true("output/v1.10.1" %in% reclaim$skipped$path)
  projr_remote_prune("store", keep_last = 1L, confirm = reclaim$token)
  expect_false(dir.exists(file.path(archive, "raw-inherited", "v1.9.9")))
  expect_true(file.exists(junk))
  expect_true(file.exists(file.path(archive, "output", "notes")))
  latest <- projr_get_local(
    remote = "store",
    label = "raw-inherited",
    out = "latest"
  )
  expect_identical(readLines(file.path(latest, "data")), "replacement")

  # A repaired, previously skipped payload can be verified in a later
  # preview even when the selection adds no new retirements.
  unlink(junk)
  cleanup <- projr_remote_prune("store", keep_last = 1L)
  expect_equal(nrow(cleanup$retiring), 0L)
  expect_identical(cleanup$removals$path, "output/v1.10.1")
  ledger <- .pub_file_bytes(file.path(archive, .prune_ledger_key))
  generation <- .pub_read_generation("local", archive)$generation
  projr_remote_prune("store", keep_last = 1L, confirm = cleanup$token)
  expect_false(dir.exists(file.path(archive, "output", "v1.10.1")))
  expect_identical(
    .pub_file_bytes(file.path(archive, .prune_ledger_key)),
    ledger
  )
  expect_false(identical(
    .pub_read_generation("local", archive)$generation,
    generation
  ))
})

test_that("the retention ledger matches completed run identities", {
  skip_if(.is_test_select())
  archive <- withr::local_tempdir()
  dir.create(file.path(archive, ".projr"))
  path <- file.path(archive, ".projr", "retention.json")
  builds <- data.frame(run_id = "run", build_version = "1.0.0")
  rows <- data.frame(
    run_id = "run",
    build_version = "1.0.0",
    retired_at = "2026-12-07T10:00:00Z",
    operation_id = "operation"
  )
  jsonlite::write_json(
    list(format = 1L, retired = rows),
    path,
    auto_unbox = TRUE
  )
  expect_identical(.prune_retired(archive, builds), rows)
  expect_error(
    .prune_retired(archive, transform(builds, run_id = "other")),
    "Invalid archive retirement ledger"
  )
})
