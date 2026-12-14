# Invoked once per revision by benchmark.sh.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(
  length(args) == 5L,
  args[3] %in% c("full", "smoke"),
  args[4] %in% c("baseline", "candidate")
)
.libPaths(c(args[1], .libPaths()))
revision <- args[2]
full <- args[3] == "full"
role <- args[4]
report <- normalizePath(args[5], mustWork = TRUE)
Sys.unsetenv(grep(
  "^(PROJR_|RENV_|QUARTO_PROFILE|GIT_)",
  names(Sys.getenv()),
  value = TRUE
))
Sys.setenv(PROJR_AUTO_INSTALL = "false", PROJR_OUTPUT_LEVEL = "none")
library(projr)
stopifnot(
  normalizePath(find.package("projr")) ==
    normalizePath(file.path(args[1], "projr"))
)

results <- list()
state <- projr:::.build_clear_post_state
peak <- 0
measure <- function(
  task,
  code,
  files,
  bytes = NA_real_,
  versions = 1L,
  replacements = NA_integer_,
  disk = NA_real_,
  phase = FALSE
) {
  message(task)
  # Include every interval when phases reset the enclosing build's counters.
  peak <<- if (phase) max(peak, sum(gc()[, 6])) else 0
  gc(reset = TRUE)
  start <- proc.time()[["elapsed"]]
  value <- force(code)
  elapsed <- proc.time()[["elapsed"]] - start
  heap <- sum(gc()[, 6])
  peak <<- max(peak, heap)
  results[[task]] <<- data.frame(
    task,
    revision,
    size = args[3],
    r = R.version.string,
    platform = R.version$platform,
    workers = 1,
    files,
    bytes,
    versions,
    seconds = elapsed,
    peak_heap_mib = if (phase) heap else peak,
    child_heap_mib = NA_real_,
    temporary_bytes = disk,
    replacements,
    state_entries = length(state),
    state_bytes = sum(vapply(as.list(state), object.size, 0))
  )
  value
}

project <- function(config) {
  # Use the same workloads on releases before ordered steps and R package settings.
  if ("scripts" %in% names(formals(projr_build_dev))) {
    config <- sub("steps:", "scripts:", config, fixed = TRUE)
  }
  if (!"projr_packages_snapshot" %in% getNamespaceExports("projr")) {
    config <- sub(
      "r-packages: {snapshot: false}",
      "renv: never",
      config,
      fixed = TRUE
    )
  }
  path <- withr::local_tempdir(.local_envir = parent.frame())
  withr::local_dir(path, .local_envir = parent.frame())
  writeLines(c(config, "settings: {hashing: {cores: 1}}"), "_projr.yml")
}

verify <- function(label) {
  projr_get_check("local", path = getwd(), label = label, verify = TRUE)
}

check <- function(result, label) {
  stopifnot(
    isTRUE(result$ok),
    isTRUE(result$directories$verified),
    identical(result$directories$label, label),
    nrow(result$issues) == 0L
  )
}

tree <- function(name, count, size) {
  project(c(
    "directories: {raw-data: {path: inputs}}",
    "build: {git: false, r-packages: {snapshot: false}, steps: []}"
  ))
  index <- seq_len(count)
  paths <- sprintf("group%03d/file%06d", index %% 100, index)
  fs::dir_create(file.path("inputs", unique(dirname(paths))))
  payload <- raw(size)
  samples <- c(1L, ceiling(count / 2), count)
  for (i in index) {
    payload[1] <- as.raw(match(i, samples[-1], nomatch = 0L))
    writeBin(payload, file.path("inputs", paths[i]))
  }
  total <- sum(file.size(file.path("inputs", paths)))
  stopifnot(total == count * size)
  rm(payload)
  ok <- measure(
    paste0(name, "-build"),
    projr_build_patch(project = getwd()),
    count,
    total
  )
  manifest <- projr:::.manifest_store_read(label = "raw-data")
  hashes <- unname(projr:::.hash_file(file.path("inputs", paths[samples])))
  expected <- rep(hashes[1], count)
  expected[samples] <- hashes
  stopifnot(
    isTRUE(ok),
    nrow(manifest) == count,
    setequal(manifest$fn, paths),
    length(unique(hashes)) == length(samples),
    all(manifest$hash == expected[match(manifest$fn, paths)])
  )
  rm(manifest)
  verified <- measure(paste0(name, "-verify"), verify("raw-data"), count, total)
  check(verified, "raw-data")
  writeBin(as.raw(1), file.path("inputs", paths[count]))
  failure <- verify("raw-data")
  stopifnot(
    identical(failure$ok, FALSE),
    identical(failure$issues$issue, "hash_mismatch"),
    identical(failure$issues$file, paths[count])
  )
}

development <- function() {
  project(c(
    "directories: {output: {path: results}}",
    "build: {git: false, r-packages: {snapshot: false}, steps: run.R}"
  ))
  writeLines('cat("x", file = "ran", append = TRUE)', "run.R")
  replacements <- 0L
  move <- fs::file_move
  testthat::local_mocked_bindings(
    file_move = function(path, new_path) {
      result <- move(path, new_path)
      replacements <<- replacements +
        sum(basename(new_path) %in% c(".gitignore", ".Rbuildignore"))
      result
    },
    .package = "fs"
  )
  stopifnot(isTRUE(projr_build_dev(project = getwd())), replacements > 0)
  original <- readBin(".gitignore", "raw", file.size(".gitignore"))
  for (i in 1:3) {
    replacements <- 0L
    ok <- measure(
      paste0("dev-", i),
      projr_build_dev(project = getwd()),
      1L,
      replacements = replacements
    )
    stopifnot(
      isTRUE(ok),
      file.size("ran") == i + 1L,
      identical(original, readBin(".gitignore", "raw", file.size(".gitignore")))
    )
  }
}

archive <- function(count) {
  version <- "v0.1.0"
  path <- file.path("archive", "raw-data", version)
  selected <- file.path(path, "000001")
  project(c(
    "directories: {raw-data: {path: inputs}}",
    paste0("files: {raw-one: ", selected, "}"),
    "remotes: {local: {archive: {path: archive}}}"
  ))
  fs::dir_create(path)
  files <- sprintf("%06d", seq_len(count))
  stopifnot(all(file.create(file.path(path, files))))
  hash <- unname(projr:::.hash_file(selected))
  rows <- data.frame(label = "raw-data", version, fn = files, hash)
  projr:::.manifest_store_write(rows, "archive/manifests", legacy_path = NULL)
  one <- data.frame(label = "files-raw-one", version, fn = selected, hash)
  projr:::.manifest_store_write(rbind(rows, one))
  writeLines(version, "VERSION")
  fs::dir_create(".projr/builds")
  jsonlite::write_json(
    list(version = version, yml = list(files = projr:::.yml_get(NULL)$files)),
    ".projr/builds/v0.1.0.json",
    auto_unbox = TRUE
  )
  check(measure("verify-one", verify("files-raw-one"), 1L, 0), "files-raw-one")
  verify_archive <- function() {
    projr_get_check(
      "local",
      remote = "archive",
      label = "raw-data",
      version = version,
      verify = TRUE
    )
  }
  all_files <- measure("verify-all", verify_archive(), count, 0)
  check(all_files, "raw-data")
  stopifnot(startsWith(all_files$directories$archive, "local:"))
  other <- file.path(path, files[count])
  writeLines("unselected", other)
  check(verify("files-raw-one"), "files-raw-one")
  failed <- verify_archive()
  stopifnot(
    identical(failed$ok, FALSE),
    identical(failed$issues$issue, "hash_mismatch"),
    identical(failed$issues$file, files[count])
  )
  writeLines("corrupt", selected)
  # Isolate this negative check. The old release otherwise replaces the
  # mismatch with a missing-file diagnostic from the fallback archive.
  writeLines(paste0("files: {raw-one: ", selected, "}"), "_projr.yml")
  corrupt <- verify("files-raw-one")
  stopifnot(
    identical(corrupt$issues$issue, "hash_mismatch"),
    identical(corrupt$ok, FALSE),
    identical(corrupt$issues$file, selected),
    identical(corrupt$issues$expected, hash)
  )
}

history <- function(count, builds) {
  project("directories: {output: {path: results}}")
  versions <- paste0("v1.0.", seq_len(builds))
  latest <- versions[builds]
  writeLines(latest, "VERSION")
  fs::dir_create(".projr/builds")
  for (version in versions) {
    jsonlite::write_json(
      list(version = version),
      paste0(".projr/builds/", version, ".json"),
      auto_unbox = TRUE
    )
  }
  first <- data.frame(
    label = "output",
    version = versions[1],
    fn = sprintf("%06d", seq_len(count)),
    hash = "old"
  )
  last <- transform(first, version = latest)
  last$hash[1] <- "new"
  projr:::.manifest_store_write(rbind(first, last))
  # All intervening builds reuse the original snapshot.
  index <- projr:::.manifest_store_index(label = "output")
  index <- index[c(rep(1, builds - 1), 2), ]
  index$version <- versions
  projr:::.manifest_store_write_csv(
    index,
    ".projr/manifests/output/versions.csv"
  )
  changes <- measure(
    "history-default",
    projr_manifest_changes(),
    count,
    versions = builds
  )
  explicit <- measure(
    "history-explicit",
    projr_manifest_changes(versions[builds - 1], latest),
    count,
    versions = builds
  )
  file <- measure(
    "history-file",
    projr_manifest_file_history("000001", "output"),
    count,
    versions = builds
  )
  stopifnot(
    identical(changes, explicit),
    identical(changes$fn, "000001"),
    identical(changes$change_type, "modified"),
    identical(file$version, c(versions[1], latest))
  )
}

post <- function(mode, count) {
  labels <- paste0("output-", letters[1:3])
  project(c(
    "directories:",
    sprintf("  %s: {path: %s}", labels, labels),
    "build: {git: false, r-packages: {snapshot: false}, clear-output: post, steps: run.R}"
  ))
  fs::dir_create(labels)
  paths <- sprintf("%06d", seq_len(count))
  for (label in labels) {
    stopifnot(all(file.create(file.path(label, paths))))
  }
  writeLines(
    c(
      "gc(reset = TRUE)",
      "if (file.exists('fail')) stop('planned failure')",
      sprintf("writeLines('fresh', '%s/000001')", labels),
      "writeLines(as.character(sum(gc()[, 6])), 'child')"
    ),
    "run.R"
  )
  before <- ls(state)
  on.exit(rm(list = setdiff(ls(state), before), envir = state), add = TRUE)
  n <- count * length(labels)
  if (mode == "retry") {
    file.create("fail")
    for (i in 1:2) {
      failure <- measure(
        paste0("failure-", i),
        tryCatch(
          projr_build_patch(project = getwd()),
          error = conditionMessage
        ),
        n,
        0
      )
      stopifnot(
        is.character(failure),
        grepl("planned failure", failure),
        all(vapply(labels, function(x) identical(list.files(x), paths), TRUE))
      )
    }
    unlink("fail")
  }

  # Only the experiment spills private per-run lists. Keep the package's
  # actual record and comparison functions, including all safety checks.
  spill <- mode == "disk"
  store <- withr::local_tempdir()
  disk <- 0
  record <- projr:::.build_clear_post_record
  compare <- projr:::.build_clear_post_dir
  script <- projr:::.script_run
  testthat::local_mocked_bindings(
    .build_clear_post_record = function(label) {
      record(label)
      if (spill) {
        key <- projr:::.build_clear_post_key()
        saveRDS(
          state[[key]][[label]],
          file.path(store, label),
          compress = FALSE
        )
        state[[key]][[label]] <- NULL
      }
    },
    .script_run = function(path) {
      # The saved output files are empty. Avoid retaining their paths
      # or traversing them during the measured build.
      metadata <- Sys.glob(".projr/recovery/*/state.rds")
      stopifnot(length(metadata) == 1L)
      disk <<- sum(file.size(c(metadata, list.files(store, full.names = TRUE))))
      measure(
        paste0(mode, "-script"),
        script(path),
        n,
        0,
        disk = disk,
        phase = TRUE
      )
    },
    .build_clear_post_dir = function(label, path_dir) {
      measure(
        paste(mode, label, sep = "-"),
        {
          if (spill) {
            key <- projr:::.build_clear_post_key()
            path <- file.path(store, label)
            state[[key]][[label]] <- readRDS(path)
            unlink(path)
          }
          compare(label, path_dir)
          if (spill) state[[key]][[label]] <- NULL
        },
        count,
        0,
        phase = TRUE
      )
    },
    .package = "projr"
  )
  ok <- measure(mode, projr_build_patch(project = getwd()), n, 0, disk = disk)
  child <- as.numeric(readLines("child"))
  stopifnot(
    isTRUE(ok),
    child > 0,
    disk > 0,
    !length(list.files(store)),
    all(paste(mode, c("script", labels), sep = "-") %in% names(results))
  )
  results[[paste0(mode, "-script")]]$child_heap_mib <<- child
  for (label in labels) {
    stopifnot(
      identical(list.files(label), "000001"),
      identical(readLines(file.path(label, "000001")), "fresh")
    )
  }
}

tree("small", if (full) 100000L else 12L, 64)
tree("large", 3L, if (full) 128 * 1024^2 else 4096)
development()
archive(if (full) 40000L else 10L)
history(if (full) 10000L else 10L, if (full) 250L else 5L)
post("retry", if (full) 5000L else 5L)
post("memory", if (full) 20000L else 5L)
post("disk", if (full) 20000L else 5L)

rows <- do.call(rbind, results)
write.csv(rows, file.path(report, paste0(role, ".csv")), row.names = FALSE)
if (role == "candidate") {
  baseline <- read.csv(file.path(report, "baseline.csv"))
  workload <- c(
    "task",
    "size",
    "r",
    "platform",
    "workers",
    "files",
    "bytes",
    "versions"
  )
  for (field in workload) {
    stopifnot(isTRUE(all.equal(rows[[field]], baseline[[field]])))
  }
  summary <- function(data) {
    post <- data$task %in% c("memory", "disk")
    sprintf(
      "Dev replacements %s. Peak temporary bytes (memory, disk) %s.",
      paste(na.omit(data$replacements), collapse = ", "),
      paste(data$temporary_bytes[post], collapse = ", ")
    )
  }
  lines <- c(
    paste("- Baseline", baseline$revision[1], summary(baseline)),
    paste("- Candidate", revision, summary(rows)),
    "",
    "| Workload | Seconds | Peak R heap (MiB) | State after operation (bytes) |",
    "|---|---:|---:|---:|",
    sprintf(
      "| %s | %.3f → %.3f | %.1f → %.1f | %d → %d |",
      rows$task,
      baseline$seconds,
      rows$seconds,
      baseline$peak_heap_mib,
      rows$peak_heap_mib,
      baseline$state_bytes,
      rows$state_bytes
    )
  )
  writeLines(lines, file.path(report, "comparison.md"))
  writeLines(lines)
}
