.build_buildlog_add <- function(
  msg,
  bump_component,
  version_run_on_list,
  total_time,
  destinations = .buildlog_get_destinations(),
  pipeline_log = .buildlog_get_pipeline(),
  quarto_profiles = NULL
) {
  if (!.build_buildlog_check(bump_component)) {
    return(invisible(FALSE))
  }
  summary <- .buildlog_get_change_summary(bump_component)
  .build_change_summary_display(
    bump_component,
    .build_change_summary_render(summary)
  )
  .buildlog_add(
    msg,
    bump_component,
    version_run_on_list,
    total_time,
    summary,
    destinations,
    pipeline_log,
    quarto_profiles
  )
}
.build_buildlog_check <- function(bump_component) {
  .build_get_output_run(bump_component)
}

.buildlog_add <- function(
  msg,
  bump_component,
  version_run_on_list,
  total_time,
  summary = .buildlog_get_change_summary(bump_component),
  destinations = .buildlog_get_destinations(),
  pipeline_log = .buildlog_get_pipeline(),
  quarto_profiles = NULL
) {
  version <- .version_v_add(version_run_on_list[["desc"]][["success"]])
  path <- .buildlog_new_record_path(version)

  record <- list(
    version = version,
    bump_component = bump_component,
    author = .metadata_get_author_host(),
    timestamp = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    message = msg,
    elapsed_seconds = as.numeric(total_time, units = "secs"),
    change_summary = summary,
    yml = .buildlog_get_projr_yml(),
    profile = projr_profile_get(),
    quarto_profiles = quarto_profiles,
    # Engine options can override the rendering profile without changing
    # the selection used for _environment files or ordinary R scripts.
    quarto_environment = .build_user_state$current$quarto_environment,
    renv_profile = .profile_renv_record(),
    interpreter_versions = .build_user_state$current$versions,
    r_packages = .packages_results(),
    r_analysis = .build_user_state$current$analysis,
    python_environment = .python_environment_record(),
    build_tools = .build_user_state$current$build_tools,
    pipeline = pipeline_log,
    destinations = destinations,
    raw_sources = .build_user_state$current$raw_sources %||%
      .buildlog_get_sources(),
    system_resources = .buildlog_get_system_resources(),
    session_info = .buildlog_get_session_info()
  )

  fs::dir_create(dirname(path))
  temporary <- tempfile(tmpdir = dirname(path))
  on.exit(unlink(temporary), add = TRUE)
  jsonlite::write_json(
    record,
    temporary,
    auto_unbox = TRUE,
    pretty = TRUE,
    null = "null",
    digits = NA
  )
  fs::file_move(temporary, path)
  invisible(record)
}

.buildlog_record_dir <- ".projr/builds"
.buildlog_legacy_paths <- c(
  ".projr/legacy/BUILDLOG.md",
  ".projr/BUILDLOG.md",
  "BUILDLOG.md"
)
.buildlog_version_pattern <- "^v[0-9]+([.-][0-9]+)*$"

.buildlog_record_path <- function(version) {
  .assert_detect_single(version, .buildlog_version_pattern, required = TRUE)
  .path_get(.buildlog_record_dir, paste0(version, ".json"))
}

.buildlog_new_record_path <- function(version) {
  path <- .project_write_path(.buildlog_record_path(version))
  legacy <- unlist(lapply(.buildlog_legacy_paths, .buildlog_legacy_versions))
  if (file.exists(path) || fs::link_exists(path) || version %in% legacy) {
    stop("A build record already exists for ", version, ".", call. = FALSE)
  }
  path
}

.buildlog_sort_versions <- function(filenames) {
  versions <- sub("[.]json$", "", filenames[endsWith(filenames, ".json")])
  versions <- grep(.buildlog_version_pattern, versions, value = TRUE)
  parsed <- numeric_version(sub("^v", "", versions), strict = FALSE)
  versions[order(parsed, decreasing = TRUE, na.last = NA)]
}

.buildlog_versions <- function() {
  files <- list.files(.path_get(.buildlog_record_dir), full.names = TRUE)
  .buildlog_sort_versions(basename(files[!dir.exists(files)]))
}

.buildlog_parse_record <- function(text, version) {
  record <- jsonlite::fromJSON(
    text,
    simplifyDataFrame = FALSE,
    simplifyMatrix = FALSE
  )
  if (!is.list(record) || !identical(record[["version"]], version)) {
    stop("Invalid build record for ", version, ".", call. = FALSE)
  }
  record
}

.buildlog_read_record <- function(version) {
  path <- .buildlog_record_path(version)
  if (file.exists(path)) {
    .buildlog_parse_record(
      paste(readLines(path, warn = FALSE), collapse = "\n"),
      version
    )
  }
}

.buildlog_legacy_pattern <- "^#{2,4} v[0-9]+([.-][0-9]+)*:"

# Mask fence contents while keeping line numbers and YAML openers. Callers
# use the original lines to read a selected YAML block or return Markdown.
.buildlog_legacy_markers <- function(lines) {
  # Tabs advance to four-column stops. Keep the original Markdown intact.
  columns <- function(prefix) {
    widths <- nchar(prefix)
    for (i in grep("\t", prefix)) {
      width <- 0L
      for (ch in strsplit(prefix[i], "", fixed = TRUE)[[1L]]) {
        width <- width + if (ch == "\t") 4L - width %% 4L else 1L
      }
      widths[i] <- width
    }
    widths
  }
  indent <- columns(sub("^([ \t]*).*", "\\1", lines))
  marker <- "([-+*]|[0-9]{1,9}[.)])[ \t]+"
  prefix <- sub(paste0("^([ \t]*", marker, ")?.*"), "\\1", lines)
  margins <- columns(prefix)
  trimmed <- trimws(lines)
  content <- sub(paste0("^", marker), "", trimmed)
  opening <- grepl("^(`{3,}[^`]*|~{3,}.*)$", content)
  margin <- 0L
  fence <- NULL
  for (i in seq_along(lines)) {
    # A list item's margin also applies to continuation paragraphs.
    if (indent[i] < margin && nzchar(trimmed[i])) {
      fence <- NULL
      margin <- 0L
    }
    if (is.null(fence)) {
      if (indent[i] > margin + 3L) {
        next
      }
      if (margins[i] > 0L) {
        margin <- margins[i]
      }
      if (!opening[i]) {
        next
      }
      line <- content[i]
      fence <- regmatches(line, regexpr("^`+|^~+", line))
    } else {
      line <- trimmed[i]
      if (
        indent[i] <= margin + 3L &&
          startsWith(line, fence) &&
          grepl("^(`+|~+)$", line)
      ) {
        fence <- NULL
      }
      lines[i] <- ""
    }
  }
  lines
}

.buildlog_legacy_headers <- function(lines) {
  grep(.buildlog_legacy_pattern, .buildlog_legacy_markers(lines))
}

.buildlog_read_legacy <- function(path) {
  path <- .path_get(path)
  if (file.exists(path)) {
    paste(readLines(path, warn = FALSE), collapse = "\n")
  }
}

.buildlog_record <- function(version = NULL) {
  record <- projr_buildlog(version)
  if (is.null(record)) {
    return(list(version = version))
  }
  .buildlog_for_consumer(record)
}

.buildlog_for_consumer <- function(record) {
  if (is.list(record$pipeline)) {
    if ("steps" %in% names(record$pipeline)) {
      record["steps"] <- record$pipeline["steps"]
    }
    record$pipeline <- as.character(unlist(
      record$pipeline$name,
      use.names = FALSE
    ))
  }
  record
}

#' @title Read a recorded production build
#' @description Read a production build's metadata, including its version,
#'   message, configuration and resolved archive destinations. Older builds
#'   supply the metadata recorded in the legacy Markdown log.
#' @param version Character. Build version, optionally prefixed with `v`.
#'   The default selects the latest recorded build.
#' @return A named list, or NULL if the requested build has no record.
#' @export
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-buildlog")
#' dir.create(dir)
#' old_wd <- setwd(dir)
#' writeLines(
#'   c(
#'     "directories:",
#'     "  output:",
#'     "    path: _output",
#'     "build:",
#'     "  git: false",
#'     "  r-packages: {snapshot: false}"
#'   ),
#'   "_projr.yml"
#' )
#' writeLines(
#'   'writeLines("result", projr::projr_path_get("output", "result.txt"))',
#'   "analysis.R"
#' )
#' \donttest{
#' # Builds take a few seconds
#' \dontshow{old_opt <- options(projr.supervise = FALSE, repos = character())}
#' \dontshow{tryCatch(}
#' projr_build_patch(msg = "First build", project = dir)
#' \dontshow{, finally = options(old_opt))}
#' record <- projr_buildlog()
#' record$version
#' }
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_buildlog <- function(version = NULL) {
  if (!is.null(version)) {
    version <- .version_v_add(version)
  }
  current <- version %||% utils::head(.buildlog_versions(), 1L)
  if (length(current)) {
    record <- .buildlog_read_record(current)
    if (!is.null(record)) {
      return(record)
    }
  }
  legacy <- .get_legacy_build_record(.buildlog_read_legacy, version)
  if (
    !is.null(legacy$version) &&
      (is.null(version) || !is.null(legacy$markdown))
  ) {
    legacy
  }
}

.buildlog_get_change_summary <- function(bump_component) {
  .build_change_summary_data(.build_get_output_run(bump_component))
}

.buildlog_get_metadata_time <- function(duration) {
  total_sec <- as.numeric(duration, units = "secs")
  weeks <- total_sec %/% 604800
  days <- (total_sec %% 604800) %/% 86400
  hours <- (total_sec %% 86400) %/% 3600
  minutes <- (total_sec %% 3600) %/% 60
  seconds <- round(total_sec %% 60)

  parts <- character()
  if (weeks > 0) {
    parts <- c(parts, sprintf("%dw", weeks))
    # Always include days if weeks are present
    parts <- c(parts, sprintf("%dd", days))
    parts <- c(parts, sprintf("%dhr", hours))
    parts <- c(parts, sprintf("%dmin", minutes))
  } else if (days > 0) {
    parts <- c(parts, sprintf("%dd", days))
    parts <- c(parts, sprintf("%dhr", hours))
    parts <- c(parts, sprintf("%dmin", minutes))
  } else if (hours > 0) {
    parts <- c(parts, sprintf("%dhr", hours))
    parts <- c(parts, sprintf("%dmin", minutes))
  } else if (minutes > 0) {
    parts <- c(parts, sprintf("%dmin", minutes))
  }
  # Always include seconds
  parts <- c(parts, sprintf("%ds", seconds))

  paste(parts, collapse = " ")
}

.buildlog_get_destinations <- function(
  archive_github = FALSE,
  archive_local = FALSE
) {
  yml <- .yml_get(NULL)
  resolved <- list()
  for (type in .opt_remote_get_type()) {
    archive_type <- .dest_send_get_archive_type(
      type,
      archive_github,
      archive_local
    )
    for (key in .dest_send_type_get_title(type, archive_type)) {
      settings <- .yml_remote_definition(type, key, yml)
      target <- .yml_dest_complete_title(settings, key, type)
      id <- target[["id"]]
      if (
        type == "local" &&
          !fs::is_absolute_path(settings[["path"]] %||% "_archive")
      ) {
        id <- as.character(fs::path_rel(id, .path_get()))
      }
      repo <- target[["repo"]]
      if (is.null(repo) && type == "github") {
        repo <- tryCatch(.gh_repo_get(), error = function(e) NULL)
      }
      resolved[[type]][[key]] <- list(
        title = target[["title"]],
        destination = id,
        repo = repo,
        prefix = target[["prefix"]],
        transport = target[["transport"]]
      )
    }
  }
  resolved
}

.buildlog_get_projr_yml <- function() {
  config <- projr::projr_yml_get()
  for (engine in intersect(names(config$settings), c("r", "python"))) {
    config$settings[[engine]]$path <- NULL
  }
  if (!is.null(config$settings$r$library)) {
    config$settings$r$library <- NULL
  }
  # Restore resolves archived inputs by their recorded version and snapshot.
  # The build record can describe a source without publishing its signed URL.
  for (remote in names(config$remotes$url)) {
    entry <- config$remotes$url[[remote]]
    if (is.character(entry$url)) {
      config$remotes$url[[remote]]$url <- .pub_strip_credentials(entry$url)
    }
  }
  if (length(config$comp$repos)) {
    repos <- config$comp$repos
    config$comp$repos <- if (is.list(repos)) {
      lapply(repos, .pub_strip_credentials)
    } else {
      .pub_strip_credentials(repos)
    }
  }
  config
}

.buildlog_get_session_info <- function() {
  session <- tryCatch(
    suppressWarnings(utils::sessionInfo()),
    error = function(e) NULL
  )
  if (is.null(session)) {
    return(list(R.version = unclass(R.version)))
  }
  for (field in c("otherPkgs", "loadedOnly")) {
    session[[field]] <- lapply(session[[field]], function(package) {
      package$Version
    })
  }
  unclass(session)
}

.buildlog_get_system_resources <- function() {
  sys_info <- Sys.info()
  list(
    os = paste(sys_info[["sysname"]], sys_info[["release"]]),
    os_version = sys_info[["version"]],
    architecture = R.version$arch,
    platform = R.version$platform,
    cpu_cores = parallel::detectCores(logical = TRUE),
    memory = .buildlog_get_memory_info(),
    disk = .buildlog_get_disk_info()
  )
}

.buildlog_get_memory_info <- function() {
  # Try to get memory information based on platform
  sys_info <- Sys.info()

  if (sys_info[["sysname"]] == "Linux") {
    # Linux: use /proc/meminfo or free command
    mem_output <- tryCatch(
      {
        system(
          "free -h 2>/dev/null | grep '^Mem:' | awk '{print $2}'",
          intern = TRUE
        )
      },
      error = function(e) NULL
    )
    if (!is.null(mem_output) && length(mem_output) > 0 && mem_output != "") {
      return(mem_output)
    }
  } else if (sys_info[["sysname"]] == "Darwin") {
    # macOS: use sysctl
    mem_output <- tryCatch(
      {
        system("sysctl -n hw.memsize 2>/dev/null", intern = TRUE)
      },
      error = function(e) NULL
    )
    if (!is.null(mem_output) && length(mem_output) > 0 && mem_output != "") {
      # Convert bytes to GB
      mem_bytes <- as.numeric(mem_output)
      mem_gb <- round(mem_bytes / (1024^3), 2)
      return(paste0(mem_gb, " GB"))
    }
  } else if (sys_info[["sysname"]] == "Windows") {
    # Windows: memory.limit() returns memory in MB
    mem_mb <- tryCatch(
      suppressWarnings(utils::memory.limit()),
      error = function(e) NULL
    )
    if (!is.null(mem_mb) && is.finite(mem_mb)) {
      mem_gb <- round(mem_mb / 1024, 2)
      return(paste0(mem_gb, " GB"))
    }
  }

  # Fallback if unable to determine memory
  "Unable to determine"
}

.buildlog_get_disk_info <- function() {
  # Get disk space for current directory
  disk_output <- tryCatch(
    {
      if (Sys.info()[["sysname"]] == "Windows") {
        # Windows: use wmic or fsutil
        system("wmic logicaldisk get size,freespace 2>nul", intern = TRUE)
      } else {
        # Unix-like: use df
        system(
          "df -h . 2>/dev/null | tail -1 | awk '{print $2\" total, \"$4\" available\"}'",
          intern = TRUE
        )
      }
    },
    error = function(e) NULL
  )

  if (!is.null(disk_output) && length(disk_output) > 0 && disk_output != "") {
    if (Sys.info()[["sysname"]] == "Windows") {
      return("See Windows disk info")
    } else {
      return(disk_output)
    }
  }

  "Unable to determine"
}

#' @title Render recorded production build history
#' @description Generate Markdown from the stored build records. With no
#'   version, include available legacy history after the JSON records.
#' @param version Character. Build version, optionally prefixed with `v`.
#'   The default renders the full history.
#' @return A character vector of Markdown lines.
#' @export
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-buildlog-render")
#' dir.create(dir)
#' old_wd <- setwd(dir)
#' writeLines(
#'   c(
#'     "directories:",
#'     "  output:",
#'     "    path: _output",
#'     "build:",
#'     "  git: false",
#'     "  r-packages: {snapshot: false}"
#'   ),
#'   "_projr.yml"
#' )
#' writeLines(
#'   'writeLines("result", projr::projr_path_get("output", "result.txt"))',
#'   "analysis.R"
#' )
#' \donttest{
#' # Builds take a few seconds
#' \dontshow{old_opt <- options(projr.supervise = FALSE, repos = character())}
#' \dontshow{tryCatch(}
#' projr_build_patch(msg = "First build", project = dir)
#' \dontshow{, finally = options(old_opt))}
#' cat(projr_buildlog_render(), sep = "\n")
#' }
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_buildlog_render <- function(version = NULL) {
  if (!is.null(version)) {
    record <- projr_buildlog(version)
    return(
      if (is.null(record)) character() else .buildlog_render_record(record)
    )
  }

  records <- lapply(.buildlog_versions(), .buildlog_read_record)
  legacy <- unique(Filter(
    Negate(is.null),
    lapply(
      .buildlog_legacy_paths,
      .buildlog_read_legacy
    )
  ))
  legacy <- lapply(
    strsplit(as.character(legacy), "\n", fixed = TRUE),
    function(lines) {
      if (length(lines) && identical(lines[[1L]], "# BUILDLOG")) {
        lines <- lines[-1L]
      }
      lines
    }
  )
  c(
    "# BUILDLOG",
    "",
    unlist(lapply(records, .buildlog_render_record)),
    unlist(legacy)
  )
}

.buildlog_render_record <- function(record) {
  if (!is.null(record$markdown)) {
    return(record$markdown)
  }
  section <- function(title, data) {
    if (!length(data)) {
      return(character())
    }
    c(
      paste0("**", title, "**"),
      "",
      "```yaml",
      strsplit(
        yaml::as.yaml(data),
        "\n",
        fixed = TRUE
      )[[1L]],
      "```",
      ""
    )
  }
  prefix <- switch(
    record$bump_component,
    patch = "####",
    minor = "###",
    major = "##"
  )
  c(
    paste0(prefix, " ", record$version, ": ", .buildlog_author_time(record)),
    "",
    "**Description**",
    "",
    record$message,
    "",
    "**Metadata**",
    "",
    paste0(
      "- Total time: ",
      .buildlog_get_metadata_time(record$elapsed_seconds)
    ),
    paste0("- `projr` profile: ", paste(record$profile, collapse = ", ")),
    if (length(record$quarto_profile)) {
      paste0(
        "- Quarto profile: ",
        paste(record$quarto_profile, collapse = ", ")
      )
    },
    "",
    .build_change_summary_render(record$change_summary),
    section("Resolved archive destinations", record$destinations),
    section("Raw-input sources", record$raw_sources),
    section("R packages", record$r_packages),
    section("Pipeline", record$pipeline),
    section("System Resources", record$system_resources),
    section("`projr` config", record$yml),
    section("Session info", record$session_info),
    "----",
    ""
  )
}

.buildlog_author_time <- function(record) {
  timestamp <- sub("T", " ", sub("Z$", "", record$timestamp))
  paste0(record$author, " (", timestamp, ")")
}
