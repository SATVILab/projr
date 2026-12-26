# Each build records the merged configuration used for that version, including
# its active profiles and any concrete destinations needed to resolve @uuid.
.get_build_record <- function(
  lines,
  version,
  missing = list(version = version)
) {
  markers <- .buildlog_legacy_markers(lines)
  headers <- grep(.buildlog_legacy_pattern, markers)
  versions <- sub("^#{2,4} (v[0-9.-]+):.*", "\\1", lines[headers])
  pos <- if (is.null(version)) 1L else match(version, versions)
  if (!length(headers) || is.na(pos)) {
    return(missing)
  }
  start <- headers[pos]
  end <- c(headers[-1L] - 1L, length(lines))[pos]
  entry <- lines[start:end]
  markers <- markers[start:end]
  block <- function(heading) {
    start <- match(heading, markers)
    if (is.na(start)) {
      return(NULL)
    }
    text <- utils::tail(markers, -start)
    first <- match("```yaml", text)
    if (is.na(first)) {
      return(NULL)
    }
    text <- utils::tail(entry, -(start + first))
    last <- match("```", text)
    if (is.na(last)) {
      stop(
        "Incomplete YAML in the build log for ",
        versions[pos],
        ".",
        call. = FALSE
      )
    }
    yaml::yaml.load(
      paste(utils::head(text, last - 1L), collapse = "\n"),
      eval.expr = FALSE
    )
  }
  profile_key <- "^- `projr` profile:[[:space:]]*"
  profile_lines <- grep(profile_key, markers)
  profiles <- sub(profile_key, "", entry[profile_lines])
  if (identical(profiles, "")) {
    # Older builds wrote the label, then one profile per line and a blank line.
    following <- utils::tail(markers, -profile_lines)
    end <- match(
      TRUE,
      !nzchar(trimws(following)) | startsWith(following, "**"),
      nomatch = length(following) + 1L
    )
    profiles <- utils::head(following, end - 1L)
  }
  pipeline <- block("**Pipeline**")
  list(
    version = versions[pos],
    yml = block("**`projr` config**"),
    profile = profiles,
    pipeline = if (!is.null(pipeline)) {
      as.character(unlist(pipeline$name, use.names = FALSE))
    },
    destinations = block("**Resolved archive destinations**"),
    raw_sources = block("**Raw-input sources**"),
    markdown = entry
  )
}

.get_legacy_build_record <- function(
  read,
  version,
  missing = list(version = version)
) {
  for (path in .buildlog_legacy_paths) {
    log <- read(path)
    if (!is.null(log)) {
      record <- .get_build_record(
        strsplit(log, "\n", fixed = TRUE)[[1L]],
        version,
        missing = NULL
      )
      if (!is.null(record)) {
        return(record)
      }
    }
  }
  missing
}

.get_remote_target <- function(
  type,
  title,
  definition,
  record,
  version,
  head,
  tag = NULL,
  optional = FALSE
) {
  if (!is.null(tag)) {
    return(tag)
  }
  recorded <- record$destinations[[type]][[title]]$destination
  if (!is.null(recorded)) {
    return(recorded)
  }
  template <- if (type == "local") {
    definition$path %||% "_archive"
  } else if (type %in% c("s3", "hf")) {
    definition$prefix %||% ""
  } else {
    definition$tag %||% definition$title %||% title
  }
  git_tag_spec <- if (is.list(record$yml$build$git)) record$yml$build$git$tag
  if (optional) {
    tokens <- regmatches(
      template,
      gregexpr(.template_token_pattern, template, perl = TRUE)
    )[[1L]]
    if ("@git-tag" %in% tokens) {
      tag_template <- .git_tag_template(git_tag_spec, head = head %||% "")
      tokens <- union(
        tokens,
        regmatches(
          tag_template,
          gregexpr(.template_token_pattern, tag_template, perl = TRUE)
        )[[1L]]
      )
    }
    if (
      "@uuid" %in%
        tokens ||
        ("@branch" %in% tokens && !nzchar(head %||% "")) ||
        ("@version" %in% tokens && is.null(version))
    ) {
      return(NULL)
    }
  }
  no_uuid <- function() {
    stop(
      "No recorded @uuid for ",
      title,
      ". Supply its concrete destination.",
      call. = FALSE
    )
  }
  .template_expand(
    template,
    version = version,
    branch = .template_branch(head %||% ""),
    uuid = no_uuid(),
    git_tag = .git_tag_resolve(
      spec = git_tag_spec,
      version = version,
      head = head %||% "",
      uuid = no_uuid(),
      check_git = FALSE
    )
  )
}

# Read metadata from one commit. An update to the producer's branch while a
# download is in progress cannot change which configuration describes the build.
.get_github_project <- function(
  repo,
  branch,
  version,
  label,
  workspace,
  token = .auth_get_github_pat_find(),
  source_pin = FALSE
) {
  url <- paste0(.github_api_base(NULL), "/repos/", repo)
  get <- function(endpoint, file = FALSE, ref = NULL, optional = file) {
    headers <- c(
      Accept = if (file) {
        "application/vnd.github.raw+json"
      } else {
        "application/vnd.github+json"
      }
    )
    if (.is_string(token)) {
      headers["Authorization"] <- paste("Bearer", token)
    }
    query <- if (!is.null(ref)) paste0("?ref=", curl::curl_escape(ref))
    response <- .gh_get(paste0(url, endpoint, query), headers)
    if (optional && response$status == 404L) {
      return(NULL)
    }
    .gh_response_check(
      response,
      task = paste("read", endpoint, "from", repo)
    )
    if (file) {
      .gh_response_text(response)
    } else {
      .gh_response_json(response)
    }
  }
  if (is.null(branch)) {
    branch <- get("")$default_branch
  }
  commit <- get(paste0(
    "/commits/",
    utils::URLencode(branch, reserved = TRUE)
  ))$sha
  .assert_detect_single(commit, "^[a-f0-9]{40}$", TRUE)
  read <- function(path, optional = TRUE) {
    get(
      paste0("/contents/", path),
      file = TRUE,
      ref = commit,
      optional = optional
    )
  }
  list_builds <- function() {
    listing <- get("/contents/.projr/builds", ref = commit, optional = TRUE)
    if (length(listing) < 1000L) {
      files <- Filter(
        function(entry) is.list(entry) && identical(entry$type, "file"),
        listing
      )
      return(vapply(files, function(entry) entry$name, character(1)))
    }

    # The Contents API caps listings at 1,000 entries. Read the full tree for
    # this directory at the same commit before selecting the latest build.
    state <- get("/contents/.projr", ref = commit)
    builds <- Find(
      function(entry) {
        identical(entry$type, "dir") && identical(entry$name, "builds")
      },
      state
    )
    incomplete <- function() {
      stop(
        "Cannot list all GitHub build records. Supply an exact version.",
        call. = FALSE
      )
    }
    if (!.is_string(builds$sha) || !grepl("^[a-f0-9]{40}$", builds$sha)) {
      incomplete()
    }
    tree <- get(paste0("/git/trees/", builds$sha))
    if (!is.list(tree$tree) || isTRUE(tree$truncated)) {
      incomplete()
    }
    files <- Filter(
      function(entry) entry$mode %in% c("100644", "100755"),
      tree$tree
    )
    vapply(files, function(entry) entry$path, character(1))
  }
  requested <- if (source_pin) .version_v_rm(version)
  partial <- source_pin && !grepl("^v[0-9]+[.][0-9]+[.][0-9]+$", version)
  builds <- if (is.null(version) || partial) {
    .buildlog_sort_versions(list_builds())
  }
  # On a payload miss an exact pin may also need the latest release.
  # Reuse the prefix lookup and always inspect the same producer commit.
  history <- NULL
  build_versions <- function() {
    if (is.null(history)) {
      listed <- builds %||% .buildlog_sort_versions(list_builds())
      legacy <- unlist(lapply(
        .buildlog_legacy_paths,
        .buildlog_legacy_versions,
        read = read
      ))
      history <<- unique(c(listed, legacy))
    }
    history
  }
  read_record <- function(version, required = FALSE) {
    text <- if (
      !is.null(version) && grepl(.buildlog_version_pattern, version)
    ) {
      read(paste0(".projr/builds/", version, ".json"), optional = !required)
    }
    if (!is.null(text)) {
      return(.buildlog_for_consumer(.buildlog_parse_record(text, version)))
    }
    .get_legacy_build_record(read, version, missing = NULL)
  }
  record <- if (!partial) {
    if (is.null(version) && length(builds)) {
      read_record(builds[[1L]], required = TRUE)
    } else {
      read_record(version)
    }
  }
  version <- version %||% record$version
  if (is.null(version)) {
    value <- trimws(read("VERSION") %||% "")
    if (grepl("^v?[0-9]+([.][0-9]+)*$", value)) version <- .version_v_add(value)
  }
  metadata <- NULL
  fetch_snapshot <- NULL
  if (!is.null(version)) {
    # A missing response must never expose another producer's staged metadata.
    directory <- tempfile("producer-", tmpdir = workspace)
    store <- file.path(directory, "manifests")
    csv <- file.path(directory, "manifest.csv")
    fs::dir_create(store)
    # Only fetch the indexes and immutable snapshots for the requested build.
    # A release may contain an earlier matching payload without a new index row.
    prefix <- ".projr/manifests"
    marker <- read(paste0(prefix, "/FORMAT"))
    if (is.null(marker)) {
      prefix <- "_projr/manifests"
      marker <- read(paste0(prefix, "/FORMAT"))
    }
    if (!is.null(marker)) {
      writeBin(charToRaw(marker), file.path(store, "FORMAT"))
      if (is.null(label)) {
        listing <- get(paste0("/contents/", prefix), ref = commit)
        directories <- vapply(
          Filter(function(x) identical(x$type, "dir"), listing),
          function(x) x$name,
          character(1)
        )
        directories <- grep("^[a-z0-9_-]+$", directories, value = TRUE)
      } else {
        directories <- vapply(label, .path_encode_component, character(1))
      }
      fetch <- function(file) {
        value <- read(paste(prefix, file, sep = "/"))
        if (!is.null(value)) {
          target <- file.path(store, file)
          fs::dir_create(dirname(target))
          writeBin(charToRaw(value), target)
        }
      }
      for (dir in directories) {
        fetch(file.path(dir, "versions.csv"))
      }
      index <- .manifest_store_index(store, label)
      fetch_snapshot <- function(version, label = NULL) {
        keep <- index$version == version
        if (!is.null(label)) {
          keep <- keep & index$label %in% label
        }
        for (file in .remote_manifest_snapshots(index[keep, , drop = FALSE])) {
          if (!file.exists(file.path(store, file))) fetch(file)
        }
      }
    } else {
      legacy <- read("manifest.csv")
      if (!is.null(legacy)) writeBin(charToRaw(legacy), csv)
    }
    metadata <- list(type = "metadata", store = store, csv = csv)
  }
  # A project pin selects the producer's build before expanding destinations.
  # A completed build can reuse an earlier row for the requested directory.
  if (source_pin && is.null(record)) {
    available <- if (partial) build_versions()
    version <- .source_version_match(metadata, requested, repo, available)
    if (partial) record <- read_record(version, required = version %in% builds)
  }
  record <- record %||% list(version = version)
  if (!is.null(fetch_snapshot)) {
    fetch_snapshot(version)
  }
  config <- read("_projr.yml") %||%
    read(".projr/config/_projr.yml") %||%
    read(".projr/config/default.yml") %||%
    read("_projr/config/_projr.yml") %||%
    read("_projr/config/default.yml")
  yml <- if (is.null(config)) {
    record$yml
  } else {
    yaml::yaml.load(config, eval.expr = FALSE)
  }
  if (is.null(yml)) {
    stop(
      "No projr configuration in ",
      repo,
      " on ",
      branch,
      ". Supply tag to read a release directly.",
      call. = FALSE
    )
  }
  list(
    repo = repo,
    read = read,
    metadata = metadata,
    fetch_snapshot = fetch_snapshot,
    read_record = read_record,
    build_versions = build_versions,
    head = paste0("ref: refs/heads/", branch),
    yml = yml,
    record = record,
    version = version
  )
}
