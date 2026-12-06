# Split label archives on GitHub releases
# =======================================
#
# `split` (a send option, off by default) caps a label's archive by size or
# file count. The archive is then uploaded as `<name>-partNNofMM.zip`. A
# release listing groups a complete set of parts into one virtual asset named
# as the unsplit archive (`.gh_parts_group()`), whose download merges the
# parts, so readers need no settings.
#
# Settings: `max-size` (such as "1.9GB"), `max-files` and `mode` (`fixed`
# fills each part up to the limits; `even` balances the parts). Any other key
# names a directory label and takes `false` or its own settings.

.gh_split_setting_names <- c("max-size", "max-files", "mode")

.gh_split_part_pattern <- "^(.+)-part([0-9]+)of([0-9]+)\\.zip$"

.gh_split_check <- function(split, key, labels) {
  if (is.null(split) || isFALSE(split)) {
    return(invisible(TRUE))
  }
  if (!is.list(split) || is.null(names(split)) || any(!nzchar(names(split)))) {
    stop(key, " must be false or a YAML mapping.", call. = FALSE)
  }
  clash <- intersect(labels, .gh_split_setting_names)
  if (length(clash)) {
    stop(
      "Directory label ",
      clash[[1L]],
      " clashes with a split setting name. Rename the label.",
      call. = FALSE
    )
  }
  .assert_in(
    names(split),
    c(.gh_split_setting_names, labels),
    nm = paste0(key, " (settings or directory labels)")
  )
  .gh_split_check_settings(split[.gh_split_setting_names], key)
  for (label in setdiff(names(split), .gh_split_setting_names)) {
    value <- split[[label]]
    if (isFALSE(value)) {
      next
    }
    if (!is.list(value)) {
      stop(key, ".", label, " must be false or a mapping.", call. = FALSE)
    }
    .assert_in(
      names(value),
      .gh_split_setting_names,
      nm = paste0(key, ".", label)
    )
    .gh_split_check_settings(value, paste0(key, ".", label))
  }
  invisible(TRUE)
}

.gh_split_check_settings <- function(settings, key) {
  if (!is.null(settings[["max-size"]])) {
    .size_parse(settings[["max-size"]], paste0(key, ".max-size"))
  }
  .assert_count(
    settings[["max-files"]],
    minimum = 1L,
    nm = paste0(key, ".max-files")
  )
  .assert_in_single(
    settings[["mode"]],
    c("fixed", "even"),
    nm = paste0(key, ".mode")
  )
  invisible(TRUE)
}

# The settings for archive `fn` from the remote's `split`, or NULL.
.gh_split_for <- function(fn, split = getOption("projr.github.split")) {
  if (is.null(split) || isFALSE(split)) {
    return(NULL)
  }
  settings <- split[intersect(names(split), .gh_split_setting_names)]
  for (label in setdiff(names(split), .gh_split_setting_names)) {
    pattern <- paste0("^", label, "(-v[0-9][^/]*)?(-empty)?\\.zip$")
    if (grepl(pattern, fn)) {
      if (isFALSE(split[[label]])) {
        return(NULL)
      }
      settings <- utils::modifyList(settings, split[[label]])
      break
    }
  }
  if (is.null(settings[["max-size"]]) && is.null(settings[["max-files"]])) {
    return(NULL)
  }
  list(
    size = if (!is.null(settings[["max-size"]])) {
      .size_parse(settings[["max-size"]], "split.max-size")
    } else {
      Inf
    },
    files = settings[["max-files"]] %||% Inf,
    mode = settings[["mode"]] %||% "fixed"
  )
}

# Group files (relative to `dir`) into parts within the limits. Sizes are
# uncompressed, so each ZIP is no larger.
.gh_split_groups <- function(fn, dir, settings) {
  sizes <- file.size(file.path(dir, fn))
  if (any(sizes > settings$size)) {
    stop(
      "File ",
      fn[sizes > settings$size][[1L]],
      " is larger than split max-size.",
      call. = FALSE
    )
  }
  n <- max(
    1,
    ceiling(sum(sizes) / settings$size),
    ceiling(length(fn) / settings$files)
  )
  # `even` aims for equal parts; `fixed` fills each part to the limits.
  size_target <- if (settings$mode == "even") sum(sizes) / n else settings$size
  files_target <- if (settings$mode == "even") {
    ceiling(length(fn) / n)
  } else {
    settings$files
  }
  membership <- integer(length(fn))
  part <- 1L
  start <- 1L
  total <- 0
  for (i in seq_along(fn)) {
    full <- i - start >= files_target ||
      total + sizes[[i]] > settings$size ||
      (settings$mode == "even" && total >= size_target)
    if (i > start && full) {
      part <- part + 1L
      start <- i
      total <- 0
    }
    membership[[i]] <- part
    total <- total + sizes[[i]]
  }
  unname(split(as.character(fn), factor(membership, levels = seq_len(part))))
}

.gh_split_part_names <- function(name, n) {
  width <- max(2L, nchar(n))
  sprintf(
    "%s-part%0*dof%0*d.zip",
    sub("\\.zip$", "", name),
    width,
    seq_len(n),
    width,
    n
  )
}

# Show each complete set of parts as one asset named as the unsplit archive.
# An incomplete set stays as its parts, so the archive reads as missing.
.gh_parts_group <- function(assets) {
  if (!length(assets)) {
    return(assets)
  }
  names_all <- vapply(assets, `[[`, character(1L), "name")
  is_part <- grepl(.gh_split_part_pattern, names_all)
  if (!any(is_part)) {
    return(assets)
  }
  field <- function(i) {
    ifelse(is_part, sub(.gh_split_part_pattern, i, names_all), "0")
  }
  base <- field("\\1")
  index <- as.integer(field("\\2"))
  total <- as.integer(field("\\3"))
  out <- assets[!is_part]
  for (key in unique(paste(base, total)[is_part])) {
    members <- which(is_part & paste(base, total) == key)
    n <- total[members[[1L]]]
    if (!setequal(index[members], seq_len(n)) || length(members) != n) {
      out <- c(out, assets[members])
      next
    }
    parts <- unname(assets[members[order(index[members])]])
    out <- c(
      out,
      list(list(
        name = paste0(base[members[[1L]]], ".zip"),
        id = parts[[1L]]$id,
        size = sum(vapply(parts, function(x) as.numeric(x$size %||% 0), 0)),
        state = "uploaded",
        parts = parts
      ))
    )
  }
  if (!is.null(names(assets))) {
    names(out) <- vapply(out, `[[`, character(1L), "name")
  }
  attributes(out)[setdiff(names(attributes(assets)), "names")] <-
    attributes(assets)[setdiff(names(attributes(assets)), "names")]
  out
}

# Download a grouped archive's parts and merge them into `dest_dir/fn`.
.gh_parts_download <- function(repo, tag, asset, fn, dest_dir, api_url, token) {
  stage <- tempfile("projr-parts-")
  merged <- file.path(stage, "merged")
  fs::dir_create(merged)
  on.exit(unlink(stage, recursive = TRUE), add = TRUE)
  for (part in asset$parts) {
    zip <- .remote_file_get_all_github_httr(
      repo,
      tag,
      part$name,
      stage,
      api_url = api_url,
      token = token,
      asset = part
    )
    .unzip_remote(zip, merged)
  }
  fs::dir_create(dest_dir)
  target <- as.character(fs::path_abs(file.path(dest_dir, fn)))
  unlink(target)
  files <- list.files(merged, recursive = TRUE, all.files = TRUE)
  status <- with_dir(
    merged,
    utils::zip(target, paste0("./", files), flags = "-q")
  )
  if (status != 0L) {
    stop("Could not merge the parts of ", fn, ".", call. = FALSE)
  }
  invisible(target)
}

# Replace archive `name` with one part per group.
.gh_split_upload <- function(
  repo,
  tag,
  groups,
  dir,
  name,
  stage,
  api_url = NULL,
  token = NULL
) {
  scope <- .pub_github_scope(repo, tag, api_url, token)
  assets <- .remote_get_info_github_httr(repo, tag, api_url, token)
  existing <- Find(function(x) identical(x$name, name), assets)
  if (!is.null(existing)) {
    .pub_github_backup(scope, name)
    for (part in existing$parts %||% list(existing)) {
      .gh_release_asset_delete_id(repo, part$id, api_url, token)
    }
  }
  parts <- .gh_split_part_names(name, length(groups))
  for (i in seq_along(groups)) {
    archive <- .zip_file(groups[[i]], dir, parts[[i]], stage)
    .gh_release_asset_upload_httr(
      repo,
      tag,
      archive,
      asset_name = parts[[i]],
      overwrite = FALSE,
      api_url = api_url,
      token = token
    )
  }
  invisible(TRUE)
}

# Stop before an upload the host would refuse: a GitHub release asset must be
# under 2 GiB, and a Zenodo draft has a total quota (see `.zen_quota()`).
.gh_upload_size_check <- function(file_path, asset_name, tag) {
  size <- file.size(file_path)
  if (.zen_active()) {
    limit <- .zen_upload_limit(tag, asset_name)
    if (size > limit) {
      stop(
        asset_name,
        " is ",
        .zen_size(size),
        ", more than the ",
        .zen_size(max(limit, 0)),
        " left in Zenodo deposition ",
        sub("-", " ", tag),
        ". Free space in the draft, or, if Zenodo has raised the record's ",
        "quota, set PROJR_ZENODO_QUOTA.",
        call. = FALSE
      )
    }
    return(invisible(TRUE))
  }
  if (size <= 2^31 - 1) {
    return(invisible(TRUE))
  }
  stop(
    asset_name,
    " is ",
    format(structure(size, class = "object_size"), units = "auto"),
    ", over GitHub's 2 GiB limit for a release asset. Set the destination's ",
    "split max-size (such as 1.9GB) for its label.",
    call. = FALSE
  )
}
