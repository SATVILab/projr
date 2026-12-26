# Split label archives on GitHub releases
# =======================================
#
# `split` (a send option, off by default) caps a label's archive by size or
# file count. Whole files use ZIP parts and larger files use binary parts. A
# release listing groups a complete set of parts into one virtual asset named
# as the unsplit archive (`.gh_parts_group()`), whose download merges the
# parts, so readers need no settings.
#
# Settings: `max-size` (such as "1.9GB"), `max-files` and `mode` (`fixed`
# fills each part up to the limits; `even` balances the parts). Any other key
# names a directory label and takes `false` or its own settings.

.gh_split_setting_names <- c("max-size", "max-files", "mode")

.gh_split_part_pattern <- "^(.+)-part([0-9]+)of([0-9]+)(\\.zip|\\.bin|(-[a-f0-9]{64})?\\.path)$"

# Readers group numbered parts even when the current send disables splitting.
.gh_split_check_name <- function(name, prefix = .gh_prefix()) {
  if (!is.null(prefix)) {
    name <- paste(prefix, name, sep = "-")
  }
  if (grepl(.gh_split_part_pattern, name)) {
    stop(
      "Archive name ",
      name,
      " is reserved for split release parts. Rename the label.",
      call. = FALSE
    )
  }
}

# Older builds could publish a standalone ZIP under a numbered part name.
# Never reuse it as an interrupted upload or delete it as part of a group.
.gh_split_check_archives <- function(entries, published, assets, version) {
  prior <- grep(.gh_split_part_pattern, published, value = TRUE)
  if (length(prior)) {
    prior <- intersect(prior, names(.pub_github_physical(assets)))
  }
  bases <- sub(.gh_split_part_pattern, "\\1.zip", prior)
  for (entry in entries) {
    target <- entry$target
    for (label in entry$labels) {
      name <- .remote_get_path_rel_github(
        target[["path"]],
        target[["path-append-label"]],
        label,
        target$structure,
        version,
        FALSE
      )
      .gh_split_check_name(name, target$prefix)
      conflict <- prior[bases %in% c(name, sub("[.]zip$", "-empty.zip", name))]
      if (length(conflict)) {
        stop(
          "A previously published archive occupies a split part name: ",
          conflict[[1L]],
          call. = FALSE
        )
      }
    }
  }
}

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
    if (.size_parse(settings[["max-size"]], paste0(key, ".max-size")) < 1) {
      stop(key, ".max-size must be at least one byte.", call. = FALSE)
    }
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
.gh_split_for <- function(
  fn = NULL,
  split = getOption("projr.github.split"),
  label = NULL
) {
  if (is.null(split) || isFALSE(split)) {
    return(NULL)
  }
  settings <- split[intersect(names(split), .gh_split_setting_names)]
  if (is.null(label)) {
    # Only infer a label for filename-only calls. A label may itself end in -v2.
    labels <- setdiff(names(split), .gh_split_setting_names)
    label <- Find(
      function(candidate) {
        grepl(paste0("^", candidate, "(-v[0-9][^/]*)?(-empty)?\\.zip$"), fn)
      },
      labels[order(nchar(labels), decreasing = TRUE)]
    )
  }
  if (!is.null(label) && !is.null(split[[label]])) {
    if (isFALSE(split[[label]])) {
      return(NULL)
    }
    settings <- utils::modifyList(settings, split[[label]])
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

.gh_split_source <- function(dir, paths) {
  files <- .path_join_remote(dir, paths)
  if (
    any(grepl("[[:cntrl:]]", paths)) ||
      !all(fs::is_file(files, follow = FALSE)) ||
      !all(.path_within(fs::path_real(files), fs::path_real(dir)))
  ) {
    stop(
      "Split files must be ordinary files within the selected directory.",
      call. = FALSE
    )
  }
  files
}

# Info-ZIP -X stores two copies of each filename, 76 bytes per member
# and a 22-byte end record. Check the final ZIP size too, before upload.
.gh_split_plan <- function(
  fn,
  dir,
  settings,
  sizes = file.size(.gh_split_source(dir, fn))
) {
  limit <- floor(settings$size)
  if (is.finite(limit) && !.zen_active()) {
    limit <- min(limit, 2^31 - 1)
  }
  if (limit < 1) {
    stop("split.max-size must be at least one byte.", call. = FALSE)
  }
  weights <- sizes
  path_bytes <- nchar(enc2utf8(fn), "bytes")
  if (is.finite(limit)) {
    weights <- sizes + 76 + 2 * path_bytes
    settings$size <- max(1, min(limit, 2^32 - 1) - 22)
  }
  # R cannot reliably open a ZIP member by name at 256 bytes, including
  # during selective restore. Keep these paths in the binary format.
  large <- weights > settings$size | path_bytes >= 256
  chunk <- if (is.finite(limit)) limit else 2^31 - 1
  groups <- if (all(large)) {
    list()
  } else {
    .gh_split_groups(fn[!large], dir, settings, weights[!large])
  }
  paths <- enc2utf8(fn[large])
  path_parts <- ceiling(path_bytes[large] / chunk)
  ends <- length(groups) + cumsum(ceiling(sizes[large] / chunk) + path_parts)
  count <- if (length(ends)) ends[[length(ends)]] else length(groups)
  if (count > .Machine$integer.max) {
    stop("Too many parts. Increase split.max-size.", call. = FALSE)
  }
  list(
    groups = groups,
    ends = ends,
    path_parts = path_parts,
    paths = paths,
    sizes = sizes[large],
    chunk = chunk,
    limit = limit,
    count = count,
    mode = settings$mode
  )
}

.gh_split_groups <- function(
  fn,
  dir,
  settings,
  sizes = file.size(file.path(dir, fn))
) {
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

.gh_split_part_names <- function(
  name,
  n,
  index = seq_len(n),
  extension = ".zip"
) {
  width <- max(2L, nchar(as.integer(n)))
  sprintf(
    "%s-part%0*dof%0*d%s",
    sub("\\.zip$", "", name),
    width,
    index,
    width,
    n,
    extension
  )
}

# Downloads use the asset name as a filename. Numbering has fixed width
# within a set, and the final part carries the longest suffix.
.gh_split_check_length <- function(name, plan) {
  extension <- if (length(plan$paths)) {
    paste0("-", strrep("0", 64), ".path")
  } else {
    ".zip"
  }
  last <- .gh_split_part_names(name, plan$count, plan$count, extension)
  if (nchar(enc2utf8(.gh_asset_name(last)), "bytes") > 255L) {
    stop(
      "Split part name exceeds 255 bytes for ",
      name,
      ". Shorten the label, path or prefix.",
      call. = FALSE
    )
  }
}

# ZIP parts come first. Each following file ends in a checksummed path,
# even when its data is empty or its path spans several parts.
.gh_parts_complete <- function(extensions) {
  previous <- ".zip"
  for (extension in extensions) {
    if (extension == ".zip" && previous != ".zip") {
      return(FALSE)
    }
    if (extension == ".bin" && previous == ".path") {
      return(FALSE)
    }
    previous <- extension
  }
  # The part pattern allows only ZIP, data, path or checksummed path.
  !previous %in% c(".bin", ".path")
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
  index <- as.numeric(field("\\2"))
  total <- as.numeric(field("\\3"))
  extension <- field("\\4")
  out <- assets[!is_part]
  for (key in unique(paste(base, total)[is_part])) {
    members <- which(is_part & paste(base, total) == key)
    n <- total[members[[1L]]]
    if (
      is.na(n) || length(members) != n || !setequal(index[members], seq_len(n))
    ) {
      out <- c(out, assets[members])
      next
    }
    ordered <- members[order(index[members])]
    name <- paste0(base[ordered[[1L]]], ".zip")
    expected <- .gh_split_part_names(name, n, extension = extension[ordered])
    if (
      !all(names_all[ordered] == expected) ||
        !.gh_parts_complete(extension[ordered])
    ) {
      out <- c(out, assets[members])
      next
    }
    parts <- unname(assets[ordered])
    out <- c(
      out,
      list(list(
        name = name,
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

# Bind the exact UTF-8 path to the file checksum, including for empty files.
.gh_split_checksum <- function(hash, path) {
  digest::digest(c(charToRaw(hash), path), algo = "sha256", serialize = FALSE)
}

# Each large file ends with its UTF-8 path and checksum. Even a path can
# span parts under a tiny byte limit.
.gh_parts_download <- function(repo, tag, asset, fn, dest_dir, api_url, token) {
  fs::dir_create(dest_dir)
  stage <- tempfile("projr-parts-", tmpdir = dest_dir)
  merged <- file.path(stage, "merged")
  fs::dir_create(merged, mode = "0700")
  complete <- FALSE
  on.exit(if (!complete) unlink(stage, recursive = TRUE, expand = FALSE))
  limit <- .size_limit()
  total <- 0
  data <- file.path(stage, "data")
  path <- raw()
  for (part in asset$parts) {
    file <- .remote_file_get_all_github_httr(
      repo,
      tag,
      part$name,
      stage,
      api_url = api_url,
      token = token,
      asset = part
    )
    if (endsWith(part$name, ".path")) {
      if (!file.size(file) || length(path) + file.size(file) > 65535) {
        stop("Invalid split file path length.", call. = FALSE)
      }
      path <- c(path, readBin(file, "raw", file.size(file)))
      if (grepl("-[a-f0-9]{64}[.]path$", part$name)) {
        relative <- rawToChar(path)
        Encoding(relative) <- "UTF-8"
        target <- .path_join_remote(merged, relative)
        .path_assert_length(target)
        if (file.exists(target)) {
          stop("Duplicate split file: ", relative, call. = FALSE)
        }
        if (!file.exists(data)) {
          writeBin(raw(), data)
        }
        hash <- .gh_split_checksum(
          .hash_file_batch(data, "cpp", "sha256"),
          path
        )
        if (!endsWith(part$name, paste0("-", hash, ".path"))) {
          stop(
            "Split file checksum mismatch for ",
            relative,
            ".",
            call. = FALSE
          )
        }
        fs::dir_create(dirname(target))
        fs::file_move(data, target)
        path <- raw()
      }
    } else {
      zip <- endsWith(part$name, ".zip")
      if (length(path) || (zip && file.exists(data))) {
        stop("Incomplete split file in ", fn, ".", call. = FALSE)
      }
      if (zip) {
        entries <- utils::unzip(file, list = TRUE)
        total <- total + sum(as.numeric(entries$Length))
      } else {
        total <- total + file.size(file)
      }
      if (total > limit) {
        stop(.size_limit_message(fn), call. = FALSE)
      }
      if (zip) {
        if (any(file.exists(.path_join_remote(merged, entries$Name)))) {
          stop("Duplicate split file in ", fn, ".", call. = FALSE)
        }
        .unzip_remote(file, merged)
      } else if (!file.append(data, file)) {
        stop("Could not join split file in ", fn, ".", call. = FALSE)
      }
    }
    unlink(file, expand = FALSE)
  }
  if (length(path) || file.exists(data)) {
    stop("Incomplete split file in ", fn, ".", call. = FALSE)
  }
  # Keep staged files separate: R's internal unzip can truncate a member >= 4 GiB.
  complete <- TRUE
  invisible(merged)
}

# Pin every file before the first upload. A merged archive may also contain
# retained remote files that are outside this build's selection.
.gh_split_prepare <- function(dir, plan, selected, label, stage) {
  paths <- c(unlist(plan$groups, use.names = FALSE), plan$paths)
  algorithms <- rep("sha256", length(paths))
  if (!is.null(label)) {
    rows <- .dsl_get_manifest_source(label)
    expected <- rows$hash[match(selected, rows$fn)]
    index <- match(selected, paths)
    if (anyNA(index) || !all(.hash_is_valid(expected))) {
      stop("Missing split file manifest entry for ", label, call. = FALSE)
    }
    # Legacy unprefixed hashes are MD5. Retained remote files need SHA-256 only.
    algorithms[index] <- ifelse(
      nchar(expected) == 32L,
      "md5",
      sub(":.*", "", expected)
    )
  }
  plan$checks <- stats::setNames(
    vapply(plan$paths, function(path) tempfile(tmpdir = stage), ""),
    plan$paths
  )
  plan$limits <- stats::setNames(
    rep(plan$chunk, length(plan$paths)),
    plan$paths
  )
  if (plan$mode == "even") {
    even <- plan$sizes > plan$chunk
    sizes <- plan$sizes[even]
    plan$limits[even] <- ceiling(sizes / ceiling(sizes / plan$chunk))
  }
  # A second read for the manifest could validate different bytes from
  # those pinned for the ZIP members and the cumulative part checkpoints.
  actual <- split_hash_cpp(
    path.expand(.gh_split_source(dir, paths)),
    algorithms,
    plan$checks,
    as.double(plan$sizes),
    as.double(plan$limits)
  )
  if (
    !is.null(label) && any(actual$manifest[index] != sub("^.*:", "", expected))
  ) {
    stop(
      "Split files changed after recording the manifest for ",
      label,
      call. = FALSE
    )
  }
  plan$hashes <- stats::setNames(actual$hashes, paths)
  plan
}

.gh_split_finish <- function(state) {
  paste(format(sha256_stream_cpp(state, raw(), TRUE)), collapse = "")
}

# Info-ZIP records local times. Use the same zone on retry so unchanged
# files reproduce the exact bytes of a previously uploaded part.
.gh_split_zip <- function(paths, dir, name, stage, limit) {
  previous <- .set_envvar(c(TZ = "UTC"))
  on.exit(.set_envvar(previous))
  archive <- .zip_file(paths, dir, name, stage)
  if (length(archive) && file.size(archive) > limit) {
    # Deflate can expand incompressible data. Start fresh so Info-ZIP
    # cannot reuse compressed entries from the first attempt.
    fs::file_delete(archive)
    archive <- .zip_file(paths, dir, name, stage, compress = FALSE)
  }
  archive
}

# Check the actual ZIP contents without staging a second copy of the group.
.gh_split_check_zip <- function(archive, paths, hashes) {
  entries <- utils::unzip(archive, list = TRUE)
  if (anyDuplicated(entries$Name) || !setequal(entries$Name, paths)) {
    stop("Changed split ZIP file list.", call. = FALSE)
  }
  for (i in seq_along(entries$Name)) {
    path <- entries$Name[[i]]
    actual <- .gh_split_zip_hash(archive, path, entries$Length[[i]])
    if (!identical(actual, hashes[[path]])) {
      stop("Changed split file: ", path, call. = FALSE)
    }
  }
}

.gh_split_zip_hash <- function(archive, path, size) {
  # unz() treats the last colon as the archive/member separator.
  if (grepl(":", path, fixed = TRUE)) {
    stage <- .dir_create_tmp_random()
    on.exit(unlink(stage, recursive = TRUE, expand = FALSE))
    utils::unzip(archive, files = path, exdir = stage)
    return(.hash_file_batch(.gh_split_source(stage, path), "cpp", "sha256"))
  }
  input <- unz(archive, path, "rb")
  on.exit(close(input))
  .gh_split_finish(.gh_split_read(input, NULL, size, raw()))
}

.gh_split_read <- function(input, output, size, state) {
  if (!is.null(output)) {
    dest <- file(output, "wb")
    on.exit(close(dest))
  }
  while (size > 0) {
    bytes <- readBin(input, "raw", min(size, 1024^2))
    if (!length(bytes)) {
      stop("Short read while splitting a file.", call. = FALSE)
    }
    state <- sha256_stream_cpp(state, bytes, FALSE)
    if (!is.null(output)) {
      writeBin(bytes, dest)
    }
    size <- size - length(bytes)
  }
  state
}

.gh_split_file <- function(dir, path, size, plan, stage, upload) {
  source <- .gh_split_source(dir, path)
  if (file.size(source) != size) {
    stop("Invalid or changed split file: ", path, call. = FALSE)
  }
  bytes <- charToRaw(path)
  # Keep only a 32-byte cumulative checksum per part on disk. Check it
  # before sending any bytes that could otherwise block a later retry.
  checks <- file(plan$checks[[path]], "rb")
  on.exit(close(checks))
  state <- raw()
  input <- file(source, "rb")
  on.exit(close(input), add = TRUE)
  output <- tempfile(tmpdir = stage)
  limit <- plan$limits[[path]]
  while (size > 0) {
    n <- min(size, limit)
    state <- .gh_split_read(input, output, n, state)
    checkpoint <- sha256_stream_cpp(state, raw(), TRUE)
    if (!identical(checkpoint, readBin(checks, "raw", 32L))) {
      stop("Changed split file: ", path, call. = FALSE)
    }
    if (file.size(output) != n) {
      stop("Short write splitting ", path, call. = FALSE)
    }
    upload(output, ".bin")
    size <- size - n
  }
  if (length(readBin(input, "raw", 1))) {
    stop("Changed split file: ", path, call. = FALSE)
  }
  hash <- .gh_split_checksum(plan$hashes[[path]], bytes)
  while (length(bytes)) {
    index <- seq_len(min(length(bytes), plan$chunk))
    writeBin(bytes[index], output)
    bytes <- bytes[-index]
    upload(output, if (length(bytes)) ".path" else paste0("-", hash, ".path"))
  }
}

# Readers identify a part by archive, count and index, regardless of its
# extension. Check occupied positions before removing or uploading anything.
.gh_split_prefix <- function(assets, name, count) {
  filenames <- vapply(assets, `[[`, "", "name")
  if (sum(filenames == name) > 1L) {
    stop("Multiple release archives named ", name, ".", call. = FALSE)
  }
  pattern <- .gh_split_part_pattern
  members <- which(
    sub(pattern, "\\1.zip", filenames) == name & grepl(pattern, filenames)
  )
  members <- members[which(
    as.numeric(sub(pattern, "\\3", filenames[members])) == count
  )]
  previous <- assets[members]
  indices <- as.numeric(sub(pattern, "\\2", filenames[members]))
  # Sequential uploads can only leave a prefix. Filling a gap could make
  # unchecked later parts appear to form a complete archive.
  if (
    anyDuplicated(indices) ||
      length(indices) > count ||
      !setequal(indices, seq_along(indices))
  ) {
    stop("Conflicting release parts for ", name, call. = FALSE)
  }
  names(previous) <- as.character(as.integer(indices))
  previous
}

.gh_split_previous <- function(assets, name, plan) {
  previous <- .gh_split_prefix(assets, name, plan$count)
  indices <- as.integer(names(previous))
  for (i in seq_along(indices)) {
    index <- indices[[i]]
    extension <- ".zip"
    if (index > length(plan$groups)) {
      file <- findInterval(index - 1, plan$ends) + 1L
      remaining <- plan$ends[[file]] - index
      extension <- if (remaining >= plan$path_parts[[file]]) {
        ".bin"
      } else if (remaining > 0) {
        ".path"
      } else {
        path <- plan$paths[[file]]
        hash <- plan$hashes[[path]]
        paste0("-", .gh_split_checksum(hash, charToRaw(path)), ".path")
      }
    }
    expected <- .gh_split_part_names(name, plan$count, index, extension)
    if (!identical(previous[[i]]$name, expected)) {
      stop("Conflicting release part: ", previous[[i]]$name, call. = FALSE)
    }
  }
  previous
}

.gh_split_upload <- function(
  repo,
  tag,
  plan,
  dir,
  name,
  stage,
  api_url = NULL,
  token = NULL
) {
  .assert_directory_labels(name)
  scope <- .pub_github_scope(repo, tag, api_url, token)
  assets <- .remote_get_info_github_httr(repo, tag, api_url, token)
  occupied <- .gh_split_previous(assets, name, plan)
  existing <- Find(function(x) identical(x$name, name), assets)
  if (!is.null(existing)) {
    .pub_github_backup(scope, name)
    for (part in existing$parts %||% list(existing)) {
      .gh_release_asset_delete_id(repo, part$id, api_url, token)
    }
  }
  index <- 0L
  upload <- function(archive, extension) {
    index <<- index + 1L
    if (file.size(archive) > plan$limit) {
      stop("Archive exceeds split.max-size.", call. = FALSE)
    }
    part <- .gh_split_part_names(name, plan$count, index, extension)
    # An interrupted archive publication may have left an ungrouped part.
    # Only reuse the observed ID after proving its bytes match this attempt.
    previous <- occupied[[as.character(index)]]
    if (!is.null(previous)) {
      if (!identical(previous$name, part)) {
        stop("Conflicting release part: ", previous$name, call. = FALSE)
      }
      matched <- .gh_release_asset_uploaded(
        repo,
        tag,
        part,
        archive,
        FALSE,
        api_url,
        token
      )
      if (!is.list(matched) || !identical(matched$id, previous$id)) {
        stop("Conflicting release part: ", part, call. = FALSE)
      }
      unlink(archive, expand = FALSE)
      return(invisible(TRUE))
    }
    .gh_release_asset_upload_httr(
      repo,
      tag,
      archive,
      asset_name = part,
      overwrite = FALSE,
      api_url = api_url,
      token = token
    )
    unlink(archive, expand = FALSE)
  }
  for (i in seq_along(plan$groups)) {
    part <- .gh_split_part_names(name, plan$count, i)
    group <- plan$groups[[i]]
    archive <- .gh_split_zip(group, dir, part, stage, plan$limit)
    .gh_split_check_zip(archive, group, plan$hashes)
    upload(archive, ".zip")
  }
  for (i in seq_along(plan$paths)) {
    .gh_split_file(dir, plan$paths[[i]], plan$sizes[[i]], plan, stage, upload)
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
