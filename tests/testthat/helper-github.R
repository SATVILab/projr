# Live GitHub tests require an explicit opt-in before credential or network access.
.test_can_modify_github <- function() {
  identical(Sys.getenv("PROJR_TEST_LIVE_GITHUB"), "true")
}

.test_skip_if_cannot_modify_github <- function() {
  if (!.test_can_modify_github()) {
    testthat::skip(
      "Live GitHub tests disabled (PROJR_TEST_LIVE_GITHUB=true to opt in)"
    )
  }
  invisible(TRUE)
}

# Repository lifecycle tests need an explicitly managed fixture. Never create or
# delete a repository automatically, even when the live lane is enabled.
.test_github_repo_create <- function(...) {
  testthat::skip(
    "Automatic GitHub repository creation is disabled; use a managed fixture"
  )
}

# A response as `.gh_request()` returns it.
.test_github_response <- function(status, body = list()) {
  list(
    status = as.integer(status),
    headers = list("content-type" = "application/json"),
    body_raw = charToRaw(jsonlite::toJSON(body, auto_unbox = TRUE))
  )
}

# Answer `.gh_request()` with `handle(req)`, where `req` lists the call's
# arguments (method, url, headers, body_json, body_file, dest_file). Returns
# a function that passes a request on to the `.gh_request()` in place before.
.test_github_request <- function(handle, env = parent.frame()) {
  previous <- get(".gh_request", envir = asNamespace("projr"))
  testthat::local_mocked_bindings(
    .gh_request = function(
      method,
      url,
      headers = character(),
      body_json = NULL,
      body_file = NULL,
      dest_file = NULL,
      ...
    ) {
      handle(list(
        method = toupper(method),
        url = url,
        headers = headers,
        body_json = body_json,
        body_file = body_file,
        dest_file = dest_file,
        ...
      ))
    },
    .package = "projr",
    .env = env
  )
  invisible(function(req) do.call(previous, req))
}

# The decoded value of query parameter `name` in `url`, or NULL.
.test_url_query <- function(url, name) {
  query <- strsplit(sub("^[^?]*[?]?", "", url), "&", fixed = TRUE)[[1]]
  pattern <- paste0("^", name, "=")
  value <- grep(pattern, query, value = TRUE)
  if (length(value) == 0L) {
    return(NULL)
  }
  utils::URLdecode(sub(pattern, "", value[[1]]))
}

# Each fixture has its own releases and monotonically assigned asset IDs. Mock
# `.gh_request()` so unknown routes fail without opening a connection.
.test_local_github_releases <- function(
  tags,
  env = parent.frame(),
  repo = "fixture/project",
  checkout_repo = repo,
  tag_commit = NULL,
  persist = FALSE
) {
  api <- "https://fixture.invalid"
  # Fixtures reuse asset IDs, which GitHub never does: forget cached bundles.
  rm(list = ls(.gh_bundle_state), envir = .gh_bundle_state)
  # Each fake repository has its own namespace of immutable asset IDs.
  withr::local_envvar(
    c(R_USER_CACHE_DIR = withr::local_tempdir(.local_envir = env)),
    .local_envir = env
  )
  withr::local_envvar(
    c(GITHUB_API_URL = api, GITHUB_PAT = "fixture-token"),
    .local_envir = env
  )
  testthat::local_mocked_bindings(
    .gh_guess_repo = function(...) checkout_repo,
    .git_repo_is_worktree = function() FALSE,
    .package = "projr",
    .env = env
  )
  directory <- withr::local_tempdir(.local_envir = env)
  assets <- data.frame(
    id = integer(),
    name = character(),
    release = integer(),
    url = character(),
    size = numeric()
  )
  next_id <- 100L
  # Each failing upload of `fail$name` answers 503; `stored` keeps it anyway.
  fail <- list(name = NULL, times = 0L, stored = FALSE)
  repository <- paste0(api, "/repos/", repo)
  releases <- paste0(repository, "/releases")
  handle <- function(req) {
    url <- sub("[?].*$", "", req$url)
    if (!is.null(tag_commit)) {
      refs <- paste0(repository, "/git/ref/tags/")
      if (req$method == "GET" && startsWith(url, refs)) {
        sha <- tag_commit(utils::URLdecode(substring(url, nchar(refs) + 1L)))
        if (is.null(sha)) {
          return(.test_github_response(404))
        }
        return(.test_github_response(
          200,
          list(object = list(type = "commit", sha = sha))
        ))
      }
      if (req$method == "POST" && identical(url, releases)) {
        body <- req$body_json
        stopifnot(
          identical(body$name, body$tag_name),
          identical(body$target_commitish, tag_commit(body$tag_name)),
          !body$tag_name %in% tags
        )
        tags <<- c(tags, body$tag_name)
        return(.test_github_response(201))
      }
    }
    release_urls <- paste0(releases, "/", seq_along(tags), recycle0 = TRUE)
    upload_urls <- paste0(release_urls, "/assets", recycle0 = TRUE)
    if (req$method == "GET" && identical(url, repository)) {
      return(.test_github_response(200, list(full_name = repo)))
    }
    if (
      req$method == "GET" &&
        startsWith(url, paste0(api, "/repos/")) &&
        !startsWith(url, paste0(repository, "/"))
    ) {
      return(.test_github_response(404))
    }
    index <- match(url, paste0(releases, "/tags/", tags))
    if (req$method == "GET" && !is.na(index)) {
      owned <- which(assets$release == index)
      entries <- lapply(owned, function(i) {
        c(
          as.list(assets[i, c("id", "name", "url", "size")]),
          state = "uploaded"
        )
      })
      return(.test_github_response(
        200,
        list(
          id = index,
          assets = entries,
          upload_url = paste0(upload_urls[index], "{?name,label}")
        )
      ))
    }
    if (req$method == "GET" && startsWith(url, paste0(releases, "/tags/"))) {
      return(.test_github_response(404))
    }
    index <- match(url, upload_urls)
    if (req$method == "POST" && !is.na(index)) {
      bytes <- readBin(req$body_file, "raw", file.size(req$body_file) + 1)
      name <- .test_url_query(req$url, "name")
      failing <- identical(name, fail$name) && fail$times > 0L
      if (failing) {
        fail$times <<- fail$times - 1L
        if (!fail$stored) {
          return(.test_github_response(503))
        }
      }
      if (any(assets$release == index & assets$name == name)) {
        return(.test_github_response(422))
      }
      next_id <<- next_id + 1L
      item <- data.frame(
        id = next_id,
        name = name,
        release = index,
        url = paste0(releases, "/assets/", next_id),
        size = length(bytes)
      )
      assets <<- rbind(assets, item)
      writeBin(bytes, file.path(directory, next_id))
      if (failing) {
        return(.test_github_response(503))
      }
      return(.test_github_response(201, as.list(item[c("id", "name", "url")])))
    }
    index <- match(url, assets$url)
    if (!is.na(index)) {
      file <- file.path(directory, assets$id[index])
      if (req$method == "GET") {
        file.copy(file, req$dest_file, overwrite = TRUE)
        return(.test_github_response(200))
      }
      if (req$method == "DELETE") {
        assets <<- assets[-index, , drop = FALSE]
        file.remove(file)
        return(.test_github_response(204))
      }
    }
    index <- match(url, release_urls)
    if (req$method == "DELETE" && !is.na(index)) {
      tags[index] <<- NA_character_
      unlink(file.path(directory, assets$id[assets$release == index]))
      assets <<- assets[assets$release != index, , drop = FALSE]
      return(.test_github_response(204))
    }
    stop("Unexpected fixture request: ", req$method, " ", req$url)
  }
  if (persist) {
    fixture <- file.path(directory, "fixture.rds")
    request <- handle
    handle <- function(req) {
      if (file.exists(fixture)) {
        saved <- readRDS(fixture)
        assets <<- saved$assets
        next_id <<- saved$next_id
        tags <<- saved$tags
      }
      on.exit(saveRDS(
        list(assets = assets, next_id = next_id, tags = tags),
        fixture
      ))
      request(req)
    }
  }
  .test_github_request(handle, env = env)
  invisible(function(name, times = 1L, stored = FALSE) {
    fail <<- list(name = name, times = times, stored = stored)
  })
}
