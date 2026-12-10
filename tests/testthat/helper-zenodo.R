# A fake Zenodo deposit API behind `.gh_request()`. `published` is the concept
# ID of a published record; `newversion` creates its draft. Returns the
# environment holding the drafts' files.
.test_local_zenodo <- function(env = parent.frame(), concept = "100") {
  api <- "https://zenodo.fixture.invalid/api"
  withr::local_envvar(
    c(PROJR_ZENODO_API = api, ZENODO_TOKEN = "zenodo-fixture"),
    .local_envir = env
  )
  rm(list = ls(.zen_state), envir = .zen_state)
  rm(list = ls(.gh_bundle_state), envir = .gh_bundle_state)
  state <- new.env()
  state$files <- list() # by deposition id: named list of raw content
  state$downloads <- character()
  state$versions <- 0L
  state$draft <- NULL
  state$quota <- NULL # bucket quota in bytes, if any
  state$record <- "101"
  state$files[["101"]] <- list()
  md5 <- function(bytes) {
    paste0("md5:", digest::digest(bytes, algo = "md5", serialize = FALSE))
  }
  deposition <- function(id) {
    submitted <- !identical(id, state$draft)
    list(
      id = as.integer(id),
      submitted = submitted,
      conceptrecid = concept,
      links = c(
        # As on Zenodo, a record's latest_draft names the record itself.
        list(latest_draft = paste0(api, "/deposit/depositions/", id)),
        if (!submitted) list(bucket = paste0(api, "/files/b", id))
      ),
      files = lapply(names(state$files[[id]]), function(key) {
        list(
          id = key,
          key = key,
          size = length(state$files[[id]][[key]]),
          checksum = md5(state$files[[id]][[key]]),
          links = list(self = paste0(api, "/records/", id, "/files/", key))
        )
      })
    )
  }
  file_json <- function(id, key) {
    state$versions <- state$versions + 1L
    list(
      key = key,
      version_id = paste0("v", state$versions),
      size = length(state$files[[id]][[key]]),
      checksum = md5(state$files[[id]][[key]]),
      links = list(self = paste0(api, "/files/b", id, "/", key))
    )
  }
  ids <- list()
  handle <- function(req) {
    url <- sub("[?].*$", "", req$url)
    path <- sub(paste0("^", api, "/"), "", url)
    if (path == paste0("records/", concept, "/versions/latest")) {
      return(.test_github_response(200, list(id = as.integer(state$record))))
    }
    if (grepl("^records/[0-9]+$", path)) {
      id <- sub(".*/", "", path)
      if (is.null(state$files[[id]])) {
        return(.test_github_response(404))
      }
      record <- deposition(id)
      record$links <- list()
      return(.test_github_response(200, record))
    }
    if (grepl("^records/[0-9]+/files/", path)) {
      id <- sub("^records/([0-9]+)/.*$", "\\1", path)
      key <- utils::URLdecode(sub("^records/[0-9]+/files/", "", path))
      writeBin(state$files[[id]][[key]], req$dest_file)
      return(.test_github_response(200))
    }
    if (path == "deposit/depositions") {
      found <- if (!is.null(state$draft)) list(deposition(state$draft))
      return(.test_github_response(200, found %||% list()))
    }
    if (grepl("^deposit/depositions/[0-9]+$", path)) {
      id <- sub(".*/", "", path)
      if (is.null(state$files[[id]])) {
        return(.test_github_response(404))
      }
      return(.test_github_response(200, deposition(id)))
    }
    if (grepl("/actions/newversion$", path)) {
      # As on Zenodo, a concept has at most one open draft.
      if (!is.null(state$draft)) {
        return(.test_github_response(400))
      }
      state$draft <- as.character(max(as.integer(names(state$files))) + 1L)
      state$files[[state$draft]] <- state$files[[state$record]]
      return(.test_github_response(201, deposition(state$draft)))
    }
    if (grepl("^files/b[0-9]+$", path)) {
      id <- sub("^files/b", "", path)
      contents <- lapply(names(state$files[[id]]), function(key) {
        ids[[paste(id, key)]] %||% file_json(id, key)
      })
      used <- sum(lengths(state$files[[id]]))
      quota <- if (!is.null(state$quota)) {
        list(quota_size = state$quota, size = used)
      }
      return(.test_github_response(200, c(list(contents = contents), quota)))
    }
    if (grepl("^files/b[0-9]+/", path)) {
      id <- sub("^files/b([0-9]+)/.*$", "\\1", path)
      key <- utils::URLdecode(sub("^files/b[0-9]+/", "", path))
      if (req$method == "PUT") {
        state$files[[id]][[key]] <- readBin(
          req$body_file,
          "raw",
          file.size(req$body_file) + 1
        )
        ids[[paste(id, key)]] <<- file_json(id, key)
        return(.test_github_response(201, ids[[paste(id, key)]]))
      }
      if (req$method == "DELETE") {
        state$files[[id]][[key]] <- NULL
        ids[[paste(id, key)]] <<- NULL
        return(.test_github_response(204))
      }
      if (req$method == "GET") {
        state$downloads <- c(state$downloads, req$dest_file)
        writeBin(state$files[[id]][[key]], req$dest_file)
        return(.test_github_response(200))
      }
    }
    stop("Unexpected Zenodo fixture request: ", req$method, " ", req$url)
  }
  .test_github_request(handle, env = env)
  state
}
