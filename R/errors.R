# Classed errors
# ==============
#
# Every error projr raises has class `projr_error`, so calling code can catch
# projr's errors by kind instead of matching message text:
#
#   tryCatch(projr_build_patch(), projr_build_locked = function(e) ...)
#
# Subclasses mark families callers may want to handle separately:
#
# - `projr_build_locked`: another build holds `.projr/build.lock`.
# - `projr_config_error`: `_projr.yml` (or a profile file) is invalid.
# - `projr_invalid_input`: an argument or value failed a check.
# - `projr_publication_history`, `projr_publication_conflict`,
#   `projr_publication_failed`: publishing to a destination.
# - `projr_source_conflict`: local edits block a fetch.
#
# This masks base `stop()` inside the package only. A message is raised as a
# `projr_error` with the same text and call; an existing condition is
# re-raised with `projr_error` added to its class. `class` adds subclasses.
stop <- function(..., call. = TRUE, domain = NULL, class = NULL) {
  args <- list(...)
  if (length(args) == 1L && inherits(args[[1L]], "condition")) {
    condition <- args[[1L]]
    if (inherits(condition, "error")) {
      class(condition) <- unique(c(
        class,
        setdiff(class(condition), c("error", "condition")),
        "projr_error",
        "error",
        "condition"
      ))
    }
    base::stop(condition)
  }
  message <- .makeMessage(..., domain = domain)
  call <- if (isTRUE(call.)) sys.call(-1L)
  base::stop(errorCondition(
    message,
    class = unique(c(class, "projr_error")),
    call = call
  ))
}

# Add a subclass to any projr error raised while evaluating `expr`.
.with_error_class <- function(expr, class) {
  withCallingHandlers(
    expr,
    error = function(e) {
      if (!inherits(e, class)) {
        stop(e, class = class)
      }
    }
  )
}
