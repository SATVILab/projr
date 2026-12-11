.source_direct_local <- function(source, ref) {
  labels <- .source_from(source)
  resolved <- .source_archive_resolve(source, ref, tempdir(), labels)
  store <- resolved$sources[[1L]]
  version <- resolved$version
  verify <- identical(source[["inspect"]], "file")
  hashing <- if (verify) .yml_settings_hashing()

  dirs <- vapply(
    labels,
    function(label) {
      label_version <- .source_label_version(store, label, version)
      snap <- if (!is.null(label_version)) {
        .restore_build_snapshot(store$store, store$csv, label, label_version)
      }
      if (is.null(snap$files)) {
        stop(
          "build.source: ",
          ref,
          " has no complete snapshot for ",
          label,
          " in build ",
          version,
          ".",
          call. = FALSE
        )
      }
      check <- .check_local_payload(
        store,
        resolved$producer,
        label,
        label_version,
        snap,
        hashing = hashing,
        verify = verify
      )
      if (is.null(check$path)) {
        stop(
          "Cannot read direct input ",
          label,
          " from ",
          ref,
          " at ",
          version,
          ": ",
          check$detail %||% "No matching payload directory.",
          call. = FALSE
        )
      }
      check$path
    },
    character(1L),
    USE.NAMES = FALSE
  )
  .pub_check_source_generations(resolved$sources)
  list(
    dirs = stats::setNames(dirs, source[["content"]]),
    version = version,
    archive = store
  )
}
