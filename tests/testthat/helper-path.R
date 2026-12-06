# Skip a test on Windows when its fixture paths, `needed` characters below the
# session temporary directory, would pass the 260-character limit that fs and
# Git enforce there (#1199, #1171).
.test_skip_if_long_windows_path <- function(needed = 200L) {
  if (.Platform$OS.type != "windows") {
    return(invisible(FALSE))
  }
  temp <- normalizePath(tempdir(), winslash = "/", mustWork = FALSE)
  skip_if(
    nchar(temp) + needed >= 260L,
    "Windows temporary directory too long for these fixture paths (#1171)"
  )
}
