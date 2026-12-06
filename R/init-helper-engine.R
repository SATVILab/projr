.init_engine_quarto_project_index <- function() {
  # index.Rmd
  c("# Introduction", "") |>
    writeLines(.path_get("index.qmd"))
  invisible(TRUE)
}
