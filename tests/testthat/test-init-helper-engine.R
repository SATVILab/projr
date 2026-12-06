# Tests for R/init-helper-engine.R

# .init_engine_quarto_project_index() tests
# ==========================================

test_that(".init_engine_quarto_project_index creates index.qmd", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(
    git = FALSE,
    set_env_var = TRUE,
    rm_engine = TRUE
  )

  usethis::with_project(
    path = dir_test,
    code = {
      result <- .init_engine_quarto_project_index()
      expect_true(result)
      expect_true(file.exists("index.qmd"))

      # Check content
      content <- readLines("index.qmd")
      expect_true(any(grepl("# Introduction", content)))
    },
    force = TRUE,
    quiet = TRUE
  )
})
