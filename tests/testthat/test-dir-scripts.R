test_that("scripts* directories default to git-tracked and rbuild-ignored across profiles", {
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(rm_engine = TRUE)

  usethis::with_project(
    dir_test,
    {
      dir.create("analysis/scripts", recursive = TRUE, showWarnings = FALSE)
      dir.create("eda", recursive = TRUE, showWarnings = FALSE)
      dir.create("scratch-inactive", recursive = TRUE, showWarnings = FALSE)
      dir.create("private-scripts", recursive = TRUE, showWarnings = FALSE)
      writeLines(
        c("---", "title: Explore", "---", "", "Hi"),
        "analysis/scripts/explore.qmd"
      )
      writeLines("\\documentclass{article}", "analysis/scripts/standalone.tex")
      writeLines(c("---", "title: EDA", "---", "", "Hi"), "eda/notes.Rmd")
      writeLines(
        c("---", "title: Skip", "---", "", "Hi"),
        "scratch-inactive/skip.qmd"
      )
      writeLines(
        c("---", "title: Private", "---", "", "Hi"),
        "private-scripts/priv.qmd"
      )

      yaml::write_yaml(
        list(
          directories = list(
            "raw-data" = list(path = "_raw_data"),
            cache = list(path = "_tmp"),
            output = list(path = "_output"),
            docs = list(path = "docs"),
            scripts = list(path = "analysis/scripts"),
            "scripts-private" = list(
              path = "private-scripts",
              "ignore-git" = TRUE
            )
          )
        ),
        "_projr.yml"
      )
      yaml::write_yaml(
        list(
          directories = list(
            "scripts-eda" = list(path = "eda"),
            "scripts-temp" = list(
              path = "scratch-inactive",
              "ignore-even-if-inactive" = FALSE
            )
          )
        ),
        "_projr-extra.yml"
      )

      expect_identical(
        projr_path_get_dir("scripts", create = FALSE, safe = TRUE),
        "analysis/scripts"
      )
      expect_identical(
        projr_path_get("scripts", "01.R", create = FALSE, safe = TRUE),
        "analysis/scripts/01.R"
      )
      expect_identical(
        .yml_dir_label_class_get(c("scripts", "scripts-eda")),
        c(scripts = "scripts", "scripts-eda" = "scripts")
      )

      projr_ignore_auto()

      gitignore <- readLines(".gitignore")
      rbuildignore <- readLines(".Rbuildignore")

      # Tracked in Git by default, except when ignore-git: true is explicit.
      expect_false("/analysis/scripts/**" %in% gitignore)
      expect_false("/eda/**" %in% gitignore)
      expect_true("/private-scripts/**" %in% gitignore)

      # Ignored in .Rbuildignore, respecting ignore-even-if-inactive.
      expect_true("^analysis/scripts(/|$)" %in% rbuildignore)
      expect_true("^eda(/|$)" %in% rbuildignore)
      expect_true("^private-scripts(/|$)" %in% rbuildignore)
      expect_false("^scratch-inactive(/|$)" %in% rbuildignore)

      # Unrun documents inside scripts* get their outputs/intermediates ignored in Git,
      # while standalone .tex files are not ignored.
      expect_true("/analysis/scripts/explore.html" %in% gitignore)
      expect_true("/analysis/scripts/explore.tex" %in% gitignore)
      expect_true("/analysis/scripts/explore_files/" %in% gitignore)
      expect_false("/analysis/scripts/explore.qmd" %in% gitignore)
      expect_false("/analysis/scripts/standalone.tex" %in% gitignore)

      expect_true("/eda/notes.html" %in% gitignore)
      expect_true("/eda/notes_files/" %in% gitignore)
      expect_false("/eda/notes.Rmd" %in% gitignore)

      # Inactive with ignore-even-if-inactive: false is not scanned.
      expect_false("/scratch-inactive/skip.html" %in% gitignore)
      # Already gitignored directory does not need per-document rules.
      expect_false("/private-scripts/priv.html" %in% gitignore)
    },
    quiet = TRUE
  )
})

test_that("projr_ignore_auto covers documents declared only in pipelines", {
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(rm_engine = TRUE)

  usethis::with_project(
    dir_test,
    {
      dir.create("reports", recursive = TRUE, showWarnings = FALSE)
      writeLines(c("---", "title: Pipe", "---", "", "Hi"), "reports/pipe.qmd")
      yaml::write_yaml(
        list(
          directories = list(
            "raw-data" = list(path = "_raw_data"),
            cache = list(path = "_tmp"),
            output = list(path = "_output"),
            docs = list(path = "docs")
          ),
          pipelines = list(
            report = list(scripts = list("reports/pipe.qmd"))
          )
        ),
        "_projr.yml"
      )

      projr_ignore_auto()
      gitignore <- readLines(".gitignore")
      expect_true("/reports/pipe.html" %in% gitignore)
      expect_true("/reports/pipe_files/" %in% gitignore)
    },
    quiet = TRUE
  )
})

test_that("@<label>/... expands declared scripts* dirs in scripts, hooks, pipelines, and stages", {
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(rm_engine = TRUE)

  usethis::with_project(
    dir_test,
    {
      dir.create("analysis/scripts", recursive = TRUE, showWarnings = FALSE)
      dir.create("eda", recursive = TRUE, showWarnings = FALSE)

      writeLines(
        'writeLines("pre", file.path(projr_path_get_dir("cache"), "pre.txt"))',
        "analysis/scripts/pre.R"
      )
      writeLines(
        'writeLines("main", file.path(projr_path_get_dir("output"), "main.txt"))',
        "analysis/scripts/01-main.R"
      )
      writeLines(
        'stop("scratch should be excluded")',
        "analysis/scripts/scratch.R"
      )
      writeLines(
        'writeLines("eda", file.path(projr_path_get_dir("output"), "eda.txt"))',
        "eda/02-eda.R"
      )
      writeLines("x <- 1", "analysis/scripts/helper.R")

      yaml::write_yaml(
        list(
          directories = list(
            "raw-data" = list(path = "_raw_data"),
            cache = list(path = "_tmp"),
            output = list(path = "_output"),
            docs = list(path = "docs"),
            scripts = list(path = "analysis/scripts"),
            "scripts-eda" = list(path = "eda")
          ),
          build = list(
            scripts = list(
              "@scripts/*.R",
              list(exclude = "@scripts/scratch.R"),
              "!@scripts/pre.R",
              "!@scripts/helper.R",
              "@scripts-eda/02-eda.R"
            ),
            hooks = list(pre = "@scripts/pre.R")
          ),
          dev = list(
            hooks = list(pre = "@scripts/pre.R")
          ),
          pipelines = list(
            staged = list(
              stages = list(
                run = list(
                  scripts = list("@scripts/01-main.R"),
                  hooks = list(pre = "@scripts/pre.R"),
                  files = list("@scripts/helper.R"),
                  outputs = list("output")
                )
              )
            )
          )
        ),
        "_projr.yml"
      )

      expect_true(projr_yml_check())
      expect_true(.yml_hooks_check_exist(NULL))
      expect_identical(
        .build_hooks_paths("pre", is_dev_build = FALSE),
        "analysis/scripts/pre.R"
      )
      expect_identical(
        .build_hooks_paths("pre", is_dev_build = TRUE),
        "analysis/scripts/pre.R"
      )

      selected <- .scripts_get(NULL, "dev", NULL)
      expect_identical(
        basename(selected),
        c("01-main.R", "02-eda.R")
      )

      # Run dev build with inline scripts + hooks using @scripts and @scripts-eda.
      projr_build_dev(project = dir_test)
      out_dir <- projr_path_get_dir("output", safe = TRUE, create = FALSE)
      cache_dir <- projr_path_get_dir("cache", safe = TRUE, create = FALSE)
      expect_true(file.exists(file.path(cache_dir, "pre.txt")))
      expect_true(file.exists(file.path(out_dir, "main.txt")))
      expect_true(file.exists(file.path(out_dir, "eda.txt")))

      # Run staged pipeline using @scripts in stage scripts, hooks, and files.
      unlink(file.path(cache_dir, "pre.txt"))
      unlink(file.path(out_dir, c("main.txt", "eda.txt")))
      projr_build_dev(
        pipeline = "staged",
        scripts = character(),
        project = dir_test
      )
      expect_true(file.exists(file.path(cache_dir, "pre.txt")))
      expect_true(file.exists(file.path(out_dir, "main.txt")))
    },
    quiet = TRUE
  )
})

test_that("undeclared @scripts* references fail clearly and auto-discovery skips scripts*", {
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(rm_engine = TRUE)

  usethis::with_project(
    dir_test,
    {
      dir.create("analysis/scripts", recursive = TRUE, showWarnings = FALSE)
      writeLines(
        'stop("unrun script must not run")',
        "analysis/scripts/unrun.R"
      )
      writeLines(
        'writeLines("root", file.path(projr_path_get_dir("output"), "root.txt"))',
        "run.R"
      )
      yaml::write_yaml(
        list(
          directories = list(
            "raw-data" = list(path = "_raw_data"),
            cache = list(path = "_tmp"),
            output = list(path = "_output"),
            docs = list(path = "docs"),
            scripts = list(path = "analysis/scripts")
          )
        ),
        "_projr.yml"
      )

      expect_error(
        .scripts_expand_dir_ref("@scripts-missing/01.R"),
        "not declared under directories"
      )

      projr_build_dev(project = dir_test)
      out_dir <- projr_path_get_dir("output", safe = TRUE, create = FALSE)
      expect_true(file.exists(file.path(out_dir, "root.txt")))
    },
    quiet = TRUE
  )
})

test_that("scripts* directories reject unsupported directory keys and build roles", {
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(rm_engine = TRUE)

  usethis::with_project(
    dir_test,
    {
      base_dirs <- list(
        "raw-data" = list(path = "_raw_data"),
        cache = list(path = "_tmp"),
        output = list(path = "_output"),
        docs = list(path = "docs")
      )

      for (bad_key in c("hash", "output", "include", "license", "package")) {
        dirs <- base_dirs
        dirs$scripts <- list(path = "scripts")
        dirs$scripts[[bad_key]] <- TRUE
        yaml::write_yaml(list(directories = dirs), "_projr.yml")
        expect_error(projr_yml_check(), "scripts directory")
      }

      dirs <- base_dirs
      dirs$scripts <- list(path = "R")
      yaml::write_yaml(list(directories = dirs), "_projr.yml")
      expect_error(projr_yml_check())

      # Disallowed in stage inputs/outputs.
      dirs <- base_dirs
      dirs$scripts <- list(path = "scripts")
      dir.create("scripts", showWarnings = FALSE)
      writeLines("1 + 1", "scripts/a.R")
      yaml::write_yaml(
        list(
          directories = dirs,
          build = list(pipeline = "p"),
          pipelines = list(
            p = list(
              stages = list(
                s = list(
                  scripts = list("@scripts/a.R"),
                  inputs = list("scripts"),
                  outputs = list("output")
                )
              )
            )
          )
        ),
        "_projr.yml"
      )
      expect_error(
        .stage_plan(.pipeline_plan("build", scripts = character())),
        "Scripts directories cannot be stage inputs or outputs"
      )

      # Disallowed in remote content / send labels.
      expect_false("scripts" %in% .opt_dir_get_label_send(NULL))
      expect_false("scripts" %in% .opt_dir_get_label_get(NULL))
      expect_false("scripts" %in% .pub_eligible_labels())
    },
    quiet = TRUE
  )
})
