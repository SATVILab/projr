test_that("engine steps keep explicit order and put the automatic project first", {
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    dir_test,
    {
      file.create("a.R", "b.R", "z.qmd", "a.qmd", "chapter.Rmd")
      file.create("hook.R")
      config <- .yml_get("default")
      config[["build"]][["hooks"]] <- list(post = "hook.R")
      .yml_set(config, "default")
      scripts <- c("b.R", "index.Rmd", "a.R", "chapter.Rmd", "a.qmd")
      steps <- .engines_get(scripts)
      expect_identical(names(steps), c("r", "r", "bookdown", "quarto_document"))
      expect_identical(steps[[3L]], c("index.Rmd", "chapter.Rmd"))
      expect_identical(unlist(steps[1:2], use.names = FALSE), c("b.R", "a.R"))
      expect_identical(names(.engines_get("a.R")), "r")

      automatic <- .engines_get()
      expect_identical(names(automatic), c("bookdown", "r", "r"))
      expect_null(automatic[[1L]])
      expect_identical(basename(unlist(automatic)), c("a.R", "b.R"))

      unlink("_bookdown.yml")
      steps <- .engines_get(.scripts_get_final(c("z.qmd", "a.R", "*.qmd")))
      expect_identical(
        names(steps),
        c("quarto_document", "r", "quarto_document")
      )
      expect_identical(basename(unlist(steps)), c("z.qmd", "a.R", "a.qmd"))
    },
    force = TRUE,
    quiet = TRUE
  )
})

for (project in c("quarto_project", "quarto_book", "bookdown")) {
  test_that(
    paste(project, "uses selected chapters through post-output hooks"),
    {
      skip_if(.is_test_cran())
      skip_if(.is_test_select())
      dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)

      usethis::with_project(
        dir_test,
        {
          is_quarto <- project != "bookdown"
          is_dev <- project == "quarto_book"
          .test_setup_project_lit_docs(
            if (is_quarto) "quarto_project" else "bookdown"
          )
          if (project == "quarto_book") {
            .yml_quarto_set(list(
              project = list(type = "book"),
              book = list(
                title = "Test book",
                chapters = "index.qmd",
                appendices = "excluded.qmd"
              )
            ))
          }
          extension <- if (is_quarto) "qmd" else "Rmd"
          config_file <- if (is_quarto) "_quarto.yml" else "_bookdown.yml"
          chapters <- paste0(c("index", "chapter"), ".", extension)
          if (project == "quarto_project") {
            dir.create("reports")
            chapters[[2L]] <- file.path("reports", chapters[[2L]])
          }
          excluded <- paste0("excluded.", extension)
          render_field <- if (project == "quarto_book") {
            '[["book"]][["chapters"]]'
          } else if (is_quarto) {
            '[["project"]][["render"]]'
          } else {
            '[["rmd_files"]]'
          }
          for (index in seq_along(chapters)) {
            log_path <- if (dirname(chapters[[index]]) == ".") {
              "order.txt"
            } else {
              "../order.txt"
            }
            writeLines(
              c(
                "---",
                paste("title: Chapter", index),
                "---",
                "",
                paste("# Chapter", index),
                "",
                "```{r}",
                paste0(
                  "cat('chapter",
                  index,
                  "\\n', file = '",
                  log_path,
                  "', append = TRUE)"
                ),
                "```"
              ),
              chapters[[index]]
            )
          }
          writeLines(
            c(
              "# Excluded",
              "",
              "```{r}",
              "stop('excluded chapter ran')",
              "```"
            ),
            excluded
          )
          writeLines(
            "cat('first\n', file = 'order.txt', append = TRUE)",
            "first.R"
          )
          writeLines(
            "cat('middle\n', file = 'order.txt', append = TRUE)",
            "middle.R"
          )
          writeLines(
            "cat('last\n', file = 'order.txt', append = TRUE)",
            "last.R"
          )
          writeLines(
            c(
              paste0(
                "selection <- yaml::read_yaml('",
                config_file,
                "')",
                render_field
              ),
              "writeLines(selection, 'post-selection.txt')"
            ),
            "check-selection.R"
          )
          # Post hooks run after the build commit and see the authored file.
          writeLines(
            paste0("file.copy('", config_file, "', 'post-config.yml')"),
            "check-original.R"
          )

          config <- .yml_get("default")
          config[["directories"]][["docs"]][["path"]] <- "published/site"
          selection <- list(
            scripts = c(
              "first.R",
              chapters[[1L]],
              "middle.R",
              chapters[[2L]],
              "last.R"
            ),
            hooks = list(
              `post-output` = "check-selection.R",
              post = "check-original.R"
            )
          )
          if (is_dev) {
            config[["dev"]] <- selection
          } else {
            config[["build"]][["scripts"]] <- selection[["scripts"]]
            config[["build"]][["hooks"]] <- selection[["hooks"]]
            config[["build"]][["git"]] <- FALSE
          }
          .yml_set(config, "default")

          args_engine <- list()
          if (project == "quarto_project") {
            writeLines("project: {output-dir: print-site}", "_quarto-print.yml")
            args_engine <- list(quarto_project = list(profile = "print"))
          }
          if (project == "bookdown") {
            # A prior standalone render using bookdown::gitbook caches the old YAML.
            rmarkdown::render(chapters[[1L]], quiet = TRUE)
            unlink("order.txt")
            args_engine <- list(
              bookdown = list(
                envir = list2env(
                  list(expected_root = getwd()),
                  parent = globalenv()
                )
              )
            )
            cat(
              "\n```{r}\nstopifnot(identical(getwd(), expected_root))\n```\n",
              file = chapters[[1L]],
              append = TRUE
            )
          }
          original <- readBin(config_file, "raw", n = file.size(config_file))
          if (is_dev) {
            projr_build_dev()
          } else {
            projr_build_patch(
              msg = "Test selected chapters",
              args_engine = args_engine
            )
          }

          expect_identical(
            readBin(config_file, "raw", n = file.size(config_file)),
            original
          )
          expect_identical(
            readLines("order.txt"),
            c("first", "middle", "chapter1", "chapter2", "last")
          )
          expect_identical(readLines("post-selection.txt"), chapters)
          expect_identical(
            readBin("post-config.yml", "raw", n = file.size("post-config.yml")),
            original
          )
          if (is_quarto) {
            expect_null(.yml_quarto_get()[["project"]][["render"]])
            if (project == "quarto_book") {
              expect_identical(
                .yml_quarto_get()[["book"]][["appendices"]],
                excluded
              )
            }
          } else {
            expect_identical(.yml_bd_get()[["rmd_files"]], "index.Rmd")
          }
          docs <- projr_path_get_dir("docs", safe = is_dev)
          expect_true(file.exists(file.path(docs, "index.html")))
          if (project == "quarto_project") {
            expect_true(file.exists(file.path(docs, "reports", "chapter.html")))
            expect_false(dir.exists("print-site"))
          }
        },
        force = TRUE,
        quiet = TRUE
      )
    }
  )
}

test_that("unscoped arguments for multiple engines fail before a production build writes files", {
  skip_if(.is_test_select())
  project <- withr::local_tempdir()
  usethis::with_project(
    project,
    {
      writeLines(
        c(
          "directories: {cache: {path: cache}, docs: {path: docs}}",
          "build: {git: false, scripts: [analysis.R, report.Rmd]}"
        ),
        "_projr.yml"
      )
      writeLines("file.create('ran-script')", "analysis.R")
      writeLines("# Report", "report.Rmd")
      before <- list.files(all.files = TRUE)
      error <- expect_error(
        projr_build(project = project, args_engine = list(quiet = TRUE)),
        "args_engine"
      )
      expect_match(conditionMessage(error), "\\br\\b")
      expect_match(conditionMessage(error), "\\brmd\\b")
      expect_identical(list.files(all.files = TRUE), before)
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("a failed render restores project selection and ignores new TeX files", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = TRUE, set_env_var = TRUE)

  usethis::with_project(
    dir_test,
    {
      dir.create("reports")
      writeLines("# Extra chapter", "reports/chapter.Rmd")
      writeLines("authored source", "reports/source.tex")
      writeLines(
        c(
          "# Failing chapter",
          "",
          "```{r}",
          "writeLines('generated', 'reports/unexpected.tex')",
          "stop('expected build failure')",
          "```"
        ),
        "index.Rmd"
      )
      original <- readBin(
        "_bookdown.yml",
        "raw",
        n = file.size("_bookdown.yml")
      )
      for (scripts in list(c("index.Rmd", "reports/chapter.Rmd"), NULL)) {
        expect_error(
          projr_build_dev(scripts = scripts),
          "expected build failure"
        )
        expect_identical(
          readBin("_bookdown.yml", "raw", n = file.size("_bookdown.yml")),
          original
        )
      }
      expect_identical(.yml_bd_get()[["rmd_files"]], "index.Rmd")
      expect_identical(readLines("reports/unexpected.tex"), "generated")
      projr_ignore_auto()
      git_ignored <- function(path) {
        system2("git", c("check-ignore", "--quiet", "--", path)) == 0L
      }
      expect_true(git_ignored("reports/unexpected.tex"))
      expect_false(git_ignored("reports/source.tex"))
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("explicit empty selections skip all documents and scripts", {
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)

  usethis::with_project(
    dir_test,
    {
      writeLines("stop('Unexpected R script')", "unexpected.R")
      writeLines(
        c("# Test", "", "```{r}", "stop('Unexpected document')", "```"),
        "index.Rmd"
      )
      config <- .yml_get("default")
      config[["build"]][["git"]] <- FALSE
      config[["build"]][["scripts"]] <- "unexpected.R"
      config[["dev"]] <- list(scripts = "unexpected.R")
      .yml_set(config, "default")
      expect_no_error(projr_build_dev(scripts = character()))

      config[["dev"]][["scripts"]] <- character()
      .yml_set(config, "default")
      expect_no_error(projr_build_dev())

      config[["build"]][["scripts"]] <- character()
      .yml_set(config, "default")
      expect_no_error(projr_build_patch(msg = "Build without scripts"))
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("a named profile inherits default development scripts", {
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)

  usethis::with_project(
    dir_test,
    {
      writeLines("stop('Unexpected automatic selection')", "other.R")
      writeLines("file.create('selected.txt')", "selected.R")
      config <- .yml_get("default")
      config[["dev"]] <- list(scripts = "selected.R")
      .yml_set(config, "default")
      .yml_set(list(build = list(git = FALSE)), "analysis")

      projr_build_dev(profile = "analysis")
      expect_true(file.exists("selected.txt"))
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("a failure during pre-build restores the original project YAML", {
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)

  usethis::with_project(
    dir_test,
    {
      writeLines(
        c(
          "# Keep this comment",
          "rmd_files: [index.Rmd]",
          "output_dir: previous"
        ),
        "_bookdown.yml"
      )
      original <- readBin(
        "_bookdown.yml",
        "raw",
        n = file.size("_bookdown.yml")
      )
      writeLines("stop('pre-build failed')", "before.R")
      config <- .yml_get("default")
      config[["dev"]] <- list(
        scripts = "index.Rmd",
        hooks = list(pre = "before.R")
      )
      .yml_set(config, "default")

      expect_error(projr_build_dev(), "pre-build failed")
      expect_identical(
        readBin("_bookdown.yml", "raw", n = file.size("_bookdown.yml")),
        original
      )
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("docs path lookups and R-only builds leave the renderer configuration intact", {
  skip_if(.is_test_select())
  project <- withr::local_tempdir()
  usethis::with_project(
    project,
    {
      writeLines(
        "directories: {docs: {path: published}, cache: {path: cache}}",
        "_projr.yml"
      )
      writeLines("0.1.0", "VERSION")
      writeLines("writeLines('script ran', 'result')", "analysis.R")
      for (config in c("_quarto.yml", "_bookdown.yml")) {
        contents <- if (config == "_quarto.yml") {
          "project:\r\n  type: website\r\n  output-dir: authored-site # preserve\r\n"
        } else {
          "book_filename: report\r\noutput_dir: authored-book # preserve\r\n"
        }
        original <- charToRaw(contents)
        writeBin(original, config)
        expect_false(dir.exists(projr_path_get_dir("docs", create = FALSE)))
        expect_false(file.exists(projr_path_get(
          "docs",
          "index.html",
          create = FALSE
        )))
        expect_identical(
          readBin(config, "raw", n = file.size(config)),
          original
        )
        projr_build_dev(scripts = "analysis.R", project = project)
        expect_identical(readLines("result"), "script ran")
        expect_identical(
          readBin(config, "raw", n = file.size(config)),
          original
        )
        unlink(config)
      }
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that("exclusions alone filter the automatic plan from YAML and the scripts argument", {
  skip_if(.is_test_select())
  project <- .test_setup_project(rm_engine = TRUE, git = FALSE)
  usethis::with_project(
    project,
    {
      file.create(
        "keep.qmd",
        "first.R",
        "keep.Rmd",
        "scratch.R",
        "_private.R",
        "post-hook.R"
      )
      config <- .yml_get("default")
      config$build$scripts <- "!scratch.R"
      config$build$hooks <- list(post = "post-hook.R")
      .yml_set(config)
      steps <- .engines_get(.scripts_get(NULL, "patch", NULL))
      expect_identical(
        basename(unlist(steps)),
        sort(c("keep.qmd", "first.R", "keep.Rmd"))
      )

      writeLines("project: {type: website}", "_quarto.yml")
      dir.create("nested")
      file.create("nested/chapter.qmd")
      steps <- .engines_get(.scripts_get(NULL, NULL, NULL))
      expect_identical(names(steps), c("quarto_project", "r"))
      expect_null(steps[[1L]])
      expect_identical(basename(steps[[2L]]), "first.R")
      expect_null(attr(steps, "excluded_documents"))

      steps <- .engines_get(.scripts_get("!*.R", NULL, NULL))
      expect_identical(steps, list(quarto_project = NULL))
      writeLines(c("build:", "  scripts:", "    - !scratch.R"), "_projr.yml")
      expect_error(.scripts_get(NULL, "patch", NULL), "Quote exclusions")
    },
    force = TRUE,
    quiet = TRUE
  )
})

for (project_type in c("bookdown", "quarto_book")) {
  test_that(
    paste(
      project_type,
      "renders its remaining project documents before R scripts"
    ),
    {
      skip_if(.is_test_cran())
      skip_if(.is_test_select())
      project <- .test_setup_project(rm_engine = TRUE, git = FALSE)
      usethis::with_project(
        project,
        {
          quarto <- project_type == "quarto_book"
          extension <- if (quarto) "qmd" else "Rmd"
          chapters <- paste0(
            c("index", "nested/keep", "nested/draft"),
            ".",
            extension
          )
          dir.create("nested")
          writeLines(
            c("---", "title: Test", "---", "", "# Introduction"),
            chapters[1]
          )
          writeLines(
            c(
              "# Kept chapter",
              "",
              "```{r}",
              "cat('chapter\\n', file = 'order.txt', append = TRUE)",
              "```"
            ),
            chapters[2]
          )
          writeLines(
            c("# Draft", "", "```{r}", "stop('excluded chapter')", "```"),
            chapters[3]
          )
          writeLines(
            "cat('R\\n', file = 'order.txt', append = TRUE)",
            "after.R"
          )
          writeLines("stop('excluded R script')", "scratch.R")
          if (quarto) {
            config_file <- "_quarto.yml"
            yaml::write_yaml(
              list(
                project = list(type = "book", `execute-dir` = "project"),
                `metadata-files` = list("chapters.yml")
              ),
              config_file
            )
            yaml::write_yaml(
              list(
                book = list(
                  title = "Test",
                  chapters = list(
                    chapters[1],
                    list(part = "Results", chapters = chapters[2:3])
                  )
                )
              ),
              "chapters.yml"
            )
            writeLines(
              "book: {appendices: [nested/draft-appendix.qmd]}",
              "_quarto-report.yml"
            )
            file.copy(chapters[3], "nested/draft-appendix.qmd")
          } else {
            config_file <- "_bookdown.yml"
            yaml::write_yaml(
              list(rmd_files = list(html = chapters[1]), rmd_subdir = "nested"),
              config_file
            )
            writeLines("bookdown::gitbook: default", "_output.yml")
          }
          files <- c(
            config_file,
            if (quarto) c("chapters.yml", "_quarto-report.yml")
          )
          config_bytes <- function() {
            lapply(files, function(path) readBin(path, "raw", file.size(path)))
          }
          original <- config_bytes()
          config <- .yml_get("default")
          config$build$scripts <- c("!scratch.R", "!nested/draft*")
          hook_file <- if (quarto) "chapters.yml" else config_file
          writeLines(
            sprintf(
              "saveRDS(yaml::read_yaml('%s'), 'during-render.rds')",
              hook_file
            ),
            "check-config.R"
          )
          config$dev$hooks <- list(`post-output` = "check-config.R")
          .yml_set(config)
          args <- if (quarto) {
            list(quarto_project = list(profile = "report"))
          } else {
            list()
          }
          projr_build_dev(args_engine = args)
          expect_identical(readLines("order.txt"), c("chapter", "R"))
          during <- readRDS("during-render.rds")
          if (quarto) {
            expect_identical(during$book$chapters[[2]]$part, "Results")
            expect_identical(during$book$chapters[[2]]$chapters, chapters[2])
          } else {
            expect_identical(during$rmd_files, list(html = chapters[1:2]))
          }
          expect_identical(config_bytes(), original)
          unlink("order.txt")
          projr_build_dev(
            scripts = c("!index.*", "!nested/*", "!scratch.R"),
            args_engine = args
          )
          expect_identical(readLines("order.txt"), "R")
          expect_identical(config_bytes(), original)
          if (quarto) {
            expect_error(
              projr_build_dev(scripts = "!index.qmd", args_engine = args),
              "Quarto books require an index page"
            )
            expect_identical(config_bytes(), original)
          }
        },
        force = TRUE,
        quiet = TRUE
      )
    }
  )
}

test_that("configured Quarto profiles apply after args_engine and QUARTO_PROFILE", {
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)
  usethis::with_project(
    path = dir_test,
    code = {
      withr::local_envvar(c(QUARTO_PROFILE = NA))
      engines <- c("quarto_project", "r")
      expect_identical(.build_args_quarto_profile(list(), engines), list())

      yml <- .yml_get_default_raw()
      yaml::write_yaml(
        c(yml, list(profile = list(quarto = "web"))),
        "_projr.yml"
      )
      expect_identical(
        .build_args_quarto_profile(list(), engines),
        list(quarto_project = list(profile = "web"))
      )
      writeLines("profile: {quarto: [print, a4]}", "_projr-local.yml")
      expect_identical(
        .build_args_quarto_profile(list(), "quarto_document"),
        list(quarto_document = list(profile = c("print", "a4")))
      )

      # Quarto reads QUARTO_PROFILE itself, so the configuration is skipped.
      withr::with_envvar(c(QUARTO_PROFILE = "env"), {
        expect_identical(.build_args_quarto_profile(list(), engines), list())
      })

      # args_engine wins over both.
      args <- list(quarto_project = list(profile = "arg"))
      withr::with_envvar(c(QUARTO_PROFILE = "env"), {
        expect_identical(.build_args_quarto_profile(args, engines), args)
      })
    }
  )
})
