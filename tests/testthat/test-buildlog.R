test_that("production build records are immutable and sorted numerically", {
  project <- .test_setup_project(git = FALSE, set_env_var = FALSE)
  usethis::with_project(
    project,
    {
      local_mocked_bindings(projr_profile_get = function() {
        c("research", "print")
      })
      write_record <- function(version, message) {
        .buildlog_add(
          msg = message,
          bump_component = "minor",
          version_run_on_list = list(desc = list(success = version)),
          total_time = as.difftime(90, units = "secs")
        )
      }
      expect_null(projr_buildlog())
      expect_identical(projr_buildlog_render(), c("# BUILDLOG", ""))
      write_record("1.9.0", "Early")
      write_record("1.10.0", "Later")
      expect_true(file.exists(".projr/builds/v1.10.0.json"))
      expect_false(file.exists(".projr/BUILDLOG.md"))
      record <- projr_buildlog()
      expect_identical(record$version, "v1.10.0")
      expect_identical(record$bump_component, "minor")
      expect_identical(record$message, "Later")
      expect_equal(record$elapsed_seconds, 90)
      expect_identical(record$profile, c("research", "print"))
      expect_match(record$timestamp, "Z$")
      expect_true(is.list(record$system_resources))
      expect_true(is.list(record$session_info$R.version))
      expect_identical(projr_buildlog("1.9.0")$message, "Early")
      expect_null(projr_buildlog("9.9.9"))
      bytes <- readLines(".projr/builds/v1.10.0.json")
      expect_error(write_record("1.10.0", "Replacement"), "already exists")
      expect_identical(readLines(".projr/builds/v1.10.0.json"), bytes)
      expect_identical(.buildlog_last_version(), "v1.10.0")
      expect_identical(
        sub(":.*", "", grep("^### v", projr_buildlog_render(), value = TRUE)),
        c("### v1.10.0", "### v1.9.0")
      )
      expect_true(any(grepl("1min 30s", projr_buildlog_render("1.10.0"))))
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("history reads legacy paths without moving them", {
  project <- withr::local_tempdir()
  usethis::with_project(
    project,
    {
      writeLines("build: {git: false}", "_projr.yml")
      log <- c("# BUILDLOG", "", "#### v1.2.0: Old build")
      writeLines(log, "BUILDLOG.md")
      expect_identical(projr_buildlog()$version, "v1.2.0")
      expect_false(dir.exists(".projr"))
      expect_false(.project_state_upgrade(project))
      expect_identical(readLines("BUILDLOG.md"), log)

      dir.create(".projr/legacy", recursive = TRUE)
      writeLines("#### v1.3.0: Archived build", ".projr/legacy/BUILDLOG.md")
      expect_identical(.buildlog_last_version(), "v1.3.0")
      expect_identical(projr_buildlog("v1.2.0")$version, "v1.2.0")
      expect_identical(projr_buildlog_render("1.2.0"), log[[3L]])
      expect_true(all(
        c(log[[3L]], "#### v1.3.0: Archived build") %in%
          projr_buildlog_render()
      ))
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("development builds skip production records", {
  expect_false(.build_buildlog_add(
    msg = "Development",
    bump_component = "dev",
    version_run_on_list = NULL,
    total_time = as.difftime(1, units = "secs")
  ))
})

test_that("recorded builds read inline and historical multiline profiles in order", {
  record <- function(lines) {
    .get_build_record(
      c("#### v1.0.0: Built", "**Metadata**", "", lines, "", "**Pipeline**"),
      "v1.0.0"
    )$profile
  }
  key <- "- `projr` profile:"
  expect_identical(record(c(key, "research", "print")), c("research", "print"))
  expect_identical(
    record(paste(key, c("research", "print"))),
    c("research", "print")
  )
  expect_identical(record(character()), character())
})

test_that("missing and explicitly empty pipeline records remain distinct", {
  header <- "#### v1.0.0: Completed"
  expect_null(.get_build_record(header, "v1.0.0")$pipeline)
  log <- c(header, "**Pipeline**", "", "```yaml", "name: []", "```")
  expect_identical(.get_build_record(log, "v1.0.0")$pipeline, character())
})

test_that("tracked configuration omits source URL credentials and keeps archive settings", {
  config <- list(
    remotes = list(
      url = list(
        src = list(
          url = "https://user:fixture@data.invalid/input?signature=fixture#fragment",
          sha256 = "digest"
        )
      ),
      local = list(archive = list(path = "_archive"))
    )
  )
  config$comp <- list(
    repos = c(
      "https://git:fixture@repos.invalid/org/repo?token=fixture analysis"
    )
  )
  local_mocked_bindings(projr_yml_get = function() config)
  recorded <- .buildlog_get_projr_yml()
  expect_false(grepl("fixture", jsonlite::toJSON(recorded)))
  expect_identical(
    recorded$remotes$url$src,
    list(url = "https://data.invalid/input", sha256 = "digest")
  )
  expect_identical(recorded$remotes$local, config$remotes$local)
  expect_identical(
    recorded$comp$repos,
    "https://repos.invalid/org/repo analysis"
  )
})

test_that("legacy metadata skips a quoted build but preserves the original Markdown", {
  metadata <- function(profile) {
    c(
      paste("- `projr` profile:", profile),
      "**`projr` config**",
      "```yaml",
      paste0("directories: {output: {path: ", profile, "}}"),
      "```"
    )
  }
  lines <- c(
    "## v1.2.3: Completed",
    "**Description**",
    "````markdown",
    "## v9.9.9: Example",
    metadata("demo"),
    "````",
    "**Metadata**",
    metadata("research")
  )
  record <- .get_build_record(lines, "v1.2.3")
  expect_identical(record$profile, "research")
  expect_identical(record$yml$directories$output$path, "research")
  expect_identical(record$markdown, lines)
})

test_that("fenced list examples end before the next metadata and real build", {
  for (example in list(
    c("* * *", "", "  ```md", "## v9.9.9: Example", "  ```"),
    c("-", "  ```md", "  ## v9.9.9: Example", "    ```"),
    c(
      "- Example:",
      "  - nested point",
      "",
      "  ```md",
      "  ## v9.9.9: Example",
      "    ```"
    ),
    c("- ```md", "  ## v9.9.9: Example", "  ```"),
    c("1. ~~~md", "   ## v9.9.9: Example", "     ~~~"),
    c("- ```md", "  ## v9.9.9: Example"),
    c("- Example:", "", "  ```md", "  ## v9.9.9: Example", "    ```"),
    c("- Example:", "", "  ```md", "  ## v9.9.9: Example", "  \t```"),
    c("```md", "\t```", "## v9.9.9: Example", "```")
  )) {
    lines <- c(
      "## v1.2.3: Build",
      "",
      "**Description**",
      "",
      example,
      "",
      "**Metadata**",
      "- `projr` profile: research",
      "",
      "## v1.0.0: Earlier"
    )
    expect_identical(.get_build_record(lines, "v1.2.3")$profile, "research")
    expect_identical(
      .get_build_record(lines, "v1.0.0", missing = NULL)$version,
      "v1.0.0"
    )
    expect_identical(.buildlog_legacy_headers(lines), c(1L, length(lines)))
  }
})

test_that("legacy markers follow code block boundaries and ignore XML in prose", {
  lines <- c(
    'Text <code_block sourcepos="1:1-20:4"> is not a block.',
    "## v1: Real",
    "",
    "```text",
    "",
    "## v2: Example",
    "```",
    "",
    "- ```",
    "  list example",
    "## v3: After an unclosed list fence",
    "~~~",
    "## v4: Unclosed example"
  )
  expect_identical(.buildlog_legacy_headers(lines), c(2L, 11L))
  expect_identical(.buildlog_legacy_headers(character()), integer())
  expect_identical(.buildlog_legacy_headers(c("```", "```", "## v5: Real")), 3L)
  expect_identical(
    .buildlog_legacy_headers(c("```not`a`fence", "## v6: Real")),
    2L
  )
})
