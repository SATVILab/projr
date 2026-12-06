test_that("compendium initialization writes a minimal configuration and replaces lists", {
  skip_if(.is_test_select())
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    withr::local_envvar(PROJR_PROFILE = "")
    projr_init_compendium(
      "owner/analysis analysis",
      c("analysis", "report"),
      project = root
    )
    expect_named(yaml::read_yaml("_projr.yml"), "comp")
    projr_init_compendium(projects = "report", profile = "report")
    expect_identical(.comp_get("report")$projects[[1L]]$project, "report")
    expect_length(.comp_get("report")$projects, 1L)
    writeLines(
      c("settings: {hashing: {cores: 2}}", readLines("_projr.yml")),
      "_projr.yml"
    )
    projr_init_compendium(projects = "report")
    expect_identical(yaml::read_yaml("_projr.yml")$settings$hashing$cores, 2L)
    expect_error(
      projr_init_compendium(projects = list(list(build = "patch"))),
      "project"
    )
  })
})

test_that("workspaces keep names and settings and use the selected repo list", {
  skip_if(.is_test_select())
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    projr_init_compendium("owner/analysis analysis", "analysis", project = root)
    path <- file.path(root, "entire-project.code-workspace")
    writeLines(
      c(
        '{ // workspace settings',
        '  "folders": [{"path": "./analysis", "name": "My analysis"}],',
        '  "settings": {"example.url": "https://example.org/a", "example.empty": {}},',
        '}'
      ),
      path
    )
    projr_init_workspace(folders = c(file.path(root, "analysis"), "report"))
    workspace <- jsonlite::fromJSON(path, simplifyVector = FALSE)
    expect_identical(workspace$folders[[1L]]$name, "My analysis")
    expect_identical(
      vapply(workspace$folders, `[[`, "", "path"),
      c("./analysis", ".", "report")
    )
    expect_identical(workspace$settings$example.url, "https://example.org/a")
    expect_named(workspace$settings$example.empty, character())
    skip_if(!nzchar(Sys.which("repos")))
    projr_init_compendium(
      "owner/report@report report",
      "report",
      profile = "report"
    )
    path <- projr_init_workspace(profile = "report")
    expect_identical(basename(path), "report.code-workspace")
    expect_identical(jsonlite::fromJSON(path)$folders$path, c(".", "report"))
    projr_init_compendium(repos = character(), profile = "report")
    writeLines("owner/other other", "repos.list")
    projr_init_workspace(profile = "report")
    expect_true("other" %in% jsonlite::fromJSON(path)$folders$path)
  })
})

test_that("workspace folders spelled through a link stay relative", {
  skip_if(.is_test_select())
  skip_on_os("windows")
  root <- withr::local_tempdir()
  link <- file.path(withr::local_tempdir(), "link")
  fs::link_create(root, link)
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    projr_init_compendium("owner/analysis analysis", "analysis", project = root)
    path <- projr_init_workspace(folders = file.path(link, "analysis"))
    expect_identical(
      vapply(
        jsonlite::fromJSON(path, simplifyVector = FALSE)$folders,
        `[[`,
        "",
        "path"
      ),
      c(".", "analysis")
    )
  })
})
