# Where configured directories may be written without approval.

test_that("default write area: checkout, temp and safe siblings (POSIX)", {
  skip_if(.is_test_select())
  ok <- function(target, root, homes = "/home/u") {
    .path_write_default(target, root, temp = "/tmp/Rtmp1", homes = homes)
  }
  root <- "/home/u/projects/p"
  expect_true(ok("/home/u/projects/p/out", root))
  expect_true(ok("/tmp/Rtmp1/stage", root))
  expect_true(ok("/home/u/projects/data", root))
  expect_true(ok("/home/u/projects/data/deep", root))
  expect_false(ok("/home/u/projects/.hidden", root))
  expect_false(ok("/home/u/.config/autostart", root))
  expect_false(ok("/etc/x", root))
  # Parent is the home directory, a directory containing it, or the root.
  expect_false(ok("/home/u/data", "/home/u/p"))
  expect_false(ok("/home/data", "/home/p"))
  expect_false(ok("/data", "/p"))
  expect_true(ok("/srv/work/data", "/srv/work/p"))
})

test_that("default write area: drive and network-share paths", {
  skip_if(.is_test_select())
  ok <- function(target, root) {
    .path_write_default(
      target,
      root,
      temp = "C:/Temp/Rtmp1",
      homes = c("C:/Users/u", "C:/Users/u/Documents")
    )
  }
  expect_true(ok("D:/work/data", "D:/work/proj"))
  expect_false(ok("D:/data", "D:/proj"))
  expect_false(ok("C:/Users/u/Documents/data", "C:/Users/u/Documents/proj"))
  expect_false(ok("C:/Users/u/data", "C:/Users/u/proj"))
  expect_true(ok("C:/Users/u/Documents/R/data", "C:/Users/u/Documents/R/p"))
  expect_false(ok("//srv/share/data", "//srv/share/proj"))
  expect_true(ok("//srv/share/team/data", "//srv/share/team/proj"))
})

test_that("approvals cover chosen projects and paths", {
  skip_if(.is_test_select())
  withr::local_envvar(R_USER_CONFIG_DIR = withr::local_tempdir())
  # Callers resolve paths before checking approval (/private/var on macOS).
  base <- as.character(fs::path_real(withr::local_tempdir()))
  root <- file.path(base, "work", "proj")
  fs::dir_create(root)
  writeLines("{}", file.path(root, "_projr.yml"))
  withr::local_dir(root)
  root <- as.character(fs::path_real(root))
  shared <- file.path(base, "shared")

  expect_false(.path_write_approved(shared, root))
  projr_path_allow(shared)
  expect_true(.path_write_approved(file.path(shared, "sub"), root))
  expect_false(.path_write_approved(file.path(base, "other"), root))
  expect_false(.path_write_approved(shared, file.path(base, "elsewhere")))

  projr_path_allow("*", projects = file.path(base, "work"))
  expect_true(.path_write_approved("/anywhere", root))
  expect_false(.path_write_approved("/anywhere", file.path(base, "elsewhere")))
  projr_path_allow_rm("*", projects = file.path(base, "work"))
  expect_false(.path_write_approved("/anywhere", root))

  projr_path_allow(shared, projects = "*")
  expect_true(.path_write_approved(shared, file.path(base, "elsewhere")))
  expect_identical(nrow(projr_path_allow_get()), 2L)
  if (.Platform$OS.type != "windows") {
    expect_identical(as.character(file.info(.path_allow_file())$mode), "600")
  }
})

test_that("restore and source targets need approval outside the checkout", {
  skip_if(.is_test_select())
  withr::local_envvar(R_USER_CONFIG_DIR = withr::local_tempdir())
  root <- withr::local_tempdir()
  writeLines("{}", file.path(root, "_projr.yml"))
  withr::local_dir(root)
  outside <- withr::local_tempdir()
  local_mocked_bindings(
    .path_write_default = function(target, root, ...) {
      .path_within(target, root)
    },
    .build_is_interactive = function() FALSE
  )
  expect_error(
    .path_write_require(outside, "restore files into"),
    "not approved"
  )
  expect_true(.path_write_require(file.path(root, "raw"), "restore files into"))

  local_mocked_bindings(
    .build_is_interactive = function() TRUE,
    .path_ask = function(prompt) TRUE
  )
  expect_true(.path_write_require(outside, "restore files into"))
  # The interactive yes was saved for this checkout.
  local_mocked_bindings(.build_is_interactive = function() FALSE)
  expect_true(.path_write_require(outside, "restore files into"))
})

test_that("project environment files cannot move the approvals", {
  skip_if(.is_test_select())
  withr::local_envvar(R_USER_CONFIG_DIR = NA, XDG_CONFIG_HOME = NA)
  expect_false(.env_var_set_line("R_USER_CONFIG_DIR=/tmp/evil"))
  expect_false(.env_var_set_line("XDG_CONFIG_HOME=/tmp/evil"))
  expect_identical(Sys.getenv("R_USER_CONFIG_DIR"), "")
})

test_that("approvals resolve directory links before checking parent components", {
  skip_if(.is_test_select())
  skip_on_os("windows")
  base <- as.character(fs::path_real(withr::local_tempdir()))
  root <- file.path(base, "checkout")
  destination <- file.path(base, "config", "nested")
  fs::dir_create(c(root, destination))
  writeLines("{}", file.path(root, "_projr.yml"))
  withr::local_dir(root)
  fs::link_create(destination, "linked")
  expect_identical(
    .path_allow_norm("linked/new/dir"),
    file.path(destination, "new/dir")
  )
  expect_identical(.path_allow_norm("../new/dir"), file.path(base, "new/dir"))
  expect_error(
    .path_write_allowed("linked/../new", "write to"),
    "ambiguous path"
  )
  expect_error(projr_path_allow("linked/../new"), "ambiguous path")
  withr::local_envvar(R_USER_CONFIG_DIR = file.path(root, "linked", ".."))
  expect_error(.path_allow_file(root), "ambiguous path")
  fs::link_create(file.path(base, "missing"), "dangling")
  expect_error(.path_write_allowed("dangling/new", "write to"), "Broken link")
  expect_error(.path_allow_norm("dangling"), "Broken link")
  withr::local_envvar(R_USER_CONFIG_DIR = file.path(root, "dangling"))
  expect_error(.path_allow_file(root), "Broken link")
})
