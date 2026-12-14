test_that("CPU detection respects Slurm task size, affinity and tighter quotas", {
  withr::local_envvar(c(SLURM_NTASKS = "96", SLURM_CPUS_PER_TASK = "8"))
  expect_identical(
    .cpu_budget(affinity = 8, quota = NULL, local = 32),
    c(SLURM_CPUS_PER_TASK = 8)
  )
  expect_identical(.cpu_budget("8", 3, 5, 32), c("process CPU affinity" = 3))
  expect_identical(.cpu_budget("8", 8, 2, 32), c("cgroup CPU quota" = 2))
  withr::local_envvar(c(SLURM_CPUS_PER_TASK = NA))
  expect_identical(
    .cpu_budget(affinity = NULL, quota = NULL, local = 4),
    c("logical CPU count" = 4)
  )
  expect_identical(.cpu_budget("invalid", 0, NULL, NA), c(fallback = 1))
})

test_that("container CPU detection checks the parent allocation and tolerates absent data", {
  withr::local_dir(withr::local_tempdir())
  quota <- function() .cpu_cgroup_quota("membership", ".")
  expect_null(quota())
  dir.create("job")
  dir.create("job/child")
  writeLines("0::/job/child", "membership")
  writeLines("max 100000", "job/child/cpu.max")
  writeLines("250000 100000", "job/cpu.max")
  expect_identical(quota(), 2)
  writeLines("50000 100000", "job/child/cpu.max")
  expect_identical(quota(), 1)
  writeLines("n/a", "job/child/cpu.max")
  expect_identical(quota(), 2)
  dir.create("cpu/job", recursive = TRUE)
  writeLines(c("1:memory:/job", "2:cpu,cpuacct:/job"), "membership")
  writeLines("300000", "cpu/job/cpu.cfs_quota_us")
  writeLines("100000", "cpu/job/cpu.cfs_period_us")
  expect_identical(quota(), 3)
  writeLines("-1", "cpu/job/cpu.cfs_quota_us")
  expect_null(quota())
})

test_that("pipeline and script workers share the CPU warning without changing settings", {
  withr::local_dir(withr::local_tempdir())
  writeLines(
    c(
      "settings:",
      "  parallel: {enabled: true, workers: 4}",
      "  hashing: {cores: 5}",
      "build: {steps: [{parallel: [{pipeline: first}, {pipeline: second}]}]}",
      "pipelines:",
      "  first: {steps: a.R}",
      "  second: {steps: b.R}"
    ),
    "_projr.yml"
  )
  withr::local_envvar(c(OMP_NUM_THREADS = "7", OPENBLAS_NUM_THREADS = "11"))
  stages <- .pipeline_plan("build")$stages
  engines <- list(r = structure("a.R", parallel_group = "nested"))
  budget <- c(SLURM_CPUS_PER_TASK = 2)
  for (work in list(
    list(engines, NULL),
    list(list(), stages),
    list(engines, stages)
  )) {
    expect_warning(
      .build_cpu_check(work[[1L]], work[[2L]], budget),
      "settings.parallel.workers = 4.*settings.hashing.cores = 5.*2.*SLURM_CPUS_PER_TASK"
    )
  }
  expect_no_warning(.build_cpu_check(engines, stages, c(fallback = 5)))
  expect_warning(
    .build_cpu_check(list(), NULL, budget),
    "^settings.hashing.cores"
  )
  expect_identical(.parallel_settings(), 4L)
  expect_identical(.yml_settings_hash_cores(), 5L)
  expect_identical(Sys.getenv("OMP_NUM_THREADS"), "7")
  expect_identical(Sys.getenv("OPENBLAS_NUM_THREADS"), "11")
})
