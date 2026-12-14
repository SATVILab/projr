# A container can have a broad affinity mask and a much smaller time quota.
# Check parent cgroups too, since a child may report unlimited CPU time.
.cpu_cgroup_quota <- function(
  membership = "/proc/self/cgroup",
  root = "/sys/fs/cgroup"
) {
  read <- function(path) {
    if (!file.exists(path)) {
      return(character())
    }
    tryCatch(
      suppressWarnings(readLines(path, warn = FALSE)),
      error = function(e) character()
    )
  }
  limits <- numeric()
  for (entry in read(membership)) {
    controller <- sub("^[^:]*:([^:]*):.*$", "\\1", entry)
    if (controller == "") {
      mounts <- root
    } else if ("cpu" %in% strsplit(controller, ",", fixed = TRUE)[[1L]]) {
      mounts <- file.path(root, c("cpu", controller, "cpu,cpuacct"))
    } else {
      next
    }
    path <- sub("^[^:]*:[^:]*:/?", "", entry)
    parts <- strsplit(path, "/", fixed = TRUE)[[1L]]
    if (".." %in% parts) {
      parts <- character()
    }
    for (mount in unique(mounts)) {
      dirs <- mount
      for (part in parts) {
        dirs <- c(dirs, file.path(utils::tail(dirs, 1L), part))
      }
      for (dir in dirs) {
        fields <- if (controller == "") {
          strsplit(read(file.path(dir, "cpu.max")), " ", fixed = TRUE) |>
            unlist()
        } else {
          c(
            read(file.path(dir, "cpu.cfs_quota_us")),
            read(file.path(dir, "cpu.cfs_period_us"))
          )
        }
        values <- suppressWarnings(as.numeric(fields))
        if (length(values) == 2L && all(is.finite(values) & values > 0)) {
          limits <- c(limits, max(1, floor(values[[1L]] / values[[2L]])))
        }
      }
    }
  }
  if (length(limits)) min(limits)
}

.cpu_budget <- function(
  slurm = Sys.getenv("SLURM_CPUS_PER_TASK"),
  affinity = tryCatch(length(ps::ps_get_cpu_affinity()), error = function(e) {
    NULL
  }),
  quota = tryCatch(.cpu_cgroup_quota(), error = function(e) NULL),
  local = tryCatch(ps::ps_cpu_count(), error = function(e) NULL)
) {
  limits <- c(
    SLURM_CPUS_PER_TASK = suppressWarnings(as.numeric(slurm)),
    "cgroup CPU quota" = quota,
    "process CPU affinity" = affinity,
    "logical CPU count" = local
  )
  limits <- limits[is.finite(limits) & limits > 0 & limits == floor(limits)]
  if (!length(limits)) {
    return(c("fallback" = 1))
  }
  limits[which.min(limits)]
}

.build_cpu_check <- function(engines, stages, budget = .cpu_budget()) {
  grouped <- any(nzchar(.parallel_groups(engines))) ||
    any(nzchar(.pipeline_groups(stages)))
  requested <- c(
    settings.parallel.workers = if (grouped) .parallel_settings(),
    settings.hashing.cores = .yml_settings_hash_cores()
  )
  if (all(requested == 1L)) {
    return(invisible(NULL))
  }
  over <- requested[requested > budget]
  if (length(over)) {
    warning(
      paste(names(over), over, sep = " = ", collapse = ", "),
      if (length(over) == 1L) " exceeds" else " exceed",
      " the CPU budget of ",
      unname(budget),
      " (",
      names(budget),
      "). The build will use the configured limits.",
      call. = FALSE
    )
  }
  invisible(NULL)
}
