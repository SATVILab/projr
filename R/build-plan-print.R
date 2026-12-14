.plan_print <- function(plan) {
  line <- function(...) cat(..., "\n", sep = "")
  show <- function(label, values) {
    if (length(values)) line("  ", label, " ", paste(values, collapse = ", "))
  }
  line(
    if (plan$mode == "dev") "Development" else "Production",
    " build in ",
    plan$project
  )
  if (plan$starter) {
    line("  Create _projr.yml with starter settings.")
  }
  for (key in names(plan$profiles)) {
    source <- if (key == "projr") paste0(" (", plan$profile_source, ")")
    show(paste0(key, " profile", source), plan$profiles[[key]])
  }
  line("  Version ", plan$current %||% "(first build)", " -> ", plan$proposed)
  for (item in plan$recovery) {
    line(.recovery_report(item))
  }
  if (length(plan$recovery)) {
    line(
      "  Inspect with projr_build_recover(). ",
      if (plan$mode == "dev") {
        "Development warns and continues."
      } else {
        "Production asks before continuing and stops unattended."
      }
    )
  }
  show("Pending publication", plan$pending_publications)
  for (problem in plan$blocked) {
    line("  Blocked: ", problem)
  }
  line("  Build tool installation: ", plan$install)
  if (plan$tools_provisional) {
    show("Missing in the current session", plan$tools)
    line("  Check the selected renv library during preparation.")
  } else {
    show("Missing build tools (required before execution)", plan$tools)
  }
  show("Separate analysis library", plan$library)
  show("Missing analysis packages", plan$missing_analysis)
  for (operation in names(plan$packages)) {
    action <- plan$packages[[operation]]
    if (!action$enabled) {
      line("  R package ", operation, " off")
      next
    }
    line(
      "  R package ",
      operation,
      " ",
      action$timing,
      " ",
      action$tool,
      " ",
      action$lockfile,
      if (isTRUE(action$missing)) " (missing)",
      action$issue,
      " (",
      action$failure,
      " on failure)"
    )
    if (operation == "snapshot") {
      if (!is.null(action$offer)) {
        line("    If approved, use renvvv with ", action$offer, " instead.")
      } else if (isTRUE(action$automatic) && action$tool != "renvvv") {
        line("    Automatic fallback because renvvv is unavailable.")
      }
      line("    Preserve the last good lockfile on failure.")
    }
  }
  clean <- plan$clear_staging
  line(
    "  Staging ",
    plan$staging,
    ", ",
    if (isTRUE(clean)) {
      "clear subdirectories except old"
    } else if (!length(clean) || isFALSE(clean)) {
      "retain"
    } else {
      paste("clear by pattern", paste(clean, collapse = ", "))
    }
  )
  if (plan$clear_old_builds) {
    line(
      "    After success, remove ",
      if (plan$mode == "dev") "other" else "all",
      " unprotected version folders under ",
      dirname(plan$staging),
      "."
    )
  }
  if (!plan$docs_collect) {
    line("  Leave documents at native paths.")
    show("Native project output", plan$native_outputs)
  }
  policy <- function(clear) {
    switch(
      clear,
      pre = "clear before execution",
      post = "clear unchanged old files after execution",
      never = "retain"
    )
  }
  for (label in names(plan$directories)) {
    dir <- plan$directories[[label]]
    line("  ", label, " ", dir$final, " (", policy(dir$clear), ")")
    if (dir$staged != dir$final) line("    staged at ", dir$staged)
  }
  for (label in names(plan$files)) {
    files <- plan$files[[label]]
    line(
      "  ",
      label,
      " (",
      policy(files$clear),
      ") ",
      paste(files$paths, collapse = ", ")
    )
    if (length(files$matches)) {
      show("  Recheck matches at build time for", names(files$matches))
    }
    show("  Excluded", files$excluded)
    if (files$output && plan$mode == "dev") {
      line("    Scripts can overwrite these files in place.")
    }
  }
  show("Undeclared root files covered by automatic Git ignores", plan$ignored)
  show("Newly ignored", plan$newly_ignored)
  for (label in names(plan$direct)) {
    line("  Read ", label, " directly from ", plan$direct[[label]])
  }
  for (label in names(plan$sources)) {
    src <- plan$sources[[label]]
    line(
      "  ",
      label,
      " from ",
      src$configured_remote,
      " at ",
      src$requested_version,
      " (",
      src$cue,
      "). ",
      src$action
    )
    show("  Retain", src$present)
    show("  Warning", src$mismatch)
  }
  line("  Steps from ", plan$selection)
  group <- NULL
  for (step in plan$steps) {
    if (!identical(group, step$parallel_group)) {
      group <- step$parallel_group
      if (!is.null(group)) {
        line(
          "    Parallel pipelines (",
          plan$workers,
          " workers, ",
          if (plan$workers > 1L) "concurrent" else "sequential",
          "). Following steps wait for every branch."
        )
      }
    }
    if (!is.null(step$parallel_branch)) {
      line("    Branch ", step$parallel_branch)
    }
    if (step$id != "steps") {
      line(
        "    ",
        step$id,
        if (length(step$reason)) paste0(" (", step$reason, ")")
      )
    }
    show("    Raw", c(step$inputs, step$input_files, step$files))
    show("    Output", c(step$outputs, step$output_files))
    show("    Pre hooks", step$pre)
    scripts <- .parallel_groups(step$engines)
    for (i in seq_along(step$engines)) {
      if (nzchar(scripts[[i]])) {
        if (i == 1L || scripts[[i]] != scripts[[i - 1L]]) {
          line(
            "      Parallel scripts (",
            plan$workers,
            " workers, ",
            if (plan$workers > 1L) "concurrent" else "sequential",
            "). Following steps wait for every branch."
          )
        }
        line("        Branch ", attr(step$engines[[i]], "parallel_branch"))
      }
      line(
        "      ",
        names(step$engines)[i],
        " ",
        if (is.null(step$engines[[i]])) {
          paste(
            "project selection at render time. Local candidates",
            paste(plan$documents, collapse = ", ")
          )
        } else {
          paste(step$engines[[i]], collapse = ", ")
        }
      )
    }
    show("    Post hooks", step$post)
  }
  for (phase in names(plan$hooks)) {
    show(paste(phase, "hooks"), plan$hooks[[phase]])
  }
  line(
    "  Git commits: ",
    if (plan$git$commit) "before and after execution" else "off",
    if (plan$git$push) {
      paste(". Push to", plan$git$target %||% "(upstream required)")
    }
  )
  if (plan$git$readme_check) {
    line("    Check the README commit hook during approved preparation.")
  }
  for (type in names(plan$version_checks)) {
    show(
      paste("Check remote version at build time for", type),
      plan$version_checks[[type]]
    )
  }
  for (key in names(plan$destinations)) {
    dest <- plan$destinations[[key]]
    line(
      "  Publish ",
      paste(dest$labels, collapse = ", "),
      " to ",
      key,
      " ",
      dest$path,
      " (",
      dest$strategy,
      ")"
    )
    line(
      "    Inspect contents at build time. Cue ",
      dest$cue,
      ". ",
      switch(
        dest$strategy,
        cas = "Store missing content and record the new snapshot.",
        `sync-diff` = "Remove files absent from the new payload.",
        `sync-purge` = "If a purge is needed, remove the previous payload before uploading.",
        `upload-missing` = "Upload missing files only.",
        `upload-all` = "Replace matching files."
      )
    )
  }
  line(
    "  Scripts and hooks can make additional changes. Interpreter and dependency checks finish during preparation."
  )
}
