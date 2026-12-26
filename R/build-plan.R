#' Preview a development or production build
#'
#' Show the selected steps, local inputs, paths, changes to files and
#' publication destinations without approving or starting a build. With no
#' configuration file, use the starter settings in memory. The preview stays
#' offline. It cannot predict what user code will do or check remote contents.
#' Package resolution, interpreter probes and verification of cached bytes
#' wait for the approved build.
#'
#' @inheritParams projr_build
#' @inheritParams projr_build_dev
#' @param bump_component A release component, or `"dev"`. Omit to select the
#'   lowest release component in the project's version format.
#' @param project Directory to inspect. Defaults to the current working
#'   directory. Supplying a path here does not approve a build.
#' @return Invisibly, a list of local decisions and pending checks.
#'   Its fields may change as build planning evolves.
#' @seealso [projr_build()], [projr_build_dev()], [projr_build_recover()]
#' @export
#' @examples
#' project <- tempfile()
#' dir.create(project)
#' plan <- projr_build_plan("dev", project = project)
#' unlink(project, recursive = TRUE)
projr_build_plan <- function(
  bump_component,
  args_engine = list(),
  profile = NULL,
  pipeline = NULL,
  archive_github = FALSE,
  archive_local = FALSE,
  always_archive = TRUE,
  clear_output = NULL,
  project = NULL,
  force_stages = FALSE,
  steps = NULL,
  clear_staging = NULL,
  fetch = TRUE
) {
  git_env <- .git_inspection_env()
  on.exit(.set_envvar(git_env), add = TRUE)
  checkout <- .build_checkout(project)
  root <- checkout$root
  old <- setwd(root)
  on.exit(setwd(old), add = TRUE, after = FALSE)
  restore_context <- .template_context_start()
  on.exit(restore_context(), add = TRUE, after = FALSE)
  if (!is.null(profile)) {
    .assert_string(profile, TRUE)
    previous <- .set_envvar(c(PROJR_PROFILE = unname(profile)))
    on.exit(.set_envvar(previous), add = TRUE, after = FALSE)
  }
  steps <- .build_steps(steps, pipeline)
  starter <- if (checkout$needs_config) .build_starter_config(root)
  restore <- .config_scope(.config_live(root, starter))
  on.exit(restore(), add = TRUE, after = FALSE)
  mode <- .pipeline_mode(bump_component)
  restore_env <- .build_env_start(ignore = FALSE, preview = TRUE)
  on.exit(restore_env(), add = TRUE, after = FALSE)
  config <- .config_live(root, starter)
  if (!is.null(steps)) {
    config$steps[[mode]] <- steps
  }
  restore()
  restore <- .config_scope(config)
  bump_component <- .build_output_get_bump_component(bump_component)
  projr_yml_check()
  versions <- .build_versions(bump_component)
  production <- versions$output_run
  Sys.setenv(PROJR_BUILD_VERSION = .version_v_add(versions$proposed))
  if (!production && !is.null(clear_output)) {
    stop("clear_output applies to production builds.", call. = FALSE)
  }
  if (production && !is.null(clear_staging)) {
    stop("clear_staging applies to development builds.", call. = FALSE)
  }
  clear <- .build_get_clear_output(clear_output, production)
  clean <- .build_get_clear_staging(clear_staging, production)
  if (production && !isTRUE(fetch)) {
    stop("fetch is a development override.", call. = FALSE)
  }
  .build_fetch_check(fetch)
  sources <- .build_sources(fetch)
  direct <- .source_direct_inputs(sources, production)
  config$direct_inputs <- unlist(lapply(direct, `[[`, "dirs"), use.names = TRUE)
  sources <- Filter(Negate(.source_is_direct), sources)
  restore()
  restore <- .config_scope(config)

  pipeline_plan <- .pipeline_plan(mode)
  quarto <- .build_quarto_override(args_engine)
  stages <- .stage_plan(
    pipeline_plan,
    quarto,
    inspect_quarto = FALSE,
    sources = sources
  )
  forced <- .stage_forced(stages, force_stages)
  engines <- .build_planned_engines(
    stages,
    steps,
    bump_component,
    NULL,
    quarto,
    inspect_quarto = FALSE
  )
  args <- .build_args_by_engine(engines, args_engine)
  config$quarto_output <- .quarto_output_override(args[["quarto_project"]])
  restore()
  restore <- .config_scope(config)
  profiles <- .build_quarto_profiles(names(engines), args)
  config$files_excluded <- .build_files_preflight(
    engines,
    stages,
    !production,
    args,
    readme = .build_readme_rmd_render_check(production),
    inspect_quarto = FALSE
  )$excluded
  restore()
  restore <- .config_scope(config)
  .build_check_writable_paths(clear)
  if (length(config$direct_inputs)) {
    .build_check_direct_write_paths(
      config$direct_inputs,
      clear,
      stages,
      engines
    )
  }
  .build_include_check_config()
  .dest_check_overlap(
    bump_component,
    archive_github,
    archive_local,
    always_archive
  )
  git <- .build_git_check(production)
  push <- git && .yml_git_get_push(NULL)
  destinations <- if (production) {
    .dest_send_plan(
      bump_component,
      archive_github,
      archive_local,
      always_archive
    )
  }
  # Use the selected lockfile without activating the library or executing startup code.
  renv <- .profile_renv_resolve()
  if (
    !is.null(renv$profile) && (renv$configured || .renv_project_has_renv(root))
  ) {
    old_renv <- .set_envvar(c(RENV_PROFILE = renv$profile))
    on.exit(.set_envvar(old_renv), add = TRUE, after = FALSE)
  }
  requirements <- .build_package_plan(
    production,
    engines,
    sources,
    profiles,
    bump_component,
    always_archive,
    stages = stages
  )
  documents <- .build_document_sources(
    engines,
    profiles[["quarto_project"]],
    inspect_quarto = FALSE
  )
  projects <- intersect(names(engines), c("quarto_project", "bookdown"))
  blocked <- .plan_blockers(
    versions,
    engines,
    documents,
    sources,
    requirements,
    destinations
  )
  recovery <- .build_unresolved(.build_recovery_inspect(root))
  pending_root <- .pub_pending_root()
  pending <- list.dirs(
    pending_root,
    full.names = FALSE,
    recursive = FALSE
  )
  pending <- pending[file.exists(file.path(
    pending_root,
    pending,
    "publication.json"
  ))]
  generated <- .ignore_auto_document_outputs(
    .ignore_auto_documents(documents),
    preview = TRUE
  )
  ignore <- .ignore_undeclared(.ignore_auto_ext_paths("git"), generated)
  r <- .interpreter_settings("r")
  selected <- if (!is.null(steps)) {
    "argument"
  } else if (!production && !is.null(config$merged$dev[["steps"]])) {
    "dev.steps"
  } else if (!is.null(config$merged$build[["steps"]])) {
    "build.steps"
  } else {
    "automatic discovery"
  }
  plan <- list(
    project = root,
    starter = checkout$needs_config,
    mode = mode,
    bump = bump_component,
    current = versions$current,
    proposed = .version_v_add(versions$proposed),
    profiles = list(
      projr = config$profiles,
      quarto = if (length(profiles)) {
        unique(unlist(profiles, use.names = FALSE))
      } else {
        .env_profile_get_quarto()
      },
      renv = renv$profile
    ),
    recovery = recovery,
    pending_publications = pending,
    blocked = unique(blocked),
    install = .build_install_policy(),
    packages = .plan_packages(production),
    profile_source = if (!is.null(profile)) {
      "argument"
    } else {
      .profile_get_source()
    },
    library = requirements$library,
    missing_analysis = requirements$missing_analysis,
    tools_provisional = is.null(requirements$library) &&
      (!is.null(renv$profile) || .renv_project_has_renv(root)),
    tools = c(
      requirements$missing_tools,
      if (isTRUE(requirements$missing_uv)) "uv"
    ),
    staging = as.character(.dir_get_staging(profile = NULL)),
    clear_staging = clean,
    clear_old_builds = production || .yml_dev_get_clear_old_builds(NULL),
    clear_output = clear,
    docs_collect = .build_docs_collect(),
    native_outputs = if (!.build_docs_collect()) {
      unlist(
        lapply(projects, function(engine) {
          .build_native_project_output(engine, args[[engine]])
        }),
        use.names = FALSE
      )
    },
    documents = .path_force_rel(documents, root),
    directories = .plan_directories(clear),
    files = .plan_files(clear),
    ignored = ignore,
    newly_ignored = if (.git_repo_check_exists()) .ignore_visible(ignore),
    direct = config$direct_inputs,
    sources = .plan_sources(sources),
    selection = selected,
    steps = .plan_steps(stages, engines, mode, forced, r$session, clear),
    workers = .parallel_settings(),
    hooks = lapply(
      stats::setNames(.hook_phases, .hook_phases),
      .build_hooks_paths,
      !production
    ),
    git = list(
      commit = git,
      # Comparing a tracked README can run a configured Git clean filter.
      readme_check = git &&
        isFALSE(.yml_build_get(NULL)[["readme"]]) &&
        .git_system_get() == "git" &&
        file.exists(.path_get("README.md")),
      push = push,
      target = if (push) {
        tryCatch(.git_publication_target()$tracking, error = function(e) NULL)
      }
    ),
    version_checks = if (production) {
      .build_version_targets(
        bump_component,
        archive_github,
        archive_local,
        always_archive
      )$selected
    },
    destinations = lapply(destinations, .plan_destination)
  )
  .plan_print(plan)
  invisible(plan)
}

# Report prerequisites separately from malformed selections. A valid plan
# can still require a tool installation or an upstream branch.
.plan_blockers <- function(
  versions,
  engines,
  documents,
  sources,
  requirements,
  destinations
) {
  production <- versions$output_run
  check <- function(expr) {
    tryCatch(
      {
        force(expr)
        NULL
      },
      error = conditionMessage
    )
  }
  c(
    requirements$blocked,
    if (file.exists(.build_lock_path(.path_get()))) {
      "This checkout has a build lock."
    },
    if (production) {
      check(.buildlog_new_record_path(.version_v_add(versions$release$desc[[
        "success"
      ]])))
    },
    check(.interpreter_check(
      as.character(getRversion()),
      .interpreter_settings("r"),
      "Calling R"
    )),
    check(.build_renv_profile_validate()),
    check(.build_docs_check(engines, documents)),
    check(.yml_hooks_check_exist(NULL, if (production) "build" else "dev")),
    check(.build_git_preflight(production)),
    check(.build_check_restrictions(production)),
    if (production) {
      check(.build_git_check_build_record_ignored(
        TRUE,
        versions$release$desc[["run"]]
      ))
    },
    check(.build_files_preflight_raw(sources, production)),
    if (!is.null(.interpreter_settings("r")$path)) {
      path <- .path_get(path.expand(.interpreter_settings("r")$path))
      if (dir.exists(path) || file.access(path, 1L) != 0L) {
        "No executable Rscript at settings.r.path."
      }
    },
    check(.build_env_check(production)),
    check(.source_check_download_tokens(sources)),
    unlist(
      lapply(destinations, function(dest) {
        if (identical(dest$target$transport, "zenodo")) {
          return(check(.dest_github_check_auth(dest$target, dest$title)))
        }
        if (dest$type == "s3") {
          profile <- .yml_remote_definition("s3", dest$title)[["aws-profile"]]
          if (!is.null(profile)) check(.s3_profile_credentials(profile))
        }
      }),
      use.names = FALSE
    )
  )
}

.plan_directories <- function(clear) {
  labels <- names(.yml_dir_get(NULL))
  cleared <- .yml_dir_get_label_clear(NULL)
  lapply(stats::setNames(labels, labels), function(label) {
    path <- function(staged) {
      as.character(projr_path_get_dir(
        label,
        staged = staged,
        create = FALSE,
        format = "absolute"
      ))
    }
    list(
      final = path(FALSE),
      staged = path(TRUE),
      clear = if (label %in% cleared) clear else "never"
    )
  })
}

.plan_files <- function(clear) {
  groups <- .build_file_groups("raw")
  configured <- .yml_files_get()
  lapply(stats::setNames(names(groups), names(groups)), function(label) {
    group <- groups[[label]]
    present <- .build_files_present(unname(group$paths))
    output <- .files_class(label) == "output"
    list(
      paths = group$paths,
      present = present,
      matches = group$matches,
      excluded = union(
        setdiff(configured[[label]]$paths, group$paths),
        if (length(group$matches)) {
          .files_list(
            names(group$matches),
            .files_protected(NULL),
            excluded = TRUE
          )
        }
      ),
      output = output,
      clear = if (output) clear else "never"
    )
  })
}

.plan_sources <- function(sources) {
  decisions <- .source_reuse(sources)
  for (label in names(decisions)) {
    d <- decisions[[label]]
    ref <- d$configured_remote
    source <- sources[[ref]]
    d$action <- switch(
      d$cue,
      never = "Skip lookup and transfer.",
      always = "Fetch.",
      `if-empty` = if (.source_present(source, ref, label, d$present)) {
        "Already present. Skip fetch."
      } else if (length(d$missing)) {
        paste("Fetch missing files", paste(d$missing, collapse = ", "))
      } else if (length(.yml_files_get()[[label]]$matches)) {
        "Check additional matches at build time."
      } else {
        "Currently empty. Fetch."
      },
      "Check for changes at build time."
    )
    decisions[[label]] <- d
  }
  decisions
}

.plan_destination <- function(dest) {
  target <- dest$target
  list(
    labels = c(dest$labels, dest$release_items),
    structure = target$structure,
    path = switch(
      dest$type,
      local = target$path,
      github = paste(
        c(
          target$repo %||% "configured repository",
          target$title,
          target$prefix
        ),
        collapse = " / "
      ),
      paste(c(target$bucket %||% target$repo, target$prefix), collapse = "/")
    ),
    strategy = if (identical(target$structure, "cas")) {
      "cas"
    } else {
      target$send$strategy
    },
    cue = target$send$cue
  )
}

.plan_steps <- function(stages, engines, mode, forced, session, clear) {
  if (!length(stages)) {
    return(list(list(id = "steps", engines = engines)))
  }
  records <- .stage_state(mode)$records
  lapply(stages, function(stage) {
    if (!stage$barrier) {
      stage$reason <- .stage_run_reason(
        stage,
        stage$id %in% forced,
        identical(session, "shared"),
        clear == "post"
      )
      if (is.null(stage$reason)) {
        stage$reason <- if (any(!names(stage$engines) %in% c("r", "python"))) {
          "collect document outputs after rendering"
        } else if (is.null(records[[stage$id]])) {
          "no successful record"
        } else {
          "reuse only if the signature and existing outputs still match"
        }
      }
    }
    stage[intersect(
      names(stage),
      c(
        "id",
        "engines",
        "pre",
        "post",
        "inputs",
        "outputs",
        "files",
        "input_files",
        "output_files",
        "reason",
        "parallel_group",
        "parallel_branch"
      )
    )]
  })
}

.plan_packages <- function(production) {
  settings <- .packages_settings()
  policy <- settings[["must-work"]]
  lapply(stats::setNames(names(policy), names(policy)), function(operation) {
    if (!.packages_enabled(operation, production)) {
      return(list(enabled = FALSE))
    }
    snapshot <- operation == "snapshot"
    tool <- tryCatch(.packages_tool(operation), error = identity)
    if (inherits(tool, "error")) {
      return(list(
        enabled = TRUE,
        issue = conditionMessage(tool),
        failure = if (isTRUE(policy[[operation]])) "stop" else "warn"
      ))
    }
    target <- if (operation != "install") .packages_snapshot_target(tool)
    conditional <- snapshot &&
      settings$tool == "auto" &&
      tool != "renvvv" &&
      !is.null(.packages_snapshot_offer(.build_install_policy()))
    list(
      enabled = TRUE,
      tool = tool,
      lockfile = target,
      timing = if (snapshot) settings$snapshot else "pre",
      mode = settings[[operation]],
      must_work = policy[[operation]],
      failure = if (isTRUE(policy[[operation]])) "stop" else "warn",
      offer = if (conditional) .packages_snapshot_target("renvvv"),
      automatic = settings$tool == "auto",
      missing = operation == "restore" && !file.exists(.path_get(target))
    )
  })
}
