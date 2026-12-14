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
  checkout <- .build_checkout(project)
  root <- checkout$root
  old <- setwd(root)
  on.exit(setwd(old))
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
  bump_component <- .build_output_get_bump_component(bump_component)
  mode <- .pipeline_mode(bump_component)
  restore_env <- .build_env_start(ignore = FALSE)
  on.exit(restore_env(), add = TRUE, after = FALSE)
  config <- .config_live(root, starter)
  if (!is.null(steps)) {
    config$steps[[mode]] <- steps
  }
  restore()
  restore <- .config_scope(config)
  projr_yml_check()
  versions <- .build_versions(bump_component)
  production <- versions$output_run
  Sys.setenv(PROJR_BUILD_VERSION = .version_v_add(versions$proposed))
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
  profiles <- .build_quarto_profiles(names(engines), args)
  config$files_excluded <- .build_files_preflight(
    engines,
    stages,
    !production,
    args,
    readme = .build_readme_rmd_render_check(production),
    inspect_quarto = FALSE
  )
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
  requirements <- .build_package_plan(
    production,
    engines,
    sources,
    profiles,
    bump_component,
    always_archive,
    stages = stages
  )
  blocked <- .plan_blockers(
    versions,
    engines,
    sources,
    requirements,
    destinations
  )
  recovery <- .build_unresolved(.build_recovery_inspect(root))
  pending <- list.dirs(
    .pub_pending_root(),
    full.names = FALSE,
    recursive = FALSE
  )
  ignore <- .ignore_auto_ext_paths("git")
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
      renv = .profile_renv_resolve()$profile
    ),
    recovery = recovery,
    pending_publications = pending,
    blocked = blocked,
    install = .build_install_policy(),
    tools = c(requirements$missing, if (isTRUE(requirements$missing_uv)) "uv"),
    staging = as.character(.dir_get_staging(profile = NULL)),
    clear_staging = clean,
    clear_output = clear,
    docs_collect = .build_docs_collect(),
    directories = .plan_directories(clear),
    files = .plan_files(clear),
    ignored = ignore,
    newly_ignored = .ignore_visible(ignore),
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
      push = push,
      target = if (push) {
        tryCatch(.git_publication_target()$tracking, error = function(e) NULL)
      }
    ),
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
    check(.build_docs_check(engines)),
    check(.yml_hooks_check_exist(NULL, if (production) "build" else "dev")),
    check(.build_git_preflight(production)),
    check(.build_env_check(production)),
    check(.source_check_download_tokens(sources)),
    unlist(
      lapply(destinations, function(dest) {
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
  groups <- .yml_files_get()
  lapply(stats::setNames(names(groups), names(groups)), function(label) {
    group <- groups[[label]]
    present <- .build_files_present(unname(group$paths))
    output <- .files_class(label) == "output"
    list(
      paths = group$paths,
      present = present,
      matches = group$matches,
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
    path = target$path %||% target$prefix %||% target$title,
    strategy = target$send$strategy,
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
        stage$reason <- if (is.null(records[[stage$id]])) {
          "no successful record"
        } else {
          "reuse only if the signature and outputs still match, otherwise rerun"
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
