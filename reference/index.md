# Package index

## Core workflow

Main functions for project workflow

- [`projr_init_github()`](https://satvilab.github.io/projr/reference/projr_init.md)
  [`projr_init()`](https://satvilab.github.io/projr/reference/projr_init.md)
  [`projr_init_full()`](https://satvilab.github.io/projr/reference/projr_init.md)
  [`projr_init_all()`](https://satvilab.github.io/projr/reference/projr_init.md)
  [`projr_init_renv()`](https://satvilab.github.io/projr/reference/projr_init.md)
  [`projr_init_cite()`](https://satvilab.github.io/projr/reference/projr_init.md)
  [`projr_init_git()`](https://satvilab.github.io/projr/reference/projr_init.md)
  [`projr_init_license()`](https://satvilab.github.io/projr/reference/projr_init.md)
  [`projr_init_ignore()`](https://satvilab.github.io/projr/reference/projr_init.md)
  : Initialize a projr project
- [`projr_build()`](https://satvilab.github.io/projr/reference/projr_build.md)
  [`projr_build_major()`](https://satvilab.github.io/projr/reference/projr_build.md)
  [`projr_build_minor()`](https://satvilab.github.io/projr/reference/projr_build.md)
  [`projr_build_patch()`](https://satvilab.github.io/projr/reference/projr_build.md)
  : Build project to output
- [`projr_build_dev()`](https://satvilab.github.io/projr/reference/projr_build_dev.md)
  : Build dev project
- [`projr_build_unlock()`](https://satvilab.github.io/projr/reference/projr_build_unlock.md)
  : Inspect or remove a checkout's build lock
- [`projr_build_recover()`](https://satvilab.github.io/projr/reference/projr_build_recover.md)
  : Inspect or recover an interrupted production build
- [`projr_publish_retry()`](https://satvilab.github.io/projr/reference/projr_publish_retry.md)
  : Retry publication of a pushed build
- [`projr_remote_prune()`](https://satvilab.github.io/projr/reference/projr_remote_prune.md)
  : Preview or apply retention for a local archive
- [`projr_reconcile()`](https://satvilab.github.io/projr/reference/projr_reconcile.md)
  : Reconcile projr bookkeeping after a Git merge
- [`projr_build_check_packages()`](https://satvilab.github.io/projr/reference/projr_build_check_packages.md)
  : Check if required packages for build are available
- [`projr_comp_clone()`](https://satvilab.github.io/projr/reference/projr_comp_clone.md)
  [`projr_comp_run()`](https://satvilab.github.io/projr/reference/projr_comp_clone.md)
  : Clone and build the projects of a compendium
- [`projr_uv_install()`](https://satvilab.github.io/projr/reference/projr_uv_install.md)
  : Install uv for projr
- [`projr_cache_clear()`](https://satvilab.github.io/projr/reference/projr_cache_clear.md)
  : Clear projr's user cache
- [`projr_init_hf()`](https://satvilab.github.io/projr/reference/projr_init_hf.md)
  : Set up Hugging Face repositories and buckets for publishing
- [`projr_get()`](https://satvilab.github.io/projr/reference/projr_get.md)
  [`projr_get_local()`](https://satvilab.github.io/projr/reference/projr_get.md)
  [`projr_get_github()`](https://satvilab.github.io/projr/reference/projr_get.md)
  : Download directories from another projr analysis
- [`projr_get_check()`](https://satvilab.github.io/projr/reference/projr_get_check.md)
  : Check whether directories can be retrieved from a source
- [`projr_source()`](https://satvilab.github.io/projr/reference/projr_source.md)
  : Fetch raw inputs from their sources
- [`projr_restore()`](https://satvilab.github.io/projr/reference/projr_restore.md)
  : Restore the files used by a checked-out build
- [`projr_restore_check()`](https://satvilab.github.io/projr/reference/projr_restore_check.md)
  : Check whether recorded raw inputs for a build can be restored
- [`projr_reproduce()`](https://satvilab.github.io/projr/reference/projr_reproduce.md)
  : Rebuild an analysis and compare its files with a completed build
- [`projr_restore_repo()`](https://satvilab.github.io/projr/reference/projr_restore_repo.md)
  [`projr_restore_repo_wd()`](https://satvilab.github.io/projr/reference/projr_restore_repo.md)
  : Clone a project and fetch its directories
- [`projr_content_update()`](https://satvilab.github.io/projr/reference/projr_content_update.md)
  : Restore project artefact directories

## Path helpers

Functions for getting project paths

- [`projr_path_get()`](https://satvilab.github.io/projr/reference/projr_path_get.md)
  : Return path
- [`projr_path_get_dir()`](https://satvilab.github.io/projr/reference/projr_path_get_dir.md)
  : Return path to profile-specific directory
- [`projr_path_get_files()`](https://satvilab.github.io/projr/reference/projr_path_get_files.md)
  : Look up the paths declared for a file group
- [`projr_path_get_staging_dir()`](https://satvilab.github.io/projr/reference/projr_path_get_staging.md)
  [`projr_path_get_staging()`](https://satvilab.github.io/projr/reference/projr_path_get_staging.md)
  : Get the staging path for the current build
- [`projr_path_allow()`](https://satvilab.github.io/projr/reference/projr_path_allow.md)
  [`projr_path_allow_get()`](https://satvilab.github.io/projr/reference/projr_path_allow.md)
  [`projr_path_allow_rm()`](https://satvilab.github.io/projr/reference/projr_path_allow.md)
  : Allow projr to write outside a checkout

## Initialisation helpers

Helper functions for project initialisation

- [`projr_agentsmd_add_projify()`](https://satvilab.github.io/projr/reference/projr_agentsmd_add_projify.md)
  : Add projr guidance to a research project's AGENTS.md
- [`projr_init_compendium()`](https://satvilab.github.io/projr/reference/projr_init_compendium.md)
  : Initialize a compendium
- [`projr_init_workspace()`](https://satvilab.github.io/projr/reference/projr_init_workspace.md)
  : Initialize a VS Code workspace
- [`projr_init_devcontainer()`](https://satvilab.github.io/projr/reference/projr_init_devcontainer.md)
  : Initialize an R devcontainer
- [`projr_devcontainer_add_codespace()`](https://satvilab.github.io/projr/reference/projr_devcontainer_add_codespace.md)
  [`projr_devcontainer_update_codespace()`](https://satvilab.github.io/projr/reference/projr_devcontainer_add_codespace.md)
  : Add or update repository permissions for new GitHub Codespaces
- [`projr_devcontainer_auth_forward()`](https://satvilab.github.io/projr/reference/projr_devcontainer_auth_forward.md)
  : Forward local auth token environment variables into a devcontainer
- [`projr_init_gha()`](https://satvilab.github.io/projr/reference/projr_init_gha.md)
  : Initialize a GitHub Actions workflow
- [`projr_init_github()`](https://satvilab.github.io/projr/reference/projr_init.md)
  [`projr_init()`](https://satvilab.github.io/projr/reference/projr_init.md)
  [`projr_init_full()`](https://satvilab.github.io/projr/reference/projr_init.md)
  [`projr_init_all()`](https://satvilab.github.io/projr/reference/projr_init.md)
  [`projr_init_renv()`](https://satvilab.github.io/projr/reference/projr_init.md)
  [`projr_init_cite()`](https://satvilab.github.io/projr/reference/projr_init.md)
  [`projr_init_git()`](https://satvilab.github.io/projr/reference/projr_init.md)
  [`projr_init_license()`](https://satvilab.github.io/projr/reference/projr_init.md)
  [`projr_init_ignore()`](https://satvilab.github.io/projr/reference/projr_init.md)
  : Initialize a projr project
- [`projr_init_renviron()`](https://satvilab.github.io/projr/reference/projr_init_renviron.md)
  : Preview environment variables for projr setup

## Version management

Functions for managing project versions

- [`projr_version_get()`](https://satvilab.github.io/projr/reference/projr_version_get.md)
  : Returns project version
- [`projr_version_set()`](https://satvilab.github.io/projr/reference/projr_version_set.md)
  : Set Project Version

## Manifest queries

Compare files and versions recorded in the current checkout.

- [`projr_manifest_changes()`](https://satvilab.github.io/projr/reference/projr_manifest_query.md)
  [`projr_manifest_range()`](https://satvilab.github.io/projr/reference/projr_manifest_query.md)
  [`projr_manifest_last_change()`](https://satvilab.github.io/projr/reference/projr_manifest_query.md)
  : Query Files Changed Between Versions
- [`projr_manifest_file_last_change()`](https://satvilab.github.io/projr/reference/projr_manifest_file_query.md)
  [`projr_manifest_file_changed()`](https://satvilab.github.io/projr/reference/projr_manifest_file_query.md)
  [`projr_manifest_file_history()`](https://satvilab.github.io/projr/reference/projr_manifest_file_query.md)
  [`projr_manifest_file_first()`](https://satvilab.github.io/projr/reference/projr_manifest_file_query.md)
  : Query When a Specific File Last Changed

## YAML configuration

Functions for managing \_projr.yml configuration

- [`projr_yml_get()`](https://satvilab.github.io/projr/reference/projr_yml_get.md)
  : Read project settings

- [`projr_yml_check()`](https://satvilab.github.io/projr/reference/projr_yml_check.md)
  :

  Check active `projr` settings.

- [`projr_yml_git_set()`](https://satvilab.github.io/projr/reference/yml-git.md)
  [`projr_yml_git_set_default()`](https://satvilab.github.io/projr/reference/yml-git.md)
  : Set Git options

- [`projr_yml_renv_set()`](https://satvilab.github.io/projr/reference/yml-renv.md)
  : Set renv snapshot options

- [`projr_yml_cite_set()`](https://satvilab.github.io/projr/reference/yml-cite.md)
  [`projr_yml_cite_set_default()`](https://satvilab.github.io/projr/reference/yml-cite.md)
  : Set citation options

- [`projr_yml_dir_path_set()`](https://satvilab.github.io/projr/reference/yml-dir-path.md)
  [`projr_yml_dir_path_rm()`](https://satvilab.github.io/projr/reference/yml-dir-path.md)
  : Set directory path

- [`projr_yml_dir_license_set()`](https://satvilab.github.io/projr/reference/projr_yml_dir_license_set.md)
  : Set license for a directory

- [`projr_yml_dir_license_get()`](https://satvilab.github.io/projr/reference/projr_yml_dir_license_get.md)
  : Get license configuration for a directory

- [`projr_yml_dir_license_rm()`](https://satvilab.github.io/projr/reference/projr_yml_dir_license_rm.md)
  : Remove license configuration for a directory

- [`projr_yml_dir_license_update()`](https://satvilab.github.io/projr/reference/projr_yml_dir_license_update.md)
  : Update LICENSE files with current DESCRIPTION authors

- [`projr_yml_remote_add_local()`](https://satvilab.github.io/projr/reference/projr_yml_remote_add.md)
  [`projr_yml_remote_add_github()`](https://satvilab.github.io/projr/reference/projr_yml_remote_add.md)
  [`projr_yml_remote_add_s3()`](https://satvilab.github.io/projr/reference/projr_yml_remote_add.md)
  [`projr_yml_remote_add_hf()`](https://satvilab.github.io/projr/reference/projr_yml_remote_add.md)
  : Register a remote

- [`projr_yml_remote_add_url()`](https://satvilab.github.io/projr/reference/projr_yml_remote_add_url.md)
  [`projr_yml_remote_add_zenodo()`](https://satvilab.github.io/projr/reference/projr_yml_remote_add_url.md)
  [`projr_yml_remote_add_project()`](https://satvilab.github.io/projr/reference/projr_yml_remote_add_url.md)
  : Register a read-only source

- [`projr_yml_dest_add()`](https://satvilab.github.io/projr/reference/projr_yml_select_remote.md)
  [`projr_yml_source_add()`](https://satvilab.github.io/projr/reference/projr_yml_select_remote.md)
  : Select a registered remote for publishing or as a source

- [`projr_yml_dest_add_github()`](https://satvilab.github.io/projr/reference/projr_yml_dest_add_github.md)
  : Add a GitHub release as a destination

- [`projr_yml_dest_add_local()`](https://satvilab.github.io/projr/reference/projr_yml_dest_add.md)
  : Add a local directory as a destination

- [`projr_yml_dest_add_s3()`](https://satvilab.github.io/projr/reference/projr_yml_dest_add_s3.md)
  : Add an S3-compatible bucket as a destination

- [`projr_yml_dest_add_hf()`](https://satvilab.github.io/projr/reference/projr_yml_dest_add_hf.md)
  : Add a Hugging Face Hub repository or bucket as a destination

- [`projr_yml_par_add()`](https://satvilab.github.io/projr/reference/projr_yml_par_add.md)
  :

  Add the `parameters` key

- [`projr_yml_script_add()`](https://satvilab.github.io/projr/reference/yml-script.md)
  [`projr_yml_script_rm()`](https://satvilab.github.io/projr/reference/yml-script.md)
  [`projr_yml_script_rm_all()`](https://satvilab.github.io/projr/reference/yml-script.md)
  [`projr_yml_script_add_pre()`](https://satvilab.github.io/projr/reference/yml-script.md)
  [`projr_yml_script_add_post()`](https://satvilab.github.io/projr/reference/yml-script.md)
  : Deprecated build script helpers

- [`projr_yml_hooks_add()`](https://satvilab.github.io/projr/reference/yml-hooks.md)
  [`projr_yml_hooks_rm_all()`](https://satvilab.github.io/projr/reference/yml-hooks.md)
  [`projr_yml_hooks_add_pre()`](https://satvilab.github.io/projr/reference/yml-hooks.md)
  [`projr_yml_hooks_add_post()`](https://satvilab.github.io/projr/reference/yml-hooks.md)
  : Build hook-related functions

- [`projr_yml_restrictions_set()`](https://satvilab.github.io/projr/reference/yml-restrictions.md)
  : Set restrictions for production builds

- [`projr_license_create_manual()`](https://satvilab.github.io/projr/reference/projr_license_create_manual.md)
  : Manually create LICENSE files without YAML configuration

## Profile management

Functions for managing project profiles

- [`projr_profile_create()`](https://satvilab.github.io/projr/reference/projr_profile_create.md)
  : Add projr profile file
- [`projr_profile_delete()`](https://satvilab.github.io/projr/reference/projr_profile_delete.md)
  : Delete a projr profile from \_projr.yml
- [`projr_profile_get()`](https://satvilab.github.io/projr/reference/projr_profile_get.md)
  : Get active projr profile

## Parameters

Functions for managing project parameters

- [`projr_par_get()`](https://satvilab.github.io/projr/reference/projr_par_get.md)
  [`projr_param_get()`](https://satvilab.github.io/projr/reference/projr_par_get.md)
  : Get project parameters

## Environment management

Functions for managing environment variables

- [`projr_env_set()`](https://satvilab.github.io/projr/reference/projr_env_set.md)
  : Set environment variables from files

## Git ignore management

Functions for managing .gitignore and .Rbuildignore

- [`projr_ignore()`](https://satvilab.github.io/projr/reference/projr_ignore.md)
  [`projr_ignore_dir()`](https://satvilab.github.io/projr/reference/projr_ignore.md)
  [`projr_ignore_file()`](https://satvilab.github.io/projr/reference/projr_ignore.md)
  [`projr_ignore_file_git()`](https://satvilab.github.io/projr/reference/projr_ignore.md)
  [`projr_ignore_dir_git()`](https://satvilab.github.io/projr/reference/projr_ignore.md)
  [`projr_ignore_file_rbuild()`](https://satvilab.github.io/projr/reference/projr_ignore.md)
  [`projr_ignore_dir_rbuild()`](https://satvilab.github.io/projr/reference/projr_ignore.md)
  :

  Manually Ignore Files or Directories in `.gitignore` and
  `.Rbuildignore`

- [`projr_ignore_auto()`](https://satvilab.github.io/projr/reference/projr_ignore_auto.md)
  :

  Update `.gitignore` and `.Rbuildignore` with projr-managed ignores

- [`projr_unignore_manual()`](https://satvilab.github.io/projr/reference/projr_unignore_manual.md)
  [`projr_unignore_manual_dir()`](https://satvilab.github.io/projr/reference/projr_unignore_manual.md)
  [`projr_unignore_manual_file()`](https://satvilab.github.io/projr/reference/projr_unignore_manual.md)
  [`projr_unignore_manual_file_git()`](https://satvilab.github.io/projr/reference/projr_unignore_manual.md)
  [`projr_unignore_manual_dir_git()`](https://satvilab.github.io/projr/reference/projr_unignore_manual.md)
  [`projr_unignore_manual_file_rbuild()`](https://satvilab.github.io/projr/reference/projr_unignore_manual.md)
  [`projr_unignore_manual_dir_rbuild()`](https://satvilab.github.io/projr/reference/projr_unignore_manual.md)
  :

  Manually Unignore Files or Directories in `.gitignore` and
  `.Rbuildignore`

## renv helpers

Functions for managing renv dependencies

- [`projr_renv_restore()`](https://satvilab.github.io/projr/reference/projr_renv_restore.md)
  [`projr_renv_update()`](https://satvilab.github.io/projr/reference/projr_renv_restore.md)
  [`projr_renv_restore_and_update()`](https://satvilab.github.io/projr/reference/projr_renv_restore.md)
  : Restore or Update renv Lockfile Packages
- [`projr_renv_test()`](https://satvilab.github.io/projr/reference/projr_renv_test.md)
  : Test renv restore

## Data helpers

Functions for managing project data

- [`projr_use_data()`](https://satvilab.github.io/projr/reference/projr_use_data.md)
  : Save package datasets

## Authentication

Store and check tokens for GitHub, Hugging Face and Zenodo

- [`projr_auth_gh()`](https://satvilab.github.io/projr/reference/projr_auth.md)
  [`projr_auth_hf()`](https://satvilab.github.io/projr/reference/projr_auth.md)
  [`projr_auth_zenodo()`](https://satvilab.github.io/projr/reference/projr_auth.md)
  [`projr_auth_status()`](https://satvilab.github.io/projr/reference/projr_auth.md)
  : Configure remote authentication tokens

## GitHub helpers

Functions for GitHub integration

- [`projr_instr_auth_github()`](https://satvilab.github.io/projr/reference/instr_auth.md)
  : Two-minutes or less authorisation instructions

## Changelog

Functions for managing changelog

- [`projr_cat_changelog()`](https://satvilab.github.io/projr/reference/cat.md)
  : Cat useful information
- [`projr_changelog()`](https://satvilab.github.io/projr/reference/projr_changelog.md)
  : Generate the project changelog

## Build logging

Functions for managing build logs

- [`projr_buildlog()`](https://satvilab.github.io/projr/reference/projr_buildlog.md)
  : Read a recorded production build
- [`projr_buildlog_render()`](https://satvilab.github.io/projr/reference/projr_buildlog_render.md)
  : Render recorded production build history
- [`projr_log_clear()`](https://satvilab.github.io/projr/reference/projr_log_clear.md)
  : Clear build logs
- [`projr_log_view()`](https://satvilab.github.io/projr/reference/projr_log_view.md)
  : View build log (last n lines)

## Internal utilities

Internal helper functions (not exported)

- [`.yml_get()`](https://satvilab.github.io/projr/reference/dot-yml_get.md)
  : Read project settings without validation

- [`projr_profile_create_local()`](https://satvilab.github.io/projr/reference/projr_profile_create_local.md)
  :

  Create a local `projr` profile

- [`projr_profile_delete_local()`](https://satvilab.github.io/projr/reference/projr_profile_delete_local.md)
  :

  Delete local `projr` settings file.
