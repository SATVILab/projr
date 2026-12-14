## Working with this projr analysis

Start with the researcher's working analysis. Prefer configuration that leaves
the original scripts, documents, data paths and working directories intact.

1. **Find the right checkout.** Check `packageVersion("projr")` where the
   analysis runs. Read the [configuration reference](https://satvilab.github.io/projr/articles/config-reference.html)
   before editing YAML. If versions differ, use
   `vignette("config-reference", package = "projr")` or matching source.
   In a compendium, trace inputs from producer to consumer. The root may
   only publish files. Check each member's instructions and configuration.
2. **Check what will run.** Inspect `_projr.yml`, named profiles, local
   overrides and `.projr/config/`. A root file wins over its nested namesake.
   Check always-loaded profiles and inspect `cfg <- projr::projr_yml_get()`
   without printing secrets. Check which selections replace inherited lists,
   especially sources and destinations. Read `build.steps` in order, expanding
   each `pipeline` entry in place. An explicit `dev.steps` replaces that list,
   even when empty. Inherited pipelines skip their pipeline and stage hooks
   in development. Record the active projr, Quarto and renv profiles. They
   can change inputs, rendered content and libraries. Run
   `projr::projr_build_plan("dev")` and `projr::projr_build_plan()` to
   check both modes offline. Read the selected scripts and hooks before
   approving execution. The preview cannot predict everything they do.
3. **Map the original workflow.** Record execution order, renderer working
   directories, downloads and writes. Use directory labels for whole trees
   and `files.raw` or `files.output` for individual files in place. Declare
   a docs directory for reports. Check dev and production hooks separately.
   A dev run can skip production work and still overwrite local files.
4. **Test locally.** Run `projr::projr_yml_check()` and inspect
   `projr::projr_build_check_packages()` in the intended profile. Check
   analysis packages and inputs separately. Installing build tools, preparing
   the study library and recording a lockfile serve different purposes.
   Review existing fetches before running. With `if-empty`, sample inputs
   can block a production fetch after a profile switch. Start with available
   inputs and a minimal `projr::projr_build_dev()` in a suitable working copy.
   For an authorised unattended run, confirm the checkout root and run
   `projr::projr_build_dev(project = ".")` there. This authorises that
   invocation only. Add sourcing if needed. Publish only when authorised.
5. **Verify the result.** Compare inputs, analytical outputs and documents
   separately. Distinguish agreement with a direct run from agreement with
   published results. Check what a fresh checkout can restore and rerun.
   Record skipped work, failed snapshots and any reliance on an existing
   library. Check Git status and ignore rules for files a collaborator
   would miss. Tracked files stay tracked.
   Where supported, keep `settings.git.ignore-undeclared` enabled and exempt
   specific directories or file groups with `ignore-git: false` when needed.

When asked to optimise, measure a baseline first. Consider narrower inputs
and [parallel scripts](https://satvilab.github.io/projr/articles/scripts-and-hooks.html)
with independent writes. Check worker and thread counts against available
CPUs. Keep consumers after producers and compare with sequential results.

Follow the project's conventions for private task notes. Record why a change
was needed, the starting commit, profiles, checks, results and outstanding
uncertainty. In a compendium use its existing snapshot and member paths.
Keep private notes and evidence out of Git and published outputs. Check
ignore and archive selections before writing. Look up older records only
when a specific question needs them. Use only an approved private location
for backups.
