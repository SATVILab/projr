# Render recorded production build history

Generate Markdown from the stored build records. With no version,
include available legacy history after the JSON records.

## Usage

``` r
projr_buildlog_render(version = NULL)
```

## Arguments

- version:

  Character. Build version, optionally prefixed with `v`. The default
  renders the full history.

## Value

A character vector of Markdown lines.

## Examples

``` r
# A minimal project in the temporary directory
dir <- file.path(tempdir(), "projr-example-buildlog-render")
dir.create(dir)
old_wd <- setwd(dir)
writeLines(
  c(
    "directories:",
    "  output:",
    "    path: _output",
    "build:",
    "  git: false"
  ),
  "_projr.yml"
)
writeLines(
  'writeLines("result", projr::projr_path_get("output", "result.txt"))',
  "analysis.R"
)
# \donttest{
# Builds take a few seconds
projr_build_patch(msg = "First build", project = dir)
#> 
#> ── Output Build: Pre-Build Preparation ─────────────────────────────────────────
#> • Checking project configuration
#> • Snapshotting R dependencies with pak
#> ℹ Creating lockfile /tmp/RtmpCXBNmX/projr-example-buildlog-render/.projr/.snaps…
#> ✖ Creating lockfile /tmp/RtmpCXBNmX/projr-example-buildlog-render/.projr/.snaps…
#> 
#> • Setting build version to 0.0.1
#> 
#> ── Output Build: Build ─────────────────────────────────────────────────────────
#> • Running R script analysis.R
#> 
#> ── Output Build: Post-Build ────────────────────────────────────────────────────
#> ℹ Copied output from .projr/staging/v0.0.1/output to _output
#> • Recording build metadata
#> • Snapshotting R dependencies with pak
#> ℹ Creating lockfile /tmp/RtmpCXBNmX/projr-example-buildlog-render/.projr/.snaps…
#> ✖ Creating lockfile /tmp/RtmpCXBNmX/projr-example-buildlog-render/.projr/.snaps…
#> 
#> Warning: R package snapshot pre failed (pak): ! error in pak subprocess Caused by error: ! Could not solve package dependencies: * projr: Can't find package called projr.
#> Warning: R package snapshot post failed (pak): ! error in pak subprocess Caused by error: ! Could not solve package dependencies: * projr: Can't find package called projr.
#> ✔ Build completed successfully
cat(projr_buildlog_render(), sep = "\n")
#> # BUILDLOG
#> 
#> #### v0.0.1: runner (2026-12-14 17:46:23)
#> 
#> **Description**
#> 
#> First build
#> 
#> **Metadata**
#> 
#> - Total time: 1s
#> - `projr` profile: default
#> 
#> **R packages**
#> 
#> ```yaml
#> snapshot:
#>   pre:
#>     tool: pak
#>     kind: installation-plan
#>     status: failed
#>     reason: "\e[33m!\e[39m error in pak subprocess \e[1mCaused by error\e[22m: \e[33m!\e[39m
#>       Could not solve package dependencies: * \e[1mprojr\e[22m: Can't find package
#>       called projr."
#>   post:
#>     tool: pak
#>     kind: installation-plan
#>     status: failed
#>     reason: "\e[33m!\e[39m error in pak subprocess \e[1mCaused by error\e[22m: \e[33m!\e[39m
#>       Could not solve package dependencies: * \e[1mprojr\e[22m: Can't find package
#>       called projr."
#> ```
#> 
#> **Pipeline**
#> 
#> ```yaml
#> name: []
#> steps: ~
#> ```
#> 
#> **System Resources**
#> 
#> ```yaml
#> os: Linux 7.0.0-1020-azure
#> os_version: '#21-Ubuntu SMP PREEMPT Tue Oct 27 22:34:38 UTC 2026'
#> architecture: x86_64
#> platform: x86_64-pc-linux-gnu
#> cpu_cores: 4
#> memory: 15Gi
#> disk: 145G total, 85G available
#> ```
#> 
#> **`projr` config**
#> 
#> ```yaml
#> directories:
#>   output:
#>     path: _output
#> build:
#>   git: no
#> ```
#> 
#> **Session info**
#> 
#> ```yaml
#> R.version:
#>   platform: x86_64-pc-linux-gnu
#>   arch: x86_64
#>   os: linux-gnu
#>   system: x86_64, linux-gnu
#>   status: ''
#>   major: '4'
#>   minor: '6.2'
#>   year: '2026'
#>   month: '10'
#>   day: '29'
#>   svn rev: '90784'
#>   language: R
#>   version.string: R version 4.6.2 (2026-10-29)
#>   nickname: Diversified Portfolio
#> platform: x86_64-pc-linux-gnu
#> locale: LC_CTYPE=C.UTF-8;LC_NUMERIC=C;LC_TIME=C.UTF-8;LC_COLLATE=C;LC_MONETARY=C.UTF-8;LC_MESSAGES=C.UTF-8;LC_PAPER=C.UTF-8;LC_NAME=C;LC_ADDRESS=C;LC_TELEPHONE=C;LC_MEASUREMENT=C.UTF-8;LC_IDENTIFICATION=C
#> tzone: UTC
#> tzcode_type: system (glibc)
#> running: Ubuntu 26.04.1 LTS
#> RNGkind:
#> - Mersenne-Twister
#> - Inversion
#> - Rejection
#> basePkgs:
#> - stats
#> - graphics
#> - grDevices
#> - utils
#> - datasets
#> - methods
#> - base
#> otherPkgs:
#>   projr: 0.26.0
#> loadedOnly:
#>   sass: 0.5.0
#>   renv: 1.3.1
#>   xml2: 1.6.0
#>   digest: 0.6.39
#>   magrittr: 2.0.5
#>   evaluate: 1.0.5
#>   bookdown: '0.48'
#>   pkgload: 1.5.3
#>   fastmap: 1.2.0
#>   rprojroot: 2.1.1
#>   jsonlite: 2.0.0
#>   processx: 3.10.0
#>   pkgbuild: 1.4.8
#>   sessioninfo: 1.2.4
#>   whisker: 0.4.1
#>   brio: 1.1.5
#>   ps: 1.9.3
#>   httr: 1.4.9
#>   purrr: 1.2.2
#>   fansi: 1.0.7
#>   textshaping: 1.1.0
#>   jquerylib: 0.1.4
#>   cli: 3.6.6
#>   rlang: 1.3.0
#>   pak: 0.11.2
#>   ellipsis: 0.3.3
#>   remotes: 2.5.0
#>   withr: 3.0.3
#>   cachem: 1.1.0
#>   yaml: 2.3.12
#>   devtools: 2.5.2
#>   otel: 0.3.0
#>   parallel: 4.6.2
#>   tools: 4.6.2
#>   uuid: 1.2-2
#>   memoise: 2.0.1
#>   filelock: 1.0.3
#>   vctrs: 0.7.4
#>   R6: 2.6.1
#>   lifecycle: 1.0.5
#>   fs: 2.1.0
#>   htmlwidgets: 1.6.4
#>   usethis: 3.2.2
#>   ragg: 1.6.0
#>   fontawesome: 0.5.3
#>   pkgconfig: 2.0.3
#>   desc: 1.4.3
#>   callr: 3.8.0
#>   later: 1.4.8
#>   pkgdown: 2.2.1
#>   pillar: 1.11.1
#>   bslib: 0.12.0
#>   Rcpp: 1.1.2
#>   glue: 1.8.1
#>   systemfonts: 1.3.6
#>   xfun: '0.63'
#>   tibble: 3.3.1
#>   rstudioapi: 0.19.0
#>   knitr: '1.52'
#>   quarto: 1.5.1
#>   htmltools: 0.5.9
#>   rmarkdown: '2.32'
#>   testthat: 3.3.2
#>   compiler: 4.6.2
#>   downlit: 0.4.5
#>   askpass: 1.2.1
#>   openssl: 3.0.0
#> matprod: default
#> BLAS: /usr/lib/x86_64-linux-gnu/openblas-pthread/libblas.so.3
#> LAPACK: /usr/lib/x86_64-linux-gnu/openblas-pthread/libopenblasp-r0.3.32.so
#> LA_version: 3.12.0
#> ```
#> 
#> ----
#> 
# }
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
