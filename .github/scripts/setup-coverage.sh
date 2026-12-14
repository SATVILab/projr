#!/usr/bin/env bash
set -euo pipefail

# Replay deliberately omits the runner's user library. Instrumented
# closures need covr and its namespace dependency rex even in that
# session. Link just those two packages on this disposable runner.
library=$(Rscript --vanilla -e 'cat(.Library)')
for package in covr rex; do
  source_dir=$(Rscript --vanilla -e 'cat(find.package(commandArgs(TRUE)))' "$package")
  if [[ ! -e "$library/$package" ]]; then
    sudo ln -sT "$source_dir" "$library/$package"
  fi
done
R_LIBS=NULL R_LIBS_USER=NULL R_LIBS_SITE=NULL Rscript --vanilla -e 'loadNamespace("covr")'
