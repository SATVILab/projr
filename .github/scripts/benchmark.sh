#!/usr/bin/env bash
# Run the same harness against two committed revisions on this machine.
set -euo pipefail
size=${1:-smoke}
if [[ $# -gt 2 || ! $size =~ ^(smoke|full)$ ]]; then
  echo "Usage: bash .github/scripts/benchmark.sh [smoke|full] [baseline-ref]" >&2
  exit 2
fi
baseline=${2:-$(git tag --sort=-version:refname | sed -nE '/^v[0-9]+\.[0-9]+\.[0-9]+$/p' | sed -n '1p')}
: "${baseline:?Fetch release tags or supply a baseline ref}"
scratch=$(mktemp -d)
trap 'rm -rf "$scratch"' EXIT
report="$scratch/report"
mkdir "$report"
for role in baseline candidate; do
  ref=HEAD
  if [[ $role == baseline ]]; then ref=$baseline; fi
  revision=$(git rev-parse --verify --end-of-options "$ref^{commit}")
  echo "Benchmarking $role $revision ($size)"
  mkdir "$scratch/$role" "$scratch/$role-lib"
  git archive "$revision" | tar -x -C "$scratch/$role"
  R CMD INSTALL --no-docs --no-help --library="$scratch/$role-lib" "$scratch/$role"
  Rscript --vanilla .github/scripts/benchmark.R "$scratch/$role-lib" "$revision" "$size" "$role" "$report"
done
# Leave the last good comparison intact if either run fails.
destination="_tmp/benchmarks/$size"
mkdir -p "$destination"
mv "$report"/{baseline.csv,candidate.csv,comparison.md} "$destination/"
