#!/usr/bin/env bash
set -euo pipefail
version=$(awk '$1 == "Version:" {print $2; exit}' DESCRIPTION)
tag="v$version"
if [[ "$GITHUB_REF_TYPE" == tag ]]; then
  [[ "$GITHUB_REF_NAME" == "$tag" ]] || { echo "Tag does not match DESCRIPTION." >&2; exit 1; }
elif [[ "$GITHUB_EVENT_NAME" == push ]]; then
  previous=$(git show "$BEFORE:DESCRIPTION" | awk '$1 == "Version:" {print $2; exit}')
  [[ "$version" != "$previous" ]] || exit 0
fi
[[ "$version" =~ ^[0-9]+\.[0-9]+\.[0-9]+$ ]] || exit 0

# A backport must not move the floating latest tag backwards.
newest=$(git tag --list | grep -Ex 'v[0-9]+\.[0-9]+\.[0-9]+' | sort -V | tail -1 || true)
if [[ -n "$newest" && "$(printf '%s\n' "$newest" "$tag" | sort -V | tail -1)" != "$tag" ]]; then
  echo "A newer version is already tagged ($newest)."
  exit 0
fi

state=$(python3 .github/scripts/release-state.py "$tag")
release=${state%:*}
asset=${state#*:}
commit=$(git rev-parse HEAD)
if git show-ref --verify --quiet "refs/tags/$tag"; then
  # A fresh manual dispatch can be several commits ahead of the release.
  commit=$(git rev-parse "refs/tags/$tag^{commit}")
  tagged=$(git show "$commit:DESCRIPTION" | awk '$1 == "Version:" {print $2; exit}')
  if [[ "$tagged" != "$version" ]] || ! git merge-base --is-ancestor "$commit" HEAD ||
    [[ "$GITHUB_REF_TYPE" == tag && "$commit" != "$(git rev-parse HEAD)" ]]; then
    echo "Check $tag ancestry and tagged DESCRIPTION before retrying." >&2
    exit 1
  fi
elif [[ -n "$release" || "$GITHUB_REF_TYPE" == tag ]]; then
  echo "Cannot verify stable tag $tag. Inspect the release before retrying." >&2
  exit 1
fi

if [[ -z "$asset" ]]; then
  # Keep this workflow's checker available even for a tag predating it.
  checker=$(cat .github/scripts/release-citations.py)
  git checkout --detach "$commit"
  python3 - <<< "$checker"
fi
printf 'version=%s\ncommit=%s\nrelease=%s\nasset=%s\n' "$version" "$commit" "$release" "$asset" >> "$GITHUB_OUTPUT"
