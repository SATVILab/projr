#!/usr/bin/env bash
# Run from the package root. Use a disposable Git repository and no GitHub access.
set -euo pipefail
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
export GIT_ALLOW_PROTOCOL=file GITHUB_REPOSITORY=fixture/projr
export GITHUB_OUTPUT="$tmp/output" GITHUB_EVENT_NAME=workflow_dispatch
export GITHUB_REF_TYPE=branch GITHUB_REF_NAME=main
scripts="$PWD/.github/scripts"
workflow=.github/workflows/r-version-release.yml
# Exercise the final inline step with the result of the precedence check.
sed -n '/^      - name: Verify the package/,$p' "$workflow" |
  sed '1,/^        run: |$/d; s/^          //; s/\${{ steps.precedence.outputs.latest }}/true/g' > "$tmp/finish"
grep -q 'update-floating-release-tags.sh' "$tmp/finish"

mkdir "$tmp/project" "$tmp/release-tools" "$tmp/release-tools/scripts"
cp DESCRIPTION CITATION.cff codemeta.json "$tmp/project/"
cd "$tmp/project"
git init -qb main
git config user.name Tester
git config user.email test@example.org
git remote add origin .
gh() { [[ "$1" == api ]] && echo "$fixture_asset"; }
export -f gh
export fixture_asset=
select_release() {
  : > "$GITHUB_OUTPUT"
  bash "$scripts/select-release.sh"
}
mkdir -p .github/scripts
cp "$scripts/release-citations.py" .github/scripts/
sed -i 's/^Version: .*/Version: 9.1.2/' DESCRIPTION
python3 "$scripts/release-citations.py" --write
git add .
git commit -qm release
stable=$(git rev-parse HEAD)
python3 "$scripts/release-citations.py" --write
git diff --exit-code
for file in CITATION.cff codemeta.json; do
  for which in 'R package version ' '^.*version.*'; do
    sed -i "0,/${which}9\.1\.2/s/9\.1\.2/0.1.0/" "$file"
    if python3 "$scripts/release-citations.py" 2>"$tmp/error"; then exit 1; fi
    grep -q "$file.*9\.1\.2" "$tmp/error"
    git restore "$file"
  done
done

select_release
grep -qx 'asset=' "$GITHUB_OUTPUT"
git tag -a v9.1.2 -m stable
select_release
grep -qx 'asset=' "$GITHUB_OUTPUT"
tag_object=$(git rev-parse v9.1.2)
git switch -q main
git commit --allow-empty -qm later
export fixture_asset=42 TAG=v9.1.2 ASSET=42
select_release
grep -qx "commit=$stable" "$GITHUB_OUTPUT"
grep -qx 'asset=42' "$GITHUB_OUTPUT"
if GITHUB_REF_TYPE=tag GITHUB_REF_NAME="$TAG" select_release; then exit 1; fi
git checkout -q --detach "$TAG"
GITHUB_REF_TYPE=tag GITHUB_REF_NAME="$TAG" select_release
grep -qx 'asset=42' "$GITHUB_OUTPUT"
git tag v9.1
cat > ../release-tools/scripts/update-floating-release-tags.sh <<'STUB'
set -eu
[[ "$1" == v9.1.2 ]]
git tag v9
git tag -a latest -m latest
STUB
bash "$tmp/finish"
# The stub would fail if called again once all tags are correct.
bash "$tmp/finish"
[[ $(git rev-parse "$TAG") == "$tag_object" ]]
if fixture_asset=43 bash "$tmp/finish"; then exit 1; fi
git tag v9.2.0
select_release
[[ ! -s "$GITHUB_OUTPUT" ]]
git tag -d v9.2.0 "$TAG" >/dev/null
if select_release; then exit 1; fi
echo "Release and citation fixtures passed."
