#!/usr/bin/env bash
# Run from the package root. Use a disposable Git repository and no GitHub access.
set -euo pipefail
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
export GIT_ALLOW_PROTOCOL=file GITHUB_REPOSITORY=fixture/projr
export GITHUB_OUTPUT="$tmp/output" GITHUB_EVENT_NAME=workflow_dispatch
export GITHUB_REF_TYPE=branch GITHUB_REF_NAME=main
export RUNNER_TEMP="$tmp" TAG=v9.1.2 RELEASE= ASSET= PUBLISHED= GH_TOKEN=fixture
scripts="$PWD/.github/scripts"
workflow=.github/workflows/r-version-release.yml
# Exercise the actual write-job guards and floating tag repair.
sed -n '/^      - name: Create or verify/,/^      - name: Check whether/p' "$workflow" |
  sed '1,/^        run: |$/d; $d; s/^          //' > "$tmp/prepare"
sed -n '/^      - name: Verify the package/,$p' "$workflow" |
  sed '1,/^        run: |$/d; s/^          //; s/\${{ steps.precedence.outputs.latest }}/true/g' > "$tmp/finish"
grep -q 'ensure-release-tag.sh' "$tmp/prepare"
grep -q 'update-floating-release-tags.sh' "$tmp/finish"

# Only stub the API response. Selection and both write-job checks parse it.
cat > "$tmp/gh" <<'STUB'
#!/usr/bin/env python3
import json
import os
import sys

assert sys.argv[1:] == ["api", "--paginate", "--slurp", "repos/fixture/projr/releases"]
case = os.environ["FIXTURE"]
if case == "missing" and os.path.exists(os.environ["RUNNER_TEMP"] + "/uploaded"):
    case = "complete"
asset = dict(id=42, name="projr_9.1.2.tar.gz", state="uploaded", size=1234)
release = dict(id=7, tag_name="v9.1.2", draft=False, prerelease=False,
               immutable=False, assets=[asset])
if case in ("draft", "prerelease"):
    release[case] = True
elif case in ("missing", "immutable"):
    release.update(assets=[], immutable=case == "immutable")
elif case == "starter":
    asset.update(state="starter", size=0)
elif case == "empty":
    asset["size"] = 0
elif case == "duplicate":
    release["assets"].append(dict(asset, id=43))
elif case == "replaced-release":
    release["id"] = 8
elif case == "replaced-asset":
    asset["id"] = 43
elif case == "complete":
    release["immutable"] = True
else:
    assert case == "absent"
print(json.dumps([[dict(release, tag_name="v9.1.1")], [] if case == "absent" else [release]]))
STUB
cat > "$tmp/curl" <<'STUB'
#!/usr/bin/env bash
set -eu
[[ "${!#}" == "https://uploads.github.com/repos/fixture/projr/releases/7/assets?name=projr_9.1.2.tar.gz" ]]
[[ "$*" == *"--data-binary @$RUNNER_TEMP/source-package/projr_9.1.2.tar.gz"* ]]
[[ "$FIXTURE" == missing && ! -e "$RUNNER_TEMP/uploaded" ]]
touch "$RUNNER_TEMP/uploaded"
echo '{"id":42}'
STUB
chmod +x "$tmp/gh" "$tmp/curl"
export PATH="$tmp:$PATH" FIXTURE=absent

mkdir -p "$tmp/project/.github/scripts" "$tmp/release-tools/scripts"
cp DESCRIPTION CITATION.cff codemeta.json "$tmp/project/"
cp "$scripts"/release-{citations,state}.py "$tmp/project/.github/scripts/"
cd "$tmp/project"
git init -qb main
git config user.name Tester
git config user.email test@example.org
git remote add origin .
select_release() {
  : > "$GITHUB_OUTPUT"
  bash "$scripts/select-release.sh"
}
reject() {
  local reason=$1
  shift
  if "$@" 2>"$tmp/error"; then echo "Expected failure: $reason" >&2; exit 1; fi
  grep -q "$reason" "$tmp/error" || { cat "$tmp/error" >&2; exit 1; }
}

sed -i 's/^Version: .*/Version: 9.1.2/' DESCRIPTION
sed -i -E 's/(R package version [0-9.]+)/\1. See also 2.0./' CITATION.cff codemeta.json
python3 "$scripts/release-citations.py" --write
git add .
git commit -qm release
stable=$(git rev-parse HEAD)
export COMMIT="$stable"
python3 "$scripts/release-citations.py" --write
git diff --exit-code
for file in CITATION.cff codemeta.json; do
  grep -Fq 'R package version 9.1.2. See also 2.0.' "$file"
  for which in 'R package version ' '^.*version.*'; do
    sed -i "0,/${which}9\.1\.2/s/9\.1\.2/0.1.0/" "$file"
    reject "$file.*9\.1\.2" python3 "$scripts/release-citations.py"
    git restore "$file"
  done
done

select_release
grep -qx 'release=' "$GITHUB_OUTPUT"
grep -qx 'asset=' "$GITHUB_OUTPUT"
# A draft could be hidden from the read token. Stop before creating the tag.
FIXTURE=draft reject 'published stable release' bash "$tmp/prepare"
FIXTURE=missing reject 'Cannot verify stable tag' select_release
git tag -a "$TAG" -m stable
tag_object=$(git rev-parse "$TAG")
for invalid in draft prerelease starter empty duplicate immutable; do
  FIXTURE="$invalid" reject 'Cannot verify v9.1.2' select_release
done
FIXTURE=missing select_release
grep -qx 'release=7' "$GITHUB_OUTPUT"
grep -qx 'asset=' "$GITHUB_OUTPUT"
export RELEASE=7
FIXTURE=missing bash "$tmp/prepare"
FIXTURE=complete reject 'changed since selection' bash "$tmp/prepare"

git switch -q main
git commit --allow-empty -qm later
export FIXTURE=complete ASSET=42
select_release
grep -qx "commit=$stable" "$GITHUB_OUTPUT"
grep -qx 'release=7' "$GITHUB_OUTPUT"
grep -qx 'asset=42' "$GITHUB_OUTPUT"
GITHUB_REF_TYPE=tag GITHUB_REF_NAME="$TAG" reject 'ancestry' select_release
for changed in replaced-release replaced-asset; do
  FIXTURE="$changed" reject 'changed since selection' bash "$tmp/prepare"
  FIXTURE="$changed" reject 'Cannot verify the published package' bash "$tmp/finish"
done
bash "$tmp/prepare"
[[ $(git rev-parse HEAD) == "$stable" ]]
git tag v9.1
cat > ../release-tools/scripts/update-floating-release-tags.sh <<'STUB'
set -eu
[[ "$1" == v9.1.2 ]]
git tag v9
git tag -a latest -m latest
STUB
bash "$tmp/finish"
# A retry from the stable tag must leave all tags alone.
GITHUB_REF_TYPE=tag GITHUB_REF_NAME="$TAG" select_release
grep -qx 'asset=42' "$GITHUB_OUTPUT"
bash "$tmp/prepare"
bash "$tmp/finish"
[[ $(git rev-parse "$TAG") == "$tag_object" ]]
[[ ! -e "$tmp/uploaded" ]]
ASSET= reject 'changed before upload' bash "$tmp/finish"
FIXTURE=missing ASSET= bash "$tmp/finish"
[[ -e "$tmp/uploaded" ]]
# New publication must verify the returned release ID.
RELEASE= ASSET= PUBLISHED=7 bash "$tmp/finish"
RELEASE= ASSET= PUBLISHED=8 reject 'Cannot verify the published package' bash "$tmp/finish"
git tag v9.2.0
select_release
[[ ! -s "$GITHUB_OUTPUT" ]]
git tag -d v9.2.0 "$TAG" >/dev/null
reject 'Cannot verify stable tag' select_release
reject 'refs/tags/v9.1.2' bash "$tmp/prepare"
echo "Release and citation fixtures passed."
