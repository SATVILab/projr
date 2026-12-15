#!/usr/bin/env bash
# Run from the package root. Use a disposable Git repository and no GitHub access.
set -euo pipefail
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
export GIT_ALLOW_PROTOCOL=file GITHUB_REPOSITORY=fixture/projr
export GITHUB_OUTPUT="$tmp/output" GITHUB_EVENT_NAME=workflow_dispatch
export GITHUB_REF_TYPE=branch GITHUB_REF_NAME=main
export RUNNER_TEMP="$tmp" TAG=v9.1.2 RELEASE= ASSET= LATEST=true GH_TOKEN=fixture
export GITHUB_STEP_SUMMARY="$tmp/summary" TMPDIR="$tmp"
scripts="$PWD/.github/scripts"
workflow=.github/workflows/r-version-release.yml
# A failed or skipped check skips build. Only tag repair can bypass build.
grep -Fq 'needs: [select, checks, compatibility, offline, benchmarks]' "$workflow"
grep -Fq "(needs.select.outputs.asset != '' || needs.build.result == 'success')" "$workflow"
sed -n '/^      - name: Require release history/,/^      - name: Select the stable/p' "$workflow" |
  sed '1,/^        run: |$/d; $d; s/^          //' > "$tmp/history"
sed -n '/^      - name: Verify and check out/,/^      - uses: r-lib/p' "$workflow" |
  sed '1,/^        run: |$/d; $d; s/^          //' > "$tmp/checkout"
grep -q 'git merge-base' "$tmp/history"
grep -q 'git checkout' "$tmp/checkout"
sed -n '/^      - name: Build, install/,/^      - uses: actions\/upload-artifact/p' "$workflow" |
  sed '1,/^        run: |$/d; $d; s/^          //' > "$tmp/build"
sed -n '/^      - name: Create or verify/,/^      - name: Check whether/p' "$workflow" |
  sed '1,/^        run: |$/d; $d; s/^          //' > "$tmp/prepare"
sed -n '/^      - name: Publish or verify/,$p' "$workflow" |
  sed '1,/^        run: |$/d; s/^          //' > "$tmp/finish"
grep -q 'ensure-release-tag.sh' "$tmp/prepare"
grep -q 'update-floating-release-tags.sh' "$tmp/finish"

# Only stub the API response. Selection and both write-job checks parse it.
cat > "$tmp/gh" <<'STUB'
#!/usr/bin/env python3
import json
import os
import sys
from pathlib import Path

case = os.environ["FIXTURE"]
root = Path(os.environ["RUNNER_TEMP"])
created = root / "created"
published = root / "published"
uploaded = (root / "uploaded").exists()
endpoint = "repos/fixture/projr/releases"
if sys.argv[1:4] == ["api", "-X", "POST"]:
    assert case.startswith("new-") and not created.exists()
    assert sys.argv[4] == endpoint and "draft=true" in sys.argv and "tag_name=v9.1.2" in sys.argv
    created.touch()
    print(7)
    sys.exit()
if sys.argv[1:4] == ["api", "-X", "PATCH"]:
    assert created.exists() and uploaded and not published.exists()
    assert sys.argv[4] == endpoint + "/7" and "draft=false" in sys.argv and "make_latest=true" in sys.argv
    published.touch()
    sys.exit()
if sys.argv[1:] == ["api", "-H", "Accept: application/octet-stream", endpoint + "/assets/42"]:
    assert case == "missing" or published.exists()
    sys.stdout.buffer.write(b"corrupt" if case == "new-corrupt" else (root / "uploaded").read_bytes())
    sys.exit()
assert sys.argv[1:] == ["api", "--paginate", "--slurp", endpoint]
if case == "missing" and uploaded:
    case = "complete"
asset = dict(id=42, name="projr_9.1.2.tar.gz", state="uploaded", size=1234)
release = dict(id=7, tag_name="v9.1.2", draft=False, prerelease=False,
               immutable=False, assets=[asset])
if case.startswith("new-"):
    if not created.exists():
        case = "absent"
    else:
        release["draft"] = not published.exists()
        if case == "new-competing":
            release["id"] = 8
        if not uploaded:
            release["assets"] = []
        elif case == "new-wrong-draft-asset" or (case == "new-replaced" and published.exists()):
            asset["id"] = 43
        # The first listing after each write still reflects the previous state.
        if case == "new-release":
            stage = "published" if published.exists() else "uploaded" if uploaded else "created"
            stale = root / ("stale-" + stage)
            if not stale.exists():
                stale.touch()
                if stage == "created":
                    case = "absent"
                elif stage == "uploaded":
                    release["assets"] = []
                else:
                    release["draft"] = True
elif case in ("draft", "prerelease"):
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
[[ "$FIXTURE" == missing || -e "$RUNNER_TEMP/created" ]]
[[ ! -e "$RUNNER_TEMP/uploaded" ]]
cp "$RUNNER_TEMP/source-package/projr_9.1.2.tar.gz" "$RUNNER_TEMP/uploaded"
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
git update-ref refs/remotes/origin/main "$stable"
git switch -q --detach
git commit --allow-empty -qm off-main
outside=$(git rev-parse HEAD)
reject 'must be on main' bash "$tmp/history"
git switch -q main
bash "$tmp/history"
COMMIT="$outside" reject 'Invalid release commit' bash "$tmp/checkout"
COMMIT=HEAD reject 'Invalid release commit' bash "$tmp/checkout"
git tag v9.1.1
# Install a real miniature package in the candidate step, including a failed
# install. A failed gate cannot supply the digest needed by the write job.
mkdir candidate "$tmp/source-package"
(
  cd candidate
  export VERSION=9.1.2 REPORT=fixture
  cat > DESCRIPTION <<'PKG'
Package: projr
Title: Fixture
Version: 9.1.2
Author: Tester
Maintainer: Tester <test@example.org>
Description: Release test.
License: MIT
PKG
  touch NAMESPACE
  printf '#!/bin/sh\necho "fixture install failure" >&2\nexit 1\n' > configure
  chmod +x configure
  reject "fixture install failure" bash "$tmp/build"
  [[ ! -s "$GITHUB_OUTPUT" && ! -e "$tmp/uploaded" ]]
  rm configure
  bash "$tmp/build"
  mv projr_9.1.2.tar.gz "$tmp/source-package/"
)
SHA256=$(sed -n 's/^sha256=//p' "$GITHUB_OUTPUT")
export SHA256
[[ "$SHA256" =~ ^[a-f0-9]{64}$ ]]
SHA256= reject 'Missing candidate digest' bash "$tmp/prepare"
SHA256=$(printf '%064d' 0) reject 'checksum' bash "$tmp/prepare"
[[ ! -e "$tmp/uploaded" && ! -e "$tmp/created" ]]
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
sed -i 's/^version: .*/version: 9.1.2 old/' CITATION.cff
reject 'CITATION.cff version.*9.1.2' select_release
[[ ! -s "$GITHUB_OUTPUT" && ! -e "$tmp/created" && ! -e "$tmp/uploaded" ]]
git restore CITATION.cff
sed -i 's/^  notes: R package/  notes: Manual # R package/' CITATION.cff
reject 'preferred-citation.notes.*9.1.2' python3 "$scripts/release-citations.py"
git restore CITATION.cff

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
grep -qx 'baseline=v9.1.1' "$GITHUB_OUTPUT"
grep -qx 'release=7' "$GITHUB_OUTPUT"
grep -qx 'asset=' "$GITHUB_OUTPUT"
export RELEASE=7
FIXTURE=missing bash "$tmp/prepare"
FIXTURE=complete reject 'changed since selection' bash "$tmp/prepare"

git switch -q main
git commit --allow-empty -qm later
bash "$tmp/checkout"
[[ $(git rev-parse HEAD) == "$stable" ]]
git switch -q main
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
if [[ "$FIXTURE" == new-tag-failure ]]; then echo "tag failure" >&2; exit 1; fi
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
git tag -f "$TAG" main
FIXTURE=missing ASSET= reject 'Cannot verify stable tag' bash "$tmp/finish"
git tag -d "$TAG" >/dev/null
FIXTURE=missing ASSET= reject 'refs/tags/v9.1.2' bash "$tmp/finish"
[[ ! -e "$tmp/uploaded" ]]
git update-ref "refs/tags/$TAG" "$tag_object"
FIXTURE=missing ASSET= bash "$tmp/finish"
[[ -e "$tmp/uploaded" ]]
rm "$tmp/uploaded"
(
  export RELEASE= ASSET=
  FIXTURE=draft reject 'published stable release' bash "$tmp/finish"
  FIXTURE=new-competing reject 'draft created by this run' bash "$tmp/finish"
  [[ ! -e "$tmp/uploaded" && ! -e "$tmp/published" ]]
  rm "$tmp/created"
  FIXTURE=new-wrong-draft-asset reject 'Cannot verify the draft package' bash "$tmp/finish"
  [[ ! -e "$tmp/published" ]]
  rm "$tmp/created" "$tmp/uploaded"
  FIXTURE=new-replaced reject 'Cannot verify the published package' bash "$tmp/finish"
  rm "$tmp/created" "$tmp/uploaded" "$tmp/published"
  FIXTURE=new-release bash "$tmp/finish"
  [[ -e "$tmp/published" ]]
  cmp "$tmp/uploaded" "$tmp/source-package/projr_9.1.2.tar.gz"
  rm "$tmp/created" "$tmp/uploaded" "$tmp/published"
  git tag -d v9 latest >/dev/null
  FIXTURE=new-corrupt reject 'checksum' bash "$tmp/finish"
  [[ -e "$tmp/published" && -z $(git tag --list latest) ]]
  rm "$tmp/created" "$tmp/uploaded" "$tmp/published"
  FIXTURE=new-tag-failure reject 'tag failure' bash "$tmp/finish"
  [[ -e "$tmp/published" ]]
  cmp "$tmp/uploaded" "$tmp/source-package/projr_9.1.2.tar.gz"
  # A fresh selection finds the uploaded package and repairs tags alone.
  export FIXTURE=complete RELEASE=7 ASSET=42 SHA256=
  select_release
  grep -qx 'asset=42' "$GITHUB_OUTPUT"
  bash "$tmp/prepare"
  bash "$tmp/finish"
  [[ $(git rev-parse 'latest^{commit}') == "$stable" ]]
  [[ $(git rev-parse "$TAG") == "$tag_object" ]]
)
git tag v9.2.0
select_release
[[ ! -s "$GITHUB_OUTPUT" ]]
git tag -d v9.2.0 "$TAG" >/dev/null
reject 'Cannot verify stable tag' select_release
reject 'refs/tags/v9.1.2' bash "$tmp/prepare"
echo "Release and citation fixtures passed."
