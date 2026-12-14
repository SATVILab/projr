"""Identify the stable release and source asset without discarding partial uploads."""

import json
import os
import subprocess
import sys

tag = sys.argv[1]
draft = sys.argv[2] if len(sys.argv) > 2 else ""
package = f"projr_{tag[1:]}.tar.gz"


def fail(reason):
    sys.exit(f"Cannot verify {tag}: {reason}. Inspect the release before retrying.")


def positive_integer(value):
    return type(value) is int and value > 0


endpoint = f"repos/{os.environ['GITHUB_REPOSITORY']}/releases"
try:
    pages = json.loads(subprocess.check_output(["gh", "api", "--paginate", "--slurp", endpoint]))
    matches = [r for page in pages for r in page if r["tag_name"] == tag]
except (subprocess.CalledProcessError, ValueError, KeyError, TypeError):
    fail("could not read the release listing")
if not pages or len(matches) > 1:
    fail("ambiguous release listing")
if not matches:
    print(":")
    sys.exit()

release = matches[0]
if draft and (release.get("draft") is not True or str(release.get("id")) != draft):
    fail("expected the draft created by this run")
if (not draft and release.get("draft") is not False) or release.get("prerelease") is not False:
    fail("expected a published stable release")
if not positive_integer(release.get("id")) or not isinstance(release.get("assets"), list):
    fail("missing release ID or assets")

assets = [a for a in release["assets"] if a["name"] == package]
if draft and len(assets) != len(release["assets"]):
    fail("unexpected assets in the new draft")
asset_id = ""
if assets:
    asset = assets[0]
    if (len(assets) != 1 or asset.get("state") != "uploaded"
            or not positive_integer(asset.get("id")) or not positive_integer(asset.get("size"))):
        fail(f"ambiguous or incomplete {package}")
    asset_id = asset["id"]
elif release.get("immutable") is not False:
    fail(f"missing {package} and the release is immutable or its mutability is unknown")

print(f"{release['id']}:{asset_id}")
