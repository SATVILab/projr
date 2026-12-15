"""Identify the stable release and source asset without discarding partial uploads."""

import json
import os
import subprocess
import sys
import time

tag = sys.argv[1]
mode, expected_id, expected_asset = sys.argv[2:] or ("", "", "")
draft = mode == "draft"
package = f"projr_{tag[1:]}.tar.gz"


def fail(reason):
    sys.exit(f"Cannot verify {tag}: {reason}. Inspect the release before retrying.")


def positive_integer(value):
    return type(value) is int and value > 0


def uploaded(asset):
    return (asset.get("state") == "uploaded" and positive_integer(asset.get("id"))
            and positive_integer(asset.get("size")))


def lookup():
    endpoint = f"repos/{os.environ['GITHUB_REPOSITORY']}/releases"
    try:
        pages = json.loads(subprocess.check_output(["gh", "api", "--paginate", "--slurp", endpoint]))
        matches = [r for page in pages for r in page if r["tag_name"] == tag]
    except (subprocess.CalledProcessError, ValueError, KeyError, TypeError):
        fail("could not read the release listing")
    if not pages or len(matches) > 1:
        fail("ambiguous release listing")
    return matches[0] if matches else None


def pending(release):
    if release is None:
        return True
    if str(release.get("id")) != expected_id or release.get("prerelease") is not False:
        return False
    assets = release.get("assets")
    if release.get("draft") is draft:
        return bool(expected_asset) and assets == [] and release.get("immutable") is False
    return (mode == "published" and release.get("draft") is True
            and isinstance(assets, list) and len(assets) == 1 and uploaded(assets[0])
            and assets[0].get("name") == package and str(assets[0]["id"]) == expected_asset)


release = lookup()
# A listing can still show the state before our write. Never repeat the write.
if expected_id:
    for delay in (1, 2, 4, 8):
        if not pending(release):
            break
        time.sleep(delay)
        release = lookup()

if release is None:
    print(":")
    sys.exit()

if draft and (release.get("draft") is not True or str(release.get("id")) != expected_id):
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
    if len(assets) != 1 or not uploaded(asset):
        fail(f"ambiguous or incomplete {package}")
    asset_id = asset["id"]
elif release.get("immutable") is not False:
    fail(f"missing {package} and the release is immutable or its mutability is unknown")

print(f"{release['id']}:{asset_id}")
