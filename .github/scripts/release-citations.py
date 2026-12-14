"""Synchronise the two package citations without rewriting dependency versions."""

import json
import re
import sys
from pathlib import Path

write = sys.argv[1:] == ["--write"]
version = re.search(r"^Version: (\S+)$", Path("DESCRIPTION").read_text(), re.M)[1]
note = f"R package version {version}"


def check(field, actual, expected):
    if actual != expected:
        sys.exit(f"{field} must be {expected!r}, found {actual!r}")


cff = Path("CITATION.cff")
text = cff.read_text()
for field, prefix, expected in (
    ("version", r"^version: ", version),
    ("preferred-citation.notes", r"^preferred-citation:\n(?: .+\n)*?  notes: ", note),
):
    match = re.search(prefix + r"(.+)$", text, re.M)
    if write and match:
        text = text[:match.start(1)] + expected + text[match.end(1):]
    else:
        check(f"{cff} {field}", match and match[1], expected)

meta = Path("codemeta.json")
data = json.loads(meta.read_text())
citation = data["citation"][0]
if write:
    data["version"] = version
    citation["description"] = note
    cff.write_text(text)
    meta.write_text(json.dumps(data, ensure_ascii=False, indent=2) + "\n")
else:
    check(f"{meta} version", data.get("version"), version)
    check(f"{meta} citation[0].description", citation.get("description"), note)
