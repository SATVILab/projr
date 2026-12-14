"""Synchronise the two package citations without rewriting dependency versions."""

import json
import re
import sys
from pathlib import Path

write = sys.argv[1:] == ["--write"]
version = re.search(r"^Version: (\S+)$", Path("DESCRIPTION").read_text(), re.M)[1]


def update(field, value):
    if not write and value != version:
        sys.exit(f"{field} must be {version!r}, found {value!r}")
    return version


def replace(field, text, pattern, edit=update):
    matches = list(re.finditer(pattern, text, re.M))
    if len(matches) != 1:
        sys.exit(f"{field} must contain one package version {version}")
    match = matches[0]
    return text[:match.start(1)] + edit(field, match[1]) + text[match.end(1):]


def note(field, text):
    return replace(field, text or "", r"\bR package version (\d+(?:\.\d+)+)(?![\w-]|\.\w)")


cff = Path("CITATION.cff")
text = replace(f"{cff} version", cff.read_text(), r"^version: (\d+(?:\.\d+)+)(?:[ \t]+#.*)?[ \t]*$")
field = f"{cff} preferred-citation.notes"
text = replace(field, text, r"^preferred-citation:\n((?: .+\n)+)",
               lambda name, block: replace(name, block, r"^  notes: ([^#\n]+)(?:#.*)?$", note))

meta = Path("codemeta.json")
data = json.loads(meta.read_text())
citation = data["citation"][0]
data["version"] = update(f"{meta} version", data.get("version"))
citation["description"] = note(f"{meta} citation[0].description", citation.get("description"))
if write:
    cff.write_text(text)
    meta.write_text(json.dumps(data, ensure_ascii=False, indent=2) + "\n")
