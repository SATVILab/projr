# /// script
# requires-python = ">=3.9"
# dependencies = ["huggingface_hub[hf_xet]>=1.0"]
# ///
"""Hugging Face Hub transport for projr's `hf` remotes.

Usage: projr_hf.py <command>, with the command's arguments as a JSON object
on stdin. The result is one JSON object on stdout. On failure the exit status
is 1 and stdout holds {"error": {"type", "status", "message"}}, where status
is the HTTP status code when there is one (412 for a stale parent commit).

Commands:
  check     versions of huggingface_hub and hf_xet
  snapshot  head commit of a revision and the files under a path at it
  commit    one commit of additions and deletions, on top of a parent commit
  download  files at a revision, copied as regular files to their destinations
  tags      the repo's tags
  tag       create a tag at a revision
  untag     delete a tag
"""

import json
import os
import shutil
import sys
import tempfile


def _api(args):
    from huggingface_hub import HfApi

    return HfApi(token=args.get("token") or None)


def _repo(args):
    return {"repo_id": args["repo"], "repo_type": args.get("repo_type") or "dataset"}


def cmd_check(args):
    import huggingface_hub

    out = {"huggingface_hub": huggingface_hub.__version__, "hf_xet": None}
    try:
        import hf_xet  # noqa: F401

        try:
            from importlib.metadata import version

            out["hf_xet"] = version("hf_xet")
        except Exception:
            out["hf_xet"] = "unknown"
    except ImportError:
        pass
    return out


def cmd_snapshot(args):
    from huggingface_hub.errors import EntryNotFoundError

    api = _api(args)
    oid = api.repo_info(revision=args.get("revision") or "main", **_repo(args)).sha
    files = []
    path = args.get("path") or ""
    try:
        entries = api.list_repo_tree(
            path_in_repo=path or None,
            revision=oid,
            recursive=True,
            expand=False,
            **_repo(args)
        )
        for entry in entries:
            if entry.__class__.__name__ != "RepoFile":
                continue
            lfs = getattr(entry, "lfs", None)
            sha256 = None
            if lfs is not None:
                sha256 = lfs.get("sha256") if isinstance(lfs, dict) else getattr(lfs, "sha256", None)
            files.append(
                {
                    "path": entry.path,
                    "size": entry.size,
                    "blob_id": entry.blob_id,
                    "sha256": sha256,
                }
            )
    except EntryNotFoundError:
        files = []
    return {"oid": oid, "files": files}


def cmd_commit(args):
    from huggingface_hub import CommitOperationAdd, CommitOperationDelete

    operations = []
    for op in args.get("operations", []):
        if op["op"] == "add":
            # A path, not a buffer: Xet storage uploads only from files.
            operations.append(
                CommitOperationAdd(path_in_repo=op["path_in_repo"], path_or_fileobj=op["path"])
            )
        elif op["op"] == "delete":
            operations.append(CommitOperationDelete(path_in_repo=op["path_in_repo"]))
        else:
            raise ValueError("Unknown operation: " + str(op["op"]))
    info = _api(args).create_commit(
        operations=operations,
        commit_message=args.get("message") or "projr",
        revision=args.get("revision") or "main",
        parent_commit=args.get("parent") or None,
        **_repo(args)
    )
    return {"oid": info.oid}


def cmd_download(args):
    from huggingface_hub import hf_hub_download

    # Download into a private temporary cache, then copy the bytes out: the
    # destination gets regular files only, never cache symlinks or a
    # `.cache/huggingface` folder, and the user's cache is left alone.
    tmp = tempfile.mkdtemp(prefix="projr-hf-")
    try:
        for item in args.get("files", []):
            cached = hf_hub_download(
                filename=item["path_in_repo"],
                revision=args.get("revision") or "main",
                cache_dir=tmp,
                token=args.get("token") or None,
                **_repo(args)
            )
            dest = item["dest"]
            parent = os.path.dirname(dest)
            if parent:
                os.makedirs(parent, exist_ok=True)
            partial = dest + ".projr-partial"
            try:
                shutil.copyfile(os.path.realpath(cached), partial)
                os.replace(partial, dest)
            finally:
                if os.path.exists(partial):
                    os.unlink(partial)
            # Free the temporary copy as soon as it is no longer needed.
            os.unlink(os.path.realpath(cached))
    finally:
        shutil.rmtree(tmp, ignore_errors=True)
    return {}


def cmd_tags(args):
    refs = _api(args).list_repo_refs(**_repo(args))
    return {"tags": [{"name": t.name, "target": t.target_commit} for t in refs.tags]}


def cmd_tag(args):
    _api(args).create_tag(tag=args["tag"], revision=args["revision"], **_repo(args))
    return {}


def cmd_untag(args):
    _api(args).delete_tag(tag=args["tag"], **_repo(args))
    return {}


COMMANDS = {
    "check": cmd_check,
    "snapshot": cmd_snapshot,
    "commit": cmd_commit,
    "download": cmd_download,
    "tags": cmd_tags,
    "tag": cmd_tag,
    "untag": cmd_untag,
}


def main():
    os.environ.setdefault("HF_HUB_DISABLE_PROGRESS_BARS", "1")
    if len(sys.argv) != 2 or sys.argv[1] not in COMMANDS:
        sys.stdout.write(
            json.dumps({"error": {"type": "Usage", "status": None, "message": "Unknown command"}})
        )
        return 2
    text = sys.stdin.read()
    args = json.loads(text) if text.strip() else {}
    token_env = args.pop("token_env", None)
    if token_env:
        args["token"] = os.environ.get(token_env) or None
    try:
        out = COMMANDS[sys.argv[1]](args)
    except Exception as e:  # reported to R as a classed condition
        response = getattr(e, "response", None)
        status = getattr(response, "status_code", None)
        sys.stdout.write(
            json.dumps({"error": {"type": e.__class__.__name__, "status": status, "message": str(e)}})
        )
        return 1
    sys.stdout.write(json.dumps(out))
    return 0


if __name__ == "__main__":
    sys.exit(main())
