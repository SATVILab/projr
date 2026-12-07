# /// script
# requires-python = ">=3.10"
# dependencies = ["huggingface_hub[hf_xet]>=2.6,<3"]
#
# [tool.uv]
# exclude-newer = "2026-12-07T00:00:00Z"
# ///
"""Hugging Face Hub transport for projr's `hf` remotes.

Usage: projr_hf.py <command>, with the command's arguments as a JSON object
on stdin. The result is one JSON object on stdout. On failure the exit status
is 1 and stdout holds {"error": {"type", "status", "message"}}, where status
is the HTTP status code when there is one (412 for a stale parent commit).

Commands:
  check     versions of huggingface_hub and hf_xet
  whoami    the account and token type behind the resolved token (never the token)
  access    whether the resolved token can read and write a repository
  save      store a token (from stdin) under a name in huggingface_hub's store
  create    create a repository if it does not exist
  snapshot  head commit of a revision and the files under a path at it
  commit    a Git commit or a native bucket batch of additions and deletions
  download  files at a revision, copied as regular files to their destinations
  tags      the repo's tags
  tag       create a tag at a revision
  untag     delete a tag
"""

import json
import os
import re
import shutil
import sys
import tempfile


def _env_name(token_name):
    """Environment variable that overrides a named token: HF_TOKEN_<NAME>."""
    return "HF_TOKEN_" + re.sub(r"[^A-Za-z0-9]", "_", token_name).upper()


def _stored_tokens():
    try:
        from huggingface_hub.utils._auth import get_stored_tokens

        return get_stored_tokens()
    except Exception:
        return {}


def _resolve_token(args):
    """The token for a remote and where it came from.

    A remote's `token` names a token: the environment variable HF_TOKEN_<NAME>
    (for CI), else the token stored under that name (`hf auth login`). Without
    a name, or when the named token is missing, huggingface_hub's own default
    applies: HF_TOKEN, else the active login.
    """
    name = args.get("token_name")
    if name:
        value = os.environ.get(_env_name(name))
        if value:
            return value, "env:" + _env_name(name)
        value = _stored_tokens().get(name)
        if value:
            return value, "stored:" + name
    if os.environ.get("HF_TOKEN"):
        return None, "env:HF_TOKEN"
    from huggingface_hub import get_token

    return None, ("default" if get_token() else "none")


def _api(args):
    from huggingface_hub import HfApi

    token = args.get("token")
    if token is None:
        token, _ = _resolve_token(args)
    return HfApi(token=token or None)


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


def _whoami(args):
    info = _api(args).whoami()
    access = info.get("auth", {}).get("accessToken", {})
    return info, access


def cmd_whoami(args):
    _, source = _resolve_token(args)
    if args.get("token"):
        source = "given"
    info, access = _whoami(args)
    return {
        "name": info.get("name"),
        "orgs": [o.get("name") for o in info.get("orgs", [])],
        "token_name": access.get("displayName"),
        "role": access.get("role"),
        "source": source,
    }


def _can_write(access, repo, repo_type):
    role = access.get("role")
    if role == "write":
        return True
    if role != "fineGrained":
        return False
    fine = access.get("fineGrained") or {}
    if "repo.write" in (fine.get("global") or []):
        return True
    namespace = repo.split("/", 1)[0]
    for scoped in fine.get("scoped") or []:
        entity = scoped.get("entity") or {}
        if "repo.write" not in (scoped.get("permissions") or []):
            continue
        if entity.get("name") == repo and entity.get("type") == repo_type:
            return True
        if entity.get("name") == namespace and entity.get("type") in ("user", "org"):
            return True
    return False


def cmd_access(args):
    from huggingface_hub.errors import HfHubHTTPError

    api = _api(args)
    repo = _repo(args)
    try:
        if repo["repo_type"] == "bucket":
            api.bucket_info(repo["repo_id"])
        else:
            api.repo_info(**repo)
        exists = True
    except HfHubHTTPError as e:
        if e.response.status_code != 404 and type(e).__name__ != "RepositoryNotFoundError":
            raise
        exists = False
    _, access = _whoami(args)
    return {
        "exists": exists,
        "write": _can_write(access, repo["repo_id"], repo["repo_type"]),
    }


def cmd_save(args):
    token = args.get("token")
    name = args.get("token_name")
    if not token or not name:
        raise ValueError("A token and a name are needed.")
    _whoami(args)  # stop before saving a token that does not work
    try:
        from huggingface_hub.utils._auth import _save_token

        _save_token(token, name)
    except ImportError:
        import configparser
        from huggingface_hub import constants

        path = constants.HF_STORED_TOKENS_PATH
        config = configparser.ConfigParser(interpolation=None)
        config.read(path)
        if not config.has_section(name):
            config.add_section(name)
        config.set(name, "hf_token", token)
        os.makedirs(os.path.dirname(path), exist_ok=True)
        # Create the file readable by its owner only, before the token is in it.
        fd = os.open(path, os.O_WRONLY | os.O_CREAT | os.O_TRUNC, 0o600)
        os.chmod(path, 0o600)
        with os.fdopen(fd, "w") as f:
            config.write(f)
    return {"token_name": name}


def cmd_create(args):
    api = _api(args)
    options = {"private": bool(args.get("private", True)), "exist_ok": True}
    if args.get("repo_type") == "bucket":
        url = api.create_bucket(args["repo"], **options)
    else:
        url = api.create_repo(**options, **_repo(args))
    return {"url": str(url)}


def _bucket_state(api, args):
    """Read the control objects directly, without a paginated tree listing."""
    prefix = args.get("path") or ""
    keys = [
        "/".join(filter(None, (prefix, key)))
        for key in (".projr/publish.json", ".projr/generation", "VERSION")
    ]
    hashes = {item.path: item.xet_hash for item in api.get_bucket_paths_info(args["repo"], keys)}
    return {key: hashes.get(key) for key in keys}


def _check_bucket_state(observed, expected):
    if observed != expected:
        raise RuntimeError("Hugging Face bucket publication changed during the read. Retry the read.")


def cmd_bucket_check(args):
    _check_bucket_state(_bucket_state(_api(args), args), args["bucket_state"])
    return {}


def cmd_snapshot(args):
    from huggingface_hub.errors import EntryNotFoundError

    api = _api(args)
    path = args.get("path") or ""
    if args.get("repo_type") == "bucket":
        state = _bucket_state(api, args)
        try:
            entries = api.list_bucket_tree(args["repo"], prefix=path or None, recursive=True)
            files = [
                {"path": item.path, "size": item.size, "blob_id": item.xet_hash}
                for item in entries
                if item.type == "file" and (not path or item.path.startswith(path + "/"))
            ]
        except EntryNotFoundError:
            # An absent prefix is empty. Check the bucket itself in case it is missing.
            api.bucket_info(args["repo"])
            files = []
        _check_bucket_state(_bucket_state(api, args), state)
        listed = {item["path"]: item["blob_id"] for item in files if item["path"] in state}
        _check_bucket_state({key: listed.get(key) for key in state}, state)
        return {"files": files, "bucket_state": state}
    oid = api.repo_info(revision=args.get("revision") or "main", **_repo(args)).sha
    files = []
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
    if args.get("repo_type") == "bucket":
        add = []
        delete = []
        for op in args["operations"]:
            if op["op"] == "add":
                add.append((op["path"], op["path_in_repo"]))
            elif op["op"] == "delete":
                delete.append(op["path_in_repo"])
            else:
                raise ValueError("Unknown operation: " + str(op["op"]))
        _api(args).batch_bucket_files(args["repo"], add=add, delete=delete)
        return {}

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


def _download_bucket(args):
    from huggingface_hub import BucketFile

    api = _api(args)
    state = args.get("bucket_state")
    if state is not None:
        _check_bucket_state(_bucket_state(api, args), state)
    items = args["files"]
    limit = args.get("max_bytes")
    with tempfile.TemporaryDirectory(prefix="projr-hf-") as tmp:
        files = []
        for index, item in enumerate(items):
            source = item["path_in_repo"]
            if item.get("xet_hash") is not None:
                source = BucketFile(
                    type="file", path=source, size=item["size"], xetHash=item["xet_hash"]
                )
            files.append((source, os.path.join(tmp, str(index))))
        api.download_bucket_files(args["repo"], files, raise_on_missing_files=True)
        if state is not None:
            _check_bucket_state(_bucket_state(api, args), state)
        for (_, partial), item in zip(files, items):
            if limit is not None and os.path.getsize(partial) > limit:
                raise ValueError("Downloaded file exceeds PROJR_MAX_DOWNLOAD_SIZE.")
            dest = item["dest"]
            if os.path.isdir(dest):
                raise IsADirectoryError(dest)
            os.makedirs(os.path.dirname(dest) or ".", exist_ok=True)
            shutil.move(partial, dest)
    return {}


def cmd_download(args):
    if args.get("repo_type") == "bucket":
        return _download_bucket(args)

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
                token=args.get("token") or _resolve_token(args)[0] or None,
                **_repo(args)
            )
            limit = args.get("max_bytes")
            if limit is not None and os.path.getsize(cached) > limit:
                raise ValueError("Downloaded file exceeds PROJR_MAX_DOWNLOAD_SIZE.")
            dest = item["dest"]
            parent = os.path.dirname(dest)
            if parent:
                os.makedirs(parent, exist_ok=True)
            fd, partial = tempfile.mkstemp(prefix=".projr-", dir=parent or ".")
            try:
                with os.fdopen(fd, "wb") as out, open(cached, "rb") as src:
                    shutil.copyfileobj(src, out)
                os.replace(partial, dest)
            except BaseException:
                os.unlink(partial)
                raise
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
    "whoami": cmd_whoami,
    "access": cmd_access,
    "save": cmd_save,
    "create": cmd_create,
    "snapshot": cmd_snapshot,
    "bucket_check": cmd_bucket_check,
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
