"""Durable request-specific File IPC v2. Never infer a claim from disappearance.

Only the process that renames READY owns the request. AutoLISP renames it to
CLAIMED before reading; Python can instead rename it to CANCELLED. These are
same-directory moves, not copy/delete operations. A delayed trigger names its
original request and cannot consume a later request.
"""

from __future__ import annotations

import json
from pathlib import Path
import re
import sys

PROTOCOL = 2

# AutoLISP reads files in the ANSI codepage (cp950 on zh-TW Windows) and cannot
# decode \uXXXX escapes, so request envelopes carry CJK as real ANSI text.
REQUEST_ENCODING = "mbcs" if sys.platform == "win32" else "utf-8"


def paths(directory: Path, request_id: str) -> dict[str, Path]:
    if not re.fullmatch(r"[a-f0-9]{12}", request_id):
        raise ValueError("INVALID_IPC_REQUEST_ID")
    prefix = directory / f"pcad-v2-{request_id}"
    return {
        state: Path(f"{prefix}.{state}.json")
        for state in ("ready", "claimed", "cancelled", "result")
    }


def read_json(path: Path):
    try:
        return json.loads(path.read_text(encoding="utf-8-sig"), strict=False)
    except UnicodeDecodeError:
        return json.loads(path.read_text(encoding="cp1252"), strict=False)


def publish(path: Path, data: dict):
    """Publish a complete JSON document in the same filesystem."""
    temporary = path.with_suffix(".tmp")
    temporary.write_text(json.dumps(data, ensure_ascii=True), encoding="utf-8")
    temporary.replace(path)


def publish_request(path: Path, data: dict) -> dict:
    """Publish a request envelope AutoLISP can read; return it as AutoCAD sees it.

    Characters outside the ANSI codepage become "?"; the returned copy reflects
    that, so claim comparisons match the bytes actually published.
    """
    raw = json.dumps(data, ensure_ascii=False).encode(REQUEST_ENCODING, errors="replace")
    temporary = path.with_suffix(".tmp")
    temporary.write_bytes(raw)
    temporary.replace(path)
    return json.loads(raw.decode(REQUEST_ENCODING))


def read_request(path: Path):
    """Read an envelope written by publish_request (pending/ready/claimed/cancelled)."""
    raw = path.read_bytes()
    try:
        return json.loads(raw.decode(REQUEST_ENCODING), strict=False)
    except UnicodeDecodeError:
        return read_json(path)


def cancel_unclaimed(directory: Path, request_id: str) -> bool:
    """Win the claim/cancel race or fail closed; retain the original envelope."""
    files = paths(directory, request_id)
    try:
        files["ready"].rename(files["cancelled"])
    except OSError:
        return False
    return True


def cancellation_proof(directory: Path, pending: dict) -> bool:
    if pending.get("protocol") != PROTOCOL:
        return False
    files = paths(directory, pending["request_id"])
    if any(files[key].exists() for key in ("ready", "claimed", "result")):
        return False
    try:
        return read_request(files["cancelled"]) == pending
    except (OSError, ValueError):
        return False
