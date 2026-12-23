"""Find the settings files of the basins in a folder, so that a person can choose one.

Only the settings files are read. Tables and maps are not opened, so this stays fast.
"""

from __future__ import annotations

import json
import os
import re
from collections import deque
from datetime import UTC, datetime
from pathlib import Path
from typing import Any

from pydantic import ValidationError

from rffm_wetspa import __version__
from rffm_wetspa.config import GRID_KEYS, WetSpaConfig
from rffm_wetspa.workflow import TABLE_KEYS

MAX_DEPTH = 5  # folders below the given one
MAX_FOLDERS = 5000
MAX_BYTES = 1024 * 1024
MAX_ENTRIES = 200
MAX_CALIBRATIONS = 20  # per folder "calibrations", the newest ones
MAX_PROBLEM = 300

#: The runner makes a folder with this name beside a settings file, with one folder for each
#: calibration in it.
CALIBRATIONS = "calibrations"
CALIBRATED = "calibrated.json"
KINDS = ("basin", "scenario", "calibrated")


def list_basins(folder: Path) -> dict[str, Any]:
    """Every settings file in ``folder``, the basins first."""
    root = folder.resolve(strict=True)
    if not root.is_dir():
        raise NotADirectoryError(f"{folder} is not a folder")
    files, truncated = _json_files(root)
    entries = []
    grids: dict[Path, str] = {}  # the basin that uses these maps
    for file in files:
        found = _describe(file, root)
        if found is None:
            continue
        entry, config = found
        if config and entry["kind"] == "basin":
            grids.setdefault(config.grid_dir, entry["path"])
        entries.append((entry, config))
    for entry, config in entries:
        if config and entry["kind"] != "basin":
            entry["basin"] = grids.get(config.grid_dir)
    settings = sorted(
        (entry for entry, _ in entries), key=lambda e: (KINDS.index(e["kind"]), e["path"].lower())
    )
    return {
        "format": "rffm-basins",
        "schema": 1,
        "created": datetime.now(UTC).strftime("%Y-%m-%dT%H:%M:%SZ"),
        "generator": f"rffm-wetspa {__version__}",
        "settings": settings[:MAX_ENTRIES],
        "truncated": truncated or len(settings) > MAX_ENTRIES,
    }


def _json_files(root: Path) -> tuple[list[Path], bool]:
    """The JSON files that may be settings files, and whether a limit left some out."""
    files: list[Path] = []
    truncated = False
    waiting = deque([(root, 0)])  # the folders near the top first
    visited = 0
    while waiting:
        folder, depth = waiting.popleft()
        visited += 1
        if visited > MAX_FOLDERS:
            return files, True
        folders, here = _look_in(folder)
        if folder.name == CALIBRATIONS and folder != root:
            done = [f / CALIBRATED for f in folders if _is_plain_file(f / CALIBRATED)]
            done.sort(key=lambda f: f.stat().st_mtime, reverse=True)
            files += done[:MAX_CALIBRATIONS]
            truncated |= len(done) > MAX_CALIBRATIONS
            continue
        if any(f.name == CALIBRATED for f in here):
            # The output of a calibration. Its other files are only steps on the way.
            files.append(folder / CALIBRATED)
            continue
        files += here
        if depth < MAX_DEPTH:
            waiting.extend((f, depth + 1) for f in folders)
        elif folders:
            truncated = True
    return files, truncated


def _look_in(folder: Path) -> tuple[list[Path], list[Path]]:
    """The folders and the JSON files in a folder, without hidden ones and links."""
    folders, files = [], []
    try:
        with os.scandir(folder) as items:
            for item in items:
                if item.name.startswith("."):
                    continue
                if item.is_dir(follow_symlinks=False):
                    folders.append(Path(item.path))
                elif item.name.lower().endswith(".json") and item.is_file(follow_symlinks=False):
                    files.append(Path(item.path))
    except OSError:  # a folder of somebody else, or one that was just removed
        pass
    return sorted(folders), sorted(files)


def _is_plain_file(path: Path) -> bool:
    return path.is_file() and not path.is_symlink()


def _describe(file: Path, root: Path) -> tuple[dict[str, Any], WetSpaConfig | None] | None:
    """One entry of the list, or None when the file holds no settings of a model."""
    try:
        if file.stat().st_size > MAX_BYTES:
            return None
        text = file.read_text()
    except (OSError, UnicodeDecodeError):
        return None
    config, problem = None, None
    try:
        raw = json.loads(text)
    except (ValueError, RecursionError) as error:
        # A comma too many must not make a basin disappear without a word.
        if not ('"grid_dir"' in text and '"precip_file"' in text):
            return None
        raw = {}
        line = f" (line {error.lineno})" if isinstance(error, json.JSONDecodeError) else ""
        problem = f"The settings file is not valid JSON{line}."
    else:
        if not isinstance(raw, dict):
            return None
        if "extends" not in raw and not {"grid_dir", "precip_file"} <= raw.keys():
            return None
        try:
            config = WetSpaConfig.load(file)
        except (OSError, ValueError, TypeError, RecursionError) as error:
            problem = _reason(error)

    kind = "scenario" if "extends" in raw else "basin"
    if file.name == CALIBRATED:
        kind = "calibrated"
    title = config.title if config else raw.get("title")
    return {
        "path": file.relative_to(root).as_posix(),
        "title": title[:120] if isinstance(title, str) else None,
        "kind": kind,
        "basin": None,
        "second_tables": second_tables(config) if config and kind != "calibrated" else [],
        "problem": problem,
    }, config


def _reason(error: Exception) -> str:
    """Why the settings cannot be used, in one sentence that names no folders."""
    if isinstance(error, ValidationError):
        first = error.errors()[0]
        key = ".".join(map(str, first["loc"]))
        if first["type"] == "missing":
            return f'"{key}" is missing in the settings file.'
        if first["type"] == "extra_forbidden":
            return f'The settings file has an unknown key, "{key}".'
        message = first["msg"].removeprefix("Value error, ")
        return (f'"{key}": {message}' if key else message)[:MAX_PROBLEM]
    # What remains are faults in a chain of "extends". Their texts hold full paths.
    if isinstance(error, FileNotFoundError):
        return 'The file that "extends" names was not found.'
    return 'The settings file, or the file that "extends" names, cannot be read.'


def second_tables(config: WetSpaConfig) -> list[str]:
    """The endings, such as ``_2`` for ``P_2.txt``, for which every table has a second file.

    The same files are needed by ``--validation-suffix``.
    """
    paths = [getattr(config, key) for key in (*TABLE_KEYS, *GRID_KEYS)]
    common: dict[str, str] | None = None  # in small letters: as written
    for path in filter(None, paths):
        pattern = re.compile(
            re.escape(path.stem) + r"([A-Za-z0-9_-]{1,20})" + re.escape(path.suffix), re.IGNORECASE
        )
        try:
            names = os.listdir(path.parent)
        except OSError:
            return []
        matches = (pattern.fullmatch(name) for name in names)
        here = {m[1].lower(): m[1] for m in matches if m}
        common = here if common is None else {k: v for k, v in common.items() if k in here}
    return sorted((common or {}).values())
