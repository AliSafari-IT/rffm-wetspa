"""Progress of a long calibration, as a small JSON file that another program can read (#38).

The file is replaced after every model run, so its reader always finds a complete one. The
format is described in docs/io-spec.md, "Progress file".
"""

from __future__ import annotations

import contextlib
import json
import math
import os
import threading
from pathlib import Path


class Progress:
    """Counts the model runs of one step at a time. Without a path it does nothing.

    Model runs may end in several threads at once, so every change holds the lock.
    """

    def __init__(self, path: str | Path | None = None) -> None:
        self._path = Path(path) if path else None
        self._lock = threading.Lock()
        self._state: dict[str, object] = {}
        self._done = self._total = 0
        if self._path:
            try:
                self._path.parent.mkdir(parents=True, exist_ok=True)
            except OSError as exc:
                raise ValueError(f"cannot create the folder of {self._path}: {exc}") from exc

    def start(self, step: str, total: int, model: str | None = None) -> None:
        """Begin a step with the planned number of model runs."""
        with self._lock:
            self._done, self._total = 0, total
            self._state = {"step": step, "model": model, "objective_value": None, "am": None}
            self._write()

    def run_done(self) -> None:
        with self._lock:
            self._done += 1
            self._write()

    def best(self, objective_value: float, am: float) -> None:
        """The best run so far: the minimised objective value, and its AM."""
        with self._lock:
            self._state |= {
                "objective_value": objective_value if math.isfinite(objective_value) else None,
                "am": am if math.isfinite(am) else None,
            }
            self._write()

    def _write(self) -> None:
        if not self._path:
            return
        # The plan is an estimate: an optimiser can stop early or need a run more.
        data = self._state | {"done": self._done, "total": max(self._total, self._done)}
        part = self._path.with_name(self._path.name + ".part")
        # Hours of model runs must not be lost because, say, a reader has the file open on
        # Windows. The next model run writes it again.
        with contextlib.suppress(OSError):
            part.write_text(json.dumps(data) + "\n", encoding="utf-8")
            os.replace(part, self._path)
