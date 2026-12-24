"""Progress of a model run or a calibration, as a small JSON file for another program (#38).

The file is replaced as a whole, so its reader always finds a complete one. The
format is described in WetSpa docs: io-spec.md, "Progress file".
"""

from __future__ import annotations

import contextlib
import json
import math
import os
import threading
from pathlib import Path
from typing import TYPE_CHECKING

from rffm_wetspa.monthly import by_month

if TYPE_CHECKING:
    from rffm_wetspa.calibration import SearchRun
    from rffm_wetspa.calibration.sensitivity import SensitivityResult


class Progress:
    """Counts the model runs of one step at a time. Without a path it does nothing.

    It also keeps the score of every run of the search, the best values so far and the
    sensitivity (a :class:`~rffm_wetspa.calibration.SearchWatcher`). Those stay in the file
    until the end. Nothing in it comes from the validation period.

    Model runs may end in several threads at once, so every change holds the lock.
    """

    def __init__(self, path: str | Path | None = None, monthly: bool = False) -> None:
        self._path = Path(path) if path else None
        self._monthly = monthly
        self._scores: list[list[float | None]] = []
        self._kept: dict[str, object] = {}
        self._warnings: dict[str, str] = {}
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

    def reached(
        self, step: str, model: str, percent: int = 0, seconds_left: float | None = None
    ) -> None:
        """How far a single model run is."""
        with self._lock:
            self._done, self._total = percent, 100
            left = None if seconds_left is None else round(seconds_left)
            self._state = {"step": step, "model": model, "seconds_left": left}
            self._write()

    def sensitivity(self, result: SensitivityResult) -> None:
        """How much AM changes when a parameter moves through its range."""
        with self._lock:
            self._kept["sensitivity"] = [
                {"name": p.name, "am": _short(p.mu_star["am"])} for p in result.parameters
            ]
            self._write()

    def warn(self, about: str, text: str | None) -> None:
        """An alert for the user. A later one about the same subject replaces it."""
        with self._lock:
            if text:
                self._warnings[about] = text
                self._kept["warnings"] = list(self._warnings.values())
                self._write()

    def searched(self, run: SearchRun, best: bool) -> None:
        with self._lock:
            self._scores.append([_short(run.objective_value), _short(run.am)])
            if best:
                self._state |= {
                    "objective_value": _finite(run.objective_value),
                    "am": _finite(run.am),
                }
                self._kept["best_parameters"] = {k: _short(v) for k, v in run.parameters.items()}
                if self._monthly:
                    self._kept["monthly"] = _monthly(run)
            self._write()

    def new_objective(self) -> None:
        with self._lock:
            self._state |= {"objective_value": None, "am": None}
            self._kept["scores_from"] = len(self._scores)
            self._write()

    def stopped(self, runs_left: int) -> None:
        with self._lock:
            self._total = self._done + runs_left
            self._write()

    def _write(self) -> None:
        if not self._path:
            return
        # The plan is an estimate: an optimiser can stop early or need a run more.
        data = self._state | {"done": self._done, "total": max(self._total, self._done)}
        data |= self._kept
        if self._scores:
            data["scores"] = self._scores
        part = self._path.with_name(self._path.name + ".part")
        # Hours of model runs must not be lost because, say, a reader has the file open on
        # Windows. The next model run writes it again.
        with contextlib.suppress(OSError):
            part.write_text(json.dumps(data) + "\n", encoding="utf-8")
            os.replace(part, self._path)


def _finite(value: float) -> float | None:
    return value if math.isfinite(value) else None


def _short(value: float) -> float | None:
    """Enough digits for a chart. A long search writes thousands of these after every run."""
    return float(f"{value:.5g}") if math.isfinite(value) else None


def _monthly(run: SearchRun) -> dict[str, list]:
    measured = [v if v >= 0 else math.nan for v in run.observed]  # negative means missing
    simulated = by_month(run.times, run.simulated)
    observed = by_month(run.times, measured)
    months = sorted({(t.year, t.month) for t in run.times})
    return {
        "months": [f"{y:04d}-{m:02d}" for y, m in months],
        "observed_m3s": [_short(observed.get(m, math.nan)) for m in months],
        "simulated_m3s": [_short(simulated.get(m, math.nan)) for m in months],
    }
