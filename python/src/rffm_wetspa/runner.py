"""Run the WetSpa executable for a configuration."""

from __future__ import annotations

import json
import os
import re
import shutil
import subprocess
import time
from dataclasses import dataclass
from pathlib import Path

from rffm_wetspa.config import WetSpaConfig
from rffm_wetspa.progress import Progress
from rffm_wetspa.results import TimeSeries, read_gauges, read_timeseries

#: Said when the model gives more water than fell as rain.
IMPOSSIBLE_FLOW = "the model gave impossible flow, with more water than fell as rain"
ENV_BINARY = "RFFM_WETSPA_BIN"
WATCH_SECONDS = 1.0


class WetSpaError(RuntimeError):
    """The model could not run or stopped with an error."""

    def __init__(self, message: str, code: int | None = None) -> None:
        super().__init__(message)
        #: Exit code of the model program; below 0: the signal that ended it.
        self.code = code


class ImpossibleFlow(WetSpaError):
    """The run ended, but more water left the catchment than fell as rain."""


def find_executable() -> Path:
    """Locate the `wetspa` binary: $RFFM_WETSPA_BIN, then PATH, then a local build."""
    env = os.environ.get(ENV_BINARY)
    if env:
        p = Path(env)
        if not p.is_file():
            raise WetSpaError(f"{ENV_BINARY}={env} does not exist")
        return p
    found = shutil.which("wetspa")
    if found:
        return Path(found)
    repo = Path(__file__).resolve().parents[3]
    for candidate in (repo / "build" / "wetspa", repo / ".build" / "wetspa"):
        if candidate.is_file():
            return candidate
    raise WetSpaError(
        f"wetspa executable not found: build core/ with CMake, put it on PATH or set {ENV_BINARY}"
    )


class _Watch:
    """Reads in the log of a run how far the model is, and writes it to the progress file."""

    def __init__(self, log: Path, progress: Progress, config: WetSpaConfig) -> None:
        self._log, self._progress, self._model = log, progress, config.model
        self._simulating: float | None = None  # since when
        self._last: tuple[str, int] | None = None
        self.look()

    def look(self) -> None:
        text = self._log.read_text(errors="replace")
        percent = 0
        if "wetspa: writing the results" in text:
            step = "writing"
        elif "time steps: " in text:
            step = "simulation"
            percent = max(map(int, re.findall(r"simulating cells: (\d+)%", text)), default=0)
        else:
            step = "reading"
        if (step, percent) == self._last:
            return
        self._last = step, percent
        now = time.monotonic()
        left = None
        if step == "simulation":
            self._simulating = self._simulating or now
            # The cells take about the same time each.
            if percent >= 2:
                left = (now - self._simulating) / percent * (100 - percent)
        self._progress.reached(step, self._model, percent, left)


def _execute(command: list[str], log, timeout: float | None, watch: _Watch | None) -> int:
    """Run the program and return its exit code. It never outlives this call."""
    ends = None if timeout is None else time.monotonic() + timeout
    with subprocess.Popen(command, stdout=log, stderr=subprocess.STDOUT) as process:
        try:
            while True:
                left = None if ends is None else max(0.0, ends - time.monotonic())
                if watch is None:
                    return process.wait(left)
                try:
                    code = process.wait(WATCH_SECONDS if left is None else min(WATCH_SECONDS, left))
                    watch.look()
                    return code
                except subprocess.TimeoutExpired:
                    if left is not None and left <= WATCH_SECONDS:
                        raise
                watch.look()
        except BaseException:
            process.kill()
            raise


@dataclass
class RunResult:
    """Outcome of a successful run."""

    output_dir: Path
    runtime_seconds: float
    summary: dict

    @property
    def possible(self) -> bool:
        """False when far more water left the catchment than fell as rain."""
        return self.summary.get("flow_possible", True) is not False

    @property
    def discharge(self) -> TimeSeries:
        return read_timeseries(self.output_dir / "discharge.csv")

    @property
    def balance(self) -> TimeSeries:
        return read_timeseries(self.output_dir / "balance.csv")

    @property
    def gauges(self) -> dict[str, TimeSeries]:
        """Discharge per gauge ({} when the run had no gauges)."""
        path = self.output_dir / "gauges.csv"
        return read_gauges(path) if path.exists() else {}

    def maps(self) -> list[Path]:
        return sorted((self.output_dir / "maps").glob("*.asc"))


def run(
    config: WetSpaConfig,
    executable: Path | None = None,
    timeout: float | None = None,
    progress: Progress | None = None,
) -> RunResult:
    """Write `config.nml` into the output directory, run the model and return its result.

    stdout/stderr go to `wetspa.log` in the output directory. `progress` follows that log.
    """
    exe = executable or find_executable()
    out = Path(config.output_dir).resolve()
    out.mkdir(parents=True, exist_ok=True)
    cfg = config.resolved(Path.cwd()).model_copy(update={"output_dir": out})
    if progress:
        cfg = cfg.model_copy(update={"quiet": False})
    nml = out / "config.nml"
    nml.write_text(cfg.to_namelist())
    log = out / "wetspa.log"
    started = time.monotonic()
    with open(log, "w") as fh:
        try:
            code = _execute(
                [str(exe), str(nml)], fh, timeout, progress and _Watch(log, progress, cfg)
            )
        except subprocess.TimeoutExpired as exc:
            raise WetSpaError(f"wetspa timed out after {timeout} s (log: {log})") from exc
    elapsed = time.monotonic() - started
    if code != 0:
        tail = log.read_text().strip().splitlines()[-5:]
        raise WetSpaError(f"wetspa failed with exit code {code}: " + " | ".join(tail), code)
    summary_path = out / "run.json"
    summary = json.loads(summary_path.read_text()) if summary_path.exists() else {}
    return RunResult(output_dir=out, runtime_seconds=elapsed, summary=summary)
