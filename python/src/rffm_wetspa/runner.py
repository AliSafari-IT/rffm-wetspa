"""Run the WetSpa executable for a configuration."""

from __future__ import annotations

import json
import os
import shutil
import subprocess
import time
from dataclasses import dataclass
from pathlib import Path

from rffm_wetspa.config import WetSpaConfig
from rffm_wetspa.results import TimeSeries, read_gauges, read_timeseries

ENV_BINARY = "RFFM_WETSPA_BIN"


class WetSpaError(RuntimeError):
    """The model could not run or stopped with an error."""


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


@dataclass
class RunResult:
    """Outcome of a successful run."""

    output_dir: Path
    runtime_seconds: float
    summary: dict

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
) -> RunResult:
    """Write `config.nml` into the output directory, run the model and return its result.

    stdout/stderr go to `wetspa.log` in the output directory.
    """
    exe = executable or find_executable()
    out = Path(config.output_dir).resolve()
    out.mkdir(parents=True, exist_ok=True)
    cfg = config.resolved(Path.cwd()).model_copy(update={"output_dir": out})
    nml = out / "config.nml"
    nml.write_text(cfg.to_namelist())
    log = out / "wetspa.log"
    started = time.monotonic()
    with open(log, "w") as fh:
        try:
            proc = subprocess.run(
                [str(exe), str(nml)], stdout=fh, stderr=subprocess.STDOUT, timeout=timeout
            )
        except subprocess.TimeoutExpired as exc:
            raise WetSpaError(f"wetspa timed out after {timeout} s (log: {log})") from exc
    elapsed = time.monotonic() - started
    if proc.returncode != 0:
        tail = log.read_text().strip().splitlines()[-5:]
        raise WetSpaError(f"wetspa failed with exit code {proc.returncode}: " + " | ".join(tail))
    summary_path = out / "run.json"
    summary = json.loads(summary_path.read_text()) if summary_path.exists() else {}
    return RunResult(output_dir=out, runtime_seconds=elapsed, summary=summary)
