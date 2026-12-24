"""Why a command stopped, in words for a person who does not know the program.

Another program that starts a command names a file in ``RFFM_FAILURE_FILE``. When the
command stops with an error, it writes there what went wrong and what the user can do. The
format is described in WetSpa docs: io-spec.md, "Failure file".
"""

from __future__ import annotations

import errno
import json
import os
from dataclasses import asdict, dataclass
from pathlib import Path

from pydantic import ValidationError

ENV_FILE = "RFFM_FAILURE_FILE"

#: Errors whose text is written for the user. Others are mistakes in the program.
EXPECTED = (ValueError, OSError, ImportError, MemoryError)

CORRECT_SETTINGS = "Correct the settings, then start again."
CORRECT_FILE = "Correct this file on your computer, then start again."
FREE_MEMORY = (
    "Close other programs, or let the computer run fewer models at the same time "
    "(workers in the settings of the runner), then start again."
)

#: What to do about a message of the model program: the first one with a matching part.
_MODEL_ADVICE = (
    ("not enough memory", FREE_MEMORY),
    ("cannot write", "Look if the disk is full and if you may write in the folder of the basin."),
    (
        "not found",
        "Look if the file is there and if its name in the settings file is right, then "
        "start again.",
    ),
    (
        "fewer rows than",
        "All tables must cover the same time steps. Add the missing rows, then start again.",
    ),
    (
        "negative precipitation",
        "Rainfall cannot be below 0. Correct the rainfall table, also codes such as -999 for "
        "missing values, then start again.",
    ),
    (
        "no active cells",
        "Look if the maps cover the same area, and if the numbers of the land-use and soil "
        "classes are those that the model knows.",
    ),
    (
        "same size as",
        "All maps must have the same rows, columns and cell size. Make this map again.",
    ),
    ("&parameters", "Correct this parameter in the settings, then start again."),
    ("&", "Correct this in the settings file of the basin, then start again."),
)


@dataclass(frozen=True)
class Failure:
    what: str
    todo: str
    #: False when this program did not foresee the problem.
    known: bool = True


def explain(error: BaseException) -> Failure:
    """What went wrong and what the user can do about it."""
    from rffm_wetspa.runner import WetSpaError

    if isinstance(error, WetSpaError):
        return _model(error)
    if isinstance(error, MemoryError):
        return Failure("The computer ran out of memory.", FREE_MEMORY)
    if isinstance(error, ValidationError):
        return Failure(_settings(error), CORRECT_SETTINGS)
    if isinstance(error, json.JSONDecodeError):
        return Failure(
            f"A JSON file cannot be read. The mistake is at line {error.lineno}, "
            f"column {error.colno}: {error.msg}.",
            "Look in the settings file for a missing comma, quote or bracket, then start again.",
        )
    if isinstance(error, UnicodeDecodeError):
        return Failure(
            "A file holds characters that are not plain text.",
            "Save the settings file and the tables as plain text (UTF-8), then start again.",
        )
    if isinstance(error, OSError):
        return _file(error)
    if isinstance(error, ImportError):
        return Failure(
            _sentence(error), "Install the model again, as its README describes, then start again."
        )
    if isinstance(error, ValueError):
        return Failure(_sentence(error), "Correct this, then start again.")
    return Failure(
        "The program stopped on a problem that it does not know "
        f"({type(error).__name__}: {error}).",
        "This is probably a mistake in the program, not something you did wrong. With the same "
        "settings it will probably stop again. The technical log shows where it stopped: send it "
        "to the people who maintain RFFM.",
        known=False,
    )


def _sentence(error: BaseException) -> str:
    text = str(error).strip() or type(error).__name__
    text = text[0].upper() + text[1:] if text.split()[0].isalpha() else text
    return text if text.endswith((".", "!", "?")) else text + "."


def _settings(error: ValidationError) -> str:
    problems = []
    for item in error.errors()[:5]:
        where = ".".join(map(str, item["loc"]))
        text = item["msg"].removeprefix("Value error, ")
        problems.append(f"{where}: {text}" if where else text)
    return "The settings of the basin are not right. " + "; ".join(problems) + "."


def _file(error: OSError) -> Failure:
    file = f" ({error.filename})" if error.filename else ""
    if error.errno in (errno.ENOSPC, errno.EDQUOT):
        return Failure(
            f"The disk is full{file}.", "Make room on the disk of this computer, then start again."
        )
    if error.errno in (errno.EACCES, errno.EPERM, errno.EROFS):
        return Failure(
            f"The program may not read or write a file or folder{file}.",
            "Give your user account access to the folder of the basin, then start again.",
        )
    if isinstance(error, FileNotFoundError):
        return Failure(
            f"A file or folder was not found{file}." if error.filename else _sentence(error),
            "Look if it is there and if its name in the settings file is right, then start again.",
        )
    reason = error.strerror or str(error)
    return Failure(
        f"The computer could not read or write a file{file}: {reason}.",
        "Look if the disk or network folder works, then start again.",
    )


def _model(error: Exception) -> Failure:
    code = getattr(error, "code", None)
    if code == -9:
        return Failure(
            "The computer stopped the model in the middle of a run. This usually happens when "
            "the memory is full.",
            FREE_MEMORY,
        )
    if code is not None and code < 0:
        return Failure(
            f"The model program crashed (signal {-code}).",
            "Run the check of the input data. When it finds no errors, this is probably a mistake "
            "in the program: send the technical log to the people who maintain RFFM.",
            known=False,
        )
    text = str(error)
    _, own, told = text.partition("wetspa: error: ")
    if own:
        told = told.partition(" | ")[0]
        for part, advice in _MODEL_ADVICE:
            if part in told:
                return Failure(f"The model stopped: {told.rstrip('.')}.", advice)
        return Failure(
            f"The model stopped: {told.rstrip('.')}.",
            "Correct the maps, tables or settings that it names, then start again.",
        )
    if code is not None:
        return Failure(
            f"The model program stopped without a reason (exit code {code}).",
            "Run the check of the input data. When it finds no errors, send the technical log to "
            "the people who maintain RFFM.",
            known=False,
        )
    return Failure(_sentence(error), "Correct this, then start again.")


def tell(failure: Failure) -> None:
    """Write the failure file, if the program that started this one asked for it."""
    path = os.environ.get(ENV_FILE)
    if not path:
        return
    try:
        Path(path).write_text(json.dumps(asdict(failure)) + "\n", encoding="utf-8")
    except OSError:
        pass  # the message is on stderr too
