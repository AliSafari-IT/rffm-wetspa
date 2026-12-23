"""Monthly means and totals of time series, for charts."""

from __future__ import annotations

import math
from collections import Counter, defaultdict
from collections.abc import Sequence
from datetime import datetime

#: Share of a month's or a year's steps that must have a value for its mean or total.
MIN_SHARE = 0.8


def by_month(
    times: Sequence[datetime], values: Sequence[float], total: bool = False
) -> dict[tuple[int, int], float]:
    """The mean of each (year, month), or its total. NaN means missing."""
    groups: dict[tuple[int, int], list[float]] = defaultdict(list)
    sizes: Counter[tuple[int, int]] = Counter()
    for t, v in zip(times, values, strict=True):
        sizes[(t.year, t.month)] += 1
        if not math.isnan(v):
            groups[(t.year, t.month)].append(v)
    out = {}
    for month, known in groups.items():
        if len(known) >= MIN_SHARE * sizes[month]:
            mean = sum(known) / len(known)
            # The total is that of all the month's steps in the table.
            out[month] = mean * sizes[month] if total else mean
    return out
