"""Small dense linear algebra (a handful of parameters), so the package needs no numpy."""

from __future__ import annotations

from collections.abc import Sequence


def solve(a: Sequence[Sequence[float]], b: Sequence[float]) -> list[float]:
    """Solve a x = b by Gaussian elimination with partial pivoting."""
    n = len(b)
    m = [list(map(float, row)) + [float(b[i])] for i, row in enumerate(a)]
    for col in range(n):
        piv = max(range(col, n), key=lambda r: abs(m[r][col]))
        if abs(m[piv][col]) < 1e-300:
            raise ValueError("singular matrix")
        m[col], m[piv] = m[piv], m[col]
        for r in range(col + 1, n):
            f = m[r][col] / m[col][col]
            if f:
                for c in range(col, n + 1):
                    m[r][c] -= f * m[col][c]
    x = [0.0] * n
    for r in range(n - 1, -1, -1):
        x[r] = (m[r][n] - sum(m[r][c] * x[c] for c in range(r + 1, n))) / m[r][r]
    return x


def inverse(a: Sequence[Sequence[float]]) -> list[list[float]]:
    """Matrix inverse by Gauss-Jordan elimination with partial pivoting."""
    n = len(a)
    m = [
        list(map(float, row)) + [1.0 if i == j else 0.0 for j in range(n)]
        for i, row in enumerate(a)
    ]
    for col in range(n):
        piv = max(range(col, n), key=lambda r: abs(m[r][col]))
        if abs(m[piv][col]) < 1e-300:
            raise ValueError("singular matrix")
        m[col], m[piv] = m[piv], m[col]
        p = m[col][col]
        m[col] = [v / p for v in m[col]]
        for r in range(n):
            if r != col and m[r][col]:
                f = m[r][col]
                m[r] = [v - f * w for v, w in zip(m[r], m[col], strict=True)]
    return [row[n:] for row in m]


def jtj(jac: Sequence[Sequence[float]]) -> list[list[float]]:
    """Jᵀ J for a Jacobian given as rows (one per residual)."""
    n = len(jac[0]) if jac else 0
    out = [[0.0] * n for _ in range(n)]
    for row in jac:
        for i in range(n):
            ri = row[i]
            if ri:
                for j in range(n):
                    out[i][j] += ri * row[j]
    return out


def jtr(jac: Sequence[Sequence[float]], r: Sequence[float]) -> list[float]:
    """Jᵀ r."""
    n = len(jac[0]) if jac else 0
    out = [0.0] * n
    for row, v in zip(jac, r, strict=True):
        for i in range(n):
            out[i] += row[i] * v
    return out
