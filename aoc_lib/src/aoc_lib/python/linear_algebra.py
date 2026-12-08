from collections.abc import Sequence
from fractions import Fraction
from typing import NamedTuple


def gauss_elimination[T: (Fraction, float)](
    aa: list[list[T]],
    tol: float = 1e-9,
) -> None:
    if len(aa) == 0:
        return

    n_rows = len(aa)
    n_cols = len(aa[0])
    row_idx = 0
    col_idx = 0

    while row_idx < n_rows and col_idx < n_cols:
        pivot_idx = max(range(row_idx, n_rows), key=lambda idx: abs(aa[idx][col_idx]))
        if _is_zero(aa[pivot_idx][col_idx], tol=tol):
            for idx in range(row_idx, n_rows):
                aa[idx][col_idx] = type(aa[idx][col_idx])(0)
            col_idx += 1
            continue

        aa[row_idx], aa[pivot_idx] = aa[pivot_idx], aa[row_idx]
        for idx in range(row_idx + 1, n_rows):
            f = aa[idx][col_idx] / aa[row_idx][col_idx]
            aa[idx][col_idx] = type(aa[idx][col_idx])(0)

            for idx2 in range(col_idx + 1, n_cols):
                aa[idx][idx2] -= f * aa[row_idx][idx2]

        row_idx += 1
        col_idx += 1


class SolutionReport[T: (Fraction, float)](NamedTuple):
    feasible: bool
    particular: list[T]
    basis: list[list[T]]


def solve[T: (Fraction, float)](
    aa: Sequence[Sequence[T]],
    b: Sequence[T],
    with_basis: bool = True,
    tol: float = 1e-9,
) -> SolutionReport[T]:
    n_rows = len(aa)
    if n_rows == 0:
        raise ValueError("Cannot handle an empty system.")
    n_cols = len(aa[0])
    if n_cols == 0:
        raise ValueError("Cannot handle an empty system.")

    ab = [[*row, bi] for row, bi in zip(aa, b, strict=True)]

    gauss_elimination(ab, tol)

    pivots = _get_pivots(ab, tol)

    # If one pivot is in the b-column, the problem is infeasible
    if pivots and pivots[-1][1] == n_cols:
        return SolutionReport(False, [], [])

    particular = _backfill(ab, pivots)

    basis = []
    if with_basis:
        free_variables = sorted(set(range(n_cols)).difference(col for _, col in pivots))

        basis = [
            _backfill(ab, pivots, free_variable) for free_variable in free_variables
        ]

    return SolutionReport(True, particular, basis)


def _backfill[T: (Fraction, float)](
    ab: Sequence[Sequence[T]],
    pivots: Sequence[tuple[int, int]],
    free_variable: int | None = None,
) -> list[T]:
    particular = [type(ab[0][0])(0)] * (len(ab[0]) - 1)
    pivots = list(reversed(pivots))
    sign = -1
    if free_variable is None:
        sign = 1
        free_variable = -1
    else:
        particular[free_variable] = type(ab[0][0])(1)

    for i, (row_idx, col_idx) in enumerate(pivots):
        row = ab[row_idx]
        pi = sign * row[free_variable]
        for _, other_idx in pivots[:i]:
            pi -= row[other_idx] * particular[other_idx]

        particular[col_idx] = pi / row[col_idx]

    return particular


def _get_pivots[T: (Fraction, float)](
    aa: Sequence[Sequence[T]],
    tol: float,
) -> list[tuple[int, int]]:
    res = []
    for i, row in enumerate(aa):
        for j, entry in enumerate(row):
            if not _is_zero(entry, tol):
                res.append((i, j))
                break

    return res


def _is_zero[T: (Fraction, float)](x: T, tol: float = 1e-9) -> bool:
    if isinstance(x, float):
        return abs(x) < tol

    return x == 0
