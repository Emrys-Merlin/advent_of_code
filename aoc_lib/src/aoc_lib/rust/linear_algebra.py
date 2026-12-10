from collections.abc import Sequence

from aoc_lib._rust.linear_algebra import solve as _solve
from aoc_lib.interface.linear_algebra import SolutionReport


def solve(
    aa: Sequence[Sequence[float]],
    b: Sequence[float],
    with_basis: bool,
    tol: float = 1e-9,
) -> SolutionReport[float]:
    feasible, particular, basis = _solve(aa, b, with_basis, tol)
    return SolutionReport(feasible, particular, basis)
