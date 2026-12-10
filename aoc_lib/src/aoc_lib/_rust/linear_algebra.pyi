from collections.abc import Sequence


def solve(
    aa: Sequence[Sequence[float]],
    b: Sequence[float],
    with_basis: bool = True,
    tol: float = 1e-9,
) -> tuple[bool, list[float], list[list[float]]]: ...
