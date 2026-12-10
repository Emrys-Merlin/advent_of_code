from collections.abc import Sequence
from fractions import Fraction
from typing import NamedTuple, Protocol


class SolutionReport[T: (Fraction, float)](NamedTuple):
    feasible: bool
    particular: list[T]
    basis: list[list[T]]


class Solver[T: (Fraction, float)](Protocol):
    def __call__(
        self,
        aa: Sequence[Sequence[T]],
        b: Sequence[T],
        with_basis: bool = True,
        tol: float = 1e-9,
    ): ...
