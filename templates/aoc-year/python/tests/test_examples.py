from typing import TYPE_CHECKING

from aoc_lib.registry import patched

if TYPE_CHECKING:
    from aoc_lib.registry import Solver


def test_example(
    solver: Solver,
    content: str,
    solution: str,
    overrides: dict[str, object],
) -> None:
    with patched(solver, overrides):
        assert solver(content) == solution
