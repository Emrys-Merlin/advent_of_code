"""AoC 2026, day 3."""

import os
from collections import defaultdict
from concurrent.futures import ThreadPoolExecutor

from aoc_lib.registry import solution1, solution2

Point = tuple[int, int]
N_JOBS = int(os.getenv("N_JOBS", "1"))


def _parse_grid(content: str) -> list[Point]:
    return [
        (row, col)
        for row, line in enumerate(content.splitlines())
        for col, c in enumerate(line)
        if c == "#"
    ]


@solution1(3)
def task1(content: str) -> str:
    grid_list = _parse_grid(content)
    grid = set(grid_list)

    # The diagonals enumerated by their offset from the origin
    diagonals: defaultdict[int, list[Point]] = defaultdict(list)
    for row, col in grid_list:
        diagonals[row - col].append((row, col))

    # Idea: Axis aligned squares have "opposite vertices" on a diagonal.
    # We compare points that lie on the same diagonal.
    counter = 0
    for trees in diagonals.values():
        for i, (row1, col1) in enumerate(trees):
            for row2, col2 in trees[i + 1 :]:
                if ((row1, col2) in grid) and ((row2, col1) in grid):
                    counter += 1

    return str(counter)


@solution2(3)
def task2(content: str) -> str:
    grid_list = _parse_grid(content)
    grid = set(grid_list)

    def _inner(
        i_ps: list[tuple[int, Point]],
        grid_list: list[Point] = grid_list,
        grid: set[Point] = grid,
    ) -> int:
        counter = 0
        for i, p in i_ps:
            p_col = p[1]
            for q in grid_list[i + 1 :]:
                # This check avoids double counting squares.
                # Implicitly, we also skip q.col < p.col, due to the sorting of the grid.
                # So, we only consider edges that rise from left to right or are horizontal.
                if q[1] <= p_col:
                    continue

                # Rotate the difference vector clockwise
                # This ensures that delta always points to the "lower right"
                # (also avoiding double counting)
                delta_row = q[1] - p[1]
                delta_col = p[0] - q[0]

                if (p[0] + delta_row, p[1] + delta_col) in grid and (
                    q[0] + delta_row,
                    q[1] + delta_col,
                ) in grid:
                    counter += 1

        return counter

    if N_JOBS < 0:
        n = os.process_cpu_count()
    else:
        n = N_JOBS
    i_ps = list(enumerate(grid_list))
    chunks = [i_ps[i::n] for i in range(n)]
    with ThreadPoolExecutor(max_workers=n) as executor:
        return str(sum(executor.map(_inner, chunks)))
