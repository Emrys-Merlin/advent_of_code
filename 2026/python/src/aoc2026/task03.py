"""AoC 2026, day 3."""

from collections import defaultdict

from aoc_lib.geometry.point import Point2D as Point
from aoc_lib.registry import solution1, solution2


def _parse_grid(content: str) -> list[Point]:
    return [
        Point(row, col)
        for row, line in enumerate(content.splitlines())
        for col, c in enumerate(line)
        if c == "#"
    ]


@solution1(3)
def task1(content: str) -> str:
    grid_list = _parse_grid(content)
    grid = set(grid_list)

    counter = 0
    for i, (row1, col1) in enumerate(grid_list[:-1]):
        for row2, col2 in grid_list[i + 1 :]:
            if (row2 <= row1) or (col2 <= col1) or ((row2 - row1) != (col2 - col1)):
                continue
            if ((row1, col2) in grid) and ((row2, col1) in grid):
                counter += 1

    return str(counter)


Pair = frozenset[Point]


@solution2(3)
def task2(content: str) -> str:
    grid_list = _parse_grid(content)
    grid = set(grid_list)
    counter = 0
    for i, p in enumerate(grid_list[:-1]):
        for q in grid_list[i + 1 :]:
            # if (p == (0, 1)) and (q == (4, 0)):
            #     breakpoint()
            delta = (p - q).rotate()
            if delta.row == 0:
                # Skip vertical p-q-lines. They belong to an axis aligned square
                # and are already covered by the horizontal line
                continue

            if delta.row < 0:
                # To avoid duplicate counting, only consider "downward edges"
                delta = (q - p).rotate()

            if delta.col < 0:
                # There are two edges that lead to delta.row < 0 that belong to the same
                # square (except for axis aligned). We select one of them by the column sign
                continue

            r = p + delta
            s = q + delta

            if grid.issuperset([r, s]):
                counter += 1

    return str(counter)
