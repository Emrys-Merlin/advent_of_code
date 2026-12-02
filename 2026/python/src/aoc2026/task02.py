"""AoC 2026, day 2."""

from functools import cache

from aoc_lib.registry import solution1, solution2

ORDER = {color: i for i, color in enumerate("roygbv")}
FURTHEST_DISTANCE = "rvbgyo"


@cache
def distance(start: str, end: str) -> int:
    dist = ORDER[end] - ORDER[start]
    while dist <= 0:
        dist += len(ORDER)

    return dist


def next_color_total_distance(content: str) -> int:
    return sum(map(distance, "r" + content, content))


@solution1(2)
def task1(content: str) -> str:
    return str(next_color_total_distance(content.strip()))


@solution2(2)
def task2(content: str) -> str:
    content = content.strip()
    n_steps = len(content)
    existing_colors = set(content)
    return str(
        next_color_total_distance(
            "".join(color for color in FURTHEST_DISTANCE if color in existing_colors)
        )
        + (n_steps - len(existing_colors)) * len(ORDER)
    )
