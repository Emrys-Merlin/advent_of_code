"""AoC 2026, day 1."""

from collections import Counter
from math import prod

from aoc_lib.registry import solution1, solution2


def _util(content: str, most: bool) -> str:
    counts = Counter(line.strip() for line in content.splitlines())
    if most:
        result = prod(int(id) for id, _ in counts.most_common(3))
    else:
        result = prod(int(id) for id in sorted(counts.keys(), key=counts.get)[:3])  # ty: ignore[no-matching-overload]

    return str(result)


@solution1(1)
def task1(content: str) -> str:
    return _util(content, True)


@solution2(1)
def task2(content: str) -> str:
    return _util(content, False)
