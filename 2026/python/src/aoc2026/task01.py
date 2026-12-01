"""AoC 2026, day 1."""

from collections import Counter
from heapq import nlargest, nsmallest
from math import prod
from operator import itemgetter

from aoc_lib.registry import solution1, solution2


def _util(content: str, most: bool) -> str:
    counts = Counter(content.split())
    selector = nlargest if most else nsmallest
    top = selector(3, counts.items(), key=itemgetter(1))
    result = prod(int(id) for id, _ in top)

    return str(result)


@solution1(1)
def task1(content: str) -> str:
    return _util(content, True)


@solution2(1)
def task2(content: str) -> str:
    return _util(content, False)
