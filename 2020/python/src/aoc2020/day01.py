"""AoC 2020, day 1."""

from itertools import permutations
from math import prod

from bisect import bisect_left

from aoc_lib.registry import solution1, solution2


def parse_input(content: str) -> list[int]:
    return [int(line) for line in content.split()]


def find_pair(
    numbers: list[int],
    target: int = 2020,
) -> tuple[int, int]:
    numbers.sort()
    mid = target // 2

    right = bisect_left(numbers, mid)
    left = right - 1

    while left >= 0 and right < len(numbers):
        lo = numbers[left]
        hi = numbers[right]
        sm = lo + hi
        if sm == target:
            return lo, hi

        if sm < target:
            right += 1
            continue

        left -= 1

    raise RuntimeError("Should not be reached.")


def find_triple(
    numbers: list[int],
    target: int = 2020,
) -> tuple[int, int, int]:
    numbers.sort()
    for triple in permutations(numbers, r=3):
        if sum(triple) == target:
            return triple

    raise RuntimeError("Should not be reached.")


@solution1(1)
def task1(content: str) -> str:
    numbers = parse_input(content)
    lo, hi = find_pair(numbers)
    return str(lo * hi)


@solution2(1)
def task2(content: str) -> str:
    numbers = parse_input(content)
    triple = find_triple(numbers)
    return str(prod(triple))
