"""AoC 2026, day 8."""

import re
from math import floor, sqrt

from aoc_lib.registry import solution1, solution2

REGEX = re.compile(r"Seed: (\w+)\nPassword start: (\d+)\nPassword length: (\d+)")
OFFSET = 100_000_000_000_000


def parse_input(content: str) -> tuple[str, int, int]:
    match = REGEX.match(content)
    if match is None:
        raise RuntimeError("Invalid input.")

    return match.group(1), int(match.group(2)), int(match.group(3))


def get_password(
    seed: str,
    start: int,
    length: int,
) -> str:
    start -= 1  # 0-indexing
    end = start + length
    password = seed

    counter = 0
    while len(password) < end:
        extension = password[counter : 2 * counter + 1][::-1]
        password += extension
        counter += 1

    return password[start:end]


def get_password_via_index(
    seed: str,
    start: int,
    length: int,
) -> str:
    start -= 1  # 0-indexing
    end = start + length

    res = []
    for idx in range(start, end):
        seed_idx = map_idx(idx, len(seed))
        res.append(seed[seed_idx])

    return "".join(res)


def map_idx(idx: int, seed_length: int) -> int:
    while idx >= seed_length:
        iteration = floor(1 / 2 + sqrt(1 / 4 + 2 * (idx - seed_length)))
        length = seed_length + iteration * (iteration + 1) // 2
        idx = iteration - 1 + length - 1 - idx

    return idx


@solution1(8)
def task1(content: str) -> str:
    seed, start, length = parse_input(content)
    return get_password(seed, start, length)


@solution2(8)
def task2(content: str) -> str:
    seed, start, length = parse_input(content)
    start += OFFSET
    return get_password_via_index(seed, start, length)
