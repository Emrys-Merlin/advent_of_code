"""AoC 2020, day 2."""

import re

from aoc_lib.registry import solution1, solution2

REGEX = re.compile(r"(\d+)-(\d+) (\w): (\w+)")


def valid_line(line: str) -> bool:
    match = REGEX.match(line)
    if match is None:
        raise ValueError(f"Invalid line: {line}")

    lo = int(match.group(1))
    hi = int(match.group(2))
    letter = match.group(3)
    password = match.group(4)

    count = 0
    for c in password:
        if letter == c:
            count += 1
            if count > hi:
                return False

    return lo <= count


def valid_line2(line: str) -> bool:
    match = REGEX.match(line)
    if match is None:
        raise ValueError(f"Invalid line: {line}")

    lo = int(match.group(1)) - 1
    hi = int(match.group(2)) - 1
    letter = match.group(3)
    password = match.group(4)

    return (password[lo] == letter) != (password[hi] == letter)


@solution1(2)
def task1(content: str) -> str:
    return str(sum(valid_line(line) for line in content.splitlines()))


@solution2(2)
def task2(content: str) -> str:
    return str(sum(valid_line2(line) for line in content.splitlines()))
