"""AoC 2026, day 4."""

from aoc_lib.registry import solution1, solution2


def precheck(line: str, n: int) -> bool:
    for left, right in zip(line, line[n:]):
        if (left != "?") and (right != "?") and (left != right):
            return False

    return True


def n_pattern_possible(line: str, n: int, run_precheck: bool) -> bool:
    if run_precheck and not precheck(line, n):
        return False

    pattern = [""] * n

    for i, candidate in enumerate(line):
        if candidate == "?":
            continue

        idx = i % n
        if (current := pattern[idx]) and current != candidate:
            return False

        pattern[idx] = candidate

    return True


def shortest_pattern(line: str, run_precheck: bool) -> int:
    for n in range(1, len(line) + 1):
        if n_pattern_possible(line, n, run_precheck):
            return n

    raise RuntimeError("This should never be reached.")


@solution1(4)
def task1(content: str) -> str:
    return str(sum(shortest_pattern(line, False) for line in content.split()))


@solution2(4)
def task2(content: str) -> str:
    return str(shortest_pattern("".join(content.split()), True))
