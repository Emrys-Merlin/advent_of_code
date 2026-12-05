"""AoC 2026, day 5."""

from collections.abc import Callable

from aoc_lib.registry import solution1, solution2

Op = Callable[[int], int]


def get_append(n: int) -> Op:
    def inner(x: int) -> int:
        return 10 * x + n

    return inner


def get_mult(n: int) -> Op:
    def inner(x: int) -> int:
        return x * n

    return inner


def get_div(n: int) -> Op:
    def inner(x: int) -> int:
        return x // n

    return inner


def get_replace(old: str, new: str) -> Op:
    def inner(x: int) -> int:
        return int(str(x).replace(old, new))

    return inner


def octal(x: int) -> int:
    return int(oct(x)[2:])


def backspace(x: int) -> int:
    return x // 10


def parse_ops(content: str) -> list[Op]:
    ops = []
    for op_str in content.split():
        if op_str == "[oct]":
            ops.append(octal)
        elif op_str == "[bksp]":
            ops.append(backspace)
        elif op_str.startswith("[*"):
            ops.append(get_mult(int(op_str[2])))
        elif op_str.startswith("[/"):
            ops.append(get_div(int(op_str[2])))
        elif "->" in op_str:
            ops.append(get_replace(op_str[1], op_str[4]))
        else:
            ops.append(get_append(int(op_str[1])))

    return ops


def bfs(ops: list[Op], depth: int | None = None, limit: int | None = None) -> int:
    visited = {0}
    frontier = [0]
    d = 0

    while frontier and (depth is None or d < depth):
        next_frontier = []
        for state in frontier:
            for op in ops:
                new_state = op(state)
                if (limit is not None and new_state >= limit) or new_state in visited:
                    continue

                next_frontier.append(new_state)
                visited.add(new_state)
        frontier = next_frontier
        d += 1

    return sum(visited)


@solution1(5)
def task1(content: str) -> str:
    ops = parse_ops(content)
    return str(bfs(ops, depth=3))


@solution2(5)
def task2(content: str) -> str:
    ops = parse_ops(content)
    return str(bfs(ops, limit=10_000))
