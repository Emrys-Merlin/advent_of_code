"""AoC 2026, day 5."""

from collections import deque
from collections.abc import Callable
from functools import cache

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
    @cache
    def inner(x: int) -> int:
        # y = 0
        # mult = 1
        # while x:
        #     x, d = divmod(x, 10)
        #     if d == old:
        #         d = new

        #     y += d * mult
        #     mult *= 10

        # return y
        return int(str(x).replace(old, new))

    return inner


@cache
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
            ops.append(get_replace((op_str[1]), (op_str[4])))
        else:
            ops.append(get_append(int(op_str[1])))

    return ops


@solution1(5)
def task1(content: str) -> str:
    ops = parse_ops(content)
    queue = deque([(0, 0)])
    visited = {0}

    while queue:
        state, depth = queue.popleft()

        visited.add(state)

        if depth == 3:
            continue

        for op in ops:
            new_state = op(state)
            if new_state in visited:
                continue

            queue.append((new_state, depth + 1))

    return str(sum(visited))


@solution2(5)
def task2(content: str) -> str:
    ops = parse_ops(content)
    queue = deque([(0, 0)])
    visited = {0}

    while queue:
        state, depth = queue.popleft()

        visited.add(state)

        for op in ops:
            new_state = op(state)
            if (new_state in visited) or (len(str(new_state)) > 4):
                continue

            queue.append((new_state, depth + 1))

    return str(sum(visited))
