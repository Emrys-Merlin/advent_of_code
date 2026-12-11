"""AoC 2026, day 11."""

import re
from typing import Literal, NamedTuple, Protocol, Self

from aoc_lib.interval import Interval, merge_intervals
from aoc_lib.registry import solution1, solution2

ADD = re.compile(r"acc = acc \+ (-?\d+)( if acc (<|>) (-?\d+))?")
DIFF = re.compile(r"acc = (-?\d+) - acc( if acc (>|<) (-?\d+))?")


class Op(Protocol):
    def __call__(self, acc: int) -> int: ...

    def rev(self, outputs: list[Interval]) -> list[Interval]: ...


class Affine(NamedTuple):
    sign: Literal[-1, 1]
    offset: int

    def __call__(self, acc: int) -> int:
        return self.sign * acc + self.offset

    def rev(self, outputs: list[Interval]) -> list[Interval]:
        res = []
        for out in outputs[:: self.sign]:
            pre_lo = self.rev_single(out.lo)
            pre_hi = self.rev_single(out.hi)
            if self.sign < 0:
                res.append(Interval(pre_hi + 1, pre_lo + 1))
            else:
                res.append(Interval(pre_lo, pre_hi))

        return res

    def rev_single(self, acc: int) -> int:
        return self.sign * (acc - self.offset)

    def concat(self, other: Self) -> Self:
        sign = self.sign * other.sign
        offset = self.sign * other.offset + self.offset
        return type(self)(sign, offset)


ID = Affine(1, 0)


class Branch(NamedTuple):
    boundary: int
    left_inclusive: bool
    left: Affine
    right: Affine

    def __call__(self, acc: int) -> int:
        if acc < self.boundary or (self.left_inclusive and acc == self.boundary):
            return self.left(acc)

        return self.right(acc)

    def rev(self, outputs: list[Interval]) -> list[Interval]:
        # breakpoint()
        res = []
        for out in outputs:
            pre_lo = self.left.rev_single(out.lo)
            pre_hi = self.left.rev_single(out.hi)
            if self.left.sign < 0:
                new_lo, new_hi = pre_hi + 1, pre_lo + 1
            else:
                new_lo, new_hi = pre_lo, pre_hi

            new_hi = min(new_hi, self.boundary + (1 if self.left_inclusive else 0))
            if new_lo < new_hi:
                res.append(Interval(new_lo, new_hi))

            pre_lo = self.right.rev_single(out.lo)
            pre_hi = self.right.rev_single(out.hi)
            if self.right.sign < 0:
                new_lo, new_hi = pre_hi + 1, pre_lo + 1
            else:
                new_lo, new_hi = pre_lo, pre_hi

            new_lo = max(new_lo, self.boundary + (1 if self.left_inclusive else 0))

            if new_lo < new_hi:
                res.append(Interval(new_lo, new_hi))

        return merge_intervals(res)


def parse_content(content: str) -> list[Op]:
    res = []
    for line in content.splitlines():
        match = ADD.match(line)
        sign = 1
        if match is None:
            match = DIFF.match(line)
            sign = -1

        if match is None:
            raise RuntimeError("No REGEX matched.")

        offset = int(match.group(1))
        op = Affine(sign, offset)

        if match.group(2) is None:
            if res and isinstance(res[-1], Affine):
                res[-1] = op.concat(res[-1])
            else:
                res.append(op)
            continue

        boundary = int(match.group(4))
        if match.group(3) == "<":
            left_inclusive = False
            left = op
            right = ID
        else:
            left_inclusive = True
            left = ID
            right = op

        res.append(Branch(boundary, left_inclusive, left, right))

    return res


def run_program(acc: int, ops: list[Op]) -> int:
    for op in ops:
        acc = op(acc)

    return acc


def run_program_reverse(acc: int, ops: list[Op]) -> int:
    outputs = [Interval(acc, acc + 1)]
    for op in reversed(ops):
        outputs = op.rev(outputs)

    return sum(len(interval) for interval in outputs)


@solution1(11)
def task1(content: str) -> str:
    ops = parse_content(content)
    return str(run_program(2026, ops))


@solution2(11)
def task2(content: str) -> str:
    ops = parse_content(content)
    return str(run_program_reverse(2026, ops))
