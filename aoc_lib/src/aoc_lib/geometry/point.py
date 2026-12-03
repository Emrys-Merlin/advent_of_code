from typing import NamedTuple, Self


class Point2D(NamedTuple):
    row: int
    col: int

    def __add__(self, other: Self) -> Self:
        return Point2D(self.row + other.row, self.col + other.col)

    def __sub__(self, other: Self) -> Self:
        return Point2D(self.row - other.row, self.col - other.col)

    def __abs__(self) -> int:
        return abs(self.row) + abs(self.col)

    def rotate(self, clockwise: bool = True) -> Self:
        return Point2D((-1) ** (clockwise + 1) * self.col, (-1) ** clockwise * self.row)
