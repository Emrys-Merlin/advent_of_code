from typing import NamedTuple, Self


class Point2D(NamedTuple):
    row: int
    col: int

    def __add__(self, other: Self) -> Self:
        return Point2D(self.row + other.row, self.col + other.col)

    def __sub__(self, other: Self) -> Self:
        return Point2D(self.row - other.row, self.col - other.col)

    def __neg__(self) -> Self:
        return Point2D(-self.row, -self.col)

    def __abs__(self) -> int:
        return abs(self.row) + abs(self.col)

    def __floordiv__(self, other: int) -> Self:
        return Point2D(self.row // other, self.col // other)

    def __mul__(self, other: int) -> Self:
        return Point2D(self.row * other, self.col * other)

    def __rmul__(self, other: int) -> Self:
        return Point2D(self.row * other, self.col * other)

    def rotate_clockwise(self) -> Self:
        return Point2D(self.col, -self.row)

    def rotate_anticlockwise(self) -> Self:
        return Point2D(-self.col, self.row)
