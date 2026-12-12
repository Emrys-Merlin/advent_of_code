"""AoC 2026, day 12."""

from collections.abc import Iterator
from dataclasses import dataclass
from functools import cache
from heapq import heappop, heappush
from typing import Literal

from aoc_lib.registry import solution1, solution2

Side = Literal["N", "E", "S", "W"]
Door = tuple[int, Side]
Coord = tuple[int, int]

ABSTRACT_SIDE_COORD_DICT: dict[Side, Coord] = {
    "N": (-1, 0),
    "E": (0, 1),
    "S": (1, 0),
    "W": (0, -1),
}

ABSTRACT_COORD_SIDE_DICT: dict[Coord, Side] = {
    v: k for k, v in ABSTRACT_SIDE_COORD_DICT.items()
}


def side_to_coord(
    side: Side,
    n_rows: int,
    n_cols: int,
) -> tuple[int, int]:
    i, j = ABSTRACT_SIDE_COORD_DICT[side]
    dh, dw = n_rows // 2, n_cols // 2
    return (dh * i + dh, dw * j + dw)


def coord_to_side_map(
    n_rows: int,
    n_cols: int,
) -> dict[Coord, Side]:
    dh, dw = n_rows // 2, n_cols // 2

    return {
        (dh * i + dh, dw * j + dw): side
        for (i, j), side in ABSTRACT_COORD_SIDE_DICT.items()
    }


@dataclass
class Tile:
    name: str
    recursive: list[list[str]]
    mundane: list[list[str]]

    _coord_to_side: dict[Coord, Side] | None = None

    @property
    def n_rows(self) -> int:
        return len(self.mundane)

    @property
    def n_cols(self) -> int:
        return len(self.mundane[0])

    @property
    def coord_to_side(self) -> dict[Coord, Side]:
        if self._coord_to_side is None:
            self._coord_to_side = coord_to_side_map(self.n_rows, self.n_cols)

        return self._coord_to_side

    def bfs(self, start: Side) -> list[tuple[Side, int]]:
        coord = side_to_coord(start, self.n_rows, self.n_cols)
        frontier = [(0, coord)]
        visited = {coord}

        res = []
        while frontier:
            new_frontier: list[tuple[int, Coord]] = []
            for dist, coord in frontier:
                if coord in self.coord_to_side and dist != 0:
                    res.append((self.coord_to_side[coord], dist))

                for neighbor in self.neighbors(coord):
                    if neighbor in visited:
                        continue

                    visited.add(neighbor)
                    new_frontier.append((dist + 1, neighbor))

            frontier = new_frontier

        return res

    def neighbors(self, coord: Coord) -> Iterator[Coord]:
        i, j = coord
        for di, dj in [(0, 1), (0, -1), (1, 0), (-1, 0)]:
            new_i = i + di
            if new_i < 0 or new_i >= self.n_rows:
                continue

            row = self.mundane[new_i]
            new_j = j + dj
            if new_j < 0 or new_j >= len(row) or row[new_j] == "#":
                continue

            yield (new_i, new_j)


def parse_input(content: str) -> dict[str, Tile]:
    res = {}

    while True:
        idx = content.rfind("Room")

        content, block = content[:idx].strip(), content[idx:].strip()

        tile = parse_block(block)
        res[tile.name] = tile

        if idx == 0:
            break

    return res


def parse_block(block: str) -> Tile:
    lines = block.splitlines()
    name = lines[0][6]

    recursive = []
    mundane = []
    mundane_toggle = False
    for line in lines[2:]:
        line = line.strip()
        if not line:
            mundane_toggle = True
            continue

        if mundane_toggle:
            mundane.append(list(line))
        else:
            recursive.append(list(line))

    return Tile(name, recursive, mundane)


@solution1(12)
def task1(content: str) -> str:
    tiles_map = parse_input(content)

    @cache
    def shortest_paths_through_tile(
        tile_name: str,
        depth: int,
        side: Side,
    ) -> list[tuple[Side, int]]:
        tile = tiles_map[tile_name]
        if depth == 0:
            return tile.bfs(side)

        start_i, start_j = side_to_coord(
            side,
            tile.n_rows,
            tile.n_cols,
        )

        heap = [(0, start_i, start_j, side)]
        visited = {(start_i, start_j, side)}
        res = []
        while heap:
            dist, i, j, local_side = heappop(heap)

            if tile.coord_to_side.get((i, j)) == local_side and dist != 0:
                res.append((local_side, dist))
                continue

            sub_tile = tile.recursive[i][j]
            for new_side, delta in shortest_paths_through_tile(
                sub_tile, depth - 1, local_side
            ):
                new_i, new_j = i, j

                match new_side:
                    case "N":
                        if new_i > 0:
                            new_i -= 1
                            new_side = "S"
                            delta += 1
                    case "E":
                        if new_j < tile.n_cols - 1:
                            new_j += 1
                            new_side = "W"
                            delta += 1
                    case "S":
                        if new_i < tile.n_rows - 1:
                            new_i += 1
                            new_side = "N"
                            delta += 1
                    case "W":
                        if new_j > 0:
                            new_j -= 1
                            new_side = "E"
                            delta += 1

                if (new_i, new_j, new_side) in visited:
                    continue
                visited.add((new_i, new_j, new_side))
                heappush(heap, (dist + delta, new_i, new_j, new_side))

        return res

    for side, dist in shortest_paths_through_tile("T", 9, "W"):
        if side == "E":
            return str(dist)

    return ":-("


@solution2(12)
def task2(content: str) -> str:
    return "Freeby :-)"
