"""AoC 2026, day 9."""

from dataclasses import dataclass

from aoc_lib.registry import solution1, solution2

PRINT_TIME = {
    ".": 0,
    "#": 0,
    "|": 2,
    "-": 3,
    "F": 5,
    "7": 7,
    "L": 11,
    "J": 13,
}
ROW_FACTOR = 1
COL_FACTOR = 1_000

DELTA_TRACE_MAP = {
    frozenset([(-1, 0), (1, 0)]): "|",
    frozenset([(0, -1), (0, 1)]): "-",
    frozenset([(0, 1), (1, 0)]): "F",
    frozenset([(0, -1), (1, 0)]): "7",
    frozenset([(-1, 0), (0, 1)]): "L",
    frozenset([(-1, 0), (0, -1)]): "J",
}
TRACE_DELTA_MAP = {trace: delta for delta, trace in DELTA_TRACE_MAP.items()}

Point = tuple[int, int]


def absolute_neighbors(
    node: Point,
    trace: str,
) -> list[Point]:
    return [
        (node[0] + d_row, node[1] + d_col) for d_row, d_col in TRACE_DELTA_MAP[trace]
    ]


@dataclass
class Node:
    coord: Point
    trace: str
    neighbors: list[Point]

    def update_trace(self) -> None:
        if len(self.neighbors) != 2:
            raise RuntimeError("Dont do that.")

        self.trace = DELTA_TRACE_MAP[
            frozenset(
                [(i - self.coord[0], j - self.coord[1]) for i, j in self.neighbors]
            )
        ]


class Grid:
    empty: list[Point]
    graph: dict[Point, Node]
    n_rows: int
    n_cols: int

    def __init__(self, content: str):
        empty = []
        lines = content.split()
        n_rows = len(lines)
        n_cols = len(lines[0])
        graph = {}

        for i, line in enumerate(lines):
            for j, c in enumerate(line):
                coord = (i, j)
                if c == ".":
                    empty.append(coord)
                    neighbors = []
                    for di, dj in [(-1, 0), (1, 0), (0, -1), (0, 1)]:
                        ni, nj = i + di, j + dj
                        if ni < 0 or ni >= n_rows or nj < 0 or nj >= n_cols:
                            continue
                        neighbors.append((ni, nj))
                elif c == "#":
                    neighbors = []
                else:
                    neighbors = absolute_neighbors(coord, c)
                node = Node(
                    coord,
                    c,
                    neighbors,
                )
                graph[coord] = node

        for node in graph.values():
            filtered_neighbors = [
                neighbor
                for neighbor in node.neighbors
                if node.coord in graph[neighbor].neighbors
            ]
            node.neighbors = filtered_neighbors

        self.empty = empty
        self.n_rows = n_rows
        self.n_cols = n_cols
        self.graph = graph

    def print_time(self) -> int:
        return sum(
            PRINT_TIME[node.trace] * (1 + i * ROW_FACTOR + j * COL_FACTOR)
            for (i, j), node in self.graph.items()
        )

    def wave_fill(self) -> None:
        while True:
            new_empty: list[Point] = []
            for coord in self.empty:
                node = self.graph[coord]
                opt_neighbors = []
                mand_neighbors = []
                for neighbor in node.neighbors:
                    if self.graph[neighbor].trace == ".":
                        opt_neighbors.append(neighbor)
                    else:
                        mand_neighbors.append(neighbor)

                if len(mand_neighbors) == 2:
                    node.neighbors = mand_neighbors
                    node.update_trace()
                    for opt_neighbor in opt_neighbors:
                        self.graph[opt_neighbor].neighbors.remove(coord)

                elif len(node.neighbors) == 2:
                    node.update_trace()
                else:
                    new_empty.append(coord)

            if len(new_empty) == len(self.empty):
                break

            self.empty = new_empty

    def __str__(self) -> str:
        return "\n".join(
            "".join(self.graph[(i, j)].trace for j in range(self.n_cols))
            for i in range(self.n_rows)
        )

    def follow_trace(self, coord: Point) -> Point | None:
        node = self.graph[coord]
        for next_coord in node.neighbors:
            if self.graph[next_coord].trace != ".":
                break
        else:
            return None

        next_node = self.graph[next_coord]
        while next_node.trace != ".":
            for candidate_coord in next_node.neighbors:
                if candidate_coord != node.coord:
                    break
            else:
                raise RuntimeError("Something went wrong")

            node = next_node
            next_node = self.graph[candidate_coord]

        return next_node.coord

    def exclude_smaller_loops(self) -> None:
        empty = set(self.empty)
        new_empty = set()

        while empty:
            coord = empty.pop()
            new_empty.add(coord)
            node = self.graph[coord]
            end_coord = self.follow_trace(coord)
            if end_coord is None:
                new_empty.add(coord)
                continue

            if end_coord in node.neighbors:
                node.neighbors.remove(end_coord)
                end_node = self.graph[end_coord]
                end_node.neighbors.remove(coord)
                empty.discard(end_coord)
                new_empty.add(end_coord)

        self.empty = list(new_empty)

    def wave_fill_with_loop_constraint(self) -> None:
        while self.empty:
            self.wave_fill()
            self.exclude_smaller_loops()


@solution1(9)
def task1(content: str) -> str:
    grid = Grid(content)
    grid.wave_fill()
    return str(grid.print_time())


@solution2(9)
def task2(content: str) -> str:
    grid = Grid(content)
    grid.wave_fill_with_loop_constraint()
    return str(grid.print_time())
