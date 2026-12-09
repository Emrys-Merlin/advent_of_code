"""AoC 2026, day 9."""

from itertools import combinations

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


class Grid:
    grid: list[list[str]]
    empty: list[tuple[int, int]]
    n_rows: int
    n_cols: int

    def __init__(self, content: str):
        empty = []
        grid = []
        lines = content.split()
        n_rows = len(lines)
        n_cols = len(lines[0])

        for i, line in enumerate(lines):
            row = []
            for j, c in enumerate(line):
                row.append(c)
                if c == ".":
                    empty.append((i, j))

            grid.append(row)

        self.grid = grid
        self.empty = empty
        self.n_rows = n_rows
        self.n_cols = n_cols

    def print_time(self) -> int:
        return sum(
            PRINT_TIME[c] * (1 + i * ROW_FACTOR + j * COL_FACTOR)
            for i, row in enumerate(self.grid, 0)
            for j, c in enumerate(row, 0)
        )

    def print_time_grid(self) -> list[list[int]]:
        return [
            [
                PRINT_TIME[c] * (1 + i * ROW_FACTOR + j * COL_FACTOR)
                for j, c in enumerate(row)
            ]
            for i, row in enumerate(self.grid)
        ]

    def neighbors(self, coord: tuple[int, int]) -> list[tuple[int, int]]:
        i, j = coord
        trace = self.grid[i][j]

        match trace:
            case ".":
                neighbors = []
                for di, dj in [(-1, 0), (1, 0), (0, -1), (0, 1)]:
                    new_i = i + di
                    new_j = j + dj
                    if (
                        new_i < 0
                        or new_i >= self.n_rows
                        or new_j < 0
                        or new_j >= self.n_cols
                    ):
                        continue
                    neighbors.append((new_i, new_j))
            case "#":
                neighbors = []
            case "F":
                neighbors = [(i + 1, j), (i, j + 1)]
            case "L":
                neighbors = [(i - 1, j), (i, j + 1)]
            case "|":
                neighbors = [(i - 1, j), (i + 1, j)]
            case "-":
                neighbors = [(i, j - 1), (i, j + 1)]
            case "7":
                neighbors = [(i, j - 1), (i + 1, j)]
            case "J":
                neighbors = [(i - 1, j), (i, j - 1)]

        return neighbors

    def wave_fill(self) -> None:
        while True:
            new_empty: list[tuple[int, int]] = []
            for coord in self.empty:
                valid_neighbors = []
                for neighbors in self.neighbors(coord):
                    if coord in self.neighbors(neighbors):
                        valid_neighbors.append(neighbors)

                if len(valid_neighbors) == 2:
                    row, col = coord
                    trace = DELTA_TRACE_MAP[
                        frozenset((i - row, j - col) for i, j in valid_neighbors)
                    ]
                    self.grid[row][col] = trace
                    continue

                if len(valid_neighbors) > 2:
                    valid_neighbors = [
                        (i, j) for i, j in valid_neighbors if self.grid[i][j] != "."
                    ]

                    if len(valid_neighbors) == 2:
                        row, col = coord
                        trace = DELTA_TRACE_MAP[
                            frozenset((i - row, j - col) for i, j in valid_neighbors)
                        ]
                        self.grid[row][col] = trace
                        continue

                new_empty.append(coord)

            if len(new_empty) == len(self.empty):
                break

            self.empty = new_empty

    def __str__(self) -> str:
        return "\n".join("".join(row) for row in self.grid)

    def to_graph(self) -> dict[tuple[int, int], list[tuple[tuple[int, int], int]]]:
        graph = {}
        for coord in self.empty:
            neighbor_list = []
            for neighbor in self.neighbors(coord):
                previous = coord
                dist = 1
                while self.grid[neighbor[0]][neighbor[1]] != ".":
                    neighbor, previous = (
                        [n for n in self.neighbors(neighbor) if n != previous].pop(),
                        neighbor,
                    )

                    dist += 1

                neighbor_list.append((neighbor, dist))

            graph[coord] = neighbor_list

        return graph

    def bellman_held_karp(self) -> None:
        graph = self.to_graph()
        nodes = list(graph.keys())
        start, rest = nodes[0], nodes[1:]
        dist_bound = self.n_rows * self.n_cols + 1
        distance_map = {
            (frozenset([neighbor]), neighbor): (dist, start)
            for (neighbor, dist) in graph[start]
        }

        for s in range(2, len(nodes) - 1):
            breakpoint()
            for ordered_subset in combinations(rest, r=s):
                subset = frozenset(ordered_subset)
                for k in subset:
                    min_dist: int = dist_bound
                    previous: tuple[int, int] = k
                    for m, dist in graph[k]:
                        if m not in subset:
                            continue

                        key = (subset.difference([k]), m)
                        if key not in distance_map:
                            continue

                        candidate_dist, _ = distance_map[key]

                        if candidate_dist < min_dist:
                            min_dist = candidate_dist + dist
                            previous = m

                    distance_map[(subset, k)] = (min_dist, previous)

        subset = frozenset(rest)
        previous: tuple[int, int] = start
        min_dist: int = dist_bound
        for k, dist in graph[start]:
            key = (subset, k)
            if key not in distance_map:
                continue

            candidate_distance, _ = distance_map[key]
            if candidate_distance < min_dist:
                min_dist = candidate_distance + dist
                previous = k

        path = []
        while previous != start:
            path.append(previous)
            _, previous = distance_map[(subset, previous)]

        for left, mid, right in zip(
            path, path[1:] + path[:1], path[2:] + path[:2], strict=True
        ):
            row, col = mid
            delta = frozenset([(i - row, j - col) for i, j in [left, right]])
            self.grid[row][col] = DELTA_TRACE_MAP[delta]


@solution1(9)
def task1(content: str) -> str:
    grid = Grid(content)
    grid.wave_fill()
    return str(grid.print_time())


@solution2(9)
def task2(content: str) -> str:
    grid = Grid(content)
    grid.wave_fill()
    grid.bellman_held_karp()
    print(grid)
    # print(grid.print_time_grid())
    return str(grid.print_time())
