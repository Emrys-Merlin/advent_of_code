"""AoC 2026, day 6."""

from collections import defaultdict
from collections.abc import Mapping, Sequence

from aoc_lib.registry import solution1, solution2

Graph = Mapping[str, list[str]]
NEW_COORDS = [
    (47, 30),
    (29, 59),
    (56, 35),
]
NODES = ["1", "2", "3", "2026"]


def parse_graph(content: str) -> Graph:
    graph: Graph = defaultdict(list)

    for line in content.split():
        parent, children = line.split("-")

        for child in children.split(","):
            graph[parent].append(child)
            graph[child].append(parent)

    return graph


def find_corner(graph: Graph) -> str:
    for vertex, neighbors in graph.items():
        if len(neighbors) == 2:
            return vertex

    raise RuntimeError("Never reached.")


def build_first_row(graph: Graph) -> list[str]:
    current = find_corner(graph)
    row = [current]

    while True:
        neighbors = graph[current]
        next_node = min(neighbors, key=lambda nbr: len(graph[nbr]))
        neighbors.remove(next_node)
        graph[next_node].remove(current)
        row.append(next_node)
        current = next_node
        if len(graph[current]) == 1:
            break

    return row


def build_grid(graph: Graph) -> list[list[str]]:
    previous_row = build_first_row(graph)
    grid = [previous_row]
    n = len(previous_row)

    for _ in range(1, n):
        row = []
        previous = None
        for above in previous_row:
            below = graph[above].pop()
            row.append(below)  # Should containt a single neighbor
            graph[below].remove(above)
            if previous:
                graph[previous].remove(below)
                graph[below].remove(previous)

            previous = below

        grid.append(row)
        previous_row = row

    return grid


def find_coords(
    nodes: Sequence[str], grid: Sequence[Sequence[str]]
) -> list[tuple[int, int]]:
    coords = [(-1, -1)] * len(nodes)
    for r, row in enumerate(grid):
        for c, current in enumerate(row):
            try:
                i = nodes.index(current)
            except ValueError:
                continue

            coords[i] = (r, c)

    return coords


def rotate(coords: list[tuple[int, int]]) -> list[tuple[int, int]]:
    return [(col, -row) for row, col in coords]


def flip(coords: list[tuple[int, int]]) -> list[tuple[int, int]]:
    return [(row, -col) for row, col in coords]


def match(
    old_coords: list[tuple[int, int]], new_coords: list[tuple[int, int]]
) -> tuple[int, int] | None:
    old_start = old_coords[0]
    new_start = new_coords[0]
    delta_row = new_start[0] - old_start[0]
    delta_col = new_start[1] - old_start[1]

    for old_coord, new_coord in zip(old_coords[1:], new_coords[1:]):
        if (
            old_coord[0] + delta_row != new_coord[0]
            or old_coord[1] + delta_col != new_coord[1]
        ):
            return None

    return (delta_row, delta_col)


def transform(
    old_coords: list[tuple[int, int]],
    new_coords: list[tuple[int, int]],
    grid_size: int,
) -> tuple[int, int]:
    n = grid_size // 2
    old_coords = [(row - n, col - n) for row, col in old_coords]
    flipped_coords = flip(old_coords)

    for _ in range(4):
        if delta := match(old_coords, new_coords):
            return (old_coords[-1][0] + delta[0], old_coords[-1][1] + delta[1])

        if delta := match(flipped_coords, new_coords):
            return (flipped_coords[-1][0] + delta[0], flipped_coords[-1][1] + delta[1])

        old_coords = rotate(old_coords)
        flipped_coords = rotate(flipped_coords)

    raise RuntimeError("Not reached.")


@solution1(6)
def task1(content: str) -> str:
    graph = parse_graph(content)
    grid = build_grid(graph)

    mid = len(grid) // 2
    return grid[mid][mid]


@solution2(6)
def task2(content: str) -> str:
    graph = parse_graph(content)
    grid = build_grid(graph)

    old_coords = find_coords(NODES, grid)
    result = transform(old_coords, NEW_COORDS, len(grid))

    return ",".join(str(x) for x in result)
