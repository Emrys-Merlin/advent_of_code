"""AoC 2026, day 10."""

from collections.abc import Iterator
from heapq import heappop, heappush

from aoc_lib.registry import solution1, solution2

Point = tuple[int, int]
State = tuple[Point, ...]
Grid = list[list[str]]


def split_grids(content: str) -> Iterator[str]:
    grid: list[str] = []
    for line in content.splitlines():
        if line.strip() == "":
            yield "\n".join(grid)
            grid = []
            continue

        grid.append(line)

    yield "\n".join(grid)


def parse_grid(content: str) -> tuple[Grid, State, State]:
    robots = []
    shelters = []
    grid = []
    for i, line in enumerate(content.split()):
        row = []
        for j, c in enumerate(line):
            match c:
                case "@":
                    robots.append((i, j))
                    c = "."
                case "S":
                    shelters.append((i, j))
                    c = "."
            row.append(c)

        grid.append(row)

    return grid, tuple(robots), tuple(shelters)


def get_neighbors(coord: Point, grid: Grid) -> Iterator[Point]:
    row, col = coord
    for drow, dcol in [(0, -1), (0, 1), (-1, 0), (1, 0)]:
        new_row, new_col = row + drow, col + dcol
        if grid[new_row][new_col] == "#":
            continue

        yield new_row, new_col


def get_neighbor_states(
    state: State,
    grid: Grid,
) -> Iterator[State]:
    for drow, dcol in [(0, -1), (0, 1), (-1, 0), (1, 0)]:
        new_state = [
            (row + drow, col + dcol)
            if grid[row + drow][col + dcol] == "."
            else (row, col)
            for row, col in state
        ]
        if all(x == y for x, y in zip(state, new_state)):
            continue

        yield tuple(new_state)


def bfs(
    grid: Grid,
    start: Point,
    end: State,
) -> int:
    frontier: list[tuple[int, Point]] = [(0, start)]
    visited = {start}

    while frontier:
        new_frontier: list[tuple[int, Point]] = []
        for dist, node in frontier:
            if node in end:
                return dist

            for neighbor in get_neighbors(node, grid):
                if neighbor in visited:
                    continue

                visited.add(neighbor)
                new_frontier.append((dist + 1, neighbor))

        frontier = new_frontier

    raise RuntimeError("Not reached.")


def shortest_combination(
    grid: Grid,
    start: State,
    end: State,
) -> int:
    # Due to the structure of the input, two robots can never
    # end up at the same structure
    # If that were possible, this solution would fail.
    return sum(bfs(grid, start_node, end) for start_node in start)


def a_star(
    grid: Grid,
    start: State,
    end: State,
) -> int:
    visited = {start}
    dist_map = compute_dist_map(grid, end)
    # (heuristic, dist, state)
    heap = [(dist_map[start[0]], 0, start)]

    while heap:
        _, dist, state = heappop(heap)

        # Exploit that start and end states are always in the same row
        # and hence always correctly ordered
        if state == end:
            return dist

        for new_state in get_neighbor_states(state, grid):
            if new_state in visited:
                continue

            visited.add(new_state)
            estimate = dist + 1 + max(dist_map[node] for node in new_state)
            heappush(heap, (estimate, dist + 1, new_state))

    raise RuntimeError("Not reached.")


def compute_dist_map(
    grid: Grid,
    end: State,
) -> dict[Point, int]:
    frontier: list[tuple[int, Point]] = [(0, node) for node in end]
    dist_map = {node: 0 for node in end}

    while frontier:
        new_frontier: list[tuple[int, Point]] = []
        for dist, node in frontier:
            for neighbor in get_neighbors(node, grid):
                if neighbor in dist_map:
                    continue

                dist_map[neighbor] = dist + 1
                new_frontier.append((dist + 1, neighbor))

        frontier = new_frontier

    return dist_map


@solution1(10)
def task1(content: str) -> str:
    result = 1
    for split_content in split_grids(content):
        grid, start, end = parse_grid(split_content)
        out = shortest_combination(grid, start, end)
        # print(out)
        result *= out
    return str(result)


@solution2(10)
def task2(content: str) -> str:
    result = 1
    for split_content in split_grids(content):
        grid, start, end = parse_grid(split_content)
        out = a_star(grid, start, end)
        result *= out

    return str(result)
