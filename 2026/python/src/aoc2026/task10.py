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
    heap = [(dist_goal_heuristic(start, end), 0, start)]
    visited = {start}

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
            estimate = dist + 1 + dist_goal_heuristic(new_state, end)
            heappush(heap, (estimate, dist + 1, new_state))

    raise RuntimeError("Not reached.")


def robots_on_path(state: State, path_points: list[set[Point]]) -> int:
    return sum(point in path for point, path in zip(state, path_points, strict=True))


def dist_goal_heuristic(node: State, end: State) -> int:
    return max(
        abs(i - k) + abs(j - l) for (i, j), (k, l) in zip(node, end, strict=True)
    )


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
