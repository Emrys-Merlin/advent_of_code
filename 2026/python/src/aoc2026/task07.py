"""AoC 2026, day 7."""

import re
from collections import defaultdict
from collections.abc import Hashable, Mapping
from dataclasses import dataclass
from itertools import combinations
from typing import NamedTuple, Protocol

from aoc_lib.geometry.point import Point2D as Point
from aoc_lib.python.linear_algebra import solve
from aoc_lib.registry import solution1, solution2

Graph = Mapping[str, "Node"]
ABSOLUTE = re.compile(r"(\w+) is at ([+-]?\d+),([+-]?\d+)")
RELATIVE = re.compile(r"(\w+) is ([+-]?\d+),([+-]?\d+) from (\w+)")
BETWEEN = re.compile(r"(\w+) is between (\w+) and (\w+)")


@dataclass
class Node:
    absolute: Point | None = None
    delta: Point | None = None
    parent1: str | None = None
    parent2: str | None = None

    def __call__(self, graph: Graph) -> Point:
        if self.absolute is not None:
            return self.absolute

        if (self.delta is not None) and (self.parent1 is not None):
            offset = graph[self.parent1](graph)
            absolute = offset + self.delta
            self.absolute = absolute
            return absolute

        if (self.parent1 is not None) and (self.parent2 is not None):
            x = graph[self.parent1](graph)
            y = graph[self.parent2](graph)
            absolute = (x + y) // 2
            self.absolute = absolute
            return absolute

        raise RuntimeError("Not reached.")


def parse_graph(content: str) -> Graph:
    graph = {}
    for line in content.splitlines():
        line = line.strip()
        if (match := ABSOLUTE.match(line)) is not None:
            name = str(match.group(1))
            row = int(match.group(2))
            col = int(match.group(3))
            graph[name] = Node(absolute=Point(row, col))
        elif (match := RELATIVE.match(line)) is not None:
            name = str(match.group(1))
            row = int(match.group(2))
            col = int(match.group(3))
            parent = str(match.group(4))
            graph[name] = Node(delta=Point(row, col), parent1=parent)
        elif (match := BETWEEN.match(line)) is not None:
            name = str(match.group(1))
            parent1 = str(match.group(2))
            parent2 = str(match.group(3))
            graph[name] = Node(parent1=parent1, parent2=parent2)
        else:
            raise RuntimeError(f"Not reached: {line}")

    return graph


class Operator(Hashable, Protocol): ...


class Offset(NamedTuple):
    parent: str
    child: str
    delta: Point


class Between(NamedTuple):
    parent1: str
    parent2: str
    child: str


def get_connected_comp_graph(graph: Mapping[str, list[str]]) -> list[set[str]]:
    visited = set()
    components = []
    for node in graph:
        if node in visited:
            continue

        component = {node}
        frontier = [node]
        while frontier:
            next_frontier = []
            for node in frontier:
                for neighbor in graph.get(node, []):
                    if neighbor in component:
                        continue

                    component.add(neighbor)
                    next_frontier.append(neighbor)

            frontier = next_frontier

        visited.update(component)
        components.append(component)

    return components


def build_equivalent_points(content: str) -> dict[str, str]:
    triples = []
    for line in content.splitlines():
        line = line.strip()
        match = BETWEEN.match(line)
        if not match:
            continue

        name = str(match.group(1))
        parent1 = str(match.group(2))
        parent2 = str(match.group(3))
        triples.append((name, *sorted([parent1, parent2])))

    equi_graph = defaultdict(list)
    for t1, t2 in combinations(triples, 2):
        diff = [(name1, name2) for name1, name2 in zip(t1, t2) if name1 != name2]

        if len(diff) == 1:
            name1, name2 = diff[0]
            equi_graph[name1].append(name2)
            equi_graph[name2].append(name1)

    res = {}
    components = get_connected_comp_graph(equi_graph)
    for component in components:
        comp = list(component)
        for name in comp:
            res[name] = comp[0]

    return res


def parse_extended_graph(
    content: str,
) -> tuple[dict[str, Point | None], list[Operator], dict[str, str]]:
    equiv_point_map = build_equivalent_points(content)

    nodes = {}
    ops = []
    for line in content.splitlines():
        line = line.strip()
        if (match := ABSOLUTE.match(line)) is not None:
            name = str(match.group(1))
            row = int(match.group(2))
            col = int(match.group(3))
            name = equiv_point_map.get(name, name)
            nodes[name] = Point(row, col)
        elif (match := RELATIVE.match(line)) is not None:
            name = str(match.group(1))
            row = int(match.group(2))
            col = int(match.group(3))
            parent = str(match.group(4))
            name = equiv_point_map.get(name, name)
            parent = equiv_point_map.get(parent, parent)
            op = Offset(parent, name, Point(row, col))
            ops.append(op)
            nodes[name] = nodes.get(name)
            nodes[parent] = nodes.get(parent)
        elif (match := BETWEEN.match(line)) is not None:
            name = str(match.group(1))
            parent1 = str(match.group(2))
            parent2 = str(match.group(3))
            name = equiv_point_map.get(name, name)
            parent1 = equiv_point_map.get(parent1, parent1)
            parent2 = equiv_point_map.get(parent2, parent2)
            op = Between(parent1, parent2, name)
            ops.append(op)
            nodes[name] = nodes.get(name)
            nodes[parent1] = nodes.get(parent1)
            nodes[parent2] = nodes.get(parent2)
        else:
            raise RuntimeError(f"Not reached: {line}")

    return nodes, ops, equiv_point_map


def optimize(
    nodes: Mapping[str, Point | None], ops: list[Operator], target: str
) -> Point:
    node_map = {node: i for i, node in enumerate(nodes)}
    n = len(nodes)
    aa = []
    b = []

    for op in ops:
        rows = [[float(0)] * 2 * n, [float(0)] * 2 * n]
        if isinstance(op, Offset):
            child_idx = node_map[op.child]

            rows[0][2 * child_idx] = float(1)
            rows[1][2 * child_idx + 1] = float(1)
            parent_idx = node_map[op.parent]
            rows[0][2 * parent_idx] = float(-1)
            rows[1][2 * parent_idx + 1] = float(-1)
            local_b = [float(d) for d in op.delta]
        elif isinstance(op, Between):
            child_idx = node_map[op.child]
            rows[0][2 * child_idx] = float(-2)
            rows[1][2 * child_idx + 1] = float(-2)
            parent_idx = node_map[op.parent1]
            rows[0][2 * parent_idx] = float(1)
            rows[1][2 * parent_idx + 1] = float(1)
            parent_idx = node_map[op.parent2]
            rows[0][2 * parent_idx] = float(1)
            rows[1][2 * parent_idx + 1] = float(1)
            local_b = [float(0), float(0)]
        else:
            raise TypeError("Blubb.")

        aa.extend(rows)
        b.extend(local_b)

    for node, point in nodes.items():
        if point is None:
            continue

        rows = [[float(0)] * 2 * n, [float(0)] * 2 * n]

        idx = node_map[node]
        rows[0][2 * idx] = float(1)
        rows[1][2 * idx + 1] = float(1)
        local_b = [float(p) for p in point]
        aa.extend(rows)
        b.extend(local_b)

    res = solve(aa, b, with_basis=False)

    if not res.feasible:
        raise RuntimeError(":-(")

    target_idx = node_map[target]
    row = int(res.particular[2 * target_idx])
    col = int(res.particular[2 * target_idx + 1])

    return Point(row, col)


@solution1(7)
def task1(content: str) -> str:
    graph = parse_graph(content)
    coord = graph["SHOVEL"](graph)
    return ",".join(str(c) for c in coord)


@solution2(7)
def task2(content: str) -> str:
    nodes, ops, equiv_points = parse_extended_graph(content)
    start = equiv_points["X"]
    coord = optimize(nodes, ops, start)
    return ",".join(str(c) for c in coord)
