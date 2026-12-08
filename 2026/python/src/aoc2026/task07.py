"""AoC 2026, day 7."""

import re
from collections import defaultdict
from collections.abc import Hashable, Mapping
from dataclasses import dataclass
from itertools import combinations
from typing import NamedTuple, Protocol

from aoc_lib.geometry.point import Point2D as Point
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


class Operator(Hashable, Protocol):
    def __call__(
        self, input_nodes: list[str], graph: Mapping[str, ExtendedNode]
    ) -> None: ...

    def get_inputs(self, output_node: str) -> list[str]: ...


class Offset(NamedTuple):
    parent: str
    child: str
    delta: Point

    def __call__(
        self, input_nodes: list[str], graph: Mapping[str, ExtendedNode]
    ) -> None:
        input_node = input_nodes[0]
        match input_node:
            case self.child:
                output_node = self.parent
                sign = -1
            case self.parent:
                output_node = self.child
                sign = 1
            case _:
                raise RuntimeError("Not reached")

        position = graph[input_node].position
        if position is None:
            raise RuntimeError("Not reached.")

        graph[output_node].position = position + sign * self.delta

    def get_inputs(self, output_node: str) -> list[str]:
        if output_node == self.child:
            return [self.parent]
        elif output_node == self.parent:
            return [self.child]
        else:
            raise RuntimeError("Not reached.")


class Between(NamedTuple):
    parent1: str
    parent2: str
    child: str

    def __call__(
        self, input_nodes: list[str], graph: Mapping[str, ExtendedNode]
    ) -> None:
        node = {self.parent1, self.parent2, self.child}.difference(input_nodes).pop()
        match node:
            case self.child:
                pos1 = graph[self.parent1].position
                pos2 = graph[self.parent2].position
                if pos1 is None or pos2 is None:
                    raise RuntimeError("Not reached.")
                graph[self.child].position = (pos1 + pos2) // 2
            case self.parent1:
                pos1 = graph[self.child].position
                pos2 = graph[self.parent2].position
                if pos1 is None or pos2 is None:
                    raise RuntimeError("Not reached.")
                graph[self.parent1].position = 2 * pos1 - pos2
            case self.parent1:
                pos1 = graph[self.child].position
                pos2 = graph[self.parent1].position
                if pos1 is None or pos2 is None:
                    raise RuntimeError("Not reached.")
                graph[self.parent2].position = 2 * pos1 - pos2

    def get_inputs(self, output_node: str) -> list[str]:
        match output_node:
            case self.child:
                return [self.parent1, self.parent2]
            case self.parent1:
                return [self.child, self.parent2]
            case self.parent2:
                return [self.child, self.parent1]
            case _:
                raise RuntimeError("Not reached.")


@dataclass
class ExtendedNode:
    position: Point | None
    ops: list[Operator]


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


def dfs(graph: Mapping[str, ExtendedNode], start: str) -> Point:
    stack: list[tuple[Operator | None, list[str]]] = [(None, [start])]
    visited_nodes = {start}
    visited_ops = set()

    while stack:
        op, node_names = stack[-1]
        no_positions = [name for name in node_names if graph[name].position is None]
        not_visited = [name for name in no_positions if name not in visited_nodes]

        # Pop the entry if either all op-input nodes have a position
        # or any of the ones that don't have one have already been visited
        if len(no_positions) == 0 or len(not_visited) > 0:
            stack.pop()
            # If all positions are available, perform computation
            if len(no_positions) == 0 and op is not None:
                op(node_names, graph)
            continue

        # Otherwise, try to compute missing positions
        for name in not_visited:
            visited_nodes.add(name)

            for next_op in graph[name].ops:
                if next_op in visited_ops:
                    continue

                visited_ops.add(next_op)
                input_nodes = next_op.get_inputs(name)
                stack.append((next_op, input_nodes))

    position = graph[start].position
    if position is None:
        raise RuntimeError("Should not be reached.")

    return position


def parse_extended_graph(
    content: str,
) -> tuple[dict[str, ExtendedNode], dict[str, str]]:
    equiv_point_map = build_equivalent_points(content)

    graph = defaultdict(lambda: ExtendedNode(None, []))
    for line in content.splitlines():
        line = line.strip()
        if (match := ABSOLUTE.match(line)) is not None:
            name = str(match.group(1))
            row = int(match.group(2))
            col = int(match.group(3))
            name = equiv_point_map.get(name, name)
            graph[name].position = Point(row, col)
        elif (match := RELATIVE.match(line)) is not None:
            name = str(match.group(1))
            row = int(match.group(2))
            col = int(match.group(3))
            parent = str(match.group(4))
            name = equiv_point_map.get(name, name)
            parent = equiv_point_map.get(parent, parent)
            op = Offset(parent, name, Point(row, col))
            graph[name].ops.append(op)
            graph[parent].ops.append(op)
        elif (match := BETWEEN.match(line)) is not None:
            name = str(match.group(1))
            parent1 = str(match.group(2))
            parent2 = str(match.group(3))
            name = equiv_point_map.get(name, name)
            parent1 = equiv_point_map.get(parent1, parent1)
            parent2 = equiv_point_map.get(parent2, parent2)
            op = Between(parent1, parent2, name)
            graph[name].ops.append(op)
            graph[parent1].ops.append(op)
            graph[parent2].ops.append(op)

        else:
            raise RuntimeError(f"Not reached: {line}")

    return graph, equiv_point_map


def wave_fill(graph: Mapping[str, ExtendedNode]):
    all_ops = set()
    for node in graph.values():
        all_ops.update(node.ops)

    ops = list(all_ops)

    reduced = True
    while reduced:
        print(len(ops))
        remaining_ops = []

        for op in ops:
            if isinstance(op, Offset):
                if graph[op.child].position is not None:
                    op([op.child], graph)
                    continue
                if graph[op.parent].position is not None:
                    op([op.parent], graph)
                    continue
            elif isinstance(op, Between):
                input_nodes = [
                    node
                    for node in [op.parent1, op.parent2, op.child]
                    if graph[node].position is not None
                ]
                if len(input_nodes) == 2:
                    op(input_nodes, graph)
                    continue

            remaining_ops.append(op)

        reduced = len(remaining_ops) < len(ops)
        ops = remaining_ops

    # breakpoint()


@solution1(7)
def task1(content: str) -> str:
    graph = parse_graph(content)
    coord = graph["SHOVEL"](graph)
    return ",".join(str(c) for c in coord)


@solution2(7)
def task2(content: str) -> str:
    graph, equiv_points = parse_extended_graph(content)
    start = equiv_points["X"]
    wave_fill(graph)
    coord = graph[start].position
    if coord is None:
        raise RuntimeError(":-(")

    return ",".join(str(c) for c in coord)
