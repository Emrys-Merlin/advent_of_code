"""AoC 2026, day 2."""

from itertools import combinations

from aoc_lib.registry import solution1, solution2

WAYPOINTS = "roygbv"
ORDER = {color: i for i, color in enumerate(WAYPOINTS)}
ASCENDING_BIGRAMS = [start + end for start, end in combinations(WAYPOINTS, 2)]
FURTHEST_DISTANCE = "rvbgyo"


# The distance of a bigram (already transformed to indexes) is
# d(a, b) = b - a + #WAYPOINTS * indicator[b <= a]
# As we sum over all bigrams the telescope sum cancels out the first part (b - a)
# and we are left with the index of the last element in the string.
# In addition, we need to sum up all the non-ascending bigrams. We do this by
# counting all ascending bigrams and subtracting from all bigrams.
# This is not my original solution, but one that came up after discussions.
def next_color_total_distance(content: str) -> int:
    inp = "r" + content
    ascending_count = sum(map(inp.count, ASCENDING_BIGRAMS))
    return ORDER[inp[-1]] + len(ORDER) * (len(content) - ascending_count)


@solution1(2)
def task1(content: str) -> str:
    return str(next_color_total_distance(content.strip()))


@solution2(2)
def task2(content: str) -> str:
    content = content.strip()
    n_steps = len(content)
    existing_colors = "".join(color for color in FURTHEST_DISTANCE if color in content)
    return str(
        next_color_total_distance(existing_colors)
        + (n_steps - len(existing_colors)) * len(ORDER)
    )
