import argparse
import importlib.metadata
import inspect
import os
import platform
import sys
import tomllib
from collections.abc import Callable, Generator, Mapping
from contextlib import contextmanager, nullcontext
from functools import partial
from math import sqrt
from pathlib import Path
from time import get_clock_info, perf_counter_ns
from types import MappingProxyType
from typing import Literal, Protocol, TypedDict, cast


class Solver(Protocol):
    def __call__(
        self,
        content: str,
    ) -> str:
        ...


class DayAnswers(TypedDict, total=False):
    """One ``[dayNN]`` table of answers.toml."""

    task1: dict[str, str]
    task2: dict[str, str]
    # Example ID -> module globals to override while that example runs.
    patch: dict[str, dict[str, object]]


_solver_registry: dict[tuple[int, int], Solver] = {}
_raw_path = os.getenv("AOC_BASE_PATH")
_base_path = Path(_raw_path) if _raw_path else None

ANSWERS_FN = "answers.toml"

_TIME_W = 19  # Width of a cell in the output

RegistryDecorator = Callable[[Solver], Solver]


def solution(day: int, task: Literal[1, 2]) -> RegistryDecorator:
    def register(solver: Solver) -> Solver:
        _solver_registry[(day, task)] = solver
        if _base_path is None:
            _set_base_path(solver)
        return solver

    return register


def solution1(day: int) -> RegistryDecorator:
    """Register the first task of the day."""
    return solution(day, 1)


def solution2(day: int) -> RegistryDecorator:
    """Register the second task of the day."""
    return solution(day, 2)


def cli() -> None:
    parser = argparse.ArgumentParser()
    _ = parser.add_argument(
        "day",
        type=int,
        nargs="?",
        default=None,
        help="If specified, run the solution(s) for that day. Otherwise, run all days.",
    )
    _ = parser.add_argument(
        "task",
        type=int,
        nargs="?",
        default=None,
        choices=[1, 2],
        help="If specified, run solution for task 1 or 2. Otherwise, run both.",
    )
    _ = parser.add_argument(
        "--example",
        "-e",
        type=int,
        default=0,
        help="If positive, apply the solution to the example input with the associated ID.",
    )
    _ = parser.add_argument(
        "--time",
        "-t",
        action="store_true",
        help="Time the solution. Runs the solution multiple times until the total runtime reaches 1s. Produces mean and STD.",
    )
    _ = parser.add_argument(
        "--hide",
        "-H",
        action="store_true",
        help="Hide the result output. Ignored unless --time is passed.",
    )

    args = parser.parse_args()

    day = cast(int | None, args.day)
    task = cast(int | None, args.task)
    example = cast(int, args.example)
    time = cast(bool, args.time)
    hide = cast(bool, args.hide)

    if time:
        runner = partial(_time_solution, hide=hide)
        print(_sysinfo())
        print(_row("Day", "Task", "Mean ± STD", "" if hide else "Result"))
    else:
        runner = _run_solution
        print(_row("Day", "Task", None, "Result"))

    days = [day] if isinstance(day, int) else sorted({d for d, _ in _solver_registry})
    tasks = [task] if isinstance(task, int) else [1, 2]

    for day in days:
        try:
            content = load_content(day, example)
        except FileNotFoundError as e:
            print(_row(f"{day:02d}", "", "" if time else None, str(e)))
            continue

        overrides = load_patch(day, example)
        for task in tasks:
            solver = _solver_registry.get((day, task))
            with patched(solver, overrides) if solver and overrides else nullcontext():
                line = runner(solver, content, day, task)
            if solver and overrides:
                line += f"  (patched: {', '.join(overrides)})"
            print(line)


def load_answers() -> dict[str, DayAnswers]:
    if _base_path is None:
        raise FileNotFoundError("Base path not set.")

    fn = _base_path / "examples" / ANSWERS_FN
    return cast(dict[str, DayAnswers], tomllib.loads(fn.read_text()))


def load_patch(day: int, example: int) -> dict[str, object]:
    """Module-global overrides for an example, from ``[dayNN.patch.<example>]``.

    Returns ``{}`` for the real input (``example == 0``) or when nothing is set.
    """
    if example == 0:
        return {}
    try:
        answers = load_answers()
    except FileNotFoundError:
        return {}
    return answers.get(f"day{day:02d}", {}).get("patch", {}).get(str(example), {})


@contextmanager
def patched(solver: Solver, overrides: Mapping[str, object]) -> Generator[None]:
    """Temporarily replace globals of the module the solver is defined in.

    Only globals read at call time are affected; values derived at import time
    or bound as default arguments keep their original value.
    """
    module = sys.modules[solver.__module__]
    if missing := [name for name in overrides if not hasattr(module, name)]:
        raise AttributeError(f"{module.__name__} has no global {', '.join(missing)}")

    saved = {name: getattr(module, name) for name in overrides}
    try:
        for name, value in overrides.items():
            setattr(module, name, _like(value, saved[name]))
        yield
    finally:
        for name, value in saved.items():
            setattr(module, name, value)


def _like(value: object, template: object) -> object:
    """Shape a TOML value after the original: TOML has no tuples, only lists."""
    if isinstance(value, list) and isinstance(template, (list, tuple)):
        inner: object = template[0] if template else None
        items = [_like(v, inner) for v in value]
        return tuple(items) if isinstance(template, tuple) else items
    return value


def load_content(
    day: int,
    example: int,
) -> str:
    if _base_path is None:
        raise FileNotFoundError("Base path not set.")

    if example == 0:
        fn = _base_path / "inputs" / f"day{day:02d}.txt"
    else:
        fn = _base_path / "examples" / f"day{day:02d}_{example:02d}.txt"

    with open(fn) as f:
        return f.read()


def solvers() -> Mapping[tuple[int, int], Solver]:
    return MappingProxyType(_solver_registry)


def _set_base_path(solver: Solver) -> None:
    global _base_path

    path = Path(inspect.getfile(solver))

    for d in (path, *path.parents):
        if (d / "inputs").is_dir():
            _base_path = d
            return


def _run_solution(
    solver: Solver | None,
    content: str,
    day: int,
    task: int,
) -> str:
    result = solver(content) if solver else "No solver registered."
    return _row(f"{day:02d}", str(task), None, str(result))


def _time_solution(
    solver: Solver | None,
    content: str,
    day: int,
    task: int,
    hide: bool,
) -> str:
    if solver is None:
        return _row(f"{day:02d}", str(task), "", "No solver registered.")

    time_budget_ns = 10**9  # = 1 s

    total_time = 0
    total_time_square = 0
    counter = 0
    result = ""
    while total_time < time_budget_ns:
        t0 = perf_counter_ns()
        result = solver(content)
        delta = perf_counter_ns() - t0

        total_time += delta
        total_time_square += delta**2
        counter += 1

    mean = total_time / counter
    std = (
        sqrt((counter * total_time_square - total_time**2) / (counter * (counter - 1)))
        if counter > 1
        else None
    )

    duration = _format_duration(mean, std)
    return _row(f"{day:02d}", str(task), duration, "" if hide else result)


def _row(day: str, task: str, time: str | None, result: str) -> str:
    cols = [f"{day:>3}", f"{task:>4}"]
    if time is not None:
        cols.append(f"{time:>{_TIME_W}}")
    cols.append(result)
    return "  ".join(cols)


def _format_duration(mean_ns: float, std_ns: float | None = None) -> str:
    scale = 1
    unit = "ns"
    for scale, unit in ((10**9, "s"), (10**6, "ms"), (10**3, "µs"), (1, "ns")):
        if mean_ns >= scale:
            break
    mean = mean_ns / scale
    if std_ns is None:
        return f"{mean:7.2f}          {unit:<2}"
    return f"{mean:7.1f} ± {std_ns / scale:6.1f} {unit:<2}"


def _sysinfo() -> str:
    lines = {
        "Python": _python_info,
        "aoc_lib": lambda: importlib.metadata.version("aoc-lib"),
        "OS": lambda: f"{platform.system()} {platform.release()} {platform.machine()}",
        "CPU": _cpu_info,
        "Memory": _memory_info,
        "Power": _power_info,
        "Timer": _timer_info,
    }
    return "\n".join(
        f"{label:<8} {_best_effort(info)}" for label, info in lines.items()
    )


def _best_effort(info: Callable[[], str]) -> str:
    try:
        return info() or "unknown"
    except Exception:  # noqa: BLE001
        return "unknown"


def _python_info() -> str:
    gil = "GIL enabled" if sys._is_gil_enabled() else "GIL disabled"  # pyright: ignore[reportPrivateUsage]
    jit = getattr(sys, "_jit", None)  # 3.14+
    jit_state = "JIT on" if jit is not None and jit.is_enabled() else "JIT off"
    implementation = platform.python_implementation()
    return f"{platform.python_version()} ({implementation}, {gil}, {jit_state})"


def _cpu_info() -> str:
    model = platform.processor() or "unknown"
    try:
        with open("/proc/cpuinfo") as f:
            for line in f:
                if line.startswith("model name"):
                    model = line.split(":", 1)[1].strip()
                    break
    except OSError:
        pass
    return f"{model} · {os.cpu_count()} logical ({os.process_cpu_count()} usable)"


def _memory_info() -> str:
    total = os.sysconf("SC_PAGE_SIZE") * os.sysconf("SC_PHYS_PAGES")
    return f"{total / 2**30:.1f} GiB"


def _power_info() -> str:
    parts: list[str] = []
    try:
        governor = Path("/sys/devices/system/cpu/cpu0/cpufreq/scaling_governor")
        parts.append(f"governor: {governor.read_text().strip()}")
    except OSError:
        pass
    try:
        parts.append("load " + " / ".join(f"{x:.2f}" for x in os.getloadavg()))
    except OSError:
        pass
    return " · ".join(parts)


def _timer_info() -> str:
    clock = get_clock_info("perf_counter")
    return f"perf_counter ({clock.implementation}), resolution {clock.resolution * 1e9:g} ns"
