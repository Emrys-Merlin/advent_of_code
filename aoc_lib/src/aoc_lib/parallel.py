import os
import sys
from collections.abc import Generator
from concurrent.futures import ThreadPoolExecutor
from contextlib import contextmanager
from functools import cache

N_JOBS = int(os.getenv("N_JOBS", "1"))


@cache
def get_n_jobs() -> int:
    if not sys._is_gil_enabled():
        if N_JOBS >= 0:
            n_jobs = max(N_JOBS, 1)
        else:
            n_jobs = max(1, (os.process_cpu_count() or 0) + 1 - N_JOBS)
    else:
        n_jobs = 1

    return n_jobs


@contextmanager
def get_thread_pool_executor() -> Generator[ThreadPoolExecutor]:
    n_jobs = get_n_jobs()

    with ThreadPoolExecutor(n_jobs) as executor:
        yield executor
