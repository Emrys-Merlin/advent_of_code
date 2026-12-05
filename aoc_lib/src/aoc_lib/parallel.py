import os
import sys
from collections.abc import Generator
from concurrent.futures import ThreadPoolExecutor
from contextlib import contextmanager
from functools import cache

N_JOBS = int(os.getenv("N_JOBS", "1"))


@cache
def get_n_jobs() -> int:
    if sys._is_gil_enabled():
        if N_JOBS >= 0:
            n_jobs = max(N_JOBS, 1)
        else:
            n_jobs = os.process_cpu_count() + 1 - N_JOBS
    else:
        n_jobs = 1

    return n_jobs


@contextmanager
def get_thread_pool_executor() -> Generator[ThreadPoolExecutor]:
    n_jobs = get_n_jobs()

    with ThreadPoolExecutor(n_jobs) as executor:
        yield executor
