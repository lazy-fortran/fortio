#!/usr/bin/env python3
"""Table of the netcdf_operations times of fortio and of the system netCDF."""

import subprocess
import sys
import tempfile
from pathlib import Path


def times(executable: str) -> dict[str, float | None]:
    with tempfile.TemporaryDirectory(prefix="fortio-benchmark-") as directory:
        output = subprocess.check_output(
            [Path(executable).resolve(), Path(directory) / "x.nc"], text=True
        )
    rows = {}
    for line in output.splitlines():
        name, value = line.rsplit(" | ", 1)
        rows[name] = None if value == "unsupported" else float(value)
    return rows


fortio, native = times(sys.argv[1]), times(sys.argv[2])
print(f"{'':48}{'fortio':>10}{'netCDF-C':>10}  ratio")
for name, reference in native.items():
    own = fortio.get(name)
    if own is None:
        print(f"{name:48}{'-':>10}{1e3 * reference:8.2f}ms  unsupported")
        continue
    print(
        f"{name:48}{1e3 * own:8.2f}ms{1e3 * reference:8.2f}ms"
        f"{own / reference:7.2f}{' SLOWER' if own > reference else ''}"
    )
