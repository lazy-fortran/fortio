#!/usr/bin/env python3
"""Write a grouped NetCDF-4 file with netCDF4-python for fortio to read."""
import sys

import netCDF4
import numpy as np

with netCDF4.Dataset(sys.argv[1], "w", format="NETCDF4") as root:
    root.title = "from netCDF-C"
    outer = root.createGroup("outer")
    outer.createDimension("n", 3)
    outer.label = "outer group"
    values = outer.createVariable("values", "f8", ("n",), zlib=True)
    values[:] = [10.0, 20.0, 30.0]
    inner = outer.createGroup("inner")
    matrix = inner.createVariable("matrix", "f8", ("n", "n"))
    matrix[:] = np.arange(9, dtype=float).reshape(3, 3)
