#!/usr/bin/env python3
"""Write the file test_netcdf_c_api.c reads through nc_get_vara_* and the
attribute functions, with netCDF4-python."""
import sys

import netCDF4
import numpy as np

with netCDF4.Dataset(sys.argv[1], "w", format="NETCDF4") as root:
    channel = root.createGroup("signals").createGroup("ch1")
    channel.createDimension("event", 5)
    channel.createDimension("column", 3)
    channel.label = "wall events"
    channel.counts = np.array([7, -2], dtype="i4")
    facet = channel.createVariable("facet", "i4", ("event", "column"))
    facet[:] = np.arange(15, dtype="i4").reshape(5, 3) * 10
    time = channel.createVariable("time", "f8", ("event",))
    time[:] = [0.5, 1.5, 2.5, 3.5, 4.5]
