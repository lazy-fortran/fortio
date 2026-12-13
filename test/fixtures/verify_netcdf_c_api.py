#!/usr/bin/env python3
"""Check the file test_netcdf_c_api.c writes through fortio, with netCDF4-python."""
import sys

import netCDF4
import numpy as np

with netCDF4.Dataset(sys.argv[1], "r") as root:
    assert root.title == "C api"
    channel = root.groups["channel"]
    np.testing.assert_array_equal(channel.variables["samples"][:], [1, 2, 3, 4])
    assert channel.variables["samples"].filters()["zlib"]
    assert channel.valid_from == -1.5
    np.testing.assert_array_equal(channel.window, [0.25, 0.5])
    assert channel.variables["label"][:].tobytes() == b"abc"
    nested = channel.groups["nested"]
    covariance = nested.variables["covariance"]
    assert covariance.dimensions == ("sample", "sample")
    expected = np.array([[10.0 * i + j for j in range(4)] for i in range(4)])
    np.testing.assert_array_equal(covariance[:], expected)
    assert nested.units == "V"
