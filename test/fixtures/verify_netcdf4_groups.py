#!/usr/bin/env python3
"""Check a grouped NetCDF-4 file written by fortio with netCDF4-python."""
import sys

import netCDF4
import numpy as np

with netCDF4.Dataset(sys.argv[1], "r") as root:
    assert root.title == "grouped", root.title
    channel = root.groups["channel"]
    assert channel.dimensions["sample"].size == 4
    assert channel.source == "synthetic"
    assert np.isclose(channel.valid_from, -1.5)
    np.testing.assert_array_equal(channel.window, [0.25, 0.5])
    samples = channel.variables["samples"]
    assert samples.dimensions == ("sample",)
    assert samples.filters()["zlib"] and samples.filters()["shuffle"]
    np.testing.assert_array_equal(samples[:], [1.0, 2.0, 3.0, 4.0])
    nested = channel.groups["nested"]
    # The nested group uses the dimension of its parent.
    assert "sample" not in nested.dimensions
    covariance = nested.variables["covariance"]
    assert covariance.dimensions == ("sample", "sample")
    expected = np.arange(1, 17, dtype=float).reshape(4, 4)
    np.testing.assert_array_equal(covariance[:], expected)
    assert nested.units == "V"
