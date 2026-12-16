#!/usr/bin/env python3
"""Check a grouped NetCDF-4 file written by fortio with netCDF4-python."""
import shutil
import sys
import tempfile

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

# netCDF-C opens a file for writing only if its groups track link creation
# order. Edit a copy so fortio still reads back the file it wrote.
with tempfile.TemporaryDirectory() as tmp:
    copy = shutil.copy(sys.argv[1], tmp)
    with netCDF4.Dataset(copy, "r+") as root:
        root.edited = "yes"
        root.groups["channel"].variables["samples"][0] = 5.0
    with netCDF4.Dataset(copy, "r") as root:
        assert root.edited == "yes"
        assert root.groups["channel"].variables["samples"][0] == 5.0
