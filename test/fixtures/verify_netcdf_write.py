"""Reads with netCDF-C what test_netcdf_write wrote."""
import subprocess
import sys

import netCDF4
import numpy as np

NX, NY, NZ = 61, 50, 40
k, j, i = np.meshgrid(np.arange(1, NZ + 1), np.arange(1, NY + 1), np.arange(1, NX + 1), indexing="ij")
counts = i + 100 * j + 10000 * k
field = counts + 0.5
box = np.s_[4:12, 4:12, 4:12]
FILL_INT = netCDF4.default_fillvals["i4"]
FILL_DOUBLE = netCDF4.default_fillvals["f8"]


def partly(fill):
    values = np.full(counts.shape, fill)
    values[box] = counts[box]
    return values


def same(data, name, expected):
    np.testing.assert_array_equal(data[name][...], expected, err_msg=name)


with netCDF4.Dataset(sys.argv[1]) as data:
    data.set_auto_mask(False)
    for name in ("planes", "plain", "whole", "shuffled", "default"):
        same(data, name, field)
    same(data, "blocks", counts)
    same(data, "partial", partly(-7))
    same(data, "untouched", np.full(NX, FILL_INT))
    same(data, "bytes", counts[0] % 100)
    point = np.full((NY, NX), FILL_DOUBLE)
    point[3, 2] = 2.5
    same(data, "point", point)
    assert data["planes"].chunking() == [7, 50, 16]
    assert data["blocks"].chunking() == [9, 11, 20]
    assert data["plain"].chunking() == [30, 30, 30]
    assert data["whole"].chunking() == [NZ, NY, NX]
    assert data["point"].chunking() == "contiguous"
    for name, deflate, shuffle, level in (("planes", True, True, 4), ("plain", False, False, 0),
                                          ("shuffled", False, True, 0), ("default", True, True, 1)):
        filters = data[name].filters()
        assert (filters["zlib"], filters["shuffle"], filters["complevel"]) == (deflate, shuffle, level), name
subprocess.run(["h5dump", "-H", sys.argv[1]], check=True, stdout=subprocess.DEVNULL)

with netCDF4.Dataset(sys.argv[2]) as data:
    data.set_auto_mask(False)
    assert data.data_model == "NETCDF3_CLASSIC"
    same(data, "bytes", counts[0] % 100)
    same(data, "planes", field)
    same(data, "hole", partly(FILL_INT))
    assert data["text"][...].tobytes() == b"short" + bytes(NX - 5)
    same(data, "added", [7, 8, 9])
    same(data, "late", -1.25)
    assert data["planes"].comment.rstrip() == ("long " * 200).rstrip()
