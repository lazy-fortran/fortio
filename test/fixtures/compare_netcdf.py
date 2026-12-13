#!/usr/bin/env python3
"""Fail unless two NetCDF-4 files hold the same groups, dimensions, variables,
values and attributes. Used to compare fortio_ncgen with netCDF-C's ncgen."""
import sys

import netCDF4
import numpy as np


def attributes(obj):
    return {name: obj.getncattr(name) for name in obj.ncattrs()}


def same_attributes(a, b, where):
    left, right = attributes(a), attributes(b)
    assert left.keys() == right.keys(), (where, left.keys(), right.keys())
    for name in left:
        x, y = np.asarray(left[name]), np.asarray(right[name])
        assert x.dtype == y.dtype, (where, name, x.dtype, y.dtype)
        np.testing.assert_array_equal(x, y, err_msg=f"{where}:{name}")


def compare(a, b, where):
    same_attributes(a, b, where)
    assert {n: len(d) for n, d in a.dimensions.items()} == \
        {n: len(d) for n, d in b.dimensions.items()}, where
    assert a.variables.keys() == b.variables.keys(), (where, a.variables.keys())
    for name, x in a.variables.items():
        y = b.variables[name]
        assert x.dimensions == y.dimensions, (where, name)
        assert x.dtype == y.dtype, (where, name, x.dtype, y.dtype)
        same_attributes(x, y, f"{where}/{name}")
        x.set_auto_mask(False)
        y.set_auto_mask(False)
        np.testing.assert_array_equal(x[...], y[...], err_msg=f"{where}/{name}")
    assert a.groups.keys() == b.groups.keys(), (where, a.groups.keys())
    for name in a.groups:
        compare(a.groups[name], b.groups[name], f"{where}/{name}")


with netCDF4.Dataset(sys.argv[1]) as a, netCDF4.Dataset(sys.argv[2]) as b:
    compare(a, b, "")
print("same content")
