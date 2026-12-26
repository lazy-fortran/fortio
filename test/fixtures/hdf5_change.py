"""Makes the files that test_hdf5_change changes, and checks them afterwards."""
import sys

import h5py
import numpy as np

action, prefix = sys.argv[1:]
GRID = np.arange(600.0).reshape(20, 30)


def make(path, libver):
    with h5py.File(path, "w", libver=libver) as f:
        f["plain"] = np.arange(5)
        f.create_dataset("chunked", data=GRID, chunks=(7, 9), compression="gzip", shuffle=True)
        many = f.create_group("many")
        for n in range(60):
            many[f"entry{n:02d}"] = n
        f["dense"] = np.arange(3.0)
        for n in range(20):
            f["dense"].attrs[f"a{n:02d}"] = n
        f["dense"].attrs["text"] = "variable length"
        f["dense"].attrs["fixed"] = np.bytes_("fixed")
        f["compound"] = np.array([(1, 2.5), (3, 4.5)], dtype=[("n", ">i2"), ("x", "f4")])
        f["strings"] = np.array(["one", "", "three"], dtype=h5py.string_dtype())
        f["soft"] = h5py.SoftLink("/chunked")
        f["outside"] = h5py.ExternalLink("nowhere.h5", "/x")
        f["twice"] = f["many/entry05"]
        f["discard/a"] = 1
        f["discard/below/b"] = 2


def untouched(f):
    assert f["chunked"].compression == "gzip" or f.name != "/"
    np.testing.assert_array_equal(f["chunked"][...], GRID)
    for n in range(60):
        assert f[f"many/entry{n:02d}"][()] == n
    assert f["twice"][()] == 5
    np.testing.assert_array_equal(f["dense"][...], np.arange(3.0))
    for n in range(20):
        assert f["dense"].attrs[f"a{n:02d}"] == (-7 if n == 7 else n)
    assert f["dense"].attrs["text"] == "variable length"
    assert f["dense"].attrs["fixed"] == b"fixed"
    assert f["compound"].dtype == np.dtype([("n", ">i2"), ("x", "f4")])
    assert f["compound"][...].tolist() == [(1, 2.5), (3, 4.5)]
    assert f["strings"].asstr()[...].tolist() == ["one", "", "three"]


def changed(f):
    np.testing.assert_array_equal(f["many/new"][...], [1.5, 2.5])
    assert f["fresh/deep/value"][()] == 3
    assert f["chunked"].attrs["unit"] in ("m", b"m")
    np.testing.assert_array_equal(f["plain"][...], [9, 8, 7])
    assert list(f["discard"]) == ["again"] and f["discard/again"][0] == 4
    for n in range(1, 41):
        assert (f"run{n}" in f) == (n != 2)
        if n != 2:
            assert f[f"run{n}"][()] == n
    assert f["last"][()] == 40


for libver in ("earliest", "latest"):
    path = f"{prefix}-{libver}.h5"
    if action == "make":
        make(path, libver)
        continue
    with h5py.File(path, "r") as f:
        untouched(f)
        changed(f)
        assert f.attrs["note"] in ("root", b"root")
        assert f.get("soft", getlink=True).path == "/chunked"
        assert f.get("outside", getlink=True).filename == "nowhere.h5"
    with h5py.File(path, "r+") as f:  # the library changes the result in turn
        f["many/later"] = 1
        f["chunked"].attrs["later"] = 2
        del f["last"]
    with h5py.File(path, "r") as f:
        untouched(f)
        assert f["many/later"][()] == 1
    with h5py.File(f"{prefix}-{libver}-copy.h5", "r") as f:
        untouched(f["all"])
        changed(f["all"])
        assert "soft" not in f["all"]
