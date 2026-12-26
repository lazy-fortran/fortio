"""Datasets of every number type, layout and chunk index, written with h5py.

Element i in file order has the value i mod 100, minus 50 for signed types. The file
`list` names the datasets with their shapes.
"""
import sys

import h5py
import numpy as np

TYPES = ["<f8", ">f8", "<f4", ">f4", "i1", "<i2", ">i2", "<i4", ">i4", "<i8", ">i8",
         "u1", "<u2", ">u2", "<u4", ">u4", "<u8", ">u8"]
SHAPE = (13, 7, 10)
LAYOUTS = {
    "contiguous": {},
    "plain": {"chunks": (4, 3, 5)},
    "rows": {"chunks": (4, 7, 10)},
    "one": {"chunks": SHAPE, "compression": "gzip"},
    "deflate": {"chunks": (4, 3, 5), "compression": "gzip"},
    "shuffle": {"chunks": (4, 3, 5), "compression": "gzip", "shuffle": True,
                "fletcher32": True},
    "checksum": {"chunks": (4, 3, 5), "fletcher32": True},
    "shuffle_only": {"chunks": (4, 7, 10), "shuffle": True},
    "unlimited": {"chunks": (2, 7, 10), "maxshape": (None, 7, 10), "shuffle": True,
                  "compression": "gzip"},
    "two_unlimited": {"chunks": (4, 3, 5), "maxshape": (None, None, 10)},
}


def numbers(shape, dtype):
    values = np.arange(np.prod(shape), dtype=np.int64).reshape(shape) % 100
    if np.dtype(dtype).kind != "u":
        values -= 50
    return values.astype(dtype)


directory = sys.argv[1]
with open(f"{directory}/list", "w") as listing:
    for version in ("earliest", "latest"):
        path = f"{directory}/{version}.h5"
        with h5py.File(path, "w", libver=version) as handle:
            def add(name, shape, dtype, **options):
                handle.create_dataset(name, data=numbers(shape, dtype), **options)
                signed = int(np.dtype(dtype).kind != "u")
                extent = " ".join(str(n) for n in shape)
                listing.write(f"'{path}' {name} {signed} {len(shape)} {extent}\n")

            for number, dtype in enumerate(TYPES):
                for layout, options in LAYOUTS.items():
                    add(f"{layout}_{number}", SHAPE, dtype, **options)
            # Indexes of more than one page or level.
            add("paged", (5000,), "<f8", chunks=(2,))
            add("paged_filtered", (5000,), "<f8", chunks=(2,), compression="gzip")
            add("long", (9000,), "<i4", chunks=(2,), maxshape=(None,))
            add("long_filtered", (9000,), "<i4", chunks=(2,), maxshape=(None,),
                compression="gzip")
            add("deep", (90, 70), "<f8", chunks=(2, 1), maxshape=(None, None))
            # Enough data for several threads.
            add("threaded", (700, 450), "<f8", chunks=(64, 64), compression="gzip",
                shuffle=True)
            # The largest values and a number that is rounded once.
            handle["large"] = np.array([2**64 - 1, 2**63, 2**63 + 1025, 2**53 + 1], "<u8")

# More data than fortio keeps in memory, and a second dataset to read in turn.
with h5py.File(f"{directory}/wide.h5", "w") as handle:
    for name, shape in (("wide", (400, 200, 150)), ("narrow", (400, 20, 30))):
        handle.create_dataset(name, data=numbers(shape, "<f8"), compression="gzip", compression_opts=1,
                              chunks=(16, min(50, shape[1]), shape[2]))
