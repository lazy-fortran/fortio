"""Independent h5py inputs for both legacy and modern filtered headers."""
import sys

import h5py
import numpy as np


def flip_payload_byte(path, dataset_name):
    """Corrupt one payload byte of the only chunk, leaving its checksum stale."""
    with h5py.File(path, "r") as handle:
        info = handle[dataset_name].id.get_chunk_info(0)
        offset = info.byte_offset
    with open(path, "r+b") as raw:
        raw.seek(offset + 8)
        byte = raw.read(1)
        raw.seek(offset + 8)
        raw.write(bytes([byte[0] ^ 0x01]))


for version in ("earliest", "latest"):
    for shuffle in (False, True):
        path = f"{sys.argv[1]}-{version}-{int(shuffle)}.h5"
        values = np.arange(1, 9, dtype=np.float64)
        with h5py.File(path, "w", libver=version) as handle:
            if version == "earliest":
                handle.create_dataset(
                    "unfiltered_integer", data=np.array([3, -17, 42], dtype=np.int32),
                    chunks=(3,),
                )
                handle.create_dataset("unfiltered_vector", data=values, chunks=(8,))
                handle.create_dataset(
                    "unfiltered_matrix",
                    data=np.arange(1, 513, dtype=np.float64).reshape(16, 32),
                    chunks=(16, 32),
                )
            handle.create_dataset(
                "integer", data=np.array([3, -17, 42], dtype=np.int32),
                chunks=(3,), compression="gzip", shuffle=shuffle,
            )
            handle.create_dataset(
                "matrix", data=np.arange(1, 513, dtype=np.float64).reshape(16, 32),
                chunks=(16, 32), compression="gzip", shuffle=shuffle,
            )
            handle.create_dataset(
                "multichunk", data=np.arange(64, dtype=np.int32),
                chunks=(8,), compression="gzip",
            )
            if version == "earliest":
                # Partial edge chunks, more chunks than one index node holds, big-
                # endian and unfiltered data, and a chunk with a skipped filter.
                cube = np.arange(7 * 5 * 9, dtype=np.float64).reshape(7, 5, 9)
                handle.create_dataset(
                    "chunked_cube", data=cube, chunks=(3, 2, 4),
                    compression="gzip", shuffle=shuffle,
                )
                handle.create_dataset("chunked_plain", data=cube, chunks=(3, 2, 4))
                handle.create_dataset(
                    "chunked_big_endian", data=cube.astype(">f8"), chunks=(3, 2, 4),
                    compression="gzip", shuffle=shuffle,
                )
                handle.create_dataset(
                    "many_chunks", data=np.arange(1000, dtype=np.int64) - 500,
                    chunks=(3,), compression="gzip", shuffle=shuffle,
                )
                handle.create_dataset(
                    "complex_chunks", data=np.arange(10) * (1.0 - 2.0j), chunks=(4,),
                    compression="gzip", shuffle=shuffle,
                )
                handle.create_dataset(
                    "larger_chunk", data=values, chunks=(16,), maxshape=(None,),
                    compression="gzip", shuffle=shuffle,
                )
                handle.create_dataset(
                    "skipped_chunk", data=np.arange(6, dtype=np.float64), chunks=(3,),
                    compression="gzip",
                )
                handle["skipped_chunk"].id.write_direct_chunk(
                    (3,), np.array([3.0, 4.0, 5.0]).tobytes(), filter_mask=0x1,
                )
                sparse = handle.create_dataset(
                    "sparse_chunks", shape=(9,), chunks=(3,), dtype=np.float64,
                    fillvalue=7.0,
                )
                sparse[:3] = 1.0
                handle.create_dataset(
                    "no_chunks", shape=(9,), chunks=(3,), dtype=np.float64,
                    fillvalue=7.0,
                )
            for name, text in (("text_short", "a"), ("text_empty", ""),
                               ("text_long", "desc.profiles.PowerSeriesProfile" * 40)):
                handle.create_dataset(name, data=text, dtype=h5py.string_dtype())
            handle.create_dataset("text_fixed", data=np.bytes_("fixed"))
            handle.create_dataset(
                "fletcher", data=values, chunks=(8,), fletcher32=True,
            )
            handle.create_dataset(
                "fletcher_integer", data=np.array([3, -17, 42], dtype=np.int32),
                chunks=(3,), fletcher32=True,
            )
            handle.create_dataset(
                "fletcher_corrupt", data=values, chunks=(8,), fletcher32=True,
            )
            handle.create_dataset(
                "fletcher_skipped", data=values, chunks=(8,), fletcher32=True,
            )
            handle["fletcher_skipped"].id.write_direct_chunk(
                (0,), values.tobytes(), filter_mask=0x1,
            )
            handle.create_dataset(
                "pipeline_skipped", data=values, chunks=(8,),
                compression="gzip", shuffle=True, fletcher32=True,
            )
            _, stored = handle["pipeline_skipped"].id.read_direct_chunk((0,))
            handle["pipeline_skipped"].id.write_direct_chunk(
                (0,), stored[:-4], filter_mask=0x4,
            )
        flip_payload_byte(path, "fletcher_corrupt")
        with h5py.File(path, "r") as handle:
            if version == "earliest":
                for name in ("unfiltered_integer", "unfiltered_vector", "unfiltered_matrix"):
                    assert handle[name].id.get_create_plist().get_nfilters() == 0
                    assert handle[name].id.get_num_chunks() == 1
            assert handle["fletcher"].id.get_chunk_info(0).filter_mask == 0
            assert handle["fletcher_skipped"].id.get_chunk_info(0).filter_mask == 1
            assert handle["pipeline_skipped"].id.get_chunk_info(0).filter_mask == 4
            plist = handle["pipeline_skipped"].id.get_create_plist()
            pipeline = [plist.get_filter(i)[0] for i in range(plist.get_nfilters())]
            assert pipeline == [2, 1, 3]
            np.testing.assert_array_equal(handle["fletcher"][()], values)
            np.testing.assert_array_equal(handle["fletcher_skipped"][()], values)
            np.testing.assert_array_equal(handle["pipeline_skipped"][()], values)
            try:
                handle["fletcher_corrupt"][()]
            except OSError:
                pass
            else:
                raise AssertionError("h5py accepted a corrupt fletcher32 chunk")
