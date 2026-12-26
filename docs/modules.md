---
title: Module overview
---

# Module overview

Start new applications with `fortio`; use the adapters when migrating existing
call sites. The generated API reference documents individual procedures.

| Module | Purpose |
|---|---|
| `fortio` | Native file handles, typed reads, status values, compression and ZIP output |
| `fortio_status` | Error codes and diagnostic messages |
| `fortio_string` | `string_t` value with exact comparison, concatenation, search, split, join and shortest round-trip number text |
| `fortio_xml` | Streaming XML 1.0 reader with lazily decoded names, attributes and text |
| `netcdf` | Supported `nf90_*` source compatibility |
| `hdf5_tools` | Typed helper interface used by the plasma-code consumers |
| `h5lt` | Supported HDF5-Lite dataset inquiry |
| `fortio_netcdf_classic`, `fortio_netcdf_writer` | Classic NetCDF storage |
| `fortio_h5read` | General HDF5 and NetCDF-4 read access: every layout, chunk index, datatype class, link and attribute storage |
| `fortio_h5write` | General HDF5 writer for new and existing files: groups, numeric, complex and variable-length string data, attributes, committed types, NetCDF-4 dimension scales |
| `fortio_hdf5_reader` | HDF5 datasets as Fortran arrays |
| `fortio_storage`, `fortio_chunks` | File space, contiguous arrays and chunks |
| `fortio_compression`, `fortio_shuffle` | Compression, decompression and the shuffle filter |
| `fortio_zip` | ZIP32 archive output |
| `fortio_bytes`, `fortio_checksum` | Files as bytes and the checksum of HDF5 metadata |
| `fortio_locks` | Locks of open files |

Internal storage modules support the public interfaces; their presence does
not extend the format [compatibility boundary](compatibility.html).
