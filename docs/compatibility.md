---
title: Compatibility matrix
---

# Compatibility matrix

Fortio implements the behavior exercised by pinned revisions of NEO-2,
NEO-RT, libneo, KAMEL, SIMPLE, MEPHIT, and Rabe. Unsupported operations return
an error; they must not silently degrade the file.

## Storage formats

| Capability | Read | Write | Notes |
|---|:---:|:---:|---|
| NetCDF CDF-1 | yes | yes | Classic data model |
| NetCDF CDF-2 | yes | yes | 64-bit offsets |
| NetCDF-4/HDF5 | yes | yes | Required HDF5 subset |
| HDF5 contiguous datasets | yes | yes | Required numeric and text types |
| HDF5 superblock 0 to 3 of existing files | yes | yes | Changed in place, new files have superblock 2 |
| Legacy one-element integer scalars | yes | no | Rank-1 length-one datasets read as scalars |
| HDF5 single-chunk datasets | yes | yes | Shuffle and Deflate supported |
| HDF5 multi-chunk datasets | yes | yes | Reads every chunk index of the HDF5 library, chunks not written read as the fill value |
| CDF-5 | no | no | No downstream requirement |

## General HDF5 reader

`fortio_h5read` reads any HDF5 1.8 to 2.0 file without the HDF5 library:
superblocks 0 to 3, object headers 1 and 2, committed datatypes, groups in
symbol-table, compact and dense storage, all datatype classes, fill values,
compact, contiguous and chunked layouts with version-1 B-trees and the single,
implicit, fixed-array, extensible-array and version-2 B-tree chunk indexes,
the deflate, shuffle and Fletcher-32 filters, compact and dense attributes,
and variable-length data. Virtual datasets, external storage, huge
fractal-heap objects, filtered fractal heaps, the shared-message heap and
filters other than these three are reported as unsupported.

## NetCDF adapter

The `netcdf` module provides the required overloads of:

- file creation, opening, closing, and define/data-mode transitions;
- dimension, variable, group, and attribute definition and inquiry;
- NetCDF-4 groups (`nf90_def_grp`, `nf90_inq_ncid`) with their own
  dimensions, variables and attributes; a group sees the dimensions of the
  groups above it, as in netCDF-C;
- whole-variable and required hyperslab `nf90_get_var`/`nf90_put_var`,
  including character variables of classic and NetCDF-4 files. `start`
  defaults to 1 and `count` to the shape of the destination, and a destination
  of lower rank takes a slice, as in netcdf-fortran. A read touches only the
  chunks or file ranges that hold the requested block. Integers wider than the
  destination return `NF90_ERANGE` if a value does not fit;
- every numeric type of both formats on input, including unsigned and 64-bit
  integers, converted to `integer(int32)` or `real(real64)`;
- blocks of any shape in `nf90_put_var`, for both formats and any chunks, with
  the same defaults. Elements never written hold `_FillValue` or the default
  fill value of netCDF. Definitions after `nf90_redef` may follow data;
- `nf90_def_var_deflate` and `nf90_def_var_chunking` with any chunk lengths up
  to those of the dimensions. Both must come before the first values;
- error codes and `nf90_strerror`.

The adapter is source-compatible only for those overloads. It is not a
replacement for the complete netcdf-fortran package.

## NetCDF C interface

The `fortio::netcdf_c` CMake target provides the netCDF-C functions that C
code, or Fortran code binding netCDF-C through ISO C, calls in our codes, with
netCDF-C's names, signatures and constants in `include/netcdf.h`: `nc_open`,
`nc_create`, `nc_close`, `nc_enddef`, `nc_redef`, `nc_def_grp`,
`nc_inq_ncid`, `nc_inq_grp_full_ncid`, `nc_def_dim`, `nc_inq_dimid`,
`nc_inq_dimlen`, `nc_def_var`, `nc_def_var_chunking`, `nc_def_var_deflate`,
`nc_inq_varid`, `nc_inq_varndims`, `nc_inq_vardimid`, `nc_inq_attlen`,
`nc_put_att_text`, `nc_put_att_double`, `nc_get_att_text`,
`nc_get_att_int`, `nc_get_att_double`, `nc_put_var_double`,
`nc_get_var_double`, `nc_get_vara_double`, `nc_get_vara_int`,
`nc_put_var_text` and `nc_get_var_text`. Linking it
instead of the netCDF C library needs no source change. Text attributes lose
trailing blanks. The fpm build does not include it, so fpm users never get
the `nc_*` names.

## CDL to NetCDF-4

`fortio_ncgen [-4] -o OUTPUT.nc INPUT.cdl` converts the part of CDL that
text-based example inputs use: nested groups, fixed dimensions, `double`,
`int` and `char` variables, text and numeric attributes of variables and
groups, and a data section with number lists and strings. Strings fill the
fastest dimension and are padded with NUL, as `ncgen` does. Its output holds
the same content as netCDF-C's `ncgen -4` for `test/fixtures/ncgen-example.cdl`.

## HDF5 adapters and native engine

The ITP `hdf5_tools` surface supports the required typed `h5_add` and `h5_get`
operations, groups, attributes, Fortran bounds, hyperslabs, unlimited
datasets, append, copy, replacement, and deletion. MEPHIT's required
`h5ltget_dataset_info_f` call is supplied by the `h5lt` module.

Legacy superblock-0 files use version-1 object headers and symbol-table
groups, which the same reader handles.

`h5_open_rw` changes a file in place. Objects that are not touched keep their
bytes, including datatypes, links and attributes that fortio does not write
itself. An object with several hard links can change only if its header has
room for the change. `h5_delete` and overwriting free the space for later data.

The underlying HDF5 engine additionally exposes object description, child
listing, existence checks, 64-bit integer arrays, and the complex array ranks
used downstream. Complex values use the compound representation expected by
the ITP files.

## Deliberately unsupported

- full HDF5 or netcdf-fortran API compatibility;
- arbitrary HDF5 compound types and variable-length types other than scalar strings;
- copying soft and external links, virtual datasets;
- record dimensions (`NF90_UNLIMITED`) when writing;
- filters other than Deflate, shuffle and Fletcher-32;
- HDF5 dense attribute storage when writing: a NetCDF-4 attribute above the
  65535 bytes of one object header message is rejected by `nf90_put_att`
  (`NF90_ENOTSUPPORT`); large text belongs in a character variable;
- MPI-I/O and parallel HDF5;
- ZIP64, encrypted ZIP, and multi-disk ZIP;
- CDF-5, CSV, Parquet, Zstd, LZO, and LZ4.
