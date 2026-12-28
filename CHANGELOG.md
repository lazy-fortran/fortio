# Changelog

## Unreleased
- Import `ieee_arithmetic` only where it is used. With gfortran, every procedure
  of a program that uses `netcdf` in its modules saved and restored the
  floating-point state in each call.
- Keep decompressed chunks that a read used only in part, up to 64 MiB for each
  of the last eight datasets, and read further chunks ahead on idle threads.
- Keep names intact when several threads use files at once. With gfortran, the
  length of a name could be that of another thread.
- Write HDF5 and NetCDF-4 files through one writer. `h5_writer_t` of
  `fortio_h5write` replaces `hdf5_writer_t`, and `fortio_hdf5_writer` is gone.
- Write values to the file as they are put instead of keeping them in memory,
  and compress chunks on several threads.
- Write any block of a NetCDF-4 variable and any chunk lengths.
- Fill elements that are never written with `_FillValue` or the default fill
  value of netCDF. They were zero.
- Change existing HDF5 files in place. `h5_open_rw` no longer rewrites the file
  and keeps objects, links and attributes that fortio does not write itself.
- `h5_delete` removes groups, and `h5_copy` keeps every numeric datatype and
  the attributes of groups.
- Compress and decompress with fortzip, and use files and threads from
  fortstd. Both are new build dependencies.
- Read the chunks of a dataset on several threads.
- Read HDF5 and NetCDF-4 files through one reader, which covers every chunk
  index, integer width and byte order and reads only the requested block.
- Give `nf90_get_var` the default `start` and `count` of netcdf-fortran, and
  read slices into arrays of lower rank.
- Read CDF files with several record variables, whose values were mixed up.
- Return `NF90_ERANGE` for integers that do not fit the destination.
- Report a damaged chunk or checksum as an error.
- Make the components of `hdf5_file_t` private. `fortio_get_vara_r64` and
  `fortio_get_vara_i32` replace `fortio_get_var_flat`.
- Compile with nvfortran and read and write correct files there.
- Read scalar variable-length HDF5 strings.
- Read HDF5 datasets stored in any number of chunks with a version-1 index.
- Decompress chunked complex datasets, which were returned as stored bytes.
- Read NetCDF-4 character variables through `nf90_get_var`.
- Write object headers whose messages exceed 65535 bytes in total with the
  wider chunk-size field, and read message sizes and counts of 32768 and
  above as unsigned; such headers were corrupt and unreadable before.
- Reject a NetCDF-4 attribute that does not fit one header message instead of
  writing a corrupt file.
- Read dense HDF5 groups whose link index is a B-tree of depth one or more
  and whose fractal heap has more than one row. Links held in internal B-tree
  nodes were skipped, so NetCDF-4 files with more than about 50 variables
  reported existing variables as not found, and larger ones failed to open.

## 0.3.0 (2026-11-14)
- Add citation metadata, a module overview and a description of verification
  coverage and limitations.
- Consolidate the compatibility documentation and document source builds.

The [release history](https://github.com/lazy-fortran/fortio/releases)
records published versions.
