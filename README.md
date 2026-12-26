# Fortio

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.24223513.svg)](https://doi.org/10.5281/zenodo.24223513)

Fortio is an MIT-licensed Fortran library for a defined subset of NetCDF and
HDF5. It reads and writes these formats without linking NetCDF, HDF5 or zlib.

Fortio provides:

- a typed native API for new code;
- `nf90_*`, `hdf5_tools`, and HDF5-Lite migration adapters;
- the netCDF-C functions our C callers use, under their own names
  (`fortio::netcdf_c`, `include/netcdf.h`);
- `fortio_ncgen`, CDL to NetCDF-4 for text-based inputs;
- CDF-1, CDF-2, and the documented NetCDF-4/HDF5 layouts;
- Deflate from [fortzip](https://github.com/lazy-fortran/fortzip) for HDF5,
  NetCDF-4 and ZIP output, with chunks read on several threads;
- thread-safe independent handles and serialized same-path updates;
- fpm and installed or fetched CMake consumption.

The native HDF5 engine is shared by NetCDF-4 and direct HDF5 access. Fortio
does not implement unrelated parts of the full HDF5 or NetCDF APIs.

```fortran
use, intrinsic :: iso_fortran_env, only: real64
use fortio, only: fortio_file_t, fortio_status_t

type(fortio_file_t) :: file
type(fortio_status_t) :: status
real(real64), allocatable :: values(:)

call file%open("input.nc", status)
if (.not. status%ok()) error stop status%message
call file%read("potential", values, status)
if (.not. status%ok()) error stop status%message
call file%close(status)
if (.not. status%ok()) error stop status%message
```

Documentation: <https://lazy-fortran.github.io/fortio/>

- [Build from source](docs/installation.md#build-from-source)
- [Choose the native or migration API](docs/choosing-an-api.md)
- [Install with fpm or CMake](docs/installation.md)
- [Review the exact compatibility boundary](docs/compatibility.md)
- [Understand the thread-safety contract](docs/thread-safety.md)
- [Run the enforced performance comparisons](docs/performance.md)
- [Review verification and limitations](docs/status.md)
- [Find the public modules](docs/modules.md)

System NetCDF/HDF5 tools and Python readers are independent test oracles.
System NetCDF/HDF5 libraries are used only by optional native performance
comparisons.

For citation metadata, see [CITATION.cff](CITATION.cff).

## Citation

Cite fortio through its Zenodo record,
[doi:10.5281/zenodo.24223513](https://doi.org/10.5281/zenodo.24223513), which
always resolves to the latest release; release 0.3.0 is
[doi:10.5281/zenodo.24223514](https://doi.org/10.5281/zenodo.24223514).
`CITATION.cff` holds the full citation metadata.
