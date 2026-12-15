# fortio delivery plan

## I1: shared Deflate

- [ ] HDF5, NetCDF-4 and ZIP output use
      [fortzip](https://github.com/lazy-fortran/fortzip) instead of fortio's
      internal Deflate codec, which is removed.

Acceptance: every existing HDF5 and NetCDF-4 round-trip test passes, and files
written before and after the switch read back to the same data.
