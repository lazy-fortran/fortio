---
title: Thread safety
---

# Thread safety

Independent handles may be used concurrently. Compatibility handle tables and
diagnostics are synchronized. HDF5 write sessions targeting the same path are
serialized so that close/reopen updates cannot overwrite one another.

The `hdf5_tools` adapter remembers where the objects of a closed file are, so
that the next `h5_open_rw` in the same process does not read them again. It
forgets them if the file has changed since.

Synchronization is always enabled, including release builds. It is tested with
OpenMP callers under ThreadSanitizer and benchmarked with one and two threads.
Fortio does not require applications to compile with OpenMP.

The public `h5overwrite` variable belongs to the `hdf5_tools` migration
surface. Treat it as process configuration: set it before entering a parallel
region and never modify it while I/O calls are active.

Data go to the file as they are added. `h5_create`, `h5_close` and a read
through a writing handle bring the headers up to date, the superblock last, and
the space of replaced objects is used again only after that. An abort therefore
leaves the last such state readable, without the data added since. There is no
`fsync`. The flags `h5_defer_close` and `h5_stream_write` remain for source
compatibility and have no effect.

This contract does not provide MPI-I/O, parallel-HDF5 collective operations,
or concurrent mutation through the same handle.
