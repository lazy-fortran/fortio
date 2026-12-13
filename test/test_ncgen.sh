#!/usr/bin/env bash
# fortio_ncgen against netCDF-C's ncgen: both convert the same CDL file, and
# netCDF4-python must find the same content in both outputs.
set -euo pipefail
fortio_ncgen=$1
cdl=$2
compare=$3
work=$4
ncgen=${NCGEN:-ncgen}
mkdir -p "$work"
"$fortio_ncgen" -4 -o "$work/fortio.nc" "$cdl"
"$ncgen" -4 -o "$work/reference.nc" "$cdl"
python3 "$compare" "$work/fortio.nc" "$work/reference.nc"
python3 "$compare" "$work/reference.nc" "$work/fortio.nc"
