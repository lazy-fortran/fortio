#!/usr/bin/env bash
# gfortran saves and restores the floating-point state in every procedure whose
# use chain has ieee_arithmetic in module scope. Users of netcdf and hdf5_tools
# must not pay for that in each call.
set -euo pipefail
compiler=$1
modules=$2
work=$3
mkdir -p "$work"
for module in netcdf hdf5_tools; do
    printf 'subroutine caller(x)\n use %s\n real :: x\n x = x + 1\nend subroutine\n' \
        "$module" > "$work/$module.f90"
    "$compiler" -S -I "$modules" -J "$work" -o "$work/$module.s" "$work/$module.f90"
    if grep -q ieee_procedure_entry "$work/$module.s"; then
        echo "$module imports ieee_arithmetic in module scope" >&2
        exit 1
    fi
done
