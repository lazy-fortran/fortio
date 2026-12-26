program test_netcdf4_read
    use, intrinsic :: iso_fortran_env, only: int32, real64
    use netcdf, only: NF90_CHAR, NF90_ENOTATT, NF90_ERANGE, NF90_EINVAL, NF90_GLOBAL, &
        NF90_NOERR, NF90_NOWRITE, &
        nf90_close, nf90_get_att, nf90_get_var, nf90_inq_dimid, nf90_inq_varid, &
        nf90_inquire_attribute, nf90_inquire_dimension, nf90_open
    use fortio, only: fortio_file_t, fortio_status_t
    implicit none

    character(len=1024) :: fixture, cdl, command
    character(len=16) :: convention, units
    character(len=11) :: label
    character(len=5) :: mode_name(2)
    character(len=10) :: short_label
    integer(int32) :: count, indices(2), integer_radius_values(3), factor
    real(real64) :: radius(3), radius_values(3), coefficients(3, 2), flattened(6), &
        torflux, real_count, real_factor
    integer :: ncid, dimid, varid, length, command_status, attribute_type

    call get_command_argument(1, fixture)
    if (len_trim(fixture) == 0) fixture = "build/netcdf4-oracle.nc"
    call get_command_argument(2, cdl)
    if (len_trim(cdl) == 0) cdl = "test/fixtures/netcdf4-oracle.cdl"
    command = "ncgen -k netCDF-4 -o "//trim(fixture)//".raw "//trim(cdl)// &
        " && nccopy -k netCDF-4 -d 4 -s "//trim(fixture)//".raw "//trim(fixture)
    call execute_command_line(trim(command), exitstat=command_status)
    if (command_status /= 0) error stop "system compressed NetCDF-4 generation failed"

    if (nf90_open(trim(fixture), NF90_NOWRITE, ncid) /= NF90_NOERR) &
        error stop "NetCDF-4 oracle open failed"
    if (nf90_inq_dimid(ncid, "radius", dimid) /= NF90_NOERR) &
        error stop "NetCDF-4 dimension lookup failed"
    if (nf90_inquire_dimension(ncid, dimid, len=length) /= NF90_NOERR) &
        error stop "NetCDF-4 dimension inquiry failed"
    if (length /= 3) error stop "NetCDF-4 dimension length differs"

    if (nf90_inq_varid(ncid, "count", varid) /= NF90_NOERR) &
        error stop "NetCDF-4 scalar lookup failed"
    if (nf90_get_var(ncid, varid, count) /= NF90_NOERR) &
        error stop "NetCDF-4 scalar read failed"
    if (count /= 3) error stop "NetCDF-4 scalar value differs"
    if (nf90_get_var(ncid, varid, real_count) /= NF90_NOERR) &
        error stop "NetCDF-4 native numeric conversion failed"
    if (real_count /= 3.0_real64) error stop "NetCDF-4 numeric conversion differs"
    if (nf90_inq_varid(ncid, "huge_value", varid) /= NF90_NOERR) &
        error stop "NetCDF-4 huge-value lookup failed"
    if (nf90_get_var(ncid, varid, count) /= NF90_ERANGE) &
        error stop "NetCDF-4 out-of-range conversion did not return NF90_ERANGE"
    if (nf90_inquire_attribute(ncid, varid, "absent") /= NF90_ENOTATT) &
        error stop "NetCDF-4 missing attribute inquiry differs"
    if (nf90_inq_varid(ncid, "indices", varid) /= NF90_NOERR) &
        error stop "NetCDF-4 integer vector lookup failed"
    if (nf90_get_var(ncid, varid, indices) /= NF90_NOERR) &
        error stop "NetCDF-4 integer vector read failed"
    if (any(indices /= [4_int32, 9_int32])) error stop "NetCDF-4 integer vector differs"
    if (nf90_inq_varid(ncid, "radius", varid) /= NF90_NOERR) &
        error stop "NetCDF-4 coordinate variable lookup failed"
    if (nf90_get_var(ncid, varid, radius) /= NF90_NOERR) &
        error stop "NetCDF-4 coordinate variable read failed"
    if (any(abs(radius - [0.0_real64, 0.5_real64, 1.0_real64]) > 1.0e-12_real64)) &
        error stop "NetCDF-4 coordinate variable differs"
    if (nf90_inquire_attribute(ncid, varid, "units", xtype=attribute_type, len=length) /= &
        NF90_NOERR) error stop "NetCDF-4 coordinate attribute inquiry failed"
    if (attribute_type /= NF90_CHAR .or. length /= 1) &
        error stop "NetCDF-4 coordinate attribute metadata differs"
    if (nf90_get_att(ncid, varid, "units", units) /= NF90_NOERR) &
        error stop "NetCDF-4 coordinate attribute read failed"
    if (trim(units) /= "m") error stop "NetCDF-4 coordinate attribute differs"
    if (nf90_inq_varid(ncid, "radius_values", varid) /= NF90_NOERR) &
        error stop "NetCDF-4 real vector lookup failed"
    if (nf90_get_var(ncid, varid, radius_values) /= NF90_NOERR) &
        error stop "NetCDF-4 real vector read failed"
    if (any(abs(radius_values - [1.25_real64, -2.5_real64, 4.75_real64]) > 1.0e-12_real64)) &
        error stop "NetCDF-4 real vector differs"
    if (nf90_get_var(ncid, varid, integer_radius_values) /= NF90_NOERR) &
        error stop "NetCDF-4 real-to-integer conversion failed"
    if (any(integer_radius_values /= [1_int32, -2_int32, 4_int32])) &
        error stop "NetCDF-4 real-to-integer conversion differs"
    if (nf90_inq_varid(ncid, "coefficients", varid) /= NF90_NOERR) &
        error stop "NetCDF-4 matrix lookup failed"
    if (nf90_get_var(ncid, varid, flattened) /= NF90_EINVAL) &
        error stop "NetCDF-4 rank-2 variable was accepted by rank-1 getter"
    if (nf90_get_var(ncid, varid, coefficients) /= NF90_NOERR) &
        error stop "NetCDF-4 matrix read failed"
    if (any(abs(coefficients - reshape([1, 2, 3, 4, 5, 6], [3, 2])) > 1.0e-12_real64)) &
        error stop "NetCDF-4 matrix differs"
    if (nf90_get_att(ncid, NF90_GLOBAL, "zeta_convention", convention) /= NF90_NOERR) &
        error stop "NetCDF-4 global attribute read failed"
    if (trim(convention) /= "cyl") error stop "NetCDF-4 global attribute differs"
    if (nf90_get_att(ncid, NF90_GLOBAL, "torflux", torflux) /= NF90_NOERR) &
        error stop "NetCDF-4 numeric global attribute read failed"
    if (abs(torflux - 1.25_real64) > 1.0e-12_real64) &
        error stop "NetCDF-4 numeric global attribute differs"
    ! 64-bit integer attributes convert like nc_get_att_int and nc_get_att_double.
    if (nf90_get_att(ncid, NF90_GLOBAL, "gvec2chartmap_boozer_factor", factor) /= &
        NF90_NOERR) error stop "NetCDF-4 int64 attribute read as int32 failed"
    if (factor /= 1_int32) error stop "NetCDF-4 int64 attribute as int32 differs"
    if (nf90_get_att(ncid, NF90_GLOBAL, "gvec2chartmap_boozer_factor", real_factor) /= &
        NF90_NOERR) error stop "NetCDF-4 int64 attribute read as real64 failed"
    if (real_factor /= 1.0_real64) error stop "NetCDF-4 int64 attribute as real64 differs"
    if (nf90_get_att(ncid, NF90_GLOBAL, "wide_count", factor) /= NF90_ERANGE) &
        error stop "NetCDF-4 out-of-range int64 attribute did not return NF90_ERANGE"
    if (nf90_get_att(ncid, NF90_GLOBAL, "wide_count", real_factor) /= NF90_NOERR) &
        error stop "NetCDF-4 wide int64 attribute read as real64 failed"
    if (real_factor /= 3.0e9_real64) error stop "NetCDF-4 wide int64 attribute differs"
    if (nf90_inq_varid(ncid, "label", varid) /= NF90_NOERR) &
        error stop "NetCDF-4 character variable lookup failed"
    if (nf90_get_var(ncid, varid, label) /= NF90_NOERR) &
        error stop "NetCDF-4 character variable read failed"
    if (label /= "fortio text") error stop "NetCDF-4 text differs from ncgen oracle"
    if (nf90_get_var(ncid, varid, short_label) /= NF90_EINVAL) &
        error stop "NetCDF-4 text into a shorter destination was accepted"
    if (nf90_inq_varid(ncid, "mode_name", varid) /= NF90_NOERR) &
        error stop "NetCDF-4 string array lookup failed"
    if (nf90_get_var(ncid, varid, mode_name) /= NF90_NOERR) &
        error stop "NetCDF-4 string array read failed"
    if (mode_name(1) /= "alpha" .or. mode_name(2) /= "beta") &
        error stop "NetCDF-4 string array differs from ncgen oracle"
    if (nf90_close(ncid) /= NF90_NOERR) error stop "NetCDF-4 oracle close failed"
    if (.not. has("radius") .or. has("absent")) error stop "NetCDF-4 lookup differs"

contains

    !> The file is a local variable, which the compiler finalizes at the return.
    logical function has(name)
        character(len=*), intent(in) :: name
        type(fortio_file_t) :: file
        type(fortio_status_t) :: status

        ! Trailing blanks of the path do not count, as in an open statement.
        call file%open(fixture, status)
        if (.not. status%ok()) error stop "NetCDF-4 open through fortio_file_t failed"
        call file%exists(name, has, status)
        if (.not. status%ok()) error stop "NetCDF-4 lookup through fortio_file_t failed"
        call file%close(status)
    end function has
end program test_netcdf4_read
