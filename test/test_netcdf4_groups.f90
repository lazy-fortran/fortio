program test_netcdf4_groups
    ! NetCDF-4 groups through the nf90 interface. The file fortio writes is
    ! checked by netCDF4-python (verify_netcdf4_groups.py), and fortio reads a
    ! grouped file that netCDF4-python wrote (make_netcdf4_groups.py), so both
    ! directions have an oracle outside fortio.
    use, intrinsic :: iso_fortran_env, only: real64
    use netcdf
    implicit none

    character(len=512) :: written, verifier, foreign, maker
    integer :: command_status

    call get_command_argument(1, written)
    call get_command_argument(2, verifier)
    call get_command_argument(3, foreign)
    call get_command_argument(4, maker)
    if (len_trim(written) == 0) written = "fortio-groups.nc"
    if (len_trim(verifier) == 0) verifier = "test/fixtures/verify_netcdf4_groups.py"
    if (len_trim(foreign) == 0) foreign = "netcdf-c-groups.nc"
    if (len_trim(maker) == 0) maker = "test/fixtures/make_netcdf4_groups.py"
    call write_grouped(trim(written))
    call execute_command_line("python3 "//trim(verifier)//" "//trim(written), &
        exitstat=command_status)
    if (command_status /= 0) error stop "netCDF4-python rejects the grouped file"
    call read_back(trim(written))
    call execute_command_line("python3 "//trim(maker)//" "//trim(foreign), &
        exitstat=command_status)
    if (command_status /= 0) error stop "netCDF4-python could not write the oracle"
    call read_foreign(trim(foreign))

contains

    subroutine check(status, what)
        integer, intent(in) :: status
        character(len=*), intent(in) :: what

        if (status /= NF90_NOERR) then
            write (*, "(a,a,a)") what, ": ", trim(nf90_strerror(status))
            error stop 1
        end if
    end subroutine check

    subroutine write_grouped(path)
        character(len=*), intent(in) :: path
        integer :: ncid, channel, nested, refused, dim, samples, covariance, i
        real(real64) :: matrix(4, 4)

        call check(nf90_create(path, ior(NF90_CLOBBER, NF90_NETCDF4), ncid), "create")
        call check(nf90_put_att(ncid, NF90_GLOBAL, "title", "grouped"), "title")
        call check(nf90_def_grp(ncid, "channel", channel), "define channel")
        call check(nf90_def_dim(channel, "sample", 4, dim), "define sample")
        call check(nf90_def_var(channel, "samples", NF90_DOUBLE, dim, samples), "samples")
        call check(nf90_def_var_chunking(channel, samples, NF90_CHUNKED, [4]), "chunking")
        call check(nf90_def_var_deflate(channel, samples, 1, 1, 1), "deflate")
        call check(nf90_put_att(channel, NF90_GLOBAL, "source", "synthetic"), "source")
        call check(nf90_put_att(channel, NF90_GLOBAL, "valid_from", -1.5_real64), "valid_from")
        call check(nf90_put_att(channel, NF90_GLOBAL, "window", [0.25_real64, 0.5_real64]), &
            "window")
        call check(nf90_def_grp(channel, "nested", nested), "define nested")
        call check(nf90_def_var(nested, "covariance", NF90_DOUBLE, [dim, dim], covariance), &
            "covariance")
        call check(nf90_put_att(nested, NF90_GLOBAL, "units", "V"), "units")
        if (nf90_def_var_chunking(channel, samples, NF90_CHUNKED, [2]) /= NF90_ENOTSUPPORT) &
            error stop "a chunk grid smaller than the variable must be refused"
        if (nf90_def_grp(ncid, "a/b", refused) /= NF90_EINVAL) &
            error stop "a group name with / must be refused"
        call check(nf90_enddef(ncid), "enddef")
        call check(nf90_put_var(channel, samples, [1.0_real64, 2.0_real64, 3.0_real64, &
            4.0_real64]), "put samples")
        ! covariance(row, column) in the file is matrix(column, row) here.
        matrix = transpose(reshape([(real(i, real64), i = 1, 16)], [4, 4]))
        call check(nf90_put_var(nested, covariance, transpose(matrix)), "put covariance")
        call check(nf90_close(ncid), "close")
    end subroutine write_grouped

    subroutine read_back(path)
        character(len=*), intent(in) :: path
        integer :: ncid, channel, nested, dim, length, varid, missing
        real(real64) :: samples(4), matrix(4, 4), valid_from
        character(len=32) :: units

        call check(nf90_open(path, NF90_NOWRITE, ncid), "open")
        call check(nf90_inq_ncid(ncid, "channel", channel), "find channel")
        call check(nf90_inq_ncid(channel, "nested", nested), "find nested")
        if (nf90_inq_ncid(ncid, "nested", missing) /= NF90_ENOGRP) &
            error stop "nested is not a child of the root"
        call check(nf90_inq_dimid(nested, "sample", dim), "inherited dimension")
        call check(nf90_inquire_dimension(nested, dim, len=length), "dimension length")
        if (length /= 4) error stop "sample length"
        call check(nf90_inq_varid(channel, "samples", varid), "find samples")
        call check(nf90_get_var(channel, varid, samples), "get samples")
        if (any(samples /= [1.0_real64, 2.0_real64, 3.0_real64, 4.0_real64])) &
            error stop "samples"
        if (nf90_inq_varid(ncid, "samples", varid) /= NF90_ENOTVAR) &
            error stop "samples must not be visible in the root group"
        call check(nf90_inq_varid(nested, "covariance", varid), "find covariance")
        call check(nf90_get_var(nested, varid, matrix), "get covariance")
        if (matrix(2, 1) /= 2.0_real64 .or. matrix(1, 2) /= 5.0_real64) &
            error stop "covariance order"
        call check(nf90_get_att(channel, NF90_GLOBAL, "valid_from", valid_from), "valid_from")
        if (valid_from /= -1.5_real64) error stop "valid_from value"
        call check(nf90_get_att(nested, NF90_GLOBAL, "units", units), "units")
        if (units /= "V") error stop "units value"
        call check(nf90_close(ncid), "close read")
    end subroutine read_back

    subroutine read_foreign(path)
        character(len=*), intent(in) :: path
        integer :: ncid, outer, inner, varid, dim, length
        real(real64) :: values(3), matrix(3, 3)
        character(len=32) :: label

        call check(nf90_open(path, NF90_NOWRITE, ncid), "open foreign")
        call check(nf90_inq_ncid(ncid, "outer", outer), "outer")
        call check(nf90_inq_ncid(outer, "inner", inner), "inner")
        call check(nf90_inq_dimid(inner, "n", dim), "inherited n")
        call check(nf90_inquire_dimension(inner, dim, len=length), "n length")
        if (length /= 3) error stop "n"
        call check(nf90_inq_varid(outer, "values", varid), "values")
        call check(nf90_get_var(outer, varid, values), "get values")
        if (any(values /= [10.0_real64, 20.0_real64, 30.0_real64])) error stop "values"
        call check(nf90_inq_varid(inner, "matrix", varid), "matrix")
        call check(nf90_get_var(inner, varid, matrix), "get matrix")
        ! matrix[i, j] = 3 i + j in C order is matrix(j + 1, i + 1) here.
        if (matrix(2, 1) /= 1.0_real64 .or. matrix(1, 2) /= 3.0_real64) error stop "matrix"
        call check(nf90_get_att(outer, NF90_GLOBAL, "label", label), "label")
        if (label /= "outer group") error stop "label value"
        call check(nf90_close(ncid), "close foreign")
    end subroutine read_foreign

end program test_netcdf4_groups
