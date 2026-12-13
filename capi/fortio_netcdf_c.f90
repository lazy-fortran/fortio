!> The netCDF-C functions C callers of fortio need, under their netCDF-C names
!> and signatures (`include/netcdf.h`), so that C code and Fortran code binding
!> netCDF-C through ISO C link fortio instead of the netCDF C library. Ids,
!> dimension ids and variable ids are 0-based and dimension lists in file (C)
!> order, as in netCDF-C. Error codes are netCDF-C's.
module fortio_netcdf_c
    use, intrinsic :: iso_c_binding, only: c_int, c_size_t, c_char, c_double, c_ptr, &
        c_f_pointer, c_null_char
    use, intrinsic :: iso_fortran_env, only: int32, int64, real64
    use netcdf
    implicit none
    private

    integer(c_int), parameter :: NC_NOERR = 0, NC_EBADID = -33, NC_EEXIST = -35, &
        NC_EINVAL = -36, NC_ENOTATT = -43, NC_EBADTYPE = -45, NC_EBADDIM = -46, &
        NC_ENOTVAR = -49, NC_ERANGE = -60, NC_EIO = -68, NC_ENOGRP = -125, &
        NC_ENOTBUILT = -128
    integer(c_int), parameter :: NC_DOUBLE = 6
    integer(c_int), parameter :: NC_GLOBAL = -1

    !> What a missing name means for the function that looked it up.
    integer, parameter :: MISSING_VARIABLE = 1, MISSING_DIMENSION = 2, &
        MISSING_ATTRIBUTE = 3, MISSING_GROUP = 4

contains

    integer(c_int) function nc_open(path, mode, ncidp) bind(C, name="nc_open") result(code)
        character(kind=c_char), intent(in) :: path(*)
        integer(c_int), value :: mode
        integer(c_int), intent(out) :: ncidp
        integer :: ncid

        code = c_code(nf90_open(f_string(path), int(mode), ncid), MISSING_VARIABLE)
        ncidp = int(ncid, c_int)
    end function nc_open

    integer(c_int) function nc_create(path, cmode, ncidp) bind(C, name="nc_create") result(code)
        character(kind=c_char), intent(in) :: path(*)
        integer(c_int), value :: cmode
        integer(c_int), intent(out) :: ncidp
        integer :: ncid

        code = c_code(nf90_create(f_string(path), int(cmode), ncid), MISSING_VARIABLE)
        ncidp = int(ncid, c_int)
    end function nc_create

    integer(c_int) function nc_close(ncid) bind(C, name="nc_close") result(code)
        integer(c_int), value :: ncid

        code = c_code(nf90_close(int(ncid)), MISSING_VARIABLE)
    end function nc_close

    integer(c_int) function nc_enddef(ncid) bind(C, name="nc_enddef") result(code)
        integer(c_int), value :: ncid

        code = c_code(nf90_enddef(int(ncid)), MISSING_VARIABLE)
    end function nc_enddef

    integer(c_int) function nc_redef(ncid) bind(C, name="nc_redef") result(code)
        integer(c_int), value :: ncid

        code = c_code(nf90_redef(int(ncid)), MISSING_VARIABLE)
    end function nc_redef

    integer(c_int) function nc_def_grp(parent, name, grpidp) bind(C, name="nc_def_grp") &
            result(code)
        integer(c_int), value :: parent
        character(kind=c_char), intent(in) :: name(*)
        integer(c_int), intent(out) :: grpidp
        integer :: grpid

        code = c_code(nf90_def_grp(int(parent), f_string(name), grpid), MISSING_GROUP)
        grpidp = int(grpid, c_int)
    end function nc_def_grp

    integer(c_int) function nc_inq_ncid(ncid, name, grpidp) bind(C, name="nc_inq_ncid") &
            result(code)
        integer(c_int), value :: ncid
        character(kind=c_char), intent(in) :: name(*)
        integer(c_int), intent(out) :: grpidp
        integer :: grpid

        code = c_code(nf90_inq_ncid(int(ncid), f_string(name), grpid), MISSING_GROUP)
        grpidp = int(grpid, c_int)
    end function nc_inq_ncid

    integer(c_int) function nc_def_dim(ncid, name, len, dimidp) bind(C, name="nc_def_dim") &
            result(code)
        integer(c_int), value :: ncid
        character(kind=c_char), intent(in) :: name(*)
        integer(c_size_t), value :: len
        integer(c_int), intent(out) :: dimidp
        integer :: dimid

        dimidp = -1
        if (len > huge(1)) then
            code = NC_EINVAL
            return
        end if
        code = c_code(nf90_def_dim(int(ncid), f_string(name), int(len), dimid), &
            MISSING_DIMENSION)
        if (code == NC_NOERR) dimidp = int(dimid - 1, c_int)
    end function nc_def_dim

    integer(c_int) function nc_inq_dimid(ncid, name, dimidp) bind(C, name="nc_inq_dimid") &
            result(code)
        integer(c_int), value :: ncid
        character(kind=c_char), intent(in) :: name(*)
        integer(c_int), intent(out) :: dimidp
        integer :: dimid

        dimidp = -1
        code = c_code(nf90_inq_dimid(int(ncid), f_string(name), dimid), MISSING_DIMENSION)
        if (code == NC_NOERR) dimidp = int(dimid - 1, c_int)
    end function nc_inq_dimid

    integer(c_int) function nc_inq_dimlen(ncid, dimid, lenp) bind(C, name="nc_inq_dimlen") &
            result(code)
        integer(c_int), value :: ncid, dimid
        integer(c_size_t), intent(out) :: lenp
        integer(int64) :: length

        code = c_code(fortio_dimension_length(int(ncid), int(dimid) + 1, length), &
            MISSING_DIMENSION)
        lenp = int(length, c_size_t)
    end function nc_inq_dimlen

    integer(c_int) function nc_def_var(ncid, name, xtype, ndims, dimidsp, varidp) &
            bind(C, name="nc_def_var") result(code)
        integer(c_int), value :: ncid, xtype, ndims
        character(kind=c_char), intent(in) :: name(*)
        integer(c_int), intent(in) :: dimidsp(*)
        integer(c_int), intent(out) :: varidp
        integer :: varid, i
        integer, allocatable :: dimids(:)

        varidp = -1
        if (ndims < 0) then
            code = NC_EINVAL
            return
        end if
        ! Fortran lists dimensions fastest first and counts from 1.
        dimids = [(int(dimidsp(ndims - i + 1)) + 1, i = 1, ndims)]
        code = c_code(nf90_def_var(int(ncid), f_string(name), int(xtype), dimids, varid), &
            MISSING_DIMENSION)
        if (code == NC_NOERR) varidp = int(varid - 1, c_int)
    end function nc_def_var

    integer(c_int) function nc_def_var_chunking(ncid, varid, storage, chunksizesp) &
            bind(C, name="nc_def_var_chunking") result(code)
        integer(c_int), value :: ncid, varid, storage
        integer(c_size_t), intent(in) :: chunksizesp(*)
        integer(int64), allocatable :: lengths(:)
        integer :: i, rank

        code = c_code(fortio_variable_shape(int(ncid), int(varid) + 1, lengths), &
            MISSING_VARIABLE)
        if (code /= NC_NOERR) return
        rank = size(lengths)
        if (storage == NF90_CHUNKED) then
            code = c_code(nf90_def_var_chunking(int(ncid), int(varid) + 1, int(storage), &
                [(int(chunksizesp(rank - i + 1)), i = 1, rank)]), MISSING_VARIABLE)
        else
            code = c_code(nf90_def_var_chunking(int(ncid), int(varid) + 1, int(storage)), &
                MISSING_VARIABLE)
        end if
    end function nc_def_var_chunking

    integer(c_int) function nc_def_var_deflate(ncid, varid, shuffle, deflate, deflate_level) &
            bind(C, name="nc_def_var_deflate") result(code)
        integer(c_int), value :: ncid, varid, shuffle, deflate, deflate_level

        code = c_code(nf90_def_var_deflate(int(ncid), int(varid) + 1, int(shuffle), &
            int(deflate), int(deflate_level)), MISSING_VARIABLE)
    end function nc_def_var_deflate

    integer(c_int) function nc_inq_varid(ncid, name, varidp) bind(C, name="nc_inq_varid") &
            result(code)
        integer(c_int), value :: ncid
        character(kind=c_char), intent(in) :: name(*)
        integer(c_int), intent(out) :: varidp
        integer :: varid

        varidp = -1
        code = c_code(nf90_inq_varid(int(ncid), f_string(name), varid), MISSING_VARIABLE)
        if (code == NC_NOERR) varidp = int(varid - 1, c_int)
    end function nc_inq_varid

    integer(c_int) function nc_inq_varndims(ncid, varid, ndimsp) &
            bind(C, name="nc_inq_varndims") result(code)
        integer(c_int), value :: ncid, varid
        integer(c_int), intent(out) :: ndimsp
        integer(int64), allocatable :: lengths(:)

        code = c_code(fortio_variable_shape(int(ncid), int(varid) + 1, lengths), &
            MISSING_VARIABLE)
        ndimsp = int(size(lengths), c_int)
    end function nc_inq_varndims

    integer(c_int) function nc_inq_vardimid(ncid, varid, dimidsp) &
            bind(C, name="nc_inq_vardimid") result(code)
        integer(c_int), value :: ncid, varid
        integer(c_int), intent(out) :: dimidsp(*)
        integer, allocatable :: dimids(:)
        integer :: ndims, i

        code = c_code(nf90_inquire_variable(int(ncid), int(varid) + 1, ndims=ndims), &
            MISSING_VARIABLE)
        if (code /= NC_NOERR) return
        allocate(dimids(ndims))
        code = c_code(nf90_inquire_variable(int(ncid), int(varid) + 1, dimids=dimids), &
            MISSING_VARIABLE)
        if (code /= NC_NOERR) return
        do i = 1, ndims
            dimidsp(i) = int(dimids(ndims - i + 1) - 1, c_int)
        end do
    end function nc_inq_vardimid

    integer(c_int) function nc_put_att_text(ncid, varid, name, len, op) &
            bind(C, name="nc_put_att_text") result(code)
        integer(c_int), value :: ncid, varid
        character(kind=c_char), intent(in) :: name(*)
        integer(c_size_t), value :: len
        character(kind=c_char), intent(in) :: op(*)
        character(len=:), allocatable :: text
        integer(c_size_t) :: i

        allocate(character(len=len) :: text)
        do i = 1, len
            text(i:i) = op(i)
        end do
        code = c_code(nf90_put_att(int(ncid), f_varid(varid), f_string(name), text), &
            MISSING_ATTRIBUTE)
    end function nc_put_att_text

    integer(c_int) function nc_put_att_double(ncid, varid, name, xtype, len, op) &
            bind(C, name="nc_put_att_double") result(code)
        integer(c_int), value :: ncid, varid, xtype
        character(kind=c_char), intent(in) :: name(*)
        integer(c_size_t), value :: len
        real(c_double), intent(in) :: op(*)

        if (xtype /= NC_DOUBLE) then
            code = NC_EBADTYPE
            return
        end if
        code = c_code(nf90_put_att(int(ncid), f_varid(varid), f_string(name), &
            real(op(:len), real64)), MISSING_ATTRIBUTE)
    end function nc_put_att_double

    integer(c_int) function nc_get_att_double(ncid, varid, name, ip) &
            bind(C, name="nc_get_att_double") result(code)
        integer(c_int), value :: ncid, varid
        character(kind=c_char), intent(in) :: name(*)
        real(c_double), intent(out) :: ip(*)
        real(real64), allocatable :: values(:)
        integer :: length

        code = c_code(nf90_inquire_attribute(int(ncid), f_varid(varid), f_string(name), &
            len=length), MISSING_ATTRIBUTE)
        if (code /= NC_NOERR) return
        allocate(values(length))
        code = c_code(nf90_get_att(int(ncid), f_varid(varid), f_string(name), values), &
            MISSING_ATTRIBUTE)
        if (code == NC_NOERR) ip(:length) = values
    end function nc_get_att_double

    integer(c_int) function nc_put_var_double(ncid, varid, op) &
            bind(C, name="nc_put_var_double") result(code)
        integer(c_int), value :: ncid, varid
        type(c_ptr), value :: op
        real(c_double), pointer :: values(:)
        integer(int64), allocatable :: lengths(:)

        code = c_code(fortio_variable_shape(int(ncid), int(varid) + 1, lengths), &
            MISSING_VARIABLE)
        if (code /= NC_NOERR) return
        ! The C array in row-major order is the Fortran array of the reversed
        ! shape, element for element, so it is passed on flat.
        call c_f_pointer(op, values, [product(lengths)])
        if (size(lengths) == 0) then
            code = c_code(nf90_put_var(int(ncid), int(varid) + 1, values(1)), MISSING_VARIABLE)
        else
            code = c_code(nf90_put_var(int(ncid), int(varid) + 1, values), MISSING_VARIABLE)
        end if
    end function nc_put_var_double

    integer(c_int) function nc_get_var_double(ncid, varid, ip) &
            bind(C, name="nc_get_var_double") result(code)
        integer(c_int), value :: ncid, varid
        type(c_ptr), value :: ip
        real(c_double), pointer :: r1(:), r2(:, :), r3(:, :, :), r4(:, :, :, :)
        integer(int64), allocatable :: lengths(:)
        integer :: id
        integer(int64) :: n(4)

        id = int(varid) + 1
        code = c_code(fortio_variable_shape(int(ncid), id, lengths), MISSING_VARIABLE)
        if (code /= NC_NOERR) return
        n(:size(lengths)) = lengths(size(lengths):1:-1)
        select case (size(lengths))
        case (0)
            call c_f_pointer(ip, r1, [1])
            code = c_code(nf90_get_var(int(ncid), id, r1(1)), MISSING_VARIABLE)
        case (1)
            call c_f_pointer(ip, r1, n(:1))
            code = c_code(nf90_get_var(int(ncid), id, r1), MISSING_VARIABLE)
        case (2)
            call c_f_pointer(ip, r2, n(:2))
            code = c_code(nf90_get_var(int(ncid), id, r2), MISSING_VARIABLE)
        case (3)
            call c_f_pointer(ip, r3, n(:3))
            code = c_code(nf90_get_var(int(ncid), id, r3), MISSING_VARIABLE)
        case (4)
            call c_f_pointer(ip, r4, n(:4))
            code = c_code(nf90_get_var(int(ncid), id, r4), MISSING_VARIABLE)
        case default
            code = NC_ENOTBUILT
        end select
    end function nc_get_var_double

    integer(c_int) function nc_put_var_text(ncid, varid, op) &
            bind(C, name="nc_put_var_text") result(code)
        integer(c_int), value :: ncid, varid
        character(kind=c_char), intent(in) :: op(*)
        integer(int64), allocatable :: lengths(:)
        character(len=:), allocatable :: text
        integer(int64) :: i

        code = c_code(fortio_variable_shape(int(ncid), int(varid) + 1, lengths), &
            MISSING_VARIABLE)
        if (code /= NC_NOERR) return
        allocate(character(len=product(lengths)) :: text)
        do i = 1, len(text, int64)
            text(i:i) = op(i)
        end do
        code = c_code(nf90_put_var(int(ncid), int(varid) + 1, text), MISSING_VARIABLE)
    end function nc_put_var_text

    integer(c_int) function nc_get_var_text(ncid, varid, ip) &
            bind(C, name="nc_get_var_text") result(code)
        integer(c_int), value :: ncid, varid
        character(kind=c_char), intent(out) :: ip(*)
        integer(int64), allocatable :: lengths(:)
        character(len=:), allocatable :: text
        integer(int64) :: i

        code = c_code(fortio_variable_shape(int(ncid), int(varid) + 1, lengths), &
            MISSING_VARIABLE)
        if (code /= NC_NOERR) return
        allocate(character(len=product(lengths)) :: text)
        code = c_code(nf90_get_var(int(ncid), int(varid) + 1, text), MISSING_VARIABLE)
        if (code /= NC_NOERR) return
        do i = 1, len(text, int64)
            ip(i) = text(i:i)
        end do
    end function nc_get_var_text

    integer(c_int) function nc_inq_grp_full_ncid(ncid, full_name, grp_ncid) &
            bind(C, name="nc_inq_grp_full_ncid") result(code)
        integer(c_int), value :: ncid
        character(kind=c_char), intent(in) :: full_name(*)
        integer(c_int), intent(out) :: grp_ncid
        character(len=:), allocatable :: path, name
        integer :: group, next, cut

        grp_ncid = -1
        group = fortio_root_ncid(int(ncid))
        if (group < 0) then
            code = NC_EBADID
            return
        end if
        ! A full name such as /a/b starts at the root group of the file.
        path = f_string(full_name)
        do while (len(path) > 0)
            if (path(1:1) == "/") then
                path = path(2:)
                cycle
            end if
            cut = index(path, "/")
            if (cut == 0) then
                name = path
                path = ""
            else
                name = path(:cut - 1)
                path = path(cut + 1:)
            end if
            code = c_code(nf90_inq_ncid(group, name, next), MISSING_GROUP)
            if (code /= NC_NOERR) return
            group = next
        end do
        grp_ncid = int(group, c_int)
        code = NC_NOERR
    end function nc_inq_grp_full_ncid

    integer(c_int) function nc_inq_attlen(ncid, varid, name, lenp) &
            bind(C, name="nc_inq_attlen") result(code)
        integer(c_int), value :: ncid, varid
        character(kind=c_char), intent(in) :: name(*)
        integer(c_size_t), intent(out) :: lenp
        integer :: length

        lenp = 0
        code = c_code(nf90_inquire_attribute(int(ncid), f_varid(varid), f_string(name), &
            len=length), MISSING_ATTRIBUTE)
        if (code == NC_NOERR) lenp = int(length, c_size_t)
    end function nc_inq_attlen

    !> The characters of a text attribute, without a terminating NUL.
    integer(c_int) function nc_get_att_text(ncid, varid, name, ip) &
            bind(C, name="nc_get_att_text") result(code)
        integer(c_int), value :: ncid, varid
        character(kind=c_char), intent(in) :: name(*)
        character(kind=c_char), intent(out) :: ip(*)
        character(len=:), allocatable :: text
        integer :: length, i

        code = c_code(nf90_inquire_attribute(int(ncid), f_varid(varid), f_string(name), &
            len=length), MISSING_ATTRIBUTE)
        if (code /= NC_NOERR) return
        allocate(character(len=length) :: text)
        code = c_code(nf90_get_att(int(ncid), f_varid(varid), f_string(name), text), &
            MISSING_ATTRIBUTE)
        if (code /= NC_NOERR) return
        do i = 1, length
            ip(i) = text(i:i)
        end do
    end function nc_get_att_text

    integer(c_int) function nc_get_att_int(ncid, varid, name, ip) &
            bind(C, name="nc_get_att_int") result(code)
        integer(c_int), value :: ncid, varid
        character(kind=c_char), intent(in) :: name(*)
        integer(c_int), intent(out) :: ip(*)
        integer(int32), allocatable :: values(:)
        integer :: length

        code = c_code(nf90_inquire_attribute(int(ncid), f_varid(varid), f_string(name), &
            len=length), MISSING_ATTRIBUTE)
        if (code /= NC_NOERR) return
        allocate(values(length))
        code = c_code(nf90_get_att(int(ncid), f_varid(varid), f_string(name), values), &
            MISSING_ATTRIBUTE)
        if (code == NC_NOERR) ip(:length) = values
    end function nc_get_att_int

    integer(c_int) function nc_get_vara_double(ncid, varid, startp, countp, ip) &
            bind(C, name="nc_get_vara_double") result(code)
        integer(c_int), value :: ncid, varid
        integer(c_size_t), intent(in) :: startp(*), countp(*)
        real(c_double), intent(out) :: ip(*)
        real(real64), allocatable :: values(:)

        code = hyperslab(ncid, varid, startp, countp, values)
        if (code == NC_NOERR) ip(:size(values)) = values
    end function nc_get_vara_double

    integer(c_int) function nc_get_vara_int(ncid, varid, startp, countp, ip) &
            bind(C, name="nc_get_vara_int") result(code)
        integer(c_int), value :: ncid, varid
        integer(c_size_t), intent(in) :: startp(*), countp(*)
        integer(c_int), intent(out) :: ip(*)
        real(real64), allocatable :: values(:)

        code = hyperslab(ncid, varid, startp, countp, values)
        if (code /= NC_NOERR) return
        if (any(values /= anint(values)) .or. any(abs(values) > real(huge(ip(1)), real64))) then
            code = NC_ERANGE
            return
        end if
        ip(:size(values)) = int(values, c_int)
    end function nc_get_vara_int

    !> The block start(:) to start(:) + count(:) - 1 (0-based, C order) of a
    !> numeric variable, in C order.
    integer(c_int) function hyperslab(ncid, varid, startp, countp, slab) result(code)
        integer(c_int), intent(in) :: ncid, varid
        integer(c_size_t), intent(in) :: startp(*), countp(*)
        real(real64), allocatable, intent(out) :: slab(:)
        real(real64), allocatable :: values(:)
        integer(int64), allocatable :: lengths(:), stride(:), index(:)
        integer(int64) :: k, offset
        integer :: rank, d

        allocate(slab(0))
        code = c_code(fortio_variable_shape(int(ncid), int(varid) + 1, lengths), &
            MISSING_VARIABLE)
        if (code /= NC_NOERR) return
        rank = size(lengths)
        do d = 1, rank
            if (countp(d) > 0 .and. startp(d) + countp(d) > lengths(d)) then
                code = NC_EINVAL
                return
            end if
        end do
        code = c_code(fortio_get_var_flat(int(ncid), int(varid) + 1, values), MISSING_VARIABLE)
        if (code /= NC_NOERR) return
        if (rank == 0) then
            slab = values
            return
        end if
        allocate(stride(rank), index(rank))
        stride(rank) = 1
        do d = rank - 1, 1, -1
            stride(d) = stride(d + 1)*lengths(d + 1)
        end do
        deallocate(slab)
        allocate(slab(product(int(countp(:rank), int64))))
        if (size(slab) == 0) return
        index = 0
        do k = 1, size(slab, kind=int64)
            offset = sum((int(startp(:rank), int64) + index)*stride) + 1
            slab(k) = values(offset)
            ! Advance the last (fastest) index first, as C order does.
            do d = rank, 1, -1
                index(d) = index(d) + 1
                if (index(d) < countp(d)) exit
                index(d) = 0
            end do
        end do
    end function hyperslab

    !> netCDF-C's code for a fortio status. Fortio reports every missing
    !> object alike; `missing` says which kind the caller looked up.
    integer(c_int) function c_code(status, missing) result(code)
        integer, intent(in) :: status, missing

        if (status == NF90_NOERR) then
            code = NC_NOERR
        else if (status == NF90_EBADID) then
            code = NC_EBADID
        else if (status == NF90_ENOTVAR) then
            select case (missing)
            case (MISSING_DIMENSION)
                code = NC_EBADDIM
            case (MISSING_ATTRIBUTE)
                code = NC_ENOTATT
            case (MISSING_GROUP)
                code = NC_ENOGRP
            case default
                code = NC_ENOTVAR
            end select
        else if (status == NF90_ENOTSUPPORT) then
            code = NC_ENOTBUILT
        else if (status == NF90_EINVAL) then
            code = NC_EINVAL
        else if (status == NF90_EEXIST) then
            code = NC_EEXIST
        else if (status == NF90_ERANGE) then
            code = NC_ERANGE
        else
            code = NC_EIO
        end if
    end function c_code

    !> The Fortran variable id of a C variable id; NC_GLOBAL stays global.
    pure integer function f_varid(varid)
        integer(c_int), intent(in) :: varid

        f_varid = int(varid) + 1
        if (varid == NC_GLOBAL) f_varid = NF90_GLOBAL
    end function f_varid

    function f_string(text) result(string)
        character(kind=c_char), intent(in) :: text(*)
        character(len=:), allocatable :: string
        integer :: n

        n = 0
        do while (text(n + 1) /= c_null_char)
            n = n + 1
        end do
        allocate(character(len=n) :: string)
        string = transfer(text(:n), string)
    end function f_string

end module fortio_netcdf_c
