!> Best time of several repetitions of single netCDF operations, each on data of a typical
!> shape. Built against fortio and against netCDF-Fortran; compare_operations.py compares
!> the two.
program netcdf_operations
    use, intrinsic :: iso_fortran_env, only: dp => real64, int64
    use netcdf
    implicit none

    integer, parameter :: NX = 128, NY = 128, NZ = 512, REPEAT = 5
    integer, parameter :: VARIABLES = 400, SLABS = 200
    character(512) :: path
    real(dp), allocatable :: field(:, :, :), back(:, :, :)
    integer :: k

    call get_command_argument(1, path)
    if (len_trim(path) == 0) path = 'netcdf-operations.nc'
    allocate (field(NX, NY, NZ), back(NX, NY, NZ))
    do k = 1, NZ
        field(:, :, k) = smooth(k)
    end do

    call whole('classic', NF90_CLOBBER, 0, 1)
    call whole('contiguous', ior(NF90_CLOBBER, NF90_NETCDF4), 0, 1)
    call whole('one chunk, level 1', ior(NF90_CLOBBER, NF90_NETCDF4), 1, 1)
    call whole('one chunk, level 4', ior(NF90_CLOBBER, NF90_NETCDF4), 4, 1)
    call whole('32 chunks, level 4', ior(NF90_CLOBBER, NF90_NETCDF4), 4, 32)
    call small_variables('400 small variables, classic', NF90_CLOBBER)
    call small_variables('400 small variables, netCDF-4', ior(NF90_CLOBBER, NF90_NETCDF4))
    call planes('planes one by one, classic', NF90_CLOBBER, 0, 1)
    call planes('planes one by one, contiguous', ior(NF90_CLOBBER, NF90_NETCDF4), 0, 1)
    call planes('planes one by one, 32 chunks', ior(NF90_CLOBBER, NF90_NETCDF4), 4, 32)

contains

    !> A field as in an equilibrium or a density with a small irregular part.
    function smooth(k) result(plane)
        integer, intent(in) :: k
        real(dp) :: plane(NX, NY)
        integer :: i, j

        do j = 1, NY
            do i = 1, NX
                plane(i, j) = sin(0.05_dp*i)*cos(0.07_dp*j + 0.01_dp*k) &
                              + 1.0e-6_dp*sin(real(i*j, dp)*k)
            end do
        end do
    end function smooth

    subroutine whole(name, mode, level, chunks)
        character(*), intent(in) :: name
        integer, intent(in) :: mode, level, chunks
        integer :: ncid, var, i
        integer(int64) :: start
        real(dp) :: writing, reading

        writing = huge(1.0_dp)
        reading = huge(1.0_dp)
        do i = 1, REPEAT
            start = ticks()
            call define(mode, level, chunks, ncid, var)
            if (ncid < 0) then
                print '(a)', name//' | unsupported'
                return
            end if
            call check(nf90_put_var(ncid, var, field))
            call check(nf90_close(ncid))
            writing = min(writing, seconds_since(start))
            back = 0.0_dp
            start = ticks()
            call check(nf90_open(trim(path), NF90_NOWRITE, ncid))
            call check(nf90_inq_varid(ncid, 'field', var))
            call check(nf90_get_var(ncid, var, back))
            call check(nf90_close(ncid))
            reading = min(reading, seconds_since(start))
            if (any(back /= field)) error stop 'the data read differ'
        end do
        call report(name//', write', writing)
        call report(name//', read', reading)
    end subroutine whole

    !> Planes written one after the other and then read in another order.
    subroutine planes(name, mode, level, chunks)
        character(*), intent(in) :: name
        integer, intent(in) :: mode, level, chunks
        integer :: ncid, var, i, k, at
        integer(int64) :: start
        real(dp) :: writing, reading, plane(NX*NY)

        writing = huge(1.0_dp)
        reading = huge(1.0_dp)
        do i = 1, REPEAT
            start = ticks()
            call define(mode, level, chunks, ncid, var)
            if (ncid < 0) then
                print '(a)', name//' | unsupported'
                return
            end if
            do k = 1, NZ
                plane = reshape(field(:, :, k), shape(plane))
                call check(nf90_put_var(ncid, var, plane, start=[1, 1, k], &
                                        count=[NX, NY, 1]))
            end do
            call check(nf90_close(ncid))
            writing = min(writing, seconds_since(start))
            start = ticks()
            call check(nf90_open(trim(path), NF90_NOWRITE, ncid))
            call check(nf90_inq_varid(ncid, 'field', var))
            do k = 1, SLABS
                at = 1 + modulo(k*197, NZ)
                call check(nf90_get_var(ncid, var, plane, start=[1, 1, at], &
                                        count=[NX, NY, 1]))
                if (plane(3 + 4*NX) /= field(3, 5, at)) error stop 'the plane read differs'
            end do
            call check(nf90_close(ncid))
            reading = min(reading, seconds_since(start))
        end do
        call report(name//', write', writing)
        call report(name//', read', reading)
    end subroutine planes

    subroutine small_variables(name, mode)
        character(*), intent(in) :: name
        integer, intent(in) :: mode
        integer :: ncid, dim, i, j, var(VARIABLES)
        integer(int64) :: start
        real(dp) :: writing, reading, values(100)
        character(32) :: units

        writing = huge(1.0_dp)
        reading = huge(1.0_dp)
        do i = 1, REPEAT
            start = ticks()
            call check(nf90_create(trim(path), mode, ncid))
            call check(nf90_def_dim(ncid, 'radius', 100, dim))
            do j = 1, VARIABLES
                call check(nf90_def_var(ncid, 'v'//digits(j), NF90_DOUBLE, [dim], var(j)))
                call check(nf90_put_att(ncid, var(j), 'units', 'm/s'))
            end do
            call check(nf90_enddef(ncid))
            do j = 1, VARIABLES
                call check(nf90_put_var(ncid, var(j), field(1:100, 1, j)))
            end do
            call check(nf90_close(ncid))
            writing = min(writing, seconds_since(start))
            start = ticks()
            call check(nf90_open(trim(path), NF90_NOWRITE, ncid))
            do j = 1, VARIABLES
                call check(nf90_inq_varid(ncid, 'v'//digits(j), var(j)))
                call check(nf90_get_att(ncid, var(j), 'units', units))
                call check(nf90_get_var(ncid, var(j), values))
                if (any(values /= field(1:100, 1, j))) error stop 'a variable differs'
            end do
            call check(nf90_close(ncid))
            reading = min(reading, seconds_since(start))
        end do
        call report(name//', write', writing)
        call report(name//', read', reading)
    end subroutine small_variables

    !> New file with one field of NZ planes. ncid = -1 if the layout is not supported.
    subroutine define(mode, level, chunks, ncid, var)
        integer, intent(in) :: mode, level, chunks
        integer, intent(out) :: ncid, var
        integer :: dims(3), status

        call check(nf90_create(trim(path), mode, ncid))
        call check(nf90_def_dim(ncid, 'x', NX, dims(1)))
        call check(nf90_def_dim(ncid, 'y', NY, dims(2)))
        call check(nf90_def_dim(ncid, 'z', NZ, dims(3)))
        call check(nf90_def_var(ncid, 'field', NF90_DOUBLE, dims, var))
        if (level > 0) then
            status = nf90_def_var_chunking(ncid, var, NF90_CHUNKED, [NX, NY, NZ/chunks])
            if (status /= NF90_NOERR) then
                status = nf90_close(ncid)
                ncid = -1
                return
            end if
            call check(nf90_def_var_deflate(ncid, var, 1, 1, level))
        end if
        call check(nf90_enddef(ncid))
    end subroutine define

    function digits(i) result(text)
        integer, intent(in) :: i
        character(4) :: text

        write (text, '(i4.4)') i
    end function digits

    integer(int64) function ticks()
        call system_clock(ticks)
    end function ticks

    real(dp) function seconds_since(start) result(seconds)
        integer(int64), intent(in) :: start
        integer(int64) :: now, rate

        call system_clock(now, rate)
        seconds = real(now - start, dp)/rate
    end function seconds_since

    subroutine report(name, seconds)
        character(*), intent(in) :: name
        real(dp), intent(in) :: seconds

        print '(a,es12.4)', name//' | ', seconds
    end subroutine report

    subroutine check(status)
        integer, intent(in) :: status

        if (status /= NF90_NOERR) error stop 'netCDF call failed'
    end subroutine check
end program netcdf_operations
