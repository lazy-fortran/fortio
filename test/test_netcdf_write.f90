program test_netcdf_write
    ! Boxes, chunk grids, fill values and definitions after data. The values follow
    ! rules that verify_netcdf_write.py knows, which reads the files with netCDF-C.
    use, intrinsic :: iso_fortran_env, only: int8, int32, real64
    use netcdf
    implicit none

    integer, parameter :: NX = 61, NY = 50, NZ = 40
    character(len=512) :: chunked, classic, verifier
    real(real64) :: field(NX, NY, NZ)
    integer(int32) :: counts(NX, NY, NZ)
    integer :: i, j, k, exit_code

    call get_command_argument(1, chunked)
    call get_command_argument(2, classic)
    call get_command_argument(3, verifier)
    if (len_trim(chunked) == 0) chunked = "fortio-write.nc"
    if (len_trim(classic) == 0) classic = "fortio-write-classic.nc"
    if (len_trim(verifier) == 0) verifier = "test/fixtures/verify_netcdf_write.py"
    do k = 1, NZ
        do j = 1, NY
            do i = 1, NX
                field(i, j, k) = i + 100 * j + 10000 * k + 0.5_real64
                counts(i, j, k) = i + 100 * j + 10000 * k
            end do
        end do
    end do
    call write_netcdf4(trim(chunked))
    call write_classic(trim(classic))
    call execute_command_line("python3 " // trim(verifier) // " " // trim(chunked) // " " // &
        trim(classic), exitstat=exit_code)
    if (exit_code /= 0) error stop "netCDF-C reads other values"

contains

    subroutine check(code)
        integer, intent(in) :: code

        if (code /= NF90_NOERR) error stop trim(nf90_strerror(code))
    end subroutine check

    subroutine write_netcdf4(path)
        character(len=*), intent(in) :: path
        integer :: ncid, dims(3), planes, blocks, plain, whole, partial, shuffled, default, point
        integer :: untouched, bytes

        call check(nf90_create(path, ior(NF90_CLOBBER, NF90_NETCDF4), ncid))
        call check(nf90_def_dim(ncid, "x", NX, dims(1)))
        call check(nf90_def_dim(ncid, "y", NY, dims(2)))
        call check(nf90_def_dim(ncid, "z", NZ, dims(3)))
        call define(ncid, dims, "planes", NF90_DOUBLE, planes, [16, 50, 7], 4)
        call define(ncid, dims, "blocks", NF90_INT, blocks, [20, 11, 9], 1)
        call define(ncid, dims, "plain", NF90_DOUBLE, plain, [30, 30, 30], -1)
        call define(ncid, dims, "whole", NF90_DOUBLE, whole, [NX, NY, NZ], 1)
        call define(ncid, dims, "partial", NF90_INT, partial, [10, 10, 10], 2)
        call check(nf90_put_att(ncid, partial, "_FillValue", [-7_int32]))
        call check(nf90_def_var(ncid, "shuffled", NF90_DOUBLE, dims, shuffled))
        call check(nf90_def_var_deflate(ncid, shuffled, 1, 0, 0))
        call check(nf90_def_var(ncid, "default", NF90_DOUBLE, dims, default))
        call check(nf90_def_var_deflate(ncid, default, 1, 1, 1))
        call check(nf90_def_var(ncid, "point", NF90_DOUBLE, dims(:2), point))
        call check(nf90_def_var(ncid, "untouched", NF90_INT, dims(:1), untouched))
        call check(nf90_def_var(ncid, "bytes", NF90_BYTE, dims(:2), bytes))
        call check(nf90_enddef(ncid))

        do k = 1, NZ
            call check(nf90_put_var(ncid, planes, field(:, :, k), start=[1, 1, k]))
            call check(nf90_put_var(ncid, shuffled, field(:, :, k), start=[1, 1, k]))
        end do
        ! A value in a chunk that is in the file already.
        call check(nf90_put_var(ncid, planes, 0.0_real64, start=[5, 6, 3]))
        call check(nf90_put_var(ncid, planes, field(5, 6, 3), start=[5, 6, 3]))
        ! Against the order of the file, in boxes that share no edge with the chunks.
        do k = NZ, 1, -13
            do i = 1, NX, 17
                associate (nk => min(13, k), ni => min(17, NX - i + 1))
                    call check(nf90_put_var(ncid, blocks, &
                        counts(i:i + ni - 1, :, k - nk + 1:k), start=[i, 1, k - nk + 1], &
                        count=[ni, NY, nk]))
                    call check(nf90_put_var(ncid, plain, &
                        field(i:i + ni - 1, :, k - nk + 1:k), start=[i, 1, k - nk + 1], &
                        count=[ni, NY, nk]))
                end associate
            end do
        end do
        call check(nf90_put_var(ncid, whole, field))
        call check(nf90_put_var(ncid, default, field))
        call check(nf90_put_var(ncid, partial, counts(5:12, 5:12, 5:12), start=[5, 5, 5]))
        call check(nf90_put_var(ncid, partial, counts(8:9, 5:6, 5), start=[8, 5, 5]))
        call check(nf90_put_var(ncid, point, 2.5_real64, start=[3, 4]))
        call check(nf90_put_var(ncid, bytes, int(mod(counts(:, :, 1), 100), int8)))
        if (nf90_put_var(ncid, plain, field(:, :, 1), start=[1, 1, NZ + 1]) /= NF90_EINVAL) &
            error stop "a box outside the variable was taken"
        if (nf90_def_var_chunking(ncid, plain, NF90_CONTIGUOUS) == NF90_NOERR) &
            error stop "chunks changed after the first values"
        call check(nf90_close(ncid))
    end subroutine write_netcdf4

    subroutine define(ncid, dims, name, type_code, varid, chunk, level)
        integer, intent(in) :: ncid, dims(3), type_code, chunk(3), level
        character(len=*), intent(in) :: name
        integer, intent(out) :: varid

        call check(nf90_def_var(ncid, name, type_code, dims, varid))
        call check(nf90_def_var_chunking(ncid, varid, NF90_CHUNKED, chunk))
        if (level >= 0) call check(nf90_def_var_deflate(ncid, varid, 1, 1, level))
    end subroutine define

    subroutine write_classic(path)
        character(len=*), intent(in) :: path
        integer :: ncid, dims(3), planes, hole, bytes, text, added, w, late

        call check(nf90_create(path, NF90_CLOBBER, ncid))
        call check(nf90_def_dim(ncid, "x", NX, dims(1)))
        call check(nf90_def_dim(ncid, "y", NY, dims(2)))
        call check(nf90_def_dim(ncid, "z", NZ, dims(3)))
        call check(nf90_def_var(ncid, "bytes", NF90_BYTE, dims(:2), bytes))
        call check(nf90_def_var(ncid, "planes", NF90_DOUBLE, dims, planes))
        call check(nf90_def_var(ncid, "hole", NF90_INT, dims, hole))
        call check(nf90_def_var(ncid, "text", NF90_CHAR, dims(1), text))
        call check(nf90_enddef(ncid))
        call check(nf90_put_var(ncid, bytes, int(mod(counts(:, :, 1), 100), int8)))
        do k = 1, NZ / 2
            call check(nf90_put_var(ncid, planes, field(:, :, k), start=[1, 1, k]))
        end do
        call check(nf90_put_var(ncid, hole, counts(5:12, 5:12, 5:12), start=[5, 5, 5]))
        call check(nf90_put_var(ncid, text, "short"))
        ! The header grows, so that all values move.
        call check(nf90_redef(ncid))
        call check(nf90_put_att(ncid, planes, "comment", repeat("long ", 200)))
        call check(nf90_def_dim(ncid, "w", 3, w))
        call check(nf90_def_var(ncid, "added", NF90_INT, [w], added))
        call check(nf90_def_var(ncid, "late", NF90_DOUBLE, varid=late))
        call check(nf90_enddef(ncid))
        do k = NZ / 2 + 1, NZ
            call check(nf90_put_var(ncid, planes, field(:, :, k), start=[1, 1, k]))
        end do
        call check(nf90_put_var(ncid, added, [7, 8, 9]))
        call check(nf90_put_var(ncid, late, -1.25_real64))
        call check(nf90_close(ncid))
    end subroutine write_classic

end program test_netcdf_write
