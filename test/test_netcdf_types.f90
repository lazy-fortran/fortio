!> Files that ncgen wrote from CDL: every number type, records, slices of lower rank
!> and the order of the variables.
program test_netcdf_types
    use, intrinsic :: iso_fortran_env, only: int32, real64
    use netcdf
    implicit none

    character(len=512) :: prefix, fixtures
    integer :: ncid, varid

    call get_command_argument(1, prefix)
    if (len_trim(prefix) == 0) prefix = "build/types"
    call get_command_argument(2, fixtures)
    if (len_trim(fixtures) == 0) fixtures = "test/fixtures"
    call generate("classic", "types")
    call check_common()
    call generate("nc4", "types")
    call check_common()
    call generate("nc4", "types4")
    call check_netcdf4()

contains

    subroutine generate(kind, name)
        character(len=*), intent(in) :: kind, name
        character(len=:), allocatable :: path
        integer :: code

        path = trim(prefix) // "-" // name // "-" // kind // ".nc"
        call execute_command_line("ncgen -k " // kind // " -o " // path // " " // &
            trim(fixtures) // "/" // name // ".cdl", exitstat=code)
        if (code /= 0) error stop "ncgen failed"
        call expect(nf90_open(path, NF90_NOWRITE, ncid) == NF90_NOERR, "open")
    end subroutine generate

    subroutine check_common()
        character(len=1), parameter :: names(6) = ["x", "f", "r", "v", "q", "h"]
        integer, parameter :: types(6) = &
            [NF90_DOUBLE, NF90_FLOAT, NF90_INT, NF90_DOUBLE, NF90_BYTE, NF90_SHORT]
        integer, parameter :: ranks(6) = [1, 2, 2, 1, 1, 2]
        character(len=16) :: name
        character(len=4) :: text
        real(real64) :: row(3), table(3, 2), times(2), number
        integer(int32) :: pair(2), whole
        integer :: i, xtype, rank, length

        do i = 1, size(names)
            call expect(nf90_inquire_variable(ncid, i, name=name, xtype=xtype, ndims=rank) &
                == NF90_NOERR, "inquire")
            call expect(name == names(i) .and. xtype == types(i) .and. rank == ranks(i), &
                "variable " // names(i))
        end do
        call expect(nf90_inq_varid(ncid, "f", varid) == NF90_NOERR, "f")
        call expect(nf90_get_var(ncid, varid, table) == NF90_NOERR, "read f")
        call expect(all(table == reshape([1, 2, 3, 4, 5, 6], [3, 2])), "values of f")
        call expect(nf90_get_var(ncid, varid, row, start=[1, 2]) == NF90_NOERR, "row of f")
        call expect(all(row == [4, 5, 6]), "values of a row")
        call expect(nf90_get_var(ncid, varid, row, start=[1, 3]) == NF90_EINVAL, &
            "row beyond the variable")
        call expect(nf90_get_att(ncid, varid, "_FillValue", number) == NF90_NOERR, "fill")
        call expect(number == 9, "fill value")
        call expect(nf90_get_att(ncid, varid, "s", pair) == NF90_NOERR, "short attribute")
        call expect(all(pair == [1, -2]), "short values")
        call expect(nf90_get_att(ncid, varid, "b", whole) == NF90_NOERR, "byte attribute")
        call expect(whole == -3, "byte value")
        call expect(nf90_inquire_attribute(ncid, varid, "s", xtype=xtype, len=length) &
            == NF90_NOERR, "inquire attribute")
        call expect(xtype == NF90_SHORT .and. length == 2, "type of an attribute")
        call expect(nf90_inquire_attribute(ncid, varid, "_FillValue", xtype=xtype) &
            == NF90_NOERR, "inquire fill")
        call expect(xtype == NF90_FLOAT, "type of the fill value")
        call expect(nf90_get_att(ncid, varid, "d", number) == NF90_NOERR, "double attribute")
        call expect(number == 1.5_real64, "double value")
        call expect(nf90_get_att(ncid, varid, "empty", text) == NF90_NOERR, "empty text")
        call expect(verify(text, " " // achar(0)) == 0, "value of the empty text")

        ! Two records of four interleaved variables.
        call expect(nf90_inq_varid(ncid, "r", varid) == NF90_NOERR, "r")
        call expect(nf90_get_var(ncid, varid, table) == NF90_NOERR, "read r")
        call expect(all(table == reshape([1, 2, 3, 4, 5, 6], [3, 2])), "values of r")
        call expect(nf90_inq_varid(ncid, "h", varid) == NF90_NOERR, "h")
        call expect(nf90_get_var(ncid, varid, table) == NF90_NOERR, "read h")
        call expect(all(table == reshape([7, 8, 9, 10, 11, -12], [3, 2])), "values of h")
        call expect(nf90_get_var(ncid, varid, pair, start=[2, 1], count=[1, 2]) &
            == NF90_NOERR, "column of h")
        call expect(all(pair == [8, 11]), "values of a column")
        call expect(nf90_inq_varid(ncid, "v", varid) == NF90_NOERR, "v")
        call expect(nf90_get_var(ncid, varid, times) == NF90_NOERR, "read v")
        call expect(all(times == [1, 2]), "values of v")
        call expect(nf90_inq_varid(ncid, "q", varid) == NF90_NOERR, "q")
        call expect(nf90_get_var(ncid, varid, times) == NF90_NOERR, "read q")
        call expect(all(times == [1, -2]), "values of q")
        call expect(nf90_close(ncid) == NF90_NOERR, "close")
    end subroutine check_common

    subroutine check_netcdf4()
        character(len=4), parameter :: names(5) = ["ub  ", "us  ", "ui  ", "i8  ", "name"]
        integer, parameter :: types(5) = &
            [NF90_UBYTE, NF90_USHORT, NF90_UINT, NF90_INT64, NF90_STRING]
        real(real64), parameter :: last(4) = [255.0_real64, 65535.0_real64, &
            4294967295.0_real64, -9007199254740992.0_real64]
        character(len=16) :: name
        real(real64) :: row(3)
        integer(int32) :: whole(3)
        integer :: i, xtype, group

        do i = 1, size(names)
            call expect(nf90_inquire_variable(ncid, i, name=name, xtype=xtype) &
                == NF90_NOERR, "inquire")
            call expect(name == names(i) .and. xtype == types(i), "variable " // names(i))
            if (xtype == NF90_STRING) cycle
            call expect(nf90_get_var(ncid, i, row) == NF90_NOERR, "read " // names(i))
            call expect(all(row == [1.0_real64, 2.0_real64, last(i)]), "values of " // names(i))
        end do
        call expect(nf90_get_var(ncid, 1, whole) == NF90_NOERR, "whole numbers")
        call expect(all(whole == [1, 2, 255]), "values of the whole numbers")
        call expect(nf90_get_var(ncid, 3, whole) == NF90_ERANGE, "too large whole number")
        call expect(nf90_get_var(ncid, 5, row) /= NF90_NOERR, "text read as numbers")
        call expect(nf90_inq_ncid(ncid, "g", group) == NF90_NOERR, "group")
        call expect(nf90_inq_varid(group, "z", varid) == NF90_NOERR, "variable of the group")
        call expect(nf90_get_var(group, varid, row) == NF90_NOERR, "read z")
        call expect(all(row == [1, 2, 3]), "values of z")
        call expect(nf90_close(ncid) == NF90_NOERR, "close")
    end subroutine check_netcdf4

    subroutine expect(holds, what)
        logical, intent(in) :: holds
        character(len=*), intent(in) :: what

        if (holds) return
        print *, "failed: ", what
        error stop 1
    end subroutine expect

end program test_netcdf_types
