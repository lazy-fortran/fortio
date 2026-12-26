!> The shuffle filter of HDF5: the bytes of the elements grouped by significance.
module fortio_shuffle
    use, intrinsic :: iso_fortran_env, only: int8, int64
    implicit none
    private

    public :: shuffle, unshuffle

contains

    !> Byte 1 of all elements of `width` bytes, then byte 2 of all, and so on.
    subroutine shuffle(input, width, output)
        integer(int8), intent(in), contiguous :: input(:)
        integer, intent(in) :: width
        integer(int8), intent(inout), contiguous :: output(:)

        select case (width)
        case (4)
            call shuffle_4(input, size(input, kind=int64) / 4, output)
        case (8)
            call shuffle_8(input, size(input, kind=int64) / 8, output)
        case default
            call shuffle_any(input, width, size(input, kind=int64) / width, output)
        end select
    end subroutine shuffle

    subroutine unshuffle(input, width, output)
        integer(int8), intent(in), contiguous :: input(:)
        integer, intent(in) :: width
        integer(int8), intent(inout), contiguous :: output(:)

        select case (width)
        case (4)
            call unshuffle_4(input, size(input, kind=int64) / 4, output)
        case (8)
            call unshuffle_8(input, size(input, kind=int64) / 8, output)
        case default
            call unshuffle_any(input, width, size(input, kind=int64) / width, output)
        end select
    end subroutine unshuffle

    ! The element width is a constant in the usual cases so that the compiler vectorizes.

    subroutine shuffle_4(elements, n, planes)
        integer(int64), intent(in) :: n
        integer(int8), intent(in) :: elements(4, n)
        integer(int8), intent(inout) :: planes(n, 4)
        integer(int64) :: i

        do i = 1, n
            planes(i, :) = elements(:, i)
        end do
    end subroutine shuffle_4

    subroutine shuffle_8(elements, n, planes)
        integer(int64), intent(in) :: n
        integer(int8), intent(in) :: elements(8, n)
        integer(int8), intent(inout) :: planes(n, 8)
        integer(int64) :: i

        do i = 1, n
            planes(i, :) = elements(:, i)
        end do
    end subroutine shuffle_8

    subroutine shuffle_any(elements, width, n, planes)
        integer, intent(in) :: width
        integer(int64), intent(in) :: n
        integer(int8), intent(in) :: elements(width, n)
        integer(int8), intent(inout) :: planes(n, width)
        integer :: byte

        do byte = 1, width
            planes(:, byte) = elements(byte, :)
        end do
    end subroutine shuffle_any

    subroutine unshuffle_4(planes, n, elements)
        integer(int64), intent(in) :: n
        integer(int8), intent(in) :: planes(n, 4)
        integer(int8), intent(inout) :: elements(4, n)
        integer(int64) :: i

        do i = 1, n
            elements(:, i) = planes(i, :)
        end do
    end subroutine unshuffle_4

    subroutine unshuffle_8(planes, n, elements)
        integer(int64), intent(in) :: n
        integer(int8), intent(in) :: planes(n, 8)
        integer(int8), intent(inout) :: elements(8, n)
        integer(int64) :: i

        do i = 1, n
            elements(:, i) = planes(i, :)
        end do
    end subroutine unshuffle_8

    subroutine unshuffle_any(planes, width, n, elements)
        integer, intent(in) :: width
        integer(int64), intent(in) :: n
        integer(int8), intent(in) :: planes(n, width)
        integer(int8), intent(inout) :: elements(width, n)
        integer :: byte

        do byte = 1, width
            elements(byte, :) = planes(:, byte)
        end do
    end subroutine unshuffle_any

end module fortio_shuffle
