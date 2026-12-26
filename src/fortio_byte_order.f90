!> The byte order of numbers in files.
module fortio_byte_order
    use, intrinsic :: iso_fortran_env, only: int8, int32, int64
    implicit none
    private

    public :: exchange, native_order

contains

    !> Whether the byte order `little_endian` is that of this machine.
    pure logical function native_order(little_endian)
        logical, intent(in) :: little_endian

        native_order = little_endian .eqv. (transfer(1_int32, 1_int8) == 1_int8)
    end function native_order

    !> The bytes of every element of `width` bytes in reverse order.
    subroutine exchange(source, width, target)
        integer(int8), intent(in), contiguous :: source(:)
        integer, intent(in) :: width
        integer(int8), intent(inout), contiguous :: target(:)
        integer(int64) :: n, i

        n = size(source, kind=int64) / width
        ! Compilers recognize the exchange of a whole number in these three.
        select case (width)
        case (2)
            call exchange_2(source, n, target)
        case (4)
            call exchange_4(source, n, target)
        case (8)
            call exchange_8(source, n, target)
        case default
            do i = 0, n * width - width, width
                target(i + 1:i + width) = source(i + width:i + 1:-1)
            end do
        end select
    end subroutine exchange

    subroutine exchange_2(source, n, target)
        integer(int64), intent(in) :: n
        integer(int8), intent(in) :: source(2, n)
        integer(int8), intent(inout) :: target(2, n)
        integer(int64) :: i

        do i = 1, n
            target(1, i) = source(2, i)
            target(2, i) = source(1, i)
        end do
    end subroutine exchange_2

    subroutine exchange_4(source, n, target)
        integer(int64), intent(in) :: n
        integer(int8), intent(in) :: source(4, n)
        integer(int8), intent(inout) :: target(4, n)
        integer(int64) :: i

        do i = 1, n
            target(1, i) = source(4, i)
            target(2, i) = source(3, i)
            target(3, i) = source(2, i)
            target(4, i) = source(1, i)
        end do
    end subroutine exchange_4

    subroutine exchange_8(source, n, target)
        integer(int64), intent(in) :: n
        integer(int8), intent(in) :: source(8, n)
        integer(int8), intent(inout) :: target(8, n)
        integer(int64) :: i

        do i = 1, n
            target(1, i) = source(8, i)
            target(2, i) = source(7, i)
            target(3, i) = source(6, i)
            target(4, i) = source(5, i)
            target(5, i) = source(4, i)
            target(6, i) = source(3, i)
            target(7, i) = source(2, i)
            target(8, i) = source(1, i)
        end do
    end subroutine exchange_8

end module fortio_byte_order
