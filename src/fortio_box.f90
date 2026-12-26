!> Boxes of elements copied between arrays of bytes in file order, last dimension
!> fastest.
module fortio_box
    use, intrinsic :: iso_fortran_env, only: int8, int64
    implicit none
    private

    public :: copy_box

contains

    !> Copy `count` elements of `width` bytes in every dimension from the position
    !> `source_start` of an array of shape `source_shape` to `target_start` of one of
    !> shape `target_shape`. Positions start at 0. The box lies inside both arrays.
    subroutine copy_box(width, count, source, source_shape, source_start, target, &
            target_shape, target_start)
        integer, intent(in) :: width
        integer(int64), intent(in) :: count(:)
        integer(int8), intent(in), contiguous :: source(:)
        integer(int64), intent(in) :: source_shape(:), source_start(:)
        integer(int8), intent(inout), contiguous :: target(:)
        integer(int64), intent(in) :: target_shape(:), target_start(:)
        integer(int64) :: from_step(size(count)), to_step(size(count)), done(size(count))
        integer(int64) :: from, to, run, i, repeats, from_stride, to_stride
        integer :: k, outer

        if (any(count <= 0)) return
        from = 1
        to = 1
        from_stride = width
        to_stride = width
        do k = size(count), 1, -1
            from_step(k) = from_stride
            to_step(k) = to_stride
            from = from + source_start(k) * from_stride
            to = to + target_start(k) * to_stride
            from_stride = from_stride * source_shape(k)
            to_stride = to_stride * target_shape(k)
        end do

        ! Dimensions that are contiguous in both arrays form one run of bytes.
        run = width
        outer = size(count)
        do while (outer > 0)
            if (from_step(outer) /= run .or. to_step(outer) /= run) exit
            run = run * count(outer)
            outer = outer - 1
        end do
        repeats = 1
        from_stride = 0
        to_stride = 0
        if (outer > 0) then
            repeats = count(outer)
            from_stride = from_step(outer)
            to_stride = to_step(outer)
            outer = outer - 1
        end if

        done = 0
        do
            if (run == 8) then
                do i = 0, repeats - 1
                    target(to + i * to_stride:to + i * to_stride + 7) = &
                        source(from + i * from_stride:from + i * from_stride + 7)
                end do
            else
                do i = 0, repeats - 1
                    target(to + i * to_stride:to + i * to_stride + run - 1) = &
                        source(from + i * from_stride:from + i * from_stride + run - 1)
                end do
            end if
            k = outer
            do while (k > 0)
                done(k) = done(k) + 1
                from = from + from_step(k)
                to = to + to_step(k)
                if (done(k) < count(k)) exit
                from = from - count(k) * from_step(k)
                to = to - count(k) * to_step(k)
                done(k) = 0
                k = k - 1
            end do
            if (k == 0) return
        end do
    end subroutine copy_box

end module fortio_box
