!> Boxes of datasets that h5py wrote, checked against the rule behind their values.
program test_hdf5_boxes
    use, intrinsic :: iso_fortran_env, only: int64, real64
    use fortio_hdf5_reader, only: hdf5_file_t
    use fortio_status, only: fortio_status_t, FORTIO_ESHAPE
    implicit none

    type(hdf5_file_t) :: file
    type(fortio_status_t) :: status
    character(len=512) :: directory, generator
    character(len=600) :: path, name, open_path
    real(real64), allocatable :: values(:)
    integer(int64), allocatable :: extent(:), start(:), count(:)
    integer :: unit, code, signed, rank, trial, datasets

    call get_command_argument(1, directory)
    if (len_trim(directory) == 0) directory = "build/hdf5-boxes"
    call get_command_argument(2, generator)
    if (len_trim(generator) == 0) generator = "test/fixtures/make_hdf5_boxes.py"
    call execute_command_line("mkdir -p " // trim(directory) // " && python3 " // &
        trim(generator) // " " // trim(directory), exitstat=code)
    if (code /= 0) error stop "h5py could not write the datasets"

    open_path = ""
    datasets = 0
    open (newunit=unit, file=trim(directory) // "/list", status="old", action="read")
    do
        read (unit, *, iostat=code) path, name, signed, rank
        if (code /= 0) exit
        backspace (unit)
        allocate (extent(rank), start(rank), count(rank))
        read (unit, *) path, name, signed, rank, extent
        if (path /= open_path) then
            call file%open(trim(path), status)
            if (.not. status%ok()) error stop status%message
            open_path = path
            call check_large()
        end if
        start = 0
        count = extent
        call check_box()
        do trial = 1, 12
            call random_box(trial)
            call check_box()
        end do
        count = extent - start + 1
        allocate (values(product(count)))
        call file%read_numeric_r64_box(trim(name), start, count, values, status)
        if (status%code /= FORTIO_ESHAPE) error stop "a box beyond the dataset was accepted"
        deallocate (extent, start, count, values)
        datasets = datasets + 1
    end do
    close (unit)
    if (datasets /= 372) error stop "datasets are missing"
    call check_planes()
    call file%close(status)

contains

    !> Boxes that depend on the trial number only, among them single elements and rows.
    subroutine random_box(trial)
        integer, intent(in) :: trial
        integer(int64) :: seed
        integer :: k

        seed = 7919_int64 * trial
        do k = 1, rank
            seed = mod(seed * 48271_int64 + k, 2147483647_int64)
            start(k) = mod(seed, extent(k))
            seed = mod(seed * 48271_int64 + k, 2147483647_int64)
            count(k) = 1 + mod(seed, extent(k) - start(k))
            if (btest(trial, k - 1) .and. trial > 6) then
                start(k) = 0
                count(k) = extent(k)
            end if
        end do
    end subroutine random_box

    subroutine check_box()
        integer(int64) :: i, rest, element, step
        integer :: k

        allocate (values(product(count)))
        values = -1.0e30_real64
        call file%read_numeric_r64_box(trim(name), start, count, values, status)
        if (.not. status%ok()) then
            print *, trim(path), " ", trim(name), " ", status%message
            error stop "a box was not read"
        end if
        do i = 0, size(values, kind=int64) - 1
            rest = i
            element = 0
            step = 1
            do k = rank, 1, -1
                element = element + (start(k) + mod(rest, count(k))) * step
                rest = rest / count(k)
                step = step * extent(k)
            end do
            if (values(i + 1) /= real(mod(element, 100_int64) - 50 * signed, real64)) then
                print *, trim(path), " ", trim(name), start, count, i, values(i + 1)
                error stop "a box has wrong values"
            end if
        end do
        deallocate (values)
    end subroutine check_box

    !> Single planes of two compressed datasets in turn, in an order that comes back to
    !> chunks which had to leave the memory.
    subroutine check_planes()
        integer, parameter :: PLANES = 400
        integer :: k

        signed = 1
        rank = 3
        path = trim(directory) // "/wide.h5"
        call file%open(trim(path), status)
        if (.not. status%ok()) error stop status%message
        do k = 0, PLANES - 1
            start = [integer(int64) :: mod(197 * k, PLANES), 0, 0]
            name = "wide"
            extent = [integer(int64) :: PLANES, 200, 150]
            count = [integer(int64) :: 1, 200, 150]
            call check_box()
            name = "narrow"
            extent = [integer(int64) :: PLANES, 20, 30]
            count = [integer(int64) :: 1, 20, 30]
            call check_box()
        end do
    end subroutine check_planes

    !> Correct rounding of unsigned integers above 2**63.
    subroutine check_large()
        real(real64), allocatable :: large(:)

        call file%read_numeric_r64_flat("large", large, status)
        if (.not. status%ok()) error stop status%message
        if (any(large /= [2.0_real64**64, 2.0_real64**63, 2.0_real64**63 + 2048, &
            2.0_real64**53])) error stop "large unsigned integers"
    end subroutine check_large

end program test_hdf5_boxes
