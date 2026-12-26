program test_hdf5_write_oracle
    use, intrinsic :: iso_fortran_env, only: int32, int64, real64
    use fortio, only: fortio_file_t, fortio_status_t
    use fortio_h5write, only: h5_writer_t
    implicit none

    type(h5_writer_t) :: writer
    type(fortio_file_t) :: reader
    type(fortio_status_t) :: status
    character(len=1024) :: path, dump_path, command, line
    integer(int32) :: scalar
    real(real64), allocatable :: vector(:), matrix(:, :)
    real(real64) :: matrix_input(3, 2)
    real(real64) :: rank5(2, 1, 2, 1, 3)
    integer(int32) :: int_cube(2, 2, 2)
    integer :: command_status, unit, io_status
    logical :: found_scalar, found_vector, found_matrix, found_grid, found_deep
    logical :: found_rank5, found_int_cube

    call get_command_argument(1, path)
    if (len_trim(path) == 0) path = "build/fortio-written.h5"
    dump_path = trim(path)//".dump"
    matrix_input = reshape([1, 2, 3, 4, 5, 6], [3, 2])
    rank5 = reshape([(real(unit, real64), unit=1, size(rank5))], shape(rank5))
    int_cube = reshape([(int(unit, int32), unit=1, size(int_cube))], shape(int_cube))

    call writer%create(trim(path), status)
    if (.not. status%ok()) error stop status%message
    call writer%write("scalar", [42_int32], status, dims=[integer(int64) ::])
    if (.not. status%ok()) error stop status%message
    call writer%write("vector", [1.25_real64, -2.5_real64, 4.75_real64], status)
    if (.not. status%ok()) error stop status%message
    call writer%write("matrix", [matrix_input], status, dims=[2_int64, 3_int64])
    if (.not. status%ok()) error stop status%message
    call writer%create_group("/metadata", status)
    if (.not. status%ok()) error stop status%message
    call writer%write("/grid/Nt", [32_int32], status, dims=[integer(int64) ::])
    if (.not. status%ok()) error stop status%message
    call writer%write("/grid/deep/value", [9.5_real64], status, dims=[integer(int64) ::])
    if (.not. status%ok()) error stop status%message
    call writer%write("/grid/int_cube", [int_cube], status, dims=[2_int64, 2_int64, 2_int64])
    if (.not. status%ok()) error stop status%message
    call writer%write("/grid/rank5", [rank5], status, &
        dims=[3_int64, 1_int64, 2_int64, 1_int64, 2_int64])
    if (.not. status%ok()) error stop status%message
    call writer%close(status)
    if (.not. status%ok()) error stop status%message

    command = "h5dump "//trim(path)//" > "//trim(dump_path)
    call execute_command_line(trim(command), exitstat=command_status)
    if (command_status /= 0) error stop "system HDF5 rejected fortio output"
    open(newunit=unit, file=trim(dump_path), status="old", action="read")
    found_scalar = .false.
    found_vector = .false.
    found_matrix = .false.
    found_grid = .false.
    found_deep = .false.
    found_rank5 = .false.
    found_int_cube = .false.
    do
        read(unit, '(A)', iostat=io_status) line
        if (io_status /= 0) exit
        if (index(line, "(0): 42") > 0) found_scalar = .true.
        if (index(line, "1.25, -2.5, 4.75") > 0) found_vector = .true.
        if (index(line, "(0,0): 1, 2, 3") > 0) found_matrix = .true.
        if (index(line, 'GROUP "grid"') > 0) found_grid = .true.
        if (index(line, 'GROUP "deep"') > 0) found_deep = .true.
        if (index(line, "SIMPLE { ( 3, 1, 2, 1, 2 )") > 0) found_rank5 = .true.
        if (index(line, "(0,0,0): 1, 2") > 0) found_int_cube = .true.
    end do
    close(unit)
    if (.not. found_scalar) error stop "h5dump scalar differs"
    if (.not. found_vector) error stop "h5dump vector differs"
    if (.not. found_matrix) error stop "h5dump matrix differs"
    if (.not. found_grid) error stop "h5dump nested group missing"
    if (.not. found_deep) error stop "h5dump deep group missing"
    if (.not. found_rank5) error stop "h5dump rank-5 shape differs"
    if (.not. found_int_cube) error stop "h5dump integer cube differs"

    call reader%open(trim(path), status)
    if (.not. status%ok()) error stop status%message
    call reader%read("scalar", scalar, status)
    if (.not. status%ok() .or. scalar /= 42) error stop "fortio scalar round trip failed"
    call reader%read("vector", vector, status)
    if (.not. status%ok()) error stop status%message
    if (any(abs(vector - [1.25_real64, -2.5_real64, 4.75_real64]) > 1.0e-12_real64)) &
        error stop "fortio vector round trip failed"
    call reader%read("matrix", matrix, status)
    if (.not. status%ok()) error stop status%message
    if (any(abs(matrix - matrix_input) > 1.0e-12_real64)) &
        error stop "fortio matrix round trip failed"
    call reader%read("/grid/Nt", scalar, status)
    if (.not. status%ok() .or. scalar /= 32) error stop "nested scalar round trip failed"
    call reader%close(status)
end program test_hdf5_write_oracle
