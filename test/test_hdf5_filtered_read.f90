program test_hdf5_filtered_read
    use, intrinsic :: iso_fortran_env, only: int32, real64
    use fortio, only: fortio_file_t, fortio_status_t, FORTIO_ENOTSUP
    use fortio_hdf5_reader, only: hdf5_file_t
    implicit none
    type(fortio_file_t) :: file
    type(hdf5_file_t) :: reader
    type(fortio_status_t) :: status
    character(len=1024) :: prefix, generator, path
    character(len=8), parameter :: versions(2) = ['earliest', 'latest  ']
    character(len=1) :: suffix
    integer(int32), allocatable :: integers(:)
    real(real64), allocatable :: matrix(:, :), vector(:)
    real(real64), parameter :: expected(8) = &
        [1.0_real64, 2.0_real64, 3.0_real64, 4.0_real64, &
        5.0_real64, 6.0_real64, 7.0_real64, 8.0_real64]
    integer :: version, shuffle, i, command_status

    call get_command_argument(1, prefix)
    if (len_trim(prefix) == 0) prefix = 'build/filtered-oracle'
    call get_command_argument(2, generator)
    if (len_trim(generator) == 0) &
        generator = 'test/fixtures/make_hdf5_filtered_oracle.py'
    call execute_command_line('python3 '//trim(generator)//' '//trim(prefix), &
        exitstat=command_status)
    if (command_status /= 0) error stop 'h5py fixture generation failed'
    do version = 1, 2
        do shuffle = 0, 1
            write(suffix, '(I1)') shuffle
            path = trim(prefix)//'-'//trim(versions(version))//'-'//suffix//'.h5'
            call file%open(trim(path), status)
            if (.not. status%ok()) error stop status%message
            if (version == 1) then
                call file%read('unfiltered_integer', integers, status)
                if (.not. status%ok()) error stop status%message
                if (size(integers) /= 3) error stop 'unfiltered integer shape'
                if (any(integers /= [3, -17, 42])) error stop 'unfiltered integer values'
                call file%read('unfiltered_vector', vector, status)
                if (.not. status%ok()) error stop status%message
                if (size(vector) /= 8) error stop 'unfiltered vector shape'
                if (any(vector /= expected)) error stop 'unfiltered vector values'
                call file%read('unfiltered_matrix', matrix, status)
                if (.not. status%ok()) error stop status%message
                if (any(shape(matrix) /= [32, 16])) error stop 'unfiltered matrix shape'
                if (any(matrix /= reshape([(real(i, real64), i=1, 512)], [32, 16]))) &
                    error stop 'unfiltered matrix values'
            end if
            call file%read('integer', integers, status)
            if (.not. status%ok()) error stop status%message
            print *, trim(versions(version)), shuffle, integers
            if (size(integers) /= 3) error stop 'filtered integer shape'
            if (any(integers /= [3, -17, 42])) error stop 'filtered integer values'
            call file%read('matrix', matrix, status)
            if (.not. status%ok()) error stop status%message
            if (any(shape(matrix) /= [32, 16])) error stop 'filtered matrix shape'
            if (any(matrix /= reshape([(real(i, real64), i=1, 512)], [32, 16]))) &
                error stop 'filtered matrix values'
            call file%read('multichunk', integers, status)
            if (version == 2) then
                if (status%code /= FORTIO_ENOTSUP) &
                    error stop 'unsupported chunk index must report ENOTSUP'
            else
                if (.not. status%ok()) error stop status%message
                if (any(integers /= [(i, i=0, 63)])) error stop 'multichunk values'
                call check_chunk_assembly()
            end if
            call check_strings()
            call file%read('fletcher', vector, status)
            if (status%code /= FORTIO_ENOTSUP) then
                print *, 'fletcher status', status%code, 'values', vector
                error stop 'applied fletcher32 chunk must report ENOTSUP'
            end if
            call file%read('fletcher_integer', integers, status)
            if (status%code /= FORTIO_ENOTSUP) then
                print *, 'fletcher_integer status', status%code, 'values', integers
                error stop 'applied fletcher32 integer chunk must report ENOTSUP'
            end if
            call file%read('fletcher_corrupt', vector, status)
            if (status%code /= FORTIO_ENOTSUP) then
                print *, 'fletcher_corrupt status', status%code, 'values', vector
                error stop 'corrupt fletcher32 chunk must report ENOTSUP'
            end if
            call file%read('fletcher_skipped', vector, status)
            if (.not. status%ok()) error stop status%message
            if (any(vector /= expected)) error stop 'skipped filter values'
            call file%read('pipeline_skipped', vector, status)
            if (.not. status%ok()) error stop status%message
            if (any(vector /= expected)) error stop 'skipped pipeline values'
            call file%close(status)
            if (.not. status%ok()) error stop status%message
        end do
    end do

contains

    subroutine check_strings()
        character(len=:), allocatable :: text

        call reader%open(trim(path), status)
        if (.not. status%ok()) error stop status%message
        call reader%read_text_scalar('text_short', text, status)
        if (.not. status%ok()) error stop status%message
        if (len(text) /= 1 .or. text /= 'a') error stop 'short string'
        call reader%read_text_scalar('text_empty', text, status)
        if (.not. status%ok()) error stop status%message
        if (len(text) /= 0) error stop 'empty string'
        call reader%read_text_scalar('text_long', text, status)
        if (.not. status%ok()) error stop status%message
        if (len(text) /= 1280) error stop 'long string length'
        if (text /= repeat('desc.profiles.PowerSeriesProfile', 40)) &
            error stop 'long string'
        call reader%read_text_scalar('text_fixed', text, status)
        if (.not. status%ok()) error stop status%message
        if (text /= 'fixed') error stop 'fixed-width string'
        call reader%close(status)
    end subroutine check_strings

    subroutine check_chunk_assembly()
        character(len=18), parameter :: cubes(3) = [character(len=18) :: &
            'chunked_cube', 'chunked_plain', 'chunked_big_endian']
        real(real64), allocatable :: cube(:, :, :), flat(:)
        complex(real64), allocatable :: complex_values(:)
        integer :: k

        do k = 1, 3
            call file%read(trim(cubes(k)), cube, status)
            if (.not. status%ok()) error stop status%message
            if (any(shape(cube) /= [9, 5, 7])) error stop 'chunked cube shape'
            if (any(cube /= reshape([(real(i, real64), i=0, 314)], [9, 5, 7]))) &
                error stop 'chunked cube values'
        end do
        call file%read('larger_chunk', flat, status)
        if (.not. status%ok()) error stop status%message
        if (size(flat) /= 8) error stop 'larger chunk shape'
        if (any(flat /= expected)) error stop 'larger chunk values'
        call file%read('skipped_chunk', flat, status)
        if (.not. status%ok()) error stop status%message
        if (any(flat /= [(real(i, real64), i=0, 5)])) error stop 'skipped chunk values'
        call reader%open(trim(path), status)
        if (.not. status%ok()) error stop status%message
        call reader%read_numeric_r64_flat('many_chunks', flat, status)
        if (.not. status%ok()) error stop status%message
        if (size(flat) /= 1000) error stop 'many chunks shape'
        if (any(flat /= [(real(i, real64), i=-500, 499)])) error stop 'many chunks values'
        call reader%read_c64_1('complex_chunks', complex_values, status)
        if (.not. status%ok()) error stop status%message
        if (size(complex_values) /= 10) error stop 'complex chunks shape'
        if (any(complex_values /= [(cmplx(i, -2*i, real64), i=0, 9)])) &
            error stop 'complex chunks values'
        call reader%close(status)
        call file%read('sparse_chunks', flat, status)
        if (status%code /= FORTIO_ENOTSUP) error stop 'unwritten chunks must report ENOTSUP'
        call file%read('no_chunks', flat, status)
        if (status%code /= FORTIO_ENOTSUP) error stop 'missing chunks must report ENOTSUP'
    end subroutine check_chunk_assembly
end program test_hdf5_filtered_read
