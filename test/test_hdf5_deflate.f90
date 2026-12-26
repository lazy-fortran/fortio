program test_hdf5_deflate
    use, intrinsic :: iso_fortran_env, only: int32, int64, real64
    use fortio_h5write, only: h5_writer_t
    use fortio_status, only: fortio_status_t
    use fortio_string, only: string
    implicit none

    type(h5_writer_t) :: writer
    type(fortio_status_t) :: status
    real(real64) :: values(64, 32)
    integer(int32) :: particle(64), timestep(32)
    character(len=512) :: path, verifier
    integer :: command_status, i, j

    call get_command_argument(1, path)
    call get_command_argument(2, verifier)
    if (len_trim(path) == 0) path = "fortio-hdf5-deflate.h5"
    if (len_trim(verifier) == 0) verifier = "test/fixtures/verify_hdf5_deflate.py"
    do j = 1, size(values, 2)
        do i = 1, size(values, 1)
            values(i, j) = real(i + 10*j, real64)
        end do
    end do
    particle = [(int(i - 1, int32), i=1, size(particle))]
    timestep = [(int(i - 1, int32), i=1, size(timestep))]

    call writer%create(trim(path), status)
    if (.not. status%ok()) error stop status%message
    call writer%write("particle", particle, status)
    if (.not. status%ok()) error stop status%message
    call writer%coordinate("particle", status)
    if (.not. status%ok()) error stop status%message
    call writer%write("timestep", timestep, status)
    if (.not. status%ok()) error stop status%message
    call writer%coordinate("timestep", status)
    if (.not. status%ok()) error stop status%message
    call writer%set_deflate(4, shuffle=.true.)
    call writer%write("field", [values], status, dims=[32_int64, 64_int64])
    if (.not. status%ok()) error stop status%message
    call writer%attach_scales("field", [string("timestep"), string("particle")], status)
    if (.not. status%ok()) error stop status%message
    call writer%close(status)
    if (.not. status%ok()) error stop status%message

    call execute_command_line("python3 "//trim(verifier)//" "//trim(path), &
        exitstat=command_status)
    if (command_status /= 0) error stop "independent HDF5 deflate oracle failed"
end program test_hdf5_deflate
