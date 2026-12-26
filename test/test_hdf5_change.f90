program test_hdf5_change
    ! Files of the HDF5 library changed in place. hdf5_change.py makes them in the oldest
    ! and the newest format, and later checks both what changed and what did not.
    use, intrinsic :: iso_fortran_env, only: int32, int64, real64
    use fortio_h5write, only: h5_writer_t
    use fortio_status, only: fortio_status_t
    use hdf5_tools, only: HID_T, h5_open, h5_open_rw, h5_create, h5_close, h5_copy, h5_add, &
        h5_get, h5_delete, h5_exists, h5overwrite
    implicit none

    character(len=512) :: prefix, script
    character(len=*), parameter :: FORMATS(2) = ["earliest", "latest  "]
    integer :: f

    call get_command_argument(1, prefix)
    call get_command_argument(2, script)
    if (len_trim(prefix) == 0) prefix = "fortio-change"
    if (len_trim(script) == 0) script = "test/fixtures/hdf5_change.py"
    call python("make")
    do f = 1, 2
        call change(trim(prefix) // "-" // trim(FORMATS(f)) // ".h5")
        call copy(trim(prefix) // "-" // trim(FORMATS(f)) // ".h5", &
            trim(prefix) // "-" // trim(FORMATS(f)) // "-copy.h5")
    end do
    call python("verify")

contains

    subroutine python(action)
        character(len=*), intent(in) :: action
        integer :: code

        call execute_command_line("python3 " // trim(script) // " " // action // " " // &
            trim(prefix), exitstat=code)
        if (code /= 0) error stop "hdf5_change.py failed"
    end subroutine python

    subroutine change(path)
        character(len=*), intent(in) :: path
        type(h5_writer_t) :: writer
        type(fortio_status_t) :: status
        integer(HID_T) :: file
        integer :: i, value
        character(len=8) :: name

        call writer%open(path, status)
        if (.not. status%ok()) error stop status%message
        call writer%write("/many/new", [1.5_real64, 2.5_real64], status)
        if (.not. status%ok()) error stop status%message
        call writer%write("/fresh/deep/value", [3_int32], status, dims=[integer(int64) ::])
        if (.not. status%ok()) error stop status%message
        call writer%attribute("/chunked", "unit", "m", status)
        if (.not. status%ok()) error stop status%message
        call writer%attribute("/dense", "a07", [-7_int32], status)
        if (.not. status%ok()) error stop status%message
        call writer%attribute("/", "note", "root", status)
        if (.not. status%ok()) error stop status%message
        call writer%remove("/plain", status)
        if (.not. status%ok()) error stop status%message
        ! The state between two flushes is complete as well.
        call writer%flush(status)
        if (.not. status%ok()) error stop status%message
        call writer%write("/plain", [9_int32, 8_int32, 7_int32], status)
        if (.not. status%ok()) error stop status%message
        call writer%remove("/discard", status)
        if (.not. status%ok()) error stop status%message
        call writer%write("/discard/again", [4_int32], status)
        if (.not. status%ok()) error stop status%message
        call writer%close(status)
        if (.not. status%ok()) error stop status%message

        h5overwrite = .true.
        do i = 1, 40
            call h5_open_rw(path, file)
            write (name, "(a,i0)") "run", i
            call h5_add(file, name, i)
            call h5_add(file, "last", i)
            call h5_get(file, "run1", value)
            if (value /= 1) error stop "value lost between two openings"
            call h5_close(file)
        end do
        h5overwrite = .false.
        call h5_open_rw(path, file)
        call h5_delete(file, "run2")
        if (h5_exists(file, "run2")) error stop "the dataset is still there"
        call h5_close(file)
    end subroutine change

    subroutine copy(from, to)
        character(len=*), intent(in) :: from, to
        integer(HID_T) :: source, file

        call h5_open(from, source)
        call h5_create(to, file)
        call h5_copy(source, "/", file, "all")
        call h5_close(file)
        call h5_close(source)
    end subroutine copy

end program test_hdf5_change
