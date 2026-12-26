program test_bytes
    use, intrinsic :: iso_fortran_env, only: int8, int32, int64
    use fortio_bytes, only: byte_writer_t, decode_be_i32
    use fortio_status, only: fortio_status_t
    implicit none

    integer(int8) :: b2(2), b4(4), b8(8)

    b2 = [int(z'12', int8), int(z'34', int8)]

    b4 = [int(z'89', int8), int(z'ab', int8), int(z'cd', int8), int(z'ef', int8)]
    if (decode_be_i32(b4) /= int(z'89abcdef', int32)) error stop "i32 decoding"

    b8 = [int(z'01', int8), int(z'23', int8), int(z'45', int8), int(z'67', int8), &
          int(z'89', int8), int(z'ab', int8), int(z'cd', int8), int(z'ef', int8)]

    call check_length()

contains

    !> Bytes written over others, a file cut and one extended.
    subroutine check_length()
        type(byte_writer_t) :: writer
        type(fortio_status_t) :: status
        integer(int8) :: received(16)
        integer :: unit
        integer(int64) :: file_size
        character(len=*), parameter :: path = "fortio-bytes-length.bin"

        call writer%open(path, status)
        if (.not. status%ok()) error stop status%message
        call writer%write_bytes(b8, status)
        if (.not. status%ok()) error stop status%message
        call writer%seek(1_int64)
        call writer%write_bytes(b2, status)
        if (.not. status%ok()) error stop status%message
        call writer%truncate(4_int64, status)
        if (.not. status%ok()) error stop status%message
        call writer%close(status)
        if (.not. status%ok()) error stop status%message
        inquire (file=path, size=file_size)
        if (file_size /= 4_int64) error stop "the file was not cut"

        call writer%reopen(path, status)
        if (.not. status%ok()) error stop status%message
        call writer%truncate(16_int64, status)
        if (.not. status%ok()) error stop status%message
        call writer%close(status)
        if (.not. status%ok()) error stop status%message
        inquire (file=path, size=file_size)
        if (file_size /= 16_int64) error stop "the file was not extended"
        open (newunit=unit, file=path, access="stream", form="unformatted", status="old")
        read (unit) received
        close (unit, status="delete")
        if (any(received(:4) /= [b2, b8(3:4)])) error stop "written bytes differ"
        if (any(received(5:) /= 0_int8)) error stop "the new bytes are not zero"
    end subroutine check_length
end program test_bytes
