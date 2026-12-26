module fortio_bytes
    use, intrinsic :: iso_c_binding, only: c_associated, c_f_pointer, c_int, c_int64_t, c_loc, &
        c_null_char, c_null_ptr, c_ptr, c_size_t
    use, intrinsic :: iso_fortran_env, only: int8, int32, int64, real64
    use fortio_byte_order, only: exchange, native_order
    use fortio_posix, only: mapped_close, mapped_open, mapped_view, posix_close, &
        posix_create_write, posix_open_read, posix_open_write, posix_pwrite, posix_truncate
    use fortio_status, only: fortio_status_t, FORTIO_EIO
    implicit none
    private

    type, public :: byte_reader_t
        integer(c_int) :: descriptor = -1_c_int
        type(c_ptr) :: mapping = c_null_ptr
        integer(int64) :: position = 1_int64
    contains
        procedure :: open => reader_open
        procedure :: close => reader_close
        procedure :: seek => reader_seek
        procedure :: view => reader_view
        procedure :: read_be_i32 => reader_read_be_i32
        procedure :: read_bytes => reader_read_bytes
    end type byte_reader_t

    type, public :: byte_writer_t
        integer(c_int) :: descriptor = -1_c_int
        integer(int64) :: position = 1_int64
    contains
        procedure :: open => writer_open
        procedure :: reopen => writer_reopen
        procedure :: close => writer_close
        procedure :: reset => writer_reset
        procedure :: seek => writer_seek
        procedure :: write_be_i32 => writer_write_be_i32
        procedure :: write_be_r64_array => writer_write_be_r64_array
        procedure :: write_le_r64_array => writer_write_le_r64_array
        procedure :: write_le_c64_array => writer_write_le_c64_array
        procedure :: write_bytes => writer_write_bytes
    end type byte_writer_t

    public :: decode_be_i32

    !> Numbers whose byte order is exchanged at a time, small enough for the cache.
    integer, parameter :: BLOCK = 8192

contains

    subroutine writer_open(this, path, status)
        class(byte_writer_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        type(fortio_status_t), intent(inout) :: status
        call status%clear()
        this%descriptor = posix_create_write(trim(path)//c_null_char)
        if (this%descriptor < 0_c_int) then
            call status%set(FORTIO_EIO, "POSIX create failed")
            return
        end if
        this%position = 1_int64
    end subroutine writer_open

    subroutine writer_reopen(this, path, status)
        class(byte_writer_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        type(fortio_status_t), intent(inout) :: status

        call status%clear()
        if (this%descriptor >= 0_c_int) then
            call status%set(FORTIO_EIO, "cannot reopen an open file")
            return
        end if
        this%descriptor = posix_open_write(trim(path)//c_null_char)
        if (this%descriptor < 0_c_int) then
            call status%set(FORTIO_EIO, "POSIX open failed")
            return
        end if
        this%position = 1_int64
    end subroutine writer_reopen

    subroutine writer_close(this, status)
        class(byte_writer_t), intent(inout) :: this
        type(fortio_status_t), intent(inout) :: status
        integer(c_int) :: io_status

        call status%clear()
        if (this%descriptor < 0_c_int) return
        io_status = posix_close(this%descriptor)
        if (io_status /= 0_c_int) call status%set(FORTIO_EIO, "POSIX close failed")
        this%descriptor = -1_c_int
        this%position = 1_int64
    end subroutine writer_close

    subroutine writer_reset(this, status, length)
        class(byte_writer_t), intent(inout) :: this
        type(fortio_status_t), intent(inout) :: status
        integer(int64), intent(in), optional :: length
        integer(c_int) :: io_status
        integer(c_int64_t) :: target_length

        call status%clear()
        if (this%descriptor < 0_c_int) then
            call status%set(FORTIO_EIO, "cannot reset a closed file")
            return
        end if
        target_length = 0_c_int64_t
        if (present(length)) target_length = int(length, c_int64_t)
        io_status = posix_truncate(this%descriptor, target_length)
        if (io_status /= 0_c_int) then
            call status%set(FORTIO_EIO, "file truncate failed")
            return
        end if
        this%position = 1_int64
    end subroutine writer_reset

    subroutine writer_seek(this, position)
        class(byte_writer_t), intent(inout) :: this
        integer(int64), intent(in) :: position

        this%position = position
    end subroutine writer_seek

    subroutine writer_write_bytes(this, values, status)
        class(byte_writer_t), intent(inout) :: this
        integer(int8), contiguous, target, intent(in) :: values(:)
        type(fortio_status_t), intent(inout) :: status
        integer(c_int64_t) :: byte_count, bytes_written

        call status%clear()
        byte_count = size(values, kind=c_int64_t)
        bytes_written = posix_pwrite(this%descriptor, c_loc(values), &
            int(byte_count, c_size_t), int(this%position - 1_int64, c_int64_t))
        if (bytes_written /= byte_count) then
            call status%set(FORTIO_EIO, "POSIX write returned incomplete data")
            return
        end if
        this%position = this%position + int(byte_count, int64)
    end subroutine writer_write_bytes

    subroutine writer_write_be_i32(this, value, status)
        class(byte_writer_t), intent(inout) :: this
        integer(int32), intent(in) :: value
        type(fortio_status_t), intent(inout) :: status
        integer(int8) :: bytes(4)
        integer :: i

        do i = 1, 4
            bytes(i) = int(iand(ishft(value, -8*(4 - i)), int(z'ff', int32)), int8)
        end do
        call this%write_bytes(bytes, status)
    end subroutine writer_write_be_i32

    subroutine writer_write_be_r64_array(this, values, status)
        class(byte_writer_t), intent(inout) :: this
        real(real64), contiguous, target, intent(in) :: values(:)
        type(fortio_status_t), intent(inout) :: status
        integer(int8), pointer, contiguous :: bytes(:)

        call c_f_pointer(c_loc(values), bytes, [8_int64*size(values, kind=int64)])
        call write_words(this, bytes, native_order(little_endian=.false.), status)
    end subroutine writer_write_be_r64_array

    !> Writes 8-byte words, with their bytes exchanged unless `native`.
    subroutine write_words(this, bytes, native, status)
        class(byte_writer_t), intent(inout) :: this
        integer(int8), contiguous, intent(in) :: bytes(:)
        logical, intent(in) :: native
        type(fortio_status_t), intent(inout) :: status
        integer(int8) :: exchanged(8*BLOCK)
        integer(int64) :: first, last

        if (native) then
            call this%write_bytes(bytes, status)
            return
        end if
        call status%clear()
        do first = 1, size(bytes, kind=int64), size(exchanged)
            last = min(first + size(exchanged) - 1, size(bytes, kind=int64))
            call exchange(bytes(first:last), 8, exchanged(:last - first + 1))
            call this%write_bytes(exchanged(:last - first + 1), status)
            if (.not. status%ok()) return
        end do
    end subroutine write_words

    subroutine writer_write_le_r64_array(this, values, status)
        class(byte_writer_t), intent(inout) :: this
        real(real64), contiguous, target, intent(in) :: values(:)
        type(fortio_status_t), intent(inout) :: status
        integer(int8), pointer, contiguous :: bytes(:)

        call c_f_pointer(c_loc(values), bytes, [8_int64*size(values, kind=int64)])
        call write_words(this, bytes, native_order(little_endian=.true.), status)
    end subroutine writer_write_le_r64_array

    subroutine writer_write_le_c64_array(this, values, status)
        class(byte_writer_t), intent(inout) :: this
        complex(real64), contiguous, target, intent(in) :: values(:)
        type(fortio_status_t), intent(inout) :: status
        integer(int8), pointer, contiguous :: bytes(:)

        call c_f_pointer(c_loc(values), bytes, [16_int64*size(values, kind=int64)])
        call write_words(this, bytes, native_order(little_endian=.true.), status)
    end subroutine writer_write_le_c64_array

    subroutine reader_open(this, path, status)
        class(byte_reader_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        type(fortio_status_t), intent(inout) :: status
        integer :: io_status

        call status%clear()
        this%descriptor = posix_open_read(trim(path)//c_null_char)
        if (this%descriptor < 0_c_int) then
            call status%set(FORTIO_EIO, "POSIX open failed")
            return
        end if
        this%mapping = mapped_open(this%descriptor)
        if (.not. c_associated(this%mapping)) then
            io_status = posix_close(this%descriptor)
            this%descriptor = -1_c_int
            call status%set(FORTIO_EIO, "memory mapping failed")
            return
        end if
        this%position = 1_int64
    end subroutine reader_open

    subroutine reader_close(this, status)
        class(byte_reader_t), intent(inout) :: this
        type(fortio_status_t), intent(inout) :: status
        integer :: io_status

        call status%clear()
        if (c_associated(this%mapping)) io_status = mapped_close(this%mapping)
        if (this%descriptor >= 0_c_int) io_status = posix_close(this%descriptor)
        this%descriptor = -1_c_int
        this%mapping = c_null_ptr
        this%position = 1_int64
    end subroutine reader_close

    subroutine reader_seek(this, position)
        class(byte_reader_t), intent(inout) :: this
        integer(int64), intent(in) :: position

        this%position = position
    end subroutine reader_seek

    !> The `length` bytes after the first `offset` bytes of the file, in place.
    function reader_view(this, offset, length, status) result(bytes)
        class(byte_reader_t), intent(in) :: this
        integer(int64), intent(in) :: offset, length
        type(fortio_status_t), intent(inout) :: status
        integer(int8), pointer, contiguous :: bytes(:)
        integer(int8), pointer, contiguous :: file(:)
        integer(c_int64_t) :: file_length
        type(c_ptr) :: address

        call status%clear()
        bytes => null()
        address = mapped_view(this%mapping, file_length)
        if (offset < 0 .or. length < 0 .or. offset > file_length - length) then
            call status%set(FORTIO_EIO, "the data end after the file")
            return
        end if
        call c_f_pointer(address, file, [file_length])
        if (length == 0) then
            bytes => file(1:0)
            return
        end if
        ! nvfortran 26.11 loses the offset of a section of a contiguous pointer.
        call c_f_pointer(c_loc(file(offset + 1)), bytes, [length])
    end function reader_view

    subroutine reader_read_bytes(this, values, status)
        class(byte_reader_t), intent(inout) :: this
        integer(int8), contiguous, intent(out) :: values(:)
        type(fortio_status_t), intent(inout) :: status
        integer(int8), pointer, contiguous :: bytes(:)

        bytes => this%view(this%position - 1, size(values, kind=int64), status)
        if (.not. status%ok()) return
        values = bytes
        this%position = this%position + size(values, kind=int64)
    end subroutine reader_read_bytes

    subroutine reader_read_be_i32(this, value, status)
        class(byte_reader_t), intent(inout) :: this
        integer(int32), intent(out) :: value
        type(fortio_status_t), intent(inout) :: status
        integer(int8) :: bytes(4)

        call this%read_bytes(bytes, status)
        if (.not. status%ok()) return
        value = decode_be_i32(bytes)
    end subroutine reader_read_be_i32

    pure integer(int32) function decode_be_i32(bytes)
        integer(int8), intent(in) :: bytes(4)
        integer(int32) :: result
        integer :: i

        result = 0_int32
        do i = 1, 4
            result = ior(ishft(result, 8), byte_value(bytes(i)))
        end do
        decode_be_i32 = result
    end function decode_be_i32

    pure integer(int32) function byte_value(value)
        integer(int8), intent(in) :: value

        byte_value = iand(int(value, int32), int(z'ff', int32))
    end function byte_value

end module fortio_bytes
