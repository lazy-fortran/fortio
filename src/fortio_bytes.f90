module fortio_bytes
    use, intrinsic :: iso_c_binding, only: c_f_pointer, c_loc
    use, intrinsic :: iso_fortran_env, only: int8, int32, int64, real64
    use fortio_byte_order, only: exchange, native_order
    use fortio_status, only: fortio_status_t, FORTIO_EIO
    use fortstd_status, only: status_t
    use fortstd_system, only: file_t, file_map_t, file_open, file_close, file_map, file_unmap, &
        file_resize, file_write_from, OPEN_READ, OPEN_WRITE, CREATE_OR_EMPTY
    implicit none
    private

    type, public :: byte_reader_t
        type(file_map_t) :: map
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
        type(file_t) :: file
        logical :: opened = .false.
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
        type(status_t) :: outcome

        call file_open(this%file, trim(path), OPEN_WRITE, outcome, creation=CREATE_OR_EMPTY)
        call report(status, outcome)
        this%opened = status%ok()
        this%position = 1_int64
    end subroutine writer_open

    subroutine writer_reopen(this, path, status)
        class(byte_writer_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        type(fortio_status_t), intent(inout) :: status
        type(status_t) :: outcome

        if (this%opened) then
            call status%set(FORTIO_EIO, "cannot reopen an open file")
            return
        end if
        call file_open(this%file, trim(path), OPEN_WRITE, outcome)
        call report(status, outcome)
        this%opened = status%ok()
        this%position = 1_int64
    end subroutine writer_reopen

    subroutine writer_close(this, status)
        class(byte_writer_t), intent(inout) :: this
        type(fortio_status_t), intent(inout) :: status
        type(status_t) :: outcome

        call status%clear()
        if (.not. this%opened) return
        call file_close(this%file, outcome)
        call report(status, outcome)
        this%opened = .false.
        this%position = 1_int64
    end subroutine writer_close

    subroutine writer_reset(this, status, length)
        class(byte_writer_t), intent(inout) :: this
        type(fortio_status_t), intent(inout) :: status
        integer(int64), intent(in), optional :: length
        type(status_t) :: outcome
        integer(int64) :: target_length

        call status%clear()
        if (.not. this%opened) then
            call status%set(FORTIO_EIO, "cannot reset a closed file")
            return
        end if
        target_length = 0_int64
        if (present(length)) target_length = length
        call file_resize(this%file, target_length, outcome)
        call report(status, outcome)
        if (status%ok()) this%position = 1_int64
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
        type(status_t) :: outcome

        call status%clear()
        if (size(values) == 0) return
        call file_write_from(this%file, this%position - 1, c_loc(values), &
            size(values, kind=int64), outcome)
        call report(status, outcome)
        if (status%ok()) this%position = this%position + size(values, kind=int64)
    end subroutine writer_write_bytes

    subroutine report(status, outcome)
        type(fortio_status_t), intent(inout) :: status
        type(status_t), intent(in) :: outcome

        call status%clear()
        if (.not. outcome%ok()) call status%set(FORTIO_EIO, outcome%message)
    end subroutine report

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
        type(file_t) :: file
        type(status_t) :: outcome, closing

        call file_open(file, trim(path), OPEN_READ, outcome)
        if (outcome%ok()) then
            call file_map(file, this%map, outcome)
            call file_close(file, closing)
        end if
        call report(status, outcome)
        this%position = 1_int64
    end subroutine reader_open

    subroutine reader_close(this, status)
        class(byte_reader_t), intent(inout) :: this
        type(fortio_status_t), intent(inout) :: status
        type(status_t) :: outcome

        call file_unmap(this%map, outcome)
        call report(status, outcome)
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

        call status%clear()
        bytes => null()
        if (offset < 0 .or. length < 0 .or. &
            offset > size(this%map%bytes, kind=int64) - length) then
            call status%set(FORTIO_EIO, "the data end after the file")
            return
        end if
        if (length == 0) then
            bytes => this%map%bytes(1:0)
            return
        end if
        ! nvfortran 26.11 loses the offset of a section of a contiguous pointer.
        call c_f_pointer(c_loc(this%map%bytes(offset + 1)), bytes, [length])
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
