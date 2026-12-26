module fortio_bytes
    use, intrinsic :: iso_c_binding, only: c_f_pointer, c_loc
    use, intrinsic :: iso_fortran_env, only: int8, int32, int64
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

    !> Writes a file at any position. Writes shorter than `DIRECT` collect in a buffer
    !> that holds one range of the file, so that small values near each other need one
    !> system call together.
    type, public :: byte_writer_t
        type(file_t) :: file
        logical :: opened = .false.
        integer(int64) :: position = 1_int64
        integer(int8), allocatable, private :: buffer(:)
        integer(int64), private :: buffer_start = 1_int64, buffered = 0_int64
    contains
        procedure :: open => writer_open
        procedure :: reopen => writer_reopen
        procedure :: close => writer_close
        procedure :: flush => writer_flush
        procedure :: truncate => writer_truncate
        procedure :: seek => writer_seek
        procedure :: write_bytes => writer_write_bytes
    end type byte_writer_t

    !> Bytes that grow at the end.
    type, public :: byte_buffer_t
        integer(int64) :: length = 0_int64
        integer(int8), allocatable :: bytes(:)
    contains
        procedure :: add => buffer_add
        procedure :: add_text => buffer_add_text
        procedure :: add_little => buffer_add_little
        procedure :: add_big => buffer_add_big
        procedure :: add_zeros => buffer_add_zeros
        procedure :: view => buffer_view
        procedure, private :: reserve => buffer_reserve
    end type byte_buffer_t

    integer(int64), parameter :: CAPACITY = 1048576_int64, DIRECT = 262144_int64

    public :: decode_be_i32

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
        this%buffered = 0_int64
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
        this%buffered = 0_int64
    end subroutine writer_reopen

    subroutine writer_close(this, status)
        class(byte_writer_t), intent(inout) :: this
        type(fortio_status_t), intent(inout) :: status
        type(status_t) :: outcome

        call status%clear()
        if (.not. this%opened) return
        call this%flush(status)
        call file_close(this%file, outcome)
        if (status%ok()) call report(status, outcome)
        this%opened = .false.
        this%position = 1_int64
        this%buffered = 0_int64
        if (allocated(this%buffer)) deallocate (this%buffer)
    end subroutine writer_close

    !> Hands the buffered bytes to the operating system.
    subroutine writer_flush(this, status)
        class(byte_writer_t), intent(inout) :: this
        type(fortio_status_t), intent(inout) :: status

        call status%clear()
        if (this%buffered == 0) return
        call write_at(this, this%buffer(:this%buffered), this%buffer_start, status)
        this%buffered = 0_int64
    end subroutine writer_flush

    !> Cuts or extends the file to `length` bytes, new ones are zero.
    subroutine writer_truncate(this, length, status)
        class(byte_writer_t), intent(inout) :: this
        integer(int64), intent(in) :: length
        type(fortio_status_t), intent(inout) :: status
        type(status_t) :: outcome

        call this%flush(status)
        if (.not. status%ok()) return
        call file_resize(this%file, length, outcome)
        call report(status, outcome)
    end subroutine writer_truncate

    subroutine writer_seek(this, position)
        class(byte_writer_t), intent(inout) :: this
        integer(int64), intent(in) :: position

        this%position = position
    end subroutine writer_seek

    subroutine writer_write_bytes(this, values, status)
        class(byte_writer_t), intent(inout) :: this
        integer(int8), contiguous, intent(in) :: values(:)
        type(fortio_status_t), intent(inout) :: status
        integer(int64) :: n, at

        call status%clear()
        n = size(values, kind=int64)
        if (n == 0) return
        at = this%position - this%buffer_start
        if (this%buffered > 0 .and. (at < 0 .or. at > this%buffered .or. at + n > CAPACITY)) then
            call this%flush(status)
            if (.not. status%ok()) return
        end if
        if (this%buffered == 0) then
            if (n >= DIRECT) then
                call write_at(this, values, this%position, status)
                if (status%ok()) this%position = this%position + n
                return
            end if
            if (.not. allocated(this%buffer)) allocate (this%buffer(CAPACITY))
            this%buffer_start = this%position
            at = 0
        end if
        this%buffer(at + 1:at + n) = values
        this%buffered = max(this%buffered, at + n)
        this%position = this%position + n
    end subroutine writer_write_bytes

    subroutine write_at(this, values, position, status)
        class(byte_writer_t), intent(inout) :: this
        integer(int8), contiguous, target, intent(in) :: values(:)
        integer(int64), intent(in) :: position
        type(fortio_status_t), intent(inout) :: status
        type(status_t) :: outcome

        call file_write_from(this%file, position - 1, c_loc(values), size(values, kind=int64), &
            outcome)
        call report(status, outcome)
    end subroutine write_at

    subroutine report(status, outcome)
        type(fortio_status_t), intent(inout) :: status
        type(status_t), intent(in) :: outcome

        call status%clear()
        if (.not. outcome%ok()) call status%set(FORTIO_EIO, outcome%message)
    end subroutine report

    subroutine buffer_reserve(this, more)
        class(byte_buffer_t), intent(inout) :: this
        integer(int64), intent(in) :: more
        integer(int8), allocatable :: grown(:)

        if (.not. allocated(this%bytes)) allocate (this%bytes(max(256_int64, more)))
        if (this%length + more <= size(this%bytes, kind=int64)) return
        allocate (grown(2 * (this%length + more)))
        grown(:this%length) = this%bytes(:this%length)
        call move_alloc(grown, this%bytes)
    end subroutine buffer_reserve

    subroutine buffer_add(this, values)
        class(byte_buffer_t), intent(inout) :: this
        integer(int8), intent(in) :: values(:)

        call this%reserve(size(values, kind=int64))
        this%bytes(this%length + 1:this%length + size(values, kind=int64)) = values
        this%length = this%length + size(values, kind=int64)
    end subroutine buffer_add

    subroutine buffer_add_text(this, text)
        class(byte_buffer_t), intent(inout) :: this
        character(len=*), intent(in) :: text

        call this%add(transfer(text, 0_int8, len(text)))
    end subroutine buffer_add_text

    !> The lowest `width` bytes of `value`, the lowest first.
    subroutine buffer_add_little(this, value, width)
        class(byte_buffer_t), intent(inout) :: this
        integer(int64), intent(in) :: value
        integer, intent(in) :: width
        integer :: i

        call this%reserve(int(width, int64))
        do i = 0, width - 1
            this%bytes(this%length + 1 + i) = byte_of(value, i)
        end do
        this%length = this%length + width
    end subroutine buffer_add_little

    !> The lowest `width` bytes of `value`, the highest first.
    subroutine buffer_add_big(this, value, width)
        class(byte_buffer_t), intent(inout) :: this
        integer(int64), intent(in) :: value
        integer, intent(in) :: width
        integer :: i

        call this%reserve(int(width, int64))
        do i = 0, width - 1
            this%bytes(this%length + width - i) = byte_of(value, i)
        end do
        this%length = this%length + width
    end subroutine buffer_add_big

    subroutine buffer_add_zeros(this, count)
        class(byte_buffer_t), intent(inout) :: this
        integer(int64), intent(in) :: count

        if (count <= 0) return
        call this%reserve(count)
        this%bytes(this%length + 1:this%length + count) = 0_int8
        this%length = this%length + count
    end subroutine buffer_add_zeros

    function buffer_view(this) result(bytes)
        class(byte_buffer_t), intent(in) :: this
        integer(int8), allocatable :: bytes(:)

        allocate (bytes(this%length))
        if (this%length > 0) bytes = this%bytes(:this%length)
    end function buffer_view

    pure integer(int8) function byte_of(value, i)
        integer(int64), intent(in) :: value
        integer, intent(in) :: i
        integer :: byte

        byte = int(ibits(value, 8 * i, 8))
        byte_of = int(byte - merge(256, 0, byte > 127), int8)
    end function byte_of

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
