module fortio_netcdf_classic
    use, intrinsic :: iso_c_binding, only: c_f_pointer, c_loc
    use, intrinsic :: iso_fortran_env, only: int8, int32, int64, real64
    use fortio_box, only: copy_box
    use fortio_byte_order, only: exchange, native_order
    use fortio_bytes, only: byte_reader_t
    use fortio_h5read, only: h5_element_type_t, convert_real64, decode_int64, H5_INTEGER, H5_FLOAT
    use fortio_status, only: fortio_status_t, FORTIO_EFORMAT, FORTIO_ENOTFOUND, &
        FORTIO_ENOTSUP, FORTIO_ERANGE, FORTIO_ESHAPE, FORTIO_ETYPE
    implicit none
    private

    integer(int32), parameter :: NC_DIMENSION = 10
    integer(int32), parameter :: NC_VARIABLE = 11
    integer(int32), parameter :: NC_ATTRIBUTE = 12

    integer, parameter :: ANY_RANK = -1

    integer, parameter, public :: NC_BYTE = 1
    integer, parameter, public :: NC_CHAR = 2
    integer, parameter, public :: NC_SHORT = 3
    integer, parameter, public :: NC_INT = 4
    integer, parameter, public :: NC_FLOAT = 5
    integer, parameter, public :: NC_DOUBLE = 6
    !> Types of netCDF-4 only.
    integer, parameter, public :: NC_UBYTE = 7, NC_USHORT = 8, NC_UINT = 9, NC_INT64 = 10, &
        NC_UINT64 = 11, NC_STRING = 12

    type, public :: classic_dimension_t
        character(len=:), allocatable :: name
        integer(int64) :: length = 0_int64
        logical :: unlimited = .false.
    end type classic_dimension_t

    type, public :: classic_attribute_t
        character(len=:), allocatable :: name
        integer :: type_code = 0
        integer :: element_count = 0
        integer(int8), allocatable :: bytes(:)
    end type classic_attribute_t

    type, public :: classic_variable_t
        character(len=:), allocatable :: name
        integer, allocatable :: dimension_ids(:)
        integer :: type_code = 0
        integer(int64) :: value_size = 0_int64
        integer(int64) :: begin_offset = 0_int64
        integer(int64) :: element_count = 0_int64
        logical :: record_variable = .false.
        integer :: attribute_count = 0
        type(classic_attribute_t), allocatable :: attributes(:)
    end type classic_variable_t

    type, public :: classic_file_t
        type(byte_reader_t) :: reader
        integer :: version = 0
        integer(int64) :: record_count = 0_int64
        integer(int64) :: record_size = 0_int64
        type(classic_dimension_t), allocatable :: dimensions(:)
        type(classic_attribute_t), allocatable :: global_attributes(:)
        type(classic_variable_t), allocatable :: variables(:)
        logical :: opened = .false.
    contains
        procedure :: open => classic_open
        procedure :: close => classic_close
        procedure :: variable_id => classic_variable_id
        procedure :: dimension_id => classic_dimension_id
        procedure :: variable_shape => classic_variable_shape
        procedure :: read_r64_box => classic_read_r64_box
        procedure :: read_i32_box => classic_read_i32_box
        procedure :: read_text => classic_read_text
        procedure :: read_i32_scalar => classic_read_i32_scalar
        procedure :: read_i32_1 => classic_read_i32_1
        procedure :: read_r64_scalar => classic_read_r64_scalar
        procedure :: read_r64_1 => classic_read_r64_1
        procedure :: read_r64_2 => classic_read_r64_2
        procedure :: read_r64_3 => classic_read_r64_3
    end type classic_file_t

    public :: convert_r64_to_i32, attribute_r64, attribute_i32

contains

    subroutine classic_open(this, path, status)
        class(classic_file_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        type(fortio_status_t), intent(inout) :: status
        integer(int8) :: magic(4)
        integer(int32) :: record_count_32

        call this%reader%open(path, status)
        if (.not. status%ok()) return

        call this%reader%read_bytes(magic, status)
        if (.not. status%ok()) return
        if (achar(byte_unsigned(magic(1))) /= "C") then
            call status%set(FORTIO_EFORMAT, "not a classic NetCDF file")
            call close_after_error(this)
            return
        end if
        if (achar(byte_unsigned(magic(2))) /= "D") then
            call status%set(FORTIO_EFORMAT, "not a classic NetCDF file")
            call close_after_error(this)
            return
        end if
        if (achar(byte_unsigned(magic(3))) /= "F") then
            call status%set(FORTIO_EFORMAT, "not a classic NetCDF file")
            call close_after_error(this)
            return
        end if

        this%version = byte_unsigned(magic(4))
        if (this%version /= 1 .and. this%version /= 2) then
            call status%set(FORTIO_ENOTSUP, "only CDF-1 and CDF-2 are supported")
            call close_after_error(this)
            return
        end if

        call this%reader%read_be_i32(record_count_32, status)
        if (.not. status%ok()) return
        this%record_count = unsigned_i32(record_count_32)
        call read_dimensions(this, status)
        if (.not. status%ok()) return
        call read_attributes(this%reader, this%global_attributes, status)
        if (.not. status%ok()) return
        call read_variables(this, status)
        if (.not. status%ok()) return
        call finalize_variable_layout(this, status)
        if (.not. status%ok()) return
        this%opened = .true.
    end subroutine classic_open

    subroutine classic_close(this, status)
        class(classic_file_t), intent(inout) :: this
        type(fortio_status_t), intent(inout) :: status

        call this%reader%close(status)
        this%opened = .false.
        if (allocated(this%dimensions)) deallocate(this%dimensions)
        if (allocated(this%global_attributes)) deallocate(this%global_attributes)
        if (allocated(this%variables)) deallocate(this%variables)
    end subroutine classic_close

    integer function classic_variable_id(this, name)
        class(classic_file_t), intent(in) :: this
        character(len=*), intent(in) :: name
        integer :: i

        classic_variable_id = 0
        do i = 1, size(this%variables)
            if (this%variables(i)%name == trim(name)) then
                classic_variable_id = i
                return
            end if
        end do
    end function classic_variable_id

    integer function classic_dimension_id(this, name)
        class(classic_file_t), intent(in) :: this
        character(len=*), intent(in) :: name
        integer :: i

        classic_dimension_id = 0
        do i = 1, size(this%dimensions)
            if (this%dimensions(i)%name == trim(name)) then
                classic_dimension_id = i
                return
            end if
        end do
    end function classic_dimension_id

    function classic_variable_shape(this, variable_id) result(shape)
        class(classic_file_t), intent(in) :: this
        integer, intent(in) :: variable_id
        integer(int64), allocatable :: shape(:)
        integer :: i, dimension_id, rank

        rank = size(this%variables(variable_id)%dimension_ids)
        allocate(shape(rank))
        do i = 1, size(shape)
            ! NetCDF stores dimensions in C order. The Fortran API presents
            ! the leftmost, contiguous Fortran dimension first.
            dimension_id = this%variables(variable_id)%dimension_ids(rank - i + 1) + 1
            shape(i) = this%dimensions(dimension_id)%length
            if (this%dimensions(dimension_id)%unlimited) shape(i) = this%record_count
        end do
    end function classic_variable_shape

    !> Elements start + 1 to start + count of every dimension, in file order, as numbers.
    subroutine classic_read_r64_box(this, id, start, count, values, status)
        class(classic_file_t), intent(inout) :: this
        integer, intent(in) :: id
        integer(int64), intent(in) :: start(:), count(:)
        real(real64), intent(out), contiguous, target :: values(:)
        type(fortio_status_t), intent(inout) :: status
        type(h5_element_type_t) :: t
        integer(int8), allocatable :: raw(:)
        integer(int8), pointer, contiguous :: bytes(:)

        call number_type(this%variables(id)%type_code, native_order(.true.), t, status)
        if (.not. status%ok() .or. size(values) == 0) return
        if (this%variables(id)%type_code == NC_DOUBLE) then
            call c_f_pointer(c_loc(values), bytes, [8 * size(values, kind=int64)])
            call read_native(this, id, start, count, bytes, status)
        else
            allocate (raw(t%size * size(values, kind=int64)))
            call read_native(this, id, start, count, raw, status)
            if (status%ok()) call convert_real64(raw, t, values, status)
        end if
    end subroutine classic_read_r64_box

    subroutine classic_read_i32_box(this, id, start, count, values, status)
        class(classic_file_t), intent(inout) :: this
        integer, intent(in) :: id
        integer(int64), intent(in) :: start(:), count(:)
        integer(int32), intent(out), contiguous, target :: values(:)
        type(fortio_status_t), intent(inout) :: status
        type(h5_element_type_t) :: t
        integer(int8), allocatable :: raw(:)
        integer(int8), pointer, contiguous :: bytes(:)
        integer(int64), allocatable :: whole(:)
        real(real64), allocatable :: numbers(:)

        call number_type(this%variables(id)%type_code, native_order(.true.), t, status)
        if (.not. status%ok() .or. size(values) == 0) return
        select case (this%variables(id)%type_code)
        case (NC_INT)
            call c_f_pointer(c_loc(values), bytes, [4 * size(values, kind=int64)])
            call read_native(this, id, start, count, bytes, status)
        case (NC_BYTE, NC_SHORT)
            allocate (raw(t%size * size(values, kind=int64)))
            call read_native(this, id, start, count, raw, status)
            if (status%ok()) call decode_int64(raw, t, whole, status)
            if (status%ok()) values = int(whole, int32)
        case default
            allocate (numbers(size(values)))
            call this%read_r64_box(id, start, count, numbers, status)
            if (status%ok()) call convert_r64_to_i32(numbers, values, status)
        end select
    end subroutine classic_read_i32_box

    !> The elements of a numeric netCDF type.
    subroutine number_type(type_code, little_endian, t, status)
        integer, intent(in) :: type_code
        logical, intent(in) :: little_endian
        type(h5_element_type_t), intent(out) :: t
        type(fortio_status_t), intent(inout) :: status

        call status%clear()
        t%size = int(type_width(type_code))
        t%little_endian = little_endian
        t%signed = type_code <= NC_DOUBLE .or. type_code == NC_INT64
        select case (type_code)
        case (NC_BYTE, NC_SHORT, NC_INT, NC_UBYTE:NC_UINT64)
            t%class = H5_INTEGER
        case (NC_FLOAT, NC_DOUBLE)
            t%class = H5_FLOAT
        case default
            call status%set(FORTIO_ETYPE, "variable is not numeric")
        end select
    end subroutine number_type

    !> Bytes of the elements of a box in the byte order of this machine.
    subroutine read_native(this, id, start, count, out, status)
        class(classic_file_t), intent(inout) :: this
        integer, intent(in) :: id
        integer(int64), intent(in) :: start(:), count(:)
        integer(int8), intent(inout), contiguous :: out(:)
        type(fortio_status_t), intent(inout) :: status
        integer(int8), pointer, contiguous :: file(:)
        integer(int8), allocatable :: swapped(:)
        integer(int64), allocatable :: shape(:)
        integer(int64) :: first, bytes, record, record_bytes
        integer :: width

        shape = this%variable_shape(id)
        shape = shape(size(shape):1:-1)
        width = int(type_width(this%variables(id)%type_code))
        if (.not. this%variables(id)%record_variable) then
            bytes = product(shape) * width
            file => this%reader%view(this%variables(id)%begin_offset, bytes, status)
            if (.not. status%ok()) return
            if (all(count(2:) == shape(2:)) .and. .not. native_order(.false.)) then
                ! One run of bytes, exchanged on the way.
                first = 0
                if (size(shape) > 0) first = start(1) * (bytes / max(shape(1), 1_int64))
                call exchange(file(first + 1:first + size(out)), width, out)
                return
            end if
            call copy_box(width, count, file, shape, start, out, count, 0 * start)
        else
            ! The records of all record variables follow each other.
            bytes = product(shape(2:)) * width
            record_bytes = product(count(2:)) * width
            do record = 0, count(1) - 1
                file => this%reader%view(this%variables(id)%begin_offset + &
                    (start(1) + record) * this%record_size, bytes, status)
                if (.not. status%ok()) return
                call copy_box(width, count(2:), file, shape(2:), start(2:), &
                    out(record * record_bytes + 1:(record + 1) * record_bytes), count(2:), &
                    0 * start(2:))
            end do
        end if
        if (native_order(.false.) .or. width == 1) return
        allocate (swapped(size(out, kind=int64)))
        call exchange(out, width, swapped)
        out = swapped
    end subroutine read_native

    !> The variable `name` and its shape in file order.
    logical function found(this, name, rank, id, shape, status)
        class(classic_file_t), intent(in) :: this
        character(len=*), intent(in) :: name
        integer, intent(in) :: rank
        integer, intent(out) :: id
        integer(int64), allocatable, intent(out) :: shape(:)
        type(fortio_status_t), intent(inout) :: status

        call status%clear()
        found = .false.
        id = this%variable_id(name)
        if (id == 0) then
            call status%set(FORTIO_ENOTFOUND, "variable not found: "//trim(name))
            return
        end if
        shape = this%variable_shape(id)
        shape = shape(size(shape):1:-1)
        found = rank == ANY_RANK .or. size(shape) == rank
        if (.not. found) call status%set(FORTIO_ESHAPE, "variable has another rank")
    end function found

    subroutine classic_read_i32_scalar(this, name, value, status)
        class(classic_file_t), intent(inout) :: this
        character(len=*), intent(in) :: name
        integer(int32), intent(out) :: value
        type(fortio_status_t), intent(inout) :: status
        integer(int64), allocatable :: shape(:)
        integer(int32) :: values(1)
        integer :: id

        if (.not. found(this, name, ANY_RANK, id, shape, status)) return
        if (product(shape) /= 1) then
            call status%set(FORTIO_ESHAPE, "variable is not scalar")
            return
        end if
        call this%read_i32_box(id, 0 * shape, shape, values, status)
        if (status%ok()) value = values(1)
    end subroutine classic_read_i32_scalar

    !> All elements of a variable of any rank.
    subroutine classic_read_i32_1(this, name, values, status)
        class(classic_file_t), intent(inout) :: this
        character(len=*), intent(in) :: name
        integer(int32), allocatable, intent(out) :: values(:)
        type(fortio_status_t), intent(inout) :: status
        integer(int64), allocatable :: shape(:)
        integer :: id

        if (.not. found(this, name, ANY_RANK, id, shape, status)) return
        allocate (values(product(shape)))
        call this%read_i32_box(id, 0 * shape, shape, values, status)
    end subroutine classic_read_i32_1

    subroutine classic_read_r64_scalar(this, name, value, status)
        class(classic_file_t), intent(inout) :: this
        character(len=*), intent(in) :: name
        real(real64), intent(out) :: value
        type(fortio_status_t), intent(inout) :: status
        integer(int64), allocatable :: shape(:)
        real(real64) :: values(1)
        integer :: id

        if (.not. found(this, name, ANY_RANK, id, shape, status)) return
        if (product(shape) /= 1) then
            call status%set(FORTIO_ESHAPE, "variable is not scalar")
            return
        end if
        call this%read_r64_box(id, 0 * shape, shape, values, status)
        if (status%ok()) value = values(1)
    end subroutine classic_read_r64_scalar

    subroutine classic_read_r64_1(this, name, values, status)
        class(classic_file_t), intent(inout) :: this
        character(len=*), intent(in) :: name
        real(real64), allocatable, intent(out) :: values(:)
        type(fortio_status_t), intent(inout) :: status
        integer(int64), allocatable :: shape(:)
        integer :: id

        if (.not. found(this, name, 1, id, shape, status)) return
        allocate (values(shape(1)))
        call this%read_r64_box(id, 0 * shape, shape, values, status)
    end subroutine classic_read_r64_1

    subroutine classic_read_r64_2(this, name, values, status)
        class(classic_file_t), intent(inout) :: this
        character(len=*), intent(in) :: name
        real(real64), allocatable, target, intent(out) :: values(:, :)
        type(fortio_status_t), intent(inout) :: status
        real(real64), pointer, contiguous :: flat(:)
        integer(int64), allocatable :: shape(:)
        integer :: id

        if (.not. found(this, name, 2, id, shape, status)) return
        allocate (values(shape(2), shape(1)))
        flat(1:size(values)) => values
        call this%read_r64_box(id, 0 * shape, shape, flat, status)
    end subroutine classic_read_r64_2

    subroutine classic_read_r64_3(this, name, values, status)
        class(classic_file_t), intent(inout) :: this
        character(len=*), intent(in) :: name
        real(real64), allocatable, target, intent(out) :: values(:, :, :)
        type(fortio_status_t), intent(inout) :: status
        real(real64), pointer, contiguous :: flat(:)
        integer(int64), allocatable :: shape(:)
        integer :: id

        if (.not. found(this, name, 3, id, shape, status)) return
        allocate (values(shape(3), shape(2), shape(1)))
        flat(1:size(values)) => values
        call this%read_r64_box(id, 0 * shape, shape, flat, status)
    end subroutine classic_read_r64_3

    !> All characters of a character variable, those of one string together.
    subroutine classic_read_text(this, id, text, status)
        class(classic_file_t), intent(inout) :: this
        integer, intent(in) :: id
        character(len=:), allocatable, intent(out) :: text
        type(fortio_status_t), intent(inout) :: status
        integer(int64), allocatable :: shape(:)
        integer(int8), allocatable :: bytes(:)
        integer :: i

        if (this%variables(id)%type_code /= NC_CHAR) then
            call status%set(FORTIO_ETYPE, "variable is not character data")
            return
        end if
        shape = this%variable_shape(id)
        shape = shape(size(shape):1:-1)
        allocate (bytes(product(shape)))
        call status%clear()
        if (size(bytes) > 0) call read_native(this, id, 0 * shape, shape, bytes, status)
        if (.not. status%ok()) return
        allocate (character(len=size(bytes)) :: text)
        do i = 1, size(bytes)
            text(i:i) = achar(byte_unsigned(bytes(i)))
        end do
    end subroutine classic_read_text

    !> The numbers of an attribute.
    subroutine attribute_r64(attribute, values, status)
        type(classic_attribute_t), intent(in) :: attribute
        real(real64), intent(out) :: values(:)
        type(fortio_status_t), intent(inout) :: status
        type(h5_element_type_t) :: t

        call number_type(attribute%type_code, .false., t, status)
        if (status%ok()) call convert_real64(attribute%bytes, t, values, status)
    end subroutine attribute_r64

    subroutine attribute_i32(attribute, values, status)
        type(classic_attribute_t), intent(in) :: attribute
        integer(int32), intent(out) :: values(:)
        type(fortio_status_t), intent(inout) :: status
        type(h5_element_type_t) :: t
        integer(int64), allocatable :: whole(:)

        call number_type(attribute%type_code, .false., t, status)
        if (status%ok()) call decode_int64(attribute%bytes, t, whole, status)
        if (.not. status%ok()) return
        if (any(whole > huge(1_int32) .or. whole < -huge(1_int32) - 1_int64)) then
            call status%set(FORTIO_ERANGE, "attribute does not fit 32-bit integers")
            return
        end if
        values = int(whole, int32)
    end subroutine attribute_i32

    !> Numbers without their fraction.
    subroutine convert_r64_to_i32(values, converted, status)
        real(real64), intent(in) :: values(:)
        integer(int32), intent(out) :: converted(:)
        type(fortio_status_t), intent(inout) :: status

        ! Not a number fails the comparison too.
        if (.not. all(abs(values + 0.5_real64) <= 2147483647.5_real64)) then
            call status%set(FORTIO_ERANGE, "numeric value is outside integer range")
            return
        end if
        converted = int(values, int32)
    end subroutine convert_r64_to_i32

    subroutine read_dimensions(this, status)
        class(classic_file_t), intent(inout) :: this
        type(fortio_status_t), intent(inout) :: status
        integer(int32) :: tag, count, length
        integer :: i

        call this%reader%read_be_i32(tag, status)
        if (.not. status%ok()) return
        call this%reader%read_be_i32(count, status)
        if (.not. status%ok()) return
        if (tag == 0 .and. count == 0) then
            allocate(this%dimensions(0))
            return
        end if
        if (tag /= NC_DIMENSION .or. count < 0) then
            call status%set(FORTIO_EFORMAT, "invalid NetCDF dimension list")
            return
        end if
        allocate(this%dimensions(count))
        do i = 1, count
            call read_name(this%reader, this%dimensions(i)%name, status)
            if (.not. status%ok()) return
            call this%reader%read_be_i32(length, status)
            if (.not. status%ok()) return
            this%dimensions(i)%length = unsigned_i32(length)
            this%dimensions(i)%unlimited = length == 0
        end do
    end subroutine read_dimensions

    subroutine read_variables(this, status)
        class(classic_file_t), intent(inout) :: this
        type(fortio_status_t), intent(inout) :: status
        integer(int32) :: tag, count, rank, id, type_code, value_size, begin_32
        integer(int64) :: begin_64
        integer :: i, j

        call this%reader%read_be_i32(tag, status)
        if (.not. status%ok()) return
        call this%reader%read_be_i32(count, status)
        if (.not. status%ok()) return
        if (tag == 0 .and. count == 0) then
            allocate(this%variables(0))
            return
        end if
        if (tag /= NC_VARIABLE .or. count < 0) then
            call status%set(FORTIO_EFORMAT, "invalid NetCDF variable list")
            return
        end if
        allocate(this%variables(count))
        do i = 1, count
            call read_name(this%reader, this%variables(i)%name, status)
            if (.not. status%ok()) return
            call this%reader%read_be_i32(rank, status)
            if (.not. status%ok()) return
            if (rank < 0) then
                call status%set(FORTIO_EFORMAT, "negative NetCDF variable rank")
                return
            end if
            allocate(this%variables(i)%dimension_ids(rank))
            do j = 1, rank
                call this%reader%read_be_i32(id, status)
                if (.not. status%ok()) return
                this%variables(i)%dimension_ids(j) = id
            end do
            call read_attributes(this%reader, this%variables(i)%attributes, status)
            if (.not. status%ok()) return
            this%variables(i)%attribute_count = size(this%variables(i)%attributes)
            call this%reader%read_be_i32(type_code, status)
            if (.not. status%ok()) return
            this%variables(i)%type_code = type_code
            call this%reader%read_be_i32(value_size, status)
            if (.not. status%ok()) return
            this%variables(i)%value_size = unsigned_i32(value_size)
            begin_64 = 0
            if (this%version == 2) then
                call this%reader%read_be_i32(begin_32, status)
                if (.not. status%ok()) return
                begin_64 = ishft(unsigned_i32(begin_32), 32)
            end if
            call this%reader%read_be_i32(begin_32, status)
            if (.not. status%ok()) return
            this%variables(i)%begin_offset = begin_64 + unsigned_i32(begin_32)
        end do
    end subroutine read_variables

    subroutine finalize_variable_layout(this, status)
        class(classic_file_t), intent(inout) :: this
        type(fortio_status_t), intent(inout) :: status
        integer(int64), allocatable :: shape(:)
        integer :: i, last

        call status%clear()
        last = 0
        this%record_size = 0_int64
        do i = 1, size(this%variables)
            shape = this%variable_shape(i)
            this%variables(i)%element_count = product(shape)
            if (size(this%variables(i)%dimension_ids) > 0) then
                this%variables(i)%record_variable = &
                    this%dimensions(this%variables(i)%dimension_ids(1) + 1)%unlimited
            end if
            if (this%variables(i)%record_variable) then
                this%record_size = this%record_size + this%variables(i)%value_size
                last = i
            end if
        end do
        if (last == 0) return
        ! The records of a single record variable are not padded to four bytes.
        if (count(this%variables%record_variable) == 1) then
            shape = this%variable_shape(last)
            this%record_size = product(shape(:size(shape) - 1)) * &
                type_width(this%variables(last)%type_code)
        end if
    end subroutine finalize_variable_layout

    subroutine read_attributes(reader, attributes, status)
        type(byte_reader_t), intent(inout) :: reader
        type(classic_attribute_t), allocatable, intent(out) :: attributes(:)
        type(fortio_status_t), intent(inout) :: status
        integer(int32) :: tag, count, type_code, element_count
        integer(int64) :: bytes
        integer :: i
        character(len=:), allocatable :: attribute_name

        call reader%read_be_i32(tag, status)
        if (.not. status%ok()) return
        call reader%read_be_i32(count, status)
        if (.not. status%ok()) return
        if (tag == 0 .and. count == 0) then
            allocate(attributes(0))
            return
        end if
        if (tag /= NC_ATTRIBUTE .or. count < 0) then
            call status%set(FORTIO_EFORMAT, "invalid NetCDF attribute list")
            return
        end if
        allocate(attributes(count))
        do i = 1, count
            call read_name(reader, attribute_name, status)
            if (.not. status%ok()) return
            attributes(i)%name = attribute_name
            call reader%read_be_i32(type_code, status)
            if (.not. status%ok()) return
            call reader%read_be_i32(element_count, status)
            if (.not. status%ok()) return
            attributes(i)%type_code = type_code
            attributes(i)%element_count = element_count
            bytes = int(element_count, int64)*type_width(type_code)
            if (bytes < 0 .or. type_code > NC_DOUBLE) then
                call status%set(FORTIO_EFORMAT, "invalid NetCDF attribute")
                return
            end if
            allocate(attributes(i)%bytes(bytes))
            call reader%read_bytes(attributes(i)%bytes, status)
            if (.not. status%ok()) return
            call reader%seek(reader%position + padded_size(bytes) - bytes)
        end do
    end subroutine read_attributes

    subroutine read_name(reader, name, status)
        type(byte_reader_t), intent(inout) :: reader
        character(len=:), allocatable, intent(out) :: name
        type(fortio_status_t), intent(inout) :: status
        integer(int32) :: length
        integer(int8), allocatable :: bytes(:)
        integer :: i

        call reader%read_be_i32(length, status)
        if (.not. status%ok()) return
        if (length < 0) then
            call status%set(FORTIO_EFORMAT, "negative NetCDF name length")
            return
        end if
        allocate(bytes(length))
        call reader%read_bytes(bytes, status)
        if (.not. status%ok()) return
        allocate(character(len=length) :: name)
        do i = 1, length
            name(i:i) = achar(byte_unsigned(bytes(i)))
        end do
        call reader%seek(reader%position + padded_size(int(length, int64)) - length)
    end subroutine read_name

    subroutine close_after_error(this)
        class(classic_file_t), intent(inout) :: this
        type(fortio_status_t) :: ignored

        call this%reader%close(ignored)
    end subroutine close_after_error

    pure integer function byte_unsigned(value)
        integer(int8), intent(in) :: value

        byte_unsigned = iand(int(value), 255)
    end function byte_unsigned

    pure integer(int64) function unsigned_i32(value)
        integer(int32), intent(in) :: value

        unsigned_i32 = iand(int(value, int64), int(z'ffffffff', int64))
    end function unsigned_i32

    pure integer(int64) function padded_size(value)
        integer(int64), intent(in) :: value

        padded_size = 4_int64*((value + 3_int64)/4_int64)
    end function padded_size

    pure integer(int64) function type_width(type_code)
        integer, intent(in) :: type_code

        select case (type_code)
        case (NC_BYTE, NC_CHAR, NC_UBYTE)
            type_width = 1
        case (NC_SHORT, NC_USHORT)
            type_width = 2
        case (NC_INT, NC_FLOAT, NC_UINT)
            type_width = 4
        case (NC_DOUBLE, NC_INT64, NC_UINT64)
            type_width = 8
        case default
            type_width = -1
        end select
    end function type_width

end module fortio_netcdf_classic
