!> HDF5 files read by path into Fortran arrays, dimensions in Fortran order.
module fortio_hdf5_reader
    use, intrinsic :: iso_fortran_env, only: int8, int32, int64, real64
    use fortio_h5read, only: h5_reader_t, h5_type_t, h5_element_type_t, decode_int64, &
        decode_real64, H5_INTEGER, H5_FLOAT, H5_STRING
    use fortio_h5write, only: h5_writer_t
    use fortio_status, only: fortio_status_t, FORTIO_ENOTFOUND, FORTIO_ENOTSUP, &
        FORTIO_ESHAPE, FORTIO_ETYPE
    use fortio_string, only: string_t, assignment(=), len
    implicit none
    private

    type, public :: hdf5_attribute_t
        character(len=256) :: name = ""
        integer(int32), allocatable :: values_i32(:)
        integer(int64), allocatable :: values_i64(:)
        real(real64), allocatable :: values_r64(:)
        character(len=:), allocatable :: value_text
        !> The numbers as they are stored.
        type(h5_element_type_t) :: element
        integer(int8), allocatable :: raw(:)
    end type hdf5_attribute_t

    type, public :: hdf5_file_t
        private
        type(h5_reader_t) :: file
    contains
        procedure :: open => hdf5_open
        procedure :: close => hdf5_close
        procedure :: read_i32_scalar => hdf5_read_i32_scalar
        procedure :: read_i32_1 => hdf5_read_i32_1
        procedure :: read_i32_2 => hdf5_read_i32_2
        procedure :: read_i32_3 => hdf5_read_i32_3
        procedure :: read_i64_1 => hdf5_read_i64_1
        procedure :: read_r64_scalar => hdf5_read_r64_scalar
        procedure :: read_r64_1 => hdf5_read_r64_1
        procedure :: read_r64_2 => hdf5_read_r64_2
        procedure :: read_into_r64_2 => hdf5_read_into_r64_2
        procedure :: read_r64_3 => hdf5_read_r64_3
        procedure :: read_r64_4 => hdf5_read_r64_4
        procedure :: read_r64_5 => hdf5_read_r64_5
        procedure :: read_numeric_r64_flat => hdf5_read_numeric_r64_flat
        procedure :: read_numeric_r64_box => hdf5_read_numeric_r64_box
        procedure :: read_i32_box => hdf5_read_i32_box
        procedure :: read_c64_1 => hdf5_read_c64_1
        procedure :: read_c64_2 => hdf5_read_c64_2
        procedure :: read_c64_3 => hdf5_read_c64_3
        procedure :: read_i32_attribute => hdf5_read_i32_attribute
        procedure :: read_text_scalar => hdf5_read_text_scalar
        procedure :: read_text_flat => hdf5_read_text_flat
        procedure :: exists => hdf5_exists
        procedure :: describe => hdf5_describe
        procedure :: list_children => hdf5_list_children
        procedure :: get_attributes => hdf5_get_attributes
        procedure :: copy_object => hdf5_copy_object
    end type hdf5_file_t

contains

    subroutine hdf5_open(this, path, status)
        class(hdf5_file_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        type(fortio_status_t), intent(inout) :: status

        call this%file%open(path, status)
    end subroutine hdf5_open

    subroutine hdf5_close(this, status)
        class(hdf5_file_t), intent(inout) :: this
        type(fortio_status_t), intent(inout) :: status

        call this%file%close(status)
    end subroutine hdf5_close

    subroutine hdf5_describe(this, path, is_group, type_class, dimensions, status, element_size, &
            signed)
        class(hdf5_file_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        logical, intent(out) :: is_group
        integer, intent(out) :: type_class
        !> In file order.
        integer(int64), allocatable, intent(out) :: dimensions(:)
        type(fortio_status_t), intent(inout) :: status
        integer, intent(out), optional :: element_size
        logical, intent(out), optional :: signed
        type(h5_type_t) :: t

        call this%file%inspect(clean(path), t, dimensions, status)
        is_group = .not. allocated(dimensions)
        type_class = t%class
        if (present(element_size)) element_size = t%size
        if (present(signed)) signed = t%signed
        if (status%ok() .and. is_group) allocate (dimensions(0))
    end subroutine hdf5_describe

    subroutine hdf5_list_children(this, path, names, group_flags, status)
        class(hdf5_file_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        character(len=:), allocatable, intent(out) :: names(:)
        logical, allocatable, intent(out) :: group_flags(:)
        type(fortio_status_t), intent(inout) :: status
        type(string_t), allocatable :: children(:)
        type(h5_type_t) :: t
        integer(int64), allocatable :: dimensions(:)
        integer :: i, width

        call this%file%children(clean(path), children, status)
        if (.not. status%ok()) return
        width = 1
        do i = 1, size(children)
            width = max(width, len(children(i)))
        end do
        allocate (character(len=width) :: names(size(children)))
        allocate (group_flags(size(children)))
        do i = 1, size(children)
            names(i) = children(i)%str()
            call this%file%inspect(clean(path) // "/" // children(i)%str(), t, dimensions, status)
            if (.not. status%ok()) return
            group_flags(i) = .not. allocated(dimensions)
        end do
    end subroutine hdf5_list_children

    !> Integer, floating-point and fixed-width text attributes, the others left out.
    !> Adds a copy of the object `path` as `copy` to the file of `writer`.
    subroutine hdf5_copy_object(this, path, writer, copy, status)
        class(hdf5_file_t), intent(inout) :: this
        character(len=*), intent(in) :: path, copy
        type(h5_writer_t), intent(inout) :: writer
        type(fortio_status_t), intent(inout) :: status

        call writer%copy(this%file, clean(path), copy, status)
    end subroutine hdf5_copy_object

    subroutine hdf5_get_attributes(this, path, attributes, status)
        class(hdf5_file_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        type(hdf5_attribute_t), allocatable, intent(out) :: attributes(:)
        type(fortio_status_t), intent(inout) :: status
        type(string_t), allocatable :: names(:)
        type(hdf5_attribute_t) :: item
        type(hdf5_attribute_t), allocatable :: all(:)
        type(h5_type_t) :: t
        integer(int8), allocatable :: raw(:)
        integer(int64), allocatable :: dimensions(:)
        integer :: i, n

        call this%file%attribute_names(clean(path), names, status)
        if (.not. status%ok()) return
        allocate (all(size(names)))
        n = 0
        do i = 1, size(names)
            call this%file%attribute_raw(clean(path), names(i)%str(), raw, t, dimensions, status)
            if (.not. status%ok()) return
            if (.not. represented(names(i)%str(), t, raw, item)) cycle
            n = n + 1
            all(n) = item
        end do
        attributes = all(:n)
    end subroutine hdf5_get_attributes

    logical function represented(name, t, raw, item)
        character(len=*), intent(in) :: name
        type(h5_type_t), intent(in) :: t
        integer(int8), intent(in), contiguous :: raw(:)
        type(hdf5_attribute_t), intent(out) :: item
        type(fortio_status_t) :: status
        integer(int64), allocatable :: whole(:)

        represented = .false.
        item%name = name
        select case (t%class)
        case (H5_INTEGER)
            call decode_int64(raw, t, whole, status)
            if (.not. status%ok()) return
            if (t%size < 4 .or. (t%size == 4 .and. t%signed)) then
                item%values_i32 = int(whole, int32)
            else
                item%values_i64 = whole
            end if
        case (H5_FLOAT)
            call decode_real64(raw, t, item%values_r64, status)
            if (.not. status%ok()) return
        case (H5_STRING)
            ! An empty text has no element.
            if (size(raw) /= t%size .and. size(raw) /= 0) return
            item%value_text = trim(text_of(raw, " "))
        case default
            return
        end select
        item%element = t%h5_element_type_t
        item%raw = raw
        represented = .true.
    end function represented

    subroutine hdf5_read_i32_attribute(this, path, name, values, found, status)
        class(hdf5_file_t), intent(inout) :: this
        character(len=*), intent(in) :: path, name
        integer(int32), allocatable, intent(out) :: values(:)
        logical, intent(out) :: found
        type(fortio_status_t), intent(inout) :: status
        type(h5_type_t) :: t
        integer(int8), allocatable :: raw(:)
        integer(int64), allocatable :: dimensions(:), whole(:)

        found = .false.
        allocate (values(0))
        call this%file%inspect(clean(path), t, dimensions, status)
        if (.not. status%ok()) return
        call this%file%attribute_raw(clean(path), name, raw, t, dimensions, status)
        if (status%code == FORTIO_ENOTFOUND) then
            call status%clear()
            return
        end if
        if (.not. status%ok()) return
        if (t%class /= H5_INTEGER) then
            call status%set(FORTIO_ETYPE, "HDF5 attribute is not an integer")
            return
        end if
        call decode_int64(raw, t, whole, status)
        if (.not. status%ok()) return
        if (any(whole > huge(1_int32) .or. whole < -huge(1_int32) - 1_int64)) then
            call status%set(FORTIO_ETYPE, "64-bit HDF5 attribute does not fit a 32-bit integer")
            return
        end if
        values = int(whole, int32)
        found = .true.
    end subroutine hdf5_read_i32_attribute

    !> A single string: all bytes of a fixed-width one, the text of a variable-length one.
    subroutine hdf5_read_text_scalar(this, path, value, status)
        class(hdf5_file_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        character(len=:), allocatable, intent(out) :: value
        type(fortio_status_t), intent(inout) :: status
        type(h5_type_t) :: t
        type(string_t), allocatable :: text(:)
        integer(int8), allocatable :: raw(:)
        integer(int64), allocatable :: dimensions(:)

        if (.not. selected(this, path, t, dimensions, status)) return
        if (t%class /= H5_STRING .and. .not. t%vlen_string) then
            call status%set(FORTIO_ETYPE, "dataset is not a string")
            return
        end if
        if (size(dimensions) /= 0) then
            call status%set(FORTIO_ESHAPE, "string dataset is not scalar")
            return
        end if
        if (t%vlen_string) then
            call this%file%read(clean(path), text, status)
            if (status%ok()) value = text(1)%str()
        else
            allocate (raw(t%size))
            call this%file%read_bytes(dimensions, dimensions, raw, status)
            if (status%ok()) value = text_of(raw)
        end if
    end subroutine hdf5_read_text_scalar

    !> All characters of a fixed-width string dataset of any rank and filter,
    !> elements in storage order, each element_size characters wide.
    subroutine hdf5_read_text_flat(this, path, value, status)
        class(hdf5_file_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        character(len=:), allocatable, intent(out) :: value
        type(fortio_status_t), intent(inout) :: status
        type(h5_type_t) :: t
        integer(int8), allocatable :: raw(:)
        integer(int64), allocatable :: dimensions(:)

        if (.not. selected(this, path, t, dimensions, status)) return
        if (t%class /= H5_STRING) then
            call status%set(FORTIO_ETYPE, "dataset is not a fixed-width string")
            return
        end if
        call this%file%read_raw(clean(path), raw, t, dimensions, status)
        if (status%ok()) value = text_of(raw)
    end subroutine hdf5_read_text_flat

    subroutine hdf5_exists(this, path, exists, status)
        class(hdf5_file_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        logical, intent(out) :: exists
        type(fortio_status_t), intent(inout) :: status
        type(h5_type_t) :: t
        integer(int64), allocatable :: dimensions(:)

        call this%file%inspect(clean(path), t, dimensions, status)
        exists = status%ok()
        if (status%code == FORTIO_ENOTFOUND) call status%clear()
    end subroutine hdf5_exists

    !> Integers and floating-point numbers of any width and rank, in file order.
    subroutine hdf5_read_numeric_r64_flat(this, path, values, status)
        class(hdf5_file_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        real(real64), allocatable, intent(out) :: values(:)
        type(fortio_status_t), intent(inout) :: status
        type(h5_type_t) :: t
        integer(int64), allocatable :: dimensions(:)

        if (.not. selected(this, path, t, dimensions, status)) return
        allocate (values(max(product(dimensions), 0_int64)))
        call this%file%read_real64_box(0 * dimensions, dimensions, values, status)
    end subroutine hdf5_read_numeric_r64_flat

    !> Elements start + 1 to start + count of every dimension, in file order.
    subroutine hdf5_read_numeric_r64_box(this, path, start, count, values, status)
        class(hdf5_file_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        integer(int64), intent(in) :: start(:), count(:)
        real(real64), intent(out), contiguous :: values(:)
        type(fortio_status_t), intent(inout) :: status

        if (box_fits(this, path, start, count, size(values, kind=int64), status)) &
            call this%file%read_real64_box(start, count, values, status)
    end subroutine hdf5_read_numeric_r64_box

    subroutine hdf5_read_i32_box(this, path, start, count, values, status)
        class(hdf5_file_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        integer(int64), intent(in) :: start(:), count(:)
        integer(int32), intent(out), contiguous :: values(:)
        type(fortio_status_t), intent(inout) :: status

        if (box_fits(this, path, start, count, size(values, kind=int64), status)) &
            call this%file%read_int32_box(start, count, values, status)
    end subroutine hdf5_read_i32_box

    !> Select the dataset `path` and check a box of `elements` elements.
    logical function box_fits(this, path, start, count, elements, status)
        class(hdf5_file_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        integer(int64), intent(in) :: start(:), count(:), elements
        type(fortio_status_t), intent(inout) :: status
        type(h5_type_t) :: t
        integer(int64), allocatable :: dimensions(:)

        box_fits = .false.
        if (.not. selected(this, path, t, dimensions, status)) return
        if (size(start) /= size(dimensions) .or. size(count) /= size(dimensions)) then
            call status%set(FORTIO_ESHAPE, "the box and the dataset have different ranks")
        else if (any(start < 0 .or. count < 0 .or. start > dimensions - count) .or. &
            product(count) /= elements) then
            call status%set(FORTIO_ESHAPE, "the box does not fit the dataset")
        else
            box_fits = .true.
        end if
    end function box_fits

    subroutine hdf5_read_i64_1(this, path, values, status)
        class(hdf5_file_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        integer(int64), allocatable, intent(out) :: values(:)
        type(fortio_status_t), intent(inout) :: status
        type(h5_type_t) :: t
        integer(int64), allocatable :: dimensions(:)

        if (.not. selected(this, path, t, dimensions, status)) return
        if (.not. has_rank(dimensions, 1, status)) return
        if (.not. signed_integer(t, 8, status)) return
        call this%file%read(clean(path), values, status)
    end subroutine hdf5_read_i64_1

    subroutine hdf5_read_into_r64_2(this, path, values, status)
        class(hdf5_file_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        real(real64), contiguous, target, intent(out) :: values(:, :)
        type(fortio_status_t), intent(inout) :: status
        type(h5_type_t) :: t
        integer(int64), allocatable :: dimensions(:)
        real(real64), pointer, contiguous :: flat(:)

        if (.not. selected(this, path, t, dimensions, status)) return
        if (.not. floating(t, status)) return
        if (.not. has_rank(dimensions, 2, status)) return
        if (any(shape(values, kind=int64) /= dimensions([2, 1]))) then
            call status%set(FORTIO_ESHAPE, "destination shape does not match dataset")
            return
        end if
        flat(1:size(values)) => values
        call this%file%read_real64_box(0 * dimensions, dimensions, flat, status)
    end subroutine hdf5_read_into_r64_2

    subroutine hdf5_read_i32_scalar(this, path, value, status)
        class(hdf5_file_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        integer(int32), intent(out) :: value
        type(fortio_status_t), intent(inout) :: status
        type(h5_type_t) :: t
        integer(int64), allocatable :: dimensions(:)
        integer(int32) :: values(1)

        if (.not. selected(this, path, t, dimensions, status)) return
        if (.not. signed_integer(t, 4, status)) return
        if (product(dimensions) /= 1) then
            call status%set(FORTIO_ESHAPE, "dataset is not scalar")
            return
        end if
        call this%file%read_int32_box(0 * dimensions, dimensions, values, status)
        if (status%ok()) value = values(1)
    end subroutine hdf5_read_i32_scalar

    subroutine hdf5_read_i32_1(this, path, values, status)
        class(hdf5_file_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        integer(int32), allocatable, intent(out) :: values(:)
        type(fortio_status_t), intent(inout) :: status
        type(h5_type_t) :: t
        integer(int64), allocatable :: dimensions(:)

        if (.not. selected(this, path, t, dimensions, status)) return
        if (.not. signed_integer(t, 4, status)) return
        if (.not. has_rank(dimensions, 1, status)) return
        allocate (values(dimensions(1)))
        call this%file%read_int32_box(0 * dimensions, dimensions, values, status)
    end subroutine hdf5_read_i32_1

    subroutine hdf5_read_i32_2(this, path, values, status)
        class(hdf5_file_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        integer(int32), allocatable, target, intent(out) :: values(:, :)
        type(fortio_status_t), intent(inout) :: status
        type(h5_type_t) :: t
        integer(int64), allocatable :: dimensions(:)
        integer(int32), pointer, contiguous :: flat(:)

        if (.not. selected(this, path, t, dimensions, status)) return
        if (.not. signed_integer(t, 4, status)) return
        if (.not. has_rank(dimensions, 2, status)) return
        allocate (values(dimensions(2), dimensions(1)))
        flat(1:size(values)) => values
        call this%file%read_int32_box(0 * dimensions, dimensions, flat, status)
    end subroutine hdf5_read_i32_2

    subroutine hdf5_read_i32_3(this, path, values, status)
        class(hdf5_file_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        integer(int32), allocatable, target, intent(out) :: values(:, :, :)
        type(fortio_status_t), intent(inout) :: status
        type(h5_type_t) :: t
        integer(int64), allocatable :: dimensions(:)
        integer(int32), pointer, contiguous :: flat(:)

        if (.not. selected(this, path, t, dimensions, status)) return
        if (.not. signed_integer(t, 4, status)) return
        if (.not. has_rank(dimensions, 3, status)) return
        allocate (values(dimensions(3), dimensions(2), dimensions(1)))
        flat(1:size(values)) => values
        call this%file%read_int32_box(0 * dimensions, dimensions, flat, status)
    end subroutine hdf5_read_i32_3

    subroutine hdf5_read_r64_scalar(this, path, value, status)
        class(hdf5_file_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        real(real64), intent(out) :: value
        type(fortio_status_t), intent(inout) :: status
        type(h5_type_t) :: t
        integer(int64), allocatable :: dimensions(:)
        real(real64) :: values(1)

        if (.not. selected(this, path, t, dimensions, status)) return
        if (.not. floating(t, status)) return
        if (product(dimensions) /= 1) then
            call status%set(FORTIO_ESHAPE, "dataset is not scalar")
            return
        end if
        call this%file%read_real64_box(0 * dimensions, dimensions, values, status)
        if (status%ok()) value = values(1)
    end subroutine hdf5_read_r64_scalar

    subroutine hdf5_read_r64_1(this, path, values, status)
        class(hdf5_file_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        real(real64), allocatable, intent(out) :: values(:)
        type(fortio_status_t), intent(inout) :: status
        type(h5_type_t) :: t
        integer(int64), allocatable :: dimensions(:)

        if (.not. selected(this, path, t, dimensions, status)) return
        if (.not. floating(t, status)) return
        if (.not. has_rank(dimensions, 1, status)) return
        allocate (values(dimensions(1)))
        call this%file%read_real64_box(0 * dimensions, dimensions, values, status)
    end subroutine hdf5_read_r64_1

    subroutine hdf5_read_r64_2(this, path, values, status)
        class(hdf5_file_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        real(real64), allocatable, target, intent(out) :: values(:, :)
        type(fortio_status_t), intent(inout) :: status
        type(h5_type_t) :: t
        integer(int64), allocatable :: dimensions(:)
        real(real64), pointer, contiguous :: flat(:)

        if (.not. selected(this, path, t, dimensions, status)) return
        if (.not. floating(t, status)) return
        if (.not. has_rank(dimensions, 2, status)) return
        allocate (values(dimensions(2), dimensions(1)))
        flat(1:size(values)) => values
        call this%file%read_real64_box(0 * dimensions, dimensions, flat, status)
    end subroutine hdf5_read_r64_2

    subroutine hdf5_read_r64_3(this, path, values, status)
        class(hdf5_file_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        real(real64), allocatable, target, intent(out) :: values(:, :, :)
        type(fortio_status_t), intent(inout) :: status
        type(h5_type_t) :: t
        integer(int64), allocatable :: dimensions(:)
        real(real64), pointer, contiguous :: flat(:)

        if (.not. selected(this, path, t, dimensions, status)) return
        if (.not. floating(t, status)) return
        if (.not. has_rank(dimensions, 3, status)) return
        allocate (values(dimensions(3), dimensions(2), dimensions(1)))
        flat(1:size(values)) => values
        call this%file%read_real64_box(0 * dimensions, dimensions, flat, status)
    end subroutine hdf5_read_r64_3

    subroutine hdf5_read_r64_4(this, path, values, status)
        class(hdf5_file_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        real(real64), allocatable, target, intent(out) :: values(:, :, :, :)
        type(fortio_status_t), intent(inout) :: status
        type(h5_type_t) :: t
        integer(int64), allocatable :: dimensions(:)
        real(real64), pointer, contiguous :: flat(:)

        if (.not. selected(this, path, t, dimensions, status)) return
        if (.not. floating(t, status)) return
        if (.not. has_rank(dimensions, 4, status)) return
        allocate (values(dimensions(4), dimensions(3), dimensions(2), dimensions(1)))
        flat(1:size(values)) => values
        call this%file%read_real64_box(0 * dimensions, dimensions, flat, status)
    end subroutine hdf5_read_r64_4

    subroutine hdf5_read_r64_5(this, path, values, status)
        class(hdf5_file_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        real(real64), allocatable, target, intent(out) :: values(:, :, :, :, :)
        type(fortio_status_t), intent(inout) :: status
        type(h5_type_t) :: t
        integer(int64), allocatable :: dimensions(:)
        real(real64), pointer, contiguous :: flat(:)

        if (.not. selected(this, path, t, dimensions, status)) return
        if (.not. floating(t, status)) return
        if (.not. has_rank(dimensions, 5, status)) return
        allocate (values(dimensions(5), dimensions(4), dimensions(3), dimensions(2), dimensions(1)))
        flat(1:size(values)) => values
        call this%file%read_real64_box(0 * dimensions, dimensions, flat, status)
    end subroutine hdf5_read_r64_5

    subroutine hdf5_read_c64_1(this, path, values, status)
        class(hdf5_file_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        complex(real64), allocatable, intent(out) :: values(:)
        type(fortio_status_t), intent(inout) :: status
        type(h5_type_t) :: t
        integer(int64), allocatable :: dimensions(:)

        if (.not. selected(this, path, t, dimensions, status)) return
        if (.not. complex_numbers(t, status)) return
        if (.not. has_rank(dimensions, 1, status)) return
        call this%file%read(clean(path), values, status)
    end subroutine hdf5_read_c64_1

    subroutine hdf5_read_c64_2(this, path, values, status)
        class(hdf5_file_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        complex(real64), allocatable, intent(out) :: values(:, :)
        type(fortio_status_t), intent(inout) :: status
        type(h5_type_t) :: t
        integer(int64), allocatable :: dimensions(:)
        complex(real64), allocatable :: flat(:)

        if (.not. selected(this, path, t, dimensions, status)) return
        if (.not. complex_numbers(t, status)) return
        if (.not. has_rank(dimensions, 2, status)) return
        call this%file%read(clean(path), flat, status)
        if (status%ok()) values = reshape(flat, [dimensions(2), dimensions(1)])
    end subroutine hdf5_read_c64_2

    subroutine hdf5_read_c64_3(this, path, values, status)
        class(hdf5_file_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        complex(real64), allocatable, intent(out) :: values(:, :, :)
        type(fortio_status_t), intent(inout) :: status
        type(h5_type_t) :: t
        integer(int64), allocatable :: dimensions(:)
        complex(real64), allocatable :: flat(:)

        if (.not. selected(this, path, t, dimensions, status)) return
        if (.not. complex_numbers(t, status)) return
        if (.not. has_rank(dimensions, 3, status)) return
        call this%file%read(clean(path), flat, status)
        if (status%ok()) values = reshape(flat, [dimensions(3), dimensions(2), dimensions(1)])
    end subroutine hdf5_read_c64_3

    ! ------------------------------------------------------------------ helpers

    !> Select the dataset `path`.
    logical function selected(this, path, t, dimensions, status)
        class(hdf5_file_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        type(h5_type_t), intent(out) :: t
        integer(int64), allocatable, intent(out) :: dimensions(:)
        type(fortio_status_t), intent(inout) :: status

        call this%file%inspect(clean(path), t, dimensions, status)
        if (status%ok() .and. .not. allocated(dimensions)) &
            call status%set(FORTIO_ETYPE, clean(path) // " is not a dataset")
        selected = status%ok()
    end function selected

    logical function has_rank(dimensions, rank, status)
        integer(int64), intent(in) :: dimensions(:)
        integer, intent(in) :: rank
        type(fortio_status_t), intent(inout) :: status
        character(len=48) :: message

        has_rank = size(dimensions) == rank
        if (has_rank) return
        write (message, '("dataset rank does not match rank ",i0)') rank
        call status%set(FORTIO_ESHAPE, trim(message))
    end function has_rank

    logical function signed_integer(t, width, status)
        type(h5_type_t), intent(in) :: t
        integer, intent(in) :: width
        type(fortio_status_t), intent(inout) :: status
        character(len=48) :: message

        signed_integer = .false.
        if (t%class /= H5_INTEGER .or. t%size /= width) then
            write (message, '("dataset is not a ",i0,"-bit integer")') 8 * width
            call status%set(FORTIO_ETYPE, trim(message))
        else if (.not. t%signed .or. .not. t%full_width) then
            call status%set(FORTIO_ENOTSUP, "integers are unsigned or have padding bits")
        else
            signed_integer = .true.
        end if
    end function signed_integer

    logical function floating(t, status)
        type(h5_type_t), intent(in) :: t
        type(fortio_status_t), intent(inout) :: status

        floating = t%class == H5_FLOAT
        if (.not. floating) call status%set(FORTIO_ETYPE, "dataset is not floating point")
    end function floating

    logical function complex_numbers(t, status)
        type(h5_type_t), intent(in) :: t
        type(fortio_status_t), intent(inout) :: status

        complex_numbers = t%is_complex()
        if (.not. complex_numbers) call status%set(FORTIO_ETYPE, "dataset is not complex")
    end function complex_numbers

    pure function clean(path) result(name)
        character(len=*), intent(in) :: path
        character(len=len_trim(adjustl(path))) :: name

        name = adjustl(path)
    end function clean

    !> The bytes as characters, zeros as `blank` if present.
    pure function text_of(raw, blank) result(text)
        integer(int8), intent(in) :: raw(:)
        character(len=1), intent(in), optional :: blank
        character(len=size(raw)) :: text
        integer :: i

        do i = 1, size(raw)
            text(i:i) = achar(iand(int(raw(i)), 255))
            if (raw(i) == 0_int8 .and. present(blank)) text(i:i) = blank
        end do
    end function text_of

end module fortio_hdf5_reader
