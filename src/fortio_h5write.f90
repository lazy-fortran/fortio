!> HDF5 writer with NetCDF-4 dimension scales, without the HDF5 library.
!>
!> Raw data go to the file as they are written. Groups, object headers, attributes and
!> the global heap of variable-length data follow when the file is flushed or closed,
!> the superblock last, so that the file keeps its last flushed state until then.
!> Object headers have version 2 with compact link and attribute storage, as HDF5 1.8
!> and later read them. Datasets are contiguous or chunked.
!>
!> An existing file is changed in place: an object that is not touched keeps its
!> header and its data, a touched one keeps the messages that are not changed.
!>
!> Values are given in file element order (last dimension fastest) with their
!> dimensions; a dataset without dimensions is a scalar.
module fortio_h5write
    use, intrinsic :: iso_c_binding, only: c_f_pointer, c_loc
    use, intrinsic :: iso_fortran_env, only: int8, int32, int64, real32, real64
    use fortio_byte_order, only: native_order
    use fortio_bytes, only: byte_buffer_t
    use fortio_checksum, only: lookup3_checksum
    use fortio_h5read, only: h5_reader_t, h5_header_t, h5_message_t, h5_type_t, H5_COMPOUND, &
        H5_REFERENCE, H5_VLEN, H5_ARRAY
    use fortio_status, only: fortio_status_t, FORTIO_EEXIST, FORTIO_ENOTFOUND, FORTIO_ESTATE, &
        FORTIO_ESHAPE, FORTIO_ENOTSUP
    use fortio_storage, only: array_store_t, default_chunks, storage_t, UNPLACED
    use fortio_string, only: string_t, assignment(=), operator(//), operator(==), len
    use fortstd_status, only: status_t
    use fortstd_system, only: file_info, file_info_t
    implicit none
    private

    integer(int64), parameter :: UNDEFINED = UNPLACED
    integer, parameter :: UNREAD = 0, GROUP = 1, DATASET = 2, NAMED_TYPE = 3, EXTERNAL_LINK = 4
    integer(int64), parameter :: SUPERBLOCK_SIZE = 48
    integer(int64), parameter :: GHEAP_MIN = 4096, GHEAP_MAX = 1048576
    !> An object header message holds at most this many bytes.
    integer(int64), parameter :: MESSAGE_MAX = 65535
    !> Bytes of a header around its messages.
    integer(int64), parameter :: HEADER_FRAME = 14

    !> Element types of datasets handed over with `adopt`.
    integer, parameter, public :: AS_INT8 = 1, AS_INT32 = 2, AS_INT64 = 3, AS_REAL32 = 4, &
        AS_REAL64 = 5, AS_CHARACTER = 6

    type :: wattr_t
        type(string_t) :: name
        integer(int8), allocatable :: dtype(:)
        integer(int64), allocatable :: dims(:)
        integer(int8), allocatable :: data(:)
        !> Variable-length strings, or (for a dimension list) the referenced object indices.
        type(string_t), allocatable :: vstrings(:)
        integer, allocatable :: refs(:)
        integer(int64), allocatable :: heap_ids(:, :)
        !> The message of an attribute that was in the file before, and its flags.
        integer(int8), allocatable :: message(:)
        integer :: flags = 0
    end type wattr_t

    type :: wobj_t
        integer :: kind = UNREAD
        type(string_t) :: path
        type(string_t) :: name
        integer :: parent = 0
        !> Links of a group as a list: its first and last, and the one after each.
        integer :: first = 0, last = 0, next = 0
        logical :: removed = .false.
        !> The header in the file is not the current one.
        logical :: changed = .true.
        integer(int8), allocatable :: dtype(:)
        integer :: shared_type = 0
        type(array_store_t) :: store
        !> Chunk index and, for a B-tree, the size of its node.
        integer(int64) :: index_address = UNDEFINED, node_size = 2048
        logical :: indexed = .false.
        !> Unlimited maximum dimensions, chunked with a version 2 B-tree index.
        logical :: extendible = .false.
        type(string_t), allocatable :: vstrings(:)
        integer(int64), allocatable :: heap_ids(:, :)
        type(wattr_t), allocatable :: attrs(:)
        integer :: nattrs = 0
        !> Place of the header, and whether it was there when the file was opened.
        integer(int64) :: address = UNDEFINED, room = 0
        logical :: loaded = .false.
        !> Hard links to the object, and whether it or a group above it has several.
        integer(int64) :: references = 1
        logical :: shared = .false.
        !> Messages and links of an object that was in the file before, as they are.
        type(h5_message_t), allocatable :: messages(:), links(:)
        !> Contiguous data of such an object that nothing else refers to.
        integer(int64) :: data_address = UNDEFINED, data_bytes = 0
        !> File and object path of an external link.
        type(string_t) :: link_file, link_object
    end type wobj_t

    !> Lets the table grow without copies of the objects.
    type :: entry_t
        type(wobj_t), allocatable :: o
    end type entry_t

    type :: range_t
        integer(int64) :: address = 0, bytes = 0
    end type range_t

    type, public :: h5_writer_t
        !> Space and data of the file, for stores that `adopt` takes over.
        type(storage_t) :: file
        logical, private :: opened = .false.
        type(entry_t), allocatable, private :: objs(:)
        integer, private :: nobjs = 0
        !> Object numbers by the hash of the path, 0 for an empty place.
        integer, allocatable, private :: table(:)
        integer, private :: next_dimid = 0
        integer, private :: deflate = 0
        logical, private :: shuffle = .false.
        logical, private :: extendible = .false.
        !> The file as it was when it was opened.
        type(h5_reader_t), private :: reader
        logical, private :: existing = .false.
        !> Superblock of an existing file and its position.
        integer(int8), allocatable, private :: superblock(:)
        integer(int64), private :: superblock_at = 0
        !> Space that the last flushed state of the file still uses.
        type(range_t), allocatable, private :: unused(:)
        !> Identity of the file when it was closed.
        type(file_info_t), private :: closed_as
    contains
        procedure :: create => writer_create
        procedure :: open => writer_open
        procedure :: reopen => writer_reopen
        procedure :: flush => writer_flush
        procedure :: close => writer_close
        procedure :: exists => writer_exists
        procedure :: remove => writer_remove
        procedure :: create_group => writer_create_group
        procedure :: external_link => writer_external_link
        procedure :: adopt => writer_adopt
        procedure :: copy => writer_copy
        procedure, private :: write_int8 => writer_write_int8
        procedure, private :: write_int32 => writer_write_int32
        procedure, private :: write_int64 => writer_write_int64
        procedure, private :: write_real32 => writer_write_real32
        procedure, private :: write_real64 => writer_write_real64
        procedure, private :: write_complex => writer_write_complex
        procedure, private :: write_strings => writer_write_strings
        procedure, private :: write_text => writer_write_text
        generic :: write => write_int8, write_int32, write_int64, write_real32, write_real64, &
            write_complex, write_strings, write_text
        procedure, private :: attr_text => writer_attr_text
        procedure, private :: attr_strings => writer_attr_strings
        procedure, private :: attr_real64 => writer_attr_real64
        procedure, private :: attr_int32 => writer_attr_int32
        procedure, private :: attr_int64 => writer_attr_int64
        generic :: attribute => attr_text, attr_strings, attr_real64, attr_int32, attr_int64
        procedure :: ascii_attribute => writer_ascii_attribute
        procedure :: commit_complex => writer_commit_complex
        procedure :: dimension => writer_dimension
        procedure :: coordinate => writer_coordinate
        procedure :: attach_scales => writer_attach_scales
        procedure :: placeholder => writer_placeholder
        procedure :: set_deflate => writer_set_deflate
        procedure :: set_extendible => writer_set_extendible
        procedure, private :: object
        procedure, private :: add_object
        procedure, private :: add_dataset
        procedure, private :: add_attr
    end type h5_writer_t

    public :: h5_attribute_fits

contains

    ! ------------------------------------------------------------------ encoding helpers

    pure function le_bytes(value, n) result(b)
        integer(int64), intent(in) :: value
        integer, intent(in) :: n
        integer(int8) :: b(n)
        integer :: i

        do i = 1, n
            b(i) = int(ibits(value, 8 * (i - 1), 8) - merge(256, 0, ibits(value, 8 * (i - 1), 8) > 127), &
                int8)
        end do
    end function le_bytes

    pure function text_bytes(text) result(b)
        character(len=*), intent(in) :: text
        integer(int8) :: b(len(text))
        integer :: i, code

        do i = 1, len(text)
            code = iachar(text(i:i))
            if (code > 127) code = code - 256
            b(i) = int(code, int8)
        end do
    end function text_bytes

    !> Datatype message of a two's-complement integer.
    function dt_int(nbytes, signed) result(b)
        integer, intent(in) :: nbytes
        logical, intent(in) :: signed
        integer(int8), allocatable :: b(:)
        integer :: bits

        bits = 0
        if (.not. native_order(little_endian=.true.)) bits = 1
        if (signed) bits = ior(bits, 8)
        b = [int(16, int8), le_bytes(int(bits, int64), 3), le_bytes(int(nbytes, int64), 4), &
             le_bytes(0_int64, 2), le_bytes(int(8 * nbytes, int64), 2)]
    end function dt_int

    function dt_float64() result(b)
        integer(int8), allocatable :: b(:)
        integer :: bits

        ! mantissa normalization 2 (implied leading 1), sign at bit 63
        bits = ior(32, shiftl(63, 8))
        if (.not. native_order(little_endian=.true.)) bits = ior(bits, 1)
        b = [int(17, int8), le_bytes(int(bits, int64), 3), le_bytes(8_int64, 4), &
             le_bytes(0_int64, 2), le_bytes(64_int64, 2), le_bytes(52_int64, 1), &
             le_bytes(11_int64, 1), le_bytes(0_int64, 1), le_bytes(52_int64, 1), &
             le_bytes(1023_int64, 4)]
    end function dt_float64

    function dt_float32() result(b)
        integer(int8), allocatable :: b(:)
        integer :: bits

        bits = ior(32, shiftl(31, 8))
        if (.not. native_order(little_endian=.true.)) bits = ior(bits, 1)
        b = [int(17, int8), le_bytes(int(bits, int64), 3), le_bytes(4_int64, 4), &
             le_bytes(0_int64, 2), le_bytes(32_int64, 2), le_bytes(23_int64, 1), &
             le_bytes(8_int64, 1), le_bytes(0_int64, 1), le_bytes(23_int64, 1), &
             le_bytes(127_int64, 4)]
    end function dt_float32

    function dt_element(element) result(b)
        integer, intent(in) :: element
        integer(int8), allocatable :: b(:)

        select case (element)
        case (AS_INT8)
            b = dt_int(1, .true.)
        case (AS_INT32)
            b = dt_int(4, .true.)
        case (AS_INT64)
            b = dt_int(8, .true.)
        case (AS_REAL32)
            b = dt_float32()
        case (AS_REAL64)
            b = dt_float64()
        case default
            b = dt_fixed_string(1_int64, .false.)
        end select
    end function dt_element

    !> Fixed-length null-terminated string of `n` bytes.
    function dt_fixed_string(n, utf8) result(b)
        integer(int64), intent(in) :: n
        logical, intent(in) :: utf8
        integer(int8), allocatable :: b(:)

        b = [int(19, int8), le_bytes(merge(16_int64, 0_int64, utf8), 3), le_bytes(n, 4)]
    end function dt_fixed_string

    function dt_vlen_string(utf8) result(b)
        logical, intent(in) :: utf8
        integer(int8), allocatable :: b(:)
        integer :: bits

        bits = 1
        if (utf8) bits = ior(bits, shiftl(1, 8))
        b = [int(25, int8), le_bytes(int(bits, int64), 3), le_bytes(16_int64, 4), &
             dt_int(1, .false.)]
    end function dt_vlen_string

    !> Compound of two IEEE doubles named `re` and `im` (default r and i).
    function dt_complex(re, im) result(b)
        character(len=*), intent(in), optional :: re, im
        integer(int8), allocatable :: b(:)
        character(len=:), allocatable :: a, c

        a = "r"
        c = "i"
        if (present(re)) a = re
        if (present(im)) c = im
        b = [int(54, int8), le_bytes(2_int64, 3), le_bytes(16_int64, 4), &
             text_bytes(a), 0_int8, 0_int8, dt_float64(), &
             text_bytes(c), 0_int8, 8_int8, dt_float64()]
    end function dt_complex

    function dt_reference() result(b)
        integer(int8), allocatable :: b(:)

        b = [int(23, int8), le_bytes(0_int64, 3), le_bytes(8_int64, 4)]
    end function dt_reference

    function dt_vlen_reference() result(b)
        integer(int8), allocatable :: b(:)

        b = [int(25, int8), le_bytes(0_int64, 3), le_bytes(16_int64, 4), dt_reference()]
    end function dt_vlen_reference

    function dataspace(dims, unlimited) result(b)
        integer(int64), intent(in) :: dims(:)
        logical, intent(in), optional :: unlimited
        integer(int8), allocatable :: b(:)
        integer :: i, stype
        logical :: maxdims

        maxdims = .false.
        if (present(unlimited)) maxdims = unlimited .and. size(dims) > 0
        stype = 1
        if (size(dims) == 0) stype = 0
        b = [2_int8, int(size(dims), int8), int(merge(1, 0, maxdims), int8), int(stype, int8)]
        do i = 1, size(dims)
            b = [b, le_bytes(dims(i), 8)]
        end do
        if (maxdims) then
            do i = 1, size(dims)
                b = [b, spread(-1_int8, 1, 8)]
            end do
        end if
    end function dataspace

    subroutine add_message(buffer, kind, flags, body)
        type(byte_buffer_t), intent(inout) :: buffer
        integer, intent(in) :: kind, flags
        integer(int8), intent(in) :: body(:)

        call buffer%add_little(int(kind, int64), 1)
        call buffer%add_little(size(body, kind=int64), 2)
        call buffer%add_little(int(flags, int64), 1)
        call buffer%add(body)
    end subroutine add_message

    subroutine add_checksum(buffer)
        type(byte_buffer_t), intent(inout) :: buffer

        call buffer%add_little(int(lookup3_checksum(buffer%bytes(:buffer%length)), int64), 4)
    end subroutine add_checksum

    !> Number of bits of a positive value: floor(log2(x)) + 1, as HDF5 counts them.
    pure integer function bit_length(x)
        integer(int64), intent(in) :: x
        integer(int64) :: y

        bit_length = 0
        y = x
        do while (y > 0)
            y = shiftr(y, 1)
            bit_length = bit_length + 1
        end do
    end function bit_length

    ! ------------------------------------------------------------------ object table

    !> Number of the object `path`, 0 if there is none.
    recursive integer function object(this, path) result(idx)
        class(h5_writer_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: p
        integer :: parent, cut
        type(fortio_status_t) :: status

        call normalize(path, p)
        idx = this%table(place_of(this, p))
        if (idx == 0 .and. this%existing .and. len(p) > 1) then
            ! The links of a group are read when one of them is needed.
            cut = index(p, "/", back=.true.)
            parent = this%object(p(:max(1, cut - 1)))
            if (parent == 0) return
            call read_object(this, parent, status)
            idx = this%table(place_of(this, p))
        end if
        if (idx > 0) then
            if (this%objs(idx)%o%removed) idx = 0
        end if
    end function object

    !> Position of `path` in the table, or the empty one where it belongs.
    integer function place_of(this, path) result(place)
        class(h5_writer_t), intent(in) :: this
        character(len=*), intent(in) :: path
        integer(int64) :: hash
        integer :: i, idx

        hash = 5381
        do i = 1, len(path)
            hash = iand(hash * 33 + iachar(path(i:i)), 4294967295_int64)
        end do
        place = 1 + int(mod(hash, size(this%table, kind=int64)))
        do
            idx = this%table(place)
            if (idx == 0) return
            if (this%objs(idx)%o%path == path) return
            place = 1 + mod(place, size(this%table))
        end do
    end function place_of

    !> `path` with one slash before every name.
    pure subroutine normalize(path, p)
        character(len=*), intent(in) :: path
        character(len=:), allocatable, intent(out) :: p
        character(len=len(path) + 1) :: work
        integer :: first, last, n

        n = 0
        first = 1
        do while (first <= len(path))
            last = index(path(first:), "/")
            if (last == 0) then
                last = len(path)
            else
                last = first + last - 2
            end if
            if (last >= first) then
                if (path(first:last) /= "." .or. last > first) then
                    work(n + 1:n + 2 + last - first) = "/" // path(first:last)
                    n = n + 2 + last - first
                end if
            end if
            first = last + 2
        end do
        if (n == 0) then
            p = "/"
        else
            p = work(:n)
        end if
    end subroutine normalize

    !> Number of a new object `path` whose parent groups are created as needed.
    recursive integer function add_object(this, path, kind, status) result(idx)
        class(h5_writer_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        integer, intent(in) :: kind
        type(fortio_status_t), intent(inout) :: status
        character(len=:), allocatable :: p
        integer :: parent, cut

        call status%clear()
        idx = 0
        if (.not. this%opened) then
            call status%set(FORTIO_ESTATE, "HDF5 writer is not open")
            return
        end if
        call normalize(path, p)
        if (this%object(p) > 0) then
            call status%set(FORTIO_EEXIST, p // " exists")
            return
        end if
        cut = index(p, "/", back=.true.)
        if (len(p) - cut > 65535) then
            call status%set(FORTIO_ENOTSUP, "HDF5 object name is too long")
            return
        end if
        parent = this%object(p(:max(1, cut - 1)))
        if (parent == 0) parent = this%add_object(p(:cut - 1), GROUP, status)
        if (parent == 0) return
        call read_object(this, parent, status)
        if (.not. status%ok()) return
        if (this%objs(parent)%o%kind /= GROUP) then
            call status%set(FORTIO_EEXIST, p(:max(1, cut - 1)) // " is not a group")
            return
        end if
        idx = new_entry(this, p, parent)
        this%objs(idx)%o%kind = kind
        this%objs(parent)%o%changed = .true.
    end function add_object

    !> An empty object `path`. One that was removed keeps its number and its place among
    !> the links, also those of removed objects below it.
    integer function new_entry(this, path, parent) result(idx)
        class(h5_writer_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        integer, intent(in) :: parent
        type(entry_t), allocatable :: grown(:)
        integer :: i, next, first, last

        next = 0
        first = 0
        last = 0
        idx = this%table(place_of(this, path))
        if (idx > 0) then
            next = this%objs(idx)%o%next
            first = this%objs(idx)%o%first
            last = this%objs(idx)%o%last
            deallocate (this%objs(idx)%o)
        else
            if (this%nobjs == size(this%objs)) then
                allocate (grown(2 * this%nobjs))
                do i = 1, this%nobjs
                    call move_alloc(this%objs(i)%o, grown(i)%o)
                end do
                call move_alloc(grown, this%objs)
                deallocate (this%table)
                allocate (this%table(4 * size(this%objs)), source=0)
                do i = 1, this%nobjs
                    this%table(place_of(this, this%objs(i)%o%path%str())) = i
                end do
            end if
            idx = place_of(this, path)
            this%nobjs = this%nobjs + 1
            this%table(idx) = this%nobjs
            idx = this%nobjs
            if (parent > 0) then
                if (this%objs(parent)%o%last == 0) then
                    this%objs(parent)%o%first = idx
                else
                    this%objs(this%objs(parent)%o%last)%o%next = idx
                end if
                this%objs(parent)%o%last = idx
            end if
        end if
        allocate (this%objs(idx)%o)
        this%objs(idx)%o%path = path
        this%objs(idx)%o%name = path(index(path, "/", back=.true.) + 1:)
        this%objs(idx)%o%parent = parent
        this%objs(idx)%o%next = next
        this%objs(idx)%o%first = first
        this%objs(idx)%o%last = last
        allocate (this%objs(idx)%o%attrs(4))
    end function new_entry

    !> Reads the header of an object that was in the file before, unless that is done.
    subroutine read_object(this, idx, status)
        class(h5_writer_t), intent(inout) :: this
        integer, intent(in) :: idx
        type(fortio_status_t), intent(inout) :: status
        type(h5_header_t) :: header
        character(len=:), allocatable :: path
        integer :: i, child

        call status%clear()
        if (this%objs(idx)%o%kind /= UNREAD) return
        path = this%objs(idx)%o%path%str()
        call this%reader%header(path, header, status)
        if (.not. status%ok()) return
        associate (o => this%objs(idx)%o)
            o%address = header%address
            o%room = header%room
            o%messages = header%messages
            o%links = header%other_links
            o%references = header%references
            o%shared = header%references > 1
            if (o%parent > 0) o%shared = o%shared .or. this%objs(o%parent)%o%shared
            if (.not. o%shared) then
                o%data_address = header%data_address
                o%data_bytes = header%data_bytes
            end if
            o%nattrs = size(header%attributes)
            deallocate (o%attrs)
            allocate (o%attrs(max(4, o%nattrs)))
            do i = 1, o%nattrs
                o%attrs(i)%name = header%attribute_names(i)
                o%attrs(i)%message = header%attributes(i)%bytes
                o%attrs(i)%flags = header%attributes(i)%flags
            end do
            o%kind = NAMED_TYPE
            do i = 1, size(o%messages)
                if (o%messages(i)%kind == 8) o%kind = DATASET
            end do
            if (header%is_group) o%kind = GROUP
        end associate
        if (path == "/") path = ""
        do i = 1, size(header%names)
            child = new_entry(this, path // "/" // header%names(i)%str(), idx)
            this%objs(child)%o%changed = .false.
            this%objs(child)%o%loaded = .true.
            this%objs(child)%o%address = header%targets(i)
        end do
    end subroutine read_object

    logical function writer_exists(this, path) result(exists)
        class(h5_writer_t), intent(inout) :: this
        character(len=*), intent(in) :: path

        exists = this%opened
        if (exists) exists = this%object(path) > 0
    end function writer_exists

    !> Removes the object `path`, a group with all below it. The space of the data of a
    !> dataset is used again.
    recursive subroutine writer_remove(this, path, status)
        class(h5_writer_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        type(fortio_status_t), intent(inout) :: status
        integer :: idx, child

        call status%clear()
        idx = this%object(path)
        if (idx == 0) then
            call status%set(FORTIO_ENOTFOUND, path // " not found")
            return
        end if
        call read_object(this, idx, status)
        if (.not. status%ok()) return
        if (idx == 1 .or. this%objs(idx)%o%kind == NAMED_TYPE) then
            call status%set(FORTIO_ENOTSUP, path // " cannot be removed")
            return
        end if
        child = this%objs(idx)%o%first
        do while (child > 0)
            if (.not. this%objs(child)%o%removed) &
                call this%remove(this%objs(child)%o%path%str(), status)
            if (.not. status%ok()) return
            child = this%objs(child)%o%next
        end do
        associate (o => this%objs(idx)%o)
            if (o%address == UNDEFINED) then
                call o%store%release(this%file)
            else
                call release_store(this, o%store)
                call release_later(this, o%data_address, o%data_bytes)
                if (.not. o%loaded) call release_later(this, o%address, o%room)
            end if
            o%removed = .true.
            this%objs(o%parent)%o%changed = .true.
        end associate
    end subroutine writer_remove

    !> Space that is free once the next state of the file is complete.
    subroutine release_later(this, address, bytes)
        class(h5_writer_t), intent(inout) :: this
        integer(int64), intent(in) :: address, bytes
        type(range_t), allocatable :: grown(:)
        integer :: n

        if (address == UNDEFINED .or. bytes <= 0) return
        n = size(this%unused)
        allocate (grown(n + 1))
        grown(:n) = this%unused
        grown(n + 1)%address = address
        grown(n + 1)%bytes = bytes
        call move_alloc(grown, this%unused)
    end subroutine release_later

    subroutine release_store(this, store)
        class(h5_writer_t), intent(inout) :: this
        type(array_store_t), intent(in) :: store
        integer(int64) :: k

        if (allocated(store%addresses)) then
            do k = 1, size(store%addresses, kind=int64)
                call release_later(this, store%addresses(k), store%sizes(k))
            end do
        else if (store%address /= UNDEFINED) then
            call release_later(this, store%address, store%bytes())
        end if
    end subroutine release_store

    ! ------------------------------------------------------------------ files

    !> Create the file `path`. A `userblock` of 512 bytes or a larger power of two
    !> is left free before the superblock, as IMAS-Core writes 1024 bytes.
    subroutine writer_create(this, path, status, userblock)
        class(h5_writer_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        type(fortio_status_t), intent(inout) :: status
        integer(int64), intent(in), optional :: userblock
        integer(int64) :: origin, blocks

        origin = 0
        if (present(userblock)) then
            blocks = userblock / 512
            if (userblock /= 0 .and. (userblock < 512 .or. mod(userblock, 512_int64) /= 0 .or. &
                iand(blocks, blocks - 1) /= 0)) then
                call status%set(FORTIO_ENOTSUP, &
                    "user block must be 0, 512 or a larger power of two")
                return
            end if
            origin = userblock
        end if
        call this%file%create(path, status)
        if (.not. status%ok()) return
        this%file%base = origin
        this%file%end = SUPERBLOCK_SIZE
        call start(this)
        this%existing = .false.
        this%objs(1)%o%kind = GROUP
    end subroutine writer_create

    !> Open the existing file `path` for changes.
    subroutine writer_open(this, path, status)
        class(h5_writer_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        type(fortio_status_t), intent(inout) :: status
        type(fortio_status_t) :: closing
        integer(int64) :: base, length
        logical :: wide

        call this%reader%open(path, status)
        if (.not. status%ok()) return
        call this%reader%superblock_bytes(this%superblock, this%superblock_at, base, length, wide)
        if (.not. wide) call status%set(FORTIO_ENOTSUP, &
            "an HDF5 file with short addresses cannot be changed: " // trim(path))
        if (status%ok()) call this%file%reopen(path, length - base, status)
        if (.not. status%ok()) then
            call this%reader%close(closing)
            return
        end if
        this%file%base = base
        call start(this)
        this%existing = .true.
        this%objs(1)%o%changed = .false.
        this%objs(1)%o%loaded = .true.
        call read_object(this, 1, status)
        if (.not. status%ok()) call this%file%close(closing)
        this%opened = status%ok()
    end subroutine writer_open

    !> Go on with a file that this writer closed, if nobody changed it since.
    logical function writer_reopen(this, path) result(done)
        class(h5_writer_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        type(fortio_status_t) :: status
        type(status_t) :: outcome
        type(file_info_t) :: info

        done = .not. this%opened .and. allocated(this%objs) .and. allocated(this%file%path)
        if (.not. done) return
        done = this%file%path == trim(path) .and. this%closed_as%size > 0
        if (.not. done) return
        call file_info(trim(path), info, outcome)
        done = outcome%ok() .and. info%id == this%closed_as%id .and. &
            info%device == this%closed_as%device .and. info%size == this%closed_as%size .and. &
            info%changed == this%closed_as%changed
        if (done .and. this%existing) then
            call this%reader%open(path, status)
            done = status%ok()
        end if
        if (.not. done) return
        call this%file%out%reopen(this%file%path, status)
        done = status%ok()
        this%opened = done
    end function writer_reopen

    subroutine start(this)
        class(h5_writer_t), intent(inout) :: this
        integer :: root

        this%opened = .true.
        if (allocated(this%objs)) deallocate (this%objs, this%table, this%unused)
        allocate (this%objs(16), this%table(64), this%unused(0))
        this%table = 0
        this%nobjs = 0
        this%next_dimid = 0
        root = new_entry(this, "/", 0)
    end subroutine start

    ! ------------------------------------------------------------------ objects

    !> Link `path` to the object `object` in the HDF5 file `file`.
    subroutine writer_external_link(this, path, file, object, status)
        class(h5_writer_t), intent(inout) :: this
        character(len=*), intent(in) :: path, file, object
        type(fortio_status_t), intent(inout) :: status
        integer :: idx

        idx = this%add_object(path, EXTERNAL_LINK, status)
        if (idx == 0) return
        this%objs(idx)%o%link_file = file
        this%objs(idx)%o%link_object = object
    end subroutine writer_external_link

    subroutine writer_create_group(this, path, status)
        class(h5_writer_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        type(fortio_status_t), intent(inout) :: status
        integer :: idx

        idx = this%object(path)
        if (idx == 0) then
            idx = this%add_object(path, GROUP, status)
            return
        end if
        call read_object(this, idx, status)
        if (status%ok() .and. this%objs(idx)%o%kind /= GROUP) &
            call status%set(FORTIO_EEXIST, path // " is not a group")
    end subroutine writer_create_group

    !> New dataset of `element` (AS_...) with the data of `store` in `this%file`.
    subroutine writer_adopt(this, path, element, store, status)
        class(h5_writer_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        integer, intent(in) :: element
        type(array_store_t), intent(inout) :: store
        type(fortio_status_t), intent(inout) :: status
        integer :: idx

        call store%finish(this%file, status)
        if (.not. status%ok()) return
        idx = this%add_object(path, DATASET, status)
        if (idx == 0) return
        this%objs(idx)%o%dtype = dt_element(element)
        this%objs(idx)%o%store = store
    end subroutine writer_adopt

    !> Adds a copy of the object `from` of another file as `to`, with its attributes and,
    !> for a group, all below it. A dataset that exists already stays as it is. Soft and
    !> external links and attributes that refer to objects are left out, since what they
    !> name need not exist here.
    recursive subroutine writer_copy(this, source, from, to, status)
        class(h5_writer_t), intent(inout) :: this
        type(h5_reader_t), intent(inout) :: source
        character(len=*), intent(in) :: from, to
        type(fortio_status_t), intent(inout) :: status
        type(h5_header_t) :: header
        type(h5_type_t) :: t
        type(string_t), allocatable :: strings(:)
        integer(int8), allocatable :: dtype(:), raw(:)
        integer(int64), allocatable :: dims(:)
        character(len=:), allocatable :: name
        integer :: i

        call source%header(from, header, status)
        if (.not. status%ok()) return
        if (header%is_group) then
            call this%create_group(to, status)
            if (.not. status%ok()) return
            do i = 1, size(header%names)
                name = "/" // header%names(i)%str()
                call this%copy(source, from // name, to // name, status)
                if (.not. status%ok()) return
            end do
        else if (this%exists(to)) then
            return
        else
            call source%raw_type(from, dtype, status)
            if (.not. status%ok()) return
            call source%inspect(from, t, dims, status)
            if (.not. status%ok()) return
            if (t%vlen_string) then
                call source%read(from, strings, status)
                if (status%ok()) call this%write(to, strings, status, dims=dims)
            else if (refers(t)) then
                call status%set(FORTIO_ENOTSUP, from // ": the datatype cannot be copied")
            else
                call source%read_raw(from, raw, t, dims, status)
                if (status%ok()) call this%add_dataset(to, dtype, t%size, dims, raw, status)
            end if
            if (.not. status%ok()) return
        end if
        do i = 1, size(header%attributes)
            call copy_attribute(header%attribute_names(i)%str(), header%attributes(i)%bytes)
            if (.not. status%ok()) return
        end do

    contains

        subroutine copy_attribute(label, message)
            character(len=*), intent(in) :: label
            integer(int8), intent(in) :: message(:)
            type(wattr_t) :: a
            integer(int64), allocatable :: extents(:)

            call source%attribute_type(from, label, t, status)
            if (.not. status%ok()) return
            if (t%vlen_string) then
                call source%attribute_shape(from, label, extents, status)
                if (status%ok()) call source%read_attribute(from, label, strings, status)
                if (.not. status%ok()) return
                a%dtype = dt_vlen_string(.true.)
                call move_alloc(extents, a%dims)
                a%vstrings = strings
            else if (refers(t)) then
                return
            else
                ! A type that another object of the file holds is not in the message.
                if (message(1) > 1 .and. iand(message(2), 3_int8) /= 0) return
                a%message = message
            end if
            a%name = label
            call this%add_attr(to, a, status)
        end subroutine copy_attribute

    end subroutine writer_copy

    !> Whether elements of type `t` hold addresses in their file, or may do so.
    pure logical function refers(t)
        type(h5_type_t), intent(in) :: t
        integer, parameter :: DIRECT(2) = [H5_REFERENCE, H5_VLEN], &
            NESTED(4) = [H5_REFERENCE, H5_VLEN, H5_COMPOUND, H5_ARRAY]

        refers = any(DIRECT == t%class)
        if (allocated(t%members)) refers = refers .or. any(holds(t%members%class))
        if (allocated(t%base)) refers = refers .or. any(holds(t%base%class))

    contains

        elemental logical function holds(class)
            integer, intent(in) :: class

            holds = any(NESTED == class)
        end function holds

    end function refers

    !> New dataset with its element bytes, stored as `set_deflate` and `set_extendible`
    !> say in the chunks that netCDF-C would choose.
    subroutine add_dataset(this, path, dtype, element_size, dims, raw, status, shared_type)
        class(h5_writer_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        integer(int8), intent(in) :: dtype(:)
        integer, intent(in) :: element_size
        integer(int64), intent(in) :: dims(:)
        integer(int8), intent(in), contiguous :: raw(:)
        type(fortio_status_t), intent(inout) :: status
        integer, intent(in), optional :: shared_type
        integer :: idx

        if (product(dims) * element_size /= size(raw, kind=int64)) then
            call status%set(FORTIO_ESHAPE, path // ": dimensions do not match the values")
            return
        end if
        idx = this%add_object(path, DATASET, status)
        if (idx == 0) return
        associate (o => this%objs(idx)%o)
            o%dtype = dtype
            if (present(shared_type)) o%shared_type = shared_type
            o%extendible = this%extendible .and. size(dims) > 0
            o%store%dims = dims
            o%store%width = element_size
            allocate (o%store%fill(element_size), source=0_int8)
            if ((this%deflate > 0 .and. size(raw) > 0 .or. o%extendible) .and. size(dims) > 0) then
                o%store%chunk = default_chunks(dims, element_size)
                if (this%deflate > 0) o%store%deflate = this%deflate
                o%store%shuffle = this%deflate > 0 .and. this%shuffle .and. element_size > 1
            end if
            call o%store%put(this%file, 0 * dims, dims, raw, status)
            if (status%ok()) call o%store%finish(this%file, status)
            if (.not. status%ok()) o%removed = .true.
        end associate
        if (o_shared()) this%objs(shared_type)%o%changed = .true.

    contains

        logical function o_shared()
            o_shared = .false.
            if (present(shared_type)) o_shared = shared_type > 0
        end function o_shared

    end subroutine add_dataset

    function dims_or(dims, n) result(d)
        integer(int64), intent(in), optional :: dims(:)
        integer(int64), intent(in) :: n
        integer(int64), allocatable :: d(:)

        if (present(dims)) then
            d = dims
        else
            d = [n]
        end if
    end function dims_or

    subroutine writer_write_int8(this, path, values, status, dims)
        class(h5_writer_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        integer(int8), intent(in), target, contiguous :: values(:)
        type(fortio_status_t), intent(inout) :: status
        integer(int64), intent(in), optional :: dims(:)
        integer(int8), pointer, contiguous :: view(:)
        integer(int8), target :: none(0)

        view => none
        if (size(values) > 0) call c_f_pointer(c_loc(values), view, &
            [1 * size(values, kind=int64)])
        call this%add_dataset(path, dt_element(AS_INT8), 1, &
            dims_or(dims, size(values, kind=int64)), view, status)
    end subroutine writer_write_int8

    subroutine writer_write_int32(this, path, values, status, dims)
        class(h5_writer_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        integer(int32), intent(in), target, contiguous :: values(:)
        type(fortio_status_t), intent(inout) :: status
        integer(int64), intent(in), optional :: dims(:)
        integer(int8), pointer, contiguous :: view(:)
        integer(int8), target :: none(0)

        view => none
        if (size(values) > 0) call c_f_pointer(c_loc(values), view, &
            [4 * size(values, kind=int64)])
        call this%add_dataset(path, dt_element(AS_INT32), 4, &
            dims_or(dims, size(values, kind=int64)), view, status)
    end subroutine writer_write_int32

    subroutine writer_write_int64(this, path, values, status, dims)
        class(h5_writer_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        integer(int64), intent(in), target, contiguous :: values(:)
        type(fortio_status_t), intent(inout) :: status
        integer(int64), intent(in), optional :: dims(:)
        integer(int8), pointer, contiguous :: view(:)
        integer(int8), target :: none(0)

        view => none
        if (size(values) > 0) call c_f_pointer(c_loc(values), view, &
            [8 * size(values, kind=int64)])
        call this%add_dataset(path, dt_element(AS_INT64), 8, &
            dims_or(dims, size(values, kind=int64)), view, status)
    end subroutine writer_write_int64

    subroutine writer_write_real32(this, path, values, status, dims)
        class(h5_writer_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        real(real32), intent(in), target, contiguous :: values(:)
        type(fortio_status_t), intent(inout) :: status
        integer(int64), intent(in), optional :: dims(:)
        integer(int8), pointer, contiguous :: view(:)
        integer(int8), target :: none(0)

        view => none
        if (size(values) > 0) call c_f_pointer(c_loc(values), view, &
            [4 * size(values, kind=int64)])
        call this%add_dataset(path, dt_element(AS_REAL32), 4, &
            dims_or(dims, size(values, kind=int64)), view, status)
    end subroutine writer_write_real32

    subroutine writer_write_real64(this, path, values, status, dims)
        class(h5_writer_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        real(real64), intent(in), target, contiguous :: values(:)
        type(fortio_status_t), intent(inout) :: status
        integer(int64), intent(in), optional :: dims(:)
        integer(int8), pointer, contiguous :: view(:)
        integer(int8), target :: none(0)

        view => none
        if (size(values) > 0) call c_f_pointer(c_loc(values), view, &
            [8 * size(values, kind=int64)])
        call this%add_dataset(path, dt_element(AS_REAL64), 8, &
            dims_or(dims, size(values, kind=int64)), view, status)
    end subroutine writer_write_real64

    !> Complex values as the compound {r, i}, or {members(1), members(2)}, e.g.
    !> {real, imaginary} as IMAS-Core writes them. With `named_type` the dataset uses
    !> the committed complex datatype at that path (see `commit_complex`).
    subroutine writer_write_complex(this, path, values, status, dims, named_type, members)
        class(h5_writer_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        complex(real64), intent(in), target, contiguous :: values(:)
        type(fortio_status_t), intent(inout) :: status
        integer(int64), intent(in), optional :: dims(:)
        character(len=*), intent(in), optional :: named_type
        character(len=*), intent(in), optional :: members(2)
        integer :: shared
        integer(int8), pointer, contiguous :: view(:)
        integer(int8), target :: none(0)

        shared = 0
        if (present(named_type)) then
            shared = this%object(named_type)
            if (shared == 0) then
                call status%set(FORTIO_ENOTFOUND, named_type // " not found")
                return
            end if
        end if
        view => none
        if (size(values) > 0) call c_f_pointer(c_loc(values), view, &
            [16 * size(values, kind=int64)])
        if (present(members)) then
            call this%add_dataset(path, dt_complex(trim(members(1)), trim(members(2))), 16, &
                dims_or(dims, size(values, kind=int64)), view, status, shared)
        else
            call this%add_dataset(path, dt_complex(), 16, &
                dims_or(dims, size(values, kind=int64)), view, status, shared)
        end if
    end subroutine writer_write_complex

    !> Variable-length UTF-8 strings (the NetCDF-4 string type).
    subroutine writer_write_strings(this, path, values, status, dims)
        class(h5_writer_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        type(string_t), intent(in) :: values(:)
        type(fortio_status_t), intent(inout) :: status
        integer(int64), intent(in), optional :: dims(:)
        integer(int64), allocatable :: d(:)
        integer :: idx

        d = dims_or(dims, size(values, kind=int64))
        if (product(d) /= size(values)) then
            call status%set(FORTIO_ESHAPE, path // ": dimensions do not match the values")
            return
        end if
        idx = this%add_object(path, DATASET, status)
        if (idx == 0) return
        call empty_store(this%objs(idx)%o, dt_vlen_string(.true.), 16, d)
        this%objs(idx)%o%vstrings = values
    end subroutine writer_write_strings

    !> A dataset whose elements are not written.
    subroutine empty_store(o, dtype, width, dims)
        type(wobj_t), intent(inout) :: o
        integer(int8), intent(in) :: dtype(:)
        integer, intent(in) :: width
        integer(int64), intent(in) :: dims(:)

        o%dtype = dtype
        o%store%dims = dims
        o%store%width = width
        allocate (o%store%fill(width), source=0_int8)
    end subroutine empty_store

    !> One fixed-length string without the blanks at its end.
    subroutine writer_write_text(this, path, value, status)
        class(h5_writer_t), intent(inout) :: this
        character(len=*), intent(in) :: path, value
        type(fortio_status_t), intent(inout) :: status
        integer(int8), allocatable :: bytes(:)

        ! HDF5 has no string type of length zero.
        bytes = [text_bytes(trim(value))]
        if (size(bytes) == 0) bytes = [0_int8]
        call this%add_dataset(path, dt_fixed_string(size(bytes, kind=int64), .false.), &
            size(bytes), [integer(int64) ::], bytes, status)
    end subroutine writer_write_text

    !> Deflate level (1 to 9) for the datasets written from now on, 0 stores them
    !> contiguous. With `shuffle` the bytes of each element are grouped by significance
    !> before deflate, as netCDF4-python does by default.
    subroutine writer_set_deflate(this, level, shuffle)
        class(h5_writer_t), intent(inout) :: this
        integer, intent(in) :: level
        logical, intent(in), optional :: shuffle

        this%deflate = max(0, min(9, level))
        this%shuffle = .false.
        if (present(shuffle)) this%shuffle = shuffle
    end subroutine writer_set_deflate

    !> Datasets written from now on have unlimited maximum dimensions and a version 2
    !> B-tree chunk index, so that libhdf5 can extend them, as the IMAS Access Layer
    !> appends time slices. Scalars stay contiguous.
    subroutine writer_set_extendible(this, extendible)
        class(h5_writer_t), intent(inout) :: this
        logical, intent(in) :: extendible

        this%extendible = extendible
    end subroutine writer_set_extendible

    !> Scalar one-character dataset without data, the NetCDF-4 `char` variable that
    !> carries only attributes.
    subroutine writer_placeholder(this, path, status)
        class(h5_writer_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        type(fortio_status_t), intent(inout) :: status
        integer :: idx

        idx = this%add_object(path, DATASET, status)
        if (idx > 0) call empty_store(this%objs(idx)%o, dt_fixed_string(1_int64, .false.), 1, &
            [integer(int64) ::])
    end subroutine writer_placeholder

    !> Committed compound complex datatype, as written by NetCDF-4 for complex numbers.
    subroutine writer_commit_complex(this, path, status)
        class(h5_writer_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        type(fortio_status_t), intent(inout) :: status
        integer :: idx

        idx = this%add_object(path, NAMED_TYPE, status)
        if (idx == 0) return
        this%objs(idx)%o%dtype = dt_complex()
    end subroutine writer_commit_complex

    subroutine add_attr(this, path, attr, status)
        class(h5_writer_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        type(wattr_t), intent(in) :: attr
        type(fortio_status_t), intent(inout) :: status
        type(wattr_t), allocatable :: grown(:)
        integer :: idx, i

        call status%clear()
        idx = 0
        if (this%opened) idx = this%object(path)
        if (idx == 0) then
            call status%set(FORTIO_ENOTFOUND, path // " not found")
            return
        end if
        call read_object(this, idx, status)
        if (.not. status%ok()) return
        if (allocated(attr%data)) then
            if (.not. h5_attribute_fits(attr%name%str(), size(attr%dtype), size(attr%dims), &
                size(attr%data, kind=int64))) then
                call status%set(FORTIO_ENOTSUP, &
                    "HDF5 attribute larger than 65535 bytes: " // attr%name%str())
                return
            end if
        end if
        associate (o => this%objs(idx)%o)
            o%changed = .true.
            do i = 1, o%nattrs
                if (o%attrs(i)%name == attr%name) then
                    o%attrs(i) = attr
                    return
                end if
            end do
            if (o%nattrs == size(o%attrs)) then
                allocate (grown(2 * o%nattrs))
                grown(1:o%nattrs) = o%attrs(1:o%nattrs)
                call move_alloc(grown, o%attrs)
            end if
            o%nattrs = o%nattrs + 1
            o%attrs(o%nattrs) = attr
        end associate
    end subroutine add_attr

    !> Whether an attribute with `bytes` of data and a datatype message of `type_bytes`
    !> fits one header message. Larger ones need dense storage, which is not written.
    pure logical function h5_attribute_fits(name, type_bytes, rank, bytes) result(fits)
        character(len=*), intent(in) :: name
        integer, intent(in) :: type_bytes, rank
        integer(int64), intent(in) :: bytes

        fits = 9 + len(name) + 1 + type_bytes + 4 + 8 * rank + bytes <= MESSAGE_MAX
    end function h5_attribute_fits

    !> ASCII text without the blanks at its end, padded with NUL as netCDF-C and
    !> hdf5_tools read it.
    subroutine writer_ascii_attribute(this, path, name, value, status)
        class(h5_writer_t), intent(inout) :: this
        character(len=*), intent(in) :: path, name, value
        type(fortio_status_t), intent(inout) :: status
        type(wattr_t) :: a

        a%name = name
        allocate (a%dims(0))
        a%data = text_bytes(trim(value))
        if (size(a%data) == 0) a%data = [0_int8]
        a%dtype = [int(19, int8), le_bytes(1_int64, 3), le_bytes(size(a%data, kind=int64), 4)]
        call this%add_attr(path, a, status)
    end subroutine writer_ascii_attribute

    !> Text attribute as a scalar fixed-length string (the NetCDF text attribute).
    subroutine writer_attr_text(this, path, name, value, status)
        class(h5_writer_t), intent(inout) :: this
        character(len=*), intent(in) :: path, name
        character(len=*), intent(in) :: value
        type(fortio_status_t), intent(inout) :: status
        type(wattr_t) :: a

        a%name = name
        a%dtype = dt_fixed_string(int(max(len(value), 1), int64), .true.)
        allocate (a%dims(0))
        if (len(value) == 0) then
            a%data = [0_int8]
        else
            a%data = text_bytes(value)
        end if
        call this%add_attr(path, a, status)
    end subroutine writer_attr_text

    !> NUL-terminated ASCII text attribute, as the HDF5 dimension-scale API writes it.
    subroutine scale_text(this, path, name, value, status)
        class(h5_writer_t), intent(inout) :: this
        character(len=*), intent(in) :: path, name, value
        type(fortio_status_t), intent(inout) :: status
        type(wattr_t) :: a

        a%name = name
        a%dtype = dt_fixed_string(int(len(value) + 1, int64), .false.)
        allocate (a%dims(0))
        a%data = [text_bytes(value), 0_int8]
        call this%add_attr(path, a, status)
    end subroutine scale_text

    subroutine writer_attr_strings(this, path, name, values, status)
        class(h5_writer_t), intent(inout) :: this
        character(len=*), intent(in) :: path, name
        type(string_t), intent(in) :: values(:)
        type(fortio_status_t), intent(inout) :: status
        type(wattr_t) :: a

        a%name = name
        a%dtype = dt_vlen_string(.true.)
        a%dims = [size(values, kind=int64)]
        a%vstrings = values
        call this%add_attr(path, a, status)
    end subroutine writer_attr_strings

    !> Numeric attribute; a single value without `dims` is a scalar.
    subroutine writer_attr_real64(this, path, name, values, status, dims)
        class(h5_writer_t), intent(inout) :: this
        character(len=*), intent(in) :: path, name
        real(real64), intent(in) :: values(:)
        type(fortio_status_t), intent(inout) :: status
        integer(int64), intent(in), optional :: dims(:)
        type(wattr_t) :: a

        a%name = name
        a%dtype = dt_element(AS_REAL64)
        a%dims = attr_dims(dims, size(values))
        a%data = transfer(values, [0_int8], 8 * size(values))
        call this%add_attr(path, a, status)
    end subroutine writer_attr_real64

    subroutine writer_attr_int32(this, path, name, values, status, dims)
        class(h5_writer_t), intent(inout) :: this
        character(len=*), intent(in) :: path, name
        integer(int32), intent(in) :: values(:)
        type(fortio_status_t), intent(inout) :: status
        integer(int64), intent(in), optional :: dims(:)
        type(wattr_t) :: a

        a%name = name
        a%dtype = dt_element(AS_INT32)
        a%dims = attr_dims(dims, size(values))
        a%data = transfer(values, [0_int8], 4 * size(values))
        call this%add_attr(path, a, status)
    end subroutine writer_attr_int32

    subroutine writer_attr_int64(this, path, name, values, status, dims)
        class(h5_writer_t), intent(inout) :: this
        character(len=*), intent(in) :: path, name
        integer(int64), intent(in) :: values(:)
        type(fortio_status_t), intent(inout) :: status
        integer(int64), intent(in), optional :: dims(:)
        type(wattr_t) :: a

        a%name = name
        a%dtype = dt_element(AS_INT64)
        a%dims = attr_dims(dims, size(values))
        a%data = transfer(values, [0_int8], 8 * size(values))
        call this%add_attr(path, a, status)
    end subroutine writer_attr_int64

    function attr_dims(dims, n) result(d)
        integer(int64), intent(in), optional :: dims(:)
        integer, intent(in) :: n
        integer(int64), allocatable :: d(:)

        if (present(dims)) then
            d = dims
        else if (n == 1) then
            allocate (d(0))
        else
            d = [int(n, int64)]
        end if
    end function attr_dims

    !> NetCDF-4 dimension `path` of `length` without a coordinate variable.
    subroutine writer_dimension(this, path, length, status, dimid)
        class(h5_writer_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        integer(int64), intent(in) :: length
        type(fortio_status_t), intent(inout) :: status
        integer, intent(in), optional :: dimid
        integer :: idx
        character(len=10) :: digits

        idx = this%add_object(path, DATASET, status)
        if (idx == 0) return
        call empty_store(this%objs(idx)%o, dt_float64(), 8, [length])
        write (digits, "(i10)") length
        call mark_scale(this, idx, "This is a netCDF dimension but not a netCDF variable." // &
            digits, status, dimid)
    end subroutine writer_dimension

    !> Make the one-dimensional dataset `path` the scale of the dimension of its name.
    subroutine writer_coordinate(this, path, status, dimid)
        class(h5_writer_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        type(fortio_status_t), intent(inout) :: status
        integer, intent(in), optional :: dimid
        integer :: idx

        idx = this%object(path)
        if (idx == 0) then
            call status%set(FORTIO_ENOTFOUND, path // " not found")
            return
        end if
        call mark_scale(this, idx, this%objs(idx)%o%name%str(), status, dimid)
    end subroutine writer_coordinate

    !> Give object `idx` the attributes of a dimension scale unless it has them.
    subroutine mark_scale(this, idx, name, status, dimid)
        class(h5_writer_t), intent(inout) :: this
        integer, intent(in) :: idx
        character(len=*), intent(in) :: name
        type(fortio_status_t), intent(inout) :: status
        integer, intent(in), optional :: dimid
        character(len=:), allocatable :: path
        integer :: k, id

        call status%clear()
        do k = 1, this%objs(idx)%o%nattrs
            if (this%objs(idx)%o%attrs(k)%name == "CLASS") return
        end do
        id = this%next_dimid
        if (present(dimid)) id = dimid
        this%next_dimid = max(this%next_dimid, id + 1)
        path = this%objs(idx)%o%path%str()
        call scale_text(this, path, "CLASS", "DIMENSION_SCALE", status)
        if (status%ok()) call scale_text(this, path, "NAME", name, status)
        if (status%ok()) call this%attribute(path, "_Netcdf4Dimid", [int(id, int32)], status)
    end subroutine mark_scale

    !> Attach dimension scales to the dimensions of `path`, slowest first. A scale that is
    !> not yet marked becomes a coordinate variable named after itself.
    subroutine writer_attach_scales(this, path, scales, status)
        class(h5_writer_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        type(string_t), intent(in) :: scales(:)
        type(fortio_status_t), intent(inout) :: status
        type(wattr_t) :: a
        integer :: idx, i, s

        idx = this%object(path)
        if (idx == 0) then
            call status%set(FORTIO_ENOTFOUND, path // " not found")
            return
        end if
        if (size(scales) /= size(this%objs(idx)%o%store%dims)) then
            call status%set(FORTIO_ESHAPE, path // ": one scale per dimension is needed")
            return
        end if
        if (size(scales) == 1) then
            if (this%object(scales(1)%str()) == idx) then
                ! a coordinate variable is the scale of its own dimension
                call mark_scale(this, idx, this%objs(idx)%o%name%str(), status)
                return
            end if
        end if
        a%name = "DIMENSION_LIST"
        a%dtype = dt_vlen_reference()
        a%dims = [size(scales, kind=int64)]
        allocate (a%refs(size(scales)))
        do i = 1, size(scales)
            s = this%object(scales(i)%str())
            if (s == 0) then
                call status%set(FORTIO_ENOTFOUND, scales(i)%str() // " not found")
                return
            end if
            if (s == idx) then
                call status%set(FORTIO_ESHAPE, path // " cannot be a scale of its own dimension")
                return
            end if
            a%refs(i) = s
            call mark_scale(this, s, this%objs(s)%o%name%str(), status)
            if (.not. status%ok()) return
        end do
        call this%add_attr(path, a, status)
    end subroutine writer_attach_scales

    ! ------------------------------------------------------------------ flush

    subroutine writer_close(this, status)
        class(h5_writer_t), intent(inout) :: this
        type(fortio_status_t), intent(inout) :: status
        type(fortio_status_t) :: closing
        type(status_t) :: outcome

        call status%clear()
        if (.not. this%opened) return
        call this%flush(status, last=.true.)
        ! Data that were removed again may reach beyond the end.
        if (status%ok()) call this%file%out%truncate(this%file%base + this%file%end, status)
        call this%file%close(closing)
        if (status%ok()) status = closing
        if (this%existing) call this%reader%close(closing)
        this%opened = .false.
        call file_info(this%file%path, this%closed_as, outcome)
        if (.not. (status%ok() .and. outcome%ok())) this%closed_as%size = 0
    end subroutine writer_close

    !> Brings the file to the current state. Headers get room for more unless this is
    !> the `last` time.
    subroutine writer_flush(this, status, last)
        class(h5_writer_t), intent(inout) :: this
        type(fortio_status_t), intent(inout) :: status
        logical, intent(in), optional :: last
        type(byte_buffer_t) :: header
        integer(int64) :: bytes
        logical :: roomy
        integer :: i

        call status%clear()
        if (.not. this%opened) then
            call status%set(FORTIO_ESTATE, "HDF5 writer is not open")
            return
        end if
        if (.not. any_changed()) return
        roomy = .true.
        if (present(last)) roomy = .not. last .or. this%existing
        do i = 1, this%nobjs
            if (.not. writes_header(this, i)) cycle
            call write_index(this, this%objs(i)%o, status)
            if (.not. status%ok()) return
        end do
        ! An object comes after its group, so that a group learns of all new addresses.
        do i = this%nobjs, 1, -1
            if (.not. writes_header(this, i)) cycle
            associate (o => this%objs(i)%o)
                call encode_object(this, i, header)
                bytes = header%length + HEADER_FRAME
                if (o%address /= UNDEFINED .and. bytes <= o%room) cycle
                if (o%loaded .and. o%references > 1) then
                    call status%set(FORTIO_ENOTSUP, o%path%str() // &
                        " has several hard links and no room for the change")
                    return
                end if
                if (o%address /= UNDEFINED .and. .not. o%loaded) &
                    call release_later(this, o%address, o%room)
                if (roomy .or. o%address /= UNDEFINED) bytes = bytes + bytes / 2 + 64
                o%address = this%file%take(bytes)
                o%room = bytes
                o%loaded = .false.
                if (o%parent > 0) this%objs(o%parent)%o%changed = .true.
            end associate
        end do
        call write_heap(this, status)
        if (.not. status%ok()) return
        do i = 1, this%nobjs
            if (.not. writes_header(this, i)) cycle
            call write_header(this, i, status)
            if (.not. status%ok()) return
            this%objs(i)%o%changed = .false.
        end do
        call write_superblock(this, status)
        if (status%ok()) call this%file%out%flush(status)
        if (.not. status%ok()) return
        do i = 1, size(this%unused)
            call this%file%release(this%unused(i)%address, this%unused(i)%bytes)
        end do
        deallocate (this%unused)
        allocate (this%unused(0))

    contains

        logical function any_changed()
            any_changed = .true.
            do i = 1, this%nobjs
                if (writes_header(this, i)) return
            end do
            any_changed = .false.
        end function any_changed

    end subroutine writer_flush

    pure logical function writes_header(this, i)
        class(h5_writer_t), intent(in) :: this
        integer, intent(in) :: i

        writes_header = this%objs(i)%o%changed .and. .not. this%objs(i)%o%removed .and. &
            this%objs(i)%o%kind /= EXTERNAL_LINK
    end function writes_header

    subroutine write_header(this, i, status)
        class(h5_writer_t), intent(inout) :: this
        integer, intent(in) :: i
        type(fortio_status_t), intent(inout) :: status
        type(byte_buffer_t) :: header, messages
        integer(int64) :: rest, n

        call encode_object(this, i, messages)
        associate (o => this%objs(i)%o)
            call header%add_text("OHDR")
            call header%add([2_int8, 2_int8])
            call header%add_little(o%room - HEADER_FRAME, 4)
            call header%add(messages%bytes(:messages%length))
            ! Empty messages fill the rest, a gap shorter than a message stays zero.
            rest = o%room - HEADER_FRAME - messages%length
            do while (rest >= 4)
                n = min(rest - 4, MESSAGE_MAX)
                call header%add_little(0_int64, 1)
                call header%add_little(n, 2)
                call header%add_little(0_int64, 1)
                call header%add_zeros(n)
                rest = rest - 4 - n
            end do
            call header%add_zeros(rest)
            call add_checksum(header)
            call this%file%write(o%address, header%bytes(:header%length), status)
        end associate
    end subroutine write_header

    !> The superblock is written last: only then the file has its new state.
    subroutine write_superblock(this, status)
        class(h5_writer_t), intent(inout) :: this
        type(fortio_status_t), intent(inout) :: status
        type(byte_buffer_t) :: sb
        integer(int64) :: root, length, shift
        integer(int8) :: version

        ! libhdf5 stores the end-of-file address including the user block
        length = this%file%base + this%file%end
        root = this%objs(1)%o%address
        if (.not. this%existing) then
            call sb%add([-119_int8, text_bytes("HDF" // achar(13) // achar(10) // achar(26) // &
                achar(10)), 2_int8, 8_int8, 8_int8, 0_int8])
            call sb%add_little(this%file%base, 8)
            call sb%add_little(UNDEFINED, 8)
            call sb%add_little(length, 8)
            call sb%add_little(root, 8)
            call add_checksum(sb)
            call this%file%write(0_int64, sb%bytes(:sb%length), status)
            return
        end if
        version = this%superblock(9)
        if (version >= 2) then
            this%superblock(29:36) = le_bytes(length, 8)
            this%superblock(37:44) = le_bytes(root, 8)
            this%superblock(45:48) = le_bytes(int(lookup3_checksum(this%superblock(:44)), int64), 4)
        else
            ! The root entry follows four addresses and has no cached symbol table now.
            shift = merge(4, 0, version == 1)
            this%superblock(shift + 41:shift + 48) = le_bytes(length, 8)
            this%superblock(shift + 65:shift + 72) = le_bytes(root, 8)
            this%superblock(shift + 73:shift + 96) = 0_int8
        end if
        call this%file%write(this%superblock_at - this%file%base, this%superblock, status)
    end subroutine write_superblock

    !> The index of a chunked dataset: none for a single chunk, a fixed array for more,
    !> and for a dataset that can grow a version 2 B-tree of depth 0.
    subroutine write_index(this, o, status)
        class(h5_writer_t), intent(inout) :: this
        type(wobj_t), intent(inout) :: o
        type(fortio_status_t), intent(inout) :: status
        type(byte_buffer_t) :: block
        integer(int64) :: n, k, used, width, record, header
        integer(int64), allocatable :: grid(:), at(:)
        integer :: d
        logical :: filtered

        call status%clear()
        if (o%indexed .or. .not. allocated(o%store%chunk)) return
        o%indexed = .true.
        if (.not. allocated(o%store%addresses)) return
        n = size(o%store%addresses, kind=int64)
        if (n == 1 .and. .not. o%extendible) return
        filtered = is_filtered(o%store)
        ! bytes that hold the size of a chunk, one more than libhdf5 needs for the raw size
        width = min(8_int64, 1 + (bit_length(product(o%store%chunk) * o%store%width) + 7) / 8)
        record = 8
        if (filtered) record = 8 + width + 4
        header = this%file%end
        if (o%extendible) then
            grid = o%store%grid()
            allocate (at(size(grid)))
            at = 0
            record = record + 8 * size(grid)
            used = count(o%store%addresses /= UNDEFINED, kind=int64)
            if (used > 65535) then
                call status%set(FORTIO_ESHAPE, "more than 65535 chunks in an extendible dataset")
                return
            end if
            ! The node holds every record, so libhdf5 can add chunks when it is extended.
            o%node_size = max(2048_int64, 10 + used * record)
            call block%add_text("BTHD")
            call block%add([0_int8, merge(11_int8, 10_int8, filtered)])
            call block%add_little(o%node_size, 4)
            call block%add_little(record, 2)
            call block%add_little(0_int64, 2)
            call block%add([100_int8, 40_int8])
            call block%add_little(header + 38, 8)
            call block%add_little(used, 2)
            call block%add_little(used, 8)
            call add_checksum(block)
            call this%file%append(block%bytes(:block%length), header, status)
            if (.not. status%ok()) return
            block%length = 0
            call block%add_text("BTLF")
            call block%add([0_int8, merge(11_int8, 10_int8, filtered)])
            do k = 1, n
                if (o%store%addresses(k) /= UNDEFINED) then
                    call add_chunk()
                    do d = 1, size(at)
                        call block%add_little(at(d), 8)
                    end do
                end if
                do d = size(at), 1, -1
                    at(d) = at(d) + 1
                    if (at(d) < grid(d)) exit
                    at(d) = 0
                end do
            end do
            call add_checksum(block)
            call block%add_zeros(o%node_size - block%length)
        else
            call block%add_text("FAHD")
            call block%add([0_int8, merge(1_int8, 0_int8, filtered), int(record, int8), &
                int(page_bits(n), int8)])
            call block%add_little(n, 8)
            call block%add_little(header + 28, 8)
            call add_checksum(block)
            call this%file%append(block%bytes(:block%length), header, status)
            if (.not. status%ok()) return
            block%length = 0
            call block%add_text("FADB")
            call block%add([0_int8, merge(1_int8, 0_int8, filtered)])
            call block%add_little(header, 8)
            do k = 1, n
                call add_chunk()
            end do
            call add_checksum(block)
        end if
        o%index_address = header
        call this%file%append(block%bytes(:block%length), header, status)

    contains

        subroutine add_chunk()
            call block%add_little(o%store%addresses(k), 8)
            if (.not. filtered) return
            call block%add_little(o%store%sizes(k), int(width))
            call block%add_little(0_int64, 4)
        end subroutine add_chunk

    end subroutine write_index

    pure logical function is_filtered(store)
        type(array_store_t), intent(in) :: store

        is_filtered = store%deflate >= 0 .or. store%shuffle
    end function is_filtered

    !> So many that the elements of a fixed array need no pages.
    pure integer function page_bits(n)
        integer(int64), intent(in) :: n

        page_bits = max(10, bit_length(n - 1))
    end function page_bits

    !> Writes all variable-length data without a place at the end of the file.
    subroutine write_heap(this, status)
        class(h5_writer_t), intent(inout) :: this
        type(fortio_status_t), intent(inout) :: status
        type(byte_buffer_t) :: heap
        integer(int64) :: first, count, address, need
        integer :: i, k, j

        call status%clear()
        first = -1
        count = 0
        do i = 1, this%nobjs
            if (.not. writes_header(this, i)) cycle
            associate (o => this%objs(i)%o)
                if (allocated(o%vstrings) .and. .not. allocated(o%heap_ids)) then
                    allocate (o%heap_ids(2, size(o%vstrings)))
                    do j = 1, size(o%vstrings)
                        call put(o%heap_ids(:, j), text_bytes(o%vstrings(j)%str()))
                    end do
                end if
                do k = 1, o%nattrs
                    associate (a => o%attrs(k))
                        if (allocated(a%heap_ids)) cycle
                        if (allocated(a%vstrings)) then
                            allocate (a%heap_ids(2, size(a%vstrings)))
                            do j = 1, size(a%vstrings)
                                call put(a%heap_ids(:, j), text_bytes(a%vstrings(j)%str()))
                            end do
                        else if (allocated(a%refs)) then
                            allocate (a%heap_ids(2, size(a%refs)))
                            do j = 1, size(a%refs)
                                call put(a%heap_ids(:, j), &
                                    le_bytes(this%objs(a%refs(j))%o%address, 8))
                            end do
                        end if
                    end associate
                end do
            end associate
        end do
        if (count > 0) then
            call seal()
            call this%file%append(heap%bytes(:heap%length), address, status)
        end if
        do i = 1, this%nobjs
            if (.not. status%ok()) return
            if (.not. writes_header(this, i)) cycle
            associate (o => this%objs(i)%o)
                if (.not. allocated(o%vstrings) .or. o%store%address /= UNDEFINED) cycle
                if (size(o%vstrings) == 0) cycle
                call o%store%put(this%file, 0 * o%store%dims, o%store%dims, &
                    vlen_elements(o%vstrings, o%heap_ids), status)
            end associate
        end do

    contains

        !> The HDF5 library stores "" as an empty heap object, a null id reads as NIL.
        subroutine put(id, payload)
            integer(int64), intent(out) :: id(2)
            integer(int8), intent(in) :: payload(:)

            need = 16 + 8 * ((size(payload, kind=int64) + 7) / 8)
            if (count == 65535 .or. (count > 0 .and. heap%length - first + need > GHEAP_MAX)) &
                call seal()
            if (count == 0) then
                first = heap%length
                call heap%add_text("GCOL")
                call heap%add_little(1_int64, 4)
                call heap%add_zeros(8_int64)
            end if
            count = count + 1
            id = [this%file%end + first, count]
            call heap%add_little(count, 2)
            call heap%add_little(1_int64, 2)
            call heap%add_little(0_int64, 4)
            call heap%add_little(size(payload, kind=int64), 8)
            call heap%add(payload)
            call heap%add_zeros(need - 16 - size(payload, kind=int64))
        end subroutine put

        subroutine seal()
            integer(int64) :: free

            free = GHEAP_MIN - (heap%length - first)
            if (free >= 16) then
                call heap%add_zeros(8_int64)
                call heap%add_little(free, 8)
                call heap%add_zeros(free - 16)
            else
                call heap%add_zeros(free)
            end if
            heap%bytes(first + 9:first + 16) = le_bytes(heap%length - first, 8)
            count = 0
        end subroutine seal

    end subroutine write_heap

    !> Variable-length elements: length, collection address and object index.
    function vlen_elements(values, ids) result(b)
        type(string_t), intent(in) :: values(:)
        integer(int64), intent(in) :: ids(:, :)
        integer(int8), allocatable :: b(:)
        integer :: j

        allocate (b(16 * size(values)))
        do j = 1, size(values)
            b(16 * (j - 1) + 1:16 * j) = [le_bytes(int(len(values(j)), int64), 4), &
                le_bytes(ids(1, j), 8), le_bytes(ids(2, j), 4)]
        end do
    end function vlen_elements

    !> The messages of the header of object `i`. Their length does not depend on the
    !> addresses in them.
    subroutine encode_object(this, i, msgs)
        class(h5_writer_t), intent(in) :: this
        integer, intent(in) :: i
        type(byte_buffer_t), intent(inout) :: msgs
        integer :: k, users

        msgs%length = 0
        associate (o => this%objs(i)%o)
            if (allocated(o%messages)) then
                do k = 1, size(o%messages)
                    call add_message(msgs, o%messages(k)%kind, o%messages(k)%flags, &
                        o%messages(k)%bytes)
                end do
            end if
            select case (o%kind)
            case (GROUP)
                call add_links(this, i, msgs)
            case (DATASET)
                if (.not. allocated(o%messages)) call add_dataset_messages(this, o, msgs)
            case (NAMED_TYPE)
                if (.not. allocated(o%messages)) then
                    call add_message(msgs, 3, 1, o%dtype)
                    ! the link and every dataset that uses the type hold a reference
                    users = 1
                    do k = 1, this%nobjs
                        if (this%objs(k)%o%shared_type == i .and. .not. this%objs(k)%o%removed) &
                            users = users + 1
                    end do
                    call add_message(msgs, 22, 0, [0_int8, le_bytes(int(users, int64), 4)])
                end if
            end select
            do k = 1, o%nattrs
                if (allocated(o%attrs(k)%message)) then
                    call add_message(msgs, 12, o%attrs(k)%flags, o%attrs(k)%message)
                else
                    call add_message(msgs, 12, 0, encode_attr(o%attrs(k)))
                end if
            end do
        end associate
    end subroutine encode_object

    !> NetCDF-C opens a file for writing only if its groups track the order in which
    !> links were created.
    subroutine add_links(this, i, msgs)
        class(h5_writer_t), intent(in) :: this
        integer, intent(in) :: i
        type(byte_buffer_t), intent(inout) :: msgs
        integer(int8), allocatable :: value(:)
        integer(int64) :: order, info
        integer :: c, k

        call add_message(msgs, 2, 0, [0_int8, 1_int8, spread(0_int8, 1, 8), &
            le_bytes(UNDEFINED, 8), le_bytes(UNDEFINED, 8)])
        ! The number of links is known at the end and belongs after two bytes of the body.
        info = msgs%length - 24
        call add_message(msgs, 10, 0, [0_int8, 0_int8])
        order = 0
        c = this%objs(i)%o%first
        do while (c > 0)
            associate (o => this%objs(c)%o)
                if (.not. o%removed) then
                    ! flags: two-byte name length, creation order and character set present
                    if (o%kind == EXTERNAL_LINK) then
                        ! the link value is "file\0object\0"
                        value = [0_int8, text_bytes(o%link_file%str()), 0_int8, &
                            text_bytes(o%link_object%str()), 0_int8]
                        value = [1_int8, 29_int8, 64_int8, le_bytes(order, 8), 1_int8, &
                            le_bytes(int(len(o%name), int64), 2), text_bytes(o%name%str()), &
                            le_bytes(size(value, kind=int64), 2), value]
                    else
                        value = [1_int8, 21_int8, le_bytes(order, 8), 1_int8, &
                            le_bytes(int(len(o%name), int64), 2), text_bytes(o%name%str()), &
                            le_bytes(o%address, 8)]
                    end if
                    call add_message(msgs, 6, 0, value)
                    order = order + 1
                end if
            end associate
            c = this%objs(c)%o%next
        end do
        if (allocated(this%objs(i)%o%links)) then
            do k = 1, size(this%objs(i)%o%links)
                call add_message(msgs, 6, 0, ordered(this%objs(i)%o%links(k)%bytes, order))
                order = order + 1
            end do
        end if
        msgs%bytes(info + 1:info + 8) = le_bytes(order, 8)
    end subroutine add_links

    !> The link message `link` with the place `order` in the order of creation.
    function ordered(link, order) result(b)
        integer(int8), intent(in) :: link(:)
        integer(int64), intent(in) :: order
        integer(int8), allocatable :: b(:)
        integer :: head, rest

        head = merge(3, 2, btest(link(2), 3))
        rest = head + merge(8, 0, btest(link(2), 2))
        b = [link(:head), le_bytes(order, 8), link(rest + 1:)]
        b(2) = ibset(b(2), 2)
    end function ordered

    subroutine add_dataset_messages(this, o, msgs)
        class(h5_writer_t), intent(in) :: this
        type(wobj_t), intent(in) :: o
        type(byte_buffer_t), intent(inout) :: msgs
        type(byte_buffer_t) :: body
        integer(int64) :: chunks
        integer :: d, width
        logical :: filtered

        call add_message(msgs, 1, 0, dataspace(o%store%dims, o%extendible))
        if (o%shared_type > 0) then
            call add_message(msgs, 3, 3, [3_int8, 2_int8, &
                le_bytes(this%objs(o%shared_type)%o%address, 8)])
        else
            call add_message(msgs, 3, 1, o%dtype)
        end if
        ! space allocated late or, for chunks, one by one, fill value written if set
        d = merge(11, 10, allocated(o%store%chunk))
        if (any(o%store%fill /= 0)) then
            call add_message(msgs, 5, 1, [3_int8, int(d + 32, int8), &
                le_bytes(int(o%store%width, int64), 4), o%store%fill])
        else
            call add_message(msgs, 5, 1, [3_int8, int(d, int8)])
        end if
        if (.not. allocated(o%store%chunk)) then
            call add_message(msgs, 8, 0, [3_int8, 1_int8, le_bytes(o%store%address, 8), &
                le_bytes(o%store%bytes(), 8)])
            return
        end if
        filtered = is_filtered(o%store)
        if (filtered) then
            ! filter pipeline version 2: shuffle (id 2, element size), deflate (id 1)
            call body%add([2_int8, int(count([o%store%shuffle, o%store%deflate >= 0]), int8)])
            if (o%store%shuffle) call add_filter(2, o%store%width)
            if (o%store%deflate >= 0) call add_filter(1, o%store%deflate)
            call add_message(msgs, 11, 0, body%bytes(:body%length))
            body%length = 0
        end if
        ! HDF5 requires the shortest encoding of the largest chunk dimension
        width = max(1, (bit_length(max(maxval(o%store%chunk), int(o%store%width, int64))) + 7) / 8)
        chunks = product(o%store%grid())
        ! flag bit 1: the only chunk is filtered
        call body%add([4_int8, 2_int8, &
            merge(2_int8, 0_int8, filtered .and. chunks == 1 .and. .not. o%extendible), &
            int(size(o%store%dims) + 1, int8), int(width, int8)])
        do d = 1, size(o%store%dims)
            call body%add_little(o%store%chunk(d), width)
        end do
        call body%add_little(int(o%store%width, int64), width)
        if (o%extendible) then
            ! version 2 B-tree index (5): node size, split and merge percent
            call body%add([5_int8, le_bytes(o%node_size, 4), 100_int8, 40_int8])
            call body%add_little(o%index_address, 8)
        else if (chunks == 1) then
            call body%add([1_int8])
            if (allocated(o%store%addresses)) then
                if (filtered) call body%add([le_bytes(o%store%sizes(1), 8), le_bytes(0_int64, 4)])
                call body%add_little(o%store%addresses(1), 8)
            else
                if (filtered) call body%add_zeros(12_int64)
                call body%add_little(UNDEFINED, 8)
            end if
        else
            ! fixed array index (3)
            call body%add([3_int8, int(page_bits(chunks), int8)])
            call body%add_little(o%index_address, 8)
        end if
        call add_message(msgs, 8, 0, body%bytes(:body%length))

    contains

        subroutine add_filter(id, value)
            integer, intent(in) :: id, value

            call body%add([le_bytes(int(id, int64), 2), le_bytes(0_int64, 2), &
                le_bytes(1_int64, 2), le_bytes(int(value, int64), 4)])
        end subroutine add_filter

    end subroutine add_dataset_messages

    function encode_attr(a) result(b)
        type(wattr_t), intent(in) :: a
        integer(int8), allocatable :: b(:), space(:), data(:)
        integer :: j

        space = dataspace(a%dims)
        if (.not. allocated(a%data) .and. .not. allocated(a%heap_ids)) then
            ! only the length counts before the heap has been written
            data = spread(0_int8, 1, 16 * int(product(a%dims)))
        else if (allocated(a%vstrings)) then
            data = vlen_elements(a%vstrings, a%heap_ids)
        else if (allocated(a%refs)) then
            allocate (data(16 * size(a%refs)))
            do j = 1, size(a%refs)
                data(16 * (j - 1) + 1:16 * j) = [le_bytes(1_int64, 4), &
                    le_bytes(a%heap_ids(1, j), 8), le_bytes(a%heap_ids(2, j), 4)]
            end do
        else
            data = a%data
        end if
        b = [3_int8, 0_int8, le_bytes(int(len(a%name) + 1, int64), 2), &
             le_bytes(size(a%dtype, kind=int64), 2), le_bytes(size(space, kind=int64), 2), 1_int8, &
             text_bytes(a%name%str()), 0_int8, a%dtype, space, data]
    end function encode_attr

end module fortio_h5write
