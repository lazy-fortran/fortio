!> General read access to HDF5 files, following the HDF5 File Format Specification 3.0.
!>
!> The file is memory-mapped and parsed in place. Supported: superblocks 0 to 3, object
!> headers 1 and 2 with continuation blocks, shared (committed) datatypes, groups in
!> symbol-table, compact and dense (fractal heap and version-2 B-tree) storage, every
!> datatype class, fill values, compact, contiguous and chunked layouts with all five
!> chunk indexes and version-1 B-trees, the deflate, shuffle and Fletcher-32 filters,
!> compact and dense attributes, and variable-length data in the global heap.
!> Paths are absolute or relative to the root group, components separated by `/`.
!> Data are returned in the file's element order (last dimension fastest).
module fortio_h5read
    use, intrinsic :: iso_c_binding, only: c_ptr, c_f_pointer, c_loc
    use, intrinsic :: iso_fortran_env, only: int8, int16, int32, int64, real32, real64
    use fortio_box, only: copy_box
    use fortio_byte_order, only: exchange, native_order
    use fortio_chunks, only: chunk_list_t, read_chunks, CHUNK_OK, CHUNK_OUTSIDE, &
        CHUNK_DAMAGED, CHUNK_CHECKSUM
    use fortio_status, only: fortio_status_t, FORTIO_EFORMAT, FORTIO_EIO, FORTIO_ENOTFOUND, &
        FORTIO_ENOTSUP, FORTIO_ERANGE, FORTIO_ETYPE
    use fortio_string, only: string_t, string, append, assignment(=), operator(//), &
        operator(==), len
    use fortstd_status, only: status_t
    use fortstd_system, only: file_t, file_map_t, file_open, file_close, file_map, file_unmap, &
        OPEN_READ
    implicit none
    private

    !> Datatype classes of the HDF5 format.
    integer, parameter, public :: H5_INTEGER = 0, H5_FLOAT = 1, H5_TIME = 2, H5_STRING = 3, &
        H5_BITFIELD = 4, H5_OPAQUE = 5, H5_COMPOUND = 6, H5_REFERENCE = 7, H5_ENUM = 8, &
        H5_VLEN = 9, H5_ARRAY = 10

    integer(int64), parameter :: UNDEFINED = -1_int64

    !> Layout of a dataset whose elements are in other files.
    integer, parameter :: LAYOUT_EXTERNAL = -2
    integer, parameter :: REMEMBERED = 8

    !> Element type without its members. The members and the base of a datatype
    !> carry only this part, because nvfortran rejects recursive allocatable types.
    type, public :: h5_element_type_t
        integer :: class = -1
        integer :: size = 0
        logical :: little_endian = .true.
        logical :: signed = .true.
        !> String padding: 0 null-terminated, 1 null-padded, 2 space-padded.
        integer :: padding = 0
        !> True for a variable-length string (class H5_VLEN).
        logical :: vlen_string = .false.
        !> False for an integer with padding bits.
        logical :: full_width = .true.
    end type h5_element_type_t

    type, extends(h5_element_type_t), public :: h5_type_t
        type(string_t), allocatable :: member_names(:)
        integer, allocatable :: member_offsets(:)
        type(h5_element_type_t), allocatable :: members(:)
        !> Base type of vlen, array and enum types.
        type(h5_element_type_t), allocatable :: base(:)
        integer(int64), allocatable :: array_dims(:)
    contains
        procedure :: is_complex => type_is_complex
    end type h5_type_t

    type :: message_t
        integer :: kind = 0
        integer :: flags = 0
        integer(int64) :: address = 0
        integer(int64) :: size = 0
    end type message_t

    !> A header message as it is in the file.
    type, public :: h5_message_t
        integer :: kind = 0
        integer :: flags = 0
        integer(int8), allocatable :: bytes(:)
    end type h5_message_t

    !> The header of an object for a writer that changes the file.
    type, public :: h5_header_t
        !> Address and length of the first part.
        integer(int64) :: address = UNDEFINED, room = 0
        logical :: is_group = .false.
        !> Hard links to the object.
        integer(int64) :: references = 1
        !> Messages other than links and attributes.
        type(h5_message_t), allocatable :: messages(:)
        type(h5_message_t), allocatable :: attributes(:)
        type(string_t), allocatable :: attribute_names(:)
        !> Hard links in the order of creation, and all others.
        type(string_t), allocatable :: names(:)
        integer(int64), allocatable :: targets(:)
        type(h5_message_t), allocatable :: other_links(:)
        !> Space of data that are neither in the header nor in chunks.
        integer(int64) :: data_address = UNDEFINED, data_bytes = 0
    end type h5_header_t

    type :: object_t
        !> Length of the first part.
        integer(int64) :: room = 0
        type(message_t), allocatable :: messages(:)
        integer :: count = 0
    end type object_t

    !> Links of a group. The names lie one after the other in `pool`, name i at
    !> first(i):first(i + 1) - 1. `slots` is a hash table of link numbers, 0 if free.
    type :: group_cache_t
        integer(int64) :: address = UNDEFINED
        integer :: count = 0
        character(len=:), allocatable :: pool
        integer(int64), allocatable :: first(:)
        integer(int64), allocatable :: targets(:)
        !> Creation order of the links, -1 if the file does not track it.
        integer(int64), allocatable :: created(:)
        integer, allocatable :: slots(:)
        !> Soft and external links.
        type(h5_message_t), allocatable :: others(:)
    end type group_cache_t

    type :: attribute_t
        type(string_t) :: name
        type(h5_type_t) :: type
        integer(int64), allocatable :: dims(:)
        integer(int8), allocatable :: data(:)
    end type attribute_t

    type :: dataset_t
        type(h5_type_t) :: type
        integer(int64), allocatable :: dims(:)
        integer(int64), allocatable :: maxdims(:)
        integer :: layout_class = -1
        integer :: layout_version = 0
        integer(int64) :: address = UNDEFINED
        integer(int64) :: storage_size = 0
        integer(int64) :: compact_address = 0
        integer(int64), allocatable :: chunk(:)
        integer :: index_type = 0
        integer :: layout_flags = 0
        integer :: page_bits = 0
        integer(int64) :: single_size = 0
        integer :: single_mask = 0
        integer, allocatable :: filters(:)
        integer(int8), allocatable :: fill(:)
        !> Read from the chunk index when the first data are.
        type(chunk_list_t), allocatable :: chunks
    end type dataset_t

    !> A dataset that was read before another one was selected.
    type :: recent_t
        integer(int64) :: address = UNDEFINED
        type(dataset_t), allocatable :: data
    end type recent_t

    type, public :: h5_reader_t
        private
        type(file_map_t) :: map
        integer(int8), pointer, contiguous :: m(:) => null()
        integer(int64) :: length = 0
        integer :: offset_size = 8
        integer :: length_size = 8
        integer(int64) :: base = 0
        integer(int64) :: root = UNDEFINED
        integer(int64) :: superblock = 0
        logical :: bad = .false.
        integer :: error_code = FORTIO_EFORMAT
        type(string_t) :: error
        type(group_cache_t), allocatable :: groups(:)
        integer :: ngroups = 0
        !> The object used last and, if it is a dataset, its description.
        integer(int64) :: selected = UNDEFINED
        logical :: selected_dataset = .false.
        type(dataset_t), allocatable :: data
        integer(int64) :: data_address = UNDEFINED
        !> Chunked datasets with their chunks, so that a program can read several in turn.
        !> Allocatable because gfortran 16 finalizes a fixed-size array of a type with nested
        !> allocatable components at a wrong address.
        type(recent_t), allocatable :: recent(:)
        integer :: turn = 0
        integer(int64) :: gheap_address = UNDEFINED
        integer(int64), allocatable :: gheap_index(:), gheap_offset(:), gheap_size(:)
    contains
        procedure :: open => reader_open
        procedure :: close => reader_close
        procedure :: exists => reader_exists
        procedure :: is_group => reader_is_group
        procedure :: children => reader_children
        procedure :: shape => reader_shape
        procedure :: datatype => reader_datatype
        procedure :: read_raw => reader_read_raw
        procedure :: header => reader_header
        procedure :: raw_type => reader_raw_type
        procedure :: superblock_bytes => reader_superblock_bytes
        procedure :: inspect => reader_inspect
        procedure :: read_real64_box => reader_read_real64_box
        procedure :: read_int32_box => reader_read_int32_box
        procedure :: read_bytes => reader_read_bytes
        procedure :: attribute_names => reader_attribute_names
        procedure :: has_attribute => reader_has_attribute
        procedure :: attribute_shape => reader_attribute_shape
        procedure :: attribute_type => reader_attribute_type
        procedure :: attribute_raw => reader_attribute_raw
        procedure, private :: read_real64 => reader_read_real64
        procedure, private :: read_int64 => reader_read_int64
        procedure, private :: read_int32 => reader_read_int32
        procedure, private :: read_complex => reader_read_complex
        procedure, private :: read_strings => reader_read_strings
        generic :: read => read_real64, read_int64, read_int32, read_complex, read_strings
        procedure, private :: attribute_real64 => reader_attribute_real64
        procedure, private :: attribute_int64 => reader_attribute_int64
        procedure, private :: attribute_strings => reader_attribute_strings
        procedure, private :: attribute_string => reader_attribute_string
        generic :: read_attribute => attribute_real64, attribute_int64, attribute_strings, &
            attribute_string
        ! internals
        procedure, private :: fail
        procedure, private :: u
        procedure, private :: bytes
        procedure, private :: signature
        procedure, private :: resolve
        procedure, private :: parse_object
        procedure, private :: object_messages
        procedure, private :: links
        procedure, private :: parse_type
        procedure, private :: parse_space
        procedure, private :: shared_target
        procedure, private :: select
        procedure, private :: dataset
        procedure, private :: gather_chunks
        procedure, private :: read_box
        procedure, private :: attributes
        procedure, private :: attribute_messages
        procedure, private :: parse_attribute
        procedure, private :: fheap_object
        procedure, private :: bt2_records
        procedure, private :: gheap_object
        procedure, private :: finish
    end type h5_reader_t

    public :: convert_real64, decode_real64, decode_int64, decode_strings

contains

    ! ------------------------------------------------------------------ errors and bytes

    subroutine fail(this, message, code)
        class(h5_reader_t), intent(inout) :: this
        character(len=*), intent(in) :: message
        !> FORTIO_EFORMAT if absent.
        integer, intent(in), optional :: code

        if (this%bad) return
        this%bad = .true.
        this%error_code = FORTIO_EFORMAT
        if (present(code)) this%error_code = code
        this%error = message
    end subroutine fail

    !> Move a pending error into `status`; true if there was none.
    logical function finish(this, status)
        class(h5_reader_t), intent(inout) :: this
        type(fortio_status_t), intent(inout) :: status

        finish = .not. this%bad
        if (this%bad) then
            call status%set(this%error_code, this%error%str())
            this%bad = .false.
        else
            call status%clear()
        end if
    end function finish

    !> Unsigned little-endian integer of `n` bytes at file offset `a`; all ones gives -1.
    integer(int64) function u(this, a, n)
        class(h5_reader_t), intent(inout) :: this
        integer(int64), intent(in) :: a
        integer, intent(in) :: n
        integer :: i
        logical :: ones

        u = 0
        if (n == 0) return
        if (a < 0 .or. a + n > this%length) then
            call this%fail("HDF5 structure points outside the file")
            return
        end if
        ones = .true.
        do i = n, 1, -1
            u = ior(shiftl(u, 8), int(iand(int(this%m(a + i - 1), int32), 255), int64))
            if (this%m(a + i - 1) /= -1_int8) ones = .false.
        end do
        if (n == 8 .and. ones) u = UNDEFINED
        if (n < 8 .and. ones .and. n >= 4) then
            ! an undefined address of a 4-byte offset size
            if (n == this%offset_size) u = UNDEFINED
        end if
    end function u

    function bytes(this, a, n) result(b)
        class(h5_reader_t), intent(inout) :: this
        integer(int64), intent(in) :: a, n
        integer(int8), allocatable :: b(:)

        if (a < 0 .or. n < 0 .or. a + n > this%length) then
            call this%fail("HDF5 data points outside the file")
            allocate (b(0))
            return
        end if
        b = this%m(a:a + n - 1)
    end function bytes

    logical function signature(this, a, sig)
        class(h5_reader_t), intent(inout) :: this
        integer(int64), intent(in) :: a
        character(len=4), intent(in) :: sig
        integer :: i

        signature = .false.
        if (a < 0 .or. a + 4 > this%length) then
            call this%fail("HDF5 structure points outside the file")
            return
        end if
        do i = 1, 4
            if (this%m(a + i - 1) /= int(iachar(sig(i:i)), int8)) then
                call this%fail("HDF5 signature " // sig // " expected")
                return
            end if
        end do
        signature = .true.
    end function signature

    integer function log2_floor(x)
        integer(int64), intent(in) :: x
        integer(int64) :: y

        log2_floor = -1
        y = x
        do while (y > 0)
            y = shiftr(y, 1)
            log2_floor = log2_floor + 1
        end do
    end function log2_floor

    !> Bytes needed for an unsigned value up to `x` in version-2 B-tree pointers.
    integer function limit_size(x)
        integer(int64), intent(in) :: x

        limit_size = log2_floor(x) / 8 + 1
    end function limit_size

    ! ------------------------------------------------------------------ open and close

    subroutine reader_open(this, path, status)
        class(h5_reader_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        type(fortio_status_t), intent(inout) :: status
        type(file_t) :: file
        type(status_t) :: outcome, closing
        integer(int64) :: sb, a
        integer :: version
        ! The first byte is 137 as an unsigned number.
        integer(int8), parameter :: magic(8) = &
            [-119_int8, 72_int8, 68_int8, 70_int8, 13_int8, 10_int8, 26_int8, 10_int8]
        integer :: i
        logical :: found

        call this%close(status)
        call file_open(file, trim(path), OPEN_READ, outcome)
        if (outcome%ok()) then
            call file_map(file, this%map, outcome)
            call file_close(file, closing)
        end if
        if (.not. outcome%ok()) then
            call status%set(FORTIO_EIO, "cannot open " // trim(path))
            return
        end if
        allocate (this%recent(REMEMBERED))
        this%length = size(this%map%bytes, kind=int64)
        this%m(0:this%length - 1) => this%map%bytes
        ! the superblock is at 0, 512, 1024, 2048, ...
        found = .false.
        sb = 0
        do
            if (sb + 8 > this%length) exit
            found = .true.
            do i = 1, 8
                if (this%m(sb + i - 1) /= magic(i)) found = .false.
            end do
            if (found) exit
            if (sb == 0) then
                sb = 512
            else
                sb = 2 * sb
            end if
        end do
        if (.not. found) then
            call this%close(status)
            call status%set(FORTIO_EFORMAT, path // " is not an HDF5 file")
            return
        end if
        this%superblock = sb
        version = int(this%u(sb + 8, 1))
        select case (version)
        case (0, 1)
            this%offset_size = int(this%u(sb + 13, 1))
            this%length_size = int(this%u(sb + 14, 1))
            a = sb + 24
            if (version == 1) a = a + 4
            this%base = this%u(a, this%offset_size)
            a = a + 4 * this%offset_size
            ! root symbol table entry: name offset, object header address
            this%root = this%u(a + this%offset_size, this%offset_size)
        case (2, 3)
            this%offset_size = int(this%u(sb + 9, 1))
            this%length_size = int(this%u(sb + 10, 1))
            a = sb + 12
            this%base = this%u(a, this%offset_size)
            this%root = this%u(a + 3 * this%offset_size, this%offset_size)
        case default
            call this%close(status)
            call status%set(FORTIO_ENOTSUP, "HDF5 superblock version is not supported")
            return
        end select
        if (this%base == UNDEFINED) this%base = sb
        if (.not. this%finish(status)) call this%close(status)
    end subroutine reader_open

    subroutine reader_close(this, status)
        class(h5_reader_t), intent(inout) :: this
        type(fortio_status_t), intent(inout) :: status
        type(status_t) :: outcome

        this%m => null()
        call file_unmap(this%map, outcome)
        this%length = 0
        this%ngroups = 0
        if (allocated(this%groups)) deallocate (this%groups)
        this%gheap_address = UNDEFINED
        this%selected = UNDEFINED
        this%data_address = UNDEFINED
        if (allocated(this%data)) deallocate (this%data)
        if (allocated(this%recent)) deallocate (this%recent)
        this%bad = .false.
        call status%clear()
    end subroutine reader_close

    ! ------------------------------------------------------------------ object headers

    function parse_object(this, address) result(obj)
        class(h5_reader_t), intent(inout) :: this
        integer(int64), intent(in) :: address
        type(object_t) :: obj
        integer(int64) :: a, chunk_size, cont(2, 64)
        integer :: version, nmessages, flags, ncont, k

        allocate (obj%messages(16))
        obj%count = 0
        ncont = 0
        a = this%base + address
        if (a + 4 > this%length) then
            call this%fail("object header outside the file")
            return
        end if
        if (this%m(a) == int(iachar("O"), int8)) then
            if (.not. this%signature(a, "OHDR")) return
            version = int(this%u(a + 4, 1))
            if (version /= 2) then
                call this%fail("unsupported object header version")
                return
            end if
            flags = int(this%u(a + 5, 1))
            a = a + 6
            if (btest(flags, 5)) a = a + 16
            if (btest(flags, 4)) a = a + 4
            chunk_size = this%u(a, 2**iand(flags, 3))
            a = a + 2**iand(flags, 3)
            call v2_messages(a, chunk_size, flags)
            obj%room = a + chunk_size + 4 - (this%base + address)
            k = 0
            do while (k < ncont)
                k = k + 1
                a = this%base + cont(1, k)
                if (.not. this%signature(a, "OCHK")) return
                call v2_messages(a + 4, cont(2, k) - 8, flags)
            end do
        else
            version = int(this%u(a, 1))
            if (version /= 1) then
                call this%fail("unsupported object header version")
                return
            end if
            nmessages = int(this%u(a + 2, 2))
            chunk_size = this%u(a + 8, 4)
            obj%room = 16 + chunk_size
            call v1_messages(a + 16, chunk_size)
            k = 0
            do while (k < ncont)
                k = k + 1
                call v1_messages(this%base + cont(1, k), cont(2, k))
            end do
        end if

    contains

        subroutine add(kind, mflags, maddr, msize)
            integer, intent(in) :: kind, mflags
            integer(int64), intent(in) :: maddr, msize
            type(message_t), allocatable :: grown(:)

            if (kind == 16) then
                if (ncont == size(cont, 2)) then
                    call this%fail("too many object header continuation blocks")
                    return
                end if
                ncont = ncont + 1
                cont(1, ncont) = this%u(maddr, this%offset_size)
                cont(2, ncont) = this%u(maddr + this%offset_size, this%length_size)
                return
            end if
            if (kind == 0) return
            if (obj%count == size(obj%messages)) then
                allocate (grown(2 * obj%count))
                grown(1:obj%count) = obj%messages(1:obj%count)
                call move_alloc(grown, obj%messages)
            end if
            obj%count = obj%count + 1
            obj%messages(obj%count) = message_t(kind, mflags, maddr, msize)
        end subroutine add

        subroutine v2_messages(start, nbytes, hflags)
            integer(int64), intent(in) :: start, nbytes
            integer, intent(in) :: hflags
            integer(int64) :: p, last, msize
            integer :: kind, mflags, header

            header = 4
            if (btest(hflags, 2)) header = 6
            p = start
            last = start + nbytes
            do while (p + header <= last)
                kind = int(this%u(p, 1))
                msize = this%u(p + 1, 2)
                mflags = int(this%u(p + 3, 1))
                if (this%bad) return
                call add(kind, mflags, p + header, msize)
                p = p + header + msize
            end do
        end subroutine v2_messages

        subroutine v1_messages(start, nbytes)
            integer(int64), intent(in) :: start, nbytes
            integer(int64) :: p, last, msize
            integer :: kind, mflags

            p = start
            last = start + nbytes
            do while (p + 8 <= last)
                kind = int(this%u(p, 2))
                msize = this%u(p + 2, 2)
                mflags = int(this%u(p + 4, 1))
                if (this%bad) return
                call add(kind, mflags, p + 8, msize)
                p = p + 8 + msize
            end do
        end subroutine v1_messages

    end function parse_object

    !> Messages of `kind` in the object, in header order.
    function object_messages(this, obj, kind) result(found)
        class(h5_reader_t), intent(inout) :: this
        type(object_t), intent(in) :: obj
        integer, intent(in) :: kind
        type(message_t), allocatable :: found(:)

        if (this%bad) then
            allocate (found(0))
            return
        end if
        found = pack(obj%messages(1:obj%count), obj%messages(1:obj%count)%kind == kind)
    end function object_messages

    !> Address of the message body that a shared message refers to.
    function shared_target(this, msg, kind) result(target_msg)
        class(h5_reader_t), intent(inout) :: this
        type(message_t), intent(in) :: msg
        integer, intent(in) :: kind
        type(message_t) :: target_msg
        type(object_t) :: other
        type(message_t), allocatable :: found(:)
        integer :: version, stype
        integer(int64) :: a

        target_msg = msg
        if (.not. btest(msg%flags, 1)) return
        version = int(this%u(msg%address, 1))
        stype = int(this%u(msg%address + 1, 1))
        if (version == 1) then
            a = this%u(msg%address + 8, this%offset_size)
        else if (stype == 2 .or. version == 2) then
            a = this%u(msg%address + 2, this%offset_size)
        else
            call this%fail("messages in the shared-message heap are not supported", &
                FORTIO_ENOTSUP)
            return
        end if
        other = this%parse_object(a)
        found = this%object_messages(other, kind)
        if (size(found) == 0) then
            call this%fail("shared message target has no message of its type")
            return
        end if
        target_msg = found(1)
    end function shared_target

    ! ------------------------------------------------------------------ groups and links

    !> Number in this%groups of the group at `address`, 0 after a failure.
    integer function links(this, address)
        class(h5_reader_t), intent(inout) :: this
        integer(int64), intent(in) :: address
        type(group_cache_t) :: group
        type(object_t) :: obj
        type(message_t), allocatable :: found(:)
        type(group_cache_t), allocatable :: grown(:)
        integer(int64), allocatable :: records(:)
        integer :: i, n, record_size, nrec
        integer(int64) :: heap, btree, oa, ol

        do i = 1, this%ngroups
            if (this%groups(i)%address == address) then
                links = i
                return
            end if
        end do
        links = 0
        group%address = address
        allocate (character(len=1024) :: group%pool)
        allocate (group%first(65), group%targets(64), group%created(64))
        group%first(1) = 1
        obj = this%parse_object(address)
        found = this%object_messages(obj, 17)
        if (size(found) > 0) call symbol_table(this%u(found(1)%address, this%offset_size), &
            this%u(found(1)%address + this%offset_size, this%offset_size))
        found = this%object_messages(obj, 6)
        allocate (group%others(0))
        do i = 1, size(found)
            call link_message(found(i)%address, found(i)%size)
        end do
        found = this%object_messages(obj, 2)
        if (size(found) > 0) then
            n = int(this%u(found(1)%address + 1, 1))
            heap = this%u(found(1)%address + 2 + merge(8, 0, btest(n, 0)), this%offset_size)
            btree = this%u(found(1)%address + 2 + merge(8, 0, btest(n, 0)) + this%offset_size, &
                this%offset_size)
            if (heap /= UNDEFINED .and. btree /= UNDEFINED) then
                call this%bt2_records(btree, records, record_size, nrec)
                ! type-5 records: 4-byte name hash, then the heap ID
                do i = 1, nrec
                    call this%fheap_object(heap, records(i) + 4, oa, ol)
                    if (this%bad) return
                    call link_message(oa, ol)
                end do
            end if
        end if
        if (this%bad) return
        call index_names(group)
        if (.not. allocated(this%groups)) allocate (this%groups(8))
        if (this%ngroups == size(this%groups)) then
            allocate (grown(2 * this%ngroups))
            grown(1:this%ngroups) = this%groups(1:this%ngroups)
            call move_alloc(grown, this%groups)
        end if
        this%ngroups = this%ngroups + 1
        this%groups(this%ngroups) = group
        links = this%ngroups

    contains

        !> Append a link whose name has `length` bytes at file offset `a`.
        subroutine push(a, length, target_address, created)
            integer(int64), intent(in) :: a, length, target_address, created
            integer(int64), allocatable :: grown(:)
            integer(int64) :: at, i
            integer :: n

            if (a < 0 .or. length < 0 .or. a + length > this%length) then
                call this%fail("HDF5 link name points outside the file")
                return
            end if
            n = group%count + 1
            if (n > size(group%targets)) then
                allocate (grown(2 * n))
                grown(:n - 1) = group%targets(:n - 1)
                call move_alloc(grown, group%targets)
                allocate (grown(2 * n))
                grown(:n - 1) = group%created(:n - 1)
                call move_alloc(grown, group%created)
                allocate (grown(2 * n + 1))
                grown(:n) = group%first(:n)
                call move_alloc(grown, group%first)
            end if
            at = group%first(n)
            if (at + length - 1 > len(group%pool)) then
                ! nvfortran 26.11 keeps the old length of a component after move_alloc.
                group%pool = group%pool // repeat(" ", int(at + length))
            end if
            do i = 0, length - 1
                group%pool(at + i:at + i) = achar(iand(int(this%m(a + i)), 255))
            end do
            group%first(n + 1) = at + length
            group%targets(n) = target_address
            group%created(n) = created
            group%count = n
        end subroutine push

        subroutine link_message(a, length)
            integer(int64), intent(in) :: a, length
            integer(int64) :: p, nlen, created
            integer :: flags, ltype, width

            flags = int(this%u(a + 1, 1))
            p = a + 2
            ltype = 0
            if (btest(flags, 3)) then
                ltype = int(this%u(p, 1))
                p = p + 1
            end if
            created = -1
            if (btest(flags, 2)) then
                created = this%u(p, 8)
                p = p + 8
            end if
            if (btest(flags, 4)) p = p + 1
            width = 2**iand(flags, 3)
            nlen = this%u(p, width)
            p = p + width
            if (ltype == 0) then
                call push(p, nlen, this%u(p + nlen, this%offset_size), created)
            else
                call append_message(group%others, 6, 0, this%bytes(a, length))
            end if
        end subroutine link_message

        recursive subroutine symbol_table(btree_address, heap_address)
            integer(int64), intent(in) :: btree_address, heap_address
            integer(int64) :: data_segment

            if (.not. this%signature(this%base + heap_address, "HEAP")) return
            data_segment = this%u(this%base + heap_address + 8 + 2 * this%length_size, &
                this%offset_size)
            call group_node(btree_address, data_segment)
        end subroutine symbol_table

        recursive subroutine group_node(node, data_segment)
            integer(int64), intent(in) :: node, data_segment
            integer(int64) :: a, child, entry, name_offset
            integer :: level, used, k, nsym, j

            a = this%base + node
            if (.not. this%signature(a, "TREE")) return
            level = int(this%u(a + 5, 1))
            used = int(this%u(a + 6, 2))
            a = a + 8 + 2 * this%offset_size
            do k = 0, used - 1
                child = this%u(a + this%length_size + k * (this%length_size + this%offset_size), &
                    this%offset_size)
                if (level > 0) then
                    call group_node(child, data_segment)
                    cycle
                end if
                if (.not. this%signature(this%base + child, "SNOD")) return
                nsym = int(this%u(this%base + child + 6, 2))
                do j = 0, nsym - 1
                    entry = this%base + child + 8 + j * (2 * this%offset_size + 24)
                    name_offset = this%u(entry, this%offset_size)
                    name_offset = this%base + data_segment + name_offset
                    if (this%u(entry + 2 * this%offset_size, 4) == 2) then
                        call soft_link(name_offset, this%base + data_segment + &
                            this%u(entry + 2 * this%offset_size + 8, 4))
                        cycle
                    end if
                    call push(name_offset, c_length(name_offset), &
                        this%u(entry + this%offset_size, this%offset_size), -1_int64)
                end do
            end do
        end subroutine group_node

        !> Keeps the soft link of a symbol table as a link message.
        subroutine soft_link(name, path)
            integer(int64), intent(in) :: name, path
            integer(int64) :: n, m

            n = c_length(name)
            m = c_length(path)
            if (n > 32767 .or. m > 32767) then
                call this%fail("an HDF5 soft link is too long")
                return
            end if
            call append_message(group%others, 6, 0, [1_int8, 9_int8, 1_int8, low(n), &
                int(n / 256, int8), this%bytes(name, n), low(m), int(m / 256, int8), &
                this%bytes(path, m)])
        end subroutine soft_link

        pure integer(int8) function low(n)
            integer(int64), intent(in) :: n
            integer :: byte

            byte = int(iand(n, 255_int64))
            low = int(byte - merge(256, 0, byte > 127), int8)
        end function low

        !> Bytes before the next zero byte.
        integer(int64) function c_length(a)
            integer(int64), intent(in) :: a

            c_length = 0
            do while (a + c_length < this%length)
                if (this%m(a + c_length) == 0_int8) exit
                c_length = c_length + 1
            end do
        end function c_length

    end function links

    subroutine index_names(group)
        type(group_cache_t), intent(inout) :: group
        integer :: i, slot

        slot = 8
        do while (slot < 2 * group%count)
            slot = 2 * slot
        end do
        allocate (group%slots(0:slot - 1), source=0)
        do i = 1, group%count
            slot = iand(hash(link_name(group, i)), size(group%slots) - 1)
            do while (group%slots(slot) /= 0)
                slot = iand(slot + 1, size(group%slots) - 1)
            end do
            group%slots(slot) = i
        end do
    end subroutine index_names

    pure function link_name(group, i) result(name)
        type(group_cache_t), intent(in) :: group
        integer, intent(in) :: i
        character(len=group%first(i + 1) - group%first(i)) :: name

        name = group%pool(group%first(i):group%first(i + 1) - 1)
    end function link_name

    pure integer function hash(name)
        character(len=*), intent(in) :: name
        integer(int64) :: h
        integer :: i

        h = 5381_int64
        do i = 1, len(name)
            h = iand(33_int64 * h + iachar(name(i:i)), int(z'7fffffff', int64))
        end do
        hash = int(h)
    end function hash

    !> Target address of the link `name`, or UNDEFINED.
    pure integer(int64) function link_target(group, name)
        type(group_cache_t), intent(in) :: group
        character(len=*), intent(in) :: name
        integer :: slot, i

        link_target = UNDEFINED
        slot = iand(hash(name), size(group%slots) - 1)
        do
            i = group%slots(slot)
            if (i == 0) return
            if (group%first(i + 1) - group%first(i) == len(name)) then
                if (group%pool(group%first(i):group%first(i + 1) - 1) == name) then
                    link_target = group%targets(i)
                    return
                end if
            end if
            slot = iand(slot + 1, size(group%slots) - 1)
        end do
    end function link_target

    !> Object address of `path`, or UNDEFINED.
    integer(int64) function resolve(this, path)
        class(h5_reader_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        integer :: first, last, group

        resolve = this%root
        first = 1
        do while (first <= len(path))
            last = index(path(first:), "/")
            if (last == 0) then
                last = len(path)
            else
                last = first + last - 2
            end if
            if (last >= first .and. path(first:last) /= ".") then
                group = this%links(resolve)
                if (group == 0) then
                    resolve = UNDEFINED
                    return
                end if
                resolve = link_target(this%groups(group), path(first:last))
                if (resolve == UNDEFINED) return
            end if
            first = last + 2
        end do
    end function resolve

    ! ------------------------------------------------------------------ datatypes

    recursive function parse_type(this, a, used) result(t)
        class(h5_reader_t), intent(inout) :: this
        integer(int64), intent(in) :: a
        integer(int64), intent(out), optional :: used
        type(h5_type_t) :: t, child
        integer :: bits, version, n, i, ndims, width, nlen
        integer(int64) :: p, start, sub
        character(len=:), allocatable :: name

        start = a
        version = int(shiftr(this%u(a, 1), 4))
        t%class = int(iand(this%u(a, 1), 15_int64))
        bits = int(this%u(a + 1, 3))
        t%size = int(this%u(a + 4, 4))
        p = a + 8
        select case (t%class)
        case (H5_INTEGER, H5_BITFIELD)
            t%little_endian = .not. btest(bits, 0)
            t%signed = btest(bits, 3)
            t%full_width = this%u(p, 2) == 0 .and. this%u(p + 2, 2) == 8 * t%size
            p = p + 4
        case (H5_FLOAT)
            t%little_endian = .not. btest(bits, 0)
            if (btest(bits, 6)) call this%fail("VAX floating point is not supported", &
                FORTIO_ENOTSUP)
            p = p + 12
        case (H5_TIME)
            p = p + 2
        case (H5_STRING)
            t%padding = iand(bits, 15)
        case (H5_OPAQUE)
            p = p + iand(bits, 255)
        case (H5_COMPOUND)
            n = iand(bits, 65535)
            allocate (t%member_names(n), t%member_offsets(n), t%members(n))
            do i = 1, n
                name = text_of(this%bytes(p, name_length(p)))
                t%member_names(i) = name
                if (version >= 3) then
                    p = p + len(name) + 1
                    width = 1
                    if (t%size >= 256) width = 2
                    if (t%size >= 65536) width = 3
                    if (t%size >= 16777216) width = 4
                    t%member_offsets(i) = int(this%u(p, width))
                    p = p + width
                else
                    p = p + pad8(len(name) + 1)
                    t%member_offsets(i) = int(this%u(p, 4))
                    p = p + 4
                    if (version == 1) p = p + 28
                end if
                child = this%parse_type(p, sub)
                t%members(i) = child%h5_element_type_t
                p = p + sub
            end do
        case (H5_REFERENCE)
            t%padding = iand(bits, 15)
        case (H5_ENUM)
            n = iand(bits, 65535)
            allocate (t%base(1))
            child = this%parse_type(p, sub)
            t%base(1) = child%h5_element_type_t
            ! The values are stored as the integer base type.
            t%little_endian = child%little_endian
            t%signed = child%signed
            t%full_width = child%full_width
            p = p + sub
            do i = 1, n
                nlen = int(name_length(p)) + 1
                if (version >= 3) then
                    p = p + nlen
                else
                    p = p + pad8(nlen)
                end if
            end do
            p = p + int(n, int64) * t%base(1)%size
        case (H5_VLEN)
            t%vlen_string = iand(bits, 15) == 1
            t%padding = iand(shiftr(bits, 4), 15)
            allocate (t%base(1))
            child = this%parse_type(p, sub)
            t%base(1) = child%h5_element_type_t
            p = p + sub
        case (H5_ARRAY)
            ndims = int(this%u(p, 1))
            allocate (t%array_dims(ndims))
            if (version < 3) then
                p = p + 4
            else
                p = p + 1
            end if
            do i = 1, ndims
                t%array_dims(i) = this%u(p, 4)
                p = p + 4
            end do
            if (version < 3) p = p + 4 * ndims
            allocate (t%base(1))
            child = this%parse_type(p, sub)
            t%base(1) = child%h5_element_type_t
            p = p + sub
        case default
            call this%fail("unknown HDF5 datatype class")
        end select
        if (present(used)) used = p - start

    contains

        !> Bytes from `q` to the next NUL.
        integer(int64) function name_length(q)
            integer(int64), intent(in) :: q
            integer(int64) :: e

            e = q
            do while (e < this%length)
                if (this%m(e) == 0_int8) exit
                e = e + 1
            end do
            name_length = e - q
        end function name_length

    end function parse_type

    pure integer(int64) function pad8(n)
        integer, intent(in) :: n

        pad8 = int(8 * ((n + 7) / 8), int64)
    end function pad8

    !> True for a compound of two floating-point members, the usual complex encoding.
    elemental logical function type_is_complex(this)
        class(h5_type_t), intent(in) :: this

        type_is_complex = .false.
        if (this%class /= H5_COMPOUND) return
        if (.not. allocated(this%members)) return
        if (size(this%members) /= 2) return
        type_is_complex = this%members(1)%class == H5_FLOAT .and. &
            this%members(2)%class == H5_FLOAT .and. this%members(1)%size == this%members(2)%size
    end function type_is_complex

    !> Dimensions of a dataspace message; scalar gives size 0, null gives -1 in dims(1).
    function parse_space(this, a, maxdims) result(dims)
        class(h5_reader_t), intent(inout) :: this
        integer(int64), intent(in) :: a
        integer(int64), allocatable, intent(out), optional :: maxdims(:)
        integer(int64), allocatable :: dims(:)
        integer :: version, rank, flags, stype, i
        integer(int64) :: p

        version = int(this%u(a, 1))
        rank = int(this%u(a + 1, 1))
        flags = int(this%u(a + 2, 1))
        if (version == 1) then
            p = a + 8
            stype = 1
            if (rank == 0) stype = 0
        else
            stype = int(this%u(a + 3, 1))
            p = a + 4
        end if
        if (stype == 2) then
            dims = [-1_int64]
            if (present(maxdims)) maxdims = dims
            return
        end if
        allocate (dims(rank))
        do i = 1, rank
            dims(i) = this%u(p, this%length_size)
            p = p + this%length_size
        end do
        if (.not. present(maxdims)) return
        maxdims = dims
        if (btest(flags, 0)) then
            do i = 1, rank
                maxdims(i) = this%u(p, this%length_size)
                p = p + this%length_size
            end do
        end if
    end function parse_space

    ! ------------------------------------------------------------------ datasets

    !> Make the object at `address` the selected one.
    subroutine select(this, address)
        class(h5_reader_t), intent(inout) :: this
        integer(int64), intent(in) :: address
        type(object_t) :: obj
        type(dataset_t), allocatable :: d
        integer :: i

        if (this%selected == address) return
        this%selected = UNDEFINED
        do i = 1, REMEMBERED
            if (this%recent(i)%address /= address) cycle
            call move_alloc(this%recent(i)%data, d)
            this%recent(i)%address = UNDEFINED
            exit
        end do
        if (allocated(d) .or. this%data_address == address) then
            this%selected_dataset = .true.
        else
            obj = this%parse_object(address)
            if (this%bad) return
            this%selected_dataset = any(obj%messages(:obj%count)%kind == 1)
            if (this%selected_dataset) then
                allocate (d)
                d = this%dataset(obj)
            end if
            if (this%bad) return
        end if
        if (allocated(d)) then
            call put_aside(this)
            call move_alloc(d, this%data)
            this%data_address = address
        end if
        this%selected = address
    end subroutine select

    !> Keeps the dataset read last if it has chunks, instead of the oldest one.
    subroutine put_aside(this)
        class(h5_reader_t), intent(inout) :: this

        if (.not. allocated(this%data)) return
        if (.not. allocated(this%data%chunks)) return
        this%turn = 1 + mod(this%turn, REMEMBERED)
        call move_alloc(this%data, this%recent(this%turn)%data)
        this%recent(this%turn)%address = this%data_address
    end subroutine put_aside

    function dataset(this, obj) result(d)
        class(h5_reader_t), intent(inout) :: this
        type(object_t), intent(in) :: obj
        type(dataset_t) :: d
        type(message_t), allocatable :: found(:)
        type(message_t) :: msg
        integer(int64) :: a, p
        integer :: version, rank, i, nfilters, id, nvalues, namelen, flags, width

        found = this%object_messages(obj, 1)
        if (size(found) == 0) then
            call this%fail("object is not a dataset")
            return
        end if
        d%dims = this%parse_space(found(1)%address, d%maxdims)
        found = this%object_messages(obj, 3)
        if (size(found) == 0) then
            call this%fail("dataset without a datatype")
            return
        end if
        msg = this%shared_target(found(1), 3)
        d%type = this%parse_type(msg%address)
        allocate (d%filters(0))
        found = this%object_messages(obj, 11)
        if (size(found) > 0) then
            a = found(1)%address
            version = int(this%u(a, 1))
            nfilters = int(this%u(a + 1, 1))
            p = a + 2
            if (version == 1) p = a + 8
            do i = 1, nfilters
                id = int(this%u(p, 2))
                namelen = 0
                if (version == 1 .or. id >= 256) then
                    namelen = int(this%u(p + 2, 2))
                    p = p + 2
                end if
                flags = int(this%u(p + 2, 2))
                nvalues = int(this%u(p + 4, 2))
                p = p + 6
                if (version == 1) then
                    p = p + pad8(namelen)
                else
                    p = p + namelen
                end if
                p = p + 4 * nvalues
                if (version == 1 .and. mod(nvalues, 2) == 1) p = p + 4
                d%filters = [d%filters, id]
            end do
        end if
        allocate (d%fill(0))
        found = this%object_messages(obj, 5)
        if (size(found) > 0) then
            a = found(1)%address
            version = int(this%u(a, 1))
            if (version <= 2) then
                if (this%u(a + 3, 1) /= 0 .or. version == 1) then
                    d%fill = this%bytes(a + 8, this%u(a + 4, 4))
                end if
            else
                flags = int(this%u(a + 1, 1))
                if (btest(flags, 5)) d%fill = this%bytes(a + 6, this%u(a + 2, 4))
            end if
        else
            found = this%object_messages(obj, 4)
            if (size(found) > 0) d%fill = this%bytes(found(1)%address + 4, &
                this%u(found(1)%address, 4))
        end if
        found = this%object_messages(obj, 8)
        if (size(found) == 0) then
            call this%fail("dataset without a layout")
            return
        end if
        if (size(this%object_messages(obj, 7)) > 0) then
            d%layout_class = LAYOUT_EXTERNAL
            return
        end if
        a = found(1)%address
        version = int(this%u(a, 1))
        d%layout_version = version
        if (version < 3) then
            rank = int(this%u(a + 1, 1))
            d%layout_class = int(this%u(a + 2, 1))
            p = a + 8
            if (d%layout_class /= 0) then
                d%address = this%u(p, this%offset_size)
                p = p + this%offset_size
            end if
            allocate (d%chunk(rank))
            do i = 1, rank
                d%chunk(i) = this%u(p, 4)
                p = p + 4
            end do
            if (d%layout_class == 2) then
                d%chunk = d%chunk(1:rank - 1)
            else if (d%layout_class == 0) then
                d%storage_size = this%u(p, 4)
                d%compact_address = p + 4
            end if
            return
        end if
        d%layout_class = int(this%u(a + 1, 1))
        p = a + 2
        select case (d%layout_class)
        case (0)
            d%storage_size = this%u(p, 2)
            d%compact_address = p + 2
        case (1)
            d%address = this%u(p, this%offset_size)
            d%storage_size = this%u(p + this%offset_size, this%length_size)
        case (2)
            if (version == 3) then
                rank = int(this%u(p, 1))
                d%address = this%u(p + 1, this%offset_size)
                p = p + 1 + this%offset_size
                allocate (d%chunk(rank - 1))
                do i = 1, rank - 1
                    d%chunk(i) = this%u(p, 4)
                    p = p + 4
                end do
                d%index_type = 0
            else
                d%layout_flags = int(this%u(p, 1))
                rank = int(this%u(p + 1, 1))
                width = int(this%u(p + 2, 1))
                p = p + 3
                allocate (d%chunk(rank - 1))
                do i = 1, rank - 1
                    d%chunk(i) = this%u(p, width)
                    p = p + width
                end do
                p = p + width
                d%index_type = int(this%u(p, 1))
                p = p + 1
                select case (d%index_type)
                case (1)
                    if (btest(d%layout_flags, 1)) then
                        d%single_size = this%u(p, this%length_size)
                        d%single_mask = int(this%u(p + this%length_size, 4))
                        p = p + this%length_size + 4
                    end if
                case (3)
                    d%page_bits = int(this%u(p, 1))
                    p = p + 1
                case (4)
                    p = p + 5
                case (5)
                    p = p + 6
                end select
                d%address = this%u(p, this%offset_size)
            end if
        end select
    end function dataset

    !> All allocated chunks with their element offsets.
    subroutine gather_chunks(this)
        class(h5_reader_t), intent(inout) :: this
        type(chunk_list_t) :: chunks
        integer :: rank, i, record_size, nrec, size_bytes
        integer(int64) :: nchunk_total, k, chunk_bytes
        integer(int64), allocatable :: grid(:)
        integer(int64), allocatable :: records(:)
        ! extensible-array state shared with its block readers
        integer(int64) :: ea_nelem, db_addr
        integer(int64), allocatable :: counts(:)
        integer, allocatable :: order(:)
        integer :: entry_size, page_bits, off_bytes
        logical :: filtered

        rank = size(this%data%chunk)
        if (this%data%address == UNDEFINED) then
            this%data%chunks = chunks
            return
        end if
        allocate (grid(rank))
        do i = 1, rank
            ! fixed and implicit indexes number chunks over the maximum dimensions
            if (this%data%maxdims(i) == UNDEFINED) then
                grid(i) = (this%data%dims(i) + this%data%chunk(i) - 1) / this%data%chunk(i)
            else
                grid(i) = (this%data%maxdims(i) + this%data%chunk(i) - 1) / this%data%chunk(i)
            end if
        end do
        chunk_bytes = product(this%data%chunk) * this%data%type%size
        select case (this%data%index_type)
        case (0)
            call v1_node(this%data%address)
        case (1)
            if (btest(this%data%layout_flags, 1)) then
                call add(this%data%address, this%data%single_size, this%data%single_mask, [(0_int64, i=1, rank)])
            else
                call add(this%data%address, chunk_bytes, 0, [(0_int64, i=1, rank)])
            end if
        case (2)
            nchunk_total = product(grid)
            do k = 0, nchunk_total - 1
                call add(this%data%address + k * chunk_bytes, chunk_bytes, 0, scaled(k, grid) * this%data%chunk)
            end do
        case (3)
            call fixed_array(this%data%address)
        case (4)
            call extensible_array(this%data%address)
        case (5)
            call this%bt2_records(this%data%address, records, record_size, nrec)
            size_bytes = record_size - this%offset_size - 8 * rank
            if (size_bytes > 0) size_bytes = size_bytes - 4
            do k = 1, nrec
                call bt2_chunk(records(k), size_bytes)
            end do
        case default
            call this%fail("unknown chunk index type")
        end select
        this%data%chunks = chunks

    contains

        subroutine add(address, nbytes, mask, offset)
            integer(int64), intent(in) :: address, nbytes
            integer, intent(in) :: mask
            integer(int64), intent(in) :: offset(:)

            if (address == UNDEFINED .or. address == 0) return
            call chunks%add(this%base + address, nbytes, mask, offset)
        end subroutine add

        !> Chunk grid coordinates of linear index `k`, last dimension fastest.
        function scaled(k, counts) result(c)
            integer(int64), intent(in) :: k
            integer(int64), intent(in) :: counts(:)
            integer(int64) :: c(size(counts)), rest
            integer :: j

            rest = k
            do j = size(counts), 1, -1
                c(j) = mod(rest, counts(j))
                rest = rest / counts(j)
            end do
        end function scaled

        recursive subroutine v1_node(node)
            integer(int64), intent(in) :: node
            integer(int64) :: a, key, child
            integer :: level, used, j, entry_size
            integer(int64), allocatable :: offset(:)

            a = this%base + node
            if (.not. this%signature(a, "TREE")) return
            level = int(this%u(a + 5, 1))
            used = int(this%u(a + 6, 2))
            a = a + 8 + 2 * this%offset_size
            entry_size = 8 + 8 * (rank + 1) + this%offset_size
            allocate (offset(rank))
            do j = 0, used - 1
                key = a + j * entry_size
                child = this%u(key + 8 + 8 * (rank + 1), this%offset_size)
                if (level > 0) then
                    call v1_node(child)
                else
                    do i = 1, rank
                        offset(i) = this%u(key + 8 + 8 * (i - 1), 8)
                    end do
                    call add(child, this%u(key, 4), int(this%u(key + 4, 4)), offset)
                end if
                if (this%bad) return
            end do
        end subroutine v1_node

        subroutine entry(p, entry_size, filtered, k, counts, order)
            integer(int64), intent(in) :: p
            integer, intent(in) :: entry_size
            logical, intent(in) :: filtered
            integer(int64), intent(in) :: k
            integer(int64), intent(in) :: counts(:)
            integer, intent(in), optional :: order(:)
            integer(int64) :: address, nbytes, c(size(counts)), cfile(size(counts))
            integer :: mask, size_len

            address = this%u(p, this%offset_size)
            nbytes = chunk_bytes
            mask = 0
            if (filtered) then
                size_len = entry_size - this%offset_size - 4
                nbytes = this%u(p + this%offset_size, size_len)
                mask = int(this%u(p + this%offset_size + size_len, 4))
            end if
            c = scaled(k, counts)
            if (present(order)) then
                ! counts are in index order; order(j) is the file dimension of index dimension j
                cfile(order) = c
            else
                cfile = c
            end if
            call add(address, nbytes, mask, cfile * this%data%chunk)
        end subroutine entry

        subroutine fixed_array(header)
            integer(int64), intent(in) :: header
            integer(int64) :: a, nentries, block, p, k, page_entries, npages, prefix, pg
            integer :: entry_size, page_bits
            logical :: filtered

            a = this%base + header
            if (.not. this%signature(a, "FAHD")) return
            filtered = this%u(a + 5, 1) == 1
            entry_size = int(this%u(a + 6, 1))
            page_bits = int(this%u(a + 7, 1))
            nentries = this%u(a + 8, this%length_size)
            block = this%base + this%u(a + 8 + this%length_size, this%offset_size)
            if (.not. this%signature(block, "FADB")) return
            prefix = 6 + this%offset_size
            page_entries = shiftl(1_int64, page_bits)
            if (nentries <= page_entries) then
                p = block + prefix
                do k = 0, nentries - 1
                    call entry(p + k * entry_size, entry_size, filtered, k, grid)
                end do
                return
            end if
            npages = (nentries + page_entries - 1) / page_entries
            ! paged: bitmap, block checksum, then each page followed by its checksum
            p = block + prefix + (npages + 7) / 8 + 4
            do pg = 0, npages - 1
                do k = pg * page_entries, min(nentries, (pg + 1) * page_entries) - 1
                    if (.not. btest(this%u(block + prefix + pg / 8, 1), int(7 - mod(pg, 8_int64)))) exit
                    call entry(p + (k - pg * page_entries) * entry_size, entry_size, filtered, &
                        k, grid)
                end do
                p = p + page_entries * entry_size + 4
            end do
        end subroutine fixed_array

        !> Extensible array: one unlimited dimension, which is the slowest in the index.
        subroutine extensible_array(header)
            integer(int64), intent(in) :: header
            integer(int64) :: a, ib, p, k, start, dblk_nelem, sb_addr
            integer :: max_bits, idx_elems, dblk_min, sblk_min_ptrs, nsblks, iblock_nsblks, &
                ndblk_addrs, s, j, ndblks, unlim, jj

            a = this%base + header
            if (.not. this%signature(a, "EAHD")) return
            filtered = this%u(a + 5, 1) == 1
            entry_size = int(this%u(a + 6, 1))
            max_bits = int(this%u(a + 7, 1))
            idx_elems = int(this%u(a + 8, 1))
            dblk_min = int(this%u(a + 9, 1))
            sblk_min_ptrs = int(this%u(a + 10, 1))
            page_bits = int(this%u(a + 11, 1))
            ea_nelem = this%u(a + 12 + 5 * this%length_size, this%length_size)
            ib = this%base + this%u(a + 12 + 6 * this%length_size, this%offset_size)
            if (ib == this%base + UNDEFINED) return
            if (.not. this%signature(ib, "EAIB")) return
            ! the index counts chunks with the unlimited dimension moved to the front
            unlim = 1
            do jj = 1, rank
                if (this%data%maxdims(jj) == UNDEFINED) unlim = jj
            end do
            allocate (order(rank), counts(rank))
            order(1) = unlim
            order(2:unlim) = [(jj, jj=1, unlim - 1)]
            order(unlim + 1:) = [(jj, jj=unlim + 1, rank)]
            counts(:) = grid(order)
            counts(1) = huge(1_int64)
            nsblks = 1 + (max_bits - log2_floor(int(dblk_min, int64)))
            iblock_nsblks = 2 * log2_floor(int(sblk_min_ptrs, int64))
            ndblk_addrs = 2 * (sblk_min_ptrs - 1)
            off_bytes = (max_bits + 7) / 8
            p = ib + 6 + this%offset_size
            do k = 0, min(int(idx_elems, int64), ea_nelem) - 1
                call entry(p + k * entry_size, entry_size, filtered, k, counts, order)
            end do
            p = p + int(idx_elems, int64) * entry_size
            start = idx_elems
            ! data blocks addressed from the index block, then secondary blocks
            j = 0
            do s = 0, nsblks - 1
                ndblks = 2**(s / 2)
                dblk_nelem = int(2**((s + 1) / 2), int64) * dblk_min
                if (s < iblock_nsblks) then
                    do k = 1, ndblks
                        db_addr = this%u(p + j * this%offset_size, this%offset_size)
                        j = j + 1
                        if (start >= ea_nelem) return
                        if (db_addr /= UNDEFINED) call data_block(db_addr, start, dblk_nelem)
                        start = start + dblk_nelem
                    end do
                else
                    if (s == iblock_nsblks) p = p + int(ndblk_addrs, int64) * this%offset_size
                    sb_addr = this%u(p + (s - iblock_nsblks) * this%offset_size, this%offset_size)
                    if (start >= ea_nelem) return
                    if (sb_addr /= UNDEFINED) then
                        call secondary_block(sb_addr, ndblks, start, dblk_nelem)
                    end if
                    start = start + ndblks * dblk_nelem
                end if
            end do
        end subroutine extensible_array

        subroutine data_block(block, first, count)
            integer(int64), intent(in) :: block, first, count
            integer(int64) :: q, i0, page_entries, npages, pg

            if (.not. this%signature(this%base + block, "EADB")) return
            q = this%base + block + 6 + this%offset_size + off_bytes
            page_entries = shiftl(1_int64, page_bits)
            if (count <= page_entries) then
                do i0 = 0, min(count, ea_nelem - first) - 1
                    call entry(q + i0 * entry_size, entry_size, filtered, first + i0, counts, order)
                end do
                return
            end if
            q = q + 4
            npages = count / page_entries
            do pg = 0, npages - 1
                do i0 = pg * page_entries, (pg + 1) * page_entries - 1
                    if (first + i0 >= ea_nelem) return
                    call entry(q + (i0 - pg * page_entries) * entry_size, entry_size, &
                        filtered, first + i0, counts, order)
                end do
                q = q + page_entries * entry_size + 4
            end do
        end subroutine data_block

        subroutine secondary_block(block, nblocks, first, count)
            integer(int64), intent(in) :: block, first, count
            integer, intent(in) :: nblocks
            integer(int64) :: q, bitmap_bytes
            integer :: b

            if (.not. this%signature(this%base + block, "EASB")) return
            q = this%base + block + 6 + this%offset_size + off_bytes
            bitmap_bytes = 0
            if (count > shiftl(1_int64, page_bits)) then
                bitmap_bytes = (nblocks * (count / shiftl(1_int64, page_bits)) + 7) / 8
            end if
            q = q + bitmap_bytes
            do b = 0, nblocks - 1
                db_addr = this%u(q + b * this%offset_size, this%offset_size)
                if (first + b * count >= ea_nelem) return
                if (db_addr /= UNDEFINED) call data_block(db_addr, first + b * count, count)
            end do
        end subroutine secondary_block

        subroutine bt2_chunk(r, size_len)
            integer(int64), intent(in) :: r
            integer, intent(in) :: size_len
            integer(int64), allocatable :: offset(:)
            integer(int64) :: address, nbytes, q
            integer :: mask, j

            allocate (offset(rank))
            address = this%u(r, this%offset_size)
            q = r + this%offset_size
            nbytes = chunk_bytes
            mask = 0
            if (size_len > 0) then
                nbytes = this%u(q, size_len)
                mask = int(this%u(q + size_len, 4))
                q = q + size_len + 4
            end if
            do j = 1, rank
                offset(j) = this%u(q, 8) * this%data%chunk(j)
                q = q + 8
            end do
            call add(address, nbytes, mask, offset)
        end subroutine bt2_chunk

    end subroutine gather_chunks

    !> Bytes of all elements of a dataset.
    integer(int64) function dataset_bytes(d)
        type(dataset_t), intent(in) :: d

        dataset_bytes = max(product(d%dims), 0_int64) * d%type%size
    end function dataset_bytes

    !> Elements start + 1 to start + count of every dimension of the selected dataset, in
    !> file order. `out` has their size in bytes.
    subroutine read_box(this, start, count, out)
        class(h5_reader_t), intent(inout) :: this
        integer(int64), intent(in) :: start(:), count(:)
        integer(int8), intent(out), contiguous :: out(:)
        integer(int64) :: address, length, needed, zeros(size(start))
        integer :: code

        if (size(out, kind=int64) == 0) return
        length = dataset_bytes(this%data)
        zeros = 0
        select case (this%data%layout_class)
        case (0)
            address = this%data%compact_address
            if (this%data%storage_size < length) then
                call set_fill()
                return
            end if
        case (1)
            address = this%base + this%data%address
            if (this%data%address == UNDEFINED) then
                call set_fill()
                return
            end if
        case (2)
            if (.not. allocated(this%data%chunks)) call this%gather_chunks()
            if (this%bad) return
            needed = product((this%data%dims - 1) / this%data%chunk + 1)
            if (this%data%chunks%count < needed) call set_fill()
            call read_chunks(this%m, this%data%chunks, this%data%dims, this%data%chunk, &
                this%data%type%size, this%data%filters, start, count, out, code)
            select case (code)
            case (CHUNK_OK)
                continue
            case (CHUNK_OUTSIDE)
                call this%fail("HDF5 data points outside the file")
            case (CHUNK_DAMAGED)
                call this%fail("a stored HDF5 chunk is damaged", FORTIO_EIO)
            case (CHUNK_CHECKSUM)
                call this%fail("the checksum of an HDF5 chunk differs", FORTIO_EIO)
            case default
                call this%fail("an HDF5 filter is not supported", FORTIO_ENOTSUP)
            end select
            return
        case (LAYOUT_EXTERNAL)
            call this%fail("HDF5 data in other files are not supported", FORTIO_ENOTSUP)
            return
        case default
            call this%fail("virtual HDF5 datasets are not supported", FORTIO_ENOTSUP)
            return
        end select
        if (address < 0 .or. address > this%length - length) then
            call this%fail("HDF5 data points outside the file")
            return
        end if
        call copy_box(this%data%type%size, count, this%m(address:address + length - 1), &
            this%data%dims, start, out, count, zeros)

    contains

        subroutine set_fill()
            integer(int64) :: i, width

            width = this%data%type%size
            if (size(this%data%fill) == width) then
                if (any(this%data%fill /= 0_int8)) then
                    do i = 0, size(out, kind=int64) / width - 1
                        out(i * width + 1:(i + 1) * width) = this%data%fill
                    end do
                    return
                end if
            end if
            out = 0_int8
        end subroutine set_fill

    end subroutine read_box

    ! ------------------------------------------------------------------ heaps and B-trees

    !> File address and length of a fractal-heap object, from the heap ID at `id`.
    subroutine fheap_object(this, header, id, address, length)
        class(h5_reader_t), intent(inout) :: this
        integer(int64), intent(in) :: header, id
        integer(int64), intent(out) :: address, length
        integer(int64) :: a, start_size, max_direct, root, offset, max_heap_bits, max_managed
        integer :: id_type, width, root_rows, offset_bytes, length_bytes, filter_len, id0

        address = UNDEFINED
        length = 0
        a = this%base + header
        if (.not. this%signature(a, "FRHP")) return
        filter_len = int(this%u(a + 7, 2))
        max_managed = this%u(a + 10, 4)
        a = a + 14 + 10 * this%length_size + 2 * this%offset_size
        width = int(this%u(a, 2))
        start_size = this%u(a + 2, this%length_size)
        max_direct = this%u(a + 2 + this%length_size, this%length_size)
        max_heap_bits = this%u(a + 2 + 2 * this%length_size, 2)
        root = this%u(a + 6 + 2 * this%length_size, this%offset_size)
        root_rows = int(this%u(a + 6 + 2 * this%length_size + this%offset_size, 2))
        id0 = int(this%u(id, 1))
        id_type = iand(shiftr(id0, 4), 3)
        if (id_type == 2) then
            ! tiny object stored in the ID itself
            length = iand(id0, 15) + 1
            address = id + 1
            return
        end if
        if (id_type /= 0) then
            call this%fail("huge fractal-heap objects are not supported")
            return
        end if
        if (filter_len > 0) then
            call this%fail("filtered fractal heaps are not supported")
            return
        end if
        offset_bytes = int((max_heap_bits + 7) / 8)
        length_bytes = min((log2_floor(max_direct) + 7) / 8, limit_size(max_managed))
        offset = this%u(id + 1, offset_bytes)
        length = this%u(id + 1 + offset_bytes, length_bytes)
        if (root_rows == 0) then
            call direct(root, offset)
        else
            call indirect(root, root_rows, 0_int64)
        end if

    contains

        integer(int64) function row_size(r)
            integer, intent(in) :: r

            if (r <= 1) then
                row_size = start_size
            else
                row_size = start_size * shiftl(1_int64, r - 1)
            end if
        end function row_size

        subroutine direct(block, local)
            integer(int64), intent(in) :: block, local

            if (.not. this%signature(this%base + block, "FHDB")) return
            address = this%base + block + local
        end subroutine direct

        recursive subroutine indirect(block, nrows, block_offset)
            integer(int64), intent(in) :: block, block_offset
            integer, intent(in) :: nrows
            integer(int64) :: q, off, child
            integer :: r, c, max_direct_rows, slot, child_rows

            q = this%base + block
            if (.not. this%signature(q, "FHIB")) return
            q = q + 5 + this%offset_size + offset_bytes
            max_direct_rows = log2_floor(max_direct) - log2_floor(start_size) + 2
            off = block_offset
            slot = 0
            do r = 0, nrows - 1
                do c = 0, width - 1
                    if (offset >= off .and. offset < off + row_size(r)) then
                        child = this%u(q + int(slot, int64) * this%offset_size, this%offset_size)
                        if (r < max_direct_rows) then
                            call direct(child, offset - off)
                        else
                            child_rows = log2_floor(row_size(r)) - &
                                log2_floor(start_size * width) + 1
                            call indirect(child, child_rows, off)
                        end if
                        return
                    end if
                    off = off + row_size(r)
                    slot = slot + 1
                end do
            end do
            call this%fail("fractal-heap offset outside the heap")
        end subroutine indirect

    end subroutine fheap_object

    !> File addresses of all records of a version-2 B-tree, in key order.
    subroutine bt2_records(this, header, records, record_size, nrec)
        class(h5_reader_t), intent(inout) :: this
        integer(int64), intent(in) :: header
        integer(int64), allocatable, intent(out) :: records(:)
        integer, intent(out) :: record_size, nrec
        integer(int64) :: a, node_size, root, total
        integer :: depth, root_nrec, d, max_nrec_size
        integer(int64), allocatable :: max_nrec(:), cum_max(:)
        integer, allocatable :: cum_size(:)

        allocate (records(0))
        nrec = 0
        record_size = 0
        a = this%base + header
        if (.not. this%signature(a, "BTHD")) return
        node_size = this%u(a + 6, 4)
        record_size = int(this%u(a + 10, 2))
        depth = int(this%u(a + 12, 2))
        root = this%u(a + 16, this%offset_size)
        root_nrec = int(this%u(a + 16 + this%offset_size, 2))
        total = this%u(a + 18 + this%offset_size, this%length_size)
        if (root == UNDEFINED .or. total == 0 .or. record_size == 0) return
        allocate (max_nrec(0:depth), cum_max(0:depth), cum_size(0:depth))
        max_nrec(0) = (node_size - 10) / record_size
        cum_max(0) = max_nrec(0)
        cum_size(0) = 0
        max_nrec_size = limit_size(max_nrec(0))
        do d = 1, depth
            max_nrec(d) = (node_size - (10 + this%offset_size + max_nrec_size + cum_size(d - 1))) &
                / (record_size + this%offset_size + max_nrec_size + cum_size(d - 1))
            cum_max(d) = (max_nrec(d) + 1) * cum_max(d - 1) + max_nrec(d)
            cum_size(d) = limit_size(cum_max(d))
        end do
        deallocate (records)
        allocate (records(total))
        call node(root, root_nrec, depth)

    contains

        recursive subroutine node(address, n, level)
            integer(int64), intent(in) :: address
            integer, intent(in) :: n, level
            integer(int64) :: q, ptr
            integer :: i, child_n, psize

            q = this%base + address
            if (level == 0) then
                if (.not. this%signature(q, "BTLF")) return
                do i = 0, n - 1
                    call take(q + 6 + int(i, int64) * record_size)
                end do
                return
            end if
            if (.not. this%signature(q, "BTIN")) return
            q = q + 6
            psize = this%offset_size + max_nrec_size + cum_size(level - 1)
            ptr = q + int(n, int64) * record_size
            do i = 0, n
                child_n = int(this%u(ptr + int(i, int64) * psize + this%offset_size, max_nrec_size))
                call node(this%u(ptr + int(i, int64) * psize, this%offset_size), child_n, level - 1)
                if (this%bad) return
                if (i < n) call take(q + int(i, int64) * record_size)
            end do
        end subroutine node

        subroutine take(q)
            integer(int64), intent(in) :: q

            if (nrec >= size(records)) return
            nrec = nrec + 1
            records(nrec) = q
        end subroutine take

    end subroutine bt2_records

    !> Object `index` of the global heap collection at `collection`.
    function gheap_object(this, collection, index) result(obj)
        class(h5_reader_t), intent(inout) :: this
        integer(int64), intent(in) :: collection, index
        integer(int8), allocatable :: obj(:)
        integer(int64) :: a, p, total, idx, osize
        integer :: i

        if (this%gheap_address /= collection) then
            a = this%base + collection
            if (.not. this%signature(a, "GCOL")) then
                allocate (obj(0))
                return
            end if
            total = this%u(a + 8, this%length_size)
            if (allocated(this%gheap_index)) deallocate (this%gheap_index, this%gheap_offset, &
                this%gheap_size)
            allocate (this%gheap_index(0), this%gheap_offset(0), this%gheap_size(0))
            p = a + 8 + this%length_size
            do while (p + 8 + this%length_size <= a + total)
                idx = this%u(p, 2)
                if (idx == 0) exit
                osize = this%u(p + 8, this%length_size)
                this%gheap_index = [this%gheap_index, idx]
                this%gheap_offset = [this%gheap_offset, p + 8 + this%length_size]
                this%gheap_size = [this%gheap_size, osize]
                p = p + 8 + this%length_size + pad8(int(osize))
            end do
            this%gheap_address = collection
        end if
        do i = 1, size(this%gheap_index)
            if (this%gheap_index(i) == index) then
                obj = this%bytes(this%gheap_offset(i), this%gheap_size(i))
                return
            end if
        end do
        call this%fail("global heap object not found")
        allocate (obj(0))
    end function gheap_object

    ! ------------------------------------------------------------------ attributes

    function parse_attribute(this, a) result(attr)
        class(h5_reader_t), intent(inout) :: this
        integer(int64), intent(in) :: a
        type(attribute_t) :: attr
        integer :: version, flags, name_size, type_size, space_size
        integer(int64) :: p, nelem
        type(message_t) :: msg

        version = int(this%u(a, 1))
        flags = int(this%u(a + 1, 1))
        name_size = int(this%u(a + 2, 2))
        type_size = int(this%u(a + 4, 2))
        space_size = int(this%u(a + 6, 2))
        p = a + 8
        if (version == 3) p = p + 1
        attr%name = text_of(this%bytes(p, int(max(name_size - 1, 0), int64)))
        if (version == 1) then
            p = p + pad8(name_size)
        else
            p = p + name_size
        end if
        if (btest(flags, 0)) then
            msg = this%shared_target(message_t(3, 2, p, int(type_size, int64)), 3)
            attr%type = this%parse_type(msg%address)
        else
            attr%type = this%parse_type(p)
        end if
        if (version == 1) then
            p = p + pad8(type_size)
        else
            p = p + type_size
        end if
        attr%dims = this%parse_space(p)
        if (version == 1) then
            p = p + pad8(space_size)
        else
            p = p + space_size
        end if
        nelem = product(attr%dims)
        if (size(attr%dims) > 0) then
            if (attr%dims(1) < 0) nelem = 0
        end if
        attr%data = this%bytes(p, nelem * attr%type%size)
    end function parse_attribute

    function attributes(this, address) result(attrs)
        class(h5_reader_t), intent(inout) :: this
        integer(int64), intent(in) :: address
        type(attribute_t), allocatable :: attrs(:)
        type(message_t), allocatable :: found(:)
        integer :: i

        found = this%attribute_messages(this%parse_object(address))
        allocate (attrs(size(found)))
        do i = 1, size(found)
            attrs(i) = this%parse_attribute(found(i)%address)
        end do
    end function attributes

    !> The attributes in the header and those in a heap.
    function attribute_messages(this, obj) result(all)
        class(h5_reader_t), intent(inout) :: this
        type(object_t), intent(in) :: obj
        type(message_t), allocatable :: all(:)
        type(message_t), allocatable :: found(:), dense(:)
        integer(int64), allocatable :: records(:)
        integer :: i, record_size, nrec, flags
        integer(int64) :: heap, btree, oa, ol

        all = this%object_messages(obj, 12)
        found = this%object_messages(obj, 21)
        if (size(found) == 0) return
        flags = int(this%u(found(1)%address + 1, 1))
        heap = this%u(found(1)%address + 2 + merge(2, 0, btest(flags, 0)), this%offset_size)
        btree = this%u(found(1)%address + 2 + merge(2, 0, btest(flags, 0)) + this%offset_size, &
            this%offset_size)
        if (heap == UNDEFINED .or. btree == UNDEFINED) return
        call this%bt2_records(btree, records, record_size, nrec)
        allocate (dense(nrec))
        do i = 1, nrec
            ! type-8 records start with the heap ID of the attribute message
            call this%fheap_object(heap, records(i), oa, ol)
            if (this%bad) return
            dense(i) = message_t(12, 0, oa, ol)
        end do
        all = [all, dense]
    end function attribute_messages

    subroutine append_message(list, kind, flags, bytes)
        type(h5_message_t), allocatable, intent(inout) :: list(:)
        integer, intent(in) :: kind, flags
        integer(int8), intent(in) :: bytes(:)
        type(h5_message_t), allocatable :: grown(:)

        allocate (grown(size(list) + 1))
        grown(:size(list)) = list
        grown(size(grown))%kind = kind
        grown(size(grown))%flags = flags
        grown(size(grown))%bytes = bytes
        call move_alloc(grown, list)
    end subroutine append_message

    ! ------------------------------------------------------------------ public queries

    logical function reader_exists(this, path)
        class(h5_reader_t), intent(inout) :: this
        character(len=*), intent(in) :: path

        reader_exists = this%resolve(path) /= UNDEFINED
        this%bad = .false.
    end function reader_exists

    logical function reader_is_group(this, path)
        class(h5_reader_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        integer(int64) :: address
        type(object_t) :: obj
        type(message_t), allocatable :: found(:)

        reader_is_group = .false.
        address = this%resolve(path)
        if (address == UNDEFINED) return
        obj = this%parse_object(address)
        found = this%object_messages(obj, 1)
        reader_is_group = size(found) == 0
        found = this%object_messages(obj, 3)
        if (size(found) > 0) reader_is_group = .false.
        this%bad = .false.
    end function reader_is_group

    subroutine reader_children(this, path, names, status)
        class(h5_reader_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        type(string_t), allocatable, intent(out) :: names(:)
        type(fortio_status_t), intent(inout) :: status
        integer(int64) :: address
        integer, allocatable :: order(:)
        integer :: group, i

        address = this%resolve(path)
        if (address == UNDEFINED) then
            allocate (names(0))
            if (this%finish(status)) call status%set(FORTIO_ENOTFOUND, path // " not found")
            return
        end if
        group = this%links(address)
        if (.not. this%finish(status)) then
            allocate (names(0))
            return
        end if
        allocate (names(this%groups(group)%count))
        order = creation_order(this%groups(group))
        do i = 1, size(names)
            names(i) = link_name(this%groups(group), order(i))
        end do
    end subroutine reader_children

    !> The links in the order of their creation, or as stored if it is not tracked.
    function creation_order(group) result(order)
        type(group_cache_t), intent(in) :: group
        integer, allocatable :: order(:), merged(:)
        integer :: width, low, middle, high, i, j, k

        order = [(i, i=1, group%count)]
        if (any(group%created(:group%count) < 0)) return
        allocate (merged(group%count))
        width = 1
        do while (width < group%count)
            do low = 1, group%count, 2 * width
                middle = min(low + width, group%count + 1)
                high = min(low + 2 * width, group%count + 1)
                i = low
                j = middle
                do k = low, high - 1
                    if (i < middle .and. (j >= high .or. earlier())) then
                        merged(k) = order(i)
                        i = i + 1
                    else
                        merged(k) = order(j)
                        j = j + 1
                    end if
                end do
            end do
            order = merged
            width = 2 * width
        end do

    contains

        pure logical function earlier()
            earlier = .true.
            if (j < high) earlier = group%created(order(i)) <= group%created(order(j))
        end function earlier

    end function creation_order

    !> Dataset dimensions in file order; empty for a scalar.
    subroutine reader_shape(this, path, dims, status)
        class(h5_reader_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        integer(int64), allocatable, intent(out) :: dims(:)
        type(fortio_status_t), intent(inout) :: status

        allocate (dims(0))
        if (locate(this, path, status)) dims = this%data%dims
    end subroutine reader_shape

    subroutine reader_datatype(this, path, t, status)
        class(h5_reader_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        type(h5_type_t), intent(out) :: t
        type(fortio_status_t), intent(inout) :: status

        if (locate(this, path, status)) t = this%data%type
    end subroutine reader_datatype

    !> Select the object `path`. `dims` stays unallocated for a group.
    subroutine reader_inspect(this, path, t, dims, status)
        class(h5_reader_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        type(h5_type_t), intent(out) :: t
        integer(int64), allocatable, intent(out) :: dims(:)
        type(fortio_status_t), intent(inout) :: status
        integer(int64) :: address

        address = this%resolve(path)
        if (address == UNDEFINED) then
            if (this%finish(status)) call status%set(FORTIO_ENOTFOUND, path // " not found")
            return
        end if
        call this%select(address)
        if (.not. this%finish(status)) return
        if (.not. this%selected_dataset) return
        t = this%data%type
        dims = this%data%dims
    end subroutine reader_inspect

    !> Select the dataset `path`.
    logical function locate(this, path, status)
        class(h5_reader_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        type(fortio_status_t), intent(inout) :: status
        integer(int64) :: address

        locate = .false.
        address = this%resolve(path)
        if (address == UNDEFINED) then
            if (this%finish(status)) call status%set(FORTIO_ENOTFOUND, path // " not found")
            return
        end if
        call this%select(address)
        locate = this%finish(status)
        if (locate .and. .not. this%selected_dataset) then
            call status%set(FORTIO_ETYPE, path // " is not a dataset")
            locate = .false.
        end if
    end function locate

    !> Element bytes in file order, with the datatype and dimensions.
    subroutine reader_read_raw(this, path, raw, t, dims, status)
        class(h5_reader_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        integer(int8), allocatable, intent(out) :: raw(:)
        type(h5_type_t), intent(out) :: t
        integer(int64), allocatable, intent(out) :: dims(:)
        type(fortio_status_t), intent(inout) :: status

        if (.not. locate(this, path, status)) then
            allocate (raw(0), dims(0))
            return
        end if
        t = this%data%type
        dims = this%data%dims
        allocate (raw(dataset_bytes(this%data)))
        call this%read_bytes(0 * dims, dims, raw, status)
    end subroutine reader_read_raw

    !> The header of the object `path`, for `fortio_h5write`.
    subroutine reader_header(this, path, header, status)
        class(h5_reader_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        type(h5_header_t), intent(out) :: header
        type(fortio_status_t), intent(inout) :: status
        type(object_t) :: obj
        type(message_t), allocatable :: found(:)
        type(attribute_t) :: attribute
        integer, allocatable :: order(:)
        integer :: i, group

        allocate (header%messages(0), header%attributes(0))
        allocate (header%names(0), header%targets(0), header%other_links(0))
        header%address = this%resolve(path)
        if (header%address == UNDEFINED) then
            if (this%finish(status)) call status%set(FORTIO_ENOTFOUND, path // " not found")
            return
        end if
        obj = this%parse_object(header%address)
        header%room = obj%room
        if (this%u(this%base + header%address, 1) == 1) &
            header%references = this%u(this%base + header%address + 4, 4)
        found = this%attribute_messages(obj)
        allocate (header%attribute_names(size(found)))
        do i = 1, size(found)
            attribute = this%parse_attribute(found(i)%address)
            header%attribute_names(i) = attribute%name
            call append_message(header%attributes, 12, found(i)%flags, &
                this%bytes(found(i)%address, found(i)%size))
        end do
        do i = 1, obj%count
            select case (obj%messages(i)%kind)
            case (2, 6, 17)
                header%is_group = .true.
            case (10, 12, 21)
                continue
            case default
                if (obj%messages(i)%kind == 22) &
                    header%references = this%u(obj%messages(i)%address + 1, 4)
                call append_message(header%messages, obj%messages(i)%kind, obj%messages(i)%flags, &
                    this%bytes(obj%messages(i)%address, obj%messages(i)%size))
            end select
        end do
        if (header%is_group) then
            group = this%links(header%address)
            if (group > 0) then
                order = creation_order(this%groups(group))
                deallocate (header%names)
                allocate (header%names(size(order)))
                do i = 1, size(order)
                    header%names(i) = link_name(this%groups(group), order(i))
                end do
                header%targets = this%groups(group)%targets(order)
                header%other_links = this%groups(group)%others
            end if
        else
            call this%select(header%address)
            if (this%selected_dataset .and. this%data%layout_class == 1) then
                header%data_address = this%data%address
                header%data_bytes = dataset_bytes(this%data)
            end if
        end if
        if (.not. this%finish(status)) return
    end subroutine reader_header

    !> The datatype message of the dataset `path`.
    subroutine reader_raw_type(this, path, bytes, status)
        class(h5_reader_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        integer(int8), allocatable, intent(out) :: bytes(:)
        type(fortio_status_t), intent(inout) :: status
        type(message_t), allocatable :: found(:)
        type(message_t) :: message

        allocate (bytes(0))
        if (.not. locate(this, path, status)) return
        found = this%object_messages(this%parse_object(this%selected), 3)
        if (size(found) > 0) then
            message = this%shared_target(found(1), 3)
            bytes = this%bytes(message%address, message%size)
        end if
        if (.not. this%finish(status)) return
    end subroutine reader_raw_type

    !> The superblock, its address, the address that all others count from, the length
    !> of the file and whether addresses take eight bytes.
    subroutine reader_superblock_bytes(this, bytes, address, base, length, wide)
        class(h5_reader_t), intent(inout) :: this
        integer(int8), allocatable, intent(out) :: bytes(:)
        integer(int64), intent(out) :: address, base, length
        logical, intent(out) :: wide
        integer(int64) :: n

        n = 48
        if (this%u(this%superblock + 8, 1) == 0) n = 96
        if (this%u(this%superblock + 8, 1) == 1) n = 100
        bytes = this%bytes(this%superblock, n)
        address = this%superblock
        base = this%base
        length = this%length
        wide = this%offset_size == 8 .and. this%length_size == 8
    end subroutine reader_superblock_bytes

    !> Element bytes of a box of the selected dataset.
    subroutine reader_read_bytes(this, start, count, raw, status)
        class(h5_reader_t), intent(inout) :: this
        integer(int64), intent(in) :: start(:), count(:)
        integer(int8), intent(out), contiguous :: raw(:)
        type(fortio_status_t), intent(inout) :: status

        call this%read_box(start, count, raw)
        if (this%finish(status)) continue
    end subroutine reader_read_bytes

    !> Numbers of a box of the selected dataset, elements start + 1 to start + count of
    !> every dimension in file order.
    subroutine reader_read_real64_box(this, start, count, values, status)
        class(h5_reader_t), intent(inout) :: this
        integer(int64), intent(in) :: start(:), count(:)
        real(real64), intent(out), contiguous, target :: values(:)
        type(fortio_status_t), intent(inout) :: status
        integer(int8), allocatable :: raw(:)
        integer(int8), pointer, contiguous :: bytes(:)
        integer(int64) :: n

        call status%clear()
        n = size(values, kind=int64)
        if (n == 0) return
        associate (t => this%data%type)
            if (t%class == H5_FLOAT .and. t%size == 8 .and. native_order(t%little_endian)) then
                call c_f_pointer(c_loc(values), bytes, [8 * n])
                call this%read_bytes(start, count, bytes, status)
                return
            end if
            allocate (raw(n * t%size))
        end associate
        call this%read_bytes(start, count, raw, status)
        if (status%ok()) call convert_real64(raw, this%data%type, values, status)
    end subroutine reader_read_real64_box

    subroutine reader_read_int32_box(this, start, count, values, status)
        class(h5_reader_t), intent(inout) :: this
        integer(int64), intent(in) :: start(:), count(:)
        integer(int32), intent(out), contiguous, target :: values(:)
        type(fortio_status_t), intent(inout) :: status
        integer(int8), allocatable :: raw(:)
        integer(int8), pointer, contiguous :: bytes(:)
        integer(int64), allocatable :: wide(:)
        integer(int64) :: n

        call status%clear()
        n = size(values, kind=int64)
        if (n == 0) return
        associate (t => this%data%type)
            if ((t%class == H5_INTEGER .or. t%class == H5_ENUM) .and. t%size == 4 .and. &
                t%signed .and. t%full_width .and. native_order(t%little_endian)) then
                call c_f_pointer(c_loc(values), bytes, [4 * n])
                call this%read_bytes(start, count, bytes, status)
                return
            end if
            allocate (raw(n * t%size))
        end associate
        call this%read_bytes(start, count, raw, status)
        if (.not. status%ok()) return
        call decode_int64(raw, this%data%type, wide, status)
        if (.not. status%ok()) return
        if (any(wide > huge(1_int32) .or. wide < -huge(1_int32) - 1)) then
            call status%set(FORTIO_ERANGE, "a value does not fit 32-bit integers")
            return
        end if
        values = int(wide, int32)
    end subroutine reader_read_int32_box

    subroutine reader_read_real64(this, path, values, status)
        class(h5_reader_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        real(real64), allocatable, intent(out) :: values(:)
        type(fortio_status_t), intent(inout) :: status

        if (.not. locate(this, path, status)) return
        allocate (values(max(product(this%data%dims), 0_int64)))
        call this%read_real64_box(0 * this%data%dims, this%data%dims, values, status)
    end subroutine reader_read_real64

    subroutine reader_read_int64(this, path, values, status)
        class(h5_reader_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        integer(int64), allocatable, intent(out) :: values(:)
        type(fortio_status_t), intent(inout) :: status
        integer(int8), allocatable :: raw(:)
        type(h5_type_t) :: t
        integer(int64), allocatable :: dims(:)

        call this%read_raw(path, raw, t, dims, status)
        if (.not. status%ok()) return
        call decode_int64(raw, t, values, status)
    end subroutine reader_read_int64

    subroutine reader_read_int32(this, path, values, status)
        class(h5_reader_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        integer(int32), allocatable, intent(out) :: values(:)
        type(fortio_status_t), intent(inout) :: status

        if (.not. locate(this, path, status)) return
        allocate (values(max(product(this%data%dims), 0_int64)))
        call this%read_int32_box(0 * this%data%dims, this%data%dims, values, status)
    end subroutine reader_read_int32

    subroutine reader_read_complex(this, path, values, status)
        class(h5_reader_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        complex(real64), allocatable, intent(out), target :: values(:)
        type(fortio_status_t), intent(inout) :: status
        integer(int8), allocatable :: raw(:), part(:, :)
        type(h5_type_t) :: t
        integer(int64), allocatable :: dims(:)
        real(real64), allocatable :: re(:), im(:)
        integer(int8), pointer, contiguous :: bytes(:)
        integer(int64) :: n, i

        if (.not. locate(this, path, status)) return
        if (.not. this%data%type%is_complex()) then
            call status%set(FORTIO_ETYPE, path // " is not complex")
            return
        end if
        n = max(product(this%data%dims), 0_int64)
        t = this%data%type
        if (n > 0 .and. t%size == 16 .and. all(t%member_offsets == [0, 8]) .and. &
            all(t%members%size == 8) .and. native_order(t%members(1)%little_endian) .and. &
            native_order(t%members(2)%little_endian)) then
            allocate (values(n))
            call c_f_pointer(c_loc(values), bytes, [16 * n])
            call this%read_bytes(0 * this%data%dims, this%data%dims, bytes, status)
            return
        end if
        call this%read_raw(path, raw, t, dims, status)
        if (.not. status%ok()) return
        allocate (part(t%members(1)%size, n))
        do i = 1, n
            part(:, i) = raw((i - 1) * t%size + t%member_offsets(1) + 1: &
                (i - 1) * t%size + t%member_offsets(1) + t%members(1)%size)
        end do
        call decode_real64(reshape(part, [size(part)]), t%members(1), re, status)
        do i = 1, n
            part(:, i) = raw((i - 1) * t%size + t%member_offsets(2) + 1: &
                (i - 1) * t%size + t%member_offsets(2) + t%members(2)%size)
        end do
        if (status%ok()) call decode_real64(reshape(part, [size(part)]), t%members(2), im, status)
        if (status%ok()) values = cmplx(re, im, real64)
    end subroutine reader_read_complex

    subroutine reader_read_strings(this, path, values, status)
        class(h5_reader_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        type(string_t), allocatable, intent(out) :: values(:)
        type(fortio_status_t), intent(inout) :: status
        integer(int8), allocatable :: raw(:)
        type(h5_type_t) :: t
        integer(int64), allocatable :: dims(:)

        call this%read_raw(path, raw, t, dims, status)
        if (.not. status%ok()) return
        call decode_strings(this, raw, t, values, status)
    end subroutine reader_read_strings

    ! attributes ------------------------------------------------------------------

    logical function attribute_of(this, path, name, attr, status)
        class(h5_reader_t), intent(inout) :: this
        character(len=*), intent(in) :: path, name
        type(attribute_t), intent(out) :: attr
        type(fortio_status_t), intent(inout) :: status
        type(attribute_t), allocatable :: attrs(:)
        integer(int64) :: address
        integer :: i

        attribute_of = .false.
        address = this%resolve(path)
        if (address == UNDEFINED) then
            if (this%finish(status)) call status%set(FORTIO_ENOTFOUND, path // " not found")
            return
        end if
        attrs = this%attributes(address)
        if (.not. this%finish(status)) return
        do i = 1, size(attrs)
            if (attrs(i)%name == name) then
                attr = attrs(i)
                attribute_of = .true.
                return
            end if
        end do
        call status%set(FORTIO_ENOTFOUND, "attribute " // name // " of " // path // " not found")
    end function attribute_of

    subroutine reader_attribute_names(this, path, names, status)
        class(h5_reader_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        type(string_t), allocatable, intent(out) :: names(:)
        type(fortio_status_t), intent(inout) :: status
        type(attribute_t), allocatable :: attrs(:)
        integer(int64) :: address
        integer :: i

        allocate (names(0))
        address = this%resolve(path)
        if (address == UNDEFINED) then
            if (this%finish(status)) call status%set(FORTIO_ENOTFOUND, path // " not found")
            return
        end if
        attrs = this%attributes(address)
        if (.not. this%finish(status)) return
        deallocate (names)
        allocate (names(size(attrs)))
        do i = 1, size(attrs)
            names(i) = attrs(i)%name
        end do
    end subroutine reader_attribute_names

    logical function reader_has_attribute(this, path, name)
        class(h5_reader_t), intent(inout) :: this
        character(len=*), intent(in) :: path, name
        type(attribute_t) :: attr
        type(fortio_status_t) :: status

        reader_has_attribute = attribute_of(this, path, name, attr, status)
    end function reader_has_attribute

    subroutine reader_attribute_shape(this, path, name, dims, status)
        class(h5_reader_t), intent(inout) :: this
        character(len=*), intent(in) :: path, name
        integer(int64), allocatable, intent(out) :: dims(:)
        type(fortio_status_t), intent(inout) :: status
        type(attribute_t) :: attr

        allocate (dims(0))
        if (attribute_of(this, path, name, attr, status)) dims = attr%dims
    end subroutine reader_attribute_shape

    subroutine reader_attribute_type(this, path, name, t, status)
        class(h5_reader_t), intent(inout) :: this
        character(len=*), intent(in) :: path, name
        type(h5_type_t), intent(out) :: t
        type(fortio_status_t), intent(inout) :: status
        type(attribute_t) :: attr

        if (attribute_of(this, path, name, attr, status)) t = attr%type
    end subroutine reader_attribute_type

    subroutine reader_attribute_raw(this, path, name, raw, t, dims, status)
        class(h5_reader_t), intent(inout) :: this
        character(len=*), intent(in) :: path, name
        integer(int8), allocatable, intent(out) :: raw(:)
        type(h5_type_t), intent(out) :: t
        integer(int64), allocatable, intent(out) :: dims(:)
        type(fortio_status_t), intent(inout) :: status
        type(attribute_t) :: attr

        allocate (raw(0), dims(0))
        if (.not. attribute_of(this, path, name, attr, status)) return
        raw = attr%data
        t = attr%type
        dims = attr%dims
    end subroutine reader_attribute_raw

    subroutine reader_attribute_real64(this, path, name, values, status)
        class(h5_reader_t), intent(inout) :: this
        character(len=*), intent(in) :: path, name
        real(real64), allocatable, intent(out) :: values(:)
        type(fortio_status_t), intent(inout) :: status
        type(attribute_t) :: attr

        allocate (values(0))
        if (.not. attribute_of(this, path, name, attr, status)) return
        call decode_real64(attr%data, attr%type, values, status)
    end subroutine reader_attribute_real64

    subroutine reader_attribute_int64(this, path, name, values, status)
        class(h5_reader_t), intent(inout) :: this
        character(len=*), intent(in) :: path, name
        integer(int64), allocatable, intent(out) :: values(:)
        type(fortio_status_t), intent(inout) :: status
        type(attribute_t) :: attr

        allocate (values(0))
        if (.not. attribute_of(this, path, name, attr, status)) return
        call decode_int64(attr%data, attr%type, values, status)
    end subroutine reader_attribute_int64

    subroutine reader_attribute_strings(this, path, name, values, status)
        class(h5_reader_t), intent(inout) :: this
        character(len=*), intent(in) :: path, name
        type(string_t), allocatable, intent(out) :: values(:)
        type(fortio_status_t), intent(inout) :: status
        type(attribute_t) :: attr

        allocate (values(0))
        if (.not. attribute_of(this, path, name, attr, status)) return
        call decode_strings(this, attr%data, attr%type, values, status)
    end subroutine reader_attribute_strings

    !> A text attribute as one string (the first element of a string array).
    subroutine reader_attribute_string(this, path, name, value, status)
        class(h5_reader_t), intent(inout) :: this
        character(len=*), intent(in) :: path, name
        type(string_t), intent(out) :: value
        type(fortio_status_t), intent(inout) :: status
        type(string_t), allocatable :: values(:)

        call this%attribute_strings(path, name, values, status)
        if (.not. status%ok()) return
        if (size(values) == 0) then
            value = ""
        else
            value = values(1)
        end if
    end subroutine reader_attribute_string

    ! ------------------------------------------------------------------ decoding

    pure integer(int64) function le(b)
        integer(int8), intent(in) :: b(:)
        integer :: i

        le = 0
        do i = size(b), 1, -1
            le = ior(shiftl(le, 8), int(iand(int(b(i), int32), 255), int64))
        end do
    end function le

    pure function text_of(b) result(text)
        integer(int8), intent(in) :: b(:)
        character(len=size(b)) :: text
        integer :: i

        do i = 1, size(b)
            text(i:i) = achar(iand(int(b(i), int32), 255))
        end do
    end function text_of

    subroutine decode_real64(raw, t, values, status)
        integer(int8), intent(in), contiguous :: raw(:)
        class(h5_element_type_t), intent(in) :: t
        real(real64), allocatable, intent(out) :: values(:)
        type(fortio_status_t), intent(inout) :: status

        allocate (values(size(raw, kind=int64) / max(t%size, 1)))
        call convert_real64(raw, t, values, status)
    end subroutine decode_real64

    subroutine convert_real64(raw, t, values, status)
        integer(int8), intent(in), target, contiguous :: raw(:)
        class(h5_element_type_t), intent(in) :: t
        real(real64), intent(out) :: values(:)
        type(fortio_status_t), intent(inout) :: status
        integer(int64), allocatable :: whole(:)
        integer(int8), allocatable, target :: swapped(:)
        real(real64), pointer :: r8(:)
        real(real32), pointer :: r4(:)
        type(c_ptr) :: address
        integer(int64) :: n

        call status%clear()
        n = size(values, kind=int64)
        if (n == 0) return
        select case (t%class)
        case (H5_FLOAT)
            if (t%size /= 8 .and. t%size /= 4) then
                call status%set(FORTIO_ENOTSUP, "floating-point size is not supported")
                return
            end if
            address = c_loc(raw)
            if (.not. native_order(t%little_endian)) then
                allocate (swapped(size(raw, kind=int64)))
                call exchange(raw, t%size, swapped)
                address = c_loc(swapped)
            end if
            if (t%size == 8) then
                call c_f_pointer(address, r8, [n])
                values = r8
            else
                call c_f_pointer(address, r4, [n])
                values = real(r4, real64)
            end if
        case (H5_INTEGER, H5_ENUM)
            call decode_int64(raw, t, whole, status)
            if (.not. status%ok()) return
            values = real(whole, real64)
            ! From 2**63 on: half the number, its last bit kept for the rounding.
            if (t%size == 8 .and. .not. t%signed) where (whole < 0) &
                values = 2 * real(ior(shiftr(whole, 1), iand(whole, 1_int64)), real64)
        case default
            call status%set(FORTIO_ETYPE, "data are not numeric")
        end select
    end subroutine convert_real64

    !> Integers of any width. Unsigned ones of 8 bytes keep their bits.
    subroutine decode_int64(raw, t, values, status)
        integer(int8), intent(in), target, contiguous :: raw(:)
        class(h5_element_type_t), intent(in) :: t
        integer(int64), allocatable, intent(out) :: values(:)
        type(fortio_status_t), intent(inout) :: status
        integer(int8), allocatable, target :: swapped(:)
        integer(int64), pointer :: i8(:)
        integer(int32), pointer :: i4(:)
        integer(int16), pointer :: i2(:)
        type(c_ptr) :: address
        integer(int64) :: n, i, sign_bit

        call status%clear()
        allocate (values(0))
        if (t%class /= H5_INTEGER .and. t%class /= H5_ENUM) then
            call status%set(FORTIO_ETYPE, "data are not integers")
            return
        end if
        if (t%size < 1 .or. t%size > 8) then
            call status%set(FORTIO_ETYPE, "integer width is not supported")
            return
        end if
        if (.not. t%full_width) then
            call status%set(FORTIO_ENOTSUP, "integers with padding bits are not supported")
            return
        end if
        n = size(raw, kind=int64) / t%size
        if (n == 0) return
        deallocate (values)
        allocate (values(n))
        address = c_loc(raw)
        if (.not. native_order(t%little_endian)) then
            allocate (swapped(size(raw, kind=int64)))
            call exchange(raw, t%size, swapped)
            address = c_loc(swapped)
        end if
        select case (t%size)
        case (8)
            call c_f_pointer(address, i8, [n])
            values = i8
            return
        case (4)
            call c_f_pointer(address, i4, [n])
            values = i4
        case (2)
            call c_f_pointer(address, i2, [n])
            values = i2
        case (1)
            values = raw
        case default
            do i = 1, n
                if (t%little_endian) then
                    values(i) = le(raw((i - 1) * t%size + 1:i * t%size))
                else
                    values(i) = le(raw(i * t%size:(i - 1) * t%size + 1:-1))
                end if
            end do
            sign_bit = shiftl(1_int64, 8 * t%size - 1)
            values = ieor(values, sign_bit) - sign_bit
        end select
        if (.not. t%signed) values = iand(values, shiftl(1_int64, 8 * t%size) - 1)
    end subroutine decode_int64

    !> Fixed-length and variable-length strings; trailing padding removed.
    subroutine decode_strings(this, raw, t, values, status)
        class(h5_reader_t), intent(inout) :: this
        integer(int8), intent(in) :: raw(:)
        type(h5_type_t), intent(in) :: t
        type(string_t), allocatable, intent(out) :: values(:)
        type(fortio_status_t), intent(inout) :: status
        integer(int64) :: n, i, collection, index, nchars
        integer :: s, last
        character(len=:), allocatable :: text
        integer(int8), allocatable :: obj(:)

        call status%clear()
        s = t%size
        if (t%class == H5_STRING) then
            n = size(raw) / s
            allocate (values(n))
            do i = 0, n - 1
                text = text_of(raw(i * s + 1:(i + 1) * s))
                values(i + 1) = unpad(text, t%padding)
            end do
        else if (t%class == H5_VLEN .and. t%vlen_string) then
            n = size(raw) / s
            allocate (values(n))
            do i = 0, n - 1
                nchars = le(raw(i * s + 1:i * s + 4))
                collection = le(raw(i * s + 5:i * s + 4 + this%offset_size))
                index = le(raw(i * s + 5 + this%offset_size:i * s + 8 + this%offset_size))
                if (nchars == 0 .or. collection == 0) then
                    values(i + 1) = ""
                    cycle
                end if
                obj = this%gheap_object(collection, index)
                if (this%bad) exit
                last = int(min(nchars, int(size(obj), int64)))
                values(i + 1) = unpad(text_of(obj(1:last)), t%padding)
            end do
            if (this%finish(status)) continue
        else
            call status%set(FORTIO_ETYPE, "data are not strings")
            allocate (values(0))
        end if
    end subroutine decode_strings

    function unpad(text, padding) result(out)
        character(len=*), intent(in) :: text
        integer, intent(in) :: padding
        type(string_t) :: out
        integer :: nul

        nul = index(text, achar(0))
        if (padding == 2) then
            out = text(1:len_trim(text))
        else if (nul > 0) then
            out = text(1:nul - 1)
        else
            out = text
        end if
    end function unpad

end module fortio_h5read
