!> Classic NetCDF and NetCDF-4 files written variable by variable.
!>
!> Values go to the file as they are put. The header of a classic file is written when
!> the file is closed, its length and with it the place of every variable are fixed with
!> the first values. Variables move if definitions change the length later. The objects of
!> a NetCDF-4 file are laid out by `fortio_h5write` when the file is closed.
module fortio_netcdf_writer
    use, intrinsic :: iso_fortran_env, only: int8, int32, int64, real64
    use fortio_byte_order, only: native_order
    use fortio_bytes, only: byte_buffer_t
    use fortio_h5write, only: h5_writer_t, AS_INT8, AS_INT32, AS_REAL64, AS_CHARACTER
    use fortio_netcdf_classic, only: NC_BYTE, NC_CHAR, NC_INT, NC_DOUBLE
    use fortio_status, only: fortio_status_t, FORTIO_ESTATE, FORTIO_ETYPE, FORTIO_ESHAPE, &
        FORTIO_ENOTFOUND, FORTIO_ENOTSUP
    use fortio_storage, only: array_store_t, default_chunks, UNPLACED
    use fortio_string, only: string_t, assignment(=)
    implicit none
    private

    integer(int64), parameter :: NC_DIMENSION = 10, NC_VARIABLE = 11, NC_ATTRIBUTE = 12
    !> Largest numbers of the 32-bit fields in a classic header.
    integer(int64), parameter :: MAX_SIGNED = 2147483647_int64, MAX_UNSIGNED = 4294967295_int64

    type :: writer_attribute_t
        character(len=:), allocatable :: name
        integer :: type_code = 0
        character(len=:), allocatable :: value_text
        integer(int32), allocatable :: values_i32(:)
        real(real64), allocatable :: values_r64(:)
    end type writer_attribute_t

    type, public :: writer_dimension_t
        character(len=:), allocatable :: name
        integer(int64) :: length = 0_int64
        logical :: unlimited = .false.
    end type writer_dimension_t

    type, public :: writer_variable_t
        character(len=:), allocatable :: name
        !> Numbers of the dimensions from 0 on, the slowest first.
        integer, allocatable :: dimension_ids(:)
        integer :: type_code = 0
        type(writer_attribute_t), allocatable :: attributes(:)
        type(array_store_t) :: store
        !> Chunks asked for, unallocated for the default.
        integer(int64), allocatable :: chunk(:)
        !> The storage of a NetCDF-4 variable and the fill value are fixed.
        logical :: settled = .false.
    end type writer_variable_t

    !> A NetCDF-4 group by its path below the root, "a/b" for group b in a.
    type, public :: writer_group_t
        character(len=:), allocatable :: path
    end type writer_group_t

    type, public :: netcdf_writer_t
        type(writer_dimension_t), allocatable :: dimensions(:)
        type(writer_variable_t), allocatable :: variables(:)
        type(writer_group_t), allocatable :: groups(:)
        !> Used elements of the lists.
        integer :: ndimensions = 0, nvariables = 0, ngroups = 0
        type(writer_attribute_t), allocatable :: global_attributes(:)
        logical :: netcdf4 = .false.
        logical :: defining = .true.
        logical :: opened = .false.
        !> The places of the variables of a classic file fit the header.
        logical, private :: placed = .false.
        !> Also holds the space of a classic file.
        type(h5_writer_t), private :: hdf5
    contains
        procedure :: create => writer_create
        procedure :: define_group => writer_define_group
        procedure :: define_dimension => writer_define_dimension
        procedure :: define_variable => writer_define_variable
        procedure :: end_definition => writer_end_definition
        procedure :: begin_definition => writer_begin_definition
        procedure :: set_deflate => writer_set_deflate
        procedure :: set_chunks => writer_set_chunks
        procedure :: put_attribute_text => writer_put_attribute_text
        procedure :: put_attribute_i32 => writer_put_attribute_i32
        procedure :: put_attribute_r64 => writer_put_attribute_r64
        procedure :: shape => writer_shape
        procedure :: put => writer_put
        procedure :: close => writer_close
    end type netcdf_writer_t

contains

    subroutine writer_create(this, path, netcdf4, status)
        class(netcdf_writer_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        logical, intent(in) :: netcdf4
        type(fortio_status_t), intent(inout) :: status

        if (netcdf4) then
            call this%hdf5%create(path, status)
        else
            call this%hdf5%file%create(path, status)
        end if
        if (.not. status%ok()) return
        this%netcdf4 = netcdf4
        if (allocated(this%dimensions)) &
            deallocate (this%dimensions, this%variables, this%groups, this%global_attributes)
        allocate (this%dimensions(8), this%variables(8), this%groups(0), this%global_attributes(0))
        this%ndimensions = 0
        this%nvariables = 0
        this%ngroups = 0
        this%placed = .false.
        this%defining = .true.
        this%opened = .true.
    end subroutine writer_create

    !> Record group `path`. Dimensions, variables and attributes of a group are
    !> named by their path, such as "a/b/x" for x in group b of group a.
    subroutine writer_define_group(this, path, status)
        class(netcdf_writer_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        type(fortio_status_t), intent(inout) :: status
        type(writer_group_t), allocatable :: grown(:)
        integer :: i

        call status%clear()
        if (.not. this%opened .or. .not. this%defining) then
            call status%set(FORTIO_ESTATE, "group definition requires define mode")
            return
        end if
        do i = 1, this%ngroups
            if (this%groups(i)%path == path) return
        end do
        if (this%ngroups == size(this%groups)) then
            allocate (grown(2 * this%ngroups + 4))
            grown(:this%ngroups) = this%groups
            call move_alloc(grown, this%groups)
        end if
        this%ngroups = this%ngroups + 1
        this%groups(this%ngroups)%path = path
    end subroutine writer_define_group

    subroutine writer_define_dimension(this, name, length, unlimited, id, status)
        class(netcdf_writer_t), intent(inout) :: this
        character(len=*), intent(in) :: name
        integer(int64), intent(in) :: length
        logical, intent(in) :: unlimited
        integer, intent(out) :: id
        type(fortio_status_t), intent(inout) :: status
        type(writer_dimension_t), allocatable :: grown(:)

        call status%clear()
        id = -1
        if (.not. this%opened .or. .not. this%defining) then
            call status%set(FORTIO_ESTATE, "dimension definition requires define mode")
            return
        end if
        if (this%ndimensions == size(this%dimensions)) then
            allocate (grown(2 * this%ndimensions))
            grown(:this%ndimensions) = this%dimensions
            call move_alloc(grown, this%dimensions)
        end if
        id = this%ndimensions
        this%ndimensions = this%ndimensions + 1
        this%dimensions(id + 1)%name = trim(name)
        this%dimensions(id + 1)%length = length
        this%dimensions(id + 1)%unlimited = unlimited
    end subroutine writer_define_dimension

    !> `dimension_ids` count from 0, the fastest dimension first.
    subroutine writer_define_variable(this, name, type_code, dimension_ids, id, status)
        class(netcdf_writer_t), intent(inout) :: this
        character(len=*), intent(in) :: name
        integer, intent(in) :: type_code
        integer, intent(in) :: dimension_ids(:)
        integer, intent(out) :: id
        type(fortio_status_t), intent(inout) :: status
        type(writer_variable_t), allocatable :: grown(:)
        integer :: i, rank, width

        call status%clear()
        id = -1
        if (.not. this%opened .or. .not. this%defining) then
            call status%set(FORTIO_ESTATE, "variable definition requires define mode")
            return
        end if
        if (any(dimension_ids < 0 .or. dimension_ids >= this%ndimensions)) then
            call status%set(FORTIO_ENOTFOUND, "invalid dimension ID")
            return
        end if
        select case (type_code)
        case (NC_BYTE, NC_CHAR)
            width = 1
        case (NC_INT)
            width = 4
        case (NC_DOUBLE)
            width = 8
        case default
            call status%set(FORTIO_ETYPE, "writer type is not implemented")
            return
        end select
        if (this%nvariables == size(this%variables)) then
            allocate (grown(2 * this%nvariables))
            grown(:this%nvariables) = this%variables
            call move_alloc(grown, this%variables)
        end if
        id = this%nvariables
        this%nvariables = this%nvariables + 1
        rank = size(dimension_ids)
        associate (variable => this%variables(id + 1))
            variable%name = trim(name)
            variable%type_code = type_code
            allocate (variable%attributes(0), variable%dimension_ids(rank))
            allocate (variable%store%dims(rank))
            do i = 1, rank
                variable%dimension_ids(i) = dimension_ids(rank - i + 1)
                variable%store%dims(i) = this%dimensions(variable%dimension_ids(i) + 1)%length
            end do
            variable%store%width = width
            variable%store%swap = .not. this%netcdf4 .and. native_order(little_endian=.true.)
            allocate (variable%store%fill(width), source=0_int8)
        end associate
        this%placed = .false.
    end subroutine writer_define_variable

    subroutine writer_end_definition(this, status)
        class(netcdf_writer_t), intent(inout) :: this
        type(fortio_status_t), intent(inout) :: status

        call status%clear()
        if (this%opened) then
            this%defining = .false.
        else
            call status%set(FORTIO_ESTATE, "file is not open")
        end if
    end subroutine writer_end_definition

    subroutine writer_begin_definition(this)
        class(netcdf_writer_t), intent(inout) :: this

        this%defining = .true.
    end subroutine writer_begin_definition

    subroutine writer_set_deflate(this, id, shuffle, deflate, level, status)
        class(netcdf_writer_t), intent(inout) :: this
        integer, intent(in) :: id, level
        logical, intent(in) :: shuffle, deflate
        type(fortio_status_t), intent(inout) :: status

        if (.not. storage_is_open(this, id, status)) return
        this%variables(id + 1)%store%shuffle = shuffle .and. this%variables(id + 1)%store%width > 1
        this%variables(id + 1)%store%deflate = merge(level, -1, deflate)
    end subroutine writer_set_deflate

    !> Chunk lengths, the slowest dimension first. Without them the variable is contiguous
    !> or, if it is compressed, in chunks of the default lengths.
    subroutine writer_set_chunks(this, id, status, chunk)
        class(netcdf_writer_t), intent(inout) :: this
        integer, intent(in) :: id
        type(fortio_status_t), intent(inout) :: status
        integer(int64), intent(in), optional :: chunk(:)

        if (.not. storage_is_open(this, id, status)) return
        associate (variable => this%variables(id + 1))
            if (.not. present(chunk)) then
                if (allocated(variable%chunk)) deallocate (variable%chunk)
            else if (size(chunk) /= size(variable%store%dims)) then
                call status%set(FORTIO_ESHAPE, "one chunk length per dimension is needed")
            else if (any(chunk < 1 .or. chunk > max(variable%store%dims, 1_int64))) then
                call status%set(FORTIO_ESHAPE, "a chunk is empty or longer than its dimension")
            else if (product(real(chunk, real64)) * variable%store%width > &
                real(MAX_UNSIGNED, real64)) then
                call status%set(FORTIO_ESHAPE, "a chunk is larger than 4 GiB")
            else
                variable%chunk = chunk
            end if
        end associate
    end subroutine writer_set_chunks

    logical function storage_is_open(this, id, status) result(is_open)
        class(netcdf_writer_t), intent(in) :: this
        integer, intent(in) :: id
        type(fortio_status_t), intent(inout) :: status

        is_open = valid_variable(this, id, status)
        if (.not. is_open) return
        is_open = .not. this%variables(id + 1)%settled
        if (.not. is_open) call status%set(FORTIO_ENOTSUP, &
            "the storage of a variable cannot change after its first values")
    end function storage_is_open

    logical function valid_variable(this, id, status) result(valid)
        class(netcdf_writer_t), intent(in) :: this
        integer, intent(in) :: id
        type(fortio_status_t), intent(inout) :: status

        call status%clear()
        valid = this%opened
        if (.not. valid) then
            call status%set(FORTIO_ESTATE, "file is not open")
            return
        end if
        valid = id >= 0 .and. id < this%nvariables
        if (.not. valid) call status%set(FORTIO_ENOTFOUND, "invalid variable ID")
    end function valid_variable

    subroutine writer_put_attribute_text(this, id, name, value, status)
        class(netcdf_writer_t), intent(inout) :: this
        integer, intent(in) :: id
        character(len=*), intent(in) :: name, value
        type(fortio_status_t), intent(inout) :: status
        type(writer_attribute_t) :: attribute

        if (.not. prepare_attribute(this, id, status)) return
        attribute%name = trim(name)
        this%placed = .false.
        attribute%type_code = NC_CHAR
        attribute%value_text = value
        if (id == -1) then
            call store_attribute(this%global_attributes, attribute)
        else
            call store_attribute(this%variables(id + 1)%attributes, attribute)
        end if
    end subroutine writer_put_attribute_text

    subroutine writer_put_attribute_i32(this, id, name, values, status)
        class(netcdf_writer_t), intent(inout) :: this
        integer, intent(in) :: id
        character(len=*), intent(in) :: name
        integer(int32), intent(in) :: values(:)
        type(fortio_status_t), intent(inout) :: status
        type(writer_attribute_t) :: attribute

        if (.not. prepare_attribute(this, id, status)) return
        attribute%name = trim(name)
        this%placed = .false.
        attribute%type_code = NC_INT
        attribute%values_i32 = values
        if (id == -1) then
            call store_attribute(this%global_attributes, attribute)
        else
            call store_attribute(this%variables(id + 1)%attributes, attribute)
        end if
    end subroutine writer_put_attribute_i32

    subroutine writer_put_attribute_r64(this, id, name, values, status)
        class(netcdf_writer_t), intent(inout) :: this
        integer, intent(in) :: id
        character(len=*), intent(in) :: name
        real(real64), intent(in) :: values(:)
        type(fortio_status_t), intent(inout) :: status
        type(writer_attribute_t) :: attribute

        if (.not. prepare_attribute(this, id, status)) return
        attribute%name = trim(name)
        this%placed = .false.
        attribute%type_code = NC_DOUBLE
        attribute%values_r64 = values
        if (id == -1) then
            call store_attribute(this%global_attributes, attribute)
        else
            call store_attribute(this%variables(id + 1)%attributes, attribute)
        end if
    end subroutine writer_put_attribute_r64

    logical function prepare_attribute(this, id, status)
        class(netcdf_writer_t), intent(in) :: this
        integer, intent(in) :: id
        type(fortio_status_t), intent(inout) :: status

        call status%clear()
        prepare_attribute = this%opened
        if (prepare_attribute) prepare_attribute = this%defining
        if (.not. prepare_attribute) then
            call status%set(FORTIO_ESTATE, "attribute write requires define mode")
            return
        end if
        prepare_attribute = id == -1
        if (.not. prepare_attribute) then
            prepare_attribute = id >= 0
            if (prepare_attribute) prepare_attribute = id < this%nvariables
        end if
        if (.not. prepare_attribute) call status%set(FORTIO_ENOTFOUND, "invalid variable ID")
    end function prepare_attribute

    subroutine store_attribute(attributes, attribute)
        type(writer_attribute_t), allocatable, intent(inout) :: attributes(:)
        type(writer_attribute_t), intent(in) :: attribute
        type(writer_attribute_t), allocatable :: temporary(:)
        integer :: i, count

        do i = 1, size(attributes)
            if (attributes(i)%name == attribute%name) then
                attributes(i) = attribute
                return
            end if
        end do
        count = size(attributes)
        allocate(temporary(count + 1))
        if (count > 0) temporary(:count) = attributes
        temporary(count + 1) = attribute
        call move_alloc(temporary, attributes)
    end subroutine store_attribute

    ! ------------------------------------------------------------------ values

    !> Dimension lengths of a variable, the slowest first.
    function writer_shape(this, id) result(lengths)
        class(netcdf_writer_t), intent(in) :: this
        integer, intent(in) :: id
        integer(int64), allocatable :: lengths(:)

        lengths = this%variables(id + 1)%store%dims
    end function writer_shape

    !> Writes the elements from `start` (from 0 on), `count` in every dimension, the
    !> slowest first. `values` are numbers of this machine of the type of the variable.
    subroutine writer_put(this, id, type_code, start, count, values, status)
        class(netcdf_writer_t), intent(inout) :: this
        integer, intent(in) :: id, type_code
        integer(int64), intent(in) :: start(:), count(:)
        integer(int8), intent(in), contiguous :: values(:)
        type(fortio_status_t), intent(inout) :: status

        if (.not. valid_variable(this, id, status)) return
        if (this%variables(id + 1)%type_code /= type_code) then
            call status%set(FORTIO_ETYPE, "variable type does not match value")
            return
        end if
        call settle(this, this%variables(id + 1))
        if (.not. this%netcdf4 .and. .not. this%placed) call place_variables(this, status)
        if (status%ok()) call this%variables(id + 1)%store%put(this%hdf5%file, start, count, &
            values, status)
    end subroutine writer_put

    !> Fixes the fill value, which elements without a value get, and the storage.
    subroutine settle(this, variable)
        class(netcdf_writer_t), intent(in) :: this
        type(writer_variable_t), intent(inout) :: variable
        integer :: i

        if (variable%settled) return
        variable%settled = .true.
        select case (variable%type_code)
        case (NC_BYTE)
            variable%store%fill = -127_int8
        case (NC_INT)
            variable%store%fill = transfer(-2147483647_int32, variable%store%fill)
        case (NC_DOUBLE)
            variable%store%fill = transfer(9.9692099683868690e+36_real64, variable%store%fill)
        end select
        do i = 1, size(variable%attributes)
            associate (attribute => variable%attributes(i))
                if (attribute%name /= "_FillValue") cycle
                select case (attribute%type_code)
                case (NC_CHAR)
                    if (variable%type_code == NC_CHAR .and. len(attribute%value_text) > 0) &
                        variable%store%fill = int(iachar(attribute%value_text(1:1)), int8)
                case (NC_INT)
                    if (size(attribute%values_i32) /= 1) cycle
                    if (variable%type_code == NC_INT) variable%store%fill = &
                        transfer(attribute%values_i32(1), variable%store%fill)
                    if (variable%type_code == NC_BYTE) variable%store%fill = &
                        int(max(-128, min(127, attribute%values_i32(1))), int8)
                case (NC_DOUBLE)
                    if (size(attribute%values_r64) == 1 .and. variable%type_code == NC_DOUBLE) &
                        variable%store%fill = transfer(attribute%values_r64(1), variable%store%fill)
                end select
            end associate
        end do
        if (.not. this%netcdf4 .or. size(variable%store%dims) == 0) then
            variable%store%deflate = -1
            variable%store%shuffle = .false.
        else if (allocated(variable%chunk)) then
            variable%store%chunk = variable%chunk
        else if (variable%store%deflate >= 0 .or. variable%store%shuffle) then
            variable%store%chunk = default_chunks(variable%store%dims, variable%store%width)
        end if
    end subroutine settle

    ! ------------------------------------------------------------------ classic files

    !> Gives every variable its place after the header. Values that are in the file
    !> already are read before their place changes.
    subroutine place_variables(this, status)
        class(netcdf_writer_t), intent(inout) :: this
        type(fortio_status_t), intent(inout) :: status
        type(byte_buffer_t) :: header
        integer(int64) :: offsets(this%nvariables), offset
        integer :: i

        call status%clear()
        offsets = 0
        call encode_header(this, offsets, .false., header)
        call arrange(header%length)
        if (this%nvariables > 0) then
            if (maxval(offsets) > MAX_SIGNED) then
                call encode_header(this, offsets, .true., header)
                call arrange(header%length)
            end if
        end if
        do i = 1, this%nvariables
            associate (store => this%variables(i)%store)
                if (i < this%nvariables .and. padded(store%bytes()) > MAX_UNSIGNED - 3) then
                    call status%set(FORTIO_ENOTSUP, "only the last variable of a classic " // &
                        "NetCDF file can be larger than 4 GiB")
                    return
                end if
                if (store%address /= UNPLACED .and. store%address /= offsets(i)) &
                    call store%load(this%hdf5%file, status)
                if (.not. status%ok()) return
            end associate
        end do
        do i = 1, this%nvariables
            this%variables(i)%store%address = offsets(i)
        end do
        this%placed = .true.

    contains

        subroutine arrange(first)
            integer(int64), intent(in) :: first

            offset = first
            do i = 1, this%nvariables
                offsets(i) = offset
                offset = offset + padded(this%variables(i)%store%bytes())
            end do
        end subroutine arrange

    end subroutine place_variables

    subroutine close_classic(this, status)
        class(netcdf_writer_t), intent(inout) :: this
        type(fortio_status_t), intent(inout) :: status
        type(byte_buffer_t) :: header
        integer(int64) :: offsets(this%nvariables), last, padding
        integer :: i

        call status%clear()
        if (.not. this%placed) call place_variables(this, status)
        if (.not. status%ok()) return
        do i = 1, this%nvariables
            associate (store => this%variables(i)%store)
                offsets(i) = store%address
                call settle(this, this%variables(i))
                call store%finish(this%hdf5%file, status)
                if (.not. status%ok()) return
                last = store%address + store%bytes()
                padding = padded(store%bytes()) - store%bytes()
                if (padding > 0) call this%hdf5%file%write(last, spread(0_int8, 1, int(padding)), &
                    status)
                if (.not. status%ok()) return
            end associate
        end do
        padding = 0
        if (this%nvariables > 0) padding = maxval(offsets)
        call encode_header(this, offsets, padding > MAX_SIGNED, header)
        call this%hdf5%file%write(0_int64, header%bytes(:header%length), status)
    end subroutine close_classic

    !> The header with 64-bit offsets (CDF-2) if they are `wide`.
    subroutine encode_header(this, offsets, wide, header)
        class(netcdf_writer_t), intent(in) :: this
        integer(int64), intent(in) :: offsets(:)
        logical, intent(in) :: wide
        type(byte_buffer_t), intent(inout) :: header
        integer :: i, j

        header%length = 0
        call header%add_text("CDF")
        call header%add([merge(2_int8, 1_int8, wide)])
        call header%add_big(0_int64, 4)
        call add_count(header, NC_DIMENSION, this%ndimensions)
        do i = 1, this%ndimensions
            call add_name(header, this%dimensions(i)%name)
            call header%add_big(merge(0_int64, this%dimensions(i)%length, &
                this%dimensions(i)%unlimited), 4)
        end do
        call add_attributes(header, this%global_attributes)
        call add_count(header, NC_VARIABLE, this%nvariables)
        do i = 1, this%nvariables
            associate (variable => this%variables(i))
                call add_name(header, variable%name)
                call header%add_big(size(variable%dimension_ids, kind=int64), 4)
                do j = 1, size(variable%dimension_ids)
                    call header%add_big(int(variable%dimension_ids(j), int64), 4)
                end do
                call add_attributes(header, variable%attributes)
                call header%add_big(int(variable%type_code, int64), 4)
                call header%add_big(min(padded(variable%store%bytes()), MAX_UNSIGNED), 4)
                call header%add_big(offsets(i), merge(8, 4, wide))
            end associate
        end do
    end subroutine encode_header

    subroutine add_attributes(header, attributes)
        type(byte_buffer_t), intent(inout) :: header
        type(writer_attribute_t), intent(in) :: attributes(:)
        integer :: i, j

        call add_count(header, NC_ATTRIBUTE, size(attributes))
        do i = 1, size(attributes)
            call add_name(header, attributes(i)%name)
            call header%add_big(int(attributes(i)%type_code, int64), 4)
            select case (attributes(i)%type_code)
            case (NC_CHAR)
                ! laid out like a name: length, characters, padding
                call add_name(header, attributes(i)%value_text)
            case (NC_INT)
                call header%add_big(size(attributes(i)%values_i32, kind=int64), 4)
                do j = 1, size(attributes(i)%values_i32)
                    call header%add_big(int(attributes(i)%values_i32(j), int64), 4)
                end do
            case (NC_DOUBLE)
                call header%add_big(size(attributes(i)%values_r64, kind=int64), 4)
                do j = 1, size(attributes(i)%values_r64)
                    call header%add_big(transfer(attributes(i)%values_r64(j), 0_int64), 8)
                end do
            end select
        end do
    end subroutine add_attributes

    !> Tag and length of a list, two zeros for an empty one.
    subroutine add_count(header, tag, n)
        type(byte_buffer_t), intent(inout) :: header
        integer(int64), intent(in) :: tag
        integer, intent(in) :: n

        call header%add_big(merge(tag, 0_int64, n > 0), 4)
        call header%add_big(int(n, int64), 4)
    end subroutine add_count

    subroutine add_name(header, name)
        type(byte_buffer_t), intent(inout) :: header
        character(len=*), intent(in) :: name
        integer(int64) :: n

        n = len(name, kind=int64)
        call header%add_big(n, 4)
        call header%add_text(name)
        call header%add_zeros(padded(n) - n)
    end subroutine add_name

    pure integer(int64) function padded(bytes)
        integer(int64), intent(in) :: bytes

        padded = 4 * ((bytes + 3) / 4)
    end function padded

    ! ------------------------------------------------------------------ close

    subroutine writer_close(this, status)
        class(netcdf_writer_t), intent(inout) :: this
        type(fortio_status_t), intent(inout) :: status
        type(fortio_status_t) :: closing

        call status%clear()
        if (.not. this%opened) return
        if (this%netcdf4) then
            call describe_netcdf4(this, status)
            call this%hdf5%close(closing)
        else
            call close_classic(this, status)
            call this%hdf5%file%close(closing)
        end if
        if (status%ok()) status = closing
        this%opened = .false.
    end subroutine writer_close

    !> The HDF5 objects of a NetCDF-4 file.
    subroutine describe_netcdf4(this, status)
        class(netcdf_writer_t), intent(inout) :: this
        type(fortio_status_t), intent(inout) :: status
        integer :: coordinate_of(this%ndimensions), i, j, rank, element
        type(string_t), allocatable :: scales(:)

        call status%clear()
        do i = 1, this%ngroups
            call this%hdf5%create_group(this%groups(i)%path, status)
            if (.not. status%ok()) return
        end do
        ! The variable, if any, that holds the values of each dimension.
        coordinate_of = 0
        do j = 1, this%nvariables
            if (size(this%variables(j)%dimension_ids) /= 1) cycle
            i = this%variables(j)%dimension_ids(1) + 1
            if (this%variables(j)%name == this%dimensions(i)%name) coordinate_of(i) = j
        end do
        do i = 1, this%ndimensions
            if (coordinate_of(i) /= 0) cycle
            call this%hdf5%dimension(this%dimensions(i)%name, this%dimensions(i)%length, status, &
                dimid=i - 1)
            if (.not. status%ok()) return
        end do
        do i = 1, this%nvariables
            associate (variable => this%variables(i))
                call settle(this, variable)
                element = AS_REAL64
                if (variable%type_code == NC_BYTE) element = AS_INT8
                if (variable%type_code == NC_CHAR) element = AS_CHARACTER
                if (variable%type_code == NC_INT) element = AS_INT32
                call this%hdf5%adopt(variable%name, element, variable%store, status)
                if (.not. status%ok()) return
                do j = 1, size(variable%attributes)
                    call describe_attribute(this%hdf5, variable%name, variable%attributes(j)%name, &
                        variable%attributes(j), status)
                    if (.not. status%ok()) return
                end do
                rank = size(variable%dimension_ids)
                if (rank == 0) cycle
                call this%hdf5%attribute(variable%name, "_Netcdf4Coordinates", &
                    int(variable%dimension_ids, int32), status, dims=[int(rank, int64)])
                if (.not. status%ok()) return
            end associate
        end do
        do i = 1, this%ndimensions
            if (coordinate_of(i) == 0) cycle
            call this%hdf5%coordinate(this%dimensions(i)%name, status, dimid=i - 1)
            if (.not. status%ok()) return
        end do
        do i = 1, this%nvariables
            rank = size(this%variables(i)%dimension_ids)
            if (rank == 0) cycle
            if (coordinate_of(this%variables(i)%dimension_ids(1) + 1) == i) cycle
            allocate (scales(rank))
            do j = 1, rank
                scales(j) = this%dimensions(this%variables(i)%dimension_ids(j) + 1)%name
            end do
            call this%hdf5%attach_scales(this%variables(i)%name, scales, status)
            deallocate (scales)
            if (.not. status%ok()) return
        end do
        do i = 1, size(this%global_attributes)
            ! The attribute "title" of group a/b is named "a/b/title".
            associate (name => this%global_attributes(i)%name)
                j = index(name, "/", back=.true.)
                call describe_attribute(this%hdf5, "/" // name(:max(0, j - 1)), name(j + 1:), &
                    this%global_attributes(i), status)
            end associate
            if (.not. status%ok()) return
        end do
    end subroutine describe_netcdf4

    subroutine describe_attribute(hdf5, path, name, attribute, status)
        type(h5_writer_t), intent(inout) :: hdf5
        character(len=*), intent(in) :: path, name
        type(writer_attribute_t), intent(in) :: attribute
        type(fortio_status_t), intent(inout) :: status

        select case (attribute%type_code)
        case (NC_CHAR)
            call hdf5%ascii_attribute(path, name, attribute%value_text, status)
        case (NC_INT)
            call hdf5%attribute(path, name, attribute%values_i32, status, &
                dims=[size(attribute%values_i32, kind=int64)])
        case (NC_DOUBLE)
            call hdf5%attribute(path, name, attribute%values_r64, status)
        end select
    end subroutine describe_attribute

end module fortio_netcdf_writer
