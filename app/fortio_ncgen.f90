!> CDL to NetCDF-4, the part of `ncgen -4` that text-based example inputs use:
!> nested groups, fixed dimensions, double, int and char variables, text and
!> numeric attributes of variables and groups, and a data section with
!> number lists and strings. Usage: fortio_ncgen [-4] -o OUTPUT.nc INPUT.cdl
program fortio_ncgen
    use, intrinsic :: iso_fortran_env, only: int32, real64, error_unit
    use netcdf
    implicit none

    integer, parameter :: KIND_WORD = 1, KIND_NUMBER = 2, KIND_STRING = 3, KIND_PUNCT = 4

    type :: token_t
        integer :: kind = 0
        character(len=:), allocatable :: text
        integer :: line = 0
    end type token_t

    type :: dimension_t
        character(len=:), allocatable :: name, group
        integer :: id = 0, length = 0
    end type dimension_t

    type :: variable_t
        character(len=:), allocatable :: name, group
        integer :: id = 0, ncid = 0, type_code = 0
        integer, allocatable :: lengths(:)
    end type variable_t

    type :: pending_t
        integer :: variable = 0
        type(token_t), allocatable :: values(:)
    end type pending_t

    interface append
        procedure append_token, append_dimension, append_variable, append_pending
    end interface append

    type(token_t), allocatable :: tokens(:)
    type(dimension_t), allocatable :: dimensions(:)
    type(variable_t), allocatable :: variables(:)
    type(pending_t), allocatable :: pending(:)
    character(len=:), allocatable :: input, output
    integer :: position, root, k

    call read_arguments(input, output)
    call tokenize(read_text(input), tokens)
    allocate(dimensions(0), variables(0), pending(0))
    position = 1
    call expect_word("netcdf")
    position = position + 1
    call expect("{")
    call check(nf90_create(output, ior(NF90_CLOBBER, NF90_NETCDF4), root), "create "//output)
    call parse_group(root, "")
    call expect("}")
    call check(nf90_enddef(root), "enddef")
    do k = 1, size(pending)
        call write_data(pending(k))
    end do
    call check(nf90_close(root), "close")

contains

    recursive subroutine parse_group(ncid, path)
        integer, intent(in) :: ncid
        character(len=*), intent(in) :: path
        integer :: child
        character(len=:), allocatable :: name

        do
            if (at("}")) return
            if (at_section("dimensions")) then
                position = position + 2
                do while (at_kind(KIND_WORD) .and. .not. at_section_any())
                    call parse_dimension(ncid, path)
                end do
            else if (at_section("variables")) then
                position = position + 2
                do while (.not. at_section_any() .and. .not. at("}"))
                    call parse_declaration(ncid, path)
                end do
            else if (at_section("data")) then
                position = position + 2
                do while (at_kind(KIND_WORD) .and. .not. at_section_any())
                    call parse_data(path)
                end do
            else if (at_section("group")) then
                position = position + 2
                name = word()
                call expect("{")
                call check(nf90_def_grp(ncid, name, child), "group "//name)
                call parse_group(child, join(path, name))
                call expect("}")
            else
                call fail("expected dimensions:, variables:, data:, group: or }")
            end if
        end do
    end subroutine parse_group

    subroutine parse_dimension(ncid, path)
        integer, intent(in) :: ncid
        character(len=*), intent(in) :: path
        type(dimension_t) :: dimension

        dimension%name = word()
        call expect("=")
        if (.not. at_kind(KIND_NUMBER)) call fail("dimension length must be a number")
        read (tokens(position)%text, *) dimension%length
        position = position + 1
        dimension%group = path
        call check(nf90_def_dim(ncid, dimension%name, dimension%length, dimension%id), &
            "dimension "//dimension%name)
        call append(dimensions, dimension)
        call separator()
    end subroutine parse_dimension

    !> A variable declaration or an attribute, `[variable]:name = values ;`.
    subroutine parse_declaration(ncid, path)
        integer, intent(in) :: ncid
        character(len=*), intent(in) :: path
        type(variable_t) :: variable
        character(len=:), allocatable :: type_name, owner, name
        integer, allocatable :: dimids(:)
        integer :: k, varid

        if (at(":")) then
            position = position + 1
            name = word()
            call parse_attribute(ncid, NF90_GLOBAL, name)
            return
        end if
        owner = word()
        if (at(":")) then
            position = position + 1
            name = word()
            varid = find_variable(path, owner)
            call parse_attribute(ncid, variables(varid)%id, name)
            return
        end if
        type_name = owner
        select case (type_name)
        case ("double")
            variable%type_code = NF90_DOUBLE
        case ("int")
            variable%type_code = NF90_INT
        case ("char")
            variable%type_code = NF90_CHAR
        case default
            call fail("type "//type_name//" is not supported")
        end select
        variable%name = word()
        variable%group = path
        variable%ncid = ncid
        allocate(variable%lengths(0), dimids(0))
        if (at("(")) then
            position = position + 1
            do
                k = find_dimension(path, word())
                variable%lengths = [variable%lengths, dimensions(k)%length]
                dimids = [dimids, dimensions(k)%id]
                if (at(")")) exit
                call expect(",")
            end do
            position = position + 1
        end if
        ! CDL lists dimensions slowest first, Fortran fastest first.
        call check(nf90_def_var(ncid, variable%name, variable%type_code, &
            dimids(size(dimids):1:-1), variable%id), "variable "//variable%name)
        call append(variables, variable)
        call separator()
    end subroutine parse_declaration

    subroutine parse_attribute(ncid, varid, name)
        integer, intent(in) :: ncid, varid
        character(len=*), intent(in) :: name
        type(token_t), allocatable :: values(:)
        real(real64), allocatable :: reals(:)
        integer(int32), allocatable :: integers(:)
        character(len=:), allocatable :: text
        integer :: k

        call expect("=")
        call value_list(values)
        if (values(1)%kind == KIND_STRING) then
            text = ""
            do k = 1, size(values)
                text = text//values(k)%text
            end do
            call check(nf90_put_att(ncid, varid, name, text), "attribute "//name)
        else if (all([(is_integer(values(k)%text), k = 1, size(values))])) then
            allocate(integers(size(values)))
            do k = 1, size(values)
                read (values(k)%text, *) integers(k)
            end do
            call check(nf90_put_att(ncid, varid, name, integers), "attribute "//name)
        else
            allocate(reals(size(values)))
            do k = 1, size(values)
                read (values(k)%text, *) reals(k)
            end do
            call check(nf90_put_att(ncid, varid, name, reals), "attribute "//name)
        end if
    end subroutine parse_attribute

    subroutine parse_data(path)
        character(len=*), intent(in) :: path
        type(pending_t) :: entry

        entry%variable = find_variable(path, word())
        call expect("=")
        call value_list(entry%values)
        call append(pending, entry)
    end subroutine parse_data

    !> Values up to and including the closing ";".
    subroutine value_list(values)
        type(token_t), allocatable, intent(out) :: values(:)

        allocate(values(0))
        do
            if (.not. (at_kind(KIND_NUMBER) .or. at_kind(KIND_STRING))) &
                call fail("expected a number or a string")
            call append(values, tokens(position))
            position = position + 1
            if (at(";")) exit
            call expect(",")
        end do
        position = position + 1
    end subroutine value_list

    subroutine write_data(entry)
        type(pending_t), intent(in) :: entry
        type(variable_t) :: v
        real(real64), allocatable :: reals(:)
        integer(int32), allocatable :: integers(:)
        character(len=:), allocatable :: text
        integer :: k, count, width

        v = variables(entry%variable)
        count = product(v%lengths)
        select case (v%type_code)
        case (NF90_DOUBLE, NF90_INT)
            if (size(entry%values) /= count) call fail_at(entry%values(1)%line, &
                "data for "//v%name//" has the wrong number of values")
            if (v%type_code == NF90_DOUBLE) then
                allocate(reals(count))
                do k = 1, count
                    read (entry%values(k)%text, *) reals(k)
                end do
                call check(nf90_put_var(v%ncid, v%id, reals), "data "//v%name)
            else
                allocate(integers(count))
                do k = 1, count
                    read (entry%values(k)%text, *) integers(k)
                end do
                call check(nf90_put_var(v%ncid, v%id, integers), "data "//v%name)
            end if
        case (NF90_CHAR)
            ! Each string fills the fastest dimension, padded with NUL as in ncgen.
            width = 1
            if (size(v%lengths) > 0) width = v%lengths(size(v%lengths))
            text = ""
            do k = 1, size(entry%values)
                text = text//pad(entry%values(k)%text, width)
            end do
            if (len(text) > count) call fail_at(entry%values(1)%line, &
                "data for "//v%name//" is too long")
            text = pad(text, count)
            call check(nf90_put_var(v%ncid, v%id, text), "data "//v%name)
        end select
    end subroutine write_data

    function pad(text, width) result(padded)
        character(len=*), intent(in) :: text
        integer, intent(in) :: width
        character(len=:), allocatable :: padded

        allocate(character(len=width) :: padded)
        padded = repeat(achar(0), width)
        padded(:min(width, len(text))) = text(:min(width, len(text)))
    end function pad

    !> The dimension `name` of group `path` or of the nearest group above it.
    integer function find_dimension(path, name) result(found)
        character(len=*), intent(in) :: path, name
        character(len=:), allocatable :: scope
        integer :: k

        scope = path
        do
            do k = size(dimensions), 1, -1
                if (dimensions(k)%group == scope .and. dimensions(k)%name == name) then
                    found = k
                    return
                end if
            end do
            if (len(scope) == 0) exit
            scope = scope(:max(0, scan(scope, "/", back=.true.) - 1))
        end do
        call fail("unknown dimension "//name)
    end function find_dimension

    integer function find_variable(path, name) result(found)
        character(len=*), intent(in) :: path, name
        integer :: k

        do k = 1, size(variables)
            if (variables(k)%group == path .and. variables(k)%name == name) then
                found = k
                return
            end if
        end do
        call fail("unknown variable "//name)
    end function find_variable

    ! ------------------------------------------------------------ tokens

    subroutine tokenize(text, tokens)
        character(len=*), intent(in) :: text
        type(token_t), allocatable, intent(out) :: tokens(:)
        type(token_t) :: token
        integer :: i, j, line

        allocate(tokens(0))
        i = 1
        line = 1
        do while (i <= len(text))
            select case (text(i:i))
            case (achar(10))
                line = line + 1
                i = i + 1
            case (" ", achar(9), achar(13))
                i = i + 1
            case ("/")
                if (i < len(text) .and. text(min(i + 1, len(text)):min(i + 1, len(text))) == "/") then
                    do while (i <= len(text) .and. text(i:i) /= achar(10))
                        i = i + 1
                    end do
                else
                    call fail_at(line, "unexpected /")
                end if
            case ('"')
                j = i + 1
                token%text = ""
                do while (j <= len(text) .and. text(j:j) /= '"')
                    if (text(j:j) == "\" .and. j < len(text)) j = j + 1
                    token%text = token%text//text(j:j)
                    j = j + 1
                end do
                if (j > len(text)) call fail_at(line, "unterminated string")
                token%kind = KIND_STRING
                token%line = line
                call append(tokens, token)
                i = j + 1
            case ("{", "}", "(", ")", ",", ";", "=", ":")
                token%kind = KIND_PUNCT
                token%text = text(i:i)
                token%line = line
                call append(tokens, token)
                i = i + 1
            case default
                j = i
                do while (j <= len(text))
                    if (index(" "//achar(9)//achar(10)//achar(13)//'{}(),;=:"', text(j:j)) > 0) exit
                    j = j + 1
                end do
                token%text = text(i:j - 1)
                token%line = line
                token%kind = KIND_WORD
                if (scan(token%text(1:1), "0123456789+-.") > 0) token%kind = KIND_NUMBER
                call append(tokens, token)
                i = j
            end select
        end do
    end subroutine tokenize

    logical function at(punct)
        character(len=*), intent(in) :: punct

        at = .false.
        if (position > size(tokens)) return
        at = tokens(position)%kind == KIND_PUNCT .and. tokens(position)%text == punct
    end function at

    logical function at_kind(kind)
        integer, intent(in) :: kind

        at_kind = .false.
        if (position <= size(tokens)) at_kind = tokens(position)%kind == kind
    end function at_kind

    logical function at_section(name)
        character(len=*), intent(in) :: name

        at_section = .false.
        if (position + 1 > size(tokens)) return
        at_section = tokens(position)%kind == KIND_WORD .and. &
            tokens(position)%text == name .and. &
            tokens(position + 1)%kind == KIND_PUNCT .and. tokens(position + 1)%text == ":"
    end function at_section

    logical function at_section_any()
        at_section_any = at_section("dimensions") .or. at_section("variables") .or. &
            at_section("data") .or. at_section("group")
    end function at_section_any

    function word() result(text)
        character(len=:), allocatable :: text

        if (.not. at_kind(KIND_WORD)) call fail("expected a name")
        text = tokens(position)%text
        position = position + 1
    end function word

    subroutine expect(punct)
        character(len=*), intent(in) :: punct

        if (.not. at(punct)) call fail("expected "//punct)
        position = position + 1
    end subroutine expect

    subroutine expect_word(text)
        character(len=*), intent(in) :: text

        if (.not. at_kind(KIND_WORD)) call fail("expected "//text)
        if (tokens(position)%text /= text) call fail("expected "//text)
        position = position + 1
    end subroutine expect_word

    !> The ";" after a declaration, optional before a section keyword or "}".
    subroutine separator()
        if (at(";")) then
            position = position + 1
        else if (.not. (at("}") .or. at_section_any())) then
            call fail("expected ;")
        end if
    end subroutine separator

    pure logical function is_integer(text)
        character(len=*), intent(in) :: text

        is_integer = verify(text, "+-0123456789") == 0
    end function is_integer

    pure function join(path, name) result(joined)
        character(len=*), intent(in) :: path, name
        character(len=:), allocatable :: joined

        if (len(path) == 0) then
            joined = name
        else
            joined = path//"/"//name
        end if
    end function join

    ! ------------------------------------------------------------ files

    subroutine read_arguments(input, output)
        character(len=:), allocatable, intent(out) :: input, output
        character(len=4096) :: argument
        integer :: k

        input = ""
        output = ""
        k = 1
        do while (k <= command_argument_count())
            call get_command_argument(k, argument)
            select case (trim(argument))
            case ("-4")
            case ("-o")
                k = k + 1
                call get_command_argument(k, argument)
                output = trim(argument)
            case default
                input = trim(argument)
            end select
            k = k + 1
        end do
        if (len(input) == 0 .or. len(output) == 0) then
            write (error_unit, "(a)") "usage: fortio_ncgen [-4] -o OUTPUT.nc INPUT.cdl"
            error stop 2
        end if
    end subroutine read_arguments

    function read_text(path) result(text)
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: text
        integer :: unit, size, status

        open (newunit=unit, file=path, access="stream", form="unformatted", status="old", &
            action="read", iostat=status)
        if (status /= 0) then
            write (error_unit, "(a)") "fortio_ncgen: cannot read "//path
            error stop 1
        end if
        inquire (unit=unit, size=size)
        allocate(character(len=size) :: text)
        if (size > 0) read (unit) text
        close (unit)
    end function read_text

    subroutine check(status, what)
        integer, intent(in) :: status
        character(len=*), intent(in) :: what

        if (status == NF90_NOERR) return
        write (error_unit, "(a)") "fortio_ncgen: "//what//": "//trim(nf90_strerror(status))
        error stop 1
    end subroutine check

    subroutine fail(message)
        character(len=*), intent(in) :: message
        integer :: line

        line = 0
        if (position <= size(tokens)) then
            line = tokens(position)%line
        else if (size(tokens) > 0) then
            line = tokens(size(tokens))%line
        end if
        call fail_at(line, message)
    end subroutine fail

    subroutine fail_at(line, message)
        integer, intent(in) :: line
        character(len=*), intent(in) :: message

        write (error_unit, "(a,i0,a)") "fortio_ncgen: "//input//":", line, ": "//message
        error stop 1
    end subroutine fail_at

    ! nvfortran copies [list, item] shallowly when the type has allocatable
    ! components, so lists of such types grow through these routines.
    subroutine append_token(list, item)
        type(token_t), allocatable, intent(inout) :: list(:)
        type(token_t), intent(in) :: item
        type(token_t), allocatable :: grown(:)

        allocate (grown(size(list) + 1))
        grown(:size(list)) = list
        grown(size(grown)) = item
        call move_alloc(grown, list)
    end subroutine append_token

    subroutine append_dimension(list, item)
        type(dimension_t), allocatable, intent(inout) :: list(:)
        type(dimension_t), intent(in) :: item
        type(dimension_t), allocatable :: grown(:)

        allocate (grown(size(list) + 1))
        grown(:size(list)) = list
        grown(size(grown)) = item
        call move_alloc(grown, list)
    end subroutine append_dimension

    subroutine append_variable(list, item)
        type(variable_t), allocatable, intent(inout) :: list(:)
        type(variable_t), intent(in) :: item
        type(variable_t), allocatable :: grown(:)

        allocate (grown(size(list) + 1))
        grown(:size(list)) = list
        grown(size(grown)) = item
        call move_alloc(grown, list)
    end subroutine append_variable

    subroutine append_pending(list, item)
        type(pending_t), allocatable, intent(inout) :: list(:)
        type(pending_t), intent(in) :: item
        type(pending_t), allocatable :: grown(:)

        allocate (grown(size(list) + 1))
        grown(:size(list)) = list
        grown(size(grown)) = item
        call move_alloc(grown, list)
    end subroutine append_pending

end program fortio_ncgen
