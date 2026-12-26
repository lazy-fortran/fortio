!> Arrays in a file, written box by box in any order.
!>
!> A box that is one run of bytes in the file, or one of long runs, is written at once.
!> Boxes of short runs collect in memory. Elements that no box covers get the fill value.
!> Dimensions are in file order, the last one runs fastest.
module fortio_storage
    use, intrinsic :: iso_c_binding, only: c_f_pointer, c_loc, c_ptr
    use, intrinsic :: iso_fortran_env, only: int8, int64
    use fortio_box, only: copy_box
    use fortio_byte_order, only: exchange
    use fortio_bytes, only: byte_reader_t, byte_writer_t
    use fortio_chunks, only: chunk_list_t, read_chunks, FILTER_DEFLATE, FILTER_SHUFFLE, CHUNK_OK
    use fortio_shuffle, only: shuffle
    use fortio_status, only: fortio_status_t, FORTIO_EIO, FORTIO_ESHAPE
    use fortstd_parallel, only: parallel_do, parallel_threads
    use fortzip, only: deflate_work_t, zlib_bound, zlib_compress_into, ZIP_OK
    implicit none
    private

    integer(int64), parameter :: UNPLACED = -1_int64
    !> Shortest run of bytes that is worth a system call.
    integer(int64), parameter :: LONG_RUN = 65536_int64
    !> Bytes exchanged or filled at a time.
    integer(int64), parameter :: BLOCK = 1048576_int64
    !> Bytes that are worth a thread, with compression and with the shuffle filter alone.
    integer(int64), parameter :: WORTH_DEFLATING = 131072_int64, WORTH_SHUFFLING = 4194304_int64
    !> Encoded bytes that wait in memory for being written, beyond one chunk per thread.
    integer(int64), parameter :: WAITING = 67108864_int64

    type :: range_t
        integer(int64) :: address = 0, bytes = 0
    end type range_t

    !> A file whose space is handed out in ranges.
    type, public :: storage_t
        character(len=:), allocatable :: path
        type(byte_writer_t) :: out
        !> Position in the file that the addresses count from.
        integer(int64) :: base = 0
        !> Bytes in use, also the address of the next new range.
        integer(int64) :: end = 0
        type(range_t), allocatable, private :: free(:)
        integer, private :: nfree = 0
    contains
        procedure :: create => storage_create
        procedure :: reopen => storage_reopen
        procedure :: close => storage_close
        procedure :: take => storage_take
        procedure :: release => storage_release
        procedure :: append => storage_append
        procedure :: write => storage_write
        procedure :: read => storage_read
    end type storage_t

    type :: bytes_t
        integer(int8), allocatable :: bytes(:)
    end type bytes_t

    type, public :: array_store_t
        integer(int64), allocatable :: dims(:)
        integer :: width = 0
        !> The file has the other byte order.
        logical :: swap = .false.
        !> One element in the byte order of this machine.
        integer(int8), allocatable :: fill(:)
        !> First byte of an array without chunks.
        integer(int64) :: address = UNPLACED
        !> Elements from the first one on that are in the file.
        integer(int64) :: written = 0
        !> The whole array while it is in memory.
        integer(int8), allocatable, private :: image(:)
        !> Allocated for an array stored in chunks.
        integer(int64), allocatable :: chunk(:)
        !> Level from 0 to 9, or -1 for no compression.
        integer :: deflate = -1
        logical :: shuffle = .false.
        !> Address, -1 if not written, and stored bytes of every chunk.
        integer(int64), allocatable :: addresses(:), sizes(:)
        !> Chunks in memory and the number of elements put into each.
        type(bytes_t), allocatable, private :: images(:)
        integer(int64), allocatable, private :: filled(:)
    contains
        procedure :: bytes => store_bytes
        procedure :: put => store_put
        procedure :: finish => store_finish
        procedure :: load => store_load
        procedure :: release => store_release
        procedure :: grid => store_grid
    end type array_store_t

    !> Memory that one thread uses for one chunk after the other.
    type :: workspace_t
        type(bytes_t) :: whole, shuffled
        type(deflate_work_t) :: deflate
    end type workspace_t

    !> What the threads of `write_chunks` share.
    type :: job_t
        !> The block of values that is being written, for chunks that are not in memory.
        integer(int8), pointer, contiguous :: values(:) => null()
        integer(int64), pointer :: start(:) => null(), count(:) => null()
        integer(int64), pointer :: dims(:) => null(), chunk(:) => null()
        integer(int8), pointer, contiguous :: fill(:) => null()
        type(bytes_t), pointer :: images(:) => null(), encoded(:) => null()
        !> Chunks to encode, the length of each result and whether it failed.
        integer(int64), pointer :: chunks(:) => null(), lengths(:) => null()
        logical, pointer :: failed(:) => null()
        type(workspace_t), pointer :: spaces(:) => null()
        integer :: width = 0, deflate = -1
        logical :: shuffle = .false.
    end type job_t

    public :: default_chunks, UNPLACED

contains

    ! ------------------------------------------------------------------ file space

    subroutine storage_create(this, path, status)
        class(storage_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        type(fortio_status_t), intent(inout) :: status

        this%path = trim(path)
        this%base = 0
        this%end = 0
        this%nfree = 0
        call this%out%open(this%path, status)
    end subroutine storage_create

    !> Opens an existing file whose first `length` bytes are in use.
    subroutine storage_reopen(this, path, length, status)
        class(storage_t), intent(inout) :: this
        character(len=*), intent(in) :: path
        integer(int64), intent(in) :: length
        type(fortio_status_t), intent(inout) :: status

        this%path = trim(path)
        this%base = 0
        this%end = length
        this%nfree = 0
        call this%out%reopen(this%path, status)
    end subroutine storage_reopen

    subroutine storage_close(this, status)
        class(storage_t), intent(inout) :: this
        type(fortio_status_t), intent(inout) :: status

        call this%out%close(status)
    end subroutine storage_close

    !> Address of `bytes` unused bytes, from a released range if one is long enough.
    integer(int64) function storage_take(this, bytes) result(address)
        class(storage_t), intent(inout) :: this
        integer(int64), intent(in) :: bytes
        integer :: i

        do i = 1, this%nfree
            if (this%free(i)%bytes < bytes) cycle
            address = this%free(i)%address
            this%free(i)%address = address + bytes
            this%free(i)%bytes = this%free(i)%bytes - bytes
            if (this%free(i)%bytes == 0) then
                this%free(i) = this%free(this%nfree)
                this%nfree = this%nfree - 1
            end if
            return
        end do
        address = this%end
        this%end = this%end + bytes
    end function storage_take

    subroutine storage_release(this, address, bytes)
        class(storage_t), intent(inout) :: this
        integer(int64), intent(in) :: address, bytes
        type(range_t), allocatable :: grown(:)
        integer(int64) :: first, last
        integer :: i

        if (bytes <= 0) return
        first = address
        last = address + bytes
        i = 1
        do while (i <= this%nfree)
            if (this%free(i)%address == last .or. &
                this%free(i)%address + this%free(i)%bytes == first) then
                first = min(first, this%free(i)%address)
                last = max(last, this%free(i)%address + this%free(i)%bytes)
                this%free(i) = this%free(this%nfree)
                this%nfree = this%nfree - 1
            else
                i = i + 1
            end if
        end do
        if (last == this%end) then
            this%end = first
            return
        end if
        if (.not. allocated(this%free)) allocate (this%free(16))
        if (this%nfree == size(this%free)) then
            allocate (grown(2 * this%nfree))
            grown(:this%nfree) = this%free
            call move_alloc(grown, this%free)
        end if
        this%nfree = this%nfree + 1
        this%free(this%nfree)%address = first
        this%free(this%nfree)%bytes = last - first
    end subroutine storage_release

    !> Writes `bytes` after all others.
    subroutine storage_append(this, bytes, address, status)
        class(storage_t), intent(inout) :: this
        integer(int8), intent(in), contiguous :: bytes(:)
        integer(int64), intent(out) :: address
        type(fortio_status_t), intent(inout) :: status

        address = this%end
        this%end = this%end + size(bytes, kind=int64)
        call this%write(address, bytes, status)
    end subroutine storage_append

    subroutine storage_write(this, address, bytes, status)
        class(storage_t), intent(inout) :: this
        integer(int64), intent(in) :: address
        integer(int8), intent(in), contiguous :: bytes(:)
        type(fortio_status_t), intent(inout) :: status

        call this%out%seek(this%base + address + 1)
        call this%out%write_bytes(bytes, status)
    end subroutine storage_write

    subroutine storage_read(this, address, bytes, status)
        class(storage_t), intent(inout) :: this
        integer(int64), intent(in) :: address
        integer(int8), intent(out), contiguous :: bytes(:)
        type(fortio_status_t), intent(inout) :: status
        type(byte_reader_t) :: reader
        type(fortio_status_t) :: closing

        call this%out%flush(status)
        if (.not. status%ok()) return
        call reader%open(this%path, status)
        if (.not. status%ok()) return
        call reader%seek(this%base + address + 1)
        call reader%read_bytes(bytes, status)
        call reader%close(closing)
    end subroutine storage_read

    ! ------------------------------------------------------------------ arrays

    pure integer(int64) function store_bytes(this)
        class(array_store_t), intent(in) :: this

        store_bytes = product(this%dims) * this%width
    end function store_bytes

    !> Number of chunks along every dimension.
    pure function store_grid(this) result(grid)
        class(array_store_t), intent(in) :: this
        integer(int64) :: grid(size(this%dims))

        grid = (this%dims + this%chunk - 1) / this%chunk
    end function store_grid

    !> Writes `values`, the elements from `start` (from 0 on) to `start` + `count` - 1.
    subroutine store_put(this, file, start, count, values, status)
        class(array_store_t), intent(inout) :: this
        type(storage_t), intent(inout) :: file
        integer(int64), intent(in) :: start(:), count(:)
        integer(int8), intent(in), contiguous :: values(:)
        type(fortio_status_t), intent(inout) :: status

        call status%clear()
        if (size(start) /= size(this%dims) .or. size(count) /= size(this%dims)) then
            call status%set(FORTIO_ESHAPE, "start and count need one value per dimension")
        else if (any(start < 0) .or. any(count < 0) .or. any(count > this%dims - start)) then
            call status%set(FORTIO_ESHAPE, "the block reaches beyond the array")
        else if (size(values, kind=int64) /= product(count) * this%width) then
            call status%set(FORTIO_ESHAPE, "the block and the values differ in size")
        end if
        if (.not. status%ok() .or. size(values) == 0) return
        if (allocated(this%chunk)) then
            call put_chunks(this, file, start, count, values, status)
        else
            call put_runs(this, file, start, count, values, status)
        end if
    end subroutine store_put

    !> Writes what is still in memory and, if the array has a place, the fill values.
    subroutine store_finish(this, file, status)
        class(array_store_t), intent(inout) :: this
        type(storage_t), intent(inout) :: file
        type(fortio_status_t), intent(inout) :: status
        integer(int64), allocatable :: chunks(:), none(:)
        integer(int64) :: k, n

        call status%clear()
        if (allocated(this%chunk)) then
            if (.not. allocated(this%images)) return
            allocate (chunks(size(this%images, kind=int64)), none(size(this%dims)))
            none = 0
            n = 0
            do k = 1, size(this%images, kind=int64)
                if (.not. allocated(this%images(k)%bytes)) cycle
                n = n + 1
                chunks(n) = k
            end do
            call write_chunks(this, file, chunks(:n), none, none, [integer(int8) ::], status)
            return
        end if
        if (allocated(this%image)) then
            call write_elements(this, file, 0_int64, this%image, status)
            if (status%ok()) deallocate (this%image)
        else if (this%address /= UNPLACED) then
            call fill_to(this, file, product(this%dims), status)
        end if
    end subroutine store_finish

    !> Takes the whole array into memory, so that it can get another address.
    subroutine store_load(this, file, status)
        class(array_store_t), intent(inout) :: this
        type(storage_t), intent(inout) :: file
        type(fortio_status_t), intent(inout) :: status
        integer(int8), allocatable :: stored(:)
        integer(int64) :: i, bytes

        call status%clear()
        if (allocated(this%image)) return
        allocate (this%image(this%bytes()))
        bytes = this%written * this%width
        if (bytes > 0) then
            if (this%swap) then
                allocate (stored(bytes))
                call file%read(this%address, stored, status)
                call exchange(stored, this%width, this%image(:bytes))
            else
                call file%read(this%address, this%image(:bytes), status)
            end if
        end if
        do i = bytes, size(this%image, kind=int64) - 1, this%width
            this%image(i + 1:i + this%width) = this%fill
        end do
        this%written = 0
    end subroutine store_load

    !> Gives the space of the array back to the file.
    subroutine store_release(this, file)
        class(array_store_t), intent(inout) :: this
        type(storage_t), intent(inout) :: file
        integer(int64) :: k

        if (allocated(this%addresses)) then
            do k = 1, size(this%addresses, kind=int64)
                if (this%addresses(k) /= UNPLACED) &
                    call file%release(this%addresses(k), this%sizes(k))
            end do
            deallocate (this%addresses, this%sizes, this%images, this%filled)
        else if (this%address /= UNPLACED) then
            call file%release(this%address, this%bytes())
        end if
        this%address = UNPLACED
        this%written = 0
        if (allocated(this%image)) deallocate (this%image)
    end subroutine store_release

    ! ------------------------------------------------------------------ without chunks

    subroutine put_runs(this, file, start, count, values, status)
        class(array_store_t), intent(inout) :: this
        type(storage_t), intent(inout) :: file
        integer(int64), intent(in) :: start(:), count(:)
        integer(int8), intent(in), contiguous :: values(:)
        type(fortio_status_t), intent(inout) :: status
        integer(int64) :: at(size(start)), run, first, i
        integer :: outer, k

        if (this%address == UNPLACED) this%address = file%take(this%bytes())
        ! The last dimensions, as far as the box covers them, are one run.
        run = 1
        outer = size(start)
        do while (outer > 0)
            run = run * count(outer)
            outer = outer - 1
            if (count(outer + 1) /= this%dims(outer + 1)) exit
        end do
        if (allocated(this%image) .or. &
            (run * this%width < LONG_RUN .and. any(count(:outer) /= 1))) then
            call this%load(file, status)
            if (.not. status%ok()) return
            at = 0
            call copy_box(this%width, count, values, count, at, this%image, this%dims, start)
            return
        end if
        at = 0
        do i = 0, size(values, kind=int64) - 1, run * this%width
            first = 0
            do k = 1, size(start)
                first = first * this%dims(k) + start(k) + at(k)
            end do
            call fill_to(this, file, first, status)
            if (.not. status%ok()) return
            call write_elements(this, file, first, values(i + 1:i + run * this%width), status)
            if (.not. status%ok()) return
            do k = outer, 1, -1
                at(k) = at(k) + 1
                if (at(k) < count(k)) exit
                at(k) = 0
            end do
        end do
    end subroutine put_runs

    !> Writes the fill value up to element `last` where nothing has been written yet.
    subroutine fill_to(this, file, last, status)
        class(array_store_t), intent(inout) :: this
        type(storage_t), intent(inout) :: file
        integer(int64), intent(in) :: last
        type(fortio_status_t), intent(inout) :: status
        integer(int8), allocatable :: filling(:)
        integer(int64) :: i, n

        call status%clear()
        if (last <= this%written) return
        n = min(last - this%written, max(1_int64, BLOCK / this%width))
        allocate (filling(n * this%width))
        do i = 0, n - 1
            filling(i * this%width + 1:(i + 1) * this%width) = this%fill
        end do
        do while (this%written < last)
            n = min(n, last - this%written)
            call write_elements(this, file, this%written, filling(:n * this%width), status)
            if (.not. status%ok()) return
        end do
    end subroutine fill_to

    subroutine write_elements(this, file, first, values, status)
        class(array_store_t), intent(inout) :: this
        type(storage_t), intent(inout) :: file
        integer(int64), intent(in) :: first
        integer(int8), intent(in), contiguous :: values(:)
        type(fortio_status_t), intent(inout) :: status
        integer(int8), allocatable :: swapped(:)
        integer(int64) :: address, i, last, n

        n = size(values, kind=int64)
        address = this%address + first * this%width
        call status%clear()
        if (.not. this%swap) then
            call file%write(address, values, status)
        else
            allocate (swapped(min(n, BLOCK)))
            do i = 0, n - 1, BLOCK
                last = min(n, i + BLOCK)
                call exchange(values(i + 1:last), this%width, swapped(:last - i))
                call file%write(address + i, swapped(:last - i), status)
                if (.not. status%ok()) return
            end do
        end if
        if (status%ok()) this%written = max(this%written, first + n / this%width)
    end subroutine write_elements

    ! ------------------------------------------------------------------ chunks

    subroutine put_chunks(this, file, start, count, values, status)
        class(array_store_t), intent(inout) :: this
        type(storage_t), intent(inout) :: file
        integer(int64), intent(in) :: start(:), count(:)
        integer(int8), intent(in), contiguous :: values(:)
        type(fortio_status_t), intent(inout) :: status
        integer(int64), dimension(size(start)) :: grid, first, last, at, origin, from, extent
        integer(int64), allocatable :: complete(:)
        integer(int64) :: k, n
        integer :: d

        grid = this%grid()
        if (.not. allocated(this%addresses)) then
            n = product(grid)
            allocate (this%addresses(n), this%sizes(n), this%filled(n), this%images(n))
            this%addresses = UNPLACED
            this%sizes = 0
            this%filled = 0
        end if
        first = start / this%chunk
        last = (start + count - 1) / this%chunk
        allocate (complete(product(last - first + 1)))
        n = 0
        at = first
        do
            k = chunk_index(at, grid)
            origin = at * this%chunk
            from = max(start, origin)
            extent = min(start + count, origin + this%chunk) - from
            if (all(extent == min(this%chunk, this%dims - origin))) then
                if (allocated(this%images(k)%bytes)) deallocate (this%images(k)%bytes)
                n = n + 1
                complete(n) = k
            else
                call load_chunk(this, file, k, status)
                if (.not. status%ok()) return
                call copy_box(this%width, extent, values, count, from - start, &
                    this%images(k)%bytes, this%chunk, from - origin)
                this%filled(k) = this%filled(k) + product(extent)
                ! Boxes that overlap make this too early, and the chunk is read again.
                if (this%filled(k) >= product(min(this%chunk, this%dims - origin))) then
                    n = n + 1
                    complete(n) = k
                end if
            end if
            do d = size(at), 1, -1
                at(d) = at(d) + 1
                if (at(d) <= last(d)) exit
                at(d) = first(d)
            end do
            if (d == 0) exit
        end do
        call write_chunks(this, file, complete(:n), start, count, values, status)
    end subroutine put_chunks

    !> Number of the chunk at the position `at` of the grid, the last dimension fastest.
    pure integer(int64) function chunk_index(at, grid) result(k)
        integer(int64), intent(in) :: at(:), grid(:)
        integer :: d

        k = 0
        do d = 1, size(at)
            k = k * grid(d) + at(d)
        end do
        k = k + 1
    end function chunk_index

    !> Encodes chunks on several threads and writes them in their order. Those not in
    !> memory are covered by the box of `values` from `start` on.
    subroutine write_chunks(this, file, chunks, start, count, values, status)
        class(array_store_t), intent(inout), target :: this
        type(storage_t), intent(inout) :: file
        integer(int64), intent(in) :: chunks(:), start(:), count(:)
        integer(int8), intent(in), contiguous, target :: values(:)
        type(fortio_status_t), intent(inout) :: status
        type(job_t), target :: job
        type(workspace_t), allocatable, target :: spaces(:)
        type(bytes_t), allocatable, target :: encoded(:)
        integer(int64), allocatable, target :: box(:, :), batch(:), lengths(:)
        logical, allocatable, target :: failed(:)
        integer(int64) :: bytes, worth, first, i, n, room
        integer :: threads

        call status%clear()
        if (size(chunks) == 0) return
        bytes = product(this%chunk) * this%width
        n = size(chunks, kind=int64)
        threads = 1
        if (this%deflate >= 0 .or. this%shuffle) then
            worth = merge(WORTH_DEFLATING, WORTH_SHUFFLING, this%deflate >= 0)
            threads = parallel_threads(n, 1 + worth / bytes)
        end if
        room = min(n, max(int(threads, int64), min(4_int64 * threads, WAITING / bytes)))
        allocate (spaces(threads), encoded(room), batch(room), lengths(room), failed(room))
        allocate (box(size(start), 2))
        box(:, 1) = start
        box(:, 2) = count
        failed = .false.
        job%values => values
        job%start => box(:, 1)
        job%count => box(:, 2)
        job%dims => this%dims
        job%chunk => this%chunk
        job%fill => this%fill
        job%images => this%images
        job%encoded => encoded
        job%chunks => batch
        job%lengths => lengths
        job%failed => failed
        job%spaces => spaces
        job%width = this%width
        job%deflate = this%deflate
        job%shuffle = this%shuffle
        do first = 1, n, room
            batch = 0
            batch(:min(room, n - first + 1)) = chunks(first:min(n, first + room - 1))
            call parallel_do(encode_chunk, min(room, n - first + 1), threads, c_loc(job))
            if (any(failed)) then
                call status%set(FORTIO_EIO, "a chunk cannot be compressed")
                return
            end if
            do i = 1, min(room, n - first + 1)
                if (lengths(i) == 0) then
                    call place(batch(i), this%images(batch(i))%bytes)
                else
                    call place(batch(i), encoded(i)%bytes(:lengths(i)))
                end if
                if (.not. status%ok()) return
                if (allocated(this%images(batch(i))%bytes)) &
                    deallocate (this%images(batch(i))%bytes)
                this%filled(batch(i)) = 0
            end do
        end do

    contains

        !> The space of the last version of the chunk is free for the new one.
        subroutine place(k, stored)
            integer(int64), intent(in) :: k
            integer(int8), intent(in), contiguous :: stored(:)

            if (this%addresses(k) /= UNPLACED) &
                call file%release(this%addresses(k), this%sizes(k))
            this%sizes(k) = size(stored, kind=int64)
            this%addresses(k) = file%take(this%sizes(k))
            call file%write(this%addresses(k), stored, status)
        end subroutine place

    end subroutine write_chunks

    !> Gathers and encodes one chunk. A length of 0 stands for the chunk in memory as it
    !> is.
    subroutine encode_chunk(item, thread, context)
        integer(int64), intent(in) :: item
        integer, intent(in) :: thread
        type(c_ptr), intent(in) :: context
        type(job_t), pointer :: job
        type(workspace_t), pointer :: space
        integer(int64) :: k, bytes

        call c_f_pointer(context, job)
        space => job%spaces(thread)
        k = job%chunks(item)
        bytes = product(job%chunk) * job%width
        if (allocated(job%images(k)%bytes)) then
            if (job%deflate < 0 .and. .not. job%shuffle) then
                job%lengths(item) = 0
                return
            end if
            call filter(job, space, job%images(k)%bytes, item)
        else if (job%deflate < 0 .and. .not. job%shuffle) then
            call reserve(job%encoded(item), bytes)
            call gather(job, k, job%encoded(item)%bytes)
            job%lengths(item) = bytes
        else
            call reserve(space%whole, bytes)
            call gather(job, k, space%whole%bytes)
            call filter(job, space, space%whole%bytes, item)
        end if
    end subroutine encode_chunk

    subroutine filter(job, space, raw, item)
        type(job_t), intent(in) :: job
        type(workspace_t), intent(inout) :: space
        integer(int8), intent(in), contiguous :: raw(:)
        integer(int64), intent(in) :: item
        integer(int64) :: n
        integer :: code

        n = size(raw, kind=int64)
        code = ZIP_OK
        if (job%deflate < 0) then
            call reserve(job%encoded(item), n)
            call shuffle(raw, job%width, job%encoded(item)%bytes)
            job%lengths(item) = n
            return
        end if
        call reserve(job%encoded(item), zlib_bound(n))
        if (job%shuffle) then
            call reserve(space%shuffled, n)
            call shuffle(raw, job%width, space%shuffled%bytes)
            call zlib_compress_into(space%shuffled%bytes, job%encoded(item)%bytes, &
                job%lengths(item), code, space%deflate, job%deflate)
        else
            call zlib_compress_into(raw, job%encoded(item)%bytes, job%lengths(item), code, &
                space%deflate, job%deflate)
        end if
        job%failed(item) = code /= ZIP_OK
    end subroutine filter

    subroutine reserve(buffer, n)
        type(bytes_t), intent(inout) :: buffer
        integer(int64), intent(in) :: n

        if (.not. allocated(buffer%bytes)) allocate (buffer%bytes(n))
    end subroutine reserve

    !> Chunk `k` out of the values, with the fill value beyond the end of the array.
    subroutine gather(job, k, whole)
        type(job_t), intent(in) :: job
        integer(int64), intent(in) :: k
        integer(int8), intent(inout), contiguous :: whole(:)
        integer(int64), dimension(size(job%dims)) :: origin, extent
        integer(int64) :: rest, pieces, i
        integer :: d

        rest = k - 1
        do d = size(origin), 1, -1
            pieces = (job%dims(d) + job%chunk(d) - 1) / job%chunk(d)
            origin(d) = mod(rest, pieces) * job%chunk(d)
            rest = rest / pieces
        end do
        extent = min(job%chunk, job%dims - origin)
        if (any(extent /= job%chunk)) then
            do i = 0, size(whole, kind=int64) - 1, job%width
                whole(i + 1:i + job%width) = job%fill
            end do
        end if
        call copy_box(job%width, extent, job%values, job%count, origin - job%start, whole, &
            job%chunk, 0 * origin)
    end subroutine gather

    subroutine fill_all(this, bytes)
        class(array_store_t), intent(in) :: this
        integer(int8), intent(out), contiguous :: bytes(:)
        integer(int64) :: i

        do i = 0, size(bytes, kind=int64) - 1, this%width
            bytes(i + 1:i + this%width) = this%fill
        end do
    end subroutine fill_all

    !> Takes chunk `k` into memory.
    subroutine load_chunk(this, file, k, status)
        class(array_store_t), intent(inout) :: this
        type(storage_t), intent(inout) :: file
        integer(int64), intent(in) :: k
        type(fortio_status_t), intent(inout) :: status
        integer(int8), allocatable :: stored(:)
        integer(int64) :: origin(size(this%dims))
        type(chunk_list_t) :: list
        integer :: code

        call status%clear()
        if (allocated(this%images(k)%bytes)) return
        allocate (this%images(k)%bytes(product(this%chunk) * this%width))
        if (this%addresses(k) == UNPLACED) then
            call fill_all(this, this%images(k)%bytes)
            return
        end if
        allocate (stored(this%sizes(k)))
        call file%read(this%addresses(k), stored, status)
        if (.not. status%ok()) return
        origin = 0
        call list%add(0_int64, this%sizes(k), 0, origin)
        call read_chunks(stored, list, this%chunk, this%chunk, this%width, filters(this), &
            origin, this%chunk, this%images(k)%bytes, code)
        if (code /= CHUNK_OK) call status%set(FORTIO_EIO, "a written chunk cannot be read")
        this%filled(k) = 0
    end subroutine load_chunk

    pure function filters(this) result(list)
        class(array_store_t), intent(in) :: this
        integer, allocatable :: list(:)

        allocate (list(0))
        if (this%shuffle) list = [list, FILTER_SHUFFLE]
        if (this%deflate >= 0) list = [list, FILTER_DEFLATE]
    end function filters

    !> The chunks netCDF-C chooses: about 16 MiB, all dimensions cut alike and then
    !> shortened so that the last chunk of each reaches little beyond the array.
    pure function default_chunks(dims, width) result(chunk)
        integer(int64), intent(in) :: dims(:)
        integer, intent(in) :: width
        integer(int64) :: chunk(size(dims)), pieces
        double precision :: scale
        integer :: d

        scale = (16777216d0 / (product(dble(max(dims, 1_int64))) * width)) ** (1d0 / size(dims))
        do d = 1, size(dims)
            chunk(d) = max(1_int64, min(dims(d), int(scale * dims(d) - 0.5d0, int64)))
            pieces = max(1_int64, (dims(d) + chunk(d) - 1) / chunk(d))
            chunk(d) = max(1_int64, chunk(d) - (pieces * chunk(d) - dims(d)) / pieces)
        end do
    end function default_chunks

end module fortio_storage
