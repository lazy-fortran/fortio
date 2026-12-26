!> Chunks of an HDF5 dataset: the filters undone and the elements of a box collected.
module fortio_chunks
    use, intrinsic :: iso_c_binding, only: c_f_pointer, c_loc, c_ptr
    use, intrinsic :: iso_fortran_env, only: int8, int16, int32, int64
    use fortio_box, only: copy_box
    use fortio_shuffle, only: unshuffle
    use fortstd_parallel, only: parallel_do, parallel_threads
    use fortzip, only: zlib_decompress_into, ZIP_OK
    implicit none
    private

    integer, parameter, public :: FILTER_DEFLATE = 1, FILTER_SHUFFLE = 2, FILTER_FLETCHER32 = 3

    !> Results of reading chunks.
    integer, parameter, public :: CHUNK_OK = 0, CHUNK_OUTSIDE = 1, CHUNK_DAMAGED = 2, &
        CHUNK_CHECKSUM = 3, CHUNK_FILTER = 4

    integer(int64), parameter :: MODULUS = 65535_int64

    type :: buffer_t
        integer(int8), allocatable :: bytes(:)
    end type buffer_t

    !> The stored chunks of a dataset.
    type, public :: chunk_list_t
        integer(int64) :: count = 0
        !> Position of the first byte in the file, stored bytes, and the filters that
        !> were left out, filter i as bit i - 1.
        integer(int64), allocatable :: address(:), stored(:)
        integer, allocatable :: mask(:)
        !> First element of chunk k, offset(:, k), counted from 0.
        integer(int64), allocatable :: offset(:, :)
        !> Chunks without their filters that a later read may need, when each was read
        !> last, and how often one was missing.
        type(buffer_t), allocatable, private :: decoded(:)
        integer(int64), allocatable, private :: used(:)
        integer(int64), private :: clock = 0, misses = 0
    contains
        procedure :: add => list_add
    end type chunk_list_t

    !> Memory that one thread uses for one chunk after the other.
    type :: workspace_t
        type(buffer_t) :: work(2), decoded
    end type workspace_t

    !> What the threads of `read_chunks` share.
    type :: job_t
        integer(int8), pointer, contiguous :: file(:) => null(), out(:) => null()
        type(chunk_list_t), pointer :: chunks => null()
        !> The chunks that hold a part of the box, then those read ahead, and which of
        !> them are kept in memory.
        integer(int64), pointer :: hits(:) => null()
        logical, pointer :: keep(:) => null()
        integer(int64), pointer :: chunk_shape(:) => null(), start(:) => null(), count(:) => null()
        integer, pointer :: filters(:) => null(), codes(:) => null()
        type(workspace_t), pointer :: spaces(:) => null()
        integer :: width = 0
    end type job_t

    !> Bytes that are worth a thread, with filters to undo and without.
    integer(int64), parameter :: WORTH_DECODING = 524288_int64, WORTH_COPYING = 4194304_int64
    !> Bytes of chunks to keep in memory for one dataset, as many as netCDF-C keeps.
    integer(int64), parameter :: KEPT = 67108864_int64

    public :: read_chunks

contains

    subroutine list_add(this, address, stored, mask, offset)
        class(chunk_list_t), intent(inout) :: this
        integer(int64), intent(in) :: address, stored, offset(:)
        integer, intent(in) :: mask
        integer(int64), allocatable :: long(:), wide(:, :)
        integer, allocatable :: short(:)
        integer(int64) :: n, room

        n = this%count
        if (.not. allocated(this%address)) then
            allocate (this%address(16), this%stored(16), this%mask(16), &
                this%offset(size(offset), 16))
        else if (n == size(this%address, kind=int64)) then
            room = 2 * n
            allocate (long(room))
            long(:n) = this%address
            call move_alloc(long, this%address)
            allocate (long(room))
            long(:n) = this%stored
            call move_alloc(long, this%stored)
            allocate (short(room))
            short(:n) = this%mask
            call move_alloc(short, this%mask)
            allocate (wide(size(offset), room))
            wide(:, :n) = this%offset
            call move_alloc(wide, this%offset)
        end if
        n = n + 1
        this%address(n) = address
        this%stored(n) = stored
        this%mask(n) = mask
        this%offset(:, n) = offset
        this%count = n
    end subroutine list_add

    !> Elements start + 1 to start + count of every dimension into `out`. Elements
    !> without a stored chunk keep their value.
    !>
    !> A chunk that lies only partly in the box stays in memory, since the next box often
    !> needs the rest of it. If all chunks fit there, every miss also reads as many more
    !> chunks as have been missed so far, on the threads that one chunk leaves idle.
    subroutine read_chunks(file, chunks, dims, chunk_shape, width, filters, start, count, out, code)
        integer(int8), intent(in), contiguous, target :: file(:)
        type(chunk_list_t), intent(inout), target :: chunks
        integer(int64), intent(in) :: dims(:), chunk_shape(:), start(:), count(:)
        integer, intent(in) :: width, filters(:)
        integer(int8), intent(inout), contiguous, target :: out(:)
        integer, intent(out) :: code
        type(job_t), target :: job
        integer(int64), allocatable, target :: hits(:), box(:, :)
        integer, allocatable, target :: codes(:), pipeline(:)
        logical, allocatable, target :: keep(:)
        type(workspace_t), allocatable, target :: spaces(:)
        integer(int64) :: k, n, worth, bytes, missed, ahead
        integer :: threads

        allocate (hits(chunks%count), keep(chunks%count))
        bytes = product(chunk_shape) * width
        missed = 0
        n = 0
        do k = 1, chunks%count
            if (any(chunks%offset(:, k) >= start + count) .or. &
                any(chunks%offset(:, k) + chunk_shape <= start)) cycle
            n = n + 1
            hits(n) = k
            keep(n) = partly(k) .and. (missed + 1) * bytes <= KEPT
            if (.not. keep(n)) cycle
            if (allocated(chunks%decoded)) then
                if (allocated(chunks%decoded(k)%bytes)) cycle
            end if
            missed = missed + 1
        end do
        code = CHUNK_OK
        if (n == 0) return
        ahead = 0
        if (any(keep(:n))) call make_room()

        worth = WORTH_COPYING
        if (size(filters) > 0) worth = WORTH_DECODING
        threads = parallel_threads(n + ahead, 1 + worth / max(1_int64, bytes))
        if (threads == 1) ahead = 0
        allocate (box(size(start), 3), codes(n + ahead), pipeline(size(filters)), spaces(threads))
        box(:, 1) = chunk_shape
        box(:, 2) = start
        box(:, 3) = count
        codes = CHUNK_OK
        pipeline = filters
        job%file => file
        job%out => out
        job%chunks => chunks
        job%hits => hits
        job%keep => keep
        job%chunk_shape => box(:, 1)
        job%start => box(:, 2)
        job%count => box(:, 3)
        job%filters => pipeline
        job%codes => codes
        job%spaces => spaces
        job%width = width
        call parallel_do(read_hit, n + ahead, threads, c_loc(job))
        do k = n + ahead, 1, -1
            if (codes(k) == CHUNK_OK) cycle
            if (k <= n) code = codes(k)
            if (.not. keep(k)) cycle
            ! A chunk read ahead gives its error when it is asked for.
            if (allocated(chunks%decoded(hits(k))%bytes)) &
                deallocate (chunks%decoded(hits(k))%bytes)
        end do

    contains

        !> The box leaves out elements of chunk `k`, and it takes work to get them again.
        pure logical function partly(k)
            integer(int64), intent(in) :: k
            integer :: i

            partly = any(start > chunks%offset(:, k)) .or. any(start + count < &
                min(chunks%offset(:, k) + chunk_shape, dims))
            if (partly) partly = .not. all([(btest(chunks%mask(k), i - 1), i=1, size(filters))])
        end function partly

        !> Forgets the chunks that have not been used for longest and chooses those to
        !> read ahead.
        subroutine make_room()
            integer(int64) :: i, oldest, held

            if (.not. allocated(chunks%decoded)) then
                allocate (chunks%decoded(chunks%count), chunks%used(chunks%count))
                chunks%used = 0
            end if
            chunks%clock = chunks%clock + 1
            chunks%used(hits(:n)) = chunks%clock
            held = 0
            do i = 1, chunks%count
                if (allocated(chunks%decoded(i)%bytes)) held = held + 1
            end do
            do while (held > 0 .and. (held + missed) * bytes > KEPT)
                ! Those of the oldest read go together.
                oldest = chunks%clock
                do i = 1, chunks%count
                    if (allocated(chunks%decoded(i)%bytes)) oldest = min(oldest, chunks%used(i))
                end do
                if (oldest == chunks%clock) exit
                do i = 1, chunks%count
                    if (chunks%used(i) /= oldest) cycle
                    if (.not. allocated(chunks%decoded(i)%bytes)) cycle
                    deallocate (chunks%decoded(i)%bytes)
                    held = held - 1
                end do
            end do
            if (missed == 0) return
            if (chunks%count * bytes <= KEPT) then
                do i = 1, chunks%count
                    if (ahead == chunks%misses) exit
                    k = 1 + mod(hits(n) + i - 1, chunks%count)
                    if (chunks%used(k) > 0) cycle
                    ahead = ahead + 1
                    hits(n + ahead) = k
                    keep(n + ahead) = .true.
                    chunks%used(k) = chunks%clock
                end do
            end if
            chunks%misses = chunks%misses + missed
        end subroutine make_room

    end subroutine read_chunks

    !> One of the chunks that `read_chunks` found.
    subroutine read_hit(item, thread, context)
        integer(int64), intent(in) :: item
        integer, intent(in) :: thread
        type(c_ptr), intent(in) :: context
        type(job_t), pointer :: job

        call c_f_pointer(context, job)
        if (job%keep(item)) then
            call read_chunk(job%file, job%chunks, job%hits(item), job%chunk_shape, job%width, &
                job%filters, job%start, job%count, job%out, job%spaces(thread)%work, &
                job%chunks%decoded(job%hits(item)), .true., job%codes(item))
        else
            call read_chunk(job%file, job%chunks, job%hits(item), job%chunk_shape, job%width, &
                job%filters, job%start, job%count, job%out, job%spaces(thread)%work, &
                job%spaces(thread)%decoded, .false., job%codes(item))
        end if
    end subroutine read_hit

    !> Chunk k. Different chunks write different elements of `out`. If the chunk is to be
    !> kept, `decoded` is empty or holds it already.
    subroutine read_chunk(file, chunks, k, chunk_shape, width, filters, start, count, out, &
            work, decoded, keep, code)
        integer(int8), intent(in), contiguous :: file(0:)
        type(chunk_list_t), intent(in) :: chunks
        integer(int64), intent(in) :: k, chunk_shape(:), start(:), count(:)
        integer, intent(in) :: width, filters(:)
        integer(int8), intent(inout), contiguous :: out(:)
        type(buffer_t), intent(inout) :: work(2), decoded
        logical, intent(in) :: keep
        integer, intent(out) :: code
        integer(int64), dimension(size(start)) :: first, extent, in_chunk, in_box
        integer(int64) :: bytes, at, address
        integer :: i

        code = CHUNK_OK
        first = max(start, chunks%offset(:, k))
        extent = min(start + count, chunks%offset(:, k) + chunk_shape) - first
        if (any(extent <= 0) .and. .not. keep) return
        address = chunks%address(k)
        if (address < 0 .or. chunks%stored(k) < 0 .or. &
            address > size(file, kind=int64) - chunks%stored(k)) then
            code = CHUNK_OUTSIDE
            return
        end if
        in_chunk = first - chunks%offset(:, k)
        in_box = first - start
        bytes = product(chunk_shape) * width

        if (keep) then
            if (.not. allocated(decoded%bytes)) then
                allocate (decoded%bytes(bytes))
                call undo_filters(file(address:address + chunks%stored(k) - 1), filters, &
                    chunks%mask(k), width, work, decoded%bytes, code)
                if (code /= CHUNK_OK) return
            end if
            if (all(extent > 0)) call copy_box(width, extent, decoded%bytes, chunk_shape, &
                in_chunk, out, count, in_box)
            return
        end if
        associate (stored => file(address:address + chunks%stored(k) - 1))
            if (whole_rows()) then
                at = 0
                do i = 1, size(start)
                    at = at * count(i) + in_box(i)
                end do
                at = at * width
                call undo_filters(stored, filters, chunks%mask(k), width, work, &
                    out(at + 1:at + bytes), code)
            else if (all_left_out()) then
                if (chunks%stored(k) < bytes) then
                    code = CHUNK_DAMAGED
                    return
                end if
                call copy_box(width, extent, stored, chunk_shape, in_chunk, out, count, in_box)
            else
                call reserve(decoded, bytes)
                call undo_filters(stored, filters, chunks%mask(k), width, work, &
                    decoded%bytes(:bytes), code)
                if (code /= CHUNK_OK) return
                call copy_box(width, extent, decoded%bytes(:bytes), chunk_shape, in_chunk, &
                    out, count, in_box)
            end if
        end associate

    contains

        !> The chunk lies inside the box and its elements follow each other there.
        pure logical function whole_rows()
            integer :: j

            whole_rows = all(extent == chunk_shape)
            do j = 2, size(count)
                if (chunk_shape(j) /= count(j) .and. any(extent(:j - 1) /= 1)) &
                    whole_rows = .false.
            end do
        end function whole_rows

        pure logical function all_left_out()
            integer :: j

            all_left_out = .true.
            do j = 1, size(filters)
                if (.not. btest(chunks%mask(k), j - 1)) all_left_out = .false.
            end do
        end function all_left_out

    end subroutine read_chunk

    !> Undo the filters of a stored chunk, the last one first.
    subroutine undo_filters(stored, filters, mask, width, work, out, code)
        integer(int8), intent(in), contiguous :: stored(:)
        integer, intent(in) :: filters(:), mask, width
        type(buffer_t), intent(inout) :: work(2)
        integer(int8), intent(inout), contiguous :: out(:)
        integer, intent(out) :: code
        integer(int64) :: length, produced
        integer :: i, first, source

        first = size(filters) + 1
        do i = size(filters), 1, -1
            if (.not. btest(mask, i - 1)) first = i
        end do
        code = CHUNK_OK
        length = size(stored, kind=int64)
        ! 0: the bytes are still those of the file. 1 and 2: they are in this buffer.
        source = 0
        do i = size(filters), 1, -1
            if (btest(mask, i - 1)) cycle
            if (i == first .and. filters(i) /= FILTER_FLETCHER32) then
                call undo(out)
                if (code == CHUNK_OK .and. length /= size(out, kind=int64)) code = CHUNK_DAMAGED
                return
            else if (filters(i) == FILTER_FLETCHER32) then
                call undo(out)
            else
                call reserve(work(3 - max(source, 1)), size(out, kind=int64) + 16)
                call undo(work(3 - max(source, 1))%bytes)
                source = 3 - max(source, 1)
            end if
            if (code /= CHUNK_OK) return
        end do
        if (length /= size(out, kind=int64)) then
            code = CHUNK_DAMAGED
        else if (source == 0) then
            out = stored(:length)
        else
            out = work(source)%bytes(:length)
        end if

    contains

        subroutine undo(result)
            integer(int8), intent(inout), contiguous :: result(:)

            if (source == 0) then
                call undo_one(stored(:length), result)
            else
                call undo_one(work(source)%bytes(:length), result)
            end if
        end subroutine undo

        subroutine undo_one(bytes, result)
            integer(int8), intent(in), contiguous :: bytes(:)
            integer(int8), intent(inout), contiguous :: result(:)
            integer(int64) :: words
            integer :: outcome

            select case (filters(i))
            case (FILTER_FLETCHER32)
                if (size(bytes) < 4) then
                    code = CHUNK_DAMAGED
                    return
                end if
                length = size(bytes, kind=int64) - 4
                if (.not. checksum_fits(bytes(:length), bytes(length + 1:))) &
                    code = CHUNK_CHECKSUM
            case (FILTER_DEFLATE)
                call zlib_decompress_into(bytes, result, produced, outcome)
                if (outcome /= ZIP_OK) then
                    code = CHUNK_DAMAGED
                    return
                end if
                length = produced
            case (FILTER_SHUFFLE)
                if (size(bytes) > size(result)) then
                    code = CHUNK_DAMAGED
                    return
                end if
                words = size(bytes, kind=int64) / width
                call unshuffle(bytes, width, result(:size(bytes, kind=int64)))
                ! Bytes after the last whole element are not shuffled.
                result(words * width + 1:size(bytes, kind=int64)) = bytes(words * width + 1:)
            case default
                code = CHUNK_FILTER
            end select
        end subroutine undo_one

    end subroutine undo_filters

    subroutine reserve(buffer, bytes)
        type(buffer_t), intent(inout) :: buffer
        integer(int64), intent(in) :: bytes

        if (allocated(buffer%bytes)) then
            if (size(buffer%bytes, kind=int64) >= bytes) return
            deallocate (buffer%bytes)
        end if
        allocate (buffer%bytes(bytes))
    end subroutine reserve

    !> The Fletcher-32 checksum that follows a chunk. HDF5 before 1.6.3 wrote the bytes of
    !> its two sums in the other order, and HDF5 still accepts both.
    logical function checksum_fits(bytes, stored)
        integer(int8), intent(in), contiguous :: bytes(:)
        integer(int8), intent(in) :: stored(4)
        integer(int64) :: sums(2), low, high

        sums = fletcher_sums(bytes)
        low = pair(stored(1), stored(2))
        high = pair(stored(3), stored(4))
        checksum_fits = mod(low, MODULUS) == sums(1) .and. mod(high, MODULUS) == sums(2)
        if (checksum_fits) return
        low = pair(stored(2), stored(1))
        high = pair(stored(4), stored(3))
        checksum_fits = mod(low, MODULUS) == sums(1) .and. mod(high, MODULUS) == sums(2)
    end function checksum_fits

    pure integer(int64) function pair(low, high)
        integer(int8), intent(in) :: low, high

        pair = iand(int(low, int64), 255_int64) + 256 * iand(int(high, int64), 255_int64)
    end function pair

    !> Sum of the 16-bit big-endian words and sum of the partial sums, modulo 65535.
    function fletcher_sums(bytes) result(sums)
        integer(int8), intent(in), contiguous :: bytes(:)
        integer(int64) :: sums(2)
        ! The weighted sum of so many words stays below 2**31.
        integer, parameter :: BLOCK = 240
        integer(int16) :: words(BLOCK)
        integer(int32) :: plain, weighted
        integer(int64) :: nwords, done, first, second
        integer :: m, j

        nwords = size(bytes, kind=int64) / 2
        first = 0
        second = 0
        done = 0
        do while (done < nwords)
            m = int(min(int(BLOCK, int64), nwords - done))
            words(:m) = transfer(bytes(2 * done + 1:2 * (done + m)), words, m)
            plain = 0
            weighted = 0
            do j = 1, m
                plain = plain + iand(int(words(j), int32), 65535)
                weighted = weighted + (m + 1 - j) * iand(int(words(j), int32), 65535)
            end do
            second = mod(second + m * first + weighted, MODULUS)
            first = mod(first + plain, MODULUS)
            done = done + m
        end do
        ! Exchanging the two bytes of every word multiplies the sums by 256.
        if (transfer(1_int32, 1_int8) == 1_int8) then
            first = mod(256 * first, MODULUS)
            second = mod(256 * second, MODULUS)
        end if
        if (mod(size(bytes, kind=int64), 2_int64) == 1) then
            first = mod(first + pair(0_int8, bytes(size(bytes, kind=int64))), MODULUS)
            second = mod(second + first, MODULUS)
        end if
        sums = [first, second]
    end function fletcher_sums

end module fortio_chunks
