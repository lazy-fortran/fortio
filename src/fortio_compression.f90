module fortio_compression
    !! Deflate streams and checksums of fortzip with the status type of fortio.
    use, intrinsic :: iso_fortran_env, only: int8, int32, int64
    use fortzip, only: deflate_raw, deflate_work_t, zlib_bound, zlib_compress_into, &
        zlib_decompress_into, crc32, ZIP_OK, ZIP_ERR_SPACE
    use fortio_status, only: fortio_status_t, FORTIO_EIO
    implicit none
    private

    public :: compress_zlib, decompress_zlib, compress_raw, calculate_crc32

contains

    subroutine compress_zlib(input, output, status, level)
        !! Encode bytes as a zlib-framed Deflate stream.
        integer(int8), intent(in), contiguous :: input(:)
        integer(int8), allocatable, intent(out) :: output(:)
        type(fortio_status_t), intent(inout) :: status
        integer, intent(in), optional :: level
        integer(int8), allocatable :: buffer(:)
        type(deflate_work_t) :: work
        integer(int64) :: length
        integer :: selected_level, code

        selected_level = 6
        if (present(level)) selected_level = level
        call status%clear()
        if (selected_level < 0 .or. selected_level > 9) then
            call status%set(FORTIO_EIO, "compression level must be between zero and nine")
            return
        end if
        allocate (buffer(zlib_bound(size(input, kind=int64))))
        call zlib_compress_into(input, buffer, length, code, work, selected_level)
        if (code /= ZIP_OK) then
            call status%set(FORTIO_EIO, "zlib compression failed")
            return
        end if
        allocate (output(length))
        output = buffer(:length)
    end subroutine compress_zlib

    subroutine decompress_zlib(input, output, status, expected_size)
        !! Decode and checksum a zlib-framed Deflate stream. A known decompressed size
        !! in `expected_size` lets the output be allocated once at its final size.
        integer(int8), intent(in), contiguous :: input(:)
        integer(int8), allocatable, intent(out) :: output(:)
        type(fortio_status_t), intent(inout) :: status
        integer, intent(in), optional :: expected_size
        integer(int8), allocatable :: kept(:)
        integer(int64) :: capacity, produced
        integer :: code
        character(len=96) :: message

        call status%clear()
        capacity = max(256_int64, 4 * size(input, kind=int64))
        if (present(expected_size)) capacity = max(1_int64, int(expected_size, int64))
        do
            allocate (output(capacity))
            call zlib_decompress_into(input, output, produced, code)
            if (code /= ZIP_ERR_SPACE) exit
            deallocate (output)
            capacity = 2 * capacity
        end do
        if (code /= ZIP_OK) then
            write (message, '("zlib decompression failed with code ",i0)') code
            call status%set(FORTIO_EIO, trim(message))
            produced = 0
        end if
        if (produced < capacity) then
            allocate (kept(produced))
            kept = output(:produced)
            call move_alloc(kept, output)
        end if
    end subroutine decompress_zlib

    subroutine compress_raw(input, input_size, output, output_size, level)
        !! Encode `input_size` bytes as Deflate data without a frame.
        integer, intent(in) :: input_size
        integer(int8), intent(in) :: input(input_size)
        integer(int8), allocatable, intent(out) :: output(:)
        integer, intent(out) :: output_size
        integer, intent(in), optional :: level

        call deflate_raw(input, output, level)
        output_size = size(output)
    end subroutine compress_raw

    integer(int32) function calculate_crc32(data, data_len) result(crc)
        !! CRC-32 of the first `data_len` bytes.
        integer, intent(in) :: data_len
        integer(int8), intent(in) :: data(data_len)

        crc = crc32(data)
    end function calculate_crc32

end module fortio_compression
