!> Locks of the tables of open files and of the files being written.
module fortio_locks
    use, intrinsic :: iso_c_binding, only: c_char, c_int
    implicit none
    private

    public :: handle_table_lock, handle_table_unlock
    public :: write_session_lock, write_session_unlock

    interface
        subroutine handle_table_lock() bind(C, name="fortio_handle_table_lock")
        end subroutine handle_table_lock

        subroutine handle_table_unlock() bind(C, name="fortio_handle_table_unlock")
        end subroutine handle_table_unlock

        function write_session_lock(path) &
                bind(C, name="fortio_write_session_lock") result(token)
            import :: c_char, c_int
            character(kind=c_char), intent(in) :: path(*)
            integer(c_int) :: token
        end function write_session_lock

        subroutine write_session_unlock(token) bind(C, name="fortio_write_session_unlock")
            import :: c_int
            integer(c_int), value :: token
        end subroutine write_session_unlock
    end interface
end module fortio_locks
