module scan_bytes
    !! Growable byte buffers, whole-file input and output, and number text
    !! for PDF syntax.
    use iso_fortran_env, only: int8
    implicit none
    private
    public :: byte_buf_t, read_file, write_file, num_text, int_text, text_bytes, bytes_text

    type :: byte_buf_t
        integer(int8), allocatable :: b(:)
        integer :: n = 0
    contains
        procedure :: put => buf_put_text
        procedure :: put_bytes => buf_put_bytes
        procedure :: data => buf_data
    end type byte_buf_t

contains

    subroutine reserve(buf, extra)
        type(byte_buf_t), intent(inout) :: buf
        integer, intent(in) :: extra
        integer(int8), allocatable :: grown(:)
        if (.not. allocated(buf%b)) allocate(buf%b(max(65536, extra)))
        if (buf%n + extra <= size(buf%b)) return
        allocate(grown(max(2 * size(buf%b), buf%n + extra)))
        grown(1:buf%n) = buf%b(1:buf%n)
        call move_alloc(grown, buf%b)
    end subroutine reserve

    subroutine buf_put_text(buf, s)
        class(byte_buf_t), intent(inout) :: buf
        character(*), intent(in) :: s
        integer :: i
        call reserve(buf, len(s))
        do i = 1, len(s)
            buf%b(buf%n + i) = int(ichar(s(i:i)) - merge(256, 0, ichar(s(i:i)) > 127), int8)
        end do
        buf%n = buf%n + len(s)
    end subroutine buf_put_text

    subroutine buf_put_bytes(buf, bytes)
        class(byte_buf_t), intent(inout) :: buf
        integer(int8), intent(in) :: bytes(:)
        call reserve(buf, size(bytes))
        buf%b(buf%n + 1:buf%n + size(bytes)) = bytes
        buf%n = buf%n + size(bytes)
    end subroutine buf_put_bytes

    function buf_data(buf) result(bytes)
        class(byte_buf_t), intent(in) :: buf
        integer(int8), allocatable :: bytes(:)
        if (allocated(buf%b)) then
            bytes = buf%b(1:buf%n)
        else
            allocate(bytes(0))
        end if
    end function buf_data

    function text_bytes(s) result(bytes)
        character(*), intent(in) :: s
        integer(int8), allocatable :: bytes(:)
        integer :: i
        allocate(bytes(len(s)))
        do i = 1, len(s)
            bytes(i) = int(ichar(s(i:i)) - merge(256, 0, ichar(s(i:i)) > 127), int8)
        end do
    end function text_bytes

    function bytes_text(bytes) result(s)
        integer(int8), intent(in) :: bytes(:)
        character(:), allocatable :: s
        integer :: i
        allocate(character(len=size(bytes)) :: s)
        do i = 1, size(bytes)
            s(i:i) = achar(iand(int(bytes(i)), 255))
        end do
    end function bytes_text

    subroutine read_file(path, bytes, ok)
        character(*), intent(in) :: path
        integer(int8), allocatable, intent(out) :: bytes(:)
        logical, intent(out) :: ok
        integer :: u, ios, n
        ok = .false.
        open(newunit=u, file=path, access='stream', form='unformatted', status='old', &
            action='read', iostat=ios)
        if (ios /= 0) then
            allocate(bytes(0))
            return
        end if
        inquire(unit=u, size=n)
        allocate(bytes(max(0, n)))
        if (n > 0) read(u, iostat=ios) bytes
        close(u)
        ok = ios == 0
    end subroutine read_file

    subroutine write_file(path, bytes, ok)
        character(*), intent(in) :: path
        integer(int8), intent(in) :: bytes(:)
        logical, intent(out) :: ok
        integer :: u, ios
        open(newunit=u, file=path, access='stream', form='unformatted', status='replace', &
            action='write', iostat=ios)
        ok = ios == 0
        if (.not. ok) return
        write(u, iostat=ios) bytes
        close(u)
        ok = ios == 0
    end subroutine write_file

    function int_text(n) result(s)
        integer, intent(in) :: n
        character(:), allocatable :: s
        character(len=24) :: b
        write(b, '(i0)') n
        s = trim(b)
    end function int_text

    function num_text(x) result(s)
        !! A real with at most four decimals and no trailing zeros.
        real, intent(in) :: x
        character(:), allocatable :: s
        character(len=32) :: b
        integer :: k
        if (abs(x - nint(x)) < 5e-5) then
            s = int_text(nint(x))
            return
        end if
        write(b, '(f0.4)') x
        s = trim(adjustl(b))
        k = len(s)
        do while (s(k:k) == '0')
            k = k - 1
        end do
        if (s(k:k) == '.') k = k - 1
        s = s(1:k)
        if (s(1:1) == '.') s = '0' // s
        if (len(s) > 1) then
            if (s(1:2) == '-.') s = '-0' // s(2:)
        end if
    end function num_text
end module scan_bytes
