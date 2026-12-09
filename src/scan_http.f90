module scan_http
    !! HTTP requests for the scanner client: fortui's native client for
    !! http, and the external `curl` for https (fortui has no TLS) or when
    !! FORTSCAN_HTTP=curl asks for it.
    use iso_fortran_env, only: int8
    use iso_c_binding, only: c_int
    use fortui_http_client, only: http_request, http_response_t
    use scan_bytes, only: read_file, write_file, text_bytes, bytes_text
    implicit none
    private
    public :: http_response_t, http_call, set_scratch

    character(:), allocatable :: scratch
    integer :: serial = 0

contains

    subroutine set_scratch(dir)
        !! Directory for curl's request and answer files.
        character(*), intent(in) :: dir
        scratch = dir
    end subroutine set_scratch

    subroutine http_call(method, url, response, body, content_type, timeout_ms)
        character(*), intent(in) :: method, url
        type(http_response_t), intent(out) :: response
        character(*), intent(in), optional :: body, content_type
        integer, intent(in), optional :: timeout_ms
        character(len=16) :: mode
        integer :: ms
        ms = 30000
        if (present(timeout_ms)) ms = timeout_ms
        call get_environment_variable('FORTSCAN_HTTP', mode)
        if (index(url, 'https://') == 1 .or. mode == 'curl') then
            call curl_call(method, url, response, body, content_type, ms)
        else if (present(body)) then
            if (present(content_type)) then
                call http_request(method, url, response, body, content_type, ms)
            else
                call http_request(method, url, response, body, timeout_ms=ms)
            end if
        else
            call http_request(method, url, response, timeout_ms=ms)
        end if
    end subroutine http_call

    subroutine curl_call(method, url, response, body, content_type, ms)
        !! One request through curl; scanners use self-signed certificates,
        !! so the certificate is not verified (-k).
        character(*), intent(in) :: method, url
        type(http_response_t), intent(out) :: response
        character(*), intent(in), optional :: body, content_type
        integer, intent(in) :: ms
        character(:), allocatable :: base, cmd, head, line
        integer(int8), allocatable :: bytes(:)
        character(len=16) :: tag
        logical :: ok
        integer :: code, s, e, ios, colon
        response%body = ''
        response%location = ''
        response%content_type = ''
        response%error = ''
        if (.not. allocated(scratch)) scratch = '/tmp'
        serial = serial + 1
        write(tag, '(i0, a, i0)') serial, '-', getpid_safe()
        base = scratch // '/fortscan-http-' // trim(tag)
        write(tag, '(i0)') max(1, ms / 1000)
        cmd = 'curl -s -k -X ' // method // ' --max-time ' // trim(tag) // ' -D "' // base // &
            '.head" -o "' // base // '.body"'
        if (present(body)) then
            call write_file(base // '.req', text_bytes(body), ok)
            cmd = cmd // ' --data-binary @"' // base // '.req"'
            if (present(content_type)) cmd = cmd // ' -H "Content-Type: ' // content_type // '"'
        end if
        cmd = cmd // ' "' // url // '"'
        call execute_command_line(cmd, exitstat=code)
        call read_file(base // '.head', bytes, ok)
        if (code /= 0 .or. .not. ok) then
            response%error = 'curl could not reach ' // url
            call cleanup()
            return
        end if
        head = bytes_text(bytes)
        ! With redirects or 100 Continue, the last header block counts.
        s = 1
        do
            e = index(head(s:), achar(10))
            if (e == 0) exit
            line = head(s:s + e - 2)
            s = s + e
            if (len(line) > 0) then
                if (line(len(line):len(line)) == achar(13)) line = line(1:len(line) - 1)
            end if
            if (index(line, 'HTTP/') == 1 .and. len(line) >= 12) then
                read(line(10:12), *, iostat=ios) response%code
                response%location = ''
                response%content_type = ''
            end if
            colon = index(line, ':')
            if (colon == 0) cycle
            select case (lower(line(1:colon - 1)))
            case ('location')
                response%location = trim(adjustl(line(colon + 1:)))
            case ('content-type')
                response%content_type = trim(adjustl(line(colon + 1:)))
            end select
        end do
        call read_file(base // '.body', bytes, ok)
        if (ok) response%body = bytes_text(bytes)
        call cleanup()
    contains
        subroutine cleanup()
            call execute_command_line('rm -f "' // base // '.head" "' // base // '.body" "' // &
                base // '.req"')
        end subroutine cleanup
    end subroutine curl_call

    integer function getpid_safe()
        interface
            integer(c_int) function c_getpid() bind(C, name='getpid')
                import :: c_int
            end function c_getpid
        end interface
        getpid_safe = int(c_getpid())
    end function getpid_safe

    function lower(s) result(t)
        character(*), intent(in) :: s
        character(len=len(s)) :: t
        integer :: i
        t = s
        do i = 1, len(s)
            if (s(i:i) >= 'A' .and. s(i:i) <= 'Z') t(i:i) = achar(iachar(s(i:i)) + 32)
        end do
    end function lower
end module scan_http
