module mock_escl
    !! A mock eSCL scanner in a forked child on 127.0.0.1: capabilities with
    !! platen and duplex feeder, a busy answer before each job is accepted,
    !! a warming-up answer before the first page, three feeder pages then
    !! 404, and a /bad scanner that refuses jobs with 409. Every request
    !! line and job body is appended to a log file for the parent.
    use iso_c_binding
    use iso_fortran_env, only: int8
    implicit none
    private
    public :: serve_scanner, stop_scanner, set_env

    type, bind(C) :: sockaddr_in_t
#ifdef __APPLE__
        integer(int8) :: len = 16
        integer(int8) :: family = 2
#else
        integer(c_int16_t) :: family = 2
#endif
        integer(c_int16_t) :: port = 0
        integer(c_int32_t) :: addr = 0
        character(kind=c_char) :: zero(8) = c_null_char
    end type sockaddr_in_t

    interface
        integer(c_int) function c_socket(d, t, p) bind(C, name='socket')
            import :: c_int
            integer(c_int), value :: d, t, p
        end function c_socket
        integer(c_int) function c_bind(fd, a, n) bind(C, name='bind')
            import :: c_int, sockaddr_in_t
            integer(c_int), value :: fd
            type(sockaddr_in_t), intent(in) :: a
            integer(c_int), value :: n
        end function c_bind
        integer(c_int) function c_listen(fd, n) bind(C, name='listen')
            import :: c_int
            integer(c_int), value :: fd, n
        end function c_listen
        integer(c_int) function c_accept(fd, a, n) bind(C, name='accept')
            import :: c_int, c_ptr
            integer(c_int), value :: fd
            type(c_ptr), value :: a, n
        end function c_accept
        integer(c_int) function c_getsockname(fd, a, n) bind(C, name='getsockname')
            import :: c_int, sockaddr_in_t
            integer(c_int), value :: fd
            type(sockaddr_in_t), intent(inout) :: a
            integer(c_int), intent(inout) :: n
        end function c_getsockname
        integer(c_long) function c_recv(fd, b, n, f) bind(C, name='recv')
            import :: c_int, c_long, c_char, c_size_t
            integer(c_int), value :: fd, f
            character(kind=c_char), intent(out) :: b(*)
            integer(c_size_t), value :: n
        end function c_recv
        integer(c_long) function c_send(fd, b, n, f) bind(C, name='send')
            import :: c_int, c_long, c_char, c_size_t
            integer(c_int), value :: fd, f
            character(kind=c_char), intent(in) :: b(*)
            integer(c_size_t), value :: n
        end function c_send
        integer(c_int) function c_close(fd) bind(C, name='close')
            import :: c_int
            integer(c_int), value :: fd
        end function c_close
        integer(c_int) function c_fork() bind(C, name='fork')
            import :: c_int
        end function c_fork
        integer(c_int) function c_kill(pid, sig) bind(C, name='kill')
            import :: c_int
            integer(c_int), value :: pid, sig
        end function c_kill
        integer(c_int) function c_waitpid(pid, st, opt) bind(C, name='waitpid')
            import :: c_int
            integer(c_int), value :: pid, opt
            integer(c_int), intent(out) :: st
        end function c_waitpid
        subroutine c_exit(st) bind(C, name='_exit')
            import :: c_int
            integer(c_int), value :: st
        end subroutine c_exit
        integer(c_int16_t) function c_htons(x) bind(C, name='htons')
            import :: c_int16_t
            integer(c_int16_t), value :: x
        end function c_htons
        integer(c_int32_t) function c_htonl(x) bind(C, name='htonl')
            import :: c_int32_t
            integer(c_int32_t), value :: x
        end function c_htonl
        integer(c_int) function c_setenv(n, v, o) bind(C, name='setenv')
            import :: c_int, c_char
            character(kind=c_char), intent(in) :: n(*), v(*)
            integer(c_int), value :: o
        end function c_setenv
    end interface

    character(len=2), parameter :: CRLF = achar(13) // achar(10)

contains

    subroutine set_env(name, value)
        character(*), intent(in) :: name, value
        integer(c_int) :: rc
        rc = c_setenv(name // c_null_char, value // c_null_char, 1_c_int)
    end subroutine set_env

    subroutine serve_scanner(caps, page, log, port, pid)
        character(*), intent(in) :: caps, page, log
        integer, intent(out) :: port, pid
        type(sockaddr_in_t) :: a
        integer(c_int) :: fd, n, rc
        fd = c_socket(2_c_int, 1_c_int, 0_c_int)
        a%addr = c_htonl(int(z'7F000001', c_int32_t))
        rc = c_bind(fd, a, int(c_sizeof(a), c_int))
        rc = c_listen(fd, 16_c_int)
        n = int(c_sizeof(a), c_int)
        rc = c_getsockname(fd, a, n)
        port = iand(int(c_htons(a%port)), 65535)
        pid = int(c_fork())
        if (pid /= 0) then
            rc = c_close(fd)
            return
        end if
        call serve(fd, caps, page, log, port)
        call c_exit(0_c_int)
    end subroutine serve_scanner

    subroutine serve(fd, caps, page, log, port)
        integer(c_int), intent(in) :: fd
        character(*), intent(in) :: caps, page, log
        integer, intent(in) :: port
        character(len=8) :: ptext
        integer(c_int) :: cfd, rc
        character(len=8192) :: buf
        character(:), allocatable :: req, line, body
        integer(c_long) :: k
        integer :: posts, warm, served, u, e, clen, ios, h
        write(ptext, '(i0)') port
        posts = 0
        warm = 0
        served = 0
        do
            cfd = c_accept(fd, c_null_ptr, c_null_ptr)
            if (cfd < 0) return
            req = ''
            clen = 0
            do
                k = c_recv(cfd, buf, int(len(buf), c_size_t), 0_c_int)
                if (k <= 0) exit
                req = req // buf(1:k)
                h = index(req, CRLF // CRLF)
                if (h > 0) then
                    e = index(req, 'Content-Length: ')
                    if (e > 0) read(req(e + 16:index(req(e:), CRLF) + e - 2), *, iostat=ios) clen
                    if (len(req) >= h + 3 + clen) exit
                end if
            end do
            line = req(1:index(req, CRLF) - 1)
            body = req(index(req, CRLF // CRLF) + 4:)
            open(newunit=u, file=log, position='append', action='write')
            write(u, '(a)') line
            if (len(body) > 0) write(u, '(a)') body
            close(u)
            if (index(line, 'GET /eSCL/ScannerCapabilities ') == 1) then
                call reply(cfd, '200 OK', 'text/xml', '', caps)
            else if (index(line, 'POST /bad/eSCL/ScanJobs ') == 1) then
                call reply(cfd, '409 Conflict', 'text/plain', '', '')
            else if (index(line, 'POST /eSCL/ScanJobs ') == 1) then
                posts = posts + 1
                served = 0
                warm = 0
                if (mod(posts, 2) == 1) then
                    call reply(cfd, '503 Service Unavailable', 'text/plain', '', '')
                else if (index(body, 'Feeder') > 0) then
                    call reply(cfd, '201 Created', 'text/plain', &
                        'Location: http://127.0.0.1:' // trim(ptext) // '/eSCL/ScanJobs/adf' // CRLF, '')
                else
                    call reply(cfd, '201 Created', 'text/plain', &
                        'Location: /eSCL/ScanJobs/platen' // CRLF, '')
                end if
            else if (index(line, 'POST /gone/eSCL/ScanJobs ') == 1) then
                call reply(cfd, '201 Created', 'text/plain', &
                    'Location: /gone/eSCL/ScanJobs/x' // CRLF, '')
            else if (index(line, 'GET /gone/eSCL/ScanJobs/x/NextDocument ') == 1) then
                call reply(cfd, '410 Gone', 'text/plain', '', '')
            else if (index(line, '/NextDocument ') > 0) then
                warm = warm + 1
                if (warm == 1) then
                    call reply(cfd, '503 Service Unavailable', 'text/plain', '', '')
                else if (index(line, '/platen/') > 0 .and. served == 0) then
                    served = served + 1
                    call reply(cfd, '200 OK', 'image/png', '', page)
                else if (index(line, '/adf/') > 0 .and. served < 3) then
                    served = served + 1
                    call reply(cfd, '200 OK', 'image/png', '', page)
                else
                    call reply(cfd, '404 Not Found', 'text/plain', '', '')
                end if
            else if (index(line, 'DELETE ') == 1) then
                call reply(cfd, '200 OK', 'text/plain', '', '')
            else
                call reply(cfd, '404 Not Found', 'text/plain', '', '')
            end if
            rc = c_close(cfd)
        end do
    end subroutine serve

    subroutine reply(fd, status, ctype, extra, body)
        integer(c_int), intent(in) :: fd
        character(*), intent(in) :: status, ctype, extra, body
        character(:), allocatable :: head
        character(len=16) :: n
        integer(c_long) :: k
        write(n, '(i0)') len(body)
        head = 'HTTP/1.1 ' // status // CRLF // 'Content-Type: ' // ctype // CRLF // extra // &
            'Content-Length: ' // trim(n) // CRLF // 'Connection: close' // CRLF // CRLF
        k = c_send(fd, head, int(len(head), c_size_t), 0_c_int)
        if (len(body) > 0) k = c_send(fd, body, int(len(body), c_size_t), 0_c_int)
    end subroutine reply

    subroutine stop_scanner(pid)
        integer, intent(in) :: pid
        integer(c_int) :: rc, st
        rc = c_kill(int(pid, c_int), 9_c_int)
        rc = c_waitpid(int(pid, c_int), st, 0_c_int)
    end subroutine stop_scanner
end module mock_escl

program test_escl
    !! Stage 2 gate: the eSCL client and the scan command against the mock
    !! scanner (platen with busy and warm-up retries, duplex feeder with
    !! three pages, a refused job), the curl transport, URL handling, and
    !! mDNS answer parsing.
    use iso_fortran_env, only: int8
    use mock_escl
    use fortimg, only: image_t, png_encode
    use scan_bytes, only: bytes_text, read_file, write_file
    use scan_escl
    use scan_mdns, only: mdns_record_t, mdns_scanner_t, mdns_parse, mdns_scanners, &
        mdns_query_packet
    use scan_http, only: set_scratch
    use scan_cli, only: arg_list_t, common_opts_t, init_opts
    use scan_commands, only: scan_cmd
    implicit none
    character(:), allocatable :: dir, caps_xml, png, base, error, log, info
    type(escl_caps_t) :: caps
    type(escl_job_t) :: job
    type(escl_page_t), allocatable :: pages(:)
    type(mdns_record_t), allocatable :: recs(:)
    type(mdns_scanner_t), allocatable :: found(:)
    type(common_opts_t) :: o
    type(image_t) :: im
    integer(int8), allocatable :: bytes(:), bytes_png(:)
    integer :: failures, port, pid, code
    logical :: ok
    character(len=8) :: ptext
    failures = 0
    dir = scratch_dir('escl')
    call set_scratch(dir)

    caps_xml = '<?xml version="1.0"?><scan:ScannerCapabilities xmlns:scan="x" xmlns:pwg="y">' // &
        '<pwg:MakeAndModel>Mock MFP 1</pwg:MakeAndModel><scan:UUID>u-1</scan:UUID>' // &
        '<scan:Platen><scan:PlatenInputCaps><scan:MaxWidth>2550</scan:MaxWidth>' // &
        '<scan:MaxHeight>3508</scan:MaxHeight><scan:SettingProfiles><scan:SettingProfile>' // &
        '<scan:ColorModes><scan:ColorMode>Grayscale8</scan:ColorMode>' // &
        '<scan:ColorMode scan:default="true">RGB24</scan:ColorMode></scan:ColorModes>' // &
        '<scan:DocumentFormats><pwg:DocumentFormat>image/jpeg</pwg:DocumentFormat>' // &
        '<scan:DocumentFormatExt>image/png</scan:DocumentFormatExt></scan:DocumentFormats>' // &
        '<scan:SupportedResolutions><scan:DiscreteResolutions>' // res(75) // res(150) // &
        res(300) // res(600) // '</scan:DiscreteResolutions></scan:SupportedResolutions>' // &
        '</scan:SettingProfile></scan:SettingProfiles></scan:PlatenInputCaps></scan:Platen>' // &
        '<scan:Adf><scan:AdfSimplexInputCaps><scan:MaxWidth>2550</scan:MaxWidth>' // &
        '<scan:MaxHeight>4200</scan:MaxHeight>' // res(300) // '</scan:AdfSimplexInputCaps>' // &
        '<scan:AdfDuplexInputCaps><scan:MaxWidth>2550</scan:MaxWidth>' // &
        '<scan:MaxHeight>4200</scan:MaxHeight>' // res(200) // res(300) // &
        '<scan:ColorMode>RGB24</scan:ColorMode></scan:AdfDuplexInputCaps>' // &
        '<scan:AdfOptions><scan:AdfOption>Duplex</scan:AdfOption></scan:AdfOptions></scan:Adf>' // &
        '</scan:ScannerCapabilities>'

    call escl_parse_caps(caps_xml, caps, ok)
    call check(ok .and. caps%make_model == 'Mock MFP 1' .and. caps%duplex, 'capabilities')
    call check(size(caps%sources) == 3, 'platen, feeder and duplex sources')
    if (size(caps%sources) == 3) then
        call check(caps%sources(1)%name == 'Platen' .and. caps%sources(1)%max_width == 2550 &
            .and. all(caps%sources(1)%resolutions == [75, 150, 300, 600]), 'platen limits')
        call check(size(caps%sources(1)%color_modes) == 2 .and. &
            caps%sources(1)%color_modes(2)%s == 'RGB24', 'colour modes with attributes')
        call check(size(caps%sources(1)%formats) == 2, 'both document format elements')
        call check(caps%sources(3)%name == 'Duplex' .and. caps%sources(3)%max_height == 4200, &
            'duplex limits')
    end if
    call check(escl_base_url('192.168.1.5') == 'http://192.168.1.5/eSCL', 'bare host')
    call check(escl_base_url('http://h:8080/scan/') == 'http://h:8080/scan', 'full URL')
    call check(escl_resolve('http://h:80/eSCL', '/eSCL/ScanJobs/1') == &
        'http://h:80/eSCL/ScanJobs/1', 'relative Location')

    ! A small page from the scanner.
    im%width = 120
    im%height = 170
    im%channels = 3
    allocate(im%pixels(3, 120, 170))
    im%pixels = 100_int8
    call png_encode(im, bytes)
    png = bytes_text(bytes)
    bytes_png = bytes
    log = dir // '/requests.log'
    call serve_scanner(caps_xml, png, log, port, pid)
    write(ptext, '(i0)') port
    base = 'http://127.0.0.1:' // trim(ptext) // '/eSCL'

    call escl_get_caps(base, caps, error)
    call check(error == '' .and. caps%make_model == 'Mock MFP 1', 'capabilities over HTTP')
    job%source = 'Platen'
    job%color_mode = 'RGB24'
    job%format = 'image/png'
    job%intent = 'Document'
    call escl_scan(base, job, pages, error, 20, 5)
    call check(error == '' .and. size(pages) == 1, 'platen job with busy and warm-up retries')
    if (size(pages) == 1) call check(pages(1)%bytes == png .and. &
        pages(1)%content_type == 'image/png', 'the page arrives unchanged')

    job%source = 'Feeder'
    job%duplex = .true.
    call escl_scan(base, job, pages, error, 20, 5)
    call check(error == '' .and. size(pages) == 3, 'duplex feeder job ends at 404 after 3 pages')
    call escl_scan(base, job, pages, error, 20, 0)
    call check(index(error, '503') > 0, 'busy without retries is an error')
    call escl_scan('http://127.0.0.1:' // trim(ptext) // '/bad/eSCL', job, pages, error, 20, 5)
    call check(index(error, '409') > 0 .and. size(pages) == 0, 'a refused job reports 409')

    call escl_scan('http://127.0.0.1:' // trim(ptext) // '/gone/eSCL', job, pages, error, 20, 5)
    call check(index(error, 'cancelled') > 0 .and. size(pages) == 0, &
        'a job cancelled at the device says so: ' // error)

    call read_file(log, bytes, ok)
    info = bytes_text(bytes)
    call check(index(info, '<pwg:InputSource>Feeder</pwg:InputSource>') > 0 .and. &
        index(info, '<scan:Duplex>true</scan:Duplex>') > 0 .and. &
        index(info, '<scan:XResolution>300</scan:XResolution>') > 0, 'job settings sent')
    call check(index(info, 'DELETE /eSCL/ScanJobs/platen') > 0, 'finished jobs are deleted')

    ! The same through curl, as for https scanners.
    call set_env('FORTSCAN_HTTP', 'curl')
    job%source = 'Platen'
    job%duplex = .false.
    call escl_scan(base, job, pages, error, 20, 5)
    call check(error == '' .and. size(pages) == 1, 'platen job through curl')
    if (size(pages) == 1) call check(pages(1)%bytes == png .and. &
        pages(1)%content_type == 'image/png', 'curl: page and content type')
    call set_env('FORTSCAN_HTTP', 'native')

    ! The whole scan command: duplex feeder into a small PDF.
    call init_opts(o)
    code = scan_cmd(args_of([character(len=512) :: 'scan', '--scanner', base, '--source', &
        'duplex', '--paper', '40x57', '--dpi', '75', '-o', dir // '/scan.pdf']), o)
    call check(code == 0, 'scan command')
    call execute_command_line('pdfinfo "' // dir // '/scan.pdf" > "' // dir // '/info.txt" 2>&1', &
        exitstat=code)
    call read_file(dir // '/info.txt', bytes, ok)
    info = bytes_text(bytes)
    call check(code == 0 .and. index(info, 'Pages:           3') > 0, 'scanned PDF has 3 pages: ' // info)
    call stop_scanner(pid)

    ! The SANE path with a stand-in scanimage that writes two feeder pages.
    block
        integer :: u
        character(len=4096) :: path
        call write_file(dir // '/page.png', bytes_png, ok)
        call execute_command_line('mkdir -p "' // dir // '/bin"')
        open(newunit=u, file=dir // '/bin/scanimage', action='write', status='replace')
        write(u, '(a)') '#!/bin/sh'
        write(u, '(a)') 'echo "$@" > "' // dir // '/sane-args.txt"'
        write(u, '(a)') 'for a in "$@"; do case "$a" in --batch=*) p="${a#--batch=}";; esac; done'
        write(u, '(a)') 'for i in 1 2; do cp "' // dir // '/page.png" "$(printf "$p" $i)"; done'
        write(u, '(a)') 'exit 7'
        close(u)
        call execute_command_line('chmod +x "' // dir // '/bin/scanimage"')
        call get_environment_variable('PATH', path)
        call set_env('PATH', dir // '/bin:' // trim(path))
        call init_opts(o)
        code = scan_cmd(args_of([character(len=512) :: 'scan', '--sane', 'fake:dev', '--source', &
            'duplex', '--mode', 'gray', '--paper', '40x57', '--dpi', '75', '-o', &
            dir // '/sane.pdf']), o)
        call set_env('PATH', trim(path))
        call check(code == 0, 'scan through scanimage')
        call read_file(dir // '/sane-args.txt', bytes, ok)
        info = bytes_text(bytes)
        call check(index(info, '-d fake:dev') > 0 .and. index(info, '--source ADF Duplex') > 0 &
            .and. index(info, '--mode Gray') > 0 .and. index(info, '--resolution 75') > 0, &
            'scanimage arguments: ' // info)
        call execute_command_line('pdfinfo "' // dir // '/sane.pdf" > "' // dir // &
            '/info.txt" 2>&1', exitstat=code)
        call read_file(dir // '/info.txt', bytes, ok)
        info = bytes_text(bytes)
        call check(index(info, 'Pages:           2') > 0, 'both feeder pages from scanimage')
    end block

    call check(size(mdns_query_packet()) == 12 + 19 + 4 + 20 + 4, 'mDNS query size')
    call mdns_parse(answer(), recs, ok)
    call check(ok .and. size(recs) == 4, 'mDNS answer records')
    found = mdns_scanners(recs)
    call check(size(found) == 1, 'one scanner from the records')
    if (size(found) == 1) call check(found(1)%url == 'http://192.168.1.9:8080/eSCL' .and. &
        found(1)%name == 'Office' .and. found(1)%model == 'Mock MFP', 'scanner URL from mDNS')

    if (failures > 0) error stop 'eSCL gate failed'
    print '(a)', 'escl: all checks passed'
contains
    function res(r) result(s)
        integer, intent(in) :: r
        character(:), allocatable :: s
        character(len=8) :: t
        write(t, '(i0)') r
        s = '<scan:DiscreteResolution><scan:XResolution>' // trim(t) // &
            '</scan:XResolution><scan:YResolution>' // trim(t) // &
            '</scan:YResolution></scan:DiscreteResolution>'
    end function res

    function args_of(list) result(a)
        character(len=*), intent(in) :: list(:)
        type(arg_list_t) :: a
        integer :: k
        allocate(a%a(size(list)))
        a%n = size(list)
        do k = 1, size(list)
            a%a(k)%s = trim(list(k))
        end do
    end function args_of

    function answer() result(p)
        !! A response with compressed names: PTR, SRV, TXT and A.
        integer(int8), allocatable :: p(:)
        integer, allocatable :: v(:)
        v = [0, 0, 132, 0, 0, 0, 0, 4, 0, 0, 0, 0]
        ! 12: _uscan._tcp.local PTR -> Office._uscan._tcp.local
        v = [v, lab('_uscan'), lab('_tcp'), lab('local'), 0, 0, 12, 0, 1, 0, 0, 0, 120, &
            0, 9, lab('Office'), 192, 12]
        ! Office... (offset 41) SRV 0 0 8080 mfp.local
        v = [v, 192, 41, 0, 33, 128, 1, 0, 0, 0, 120, 0, 12, 0, 0, 0, 0, 31, 144, &
            lab('mfp'), 192, 24]
        ! TXT rs=eSCL ty=Mock MFP
        v = [v, 192, 41, 0, 16, 128, 1, 0, 0, 0, 120, 0, 20, lab('rs=eSCL'), lab('ty=Mock MFP')]
        ! mfp.local (offset 68) A 192.168.1.9
        v = [v, 192, 68, 0, 1, 128, 1, 0, 0, 0, 120, 0, 4, 192, 168, 1, 9]
        allocate(p(size(v)))
        p = int(v - merge(256, 0, v > 127), int8)
    end function answer

    function lab(s) result(v)
        character(*), intent(in) :: s
        integer, allocatable :: v(:)
        integer :: i
        v = [len(s), (ichar(s(i:i)), i = 1, len(s))]
    end function lab

    function scratch_dir(name) result(d)
        character(*), intent(in) :: name
        character(:), allocatable :: d
        integer :: l
        call get_environment_variable('TMPDIR', length=l)
        if (l > 0) then
            allocate(character(len=l) :: d)
            call get_environment_variable('TMPDIR', d)
        else
            d = '/tmp'
        end if
        d = d // '/fortscan-test-' // name
        call execute_command_line('rm -rf "' // d // '" && mkdir -p "' // d // '"')
    end function scratch_dir

    subroutine check(cond, what)
        logical, intent(in) :: cond
        character(*), intent(in) :: what
        if (.not. cond) then
            print '(2a)', 'FAIL: ', what
            failures = failures + 1
        end if
    end subroutine check
end program test_escl
