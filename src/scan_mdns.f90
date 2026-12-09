module scan_mdns
    !! Discovery of eSCL scanners by multicast DNS service discovery
    !! (RFC 6762/6763): a PTR query for _uscan._tcp and _uscans._tcp goes to
    !! 224.0.0.251:5353 from an ephemeral port, and the unicast answers
    !! (PTR, SRV, TXT and A records) give the scanner URLs.
    use iso_fortran_env, only: int8, int64
    use iso_c_binding, only: c_int, c_int16_t, c_int32_t, c_long, c_size_t, c_char, &
        c_null_char, c_sizeof
    implicit none
    private
    public :: mdns_record_t, mdns_scanner_t, mdns_query_packet, mdns_parse, mdns_scanners, &
        mdns_discover

    integer, parameter :: T_A = 1, T_PTR = 12, T_TXT = 16, T_SRV = 33

    type :: mdns_record_t
        character(:), allocatable :: name, target, txt
        integer :: rtype = 0, port = 0
        integer :: addr(4) = 0
    end type mdns_record_t

    type :: mdns_scanner_t
        character(:), allocatable :: name, url, model
    end type mdns_scanner_t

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

    type, bind(C) :: pollfd_t
        integer(c_int) :: fd
        integer(c_int16_t) :: events, revents
    end type pollfd_t

    interface
        integer(c_int) function c_socket(d, t, p) bind(C, name='socket')
            import :: c_int
            integer(c_int), value :: d, t, p
        end function c_socket
        integer(c_long) function c_sendto(fd, b, n, f, a, al) bind(C, name='sendto')
            import :: c_int, c_long, c_size_t, sockaddr_in_t, int8
            integer(c_int), value :: fd, f, al
            integer(int8), intent(in) :: b(*)
            integer(c_size_t), value :: n
            type(sockaddr_in_t), intent(in) :: a
        end function c_sendto
        integer(c_long) function c_recv(fd, b, n, f) bind(C, name='recv')
            import :: c_int, c_long, c_size_t, int8
            integer(c_int), value :: fd, f
            integer(int8), intent(out) :: b(*)
            integer(c_size_t), value :: n
        end function c_recv
        integer(c_int) function c_poll(p, n, t) bind(C, name='poll')
            import :: c_int, pollfd_t, c_long
            type(pollfd_t), intent(inout) :: p
            integer(c_long), value :: n
            integer(c_int), value :: t
        end function c_poll
        integer(c_int) function c_close(fd) bind(C, name='close')
            import :: c_int
            integer(c_int), value :: fd
        end function c_close
        integer(c_int16_t) function c_htons(x) bind(C, name='htons')
            import :: c_int16_t
            integer(c_int16_t), value :: x
        end function c_htons
        integer(c_int32_t) function c_htonl(x) bind(C, name='htonl')
            import :: c_int32_t
            integer(c_int32_t), value :: x
        end function c_htonl
    end interface

contains

    function mdns_query_packet() result(p)
        !! One query with two PTR questions, unicast responses requested.
        integer(int8), allocatable :: p(:)
        integer, allocatable :: v(:)
        v = [0, 0, 0, 0, 0, 2, 0, 0, 0, 0, 0, 0]
        v = [v, labels('_uscan._tcp.local'), 0, 0, T_PTR, 128, 1]
        v = [v, labels('_uscans._tcp.local'), 0, 0, T_PTR, 128, 1]
        p = to_bytes(v)
    end function mdns_query_packet

    function labels(name) result(v)
        !! Length-prefixed labels of a dotted name, without the final 0.
        character(*), intent(in) :: name
        integer, allocatable :: v(:)
        integer :: s, e, i
        allocate(v(0))
        s = 1
        do while (s <= len(name))
            e = index(name(s:), '.')
            if (e == 0) then
                e = len(name) + 1
            else
                e = s + e - 1
            end if
            v = [v, e - s, (ichar(name(i:i)), i = s, e - 1)]
            s = e + 1
        end do
    end function labels

    function to_bytes(v) result(b)
        integer, intent(in) :: v(:)
        integer(int8), allocatable :: b(:)
        integer :: i
        allocate(b(size(v)))
        do i = 1, size(v)
            b(i) = int(iand(v(i), 255) - merge(256, 0, iand(v(i), 255) > 127), int8)
        end do
    end function to_bytes

    subroutine mdns_parse(pkt, recs, ok)
        !! Answer, authority and additional records of one DNS message.
        integer(int8), intent(in) :: pkt(:)
        type(mdns_record_t), allocatable, intent(inout) :: recs(:)
        logical, intent(out) :: ok
        integer :: p, qd, total, k, rtype, rdlen, n
        type(mdns_record_t) :: r
        character(:), allocatable :: name
        ok = .false.
        if (.not. allocated(recs)) allocate(recs(0))
        n = size(pkt)
        if (n < 12) return
        qd = u16(5)
        total = u16(7) + u16(9) + u16(11)
        p = 13
        do k = 1, qd
            call read_name(p, name, ok)
            if (.not. ok) return
            p = p + 4
        end do
        do k = 1, total
            ok = .false.
            call read_name(p, name, ok)
            if (.not. ok) return
            ok = .false.
            if (p + 9 > n) return
            rtype = u16(p)
            rdlen = u16(p + 8)
            p = p + 10
            if (p + rdlen - 1 > n) return
            r = mdns_record_t()
            r%name = name
            r%rtype = rtype
            r%target = ''
            r%txt = ''
            select case (rtype)
            case (T_PTR)
                block
                    integer :: q
                    q = p
                    call read_name(q, r%target, ok)
                    if (.not. ok) return
                end block
            case (T_SRV)
                if (rdlen < 7) return
                r%port = u16(p + 4)
                block
                    integer :: q
                    q = p + 6
                    call read_name(q, r%target, ok)
                    if (.not. ok) return
                end block
            case (T_TXT)
                r%txt = txt_of(p, rdlen)
            case (T_A)
                if (rdlen /= 4) return
                r%addr = [u8(p), u8(p + 1), u8(p + 2), u8(p + 3)]
            end select
            recs = [recs, r]
            p = p + rdlen
        end do
        ok = .true.
    contains
        integer function u8(i)
            integer, intent(in) :: i
            u8 = iand(int(pkt(i)), 255)
        end function u8
        integer function u16(i)
            integer, intent(in) :: i
            u16 = 256 * u8(i) + u8(i + 1)
        end function u16
        subroutine read_name(pos, out, good)
            !! A possibly compressed name at pos; pos moves behind it.
            integer, intent(inout) :: pos
            character(:), allocatable, intent(out) :: out
            logical, intent(out) :: good
            integer :: q, l, jumps, i
            logical :: jumped
            out = ''
            good = .false.
            q = pos
            jumps = 0
            jumped = .false.
            do
                if (q > n) return
                l = u8(q)
                if (l == 0) then
                    if (.not. jumped) pos = q + 1
                    exit
                else if (iand(l, 192) == 192) then
                    if (q + 1 > n) return
                    if (.not. jumped) pos = q + 2
                    jumped = .true.
                    jumps = jumps + 1
                    if (jumps > 32) return
                    q = 256 * iand(l, 63) + u8(q + 1) + 1
                else
                    if (q + l > n) return
                    if (len(out) > 0) out = out // '.'
                    do i = 1, l
                        out = out // achar(u8(q + i))
                    end do
                    q = q + l + 1
                end if
            end do
            good = .true.
        end subroutine read_name
        function txt_of(start, length) result(t)
            !! key=value strings joined by newlines.
            integer, intent(in) :: start, length
            character(:), allocatable :: t
            integer :: q, l, i
            t = ''
            q = start
            do while (q < start + length)
                l = u8(q)
                do i = 1, l
                    if (q + i > n) exit
                    t = t // achar(u8(q + i))
                end do
                t = t // achar(10)
                q = q + l + 1
            end do
        end function txt_of
    end subroutine mdns_parse

    function mdns_scanners(recs) result(list)
        !! Scanner URLs from collected records: PTR instance -> SRV host and
        !! port -> A address, with the TXT rs path and ty model.
        type(mdns_record_t), intent(in) :: recs(:)
        type(mdns_scanner_t), allocatable :: list(:)
        type(mdns_scanner_t) :: s
        character(:), allocatable :: inst, host, rs, scheme, addr, url
        integer :: k, j, port
        logical :: secure
        allocate(list(0))
        do k = 1, size(recs)
            if (recs(k)%rtype /= T_PTR) cycle
            secure = index(recs(k)%name, '_uscans._tcp') == 1
            if (.not. secure .and. index(recs(k)%name, '_uscan._tcp') /= 1) cycle
            inst = recs(k)%target
            host = ''
            port = 0
            rs = 'eSCL'
            s%model = ''
            do j = 1, size(recs)
                if (recs(j)%name /= inst) cycle
                if (recs(j)%rtype == T_SRV) then
                    host = recs(j)%target
                    port = recs(j)%port
                else if (recs(j)%rtype == T_TXT) then
                    if (index(recs(j)%txt, 'rs=') == 1 .or. &
                        index(recs(j)%txt, achar(10) // 'rs=') > 0) rs = txt_value(recs(j)%txt, 'rs')
                    s%model = txt_value(recs(j)%txt, 'ty')
                end if
            end do
            if (len(host) == 0) cycle
            addr = host
            do j = 1, size(recs)
                if (recs(j)%rtype == T_A .and. recs(j)%name == host) then
                    addr = dotted(recs(j)%addr)
                    exit
                end if
            end do
            scheme = merge('https', 'http ', secure)
            url = trim(scheme) // '://' // addr // ':' // itoa(port)
            if (len(rs) > 0) url = url // '/' // rs
            if (any_url(list, url)) cycle
            s%name = inst(1:max(0, index(inst, '._uscan') - 1))
            s%url = url
            list = [list, s]
        end do
    contains
        logical function any_url(l, u)
            type(mdns_scanner_t), intent(in) :: l(:)
            character(*), intent(in) :: u
            integer :: i
            any_url = .false.
            do i = 1, size(l)
                if (l(i)%url == u) any_url = .true.
            end do
        end function any_url
    end function mdns_scanners

    function txt_value(txt, key) result(v)
        character(*), intent(in) :: txt, key
        character(:), allocatable :: v
        integer :: p, e
        v = ''
        if (index(txt, key // '=') == 1) then
            p = 1
        else
            p = index(txt, achar(10) // key // '=')
            if (p == 0) return
            p = p + 1
        end if
        p = p + len(key) + 1
        e = index(txt(p:), achar(10))
        if (e == 0) then
            v = txt(p:)
        else
            v = txt(p:p + e - 2)
        end if
        do while (len(v) > 0)
            if (v(1:1) /= '/') exit
            v = v(2:)
        end do
    end function txt_value

    subroutine mdns_discover(seconds, list, error)
        !! Sends the query twice and collects answers for `seconds`.
        real, intent(in) :: seconds
        type(mdns_scanner_t), allocatable, intent(out) :: list(:)
        character(:), allocatable, intent(out) :: error
        type(sockaddr_in_t) :: a
        type(pollfd_t) :: pfd
        type(mdns_record_t), allocatable :: recs(:)
        integer(int8), allocatable :: q(:)
        integer(int8) :: buf(9000)
        integer(c_int) :: fd, rc
        integer(c_long) :: k
        integer(int64) :: t0, t1, rate
        real :: elapsed
        logical :: resent
        logical :: ok
        error = ''
        allocate(recs(0), list(0))
        fd = c_socket(2_c_int, 2_c_int, 0_c_int)
        if (fd < 0) then
            error = 'cannot open a UDP socket'
            return
        end if
        a%port = c_htons(5353_c_int16_t)
        a%addr = c_htonl(int(z'E00000FB', c_int32_t))
        q = mdns_query_packet()
        k = c_sendto(fd, q, int(size(q), c_size_t), 0_c_int, a, int(c_sizeof(a), c_int))
        if (k < 0) then
            error = 'cannot send the multicast query (no network route?)'
            rc = c_close(fd)
            return
        end if
        call system_clock(t0, rate)
        resent = .false.
        do
            call system_clock(t1)
            elapsed = real(t1 - t0) / real(rate)
            if (elapsed >= seconds) exit
            if (.not. resent .and. elapsed > 0.5) then
                ! A second query catches responders that missed the first.
                k = c_sendto(fd, q, int(size(q), c_size_t), 0_c_int, a, int(c_sizeof(a), c_int))
                resent = .true.
            end if
            pfd%fd = fd
            pfd%events = 1_c_int16_t
            pfd%revents = 0_c_int16_t
            rc = c_poll(pfd, 1_c_long, 100_c_int)
            if (rc > 0) then
                k = c_recv(fd, buf, int(size(buf), c_size_t), 0_c_int)
                if (k > 0) call mdns_parse(buf(1:k), recs, ok)
            end if
        end do
        rc = c_close(fd)
        list = mdns_scanners(recs)
    end subroutine mdns_discover

    function dotted(a) result(s)
        integer, intent(in) :: a(4)
        character(:), allocatable :: s
        s = itoa(a(1)) // '.' // itoa(a(2)) // '.' // itoa(a(3)) // '.' // itoa(a(4))
    end function dotted

    function itoa(n) result(s)
        integer, intent(in) :: n
        character(:), allocatable :: s
        character(len=16) :: b
        write(b, '(i0)') n
        s = trim(b)
    end function itoa
end module scan_mdns
