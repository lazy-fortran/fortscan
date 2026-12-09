module scan_escl
    !! eSCL (AirScan) scanner client: capabilities, scan settings, and a
    !! scan job that collects its pages from NextDocument, retrying while
    !! the scanner is busy or warming up.
    use iso_c_binding, only: c_int
    use scan_http, only: http_response_t, http_call
    implicit none
    private
    public :: escl_source_t, escl_caps_t, escl_job_t, escl_page_t
    public :: escl_base_url, escl_parse_caps, escl_get_caps, escl_settings_xml, escl_scan, &
        escl_resolve, xml_element, xml_values

    type :: str_t
        character(:), allocatable :: s
    end type str_t

    type :: escl_source_t
        !! One input: Platen, Feeder (simplex) or Feeder with duplex. Sizes
        !! are in 1/300 inch.
        character(:), allocatable :: name
        integer :: max_width = 0, max_height = 0
        integer, allocatable :: resolutions(:)
        type(str_t), allocatable :: color_modes(:), formats(:)
    end type escl_source_t

    type :: escl_caps_t
        character(:), allocatable :: make_model, uuid
        type(escl_source_t), allocatable :: sources(:)
        logical :: duplex = .false.
    end type escl_caps_t

    type :: escl_job_t
        character(:), allocatable :: source, color_mode, format, intent
        logical :: duplex = .false.
        integer :: resolution = 300
        integer :: width = 2480, height = 3508, x_offset = 0, y_offset = 0
    end type escl_job_t

    type :: escl_page_t
        character(:), allocatable :: bytes, content_type
    end type escl_page_t

    interface
        integer(c_int) function c_usleep(us) bind(C, name='usleep')
            import :: c_int
            integer(c_int), value :: us
        end function c_usleep
    end interface

contains

    function escl_base_url(uri) result(base)
        !! http://host[:port]/eSCL from a host, a host:port, or a full URL;
        !! no trailing slash.
        character(*), intent(in) :: uri
        character(:), allocatable :: base
        integer :: s
        base = trim(adjustl(uri))
        if (index(base, '://') == 0) base = 'http://' // base
        do while (base(len(base):len(base)) == '/')
            base = base(1:len(base) - 1)
        end do
        s = index(base, '://') + 3
        if (index(base(s:), '/') == 0) base = base // '/eSCL'
    end function escl_base_url

    function escl_resolve(base, location) result(url)
        !! A Location header (absolute URL or absolute path) against base.
        character(*), intent(in) :: base, location
        character(:), allocatable :: url
        integer :: s, slash
        if (index(location, '://') > 0) then
            url = location
            return
        end if
        s = index(base, '://') + 3
        slash = index(base(s:), '/')
        if (slash == 0) then
            url = base // location
        else if (len(location) > 0 .and. location(1:1) == '/') then
            url = base(1:s + slash - 2) // location
        else
            url = base // '/' // location
        end if
    end function escl_resolve

    subroutine xml_element(xml, name, from, content, after)
        !! Content of the first element with local name `name` (any
        !! namespace prefix) starting at or after `from`; after is 0 when
        !! there is none, else the position behind its end tag.
        character(*), intent(in) :: xml, name
        integer, intent(in) :: from
        character(:), allocatable, intent(out) :: content
        integer, intent(out) :: after
        integer :: p, q, e, k
        character(:), allocatable :: tag
        content = ''
        after = 0
        p = max(1, from)
        do
            q = index(xml(p:), '<')
            if (q == 0) return
            p = p + q
            if (p > len(xml)) return
            if (xml(p:p) == '/' .or. xml(p:p) == '?' .or. xml(p:p) == '!') cycle
            e = p
            do while (e <= len(xml))
                if (xml(e:e) == ' ' .or. xml(e:e) == '>' .or. xml(e:e) == '/' .or. &
                    xml(e:e) == achar(9) .or. xml(e:e) == achar(10) .or. xml(e:e) == achar(13)) exit
                e = e + 1
            end do
            tag = xml(p:e - 1)
            k = index(tag, ':')
            if (tag(k + 1:) /= name) cycle
            q = index(xml(e:), '>')
            if (q == 0) return
            q = e + q - 1
            if (xml(q - 1:q - 1) == '/') then
                after = q + 1
                return
            end if
            call end_tag(q + 1)
            return
        end do
    contains
        subroutine end_tag(start)
            integer, intent(in) :: start
            integer :: r, f, c
            character(:), allocatable :: t
            r = start
            do
                f = index(xml(r:), '</')
                if (f == 0) return
                f = r + f + 1
                c = index(xml(f:), '>')
                if (c == 0) return
                t = trim(xml(f:f + c - 2))
                if (t(index(t, ':') + 1:) == name) then
                    content = xml(start:f - 3)
                    after = f + c
                    return
                end if
                r = f
            end do
        end subroutine end_tag
    end subroutine xml_element

    function xml_values(xml, name) result(v)
        !! Contents of every element with local name `name`.
        character(*), intent(in) :: xml, name
        type(str_t), allocatable :: v(:)
        character(:), allocatable :: c
        integer :: p, after
        allocate(v(0))
        p = 1
        do
            call xml_element(xml, name, p, c, after)
            if (after == 0) exit
            v = [v, str_t(trim(adjustl(c)))]
            p = after
        end do
    end function xml_values

    subroutine escl_parse_caps(xml, caps, ok)
        character(*), intent(in) :: xml
        type(escl_caps_t), intent(out) :: caps
        logical, intent(out) :: ok
        character(:), allocatable :: c, adf
        integer :: after
        type(str_t), allocatable :: opts(:)
        integer :: k
        allocate(caps%sources(0))
        call xml_element(xml, 'ScannerCapabilities', 1, c, after)
        ok = after > 0
        if (.not. ok) return
        call xml_element(xml, 'MakeAndModel', 1, c, after)
        caps%make_model = trim(adjustl(c))
        call xml_element(xml, 'UUID', 1, c, after)
        caps%uuid = trim(adjustl(c))
        call xml_element(xml, 'PlatenInputCaps', 1, c, after)
        if (after > 0) caps%sources = [caps%sources, source_of('Platen', c)]
        call xml_element(xml, 'Adf', 1, adf, after)
        if (after > 0) then
            call xml_element(adf, 'AdfSimplexInputCaps', 1, c, after)
            if (after > 0) caps%sources = [caps%sources, source_of('Feeder', c)]
            call xml_element(adf, 'AdfDuplexInputCaps', 1, c, after)
            if (after > 0) then
                caps%sources = [caps%sources, source_of('Duplex', c)]
                caps%duplex = .true.
            end if
            opts = xml_values(adf, 'AdfOption')
            do k = 1, size(opts)
                if (opts(k)%s == 'Duplex') caps%duplex = .true.
            end do
        end if
    end subroutine escl_parse_caps

    function source_of(name, xml) result(s)
        character(*), intent(in) :: name, xml
        type(escl_source_t) :: s
        type(str_t), allocatable :: v(:), f2(:)
        integer :: k, ios
        s%name = name
        s%max_width = int_value(xml, 'MaxWidth')
        s%max_height = int_value(xml, 'MaxHeight')
        v = xml_values(xml, 'XResolution')
        allocate(s%resolutions(size(v)))
        do k = 1, size(v)
            read(v(k)%s, *, iostat=ios) s%resolutions(k)
            if (ios /= 0) s%resolutions(k) = 0
        end do
        s%color_modes = xml_values(xml, 'ColorMode')
        s%formats = xml_values(xml, 'DocumentFormatExt')
        f2 = xml_values(xml, 'DocumentFormat')
        do k = 1, size(f2)
            if (.not. has(s%formats, f2(k)%s)) s%formats = [s%formats, f2(k)]
        end do
    end function source_of

    logical function has(list, s)
        type(str_t), intent(in) :: list(:)
        character(*), intent(in) :: s
        integer :: k
        has = .false.
        do k = 1, size(list)
            if (list(k)%s == s) has = .true.
        end do
    end function has

    integer function int_value(xml, name) result(v)
        character(*), intent(in) :: xml, name
        character(:), allocatable :: c
        integer :: after, ios
        v = 0
        call xml_element(xml, name, 1, c, after)
        if (after == 0) return
        read(c, *, iostat=ios) v
        if (ios /= 0) v = 0
    end function int_value

    subroutine escl_get_caps(base, caps, error)
        character(*), intent(in) :: base
        type(escl_caps_t), intent(out) :: caps
        character(:), allocatable, intent(out) :: error
        type(http_response_t) :: r
        logical :: ok
        error = ''
        call http_call('GET', base // '/ScannerCapabilities', r, timeout_ms=10000)
        if (len(r%error) > 0) then
            error = r%error
        else if (r%code /= 200) then
            error = 'ScannerCapabilities answered HTTP ' // itoa(r%code)
        else
            call escl_parse_caps(r%body, caps, ok)
            if (.not. ok) error = 'ScannerCapabilities is not eSCL XML'
        end if
    end subroutine escl_get_caps

    function escl_settings_xml(job) result(x)
        type(escl_job_t), intent(in) :: job
        character(:), allocatable :: x
        character(len=1), parameter :: nl = achar(10)
        x = '<?xml version="1.0" encoding="UTF-8"?>' // nl // &
            '<scan:ScanSettings xmlns:scan="http://schemas.hp.com/imaging/escl/2011/05/03" ' // &
            'xmlns:pwg="http://www.pwg.org/schemas/2010/12/sm">' // nl // &
            '  <pwg:Version>2.0</pwg:Version>' // nl // &
            '  <pwg:ScanRegions><pwg:ScanRegion>' // &
            '<pwg:Height>' // itoa(job%height) // '</pwg:Height>' // &
            '<pwg:ContentRegionUnits>escl:ThreeHundredthsOfInches</pwg:ContentRegionUnits>' // &
            '<pwg:Width>' // itoa(job%width) // '</pwg:Width>' // &
            '<pwg:XOffset>' // itoa(job%x_offset) // '</pwg:XOffset>' // &
            '<pwg:YOffset>' // itoa(job%y_offset) // '</pwg:YOffset>' // &
            '</pwg:ScanRegion></pwg:ScanRegions>' // nl // &
            '  <pwg:InputSource>' // job%source // '</pwg:InputSource>' // nl
        if (job%source == 'Feeder') x = x // '  <scan:Duplex>' // &
            trim(merge('true ', 'false', job%duplex)) // '</scan:Duplex>' // nl
        x = x // '  <scan:ColorMode>' // job%color_mode // '</scan:ColorMode>' // nl // &
            '  <scan:XResolution>' // itoa(job%resolution) // '</scan:XResolution>' // nl // &
            '  <scan:YResolution>' // itoa(job%resolution) // '</scan:YResolution>' // nl // &
            '  <pwg:DocumentFormat>' // job%format // '</pwg:DocumentFormat>' // nl // &
            '  <scan:DocumentFormatExt>' // job%format // '</scan:DocumentFormatExt>' // nl // &
            '  <scan:Intent>' // job%intent // '</scan:Intent>' // nl // &
            '</scan:ScanSettings>' // nl
    end function escl_settings_xml

    subroutine escl_scan(base, job, pages, error, retry_ms, max_retries, verbose)
        !! Runs one scan job and returns its pages. Busy (503) answers to the
        !! job request and to NextDocument are retried every retry_ms, at
        !! most max_retries times in a row; 404 or 410 from NextDocument ends
        !! the job. A platen job ends after its one page.
        character(*), intent(in) :: base
        type(escl_job_t), intent(in) :: job
        type(escl_page_t), allocatable, intent(out) :: pages(:)
        character(:), allocatable, intent(out) :: error
        integer, intent(in) :: retry_ms, max_retries
        logical, intent(in), optional :: verbose
        type(http_response_t) :: r
        character(:), allocatable :: job_url
        integer :: tries, rc
        logical :: talk
        talk = .false.
        if (present(verbose)) talk = verbose
        allocate(pages(0))
        error = ''
        tries = 0
        do
            call http_call('POST', base // '/ScanJobs', r, escl_settings_xml(job), 'text/xml')
            if (len(r%error) > 0) then
                error = r%error
                return
            end if
            if (r%code == 201) exit
            if (r%code /= 503 .or. tries >= max_retries) then
                error = 'the scanner refused the job: HTTP ' // itoa(r%code)
                if (r%code == 409) error = error // ' (no paper in the feeder, or a conflict)'
                return
            end if
            tries = tries + 1
            if (talk) print '(a)', 'scanner busy, waiting'
            rc = c_usleep(int(retry_ms, c_int) * 1000_c_int)
        end do
        if (len(r%location) == 0) then
            error = 'the scanner created a job without a Location'
            return
        end if
        job_url = escl_resolve(base, r%location)
        if (talk) print '(2a)', 'job ', job_url
        tries = 0
        do
            call http_call('GET', job_url // '/NextDocument', r, timeout_ms=120000)
            if (len(r%error) > 0) then
                error = r%error
                exit
            end if
            if (r%code == 200 .and. len(r%body) == 0) then
                error = 'the scanner sent an empty page (job cancelled at the device?)'
                exit
            else if (r%code == 200) then
                pages = [pages, escl_page_t(r%body, r%content_type)]
                if (talk) print '(a, i0, a, i0, a)', 'page ', size(pages), ': ', &
                    len(r%body) / 1024, ' KiB'
                tries = 0
                if (job%source == 'Platen') exit
            else if (r%code == 404 .or. r%code == 410) then
                exit
            else if (r%code == 503 .and. tries < max_retries) then
                tries = tries + 1
                rc = c_usleep(int(retry_ms, c_int) * 1000_c_int)
            else
                error = 'NextDocument answered HTTP ' // itoa(r%code)
                exit
            end if
        end do
        if (size(pages) == 0 .and. len(error) == 0) then
            error = 'the scanner delivered no page'
            if (r%code == 410) error = 'the scanner cancelled the job; check its display'
        end if
        ! Done with the job; scanners that keep finished jobs may refuse this.
        call http_call('DELETE', job_url, r, timeout_ms=5000)
    end subroutine escl_scan

    function itoa(n) result(s)
        integer, intent(in) :: n
        character(:), allocatable :: s
        character(len=16) :: b
        write(b, '(i0)') n
        s = trim(b)
    end function itoa
end module scan_escl
