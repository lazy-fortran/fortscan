module scan_commands
    !! The scan, caps and discover commands.
    use iso_fortran_env, only: int8, input_unit
    use fortstd_status, only: status_t
    use fortstd_system, only: folder_create
    use scan_cli, only: arg_list_t, common_opts_t, parse_common, report, temp_dir, &
        finish_document, new_document
    use scan_document, only: document_t, doc_add
    use scan_image, only: decode_page, load_page
    use scan_process, only: paper_pixels, MODE_GRAY, MODE_BW
    use scan_escl, only: escl_caps_t, escl_job_t, escl_page_t, escl_base_url, escl_get_caps, &
        escl_scan
    use scan_mdns, only: mdns_scanner_t, mdns_discover
    use scan_sane, only: sane_scan
    use scan_http, only: set_scratch
    use scan_bytes, only: write_file, text_bytes
    implicit none
    private
    public :: scan_cmd, caps_cmd, discover_cmd

contains

    integer function scan_cmd(args, o) result(code)
        type(arg_list_t), intent(in) :: args
        type(common_opts_t), intent(inout) :: o
        type(document_t) :: doc
        type(escl_caps_t) :: caps
        type(escl_job_t) :: job
        type(escl_page_t), allocatable :: pages(:)
        character(:), allocatable :: error, scanner, source, raw_dir, base, sane_dev, v
        character(len=:), allocatable :: files(:)
        character(len=8) :: answer
        integer(int8), allocatable :: rgb(:, :, :)
        integer :: k, used, ios, resolution, platen_pages, sheet, j
        real :: dpi
        logical :: ok, use_sane
        code = 1
        scanner = ''
        source = 'platen'
        raw_dir = ''
        sane_dev = ''
        use_sane = .false.
        resolution = 0
        platen_pages = 1
        k = 2
        do while (k <= args%n)
            call parse_common(args, k, o, used, error)
            if (len(error) > 0) then
                call report('scan', error)
                return
            end if
            if (used == 0) then
                v = ''
                if (k < args%n) v = args%a(k + 1)%s
                used = 2
                select case (args%a(k)%s)
                case ('--scanner')
                    scanner = v
                case ('--sane')
                    use_sane = .true.
                    sane_dev = v
                case ('--source')
                    source = v
                case ('--resolution')
                    read(v, *, iostat=ios) resolution
                    if (ios /= 0) resolution = -1
                case ('--pages')
                    read(v, *, iostat=ios) platen_pages
                    if (ios /= 0) platen_pages = -1
                case ('--save-raw')
                    raw_dir = v
                case default
                    call report('scan', 'unknown argument ' // args%a(k)%s)
                    return
                end select
                if (k == args%n) then
                    call report('scan', args%a(k)%s // ' needs a value')
                    return
                end if
            end if
            k = k + used
        end do
        if (len(o%output) == 0 .or. (len(scanner) == 0 .and. .not. use_sane)) then
            call report('scan', 'give --scanner URI (or --sane DEVICE) and -o OUT.pdf')
            return
        end if
        if (resolution < 0 .or. platen_pages < 1) then
            call report('scan', 'bad --resolution or --pages')
            return
        end if
        if (resolution == 0) resolution = nint(o%dpi)
        if (source /= 'platen' .and. source /= 'adf' .and. source /= 'duplex') then
            call report('scan', 'source is platen, adf or duplex')
            return
        end if
        call new_document(doc, o)
        call set_scratch(temp_dir())

        if (use_sane) then
            select case (source)
            case ('adf')
                v = 'ADF'
            case ('duplex')
                v = 'ADF Duplex'
            case default
                v = ''
            end select
            call sane_scan(sane_dev, v, resolution, o%edit%mode == MODE_GRAY .or. &
                o%edit%mode == MODE_BW, temp_dir(), files, error)
            if (len(error) > 0) then
                call report('scan', error)
                return
            end if
            do j = 1, size(files)
                call load_page(trim(files(j)), rgb, dpi, ok)
                if (.not. ok) then
                    call report('scan', 'cannot read ' // trim(files(j)))
                    return
                end if
                call doc_add(doc, rgb, real(resolution), 'sane')
            end do
            code = finish_document(doc, o, 'scan')
            return
        end if

        base = escl_base_url(scanner)
        call escl_get_caps(base, caps, error)
        if (len(error) > 0) then
            call report('scan', base // ': ' // error)
            return
        end if
        if (o%verbose) print '(2a)', 'scanner: ', caps%make_model
        call job_for(caps, source, resolution, o, job, error)
        if (len(error) > 0) then
            call report('scan', error)
            return
        end if
        if (source /= 'platen') platen_pages = 1
        do sheet = 1, platen_pages
            if (sheet > 1) then
                write(*, '(a, i0, a)', advance='no') 'place page ', sheet, &
                    ' on the glass and press Enter: '
                read(input_unit, '(a)', iostat=ios) answer
            end if
            call escl_scan(base, job, pages, error, 1000, 60, o%verbose)
            if (len(error) > 0) then
                call report('scan', error)
                return
            end if
            do j = 1, size(pages)
                if (len(raw_dir) > 0) call save_raw(raw_dir, doc%n + 1, pages(j))
                call decode_page(text_bytes(pages(j)%bytes), rgb, dpi, ok)
                if (.not. ok) then
                    call report('scan', 'the scanner sent an image fortscan cannot decode (' // &
                        pages(j)%content_type // ')')
                    return
                end if
                call doc_add(doc, rgb, real(job%resolution), 'escl')
            end do
        end do
        code = finish_document(doc, o, 'scan')
    end function scan_cmd

    subroutine job_for(caps, source, resolution, o, job, error)
        !! Scan settings the scanner offers: the source, the nearest
        !! resolution not below the requested one, colour or grey, JPEG or
        !! PNG, and the paper size clipped to the scan area.
        type(escl_caps_t), intent(in) :: caps
        character(*), intent(in) :: source
        integer, intent(in) :: resolution
        type(common_opts_t), intent(in) :: o
        type(escl_job_t), intent(out) :: job
        character(:), allocatable, intent(out) :: error
        integer :: k, s, best, w, h
        character(:), allocatable :: want
        error = ''
        select case (source)
        case ('adf')
            want = 'Feeder'
        case ('duplex')
            want = 'Duplex'
        case default
            want = 'Platen'
        end select
        s = 0
        do k = 1, size(caps%sources)
            if (caps%sources(k)%name == want) s = k
        end do
        if (s == 0 .and. want == 'Duplex' .and. caps%duplex) then
            do k = 1, size(caps%sources)
                if (caps%sources(k)%name == 'Feeder') s = k
            end do
        end if
        if (s == 0) then
            error = caps%make_model // ' has no ' // source // ' input'
            return
        end if
        job%source = want
        if (want /= 'Platen') job%source = 'Feeder'
        job%duplex = want == 'Duplex'
        job%intent = 'Document'
        best = 0
        do k = 1, size(caps%sources(s)%resolutions)
            associate (r => caps%sources(s)%resolutions(k))
                if (r >= resolution .and. (best == 0 .or. r < best)) best = r
            end associate
        end do
        if (best == 0 .and. size(caps%sources(s)%resolutions) > 0) &
            best = maxval(caps%sources(s)%resolutions)
        if (best == 0) best = resolution
        job%resolution = best
        job%color_mode = 'RGB24'
        if (o%edit%mode == MODE_GRAY .or. o%edit%mode == MODE_BW) then
            do k = 1, size(caps%sources(s)%color_modes)
                if (caps%sources(s)%color_modes(k)%s == 'Grayscale8') job%color_mode = 'Grayscale8'
            end do
        end if
        job%format = 'image/jpeg'
        do k = 1, size(caps%sources(s)%formats)
            if (caps%sources(s)%formats(k)%s == 'image/png' .and. o%edit%mode == MODE_BW) &
                job%format = 'image/png'
        end do
        call paper_pixels(o%paper, 300.0, w, h)
        job%width = w
        job%height = h
        if (caps%sources(s)%max_width > 0) job%width = min(w, caps%sources(s)%max_width)
        if (caps%sources(s)%max_height > 0) job%height = min(h, caps%sources(s)%max_height)
    end subroutine job_for

    subroutine save_raw(dir, k, page)
        character(*), intent(in) :: dir
        integer, intent(in) :: k
        type(escl_page_t), intent(in) :: page
        character(len=512) :: name
        logical :: ok
        type(status_t) :: status
        call folder_create(dir, status, parents=.true.)
        if (index(page%content_type, 'png') > 0) then
            write(name, '(a, i4.4, a)') dir // '/page-', k, '.png'
        else
            write(name, '(a, i4.4, a)') dir // '/page-', k, '.jpg'
        end if
        call write_file(trim(name), text_bytes(page%bytes), ok)
    end subroutine save_raw

    integer function caps_cmd(args, o) result(code)
        type(arg_list_t), intent(in) :: args
        type(common_opts_t), intent(inout) :: o
        type(escl_caps_t) :: caps
        character(:), allocatable :: error, base
        integer :: k, j
        code = 1
        base = ''
        do k = 2, args%n - 1
            if (args%a(k)%s == '--scanner') base = escl_base_url(args%a(k + 1)%s)
        end do
        if (len(base) == 0) then
            call report('caps', 'give --scanner URI')
            return
        end if
        call set_scratch(temp_dir())
        call escl_get_caps(base, caps, error)
        if (len(error) > 0) then
            call report('caps', base // ': ' // error)
            return
        end if
        print '(2a)', 'scanner:   ', caps%make_model
        print '(2a)', 'url:       ', base
        do k = 1, size(caps%sources)
            associate (s => caps%sources(k))
                print '(a, a, a, f0.1, a, f0.1, a)', 'source:    ', s%name, '  max ', &
                    s%max_width * 25.4 / 300.0, ' x ', s%max_height * 25.4 / 300.0, ' mm'
                write(*, '(a)', advance='no') '  dpi:    '
                do j = 1, size(s%resolutions)
                    write(*, '(1x, i0)', advance='no') s%resolutions(j)
                end do
                write(*, '(a)') ''
                write(*, '(a)', advance='no') '  modes:  '
                do j = 1, size(s%color_modes)
                    write(*, '(2a)', advance='no') ' ', s%color_modes(j)%s
                end do
                write(*, '(a)') ''
                write(*, '(a)', advance='no') '  formats:'
                do j = 1, size(s%formats)
                    write(*, '(2a)', advance='no') ' ', s%formats(j)%s
                end do
                write(*, '(a)') ''
            end associate
        end do
        if (o%verbose) print '(a)', ''
        code = 0
    end function caps_cmd

    integer function discover_cmd(args, o) result(code)
        type(arg_list_t), intent(in) :: args
        type(common_opts_t), intent(inout) :: o
        type(mdns_scanner_t), allocatable :: list(:)
        character(:), allocatable :: error
        real :: seconds
        integer :: k, ios
        code = 1
        seconds = 2.0
        do k = 2, args%n - 1
            if (args%a(k)%s == '--timeout') then
                read(args%a(k + 1)%s, *, iostat=ios) seconds
                if (ios /= 0) seconds = 2.0
            end if
        end do
        call mdns_discover(seconds, list, error)
        if (len(error) > 0) then
            call report('discover', error)
            return
        end if
        if (size(list) == 0) then
            print '(a)', 'no eSCL scanner answered'
            if (o%verbose) print '(a)', 'USB scanners: fortscan scan --sane ""'
        end if
        do k = 1, size(list)
            print '(5a)', list(k)%url, '  ', list(k)%name, '  ', list(k)%model
        end do
        code = 0
    end function discover_cmd
end module scan_commands
