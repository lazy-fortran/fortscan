module scan_cli
    !! Command-line arguments, the page options shared by the commands, and
    !! the pack command.
    use iso_fortran_env, only: int8, error_unit
    use scan_process, only: paper_t, edit_t, paper_named, fit_dpi, MODE_COLOR, MODE_GRAY, &
        MODE_BW, MODE_LOSSLESS
    use scan_document, only: document_t, doc_add, doc_duplex, doc_export
    use scan_image, only: load_page
    implicit none
    private
    public :: arg_list_t, cli_args, parse_common, init_opts, today_stamp, temp_dir, usage, &
        pack_cmd, report, finish_document, new_document

    type :: arg_t
        character(:), allocatable :: s
    end type arg_t

    type :: arg_list_t
        type(arg_t), allocatable :: a(:)
        integer :: n = 0
    end type arg_list_t

    type, public :: common_opts_t
        !! Options shared by pack, scan and splice.
        type(paper_t) :: paper
        real :: dpi = 300.0, src_dpi = 0.0
        type(edit_t) :: edit
        character(:), allocatable :: output, title, ocr
        logical :: duplex = .false., verbose = .false.
    end type common_opts_t

contains

    function cli_args() result(args)
        type(arg_list_t) :: args
        integer :: k, n
        n = command_argument_count()
        allocate(args%a(n))
        args%n = n
        do k = 1, n
            args%a(k)%s = arg(k)
        end do
    contains
        function arg(i) result(s)
            integer, intent(in) :: i
            character(:), allocatable :: s
            integer :: l
            call get_command_argument(i, length=l)
            allocate(character(len=l) :: s)
            if (l > 0) call get_command_argument(i, s)
        end function arg
    end function cli_args

    subroutine usage()
        print '(a)', 'usage: fortscan <command> [options]'
        print '(a)', ''
        print '(a)', '  pack IMAGE... -o OUT.pdf        clean PNG/JPEG pages into one PDF'
        print '(a)', '  scan --scanner URI -o OUT.pdf   scan pages from an eSCL (AirScan) scanner'
        print '(a)', '  caps --scanner URI              print what a scanner offers'
        print '(a)', '  discover [--timeout S]          find eSCL scanners on the local network'
        print '(a)', '  splice BASE.pdf [--replace N=IMAGE]... [--append IMAGE]... -o OUT.pdf'
        print '(a)', '  gui [IMAGE...]                  open the scanning window'
        print '(a)', ''
        print '(a)', 'page options:'
        print '(a)', '  --paper a4|a5|a3|letter|legal|WxH   paper size, mm for WxH (default a4)'
        print '(a)', '  --dpi N            output resolution (default 300)'
        print '(a)', '  --src-dpi N        input resolution (default: stored, else fit the paper)'
        print '(a)', '  --mode color|gray|bw|lossless       page encoding (default color)'
        print '(a)', '  --quality Q        JPEG quality 1-100 (default 85)'
        print '(a)', '  --black B --white W  manual black and white points (turns auto off)'
        print '(a)', '  --knee K           show-through suppression 0-0.5 (default 0)'
        print '(a)', '  --no-auto-levels --no-deskew --skew DEG --no-flatten --dewarp'
        print '(a)', '  --rotate 90|180|270 --flip --sharpen A --top-left'
        print '(a)', '  --duplex           interleave a manual duplex stack (fronts, then backs)'
        print '(a)', '  --ocr LANG         invisible text layer via tesseract (eng, eng+deu)'
        print '(a)', '  --title TEXT -v'
        print '(a)', ''
        print '(a)', 'scan options:'
        print '(a)', '  --scanner URI      eSCL scanner (host, host:port or http(s)://host/eSCL)'
        print '(a)', '  --sane DEVICE      SANE device through scanimage instead ("" for default)'
        print '(a)', '  --source platen|adf|duplex  input (default platen)'
        print '(a)', '  --resolution N     scan resolution (default: --dpi)'
        print '(a)', '  --pages N          platen pages, with Enter pressed between them'
        print '(a)', '  --save-raw DIR     keep the scanner images'
    end subroutine usage

    subroutine parse_common(args, k, o, used, error)
        !! Consumes the option at args%a(k) (and its value) if it is a page
        !! option; used tells how many arguments were taken.
        type(arg_list_t), intent(in) :: args
        integer, intent(in) :: k
        type(common_opts_t), intent(inout) :: o
        integer, intent(out) :: used
        character(:), allocatable, intent(out) :: error
        character(:), allocatable :: a, v
        logical :: ok
        integer :: ios, turns
        error = ''
        used = 1
        a = args%a(k)%s
        v = ''
        if (k < args%n) v = args%a(k + 1)%s
        select case (a)
        case ('-o', '--output')
            o%output = v
            used = 2
        case ('--paper')
            o%paper = paper_named(v, ok)
            if (.not. ok) error = 'unknown paper ' // v
            used = 2
        case ('--dpi')
            read(v, *, iostat=ios) o%dpi
            if (ios /= 0 .or. o%dpi < 10.0) error = 'bad --dpi ' // v
            used = 2
        case ('--src-dpi')
            read(v, *, iostat=ios) o%src_dpi
            if (ios /= 0 .or. o%src_dpi < 10.0) error = 'bad --src-dpi ' // v
            used = 2
        case ('--mode')
            select case (v)
            case ('color', 'colour')
                o%edit%mode = MODE_COLOR
            case ('gray', 'grey')
                o%edit%mode = MODE_GRAY
            case ('bw')
                o%edit%mode = MODE_BW
            case ('lossless')
                o%edit%mode = MODE_LOSSLESS
            case default
                error = 'unknown mode ' // v
            end select
            used = 2
        case ('--quality')
            read(v, *, iostat=ios) o%edit%quality
            if (ios /= 0 .or. o%edit%quality < 1 .or. o%edit%quality > 100) &
                error = 'bad --quality ' // v
            used = 2
        case ('--auto-levels')
            o%edit%auto_levels = .true.
        case ('--no-auto-levels')
            o%edit%auto_levels = .false.
        case ('--black')
            read(v, *, iostat=ios) o%edit%black
            o%edit%auto_levels = .false.
            if (ios /= 0) error = 'bad --black ' // v
            used = 2
        case ('--white')
            read(v, *, iostat=ios) o%edit%white
            o%edit%auto_levels = .false.
            if (ios /= 0) error = 'bad --white ' // v
            used = 2
        case ('--knee')
            read(v, *, iostat=ios) o%edit%knee
            if (ios /= 0 .or. o%edit%knee < 0.0 .or. o%edit%knee > 0.5) error = 'bad --knee ' // v
            used = 2
        case ('--deskew')
            o%edit%deskew = .true.
        case ('--no-deskew')
            o%edit%deskew = .false.
        case ('--skew')
            read(v, *, iostat=ios) o%edit%skew
            o%edit%deskew = .true.
            o%edit%auto_skew = .false.
            if (ios /= 0) error = 'bad --skew ' // v
            used = 2
        case ('--flatten')
            o%edit%flatten = .true.
        case ('--no-flatten')
            o%edit%flatten = .false.
        case ('--dewarp')
            o%edit%dewarp = .true.
        case ('--rotate')
            read(v, *, iostat=ios) turns
            if (ios /= 0 .or. modulo(turns, 90) /= 0) error = 'bad --rotate ' // v
            o%edit%turns = modulo(turns / 90, 4)
            used = 2
        case ('--flip')
            o%edit%flip = .true.
        case ('--sharpen')
            read(v, *, iostat=ios) o%edit%sharpen
            if (ios /= 0) error = 'bad --sharpen ' // v
            used = 2
        case ('--top-left')
            o%edit%centre = .false.
        case ('--duplex')
            o%duplex = .true.
        case ('--ocr')
            o%ocr = v
            used = 2
        case ('--title')
            o%title = v
            used = 2
        case ('-v', '--verbose')
            o%verbose = .true.
        case default
            used = 0
        end select
        if (used == 2 .and. k == args%n) error = a // ' needs a value'
    end subroutine parse_common

    subroutine init_opts(o)
        type(common_opts_t), intent(out) :: o
        logical :: ok
        o%paper = paper_named('a4', ok)
        o%output = ''
        o%title = ''
        o%ocr = ''
    end subroutine init_opts

    subroutine report(command, message)
        character(*), intent(in) :: command, message
        write(error_unit, '(4a)') 'fortscan ', command, ': ', message
    end subroutine report

    function today_stamp() result(s)
        character(:), allocatable :: s
        character(len=8) :: d
        character(len=10) :: t
        call date_and_time(d, t)
        s = d // t(1:6)
    end function today_stamp

    function temp_dir() result(d)
        character(:), allocatable :: d
        integer :: l
        call get_environment_variable('TMPDIR', length=l)
        if (l > 0) then
            allocate(character(len=l) :: d)
            call get_environment_variable('TMPDIR', d)
        else
            d = '/tmp'
        end if
    end function temp_dir

    integer function pack_cmd(args, o) result(code)
        type(arg_list_t), intent(in) :: args
        type(common_opts_t), intent(inout) :: o
        type(document_t) :: doc
        integer(int8), allocatable :: rgb(:, :, :)
        character(:), allocatable :: error
        real :: dpi
        integer :: k, used
        logical :: ok
        type(arg_list_t) :: files
        code = 1
        allocate(files%a(args%n))
        k = 2
        do while (k <= args%n)
            call parse_common(args, k, o, used, error)
            if (len(error) > 0) then
                write(error_unit, '(2a)') 'fortscan pack: ', error
                return
            end if
            if (used == 0) then
                if (args%a(k)%s(1:min(1, len(args%a(k)%s))) == '-') then
                    write(error_unit, '(2a)') 'fortscan pack: unknown option ', args%a(k)%s
                    return
                end if
                files%n = files%n + 1
                files%a(files%n)%s = args%a(k)%s
                used = 1
            end if
            k = k + used
        end do
        if (files%n == 0 .or. len(o%output) == 0) then
            write(error_unit, '(a)') 'fortscan pack: give images and -o OUT.pdf'
            return
        end if
        call new_document(doc, o)
        do k = 1, files%n
            call load_page(files%a(k)%s, rgb, dpi, ok)
            if (.not. ok) then
                write(error_unit, '(2a)') 'fortscan pack: cannot read image ', files%a(k)%s
                return
            end if
            if (o%src_dpi > 0.0) dpi = o%src_dpi
            if (dpi <= 0.0) dpi = fit_dpi(size(rgb, 2), size(rgb, 3), o%paper)
            call doc_add(doc, rgb, dpi, files%a(k)%s)
        end do
        code = finish_document(doc, o, 'pack')
    end function pack_cmd

    subroutine new_document(doc, o)
        type(document_t), intent(out) :: doc
        type(common_opts_t), intent(in) :: o
        doc%paper = o%paper
        doc%dpi = o%dpi
        doc%defaults = o%edit
    end subroutine new_document

    integer function finish_document(doc, o, command) result(code)
        !! Duplex order if asked, then the PDF.
        type(document_t), intent(inout) :: doc
        type(common_opts_t), intent(in) :: o
        character(*), intent(in) :: command
        character(:), allocatable :: error
        code = 1
        if (o%duplex) call doc_duplex(doc)
        call doc_export(doc, o%output, o%title, today_stamp(), o%ocr, temp_dir(), error, &
            o%verbose)
        if (len(error) > 0) then
            call report(command, error)
            return
        end if
        if (o%verbose) print '(a, i0, 2a)', 'wrote ', doc%n, ' pages to ', o%output
        code = 0
    end function finish_document
end module scan_cli
