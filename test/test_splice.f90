program test_splice
    !! Stage 4 gate: a cleaned scan replaces the last page of a 4-page
    !! vector PDF written by Ghostscript, both as written and rewritten by
    !! qpdf with object and cross-reference streams; another is appended.
    !! qpdf, pdfinfo, pdftotext and pdfimages check that pages 1-3 keep their
    !! exact text and bytes and that the new pages are A4 scans. An OCR text
    !! layer from tesseract makes a scanned page searchable.
    use iso_fortran_env, only: int8
    use fortpix, only: to_byte
    use scan_bytes, only: read_file, bytes_text
    use scan_image, only: save_png
    use scan_cli, only: arg_list_t, common_opts_t, init_opts
    use scan_splice, only: splice_cmd
    implicit none
    character(:), allocatable :: dir, f, info, a, b
    character(len=8), parameter :: VARIANTS(2) = [character(len=8) :: 'base', 'base-os']
    integer(int8), allocatable :: page(:, :, :), orig(:), out(:)
    type(common_opts_t) :: o
    integer :: failures, code, k, v, x, y, u
    logical :: ok
    failures = 0
    dir = scratch_dir('splice')

    open(newunit=u, file=dir // '/base.ps', action='write', status='replace')
    write(u, '(a)') '%!PS'
    write(u, '(a)') '/Helvetica findfont 14 scalefont setfont'
    write(u, '(a)') '1 1 4 { /n exch def << /PageSize [595.28 841.89] >> setpagedevice'
    write(u, '(a)') '  72 760 moveto (Contract page ) show n 3 string cvs show'
    write(u, '(a)') '  72 730 moveto (The parties agree to clause ) show n 3 string cvs show'
    write(u, '(a)') '  72 700 moveto 300 700 lineto stroke showpage } for'
    close(u)
    call run('ps2pdf "' // dir // '/base.ps" "' // dir // '/base.pdf"', 'ps2pdf writes the base')
    call run('qpdf --object-streams=generate "' // dir // '/base.pdf" "' // dir // &
        '/base-os.pdf"', 'qpdf writes object streams')

    ! A scanned signature page at 150 dpi: grey paper, black line, blue ink.
    allocate(page(3, 1240, 1754))
    page = to_byte(228)
    page(:, 150:1000, 1400:1403) = to_byte(20)
    do x = 200, 700
        y = 1380 - nint(30.0 * sin(real(x) / 40.0))
        page(1, x:x + 3, y:y + 3) = to_byte(30)
        page(2, x:x + 3, y:y + 3) = to_byte(45)
        page(3, x:x + 3, y:y + 3) = to_byte(160)
    end do
    call save_png(dir // '/sig.png', page, ok)
    call check(ok, 'write the scan')

    do v = 1, 2
        f = dir // '/' // trim(VARIANTS(v))
        call init_opts(o)
        code = splice_cmd(args_of([character(len=512) :: 'splice', f // '.pdf', '--replace', &
            '4=' // dir // '/sig.png', '--append', dir // '/sig.png', '--src-dpi', '150', &
            '--dpi', '150', '-o', f // '-out.pdf']), o)
        call check(code == 0, trim(VARIANTS(v)) // ': splice')
        call run('qpdf --check "' // f // '-out.pdf" > /dev/null', trim(VARIANTS(v)) // &
            ': qpdf --check')
        info = output('pdfinfo -f 1 -l 5 "' // f // '-out.pdf"')
        call check(index(info, 'Pages:           5') > 0, trim(VARIANTS(v)) // ': five pages')
        call check(index(info, 'Page    4 size:  595.28 x 841.89 pts (A4)') > 0 .and. &
            index(info, 'Page    5 size:  595.28 x 841.89 pts (A4)') > 0, &
            trim(VARIANTS(v)) // ': scanned pages are A4')
        do k = 1, 3
            a = output('pdftotext -layout -f ' // achar(48 + k) // ' -l ' // achar(48 + k) // &
                ' "' // f // '.pdf" -')
            b = output('pdftotext -layout -f ' // achar(48 + k) // ' -l ' // achar(48 + k) // &
                ' "' // f // '-out.pdf" -')
            call check(len(a) > 20 .and. a == b .and. index(b, 'Contract page ' // achar(48 + k)) &
                > 0, trim(VARIANTS(v)) // ': page ' // achar(48 + k) // ' keeps its text')
        end do
        b = output('pdftotext -f 4 -l 4 "' // f // '-out.pdf" -')
        call check(len_trim(adjustl(clean(b))) == 0, trim(VARIANTS(v)) // ': page 4 is a scan')
        info = output('pdfimages -list "' // f // '-out.pdf"')
        call check(index(info, '   4     0 image    1240  1754') > 0 .and. &
            index(info, '   5     1 image    1240  1754') > 0, trim(VARIANTS(v)) // &
            ': page images at 150 dpi')
        call read_file(f // '.pdf', orig, ok)
        call read_file(f // '-out.pdf', out, ok)
        call check(size(out) > size(orig), trim(VARIANTS(v)) // ': update is appended')
        if (size(out) > size(orig)) call check(all(out(1:size(orig)) == orig), &
            trim(VARIANTS(v)) // ': original bytes unchanged')
    end do

    ! OCR: page 2 of the base rendered as a scan becomes a searchable page.
    call run('pdftoppm -r 300 -f 2 -l 2 -png "' // dir // '/base.pdf" "' // dir // '/r"', &
        'pdftoppm renders page 2')
    call execute_command_line('mv "' // dir // '"/r-*2.png "' // dir // '/scan2.png"')
    call init_opts(o)
    code = splice_cmd(args_of([character(len=512) :: 'splice', dir // '/base.pdf', '--replace', &
        '2=' // dir // '/scan2.png', '--ocr', 'eng', '-o', dir // '/ocr.pdf']), o)
    call check(code == 0, 'splice with OCR')
    b = output('pdftotext -f 2 -l 2 "' // dir // '/ocr.pdf" -')
    call check(index(b, 'Contract') > 0 .and. index(b, 'parties') > 0, &
        'OCR text is searchable: ' // b)
    info = output('pdfimages -list "' // dir // '/ocr.pdf"')
    call check(index(info, '   2     0 image    2480  3508') > 0, 'OCR page keeps its scan')

    if (failures > 0) error stop 'splice gate failed'
    print '(a)', 'splice: all checks passed'
contains
    subroutine run(cmd, what)
        character(*), intent(in) :: cmd, what
        integer :: c
        call execute_command_line(cmd, exitstat=c)
        call check(c == 0, what)
    end subroutine run

    function output(cmd) result(t)
        character(*), intent(in) :: cmd
        character(:), allocatable :: t
        integer(int8), allocatable :: by(:)
        logical :: good
        call execute_command_line(cmd // ' > "' // dir // '/out.txt" 2>&1')
        call read_file(dir // '/out.txt', by, good)
        t = bytes_text(by)
    end function output

    function clean(t) result(c)
        !! Without form feeds and line ends.
        character(*), intent(in) :: t
        character(len=len(t)) :: c
        integer :: i
        c = t
        do i = 1, len(t)
            if (iachar(t(i:i)) < 32) c(i:i) = ' '
        end do
    end function clean

    function args_of(list) result(ar)
        character(len=*), intent(in) :: list(:)
        type(arg_list_t) :: ar
        integer :: i
        allocate(ar%a(size(list)))
        ar%n = size(list)
        do i = 1, size(list)
            ar%a(i)%s = trim(list(i))
        end do
    end function args_of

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
end program test_splice
