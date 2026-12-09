program test_pack
    !! Stage 1 gate: synthetic A4 scans at 300 dpi, skewed by 1.7 and -2.3
    !! degrees under uneven light, with black text, a blue signature and a
    !! red stamp, are cleaned and packed into a PDF. qpdf, pdfinfo and
    !! pdftoppm check the result independently of fortscan's own code.
    use iso_fortran_env, only: int8
    use fortpix, only: u8, to_byte, to_byte_real, pix_rotate, pix_crop
    use fortimg, only: image_t, jpeg_encode
    use scan_bytes, only: write_file, read_file, bytes_text
    use scan_image, only: save_png, load_page
    use scan_process, only: paper_named
    use scan_document, only: document_t, doc_add, doc_export
    implicit none
    integer, parameter :: W = 2480, H = 3508
    integer(int8), allocatable :: page(:, :, :), back(:, :, :)
    type(document_t) :: doc
    character(:), allocatable :: dir, error, info
    integer(int8), allocatable :: bytes(:)
    type(image_t) :: im
    real :: dpi, angle
    logical :: ok
    integer :: failures, k, code
    real, parameter :: SKEWS(3) = [1.7, -2.3, 0.4]
    failures = 0
    dir = scratch_dir('pack')

    ! Page 1 as PNG, page 2 as JPEG (as from a scanner), page 3 as PNG.
    do k = 1, 3
        call scanned_page(SKEWS(k), page)
        if (k == 2) then
            im%width = W
            im%height = H
            im%channels = 3
            im%pixels = page
            call jpeg_encode(im, bytes, quality=92, dpi=300)
            call write_file(dir // '/p2.jpg', bytes, ok)
        else
            call save_png(dir // '/p' // achar(48 + k) // '.png', page, ok)
        end if
        call check(ok, 'write input page')
    end do

    doc%paper = paper_named('a4', ok)
    doc%dpi = 300.0
    do k = 1, 3
        if (k == 2) then
            call load_page(dir // '/p2.jpg', page, dpi, ok)
            call check(abs(dpi - 300.0) < 0.5, 'JPEG density is read')
        else
            call load_page(dir // '/p' // achar(48 + k) // '.png', page, dpi, ok)
        end if
        call check(ok, 'read input page')
        call doc_add(doc, page, 300.0, 'p')
    end do
    call doc_export(doc, dir // '/out.pdf', 'Gate test', '20261209120000', '', dir, error)
    call check(error == '', 'export: ' // error)

    call execute_command_line('qpdf --check "' // dir // '/out.pdf" > "' // dir // &
        '/qpdf.txt" 2>&1', exitstat=code)
    call check(code == 0, 'qpdf --check passes')
    call execute_command_line('pdfinfo -box "' // dir // '/out.pdf" > "' // dir // &
        '/info.txt" 2>&1', exitstat=code)
    call check(code == 0, 'pdfinfo runs')
    call read_file(dir // '/info.txt', bytes, ok)
    info = bytes_text(bytes)
    call check(index(info, 'Pages:           3') > 0 .or. index(info, 'Pages:          3') > 0, &
        'pdfinfo: three pages')
    call check(index(info, '595.28   841.89') > 0, 'pdfinfo: A4 MediaBox of 595.28 x 841.89 pt')
    call check(index(info, 'Title:           Gate test') > 0, 'pdfinfo: title')

    call execute_command_line('pdftoppm -r 300 -png "' // dir // '/out.pdf" "' // dir // &
        '/rt"', exitstat=code)
    call check(code == 0, 'pdftoppm renders')
    do k = 1, 3
        call load_page(dir // '/rt-' // achar(48 + k) // '.png', back, dpi, ok)
        call check(ok, 'read rendered page')
        if (.not. ok) cycle
        call check(abs(size(back, 2) - W) <= 1 .and. abs(size(back, 3) - H) <= 1, &
            'rendered page has 300 dpi A4 size')
        call measure(back, k)
    end do

    if (failures > 0) error stop 'pack gate failed'
    print '(a)', 'pack: all checks passed'
contains

    subroutine scanned_page(skew, p)
        !! The page content, rotated by skew about its centre, with paper
        !! tone falling off towards one corner and a dark scanner edge.
        real, intent(in) :: skew
        integer(int8), allocatable, intent(out) :: p(:, :, :)
        integer(int8), allocatable :: flat(:, :, :), big(:, :, :)
        real :: light
        integer :: x, y
        call content(flat)
        call pix_rotate(flat, skew, .false., [235, 235, 230], big)
        call pix_crop(big, (size(big, 2) - W) / 2 + 1, (size(big, 3) - H) / 2 + 1, W, H, p)
        !$omp parallel do private(x, light)
        do y = 1, H
            do x = 1, W
                light = 0.92 - 0.22 * real(x + y) / real(W + H)
                if (x < 40) light = light * (0.55 + 0.45 * real(x) / 40.0)
                p(:, x, y) = to_byte_real(real(u8(p(:, x, y))) * light)
            end do
        end do
        !$omp end parallel do
    end subroutine scanned_page

    subroutine content(p)
        !! Paper with 40 text lines of glyph blocks, a horizontal rule, a
        !! blue signature and a red stamp, at 300 dpi.
        integer(int8), allocatable, intent(out) :: p(:, :, :)
        integer :: line, g, x, y, k
        real :: t
        allocate(p(3, W, H))
        p = to_byte(250)
        do line = 0, 39
            do g = 0, 69
                if (mod(g * 7 + line * 3, 6) == 0) cycle
                x = 300 + 26 * g
                y = 400 + 55 * line
                p(:, x:x + 17, y:y + 29) = to_byte(15)
            end do
        end do
        p(:, 300:2180, 2800:2805) = to_byte(15)
        do k = 0, 2000
            t = real(k) / 2000.0
            x = nint(1400 + 700 * t)
            y = nint(3050 + 60 * sin(9.0 * t))
            p(1, x - 4:x + 4, y - 4:y + 4) = to_byte(30)
            p(2, x - 4:x + 4, y - 4:y + 4) = to_byte(50)
            p(3, x - 4:x + 4, y - 4:y + 4) = to_byte(170)
        end do
        do y = 3000, 3240
            do x = 400, 640
                if ((x - 520)**2 + (y - 3120)**2 < 120**2 .and. &
                    (x - 520)**2 + (y - 3120)**2 > 80**2) p(:, x, y) = to_byte([205, 40, 45])
            end do
        end do
    end subroutine content

    subroutine measure(p, k)
        integer(int8), intent(in) :: p(:, :, :)
        integer, intent(in) :: k
        integer :: x, y, line, g, worst_paper, worst_ink, xs(2)
        real :: ys(2), wsum, c
        character(len=2) :: tag
        write(tag, '(i0)') k
        ! Blank paper: margins and the gap between text and rule.
        worst_paper = 255
        do y = 120, H - 120, 37
            do x = 120, 220, 9
                worst_paper = min(worst_paper, minval(u8(p(:, x, y))))
                worst_paper = min(worst_paper, minval(u8(p(:, W - x, y))))
            end do
        end do
        do x = 300, 2180, 23
            worst_paper = min(worst_paper, minval(u8(p(:, x, 2650))))
            worst_paper = min(worst_paper, minval(u8(p(:, x, 3400))))
        end do
        call check(worst_paper >= 252, 'page ' // trim(tag) // ': paper is white (>= 252)')
        ! Glyph cores.
        worst_ink = 0
        do line = 2, 37, 5
            do g = 3, 66, 7
                if (mod(g * 7 + line * 3, 6) == 0) cycle
                x = 300 + 26 * g + 9
                y = 400 + 55 * line + 15
                worst_ink = max(worst_ink, maxval(u8(p(:, x - 2:x + 2, y - 3:y + 3))))
            end do
        end do
        call check(worst_ink <= 25, 'page ' // trim(tag) // ': text is black (<= 25)')
        ! Signature and stamp keep their colour.
        x = 1400
        y = 3050
        call check(u8(p(3, x, y)) > u8(p(1, x, y)) + 70 .and. u8(p(3, x, y)) > 110, &
            'page ' // trim(tag) // ': signature stays blue')
        x = 520
        y = 3120 - 100
        call check(u8(p(1, x, y)) > u8(p(2, x, y)) + 90 .and. u8(p(1, x, y)) > 150, &
            'page ' // trim(tag) // ': stamp stays red')
        ! Residual skew from the rule's centre line near both ends.
        xs = [400, 2080]
        do g = 1, 2
            wsum = 0.0
            ys(g) = 0.0
            do y = 2740, 2870
                c = real(255 - minval(u8(p(:, xs(g), y))))
                if (c < 128.0) cycle
                wsum = wsum + c
                ys(g) = ys(g) + c * real(y)
            end do
            ys(g) = ys(g) / max(1.0, wsum)
        end do
        angle = atan2(ys(2) - ys(1), real(xs(2) - xs(1))) * 180.0 / 3.14159265
        call check(abs(angle) < 0.3, 'page ' // trim(tag) // ': residual skew below 0.3 degrees')
        print '(a, i0, a, i0, a, i0, a, f0.3)', 'page ', k, ': paper >= ', worst_paper, &
            ', ink <= ', worst_ink, ', skew ', angle
    end subroutine measure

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
end program test_pack
