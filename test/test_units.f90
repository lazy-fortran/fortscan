program test_units
    !! Small parts: paper sizes, number text, page order operations, the
    !! duplex interleave, tesseract TSV and image resolution parsing.
    use iso_fortran_env, only: int8
    use scan_bytes, only: num_text
    use scan_process, only: paper_t, paper_named, paper_pixels, paper_points, interleave_duplex
    use scan_document, only: document_t, doc_add, doc_move, doc_delete, doc_duplex
    use scan_ocr, only: parse_tesseract_tsv
    use scan_pdf, only: pdf_word_t, pdf_string, pdf_page_content
    use scan_image, only: stored_dpi
    implicit none
    type(paper_t) :: p
    type(document_t) :: doc
    type(pdf_word_t), allocatable :: words(:)
    integer(int8), allocatable :: raw(:, :, :)
    character(:), allocatable :: tsv, s
    logical :: ok
    integer :: failures, w, h, k
    real :: wp, hp
    failures = 0

    p = paper_named('a4', ok)
    call paper_pixels(p, 300.0, w, h)
    call check(ok .and. w == 2480 .and. h == 3508, 'A4 at 300 dpi is 2480 x 3508')
    call paper_points(p, wp, hp)
    call check(num_text(wp) == '595.2756' .and. num_text(hp) == '841.8898', 'A4 in points')
    p = paper_named('letter', ok)
    call paper_points(p, wp, hp)
    call check(num_text(wp) == '612' .and. num_text(hp) == '792', 'Letter is 612 x 792 pt')
    p = paper_named('100x150mm', ok)
    call check(ok .and. p%width_mm == 100.0 .and. p%height_mm == 150.0, 'custom size in mm')
    p = paper_named('b9', ok)
    call check(.not. ok, 'unknown paper is refused')
    call check(num_text(0.5) == '0.5' .and. num_text(-0.25) == '-0.25' .and. num_text(3.0) == '3', &
        'number text')

    call check(all(interleave_duplex(6) == [1, 6, 2, 5, 3, 4]), 'duplex order of six sheets sides')
    call check(all(interleave_duplex(5) == [1, 5, 2, 4, 3]), 'duplex order with an odd count')
    allocate(raw(3, 2, 2))
    do k = 1, 6
        raw = int(k, int8)
        call doc_add(doc, raw, 300.0, achar(48 + k))
    end do
    call doc_duplex(doc)
    call check(names(doc) == '162534', 'document duplex interleave')
    call doc_move(doc, 1, 4)
    call check(names(doc) == '625134', 'move a page down')
    call doc_move(doc, 5, 2)
    call check(names(doc) == '632514', 'move a page up')
    call doc_delete(doc, 3)
    call check(names(doc) == '63514' .and. doc%pages(3)%raw(1, 1, 1) == 5_int8, &
        'delete keeps the raw images with their pages')
    do k = 7, 20
        call doc_add(doc, raw, 300.0, 'x')
    end do
    call check(doc%n == 19 .and. doc%pages(1)%name == '6', 'the page list grows')

    tsv = 'level' // achar(9) // 'page_num' // achar(9) // 'x' // achar(10) // &
        '5' // tab('1') // tab('1') // tab('1') // tab('1') // tab('1') // tab('100') // &
        tab('200') // tab('300') // tab('50') // tab('96.5') // tab('Vertrag') // achar(10) // &
        '4' // tab('1') // tab('1') // tab('1') // tab('1') // tab('0') // tab('100') // &
        tab('200') // tab('300') // tab('50') // tab('-1') // tab('') // achar(10) // &
        '5' // tab('1') // tab('1') // tab('1') // tab('1') // tab('2') // tab('500') // &
        tab('200') // tab('100') // tab('50') // tab('90') // tab('Größe') // achar(13) // achar(10)
    call parse_tesseract_tsv(tsv, 0.24, 0.24, 841.89, words)
    call check(size(words) == 2, 'two words from the TSV')
    if (size(words) == 2) then
        call check(words(1)%text == 'Vertrag' .and. abs(words(1)%x0 - 24.0) < 1e-3 .and. &
            abs(words(1)%x1 - 96.0) < 1e-3 .and. abs(words(1)%y1 - (841.89 - 48.0)) < 1e-3 .and. &
            abs(words(1)%y0 - (841.89 - 60.0)) < 1e-3, 'word box in PDF points')
        call check(words(2)%text == 'Größe', 'UTF-8 word without the carriage return')
        s = pdf_page_content(595.0, 842.0, words)
        call check(index(s, '3 Tr') > 0 .and. index(s, '(Vertrag) Tj') > 0 .and. &
            index(s, '(Gr\366\337e) Tj') > 0, 'invisible WinAnsi text')
    end if
    call check(pdf_string('a(b)\') == '(a\(b\)\\)', 'string escapes')

    call check(abs(stored_dpi(jfif(1, 300)) - 300.0) < 1e-3, 'JFIF dots per inch')
    call check(abs(stored_dpi(jfif(2, 118)) - 299.72) < 1e-2, 'JFIF dots per centimetre')
    call check(stored_dpi(jfif(0, 1)) == 0.0, 'JFIF aspect ratio only')

    if (failures > 0) error stop 'unit tests failed'
    print '(a)', 'units: all checks passed'
contains
    function tab(x) result(t)
        character(*), intent(in) :: x
        character(:), allocatable :: t
        t = achar(9) // x
    end function tab

    function names(d) result(s)
        type(document_t), intent(in) :: d
        character(:), allocatable :: s
        integer :: i
        s = ''
        do i = 1, d%n
            s = s // d%pages(i)%name
        end do
    end function names

    function jfif(units, density) result(b)
        integer, intent(in) :: units, density
        integer(int8), allocatable :: b(:)
        integer :: v(24), i
        v = [255, 216, 255, 224, 0, 16, 74, 70, 73, 70, 0, 1, 1, units, density / 256, &
            mod(density, 256), density / 256, mod(density, 256), 0, 0, 255, 217, 0, 0]
        allocate(b(24))
        do i = 1, 24
            b(i) = int(v(i) - merge(256, 0, v(i) > 127), int8)
        end do
    end function jfif

    subroutine check(cond, what)
        logical, intent(in) :: cond
        character(*), intent(in) :: what
        if (.not. cond) then
            print '(2a)', 'FAIL: ', what
            failures = failures + 1
        end if
    end subroutine check
end program test_units
