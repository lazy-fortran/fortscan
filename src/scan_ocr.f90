module scan_ocr
    !! Searchable text through the external `tesseract` command: the page
    !! goes out as PNG, words come back from its TSV output and are mapped
    !! to PDF points for the invisible text layer.
    use iso_fortran_env, only: int8
    use scan_pdf, only: pdf_word_t
    use scan_image, only: save_png
    implicit none
    private
    public :: ocr_page, parse_tesseract_tsv

contains

    subroutine ocr_page(rgb, dpi, width_pt, height_pt, lang, workdir, words, error)
        !! Words of the rendered page rgb at dpi, covering width_pt x height_pt.
        integer(int8), intent(in) :: rgb(:, :, :)
        real, intent(in) :: dpi, width_pt, height_pt
        character(*), intent(in) :: lang, workdir
        type(pdf_word_t), allocatable, intent(out) :: words(:)
        character(:), allocatable, intent(out) :: error
        character(:), allocatable :: png, base, tsv
        character(len=256) :: dpi_text
        logical :: ok
        integer :: code, u, ios
        error = ''
        allocate(words(0))
        png = workdir // '/ocr-page.png'
        base = workdir // '/ocr-page'
        call save_png(png, rgb, ok)
        if (.not. ok) then
            error = 'cannot write ' // png
            return
        end if
        write(dpi_text, '(i0)') nint(dpi)
        call execute_command_line('tesseract "' // png // '" "' // base // '" -l ' // lang // &
            ' --dpi ' // trim(dpi_text) // ' tsv > /dev/null 2>&1', exitstat=code)
        if (code /= 0) then
            error = 'tesseract failed (installed, with language data for ' // lang // '?)'
            return
        end if
        open(newunit=u, file=base // '.tsv', access='stream', form='unformatted', &
            status='old', action='read', iostat=ios)
        if (ios /= 0) then
            error = 'tesseract wrote no TSV output'
            return
        end if
        inquire(unit=u, size=code)
        allocate(character(len=code) :: tsv)
        read(u, iostat=ios) tsv
        close(u, status='delete')
        open(newunit=u, file=png, status='old', iostat=ios)
        if (ios == 0) close(u, status='delete')
        call parse_tesseract_tsv(tsv, width_pt / real(size(rgb, 2)), &
            height_pt / real(size(rgb, 3)), height_pt, words)
    end subroutine ocr_page

    subroutine parse_tesseract_tsv(tsv, sx, sy, height_pt, words)
        !! Level-5 rows (words) with confidence >= 0: pixel boxes scaled by
        !! sx, sy to points and flipped to the PDF's bottom-left origin.
        character(*), intent(in) :: tsv
        real, intent(in) :: sx, sy, height_pt
        type(pdf_word_t), allocatable, intent(out) :: words(:)
        type(pdf_word_t), allocatable :: tmp(:)
        character(:), allocatable :: line
        integer :: s, e, n, f(10), k, ios, tab, p
        real :: conf
        allocate(tmp(64))
        n = 0
        s = 1
        do while (s <= len(tsv))
            e = index(tsv(s:), achar(10))
            if (e == 0) then
                e = len(tsv) + 1
            else
                e = s + e - 1
            end if
            line = tsv(s:e - 1)
            s = e + 1
            if (len(line) > 0) then
                if (line(len(line):len(line)) == achar(13)) line = line(1:len(line) - 1)
            end if
            ! level page block par line word left top width height conf text
            p = 1
            ios = 0
            do k = 1, 11
                tab = index(line(p:), achar(9))
                if (tab == 0) then
                    ios = 1
                    exit
                end if
                if (k == 11) then
                    read(line(p:p + tab - 2), *, iostat=ios) conf
                else
                    read(line(p:p + tab - 2), *, iostat=ios) f(k)
                end if
                if (ios /= 0) exit
                p = p + tab
            end do
            if (ios /= 0) cycle
            if (f(1) /= 5 .or. conf < 0.0) cycle
            if (len_trim(line(p:)) == 0) cycle
            n = n + 1
            if (n > size(tmp)) then
                tmp = [tmp, tmp]
            end if
            tmp(n)%x0 = real(f(7)) * sx
            tmp(n)%x1 = real(f(7) + f(9)) * sx
            tmp(n)%y1 = height_pt - real(f(8)) * sy
            tmp(n)%y0 = height_pt - real(f(8) + f(10)) * sy
            tmp(n)%text = trim(line(p:))
        end do
        words = tmp(1:n)
    end subroutine parse_tesseract_tsv
end module scan_ocr
