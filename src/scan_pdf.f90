module scan_pdf
    !! PDF 1.7 writer for scanned documents: one image per page at an exact
    !! MediaBox in points, JPEG (DCTDecode) or Flate image streams with 8-bit
    !! colour, 8-bit grey or 1-bit black and white, an optional invisible
    !! text layer (render mode 3) for searchable OCR words, and document
    !! metadata.
    use iso_fortran_env, only: int8
    use fortimg, only: image_t, jpeg_encode
    use fortzip, only: zlib_compress
    use fortpix, only: u8, pix_gray
    use scan_bytes, only: byte_buf_t, num_text, int_text, text_bytes
    implicit none
    private
    public :: pdf_image_t, pdf_word_t, pdf_writer_t
    public :: pdf_begin, pdf_reserve, pdf_put_object, pdf_add_image_page, pdf_finish
    public :: pdf_encode_image, pdf_image_dict, pdf_page_content, pdf_font_dict, pdf_string
    public :: PDF_COLOR, PDF_GRAY, PDF_BW, PDF_LOSSLESS

    integer, parameter :: PDF_COLOR = 1, PDF_GRAY = 2, PDF_BW = 3, PDF_LOSSLESS = 4

    type :: pdf_image_t
        integer :: width = 0, height = 0, bpc = 8
        character(:), allocatable :: colorspace, filter
        integer(int8), allocatable :: data(:)
    end type pdf_image_t

    type :: pdf_word_t
        !! A word box in PDF points (origin bottom-left) and its UTF-8 text.
        real :: x0 = 0, y0 = 0, x1 = 0, y1 = 0
        character(:), allocatable :: text
    end type pdf_word_t

    type :: pdf_writer_t
        type(byte_buf_t) :: out
        integer, allocatable :: offset(:), pages(:)
        integer :: nobj = 0, npages = 0, font = 0
    end type pdf_writer_t

    ! Helvetica advance widths of ASCII 32..126 in 1/1000 em.
    integer, parameter :: HELV(32:126) = [278, 278, 355, 556, 556, 889, 667, 191, 333, 333, &
        389, 584, 278, 333, 278, 278, 556, 556, 556, 556, 556, 556, 556, 556, 556, 556, 278, &
        278, 584, 584, 584, 556, 1015, 667, 667, 722, 722, 667, 611, 778, 722, 278, 500, 667, &
        556, 833, 722, 778, 667, 778, 722, 667, 611, 722, 667, 944, 667, 667, 611, 278, 278, &
        278, 469, 556, 333, 556, 556, 500, 556, 556, 278, 556, 556, 222, 222, 500, 222, 833, &
        556, 556, 556, 556, 333, 500, 278, 556, 500, 722, 500, 500, 500, 334, 260, 334, 584]

contains

    subroutine pdf_begin(w)
        !! Starts a document; objects 1 (catalog) and 2 (page tree) are kept.
        type(pdf_writer_t), intent(out) :: w
        allocate(w%offset(64), w%pages(16))
        w%offset = 0
        w%nobj = 2
        ! Header and a binary comment, so transfers treat the file as binary.
        call w%out%put('%PDF-1.7' // achar(10) // '%' // achar(226) // achar(227) // &
            achar(207) // achar(211) // achar(10))
    end subroutine pdf_begin

    integer function pdf_reserve(w) result(num)
        type(pdf_writer_t), intent(inout) :: w
        integer, allocatable :: grown(:)
        w%nobj = w%nobj + 1
        num = w%nobj
        if (num > size(w%offset)) then
            allocate(grown(2 * size(w%offset)))
            grown = 0
            grown(1:size(w%offset)) = w%offset
            call move_alloc(grown, w%offset)
        end if
    end function pdf_reserve

    subroutine pdf_put_object(w, num, dict, stream)
        !! Writes object num: dict alone, or dict with /Length and stream.
        type(pdf_writer_t), intent(inout) :: w
        integer, intent(in) :: num
        character(*), intent(in) :: dict
        integer(int8), intent(in), optional :: stream(:)
        w%offset(num) = w%out%n
        call w%out%put(int_text(num) // ' 0 obj' // achar(10))
        if (present(stream)) then
            call w%out%put(dict(1:len(dict) - 2) // ' /Length ' // int_text(size(stream)) // &
                ' >>' // achar(10) // 'stream' // achar(10))
            call w%out%put_bytes(stream)
            call w%out%put(achar(10) // 'endstream')
        else
            call w%out%put(dict)
        end if
        call w%out%put(achar(10) // 'endobj' // achar(10))
    end subroutine pdf_put_object

    subroutine pdf_add_image_page(w, width_pt, height_pt, img, words)
        !! A page of width_pt x height_pt points covered by img, with an
        !! optional invisible text layer.
        type(pdf_writer_t), intent(inout) :: w
        real, intent(in) :: width_pt, height_pt
        type(pdf_image_t), intent(in) :: img
        type(pdf_word_t), intent(in), optional :: words(:)
        integer :: page, content, image
        integer, allocatable :: grown(:)
        character(:), allocatable :: resources, text
        logical :: has_words
        has_words = .false.
        if (present(words)) has_words = size(words) > 0
        image = pdf_reserve(w)
        call pdf_put_object(w, image, pdf_image_dict(img), img%data)
        resources = '<< /XObject << /Im1 ' // int_text(image) // ' 0 R >>'
        if (has_words) then
            if (w%font == 0) then
                w%font = pdf_reserve(w)
                call pdf_put_object(w, w%font, pdf_font_dict())
            end if
            resources = resources // ' /Font << /F1 ' // int_text(w%font) // ' 0 R >>'
            text = pdf_page_content(width_pt, height_pt, words)
        else
            text = pdf_page_content(width_pt, height_pt)
        end if
        resources = resources // ' >>'
        content = pdf_reserve(w)
        call pdf_put_object(w, content, '<< >>', text_bytes(text))
        page = pdf_reserve(w)
        call pdf_put_object(w, page, '<< /Type /Page /Parent 2 0 R /MediaBox [0 0 ' // &
            num_text(width_pt) // ' ' // num_text(height_pt) // '] /Resources ' // resources // &
            ' /Contents ' // int_text(content) // ' 0 R >>')
        w%npages = w%npages + 1
        if (w%npages > size(w%pages)) then
            allocate(grown(2 * size(w%pages)))
            grown(1:size(w%pages)) = w%pages
            call move_alloc(grown, w%pages)
        end if
        w%pages(w%npages) = page
    end subroutine pdf_add_image_page

    subroutine pdf_finish(w, title, date, bytes)
        !! Page tree, catalog, document information, cross-reference table
        !! and trailer; date as YYYYMMDDHHMMSS (empty: none).
        type(pdf_writer_t), intent(inout) :: w
        character(*), intent(in) :: title, date
        integer(int8), allocatable, intent(out) :: bytes(:)
        character(:), allocatable :: kids, info_dict
        integer :: k, info, xref
        character(len=20) :: line
        kids = ''
        do k = 1, w%npages
            kids = kids // ' ' // int_text(w%pages(k)) // ' 0 R'
        end do
        call pdf_put_object(w, 2, '<< /Type /Pages /Kids [' // kids // ' ] /Count ' // &
            int_text(w%npages) // ' >>')
        call pdf_put_object(w, 1, '<< /Type /Catalog /Pages 2 0 R >>')
        info = pdf_reserve(w)
        info_dict = '<< /Producer (fortscan)'
        if (len(title) > 0) info_dict = info_dict // ' /Title ' // pdf_string(title)
        if (len(date) >= 14) info_dict = info_dict // ' /CreationDate (D:' // date(1:14) // ')'
        call pdf_put_object(w, info, info_dict // ' >>')
        xref = w%out%n
        call w%out%put('xref' // achar(10) // '0 ' // int_text(w%nobj + 1) // achar(10))
        call w%out%put('0000000000 65535 f' // achar(13) // achar(10))
        do k = 1, w%nobj
            write(line, '(i10.10, a)') w%offset(k), ' 00000 n'
            call w%out%put(line(1:18) // achar(13) // achar(10))
        end do
        call w%out%put('trailer' // achar(10) // '<< /Size ' // int_text(w%nobj + 1) // &
            ' /Root 1 0 R /Info ' // int_text(info) // ' 0 R >>' // achar(10) // &
            'startxref' // achar(10) // int_text(xref) // achar(10) // '%%EOF' // achar(10))
        bytes = w%out%data()
    end subroutine pdf_finish

    function pdf_encode_image(pixels, mode, quality) result(img)
        !! Encodes RGB bytes (3, w, h): colour or grey as JPEG of the given
        !! quality, 1-bit black and white (luminance below 128 is black) or
        !! lossless colour with Flate.
        integer(int8), intent(in) :: pixels(:, :, :)
        integer, intent(in) :: mode, quality
        type(pdf_image_t) :: img
        type(image_t) :: im
        integer(int8), allocatable :: g(:, :), raw(:)
        integer :: w, h, x, y, stride, byte, bit
        w = size(pixels, 2)
        h = size(pixels, 3)
        img%width = w
        img%height = h
        select case (mode)
        case (PDF_COLOR)
            im%width = w
            im%height = h
            im%channels = 3
            im%pixels = pixels
            call jpeg_encode(im, img%data, quality=quality)
            img%colorspace = 'DeviceRGB'
            img%filter = 'DCTDecode'
        case (PDF_GRAY)
            call pix_gray(pixels, g)
            im%width = w
            im%height = h
            im%channels = 1
            im%pixels = reshape(g, [1, w, h])
            call jpeg_encode(im, img%data, quality=quality)
            img%colorspace = 'DeviceGray'
            img%filter = 'DCTDecode'
        case (PDF_BW)
            call pix_gray(pixels, g)
            stride = (w + 7) / 8
            allocate(raw(stride * h))
            raw = 0
            !$omp parallel do private(x, byte, bit)
            do y = 1, h
                do x = 1, w
                    if (u8(g(x, y)) < 128) cycle
                    ! 1 is white in DeviceGray; the first pixel is the high bit.
                    byte = (y - 1) * stride + (x - 1) / 8 + 1
                    bit = 7 - mod(x - 1, 8)
                    raw(byte) = ior(raw(byte), int(ishft(1, bit), int8))
                end do
            end do
            !$omp end parallel do
            call zlib_compress(raw, img%data, 9)
            img%bpc = 1
            img%colorspace = 'DeviceGray'
            img%filter = 'FlateDecode'
        case default
            raw = reshape(pixels, [3 * w * h])
            call zlib_compress(raw, img%data, 6)
            img%colorspace = 'DeviceRGB'
            img%filter = 'FlateDecode'
        end select
    end function pdf_encode_image

    function pdf_image_dict(img) result(d)
        type(pdf_image_t), intent(in) :: img
        character(:), allocatable :: d
        d = '<< /Type /XObject /Subtype /Image /Width ' // int_text(img%width) // &
            ' /Height ' // int_text(img%height) // ' /ColorSpace /' // img%colorspace // &
            ' /BitsPerComponent ' // int_text(img%bpc) // ' /Filter /' // img%filter // ' >>'
    end function pdf_image_dict

    function pdf_font_dict() result(d)
        character(:), allocatable :: d
        d = '<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica /Encoding /WinAnsiEncoding >>'
    end function pdf_font_dict

    function pdf_page_content(width_pt, height_pt, words) result(s)
        !! Draws /Im1 over the page and, when given, words as invisible text
        !! in /F1, each stretched to the width of its box.
        real, intent(in) :: width_pt, height_pt
        type(pdf_word_t), intent(in), optional :: words(:)
        character(:), allocatable :: s, t
        real :: fs, natural
        integer :: k
        s = 'q ' // num_text(width_pt) // ' 0 0 ' // num_text(height_pt) // ' 0 0 cm /Im1 Do Q' &
            // achar(10)
        if (.not. present(words)) return
        if (size(words) == 0) return
        s = s // 'BT 3 Tr' // achar(10)
        do k = 1, size(words)
            t = win_ansi(words(k)%text)
            if (len(t) == 0) cycle
            fs = max(1.0, words(k)%y1 - words(k)%y0)
            natural = text_width(t) * fs / 1000.0
            s = s // '/F1 ' // num_text(fs) // ' Tf ' // &
                num_text(100.0 * max(1.0, words(k)%x1 - words(k)%x0) / max(0.1, natural)) // &
                ' Tz 1 0 0 1 ' // num_text(words(k)%x0) // ' ' // &
                num_text(words(k)%y0 + 0.2 * fs) // ' Tm ' // pdf_string_raw(t) // ' Tj' // &
                achar(10)
        end do
        s = s // 'ET' // achar(10)
    end function pdf_page_content

    real function text_width(t)
        character(*), intent(in) :: t
        integer :: i, c
        text_width = 0
        do i = 1, len(t)
            c = ichar(t(i:i))
            if (c >= 32 .and. c <= 126) then
                text_width = text_width + HELV(c)
            else
                text_width = text_width + 556
            end if
        end do
    end function text_width

    function win_ansi(utf8) result(t)
        !! UTF-8 to WinAnsi (Latin-1 range and the euro); other characters
        !! become "?" and control characters vanish.
        character(*), intent(in) :: utf8
        character(:), allocatable :: t
        integer :: i, c, cp, n
        t = ''
        i = 1
        do while (i <= len(utf8))
            c = ichar(utf8(i:i))
            if (c < 128) then
                cp = c
                n = 1
            else if (c >= 192 .and. c < 224 .and. i + 1 <= len(utf8)) then
                cp = ishft(iand(c, 31), 6) + iand(ichar(utf8(i + 1:i + 1)), 63)
                n = 2
            else if (c >= 224 .and. c < 240 .and. i + 2 <= len(utf8)) then
                cp = ishft(iand(c, 15), 12) + ishft(iand(ichar(utf8(i + 1:i + 1)), 63), 6) + &
                    iand(ichar(utf8(i + 2:i + 2)), 63)
                n = 3
            else
                cp = 63
                n = 1
                if (c >= 240) n = 4
            end if
            i = i + n
            if (cp < 32) cycle
            if (cp == 8364) then
                t = t // achar(128)
            else if (cp < 256 .and. (cp < 127 .or. cp >= 160)) then
                t = t // achar(cp)
            else
                t = t // '?'
            end if
        end do
    end function win_ansi

    function pdf_string(utf8) result(s)
        !! A literal string of UTF-8 text in PDFDocEncoding (Latin-1 range).
        character(*), intent(in) :: utf8
        character(:), allocatable :: s
        s = pdf_string_raw(win_ansi(utf8))
    end function pdf_string

    function pdf_string_raw(t) result(s)
        character(*), intent(in) :: t
        character(:), allocatable :: s
        character(len=4) :: oct
        integer :: i, c
        s = '('
        do i = 1, len(t)
            c = ichar(t(i:i))
            if (t(i:i) == '(' .or. t(i:i) == ')' .or. t(i:i) == '\') then
                s = s // '\' // t(i:i)
            else if (c < 32 .or. c > 126) then
                write(oct, '(a, o3.3)') '\', c
                s = s // oct
            else
                s = s // t(i:i)
            end if
        end do
        s = s // ')'
    end function pdf_string_raw
end module scan_pdf
