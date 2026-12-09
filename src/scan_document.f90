module scan_document
    !! A multi-page document: raw page scans with their own edits, page
    !! order operations and export to PDF.
    use iso_fortran_env, only: int8
    use scan_process, only: paper_t, edit_t, render_info_t, render_page, paper_points, &
        interleave_duplex
    use scan_pdf, only: pdf_writer_t, pdf_image_t, pdf_word_t, pdf_begin, pdf_add_image_page, &
        pdf_finish, pdf_encode_image
    use scan_ocr, only: ocr_page
    use scan_bytes, only: write_file
    implicit none
    private
    public :: page_t, document_t, doc_add, doc_move, doc_delete, doc_reorder, doc_duplex, &
        doc_render, doc_pdf, doc_export

    type :: page_t
        integer(int8), allocatable :: raw(:, :, :)
        real :: dpi = 300.0
        type(edit_t) :: edit
        character(:), allocatable :: name
    end type page_t

    type :: document_t
        type(page_t), allocatable :: pages(:)
        integer :: n = 0
        type(paper_t) :: paper
        real :: dpi = 300.0
        type(edit_t) :: defaults
    end type document_t

contains

    subroutine doc_add(doc, raw, dpi, name)
        !! Appends a page with the document's default edit.
        type(document_t), intent(inout) :: doc
        integer(int8), intent(in) :: raw(:, :, :)
        real, intent(in) :: dpi
        character(*), intent(in) :: name
        type(page_t), allocatable :: grown(:)
        integer :: k
        if (.not. allocated(doc%pages)) allocate(doc%pages(8))
        if (doc%n == size(doc%pages)) then
            allocate(grown(2 * size(doc%pages)))
            do k = 1, doc%n
                call move_page(doc%pages(k), grown(k))
            end do
            call move_alloc(grown, doc%pages)
        end if
        doc%n = doc%n + 1
        doc%pages(doc%n)%raw = raw
        doc%pages(doc%n)%dpi = dpi
        if (dpi <= 0.0) doc%pages(doc%n)%dpi = 300.0
        doc%pages(doc%n)%edit = doc%defaults
        doc%pages(doc%n)%name = name
    end subroutine doc_add

    subroutine move_page(a, b)
        type(page_t), intent(inout) :: a, b
        call move_alloc(a%raw, b%raw)
        b%dpi = a%dpi
        b%edit = a%edit
        call move_alloc(a%name, b%name)
    end subroutine move_page

    subroutine doc_reorder(doc, order)
        !! New page k is old page order(k); order is a permutation.
        type(document_t), intent(inout) :: doc
        integer, intent(in) :: order(:)
        type(page_t), allocatable :: tmp(:)
        integer :: k
        allocate(tmp(doc%n))
        do k = 1, doc%n
            call move_page(doc%pages(order(k)), tmp(k))
        end do
        do k = 1, doc%n
            call move_page(tmp(k), doc%pages(k))
        end do
    end subroutine doc_reorder

    subroutine doc_move(doc, from, to)
        !! Moves page from to position to, shifting the pages between.
        type(document_t), intent(inout) :: doc
        integer, intent(in) :: from, to
        integer, allocatable :: order(:)
        integer :: k
        if (from < 1 .or. from > doc%n .or. to < 1 .or. to > doc%n .or. from == to) return
        order = [(k, k = 1, doc%n)]
        if (from < to) then
            order(from:to - 1) = order(from + 1:to)
        else
            order(to + 1:from) = order(to:from - 1)
        end if
        order(to) = from
        call doc_reorder(doc, order)
    end subroutine doc_move

    subroutine doc_delete(doc, k)
        type(document_t), intent(inout) :: doc
        integer, intent(in) :: k
        integer :: j
        if (k < 1 .or. k > doc%n) return
        do j = k, doc%n - 1
            call move_page(doc%pages(j + 1), doc%pages(j))
        end do
        if (allocated(doc%pages(doc%n)%raw)) deallocate(doc%pages(doc%n)%raw)
        doc%n = doc%n - 1
    end subroutine doc_delete

    subroutine doc_duplex(doc)
        !! Interleaves a manual duplex stack (fronts, then backs in reverse).
        type(document_t), intent(inout) :: doc
        if (doc%n < 2) return
        call doc_reorder(doc, interleave_duplex(doc%n))
    end subroutine doc_duplex

    subroutine doc_render(doc, k, out, info)
        type(document_t), intent(in) :: doc
        integer, intent(in) :: k
        integer(int8), allocatable, intent(out) :: out(:, :, :)
        type(render_info_t), intent(out) :: info
        call render_page(doc%pages(k)%raw, doc%pages(k)%dpi, doc%pages(k)%edit, doc%paper, &
            doc%dpi, out, info)
    end subroutine doc_render

    subroutine doc_pdf(doc, title, date, ocr_lang, workdir, bytes, error, log)
        !! The whole document as PDF bytes; with ocr_lang /= "" each page
        !! gets an invisible text layer from tesseract. log, when present,
        !! receives one line per page.
        type(document_t), intent(in) :: doc
        character(*), intent(in) :: title, date, ocr_lang, workdir
        integer(int8), allocatable, intent(out) :: bytes(:)
        character(:), allocatable, intent(out) :: error
        logical, intent(in), optional :: log
        type(pdf_writer_t) :: w
        type(pdf_image_t) :: img
        type(pdf_word_t), allocatable :: words(:)
        type(render_info_t) :: info
        integer(int8), allocatable :: page(:, :, :)
        real :: wpt, hpt
        integer :: k
        error = ''
        call paper_points(doc%paper, wpt, hpt)
        call pdf_begin(w)
        do k = 1, doc%n
            call doc_render(doc, k, page, info)
            img = pdf_encode_image(page, doc%pages(k)%edit%mode, doc%pages(k)%edit%quality)
            if (present(log)) then
                if (log) print '(a, i0, a, f0.2, a, f0.0, a, f0.0, a, i0, a)', 'page ', k, &
                    ': skew ', info%skew, ' deg, black ', info%black, ', white ', info%white, &
                    ', ', size(img%data) / 1024, ' KiB'
            end if
            if (len(ocr_lang) > 0) then
                call ocr_page(page, doc%dpi, wpt, hpt, ocr_lang, workdir, words, error)
                if (len(error) > 0) return
                call pdf_add_image_page(w, wpt, hpt, img, words)
            else
                call pdf_add_image_page(w, wpt, hpt, img)
            end if
        end do
        call pdf_finish(w, title, date, bytes)
    end subroutine doc_pdf

    subroutine doc_export(doc, path, title, date, ocr_lang, workdir, error, log)
        type(document_t), intent(in) :: doc
        character(*), intent(in) :: path, title, date, ocr_lang, workdir
        character(:), allocatable, intent(out) :: error
        logical, intent(in), optional :: log
        integer(int8), allocatable :: bytes(:)
        logical :: ok
        call doc_pdf(doc, title, date, ocr_lang, workdir, bytes, error, log)
        if (len(error) > 0) return
        call write_file(path, bytes, ok)
        if (.not. ok) error = 'cannot write ' // path
    end subroutine doc_export
end module scan_document
