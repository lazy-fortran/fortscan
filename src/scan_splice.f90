module scan_splice
    !! The splice command: scanned pages replace pages of an existing PDF
    !! or are appended to it by an incremental update, so the unchanged
    !! pages keep their exact bytes, vector content and selectable text.
    use iso_fortran_env, only: int8
    use scan_cli, only: arg_list_t, common_opts_t, parse_common, report, temp_dir
    use scan_image, only: load_page
    use scan_process, only: paper_t, render_info_t, render_page, fit_dpi
    use scan_pdf, only: pdf_image_t, pdf_word_t, pdf_encode_image, pdf_image_dict, &
        pdf_page_content, pdf_font_dict
    use scan_ocr, only: ocr_page
    use scan_pdf_edit
    use scan_bytes, only: read_file, write_file, text_bytes, num_text, int_text
    implicit none
    private
    public :: splice_cmd, splice_pdf, splice_spec_t

    type :: splice_spec_t
        !! page 0 appends; otherwise the page number to replace.
        integer :: page = 0
        character(:), allocatable :: image
    end type splice_spec_t

contains

    integer function splice_cmd(args, o) result(code)
        type(arg_list_t), intent(in) :: args
        type(common_opts_t), intent(inout) :: o
        type(splice_spec_t), allocatable :: specs(:)
        character(:), allocatable :: base, error, v
        integer(int8), allocatable :: bytes(:), out(:)
        integer :: k, used, eq, ios, n
        logical :: ok, paper_given
        code = 1
        base = ''
        paper_given = .false.
        allocate(specs(0))
        k = 2
        do while (k <= args%n)
            if (args%a(k)%s == '--paper') paper_given = .true.
            call parse_common(args, k, o, used, error)
            if (len(error) > 0) then
                call report('splice', error)
                return
            end if
            if (used == 0) then
                v = ''
                if (k < args%n) v = args%a(k + 1)%s
                select case (args%a(k)%s)
                case ('--replace')
                    eq = index(v, '=')
                    n = 0
                    if (eq > 1) read(v(1:eq - 1), *, iostat=ios) n
                    if (eq <= 1 .or. ios /= 0 .or. n < 1) then
                        call report('splice', '--replace needs PAGE=IMAGE')
                        return
                    end if
                    specs = [specs, splice_spec_t(n, v(eq + 1:))]
                    used = 2
                case ('--append')
                    specs = [specs, splice_spec_t(0, v)]
                    used = 2
                case default
                    if (args%a(k)%s(1:1) == '-' .or. len(base) > 0) then
                        call report('splice', 'unexpected argument ' // args%a(k)%s)
                        return
                    end if
                    base = args%a(k)%s
                    used = 1
                end select
                if (used == 2 .and. k == args%n) then
                    call report('splice', args%a(k)%s // ' needs a value')
                    return
                end if
            end if
            k = k + used
        end do
        if (len(base) == 0 .or. len(o%output) == 0 .or. size(specs) == 0) then
            call report('splice', 'give BASE.pdf, --replace N=IMAGE or --append IMAGE, -o OUT.pdf')
            return
        end if
        call read_file(base, bytes, ok)
        if (.not. ok) then
            call report('splice', 'cannot read ' // base)
            return
        end if
        call splice_pdf(bytes, specs, o, paper_given, out, error)
        if (len(error) > 0) then
            call report('splice', error)
            return
        end if
        call write_file(o%output, out, ok)
        if (.not. ok) then
            call report('splice', 'cannot write ' // o%output)
            return
        end if
        if (o%verbose) print '(a, i0, 2a)', 'spliced ', size(specs), ' pages into ', o%output
        code = 0
    end function splice_cmd

    subroutine splice_pdf(bytes, specs, o, paper_given, out, error)
        !! A replaced or appended page takes the MediaBox of the page it
        !! replaces, or of the last page (unless --paper was given).
        integer(int8), intent(in) :: bytes(:)
        type(splice_spec_t), intent(in) :: specs(:)
        type(common_opts_t), intent(in) :: o
        logical, intent(in) :: paper_given
        integer(int8), allocatable, intent(out) :: out(:)
        character(:), allocatable, intent(out) :: error
        type(pdf_doc_t) :: doc
        type(pdf_update_t) :: up
        type(pdf_obj_t) :: page, root, kids
        integer :: k, num, gen, npages, font, kids_num, count_old, j
        integer, allocatable :: added(:)
        real :: box(4)
        character(:), allocatable :: parent, list
        call pdf_open(bytes, doc, error)
        if (len(error) > 0) return
        npages = pdf_page_count(doc)
        do k = 1, size(specs)
            if (specs(k)%page > npages) then
                error = 'the base PDF has only ' // int_text(npages) // ' pages'
                return
            end if
        end do
        call pdf_update_begin(doc, up)
        font = 0
        allocate(added(0))
        do k = 1, size(specs)
            if (specs(k)%page > 0) then
                box = pdf_page_box(doc, specs(k)%page)
                call pdf_page_ref(doc, specs(k)%page, num, gen)
                page = pdf_get(doc, num)
                parent = pdf_text(pdf_lookup(page, '/Parent'))
            else
                box = pdf_page_box(doc, npages)
                if (paper_given) box = [0.0, 0.0, o%paper%width_mm / 25.4 * 72.0, &
                    o%paper%height_mm / 25.4 * 72.0]
                num = pdf_update_new(up)
                gen = 0
                parent = int_text(doc%root_pages) // ' ' // int_text(doc%root_pages_gen) // ' R'
                added = [added, num]
            end if
            call scanned_page(specs(k)%image, box, o, up, font, num, gen, parent, error)
            if (len(error) > 0) return
        end do
        if (size(added) > 0) then
            ! The root of the page tree gets the new pages as last kids.
            root = pdf_get(doc, doc%root_pages)
            kids = pdf_lookup(root, '/Kids')
            list = ''
            do j = 1, size(added)
                list = list // ' ' // int_text(added(j)) // ' 0 R'
            end do
            count_old = 0
            do j = 1, size(root%items)
                if (root%items(j)%key == '/Count') read(root%items(j)%text, *) count_old
            end do
            do j = 1, size(root%items)
                if (root%items(j)%key == '/Count') &
                    root%items(j)%text = int_text(count_old + size(added))
            end do
            if (kids%kind == O_REF) then
                kids_num = kids%num
                kids = pdf_get(doc, kids_num)
                call pdf_update_object(up, kids_num, kids%gen, &
                    with_kids(pdf_text(kids), list))
            else
                do j = 1, size(root%items)
                    if (root%items(j)%key == '/Kids') then
                        ! Raw text: pdf_text writes it unchanged.
                        root%items(j)%kind = O_STR
                        root%items(j)%text = with_kids(pdf_text(kids), list)
                    end if
                end do
            end if
            call pdf_update_object(up, doc%root_pages, doc%root_pages_gen, pdf_text(root))
        end if
        call pdf_update_finish(doc, up, out)
    end subroutine splice_pdf

    function with_kids(array_text, list) result(t)
        character(*), intent(in) :: array_text, list
        character(:), allocatable :: t
        t = array_text(1:index(array_text, ']', back=.true.) - 1) // list // ' ]'
    end function with_kids

    subroutine scanned_page(path, box, o, up, font, num, gen, parent, error)
        character(*), intent(in) :: path, parent
        real, intent(in) :: box(4)
        type(common_opts_t), intent(in) :: o
        type(pdf_update_t), intent(inout) :: up
        integer, intent(inout) :: font
        integer, intent(in) :: num, gen
        character(:), allocatable, intent(out) :: error
        integer(int8), allocatable :: rgb(:, :, :), page(:, :, :)
        type(paper_t) :: paper
        type(render_info_t) :: info
        type(pdf_image_t) :: img
        type(pdf_word_t), allocatable :: words(:)
        character(:), allocatable :: resources, content
        real :: dpi, w, h
        integer :: image, cont
        logical :: ok
        error = ''
        call load_page(path, rgb, dpi, ok)
        if (.not. ok) then
            error = 'cannot read image ' // path
            return
        end if
        w = box(3) - box(1)
        h = box(4) - box(2)
        paper%name = 'page'
        paper%width_mm = w / 72.0 * 25.4
        paper%height_mm = h / 72.0 * 25.4
        if (o%src_dpi > 0.0) dpi = o%src_dpi
        if (dpi <= 0.0) dpi = fit_dpi(size(rgb, 2), size(rgb, 3), paper)
        call render_page(rgb, dpi, o%edit, paper, o%dpi, page, info)
        img = pdf_encode_image(page, o%edit%mode, o%edit%quality)
        image = pdf_update_new(up)
        call pdf_update_object(up, image, 0, pdf_image_dict(img), img%data)
        resources = '<< /XObject << /Im1 ' // int_text(image) // ' 0 R >>'
        if (len(o%ocr) > 0) then
            call ocr_page(page, o%dpi, w, h, o%ocr, temp_dir(), words, error)
            if (len(error) > 0) return
            if (font == 0) then
                font = pdf_update_new(up)
                call pdf_update_object(up, font, 0, pdf_font_dict())
            end if
            resources = resources // ' /Font << /F1 ' // int_text(font) // ' 0 R >>'
            content = pdf_page_content(w, h, words)
        else
            content = pdf_page_content(w, h)
        end if
        ! The image is drawn in a box at the origin; shift it to the MediaBox.
        if (box(1) /= 0.0 .or. box(2) /= 0.0) content = '1 0 0 1 ' // num_text(box(1)) // ' ' // &
            num_text(box(2)) // ' cm' // achar(10) // content
        resources = resources // ' >>'
        cont = pdf_update_new(up)
        call pdf_update_object(up, cont, 0, '<< >>', text_bytes(content))
        call pdf_update_object(up, num, gen, '<< /Type /Page /Parent ' // parent // &
            ' /MediaBox [' // num_text(box(1)) // ' ' // num_text(box(2)) // ' ' // &
            num_text(box(3)) // ' ' // num_text(box(4)) // '] /Resources ' // resources // &
            ' /Contents ' // int_text(cont) // ' 0 R >>')
    end subroutine scanned_page
end module scan_splice
