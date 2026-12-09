module scan_gui
    !! The scanning window: page strip with thumbnails (click selects, drag
    !! reorders), preview of the selected page before or after cleaning with
    !! zoom and pan, the page's edit with a luminance histogram, and Scan,
    !! Import and Export.
    use iso_fortran_env, only: int8, int32, int64
    use fortui
    use fortpix, only: u8, pix_resize, pix_rotate90, pix_histogram
    use scan_document, only: document_t, doc_add, doc_move, doc_delete, doc_duplex, doc_export
    use scan_process, only: paper_t, edit_t, render_info_t, render_page, paper_named, &
        paper_pixels, fit_dpi, MODE_COLOR, MODE_GRAY, MODE_BW
    use scan_image, only: load_page, decode_page
    use scan_escl, only: escl_caps_t, escl_job_t, escl_page_t, escl_base_url, escl_get_caps, &
        escl_scan
    use scan_http, only: set_scratch
    use scan_bytes, only: text_bytes
    implicit none
    private
    public :: gui_setup, gui_frame, gui_document, gui_status, gui_import

    real, parameter :: STRIP_W = 150.0, PANEL_W = 300.0, THUMB_W = 120.0, PREVIEW_DPI = 60.0
    character(len=8), parameter :: PAPERS(5) = [character(len=8) :: 'a4', 'letter', 'a5', &
        'legal', 'a3']
    character(len=4), parameter :: DPIS(4) = [character(len=4) :: '150', '200', '300', '600']
    integer, parameter :: MODES(3) = [MODE_COLOR, MODE_GRAY, MODE_BW]
    real, parameter :: DPI_VALUES(4) = [150.0, 200.0, 300.0, 600.0]

    type :: thumb_t
        integer(int32), allocatable :: rgba(:, :)
        integer :: gen = 0
    end type thumb_t

    type(document_t), target :: doc
    type(thumb_t), allocatable :: thumbs(:)
    type(file_dialog_t) :: chooser
    type(canvas_view_t) :: view, strip_view
    integer :: selected = 0, generation = 0, shown_for = -1, paper_k = 1, dpi_k = 3
    integer :: mode_k = 1, source_k = 1
    logical :: before = .false., fitted = .false.
    integer(int32), allocatable :: shown(:, :), histo(:, :)
    type(render_info_t) :: info
    character(:), allocatable :: status, scanner, import_path, export_path, workdir

contains

    subroutine gui_setup(dir)
        !! dir holds temporary files of the scanner client.
        character(*), intent(in) :: dir
        logical :: ok
        workdir = dir
        call set_scratch(dir)
        doc%paper = paper_named('a4', ok)
        doc%dpi = 300.0
        allocate(thumbs(0))
        status = ''
        scanner = ''
        import_path = ''
        export_path = 'scan.pdf'
    end subroutine gui_setup

    function gui_document() result(p)
        type(document_t), pointer :: p
        p => doc
    end function gui_document

    function gui_status() result(s)
        character(:), allocatable :: s
        s = status
    end function gui_status

    subroutine changed()
        generation = generation + 1
    end subroutine changed

    subroutine add_image(raw, dpi, name)
        integer(int8), intent(in) :: raw(:, :, :)
        real, intent(in) :: dpi
        character(*), intent(in) :: name
        call doc_add(doc, raw, dpi, name)
        thumbs = [thumbs, thumb_t()]
        call make_thumb(doc%n)
        selected = doc%n
        fitted = .false.
        call changed()
    end subroutine add_image

    subroutine make_thumb(k)
        integer, intent(in) :: k
        integer(int8), allocatable :: small(:, :, :), turned(:, :, :)
        integer :: w, h
        w = nint(THUMB_W)
        h = max(1, nint(THUMB_W * size(doc%pages(k)%raw, 3) / size(doc%pages(k)%raw, 2)))
        call pix_resize(doc%pages(k)%raw, w, h, small)
        if (modulo(doc%pages(k)%edit%turns, 4) /= 0) then
            call pix_rotate90(small, modulo(doc%pages(k)%edit%turns, 4), turned)
            call move_alloc(turned, small)
        end if
        thumbs(k)%rgba = packed(small)
        thumbs(k)%gen = thumbs(k)%gen + 1
    end subroutine make_thumb

    function packed(img) result(rgba)
        integer(int8), intent(in) :: img(:, :, :)
        integer(int32), allocatable :: rgba(:, :)
        integer :: x, y
        allocate(rgba(size(img, 2), size(img, 3)))
        do y = 1, size(img, 3)
            do x = 1, size(img, 2)
                rgba(x, y) = ui_rgba(u8(img(1, x, y)), u8(img(2, x, y)), u8(img(3, x, y)))
            end do
        end do
    end function packed

    subroutine gui_import(path)
        character(*), intent(in) :: path
        integer(int8), allocatable :: raw(:, :, :)
        real :: dpi
        logical :: ok
        call load_page(path, raw, dpi, ok)
        if (.not. ok) then
            status = 'cannot read ' // path
            return
        end if
        if (dpi <= 0.0) dpi = fit_dpi(size(raw, 2), size(raw, 3), doc%paper)
        call add_image(raw, dpi, path)
        status = 'imported ' // path
        import_path = ''
    end subroutine gui_import

    subroutine scan_now()
        type(escl_caps_t) :: caps
        type(escl_job_t) :: job
        type(escl_page_t), allocatable :: pages(:)
        character(:), allocatable :: error, base
        integer(int8), allocatable :: raw(:, :, :)
        real :: dpi
        integer :: k, w, h
        logical :: ok
        if (len_trim(scanner) == 0) then
            status = 'enter the scanner address first'
            return
        end if
        base = escl_base_url(scanner)
        call escl_get_caps(base, caps, error)
        if (len(error) > 0) then
            status = error
            return
        end if
        job%source = 'Platen'
        if (source_k > 1) job%source = 'Feeder'
        job%duplex = source_k == 3
        job%color_mode = 'RGB24'
        if (mode_k > 1) job%color_mode = 'Grayscale8'
        job%format = 'image/jpeg'
        job%intent = 'Document'
        job%resolution = nint(doc%dpi)
        call paper_pixels(doc%paper, 300.0, w, h)
        job%width = w
        job%height = h
        do k = 1, size(caps%sources)
            if (caps%sources(k)%name == 'Platen' .and. job%source == 'Platen') then
                if (caps%sources(k)%max_width > 0) job%width = min(w, caps%sources(k)%max_width)
                if (caps%sources(k)%max_height > 0) job%height = min(h, caps%sources(k)%max_height)
            end if
        end do
        call escl_scan(base, job, pages, error, 1000, 60)
        if (len(error) > 0) then
            status = error
            return
        end if
        do k = 1, size(pages)
            call decode_page(text_bytes(pages(k)%bytes), raw, dpi, ok)
            if (ok) call add_image(raw, real(job%resolution), 'scan')
        end do
        status = 'scanned from ' // caps%make_model
    end subroutine scan_now

    subroutine export_now()
        character(:), allocatable :: error
        if (doc%n == 0) return
        call doc_export(doc, export_path, '', '', '', workdir, error)
        if (len(error) > 0) then
            status = error
        else
            status = 'exported ' // export_path
        end if
    end subroutine export_now

    subroutine refresh()
        !! The preview of the selected page and its histogram.
        integer(int8), allocatable :: page(:, :, :), small(:, :, :), turned(:, :, :)
        integer :: w, h
        if (selected < 1 .or. selected > doc%n) return
        if (shown_for == generation) return
        shown_for = generation
        if (before) then
            call paper_pixels(doc%paper, PREVIEW_DPI, w, h)
            w = max(1, nint(size(doc%pages(selected)%raw, 2) * PREVIEW_DPI / &
                doc%pages(selected)%dpi))
            h = max(1, nint(size(doc%pages(selected)%raw, 3) * PREVIEW_DPI / &
                doc%pages(selected)%dpi))
            call pix_resize(doc%pages(selected)%raw, w, h, small)
            if (modulo(doc%pages(selected)%edit%turns, 4) /= 0) then
                call pix_rotate90(small, modulo(doc%pages(selected)%edit%turns, 4), turned)
                call move_alloc(turned, small)
            end if
            shown = packed(small)
            call make_histogram(small)
        else
            call render_page(doc%pages(selected)%raw, doc%pages(selected)%dpi, &
                doc%pages(selected)%edit, doc%paper, PREVIEW_DPI, page, info)
            shown = packed(page)
            call make_histogram(page)
        end if
    end subroutine refresh

    subroutine make_histogram(img)
        integer(int8), intent(in) :: img(:, :, :)
        integer(int64) :: hist(0:255, 4)
        integer :: v, y, top, b, w
        real :: peak
        call pix_histogram(img, hist)
        if (allocated(histo)) deallocate(histo)
        allocate(histo(256, 64))
        histo = ui_rgba(32, 34, 40)
        peak = real(maxval(hist(1:254, 4)))
        do v = 0, 255
            top = 64 - nint(63.0 * min(1.0, real(hist(v, 4)) / max(1.0, peak)))
            do y = top, 64
                histo(v + 1, y) = ui_rgba(200, 200, 205)
            end do
        end do
        b = max(0, min(255, nint(info%black)))
        w = max(0, min(255, nint(info%white)))
        if (.not. doc%pages(selected)%edit%auto_levels) then
            b = nint(doc%pages(selected)%edit%black)
            w = nint(doc%pages(selected)%edit%white)
        end if
        histo(b + 1, :) = ui_rgba(60, 140, 255)
        histo(w + 1, :) = ui_rgba(255, 170, 40)
    end subroutine make_histogram

    subroutine gui_frame()
        call file_dialog_poll(chooser)
        if (chooser%active) then
            call file_dialog_show(chooser)
            return
        end if
        if (chooser%status == FILE_ACCEPTED) then
            if (allocated(chooser%path)) call gui_import(chooser%path)
            chooser%status = FILE_IDLE
        end if
        call keys()
        call refresh()
        call top_bar()
        call split_begin('main', first=STRIP_W, last=PANEL_W, gap=8.0)
        call page_strip()
        call split_next()
        call preview()
        call split_next()
        call panel()
        call split_end()
    end subroutine gui_frame

    subroutine keys()
        if (doc%n == 0) return
        if (ui_key_pressed(KEY_ARROW_DOWN) .and. selected < doc%n) call select_page(selected + 1)
        if (ui_key_pressed(KEY_ARROW_UP) .and. selected > 1) call select_page(selected - 1)
        if (ui_key_pressed(KEY_PAGE_UP)) call move(-1)
        if (ui_key_pressed(KEY_PAGE_DOWN)) call move(1)
    end subroutine keys

    subroutine select_page(k)
        integer, intent(in) :: k
        selected = k
        fitted = .false.
        call changed()
    end subroutine select_page

    subroutine move(d)
        integer, intent(in) :: d
        integer :: to
        type(thumb_t) :: t
        to = selected + d
        if (selected < 1 .or. to < 1 .or. to > doc%n) return
        call doc_move(doc, selected, to)
        t = thumbs(selected)
        thumbs(selected) = thumbs(to)
        thumbs(to) = t
        selected = to
        call changed()
    end subroutine move

    subroutine top_bar()
        call row_begin(6.0)
        call text('Scanner', style=UI_CAPTION)
        if (text_input('scanner', scanner, placeholder='192.168.1.20 or http://host/eSCL', &
            width=220.0)) continue
        if (segmented('source', [character(len=6) :: 'Glass', 'Feeder', 'Duplex'], source_k)) &
            continue
        if (button('scan', 'Scan', emphasis=UI_EMPHASIS_PRIMARY)) call scan_now()
        call file_open_button('open', 'Import...', chooser, 'Import page', '.', '.jpg,.jpeg,.png')
        if (text_input('import-path', import_path, placeholder='image path', width=160.0)) &
            continue
        if (button('import', 'Add', enabled=len_trim(import_path) > 0)) &
            call gui_import(trim(import_path))
        if (text_input('export-path', export_path, width=160.0)) continue
        if (button('export', 'Export PDF', enabled=doc%n > 0)) call export_now()
        if (len(status) > 0) call text(status, tone=UI_TONE_ATTENTION, ellipsis=.true.)
        call row_end()
    end subroutine top_bar

    subroutine page_strip()
        type(canvas_events_t) :: ev
        real :: y, h
        integer :: k, target
        call column_begin(4.0)
        call row_begin(4.0)
        if (button('up', 'Up', enabled=selected > 1)) call move(-1)
        if (button('down', 'Down', enabled=selected > 0 .and. selected < doc%n)) call move(1)
        if (button('delete', 'Del', enabled=selected > 0)) then
            call doc_delete(doc, selected)
            thumbs = [thumbs(1:selected - 1), thumbs(selected + 1:)]
            selected = min(selected, doc%n)
            call changed()
        end if
        call row_end()
        if (button('duplex', 'Interleave duplex', enabled=doc%n > 1, width=STRIP_W - 4.0)) then
            call doc_duplex(doc)
            do k = 1, doc%n
                call make_thumb(k)
            end do
            call changed()
        end if
        call canvas_begin('strip', strip_view, ev, fill=ui_rgba(40, 42, 48))
        y = 6.0
        target = 0
        do k = 1, doc%n
            h = real(size(thumbs(k)%rgba, 2))
            if (k == selected) call canvas_image('sel', 1, reshape([ui_rgba(60, 140, 255)], &
                [1, 1]), 2.0, y - 4.0, THUMB_W + 8.0, h + 8.0)
            call canvas_image('thumb' // itoa(k), thumbs(k)%gen + 1000 * k, thumbs(k)%rgba, &
                6.0, y, THUMB_W, h)
            call canvas_label(16.0, y + 2.0, itoa(k))
            if (ev%clicked .and. ev%y >= y - 4.0 .and. ev%y < y + h + 4.0) call select_page(k)
            if (ev%drag_ended .and. ev%y >= y - 4.0 .and. ev%y < y + h + 4.0) target = k
            if (ev%drag_started .and. ev%press_y >= y - 4.0 .and. ev%press_y < y + h + 4.0) &
                selected = k
            y = y + h + 10.0
        end do
        call canvas_end(strip_view)
        if (target > 0 .and. selected > 0 .and. target /= selected) call move(target - selected)
        call column_end()
    end subroutine page_strip

    subroutine preview()
        type(canvas_events_t) :: ev
        real :: w, h
        call canvas_begin('preview', view, ev, fill=ui_rgba(52, 54, 60))
        if (selected > 0 .and. allocated(shown)) then
            w = real(size(shown, 1))
            h = real(size(shown, 2))
            if (.not. fitted .and. ev%width > 0.0) then
                view%zoom = 0.95 * min(ev%width / w, ev%height / h)
                view%pan_x = 0.5 * (ev%width - w * view%zoom)
                view%pan_y = 0.5 * (ev%height - h * view%zoom)
                fitted = .true.
            end if
            if (ev%wheel /= 0.0) call canvas_zoom_at(view, 1.15**ev%wheel, ev%local_x, &
                ev%local_y, 0.05, 40.0)
            if (ev%dragging) then
                view%pan_x = view%pan_x + ev%drag_dx
                view%pan_y = view%pan_y + ev%drag_dy
            end if
            call canvas_image('page', generation, shown, 0.0, 0.0, w, h)
        end if
        call canvas_end(view)
    end subroutine preview

    subroutine panel()
        type(edit_t) :: e
        logical :: ok, edited
        integer :: k
        call column_begin(6.0)
        call text('Document', style=UI_HEADING)
        if (dropdown('paper', PAPERS, paper_k, width=PANEL_W - 10.0)) then
            doc%paper = paper_named(trim(PAPERS(paper_k)), ok)
            call changed()
        end if
        if (dropdown('dpi', DPIS, dpi_k, width=PANEL_W - 10.0)) then
            doc%dpi = DPI_VALUES(dpi_k)
        end if
        call text(itoa(nint(doc%paper%width_mm)) // ' x ' // itoa(nint(doc%paper%height_mm)) // &
            ' mm at ' // itoa(nint(doc%dpi)) // ' dpi, ' // itoa(doc%n) // ' pages', &
            style=UI_CAPTION)
        if (selected < 1) then
            call column_end()
            return
        end if
        call text('Page ' // itoa(selected), style=UI_HEADING)
        if (checkbox('before', before, 'Show the raw scan')) call changed()
        e = doc%pages(selected)%edit
        edited = .false.
        call row_begin(4.0)
        if (button('left', 'Rotate left')) then
            e%turns = modulo(e%turns + 3, 4)
            edited = .true.
        end if
        if (button('right', 'Rotate right')) then
            e%turns = modulo(e%turns + 1, 4)
            edited = .true.
        end if
        call row_end()
        mode_k = merge(1, merge(2, 3, e%mode == MODE_GRAY), e%mode == MODE_COLOR)
        if (segmented('mode', [character(len=6) :: 'Colour', 'Grey', 'B&W'], mode_k)) then
            e%mode = MODES(mode_k)
            edited = .true.
        end if
        if (checkbox('flatten', e%flatten, 'Even out the paper')) edited = .true.
        if (checkbox('deskew', e%deskew, 'Straighten')) edited = .true.
        if (checkbox('dewarp', e%dewarp, 'Find the page outline')) edited = .true.
        if (checkbox('auto-levels', e%auto_levels, 'Automatic black and white points')) &
            edited = .true.
        call canvas_begin('histogram', canvas_view_t(), width=PANEL_W - 10.0, height=64.0)
        if (allocated(histo)) call canvas_image('histo', generation, histo, 0.0, 0.0, &
            PANEL_W - 10.0, 64.0)
        call canvas_end()
        call text('Black ' // itoa(nint(merge(info%black, e%black, e%auto_levels))) // &
            ', white ' // itoa(nint(merge(info%white, e%white, e%auto_levels))) // ', skew ' // &
            fixed(info%skew) // ' deg', style=UI_CAPTION)
        if (.not. e%auto_levels) then
            if (slider('black', 0.0, 200.0, e%black, step=1.0, width=PANEL_W - 10.0)) &
                edited = .true.
            if (slider('white', 60.0, 255.0, e%white, step=1.0, width=PANEL_W - 10.0)) &
                edited = .true.
        end if
        call text('Show-through', style=UI_CAPTION)
        if (slider('knee', 0.0, 0.5, e%knee, step=0.01, width=PANEL_W - 10.0)) edited = .true.
        call text('Sharpen', style=UI_CAPTION)
        if (slider('sharpen', 0.0, 1.5, e%sharpen, step=0.05, width=PANEL_W - 10.0)) &
            edited = .true.
        if (edited) then
            if (e%turns /= doc%pages(selected)%edit%turns) then
                doc%pages(selected)%edit = e
                call make_thumb(selected)
                fitted = .false.
            end if
            doc%pages(selected)%edit = e
            call changed()
        end if
        if (button('apply-all', 'Use for all pages', width=PANEL_W - 10.0)) then
            do k = 1, doc%n
                doc%pages(k)%edit = e
                call make_thumb(k)
            end do
            doc%defaults = e
            call changed()
        end if
        call column_end()
    end subroutine panel

    function itoa(n) result(s)
        integer, intent(in) :: n
        character(:), allocatable :: s
        character(len=16) :: b
        write(b, '(i0)') n
        s = trim(b)
    end function itoa

    function fixed(x) result(s)
        real, intent(in) :: x
        character(:), allocatable :: s
        character(len=16) :: b
        write(b, '(f0.2)') x
        s = trim(adjustl(b))
        if (s(1:1) == '.') s = '0' // s
        if (len(s) > 1) then
            if (s(1:2) == '-.') s = '-0' // s(2:)
        end if
    end function fixed
end module scan_gui
