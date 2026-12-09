program test_gui
    !! Stage 3 gate: the scanning window driven headlessly by injected
    !! clicks and text imports three pages, moves the third to the front,
    !! switches background flattening off and automatic levels on for all
    !! pages, picks 150 dpi and exports a PDF. pdfinfo and pdftoppm check
    !! the page count, the order (by a black block at a different place on
    !! each page) and white paper from the automatic white point.
    use iso_fortran_env, only: int8
    use fortui
    use fortui_backend_headless, only: headless_backend_t
    use fortui_testing, only: ui_node_rect, ui_inject_pointer, ui_inject_text, ui_inject_key
    use fortpix, only: u8, to_byte
    use scan_bytes, only: read_file, bytes_text
    use scan_image, only: save_png, load_page
    use scan_document, only: document_t
    use scan_gui, only: gui_setup, gui_frame, gui_document, gui_status
    implicit none
    character(:), allocatable :: dir, info
    integer(int8), allocatable :: img(:, :, :), back(:, :, :), bytes(:)
    type(document_t), pointer :: doc
    character(len=1), parameter :: NAMES(3) = ['a', 'b', 'c']
    integer :: failures, stat, k, j, code, bx(3), by(3)
    real :: dpi
    logical :: ok
    failures = 0
    dir = scratch_dir('gui')
    ! Block centres at 100 dpi on 210 x 297 mm (827 x 1169 px) per page.
    bx = [150, 410, 650]
    by = [200, 580, 950]
    do k = 1, 3
        allocate(img(3, 827, 1169))
        img = to_byte(190)
        img(:, 100:780, 400:404) = to_byte(30)
        img(:, bx(k) - 60:bx(k) + 60, by(k) - 60:by(k) + 60) = to_byte(25)
        call save_png(dir // '/' // NAMES(k) // '.png', img, ok)
        call check(ok, 'write page ' // NAMES(k))
        deallocate(img)
    end do

    call ui_init(headless_backend_t(), 1400, 900, 'fortscan', stat=stat)
    call check(stat == 0, 'headless window')
    call gui_setup(dir)
    call frames(2)
    do k = 1, 3
        call click('import-path')
        call ui_inject_text(dir // '/' // NAMES(k) // '.png')
        call frames(2)
        call click('import')
    end do
    doc => gui_document()
    call check(doc%n == 3, 'three pages imported: ' // gui_status())
    call click('main/up')
    call click('main/up')
    call check(order() == 'cab', 'the third page moved to the front: ' // order())
    call click('main/flatten')
    call click('main/apply-all')
    call check(all([(.not. doc%pages(j)%edit%flatten .and. doc%pages(j)%edit%auto_levels, &
        j = 1, 3)]), 'edit applied to all pages')
    call click('main/dpi')
    call click('main/dpi.list/item#1')
    call check(abs(doc%dpi - 150.0) < 1e-3, '150 dpi chosen')
    call click('export-path')
    call ui_inject_key(KEY_END)
    do k = 1, 8
        call ui_inject_key(KEY_BACKSPACE)
        call frames(1)
    end do
    call ui_inject_text(dir // '/gui.pdf')
    call frames(2)
    call click('export')
    call check(index(gui_status(), 'exported') == 1, 'export: ' // gui_status())

    call execute_command_line('pdfinfo "' // dir // '/gui.pdf" > "' // dir // '/info.txt" 2>&1', &
        exitstat=code)
    call read_file(dir // '/info.txt', bytes, ok)
    info = bytes_text(bytes)
    call check(code == 0 .and. index(info, 'Pages:           3') > 0, 'pdfinfo: three pages')
    call check(index(info, '595.276 x 841.89 pts (A4)') > 0, 'pdfinfo: A4 pages')
    call execute_command_line('pdftoppm -r 100 -png "' // dir // '/gui.pdf" "' // dir // '/rt"', &
        exitstat=code)
    call check(code == 0, 'pdftoppm renders')
    do k = 1, 3
        call load_page(dir // '/rt-' // achar(48 + k) // '.png', back, dpi, ok)
        call check(ok, 'read rendered page')
        if (.not. ok) cycle
        j = index('abc', order_at(k))
        call check(maxval(u8(back(:, bx(j) - 30:bx(j) + 30, by(j) - 30:by(j) + 30))) < 40, &
            'page ' // achar(48 + k) // ' shows block ' // order_at(k))
        call check(minval(u8(back(:, 40:780:20, 430:500:10))) >= 250, &
            'page ' // achar(48 + k) // ': automatic white point makes paper white')
    end do

    if (failures > 0) error stop 'gui gate failed'
    print '(a)', 'gui: all checks passed'
contains
    character function order_at(k)
        integer, intent(in) :: k
        character(len=3), parameter :: EXPECTED = 'cab'
        order_at = EXPECTED(k:k)
    end function order_at

    function order() result(s)
        character(len=3) :: s
        integer :: i, n
        s = '???'
        do i = 1, min(3, doc%n)
            n = len(doc%pages(i)%name)
            s(i:i) = doc%pages(i)%name(n - 4:n - 4)
        end do
    end function order

    subroutine frames(n)
        integer, intent(in) :: n
        integer :: i
        do i = 1, n
            call ui_frame_begin()
            call gui_frame()
            call ui_present()
        end do
    end subroutine frames

    subroutine click(id)
        character(*), intent(in) :: id
        real :: x, y, w, h
        if (.not. ui_node_rect(id, x, y, w, h)) then
            call check(.false., 'no widget ' // id)
            return
        end if
        call ui_inject_pointer(x + 0.5 * w, y + 0.5 * h, .true.)
        call frames(1)
        call ui_inject_pointer(x + 0.5 * w, y + 0.5 * h, .false.)
        call frames(2)
    end subroutine click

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
end program test_gui
