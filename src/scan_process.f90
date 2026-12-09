module scan_process
    !! The non-destructive edit of a page and its rendering: orientation,
    !! perspective, background, skew, black and white points, exact paper
    !! fit, sharpening and colour mode.
    use iso_fortran_env, only: int8
    use fortpix, only: u8, to_byte, pix_rotate90, pix_flip, pix_find_page, pix_warp_quad, &
        pix_flatten_background, pix_estimate_skew, pix_deskew, pix_document_auto_levels, &
        pix_document_levels, pix_fit_paper, pix_unsharp, pix_gray, pix_sauvola
    use scan_pdf, only: PDF_COLOR, PDF_GRAY, PDF_BW, PDF_LOSSLESS
    implicit none
    private
    public :: paper_t, edit_t, render_info_t, paper_named, paper_pixels, paper_points
    public :: render_page, interleave_duplex, fit_dpi
    public :: MODE_COLOR, MODE_GRAY, MODE_BW, MODE_LOSSLESS

    integer, parameter :: MODE_COLOR = PDF_COLOR, MODE_GRAY = PDF_GRAY, MODE_BW = PDF_BW, &
        MODE_LOSSLESS = PDF_LOSSLESS
    integer, parameter :: PAPER_FILL(3) = [255, 255, 255]

    type :: paper_t
        !! Physical page size in millimetres.
        character(:), allocatable :: name
        real :: width_mm = 210.0, height_mm = 297.0
    end type paper_t

    type :: edit_t
        !! What happens to a raw scan; manual black and white points apply
        !! when auto_levels is off, a manual skew when auto_skew is off.
        integer :: turns = 0
        logical :: flip = .false., dewarp = .false.
        logical :: flatten = .true., deskew = .true., auto_skew = .true.
        real :: skew = 0.0
        logical :: auto_levels = .true.
        real :: black = 0.0, white = 255.0, knee = 0.0
        real :: sharpen = 0.4
        integer :: mode = MODE_COLOR, quality = 85
        logical :: centre = .true.
    end type edit_t

    type :: render_info_t
        !! What the automatic steps found.
        real :: skew = 0.0, black = 0.0, white = 255.0
        logical :: page_found = .false.
    end type render_info_t

contains

    function paper_named(name, ok) result(p)
        !! a4, a5, a3, letter, legal, or WIDTHxHEIGHT in millimetres.
        character(*), intent(in) :: name
        logical, intent(out) :: ok
        type(paper_t) :: p
        integer :: x, ios
        ok = .true.
        p%name = name
        select case (name)
        case ('a4', 'A4')
            p%width_mm = 210.0
            p%height_mm = 297.0
        case ('a5', 'A5')
            p%width_mm = 148.0
            p%height_mm = 210.0
        case ('a3', 'A3')
            p%width_mm = 297.0
            p%height_mm = 420.0
        case ('letter')
            p%width_mm = 215.9
            p%height_mm = 279.4
        case ('legal')
            p%width_mm = 215.9
            p%height_mm = 355.6
        case default
            x = index(name, 'x')
            ok = x > 1
            if (.not. ok) return
            read(name(1:x - 1), *, iostat=ios) p%width_mm
            ok = ios == 0
            if (.not. ok) return
            read(name(x + 1:), *, iostat=ios) p%height_mm
            if (index(name(x + 1:), 'mm') > 0) &
                read(name(x + 1:x + index(name(x + 1:), 'mm') - 1), *, iostat=ios) p%height_mm
            ok = ios == 0 .and. p%width_mm > 0 .and. p%height_mm > 0
        end select
    end function paper_named

    pure subroutine paper_pixels(p, dpi, w, h)
        type(paper_t), intent(in) :: p
        real, intent(in) :: dpi
        integer, intent(out) :: w, h
        w = nint(p%width_mm / 25.4 * dpi)
        h = nint(p%height_mm / 25.4 * dpi)
    end subroutine paper_pixels

    pure subroutine paper_points(p, w, h)
        type(paper_t), intent(in) :: p
        real, intent(out) :: w, h
        w = p%width_mm / 25.4 * 72.0
        h = p%height_mm / 25.4 * 72.0
    end subroutine paper_points

    pure real function fit_dpi(w, h, p)
        !! Resolution at which a w x h pixel image without stored resolution
        !! just fits the paper.
        integer, intent(in) :: w, h
        type(paper_t), intent(in) :: p
        fit_dpi = max(real(w) / (p%width_mm / 25.4), real(h) / (p%height_mm / 25.4))
    end function fit_dpi

    subroutine render_page(raw, src_dpi, e, paper, dpi, out, info)
        !! The finished page at dpi with exactly the paper's pixel size. B&W
        !! pages come out as pure black and white RGB.
        integer(int8), intent(in) :: raw(:, :, :)
        real, intent(in) :: src_dpi, dpi
        type(edit_t), intent(in) :: e
        type(paper_t), intent(in) :: paper
        integer(int8), allocatable, intent(out) :: out(:, :, :)
        type(render_info_t), intent(out) :: info
        integer(int8), allocatable :: a(:, :, :), b(:, :, :), g(:, :)
        logical, allocatable :: ink(:, :)
        real :: quad(2, 4), black, white
        integer :: w, h, k

        if (modulo(e%turns, 4) /= 0) then
            call pix_rotate90(raw, modulo(e%turns, 4), a)
        else
            a = raw
        end if
        if (e%flip) then
            call pix_flip(a, .true., b)
            call move_alloc(b, a)
        end if
        if (e%dewarp) then
            call pix_find_page(a, quad, info%page_found)
            if (info%page_found) then
                call paper_pixels(paper, src_dpi, w, h)
                call pix_warp_quad(a, quad, w, h, b)
                call move_alloc(b, a)
            end if
        end if
        if (e%flatten) then
            call pix_flatten_background(a, max(8, nint(src_dpi / 10.0)), b)
            call move_alloc(b, a)
        end if
        if (e%deskew) then
            if (e%auto_skew) then
                info%skew = pix_estimate_skew(a, 10.0)
            else
                info%skew = e%skew
            end if
            if (abs(info%skew) > 0.02) then
                call pix_deskew(a, info%skew, PAPER_FILL, b)
                call move_alloc(b, a)
            end if
        end if
        if (e%auto_levels) then
            call pix_document_auto_levels(a, black, white)
        else
            black = e%black
            white = e%white
        end if
        info%black = black
        info%white = white
        if (black > 0.0 .or. white < 255.0 .or. e%knee > 0.0) then
            call pix_document_levels(a, black, white, e%knee, b)
            call move_alloc(b, a)
        end if
        call paper_pixels(paper, dpi, w, h)
        call pix_fit_paper(a, src_dpi, dpi, w, h, e%centre, PAPER_FILL, b)
        call move_alloc(b, a)
        if (e%sharpen > 0.0 .and. e%mode /= MODE_BW) then
            call pix_unsharp(a, max(0.6, dpi / 300.0), e%sharpen, 2.0, b)
            call move_alloc(b, a)
        end if
        if (e%mode == MODE_BW) then
            call pix_gray(a, g)
            call pix_sauvola(g, max(15, nint(dpi / 10.0)) / 2 * 2 + 1, 0.2, ink)
            ! Paper and faint marks stay white even where the window is flat.
            do k = 1, 3
                where (ink .and. u8(g) < 200)
                    a(k, :, :) = to_byte(0)
                elsewhere
                    a(k, :, :) = to_byte(255)
                end where
            end do
        end if
        call move_alloc(a, out)
    end subroutine render_page

    function interleave_duplex(n) result(order)
        !! Page order of a manual duplex stack: the first n/2 inputs are the
        !! fronts 1, 3, 5, ..., the rest the backs scanned after flipping the
        !! stack, so in reverse order ..., 6, 4, 2.
        integer, intent(in) :: n
        integer, allocatable :: order(:)
        integer :: k, fronts
        fronts = (n + 1) / 2
        allocate(order(n))
        do k = 1, fronts
            order(2 * k - 1) = k
        end do
        do k = 1, n - fronts
            order(2 * k) = n - k + 1
        end do
    end function interleave_duplex
end module scan_process
