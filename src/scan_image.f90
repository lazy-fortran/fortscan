module scan_image
    !! Page images from PNG or JPEG bytes as RGB arrays, with the resolution
    !! stored in the file (JFIF density or PNG pHYs) when there is one.
    use iso_fortran_env, only: int8
    use fortimg, only: image_t, image_decode, image_convert, png_encode, IMG_OK
    use scan_bytes, only: read_file, write_file
    implicit none
    private
    public :: decode_page, load_page, save_png, stored_dpi

contains

    subroutine decode_page(bytes, rgb, dpi, ok)
        !! dpi is 0 when the file does not say.
        integer(int8), intent(in) :: bytes(:)
        integer(int8), allocatable, intent(out) :: rgb(:, :, :)
        real, intent(out) :: dpi
        logical, intent(out) :: ok
        type(image_t) :: img
        integer :: status
        call image_decode(bytes, img, status, upright=.true.)
        ok = status == IMG_OK
        dpi = 0.0
        if (.not. ok) return
        if (img%channels /= 3) call image_convert(img, 3)
        call move_alloc(img%pixels, rgb)
        dpi = stored_dpi(bytes)
    end subroutine decode_page

    subroutine load_page(path, rgb, dpi, ok)
        character(*), intent(in) :: path
        integer(int8), allocatable, intent(out) :: rgb(:, :, :)
        real, intent(out) :: dpi
        logical, intent(out) :: ok
        integer(int8), allocatable :: bytes(:)
        call read_file(path, bytes, ok)
        dpi = 0.0
        if (.not. ok) return
        call decode_page(bytes, rgb, dpi, ok)
    end subroutine load_page

    subroutine save_png(path, rgb, ok)
        character(*), intent(in) :: path
        integer(int8), intent(in) :: rgb(:, :, :)
        logical, intent(out) :: ok
        type(image_t) :: img
        integer(int8), allocatable :: bytes(:)
        img%width = size(rgb, 2)
        img%height = size(rgb, 3)
        img%channels = 3
        img%pixels = rgb
        call png_encode(img, bytes, 1)
        call write_file(path, bytes, ok)
    end subroutine save_png

    real function stored_dpi(b) result(dpi)
        !! Horizontal resolution from a JPEG's JFIF segment or a PNG's pHYs
        !! chunk; 0 if absent or without physical units.
        integer(int8), intent(in) :: b(:)
        integer :: p, n, len_seg, units, xd
        dpi = 0.0
        n = size(b)
        if (n > 20 .and. u(1) == 255 .and. u(2) == 216) then
            p = 3
            do while (p + 3 <= n)
                if (u(p) /= 255) return
                len_seg = 256 * u(p + 2) + u(p + 3)
                if (u(p + 1) == 224 .and. p + 15 <= n) then
                    if (u(p + 4) == 74 .and. u(p + 5) == 70 .and. u(p + 6) == 73 .and. &
                        u(p + 7) == 70) then
                        units = u(p + 11)
                        xd = 256 * u(p + 12) + u(p + 13)
                        if (units == 1) dpi = real(xd)
                        if (units == 2) dpi = real(xd) * 2.54
                        return
                    end if
                end if
                if (u(p + 1) == 218) return
                p = p + 2 + len_seg
            end do
        else if (n > 33 .and. u(1) == 137 .and. u(2) == 80) then
            p = 9
            do while (p + 12 <= n)
                len_seg = be32(p)
                if (achar(u(p + 4)) // achar(u(p + 5)) // achar(u(p + 6)) // achar(u(p + 7)) &
                    == 'pHYs' .and. p + 16 <= n) then
                    if (u(p + 16) == 1) dpi = real(be32(p + 8)) * 0.0254
                    return
                end if
                if (achar(u(p + 4)) // achar(u(p + 5)) // achar(u(p + 6)) // achar(u(p + 7)) &
                    == 'IDAT') return
                p = p + 12 + len_seg
            end do
        end if
    contains
        integer function u(i)
            integer, intent(in) :: i
            u = iand(int(b(i)), 255)
        end function u
        integer function be32(i)
            integer, intent(in) :: i
            be32 = ior(ior(ishft(u(i), 24), ishft(u(i + 1), 16)), ior(ishft(u(i + 2), 8), u(i + 3)))
        end function be32
    end function stored_dpi
end module scan_image
