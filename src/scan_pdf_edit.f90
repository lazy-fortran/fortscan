module scan_pdf_edit
    !! Reading an existing PDF far enough to replace or append pages by an
    !! incremental update: the original bytes stay unchanged, new objects,
    !! changed page objects and a new cross-reference section follow them.
    !! Classic xref tables, xref streams (with PNG predictors), object
    !! streams and inherited page attributes are supported; encrypted files
    !! are refused.
    use iso_fortran_env, only: int8
    use fortzip, only: zlib_decompress, ZIP_OK
    use scan_bytes, only: byte_buf_t, text_bytes, bytes_text, int_text
    implicit none
    private
    public :: pdf_obj_t, pdf_doc_t, pdf_open, pdf_page_count, pdf_page_box, pdf_page_ref, &
        pdf_get, pdf_parse, pdf_text, pdf_lookup, pdf_update_t, pdf_update_begin, &
        pdf_update_object, pdf_update_new, pdf_update_finish
    public :: O_NULL, O_BOOL, O_NUM, O_STR, O_NAME, O_ARRAY, O_DICT, O_REF

    integer, parameter :: O_NULL = 0, O_BOOL = 1, O_NUM = 2, O_STR = 3, O_NAME = 4, &
        O_ARRAY = 5, O_DICT = 6, O_REF = 7

    type :: pdf_obj_t
        !! A parsed object. Numbers, strings, names and booleans keep their
        !! source text; dictionary entries carry their key.
        integer :: kind = O_NULL
        character(:), allocatable :: text, key
        integer :: num = 0, gen = 0
        type(pdf_obj_t), allocatable :: items(:)
    end type pdf_obj_t

    type :: xref_entry_t
        integer :: kind = -1, a = 0, b = 0
    end type xref_entry_t

    type :: page_info_t
        integer :: num = 0, gen = 0
        real :: box(4) = [0.0, 0.0, 612.0, 792.0]
    end type page_info_t

    type :: pdf_doc_t
        character(:), allocatable :: s
        type(xref_entry_t), allocatable :: xref(:)
        type(pdf_obj_t) :: trailer
        type(page_info_t), allocatable :: pages(:)
        integer :: npages = 0, startxref = 0, size = 0
        integer :: root_pages = 0, root_pages_gen = 0
        logical :: xref_stream = .false.
    end type pdf_doc_t

    type :: pdf_update_t
        type(byte_buf_t) :: out
        integer, allocatable :: nums(:), offs(:), gens(:)
        integer :: n = 0, next = 0
    end type pdf_update_t

contains

    ! ---- Parsing --------------------------------------------------------

    pure logical function is_space(c)
        character, intent(in) :: c
        is_space = c == ' ' .or. c == achar(10) .or. c == achar(13) .or. c == achar(9) .or. &
            c == achar(12) .or. c == achar(0)
    end function is_space

    pure logical function is_delim(c)
        character, intent(in) :: c
        is_delim = index('()<>[]{}/%', c) > 0
    end function is_delim

    subroutine skip_space(s, p)
        character(*), intent(in) :: s
        integer, intent(inout) :: p
        do while (p <= len(s))
            if (is_space(s(p:p))) then
                p = p + 1
            else if (s(p:p) == '%') then
                do while (p <= len(s))
                    if (s(p:p) == achar(10) .or. s(p:p) == achar(13)) exit
                    p = p + 1
                end do
            else
                exit
            end if
        end do
    end subroutine skip_space

    function regular_token(s, p) result(t)
        character(*), intent(in) :: s
        integer, intent(inout) :: p
        character(:), allocatable :: t
        integer :: q
        q = p
        do while (q <= len(s))
            if (is_space(s(q:q)) .or. is_delim(s(q:q))) exit
            q = q + 1
        end do
        t = s(p:q - 1)
        p = q
    end function regular_token

    recursive subroutine pdf_parse(s, p, obj, ok)
        !! The object starting at or after p; p moves behind it.
        character(*), intent(in) :: s
        integer, intent(inout) :: p
        type(pdf_obj_t), intent(out) :: obj
        logical, intent(out) :: ok
        integer :: q, depth, n, ios, g
        type(pdf_obj_t) :: item
        type(pdf_obj_t), allocatable :: list(:)
        character(:), allocatable :: t, key
        ok = .false.
        call skip_space(s, p)
        if (p > len(s)) return
        select case (s(p:p))
        case ('/')
            q = p + 1
            t = regular_token(s, q)
            obj%kind = O_NAME
            obj%text = '/' // t
            p = q
        case ('(')
            q = p + 1
            depth = 1
            do while (q <= len(s) .and. depth > 0)
                if (s(q:q) == '\') then
                    q = q + 1
                else if (s(q:q) == '(') then
                    depth = depth + 1
                else if (s(q:q) == ')') then
                    depth = depth - 1
                end if
                q = q + 1
            end do
            if (depth /= 0) return
            obj%kind = O_STR
            obj%text = s(p:q - 1)
            p = q
        case ('[')
            p = p + 1
            allocate(list(0))
            do
                call skip_space(s, p)
                if (p > len(s)) return
                if (s(p:p) == ']') exit
                call pdf_parse(s, p, item, ok)
                if (.not. ok) return
                list = [list, item]
            end do
            p = p + 1
            obj%kind = O_ARRAY
            call move_alloc(list, obj%items)
        case ('<')
            if (p < len(s) .and. s(min(len(s), p + 1):min(len(s), p + 1)) == '<') then
                p = p + 2
                allocate(list(0))
                do
                    call skip_space(s, p)
                    if (p + 1 > len(s)) return
                    if (s(p:p + 1) == '>>') exit
                    if (s(p:p) /= '/') return
                    q = p + 1
                    key = '/' // regular_token(s, q)
                    p = q
                    call pdf_parse(s, p, item, ok)
                    if (.not. ok) return
                    item%key = key
                    list = [list, item]
                end do
                p = p + 2
                obj%kind = O_DICT
                call move_alloc(list, obj%items)
            else
                q = index(s(p:), '>')
                if (q == 0) return
                obj%kind = O_STR
                obj%text = s(p:p + q - 1)
                p = p + q
            end if
        case default
            q = p
            t = regular_token(s, q)
            if (len(t) == 0) return
            if (t == 'true' .or. t == 'false') then
                obj%kind = O_BOOL
                obj%text = t
            else if (t == 'null') then
                obj%kind = O_NULL
                obj%text = t
            else
                obj%kind = O_NUM
                obj%text = t
                ! "n g R" is a reference.
                if (verify(t, '0123456789') == 0) then
                    block
                        integer :: r
                        character(:), allocatable :: t2, t3
                        r = q
                        call skip_space(s, r)
                        t2 = regular_token(s, r)
                        if (len(t2) > 0 .and. verify(t2, '0123456789') == 0) then
                            call skip_space(s, r)
                            t3 = regular_token(s, r)
                            if (t3 == 'R') then
                                read(t, *, iostat=ios) n
                                read(t2, *, iostat=ios) g
                                obj%kind = O_REF
                                obj%num = n
                                obj%gen = g
                                q = r
                            end if
                        end if
                    end block
                end if
            end if
            p = q
        end select
        ok = .true.
    end subroutine pdf_parse

    function pdf_lookup(d, key) result(v)
        !! A dictionary's value for key, or a null object.
        type(pdf_obj_t), intent(in) :: d
        character(*), intent(in) :: key
        type(pdf_obj_t) :: v
        integer :: k
        if (d%kind /= O_DICT) return
        do k = 1, size(d%items)
            if (d%items(k)%key == key) then
                v = d%items(k)
                return
            end if
        end do
    end function pdf_lookup

    recursive function pdf_text(o) result(t)
        !! Serialised object (dictionary entries with their keys).
        type(pdf_obj_t), intent(in) :: o
        character(:), allocatable :: t
        integer :: k
        select case (o%kind)
        case (O_REF)
            t = int_text(o%num) // ' ' // int_text(o%gen) // ' R'
        case (O_ARRAY)
            t = '['
            do k = 1, size(o%items)
                t = t // ' ' // pdf_text(o%items(k))
            end do
            t = t // ' ]'
        case (O_DICT)
            t = '<<'
            do k = 1, size(o%items)
                t = t // ' ' // o%items(k)%key // ' ' // pdf_text(o%items(k))
            end do
            t = t // ' >>'
        case default
            if (allocated(o%text)) then
                t = o%text
            else
                t = 'null'
            end if
        end select
    end function pdf_text

    integer function int_of(o, default) result(v)
        type(pdf_obj_t), intent(in) :: o
        integer, intent(in) :: default
        integer :: ios
        v = default
        if (o%kind /= O_NUM) return
        read(o%text, *, iostat=ios) v
        if (ios /= 0) v = default
    end function int_of

    ! ---- Cross references ------------------------------------------------

    subroutine pdf_open(bytes, doc, error)
        integer(int8), intent(in) :: bytes(:)
        type(pdf_doc_t), intent(out) :: doc
        character(:), allocatable, intent(out) :: error
        integer :: p, off, ios, guard
        type(pdf_obj_t) :: t, root, pages
        logical :: ok, first
        character(:), allocatable :: tok
        error = ''
        doc%s = bytes_text(bytes)
        allocate(doc%xref(0), doc%pages(0))
        if (index(doc%s(1:min(1024, len(doc%s))), '%PDF-') == 0) then
            error = 'not a PDF file'
            return
        end if
        p = index(doc%s, 'startxref', back=.true.)
        if (p == 0) then
            error = 'no startxref'
            return
        end if
        p = p + 9
        call skip_space(doc%s, p)
        tok = regular_token(doc%s, p)
        read(tok, *, iostat=ios) off
        if (ios /= 0) then
            error = 'bad startxref'
            return
        end if
        doc%startxref = off
        first = .true.
        guard = 0
        do while (off > 0 .and. guard < 64)
            guard = guard + 1
            call read_section(doc, off, t, error, first)
            if (len(error) > 0) return
            if (first) then
                doc%trailer = t
                first = .false.
            end if
            root = pdf_lookup(t, '/XRefStm')
            if (root%kind == O_NUM) then
                call read_section(doc, int_of(root, 0), pages, error, .false.)
                if (len(error) > 0) return
            end if
            off = int_of(pdf_lookup(t, '/Prev'), 0)
        end do
        doc%size = int_of(pdf_lookup(doc%trailer, '/Size'), size(doc%xref))
        root = pdf_lookup(doc%trailer, '/Encrypt')
        if (root%kind /= O_NULL) then
            error = 'encrypted PDFs cannot be updated'
            return
        end if
        root = pdf_lookup(doc%trailer, '/Root')
        if (root%kind /= O_REF) then
            error = 'no document catalog'
            return
        end if
        root = pdf_get(doc, root%num)
        pages = pdf_lookup(root, '/Pages')
        if (pages%kind /= O_REF) then
            error = 'no page tree'
            return
        end if
        doc%root_pages = pages%num
        doc%root_pages_gen = pages%gen
        call walk(doc, pages%num, [0.0, 0.0, 612.0, 792.0], 0, ok)
        if (.not. ok) error = 'broken page tree'
    end subroutine pdf_open

    subroutine set_entry(doc, num, e)
        !! Keeps the newest entry: sections are read from the last one back.
        type(pdf_doc_t), intent(inout) :: doc
        integer, intent(in) :: num
        type(xref_entry_t), intent(in) :: e
        type(xref_entry_t), allocatable :: grown(:)
        if (num < 0) return
        if (num + 1 > size(doc%xref)) then
            allocate(grown(max(num + 1, 2 * size(doc%xref))))
            grown(1:size(doc%xref)) = doc%xref
            call move_alloc(grown, doc%xref)
        end if
        if (doc%xref(num + 1)%kind < 0) doc%xref(num + 1) = e
    end subroutine set_entry

    subroutine read_section(doc, off, trailer, error, newest)
        type(pdf_doc_t), intent(inout) :: doc
        integer, intent(in) :: off
        type(pdf_obj_t), intent(out) :: trailer
        character(:), allocatable, intent(out) :: error
        logical, intent(in) :: newest
        integer :: p, start, count, k, ios, o2, g
        character(:), allocatable :: t1, t2
        character :: kind
        logical :: ok
        error = ''
        p = off + 1
        call skip_space(doc%s, p)
        if (p + 3 > len(doc%s)) then
            error = 'xref offset beyond the file'
            return
        end if
        if (doc%s(p:p + 3) == 'xref') then
            p = p + 4
            do
                call skip_space(doc%s, p)
                if (p + 6 > len(doc%s)) exit
                if (doc%s(p:p + 6) == 'trailer') exit
                t1 = regular_token(doc%s, p)
                call skip_space(doc%s, p)
                t2 = regular_token(doc%s, p)
                read(t1, *, iostat=ios) start
                if (ios /= 0) exit
                read(t2, *, iostat=ios) count
                if (ios /= 0) exit
                do k = 0, count - 1
                    call skip_space(doc%s, p)
                    t1 = regular_token(doc%s, p)
                    call skip_space(doc%s, p)
                    t2 = regular_token(doc%s, p)
                    call skip_space(doc%s, p)
                    kind = doc%s(p:p)
                    p = p + 1
                    read(t1, *, iostat=ios) o2
                    read(t2, *, iostat=ios) g
                    if (kind == 'n') then
                        call set_entry(doc, start + k, xref_entry_t(1, o2, g))
                    else
                        call set_entry(doc, start + k, xref_entry_t(0, 0, 0))
                    end if
                end do
            end do
            p = p + 7
            call pdf_parse(doc%s, p, trailer, ok)
            if (.not. ok) error = 'bad trailer'
            if (newest) doc%xref_stream = .false.
        else
            call xref_stream(doc, p, trailer, error)
            if (newest) doc%xref_stream = .true.
        end if
    end subroutine read_section

    subroutine indirect_at(doc, p, dict, data, ok)
        !! "n g obj <dict> [stream ... endstream]" at p; data is the raw
        !! stream (empty if none).
        type(pdf_doc_t), intent(in) :: doc
        integer, intent(inout) :: p
        type(pdf_obj_t), intent(out) :: dict
        character(:), allocatable, intent(out) :: data
        logical, intent(out) :: ok
        character(:), allocatable :: t
        integer :: q, n, e
        type(pdf_obj_t) :: lo
        data = ''
        ok = .false.
        call skip_space(doc%s, p)
        t = regular_token(doc%s, p)
        call skip_space(doc%s, p)
        t = regular_token(doc%s, p)
        call skip_space(doc%s, p)
        t = regular_token(doc%s, p)
        if (t /= 'obj') return
        call pdf_parse(doc%s, p, dict, ok)
        if (.not. ok) return
        q = p
        call skip_space(doc%s, q)
        if (q + 5 > len(doc%s)) return
        if (doc%s(q:q + 5) /= 'stream') return
        q = q + 6
        if (doc%s(q:q) == achar(13)) q = q + 1
        if (doc%s(q:q) == achar(10)) q = q + 1
        lo = pdf_lookup(dict, '/Length')
        n = -1
        if (lo%kind == O_NUM) n = int_of(lo, -1)
        if (lo%kind == O_REF) n = int_of(pdf_get(doc, lo%num), -1)
        if (n < 0 .or. q + n - 1 > len(doc%s)) then
            e = index(doc%s(q:), 'endstream')
            if (e == 0) return
            n = e - 1
            if (n > 0) then
                if (doc%s(q + n - 1:q + n - 1) == achar(10)) n = n - 1
            end if
            if (n > 0) then
                if (doc%s(q + n - 1:q + n - 1) == achar(13)) n = n - 1
            end if
        end if
        data = doc%s(q:q + n - 1)
        p = q + n
    end subroutine indirect_at

    subroutine decoded(dict, raw, out, ok)
        !! Stream data after /FlateDecode and a PNG predictor.
        type(pdf_obj_t), intent(in) :: dict
        character(*), intent(in) :: raw
        character(:), allocatable, intent(out) :: out
        logical, intent(out) :: ok
        type(pdf_obj_t) :: f, parms
        integer(int8), allocatable :: z(:)
        integer :: status, cols, pred, rows, r, i, stride, up, a, b, c, pp, x
        integer, allocatable :: prev(:), cur(:)
        ok = .false.
        f = pdf_lookup(dict, '/Filter')
        if (f%kind == O_ARRAY) then
            if (size(f%items) /= 1) return
            f = f%items(1)
        end if
        if (f%kind == O_NULL) then
            out = raw
            ok = .true.
            return
        end if
        if (f%text /= '/FlateDecode') return
        call zlib_decompress(text_bytes(raw), z, status)
        if (status /= ZIP_OK) return
        out = bytes_text(z)
        parms = pdf_lookup(dict, '/DecodeParms')
        if (parms%kind == O_ARRAY) then
            if (size(parms%items) > 0) parms = parms%items(1)
        end if
        pred = int_of(pdf_lookup(parms, '/Predictor'), 1)
        if (pred < 10) then
            ok = pred == 1
            return
        end if
        cols = int_of(pdf_lookup(parms, '/Columns'), 1)
        stride = cols + 1
        rows = len(out) / stride
        allocate(prev(cols), cur(cols))
        prev = 0
        block
            character(:), allocatable :: res
            allocate(character(len=rows * cols) :: res)
            do r = 0, rows - 1
                up = ichar(out(r * stride + 1:r * stride + 1))
                do i = 1, cols
                    x = ichar(out(r * stride + 1 + i:r * stride + 1 + i))
                    a = 0
                    if (i > 1) a = cur(i - 1)
                    b = prev(i)
                    c = 0
                    if (i > 1) c = prev(i - 1)
                    select case (up)
                    case (1)
                        x = x + a
                    case (2)
                        x = x + b
                    case (3)
                        x = x + (a + b) / 2
                    case (4)
                        pp = a + b - c
                        if (abs(pp - a) <= abs(pp - b) .and. abs(pp - a) <= abs(pp - c)) then
                            x = x + a
                        else if (abs(pp - b) <= abs(pp - c)) then
                            x = x + b
                        else
                            x = x + c
                        end if
                    end select
                    cur(i) = iand(x, 255)
                    res(r * cols + i:r * cols + i) = achar(cur(i))
                end do
                prev = cur
            end do
            out = res
        end block
        ok = .true.
    end subroutine decoded

    subroutine xref_stream(doc, p0, trailer, error)
        type(pdf_doc_t), intent(inout) :: doc
        integer, intent(in) :: p0
        type(pdf_obj_t), intent(out) :: trailer
        character(:), allocatable, intent(out) :: error
        character(:), allocatable :: raw, d
        integer :: p, w(3), k, j, start, count, pos, f(3), nsub
        type(pdf_obj_t) :: wo, idx
        logical :: ok
        error = ''
        p = p0
        call indirect_at(doc, p, trailer, raw, ok)
        if (.not. ok) then
            error = 'cross-reference stream expected'
            return
        end if
        call decoded(trailer, raw, d, ok)
        if (.not. ok) then
            error = 'unsupported cross-reference stream encoding'
            return
        end if
        wo = pdf_lookup(trailer, '/W')
        if (wo%kind /= O_ARRAY .or. size(wo%items) /= 3) then
            error = 'bad /W'
            return
        end if
        do k = 1, 3
            w(k) = int_of(wo%items(k), 0)
        end do
        idx = pdf_lookup(trailer, '/Index')
        if (idx%kind == O_ARRAY) then
            nsub = size(idx%items) / 2
        else
            nsub = 1
        end if
        pos = 1
        do j = 1, nsub
            if (idx%kind == O_ARRAY) then
                start = int_of(idx%items(2 * j - 1), 0)
                count = int_of(idx%items(2 * j), 0)
            else
                start = 0
                count = int_of(pdf_lookup(trailer, '/Size'), 0)
            end if
            do k = 0, count - 1
                if (pos + sum(w) - 1 > len(d)) exit
                f(1) = 1
                if (w(1) > 0) f(1) = field(pos, w(1))
                f(2) = field(pos + w(1), w(2))
                f(3) = field(pos + w(1) + w(2), w(3))
                pos = pos + sum(w)
                select case (f(1))
                case (0)
                    call set_entry(doc, start + k, xref_entry_t(0, 0, 0))
                case (1)
                    call set_entry(doc, start + k, xref_entry_t(1, f(2), f(3)))
                case (2)
                    call set_entry(doc, start + k, xref_entry_t(2, f(2), f(3)))
                end select
            end do
        end do
    contains
        integer function field(at, width)
            integer, intent(in) :: at, width
            integer :: i
            field = 0
            do i = 0, width - 1
                field = 256 * field + ichar(d(at + i:at + i))
            end do
        end function field
    end subroutine xref_stream

    recursive function pdf_get(doc, num) result(obj)
        !! Object num (its dictionary when it is a stream).
        type(pdf_doc_t), intent(in) :: doc
        integer, intent(in) :: num
        type(pdf_obj_t) :: obj
        character(:), allocatable :: raw, d
        type(pdf_obj_t) :: sd
        integer :: p, n, first, k, onum, ooff, ios
        logical :: ok
        character(:), allocatable :: tok
        if (num < 0 .or. num + 1 > size(doc%xref)) return
        select case (doc%xref(num + 1)%kind)
        case (1)
            p = doc%xref(num + 1)%a + 1
            call indirect_at(doc, p, obj, raw, ok)
        case (2)
            p = doc%xref(doc%xref(num + 1)%a + 1)%a + 1
            if (doc%xref(doc%xref(num + 1)%a + 1)%kind /= 1) return
            call indirect_at(doc, p, sd, raw, ok)
            if (.not. ok) return
            call decoded(sd, raw, d, ok)
            if (.not. ok) return
            n = int_of(pdf_lookup(sd, '/N'), 0)
            first = int_of(pdf_lookup(sd, '/First'), 0)
            p = 1
            do k = 0, n - 1
                call skip_space(d, p)
                tok = regular_token(d, p)
                read(tok, *, iostat=ios) onum
                call skip_space(d, p)
                tok = regular_token(d, p)
                read(tok, *, iostat=ios) ooff
                if (k == doc%xref(num + 1)%b .or. onum == num) then
                    p = first + ooff + 1
                    call pdf_parse(d, p, obj, ok)
                    return
                end if
            end do
        end select
    end function pdf_get

    recursive subroutine walk(doc, num, box, depth, ok)
        type(pdf_doc_t), intent(inout) :: doc
        integer, intent(in) :: num, depth
        real, intent(in) :: box(4)
        logical, intent(out) :: ok
        type(pdf_obj_t) :: node, kids, t, mb
        type(page_info_t), allocatable :: grown(:)
        real :: b(4)
        integer :: k, ios
        logical :: is_page
        ok = .false.
        if (depth > 64) return
        node = pdf_get(doc, num)
        if (node%kind /= O_DICT) return
        b = box
        mb = pdf_lookup(node, '/MediaBox')
        if (mb%kind == O_REF) mb = pdf_get(doc, mb%num)
        if (mb%kind == O_ARRAY .and. size(mb%items) == 4) then
            do k = 1, 4
                read(mb%items(k)%text, *, iostat=ios) b(k)
            end do
        end if
        t = pdf_lookup(node, '/Type')
        kids = pdf_lookup(node, '/Kids')
        if (kids%kind == O_REF) kids = pdf_get(doc, kids%num)
        is_page = .false.
        if (t%kind == O_NAME) is_page = t%text == '/Page'
        if (kids%kind == O_ARRAY .and. .not. is_page) then
            do k = 1, size(kids%items)
                if (kids%items(k)%kind /= O_REF) return
                call walk(doc, kids%items(k)%num, b, depth + 1, ok)
                if (.not. ok) return
            end do
        else
            if (doc%npages == size(doc%pages)) then
                allocate(grown(max(16, 2 * size(doc%pages))))
                grown(1:doc%npages) = doc%pages(1:doc%npages)
                call move_alloc(grown, doc%pages)
            end if
            doc%npages = doc%npages + 1
            doc%pages(doc%npages)%num = num
            doc%pages(doc%npages)%gen = doc%xref(num + 1)%b
            if (doc%xref(num + 1)%kind == 2) doc%pages(doc%npages)%gen = 0
            doc%pages(doc%npages)%box = b
        end if
        ok = .true.
    end subroutine walk

    integer function pdf_page_count(doc)
        type(pdf_doc_t), intent(in) :: doc
        pdf_page_count = doc%npages
    end function pdf_page_count

    function pdf_page_box(doc, k) result(box)
        !! MediaBox of page k (inherited if need be): llx lly urx ury.
        type(pdf_doc_t), intent(in) :: doc
        integer, intent(in) :: k
        real :: box(4)
        box = doc%pages(k)%box
    end function pdf_page_box

    subroutine pdf_page_ref(doc, k, num, gen)
        type(pdf_doc_t), intent(in) :: doc
        integer, intent(in) :: k
        integer, intent(out) :: num, gen
        num = doc%pages(k)%num
        gen = doc%pages(k)%gen
    end subroutine pdf_page_ref

    ! ---- Incremental update ----------------------------------------------

    subroutine pdf_update_begin(doc, up)
        type(pdf_doc_t), intent(in) :: doc
        type(pdf_update_t), intent(out) :: up
        call up%out%put(doc%s)
        if (doc%s(len(doc%s):len(doc%s)) /= achar(10)) call up%out%put(achar(10))
        allocate(up%nums(16), up%offs(16), up%gens(16))
        up%next = max(doc%size, size(doc%xref))
    end subroutine pdf_update_begin

    integer function pdf_update_new(up) result(num)
        type(pdf_update_t), intent(inout) :: up
        num = up%next
        up%next = up%next + 1
    end function pdf_update_new

    subroutine pdf_update_object(up, num, gen, dict, stream)
        !! Writes (a new version of) object num.
        type(pdf_update_t), intent(inout) :: up
        integer, intent(in) :: num, gen
        character(*), intent(in) :: dict
        integer(int8), intent(in), optional :: stream(:)
        if (up%n == size(up%nums)) then
            up%nums = [up%nums, up%nums]
            up%offs = [up%offs, up%offs]
            up%gens = [up%gens, up%gens]
        end if
        up%n = up%n + 1
        up%nums(up%n) = num
        up%gens(up%n) = gen
        up%offs(up%n) = up%out%n
        call up%out%put(int_text(num) // ' ' // int_text(gen) // ' obj' // achar(10))
        if (present(stream)) then
            call up%out%put(dict(1:len(dict) - 2) // ' /Length ' // int_text(size(stream)) // &
                ' >>' // achar(10) // 'stream' // achar(10))
            call up%out%put_bytes(stream)
            call up%out%put(achar(10) // 'endstream')
        else
            call up%out%put(dict)
        end if
        call up%out%put(achar(10) // 'endobj' // achar(10))
    end subroutine pdf_update_object

    subroutine pdf_update_finish(doc, up, bytes)
        !! The new cross-reference section, in the form of the previous one.
        type(pdf_doc_t), intent(in) :: doc
        type(pdf_update_t), intent(inout) :: up
        integer(int8), allocatable, intent(out) :: bytes(:)
        integer, allocatable :: order(:)
        integer :: k, j, i, start, xref_at, xnum, tmp
        character(:), allocatable :: tail, index_text
        character(len=24) :: line
        type(byte_buf_t) :: data
        type(pdf_obj_t) :: v
        tail = ' /Root ' // pdf_text(pdf_lookup(doc%trailer, '/Root'))
        v = pdf_lookup(doc%trailer, '/Info')
        if (v%kind /= O_NULL) tail = tail // ' /Info ' // pdf_text(v)
        v = pdf_lookup(doc%trailer, '/ID')
        if (v%kind /= O_NULL) tail = tail // ' /ID ' // pdf_text(v)
        tail = tail // ' /Prev ' // int_text(doc%startxref)
        if (doc%xref_stream) then
            xnum = pdf_update_new(up)
            call record(xnum, 0, up%out%n)
        end if
        ! Entries sorted by object number.
        order = [(k, k = 1, up%n)]
        do k = 2, up%n
            j = k
            do while (j > 1)
                if (up%nums(order(j - 1)) <= up%nums(order(j))) exit
                tmp = order(j)
                order(j) = order(j - 1)
                order(j - 1) = tmp
                j = j - 1
            end do
        end do
        xref_at = up%out%n
        if (.not. doc%xref_stream) then
            call up%out%put('xref' // achar(10))
            k = 1
            do while (k <= up%n)
                start = up%nums(order(k))
                j = k
                do while (j < up%n)
                    if (up%nums(order(j + 1)) /= up%nums(order(j)) + 1) exit
                    j = j + 1
                end do
                call up%out%put(int_text(start) // ' ' // int_text(j - k + 1) // achar(10))
                do i = k, j
                    write(line, '(i10.10, a, i5.5, a)') up%offs(order(i)), ' ', &
                        up%gens(order(i)), ' n'
                    call up%out%put(line(1:18) // achar(13) // achar(10))
                end do
                k = j + 1
            end do
            call up%out%put('trailer' // achar(10) // '<< /Size ' // int_text(up%next) // &
                tail // ' >>' // achar(10))
        else
            index_text = ''
            k = 1
            do while (k <= up%n)
                start = up%nums(order(k))
                j = k
                do while (j < up%n)
                    if (up%nums(order(j + 1)) /= up%nums(order(j)) + 1) exit
                    j = j + 1
                end do
                index_text = index_text // ' ' // int_text(start) // ' ' // int_text(j - k + 1)
                do i = k, j
                    call data%put(achar(1) // be(up%offs(order(i)), 4) // be(up%gens(order(i)), 2))
                end do
                k = j + 1
            end do
            call up%out%put(int_text(xnum) // ' 0 obj' // achar(10) // '<< /Type /XRef /Size ' // &
                int_text(up%next) // ' /W [1 4 2] /Index [' // index_text // ' ]' // tail // &
                ' /Length ' // int_text(data%n) // ' >>' // achar(10) // 'stream' // achar(10))
            call up%out%put_bytes(data%data())
            call up%out%put(achar(10) // 'endstream' // achar(10) // 'endobj' // achar(10))
        end if
        call up%out%put('startxref' // achar(10) // int_text(xref_at) // achar(10) // &
            '%%EOF' // achar(10))
        bytes = up%out%data()
    contains
        subroutine record(num, gen, off)
            integer, intent(in) :: num, gen, off
            if (up%n == size(up%nums)) then
                up%nums = [up%nums, up%nums]
                up%offs = [up%offs, up%offs]
                up%gens = [up%gens, up%gens]
            end if
            up%n = up%n + 1
            up%nums(up%n) = num
            up%gens(up%n) = gen
            up%offs(up%n) = off
        end subroutine record
        function be(v, n) result(s)
            integer, intent(in) :: v, n
            character(len=n) :: s
            integer :: q
            do q = n, 1, -1
                s(q:q) = achar(iand(ishft(v, -8 * (n - q)), 255))
            end do
        end function be
    end subroutine pdf_update_finish
end module scan_pdf_edit
