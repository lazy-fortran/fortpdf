module fortpdf_doc
    !! PDF documents: pages of any size with content streams of rectangles,
    !! lines, paths, clipping, text and images, written as PDF 1.7 with
    !! compressed streams. Coordinates are points from the top left of the
    !! page, y downwards, as layouts have them; text is placed by its
    !! baseline. Fonts are TrueType or CFF faces embedded as subsets with a
    !! `ToUnicode` map, so text can be selected and searched; bitmap-only
    !! faces are referenced by name. Images are RGBA pixels
    !! (alpha as a soft mask) or JPEG files passed through.
    use iso_fortran_env, only: int8, int64
    use fortstd, only: status_t, status_fail, builder_t, bytes_to_str, str_to_bytes, read_file, &
        write_file, utf8_next, u8, u16be, STD_ERR_ARGUMENT
    use fortzip, only: zlib_compress
    use fortpdf_font, only: pdf_font_t, font_load, font_glyph, font_advance, font_subset
    implicit none
    private

    type :: page_t
        real :: w = 595.276, h = 841.89
        type(builder_t) :: content
    end type page_t

    type :: image_rec_t
        integer :: w = 0, h = 0, comps = 3
        logical :: jpeg = .false.
        integer(int8), allocatable :: data(:), alpha(:)
    end type image_rec_t

    type, public :: pdf_t
        type(page_t), allocatable :: pages(:)
        integer :: n_pages = 0
        type(pdf_font_t), allocatable :: fonts(:)
        character(len=512), allocatable :: font_keys(:)
        integer :: n_fonts = 0
        type(image_rec_t), allocatable :: images(:)
        integer :: n_images = 0
        real :: tz = 100.0      ! the page's horizontal text scaling, percent
        ! the opacities used, each a graphics state /GA<k> of every page
        real, allocatable :: opacities(:)
    end type pdf_t

    public :: pdf_page, pdf_rect, pdf_line, pdf_move_to, pdf_line_to, pdf_curve_to, pdf_close_path, &
        pdf_fill, pdf_stroke, pdf_opacity, pdf_save, pdf_restore, pdf_turn, pdf_clip_rect, pdf_font_file, pdf_font_bytes, &
        pdf_text, pdf_text_width, pdf_image_rgba, pdf_image_jpeg, pdf_draw_image, pdf_bytes, pdf_write

contains

    ! --- pages and drawing -------------------------------------------------------

    subroutine pdf_page(pdf, w, h)
        !! A new page of w by h points; drawing goes to it.
        type(pdf_t), intent(inout) :: pdf
        real, intent(in) :: w, h
        type(page_t), allocatable :: grown(:)
        integer :: k
        pdf%tz = 100.0
        if (.not. allocated(pdf%pages)) allocate (pdf%pages(8))
        if (pdf%n_pages == size(pdf%pages)) then
            allocate (grown(2 * pdf%n_pages))
            do k = 1, pdf%n_pages
                grown(k)%w = pdf%pages(k)%w
                grown(k)%h = pdf%pages(k)%h
                call move_builder(pdf%pages(k)%content, grown(k)%content)
            end do
            call move_alloc(grown, pdf%pages)
        end if
        pdf%n_pages = pdf%n_pages + 1
        pdf%pages(pdf%n_pages)%w = w
        pdf%pages(pdf%n_pages)%h = h
    end subroutine pdf_page

    subroutine move_builder(a, b)
        type(builder_t), intent(inout) :: a, b
        call b%add(a%str())
        call a%clear()
    end subroutine move_builder

    subroutine pdf_rect(pdf, x, y, w, h, rgb)
        !! A filled rectangle, top left (x, y), colour 0xRRGGBB.
        type(pdf_t), intent(inout) :: pdf
        real, intent(in) :: x, y, w, h
        integer, intent(in) :: rgb
        call emit(pdf, colour(rgb, "rg") // " " // num(x) // " " // num(flip(pdf, y + h)) // " " // num(w) // &
            " " // num(h) // " re f")
    end subroutine pdf_rect

    subroutine pdf_line(pdf, x0, y0, x1, y1, width, rgb)
        !! A straight line of `width` points.
        type(pdf_t), intent(inout) :: pdf
        real, intent(in) :: x0, y0, x1, y1, width
        integer, intent(in) :: rgb
        call emit(pdf, "q " // colour(rgb, "RG") // " " // num(width) // " w " // num(x0) // " " // &
            num(flip(pdf, y0)) // " m " // num(x1) // " " // num(flip(pdf, y1)) // " l S Q")
    end subroutine pdf_line

    subroutine pdf_move_to(pdf, x, y)
        type(pdf_t), intent(inout) :: pdf
        real, intent(in) :: x, y
        call emit(pdf, num(x) // " " // num(flip(pdf, y)) // " m")
    end subroutine pdf_move_to

    subroutine pdf_line_to(pdf, x, y)
        type(pdf_t), intent(inout) :: pdf
        real, intent(in) :: x, y
        call emit(pdf, num(x) // " " // num(flip(pdf, y)) // " l")
    end subroutine pdf_line_to

    subroutine pdf_curve_to(pdf, x1, y1, x2, y2, x3, y3)
        !! A cubic Bezier curve with control points 1 and 2 to point 3.
        type(pdf_t), intent(inout) :: pdf
        real, intent(in) :: x1, y1, x2, y2, x3, y3
        call emit(pdf, num(x1) // " " // num(flip(pdf, y1)) // " " // num(x2) // " " // num(flip(pdf, y2)) // &
            " " // num(x3) // " " // num(flip(pdf, y3)) // " c")
    end subroutine pdf_curve_to

    subroutine pdf_close_path(pdf)
        type(pdf_t), intent(inout) :: pdf
        call emit(pdf, "h")
    end subroutine pdf_close_path

    subroutine pdf_fill(pdf, rgb)
        !! The current path filled (non-zero winding).
        type(pdf_t), intent(inout) :: pdf
        integer, intent(in) :: rgb
        call emit(pdf, colour(rgb, "rg") // " f")
    end subroutine pdf_fill

    subroutine pdf_opacity(pdf, alpha)
        !! Fills and strokes from here to the next pdf_restore drawn with
        !! opacity alpha (0 clear to 1 opaque, in 255 steps).
        type(pdf_t), intent(inout) :: pdf
        real, intent(in) :: alpha
        real :: a
        integer :: k
        a = real(nint(max(0.0, min(1.0, alpha)) * 255.0)) / 255.0
        if (.not. allocated(pdf%opacities)) allocate (pdf%opacities(0))
        k = findloc(pdf%opacities, a, 1)
        if (k == 0) then
            pdf%opacities = [pdf%opacities, a]
            k = size(pdf%opacities)
        end if
        call emit(pdf, "/GA" // itoa(k) // " gs")
    end subroutine pdf_opacity

    subroutine pdf_stroke(pdf, rgb, width)
        type(pdf_t), intent(inout) :: pdf
        integer, intent(in) :: rgb
        real, intent(in) :: width
        call emit(pdf, colour(rgb, "RG") // " " // num(width) // " w S")
    end subroutine pdf_stroke

    subroutine pdf_save(pdf)
        !! The graphics state saved (clipping included) until pdf_restore.
        type(pdf_t), intent(inout) :: pdf
        call emit(pdf, "q")
    end subroutine pdf_save

    subroutine pdf_restore(pdf)
        type(pdf_t), intent(inout) :: pdf
        call emit(pdf, "Q")
    end subroutine pdf_restore

    subroutine pdf_turn(pdf, x, y, degrees)
        !! What is drawn from here to the next pdf_restore turned clockwise by
        !! `degrees` about the point (x, y) of the page (y down).
        type(pdf_t), intent(inout) :: pdf
        real, intent(in) :: x, y, degrees
        real :: a, b, c, d, py
        a = cos(degrees * acos(-1.0) / 180.0)
        b = -sin(degrees * acos(-1.0) / 180.0)
        c = -b
        d = a
        py = flip(pdf, y)
        call emit(pdf, num(a) // " " // num(b) // " " // num(c) // " " // num(d) // " " // &
            num(x - a * x - c * py) // " " // num(py - b * x - d * py) // " cm")
    end subroutine pdf_turn

    subroutine pdf_clip_rect(pdf, x, y, w, h)
        !! Drawing clipped to a rectangle until the state is restored.
        type(pdf_t), intent(inout) :: pdf
        real, intent(in) :: x, y, w, h
        call emit(pdf, num(x) // " " // num(flip(pdf, y + h)) // " " // num(w) // " " // num(h) // " re W n")
    end subroutine pdf_clip_rect

    ! --- text --------------------------------------------------------------------

    integer function pdf_font_file(pdf, path, face) result(id)
        !! The font of face `face` in file `path`, loaded once; 0 when it
        !! cannot be read.
        type(pdf_t), intent(inout) :: pdf
        character(*), intent(in) :: path
        integer, intent(in) :: face
        integer(int8), allocatable :: data(:)
        type(status_t) :: st
        character(len=512) :: key
        write (key, '(a, "#", i0)') path, face
        do id = 1, pdf%n_fonts
            if (pdf%font_keys(id) == key) return
        end do
        id = 0
        call read_file(path, data, st)
        if (.not. st%ok()) return
        id = pdf_font_bytes(pdf, data, face)
        if (id > 0) pdf%font_keys(id) = key
    end function pdf_font_file

    integer function pdf_font_bytes(pdf, data, face) result(id)
        !! The font of face `face` of a font file's bytes; 0 when unusable.
        type(pdf_t), intent(inout) :: pdf
        integer(int8), intent(in) :: data(:)
        integer, intent(in) :: face
        type(pdf_font_t) :: f
        type(pdf_font_t), allocatable :: grown(:)
        character(len=512), allocatable :: keys(:)
        integer :: k
        id = 0
        call font_load(f, data, face)
        if (.not. f%ok) return
        if (.not. allocated(pdf%fonts)) allocate (pdf%fonts(4), pdf%font_keys(4))
        if (pdf%n_fonts == size(pdf%fonts)) then
            allocate (grown(2 * pdf%n_fonts), keys(2 * pdf%n_fonts))
            do k = 1, pdf%n_fonts
                call move_font(pdf%fonts(k), grown(k))
                keys(k) = pdf%font_keys(k)
            end do
            call move_alloc(grown, pdf%fonts)
            call move_alloc(keys, pdf%font_keys)
        end if
        pdf%n_fonts = pdf%n_fonts + 1
        id = pdf%n_fonts
        call move_font(f, pdf%fonts(id))
        pdf%font_keys(id) = ""
    end function pdf_font_bytes

    subroutine move_font(a, b)
        type(pdf_font_t), intent(inout) :: a
        type(pdf_font_t), intent(out) :: b
        b%name = a%name
        b%units = a%units
        b%n_glyphs = a%n_glyphs
        b%n_hmetrics = a%n_hmetrics
        b%ascent = a%ascent
        b%descent = a%descent
        b%cap = a%cap
        b%bbox = a%bbox
        b%italic = a%italic
        b%loca_long = a%loca_long
        b%outlines = a%outlines
        b%cff = a%cff
        b%ok = a%ok
        b%cmap = a%cmap
        b%cmap_format = a%cmap_format
        call move_alloc(a%data, b%data)
        call move_alloc(a%tags, b%tags)
        call move_alloc(a%offs, b%offs)
        call move_alloc(a%lens, b%lens)
        call move_alloc(a%used, b%used)
        call move_alloc(a%uni, b%uni)
    end subroutine move_font

    subroutine pdf_text(pdf, font, size, x, y, text, rgb, width, scale, glyph)
        !! UTF-8 `text` in `font` at `size` points, its baseline starting at
        !! (x, y), its characters `scale` times as wide as designed. With
        !! `width` the characters are spaced so that the text takes exactly
        !! that width (a layout's measure). With `glyph` that glyph of the
        !! font is drawn instead, standing for `text` (empty for glyphs that
        !! stand for no character, as the parts of a stretched delimiter).
        type(pdf_t), intent(inout) :: pdf
        integer, intent(in) :: font
        real, intent(in) :: size, x, y
        character(*), intent(in) :: text
        integer, intent(in) :: rgb
        real, intent(in), optional :: width, scale
        integer, intent(in), optional :: glyph
        type(builder_t) :: hex
        character(len=4) :: h
        integer :: k, cp, g, n
        real :: natural, tc, s
        character(len=:), allocatable :: tz
        if (font < 1 .or. font > pdf%n_fonts) return
        natural = 0.0
        n = 0
        k = 1
        associate (f => pdf%fonts(font))
            if (present(glyph)) then
                if (glyph < 1 .or. glyph >= f%n_glyphs) return
                f%used(glyph) = .true.
                if (len(text) > 0 .and. f%uni(glyph) == 0) then
                    call utf8_next(text, k, cp)
                    f%uni(glyph) = cp
                end if
                write (h, '(z4.4)') glyph
                call hex%add(h)
                natural = real(font_advance(f, glyph)) * size / real(f%units)
                n = 1
                k = len(text) + 1
            end if
            if (len(text) == 0 .and. n == 0) return
            do while (k <= len(text))
                call utf8_next(text, k, cp)
                g = font_glyph(f, cp)
                f%used(g) = .true.
                if (f%uni(g) == 0) f%uni(g) = cp
                write (h, '(z4.4)') g
                call hex%add(h)
                natural = natural + real(font_advance(f, g)) * size / real(f%units)
                n = n + 1
            end do
        end associate
        s = 1.0
        if (present(scale)) s = max(0.01, scale)
        ! the horizontal scaling scales the spacing too, and stays set
        tc = 0.0
        if (present(width) .and. n > 1) tc = (width / s - natural) / real(n - 1)
        tz = ""
        if (abs(100.0 * s - pdf%tz) > 0.001) then
            tz = num(100.0 * s) // " Tz "
            pdf%tz = 100.0 * s
        end if
        call emit(pdf, "BT /F" // itoa(font) // " " // num(size) // " Tf " // tz // num(tc) // " Tc " // &
            colour(rgb, "rg") // " " // num(x) // " " // num(flip(pdf, y)) // " Td <" // hex%str() // "> Tj ET")
    end subroutine pdf_text

    real function pdf_text_width(pdf, font, size, text) result(w)
        !! The width of UTF-8 `text` in `font` at `size` points.
        type(pdf_t), intent(in) :: pdf
        integer, intent(in) :: font
        real, intent(in) :: size
        character(*), intent(in) :: text
        integer :: k, cp
        w = 0.0
        if (font < 1 .or. font > pdf%n_fonts) return
        k = 1
        do while (k <= len(text))
            call utf8_next(text, k, cp)
            w = w + real(font_advance(pdf%fonts(font), font_glyph(pdf%fonts(font), cp))) * size / &
                real(pdf%fonts(font)%units)
        end do
    end function pdf_text_width

    ! --- images ------------------------------------------------------------------

    integer function pdf_image_rgba(pdf, pixels) result(id)
        !! An image of RGBA pixels (4, width, height), rows from the top; an
        !! alpha other than opaque becomes a soft mask.
        type(pdf_t), intent(inout) :: pdf
        integer(int8), intent(in) :: pixels(:, :, :)
        integer :: i, j, k
        id = new_image(pdf)
        associate (im => pdf%images(id))
            im%w = size(pixels, 2)
            im%h = size(pixels, 3)
            allocate (im%data(3 * im%w * im%h))
            k = 0
            do j = 1, im%h
                do i = 1, im%w
                    im%data(k + 1:k + 3) = pixels(1:3, i, j)
                    k = k + 3
                end do
            end do
            if (any(pixels(4, :, :) /= -1_int8)) im%alpha = reshape(pixels(4, :, :), [im%w * im%h])
        end associate
    end function pdf_image_rgba

    integer function pdf_image_jpeg(pdf, bytes) result(id)
        !! A JPEG file passed through as it is; 0 when its frame header
        !! cannot be found.
        type(pdf_t), intent(inout) :: pdf
        integer(int8), intent(in) :: bytes(:)
        integer :: k, marker, n
        id = 0
        k = 3
        do while (k + 8 <= size(bytes))
            if (u8(bytes(k)) /= 255) exit
            marker = u8(bytes(k + 1))
            n = u16be(bytes, k + 2)
            if (marker >= 192 .and. marker <= 207 .and. marker /= 196 .and. marker /= 200 .and. marker /= 204) then
                id = new_image(pdf)
                pdf%images(id)%h = u16be(bytes, k + 5)
                pdf%images(id)%w = u16be(bytes, k + 7)
                pdf%images(id)%comps = u8(bytes(k + 9))
                pdf%images(id)%jpeg = .true.
                pdf%images(id)%data = bytes
                return
            end if
            k = k + 2 + n
        end do
    end function pdf_image_jpeg

    integer function new_image(pdf) result(id)
        type(pdf_t), intent(inout) :: pdf
        type(image_rec_t), allocatable :: grown(:)
        integer :: k
        if (.not. allocated(pdf%images)) allocate (pdf%images(4))
        if (pdf%n_images == size(pdf%images)) then
            allocate (grown(2 * pdf%n_images))
            do k = 1, pdf%n_images
                grown(k)%w = pdf%images(k)%w
                grown(k)%h = pdf%images(k)%h
                grown(k)%comps = pdf%images(k)%comps
                grown(k)%jpeg = pdf%images(k)%jpeg
                call move_alloc(pdf%images(k)%data, grown(k)%data)
                if (allocated(pdf%images(k)%alpha)) call move_alloc(pdf%images(k)%alpha, grown(k)%alpha)
            end do
            call move_alloc(grown, pdf%images)
        end if
        pdf%n_images = pdf%n_images + 1
        id = pdf%n_images
    end function new_image

    subroutine pdf_draw_image(pdf, id, x, y, w, h)
        !! Image `id` drawn into the rectangle with top left (x, y).
        type(pdf_t), intent(inout) :: pdf
        integer, intent(in) :: id
        real, intent(in) :: x, y, w, h
        if (id < 1 .or. id > pdf%n_images) return
        call emit(pdf, "q " // num(w) // " 0 0 " // num(h) // " " // num(x) // " " // num(flip(pdf, y + h)) // &
            " cm /Im" // itoa(id) // " Do Q")
    end subroutine pdf_draw_image

    ! --- writing -----------------------------------------------------------------

    subroutine pdf_write(pdf, path, st)
        type(pdf_t), intent(inout) :: pdf
        character(*), intent(in) :: path
        type(status_t), intent(out) :: st
        if (pdf%n_pages == 0) then
            st = status_fail(STD_ERR_ARGUMENT, "a PDF needs a page")
            return
        end if
        call write_file(path, str_to_bytes(pdf_bytes(pdf)), st)
    end subroutine pdf_write

    function pdf_bytes(pdf) result(s)
        !! The document as PDF: catalog, page tree, shared resources, fonts,
        !! images, pages with their content, cross-reference table.
        type(pdf_t), intent(inout) :: pdf
        character(len=:), allocatable :: s
        type(builder_t) :: b
        integer(int64), allocatable :: off(:)
        integer :: n_obj, font0, image0, page0, k, next
        character(len=:), allocatable :: kids, res
        ! object numbers: 1 catalog, 2 pages, 3 resources, 5 per font, 2 per
        ! image, 2 per page
        font0 = 4
        image0 = font0 + 5 * pdf%n_fonts
        page0 = image0 + 2 * pdf%n_images
        n_obj = page0 + 2 * pdf%n_pages - 1
        allocate (off(n_obj))
        off = 0
        call b%add("%PDF-1.7" // achar(10) // "%" // achar(226) // achar(227) // achar(207) // achar(211) // &
            achar(10))
        call obj(1, "<< /Type /Catalog /Pages 2 0 R >>")
        kids = ""
        do k = 1, pdf%n_pages
            kids = kids // itoa(page0 + 2 * (k - 1)) // " 0 R "
        end do
        call obj(2, "<< /Type /Pages /Count " // itoa(pdf%n_pages) // " /Kids [" // kids // "] >>")
        res = "<< /ProcSet [/PDF /Text /ImageB /ImageC] /Font <<"
        do k = 1, pdf%n_fonts
            res = res // " /F" // itoa(k) // " " // itoa(font0 + 5 * (k - 1)) // " 0 R"
        end do
        res = res // " >> /XObject <<"
        do k = 1, pdf%n_images
            res = res // " /Im" // itoa(k) // " " // itoa(image0 + 2 * (k - 1)) // " 0 R"
        end do
        res = res // " >>"
        if (allocated(pdf%opacities)) then
            if (size(pdf%opacities) > 0) then
                res = res // " /ExtGState <<"
                do k = 1, size(pdf%opacities)
                    res = res // " /GA" // itoa(k) // " << /ca " // num(pdf%opacities(k)) // " /CA " // &
                        num(pdf%opacities(k)) // " >>"
                end do
                res = res // " >>"
            end if
        end if
        call obj(3, res // " >>")
        do k = 1, pdf%n_fonts
            call write_font(k, font0 + 5 * (k - 1))
        end do
        do k = 1, pdf%n_images
            call write_image(k, image0 + 2 * (k - 1))
        end do
        do k = 1, pdf%n_pages
            next = page0 + 2 * (k - 1)
            call obj(next, "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 " // num(pdf%pages(k)%w) // " " // &
                num(pdf%pages(k)%h) // "] /Resources 3 0 R /Contents " // itoa(next + 1) // " 0 R >>")
            call stream(next + 1, "", pdf%pages(k)%content%str(), .true.)
        end do
        call xref()
        s = b%str()
    contains
        subroutine obj(n, body)
            integer, intent(in) :: n
            character(*), intent(in) :: body
            off(n) = b%n
            call b%add(itoa(n) // " 0 obj" // achar(10) // body // achar(10) // "endobj" // achar(10))
        end subroutine obj

        subroutine stream(n, dict, data, compress)
            !! A stream object: `dict` entries besides its length and filter.
            integer, intent(in) :: n
            character(*), intent(in) :: dict, data
            logical, intent(in) :: compress
            integer(int8), allocatable :: z(:)
            character(len=:), allocatable :: body, filter
            filter = ""
            if (compress) then
                call zlib_compress(str_to_bytes(data), z)
                body = bytes_to_str(z)
                filter = " /Filter /FlateDecode"
            else
                body = data
            end if
            off(n) = b%n
            call b%add(itoa(n) // " 0 obj" // achar(10) // "<< /Length " // itoa(len(body)) // filter // " " // &
                dict // " >>" // achar(10) // "stream" // achar(10))
            call b%add(body)
            call b%add(achar(10) // "endstream" // achar(10) // "endobj" // achar(10))
        end subroutine stream

        subroutine write_font(k, n)
            !! Type0 font n, its CIDFont n+1, descriptor n+2, font file n+3
            !! and ToUnicode map n+4.
            integer, intent(in) :: k, n
            character(len=:), allocatable :: name, widths, file
            integer :: g
            associate (f => pdf%fonts(k))
                file = ""
                if (f%outlines) file = " /FontFile2 " // itoa(n + 3) // " 0 R"
                if (f%cff) file = " /FontFile3 " // itoa(n + 3) // " 0 R"
                name = tag_of(k) // "+" // trim(f%name)
                widths = ""
                do g = 0, f%n_glyphs - 1
                    if (f%used(g)) widths = widths // itoa(g) // " [" // itoa(nint(1000.0 * &
                        font_advance(f, g) / f%units)) // "] "
                end do
                call obj(n, "<< /Type /Font /Subtype /Type0 /BaseFont /" // name // " /Encoding /Identity-H " // &
                    "/DescendantFonts [" // itoa(n + 1) // " 0 R] /ToUnicode " // itoa(n + 4) // " 0 R >>")
                ! CFF outlines: the CIDs of the embedded CFF are the glyph ids
                call obj(n + 1, "<< /Type /Font /Subtype /" // trim(merge("CIDFontType0", "CIDFontType2", f%cff)) // &
                    " /BaseFont /" // name // &
                    " /CIDSystemInfo << /Registry (Adobe) /Ordering (Identity) /Supplement 0 >> " // &
                    "/FontDescriptor " // itoa(n + 2) // " 0 R /DW 1000 /W [" // widths // "] " // &
                    trim(merge("                       ", "/CIDToGIDMap /Identity ", f%cff)) // " >>")
                call obj(n + 2, "<< /Type /FontDescriptor /FontName /" // name // " /Flags 4 /FontBBox [" // &
                    itoa(scaled(f%bbox(1), f%units)) // " " // itoa(scaled(f%bbox(2), f%units)) // " " // &
                    itoa(scaled(f%bbox(3), f%units)) // " " // itoa(scaled(f%bbox(4), f%units)) // &
                    "] /ItalicAngle " // num(f%italic) // " /Ascent " // itoa(scaled(f%ascent, f%units)) // &
                    " /Descent " // itoa(scaled(f%descent, f%units)) // " /CapHeight " // &
                    itoa(scaled(f%cap, f%units)) // " /StemV 80" // file // " >>")
                if (f%cff) then
                    call stream(n + 3, "/Subtype /CIDFontType0C", bytes_to_str(font_subset(f)), .true.)
                else if (f%outlines) then
                    call stream(n + 3, "", bytes_to_str(font_subset(f)), .true.)
                else
                    call obj(n + 3, "null")
                end if
                call stream(n + 4, "", to_unicode(f), .true.)
            end associate
        end subroutine write_font

        integer function scaled(v, units)
            !! Font units in thousandths of the size.
            integer, intent(in) :: v, units
            scaled = nint(1000.0 * real(v) / real(units))
        end function scaled

        subroutine write_image(k, n)
            !! Image n and its soft mask n+1 (null without alpha).
            integer, intent(in) :: k, n
            character(len=:), allocatable :: mask, decode
            associate (im => pdf%images(k))
                ! Adobe's CMYK JPEGs are stored inverted
                decode = ""
                if (im%comps == 4) decode = " /Decode [1 0 1 0 1 0 1 0]"
                mask = ""
                if (allocated(im%alpha)) mask = " /SMask " // itoa(n + 1) // " 0 R"
                if (im%jpeg) then
                    call stream(n, "/Type /XObject /Subtype /Image /Width " // itoa(im%w) // " /Height " // &
                        itoa(im%h) // " /ColorSpace " // space_of(im%comps) // &
                        decode // &
                        " /BitsPerComponent 8 /Filter /DCTDecode", bytes_to_str(im%data), .false.)
                else
                    call stream(n, "/Type /XObject /Subtype /Image /Width " // itoa(im%w) // " /Height " // &
                        itoa(im%h) // " /ColorSpace /DeviceRGB /BitsPerComponent 8" // mask, &
                        bytes_to_str(im%data), .true.)
                end if
                if (allocated(im%alpha)) then
                    call stream(n + 1, "/Type /XObject /Subtype /Image /Width " // itoa(im%w) // " /Height " // &
                        itoa(im%h) // " /ColorSpace /DeviceGray /BitsPerComponent 8", bytes_to_str(im%alpha), .true.)
                else
                    call obj(n + 1, "null")
                end if
            end associate
        end subroutine write_image

        subroutine xref()
            integer :: k
            integer(int64) :: at
            character(len=20) :: line
            at = b%n
            call b%add("xref" // achar(10) // "0 " // itoa(n_obj + 1) // achar(10) // "0000000000 65535 f " // &
                achar(10))
            do k = 1, n_obj
                write (line, '(i10.10, " 00000 n ")') off(k)
                call b%add(line(1:18) // " " // achar(10))
            end do
            call b%add("trailer" // achar(10) // "<< /Size " // itoa(n_obj + 1) // " /Root 1 0 R >>" // &
                achar(10) // "startxref" // achar(10) // itoa64(at) // achar(10) // "%%EOF" // achar(10))
        end subroutine xref
    end function pdf_bytes

    function to_unicode(f) result(s)
        !! The CMap from glyph ids to the code points they show.
        type(pdf_font_t), intent(in) :: f
        character(len=:), allocatable :: s
        type(builder_t) :: b, chunk
        character(len=4) :: h
        integer :: g, n
        call b%add("/CIDInit /ProcSet findresource begin 12 dict begin begincmap" // achar(10) // &
            "/CIDSystemInfo << /Registry (Adobe) /Ordering (UCS) /Supplement 0 >> def" // achar(10) // &
            "/CMapName /Adobe-Identity-UCS def /CMapType 2 def" // achar(10) // &
            "1 begincodespacerange <0000> <FFFF> endcodespacerange" // achar(10))
        n = 0
        do g = 0, f%n_glyphs - 1
            if (.not. f%used(g) .or. f%uni(g) <= 0) cycle
            write (h, '(z4.4)') g
            call chunk%add("<" // h // "> <" // utf16(f%uni(g)) // ">" // achar(10))
            n = n + 1
            if (n == 100) call flush()
        end do
        call flush()
        call b%add("endcmap CMapName currentdict /CMap defineresource pop end end" // achar(10))
        s = b%str()
    contains
        subroutine flush()
            if (n == 0) return
            call b%add(itoa(n) // " beginbfchar" // achar(10) // chunk%str() // "endbfchar" // achar(10))
            call chunk%clear()
            n = 0
        end subroutine flush
    end function to_unicode

    function utf16(cp) result(s)
        !! UTF-16BE of a code point as hex digits.
        integer, intent(in) :: cp
        character(len=:), allocatable :: s
        character(len=8) :: h
        integer :: v
        if (cp < 65536) then
            write (h, '(z4.4)') cp
            s = h(1:4)
        else
            v = cp - 65536
            write (h, '(z4.4, z4.4)') 55296 + ishft(v, -10), 56320 + iand(v, 1023)
            s = h
        end if
    end function utf16

    function space_of(comps) result(s)
        integer, intent(in) :: comps
        character(len=:), allocatable :: s
        select case (comps)
        case (1)
            s = "/DeviceGray"
        case (4)
            s = "/DeviceCMYK"
        case default
            s = "/DeviceRGB"
        end select
    end function space_of

    function tag_of(k) result(s)
        !! The six-letter subset tag of font k.
        integer, intent(in) :: k
        character(len=6) :: s
        integer :: j, v
        v = k
        do j = 6, 1, -1
            s(j:j) = achar(65 + modulo(v, 26))
            v = v / 26
        end do
    end function tag_of

    ! --- helpers -----------------------------------------------------------------

    subroutine emit(pdf, op)
        type(pdf_t), intent(inout) :: pdf
        character(*), intent(in) :: op
        if (pdf%n_pages == 0) call pdf_page(pdf, 595.276, 841.89)
        call pdf%pages(pdf%n_pages)%content%add(op // achar(10))
    end subroutine emit

    real function flip(pdf, y)
        type(pdf_t), intent(in) :: pdf
        real, intent(in) :: y
        flip = y
        if (pdf%n_pages > 0) flip = pdf%pages(pdf%n_pages)%h - y
    end function flip

    function colour(rgb, op) result(s)
        integer, intent(in) :: rgb
        character(*), intent(in) :: op
        character(len=:), allocatable :: s
        s = num(iand(ishft(rgb, -16), 255) / 255.0) // " " // num(iand(ishft(rgb, -8), 255) / 255.0) // " " // &
            num(iand(rgb, 255) / 255.0) // " " // op
    end function colour

    function num(x) result(s)
        !! A real with up to four decimals, without trailing zeros.
        real, intent(in) :: x
        character(len=:), allocatable :: s
        character(len=32) :: buf
        integer :: k
        if (abs(x) < 0.00005) then
            s = "0"
            return
        end if
        write (buf, '(f0.4)') x
        s = trim(buf)
        k = len(s)
        do while (s(k:k) == "0")
            k = k - 1
        end do
        if (s(k:k) == ".") k = k - 1
        s = s(1:k)
        if (s(1:1) == ".") s = "0" // s
        if (len(s) > 1) then
            if (s(1:2) == "-.") s = "-0" // s(2:)
        end if
    end function num

    function itoa(v) result(s)
        integer, intent(in) :: v
        character(len=:), allocatable :: s
        character(len=16) :: buf
        write (buf, '(i0)') v
        s = trim(buf)
    end function itoa

    function itoa64(v) result(s)
        integer(int64), intent(in) :: v
        character(len=:), allocatable :: s
        character(len=24) :: buf
        write (buf, '(i0)') v
        s = trim(buf)
    end function itoa64

end module fortpdf_doc
