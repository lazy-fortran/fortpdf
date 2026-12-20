program test_fortpdf
    !! A document of two pages (A4 and Letter) with rectangles, a line, a
    !! path, clipping, text in an installed TrueType font, an RGBA image with
    !! transparency and a JPEG. Where qpdf is installed the file must pass
    !! `qpdf --check`; where poppler is, `pdftotext` must give the text back.
    !! Fonts of CFF outlines (a Latin one, a CID-keyed CJK collection) are
    !! embedded as CFF subsets that poppler finds embedded and draws.
    use iso_fortran_env, only: int8
    use fortstd, only: status_t, read_file
    use fortpdf
    use fortpdf_font, only: font_glyph
    use fortimg, only: image_t, jpeg_encode, png_decode
    implicit none
    integer :: failures, checked
    character(len=:), allocatable :: dir

    failures = 0
    checked = 0
    dir = scratch_dir()
    call check_document()
    call check_cff("/usr/share/fonts/tex-gyre/texgyretermes-regular.otf", 0, "CFF text")
    call check_cff("/usr/share/fonts/noto-cjk/NotoSerifCJK-Regular.ttc", 2, &
        "CFF " // achar(228) // achar(184) // achar(173) // achar(230) // achar(150) // achar(135))
    write (*, '(a, i0, a, i0, a)') "fortpdf: ", checked, " checks, ", failures, " failures"
    if (failures > 0) error stop 1

contains

    subroutine check(ok, what)
        logical, intent(in) :: ok
        character(*), intent(in) :: what
        checked = checked + 1
        if (ok) return
        failures = failures + 1
        write (*, '(a)') "FAIL: " // what
    end subroutine check

    subroutine check_document()
        type(pdf_t) :: pdf
        type(status_t) :: st
        integer(int8), allocatable :: px(:, :, :), bytes(:), ttf(:)
        integer :: font, img, jpg
        type(image_t) :: photo
        character(len=:), allocatable :: path, text
        call pdf_page(pdf, 595.276, 841.89)
        call pdf_rect(pdf, 72.0, 72.0, 200.0, 20.0, int(z'D9E2F3'))
        call pdf_line(pdf, 72.0, 100.0, 272.0, 100.0, 0.75, 0)
        call pdf_move_to(pdf, 300.0, 72.0)
        call pdf_line_to(pdf, 350.0, 72.0)
        call pdf_curve_to(pdf, 360.0, 90.0, 340.0, 110.0, 325.0, 120.0)
        call pdf_close_path(pdf)
        call pdf_fill(pdf, int(z'C00000'))
        allocate (px(4, 2, 2))
        px = -1_int8
        px(4, 2, 2) = 0_int8
        img = pdf_image_rgba(pdf, px)
        call check(img == 1, "an RGBA image")
        call pdf_save(pdf)
        call pdf_clip_rect(pdf, 72.0, 200.0, 50.0, 50.0)
        call pdf_draw_image(pdf, img, 72.0, 200.0, 100.0, 100.0)
        call pdf_restore(pdf)
        ! red under half-opaque blue, then opaque red again
        call pdf_rect(pdf, 400.0, 400.0, 100.0, 100.0, int(z'FF0000'))
        call pdf_save(pdf)
        call pdf_opacity(pdf, 0.5)
        call pdf_rect(pdf, 450.0, 400.0, 100.0, 100.0, int(z'0000FF'))
        call pdf_restore(pdf)
        call pdf_rect(pdf, 400.0, 520.0, 20.0, 20.0, int(z'FF0000'))
        ! a green bar 40 by 10 turned a quarter clockwise about its corner
        call pdf_save(pdf)
        call pdf_turn(pdf, 300.0, 600.0, 90.0)
        call pdf_rect(pdf, 300.0, 600.0, 40.0, 10.0, int(z'00FF00'))
        call pdf_restore(pdf)
        photo%width = 3
        photo%height = 2
        photo%channels = 3
        allocate (photo%pixels(3, 3, 2))
        photo%pixels = 64_int8
        call jpeg_encode(photo, bytes)
        jpg = pdf_image_jpeg(pdf, bytes)
        call check(jpg == 2, "a JPEG by its frame header")
        call pdf_draw_image(pdf, jpg, 200.0, 200.0, 30.0, 20.0)
        path = test_font()
        font = 0
        if (len(path) > 0) then
            font = pdf_font_file(pdf, path, 0)
            call check(font == 1, "a TrueType font loads")
            call check(pdf_font_file(pdf, path, 0) == font, "a font loads once")
            call check(pdf_text_width(pdf, font, 12.0, "Hello") > 20.0, "text width from the font")
            call pdf_text(pdf, font, 12.0, 72.0, 160.0, "Hello, fortpdf: Grüße", 0)
            call pdf_text(pdf, font, 12.0, 72.0, 180.0, "Exact width", int(z'2F5496'), width=100.0)
            call pdf_text(pdf, font, 24.0, 72.0, 300.0, "Wide", 0)
            call pdf_text(pdf, font, 24.0, 72.0, 340.0, "Halfwide", 0, scale=0.5)
            ! a glyph by its index, standing for a character, and one for none
            call pdf_text(pdf, font, 24.0, 72.0, 380.0, "K", 0, glyph=font_glyph(pdf%fonts(font), 75))
            call pdf_text(pdf, font, 24.0, 120.0, 380.0, "", 0, glyph=font_glyph(pdf%fonts(font), 76))
        end if
        call pdf_page(pdf, 612.0, 792.0)
        if (font > 0) call pdf_text(pdf, font, 18.0, 72.0, 100.0, "Second page", 0)
        call pdf_write(pdf, dir // "/test.pdf", st)
        call check(st%ok(), "the document writes")
        call read_file(dir // "/test.pdf", bytes, st)
        call check(size(bytes) > 100, "a file")
        call check(all(achar(bytes(1:8)) == ["%", "P", "D", "F", "-", "1", ".", "7"]), "a PDF header")
        if (font > 0) then
            call read_file(path, ttf, st)
            call check(size(bytes) < size(ttf) / 2, "the font is embedded as a subset")
        end if
        if (run("command -v qpdf > /dev/null")) &
            call check(run("qpdf --check " // dir // "/test.pdf > /dev/null 2>&1"), "qpdf --check passes")
        if (run("command -v pdftoppm > /dev/null")) then
            call check(run("pdftoppm -r 72 -f 1 -l 1 -png " // dir // "/test.pdf " // dir // "/page"), "pdftoppm draws it")
            call read_file(dir // "/page-1.png", bytes, st)
            if (st%ok()) then
                call png_decode(bytes, photo, img)
                call check(img == 0 .and. near(photo, 476, 450, [128, 0, 127]) .and. &
                    near(photo, 526, 450, [127, 127, 255]) .and. near(photo, 410, 530, [255, 0, 0]), &
                    "half-opaque blue over red and white, opaque after the restore")
                call check(near(photo, 295, 630, [0, 255, 0]) .and. near(photo, 330, 605, [255, 255, 255]), &
                    "a bar turned a quarter clockwise hangs down left of its corner")
            end if
        end if
        if (font > 0 .and. run("command -v pdftotext > /dev/null")) then
            call check(run("pdftotext " // dir // "/test.pdf " // dir // "/test.txt"), "pdftotext reads the file")
            call read_file(dir // "/test.txt", bytes, st)
            text = transfer(bytes, repeat(" ", size(bytes)))
            call check(index(text, "Hello, fortpdf: Grüße") > 0, "the text can be extracted")
            call check(index(text, "Second page") > 0, "the second page's text")
            call check(index(text, "K") > 0, "a glyph drawn by its index stands for its character")
            ! "Halfwide" at half width as wide as "Wide" at full width, about
            call check(run("pdftotext -bbox " // dir // "/test.pdf " // dir // "/bbox.html"), "word boxes")
            call read_file(dir // "/bbox.html", bytes, st)
            text = transfer(bytes, repeat(" ", size(bytes)))
            call check(abs(box_width(text, "Halfwide") / box_width(text, "Wide") - &
                0.5 * pdf_text_width(pdf, font, 24.0, "Halfwide") / pdf_text_width(pdf, font, 24.0, "Wide")) &
                < 0.05, "characters drawn at half their width")
        end if
    end subroutine check_document

    logical function near(im, x, y, rgb)
        !! Whether pixel (x, y), counted from 0, is within 3 of rgb.
        type(image_t), intent(in) :: im
        integer, intent(in) :: x, y, rgb(3)
        near = all(abs(iand(int(im%pixels(1:3, x + 1, y + 1)), 255) - rgb) <= 3)
    end function near

    real function box_width(html, word) result(w)
        !! Width of `word`'s box in pdftotext -bbox output.
        character(*), intent(in) :: html, word
        integer :: k, a, b
        real :: x0, x1
        w = -1.0
        k = index(html, ">" // word // "<")
        if (k == 0) return
        a = index(html(1:k), 'xMin="', back=.true.) + 6
        b = index(html(1:k), 'xMax="', back=.true.) + 6
        read (html(a:a + index(html(a:), '"') - 2), *) x0
        read (html(b:b + index(html(b:), '"') - 2), *) x1
        w = x1 - x0
    end function box_width

    subroutine check_cff(path, face, words)
        !! `words` in face `face` of the CFF font at `path`, where installed.
        character(*), intent(in) :: path, words
        integer, intent(in) :: face
        type(pdf_t) :: pdf
        type(status_t) :: st
        integer(int8), allocatable :: bytes(:)
        character(len=:), allocatable :: text
        logical :: there
        integer :: font
        inquire (file=path, exist=there)
        if (.not. there) return
        call pdf_page(pdf, 300.0, 100.0)
        font = pdf_font_file(pdf, path, face)
        call check(font == 1, path // ": loads")
        call pdf_text(pdf, font, 24.0, 20.0, 60.0, words, 0)
        call pdf_write(pdf, dir // "/cff.pdf", st)
        call check(st%ok(), path // ": the document writes")
        call read_file(dir // "/cff.pdf", bytes, st)
        call check(size(bytes) < 200000, path // ": the font is embedded as a subset")
        if (run("command -v qpdf > /dev/null")) &
            call check(run("qpdf --check " // dir // "/cff.pdf > /dev/null 2>&1"), path // ": qpdf --check passes")
        if (.not. run("command -v pdffonts > /dev/null")) return
        call check(run("pdffonts " // dir // "/cff.pdf | grep -q 'CID Type 0C .* yes '"), &
            path // ": poppler finds the CFF program embedded")
        call check(run("pdftotext " // dir // "/cff.pdf " // dir // "/cff.txt"), path // ": pdftotext reads it")
        call read_file(dir // "/cff.txt", bytes, st)
        text = transfer(bytes, repeat(" ", size(bytes)))
        call check(index(text, words) > 0, path // ": the text can be extracted")
        ! poppler draws the glyphs: ink where the text stands, no errors
        call check(run("pdftoppm -r 72 -gray " // dir // "/cff.pdf " // dir // "/cff 2> " // dir // &
            "/cff.err && test ! -s " // dir // "/cff.err"), path // ": poppler draws it without errors")
        call read_file(dir // "/cff-1.pgm", bytes, st)
        call check(count(iand(int(bytes(size(bytes) - 300 * 100 + 1:)), 255) < 128) > 100, &
            path // ": the glyphs leave ink")
    end subroutine check_cff

    function test_font() result(path)
        !! An installed TrueType font, "" when none of the usual ones is.
        character(len=:), allocatable :: path
        character(len=64), parameter :: CANDIDATES(6) = [character(len=64) :: &
            "/usr/share/fonts/TTF/DejaVuSans.ttf", "/usr/share/fonts/truetype/dejavu/DejaVuSans.ttf", &
            "/usr/share/fonts/liberation/LiberationSans-Regular.ttf", &
            "/usr/share/fonts/truetype/liberation/LiberationSans-Regular.ttf", &
            "/System/Library/Fonts/Supplemental/Arial.ttf", "/Library/Fonts/Arial.ttf"]
        logical :: there
        integer :: k
        path = ""
        do k = 1, size(CANDIDATES)
            inquire (file=trim(CANDIDATES(k)), exist=there)
            if (there) then
                path = trim(CANDIDATES(k))
                return
            end if
        end do
    end function test_font

    logical function run(command)
        character(*), intent(in) :: command
        integer :: stat
        call execute_command_line(command, exitstat=stat)
        run = stat == 0
    end function run

    function scratch_dir() result(d)
        character(len=:), allocatable :: d
        character(len=256) :: base
        integer :: n
        call get_environment_variable("TMPDIR", base, n)
        if (n == 0) base = "/tmp"
        d = trim(base) // "/fortpdf-test"
        if (.not. run("rm -rf " // d // " && mkdir -p " // d)) error stop "no scratch folder"
    end function scratch_dir

end program test_fortpdf
