module fortpdf_font
    !! TrueType and OpenType fonts for embedding: the tables of one face
    !! (also from a collection), its metrics and PostScript name, code points
    !! to glyphs through the Unicode cmap, and a subset that keeps only the
    !! glyphs a document uses. Glyph ids stay as they are: unused glyphs are
    !! emptied, so text written as glyph ids needs no remapping.
    use iso_fortran_env, only: int8, int64
    use fortstd, only: u8, u16be, u32be
    use fortpdf_cff, only: cff_subset
    implicit none
    private

    type, public :: pdf_font_t
        integer(int8), allocatable :: data(:)
        ! table directory of the face: tags, 0-based offsets and lengths
        character(len=4), allocatable :: tags(:)
        integer, allocatable :: offs(:), lens(:)
        character(len=64) :: name = "Font"
        integer :: units = 1000, n_glyphs = 0, n_hmetrics = 0
        integer :: ascent = 0, descent = 0, cap = 0, bbox(4) = 0
        real :: italic = 0.0
        logical :: loca_long = .false., outlines = .false., ok = .false.
        ! CFF outlines (embedded as a CIDFontType0C program) instead of glyf
        logical :: cff = .false.
        integer :: cmap = -1, cmap_format = 0    ! the chosen subtable
        ! glyphs used and the code point each stands for (first seen)
        logical, allocatable :: used(:)
        integer, allocatable :: uni(:)
    end type pdf_font_t

    public :: font_load, font_glyph, font_advance, font_subset, font_table

contains

    subroutine font_load(f, data, face)
        !! Face `face` (0 for the first) of a font file.
        type(pdf_font_t), intent(out) :: f
        integer(int8), intent(in) :: data(:)
        integer, intent(in) :: face
        integer :: base, n, k, t
        f%data = data
        if (size(data) < 12) return
        base = 0
        if (tag(data, 0) == "ttcf") then
            if (face >= int(u32be(data, 9))) return
            base = int(u32be(data, 13 + 4 * face))
        end if
        if (base + 12 > size(data)) return
        n = u16be(data, base + 5)
        if (base + 12 + 16 * n > size(data)) return
        allocate (f%tags(n), f%offs(n), f%lens(n))
        do k = 1, n
            t = base + 12 + 16 * (k - 1)
            f%tags(k) = tag(data, t)
            f%offs(k) = int(u32be(data, t + 9))
            f%lens(k) = int(u32be(data, t + 13))
            if (f%offs(k) + f%lens(k) > size(data)) return
        end do
        t = font_table(f, "head")
        if (t < 0) return
        f%units = max(16, u16be(data, t + 19))
        f%bbox = [s16(data, t + 37), s16(data, t + 39), s16(data, t + 41), s16(data, t + 43)]
        f%loca_long = s16(data, t + 51) == 1
        t = font_table(f, "hhea")
        if (t < 0) return
        f%ascent = s16(data, t + 5)
        f%descent = s16(data, t + 7)
        f%n_hmetrics = u16be(data, t + 35)
        t = font_table(f, "maxp")
        if (t < 0) return
        f%n_glyphs = u16be(data, t + 5)
        if (font_table(f, "hmtx") < 0 .or. f%n_glyphs == 0 .or. f%n_hmetrics == 0) return
        f%cap = f%ascent
        t = font_table(f, "OS/2")
        if (t >= 0 .and. table_len(f, "OS/2") >= 90) then
            if (u16be(data, t + 1) >= 2) f%cap = s16(data, t + 89)
        end if
        t = font_table(f, "post")
        if (t >= 0) f%italic = real(s16(data, t + 5)) + real(u16be(data, t + 7)) / 65536.0
        f%outlines = font_table(f, "glyf") >= 0 .and. font_table(f, "loca") >= 0
        f%cff = .not. f%outlines .and. font_table(f, "CFF ") >= 0
        f%outlines = f%outlines .or. f%cff
        call read_name(f)
        call choose_cmap(f)
        allocate (f%used(0:f%n_glyphs - 1), f%uni(0:f%n_glyphs - 1))
        f%used = .false.
        f%used(0) = .true.
        f%uni = 0
        f%ok = .true.
    end subroutine font_load

    integer function font_table(f, name) result(off)
        !! The 0-based offset of table `name`, -1 if the face has none.
        type(pdf_font_t), intent(in) :: f
        character(len=4), intent(in) :: name
        integer :: k
        off = -1
        if (.not. allocated(f%tags)) return
        do k = 1, size(f%tags)
            if (f%tags(k) == name) then
                off = f%offs(k)
                return
            end if
        end do
    end function font_table

    integer function table_len(f, name) result(n)
        type(pdf_font_t), intent(in) :: f
        character(len=4), intent(in) :: name
        integer :: k
        n = 0
        do k = 1, size(f%tags)
            if (f%tags(k) == name) n = f%lens(k)
        end do
    end function table_len

    integer function font_glyph(f, cp) result(g)
        !! The glyph of code point `cp` (0 when the font has none).
        type(pdf_font_t), intent(in) :: f
        integer, intent(in) :: cp
        integer :: t, segs, lo, hi, mid, end_at, start, delta, ro, n
        integer(int64) :: groups, k
        g = 0
        if (f%cmap < 0) return
        t = f%cmap
        if (f%cmap_format == 4) then
            if (cp > 65535) return
            segs = u16be(f%data, t + 7) / 2
            end_at = t + 14
            lo = 0
            hi = segs - 1
            ! the first segment whose end code is at least cp
            do while (lo < hi)
                mid = (lo + hi) / 2
                if (u16be(f%data, end_at + 2 * mid + 1) < cp) then
                    lo = mid + 1
                else
                    hi = mid
                end if
            end do
            start = u16be(f%data, end_at + 2 * segs + 2 + 2 * lo + 1)
            if (cp < start .or. u16be(f%data, end_at + 2 * lo + 1) < cp) return
            delta = u16be(f%data, end_at + 4 * segs + 2 + 2 * lo + 1)
            ro = end_at + 6 * segs + 2 + 2 * lo
            n = u16be(f%data, ro + 1)
            if (n == 0) then
                g = modulo(cp + delta, 65536)
            else
                if (ro + n + 2 * (cp - start) + 2 > size(f%data)) return
                g = u16be(f%data, ro + n + 2 * (cp - start) + 1)
                if (g /= 0) g = modulo(g + delta, 65536)
            end if
        else if (f%cmap_format == 12) then
            groups = u32be(f%data, t + 13)
            do k = 0, groups - 1
                associate (at => t + 16 + 12 * int(k))
                    if (cp < u32be(f%data, at + 1)) exit
                    if (cp <= u32be(f%data, at + 5)) then
                        g = int(u32be(f%data, at + 9) + (cp - u32be(f%data, at + 1)))
                        exit
                    end if
                end associate
            end do
        end if
        if (g >= f%n_glyphs) g = 0
    end function font_glyph

    integer function font_advance(f, g) result(w)
        !! The advance of glyph g in font units.
        type(pdf_font_t), intent(in) :: f
        integer, intent(in) :: g
        integer :: t
        t = font_table(f, "hmtx")
        w = u16be(f%data, t + 4 * min(g, f%n_hmetrics - 1) + 1)
    end function font_advance

    function font_subset(f) result(out)
        !! A TrueType font of the tables PDF needs (head, hhea, maxp, hmtx,
        !! loca, glyf, cvt, fpgm, prep) with only the used glyphs and the
        !! components of composite ones; the rest are empty. A font of CFF
        !! outlines gives a CID-keyed CFF of the used glyphs instead.
        type(pdf_font_t), intent(inout) :: f
        integer(int8), allocatable :: out(:)
        character(len=4), parameter :: KEEP(9) = [character(len=4) :: "cvt ", "fpgm", "glyf", "head", &
            "hhea", "hmtx", "loca", "maxp", "prep"]
        integer(int8), allocatable :: glyf(:), loca(:), tab(:)
        type :: blob_t
            integer(int8), allocatable :: b(:)
        end type blob_t
        type(blob_t) :: tables(9)
        logical :: present_(9)
        integer :: g, k, n, at
        integer(int64) :: lo, hi
        if (f%cff) then
            out = cff_subset(f%data, font_table(f, "CFF "), f%used)
            return
        end if
        call add_components(f)
        ! glyf and loca anew, offsets long
        n = 0
        do g = 0, f%n_glyphs - 1
            if (.not. f%used(g)) cycle
            call glyph_span(f, g, lo, hi)
            n = n + int(hi - lo) + 3
        end do
        allocate (glyf(n), loca(4 * (f%n_glyphs + 1)))
        at = 0
        do g = 0, f%n_glyphs - 1
            call put32(loca, 4 * g, int(at, int64))
            if (.not. f%used(g)) cycle
            call glyph_span(f, g, lo, hi)
            if (hi > lo) then
                glyf(at + 1:at + int(hi - lo)) = f%data(font_table(f, "glyf") + lo + 1:font_table(f, "glyf") + hi)
                at = at + int(hi - lo)
                do while (modulo(at, 4) /= 0)
                    at = at + 1
                    glyf(at) = 0
                end do
            end if
        end do
        call put32(loca, 4 * f%n_glyphs, int(at, int64))
        do k = 1, size(KEEP)
            present_(k) = font_table(f, KEEP(k)) >= 0
            select case (KEEP(k))
            case ("glyf")
                tables(k)%b = glyf(1:at)
                present_(k) = .true.
            case ("loca")
                tables(k)%b = loca
                present_(k) = .true.
            case default
                if (.not. present_(k)) cycle
                tab = f%data(font_table(f, KEEP(k)) + 1:font_table(f, KEEP(k)) + table_len(f, KEEP(k)))
                if (KEEP(k) == "head") then
                    tab(9:12) = 0_int8          ! checkSumAdjustment
                    tab(51:52) = [0_int8, 1_int8]   ! indexToLocFormat: long
                end if
                tables(k)%b = tab
            end select
        end do
        ! the sfnt: header, table records (sorted by tag), padded tables
        n = count(present_)
        allocate (out(12 + 16 * n))
        out = 0
        call put32(out, 0, int(z'00010000', int64))
        call put16(out, 4, n)
        k = 1
        do while (2 ** k <= n)
            k = k + 1
        end do
        call put16(out, 6, 16 * 2 ** (k - 1))
        call put16(out, 8, k - 1)
        call put16(out, 10, 16 * n - 16 * 2 ** (k - 1))
        at = 0
        do k = 1, size(KEEP)
            if (.not. present_(k)) cycle
            out(12 + 16 * at + 1:12 + 16 * at + 4) = transfer(KEEP(k), out(1:4))
            call put32(out, 12 + 16 * at + 4, checksum(tables(k)%b))
            call put32(out, 12 + 16 * at + 8, int(size(out), int64))
            call put32(out, 12 + 16 * at + 12, int(size(tables(k)%b), int64))
            out = [out, tables(k)%b, [(0_int8, g = 1, modulo(4 - modulo(size(tables(k)%b), 4), 4))]]
            at = at + 1
        end do
    end function font_subset

    subroutine add_components(f)
        !! The components of used composite glyphs marked used, recursively.
        type(pdf_font_t), intent(inout) :: f
        integer :: g, p, flags, comp
        integer(int64) :: lo, hi
        logical :: more
        if (.not. f%outlines .or. f%cff) return
        more = .true.
        do while (more)
            more = .false.
            do g = 0, f%n_glyphs - 1
                if (.not. f%used(g)) cycle
                call glyph_span(f, g, lo, hi)
                if (hi - lo < 10) cycle
                p = font_table(f, "glyf") + int(lo)
                if (s16(f%data, p + 1) >= 0) cycle
                p = p + 10
                do
                    if (p + 4 > size(f%data)) exit
                    flags = u16be(f%data, p + 1)
                    comp = u16be(f%data, p + 3)
                    if (comp < f%n_glyphs) then
                        if (.not. f%used(comp)) then
                            f%used(comp) = .true.
                            more = .true.
                        end if
                    end if
                    p = p + 4 + merge(4, 2, iand(flags, 1) /= 0)
                    if (iand(flags, 8) /= 0) then
                        p = p + 2
                    else if (iand(flags, 64) /= 0) then
                        p = p + 4
                    else if (iand(flags, 128) /= 0) then
                        p = p + 8
                    end if
                    if (iand(flags, 32) == 0) exit
                end do
            end do
        end do
    end subroutine add_components

    subroutine glyph_span(f, g, lo, hi)
        !! Bytes lo:hi (0-based, hi exclusive) of glyph g in the glyf table.
        type(pdf_font_t), intent(in) :: f
        integer, intent(in) :: g
        integer(int64), intent(out) :: lo, hi
        integer :: t
        lo = 0
        hi = 0
        if (.not. f%outlines .or. f%cff) return
        t = font_table(f, "loca")
        if (f%loca_long) then
            lo = u32be(f%data, t + 4 * g + 1)
            hi = u32be(f%data, t + 4 * g + 5)
        else
            lo = 2_int64 * u16be(f%data, t + 2 * g + 1)
            hi = 2_int64 * u16be(f%data, t + 2 * g + 3)
        end if
        if (hi < lo .or. hi > table_len(f, "glyf")) hi = lo
    end subroutine glyph_span

    subroutine read_name(f)
        !! The PostScript name (name id 6), letters, digits and hyphens only.
        type(pdf_font_t), intent(inout) :: f
        integer :: t, n, strings, k, r, plat, len_, off, j, c
        character(len=64) :: s
        t = font_table(f, "name")
        if (t < 0) return
        n = u16be(f%data, t + 3)
        strings = t + u16be(f%data, t + 5)
        do k = 0, n - 1
            r = t + 6 + 12 * k
            if (u16be(f%data, r + 7) /= 6) cycle
            plat = u16be(f%data, r + 1)
            len_ = u16be(f%data, r + 9)
            off = strings + u16be(f%data, r + 11)
            s = ""
            c = 0
            do j = 0, len_ - 1
                if (plat == 3 .or. plat == 0) then
                    if (modulo(j, 2) == 0) cycle
                end if
                if (c == len(s)) exit
                associate (b => u8(f%data(off + j + 1)))
                    if ((b >= 48 .and. b <= 57) .or. (b >= 65 .and. b <= 90) .or. (b >= 97 .and. b <= 122) &
                        .or. b == 45) then
                        c = c + 1
                        s(c:c) = achar(b)
                    end if
                end associate
            end do
            if (c > 0) then
                f%name = s
                return
            end if
        end do
    end subroutine read_name

    subroutine choose_cmap(f)
        !! The Unicode cmap subtable: format 12 for all planes, else format 4.
        type(pdf_font_t), intent(inout) :: f
        integer :: t, n, k, r, plat, enc, sub, fmt
        t = font_table(f, "cmap")
        if (t < 0) return
        n = u16be(f%data, t + 3)
        do k = 0, n - 1
            r = t + 4 + 8 * k
            plat = u16be(f%data, r + 1)
            enc = u16be(f%data, r + 3)
            sub = t + int(u32be(f%data, r + 5))
            if (sub + 2 > size(f%data)) cycle
            fmt = u16be(f%data, sub + 1)
            if (.not. ((plat == 3 .and. (enc == 1 .or. enc == 10)) .or. plat == 0)) cycle
            if (fmt == 12) then
                f%cmap = sub
                f%cmap_format = 12
                return
            else if (fmt == 4 .and. f%cmap_format /= 4) then
                f%cmap = sub
                f%cmap_format = 4
            end if
        end do
    end subroutine choose_cmap

    function tag(d, at) result(s)
        integer(int8), intent(in) :: d(:)
        integer, intent(in) :: at
        character(len=4) :: s
        integer :: k
        do k = 1, 4
            s(k:k) = achar(u8(d(at + k)))
        end do
    end function tag

    integer function s16(d, k)
        integer(int8), intent(in) :: d(:)
        integer, intent(in) :: k
        s16 = u16be(d, k)
        if (s16 >= 32768) s16 = s16 - 65536
    end function s16

    subroutine put16(d, at, v)
        integer(int8), intent(inout) :: d(:)
        integer, intent(in) :: at, v
        d(at + 1) = int(iand(ishft(v, -8), 255) - merge(256, 0, iand(ishft(v, -8), 255) > 127), int8)
        d(at + 2) = int(iand(v, 255) - merge(256, 0, iand(v, 255) > 127), int8)
    end subroutine put16

    subroutine put32(d, at, v)
        integer(int8), intent(inout) :: d(:)
        integer, intent(in) :: at
        integer(int64), intent(in) :: v
        integer :: k, b
        do k = 0, 3
            b = int(iand(ishft(v, -8 * (3 - k)), 255_int64))
            d(at + k + 1) = int(b - merge(256, 0, b > 127), int8)
        end do
    end subroutine put32

    integer(int64) function checksum(b) result(s)
        !! The sum of the table as big-endian 32-bit words, modulo 2**32.
        integer(int8), intent(in) :: b(:)
        integer :: k, j
        integer(int64) :: w
        s = 0
        do k = 1, size(b), 4
            w = 0
            do j = 0, 3
                w = ishft(w, 8)
                if (k + j <= size(b)) w = w + u8(b(k + j))
            end do
            s = iand(s + w, int(z'FFFFFFFF', int64))
        end do
    end function checksum

end module fortpdf_font
