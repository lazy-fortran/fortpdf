module fortpdf_cff
    !! The CFF outlines of an OpenType font (.otf, the Noto CJK collections)
    !! subset for embedding as a CIDFontType0C font program: a CID-keyed CFF
    !! whose CIDs equal the source's glyph ids, with the used glyphs'
    !! charstrings freed of subroutine calls and every other glyph empty, so
    !! that neither the subroutines nor the unused glyphs are carried along.
    use iso_fortran_env, only: int8, dp => real64
    implicit none
    private

    public :: cff_subset

    integer, parameter :: MAX_DEPTH = 10

    type :: bytes_t
        integer(int8), allocatable :: b(:)
        integer :: n = 0
    end type bytes_t

contains

    function cff_subset(data, table, used) result(out)
        !! The subset of the CFF table at 0-based offset `table` of `data` for
        !! the glyphs where `used` (from glyph 0) is true.
        integer(int8), intent(in) :: data(:)
        integer, intent(in) :: table
        logical, intent(in) :: used(0:)
        integer(int8), allocatable :: out(:)
        integer :: p, top, top_end, gsubrs, charstrings, priv_size, priv_off, fdarray, fdselect, n, g, k
        integer :: nfd, a, b, matrix_a, matrix_b
        real(dp) :: ops(48)
        integer :: nops, op
        integer, allocatable :: fd_of(:), fd_priv_size(:), fd_priv_off(:), fd_subrs(:)
        type(bytes_t) :: cs, idx_cs, privs, body
        integer, allocatable :: cs_off(:), priv_at(:), priv_len(:)
        integer :: head_len, pos_charset, pos_fdselect, pos_cs, pos_fdarray, pos_priv, len_fdarray
        allocate (out(0))
        p = table + byte(data, table + 2)
        p = index_end(data, p)
        call index_item(data, p, 0, top, top_end)
        p = index_end(data, p)
        p = index_end(data, p)
        gsubrs = p
        charstrings = 0
        priv_size = 0
        priv_off = 0
        fdarray = 0
        fdselect = 0
        matrix_a = 0
        matrix_b = 0
        do while (top < top_end)
            a = top
            call dict_entry(data, top, top_end, ops, nops, op)
            select case (op)
            case (17)
                charstrings = table + nint(ops(1))
            case (18)
                priv_size = nint(ops(1))
                priv_off = nint(ops(2))
            case (1207)
                matrix_a = a
                matrix_b = top
            case (1236)
                fdarray = table + nint(ops(1))
            case (1237)
                fdselect = table + nint(ops(1))
            end select
        end do
        if (charstrings == 0) return
        n = u16(data, charstrings)
        if (n == 0) return
        ! the font dicts' private dicts and each glyph's dict
        allocate (fd_of(0:n - 1))
        fd_of = 0
        if (fdarray > 0 .and. fdselect > 0) then
            nfd = u16(data, fdarray)
            allocate (fd_priv_size(nfd), fd_priv_off(nfd), fd_subrs(nfd))
            do k = 1, nfd
                call index_item(data, fdarray, k - 1, a, b)
                fd_priv_size(k) = 0
                fd_priv_off(k) = 0
                do while (a < b)
                    call dict_entry(data, a, b, ops, nops, op)
                    if (op == 18 .and. nops >= 2) then
                        fd_priv_size(k) = nint(ops(1))
                        fd_priv_off(k) = nint(ops(2))
                    end if
                end do
            end do
            do g = 0, n - 1
                fd_of(g) = fd_index(data, fdselect, g)
            end do
        else
            nfd = 1
            allocate (fd_priv_size(1), fd_priv_off(1), fd_subrs(1))
            fd_priv_size(1) = priv_size
            fd_priv_off(1) = priv_off
        end if
        do k = 1, nfd
            fd_subrs(k) = private_subrs(data, table, fd_priv_off(k), fd_priv_size(k))
        end do
        ! charstrings: the used ones flattened, the rest a lone endchar
        allocate (cs_off(0:n))
        cs_off(0) = 1
        do g = 0, n - 1
            if (g <= ubound(used, 1)) then
                if (used(g)) then
                    call index_item(data, charstrings, g, a, b)
                    call flatten(data, gsubrs, fd_subrs(min(nfd, fd_of(g) + 1)), a, b, cs)
                    cs_off(g + 1) = cs%n + 1
                    cycle
                end if
            end if
            call put(cs, [14_int8])
            cs_off(g + 1) = cs%n + 1
        end do
        call put_index_offsets(idx_cs, cs_off, n)
        ! private dicts without their subroutines
        allocate (priv_at(nfd), priv_len(nfd))
        do k = 1, nfd
            priv_at(k) = privs%n
            call copy_private(data, table + fd_priv_off(k), fd_priv_size(k), privs)
            priv_len(k) = privs%n - priv_at(k)
        end do
        ! layout: header, names, top dict, strings, global subrs, charset,
        ! FDSelect, charstrings, FDArray, private dicts
        len_fdarray = 3 + 4 * (nfd + 1) + nfd * 11
        head_len = 4 + name_index_len() + top_index_len() + strings_len() + 2
        pos_charset = head_len
        pos_fdselect = pos_charset + merge(5, 1, n > 1)
        pos_cs = pos_fdselect + 1 + n
        pos_fdarray = pos_cs + idx_cs%n + cs%n
        pos_priv = pos_fdarray + len_fdarray
        call put(body, [1_int8, 0_int8, 4_int8, 4_int8])
        call put_index(body, [str_bytes("CIDFont")])
        call put_top()
        call put(body, [0_int8, 2_int8, 1_int8, 1_int8, 6_int8, 14_int8])     ! strings
        call put(body, str_bytes("Adobe"))
        call put(body, str_bytes("Identity"))
        call put(body, [0_int8, 0_int8])                                     ! no global subrs
        if (n > 1) then
            call put(body, [2_int8])
            call put(body, be16(1))
            call put(body, be16(n - 2))
        else
            call put(body, [0_int8])
        end if
        call put(body, [0_int8])
        do g = 0, n - 1
            call put(body, [int(fd_of(g), int8)])
        end do
        call put(body, idx_cs%b(1:idx_cs%n))
        call put(body, cs%b(1:cs%n))
        ! FDArray: count, offset size 4, offsets, dicts of Private
        call put(body, be16(nfd))
        call put(body, [4_int8])
        do k = 0, nfd
            call put(body, be32(1 + 11 * k))
        end do
        do k = 1, nfd
            call put(body, int5(priv_len(k)))
            call put(body, int5(pos_priv + priv_at(k)))
            call put(body, [18_int8])
        end do
        call put(body, privs%b(1:privs%n))
        out = body%b(1:body%n)
    contains
        integer function name_index_len()
            name_index_len = 2 + 1 + 2 + 7
        end function name_index_len

        integer function top_dict_len()
            ! ROS, CIDCount, charset, FDSelect, CharStrings, FDArray, FontMatrix
            top_dict_len = (5 + 5 + 5 + 2) + (5 + 2) + (5 + 1) + (5 + 2) + (5 + 1) + (5 + 2) + &
                (matrix_b - matrix_a)
        end function top_dict_len

        integer function top_index_len()
            top_index_len = 2 + 1 + 2 * 4 + top_dict_len()
        end function top_index_len

        integer function strings_len()
            strings_len = 2 + 1 + 3 + 5 + 8
        end function strings_len

        subroutine put_top()
            call put(body, be16(1))
            call put(body, [4_int8])
            call put(body, be32(1))
            call put(body, be32(1 + top_dict_len()))
            call put(body, int5(391))
            call put(body, int5(392))
            call put(body, int5(0))
            call put(body, [12_int8, 30_int8])
            call put(body, int5(n))
            call put(body, [12_int8, 34_int8])
            call put(body, int5(pos_charset))
            call put(body, [15_int8])
            call put(body, int5(pos_fdselect))
            call put(body, [12_int8, 37_int8])
            call put(body, int5(pos_cs))
            call put(body, [17_int8])
            call put(body, int5(pos_fdarray))
            call put(body, [12_int8, 36_int8])
            if (matrix_b > matrix_a) call put(body, data(matrix_a + 1:matrix_b))
        end subroutine put_top
    end function cff_subset

    subroutine flatten(data, gsubrs, lsubrs, a, b, out)
        !! The charstring at bytes a:b with its subroutine calls replaced by
        !! the subroutines' code and the hint masks kept whole.
        integer(int8), intent(in) :: data(:)
        integer, intent(in) :: gsubrs, lsubrs, a, b
        type(bytes_t), intent(inout) :: out
        integer :: stems, count, last_num
        logical :: done
        stems = 0
        count = 0
        last_num = -1
        done = .false.
        call walk(a, b, 0)
    contains
        recursive subroutine walk(s, e, depth)
            integer, intent(in) :: s, e, depth
            integer :: p, b0, k, sub, s0, s1, idx
            if (depth > MAX_DEPTH) return
            p = s
            do while (p < e .and. .not. done)
                b0 = byte(data, p)
                if (b0 >= 32 .or. b0 == 28) then
                    k = 1
                    if (b0 == 28) k = 3
                    if (b0 >= 247 .and. b0 <= 254) k = 2
                    if (b0 == 255) k = 5
                    last_num = out%n
                    call put(out, data(p + 1:p + k))
                    count = count + 1
                    p = p + k
                    cycle
                end if
                select case (b0)
                case (10, 29)                                ! callsubr, callgsubr
                    if (last_num < 0) return
                    idx = number_at(out, last_num)
                    out%n = last_num
                    last_num = -1
                    count = max(0, count - 1)
                    sub = gsubrs
                    if (b0 == 10) sub = lsubrs
                    if (sub <= 0) return
                    call index_item(data, sub, idx + bias(u16(data, sub)), s0, s1)
                    p = p + 1
                    if (s1 > s0) call walk(s0, s1, depth + 1)
                case (11)                                    ! return
                    return
                case (14)                                    ! endchar
                    call put(out, [data(p + 1)])
                    done = .true.
                    return
                case (1, 3, 18, 23)                          ! stems
                    stems = stems + count / 2
                    count = 0
                    last_num = -1
                    call put(out, [data(p + 1)])
                    p = p + 1
                case (19, 20)                                ! hintmask, cntrmask
                    stems = stems + count / 2
                    count = 0
                    last_num = -1
                    k = (stems + 7) / 8
                    call put(out, data(p + 1:p + 1 + k))
                    p = p + 1 + k
                case (12)
                    count = 0
                    last_num = -1
                    call put(out, data(p + 1:p + 2))
                    p = p + 2
                case default
                    count = 0
                    last_num = -1
                    call put(out, [data(p + 1)])
                    p = p + 1
                end select
            end do
        end subroutine walk
    end subroutine flatten

    integer function number_at(buf, at) result(v)
        !! The charstring number whose bytes start at 0-based `at` of buf.
        type(bytes_t), intent(in) :: buf
        integer, intent(in) :: at
        integer :: b0, b1
        b0 = iand(int(buf%b(at + 1)), 255)
        if (b0 == 28) then
            v = iand(int(buf%b(at + 2)), 255) * 256 + iand(int(buf%b(at + 3)), 255)
            if (v >= 32768) v = v - 65536
        else if (b0 <= 246) then
            v = b0 - 139
        else if (b0 <= 250) then
            b1 = iand(int(buf%b(at + 2)), 255)
            v = (b0 - 247) * 256 + b1 + 108
        else if (b0 <= 254) then
            b1 = iand(int(buf%b(at + 2)), 255)
            v = -(b0 - 251) * 256 - b1 - 108
        else
            v = iand(int(buf%b(at + 2)), 255) * 256 + iand(int(buf%b(at + 3)), 255)
            if (v >= 32768) v = v - 65536
        end if
    end function number_at

    subroutine copy_private(data, at, length, out)
        !! The private dict's entries except its local subroutines (Subrs).
        integer(int8), intent(in) :: data(:)
        integer, intent(in) :: at, length
        type(bytes_t), intent(inout) :: out
        integer :: p, a
        real(dp) :: ops(48)
        integer :: nops, op
        p = at
        do while (p < at + length)
            a = p
            call dict_entry(data, p, at + length, ops, nops, op)
            if (op /= 19 .and. op >= 0) call put(out, data(a + 1:p))
        end do
    end subroutine copy_private

    integer function private_subrs(data, table, off, length) result(subrs)
        integer(int8), intent(in) :: data(:)
        integer, intent(in) :: table, off, length
        real(dp) :: ops(48)
        integer :: nops, op, p
        subrs = 0
        p = table + off
        do while (p < table + off + length)
            call dict_entry(data, p, table + off + length, ops, nops, op)
            if (op == 19 .and. nops >= 1) subrs = table + off + nint(ops(1))
        end do
    end function private_subrs

    integer function fd_index(data, fdselect, g) result(fd)
        integer(int8), intent(in) :: data(:)
        integer, intent(in) :: fdselect, g
        integer :: n, k, first, next
        fd = 0
        if (byte(data, fdselect) == 0) then
            fd = byte(data, fdselect + 1 + g)
        else if (byte(data, fdselect) == 3) then
            n = u16(data, fdselect + 1)
            do k = 0, n - 1
                first = u16(data, fdselect + 3 + 3 * k)
                next = u16(data, fdselect + 3 + 3 * (k + 1))
                if (g >= first .and. g < next) then
                    fd = byte(data, fdselect + 5 + 3 * k)
                    return
                end if
            end do
        end if
    end function fd_index

    pure integer function bias(n)
        integer, intent(in) :: n
        if (n < 1240) then
            bias = 107
        else if (n < 33900) then
            bias = 1131
        else
            bias = 32768
        end if
    end function bias

    ! --- bytes ---------------------------------------------------------------

    pure integer function byte(data, at)
        !! The byte at 0-based offset `at`.
        integer(int8), intent(in) :: data(:)
        integer, intent(in) :: at
        byte = 0
        if (at >= 0 .and. at < size(data)) byte = iand(int(data(at + 1)), 255)
    end function byte

    pure integer function u16(data, at)
        integer(int8), intent(in) :: data(:)
        integer, intent(in) :: at
        u16 = byte(data, at) * 256 + byte(data, at + 1)
    end function u16

    integer function offset_at(data, p, osz) result(v)
        integer(int8), intent(in) :: data(:)
        integer, intent(in) :: p, osz
        integer :: k
        v = 0
        do k = 0, osz - 1
            v = v * 256 + byte(data, p + k)
        end do
    end function offset_at

    subroutine index_item(data, p, k, a, b)
        !! 0-based bytes a (inclusive) to b (exclusive) of item k of the INDEX at p.
        integer(int8), intent(in) :: data(:)
        integer, intent(in) :: p, k
        integer, intent(out) :: a, b
        integer :: count, osz, data0
        a = 0
        b = 0
        if (p <= 0) return
        count = u16(data, p)
        if (k < 0 .or. k >= count) return
        osz = byte(data, p + 2)
        if (osz < 1 .or. osz > 4) return
        data0 = p + 3 + (count + 1) * osz - 1
        a = data0 + offset_at(data, p + 3 + k * osz, osz)
        b = data0 + offset_at(data, p + 3 + (k + 1) * osz, osz)
        if (a < 0 .or. b > size(data) .or. b < a) then
            a = 0
            b = 0
        end if
    end subroutine index_item

    integer function index_end(data, p) result(e)
        integer(int8), intent(in) :: data(:)
        integer, intent(in) :: p
        integer :: count, osz
        count = u16(data, p)
        if (count == 0) then
            e = p + 2
            return
        end if
        osz = byte(data, p + 2)
        e = p + 3 + (count + 1) * osz - 1 + offset_at(data, p + 3 + count * osz, osz)
    end function index_end

    subroutine dict_entry(data, p, end, ops, nops, op)
        !! The operands and operator of the DICT entry at p (12 x as 1200 + x).
        integer(int8), intent(in) :: data(:)
        integer, intent(inout) :: p
        integer, intent(in) :: end
        real(dp), intent(out) :: ops(:)
        integer, intent(out) :: nops, op
        integer :: b0, b1, v
        nops = 0
        op = -1
        ops = 0.0_dp
        do while (p < end)
            b0 = byte(data, p)
            if (b0 <= 21) then
                p = p + 1
                op = b0
                if (b0 == 12) then
                    op = 1200 + byte(data, p)
                    p = p + 1
                end if
                return
            end if
            nops = min(nops + 1, size(ops))
            if (b0 == 28) then
                v = u16(data, p + 1)
                if (v >= 32768) v = v - 65536
                ops(nops) = real(v, dp)
                p = p + 3
            else if (b0 == 29) then
                ops(nops) = real(offset_at(data, p + 1, 4), dp)
                p = p + 5
            else if (b0 == 30) then
                p = p + 1
                do while (p < end)
                    b1 = byte(data, p)
                    p = p + 1
                    if (iand(b1, 15) == 15 .or. ishft(b1, -4) == 15) exit
                end do
            else if (b0 >= 32 .and. b0 <= 246) then
                ops(nops) = real(b0 - 139, dp)
                p = p + 1
            else if (b0 >= 247 .and. b0 <= 250) then
                ops(nops) = real((b0 - 247) * 256 + byte(data, p + 1) + 108, dp)
                p = p + 2
            else if (b0 >= 251 .and. b0 <= 254) then
                ops(nops) = real(-(b0 - 251) * 256 - byte(data, p + 1) - 108, dp)
                p = p + 2
            else
                p = p + 1
            end if
        end do
    end subroutine dict_entry

    subroutine put(buf, b)
        type(bytes_t), intent(inout) :: buf
        integer(int8), intent(in) :: b(:)
        integer(int8), allocatable :: more(:)
        if (.not. allocated(buf%b)) allocate (buf%b(max(1024, size(b))))
        if (buf%n + size(b) > size(buf%b)) then
            allocate (more(max(2 * size(buf%b), buf%n + size(b))))
            more(1:buf%n) = buf%b(1:buf%n)
            call move_alloc(more, buf%b)
        end if
        buf%b(buf%n + 1:buf%n + size(b)) = b
        buf%n = buf%n + size(b)
    end subroutine put

    subroutine put_index_offsets(buf, off, n)
        !! An INDEX header of n items at offsets off(0:n) with 4-byte offsets.
        type(bytes_t), intent(inout) :: buf
        integer, intent(in) :: off(0:), n
        integer :: k
        call put(buf, be16(n))
        call put(buf, [4_int8])
        do k = 0, n
            call put(buf, be32(off(k)))
        end do
    end subroutine put_index_offsets

    subroutine put_index(buf, item)
        !! An INDEX of one item.
        type(bytes_t), intent(inout) :: buf
        integer(int8), intent(in) :: item(:)
        call put(buf, be16(1))
        call put(buf, [1_int8])
        call put(buf, [1_int8, int(1 + size(item), int8)])
        call put(buf, item)
    end subroutine put_index

    function str_bytes(s) result(b)
        character(*), intent(in) :: s
        integer(int8) :: b(len(s))
        integer :: k
        do k = 1, len(s)
            b(k) = int(iachar(s(k:k)), int8)
        end do
    end function str_bytes

    function be16(v) result(b)
        integer, intent(in) :: v
        integer(int8) :: b(2)
        b = [i8(ishft(v, -8)), i8(v)]
    end function be16

    function be32(v) result(b)
        integer, intent(in) :: v
        integer(int8) :: b(4)
        b = [i8(ishft(v, -24)), i8(ishft(v, -16)), i8(ishft(v, -8)), i8(v)]
    end function be32

    function int5(v) result(b)
        !! A DICT integer in its five-byte form, so that sizes are known first.
        integer, intent(in) :: v
        integer(int8) :: b(5)
        b(1) = 29_int8
        b(2:5) = be32(v)
    end function int5

    pure integer(int8) function i8(v)
        integer, intent(in) :: v
        integer :: u
        u = iand(v, 255)
        if (u > 127) u = u - 256
        i8 = int(u, int8)
    end function i8

end module fortpdf_cff
