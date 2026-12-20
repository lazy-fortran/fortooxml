module ooxml_xlsx
    !! Excel workbooks (SpreadsheetML) read into the common model's sheets:
    !! cells with their values (shared strings, inline strings, numbers,
    !! booleans, errors, cached formula results) shown through their number
    !! formats, cell styles (fonts, fills, borders, alignment), column widths
    !! and row heights in points, hidden rows and columns, merged ranges,
    !! print areas and page setup. Column widths in characters become points
    !! by the maximum digit width of the workbook's default font, as Excel
    !! computes them. Charts and pictures of a sheet's drawing become shapes
    !! of the sheet.
    use iso_fortran_env, only: int8, int64, dp => real64
    use fortstd, only: status_t, status_fail, STD_ERR_FORMAT, read_file
    use fortstd_xml, only: xml_doc_t, xml_parse, xml_attr, xml_has_attr, xml_local, xml_content, XML_ELEMENT, &
        xml_patch_t, xml_serialize
    use ooxml_package, only: package_t, package_open, package_part, package_rels, package_main, rel_t, &
        package_replace, package_save
    use fortdoc
    use ooxml_chart, only: chart_read
    implicit none
    private
    public :: xlsx_t, xlsx_open, xlsx_open_file, excel_format, excel_locale, xlsx_set_cell, xlsx_save, &
        xlsx_set_results, xlsx_insert, xlsx_filter, xlsx_freeze

    ! printed row heights over the heights in the file: rows of a custom
    ! height and rows of automatic height (Calibri 11 rows of 15 pt print
    ! 15.23 and 14.52 pt high in Excel 2024's PDF export)
    real, parameter :: CUSTOM_ROWS = 1.0155, AUTO_ROWS = 0.968
    ! the locale's decimal and thousands separators
    character(len=4), save :: dec_sep = ".", group_sep = ","
    integer, save :: dec_n = 1, group_n = 1

    character(*), parameter :: REL_SHEET = &
        "http://schemas.openxmlformats.org/officeDocument/2006/relationships/worksheet"
    character(*), parameter :: REL_STRINGS = &
        "http://schemas.openxmlformats.org/officeDocument/2006/relationships/sharedStrings"
    character(*), parameter :: REL_XSTYLES = "http://schemas.openxmlformats.org/officeDocument/2006/relationships/styles"
    character(*), parameter :: REL_XTHEME = "http://schemas.openxmlformats.org/officeDocument/2006/relationships/theme"

    type :: str_t
        character(len=:), allocatable :: s
    end type str_t

    type, extends(document_t) :: xlsx_t
        !! An Excel workbook: the common model with its package.
        type(package_t) :: pkg
        type(str_t), allocatable :: strings(:)
        integer, allocatable :: fmt_ids(:)
        character(len=64), allocatable :: fmt_codes(:)
        ! the maximum digit width of the default font in pixels at 96 dpi
        real :: digit = 7.0
        ! the advance of the default font's digits in em
        real :: digit_em = 1038.0 / 2048.0
        logical :: date1904 = .false.
        ! each sheet's part, for edits
        character(len=256), allocatable :: sheet_parts(:)
        ! the looks of conditional formats (dxfs): fill, font colour, bold, italic
        integer, allocatable :: dxfs(:, :)
    contains
        procedure :: image => xlsx_image
    end type xlsx_t

contains

    subroutine xlsx_open_file(path, d, st)
        character(*), intent(in) :: path
        type(xlsx_t), intent(out) :: d
        type(status_t), intent(out) :: st
        integer(int8), allocatable :: bytes(:)
        call read_file(path, bytes, st)
        if (.not. st%ok()) return
        call xlsx_open(bytes, d, st)
    end subroutine xlsx_open_file

    subroutine xlsx_image(self, name, data, st)
        class(xlsx_t), intent(in) :: self
        character(*), intent(in) :: name
        character(len=:), allocatable, intent(out) :: data
        type(status_t), intent(out) :: st
        call package_part(self%pkg, name, data, st)
    end subroutine xlsx_image

    subroutine xlsx_open(bytes, d, st)
        !! The workbook held in `bytes`.
        integer(int8), intent(in) :: bytes(:)
        type(xlsx_t), intent(out) :: d
        type(status_t), intent(out) :: st
        call package_open(bytes, d%pkg, st)
        if (.not. st%ok()) return
        call xlsx_load(d, st)
    end subroutine xlsx_open

    subroutine xlsx_load(d, st)
        !! The model of the workbook in package d%pkg.
        type(xlsx_t), intent(inout) :: d
        type(status_t), intent(out) :: st
        character(len=:), allocatable :: main, text
        type(xml_doc_t) :: wb
        type(rel_t), allocatable :: rels(:)
        type(status_t) :: rst
        integer :: c, sh, k, n, j, ls
        character(len=:), allocatable :: id, name, state, area
        call package_main(d%pkg, main, st)
        if (.not. st%ok()) return
        call package_part(d%pkg, main, text, st)
        if (.not. st%ok()) return
        call xml_parse(text, wb, st)
        if (.not. st%ok()) return
        call package_rels(d%pkg, main, rels, rst)
        allocate (d%sheets(0), d%strings(0), d%fmt_ids(0), d%fmt_codes(0), d%cell_styles(0), d%sheet_parts(0))
        allocate (d%body(0), d%sections(0))
        call read_theme_colors(d, rels)
        call read_strings(d, rels)
        call read_styles(d, rels)
        c = first(wb, wb%root, "workbookPr")
        if (c > 0) d%date1904 = xml_attr(wb, c, "date1904") == "1" .or. xml_attr(wb, c, "date1904") == "true"
        sh = first(wb, first(wb, wb%root, "sheets"), "sheet")
        n = 0
        do while (sh > 0)
            if (xml_local(wb, sh) == "sheet") then
                n = n + 1
                id = xml_attr(wb, sh, "r:id")
                name = xml_attr(wb, sh, "name")
                state = xml_attr(wb, sh, "state")
                do k = 1, size(rels)
                    if (rels(k)%id == id) then
                        call read_sheet(d, rels(k)%target, name, state /= "" .and. state /= "visible")
                        exit
                    end if
                end do
            end if
            sh = next_el(wb, sh)
        end do
        ! print areas: defined names _xlnm.Print_Area of a sheet
        c = first(wb, first(wb, wb%root, "definedNames"), "definedName")
        do while (c > 0)
            if (xml_attr(wb, c, "name") == "_xlnm.Print_Area" .and. xml_has_attr(wb, c, "localSheetId")) then
                ls = int(num(xml_attr(wb, c, "localSheetId"))) + 1
                area = xml_content(wb, c)
                if (ls >= 1 .and. ls <= size(d%sheets)) call print_area(area, d%sheets(ls)%area)
            end if
            c = next_el(wb, c)
        end do
        j = 0
        st = status_t()
    end subroutine xlsx_load

    ! --- XML helpers ---------------------------------------------------------

    integer function first(x, node, local) result(c)
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: node
        character(*), intent(in) :: local
        c = 0
        if (node <= 0) return
        c = x%nodes(node)%first
        do while (c > 0)
            if (x%nodes(c)%kind == XML_ELEMENT) then
                if (xml_local(x, c) == local) return
            end if
            c = x%nodes(c)%next
        end do
    end function first

    integer function next_el(x, node) result(c)
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: node
        c = x%nodes(node)%next
        do while (c > 0)
            if (x%nodes(c)%kind == XML_ELEMENT) return
            c = x%nodes(c)%next
        end do
    end function next_el

    real(dp) function num(s) result(v)
        !! A number of the file's XML (0 where it is none), read by hand: a
        !! list-directed READ came back 0 now and then in the Windows build.
        !! Up to 18 digits are kept and scaled once by a power of ten, which
        !! rounds correctly for the usual 15 to 17 significant digits.
        character(*), intent(in) :: s
        integer :: k, n, e, esign, digits, scale
        integer(int64) :: mantissa
        real(dp) :: sign
        v = 0
        n = len_trim(s)
        k = 1
        do while (k <= n)
            if (s(k:k) /= " ") exit
            k = k + 1
        end do
        if (k > n) return
        sign = 1
        if (s(k:k) == "-" .or. s(k:k) == "+") then
            if (s(k:k) == "-") sign = -1
            k = k + 1
        end if
        mantissa = 0
        digits = 0
        scale = 0
        call take_digits(.false.)
        if (k <= n) then
            if (s(k:k) == ".") then
                k = k + 1
                call take_digits(.true.)
            end if
        end if
        if (digits == 0) return
        if (k <= n) then
            if (s(k:k) == "e" .or. s(k:k) == "E") then
                k = k + 1
                esign = 1
                if (k <= n) then
                    if (s(k:k) == "-" .or. s(k:k) == "+") then
                        if (s(k:k) == "-") esign = -1
                        k = k + 1
                    end if
                end if
                e = 0
                do while (k <= n)
                    if (s(k:k) < "0" .or. s(k:k) > "9") exit
                    if (e < 100000) e = 10 * e + (iachar(s(k:k)) - 48)
                    k = k + 1
                end do
                scale = scale + esign * e
            end if
        end if
        if (k <= n) return
        v = real(mantissa, dp)
        if (scale < 0) then
            if (scale >= -22) then
                v = v / 10.0_dp**(-scale)
            else
                v = v / 10.0_dp**22 / 10.0_dp**(-scale - 22)
            end if
        else if (scale > 0) then
            v = v * 10.0_dp**scale
        end if
        v = sign * v
    contains
        subroutine take_digits(after_point)
            logical, intent(in) :: after_point
            do while (k <= n)
                if (s(k:k) < "0" .or. s(k:k) > "9") exit
                if (mantissa < 100000000000000000_int64) then
                    mantissa = 10 * mantissa + (iachar(s(k:k)) - 48)
                    if (after_point) scale = scale - 1
                else if (.not. after_point) then
                    scale = scale + 1
                end if
                digits = digits + 1
                k = k + 1
            end do
        end subroutine take_digits
    end function num

    function rel_of(rels, rtype) result(t)
        type(rel_t), intent(in) :: rels(:)
        character(*), intent(in) :: rtype
        character(len=:), allocatable :: t
        integer :: k
        t = ""
        do k = 1, size(rels)
            if (rels(k)%type == rtype) then
                t = rels(k)%target
                return
            end if
        end do
    end function rel_of

    ! --- shared parts ----------------------------------------------------------

    subroutine read_theme_colors(d, rels)
        type(xlsx_t), intent(inout) :: d
        type(rel_t), intent(in) :: rels(:)
        type(xml_doc_t) :: x
        type(status_t) :: st
        character(len=:), allocatable :: name, text
        character(*), parameter :: SLOTS(12) = [character(8) :: "dk1", "lt1", "dk2", "lt2", "accent1", &
            "accent2", "accent3", "accent4", "accent5", "accent6", "hlink", "folHlink"]
        integer :: k, j
        name = rel_of(rels, REL_XTHEME)
        if (len(name) == 0) return
        call package_part(d%pkg, name, text, st)
        if (.not. st%ok()) return
        call xml_parse(text, x, st)
        if (.not. st%ok()) return
        do k = 1, size(x%nodes)
            if (x%nodes(k)%kind /= XML_ELEMENT .or. x%nodes(k)%parent <= 0) cycle
            select case (xml_local(x, k))
            case ("srgbClr", "sysClr")
                do j = 1, 12
                    if (xml_local(x, x%nodes(k)%parent) /= trim(SLOTS(j))) cycle
                    if (xml_local(x, k) == "srgbClr") then
                        d%theme_colors(j) = hexval(xml_attr(x, k, "val"))
                    else
                        d%theme_colors(j) = hexval(xml_attr(x, k, "lastClr"))
                    end if
                end do
            case ("latin")
                if (xml_local(x, x%nodes(k)%parent) == "minorFont") d%minor_font = xml_attr(x, k, "typeface")
                if (xml_local(x, x%nodes(k)%parent) == "majorFont") d%major_font = xml_attr(x, k, "typeface")
            end select
        end do
    end subroutine read_theme_colors

    integer function hexval(s) result(c)
        !! "RRGGBB" or "AARRGGBB" as 0xRRGGBB, -1 if not a colour.
        character(*), intent(in) :: s
        integer :: ios, n
        c = -1
        n = len_trim(s)
        if (n /= 6 .and. n /= 8) return
        read (s(n - 5:n), '(z6)', iostat=ios) c
        if (ios /= 0) c = -1
    end function hexval

    integer function colour(d, x, node) result(c)
        !! A spreadsheet colour element: rgb, theme with tint, indexed.
        type(xlsx_t), intent(in) :: d
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: node
        integer :: t, idx
        real :: tint
        integer, parameter :: INDEXED(0:15) = [0, int(z'FFFFFF'), int(z'FF0000'), int(z'00FF00'), &
            int(z'0000FF'), int(z'FFFF00'), int(z'FF00FF'), int(z'00FFFF'), 0, int(z'FFFFFF'), &
            int(z'FF0000'), int(z'00FF00'), int(z'0000FF'), int(z'FFFF00'), int(z'FF00FF'), int(z'00FFFF')]
        c = -1
        if (node <= 0) return
        if (xml_has_attr(x, node, "rgb")) then
            c = hexval(xml_attr(x, node, "rgb"))
        else if (xml_has_attr(x, node, "theme")) then
            t = int(num(xml_attr(x, node, "theme")))
            ! Excel numbers the theme's colours lt1, dk1, lt2, dk2, accents...
            select case (t)
            case (0); c = d%theme_colors(2)
            case (1); c = d%theme_colors(1)
            case (2); c = d%theme_colors(4)
            case (3); c = d%theme_colors(3)
            case (4:11); c = d%theme_colors(t + 1)
            case default; c = 0
            end select
        else if (xml_has_attr(x, node, "indexed")) then
            idx = int(num(xml_attr(x, node, "indexed")))
            if (idx >= 0 .and. idx <= 15) then
                c = INDEXED(idx)
            else if (idx == 64) then
                c = 0
            end if
        end if
        if (c >= 0 .and. xml_has_attr(x, node, "tint")) then
            tint = real(num(xml_attr(x, node, "tint")))
            c = tinted(c, tint)
        end if
    end function colour

    integer function tinted(c, t) result(r)
        !! A colour lightened (t > 0) or darkened (t < 0) as Excel tints.
        integer, intent(in) :: c
        real, intent(in) :: t
        integer :: ch(3), j
        real :: v
        ch = [iand(ishft(c, -16), 255), iand(ishft(c, -8), 255), iand(c, 255)]
        do j = 1, 3
            v = real(ch(j))
            if (t < 0) then
                v = v * (1 + t)
            else
                v = v + (255 - v) * t
            end if
            ch(j) = max(0, min(255, nint(v)))
        end do
        r = ishft(ch(1), 16) + ishft(ch(2), 8) + ch(3)
    end function tinted

    subroutine read_strings(d, rels)
        type(xlsx_t), intent(inout) :: d
        type(rel_t), intent(in) :: rels(:)
        type(xml_doc_t) :: x
        type(status_t) :: st
        character(len=:), allocatable :: name, text
        integer :: si, n
        name = rel_of(rels, REL_STRINGS)
        if (len(name) == 0) return
        call package_part(d%pkg, name, text, st)
        if (.not. st%ok()) return
        call xml_parse(text, x, st)
        if (.not. st%ok()) return
        n = 0
        si = first(x, x%root, "si")
        do while (si > 0)
            n = n + 1
            si = next_el(x, si)
        end do
        deallocate (d%strings)
        allocate (d%strings(n))
        n = 0
        si = first(x, x%root, "si")
        do while (si > 0)
            n = n + 1
            d%strings(n)%s = rich_text(x, si)
            si = next_el(x, si)
        end do
    end subroutine read_strings

    function rich_text(x, si) result(s)
        !! The text of a string item: its t, or the t of its runs (not the
        !! phonetic runs).
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: si
        character(len=:), allocatable :: s
        integer :: c
        s = ""
        if (si <= 0) return
        c = x%nodes(si)%first
        do while (c > 0)
            if (x%nodes(c)%kind == XML_ELEMENT) then
                select case (xml_local(x, c))
                case ("t"); s = s // xml_content(x, c)
                case ("r"); s = s // xml_content(x, first(x, c, "t"))
                end select
            end if
            c = x%nodes(c)%next
        end do
    end function rich_text

    subroutine read_styles(d, rels)
        !! Number formats, fonts, fills, borders and cell formats (cellXfs).
        type(xlsx_t), intent(inout) :: d
        type(rel_t), intent(in) :: rels(:)
        type(xml_doc_t) :: x
        type(status_t) :: st
        character(len=:), allocatable :: name, text
        type(rprops_t), allocatable :: fonts(:)
        integer, allocatable :: fills(:)
        type(border_t), allocatable :: borders(:, :)
        integer :: c, e, k, n, a
        type(cell_style_t) :: cs
        name = rel_of(rels, REL_XSTYLES)
        allocate (fonts(0), fills(0), borders(4, 0))
        if (len(name) == 0) then
            d%cell_styles = [cell_style_t()]
            return
        end if
        call package_part(d%pkg, name, text, st)
        if (.not. st%ok()) return
        call xml_parse(text, x, st)
        if (.not. st%ok()) return
        c = first(x, first(x, x%root, "numFmts"), "numFmt")
        do while (c > 0)
            d%fmt_ids = [d%fmt_ids, int(num(xml_attr(x, c, "numFmtId")))]
            d%fmt_codes = [character(len=64) :: d%fmt_codes, xml_attr(x, c, "formatCode")]
            c = next_el(x, c)
        end do
        c = first(x, first(x, x%root, "fonts"), "font")
        do while (c > 0)
            fonts = [fonts, font(c)]
            c = next_el(x, c)
        end do
        if (size(fonts) > 0) then
            d%default_rp = fonts(1)
            d%digit = digit_width(trim(fonts(1)%font), fonts(1)%size)
            d%digit_em = digit_em(trim(fonts(1)%font))
        end if
        c = first(x, first(x, x%root, "fills"), "fill")
        do while (c > 0)
            e = first(x, c, "patternFill")
            k = -1
            if (e > 0) then
                if (xml_attr(x, e, "patternType") /= "none" .and. len(xml_attr(x, e, "patternType")) > 0) &
                    k = colour(d, x, first(x, e, "fgColor"))
            end if
            fills = [fills, k]
            c = next_el(x, c)
        end do
        c = first(x, first(x, x%root, "borders"), "border")
        n = 0
        do while (c > 0)
            n = n + 1
            c = next_el(x, c)
        end do
        deallocate (borders)
        allocate (borders(4, n))
        n = 0
        c = first(x, first(x, x%root, "borders"), "border")
        do while (c > 0)
            n = n + 1
            borders(1, n) = edge(first(x, c, "top"))
            borders(2, n) = edge(first(x, c, "left"))
            borders(3, n) = edge(first(x, c, "bottom"))
            borders(4, n) = edge(first(x, c, "right"))
            c = next_el(x, c)
        end do
        ! the differential formats conditional formats give cells
        n = 0
        c = first(x, first(x, x%root, "dxfs"), "dxf")
        do while (c > 0)
            n = n + 1
            c = next_el(x, c)
        end do
        allocate (d%dxfs(4, n))
        d%dxfs = -1
        n = 0
        c = first(x, first(x, x%root, "dxfs"), "dxf")
        do while (c > 0)
            n = n + 1
            e = first(x, first(x, c, "fill"), "patternFill")
            if (e > 0) then
                ! a dxf's solid fill is its bgColor
                if (first(x, e, "bgColor") > 0) then
                    d%dxfs(1, n) = colour(d, x, first(x, e, "bgColor"))
                else if (first(x, e, "fgColor") > 0) then
                    d%dxfs(1, n) = colour(d, x, first(x, e, "fgColor"))
                end if
            end if
            e = first(x, c, "font")
            if (e > 0) then
                if (first(x, e, "color") > 0) d%dxfs(2, n) = colour(d, x, first(x, e, "color"))
                if (first(x, e, "b") > 0) d%dxfs(3, n) = merge(0, 1, off(xml_attr(x, first(x, e, "b"), "val")))
                if (first(x, e, "i") > 0) d%dxfs(4, n) = merge(0, 1, off(xml_attr(x, first(x, e, "i"), "val")))
            end if
            c = next_el(x, c)
        end do
        c = first(x, first(x, x%root, "cellXfs"), "xf")
        do while (c > 0)
            cs = cell_style_t()
            k = int(num(xml_attr(x, c, "fontId"))) + 1
            if (k >= 1 .and. k <= size(fonts)) cs%font = fonts(k)
            k = int(num(xml_attr(x, c, "fillId"))) + 1
            if (k >= 1 .and. k <= size(fills)) cs%fill = fills(k)
            k = int(num(xml_attr(x, c, "borderId"))) + 1
            if (k >= 1 .and. k <= size(borders, 2)) cs%edge = borders(:, k)
            cs%num_fmt = format_code(d, int(num(xml_attr(x, c, "numFmtId"))))
            a = first(x, c, "alignment")
            if (a > 0) then
                select case (xml_attr(x, a, "horizontal"))
                case ("left"); cs%h_align = HALIGN_LEFT
                case ("center", "centerContinuous"); cs%h_align = HALIGN_CENTER
                case ("right"); cs%h_align = HALIGN_RIGHT
                case ("fill"); cs%h_align = HALIGN_FILL
                case ("justify", "distributed"); cs%h_align = HALIGN_JUSTIFY
                end select
                select case (xml_attr(x, a, "vertical"))
                case ("top"); cs%v_align = CELL_TOP
                case ("center"); cs%v_align = CELL_CENTER
                case ("bottom", ""); cs%v_align = CELL_BOTTOM
                end select
                cs%wrap = xml_attr(x, a, "wrapText") == "1" .or. xml_attr(x, a, "wrapText") == "true"
                cs%indent = int(num(xml_attr(x, a, "indent")))
                cs%rotation = int(num(xml_attr(x, a, "textRotation")))
            else
                cs%v_align = CELL_BOTTOM
            end if
            d%cell_styles = [d%cell_styles, cs]
            c = next_el(x, c)
        end do
        if (size(d%cell_styles) == 0) d%cell_styles = [cell_style_t()]
    contains
        logical function off(v)
            !! A boolean attribute that switches its property off.
            character(*), intent(in) :: v
            off = v == "0" .or. v == "false"
        end function off

        type(rprops_t) function font(f) result(rp)
            integer, intent(in) :: f
            integer :: e2
            rp%size = 22
            rp%bold = 0
            rp%italic = 0
            rp%color = 0
            e2 = first(x, f, "sz")
            if (e2 > 0) rp%size = nint(2 * num(xml_attr(x, e2, "val")))
            ! <u val="none"/> and <strike val="0"/> switch them off
            if (first(x, f, "u") > 0) then
                if (xml_attr(x, first(x, f, "u"), "val") /= "none") rp%underline = 1
            end if
            if (first(x, f, "strike") > 0) rp%strike = merge(0, 1, off(xml_attr(x, first(x, f, "strike"), "val")))
            if (first(x, f, "b") > 0) rp%bold = merge(0, 1, off(xml_attr(x, first(x, f, "b"), "val")))
            if (first(x, f, "i") > 0) rp%italic = merge(0, 1, off(xml_attr(x, first(x, f, "i"), "val")))
            e2 = first(x, f, "name")
            if (e2 > 0) rp%font = xml_attr(x, e2, "val")
            e2 = first(x, f, "color")
            if (e2 > 0) then
                rp%color = colour(d, x, e2)
                if (rp%color < 0) rp%color = 0
            end if
            e2 = first(x, f, "vertAlign")
            if (e2 > 0) then
                if (xml_attr(x, e2, "val") == "superscript") rp%valign = VALIGN_SUPER
                if (xml_attr(x, e2, "val") == "subscript") rp%valign = VALIGN_SUB
            end if
        end function font

        type(border_t) function edge(e2) result(b)
            integer, intent(in) :: e2
            character(len=:), allocatable :: v
            b%style = BORDER_NONE
            if (e2 <= 0) return
            v = xml_attr(x, e2, "style")
            select case (v)
            case ("", "none"); b%style = BORDER_NONE
            case ("double"); b%style = BORDER_DOUBLE
                b%size = 4
            case ("dotted", "hair"); b%style = BORDER_DOTTED
                b%size = 2
            case ("dashed", "mediumDashed", "dashDot", "mediumDashDot", "dashDotDot", "mediumDashDotDot", &
                "slantDashDot")
                b%style = BORDER_DASHED
                b%size = merge(8, 4, v(1:min(6, len(v))) == "medium")
            case ("medium"); b%style = BORDER_SINGLE
                b%size = 8
            case ("thick"); b%style = BORDER_SINGLE
                b%size = 12
            case default; b%style = BORDER_SINGLE
                b%size = 4
            end select
            b%color = colour(d, x, first(x, e2, "color"))
            if (b%color < 0) b%color = 0
        end function edge
    end subroutine read_styles

    real function digit_em(family) result(em)
        !! The advance of a font's digits in em (Calibri's 1038 of 2048 units,
        !! Arial's 1139).
        character(*), intent(in) :: family
        select case (family)
        case ("Arial", "Helvetica", "Liberation Sans")
            em = 1139.0 / 2048.0
        case default
            em = 1038.0 / 2048.0
        end select
    end function digit_em

    real function digit_width(family, half_points) result(px)
        !! The maximum digit width in pixels at 96 dpi of the workbook's
        !! default font, which column widths count in (Excel's values).
        character(*), intent(in) :: family
        integer, intent(in) :: half_points
        real :: pt
        pt = half_points / 2.0
        select case (family)
        case ("Calibri", "Aptos", "Aptos Narrow")
            px = 7.0 * pt / 11.0
        case ("Arial", "Helvetica")
            px = 7.0 * pt / 10.0
        case default
            px = 7.0 * pt / 11.0
        end select
        px = real(nint(px))
        if (px < 5.0) px = 5.0
    end function digit_width

    function format_code(d, id) result(code)
        !! The format code of number format `id`: the workbook's own, else
        !! Excel's built-in one.
        type(xlsx_t), intent(in) :: d
        integer, intent(in) :: id
        character(len=64) :: code
        integer :: k
        do k = 1, size(d%fmt_ids)
            if (d%fmt_ids(k) == id) then
                code = d%fmt_codes(k)
                return
            end if
        end do
        select case (id)
        case (1); code = "0"
        case (2); code = "0.00"
        case (3); code = "#,##0"
        case (4); code = "#,##0.00"
        case (9); code = "0%"
        case (10); code = "0.00%"
        case (11); code = "0.00E+00"
        case (12); code = "# ?/?"
        case (14); code = "dd.mm.yyyy"
        case (15); code = "d-mmm-yy"
        case (16); code = "d-mmm"
        case (17); code = "mmm-yy"
        case (18); code = "h:mm AM/PM"
        case (19); code = "h:mm:ss AM/PM"
        case (20); code = "h:mm"
        case (21); code = "h:mm:ss"
        case (22); code = "dd.mm.yyyy h:mm"
        case (37); code = "#,##0 ;(#,##0)"
        case (38); code = "#,##0 ;[Red](#,##0)"
        case (39); code = "#,##0.00;(#,##0.00)"
        case (40); code = "#,##0.00;[Red](#,##0.00)"
        case (45); code = "mm:ss"
        case (46); code = "[h]:mm:ss"
        case (47); code = "mmss.0"
        case (48); code = "##0.0E+0"
        case (49); code = "@"
        case default; code = "General"
        end select
    end function format_code

    ! --- sheets --------------------------------------------------------------

    subroutine read_sheet(d, name, title, hidden)
        type(xlsx_t), intent(inout) :: d
        character(*), intent(in) :: name, title
        logical, intent(in) :: hidden
        type(xml_doc_t) :: x
        type(status_t) :: st
        character(len=:), allocatable :: text, t, v
        type(sheet_t) :: s
        type(sheet_cell_t) :: cell
        type(sheet_t), allocatable :: grown(:)
        integer :: c, r, e, row, col, k, mn, mx, maxc, maxr, ps, rowstyle
        integer :: kept(4)
        real :: w
        call package_part(d%pkg, name, text, st)
        if (.not. st%ok()) return
        call xml_parse(text, x, st)
        if (.not. st%ok()) return
        s%name = title
        s%hidden = hidden
        allocate (s%cells(64), s%merges(4, 0))
        ! defaults: 8 characters and 5 px of padding, rounded up to 8 px
        ! (Excel's 64 px of 8.43 characters), rows of 15 pt
        s%default_width = 0.75 * 8.0 * ceiling((8.0 * d%digit + 5.0) / 8.0)
        s%default_height = 15.0
        e = first(x, x%root, "sheetFormatPr")
        if (e > 0) then
            if (xml_has_attr(x, e, "defaultRowHeight")) s%default_height = real(num(xml_attr(x, e, "defaultRowHeight")))
            if (xml_has_attr(x, e, "baseColWidth")) s%default_width = 0.75 * 8.0 * &
                ceiling((real(num(xml_attr(x, e, "baseColWidth"))) * d%digit + 5.0) / 8.0)
            if (xml_has_attr(x, e, "defaultColWidth")) &
                s%default_width = col_points(d, real(num(xml_attr(x, e, "defaultColWidth"))))
        end if
        if (attr0(x, e, "customHeight") == "1") then
            s%default_height = s%default_height * CUSTOM_ROWS
        else
            s%default_height = s%default_height * AUTO_ROWS
        end if
        ! the used extent first, to size the arrays
        maxc = 1
        maxr = 1
        r = first(x, first(x, x%root, "sheetData"), "row")
        do while (r > 0)
            maxr = max(maxr, int(num(xml_attr(x, r, "r"))))
            c = first(x, r, "c")
            do while (c > 0)
                call cell_ref(xml_attr(x, c, "r"), row, col)
                maxc = max(maxc, col)
                c = next_el(x, c)
            end do
            r = next_el(x, r)
        end do
        e = first(x, first(x, x%root, "cols"), "col")
        do while (e > 0)
            maxc = max(maxc, min(16384, int(num(xml_attr(x, e, "max")))))
            e = next_el(x, e)
        end do
        maxc = min(maxc, 16384)
        allocate (s%col_width(maxc), s%row_height(maxr), s%col_hidden(maxc), s%row_hidden(maxr))
        s%col_width = 0
        s%row_height = 0
        s%col_hidden = .false.
        s%row_hidden = .false.
        e = first(x, first(x, x%root, "cols"), "col")
        do while (e > 0)
            mn = max(1, int(num(xml_attr(x, e, "min"))))
            mx = min(maxc, int(num(xml_attr(x, e, "max"))))
            w = col_points(d, real(num(xml_attr(x, e, "width"))))
            do k = mn, mx
                s%col_width(k) = w
                s%col_hidden(k) = xml_attr(x, e, "hidden") == "1" .or. xml_attr(x, e, "hidden") == "true"
            end do
            e = next_el(x, e)
        end do
        r = first(x, first(x, x%root, "sheetData"), "row")
        do while (r > 0)
            row = int(num(xml_attr(x, r, "r")))
            if (row >= 1 .and. row <= maxr) then
                if (xml_has_attr(x, r, "ht")) then
                    s%row_height(row) = real(num(xml_attr(x, r, "ht")))
                    ! printed: custom heights 1.55 % taller, automatic ones 3.2 % lower
                    if (xml_attr(x, r, "customHeight") == "1" .or. xml_attr(x, r, "customHeight") == "true") then
                        s%row_height(row) = s%row_height(row) * CUSTOM_ROWS
                    else
                        s%row_height(row) = s%row_height(row) * AUTO_ROWS
                    end if
                end if
                s%row_hidden(row) = xml_attr(x, r, "hidden") == "1" .or. xml_attr(x, r, "hidden") == "true"
            end if
            rowstyle = 0
            if (xml_attr(x, r, "customFormat") == "1") rowstyle = int(num(xml_attr(x, r, "s"))) + 1
            c = first(x, r, "c")
            do while (c > 0)
                cell = sheet_cell_t()
                call cell_ref(xml_attr(x, c, "r"), cell%row, cell%col)
                if (cell%row == 0) cell%row = row
                cell%style = int(num(xml_attr(x, c, "s"))) + 1
                if (.not. xml_has_attr(x, c, "s") .and. rowstyle > 0) cell%style = rowstyle
                if (cell%style > size(d%cell_styles)) cell%style = 1
                t = xml_attr(x, c, "t")
                v = xml_content(x, first(x, c, "v"))
                cell%formula = xml_content(x, first(x, c, "f"))
                select case (t)
                case ("s")
                    k = int(num(v)) + 1
                    cell%kind = CELL_STRING
                    cell%text = ""
                    if (k >= 1 .and. k <= size(d%strings)) cell%text = d%strings(k)%s
                case ("inlineStr")
                    cell%kind = CELL_STRING
                    cell%text = rich_text(x, first(x, c, "is"))
                case ("str")
                    cell%kind = CELL_STRING
                    cell%text = v
                case ("b")
                    cell%kind = CELL_BOOL
                    cell%value = num(v)
                    cell%text = merge("TRUE ", "FALSE", v == "1")
                    cell%text = trim(cell%text)
                case ("e")
                    cell%kind = CELL_ERROR
                    cell%text = v
                case default
                    if (len(v) > 0) then
                        cell%kind = CELL_NUMBER
                        cell%value = num(v)
                        cell%text = excel_format(cell%value, trim(d%cell_styles(cell%style)%num_fmt), d%date1904)
                    else if (len(cell%formula) > 0) then
                        ! a formula not yet calculated shows itself
                        cell%kind = CELL_STRING
                        cell%text = "=" // cell%formula
                    else
                        cell%kind = CELL_EMPTY
                        cell%text = ""
                    end if
                end select
                if (cell%kind /= CELL_EMPTY .or. cell%style > 1) call sheet_add_cell(s, cell)
                c = next_el(x, c)
            end do
            r = next_el(x, r)
        end do
        e = first(x, first(x, x%root, "mergeCells"), "mergeCell")
        do while (e > 0)
            call print_area(xml_attr(x, e, "ref"), s%area)
            s%merges = reshape([s%merges, s%area], [4, size(s%merges, 2) + 1])
            s%area = 0
            e = next_el(x, e)
        end do
        ! frozen rows and columns: the first view's pane, frozen
        e = first(x, first(x, first(x, x%root, "sheetViews"), "sheetView"), "pane")
        if (e > 0) then
            if (index(xml_attr(x, e, "state"), "frozen") == 1) then
                s%freeze_cols = nint(num(xml_attr(x, e, "xSplit")))
                s%freeze_rows = nint(num(xml_attr(x, e, "ySplit")))
            end if
        end if
        ! the range with filter buttons
        e = first(x, x%root, "autoFilter")
        if (e > 0) then
            kept = s%area
            call print_area(xml_attr(x, e, "ref"), s%area)
            s%filter = s%area
            s%area = kept
        end if
        call read_conditions(d, x, s)
        e = first(x, x%root, "pageMargins")
        if (e > 0) then
            s%margins(1) = real(72 * num(xml_attr(x, e, "left")))
            s%margins(2) = real(72 * num(xml_attr(x, e, "right")))
            s%margins(3) = real(72 * num(xml_attr(x, e, "top")))
            s%margins(4) = real(72 * num(xml_attr(x, e, "bottom")))
            s%margins(5) = real(72 * num(xml_attr(x, e, "header")))
            s%margins(6) = real(72 * num(xml_attr(x, e, "footer")))
        end if
        ps = first(x, x%root, "pageSetup")
        if (ps > 0) then
            s%landscape = xml_attr(x, ps, "orientation") == "landscape"
            if (xml_has_attr(x, ps, "scale")) s%scale = int(num(xml_attr(x, ps, "scale")))
            select case (int(num(xml_attr(x, ps, "paperSize"))))
            case (1)
                s%page_w = 612.0
                s%page_h = 792.0
            case (8)
                s%page_w = 841.9
                s%page_h = 1190.6
            case default
                s%page_w = 595.3
                s%page_h = 841.9
            end select
            e = first(x, first(x, x%root, "sheetPr"), "pageSetUpPr")
            if (e > 0) then
                if (xml_attr(x, e, "fitToPage") == "1" .or. xml_attr(x, e, "fitToPage") == "true") then
                    s%fit_width = 1
                    s%fit_height = 1
                    if (xml_has_attr(x, ps, "fitToWidth")) s%fit_width = int(num(xml_attr(x, ps, "fitToWidth")))
                    if (xml_has_attr(x, ps, "fitToHeight")) s%fit_height = int(num(xml_attr(x, ps, "fitToHeight")))
                end if
            end if
        end if
        if (s%landscape) then
            w = s%page_w
            s%page_w = s%page_h
            s%page_h = w
        end if
        e = first(x, x%root, "printOptions")
        if (e > 0) then
            s%gridlines = xml_attr(x, e, "gridLines") == "1" .or. xml_attr(x, e, "gridLines") == "true"
            s%center_h = xml_attr(x, e, "horizontalCentered") == "1" .or. xml_attr(x, e, "horizontalCentered") == "true"
            s%center_v = xml_attr(x, e, "verticalCentered") == "1" .or. xml_attr(x, e, "verticalCentered") == "true"
        end if
        allocate (s%shapes(0))
        e = first(x, x%root, "drawing")
        if (e > 0) call read_drawing(d, name, xml_attr(x, e, "r:id"), s)
        call print_scale(d, s)
        allocate (grown(size(d%sheets) + 1))
        grown(1:size(d%sheets)) = d%sheets
        grown(size(grown)) = s
        call move_alloc(grown, d%sheets)
        d%sheet_parts = [d%sheet_parts, [character(len=256) :: name]]
    end subroutine read_sheet

    subroutine read_conditions(d, x, s)
        !! The sheet's conditional formats (colour scales, expressions,
        !! comparisons, data bars), sorted by priority.
        type(xlsx_t), intent(in) :: d
        type(xml_doc_t), intent(in) :: x
        type(sheet_t), intent(inout) :: s
        type(cond_format_t) :: cf
        type(cond_format_t), allocatable :: all(:), grown(:)
        integer :: c, r, e, k, n, dxf, j
        character(len=:), allocatable :: refs, one
        integer :: area(4)
        allocate (all(0))
        c = first(x, x%root, "conditionalFormatting")
        do while (c > 0)
            if (xml_local(x, c) == "conditionalFormatting") then
                ! the ranges of sqref, separated by spaces
                refs = trim(xml_attr(x, c, "sqref")) // " "
                r = first(x, c, "cfRule")
                do while (r > 0)
                    cf = cond_format_t()
                    allocate (cf%ranges(4, 0))
                    k = 1
                    do while (k <= len(refs))
                        n = index(refs(k:), " ")
                        if (n <= 1) then
                            k = k + 1
                            cycle
                        end if
                        one = refs(k:k + n - 2)
                        k = k + n
                        call print_area(one, area)
                        if (area(1) > 0) cf%ranges = reshape([cf%ranges, area], [4, size(cf%ranges, 2) + 1])
                    end do
                    cf%priority = int(num(xml_attr(x, r, "priority")))
                    cf%stop = xml_attr(x, r, "stopIfTrue") == "1"
                    dxf = -1
                    if (xml_has_attr(x, r, "dxfId")) dxf = int(num(xml_attr(x, r, "dxfId"))) + 1
                    if (allocated(d%dxfs) .and. dxf >= 1) then
                        if (dxf <= size(d%dxfs, 2)) then
                            cf%fill = d%dxfs(1, dxf)
                            cf%colour = d%dxfs(2, dxf)
                            cf%bold = d%dxfs(3, dxf)
                            cf%italic = d%dxfs(4, dxf)
                        end if
                    end if
                    select case (xml_attr(x, r, "type"))
                    case ("colorScale")
                        cf%kind = COND_SCALE
                        e = first(x, first(x, r, "colorScale"), "cfvo")
                        j = 0
                        do while (e > 0 .and. j < 3)
                            if (xml_local(x, e) == "cfvo") then
                                j = j + 1
                                cf%point_kind(j) = xml_attr(x, e, "type")
                                cf%point_value(j) = num(xml_attr(x, e, "val"))
                            end if
                            e = next_el(x, e)
                        end do
                        cf%n_points = j
                        e = first(x, first(x, r, "colorScale"), "color")
                        j = 0
                        do while (e > 0 .and. j < 3)
                            if (xml_local(x, e) == "color") then
                                j = j + 1
                                cf%point_colour(j) = colour(d, x, e)
                            end if
                            e = next_el(x, e)
                        end do
                    case ("dataBar")
                        cf%kind = COND_BAR
                        cf%point_colour(1) = colour(d, x, first(x, first(x, r, "dataBar"), "color"))
                    case ("expression")
                        cf%kind = COND_EXPRESSION
                        cf%formula = xml_content(x, first(x, r, "formula"))
                    case ("cellIs")
                        cf%kind = COND_CELL_IS
                        cf%operator = xml_attr(x, r, "operator")
                        e = first(x, r, "formula")
                        if (e > 0) cf%formula = xml_content(x, e)
                        e = next_el(x, e)
                        if (e > 0) then
                            if (xml_local(x, e) == "formula") cf%formula2 = xml_content(x, e)
                        end if
                    end select
                    if (cf%kind > 0 .and. size(cf%ranges, 2) > 0) then
                        allocate (grown(size(all) + 1))
                        grown(1:size(all)) = all
                        grown(size(grown)) = cf
                        call move_alloc(grown, all)
                    end if
                    r = next_el(x, r)
                    if (r > 0) then
                        if (xml_local(x, r) /= "cfRule") r = 0
                    end if
                end do
            end if
            c = next_el(x, c)
        end do
        ! lower priority numbers first
        do k = 2, size(all)
            cf = all(k)
            j = k - 1
            do while (j >= 1)
                if (all(j)%priority <= cf%priority) exit
                all(j + 1) = all(j)
                j = j - 1
            end do
            all(j + 1) = cf
        end do
        call move_alloc(all, s%conds)
    end subroutine read_conditions

    subroutine print_scale(d, s)
        !! Widths and heights as Excel prints them. Columns count in the
        !! default font's digit width, which the screen rounds to whole pixels
        !! at 96 dpi and print to whole dots at 600 dpi (Calibri 11: 7 px,
        !! 5.25 pt on screen; 47 dots, 5.64 pt in print, 7.5 % wider; Arial
        !! 10: 46 dots, 5.1 % wider); rows were scaled as they were read.
        type(xlsx_t), intent(inout) :: d
        type(sheet_t), intent(inout) :: s
        real :: fx, dots
        integer :: k
        dots = d%digit_em * d%default_rp%size / 2.0 * 600.0 / 72.0
        ! Calibri 11's 46.5 dots print as 47, Arial 10's 46.3 as 46
        ! (Excel's PDFs: columns 7.4 % and 5.1 % wider than on screen)
        if (d%digit_em > 0.55) then
            dots = real(nint(dots))
        else
            dots = real(ceiling(dots))
        end if
        fx = dots * 72.0 / 600.0 / (0.75 * d%digit)
        if (d%default_rp%size <= 0) fx = 1.0
        s%col_width = s%col_width * fx
        s%default_width = s%default_width * fx
        do k = 1, size(s%shapes)
            associate (sh => d%shapes(s%shapes(k)))
                sh%x = nint(sh%x * fx, int64)
                sh%cx = nint(sh%cx * fx, int64)
            end associate
        end do
    end subroutine print_scale

    subroutine read_drawing(d, sheet_part, id, s)
        !! The charts and pictures of a sheet's drawing part, their frames
        !! in EMU from the top left of A1 (twoCellAnchor, oneCellAnchor and
        !! absoluteAnchor).
        type(xlsx_t), intent(inout) :: d
        character(*), intent(in) :: sheet_part, id
        type(sheet_t), intent(inout) :: s
        type(rel_t), allocatable :: rels(:), drels(:)
        type(xml_doc_t) :: x
        type(status_t) :: st
        character(len=:), allocatable :: part, text
        integer :: a, f, t, g, k
        integer(int64) :: x0, y0, x1, y1
        type(shape_t) :: sh
        type(chart_t) :: chart
        type(chart_t), allocatable :: grown(:)
        call package_rels(d%pkg, sheet_part, rels, st)
        if (.not. st%ok()) return
        part = target_of(rels, id)
        if (len(part) == 0) return
        call package_part(d%pkg, part, text, st)
        if (.not. st%ok()) return
        call xml_parse(text, x, st)
        if (.not. st%ok()) return
        call package_rels(d%pkg, part, drels, st)
        if (.not. st%ok()) allocate (drels(0))
        if (.not. allocated(d%charts)) allocate (d%charts(0))
        a = x%nodes(x%root)%first
        do while (a > 0)
            if (x%nodes(a)%kind == XML_ELEMENT) then
                select case (xml_local(x, a))
                case ("twoCellAnchor", "oneCellAnchor", "absoluteAnchor")
                    f = first(x, a, "from")
                    if (f > 0) then
                        x0 = cell_x(int(num(xml_content(x, first(x, f, "col"))))) + &
                            int(num(xml_content(x, first(x, f, "colOff"))), int64)
                        y0 = cell_y(int(num(xml_content(x, first(x, f, "row"))))) + &
                            int(num(xml_content(x, first(x, f, "rowOff"))), int64)
                    else
                        g = first(x, a, "pos")
                        x0 = int(num(attr0(x, g, "x")), int64)
                        y0 = int(num(attr0(x, g, "y")), int64)
                    end if
                    t = first(x, a, "to")
                    if (t > 0) then
                        x1 = cell_x(int(num(xml_content(x, first(x, t, "col"))))) + &
                            int(num(xml_content(x, first(x, t, "colOff"))), int64)
                        y1 = cell_y(int(num(xml_content(x, first(x, t, "row"))))) + &
                            int(num(xml_content(x, first(x, t, "rowOff"))), int64)
                    else
                        g = first(x, a, "ext")
                        x1 = x0 + int(num(attr0(x, g, "cx")), int64)
                        y1 = y0 + int(num(attr0(x, g, "cy")), int64)
                    end if
                    sh = shape_t()
                    sh%x = x0
                    sh%y = y0
                    sh%cx = max(0_int64, x1 - x0)
                    sh%cy = max(0_int64, y1 - y0)
                    g = content(a)
                    if (g == 0) then
                        a = x%nodes(a)%next
                        cycle
                    end if
                    select case (xml_local(x, g))
                    case ("graphicFrame")
                        t = first(x, first(x, first(x, g, "graphic"), "graphicData"), "chart")
                        if (t == 0) then
                            a = x%nodes(a)%next
                            cycle
                        end if
                        ! the chart's part, which draws it as a picture
                        sh%image = target_of(drels, attr0(x, t, "r:id"))
                        call package_part(d%pkg, sh%image, text, st)
                        if (.not. st%ok()) then
                            a = x%nodes(a)%next
                            cycle
                        end if
                        call chart_read(text, d%theme_colors, chart, st)
                        if (.not. st%ok()) then
                            a = x%nodes(a)%next
                            cycle
                        end if
                        allocate (grown(size(d%charts) + 1))
                        grown(1:size(d%charts)) = d%charts
                        grown(size(grown)) = chart
                        call move_alloc(grown, d%charts)
                        sh%kind = SHAPE_CHART
                        sh%chart = size(d%charts)
                    case ("pic")
                        t = first(x, first(x, g, "blipFill"), "blip")
                        sh%kind = SHAPE_PICTURE
                        sh%image = target_of(drels, attr0(x, t, "r:embed"))
                        if (len(sh%image) == 0) then
                            a = x%nodes(a)%next
                            cycle
                        end if
                    case default
                        a = x%nodes(a)%next
                        cycle
                    end select
                    k = doc_add_shape(d, sh)
                    s%shapes = [s%shapes, k]
                end select
            end if
            a = x%nodes(a)%next
        end do

    contains

        integer function content(anchor) result(c)
            !! The anchor's graphic frame or picture, inside mc:AlternateContent too.
            integer, intent(in) :: anchor
            integer :: m
            c = x%nodes(anchor)%first
            do while (c > 0)
                if (x%nodes(c)%kind == XML_ELEMENT) then
                    select case (xml_local(x, c))
                    case ("graphicFrame", "pic")
                        return
                    case ("AlternateContent")
                        m = first(x, c, "Choice")
                        if (m > 0) then
                            m = x%nodes(m)%first
                            do while (m > 0)
                                if (x%nodes(m)%kind == XML_ELEMENT) then
                                    if (xml_local(x, m) == "graphicFrame" .or. xml_local(x, m) == "pic") then
                                        c = m
                                        return
                                    end if
                                end if
                                m = x%nodes(m)%next
                            end do
                        end if
                    end select
                end if
                c = x%nodes(c)%next
            end do
        end function content

        integer(int64) function cell_x(col) result(e)
            !! The left edge of 0-based column col in EMU.
            integer, intent(in) :: col
            integer :: k
            e = 0
            do k = 1, col
                e = e + nint(track(s%col_width, s%col_hidden, k, s%default_width) * 12700.0, int64)
            end do
        end function cell_x

        integer(int64) function cell_y(row) result(e)
            !! The top edge of 0-based row row in EMU.
            integer, intent(in) :: row
            integer :: k
            e = 0
            do k = 1, row
                e = e + nint(track(s%row_height, s%row_hidden, k, s%default_height) * 12700.0, int64)
            end do
        end function cell_y

    end subroutine read_drawing

    real function track(sizes, hidden, k, default)
        !! The width of column k (or the height of row k) in points.
        real, intent(in) :: sizes(:), default
        logical, intent(in) :: hidden(:)
        integer, intent(in) :: k
        track = default
        if (k > size(sizes)) return
        if (sizes(k) > 0) track = sizes(k)
        if (hidden(k)) track = 0
    end function track

    function target_of(rels, id) result(t)
        !! The target of the relationship `id`, "" if none.
        type(rel_t), intent(in) :: rels(:)
        character(*), intent(in) :: id
        character(len=:), allocatable :: t
        integer :: k
        t = ""
        do k = 1, size(rels)
            if (rels(k)%id == id) then
                t = rels(k)%target
                return
            end if
        end do
    end function target_of

    function attr0(x, node, name) result(v)
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: node
        character(*), intent(in) :: name
        character(len=:), allocatable :: v
        v = ""
        if (node <= 0) return
        v = xml_attr(x, node, name)
    end function attr0

    real function col_points(d, chars) result(pt)
        !! A column width in characters as points: Excel's pixels at 96 dpi
        !! (whole pixels of the maximum digit width, with padding) times 0.75.
        type(xlsx_t), intent(in) :: d
        real, intent(in) :: chars
        real :: px
        px = real(int(((256.0 * chars + int(128.0 / d%digit)) / 256.0) * d%digit))
        pt = px * 0.75
    end function col_points

    subroutine xlsx_set_cell(d, sheet, row, col, text, st)
        !! Cell (row, col) of sheet number `sheet` set to `text`: a number
        !! when it reads as one, a formula when it starts with "=", else a
        !! text; empty text empties the cell. The cell keeps its style; the
        !! workbook is read again, and Excel recalculates formulas on opening.
        type(xlsx_t), intent(inout) :: d
        integer, intent(in) :: sheet, row, col
        character(*), intent(in) :: text
        type(status_t), intent(out) :: st
        character(len=:), allocatable :: xmltext, ref, cell, style
        type(xml_doc_t) :: x
        type(xml_patch_t) :: p
        integer :: sd, r, c, rr, cr, cc
        real(8) :: v
        integer :: ios
        if (sheet < 1 .or. sheet > size(d%sheet_parts) .or. row < 1 .or. col < 1) then
            st = status_fail(STD_ERR_FORMAT, "no such cell")
            return
        end if
        call package_part(d%pkg, trim(d%sheet_parts(sheet)), xmltext, st)
        if (.not. st%ok()) return
        call xml_parse(xmltext, x, st)
        if (.not. st%ok()) return
        ref = col_name(col) // itoa(row)
        sd = first(x, x%root, "sheetData")
        if (sd <= 0) then
            st = status_fail(STD_ERR_FORMAT, "the sheet has no sheetData")
            return
        end if
        style = ""
        ! the row: this one, else the first after it
        r = first(x, sd, "row")
        do while (r > 0)
            rr = int(num(xml_attr(x, r, "r")))
            if (rr >= row) exit
            r = next_el(x, r)
        end do
        if (r > 0) then
            if (int(num(xml_attr(x, r, "r"))) /= row) r = -r
        end if
        if (r > 0) then
            ! the cell in its row: this one, else the first after it
            c = first(x, r, "c")
            do while (c > 0)
                call cell_ref(xml_attr(x, c, "r"), cr, cc)
                if (cc >= col) exit
                c = next_el(x, c)
            end do
            if (c > 0) then
                call cell_ref(xml_attr(x, c, "r"), cr, cc)
                if (cc == col) then
                    if (xml_has_attr(x, c, "s")) style = ' s="' // xml_attr(x, c, "s") // '"'
                    cell = cell_xml()
                    p = patch(x%nodes(c)%open_lo, x%nodes(c)%close_hi, cell)
                else
                    cell = cell_xml()
                    p = patch(x%nodes(c)%open_lo, x%nodes(c)%open_lo - 1, cell)
                end if
            else if (x%nodes(r)%close_lo == x%nodes(r)%open_lo) then
                ! an empty row written <row .../>: opened up around the cell
                cell = cell_xml()
                p = patch(x%nodes(r)%open_hi - 1, x%nodes(r)%open_hi, ">" // cell // "</row>")
                if (x%text(x%nodes(r)%open_hi - 1:x%nodes(r)%open_hi - 1) /= "/") &
                    p = patch(x%nodes(r)%open_hi, x%nodes(r)%open_hi, "/>")
            else
                cell = cell_xml()
                p = patch(x%nodes(r)%close_lo, x%nodes(r)%close_lo - 1, cell)
            end if
        else
            cell = cell_xml()
            if (len(cell) == 0) then
                call reread()
                return
            end if
            cell = '<row r="' // itoa(row) // '">' // cell // '</row>'
            if (r < 0) then
                p = patch(x%nodes(-r)%open_lo, x%nodes(-r)%open_lo - 1, cell)
            else if (x%nodes(sd)%close_lo == x%nodes(sd)%open_lo) then
                p = patch(x%nodes(sd)%open_lo, x%nodes(sd)%close_hi, "<sheetData>" // cell // "</sheetData>")
            else
                p = patch(x%nodes(sd)%close_lo, x%nodes(sd)%close_lo - 1, cell)
            end if
        end if
        call package_replace(d%pkg, trim(d%sheet_parts(sheet)), xml_serialize(x, [p]))
        if (len(text) > 0) then
            if (text(1:1) == "=") call full_calc()
        end if
        call reread()
    contains
        function cell_xml() result(c)
            character(len=:), allocatable :: c
            if (len(text) == 0) then
                c = ""
                return
            end if
            read (text, *, iostat=ios) v
            if (text(1:1) == "=") then
                c = '<c r="' // ref // '"' // style // '><f>' // escape(text(2:)) // '</f></c>'
            else if (ios == 0 .and. verify(trim(adjustl(text)), "0123456789.+-eE") == 0) then
                c = '<c r="' // ref // '"' // style // '><v>' // trim(adjustl(text)) // '</v></c>'
            else
                c = '<c r="' // ref // '"' // style // ' t="inlineStr"><is><t xml:space="preserve">' // &
                    escape(text) // '</t></is></c>'
            end if
        end function cell_xml

        subroutine full_calc()
            !! Excel and LibreOffice asked to calculate all formulas on opening.
            character(len=:), allocatable :: main, wbtext
            type(xml_doc_t) :: wb
            type(status_t) :: rst
            integer :: e
            call package_main(d%pkg, main, rst)
            if (.not. rst%ok()) return
            call package_part(d%pkg, main, wbtext, rst)
            if (.not. rst%ok()) return
            call xml_parse(wbtext, wb, rst)
            if (.not. rst%ok()) return
            e = first(wb, wb%root, "calcPr")
            if (e > 0) then
                if (xml_attr(wb, e, "fullCalcOnLoad") == "1") return
                call package_replace(d%pkg, main, xml_serialize(wb, [patch(wb%nodes(e)%open_lo + 7, &
                    wb%nodes(e)%open_lo + 6, ' fullCalcOnLoad="1"')]))
            else if (wb%nodes(wb%root)%close_lo > wb%nodes(wb%root)%open_lo) then
                call package_replace(d%pkg, main, xml_serialize(wb, [patch(wb%nodes(wb%root)%close_lo, &
                    wb%nodes(wb%root)%close_lo - 1, '<calcPr fullCalcOnLoad="1"/>')]))
            end if
        end subroutine full_calc

        subroutine reread()
            !! The workbook read again from its package as edited.
            type(package_t), allocatable :: pkg
            allocate (pkg, source=d%pkg)
            call clear(d)
            d%pkg = pkg
            call xlsx_load(d, st)
        end subroutine reread

        subroutine clear(e)
            type(xlsx_t), intent(out) :: e
        end subroutine clear
    end subroutine xlsx_set_cell

    subroutine xlsx_set_results(d, sheet, rows, cols, kinds, nums, texts, st)
        !! The calculated results of formula cells (rows(k), cols(k)) of
        !! sheet `sheet` stored as their cached values: kinds(k) a CELL_*
        !! kind, nums(k) a number or truth value (1 true), texts(k) a text
        !! or an error's code. Each cell keeps its formula and style; cells
        !! without a formula are left alone. The workbook is read again.
        type(xlsx_t), intent(inout) :: d
        integer, intent(in) :: sheet, rows(:), cols(:), kinds(:)
        real(8), intent(in) :: nums(:)
        character(*), intent(in) :: texts(:)
        type(status_t), intent(out) :: st
        character(len=:), allocatable :: xmltext, open_tag, f_xml, v_xml
        type(xml_doc_t) :: x
        type(xml_patch_t), allocatable :: ps(:)
        integer :: sd, r, c, k, rr, cc, f, n
        if (sheet < 1 .or. sheet > size(d%sheet_parts)) then
            st = status_fail(STD_ERR_FORMAT, "no such sheet")
            return
        end if
        call package_part(d%pkg, trim(d%sheet_parts(sheet)), xmltext, st)
        if (.not. st%ok()) return
        call xml_parse(xmltext, x, st)
        if (.not. st%ok()) return
        sd = first(x, x%root, "sheetData")
        if (sd <= 0) return
        allocate (ps(0))
        n = 0
        r = first(x, sd, "row")
        do while (r > 0)
            c = first(x, r, "c")
            do while (c > 0)
                f = first(x, c, "f")
                if (f > 0) then
                    call cell_ref(xml_attr(x, c, "r"), rr, cc)
                    do k = 1, size(rows)
                        if (rows(k) /= rr .or. cols(k) /= cc) cycle
                        open_tag = '<c r="' // xml_attr(x, c, "r") // '"'
                        if (xml_has_attr(x, c, "s")) open_tag = open_tag // ' s="' // xml_attr(x, c, "s") // '"'
                        select case (kinds(k))
                        case (CELL_STRING)
                            open_tag = open_tag // ' t="str"'
                            v_xml = '<v>' // escape(trim(texts(k))) // '</v>'
                        case (CELL_BOOL)
                            open_tag = open_tag // ' t="b"'
                            v_xml = '<v>' // merge("1", "0", nums(k) /= 0.0d0) // '</v>'
                        case (CELL_ERROR)
                            open_tag = open_tag // ' t="e"'
                            v_xml = '<v>' // escape(trim(texts(k))) // '</v>'
                        case default
                            v_xml = '<v>' // number_text(nums(k)) // '</v>'
                        end select
                        f_xml = x%text(x%nodes(f)%open_lo:x%nodes(f)%close_hi)
                        n = n + 1
                        ps = [ps, patch(x%nodes(c)%open_lo, x%nodes(c)%close_hi, open_tag // '>' // f_xml // v_xml // &
                            '</c>')]
                        exit
                    end do
                end if
                c = next_el(x, c)
            end do
            r = next_el(x, r)
        end do
        if (n == 0) return
        call package_replace(d%pkg, trim(d%sheet_parts(sheet)), xml_serialize(x, ps))
        call reread()
    contains
        subroutine reread()
            type(package_t), allocatable :: pkg
            allocate (pkg, source=d%pkg)
            call clear(d)
            d%pkg = pkg
            call xlsx_load(d, st)
        end subroutine reread

        subroutine clear(e)
            type(xlsx_t), intent(out) :: e
        end subroutine clear
    end subroutine xlsx_set_results

    subroutine xlsx_insert(d, sheet, rows, at, n, st)
        !! n rows (rows true) or columns inserted before row or column `at`
        !! of sheet number `sheet` (n < 0: -n of them deleted from `at` on):
        !! cells, merged ranges, the used range and column widths move, and
        !! the formulas of every sheet and the workbook's names follow
        !! (references into deleted cells become #REF!). The workbook is
        !! read again; Excel recalculates on opening.
        type(xlsx_t), intent(inout) :: d
        integer, intent(in) :: sheet, at, n
        logical, intent(in) :: rows
        type(status_t), intent(out) :: st
        character(len=:), allocatable :: target, text, main
        integer :: k
        if (sheet < 1 .or. sheet > size(d%sheet_parts) .or. at < 1 .or. n == 0) then
            st = status_fail(STD_ERR_FORMAT, "no such sheet, row or column")
            return
        end if
        target = d%sheets(sheet)%name
        do k = 1, size(d%sheet_parts)
            call package_part(d%pkg, trim(d%sheet_parts(k)), text, st)
            if (.not. st%ok()) return
            main = text
            text = moved_sheet(main, d%sheets(k)%name, k == sheet)
            if (.not. st%ok()) return
            call package_replace(d%pkg, trim(d%sheet_parts(k)), text)
        end do
        ! the workbook's defined names
        call package_main(d%pkg, main, st)
        if (st%ok()) then
            call package_part(d%pkg, main, text, st)
            if (st%ok()) call package_replace(d%pkg, main, moved_names(text))
        end if
        call reread()
    contains
        function moved_sheet(xmltext, name, own) result(out)
            !! A sheet's XML after the change: its own cells, merges, used
            !! range and columns moved when it is the changed sheet; its
            !! formulas in any case.
            character(*), intent(in) :: xmltext, name
            logical, intent(in) :: own
            character(len=:), allocatable :: out, moved_ref
            type(xml_doc_t) :: x
            type(xml_patch_t), allocatable :: ps(:)
            integer :: e, r, c, f, rr, cr, cc, m
            call xml_parse(xmltext, x, st)
            if (.not. st%ok()) then
                out = xmltext
                return
            end if
            allocate (ps(0))
            do e = 1, size(x%nodes)
                if (x%nodes(e)%kind /= XML_ELEMENT) cycle
                select case (xml_local(x, e))
                case ("row")
                    if (.not. own) cycle
                    rr = int(num(xml_attr(x, e, "r")))
                    if (rows .and. gone(rr)) then
                        ps = [ps, patch(x%nodes(e)%open_lo, x%nodes(e)%close_hi, "")]
                    else if (rows) then
                        if (rr /= moved(rr)) ps = [ps, patch(x%nodes(e)%open_lo, x%nodes(e)%open_hi, &
                            tag_with(x, e, "r", itoa(moved(rr))))]
                    end if
                case ("c")
                    r = x%nodes(e)%parent
                    if (own) then
                        call cell_ref(xml_attr(x, e, "r"), cr, cc)
                        if (rows .and. gone(cr)) cycle
                        if (.not. rows .and. gone(cc)) then
                            ps = [ps, patch(x%nodes(e)%open_lo, x%nodes(e)%close_hi, "")]
                            cycle
                        end if
                        if (rows .and. moved(cr) /= cr) then
                            ps = [ps, patch(x%nodes(e)%open_lo, x%nodes(e)%open_hi, &
                                tag_with(x, e, "r", col_name(cc) // itoa(moved(cr))))]
                        else if (.not. rows .and. moved(cc) /= cc) then
                            ps = [ps, patch(x%nodes(e)%open_lo, x%nodes(e)%open_hi, &
                                tag_with(x, e, "r", col_name(moved(cc)) // itoa(cr)))]
                        end if
                    end if
                    f = first(x, e, "f")
                    if (f > 0) then
                        if (own .and. rows) then
                            call cell_ref(xml_attr(x, e, "r"), cr, cc)
                            if (gone(cr)) cycle
                        end if
                        if (x%nodes(f)%close_lo > x%nodes(f)%open_hi) &
                            ps = [ps, patch(x%nodes(f)%open_hi + 1, x%nodes(f)%close_lo - 1, &
                            escape(shift_formula(xml_content(x, f), name, target, rows, at, n)))]
                    end if
                case ("mergeCell", "dimension", "autoFilter", "hyperlink")
                    if (.not. own) cycle
                    m = len(xml_attr(x, e, "ref"))
                    if (m == 0) cycle
                    moved_ref = shift_formula(xml_attr(x, e, "ref"), target, target, rows, at, n)
                    if (index(moved_ref, "#REF!") > 0) then
                        if (xml_local(x, e) == "mergeCell") ps = [ps, patch(x%nodes(e)%open_lo, &
                            x%nodes(e)%close_hi, "")]
                    else if (moved_ref /= xml_attr(x, e, "ref")) then
                        ps = [ps, patch(x%nodes(e)%open_lo, x%nodes(e)%open_hi, tag_with(x, e, "ref", moved_ref))]
                    end if
                case ("col")
                    if (.not. own .or. rows) cycle
                    call moved_cols(x, e, ps)
                end select
            end do
            out = xml_serialize(x, ps)
        end function moved_sheet

        subroutine moved_cols(x, e, ps)
            !! A <col min max> range of widths after columns moved.
            type(xml_doc_t), intent(in) :: x
            integer, intent(in) :: e
            type(xml_patch_t), allocatable, intent(inout) :: ps(:)
            integer :: lo, hi, a, b
            character(len=:), allocatable :: t
            lo = int(num(xml_attr(x, e, "min")))
            hi = int(num(xml_attr(x, e, "max")))
            if (n > 0) then
                a = lo
                b = hi
                if (lo >= at) a = lo + n
                if (hi >= at) b = hi + n
            else
                if (lo >= at .and. hi <= at - n - 1) then
                    ps = [ps, patch(x%nodes(e)%open_lo, x%nodes(e)%close_hi, "")]
                    return
                end if
                a = merge(lo + n, merge(at, lo, lo >= at), lo > at - n - 1)
                b = merge(hi + n, merge(at - 1, hi, hi >= at), hi > at - n - 1)
            end if
            if (a == lo .and. b == hi) return
            t = tag_with(x, e, "min", itoa(a))
            ps = [ps, patch(x%nodes(e)%open_lo, x%nodes(e)%open_hi, with_attr_text(t, "max", itoa(b)))]
        end subroutine moved_cols

        function moved_names(xmltext) result(out)
            !! workbook.xml with its defined names' references moved.
            character(*), intent(in) :: xmltext
            character(len=:), allocatable :: out
            type(xml_doc_t) :: x
            type(xml_patch_t), allocatable :: ps(:)
            type(status_t) :: rst
            integer :: e
            call xml_parse(xmltext, x, rst)
            if (.not. rst%ok()) then
                out = xmltext
                return
            end if
            allocate (ps(0))
            do e = 1, size(x%nodes)
                if (x%nodes(e)%kind /= XML_ELEMENT) cycle
                if (xml_local(x, e) /= "definedName") cycle
                if (x%nodes(e)%close_lo <= x%nodes(e)%open_hi) cycle
                ps = [ps, patch(x%nodes(e)%open_hi + 1, x%nodes(e)%close_lo - 1, &
                    escape(shift_formula(xml_content(x, e), "", target, rows, at, n)))]
            end do
            out = xml_serialize(x, ps)
        end function moved_names

        logical function gone(i)
            !! Whether row or column i is deleted.
            integer, intent(in) :: i
            gone = n < 0 .and. i >= at .and. i <= at - n - 1
        end function gone

        integer function moved(i)
            !! Row or column i after the change.
            integer, intent(in) :: i
            moved = i
            if (i >= at .and. (n > 0 .or. i > at - n - 1)) moved = i + n
        end function moved

        subroutine reread()
            type(package_t), allocatable :: pkg
            allocate (pkg, source=d%pkg)
            call clear(d)
            d%pkg = pkg
            call xlsx_load(d, st)
        end subroutine reread

        subroutine clear(e)
            type(xlsx_t), intent(out) :: e
        end subroutine clear
    end subroutine xlsx_insert

    subroutine xlsx_filter(d, sheet, r1, c1, r2, c2, hide, st)
        !! An auto filter over rows r1..r2, columns c1..c2 (r1 its header)
        !! of sheet number `sheet`, row r1 + k hidden where hide(k) holds;
        !! with no row hidden the filter is taken away. The workbook is read
        !! again.
        type(xlsx_t), intent(inout) :: d
        integer, intent(in) :: sheet, r1, c1, r2, c2
        logical, intent(in) :: hide(:)
        type(status_t), intent(out) :: st
        character(len=:), allocatable :: xmltext, ref, added
        type(xml_doc_t) :: x
        type(xml_patch_t), allocatable :: ps(:)
        integer :: sd, r, rr, next_row, af, k
        logical :: any_hidden
        if (sheet < 1 .or. sheet > size(d%sheet_parts) .or. r2 <= r1 .or. size(hide) < r2 - r1) then
            st = status_fail(STD_ERR_FORMAT, "no such sheet or range")
            return
        end if
        call package_part(d%pkg, trim(d%sheet_parts(sheet)), xmltext, st)
        if (.not. st%ok()) return
        call xml_parse(xmltext, x, st)
        if (.not. st%ok()) return
        sd = first(x, x%root, "sheetData")
        if (sd <= 0) return
        any_hidden = any(hide(:r2 - r1))
        allocate (ps(0))
        ! rows: hidden set or cleared; rows without an element made where hidden
        next_row = r1 + 1
        r = first(x, sd, "row")
        do while (r > 0)
            rr = int(num(xml_attr(x, r, "r")))
            if (rr > r1 .and. rr <= r2) then
                added = missing_rows(next_row, rr - 1)
                if (len(added) > 0) ps = [ps, patch(x%nodes(r)%open_lo, x%nodes(r)%open_lo - 1, added)]
                if (hide(rr - r1) .neqv. (xml_attr(x, r, "hidden") == "1" .or. xml_attr(x, r, "hidden") == "true")) &
                    ps = [ps, patch(x%nodes(r)%open_lo, x%nodes(r)%open_hi, &
                    tag_with(x, r, "hidden", merge("1", "0", hide(rr - r1))))]
                next_row = rr + 1
            else if (rr > r2 .and. next_row <= r2) then
                added = missing_rows(next_row, r2)
                if (len(added) > 0) ps = [ps, patch(x%nodes(r)%open_lo, x%nodes(r)%open_lo - 1, added)]
                next_row = r2 + 1
            end if
            r = next_el(x, r)
        end do
        if (next_row <= r2) then
            added = missing_rows(next_row, r2)
            if (len(added) > 0) ps = [ps, patch(x%nodes(sd)%close_lo, x%nodes(sd)%close_lo - 1, added)]
        end if
        ! the filter's range
        ref = col_name(c1) // itoa(r1) // ":" // col_name(c2) // itoa(r2)
        af = first(x, x%root, "autoFilter")
        if (af > 0) then
            if (any_hidden) then
                ps = [ps, patch(x%nodes(af)%open_lo, x%nodes(af)%close_hi, '<autoFilter ref="' // ref // '"/>')]
            else
                ps = [ps, patch(x%nodes(af)%open_lo, x%nodes(af)%close_hi, "")]
            end if
        else if (any_hidden) then
            k = first(x, x%root, "sheetProtection")
            if (k == 0) k = sd
            ps = [ps, patch(x%nodes(k)%close_hi + 1, x%nodes(k)%close_hi, '<autoFilter ref="' // ref // '"/>')]
        end if
        call sort_patches(ps)
        call package_replace(d%pkg, trim(d%sheet_parts(sheet)), xml_serialize(x, ps))
        call reread()
    contains
        function missing_rows(a, b) result(t)
            !! Elements for rows a..b that have none, where hidden.
            integer, intent(in) :: a, b
            character(len=:), allocatable :: t
            integer :: q
            t = ""
            do q = a, b
                if (hide(q - r1)) t = t // '<row r="' // itoa(q) // '" hidden="1"/>'
            end do
        end function missing_rows

        subroutine reread()
            type(package_t), allocatable :: pkg
            allocate (pkg, source=d%pkg)
            call clear(d)
            d%pkg = pkg
            call xlsx_load(d, st)
        end subroutine reread

        subroutine clear(e)
            type(xlsx_t), intent(out) :: e
        end subroutine clear
    end subroutine xlsx_filter

    subroutine xlsx_freeze(d, sheet, row, col, st)
        !! The rows above `row` and the columns left of `col` of sheet
        !! number `sheet` frozen in place when scrolling (row = col = 1:
        !! nothing frozen). The workbook is read again.
        type(xlsx_t), intent(inout) :: d
        integer, intent(in) :: sheet, row, col
        type(status_t), intent(out) :: st
        character(len=:), allocatable :: xmltext, pane
        type(xml_doc_t) :: x
        type(xml_patch_t), allocatable :: ps(:)
        integer :: sv, p, before, k
        if (sheet < 1 .or. sheet > size(d%sheet_parts) .or. row < 1 .or. col < 1) then
            st = status_fail(STD_ERR_FORMAT, "no such sheet or cell")
            return
        end if
        call package_part(d%pkg, trim(d%sheet_parts(sheet)), xmltext, st)
        if (.not. st%ok()) return
        call xml_parse(xmltext, x, st)
        if (.not. st%ok()) return
        pane = ""
        if (row > 1 .or. col > 1) then
            pane = '<pane'
            if (col > 1) pane = pane // ' xSplit="' // itoa(col - 1) // '"'
            if (row > 1) pane = pane // ' ySplit="' // itoa(row - 1) // '"'
            pane = pane // ' topLeftCell="' // col_name(col) // itoa(row) // '" activePane="' // &
                trim(merge("bottomRight", "bottomLeft ", row > 1 .and. col > 1)) // '" state="frozen"/>'
            if (row == 1) pane = replace_once(pane, "bottomLeft", "topRight")
        end if
        allocate (ps(0))
        sv = first(x, first(x, x%root, "sheetViews"), "sheetView")
        if (sv > 0) then
            p = first(x, sv, "pane")
            if (p > 0) then
                ps = [ps, patch(x%nodes(p)%open_lo, x%nodes(p)%close_hi, pane)]
            else if (len(pane) > 0) then
                if (x%nodes(sv)%close_lo > x%nodes(sv)%open_lo) then
                    ps = [ps, patch(x%nodes(sv)%open_hi + 1, x%nodes(sv)%open_hi, pane)]
                else
                    ! <sheetView .../> opened up around the pane
                    ps = [ps, patch(x%nodes(sv)%open_lo, x%nodes(sv)%close_hi, &
                        x%text(x%nodes(sv)%open_lo:x%nodes(sv)%open_hi - 2) // '>' // pane // '</sheetView>')]
                end if
            end if
        else if (len(pane) > 0) then
            ! a sheet view after sheetPr and dimension, before the rest
            before = 0
            k = x%nodes(x%root)%first
            do while (k > 0)
                if (x%nodes(k)%kind == XML_ELEMENT) then
                    if (xml_local(x, k) /= "sheetPr" .and. xml_local(x, k) /= "dimension") then
                        before = k
                        exit
                    end if
                end if
                k = x%nodes(k)%next
            end do
            if (before > 0) ps = [ps, patch(x%nodes(before)%open_lo, x%nodes(before)%open_lo - 1, &
                '<sheetViews><sheetView workbookViewId="0">' // pane // '</sheetView></sheetViews>')]
        end if
        if (size(ps) == 0) return
        call package_replace(d%pkg, trim(d%sheet_parts(sheet)), xml_serialize(x, ps))
        call reread()
    contains
        function replace_once(t, a, b) result(u)
            character(*), intent(in) :: t, a, b
            character(len=:), allocatable :: u
            integer :: i
            u = t
            i = index(u, a)
            if (i > 0) u = u(:i - 1) // b // u(i + len(a):)
        end function replace_once

        subroutine reread()
            type(package_t), allocatable :: pkg
            allocate (pkg, source=d%pkg)
            call clear(d)
            d%pkg = pkg
            call xlsx_load(d, st)
        end subroutine reread

        subroutine clear(e)
            type(xlsx_t), intent(out) :: e
        end subroutine clear
    end subroutine xlsx_freeze

    subroutine sort_patches(list)
        !! Patches in the order of their places.
        type(xml_patch_t), intent(inout) :: list(:)
        type(xml_patch_t) :: tmp
        integer :: i, j
        do i = 2, size(list)
            tmp = list(i)
            j = i - 1
            do while (j >= 1)
                if (list(j)%lo <= tmp%lo) exit
                list(j + 1) = list(j)
                j = j - 1
            end do
            list(j + 1) = tmp
        end do
    end subroutine sort_patches

    function tag_with(x, e, name, value) result(t)
        !! Element e's start tag with attribute `name` set to value.
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: e
        character(*), intent(in) :: name, value
        character(len=:), allocatable :: t
        t = with_attr_text(x%text(x%nodes(e)%open_lo:x%nodes(e)%open_hi), name, value)
    end function tag_with

    function with_attr_text(tag, name, value) result(t)
        !! A start tag's text with attribute `name` (name="...") set to value.
        character(*), intent(in) :: tag, name, value
        character(len=:), allocatable :: t
        integer :: a, q1, q2
        a = index(tag, " " // name // '="')
        if (a == 0) then
            ! before the closing > or />
            q2 = len(tag)
            if (tag(q2 - 1:q2) == "/>") q2 = q2 - 1
            t = tag(:q2 - 1) // " " // name // '="' // value // '"' // tag(q2:)
            return
        end if
        q1 = a + len(name) + 3
        q2 = q1 + index(tag(q1:), '"') - 1
        t = tag(:q1 - 1) // value // tag(q2:)
    end function with_attr_text

    function number_text(x) result(s)
        !! A number as xlsx stores it: shortest exact digits, no padding.
        real(8), intent(in) :: x
        character(len=:), allocatable :: s
        character(len=40) :: t
        if (x == aint(x) .and. abs(x) < 1.0d15) then
            write (t, '(i0)') nint(x, 8)
        else
            write (t, '(es24.16e3)') x
        end if
        s = trim(adjustl(t))
    end function number_text

    subroutine xlsx_save(d, path, st)
        !! The workbook as edited written to `path`.
        type(xlsx_t), intent(in) :: d
        character(*), intent(in) :: path
        type(status_t), intent(out) :: st
        call package_save(d%pkg, path, st)
    end subroutine xlsx_save

    type(xml_patch_t) function patch(lo, hi, text) result(p)
        integer, intent(in) :: lo, hi
        character(*), intent(in) :: text
        p%lo = lo
        p%hi = hi
        p%text = text
    end function patch

    function col_name(col) result(s)
        !! Column 28 as "AB".
        integer, intent(in) :: col
        character(len=:), allocatable :: s
        integer :: n
        s = ""
        n = col
        do while (n > 0)
            s = achar(iachar("A") + mod(n - 1, 26)) // s
            n = (n - 1) / 26
        end do
    end function col_name

    function escape(t) result(s)
        character(*), intent(in) :: t
        character(len=:), allocatable :: s
        integer :: k
        s = ""
        do k = 1, len(t)
            select case (t(k:k))
            case ("&"); s = s // "&amp;"
            case ("<"); s = s // "&lt;"
            case (">"); s = s // "&gt;"
            case default; s = s // t(k:k)
            end select
        end do
    end function escape

    subroutine cell_ref(ref, row, col)
        !! "B12" as row 12, column 2; 0, 0 for none.
        character(*), intent(in) :: ref
        integer, intent(out) :: row, col
        integer :: k, ch
        row = 0
        col = 0
        do k = 1, len(ref)
            ch = iachar(ref(k:k))
            if (ch >= 65 .and. ch <= 90) then
                col = col * 26 + ch - 64
            else if (ch >= 97 .and. ch <= 122) then
                col = col * 26 + ch - 96
            else if (ch >= 48 .and. ch <= 57) then
                row = row * 10 + ch - 48
            end if
        end do
    end subroutine cell_ref

    subroutine print_area(ref, area)
        !! "Sheet1!$A$1:$D$20" or "A1:D20" as first row, column, last row, column.
        character(*), intent(in) :: ref
        integer, intent(out) :: area(4)
        integer :: bang, colon
        character(len=:), allocatable :: r
        area = 0
        r = ref
        bang = index(r, "!", back=.true.)
        if (bang > 0) r = r(bang + 1:)
        if (index(r, ",") > 0) r = r(1:index(r, ",") - 1)
        colon = index(r, ":")
        if (colon == 0) then
            call cell_ref(r, area(1), area(2))
            area(3:4) = area(1:2)
        else
            call cell_ref(r(1:colon - 1), area(1), area(2))
            call cell_ref(r(colon + 1:), area(3), area(4))
        end if
    end subroutine print_area

    ! --- number formats ------------------------------------------------------

    function excel_format(v, code0, date1904) result(s)
        !! A number as format `code0` shows it: General, fixed decimals,
        !! thousands separators, percentages, scientific, dates and times, and
        !! literal text in quotes; the first section for positive numbers and
        !! the second (else the first with a minus) for negative ones.
        real(dp), intent(in) :: v
        character(*), intent(in) :: code0
        logical, intent(in) :: date1904
        character(len=:), allocatable :: s, code
        integer :: semi
        code = code0
        semi = section_end(code)
        if (v < 0 .and. semi > 0) then
            code = code(semi + 1:)
            semi = section_end(code)
            if (semi > 0) code = code(1:semi - 1)
            s = section(abs(v), code, date1904)
            return
        end if
        if (semi > 0) code = code(1:semi - 1)
        if (v < 0) then
            s = "-" // section(abs(v), code, date1904)
        else
            s = section(v, code, date1904)
        end if
    end function excel_format

    integer function section_end(code) result(k)
        !! The first ";" outside quotes, 0 if none.
        character(*), intent(in) :: code
        logical :: quoted
        quoted = .false.
        do k = 1, len(code)
            if (code(k:k) == '"') quoted = .not. quoted
            if (code(k:k) == ";" .and. .not. quoted) return
        end do
        k = 0
    end function section_end

    function section(v, code0, date1904) result(s)
        real(dp), intent(in) :: v
        character(*), intent(in) :: code0
        logical, intent(in) :: date1904
        character(len=:), allocatable :: s, code, pre, post
        integer :: k, decimals, j
        logical :: thousands, pct, quoted
        real(dp) :: x
        code = strip(code0)
        if (code == "General" .or. code == "" .or. code == "@") then
            s = localized(general(v))
            return
        end if
        if (is_date(code)) then
            s = date_text(v, code, date1904)
            return
        end if
        ! literal text before and after the number part
        pre = ""
        post = ""
        k = 1
        quoted = .false.
        do while (k <= len(code))
            if (index("0#?.,", code(k:k)) > 0 .and. .not. quoted) exit
            if (code(k:k) == '"') then
                quoted = .not. quoted
            else if (code(k:k) == "\" .and. k < len(code)) then
                pre = pre // code(k + 1:k + 1)
                k = k + 1
            else if (code(k:k) /= "_" .and. code(k:k) /= "*") then
                pre = pre // code(k:k)
            else
                k = k + 1
            end if
            k = k + 1
        end do
        j = k
        do while (j <= len(code))
            if (index("0#?.,%E+-", code(j:j)) == 0) exit
            j = j + 1
        end do
        post = literal(code(j:))
        thousands = index(code(k:j - 1), ",") > 0
        pct = index(code, "%") > 0
        decimals = 0
        if (index(code(k:j - 1), ".") > 0) decimals = count_zeros(code(k + index(code(k:j - 1), "."):j - 1))
        x = v
        if (pct) x = x * 100
        if (index(code(k:j - 1), "E") > 0) then
            s = pre // localized(scientific(x, decimals)) // post
            return
        end if
        s = pre // localized(fixed(x, decimals, thousands)) // post
        if (pct .and. index(post, "%") == 0) s = s // "%"
    end function section

    subroutine excel_locale(decimal, group)
        !! The decimal and thousands separators numbers are shown with, as
        !! Excel takes them from the system's locale ("." and "," by default).
        character(*), intent(in) :: decimal, group
        dec_sep = decimal
        group_sep = group
        dec_n = min(4, len(decimal))
        group_n = min(4, len(group))
    end subroutine excel_locale

    function localized(n) result(t)
        !! A number written with "." and "," in the locale's separators.
        character(*), intent(in) :: n
        character(len=:), allocatable :: t
        integer :: k
        t = ""
        do k = 1, len(n)
            select case (n(k:k))
            case (".")
                t = t // dec_sep(1:dec_n)
            case (",")
                t = t // group_sep(1:group_n)
            case default
                t = t // n(k:k)
            end select
        end do
    end function localized

    function strip(code) result(c)
        !! A section without colours and conditions ([Red], [<100]).
        character(*), intent(in) :: code
        character(len=:), allocatable :: c
        integer :: k, e
        c = ""
        k = 1
        do while (k <= len(code))
            if (code(k:k) == "[" .and. index(code(k:), "]") > 0) then
                e = k + index(code(k:), "]") - 1
                ! elapsed hours [h] stay
                if (code(k + 1:e - 1) == "h" .or. code(k + 1:e - 1) == "hh" .or. code(k + 1:e - 1) == "mm" &
                    .or. code(k + 1:e - 1) == "ss") then
                    c = c // code(k + 1:e - 1)
                end if
                k = e + 1
                cycle
            end if
            c = c // code(k:k)
            k = k + 1
        end do
    end function strip

    function literal(code) result(s)
        character(*), intent(in) :: code
        character(len=:), allocatable :: s
        integer :: k
        logical :: quoted
        s = ""
        quoted = .false.
        k = 1
        do while (k <= len(code))
            if (code(k:k) == '"') then
                quoted = .not. quoted
            else if (quoted) then
                s = s // code(k:k)
            else if (code(k:k) == "\" .and. k < len(code)) then
                s = s // code(k + 1:k + 1)
                k = k + 1
            else if (code(k:k) == "_" .or. code(k:k) == "*") then
                k = k + 1
                if (code(max(1, k - 1):max(1, k - 1)) == "_") s = s // " "
            else
                s = s // code(k:k)
            end if
            k = k + 1
        end do
    end function literal

    integer function count_zeros(s) result(n)
        character(*), intent(in) :: s
        integer :: k
        n = 0
        do k = 1, len(s)
            if (s(k:k) == "0" .or. s(k:k) == "#" .or. s(k:k) == "?") then
                n = n + 1
            else
                exit
            end if
        end do
    end function count_zeros

    function fixed(x, decimals, thousands) result(s)
        real(dp), intent(in) :: x
        integer, intent(in) :: decimals
        logical, intent(in) :: thousands
        character(len=:), allocatable :: s, ip
        character(len=64) :: b
        character(len=16) :: f
        integer :: dot, k, n
        write (f, '(a, i0, a)') "(f0.", decimals, ")"
        write (b, f) x
        s = trim(adjustl(b))
        if (decimals == 0 .and. s(len(s):len(s)) == ".") s = s(1:len(s) - 1)
        if (len(s) > 0) then
            if (s(1:1) == ".") s = "0" // s
        end if
        if (.not. thousands) return
        dot = index(s, ".")
        if (dot == 0) dot = len(s) + 1
        ip = s(1:dot - 1)
        n = 0
        b = ""
        do k = len(ip), 1, -1
            if (n > 0 .and. mod(n, 3) == 0) b = "," // trim(b)
            b = ip(k:k) // trim(b)
            n = n + 1
        end do
        s = trim(b) // s(dot:)
    end function fixed

    function scientific(x, decimals) result(s)
        real(dp), intent(in) :: x
        integer, intent(in) :: decimals
        character(len=:), allocatable :: s
        character(len=64) :: b
        character(len=16) :: f
        integer :: ex
        real(dp) :: m
        if (x == 0) then
            ex = 0
        else
            ex = floor(log10(abs(x)))
        end if
        m = x / 10.0_dp**ex
        write (f, '(a, i0, a)') "(f0.", decimals, ")"
        write (b, f) m
        s = trim(adjustl(b))
        if (s(1:1) == ".") s = "0" // s
        if (decimals == 0 .and. s(len(s):len(s)) == ".") s = s(1:len(s) - 1)
        write (b, '(sp, i3.2)') ex
        s = s // "E" // trim(adjustl(b))
    end function scientific

    function general(v) result(s)
        !! Excel's General format in a column of standard width: up to 11
        !! characters, integers as they are, other numbers rounded to fit,
        !! very large or small ones in scientific notation.
        real(dp), intent(in) :: v
        character(len=:), allocatable :: s
        character(len=64) :: b
        integer :: digits, intpart
        real(dp) :: a
        a = abs(v)
        if (v == aint(v) .and. a < 1e11_dp) then
            write (b, '(i0)') nint(v, int64)
            s = trim(b)
            return
        end if
        if (a >= 1e11_dp .or. (a < 1e-9_dp .and. a > 0)) then
            s = scientific(v, 5)
            do while (index(s, "0E") > 0 .and. index(s, ".") > 0 .and. index(s, ".0E") == 0)
                s = s(1:index(s, "0E") - 1) // s(index(s, "0E") + 1:)
            end do
            s = replace(s, ".E", "E")
            return
        end if
        intpart = 1
        if (a >= 1) intpart = floor(log10(a)) + 1
        digits = max(0, 10 - intpart - merge(1, 0, v < 0))
        write (b, '(f0.' // itoa(digits) // ')') v
        s = trim(adjustl(b))
        if (index(s, ".") > 0) then
            do while (s(len(s):len(s)) == "0")
                s = s(1:len(s) - 1)
            end do
            if (s(len(s):len(s)) == ".") s = s(1:len(s) - 1)
        end if
        if (s(1:1) == ".") s = "0" // s
        if (len(s) > 1) then
            if (s(1:2) == "-.") s = "-0" // s(2:)
        end if
    end function general

    function replace(s, a, b) result(t)
        character(*), intent(in) :: s, a, b
        character(len=:), allocatable :: t
        integer :: k
        t = s
        k = index(t, a)
        if (k > 0) t = t(1:k - 1) // b // t(k + len(a):)
    end function replace

    pure function itoa(v) result(s)
        integer, intent(in) :: v
        character(len=:), allocatable :: s
        character(len=16) :: b
        write (b, '(i0)') v
        s = trim(b)
    end function itoa

    logical function is_date(code)
        character(*), intent(in) :: code
        integer :: k
        logical :: quoted
        is_date = .false.
        quoted = .false.
        do k = 1, len(code)
            if (code(k:k) == '"') quoted = .not. quoted
            if (quoted) cycle
            if (index("dmyhs", code(k:k)) > 0 .or. index("DMYHS", code(k:k)) > 0) then
                is_date = .true.
                return
            end if
        end do
    end function is_date

    function date_text(v, code, date1904) result(s)
        !! A serial date and time as format code shows it (d, dd, ddd, dddd, m,
        !! mm, mmm, mmmm, yy, yyyy, h, hh, mm (minutes after h), ss, AM/PM).
        real(dp), intent(in) :: v
        character(*), intent(in) :: code
        logical, intent(in) :: date1904
        character(len=:), allocatable :: s
        character(*), parameter :: MON(12) = [character(9) :: "January", "February", "March", "April", "May", &
            "June", "July", "August", "September", "October", "November", "December"]
        character(*), parameter :: DAY(7) = [character(9) :: "Sunday", "Monday", "Tuesday", "Wednesday", &
            "Thursday", "Friday", "Saturday"]
        integer :: y, mo, dd, hh, mi, ss, k, n, serial, wd
        real(dp) :: frac
        logical :: after_h, ampm, quoted
        character :: ch
        serial = int(v)
        frac = v - serial
        if (date1904) serial = serial + 1462
        call civil(serial, y, mo, dd)
        wd = mod(serial + 6, 7) + 1
        ss = nint(frac * 86400.0_dp)
        hh = ss / 3600
        mi = mod(ss / 60, 60)
        ss = mod(ss, 60)
        ampm = index(code, "AM/PM") > 0 .or. index(code, "am/pm") > 0
        s = ""
        after_h = .false.
        quoted = .false.
        k = 1
        do while (k <= len(code))
            ch = code(k:k)
            if (ch == '"') then
                quoted = .not. quoted
                k = k + 1
                cycle
            end if
            if (quoted) then
                s = s // ch
                k = k + 1
                cycle
            end if
            n = 1
            do while (k + n <= len(code))
                if (lower(code(k + n:k + n)) /= lower(ch)) exit
                n = n + 1
            end do
            select case (lower(ch))
            case ("y")
                if (n >= 3) then
                    s = s // itoa(y)
                else
                    s = s // pad(mod(y, 100))
                end if
            case ("m")
                if (after_h .or. next_is_s(k + n)) then
                    s = s // digits(mi, n >= 2)
                    after_h = .false.
                else if (n == 1) then
                    s = s // itoa(mo)
                else if (n == 2) then
                    s = s // pad(mo)
                else if (n == 3) then
                    s = s // MON(mo)(1:3)
                else
                    s = s // trim(MON(mo))
                end if
            case ("d")
                if (n == 1) then
                    s = s // itoa(dd)
                else if (n == 2) then
                    s = s // pad(dd)
                else if (n == 3) then
                    s = s // DAY(wd)(1:3)
                else
                    s = s // trim(DAY(wd))
                end if
            case ("h")
                if (ampm) then
                    s = s // digits(mod(hh + 11, 12) + 1, n >= 2)
                else
                    s = s // digits(hh, n >= 2)
                end if
                after_h = .true.
            case ("s")
                s = s // digits(ss, n >= 2)
            case ("a")
                if (k + 4 <= len(code)) then
                    if (lower(code(k:k + 4)) == "am/pm") then
                        s = s // merge("PM", "AM", hh >= 12)
                        k = k + 5
                        cycle
                    end if
                end if
                s = s // ch
            case ("\")
                if (k < len(code)) s = s // code(k + 1:k + 1)
                k = k + 2
                cycle
            case ("_", "*")
                k = k + 2
                cycle
            case default
                s = s // repeat(ch, n)
            end select
            k = k + n
        end do
    contains
        logical function next_is_s(j)
            integer, intent(in) :: j
            integer :: q
            next_is_s = .false.
            do q = j, len(code)
                if (lower(code(q:q)) == "s") then
                    next_is_s = .true.
                    return
                end if
                if (index("dmyh", lower(code(q:q))) > 0) return
            end do
        end function next_is_s
    end function date_text

    pure function digits(v, two) result(s)
        !! v with two digits (leading zero) or as few as it needs.
        integer, intent(in) :: v
        logical, intent(in) :: two
        character(len=:), allocatable :: s
        if (two) then
            s = pad(v)
        else
            s = itoa(v)
        end if
    end function digits

    pure function lower(c) result(l)
        character, intent(in) :: c
        character :: l
        l = c
        if (iachar(c) >= 65 .and. iachar(c) <= 90) l = achar(iachar(c) + 32)
    end function lower

    pure function pad(v) result(s)
        integer, intent(in) :: v
        character(len=2) :: s
        write (s, '(i2.2)') v
    end function pad

    subroutine civil(serial, y, m, d)
        !! Excel's serial day (1 = 1900-01-01, with its 29 February 1900) as
        !! year, month and day.
        integer, intent(in) :: serial
        integer, intent(out) :: y, m, d
        integer :: z, era, doe, yoe, doy, mp, n
        n = serial
        if (n >= 60) n = n - 1
        ! days since 1970-01-01 of 1899-12-31 + n
        z = n - 25568 + 719468
        era = (z - merge(146096, 0, z < 0)) / 146097
        doe = z - era * 146097
        yoe = (doe - doe / 1460 + doe / 36524 - doe / 146096) / 365
        y = yoe + era * 400
        doy = doe - (365 * yoe + yoe / 4 - yoe / 100)
        mp = (5 * doy + 2) / 153
        d = doy - (153 * mp + 2) / 5 + 1
        m = mp + merge(3, -9, mp < 10)
        if (m <= 2) y = y + 1
        if (serial == 60) then
            y = 1900
            m = 2
            d = 29
        end if
    end subroutine civil

end module ooxml_xlsx
