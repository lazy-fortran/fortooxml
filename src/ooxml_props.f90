module ooxml_props
    !! Run and paragraph properties of WordprocessingML with "unset" for every
    !! field, so that document defaults, styles, numbering and direct
    !! formatting combine in Word's order by `merge_*(base, over)`. Lengths
    !! are twentieths of a point (twips), font sizes half points.
    use ooxml_xml, only: xml_doc_t, xml_child, xml_attr, xml_has_attr, xml_next, xml_local, &
        XML_ELEMENT
    implicit none
    private

    integer, parameter, public :: UNSET = -999999
    integer, parameter, public :: ALIGN_LEFT = 0, ALIGN_CENTER = 1, ALIGN_RIGHT = 2, ALIGN_BOTH = 3
    integer, parameter, public :: LINE_AUTO = 0, LINE_EXACT = 1, LINE_AT_LEAST = 2
    integer, parameter, public :: VALIGN_BASE = 0, VALIGN_SUPER = 1, VALIGN_SUB = 2
    integer, parameter, public :: BORDER_NONE = 0, BORDER_SINGLE = 1, BORDER_DOUBLE = 2, &
        BORDER_DOTTED = 3, BORDER_DASHED = 4
    integer, parameter, public :: EDGE_TOP = 1, EDGE_LEFT = 2, EDGE_BOTTOM = 3, EDGE_RIGHT = 4, &
        EDGE_INSIDE_H = 5, EDGE_INSIDE_V = 6
    integer, parameter, public :: CELL_TOP = 0, CELL_CENTER = 1, CELL_BOTTOM = 2
    integer, parameter, public :: TAB_LEFT = 1, TAB_CENTER = 2, TAB_RIGHT = 3, TAB_DECIMAL = 4, &
        TAB_BAR = 5, TAB_CLEAR = 6, MAX_TABS = 32

    type, public :: border_t
        integer :: style = UNSET        ! BORDER_*
        integer :: size = 4             ! eighths of a point
        integer :: color = -1           ! 0xRRGGBB, -1 automatic
        integer :: space = 0            ! points between border and text
    end type border_t

    type, public :: tcprops_t
        !! Cell properties, also the table-wide ones of `w:tblPr` (borders of
        !! the table's outer edges and inside lines, default cell margins).
        type(border_t) :: edge(6)
        integer :: fill = UNSET             ! 0xRRGGBB, -1 none
        integer :: valign = UNSET           ! CELL_*
        integer :: margin(4) = UNSET        ! twips, in EDGE_TOP..EDGE_RIGHT order
    end type tcprops_t

    type, public :: rprops_t
        integer :: bold = UNSET, italic = UNSET, underline = UNSET, strike = UNSET
        integer :: caps = UNSET, small_caps = UNSET, vanish = UNSET
        integer :: size = UNSET          ! half points
        integer :: color = UNSET         ! 0xRRGGBB, -1 automatic
        integer :: highlight = UNSET     ! 0xRRGGBB, -1 none
        integer :: shade = UNSET         ! w:shd fill, 0xRRGGBB, -1 none
        integer :: spacing = UNSET       ! extra space after each character, twips
        integer :: position = UNSET      ! raised (lowered when negative), half points
        integer :: kern = UNSET          ! kerning from this size on, half points (0 none)
        integer :: scale = UNSET         ! width of the characters, percent (w:w)
        ! right-to-left text (w:rtl) and the complex-script font, size, bold
        ! and italic that it and Arabic or Hebrew characters take
        integer :: rtl = UNSET, size_cs = UNSET, bold_cs = UNSET, italic_cs = UNSET
        integer :: valign = UNSET
        ! East Asian language Chinese, Japanese or Korean (w:lang w:eastAsia),
        ! and an East Asian font set (w:rFonts w:eastAsia or w:eastAsiaTheme):
        ! together they make Word break lines by East Asian rules
        integer :: cjk_lang = UNSET, cjk_font = UNSET
        character(len=16) :: lang = ""      ! w:lang w:val, as "de-AT", "" unset
        character(len=64) :: font = ""      ! family, "" unset
        character(len=16) :: font_theme = ""
        ! the font of East Asian characters (w:eastAsia, w:eastAsiaTheme)
        character(len=64) :: font_ea = ""
        character(len=16) :: font_ea_theme = ""
        character(len=64) :: font_cs = ""
        character(len=16) :: font_cs_theme = ""
        character(len=64) :: style = ""
    end type rprops_t

    type, public :: pprops_t
        integer :: align = UNSET
        integer :: ind_left = UNSET, ind_right = UNSET, ind_first = UNSET  ! negative: hanging
        integer :: space_before = UNSET, space_after = UNSET
        integer :: line = UNSET, line_rule = UNSET   ! auto: 240ths of a line
        integer :: keep_next = UNSET, keep_lines = UNSET, page_break_before = UNSET
        integer :: no_hyphens = UNSET    ! w:suppressAutoHyphens
        integer :: snap_to_grid = UNSET  ! w:snapToGrid, 0: off the document grid
        integer :: bidi = UNSET          ! w:bidi: a right-to-left paragraph
        ! 1: the space before or after is HTML's automatic one (w:beforeAutospacing)
        integer :: auto_before = UNSET, auto_after = UNSET
        integer :: widow_control = UNSET    ! Word keeps two lines together when unset
        ! w:pBdr: top, left, bottom, right and between (EDGE_INSIDE_H)
        type(border_t) :: border(5)
        ! w:tabs: stops in twips from the text's left edge, sorted, with their
        ! TAB_* kind; a clear stop removes one of the style beneath
        integer :: n_tabs = 0
        integer :: tab_pos(MAX_TABS) = 0, tab_kind(MAX_TABS) = 0
        ! the character that fills the space before each stop: 0 none, or
        ! the code point of dots, hyphens, underscores or middle dots
        integer :: tab_leader(MAX_TABS) = 0
        integer :: contextual = UNSET
        integer :: outline = UNSET
        integer :: num_id = UNSET, ilvl = UNSET
        character(len=64) :: style = ""
    end type pprops_t

    public :: merge_r, merge_p, merge_tc, read_rprops, read_pprops, read_tcprops, on_off, twips, &
        hex_color, border_weight, read_border_of

contains

    elemental integer function pick(base, over)
        integer, intent(in) :: base, over
        pick = merge(base, over, over == UNSET)
    end function pick

    elemental type(rprops_t) function merge_r(base, over) result(r)
        type(rprops_t), intent(in) :: base, over
        r%bold = pick(base%bold, over%bold)
        r%italic = pick(base%italic, over%italic)
        r%underline = pick(base%underline, over%underline)
        r%strike = pick(base%strike, over%strike)
        r%caps = pick(base%caps, over%caps)
        r%small_caps = pick(base%small_caps, over%small_caps)
        r%vanish = pick(base%vanish, over%vanish)
        r%size = pick(base%size, over%size)
        r%color = pick(base%color, over%color)
        r%highlight = pick(base%highlight, over%highlight)
        r%shade = pick(base%shade, over%shade)
        r%spacing = pick(base%spacing, over%spacing)
        r%position = pick(base%position, over%position)
        r%kern = pick(base%kern, over%kern)
        r%scale = pick(base%scale, over%scale)
        r%rtl = pick(base%rtl, over%rtl)
        r%size_cs = pick(base%size_cs, over%size_cs)
        r%bold_cs = pick(base%bold_cs, over%bold_cs)
        r%italic_cs = pick(base%italic_cs, over%italic_cs)
        if (len_trim(over%font_cs) > 0) then
            r%font_cs = over%font_cs
            r%font_cs_theme = ""
        else if (len_trim(over%font_cs_theme) > 0) then
            r%font_cs = ""
            r%font_cs_theme = over%font_cs_theme
        end if
        r%valign = pick(base%valign, over%valign)
        r%cjk_lang = pick(base%cjk_lang, over%cjk_lang)
        r%cjk_font = pick(base%cjk_font, over%cjk_font)
        if (len_trim(over%font_ea) > 0) then
            r%font_ea = over%font_ea
            r%font_ea_theme = ""
        else if (len_trim(over%font_ea_theme) > 0) then
            r%font_ea = ""
            r%font_ea_theme = over%font_ea_theme
        end if
        if (len_trim(over%font) > 0) then
            r%font = over%font
            r%font_theme = ""
        else if (len_trim(over%font_theme) > 0) then
            r%font = ""
            r%font_theme = over%font_theme
        else
            r%font = base%font
            r%font_theme = base%font_theme
        end if
        r%style = merge(base%style, over%style, len_trim(over%style) == 0)
        r%lang = merge(base%lang, over%lang, len_trim(over%lang) == 0)
    end function merge_r

    elemental type(pprops_t) function merge_p(base, over) result(p)
        type(pprops_t), intent(in) :: base, over
        p%align = pick(base%align, over%align)
        p%ind_left = pick(base%ind_left, over%ind_left)
        p%ind_right = pick(base%ind_right, over%ind_right)
        p%ind_first = pick(base%ind_first, over%ind_first)
        p%space_before = pick(base%space_before, over%space_before)
        p%space_after = pick(base%space_after, over%space_after)
        p%line = pick(base%line, over%line)
        p%line_rule = pick(base%line_rule, over%line_rule)
        p%keep_next = pick(base%keep_next, over%keep_next)
        p%keep_lines = pick(base%keep_lines, over%keep_lines)
        p%no_hyphens = pick(base%no_hyphens, over%no_hyphens)
        p%snap_to_grid = pick(base%snap_to_grid, over%snap_to_grid)
        p%bidi = pick(base%bidi, over%bidi)
        p%auto_before = pick(base%auto_before, over%auto_before)
        p%auto_after = pick(base%auto_after, over%auto_after)
        p%widow_control = pick(base%widow_control, over%widow_control)
        p%border = merge_border(base%border, over%border)
        call merge_tabs(base, over, p)
        p%page_break_before = pick(base%page_break_before, over%page_break_before)
        p%contextual = pick(base%contextual, over%contextual)
        p%outline = pick(base%outline, over%outline)
        p%num_id = pick(base%num_id, over%num_id)
        p%ilvl = pick(base%ilvl, over%ilvl)
        p%style = merge(base%style, over%style, len_trim(over%style) == 0)
    end function merge_p

    pure subroutine merge_tabs(base, over, p)
        !! The stops of `base` with those of `over` added, replacing a stop at
        !! the same place; clear stops of `over` remove them.
        type(pprops_t), intent(in) :: base, over
        type(pprops_t), intent(inout) :: p
        integer :: k, j, n, pos(MAX_TABS), kind(MAX_TABS), lead(MAX_TABS)
        n = base%n_tabs
        pos(1:n) = base%tab_pos(1:n)
        kind(1:n) = base%tab_kind(1:n)
        lead(1:n) = base%tab_leader(1:n)
        do k = 1, over%n_tabs
            j = findloc(pos(1:n), over%tab_pos(k), 1)
            if (j > 0) then
                pos(j:n - 1) = pos(j + 1:n)
                kind(j:n - 1) = kind(j + 1:n)
                lead(j:n - 1) = lead(j + 1:n)
                n = n - 1
            end if
            if (over%tab_kind(k) == TAB_CLEAR .or. n == MAX_TABS) cycle
            j = n + 1
            do while (j > 1)
                if (pos(j - 1) <= over%tab_pos(k)) exit
                pos(j) = pos(j - 1)
                kind(j) = kind(j - 1)
                lead(j) = lead(j - 1)
                j = j - 1
            end do
            pos(j) = over%tab_pos(k)
            kind(j) = over%tab_kind(k)
            lead(j) = over%tab_leader(k)
            n = n + 1
        end do
        p%n_tabs = n
        p%tab_pos = 0
        p%tab_kind = 0
        p%tab_pos(1:n) = pos(1:n)
        p%tab_kind(1:n) = kind(1:n)
        p%tab_leader = 0
        p%tab_leader(1:n) = lead(1:n)
    end subroutine merge_tabs

    elemental type(border_t) function merge_border(base, over) result(b)
        type(border_t), intent(in) :: base, over
        b = merge(base, over, over%style == UNSET)
    end function merge_border

    type(tcprops_t) function merge_tc(base, over) result(t)
        type(tcprops_t), intent(in) :: base, over
        t%edge = merge_border(base%edge, over%edge)
        t%fill = pick(base%fill, over%fill)
        t%valign = pick(base%valign, over%valign)
        t%margin = pick(base%margin, over%margin)
    end function merge_tc

    integer function border_weight(b) result(v)
        !! Word's order of conflicting borders: wider first, then double before single.
        type(border_t), intent(in) :: b
        v = 0
        if (b%style == UNSET .or. b%style == BORDER_NONE) return
        v = 8 * b%size
        if (b%style == BORDER_DOUBLE) v = v * 3 + 1
    end function border_weight

    type(tcprops_t) function read_tcprops(doc, node, w, borders, margins) result(t)
        !! Borders, shading, vertical alignment and margins of a `w:tcPr`
        !! (borders "tcBorders", margins "tcMar") or `w:tblPr` ("tblBorders",
        !! "tblCellMar") element.
        type(xml_doc_t), intent(in) :: doc
        integer, intent(in) :: node, w
        character(*), intent(in) :: borders, margins
        character(*), parameter :: SIDES(6) = [character(8) :: "top", "left", "bottom", "right", &
            "insideH", "insideV"]
        character(*), parameter :: LOGICAL_SIDES(6) = [character(8) :: "", "start", "", "end", "", ""]
        integer :: c, b, k
        character(len=:), allocatable :: v
        if (node == 0) return
        b = xml_child(doc, node, w, borders)
        if (b > 0) then
            do k = 1, 6
                c = xml_child(doc, b, w, trim(SIDES(k)))
                if (c == 0 .and. len_trim(LOGICAL_SIDES(k)) > 0) &
                    c = xml_child(doc, b, w, trim(LOGICAL_SIDES(k)))
                if (c > 0) t%edge(k) = read_border(doc, c)
            end do
        end if
        c = xml_child(doc, node, w, "shd")
        if (c > 0) then
            t%fill = hex_color(xml_attr(doc, c, "fill"))
            if (xml_attr(doc, c, "val") == "solid") t%fill = max(0, hex_color(xml_attr(doc, c, "color")))
        end if
        c = xml_child(doc, node, w, "vAlign")
        if (c > 0) then
            v = xml_attr(doc, c, "val")
            t%valign = merge(CELL_CENTER, merge(CELL_BOTTOM, CELL_TOP, v == "bottom"), v == "center")
        end if
        b = xml_child(doc, node, w, margins)
        if (b > 0) then
            do k = 1, 4
                c = xml_child(doc, b, w, trim(SIDES(k)))
                if (c == 0 .and. len_trim(LOGICAL_SIDES(k)) > 0) &
                    c = xml_child(doc, b, w, trim(LOGICAL_SIDES(k)))
                if (c > 0) then
                    if (xml_attr(doc, c, "type", "dxa") == "dxa") t%margin(k) = max(0, twips(doc, c, "w"))
                end if
            end do
        end if
    end function read_tcprops

    subroutine read_tabs(doc, tabs, w, p)
        !! `w:tab` stops in document order (merged and sorted by merge_tabs).
        type(xml_doc_t), intent(in) :: doc
        integer, intent(in) :: tabs, w
        type(pprops_t), intent(inout) :: p
        integer :: c, v
        c = doc%nodes(tabs)%first
        do while (c > 0 .and. p%n_tabs < MAX_TABS)
            if (doc%nodes(c)%kind == XML_ELEMENT) then
                if (xml_local(doc, c) == "tab") then
                    v = twips(doc, c, "pos")
                    if (v /= UNSET) then
                        p%n_tabs = p%n_tabs + 1
                        p%tab_pos(p%n_tabs) = v
                        select case (xml_attr(doc, c, "val", "left"))
                        case ("center")
                            p%tab_kind(p%n_tabs) = TAB_CENTER
                        case ("right", "end")
                            p%tab_kind(p%n_tabs) = TAB_RIGHT
                        case ("decimal")
                            p%tab_kind(p%n_tabs) = TAB_DECIMAL
                        case ("bar")
                            p%tab_kind(p%n_tabs) = TAB_BAR
                        case ("clear")
                            p%tab_kind(p%n_tabs) = TAB_CLEAR
                        case default
                            p%tab_kind(p%n_tabs) = TAB_LEFT
                        end select
                        select case (xml_attr(doc, c, "leader", "none"))
                        case ("dot")
                            p%tab_leader(p%n_tabs) = 46
                        case ("hyphen")
                            p%tab_leader(p%n_tabs) = 45
                        case ("underscore", "heavy")
                            p%tab_leader(p%n_tabs) = 95
                        case ("middleDot")
                            p%tab_leader(p%n_tabs) = 183
                        end select
                    end if
                end if
            end if
            c = doc%nodes(c)%next
        end do
    end subroutine read_tabs

    type(border_t) function read_border_of(doc, c) result(b)
        !! A border element (w:top, w:left, ...) of any border group.
        type(xml_doc_t), intent(in) :: doc
        integer, intent(in) :: c
        b = read_border(doc, c)
    end function read_border_of

    type(border_t) function read_border(doc, c) result(b)
        type(xml_doc_t), intent(in) :: doc
        integer, intent(in) :: c
        integer :: v
        select case (xml_attr(doc, c, "val", "nil"))
        case ("nil", "none")
            b%style = BORDER_NONE
        case ("double", "triple", "thinThickSmallGap", "thickThinSmallGap", "thinThickMediumGap", &
            "thickThinMediumGap", "thinThickLargeGap", "thickThinLargeGap")
            b%style = BORDER_DOUBLE
        case ("dotted")
            b%style = BORDER_DOTTED
        case ("dashed", "dashSmallGap", "dotDash", "dotDotDash")
            b%style = BORDER_DASHED
        case default
            b%style = BORDER_SINGLE
        end select
        v = twips(doc, c, "sz")
        if (v /= UNSET) b%size = max(2, min(96, v))
        b%color = hex_color(xml_attr(doc, c, "color"))
        v = twips(doc, c, "space")
        if (v /= UNSET) b%space = max(0, v)
    end function read_border

    integer function on_off(doc, node) result(v)
        !! A toggle element: absent UNSET, present 1 unless val is false/0/off.
        type(xml_doc_t), intent(in) :: doc
        integer, intent(in) :: node
        character(len=:), allocatable :: val
        v = UNSET
        if (node == 0) return
        val = xml_attr(doc, node, "val", "true")
        v = merge(0, 1, val == "false" .or. val == "0" .or. val == "off" .or. val == "none")
    end function on_off

    integer function twips(doc, node, attr) result(v)
        !! An integer attribute, rounded where it has decimals, UNSET if the
        !! element or attribute is absent.
        type(xml_doc_t), intent(in) :: doc
        integer, intent(in) :: node
        character(*), intent(in) :: attr
        integer :: ios
        real :: r
        character(len=:), allocatable :: raw
        v = UNSET
        if (node == 0) return
        if (.not. xml_has_attr(doc, node, attr)) return
        raw = xml_attr(doc, node, attr)
        read (raw, *, iostat=ios) v
        if (ios == 0) return
        ! Google Docs writes measures with decimals ("431.99999999999994")
        read (raw, *, iostat=ios) r
        v = UNSET
        if (ios == 0 .and. abs(r) < 1.0e9) v = nint(r)
    end function twips

    integer function hex_color(s) result(c)
        !! RRGGBB as an integer, -1 for "auto" or anything unreadable.
        character(*), intent(in) :: s
        integer :: ios
        c = -1
        if (len_trim(s) /= 6) return
        read (s, '(z6)', iostat=ios) c
        if (ios /= 0) c = -1
    end function hex_color

    type(rprops_t) function read_rprops(doc, rpr, w) result(r)
        !! Direct run properties of a `w:rPr` element (0 gives nothing set).
        type(xml_doc_t), intent(in) :: doc
        integer, intent(in) :: rpr, w
        integer :: c
        character(len=:), allocatable :: v
        if (rpr == 0) return
        r%bold = on_off(doc, xml_child(doc, rpr, w, "b"))
        r%italic = on_off(doc, xml_child(doc, rpr, w, "i"))
        r%strike = on_off(doc, xml_child(doc, rpr, w, "strike"))
        if (r%strike == UNSET) r%strike = on_off(doc, xml_child(doc, rpr, w, "dstrike"))
        r%caps = on_off(doc, xml_child(doc, rpr, w, "caps"))
        r%small_caps = on_off(doc, xml_child(doc, rpr, w, "smallCaps"))
        r%vanish = on_off(doc, xml_child(doc, rpr, w, "vanish"))
        c = xml_child(doc, rpr, w, "u")
        if (c > 0) r%underline = merge(0, 1, xml_attr(doc, c, "val", "single") == "none")
        r%size = twips(doc, xml_child(doc, rpr, w, "sz"), "val")
        r%size_cs = twips(doc, xml_child(doc, rpr, w, "szCs"), "val")
        r%bold_cs = on_off(doc, xml_child(doc, rpr, w, "bCs"))
        r%italic_cs = on_off(doc, xml_child(doc, rpr, w, "iCs"))
        r%rtl = on_off(doc, xml_child(doc, rpr, w, "rtl"))
        c = xml_child(doc, rpr, w, "color")
        if (c > 0) r%color = hex_color(xml_attr(doc, c, "val"))
        c = xml_child(doc, rpr, w, "highlight")
        if (c > 0) r%highlight = named_color(xml_attr(doc, c, "val"))
        c = xml_child(doc, rpr, w, "shd")
        if (c > 0) r%shade = hex_color(xml_attr(doc, c, "fill"))
        r%spacing = twips(doc, xml_child(doc, rpr, w, "spacing"), "val")
        r%position = twips(doc, xml_child(doc, rpr, w, "position"), "val")
        r%kern = twips(doc, xml_child(doc, rpr, w, "kern"), "val")
        r%scale = twips(doc, xml_child(doc, rpr, w, "w"), "val")
        c = xml_child(doc, rpr, w, "vertAlign")
        if (c > 0) then
            v = xml_attr(doc, c, "val")
            r%valign = merge(VALIGN_SUPER, merge(VALIGN_SUB, VALIGN_BASE, v == "subscript"), &
                v == "superscript")
        end if
        c = xml_child(doc, rpr, w, "rFonts")
        if (c > 0) then
            r%font = xml_attr(doc, c, "ascii")
            if (len_trim(r%font) == 0) r%font = xml_attr(doc, c, "hAnsi")
            if (len_trim(r%font) == 0) r%font_theme = xml_attr(doc, c, "asciiTheme")
            if (len_trim(r%font) == 0 .and. len_trim(r%font_theme) == 0) &
                r%font_theme = xml_attr(doc, c, "hAnsiTheme")
            if (xml_has_attr(doc, c, "eastAsia") .or. xml_has_attr(doc, c, "eastAsiaTheme")) &
                r%cjk_font = 1
            r%font_ea = xml_attr(doc, c, "eastAsia")
            if (len_trim(r%font_ea) == 0) r%font_ea_theme = xml_attr(doc, c, "eastAsiaTheme")
            r%font_cs = xml_attr(doc, c, "cs")
            if (len_trim(r%font_cs) == 0) r%font_cs_theme = xml_attr(doc, c, "cstheme")
        end if
        c = xml_child(doc, rpr, w, "lang")
        if (c > 0) then
            if (xml_has_attr(doc, c, "val")) r%lang = xml_attr(doc, c, "val")
            if (xml_has_attr(doc, c, "eastAsia")) then
                v = xml_attr(doc, c, "eastAsia")
                r%cjk_lang = 0
                if (len(v) >= 2) then
                    if (v(1:2) == "zh" .or. v(1:2) == "ja" .or. v(1:2) == "ko") r%cjk_lang = 1
                end if
            end if
        end if
        c = xml_child(doc, rpr, w, "rStyle")
        if (c > 0) r%style = xml_attr(doc, c, "val")
    end function read_rprops

    type(pprops_t) function read_pprops(doc, ppr, w) result(p)
        !! Direct paragraph properties of a `w:pPr` element.
        type(xml_doc_t), intent(in) :: doc
        integer, intent(in) :: ppr, w
        integer :: c, hanging
        character(len=:), allocatable :: v
        if (ppr == 0) return
        c = xml_child(doc, ppr, w, "pStyle")
        if (c > 0) p%style = xml_attr(doc, c, "val")
        c = xml_child(doc, ppr, w, "jc")
        if (c > 0) then
            v = xml_attr(doc, c, "val")
            select case (v)
            case ("center")
                p%align = ALIGN_CENTER
            case ("right", "end")
                p%align = ALIGN_RIGHT
            case ("both", "distribute", "justify")
                p%align = ALIGN_BOTH
            case default
                p%align = ALIGN_LEFT
            end select
        end if
        c = xml_child(doc, ppr, w, "ind")
        if (c > 0) then
            p%ind_left = twips(doc, c, "left")
            if (p%ind_left == UNSET) p%ind_left = twips(doc, c, "start")
            p%ind_right = twips(doc, c, "right")
            if (p%ind_right == UNSET) p%ind_right = twips(doc, c, "end")
            p%ind_first = twips(doc, c, "firstLine")
            hanging = twips(doc, c, "hanging")
            if (hanging /= UNSET) p%ind_first = -hanging
        end if
        c = xml_child(doc, ppr, w, "spacing")
        if (c > 0) then
            p%space_before = twips(doc, c, "before")
            p%space_after = twips(doc, c, "after")
            ! HTML's automatic spacing, 14 pt above and below where the
            ! document's settings allow it (layout decides)
            if (xml_has_attr(doc, c, "beforeAutospacing")) p%auto_before = merge(1, 0, auto_on(c, "beforeAutospacing"))
            if (xml_has_attr(doc, c, "afterAutospacing")) p%auto_after = merge(1, 0, auto_on(c, "afterAutospacing"))
            p%line = twips(doc, c, "line")
            if (xml_has_attr(doc, c, "lineRule")) then
                v = xml_attr(doc, c, "lineRule")
                p%line_rule = merge(LINE_EXACT, merge(LINE_AT_LEAST, LINE_AUTO, v == "atLeast"), &
                    v == "exact")
            else if (p%line /= UNSET) then
                p%line_rule = LINE_AUTO
            end if
        end if
        p%keep_next = on_off(doc, xml_child(doc, ppr, w, "keepNext"))
        p%keep_lines = on_off(doc, xml_child(doc, ppr, w, "keepLines"))
        p%no_hyphens = on_off(doc, xml_child(doc, ppr, w, "suppressAutoHyphens"))
        p%snap_to_grid = on_off(doc, xml_child(doc, ppr, w, "snapToGrid"))
        p%bidi = on_off(doc, xml_child(doc, ppr, w, "bidi"))
        p%widow_control = on_off(doc, xml_child(doc, ppr, w, "widowControl"))
        c = xml_child(doc, ppr, w, "tabs")
        if (c > 0) call read_tabs(doc, c, w, p)
        c = xml_child(doc, ppr, w, "pBdr")
        if (c > 0) then
            block
                character(*), parameter :: SIDES(5) = [character(7) :: "top", "left", "bottom", &
                    "right", "between"]
                integer :: k, e
                do k = 1, 5
                    e = xml_child(doc, c, w, trim(SIDES(k)))
                    if (e > 0) p%border(k) = read_border(doc, e)
                end do
            end block
        end if
        p%page_break_before = on_off(doc, xml_child(doc, ppr, w, "pageBreakBefore"))
        p%contextual = on_off(doc, xml_child(doc, ppr, w, "contextualSpacing"))
        p%outline = twips(doc, xml_child(doc, ppr, w, "outlineLvl"), "val")
        c = xml_child(doc, ppr, w, "numPr")
        if (c > 0) then
            p%num_id = twips(doc, xml_child(doc, c, w, "numId"), "val")
            p%ilvl = twips(doc, xml_child(doc, c, w, "ilvl"), "val")
        end if
    contains
        logical function auto_on(node, attr)
            integer, intent(in) :: node
            character(*), intent(in) :: attr
            character(len=:), allocatable :: v
            auto_on = .false.
            if (.not. xml_has_attr(doc, node, attr)) return
            v = xml_attr(doc, node, attr)
            auto_on = v == "1" .or. v == "true" .or. v == "on"
        end function auto_on
    end function read_pprops

    integer function named_color(name) result(c)
        !! Colours of `w:highlight`.
        character(*), intent(in) :: name
        select case (name)
        case ("yellow")
            c = int(z'FFFF00')
        case ("green")
            c = int(z'00FF00')
        case ("cyan")
            c = int(z'00FFFF')
        case ("magenta")
            c = int(z'FF00FF')
        case ("blue")
            c = int(z'0000FF')
        case ("red")
            c = int(z'FF0000')
        case ("darkBlue")
            c = int(z'000080')
        case ("darkCyan")
            c = int(z'008080')
        case ("darkGreen")
            c = int(z'008000')
        case ("darkMagenta")
            c = int(z'800080')
        case ("darkRed")
            c = int(z'800000')
        case ("darkYellow")
            c = int(z'808000')
        case ("darkGray")
            c = int(z'808080')
        case ("lightGray")
            c = int(z'C0C0C0')
        case ("black")
            c = 0
        case default
            c = -1
        end select
    end function named_color

end module ooxml_props
