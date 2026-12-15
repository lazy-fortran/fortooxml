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

    type, public :: rprops_t
        integer :: bold = UNSET, italic = UNSET, underline = UNSET, strike = UNSET
        integer :: caps = UNSET, small_caps = UNSET, vanish = UNSET
        integer :: size = UNSET          ! half points
        integer :: color = UNSET         ! 0xRRGGBB, -1 automatic
        integer :: highlight = UNSET     ! 0xRRGGBB, -1 none
        integer :: valign = UNSET
        character(len=64) :: font = ""      ! family, "" unset
        character(len=16) :: font_theme = ""
        character(len=64) :: style = ""
    end type rprops_t

    type, public :: pprops_t
        integer :: align = UNSET
        integer :: ind_left = UNSET, ind_right = UNSET, ind_first = UNSET  ! negative: hanging
        integer :: space_before = UNSET, space_after = UNSET
        integer :: line = UNSET, line_rule = UNSET   ! auto: 240ths of a line
        integer :: keep_next = UNSET, keep_lines = UNSET, page_break_before = UNSET
        integer :: contextual = UNSET
        integer :: outline = UNSET
        integer :: num_id = UNSET, ilvl = UNSET
        character(len=64) :: style = ""
    end type pprops_t

    public :: merge_r, merge_p, read_rprops, read_pprops, on_off, twips, hex_color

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
        r%valign = pick(base%valign, over%valign)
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
        p%page_break_before = pick(base%page_break_before, over%page_break_before)
        p%contextual = pick(base%contextual, over%contextual)
        p%outline = pick(base%outline, over%outline)
        p%num_id = pick(base%num_id, over%num_id)
        p%ilvl = pick(base%ilvl, over%ilvl)
        p%style = merge(base%style, over%style, len_trim(over%style) == 0)
    end function merge_p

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
        !! An integer attribute, UNSET if the element or attribute is absent.
        type(xml_doc_t), intent(in) :: doc
        integer, intent(in) :: node
        character(*), intent(in) :: attr
        integer :: ios
        character(len=:), allocatable :: raw
        v = UNSET
        if (node == 0) return
        if (.not. xml_has_attr(doc, node, attr)) return
        raw = xml_attr(doc, node, attr)
        read (raw, *, iostat=ios) v
        if (ios /= 0) v = UNSET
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
        c = xml_child(doc, rpr, w, "color")
        if (c > 0) r%color = hex_color(xml_attr(doc, c, "val"))
        c = xml_child(doc, rpr, w, "highlight")
        if (c > 0) r%highlight = named_color(xml_attr(doc, c, "val"))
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
        p%page_break_before = on_off(doc, xml_child(doc, ppr, w, "pageBreakBefore"))
        p%contextual = on_off(doc, xml_child(doc, ppr, w, "contextualSpacing"))
        p%outline = twips(doc, xml_child(doc, ppr, w, "outlineLvl"), "val")
        c = xml_child(doc, ppr, w, "numPr")
        if (c > 0) then
            p%num_id = twips(doc, xml_child(doc, c, w, "numId"), "val")
            p%ilvl = twips(doc, xml_child(doc, c, w, "ilvl"), "val")
        end if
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
