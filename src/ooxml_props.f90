module ooxml_props
    !! Run, paragraph and cell properties of WordprocessingML read into the
    !! common model's property types (fortdoc_props), whose merging combines
    !! document defaults, styles, numbering and direct formatting in Word's
    !! order.
    use ooxml_xml, only: xml_doc_t, xml_child, xml_attr, xml_has_attr, xml_next, xml_local, &
        XML_ELEMENT
    use fortdoc_props
    implicit none
    private

    ! the property types and their merging are the common model's
    public :: UNSET, ALIGN_LEFT, ALIGN_CENTER, ALIGN_RIGHT, ALIGN_BOTH, LINE_AUTO, LINE_EXACT, &
        LINE_AT_LEAST, VALIGN_BASE, VALIGN_SUPER, VALIGN_SUB, BORDER_NONE, BORDER_SINGLE, BORDER_DOUBLE, &
        BORDER_DOTTED, BORDER_DASHED, EDGE_TOP, EDGE_LEFT, EDGE_BOTTOM, EDGE_RIGHT, EDGE_INSIDE_H, &
        EDGE_INSIDE_V, CELL_TOP, CELL_CENTER, CELL_BOTTOM, TAB_LEFT, TAB_CENTER, TAB_RIGHT, TAB_DECIMAL, &
        TAB_BAR, TAB_CLEAR, MAX_TABS, border_t, tcprops_t, rprops_t, pprops_t
    public :: merge_r, merge_p, merge_tc, read_rprops, read_pprops, read_tcprops, on_off, twips, &
        hex_color, border_weight, read_border_of

contains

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
        case ("white")
            c = int(z'FFFFFF')
        case default
            c = -1
        end select
    end function named_color

end module ooxml_props
