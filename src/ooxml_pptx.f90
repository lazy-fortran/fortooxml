module ooxml_pptx
    !! PowerPoint presentations (PresentationML) read into the common model:
    !! slides of shapes with their frames, geometry, fills and outlines,
    !! pictures, groups, and text bodies whose paragraphs and runs take their
    !! properties through PowerPoint's chain (the presentation's default text
    !! style, the master's title, body or other style by level, the master's
    !! and the layout's placeholder, the shape's list style, the paragraph
    !! and the run). Placeholders without a frame take their layout's or
    !! master's. Theme fonts (+mj-lt, +mn-lt) and scheme colours resolve
    !! through the master's theme. Fitted text bodies scale their runs and
    !! line spacing as PowerPoint saved them.
    use iso_fortran_env, only: int8, int64
    use fortstd, only: status_t, status_fail, STD_ERR_FORMAT, read_file, utf8_encode
    use fortstd_xml, only: xml_doc_t, xml_parse, xml_attr, xml_has_attr, xml_local, xml_content, XML_ELEMENT
    use ooxml_package, only: package_t, package_open, package_part, package_rels, package_main, rel_t, &
        package_replace, package_has, package_add_rel, package_add_override, rels_name
    use fortdoc
    use ooxml_docx, only: bullet, symbol_unicode
    use ooxml_chart, only: chart_read
    use ooxml_geometry, only: geometry_eval, preset_definition
    use ooxml_math, only: math_t, math_read, M_TEXT
    use ooxml_omml, only: omml_list
    implicit none
    private
    public :: pptx_t, pptx_open, pptx_open_file, pptx_slide_move, pptx_slide_delete, pptx_slide_duplicate, &
        pptx_slide_new, pptx_table_add, pptx_picture_add

    character(*), parameter :: REL_SLIDE = "http://schemas.openxmlformats.org/officeDocument/2006/relationships/slide"
    character(*), parameter :: REL_LAYOUT = &
        "http://schemas.openxmlformats.org/officeDocument/2006/relationships/slideLayout"
    character(*), parameter :: REL_MASTER = &
        "http://schemas.openxmlformats.org/officeDocument/2006/relationships/slideMaster"
    character(*), parameter :: REL_NOTES = &
        "http://schemas.openxmlformats.org/officeDocument/2006/relationships/notesSlide"
    character(*), parameter :: REL_PRESPROPS = &
        "http://schemas.openxmlformats.org/officeDocument/2006/relationships/presProps"
    character(*), parameter :: REL_THEME = "http://schemas.openxmlformats.org/officeDocument/2006/relationships/theme"
    integer, parameter :: EMU_PER_TWIP = 635

    type :: xpart_t
        !! A part read: its name, XML and relationships.
        character(len=:), allocatable :: name
        type(xml_doc_t) :: xml
        type(rel_t), allocatable :: rels(:)
    end type xpart_t

    type :: level_t
        !! A text style level: paragraph and run properties as read.
        type(pprops_t) :: pp
        type(rprops_t) :: rp, mark
        logical :: bullet = .false., no_bullet = .false.
        character(len=:), allocatable :: bullet_char
        integer :: bullet_color = -1
        real :: bullet_size = 1.0
        integer :: line_pct = 0          ! a:lnSpc a:spcPct in thousandths of a percent
        character(len=64) :: bullet_font = ""
        ! a:buSzPts in half points (0: a share of the text's size)
        integer :: bullet_pts = 0
        ! a:buAutoNum: its scheme ("" for a character bullet) and first number
        character(len=24) :: auto_scheme = ""
        integer :: auto_start = 1
    end type level_t

    type :: style9_t
        type(level_t) :: lvl(9)
    end type style9_t

    integer(int64), parameter, public :: SHAPE_UNSET = -huge(1_int64)

    type, public :: shape_spec_t
        !! A shape as an agent asks for it: what is not given stays as it is
        !! (or takes PowerPoint's default for a new shape). Places and sizes
        !! in EMU, rotation in degrees; colours as RRGGBB, a theme colour
        !! (accent1 .. accent6, tx1, tx2, bg1, bg2) or "none"; geometry a
        !! preset's name (rect, roundRect, ellipse, rightArrow, ...).
        integer(int64) :: x = SHAPE_UNSET, y = SHAPE_UNSET, cx = SHAPE_UNSET, cy = SHAPE_UNSET
        integer(int64) :: line_w = SHAPE_UNSET
        real :: rotation = -1.0e30
        character(len=:), allocatable :: geometry, fill, line, text, name
        ! its text's size in points, else the theme's, and its colour
        ! (RRGGBB or a theme colour), else the style's
        real :: text_size = 0.0
        character(len=:), allocatable :: text_color
        ! a text box as PowerPoint inserts one: no style, the theme's text
        ! colour, no fill or outline unless given
        logical :: text_box = .false.
        ! a connector: straight, elbow or curved; arrowheads at its ends
        character(len=:), allocatable :: route
        logical :: head = .false., tail = .true.
        ! the outline's dash (dash, dot, lgDash, sysDash, ...), else solid
        character(len=:), allocatable :: dash
        ! the sides it leaves and enters by (top, bottom, left, right),
        ! else those that make the best way
        character(len=:), allocatable :: from_side, to_side
    end type shape_spec_t

    type, extends(editable_t) :: pptx_t
        !! A PowerPoint presentation: the common model with its package. Its
        !! text is edited through fortdoc_edit's interface (in
        !! ooxml_pptx_editable): an edit patches the slide part and the deck
        !! is read again from the package.
        type(package_t) :: pkg
        type(xpart_t), allocatable :: parts(:)
        integer :: n_parts = 0
        integer :: theme_part = 0
        type(math_t) :: omml                ! the equations' Office Math trees
        ! the master's colour map: the theme slots tx1, bg1, tx2, bg2 stand for
        character(len=8) :: clr_map(4) = [character(8) :: "dk1", "lt1", "dk2", "lt2"]
        integer :: slide_number = 0
        ! each slide's part
        integer, allocatable :: slide_part(:)
    contains
        procedure :: image => pptx_image
        procedure :: shape_add => pptx_shape_add
        procedure :: shape_set => pptx_shape_set
        procedure :: shape_delete => pptx_shape_delete
        procedure :: shape_connect => pptx_shape_connect
        procedure :: shape_order => pptx_shape_order
        procedure :: insert => pptx_e_insert
        procedure :: delete => pptx_e_delete
        procedure :: split => pptx_e_split
        procedure :: format => pptx_e_format
        procedure :: para_style => pptx_e_para_style
        procedure :: para_prop => pptx_e_para_prop
        procedure :: list => pptx_e_list
        procedure :: review => pptx_e_review
        procedure :: insert_picture => pptx_e_insert_picture
        procedure :: insert_table => pptx_e_insert_table
        procedure :: insert_row => pptx_e_insert_row
        procedure :: delete_row => pptx_e_delete_row
        procedure :: save => pptx_e_save
        procedure :: part_count => pptx_e_n_parts
        procedure :: part_text => pptx_e_part
        procedure :: restore => pptx_e_restore
    end type pptx_t

    interface
        module subroutine pptx_e_insert(d, at, text, st, author)
            class(pptx_t), intent(inout) :: d
            type(edit_place_t), intent(in) :: at
            character(*), intent(in) :: text
            type(status_t), intent(out) :: st
            character(*), intent(in), optional :: author
        end subroutine pptx_e_insert
        module subroutine pptx_e_delete(d, from, to, st, author)
            class(pptx_t), intent(inout) :: d
            type(edit_place_t), intent(in) :: from, to
            type(status_t), intent(out) :: st
            character(*), intent(in), optional :: author
        end subroutine pptx_e_delete
        module subroutine pptx_e_split(d, at, st, author)
            class(pptx_t), intent(inout) :: d
            type(edit_place_t), intent(in) :: at
            type(status_t), intent(out) :: st
            character(*), intent(in), optional :: author
        end subroutine pptx_e_split
        module subroutine pptx_e_format(d, from, to, prop, value, st)
            class(pptx_t), intent(inout) :: d
            type(edit_place_t), intent(in) :: from, to
            integer, intent(in) :: prop
            character(*), intent(in) :: value
            type(status_t), intent(out) :: st
        end subroutine pptx_e_format
        module subroutine pptx_e_para_style(d, para, style, st)
            class(pptx_t), intent(inout) :: d
            integer, intent(in) :: para
            character(*), intent(in) :: style
            type(status_t), intent(out) :: st
        end subroutine pptx_e_para_style
        module subroutine pptx_e_para_prop(d, para, prop, value, st)
            class(pptx_t), intent(inout) :: d
            integer, intent(in) :: para, prop
            character(*), intent(in) :: value
            type(status_t), intent(out) :: st
        end subroutine pptx_e_para_prop
        module subroutine pptx_e_list(d, first, last, kind, st)
            class(pptx_t), intent(inout) :: d
            integer, intent(in) :: first, last
            character(*), intent(in) :: kind
            type(status_t), intent(out) :: st
        end subroutine pptx_e_list
        module subroutine pptx_e_review(d, accept, first, last, st)
            class(pptx_t), intent(inout) :: d
            logical, intent(in) :: accept
            integer, intent(in) :: first, last
            type(status_t), intent(out) :: st
        end subroutine pptx_e_review
        module subroutine pptx_e_insert_picture(d, at, bytes, ext, cx, cy, st)
            class(pptx_t), intent(inout) :: d
            type(edit_place_t), intent(in) :: at
            integer(int8), intent(in) :: bytes(:)
            character(*), intent(in) :: ext
            integer(int64), intent(in) :: cx, cy
            type(status_t), intent(out) :: st
        end subroutine pptx_e_insert_picture
        module subroutine pptx_e_insert_table(d, para, rows, cols, st)
            class(pptx_t), intent(inout) :: d
            integer, intent(in) :: para, rows, cols
            type(status_t), intent(out) :: st
        end subroutine pptx_e_insert_table
        module subroutine pptx_e_insert_row(d, para, below, st)
            class(pptx_t), intent(inout) :: d
            integer, intent(in) :: para
            logical, intent(in) :: below
            type(status_t), intent(out) :: st
        end subroutine pptx_e_insert_row
        module subroutine pptx_e_delete_row(d, para, st)
            class(pptx_t), intent(inout) :: d
            integer, intent(in) :: para
            type(status_t), intent(out) :: st
        end subroutine pptx_e_delete_row
        module subroutine pptx_e_save(d, path, st)
            class(pptx_t), intent(in) :: d
            character(*), intent(in) :: path
            type(status_t), intent(out) :: st
        end subroutine pptx_e_save
        module integer function pptx_e_n_parts(d)
            class(pptx_t), intent(in) :: d
        end function pptx_e_n_parts
        module subroutine pptx_e_part(d, k, name, text)
            class(pptx_t), intent(in) :: d
            integer, intent(in) :: k
            character(len=:), allocatable, intent(out) :: name, text
        end subroutine pptx_e_part
        module subroutine pptx_e_restore(d, name, text, st)
            class(pptx_t), intent(inout) :: d
            character(*), intent(in) :: name, text
            type(status_t), intent(out) :: st
        end subroutine pptx_e_restore

        module subroutine pptx_table_add(d, slide, rows, cols, id, st)
            class(pptx_t), intent(inout) :: d
            integer, intent(in) :: slide, rows, cols
            integer, intent(out) :: id
            type(status_t), intent(out) :: st
        end subroutine pptx_table_add
        module subroutine pptx_picture_add(d, slide, bytes, ext, cx, cy, id, st)
            class(pptx_t), intent(inout) :: d
            integer, intent(in) :: slide
            integer(int8), intent(in) :: bytes(:)
            character(*), intent(in) :: ext
            integer(int64), intent(in) :: cx, cy
            integer, intent(out) :: id
            type(status_t), intent(out) :: st
        end subroutine pptx_picture_add
        module subroutine pptx_shape_add(d, slide, spec, id, st)
            class(pptx_t), intent(inout) :: d
            integer, intent(in) :: slide
            type(shape_spec_t), intent(in) :: spec
            integer, intent(out) :: id
            type(status_t), intent(out) :: st
        end subroutine pptx_shape_add
        module subroutine pptx_shape_set(d, slide, id, spec, st)
            class(pptx_t), intent(inout) :: d
            integer, intent(in) :: slide, id
            type(shape_spec_t), intent(in) :: spec
            type(status_t), intent(out) :: st
        end subroutine pptx_shape_set
        module subroutine pptx_shape_delete(d, slide, id, st)
            class(pptx_t), intent(inout) :: d
            integer, intent(in) :: slide, id
            type(status_t), intent(out) :: st
        end subroutine pptx_shape_delete
        module subroutine pptx_shape_order(d, slide, id, where, st)
            class(pptx_t), intent(inout) :: d
            integer, intent(in) :: slide, id
            character(*), intent(in) :: where
            type(status_t), intent(out) :: st
        end subroutine pptx_shape_order
        module subroutine pptx_shape_connect(d, slide, from, to, spec, id, st)
            class(pptx_t), intent(inout) :: d
            integer, intent(in) :: slide, from, to
            type(shape_spec_t), intent(in) :: spec
            integer, intent(out) :: id
            type(status_t), intent(out) :: st
        end subroutine pptx_shape_connect
    end interface

contains

    subroutine pptx_open_file(path, d, st)
        character(*), intent(in) :: path
        type(pptx_t), intent(out) :: d
        type(status_t), intent(out) :: st
        integer(int8), allocatable :: bytes(:)
        call read_file(path, bytes, st)
        if (.not. st%ok()) return
        call pptx_open(bytes, d, st)
    end subroutine pptx_open_file

    subroutine pptx_image(self, name, data, st)
        class(pptx_t), intent(in) :: self
        character(*), intent(in) :: name
        character(len=:), allocatable, intent(out) :: data
        type(status_t), intent(out) :: st
        call package_part(self%pkg, name, data, st)
    end subroutine pptx_image

    subroutine pptx_open(bytes, d, st)
        !! The presentation held in `bytes`.
        integer(int8), intent(in) :: bytes(:)
        type(pptx_t), intent(out) :: d
        type(status_t), intent(out) :: st
        call package_open(bytes, d%pkg, st)
        if (.not. st%ok()) return
        call pptx_load(d, st)
    end subroutine pptx_open

    subroutine pptx_reload(d, st)
        !! The model read again from the package with its replaced parts.
        type(pptx_t), intent(inout) :: d
        type(status_t), intent(out) :: st
        type(package_t), allocatable :: pkg
        allocate (pkg, source=d%pkg)
        call clear(d)
        d%pkg = pkg
        call pptx_load(d, st)
    contains
        subroutine clear(e)
            type(pptx_t), intent(out) :: e
        end subroutine clear
    end subroutine pptx_reload

    subroutine slide_list(d, pres, x, ids, st)
        !! The presentation part's name, its XML and its p:sldId elements in
        !! order.
        type(pptx_t), intent(inout) :: d
        character(len=:), allocatable, intent(out) :: pres
        type(xml_doc_t), intent(out) :: x
        integer, allocatable, intent(out) :: ids(:)
        type(status_t), intent(out) :: st
        character(len=:), allocatable :: text
        integer :: lst, e
        allocate (ids(0))
        call package_main(d%pkg, pres, st)
        if (.not. st%ok()) return
        call package_part(d%pkg, pres, text, st)
        if (.not. st%ok()) return
        call xml_parse(text, x, st)
        if (.not. st%ok()) return
        lst = 0
        e = x%nodes(x%root)%first
        do while (e > 0)
            if (x%nodes(e)%kind == XML_ELEMENT) then
                if (xml_local(x, e) == "sldIdLst") lst = e
            end if
            e = x%nodes(e)%next
        end do
        if (lst == 0) return
        e = x%nodes(lst)%first
        do while (e > 0)
            if (x%nodes(e)%kind == XML_ELEMENT) then
                if (xml_local(x, e) == "sldId") ids = [ids, e]
            end if
            e = x%nodes(e)%next
        end do
    end subroutine slide_list

    function element_text(x, e) result(t)
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: e
        character(len=:), allocatable :: t
        t = x%text(x%nodes(e)%open_lo:x%nodes(e)%close_hi)
    end function element_text

    subroutine pptx_slide_move(d, from, to, st)
        !! Slide `from` moved to place `to` (both counted from 1).
        type(pptx_t), intent(inout) :: d
        integer, intent(in) :: from, to
        type(status_t), intent(out) :: st
        character(len=:), allocatable :: pres, list
        type(xml_doc_t) :: x
        integer, allocatable :: ids(:), order(:)
        integer :: k
        call slide_list(d, pres, x, ids, st)
        if (.not. st%ok()) return
        if (from < 1 .or. from > size(ids) .or. to < 1 .or. to > size(ids)) then
            st = status_fail(STD_ERR_FORMAT, "no such slide")
            return
        end if
        if (from == to) return
        order = [(k, k = 1, size(ids))]
        order = [pack(order, order /= from)]
        order = [order(:to - 1), from, order(to:)]
        list = ""
        do k = 1, size(order)
            list = list // element_text(x, ids(order(k)))
        end do
        call package_replace(d%pkg, pres, x%text(:x%nodes(ids(1))%open_lo - 1) // list // &
            x%text(x%nodes(ids(size(ids)))%close_hi + 1:))
        call pptx_reload(d, st)
    end subroutine pptx_slide_move

    subroutine pptx_slide_delete(d, k, st)
        !! Slide k taken out of the presentation, with its relationship.
        type(pptx_t), intent(inout) :: d
        integer, intent(in) :: k
        type(status_t), intent(out) :: st
        character(len=:), allocatable :: pres, rid, rels_text
        type(xml_doc_t) :: x, r
        integer, allocatable :: ids(:)
        integer :: e
        call slide_list(d, pres, x, ids, st)
        if (.not. st%ok()) return
        if (k < 1 .or. k > size(ids) .or. size(ids) < 2) then
            st = status_fail(STD_ERR_FORMAT, "no such slide, or the last one")
            return
        end if
        rid = xml_attr(x, ids(k), "r:id")
        call package_replace(d%pkg, pres, x%text(:x%nodes(ids(k))%open_lo - 1) // &
            x%text(x%nodes(ids(k))%close_hi + 1:))
        call package_part(d%pkg, rels_name(pres), rels_text, st)
        if (st%ok()) then
            call xml_parse(rels_text, r, st)
            if (st%ok()) then
                do e = 1, size(r%nodes)
                    if (r%nodes(e)%kind /= XML_ELEMENT) cycle
                    if (xml_attr(r, e, "Id") /= rid) cycle
                    call package_replace(d%pkg, rels_name(pres), r%text(:r%nodes(e)%open_lo - 1) // &
                        r%text(r%nodes(e)%close_hi + 1:))
                    exit
                end do
            end if
        end if
        call pptx_reload(d, st)
    end subroutine pptx_slide_delete

    subroutine pptx_slide_duplicate(d, k, st)
        !! A copy of slide k right after it (without its speaker notes).
        type(pptx_t), intent(inout) :: d
        integer, intent(in) :: k
        type(status_t), intent(out) :: st
        character(len=:), allocatable :: pres, part, rels_text, body, rid
        type(xml_doc_t) :: x, r
        integer, allocatable :: ids(:)
        integer :: e
        call slide_list(d, pres, x, ids, st)
        if (.not. st%ok()) return
        if (k < 1 .or. k > size(ids)) then
            st = status_fail(STD_ERR_FORMAT, "no such slide")
            return
        end if
        part = target(d, part_of(d, pres, st), xml_attr(x, ids(k), "r:id"))
        call package_part(d%pkg, part, body, st)
        if (.not. st%ok()) return
        ! the copy's relationships, its notes page left out
        call package_part(d%pkg, rels_name(part), rels_text, st)
        if (st%ok()) then
            call xml_parse(rels_text, r, st)
            if (st%ok()) then
                do e = 1, size(r%nodes)
                    if (r%nodes(e)%kind /= XML_ELEMENT) cycle
                    if (index(xml_attr(r, e, "Type"), "/notesSlide") == 0) cycle
                    rels_text = r%text(:r%nodes(e)%open_lo - 1) // r%text(r%nodes(e)%close_hi + 1:)
                    exit
                end do
            end if
        else
            rels_text = ""
        end if
        call new_slide_part(d, pres, x, ids, k, body, rels_text, rid, st)
    end subroutine pptx_slide_duplicate

    subroutine pptx_slide_new(d, after, st)
        !! A new slide after slide `after` (0: first) on that slide's layout,
        !! with the layout's placeholders empty; blank in a deck without
        !! layouts.
        type(pptx_t), intent(inout) :: d
        integer, intent(in) :: after
        type(status_t), intent(out) :: st
        character(len=:), allocatable :: pres, part, layout, body, shapes, rels_text, rid, ltext
        type(xml_doc_t) :: x, l
        integer, allocatable :: ids(:)
        integer :: e, lp, ph, nv, n
        character(len=12) :: num
        call slide_list(d, pres, x, ids, st)
        if (.not. st%ok()) return
        if (after < 0 .or. after > size(ids) .or. size(ids) == 0) then
            st = status_fail(STD_ERR_FORMAT, "no such slide")
            return
        end if
        part = target(d, part_of(d, pres, st), xml_attr(x, ids(max(1, after)), "r:id"))
        lp = part_of(d, part, st)
        layout = target(d, lp, "", REL_LAYOUT)
        shapes = ""
        rels_text = ""
        ! a deck without layouts: a blank slide
        if (len(layout) == 0) then
            ltext = '<p:sldLayout xmlns:p="http://schemas.openxmlformats.org/presentationml/2006/main"/>'
        else
            ! the layout's placeholders, empty
            call package_part(d%pkg, layout, ltext, st)
            if (.not. st%ok()) return
        end if
        call xml_parse(ltext, l, st)
        if (.not. st%ok()) return
        n = 1
        do e = 1, size(l%nodes)
            if (l%nodes(e)%kind /= XML_ELEMENT) cycle
            if (xml_local(l, e) /= "sp") cycle
            nv = 0
            ph = 0
            do lp = e, size(l%nodes)
                if (l%nodes(lp)%kind /= XML_ELEMENT) cycle
                if (l%nodes(lp)%open_lo > l%nodes(e)%close_hi) exit
                if (xml_local(l, lp) == "ph" .and. ph == 0) ph = lp
                if (xml_local(l, lp) == "nvSpPr" .and. nv == 0) nv = lp
            end do
            if (ph == 0 .or. nv == 0) cycle
            select case (xml_attr(l, ph, "type"))
            case ("dt", "ftr", "sldNum")
                cycle
            end select
            n = n + 1
            write (num, '(i0)') n
            shapes = shapes // '<p:sp><p:nvSpPr><p:cNvPr id="' // trim(num) // '" name="' // &
                xml_attr(l, first_child(l, nv, "cNvPr"), "name") // '"/><p:cNvSpPr><a:spLocks noGrp="1"/>' // &
                '</p:cNvSpPr><p:nvPr>' // element_text(l, ph) // '</p:nvPr></p:nvSpPr><p:spPr/><p:txBody>' // &
                '<a:bodyPr/><a:lstStyle/><a:p><a:endParaRPr/></a:p></p:txBody></p:sp>'
        end do
        body = '<?xml version="1.0" encoding="UTF-8" standalone="yes"?><p:sld xmlns:a="http://schemas.' // &
            'openxmlformats.org/drawingml/2006/main" xmlns:r="http://schemas.openxmlformats.org/officeDocument/' // &
            '2006/relationships" xmlns:p="http://schemas.openxmlformats.org/presentationml/2006/main"><p:cSld>' // &
            '<p:spTree><p:nvGrpSpPr><p:cNvPr id="1" name=""/><p:cNvGrpSpPr/><p:nvPr/></p:nvGrpSpPr><p:grpSpPr/>' // &
            shapes // '</p:spTree></p:cSld><p:clrMapOvr><a:masterClrMapping/></p:clrMapOvr></p:sld>'
        if (len(layout) > 0) rels_text = '<?xml version="1.0" encoding="UTF-8" standalone="yes"?><Relationships ' // &
            'xmlns="http://schemas.openxmlformats.org/package/2006/relationships"><Relationship Id="rId1" Type="' // &
            REL_LAYOUT // '" Target="../slideLayouts/' // layout(index(layout, "/", back=.true.) + 1:) // &
            '"/></Relationships>'
        call new_slide_part(d, pres, x, ids, after, body, rels_text, rid, st)
    contains
        integer function first_child(doc, node, local) result(c)
            type(xml_doc_t), intent(in) :: doc
            integer, intent(in) :: node
            character(*), intent(in) :: local
            c = doc%nodes(node)%first
            do while (c > 0)
                if (doc%nodes(c)%kind == XML_ELEMENT) then
                    if (xml_local(doc, c) == local) return
                end if
                c = doc%nodes(c)%next
            end do
        end function first_child
    end subroutine pptx_slide_new

    subroutine new_slide_part(d, pres, x, ids, after, body, rels_text, rid, st)
        !! A slide part with `body` and `rels_text` under a free name,
        !! listed after slide `after` (0: first).
        type(pptx_t), intent(inout) :: d
        character(*), intent(in) :: pres, body, rels_text
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: ids(:), after
        character(len=:), allocatable, intent(out) :: rid
        type(status_t), intent(out) :: st
        character(len=:), allocatable :: name, entry
        character(len=12) :: num
        integer :: n, top, k
        n = size(ids)
        do
            n = n + 1
            write (num, '(i0)') n
            name = "ppt/slides/slide" // trim(num) // ".xml"
            if (.not. package_has(d%pkg, name)) exit
        end do
        call package_replace(d%pkg, name, body)
        if (len(rels_text) > 0) call package_replace(d%pkg, rels_name(name), rels_text)
        call package_add_override(d%pkg, name, "application/vnd.openxmlformats-officedocument.presentationml.slide+xml")
        call package_add_rel(d%pkg, pres, REL_SLIDE, "slides/slide" // trim(num) // ".xml", rid)
        top = 255
        do k = 1, size(ids)
            top = max(top, int(num_of(xml_attr(x, ids(k), "id"))))
        end do
        write (num, '(i0)') top + 1
        entry = '<p:sldId id="' // trim(num) // '" r:id="' // rid // '"/>'
        ! the presentation part as the relationship left it, the entry added
        call slide_insert_entry(d, pres, after, entry, st)
        if (.not. st%ok()) return
        call pptx_reload(d, st)
    end subroutine new_slide_part

    subroutine slide_insert_entry(d, pres, after, entry, st)
        type(pptx_t), intent(inout) :: d
        character(*), intent(in) :: pres, entry
        integer, intent(in) :: after
        type(status_t), intent(out) :: st
        character(len=:), allocatable :: p
        type(xml_doc_t) :: x
        integer, allocatable :: ids(:)
        call slide_list(d, p, x, ids, st)
        if (.not. st%ok()) return
        if (after == 0) then
            call package_replace(d%pkg, pres, x%text(:x%nodes(ids(1))%open_lo - 1) // entry // &
                x%text(x%nodes(ids(1))%open_lo:))
        else
            call package_replace(d%pkg, pres, x%text(:x%nodes(ids(after))%close_hi) // entry // &
                x%text(x%nodes(ids(after))%close_hi + 1:))
        end if
    end subroutine slide_insert_entry

    real(8) function num_of(s) result(v)
        character(*), intent(in) :: s
        integer :: ios
        v = 0
        read (s, *, iostat=ios) v
        if (ios /= 0) v = 0
    end function num_of

    subroutine pptx_load(d, st)
        !! The model of the package d%pkg.
        type(pptx_t), intent(inout) :: d
        type(status_t), intent(out) :: st
        character(len=:), allocatable :: main
        integer :: pres, root, c, k, j
        type(style9_t) :: defaults
        call package_main(d%pkg, main, st)
        if (.not. st%ok()) return
        allocate (d%parts(8), d%slides(0), d%body(0), d%sections(0), d%slide_part(0))
        allocate (d%runs(256), d%paras(64), d%tables(8), d%blocks(64))
        pres = part_of(d, main, st)
        if (.not. st%ok()) return
        root = d%parts(pres)%xml%root
        d%compat = 15
        ! PowerPoint adds a paragraph's space before to the one after the
        ! paragraph above it (measured), where Word keeps the larger
        d%para_space_max = .false.
        c = child(d, pres, root, "sldSz")
        if (c > 0) then
            d%slide_w = int(num(xml_attr(d%parts(pres)%xml, c, "cx")), int64)
            d%slide_h = int(num(xml_attr(d%parts(pres)%xml, c, "cy")), int64)
        end if
        call read_style(d, pres, child(d, pres, root, "defaultTextStyle"), defaults)
        ! default tab stops every inch unless the deck's first level says otherwise
        d%default_tab = 1440
        c = path(d, pres, root, [character(16) :: "defaultTextStyle", "lvl1pPr"])
        if (c > 0) then
            if (xml_has_attr(d%parts(pres)%xml, c, "defTabSz")) &
                d%default_tab = nint(num(at(d, pres, c, "defTabSz")) / EMU_PER_TWIP)
        end if
        ! a show that loops (presProps' showPr)
        j = part_of(d, target(d, pres, "", REL_PRESPROPS), st)
        if (st%ok() .and. j > 0) then
            c = child(d, j, d%parts(j)%xml%root, "showPr")
            d%show_loop = at(d, j, c, "loop") == "1" .or. at(d, j, c, "loop") == "true"
        end if
        st = status_t()
        c = child(d, pres, root, "sldIdLst")
        if (c <= 0) return
        k = d%parts(pres)%xml%nodes(c)%first
        do while (k > 0)
            if (d%parts(pres)%xml%nodes(k)%kind == XML_ELEMENT) then
                j = part_of(d, target(d, pres, xml_attr(d%parts(pres)%xml, k, "r:id")), st)
                if (st%ok()) call read_slide(d, j, defaults)
                if (size(d%slide_part) < size(d%slides)) d%slide_part = [d%slide_part, j]
            end if
            k = d%parts(pres)%xml%nodes(k)%next
        end do
        call resolve_jumps()
        st = status_t()
    contains
        subroutine resolve_jumps()
            !! Jumps to a slide's part as jumps to its number.
            integer :: j
            do j = 1, d%n_shapes
                if (index(d%shapes(j)%action, "part:") == 1) d%shapes(j)%action = jump(trim(d%shapes(j)%action(6:)))
            end do
            do j = 1, d%n_runs
                if (.not. allocated(d%runs(j)%link)) cycle
                if (index(d%runs(j)%link, "part:") == 1) d%runs(j)%link = jump(d%runs(j)%link(6:))
            end do
        end subroutine resolve_jumps

        function jump(name) result(a)
            character(*), intent(in) :: name
            character(len=:), allocatable :: a
            integer :: j
            a = ""
            do j = 1, size(d%slide_part)
                if (d%parts(d%slide_part(j))%name == name) a = "slide:" // itoa(j)
            end do
        end function jump
    end subroutine pptx_load

    ! --- parts ---------------------------------------------------------------

    integer function part_of(d, name, st) result(k)
        !! The part `name`, read once.
        type(pptx_t), intent(inout) :: d
        character(*), intent(in) :: name
        type(status_t), intent(out) :: st
        type(xpart_t), allocatable :: grown(:)
        character(len=:), allocatable :: text
        type(status_t) :: rst
        do k = 1, d%n_parts
            if (d%parts(k)%name == name) then
                st = status_t()
                return
            end if
        end do
        k = 0
        call package_part(d%pkg, name, text, st)
        if (.not. st%ok()) return
        if (d%n_parts == size(d%parts)) then
            allocate (grown(2 * d%n_parts))
            grown(1:d%n_parts) = d%parts(1:d%n_parts)
            call move_alloc(grown, d%parts)
        end if
        d%n_parts = d%n_parts + 1
        k = d%n_parts
        d%parts(k)%name = name
        call xml_parse(text, d%parts(k)%xml, st)
        call package_rels(d%pkg, name, d%parts(k)%rels, rst)
    end function part_of

    function target(d, k, id, rtype) result(t)
        !! The target of relationship `id` of part k, or its first of `rtype`.
        type(pptx_t), intent(in) :: d
        integer, intent(in) :: k
        character(*), intent(in) :: id
        character(*), intent(in), optional :: rtype
        character(len=:), allocatable :: t
        integer :: j
        t = ""
        do j = 1, size(d%parts(k)%rels)
            if (present(rtype)) then
                if (d%parts(k)%rels(j)%type /= rtype) cycle
            else
                if (d%parts(k)%rels(j)%id /= id) cycle
            end if
            t = d%parts(k)%rels(j)%target
            return
        end do
    end function target

    integer function child(d, k, node, local) result(c)
        !! The first child element of node with that local name.
        type(pptx_t), intent(in) :: d
        integer, intent(in) :: k, node
        character(*), intent(in) :: local
        c = 0
        if (node <= 0) return
        c = d%parts(k)%xml%nodes(node)%first
        do while (c > 0)
            if (d%parts(k)%xml%nodes(c)%kind == XML_ELEMENT) then
                if (xml_local(d%parts(k)%xml, c) == local) return
            end if
            c = d%parts(k)%xml%nodes(c)%next
        end do
    end function child

    subroutine shape_geometry(d, k, geom, def, s)
        !! s's outline, text box and connection sites from its geometry
        !! element `geom` (prstGeom or custGeom) and definition `def`, the
        !! shape's own adjust values (avLst) applied; a rectangle keeps no
        !! paths.
        type(pptx_t), intent(in) :: d
        integer, intent(in) :: k, geom
        character(*), intent(in) :: def
        type(shape_t), intent(inout) :: s
        character(len=32), allocatable :: names(:)
        character(len=256), allocatable :: fmlas(:)
        integer :: g
        allocate (names(0), fmlas(0))
        if (len(def) == 0) return
        if (at(d, k, geom, "prst") /= "") then
            g = child(d, k, geom, "avLst")
            if (g > 0) g = d%parts(k)%xml%nodes(g)%first
            do while (g > 0)
                if (d%parts(k)%xml%nodes(g)%kind == XML_ELEMENT) then
                    names = [character(len=32) :: names, at(d, k, g, "name")]
                    fmlas = [character(len=256) :: fmlas, at(d, k, g, "fmla")]
                end if
                g = d%parts(k)%xml%nodes(g)%next
            end do
        end if
        call geometry_eval(def, s%cx, s%cy, names, fmlas, s%paths, s%text_box, s%sites)
        if (at(d, k, geom, "prst") == "rect") deallocate (s%paths)
    end subroutine shape_geometry

    function custom_definition(d, k, geom) result(def)
        !! A custGeom element as the statements ooxml_geometry evaluates.
        type(pptx_t), intent(in) :: d
        integer, intent(in) :: k, geom
        character(len=:), allocatable :: def
        integer :: lst, g, c, q
        character(len=:), allocatable :: tag
        def = ""
        lst = child(d, k, geom, "avLst")
        call guides(lst, "v ")
        lst = child(d, k, geom, "gdLst")
        call guides(lst, "g ")
        lst = child(d, k, geom, "cxnLst")
        g = first(lst)
        do while (g > 0)
            q = child(d, k, g, "pos")
            def = def // "x " // at(d, k, g, "ang") // " " // at(d, k, q, "x") // " " // at(d, k, q, "y") // ";"
            g = next(g)
        end do
        g = child(d, k, geom, "rect")
        if (g > 0) def = def // "r " // at(d, k, g, "l") // " " // at(d, k, g, "t") // " " // &
            at(d, k, g, "r") // " " // at(d, k, g, "b") // ";"
        lst = child(d, k, geom, "pathLst")
        g = first(lst)
        do while (g > 0)
            def = def // "p " // word(at(d, k, g, "w")) // " " // word(at(d, k, g, "h")) // " " // &
                fill_code(at(d, k, g, "fill")) // " " // merge("0", "1", any(at(d, k, g, "stroke") == &
                ["0    ", "false"])) // ";"
            c = first(g)
            do while (c > 0)
                tag = xml_local(d%parts(k)%xml, c)
                select case (tag)
                case ("moveTo", "lnTo", "quadBezTo", "cubicBezTo")
                    select case (tag)
                    case ("moveTo"); def = def // "m"
                    case ("lnTo"); def = def // "l"
                    case ("quadBezTo"); def = def // "q"
                    case default; def = def // "c"
                    end select
                    q = first(c)
                    do while (q > 0)
                        def = def // " " // at(d, k, q, "x") // " " // at(d, k, q, "y")
                        q = next(q)
                    end do
                    def = def // ";"
                case ("arcTo")
                    def = def // "a " // at(d, k, c, "wR") // " " // at(d, k, c, "hR") // " " // &
                        at(d, k, c, "stAng") // " " // at(d, k, c, "swAng") // ";"
                case ("close")
                    def = def // "z;"
                end select
                c = next(c)
            end do
            g = next(g)
        end do
    contains
        subroutine guides(list, key)
            integer, intent(in) :: list
            character(*), intent(in) :: key
            integer :: e, j2
            character(len=:), allocatable :: f
            e = first(list)
            do while (e > 0)
                f = at(d, k, e, "fmla")
                do j2 = 1, len(f)
                    if (f(j2:j2) == " ") f(j2:j2) = ","
                end do
                def = def // key // at(d, k, e, "name") // " " // f // ";"
                e = next(e)
            end do
        end subroutine guides

        integer function first(node)
            integer, intent(in) :: node
            first = 0
            if (node <= 0) return
            first = d%parts(k)%xml%nodes(node)%first
            if (first > 0) then
                if (d%parts(k)%xml%nodes(first)%kind /= XML_ELEMENT) first = next(first)
            end if
        end function first

        integer function next(node)
            integer, intent(in) :: node
            next = d%parts(k)%xml%nodes(node)%next
            do while (next > 0)
                if (d%parts(k)%xml%nodes(next)%kind == XML_ELEMENT) return
                next = d%parts(k)%xml%nodes(next)%next
            end do
        end function next

        function word(t) result(w)
            character(*), intent(in) :: t
            character(len=:), allocatable :: w
            w = t
            if (len(w) == 0) w = "0"
        end function word

        function fill_code(t) result(f)
            character(*), intent(in) :: t
            character(len=1) :: f
            select case (t)
            case ("none"); f = "n"
            case ("lighten"); f = "l"
            case ("lightenLess"); f = "m"
            case ("darken"); f = "d"
            case ("darkenLess"); f = "e"
            case default; f = "f"
            end select
        end function fill_code
    end function custom_definition

    integer function path(d, k, node, locals) result(c)
        !! The element reached by a chain of local names, 0 if absent.
        type(pptx_t), intent(in) :: d
        integer, intent(in) :: k, node
        character(*), intent(in) :: locals(:)
        integer :: j
        c = node
        do j = 1, size(locals)
            c = child(d, k, c, trim(locals(j)))
            if (c == 0) return
        end do
    end function path

    function at(d, k, node, name) result(v)
        type(pptx_t), intent(in) :: d
        integer, intent(in) :: k, node
        character(*), intent(in) :: name
        character(len=:), allocatable :: v
        v = ""
        if (node > 0) v = xml_attr(d%parts(k)%xml, node, name)
    end function at

    real(8) function num(s) result(v)
        character(*), intent(in) :: s
        integer :: ios
        v = 0
        if (len_trim(s) == 0) return
        read (s, *, iostat=ios) v
        if (ios /= 0) v = 0
    end function num

    ! --- theme ---------------------------------------------------------------

    subroutine read_theme(d, master)
        !! The fonts and colours of the master's theme (its own colour
        !! scheme, not the extra ones it offers), read again when a slide's
        !! master has another theme than the slide before.
        type(pptx_t), intent(inout) :: d
        integer, intent(in) :: master
        integer :: t, k, j, slot, up
        type(status_t) :: st
        character(*), parameter :: SLOTS(12) = [character(8) :: "dk1", "lt1", "dk2", "lt2", "accent1", &
            "accent2", "accent3", "accent4", "accent5", "accent6", "hlink", "folHlink"]
        t = part_of(d, target(d, master, "", REL_THEME), st)
        if (.not. st%ok() .or. t == 0) return
        if (t == d%theme_part) return
        d%theme_part = t
        do k = 1, size(d%parts(t)%xml%nodes)
            if (d%parts(t)%xml%nodes(k)%kind /= XML_ELEMENT) cycle
            if (d%parts(t)%xml%nodes(k)%parent <= 0) cycle
            select case (xml_local(d%parts(t)%xml, k))
            case ("latin")
                select case (xml_local(d%parts(t)%xml, d%parts(t)%xml%nodes(k)%parent))
                case ("majorFont"); d%major_font = at(d, t, k, "typeface")
                case ("minorFont"); d%minor_font = at(d, t, k, "typeface")
                end select
            case ("srgbClr", "sysClr")
                slot = 0
                ! only the scheme of themeElements, not those of extraClrSchemeLst
                up = d%parts(t)%xml%nodes(d%parts(t)%xml%nodes(k)%parent)%parent
                if (up > 0) up = d%parts(t)%xml%nodes(up)%parent
                if (up <= 0) cycle
                if (xml_local(d%parts(t)%xml, up) /= "themeElements") cycle
                do j = 1, 12
                    if (xml_local(d%parts(t)%xml, d%parts(t)%xml%nodes(k)%parent) == trim(SLOTS(j))) slot = j
                end do
                if (slot > 0) then
                    if (xml_local(d%parts(t)%xml, k) == "srgbClr") then
                        d%theme_colors(slot) = hex(at(d, t, k, "val"))
                    else
                        d%theme_colors(slot) = hex(at(d, t, k, "lastClr"))
                    end if
                end if
            end select
        end do
    end subroutine read_theme

    integer function hex(s) result(c)
        character(*), intent(in) :: s
        integer :: ios
        c = -1
        if (len_trim(s) /= 6) return
        read (s, '(z6)', iostat=ios) c
        if (ios /= 0) c = -1
    end function hex

    integer function color_of(d, k, node, ph) result(c)
        !! The colour of a fill element (a:solidFill) or a colour element
        !! itself: sRGB, a scheme colour through the theme, with lumMod and
        !! lumOff applied; -1 for none. A theme style's phClr is ph.
        type(pptx_t), intent(in) :: d
        integer, intent(in) :: k, node
        integer, intent(in), optional :: ph
        integer :: e, m
        real :: lo
        character(len=:), allocatable :: v
        c = -1
        if (node <= 0) return
        select case (xml_local(d%parts(k)%xml, node))
        case ("srgbClr", "sysClr", "schemeClr", "prstClr")
            e = node
        case default
            e = d%parts(k)%xml%nodes(node)%first
        end select
        do while (e > 0)
            if (d%parts(k)%xml%nodes(e)%kind == XML_ELEMENT) exit
            e = d%parts(k)%xml%nodes(e)%next
        end do
        if (e <= 0) return
        select case (xml_local(d%parts(k)%xml, e))
        case ("srgbClr")
            c = hex(at(d, k, e, "val"))
        case ("sysClr")
            c = hex(at(d, k, e, "lastClr"))
        case ("prstClr")
            select case (at(d, k, e, "val"))
            case ("white"); c = int(z'FFFFFF')
            case ("red"); c = int(z'FF0000')
            case default; c = 0
            end select
        case ("schemeClr")
            v = at(d, k, e, "val")
            select case (v)
            case ("tx1"); c = slot_color(d, d%clr_map(1))
            case ("bg1"); c = slot_color(d, d%clr_map(2))
            case ("tx2"); c = slot_color(d, d%clr_map(3))
            case ("bg2"); c = slot_color(d, d%clr_map(4))
            case ("dk1"); c = d%theme_colors(1)
            case ("lt1"); c = d%theme_colors(2)
            case ("dk2"); c = d%theme_colors(3)
            case ("lt2"); c = d%theme_colors(4)
            case ("accent1"); c = d%theme_colors(5)
            case ("accent2"); c = d%theme_colors(6)
            case ("accent3"); c = d%theme_colors(7)
            case ("accent4"); c = d%theme_colors(8)
            case ("accent5"); c = d%theme_colors(9)
            case ("accent6"); c = d%theme_colors(10)
            case ("hlink"); c = d%theme_colors(11)
            case ("folHlink"); c = d%theme_colors(12)
            case ("phClr")
                c = 0
                if (present(ph)) c = ph
            end select
        case default
            return
        end select
        if (c < 0) return
        ! the transforms in their order: tint and shade in linear RGB, the
        ! others on hue, saturation and luminance (as Office applies them)
        m = d%parts(k)%xml%nodes(e)%first
        do while (m > 0)
            if (d%parts(k)%xml%nodes(m)%kind == XML_ELEMENT) then
                lo = real(num(at(d, k, m, "val"))) / 100000.0
                select case (xml_local(d%parts(k)%xml, m))
                case ("tint"); c = linear(c, lo, .true.)
                case ("shade"); c = linear(c, lo, .false.)
                case ("lumMod"); c = hsl(c, 1.0, 0.0, 1.0, 0.0, lo, 0.0)
                case ("lumOff"); c = hsl(c, 1.0, 0.0, 1.0, 0.0, 1.0, lo)
                case ("satMod"); c = hsl(c, 1.0, 0.0, lo, 0.0, 1.0, 0.0)
                case ("satOff"); c = hsl(c, 1.0, 0.0, 1.0, lo, 1.0, 0.0)
                case ("hueMod"); c = hsl(c, lo, 0.0, 1.0, 0.0, 1.0, 0.0)
                case ("hueOff"); c = hsl(c, 1.0, real(num(at(d, k, m, "val"))) / 21600000.0, 1.0, 0.0, 1.0, 0.0)
                case ("inv"); c = ieor(c, int(z'FFFFFF'))
                case ("gray"); c = hsl(c, 1.0, 0.0, 0.0, 0.0, 1.0, 0.0)
                case ("comp"); c = hsl(c, 1.0, 0.5, 1.0, 0.0, 1.0, 0.0)
                end select
            end if
            m = d%parts(k)%xml%nodes(m)%next
        end do
    end function color_of

    integer function alpha_of(d, k, node) result(a)
        !! The opacity of a fill element or colour element, in thousandths
        !! of a percent (a:alpha, 100000 opaque).
        type(pptx_t), intent(in) :: d
        integer, intent(in) :: k, node
        integer :: e, m
        a = 100000
        if (node <= 0) return
        select case (xml_local(d%parts(k)%xml, node))
        case ("srgbClr", "sysClr", "schemeClr", "prstClr", "scrgbClr", "hslClr")
            e = node
        case default
            e = d%parts(k)%xml%nodes(node)%first
            do while (e > 0)
                if (d%parts(k)%xml%nodes(e)%kind == XML_ELEMENT) exit
                e = d%parts(k)%xml%nodes(e)%next
            end do
        end select
        if (e <= 0) return
        m = child(d, k, e, "alpha")
        if (m > 0) a = max(0, min(100000, int(num(at(d, k, m, "val")))))
    end function alpha_of

    integer function linear(c, t, tint) result(r)
        !! A tint towards white (c' = 1 - (1 - c) t) or a shade towards black
        !! (c' = c t), each channel in linear light.
        integer, intent(in) :: c
        real, intent(in) :: t
        logical, intent(in) :: tint
        real :: v
        integer :: j, ch
        r = 0
        do j = 2, 0, -1
            v = real(iand(ishft(c, -8 * j), 255)) / 255.0
            if (v <= 0.04045) then
                v = v / 12.92
            else
                v = ((v + 0.055) / 1.055)**2.4
            end if
            if (tint) then
                v = 1.0 - (1.0 - v) * t
            else
                v = v * t
            end if
            v = max(0.0, min(1.0, v))
            if (v <= 0.0031308) then
                v = 12.92 * v
            else
                v = 1.055 * v**(1.0 / 2.4) - 0.055
            end if
            ch = nint(255.0 * v)
            r = ior(ishft(r, 8), ch)
        end do
    end function linear

    integer function slot_color(d, slot) result(c)
        type(pptx_t), intent(in) :: d
        character(*), intent(in) :: slot
        select case (trim(slot))
        case ("dk1"); c = d%theme_colors(1)
        case ("lt1"); c = d%theme_colors(2)
        case ("dk2"); c = d%theme_colors(3)
        case ("lt2"); c = d%theme_colors(4)
        case ("accent1"); c = d%theme_colors(5)
        case ("accent2"); c = d%theme_colors(6)
        case ("accent3"); c = d%theme_colors(7)
        case ("accent4"); c = d%theme_colors(8)
        case ("accent5"); c = d%theme_colors(9)
        case ("accent6"); c = d%theme_colors(10)
        case default; c = 0
        end select
    end function slot_color

    integer function hsl(c, hm, ho, sm, so, m, o) result(r)
        !! A colour's hue, saturation and luminance (HSL) each times its
        !! factor plus its offset (hue in turns), as DrawingML applies them.
        integer, intent(in) :: c
        real, intent(in) :: hm, ho, sm, so, m, o
        real :: rr, gg, bb, mx, mn, h, s, l, q, p
        rr = real(iand(ishft(c, -16), 255)) / 255.0
        gg = real(iand(ishft(c, -8), 255)) / 255.0
        bb = real(iand(c, 255)) / 255.0
        mx = max(rr, gg, bb)
        mn = min(rr, gg, bb)
        l = (mx + mn) / 2
        if (mx == mn) then
            h = 0
            s = 0
        else
            if (l > 0.5) then
                s = (mx - mn) / (2 - mx - mn)
            else
                s = (mx - mn) / (mx + mn)
            end if
            if (mx == rr) then
                h = (gg - bb) / (mx - mn) + merge(6.0, 0.0, gg < bb)
            else if (mx == gg) then
                h = (bb - rr) / (mx - mn) + 2
            else
                h = (rr - gg) / (mx - mn) + 4
            end if
            h = h / 6
        end if
        l = min(1.0, max(0.0, l * m + o))
        s = min(1.0, max(0.0, s * sm + so))
        h = modulo(h * hm + ho, 1.0)
        if (s == 0) then
            rr = l
            gg = l
            bb = l
        else
            if (l < 0.5) then
                q = l * (1 + s)
            else
                q = l + s - l * s
            end if
            p = 2 * l - q
            rr = hue(p, q, h + 1.0 / 3)
            gg = hue(p, q, h)
            bb = hue(p, q, h - 1.0 / 3)
        end if
        r = ishft(nint(rr * 255), 16) + ishft(nint(gg * 255), 8) + nint(bb * 255)
    contains
        real function hue(p, q, t0)
            real, intent(in) :: p, q, t0
            real :: t
            t = t0
            if (t < 0) t = t + 1
            if (t > 1) t = t - 1
            if (t < 1.0 / 6) then
                hue = p + (q - p) * 6 * t
            else if (t < 0.5) then
                hue = q
            else if (t < 2.0 / 3) then
                hue = p + (q - p) * (2.0 / 3 - t) * 6
            else
                hue = p
            end if
        end function hue
    end function hsl

    ! --- text styles ---------------------------------------------------------

    subroutine read_style(d, k, node, s)
        !! A list style (a:lstStyle, p:titleStyle, ...): its levels over s.
        type(pptx_t), intent(in) :: d
        integer, intent(in) :: k, node
        type(style9_t), intent(inout) :: s
        integer :: c, lv
        character(len=:), allocatable :: name
        if (node <= 0) return
        c = d%parts(k)%xml%nodes(node)%first
        do while (c > 0)
            if (d%parts(k)%xml%nodes(c)%kind == XML_ELEMENT) then
                name = xml_local(d%parts(k)%xml, c)
                ! lvl1pPr to lvl9pPr; .and. does not short-circuit, so the
                ! length decides before the letters are looked at
                lv = 0
                if (len(name) == 7) then
                    if (name(1:3) == "lvl" .and. name(5:7) == "pPr") lv = iachar(name(4:4)) - 48
                end if
                if (lv >= 1 .and. lv <= 9) then
                    call read_ppr(d, k, c, s%lvl(lv))
                else if (name == "defPPr") then
                    do lv = 1, 9
                        call read_ppr(d, k, c, s%lvl(lv))
                    end do
                end if
            end if
            c = d%parts(k)%xml%nodes(c)%next
        end do
    end subroutine read_style

    subroutine read_ppr(d, k, ppr, lv)
        !! A paragraph's properties (a:pPr, a:lvlNpPr) over level lv,
        !! with its default run properties.
        type(pptx_t), intent(in) :: d
        integer, intent(in) :: k, ppr
        type(level_t), intent(inout) :: lv
        integer :: c, e
        character(len=:), allocatable :: v
        if (ppr <= 0) return
        v = at(d, k, ppr, "algn")
        select case (v)
        case ("l"); lv%pp%align = ALIGN_LEFT
        case ("ctr"); lv%pp%align = ALIGN_CENTER
        case ("r"); lv%pp%align = ALIGN_RIGHT
        case ("just", "dist"); lv%pp%align = ALIGN_BOTH
        end select
        if (xml_has_attr(d%parts(k)%xml, ppr, "marL")) lv%pp%ind_left = nint(num(at(d, k, ppr, "marL")) / EMU_PER_TWIP)
        if (xml_has_attr(d%parts(k)%xml, ppr, "indent")) lv%pp%ind_first = nint(num(at(d, k, ppr, "indent")) / EMU_PER_TWIP)
        c = child(d, k, ppr, "tabLst")
        if (c > 0) then
            lv%pp%n_tabs = 0
            e = d%parts(k)%xml%nodes(c)%first
            do while (e > 0 .and. lv%pp%n_tabs < MAX_TABS)
                if (d%parts(k)%xml%nodes(e)%kind == XML_ELEMENT) then
                    lv%pp%n_tabs = lv%pp%n_tabs + 1
                    lv%pp%tab_pos(lv%pp%n_tabs) = nint(num(at(d, k, e, "pos")) / EMU_PER_TWIP)
                    select case (at(d, k, e, "algn"))
                    case ("ctr"); lv%pp%tab_kind(lv%pp%n_tabs) = TAB_CENTER
                    case ("r"); lv%pp%tab_kind(lv%pp%n_tabs) = TAB_RIGHT
                    case ("dec"); lv%pp%tab_kind(lv%pp%n_tabs) = TAB_DECIMAL
                    case default; lv%pp%tab_kind(lv%pp%n_tabs) = TAB_LEFT
                    end select
                end if
                e = d%parts(k)%xml%nodes(e)%next
            end do
        end if
        c = path(d, k, ppr, [character(8) :: "lnSpc", "spcPct"])
        if (c > 0) lv%line_pct = nint(num(at(d, k, c, "val")))
        c = path(d, k, ppr, [character(8) :: "lnSpc", "spcPts"])
        if (c > 0) then
            lv%pp%line = nint(num(at(d, k, c, "val")) / 5)
            lv%pp%line_rule = LINE_EXACT
            lv%line_pct = 0
        end if
        c = path(d, k, ppr, [character(8) :: "spcBef", "spcPts"])
        if (c > 0) lv%pp%space_before = nint(num(at(d, k, c, "val")) / 5)
        c = path(d, k, ppr, [character(8) :: "spcAft", "spcPts"])
        if (c > 0) lv%pp%space_after = nint(num(at(d, k, c, "val")) / 5)
        ! space as a share of the line: in percent of the font's size, set
        ! once the size is known (negative marks it)
        c = path(d, k, ppr, [character(8) :: "spcBef", "spcPct"])
        if (c > 0) lv%pp%space_before = -nint(num(at(d, k, c, "val")) / 1000)
        c = path(d, k, ppr, [character(8) :: "spcAft", "spcPct"])
        if (c > 0) lv%pp%space_after = -nint(num(at(d, k, c, "val")) / 1000)
        if (child(d, k, ppr, "buNone") > 0) then
            lv%bullet = .false.
            lv%no_bullet = .true.
        end if
        c = child(d, k, ppr, "buFont")
        if (c > 0) lv%bullet_font = at(d, k, c, "typeface")
        c = child(d, k, ppr, "buChar")
        if (c > 0) then
            lv%bullet = .true.
            lv%no_bullet = .false.
            lv%bullet_char = symbol_char(at(d, k, c, "char"), lv%bullet_font)
            lv%auto_scheme = ""
        end if
        c = child(d, k, ppr, "buAutoNum")
        if (c > 0) then
            lv%bullet = .true.
            lv%no_bullet = .false.
            lv%auto_scheme = at(d, k, c, "type")
            if (len_trim(lv%auto_scheme) == 0) lv%auto_scheme = "arabicPeriod"
            lv%auto_start = 1
            if (xml_has_attr(d%parts(k)%xml, c, "startAt")) lv%auto_start = nint(num(at(d, k, c, "startAt")))
            lv%bullet_char = auto_label(lv%auto_scheme, lv%auto_start)
        end if
        c = child(d, k, ppr, "buClr")
        if (c > 0) lv%bullet_color = color_of(d, k, c)
        c = child(d, k, ppr, "buSzPct")
        if (c > 0) then
            lv%bullet_size = real(num(at(d, k, c, "val"))) / 100000.0
            lv%bullet_pts = 0
        end if
        c = child(d, k, ppr, "buSzPts")
        if (c > 0) lv%bullet_pts = max(2, nint(num(at(d, k, c, "val")) / 50.0))
        if (child(d, k, ppr, "buSzTx") > 0) then
            lv%bullet_size = 1.0
            lv%bullet_pts = 0
        end if
        if (child(d, k, ppr, "buFontTx") > 0) lv%bullet_font = ""
        if (child(d, k, ppr, "buClrTx") > 0) lv%bullet_color = -1
        e = child(d, k, ppr, "defRPr")
        if (e > 0) call read_rpr(d, k, e, lv%rp)
    end subroutine read_ppr

    subroutine read_rpr(d, k, rpr, rp)
        !! Run properties (a:rPr, a:defRPr, a:endParaRPr) over rp.
        type(pptx_t), intent(in) :: d
        integer, intent(in) :: k, rpr
        type(rprops_t), intent(inout) :: rp
        character(len=:), allocatable :: v
        integer :: c
        type(gradient_t) :: g
        type(shadow_t) :: sh
        if (rpr <= 0) return
        if (xml_has_attr(d%parts(k)%xml, rpr, "sz")) rp%size = nint(num(at(d, k, rpr, "sz")) / 50)
        ! kerning from this size on, hundredths of a point (0 none)
        if (xml_has_attr(d%parts(k)%xml, rpr, "kern")) rp%kern = nint(num(at(d, k, rpr, "kern")) / 50)
        v = at(d, k, rpr, "b")
        if (len(v) > 0) rp%bold = merge(1, 0, v == "1" .or. v == "true")
        v = at(d, k, rpr, "i")
        if (len(v) > 0) rp%italic = merge(1, 0, v == "1" .or. v == "true")
        v = at(d, k, rpr, "u")
        if (len(v) > 0) rp%underline = merge(0, 1, v == "none")
        v = at(d, k, rpr, "strike")
        if (len(v) > 0) rp%strike = merge(0, 1, v == "noStrike")
        v = at(d, k, rpr, "cap")
        if (len(v) > 0) then
            rp%caps = merge(1, 0, v == "all")
            rp%small_caps = merge(1, 0, v == "small")
        end if
        v = at(d, k, rpr, "baseline")
        if (len(v) > 0) then
            if (num(v) > 0) then
                rp%valign = VALIGN_SUPER
            else if (num(v) < 0) then
                rp%valign = VALIGN_SUB
            else
                rp%valign = VALIGN_BASE
            end if
        end if
        if (xml_has_attr(d%parts(k)%xml, rpr, "spc")) rp%spacing = nint(num(at(d, k, rpr, "spc")) / 5)
        ! the text's language, for spelling and hyphenation
        v = at(d, k, rpr, "lang")
        if (len(v) > 0) rp%lang = v
        ! a text shadow; an empty effect list removes an inherited one
        c = child(d, k, rpr, "effectLst")
        if (c > 0) then
            sh = shadow_of(d, k, c)
            rp%shadow = sh%color
            rp%shadow_alpha = sh%alpha
            rp%shadow_dx = nint(100.0 * sh%dist * cos(sh%dir * acos(-1.0) / 180.0))
            rp%shadow_dy = nint(100.0 * sh%dist * sin(sh%dir * acos(-1.0) / 180.0))
            rp%shadow_blur = nint(100.0 * sh%blur)
        end if
        c = child(d, k, rpr, "latin")
        if (c > 0) then
            v = at(d, k, c, "typeface")
            select case (v)
            case ("+mj-lt")
                rp%font = d%major_font
            case ("+mn-lt")
                rp%font = d%minor_font
            case default
                if (len(v) > 0) rp%font = v
            end select
        end if
        c = child(d, k, rpr, "solidFill")
        if (c > 0) rp%color = color_of(d, k, c)
        ! gradient text in its stops' mean colour
        c = child(d, k, rpr, "gradFill")
        if (c > 0) then
            g = gradient_of(d, k, c, -1)
            if (size(g%colours) > 0) rp%color = mean_colour(g%colours)
        end if
        ! a hyperlink: underlined, in the theme's hyperlink colour unless
        ! it asks for the text's (ahyp:hlinkClr val="tx")
        c = child(d, k, rpr, "hlinkClick")
        if (c > 0) then
            rp%underline = 1
            c = path(d, k, c, [character(8) :: "extLst", "ext", "hlinkClr"])
            if (c == 0) then
                rp%color = d%theme_colors(11)
            else if (at(d, k, c, "val") /= "tx") then
                rp%color = d%theme_colors(11)
            end if
        end if
        c = child(d, k, rpr, "highlight")
        if (c > 0) rp%highlight = color_of(d, k, c)
    end subroutine read_rpr

    ! --- slides --------------------------------------------------------------

    function symbol_text(text, font, latin) result(t)
        !! Text in a symbol font with each character of the font's private
        !! use area (U+F000 to U+F0FF) as the sign it shows; in the run's
        !! own font (latin) its characters below U+0100 too, but spaces.
        character(*), intent(in) :: text, font
        logical, intent(in), optional :: latin
        character(len=:), allocatable :: t
        integer :: j, n
        logical :: all_signs
        all_signs = .false.
        if (present(latin)) all_signs = latin
        t = text
        select case (font)
        case ("Wingdings", "Wingdings 2", "Wingdings 3", "Symbol")
        case default
            return
        end select
        t = ""
        j = 1
        do while (j <= len(text))
            n = 1
            if (iachar(text(j:j)) >= 240) then
                n = 4
            else if (iachar(text(j:j)) >= 224) then
                n = 3
            else if (iachar(text(j:j)) >= 192) then
                n = 2
            end if
            n = min(n, len(text) - j + 1)
            if (n == 3 .and. text(j:j) == achar(239)) then
                ! U+F000 to U+F0FF: EF 80 80 to EF 83 BF
                if (iachar(text(j + 1:j + 1)) >= 128 .and. iachar(text(j + 1:j + 1)) <= 131) then
                    t = t // symbol_char(text(j:j + 2), font)
                    j = j + 3
                    cycle
                end if
            end if
            ! U+0021 to U+00FF: one byte, or C2 or C3 and one more
            if (all_signs .and. ((n == 1 .and. text(j:j) > " ") .or. (n == 2 .and. &
                (text(j:j) == achar(194) .or. text(j:j) == achar(195))))) then
                t = t // symbol_char(text(j:j + n - 1), font)
                j = j + n
                cycle
            end if
            t = t // text(j:j + n - 1)
            j = j + n
        end do
    end function symbol_text

    function symbol_char(c, font) result(t)
        !! A bullet character of a symbol font (Wingdings 1 to 3, Symbol) as
        !! the Unicode character it shows: its code given as a character
        !! below 256 or in the private use area from U+F000. Wingdings 2 and
        !! 3 signs with no glyph in common fonts become the nearest that has.
        character(*), intent(in) :: c, font
        character(len=:), allocatable :: t
        integer :: cp
        t = c
        if (len(c) == 0) return
        cp = iachar(c(1:1))
        if (cp >= 224 .and. len(c) >= 3) then
            cp = iand(cp, 15) * 4096 + iand(iachar(c(2:2)), 63) * 64 + iand(iachar(c(3:3)), 63)
        else if (cp >= 192 .and. len(c) >= 2) then
            cp = iand(cp, 31) * 64 + iand(iachar(c(2:2)), 63)
        end if
        if (cp >= 61440 .and. cp < 61696) cp = cp - 61440
        if (cp >= 256) return
        select case (font)
        case ("Wingdings")
            ! its arrows as Unicode's wide-headed barb arrows (Noto Sans
            ! Symbols 2 draws them as Wingdings does), else its bullets
            select case (cp)
            case (223); t = utf8_encode(int(z'1F868'))
            case (224); t = utf8_encode(int(z'1F86A'))
            case (225); t = utf8_encode(int(z'1F869'))
            case (226); t = utf8_encode(int(z'1F86B'))
            case (227); t = utf8_encode(int(z'1F86C'))
            case (228); t = utf8_encode(int(z'1F86D'))
            case (229); t = utf8_encode(int(z'1F86F'))
            case (230); t = utf8_encode(int(z'1F86E'))
            case (231); t = utf8_encode(int(z'1F878'))
            case (232); t = utf8_encode(int(z'1F87A'))
            case (233); t = utf8_encode(int(z'1F879'))
            case (234); t = utf8_encode(int(z'1F87B'))
            case (235); t = utf8_encode(int(z'1F87C'))
            case (236); t = utf8_encode(int(z'1F87D'))
            case (237); t = utf8_encode(int(z'1F87F'))
            case (238); t = utf8_encode(int(z'1F87E'))
            case (239); t = utf8_encode(8678)
            case (240); t = utf8_encode(8680)
            case (241); t = utf8_encode(8679)
            case (242); t = utf8_encode(8681)
            case (252); t = utf8_encode(10004)
            case default; t = bullet(utf8_encode(cp + 61440))
            end select
        case ("Wingdings 2")
            select case (cp)
            case (80); t = utf8_encode(10003)
            case (82); t = utf8_encode(9745)
            case (83); t = utf8_encode(9746)
            case (149); t = utf8_encode(8226)
            case (150:152); t = utf8_encode(9679)
            case (159, 161, 190); t = utf8_encode(9724)
            case (160); t = utf8_encode(9632)
            case (174); t = utf8_encode(9670)
            case (175); t = utf8_encode(9671)
            case (184); t = utf8_encode(9674)
            case (234); t = utf8_encode(9733)
            case default; t = utf8_encode(9679)
            end select
        case ("Wingdings 3")
            select case (cp)
            case (102); t = utf8_encode(8592)
            case (103); t = utf8_encode(8594)
            case (104); t = utf8_encode(8593)
            case (105); t = utf8_encode(8595)
            case (112, 129); t = utf8_encode(9650)
            case (113, 130); t = utf8_encode(9660)
            case (114); t = utf8_encode(9651)
            case (115); t = utf8_encode(9661)
            case (116); t = utf8_encode(9668)
            case (118); t = utf8_encode(9665)
            case (119); t = utf8_encode(9655)
            case (124:126, 128); t = utf8_encode(9656)
            case (131); t = utf8_encode(9664)
            case (132); t = utf8_encode(9654)
            case default; t = utf8_encode(9658)
            end select
        case ("Symbol")
            t = symbol_unicode(c)
        end select
    end function symbol_char

    subroutine note_font(d, family)
        !! A font the presentation uses, with what PowerPoint draws when it
        !! is not installed (Arial).
        type(pptx_t), intent(inout) :: d
        character(*), intent(in) :: family
        integer :: j
        if (len_trim(family) == 0) return
        if (.not. allocated(d%font_names)) allocate (d%font_names(0), d%font_alts(0), d%font_classes(0), &
            d%font_sigs(0), d%font_panose(0))
        do j = 1, size(d%font_names)
            if (trim(d%font_names(j)) == family) return
        end do
        d%font_names = [character(len=64) :: d%font_names, family]
        d%font_alts = [character(len=64) :: d%font_alts, "Arial"]
        d%font_classes = [character(len=64) :: d%font_classes, "auto"]
        d%font_sigs = [d%font_sigs, .false.]
        d%font_panose = [d%font_panose, .false.]
    end subroutine note_font

    subroutine read_slide(d, s, defaults)
        !! Slide part s with its layout and master: its shapes in order.
        type(pptx_t), intent(inout) :: d
        integer, intent(in) :: s
        type(style9_t), intent(in) :: defaults
        integer :: layout, master, tree, first
        type(slide_t) :: sl
        type(status_t) :: st
        type(slide_t), allocatable :: grown(:)
        layout = part_of(d, target(d, s, "", REL_LAYOUT), st)
        master = 0
        if (layout > 0) master = part_of(d, target(d, layout, "", REL_MASTER), st)
        if (master > 0) then
            call read_theme(d, master)
            call colour_map(d, master)
        end if
        d%slide_number = size(d%slides) + 1
        allocate (sl%shapes(0))
        call background_fill(d, s, layout, master, sl%background, sl%background_gradient, sl%background_image)
        sl%hidden = at(d, s, d%parts(s)%xml%root, "show") == "0"
        ! the master's and the layout's own shapes (not placeholders) first
        if (master > 0 .and. layout > 0) then
            if (at(d, layout, d%parts(layout)%xml%root, "showMasterSp") /= "0") then
                tree = path(d, master, d%parts(master)%xml%root, [character(8) :: "cSld", "spTree"])
                call shapes_of(d, master, tree, sl%shapes, layout, master, defaults, .true., &
                    [0.0d0, 0.0d0, 1.0d0, 1.0d0])
            end if
        end if
        if (layout > 0) then
            tree = path(d, layout, d%parts(layout)%xml%root, [character(8) :: "cSld", "spTree"])
            call shapes_of(d, layout, tree, sl%shapes, layout, master, defaults, .true., [0.0d0, 0.0d0, 1.0d0, 1.0d0])
        end if
        tree = path(d, s, d%parts(s)%xml%root, [character(8) :: "cSld", "spTree"])
        first = d%n_shapes + 1
        call shapes_of(d, s, tree, sl%shapes, layout, master, defaults, .false., [0.0d0, 0.0d0, 1.0d0, 1.0d0])
        call read_builds(d, s, first, sl)
        call media_autoplay()
        call read_transition()
        call read_notes()
        allocate (grown(size(d%slides) + 1))
        grown(1:size(d%slides)) = d%slides
        grown(size(grown)) = sl
        call move_alloc(grown, d%slides)
    contains
        subroutine media_autoplay()
            !! Videos and sounds the slide starts by itself: a playFrom
            !! command not of a click effect, in a group the slide's start
            !! sets off (onBegin).
            integer :: j, up, spid, q, n
            character(len=:), allocatable :: kind
            logical :: on_begin
            do j = 1, size(d%parts(s)%xml%nodes)
                if (d%parts(s)%xml%nodes(j)%kind /= XML_ELEMENT) cycle
                if (xml_local(d%parts(s)%xml, j) /= "cmd") cycle
                if (index(at(d, s, j, "cmd"), "playFrom") /= 1) cycle
                q = path(d, s, j, [character(8) :: "cBhvr", "tgtEl", "spTgt"])
                if (q <= 0) cycle
                spid = nint(num(at(d, s, q, "spid")))
                kind = ""
                on_begin = .false.
                up = d%parts(s)%xml%nodes(j)%parent
                do while (up > 0)
                    if (xml_local(d%parts(s)%xml, up) == "cTn") then
                        if (len(kind) == 0) kind = at(d, s, up, "nodeType")
                        q = child(d, s, up, "stCondLst")
                        if (q > 0) q = d%parts(s)%xml%nodes(q)%first
                        do while (q > 0)
                            if (d%parts(s)%xml%nodes(q)%kind == XML_ELEMENT) then
                                if (at(d, s, q, "evt") == "onBegin") on_begin = .true.
                            end if
                            q = d%parts(s)%xml%nodes(q)%next
                        end do
                    end if
                    up = d%parts(s)%xml%nodes(up)%parent
                end do
                if (kind == "clickEffect" .or. .not. on_begin) cycle
                do n = first, d%n_shapes
                    if (d%shapes(n)%id == spid .and. allocated(d%shapes(n)%media)) d%shapes(n)%autoplay = .true.
                end do
            end do
        end subroutine media_autoplay

        subroutine read_transition()
            !! p:transition, also inside mc:AlternateContent: its effect and
            !! duration (p14:dur, else its speed).
            integer :: e, c, t
            t = 0
            e = d%parts(s)%xml%nodes(d%parts(s)%xml%root)%first
            do while (e > 0 .and. t == 0)
                if (d%parts(s)%xml%nodes(e)%kind == XML_ELEMENT) then
                    select case (xml_local(d%parts(s)%xml, e))
                    case ("transition")
                        t = e
                    case ("AlternateContent")
                        ! the newer transition (p14, p159) where it is given
                        c = path(d, s, e, [character(12) :: "Choice", "transition"])
                        if (c == 0) c = path(d, s, e, [character(12) :: "Fallback", "transition"])
                        t = c
                    end select
                end if
                e = d%parts(s)%xml%nodes(e)%next
            end do
            if (t == 0) return
            sl%transition = "cut"
            c = d%parts(s)%xml%nodes(t)%first
            do while (c > 0)
                if (d%parts(s)%xml%nodes(c)%kind == XML_ELEMENT) then
                    if (xml_local(d%parts(s)%xml, c) /= "sndAc" .and. xml_local(d%parts(s)%xml, c) /= "extLst") then
                        sl%transition = xml_local(d%parts(s)%xml, c)
                        exit
                    end if
                end if
                c = d%parts(s)%xml%nodes(c)%next
            end do
            if (len(at(d, s, t, "advTm")) > 0) sl%advance_ms = nint(num(at(d, s, t, "advTm")))
            if (c > 0) then
                sl%transition_dir = at(d, s, c, "dir")
                if (len_trim(sl%transition_dir) == 0) sl%transition_dir = at(d, s, c, "orient")
                ! split: its orientation and whether it opens or closes
                if (sl%transition == "split") sl%transition_dir = trim(at(d, s, c, "orient")) // "-" // &
                    trim(at(d, s, c, "dir"))
                sl%through_black = at(d, s, c, "thruBlk") == "1" .or. at(d, s, c, "thruBlk") == "true"
            end if
            select case (at(d, s, t, "spd"))
            case ("slow"); sl%transition_ms = 1000
            case ("med"); sl%transition_ms = 750
            case default; sl%transition_ms = 500
            end select
            if (len(at(d, s, t, "p14:dur")) > 0) sl%transition_ms = nint(num(at(d, s, t, "p14:dur")))
        end subroutine read_transition

        subroutine read_notes()
            !! The text of the notes page's body placeholder as the slide's
            !! notes.
            integer :: np, tree, e, ph
            type(shape_t) :: holder
            type(status_t) :: st2
            allocate (sl%notes(0))
            np = part_of(d, target(d, s, "", REL_NOTES), st2)
            if (np <= 0) return
            tree = path(d, np, d%parts(np)%xml%root, [character(8) :: "cSld", "spTree"])
            if (tree <= 0) return
            e = d%parts(np)%xml%nodes(tree)%first
            do while (e > 0)
                if (d%parts(np)%xml%nodes(e)%kind == XML_ELEMENT) then
                    ph = path(d, np, e, [character(8) :: "nvSpPr", "nvPr", "ph"])
                    if (ph > 0) then
                        if (at(d, np, ph, "type") == "body" .and. child(d, np, e, "txBody") > 0) then
                            allocate (holder%blocks(0))
                            call paragraphs(d, np, child(d, np, e, "txBody"), defaults, holder)
                            sl%notes = holder%blocks
                            return
                        end if
                    end if
                end if
                e = d%parts(np)%xml%nodes(e)%next
            end do
        end subroutine read_notes
    end subroutine read_slide

    subroutine colour_map(d, master)
        !! The master's p:clrMap: which theme colours tx1, bg1, tx2, bg2 are.
        type(pptx_t), intent(inout) :: d
        integer, intent(in) :: master
        integer :: m
        m = child(d, master, d%parts(master)%xml%root, "clrMap")
        if (m <= 0) return
        if (len(at(d, master, m, "tx1")) > 0) d%clr_map(1) = at(d, master, m, "tx1")
        if (len(at(d, master, m, "bg1")) > 0) d%clr_map(2) = at(d, master, m, "bg1")
        if (len(at(d, master, m, "tx2")) > 0) d%clr_map(3) = at(d, master, m, "tx2")
        if (len(at(d, master, m, "bg2")) > 0) d%clr_map(4) = at(d, master, m, "bg2")
    end subroutine colour_map

    subroutine background_fill(d, s, layout, master, c, g, image)
        !! The first background of the slide, its layout or master: a colour
        !! c, a gradient g (c its mean colour) or a picture (its part name),
        !! given in place or as a theme background style (bgRef).
        type(pptx_t), intent(in) :: d
        integer, intent(in) :: s, layout, master
        integer, intent(out) :: c
        type(gradient_t), intent(out) :: g
        character(len=:), allocatable, intent(out) :: image
        integer :: parts(3), j, bg, f, ph
        c = int(z'FFFFFF')
        image = ""
        parts = [s, layout, master]
        do j = 1, 3
            if (parts(j) <= 0) cycle
            bg = path(d, parts(j), d%parts(parts(j))%xml%root, [character(8) :: "cSld", "bg"])
            if (bg <= 0) cycle
            f = child(d, parts(j), bg, "bgPr")
            if (f > 0) then
                call fill_of(d, parts(j), f, -1, c, g, image)
                if (c >= 0 .or. len(image) > 0) return
                c = int(z'FFFFFF')
            end if
            f = child(d, parts(j), bg, "bgRef")
            if (f > 0) then
                ph = color_of(d, parts(j), f)
                c = ph
                ! idx 1001 on: the theme's background styles
                if (num(at(d, parts(j), f, "idx")) > 1000) call style_fill(d, "bgFillStyleLst", &
                    int(num(at(d, parts(j), f, "idx"))) - 1000, ph, c, g, image)
                if (c >= 0 .or. len(image) > 0) return
                c = int(z'FFFFFF')
            end if
        end do
    end subroutine background_fill

    type(shadow_t) function shadow_of(d, k, lst, ph) result(sh)
        !! The outer shadow (a:outerShdw) of effect list `lst`, none without
        !! one; a theme style's phClr is ph.
        type(pptx_t), intent(in) :: d
        integer, intent(in) :: k, lst
        integer, intent(in), optional :: ph
        integer :: e
        sh = shadow_t()
        e = child(d, k, lst, "outerShdw")
        if (e <= 0) return
        sh%color = color_of(d, k, e, ph)
        sh%alpha = alpha_of(d, k, e)
        sh%blur = real(num(at(d, k, e, "blurRad"))) / 12700.0
        sh%dist = real(num(at(d, k, e, "dist"))) / 12700.0
        sh%dir = real(num(at(d, k, e, "dir"))) / 60000.0
        if (xml_has_attr(d%parts(k)%xml, e, "sx")) sh%sx = real(num(at(d, k, e, "sx"))) / 100000.0
        if (xml_has_attr(d%parts(k)%xml, e, "sy")) sh%sy = real(num(at(d, k, e, "sy"))) / 100000.0
    end function shadow_of

    subroutine style_effects(d, n, ph, s)
        !! The effects of the n-th effect style of the theme on s, its phClr ph.
        type(pptx_t), intent(in) :: d
        integer, intent(in) :: n, ph
        type(shape_t), intent(inout) :: s
        integer :: t, lst, e, j
        t = d%theme_part
        if (t <= 0 .or. n <= 0) return
        lst = path(d, t, d%parts(t)%xml%root, [character(14) :: "themeElements", "fmtScheme", "effectStyleLst"])
        if (lst <= 0) return
        e = d%parts(t)%xml%nodes(lst)%first
        j = 0
        do while (e > 0)
            if (d%parts(t)%xml%nodes(e)%kind == XML_ELEMENT) then
                j = j + 1
                if (j == n) then
                    if (child(d, t, e, "effectLst") > 0) call effects_of(d, t, child(d, t, e, "effectLst"), ph, s)
                    return
                end if
            end if
            e = d%parts(t)%xml%nodes(e)%next
        end do
    end subroutine style_effects

    subroutine bevel_of(d, k, b, s)
        !! A top bevel element b: its kind (circle unless given) and width
        !! (6 points unless given).
        type(pptx_t), intent(in) :: d
        integer, intent(in) :: k, b
        type(shape_t), intent(inout) :: s
        s%bevel = "circle"
        if (len(at(d, k, b, "prst")) > 0) s%bevel = at(d, k, b, "prst")
        s%bevel_w = 76200
        if (xml_has_attr(d%parts(k)%xml, b, "w")) s%bevel_w = int(num(at(d, k, b, "w")), int64)
    end subroutine bevel_of

    subroutine style_bevel(d, n, s)
        !! The top bevel of the n-th effect style of the theme.
        type(pptx_t), intent(in) :: d
        integer, intent(in) :: n
        type(shape_t), intent(inout) :: s
        integer :: t, lst, e, j, b
        t = d%theme_part
        if (t <= 0 .or. n <= 0) return
        lst = path(d, t, d%parts(t)%xml%root, [character(14) :: "themeElements", "fmtScheme", "effectStyleLst"])
        if (lst <= 0) return
        e = d%parts(t)%xml%nodes(lst)%first
        j = 0
        do while (e > 0)
            if (d%parts(t)%xml%nodes(e)%kind == XML_ELEMENT) then
                j = j + 1
                if (j == n) then
                    b = path(d, t, e, [character(8) :: "sp3d", "bevelT"])
                    if (b > 0) call bevel_of(d, t, b, s)
                    return
                end if
            end if
            e = d%parts(t)%xml%nodes(e)%next
        end do
    end subroutine style_bevel

    subroutine effects_of(d, k, lst, ph, s)
        !! Effect list `lst` of part k on s: its outer shadow, glow, soft
        !! edges and reflection; a theme style's phClr is ph (-1 none).
        type(pptx_t), intent(in) :: d
        integer, intent(in) :: k, lst, ph
        type(shape_t), intent(inout) :: s
        integer :: e
        if (ph >= 0) then
            s%shadow = shadow_of(d, k, lst, ph)
        else
            s%shadow = shadow_of(d, k, lst)
        end if
        e = child(d, k, lst, "glow")
        if (e > 0) then
            if (ph >= 0) then
                s%glow = color_of(d, k, e, ph)
            else
                s%glow = color_of(d, k, e)
            end if
            s%glow_alpha = alpha_of(d, k, e)
            s%glow_radius = real(num(at(d, k, e, "rad"))) / 12700.0
        end if
        e = child(d, k, lst, "softEdge")
        if (e > 0) s%soft_edge = real(num(at(d, k, e, "rad"))) / 12700.0
        e = child(d, k, lst, "reflection")
        if (e > 0) then
            s%reflect_start = 1.0
            s%reflect_stop = 0.0
            s%reflect_end = 1.0
            if (xml_has_attr(d%parts(k)%xml, e, "stA")) s%reflect_start = real(num(at(d, k, e, "stA"))) / 100000.0
            if (xml_has_attr(d%parts(k)%xml, e, "endA")) s%reflect_stop = real(num(at(d, k, e, "endA"))) / 100000.0
            if (xml_has_attr(d%parts(k)%xml, e, "endPos")) s%reflect_end = real(num(at(d, k, e, "endPos"))) / 100000.0
            s%reflect_dist = real(num(at(d, k, e, "dist"))) / 12700.0
        end if
    end subroutine effects_of

    subroutine style_fill(d, list, n, ph, c, g, image)
        !! The n-th fill of a theme's style list (fillStyleLst or
        !! bgFillStyleLst), its phClr the colour ph.
        type(pptx_t), intent(in) :: d
        character(*), intent(in) :: list
        integer, intent(in) :: n, ph
        integer, intent(inout) :: c
        type(gradient_t), intent(inout) :: g
        character(len=:), allocatable, intent(inout) :: image
        integer :: t, lst, e, j
        t = d%theme_part
        if (t <= 0 .or. n <= 0) return
        lst = path(d, t, d%parts(t)%xml%root, [character(14) :: "themeElements", "fmtScheme", list])
        if (lst <= 0) return
        e = d%parts(t)%xml%nodes(lst)%first
        j = 0
        do while (e > 0)
            if (d%parts(t)%xml%nodes(e)%kind == XML_ELEMENT) then
                j = j + 1
                if (j == n) then
                    ! a container holding just this fill
                    call fill_of(d, t, lst, ph, c, g, image, only=e)
                    return
                end if
            end if
            e = d%parts(t)%xml%nodes(e)%next
        end do
    end subroutine style_fill

    subroutine fill_of(d, k, props, ph, c, g, image, only)
        !! The fill among props' children (or the element `only`): solid,
        !! gradient (c its mean colour) or picture; c is -1 for none and
        !! left as it was when props holds no fill.
        type(pptx_t), intent(in) :: d
        integer, intent(in) :: k, props, ph
        integer, intent(inout) :: c
        type(gradient_t), intent(inout) :: g
        character(len=:), allocatable, intent(inout) :: image
        integer, intent(in), optional :: only
        integer :: e, blip
        e = d%parts(k)%xml%nodes(props)%first
        if (present(only)) e = only
        do while (e > 0)
            if (d%parts(k)%xml%nodes(e)%kind == XML_ELEMENT) then
                select case (xml_local(d%parts(k)%xml, e))
                case ("solidFill")
                    c = color_of(d, k, e, ph)
                    return
                case ("noFill")
                    c = -1
                    return
                case ("gradFill")
                    g = gradient_of(d, k, e, ph)
                    if (size(g%colours) > 0) c = mean_colour(g%colours)
                    return
                case ("blipFill")
                    blip = child(d, k, e, "blip")
                    if (blip > 0) image = target(d, k, at(d, k, blip, "r:embed"))
                    return
                end select
            end if
            if (present(only)) return
            e = d%parts(k)%xml%nodes(e)%next
        end do
    end subroutine fill_of

    function gradient_of(d, k, gf, ph) result(g)
        !! A gradient fill (a:gradFill): its stops in order of position and
        !! its direction, a linear angle or the centre of a path gradient.
        type(pptx_t), intent(in) :: d
        integer, intent(in) :: k, gf, ph
        type(gradient_t) :: g
        integer :: lst, e, j, c
        integer, allocatable :: stop_alphas(:)
        real :: p
        allocate (g%colours(0), g%at(0), stop_alphas(0))
        lst = child(d, k, gf, "gsLst")
        if (lst <= 0) return
        e = d%parts(k)%xml%nodes(lst)%first
        do while (e > 0)
            if (d%parts(k)%xml%nodes(e)%kind == XML_ELEMENT) then
                if (xml_local(d%parts(k)%xml, e) == "gs") then
                    g%colours = [g%colours, color_of(d, k, e, ph)]
                    stop_alphas = [stop_alphas, alpha_of(d, k, e)]
                    g%at = [g%at, real(num(at(d, k, e, "pos"))) / 100000.0]
                end if
            end if
            e = d%parts(k)%xml%nodes(e)%next
        end do
        ! the stops by position
        do j = 2, size(g%at)
            e = j
            do while (e > 1)
                if (g%at(e - 1) <= g%at(e)) exit
                p = g%at(e); g%at(e) = g%at(e - 1); g%at(e - 1) = p
                c = g%colours(e); g%colours(e) = g%colours(e - 1); g%colours(e - 1) = c
                c = stop_alphas(e); stop_alphas(e) = stop_alphas(e - 1); stop_alphas(e - 1) = c
                e = e - 1
            end do
        end do
        if (any(stop_alphas < 100000)) g%alphas = stop_alphas
        e = child(d, k, gf, "lin")
        if (e > 0) then
            g%angle = real(num(at(d, k, e, "ang"))) / 60000.0
            g%scaled = any(at(d, k, e, "scaled") == ["1   ", "true"])
        end if
        e = child(d, k, gf, "path")
        if (e > 0) then
            ! from the focus rectangle's centre outwards
            g%radial = .true.
            j = child(d, k, e, "fillToRect")
            if (j > 0) g%centre = [(1.0 + real(num(at(d, k, j, "l")) - num(at(d, k, j, "r"))) / 100000.0) / 2, &
                (1.0 + real(num(at(d, k, j, "t")) - num(at(d, k, j, "b"))) / 100000.0) / 2]
        end if
    end function gradient_of

    recursive function math_plain(mt, k) result(t)
        !! The plain text of node k of an equation tree.
        type(math_t), intent(in) :: mt
        integer, intent(in) :: k
        character(len=:), allocatable :: t
        integer :: j
        t = ""
        if (mt%nodes(k)%kind == M_TEXT) then
            t = mt%nodes(k)%text
            return
        end if
        do j = 1, size(mt%nodes(k)%kids)
            t = t // math_plain(mt, mt%nodes(k)%kids(j))
        end do
    end function math_plain

    integer function mean_colour(cs) result(c)
        !! The channel-wise mean of colours.
        integer, intent(in) :: cs(:)
        integer :: j, ch
        real :: v
        c = 0
        do j = 2, 0, -1
            v = 0.0
            do ch = 1, size(cs)
                v = v + real(iand(ishft(max(cs(ch), 0), -8 * j), 255))
            end do
            c = ior(ishft(c, 8), nint(v / size(cs)))
        end do
    end function mean_colour

    recursive subroutine shapes_of(d, k, tree, list, layout, master, defaults, decoration, tf)
        !! The shapes of a shape tree (or group) of part k appended to list;
        !! on masters and layouts (`decoration`) only those that are no
        !! placeholders. tf maps child coordinates: offset x, y and scale.
        type(pptx_t), intent(inout) :: d
        integer, intent(in) :: k, tree, layout, master
        integer, allocatable, intent(inout) :: list(:)
        type(style9_t), intent(in) :: defaults
        logical, intent(in) :: decoration
        real(8), intent(in) :: tf(4)
        integer :: c, ph, sh, x, off, ext, choff, chext
        real(8) :: g(4)
        character(len=:), allocatable :: local
        if (tree <= 0) return
        c = d%parts(k)%xml%nodes(tree)%first
        do while (c > 0)
            if (d%parts(k)%xml%nodes(c)%kind == XML_ELEMENT) then
                local = xml_local(d%parts(k)%xml, c)
                select case (local)
                case ("sp", "cxnSp", "pic")
                    ph = placeholder(d, k, c)
                    if (.not. (decoration .and. ph > 0)) then
                        sh = shape(d, k, c, layout, master, defaults, tf)
                        if (sh > 0) list = [list, sh]
                    end if
                case ("graphicFrame")
                    sh = chart_frame(d, k, c, tf)
                    if (sh == 0) sh = table_frame(d, k, c, tf, defaults)
                    ! an embedded object: the picture of it PowerPoint keeps
                    x = path(d, k, c, [character(12) :: "graphic", "graphicData", "oleObj", "pic"])
                    if (sh == 0 .and. x > 0) sh = shape(d, k, x, layout, master, defaults, tf)
                    if (sh > 0) then
                        list = [list, sh]
                    else
                        call diagram_shapes(d, k, c, list, layout, master, defaults, tf)
                    end if
                case ("grpSp")
                    x = path(d, k, c, [character(8) :: "grpSpPr", "xfrm"])
                    g = tf
                    if (x > 0) then
                        off = child(d, k, x, "off")
                        ext = child(d, k, x, "ext")
                        choff = child(d, k, x, "chOff")
                        chext = child(d, k, x, "chExt")
                        if (off > 0 .and. ext > 0 .and. choff > 0 .and. chext > 0) then
                            ! child point p maps to off + (p - chOff) * ext / chExt
                            g(3) = tf(3) * num(at(d, k, ext, "cx")) / max(1.0d0, num(at(d, k, chext, "cx")))
                            g(4) = tf(4) * num(at(d, k, ext, "cy")) / max(1.0d0, num(at(d, k, chext, "cy")))
                            g(1) = tf(1) + tf(3) * num(at(d, k, off, "x")) - g(3) * num(at(d, k, choff, "x"))
                            g(2) = tf(2) + tf(4) * num(at(d, k, off, "y")) - g(4) * num(at(d, k, choff, "y"))
                        end if
                    end if
                    call shapes_of(d, k, c, list, layout, master, defaults, decoration, g)
                case ("AlternateContent")
                    ! the choice when it holds shapes read here, else the
                    ! fallback (a picture of ink, say, for a p14 content part)
                    x = alternative(d, k, c)
                    if (x > 0) call shapes_of(d, k, x, list, layout, master, defaults, decoration, tf)
                end select
            end if
            c = d%parts(k)%xml%nodes(c)%next
        end do
    end subroutine shapes_of

    recursive subroutine diagram_shapes(d, k, gf, list, layout, master, defaults, tf)
        !! The shapes of a SmartArt diagram in graphic frame gf of part k: the
        !! drawing PowerPoint keeps beside the diagram's data holds them as
        !! ordinary shapes in the frame's coordinates.
        type(pptx_t), intent(inout) :: d
        integer, intent(in) :: k, gf, layout, master
        integer, allocatable, intent(inout) :: list(:)
        type(style9_t), intent(in) :: defaults
        real(8), intent(in) :: tf(4)
        type(status_t) :: st
        character(len=:), allocatable :: rid
        integer :: ids, dm, kd, tree, x, j
        real(8) :: g(4)
        ids = path(d, k, gf, [character(12) :: "graphic", "graphicData", "relIds"])
        x = xfrm(d, k, gf)
        if (ids == 0 .or. x == 0) return
        dm = part_of(d, target(d, k, at(d, k, ids, "r:dm")), st)
        if (dm == 0) return
        ! the data model names its drawing by a relationship of the slide
        rid = ""
        do j = 1, size(d%parts(dm)%xml%nodes)
            if (d%parts(dm)%xml%nodes(j)%kind /= XML_ELEMENT) cycle
            if (xml_local(d%parts(dm)%xml, j) /= "dataModelExt") cycle
            rid = at(d, dm, j, "relId")
            exit
        end do
        if (len(rid) == 0) return
        kd = part_of(d, target(d, k, rid), st)
        if (kd == 0) return
        tree = child(d, kd, d%parts(kd)%xml%root, "spTree")
        g = tf
        g(1) = tf(1) + tf(3) * num(at(d, k, child(d, k, x, "off"), "x"))
        g(2) = tf(2) + tf(4) * num(at(d, k, child(d, k, x, "off"), "y"))
        call shapes_of(d, kd, tree, list, layout, master, defaults, .false., g)
    end subroutine diagram_shapes

    function auto_label(scheme, n) result(t)
        !! Number n as a:buAutoNum's scheme writes it (ECMA-376
        !! ST_TextAutonumberScheme): arabic, roman or letters, followed by a
        !! period or a parenthesis or enclosed in two; other schemes as arabic
        !! with a period.
        character(*), intent(in) :: scheme
        integer, intent(in) :: n
        character(len=:), allocatable :: t
        character(len=16) :: s
        integer :: j
        if (index(scheme, "roman") == 1) then
            t = roman(n)
            if (scheme(6:7) == "Lc") t = lower(t)
        else if (index(scheme, "alpha") == 1) then
            ! a to z, then aa, bb, ...
            j = mod(max(n, 1) - 1, 26)
            t = repeat(achar(iachar("A") + j), (max(n, 1) - 1) / 26 + 1)
            if (scheme(6:7) == "Lc") t = lower(t)
        else
            write (s, '(i0)') n
            t = trim(s)
        end if
        if (index(scheme, "ParenBoth") > 0) then
            t = "(" // t // ")"
        else if (index(scheme, "ParenR") > 0) then
            t = t // ")"
        else if (index(scheme, "Plain") == 0) then
            t = t // "."
        end if
    contains
        function roman(v) result(r)
            integer, intent(in) :: v
            character(len=:), allocatable :: r
            integer, parameter :: vals(13) = [1000, 900, 500, 400, 100, 90, 50, 40, 10, 9, 5, 4, 1]
            character(len=2), parameter :: syms(13) = [character(2) :: "M", "CM", "D", "CD", "C", "XC", "L", &
                "XL", "X", "IX", "V", "IV", "I"]
            integer :: x, i
            r = ""
            x = max(1, min(v, 3999))
            do i = 1, 13
                do while (x >= vals(i))
                    r = r // trim(syms(i))
                    x = x - vals(i)
                end do
            end do
        end function roman
        function lower(u) result(l)
            character(*), intent(in) :: u
            character(len=len(u)) :: l
            integer :: i
            l = u
            do i = 1, len(u)
                if (u(i:i) >= "A" .and. u(i:i) <= "Z") l(i:i) = achar(iachar(u(i:i)) + 32)
            end do
        end function lower
    end function auto_label

    subroutine nv_props(d, k, sp, id, name, action)
        !! The id and name of shape element sp (its p:cNvPr), and what a
        !! click on it does in a slide show.
        type(pptx_t), intent(in) :: d
        integer, intent(in) :: k, sp
        integer, intent(inout) :: id
        character(*), intent(inout) :: name
        character(*), intent(inout), optional :: action
        integer :: nv, c
        nv = d%parts(k)%xml%nodes(sp)%first
        do while (nv > 0)
            if (d%parts(k)%xml%nodes(nv)%kind == XML_ELEMENT) then
                if (index(xml_local(d%parts(k)%xml, nv), "nv") == 1) exit
            end if
            nv = d%parts(k)%xml%nodes(nv)%next
        end do
        if (nv <= 0) return
        c = child(d, k, nv, "cNvPr")
        if (c <= 0) return
        id = nint(num(at(d, k, c, "id")))
        name = at(d, k, c, "name")
        if (present(action)) then
            if (child(d, k, c, "hlinkClick") > 0) action = click_action(d, k, child(d, k, c, "hlinkClick"))
        end if
    end subroutine nv_props

    function click_action(d, k, h) result(action)
        !! What a:hlinkClick h of part k does in a slide show: next,
        !! previous, first, last, end, part:NAME (a slide, resolved to
        !! slide:N once all are read), url:ADDRESS, or nothing.
        type(pptx_t), intent(in) :: d
        integer, intent(in) :: k, h
        character(len=:), allocatable :: action, act, id
        act = at(d, k, h, "action")
        id = at(d, k, h, "r:id")
        action = ""
        if (index(act, "ppaction://hlinkshowjump") == 1) then
            if (index(act, "nextslide") > 0) action = "next"
            if (index(act, "previousslide") > 0 .or. index(act, "lastslideviewed") > 0) action = "previous"
            if (index(act, "firstslide") > 0) action = "first"
            if (index(act, "lastslide") > 0 .and. index(act, "lastslideviewed") == 0) action = "last"
            if (index(act, "endshow") > 0) action = "end"
        else if (act == "ppaction://hlinksldjump") then
            if (len(id) > 0) action = "part:" // target(d, k, id)
        else if (len(act) == 0 .and. len(id) > 0) then
            action = "url:" // target(d, k, id)
        end if
    end function click_action

    integer function subtree_end(d, k, x) result(e)
        !! The last node of element x's subtree: nodes are numbered in
        !! document order, so a subtree's nodes follow its element.
        type(pptx_t), intent(in) :: d
        integer, intent(in) :: k, x
        integer :: y
        y = x
        do while (y > 0)
            if (d%parts(k)%xml%nodes(y)%next > 0) then
                e = d%parts(k)%xml%nodes(y)%next - 1
                return
            end if
            y = d%parts(k)%xml%nodes(y)%parent
        end do
        e = size(d%parts(k)%xml%nodes)
    end function subtree_end

    subroutine read_builds(d, s, first, sl)
        !! The clicks of slide part s's main animation sequence: each group
        !! started by a click is a step; an entrance shows its shape (or the
        !! paragraphs of its p:pRg) from that step, an exit removes them.
        !! Effects before the first click run as the slide opens. Shapes
        !! first .. d%n_shapes are the slide's own.
        type(pptx_t), intent(inout) :: d
        integer, intent(in) :: s, first
        type(slide_t), intent(inout) :: sl
        integer :: ms, list, g, e, t, j, step, last, tg, rg, offset, step_end
        logical :: clicked
        character(len=:), allocatable :: cls
        ms = 0
        if (child(d, s, d%parts(s)%xml%root, "timing") == 0) return
        do j = 1, size(d%parts(s)%xml%nodes)
            if (d%parts(s)%xml%nodes(j)%kind /= XML_ELEMENT) cycle
            if (xml_local(d%parts(s)%xml, j) /= "cTn") cycle
            if (at(d, s, j, "nodeType") /= "mainSeq") cycle
            ms = j
            exit
        end do
        if (ms == 0) return
        list = child(d, s, ms, "childTnLst")
        if (list == 0) return
        step = 0
        step_end = 0
        allocate (sl%effects(0))
        g = d%parts(s)%xml%nodes(list)%first
        do while (g > 0)
            if (d%parts(s)%xml%nodes(g)%kind == XML_ELEMENT) then
                last = subtree_end(d, s, g)
                clicked = .false.
                do e = g, last
                    if (d%parts(s)%xml%nodes(e)%kind /= XML_ELEMENT) cycle
                    if (xml_local(d%parts(s)%xml, e) /= "cTn") cycle
                    if (at(d, s, e, "nodeType") == "clickEffect") then
                        step = step + 1
                        clicked = .true.
                        exit
                    end if
                end do
                ! a group without a click follows the effects before it
                offset = 0
                if (clicked) then
                    step_end = 0
                else
                    offset = step_end
                end if
                do e = g, last
                    if (d%parts(s)%xml%nodes(e)%kind /= XML_ELEMENT) cycle
                    if (xml_local(d%parts(s)%xml, e) /= "cTn") cycle
                    cls = at(d, s, e, "presetClass")
                    if (cls == "entr" .or. cls == "exit" .or. cls == "emph" .or. cls == "path") &
                        call effect(e, g, cls)
                    if (cls /= "entr" .and. cls /= "exit") cycle
                    tg = 0
                    do t = e, subtree_end(d, s, e)
                        if (d%parts(s)%xml%nodes(t)%kind /= XML_ELEMENT) cycle
                        if (xml_local(d%parts(s)%xml, t) == "spTgt") then
                            tg = t
                            exit
                        end if
                    end do
                    if (tg == 0) cycle
                    rg = 0
                    do t = tg, subtree_end(d, s, tg)
                        if (d%parts(s)%xml%nodes(t)%kind /= XML_ELEMENT) cycle
                        if (xml_local(d%parts(s)%xml, t) == "pRg") rg = t
                    end do
                    call build(nint(num(at(d, s, tg, "spid"))), cls == "entr", rg)
                end do
            end if
            g = d%parts(s)%xml%nodes(g)%next
        end do
        sl%steps = step
    contains
        subroutine effect(e, g, cls)
            !! The effect of cTn e in click group g: one for each shape it
            !! moves, with its start after the click and what it changes.
            integer, intent(in) :: e, g
            character(*), intent(in) :: cls
            type(effect_t) :: fx
            type(motion_t), allocatable :: ms(:)
            integer :: t, tg, rg, b, j, up, p1, p2, ends
            integer, allocatable :: ids(:)
            tg = 0
            rg = 0
            do t = e, subtree_end(d, s, e)
                if (d%parts(s)%xml%nodes(t)%kind /= XML_ELEMENT) cycle
                if (xml_local(d%parts(s)%xml, t) == "spTgt" .and. tg == 0) tg = t
                if (xml_local(d%parts(s)%xml, t) == "pRg" .and. rg == 0) rg = t
            end do
            if (tg == 0) return
            fx%class = cls
            fx%preset = nint(num(at(d, s, e, "presetID")))
            fx%subtype = nint(num(at(d, s, e, "presetSubtype")))
            fx%step = step
            ! the delays of the effect and of the groups around it, up to the click's
            fx%start_ms = offset
            up = e
            do while (up > 0 .and. up /= g)
                if (xml_local(d%parts(s)%xml, up) == "cTn") fx%start_ms = fx%start_ms + delay_of(up)
                up = d%parts(s)%xml%nodes(up)%parent
            end do
            call motions_of(e, ms)
            call move_alloc(ms, fx%motions)
            ends = fx%start_ms
            do j = 1, size(fx%motions)
                ends = max(ends, fx%start_ms + fx%motions(j)%start_ms + &
                    nint(fx%motions(j)%dur_ms * fx%motions(j)%repeats * merge(2, 1, fx%motions(j)%reverse)))
            end do
            step_end = max(step_end, ends)
            ids = members(nint(num(at(d, s, tg, "spid"))))
            do j = first, d%n_shapes
                if (.not. any(ids == d%shapes(j)%id)) cycle
                fx%shape = j
                fx%para_first = 0
                fx%para_last = 0
                if (rg > 0 .and. allocated(d%shapes(j)%blocks)) then
                    p1 = nint(num(at(d, s, rg, "st"))) + 1
                    p2 = min(nint(num(at(d, s, rg, "end"))) + 1, size(d%shapes(j)%blocks))
                    if (p1 < 1 .or. p1 > p2) cycle
                    do b = p1, p2
                        if (fx%para_first == 0) fx%para_first = d%blocks(d%shapes(j)%blocks(b))%index
                        fx%para_last = d%blocks(d%shapes(j)%blocks(b))%index
                    end do
                end if
                call add_effect(sl%effects, fx)
            end do
        end subroutine effect

        integer function delay_of(c) result(ms)
            !! The delay of cTn c's start condition in ms, 0 for a click's.
            integer, intent(in) :: c
            integer :: q
            ms = 0
            q = child(d, s, c, "stCondLst")
            if (q > 0) q = child(d, s, q, "cond")
            if (q > 0) then
                if (verify(trim(at(d, s, q, "delay")), "0123456789") == 0) ms = nint(num(at(d, s, q, "delay")))
            end if
        end function delay_of

        subroutine motions_of(e, ms)
            !! The behaviours under effect cTn e.
            integer, intent(in) :: e
            type(motion_t), allocatable, intent(out) :: ms(:)
            type(motion_t) :: m
            integer :: list, b, c, q, v, k
            character(len=:), allocatable :: name
            allocate (ms(0))
            list = child(d, s, e, "childTnLst")
            if (list == 0) return
            b = d%parts(s)%xml%nodes(list)%first
            do while (b > 0)
                if (d%parts(s)%xml%nodes(b)%kind == XML_ELEMENT) then
                    m = motion_t()
                    name = xml_local(d%parts(s)%xml, b)
                    c = path(d, s, b, [character(8) :: "cBhvr", "cTn"])
                    if (c > 0) then
                        m%start_ms = delay_of(c)
                        if (verify(trim(at(d, s, c, "dur")), "0123456789") == 0) then
                            m%dur_ms = nint(num(at(d, s, c, "dur")))
                        else if (at(d, s, c, "dur") == "indefinite") then
                            m%dur_ms = 1
                        end if
                        m%accel = real(num(at(d, s, c, "accel"))) / 100000.0
                        m%decel = real(num(at(d, s, c, "decel"))) / 100000.0
                        m%reverse = at(d, s, c, "autoRev") == "1"
                        if (at(d, s, c, "repeatCount") == "indefinite") then
                            m%repeats = 1000.0
                        else if (len(at(d, s, c, "repeatCount")) > 0) then
                            m%repeats = real(num(at(d, s, c, "repeatCount"))) / 1000.0
                        end if
                    end if
                    q = path(d, s, b, [character(12) :: "cBhvr", "attrNameLst", "attrName"])
                    if (q > 0) m%attr = xml_content(d%parts(s)%xml, q)
                    select case (name)
                    case ("set")
                        m%kind = "set"
                        q = child(d, s, child(d, s, b, "to"), "strVal")
                        if (q == 0) q = child(d, s, child(d, s, b, "to"), "fltVal")
                        m%times = [0.0]
                        m%values = [character(80) :: at(d, s, q, "val")]
                        m%formulas = [character(80) :: ""]
                    case ("animEffect")
                        m%kind = "filter"
                        m%filter = at(d, s, b, "filter")
                        m%out = at(d, s, b, "transition") == "out"
                    case ("anim")
                        m%kind = "anim"
                        m%discrete = at(d, s, b, "calcmode") == "discrete"
                        m%from = at(d, s, b, "from")
                        m%to = at(d, s, b, "to")
                        m%by = at(d, s, b, "by")
                        allocate (m%times(0), m%values(0), m%formulas(0))
                        q = child(d, s, b, "tavLst")
                        if (q > 0) q = d%parts(s)%xml%nodes(q)%first
                        do while (q > 0)
                            if (d%parts(s)%xml%nodes(q)%kind == XML_ELEMENT) then
                                m%times = [m%times, real(num(at(d, s, q, "tm"))) / 100000.0]
                                if (len(at(d, s, q, "tm")) == 0) m%times(size(m%times)) = -1.0
                                v = child(d, s, q, "val")
                                if (v > 0) v = d%parts(s)%xml%nodes(v)%first
                                do while (v > 0)
                                    if (d%parts(s)%xml%nodes(v)%kind == XML_ELEMENT) exit
                                    v = d%parts(s)%xml%nodes(v)%next
                                end do
                                m%values = [character(80) :: m%values, at(d, s, v, "val")]
                                m%formulas = [character(80) :: m%formulas, at(d, s, q, "fmla")]
                            end if
                            q = d%parts(s)%xml%nodes(q)%next
                        end do
                        ! key times left out spread evenly
                        do k = 1, size(m%times)
                            if (m%times(k) < 0.0) m%times(k) = real(k - 1) / real(max(1, size(m%times) - 1))
                        end do
                    case ("animScale")
                        m%kind = "scale"
                        m%scale_by = pair(child(d, s, b, "by"))
                        m%scale_from = pair(child(d, s, b, "from"))
                        m%scale_to = pair(child(d, s, b, "to"))
                    case ("animRot")
                        m%kind = "rotate"
                        m%turn_by = real(num(at(d, s, b, "by"))) / 60000.0
                    case ("animMotion")
                        m%kind = "motion"
                        call motion_points(at(d, s, b, "path"), m%path)
                    case ("animClr")
                        m%kind = "colour"
                        q = child(d, s, b, "to")
                        if (q > 0) m%colour_to = color_of(d, s, q)
                        q = path(d, s, b, [character(8) :: "by", "hsl"])
                        if (q > 0) m%hsl_by = [real(num(at(d, s, q, "h"))) / 60000.0, &
                            real(num(at(d, s, q, "s"))) / 100000.0, real(num(at(d, s, q, "l"))) / 100000.0]
                    case default
                        m%kind = ""
                    end select
                    if (len_trim(m%kind) > 0) call add_motion(ms, m)
                end if
                b = d%parts(s)%xml%nodes(b)%next
            end do
        end subroutine motions_of

        subroutine add_motion(list, m)
            !! m after the list's motions (grown by moving, each copied by
            !! assignment).
            type(motion_t), allocatable, intent(inout) :: list(:)
            type(motion_t), intent(in) :: m
            type(motion_t), allocatable :: grown(:)
            integer :: k
            allocate (grown(size(list) + 1))
            do k = 1, size(list)
                grown(k) = list(k)
            end do
            grown(size(grown)) = m
            call move_alloc(grown, list)
        end subroutine add_motion

        subroutine add_effect(list, fx)
            type(effect_t), allocatable, intent(inout) :: list(:)
            type(effect_t), intent(in) :: fx
            type(effect_t), allocatable :: grown(:)
            integer :: k
            allocate (grown(size(list) + 1))
            do k = 1, size(list)
                grown(k) = list(k)
            end do
            grown(size(grown)) = fx
            call move_alloc(grown, list)
        end subroutine add_effect

        function pair(q) result(xy)
            !! An x and y in thousandths of a percent as shares, -1 if absent.
            integer, intent(in) :: q
            real :: xy(2)
            xy = -1.0
            if (q == 0) return
            xy = [real(num(at(d, s, q, "x"))), real(num(at(d, s, q, "y")))] / 100000.0
        end function pair

        subroutine build(spid, entrance, rg)
            !! Shape spid's (or a group's shapes') step, or its paragraphs'.
            integer, intent(in) :: spid, rg
            logical, intent(in) :: entrance
            integer, allocatable :: ids(:)
            integer :: j, b, q, p1, p2
            ids = members(spid)
            do j = first, d%n_shapes
                if (.not. any(ids == d%shapes(j)%id)) cycle
                if (rg > 0) then
                    p1 = nint(num(at(d, s, rg, "st"))) + 1
                    p2 = nint(num(at(d, s, rg, "end"))) + 1
                    do b = max(1, p1), min(p2, size(d%shapes(j)%blocks))
                        q = d%blocks(d%shapes(j)%blocks(b))%index
                        if (entrance .and. d%paras(q)%appear == 0) d%paras(q)%appear = step
                        if (.not. entrance .and. d%paras(q)%leave == 0) d%paras(q)%leave = step
                    end do
                else
                    if (entrance .and. d%shapes(j)%appear == 0) d%shapes(j)%appear = step
                    if (.not. entrance .and. d%shapes(j)%leave == 0) d%shapes(j)%leave = step
                end if
            end do
        end subroutine build
        function members(spid) result(ids)
            !! spid, or the ids of the shapes of the group spid.
            integer, intent(in) :: spid
            integer, allocatable :: ids(:)
            integer :: j, c, nv, x
            ids = [spid]
            do j = 1, size(d%parts(s)%xml%nodes)
                if (d%parts(s)%xml%nodes(j)%kind /= XML_ELEMENT) cycle
                if (xml_local(d%parts(s)%xml, j) /= "cNvPr") cycle
                if (nint(num(at(d, s, j, "id"))) /= spid) cycle
                nv = d%parts(s)%xml%nodes(j)%parent
                if (nv <= 0) return
                x = d%parts(s)%xml%nodes(nv)%parent
                if (x <= 0) return
                if (xml_local(d%parts(s)%xml, x) /= "grpSp") return
                do c = x, subtree_end(d, s, x)
                    if (d%parts(s)%xml%nodes(c)%kind /= XML_ELEMENT) cycle
                    if (xml_local(d%parts(s)%xml, c) == "cNvPr") ids = [ids, nint(num(at(d, s, c, "id")))]
                end do
                return
            end do
        end function members
    end subroutine read_builds

    subroutine picture_props(d, k, blip, s)
        !! A picture's crop (a:srcRect beside the blip, shares of 100000),
        !! opacity (a:alphaModFix), brightness and contrast (a:lum) and grey
        !! (a:grayscl), as PowerPoint applies them before drawing.
        type(pptx_t), intent(in) :: d
        integer, intent(in) :: k, blip
        type(shape_t), intent(inout) :: s
        integer :: c, fill
        fill = d%parts(k)%xml%nodes(blip)%parent
        c = child(d, k, fill, "srcRect")
        if (c > 0) s%crop = [real(num(at(d, k, c, "l"))), real(num(at(d, k, c, "t"))), &
            real(num(at(d, k, c, "r"))), real(num(at(d, k, c, "b")))] / 100000.0
        c = child(d, k, blip, "alphaModFix")
        if (c > 0) then
            s%alpha = 100000
            if (xml_has_attr(d%parts(k)%xml, c, "amt")) s%alpha = nint(num(at(d, k, c, "amt")))
        end if
        c = child(d, k, blip, "lum")
        if (c > 0) then
            s%bright = nint(num(at(d, k, c, "bright")))
            s%contrast = nint(num(at(d, k, c, "contrast")))
        end if
        s%gray = child(d, k, blip, "grayscl") > 0
        c = child(d, k, blip, "duotone")
        if (c > 0) s%duotone = two_colours(c)
        c = child(d, k, blip, "clrChange")
        if (c > 0) then
            s%recolour(1) = color_of(d, k, child(d, k, c, "clrFrom"))
            s%recolour(2) = color_of(d, k, child(d, k, c, "clrTo"))
            ! a colour changed into a transparent one is cut out
            if (alpha_of(d, k, child(d, k, c, "clrTo")) == 0) s%recolour(2) = -1
        end if
    contains
        function two_colours(e) result(rgb)
            !! The first two colour elements of e.
            integer, intent(in) :: e
            integer :: rgb(2), j, n
            rgb = -1
            n = 0
            j = d%parts(k)%xml%nodes(e)%first
            do while (j > 0 .and. n < 2)
                if (d%parts(k)%xml%nodes(j)%kind == XML_ELEMENT) then
                    n = n + 1
                    rgb(n) = color_of(d, k, j)
                end if
                j = d%parts(k)%xml%nodes(j)%next
            end do
        end function two_colours
    end subroutine picture_props

    integer function table_frame(d, k, gf, tf, defaults) result(sh)
        !! A graphic frame holding a table: a shape of SHAPE_TABLE whose one
        !! block is the table, laid out as Word tables are, with the deck's
        !! table style (wholeTbl, bands, first and last rows and columns, in
        !! that order of precedence) under the cells' own properties.
        type(pptx_t), intent(inout) :: d
        integer, intent(in) :: k, gf
        real(8), intent(in) :: tf(4)
        type(style9_t), intent(in) :: defaults
        type(shape_t) :: s, cs
        type(style9_t) :: st9
        type(status_t) :: st
        integer :: tbl, x, pr, sty, ts, t, g, r, c, tr, tc, nrows, ncols, col, j, n, txt, cp, e
        integer, allocatable :: spans(:)
        logical :: flag(6)
        character(len=:), allocatable :: id
        type(row_t) :: row
        type(cell_t) :: cell
        sh = 0
        tbl = path(d, k, gf, [character(12) :: "graphic", "graphicData", "tbl"])
        x = xfrm(d, k, gf)
        if (tbl == 0 .or. x == 0) return
        ! the table style: tblPr's id
        pr = child(d, k, tbl, "tblPr")
        flag = .false.
        if (pr > 0) flag = [at(d, k, pr, "firstRow") == "1", at(d, k, pr, "lastRow") == "1", &
            at(d, k, pr, "firstCol") == "1", at(d, k, pr, "lastCol") == "1", at(d, k, pr, "bandRow") == "1", &
            at(d, k, pr, "bandCol") == "1"]
        sty = 0
        id = ""
        if (pr > 0) then
            j = child(d, k, pr, "tableStyleId")
            if (j > 0) id = trim(xml_content(d%parts(k)%xml, j))
        end if
        ts = part_of(d, "ppt/tableStyles.xml", st)
        if (ts > 0) then
            ! a table without a style id has none (PowerPoint draws it plain);
            ! a table without tblPr takes the deck's default
            if (pr == 0) id = at(d, ts, d%parts(ts)%xml%root, "def")
            j = d%parts(ts)%xml%nodes(d%parts(ts)%xml%root)%first
            do while (j > 0)
                if (d%parts(ts)%xml%nodes(j)%kind == XML_ELEMENT) then
                    if (at(d, ts, j, "styleId") == id) then
                        sty = j
                        exit
                    end if
                end if
                j = d%parts(ts)%xml%nodes(j)%next
            end do
        end if
        t = doc_add_table(d)
        d%compat = max(d%compat, 15)
        if (.not. allocated(d%tables(t)%grid)) allocate (d%tables(t)%grid(0))
        if (.not. allocated(d%tables(t)%rows)) allocate (d%tables(t)%rows(0))
        g = path(d, k, tbl, [character(8) :: "tblGrid"])
        if (g > 0) then
            c = d%parts(k)%xml%nodes(g)%first
            do while (c > 0)
                if (d%parts(k)%xml%nodes(c)%kind == XML_ELEMENT) then
                    if (xml_local(d%parts(k)%xml, c) == "gridCol") d%tables(t)%grid = [d%tables(t)%grid, &
                        nint(num(at(d, k, c, "w")) * tf(3) / 635.0)]
                end if
                c = d%parts(k)%xml%nodes(c)%next
            end do
        end if
        ncols = size(d%tables(t)%grid)
        d%tables(t)%width_type = WIDTH_TWIPS
        d%tables(t)%width = sum(d%tables(t)%grid)
        d%tables(t)%fixed = .true.
        ! rows: count them first for the last row and the bands
        nrows = 0
        tr = d%parts(k)%xml%nodes(tbl)%first
        do while (tr > 0)
            if (d%parts(k)%xml%nodes(tr)%kind == XML_ELEMENT) then
                if (xml_local(d%parts(k)%xml, tr) == "tr") nrows = nrows + 1
            end if
            tr = d%parts(k)%xml%nodes(tr)%next
        end do
        allocate (spans(max(1, ncols)))
        spans = 0
        r = 0
        tr = d%parts(k)%xml%nodes(tbl)%first
        do while (tr > 0)
            if (d%parts(k)%xml%nodes(tr)%kind == XML_ELEMENT) then
                if (xml_local(d%parts(k)%xml, tr) == "tr") then
                    r = r + 1
                    row = row_t()
                    allocate (row%cells(0))
                    row%height = nint(num(at(d, k, tr, "h")) * tf(4) / 635.0)
                    col = 0
                    tc = d%parts(k)%xml%nodes(tr)%first
                    do while (tc > 0)
                        if (d%parts(k)%xml%nodes(tc)%kind == XML_ELEMENT) then
                            if (xml_local(d%parts(k)%xml, tc) == "tc") then
                                col = col + 1
                                if (at(d, k, tc, "hMerge") /= "1") then
                                    call read_cell(r, col)
                                    row%cells = [row%cells, cell]
                                end if
                            end if
                        end if
                        tc = d%parts(k)%xml%nodes(tc)%next
                    end do
                    d%tables(t)%rows = [d%tables(t)%rows, row]
                end if
            end if
            tr = d%parts(k)%xml%nodes(tr)%next
        end do
        ! a merged cell is filled as its first row's cell all the way down,
        ! not banded row by row
        do r = 2, size(d%tables(t)%rows)
            do c = 1, size(d%tables(t)%rows(r)%cells)
                if (d%tables(t)%rows(r)%cells(c)%vmerge /= VMERGE_CONTINUE) cycle
                do j = 1, size(d%tables(t)%rows(r - 1)%cells)
                    if (d%tables(t)%rows(r - 1)%cells(j)%col /= d%tables(t)%rows(r)%cells(c)%col) cycle
                    d%tables(t)%rows(r)%cells(c)%fill = d%tables(t)%rows(r - 1)%cells(j)%fill
                    d%tables(t)%rows(r)%cells(c)%tc%fill = d%tables(t)%rows(r - 1)%cells(j)%tc%fill
                end do
            end do
        end do
        s%kind = SHAPE_TABLE
        s%x = nint(tf(1) + tf(3) * num(at(d, k, child(d, k, x, "off"), "x")), int64)
        s%y = nint(tf(2) + tf(4) * num(at(d, k, child(d, k, x, "off"), "y")), int64)
        s%cx = nint(tf(3) * num(at(d, k, child(d, k, x, "ext"), "cx")), int64)
        s%cy = nint(tf(4) * num(at(d, k, child(d, k, x, "ext"), "cy")), int64)
        s%insets = 0
        s%table = t
        allocate (s%blocks(0))
        call doc_add_block(d, BLOCK_TABLE, t, s%blocks)
        call nv_props(d, k, gf, s%id, s%name, s%action)
        sh = doc_add_shape(d, s)
    contains
        subroutine read_cell(r, col)
            !! Cell `col` of row r into `cell`: style, then its own tcPr.
            integer, intent(in) :: r, col
            character(len=16), parameter :: PARTS(9) = [character(16) :: "wholeTbl", "band1V", "band2V", &
                "band1H", "band2H", "lastCol", "firstCol", "lastRow", "firstRow"]
            logical :: use(9)
            integer :: q, sp, tcpr, j2, color, bold
            cell = cell_t()
            cell%col = col
            cell%span = max(1, nint(num(at(d, k, tc, "gridSpan"))))
            if (num(at(d, k, tc, "rowSpan")) > 1) cell%vmerge = VMERGE_RESTART
            if (at(d, k, tc, "vMerge") == "1") cell%vmerge = VMERGE_CONTINUE
            cell%tc%margin = [72, 144, 72, 144]
            cell%tc%valign = CELL_TOP
            cell%tc%fill = -1
            ! which parts of the style apply, from lowest precedence up
            use = .false.
            use(1) = .true.
            if (flag(6)) then
                n = col - merge(1, 0, flag(3))
                use(2) = mod(n, 2) == 1 .and. n >= 1
                use(3) = mod(n, 2) == 0 .and. n >= 1
            end if
            if (flag(5)) then
                n = r - merge(1, 0, flag(1))
                use(4) = mod(n, 2) == 1 .and. n >= 1 .and. .not. (flag(2) .and. r == nrows)
                use(5) = mod(n, 2) == 0 .and. n >= 1 .and. .not. (flag(2) .and. r == nrows)
            end if
            use(6) = flag(4) .and. col + cell%span - 1 >= ncols
            use(7) = flag(3) .and. col == 1
            use(8) = flag(2) .and. r == nrows
            use(9) = flag(1) .and. r == 1
            color = -1
            bold = UNSET
            do q = 1, 9
                if (.not. use(q) .or. sty == 0) cycle
                sp = child(d, ts, sty, trim(PARTS(q)))
                if (sp == 0) cycle
                call style_part(sp, q == 1, r, col, color, bold)
            end do
            ! PowerPoint's built-in "No Style, Table Grid", which decks name
            ! without defining: lines of 1 pt in the text colour round every cell
            if (sty == 0 .and. id == "{5940675A-B579-460E-94D1-54222C63F5DA}") then
                do q = 1, 4
                    cell%tc%edge(q) = border_t(style=BORDER_SINGLE, size=8, color=max(0, d%theme_colors(1)))
                end do
            end if
            ! the cell's own properties
            tcpr = child(d, k, tc, "tcPr")
            if (tcpr > 0) then
                if (xml_has_attr(d%parts(k)%xml, tcpr, "marL")) cell%tc%margin(EDGE_LEFT) = &
                    nint(num(at(d, k, tcpr, "marL")) / 635.0)
                if (xml_has_attr(d%parts(k)%xml, tcpr, "marR")) cell%tc%margin(EDGE_RIGHT) = &
                    nint(num(at(d, k, tcpr, "marR")) / 635.0)
                if (xml_has_attr(d%parts(k)%xml, tcpr, "marT")) cell%tc%margin(EDGE_TOP) = &
                    nint(num(at(d, k, tcpr, "marT")) / 635.0)
                if (xml_has_attr(d%parts(k)%xml, tcpr, "marB")) cell%tc%margin(EDGE_BOTTOM) = &
                    nint(num(at(d, k, tcpr, "marB")) / 635.0)
                select case (at(d, k, tcpr, "anchor"))
                case ("ctr"); cell%tc%valign = CELL_CENTER
                case ("b"); cell%tc%valign = CELL_BOTTOM
                end select
                j2 = child(d, k, tcpr, "solidFill")
                if (j2 > 0) cell%tc%fill = color_of(d, k, j2)
                if (child(d, k, tcpr, "noFill") > 0) cell%tc%fill = -1
                call own_edge("lnL", EDGE_LEFT)
                call own_edge("lnR", EDGE_RIGHT)
                call own_edge("lnT", EDGE_TOP)
                call own_edge("lnB", EDGE_BOTTOM)
            end if
            cell%fill = cell%tc%fill
            ! the text, in the style's colour and weight under its own
            st9 = defaults
            do j2 = 1, 9
                if (color >= 0) st9%lvl(j2)%rp%color = color
                if (bold /= UNSET) st9%lvl(j2)%rp%bold = bold
            end do
            cs = shape_t()
            allocate (cs%blocks(0))
            txt = child(d, k, tc, "txBody")
            if (txt > 0) call paragraphs(d, k, txt, st9, cs)
            cell%blocks = cs%blocks
        end subroutine read_cell

        subroutine style_part(sp, whole, r, col, color, bold)
            !! One part of the table style on the cell: its text colour and
            !! weight, fill and borders (the whole table's outer edges on the
            !! cells at the table's edge, its inside lines on the others).
            integer, intent(in) :: sp, r, col
            logical, intent(in) :: whole
            integer, intent(inout) :: color, bold
            integer :: tx, tcs, f, b
            tx = child(d, ts, sp, "tcTxStyle")
            if (tx > 0) then
                if (at(d, ts, tx, "b") == "on") bold = 1
                if (at(d, ts, tx, "b") == "off") bold = 0
                cp = d%parts(ts)%xml%nodes(tx)%first
                do while (cp > 0)
                    if (d%parts(ts)%xml%nodes(cp)%kind == XML_ELEMENT) then
                        select case (xml_local(d%parts(ts)%xml, cp))
                        case ("schemeClr", "srgbClr", "prstClr", "sysClr")
                            color = color_of(d, ts, cp)
                        end select
                    end if
                    cp = d%parts(ts)%xml%nodes(cp)%next
                end do
            end if
            tcs = child(d, ts, sp, "tcStyle")
            if (tcs == 0) return
            f = path(d, ts, tcs, [character(10) :: "fill", "solidFill"])
            if (f > 0) cell%tc%fill = color_of(d, ts, f)
            if (path(d, ts, tcs, [character(10) :: "fill", "noFill"]) > 0) cell%tc%fill = -1
            b = child(d, ts, tcs, "tcBdr")
            if (b == 0) return
            if (whole) then
                call style_edge(b, merge("left    ", "insideV ", col == 1), EDGE_LEFT)
                call style_edge(b, merge("right   ", "insideV ", col + cell%span - 1 >= ncols), EDGE_RIGHT)
                call style_edge(b, merge("top     ", "insideH ", r == 1), EDGE_TOP)
                call style_edge(b, merge("bottom  ", "insideH ", r == nrows), EDGE_BOTTOM)
            else
                call style_edge(b, "left", EDGE_LEFT)
                call style_edge(b, "right", EDGE_RIGHT)
                call style_edge(b, "top", EDGE_TOP)
                call style_edge(b, "bottom", EDGE_BOTTOM)
            end if
        end subroutine style_part

        subroutine style_edge(bdr, name, edge)
            integer, intent(in) :: bdr, edge
            character(*), intent(in) :: name
            integer :: side
            side = child(d, ts, bdr, trim(name))
            if (side == 0) return
            call line_edge(ts, child(d, ts, side, "ln"), edge)
        end subroutine style_edge

        subroutine own_edge(name, edge)
            character(*), intent(in) :: name
            integer, intent(in) :: edge
            integer :: ln
            ln = child(d, k, child(d, k, tc, "tcPr"), name)
            if (ln > 0) call line_edge(k, ln, edge)
        end subroutine own_edge

        subroutine line_edge(part, ln, edge)
            !! An a:ln as a cell's border: none for noFill, else its width
            !! and solid colour.
            integer, intent(in) :: part, ln, edge
            integer :: fill
            if (ln <= 0) return
            if (child(d, part, ln, "noFill") > 0) then
                cell%tc%edge(edge) = border_t(style=BORDER_NONE)
                return
            end if
            fill = child(d, part, ln, "solidFill")
            if (fill == 0) return
            cell%tc%edge(edge) = border_t(style=BORDER_SINGLE, size=max(1, nint(num(at(d, part, ln, "w")) / &
                1587.5)), color=color_of(d, part, fill))
            if (.not. xml_has_attr(d%parts(part)%xml, ln, "w")) cell%tc%edge(edge)%size = 8
        end subroutine line_edge
    end function table_frame

    integer function alternative(d, k, ac) result(x)
        !! The child of mc:AlternateContent ac whose shapes are read: the
        !! first mc:Choice whose first element is a shape, group, connector,
        !! picture or graphic frame (an embedded object's only with its
        !! picture), else mc:Fallback.
        type(pptx_t), intent(in) :: d
        integer, intent(in) :: k, ac
        integer :: c, e
        x = 0
        c = d%parts(k)%xml%nodes(ac)%first
        do while (c > 0)
            if (d%parts(k)%xml%nodes(c)%kind == XML_ELEMENT) then
                select case (xml_local(d%parts(k)%xml, c))
                case ("Choice")
                    e = d%parts(k)%xml%nodes(c)%first
                    do while (e > 0)
                        if (d%parts(k)%xml%nodes(e)%kind == XML_ELEMENT) exit
                        e = d%parts(k)%xml%nodes(e)%next
                    end do
                    if (x == 0 .and. e > 0) then
                        select case (xml_local(d%parts(k)%xml, e))
                        case ("sp", "cxnSp", "pic", "grpSp")
                            x = c
                            return
                        case ("graphicFrame")
                            ! an embedded object without its picture: the
                            ! fallback has it
                            if (path(d, k, e, [character(12) :: "graphic", "graphicData", "oleObj"]) == 0 .or. &
                                path(d, k, e, [character(12) :: "graphic", "graphicData", "oleObj", "pic"]) > 0) then
                                x = c
                                return
                            end if
                        end select
                    end if
                case ("Fallback")
                    x = c
                end select
            end if
            c = d%parts(k)%xml%nodes(c)%next
        end do
    end function alternative

    integer function chart_frame(d, k, gf, tf) result(sh)
        !! A graphic frame holding a chart: a shape of SHAPE_CHART naming the
        !! chart's part, with the chart read into the document; 0 for other
        !! frames.
        type(pptx_t), intent(inout) :: d
        integer, intent(in) :: k, gf
        real(8), intent(in) :: tf(4)
        type(shape_t) :: s
        type(chart_t) :: chart
        type(chart_t), allocatable :: grown(:)
        type(status_t) :: st
        character(len=:), allocatable :: text
        integer :: x, c
        sh = 0
        c = path(d, k, gf, [character(12) :: "graphic", "graphicData", "chart"])
        x = xfrm(d, k, gf)
        if (c == 0 .or. x == 0) return
        s%kind = SHAPE_CHART
        s%x = nint(tf(1) + tf(3) * num(at(d, k, child(d, k, x, "off"), "x")), int64)
        s%y = nint(tf(2) + tf(4) * num(at(d, k, child(d, k, x, "off"), "y")), int64)
        s%cx = nint(tf(3) * num(at(d, k, child(d, k, x, "ext"), "cx")), int64)
        s%cy = nint(tf(4) * num(at(d, k, child(d, k, x, "ext"), "cy")), int64)
        s%image = target(d, k, at(d, k, c, "r:id"))
        if (len(s%image) == 0) return
        call package_part(d%pkg, s%image, text, st)
        if (.not. st%ok()) return
        call chart_read(text, d%theme_colors, chart, st)
        if (.not. st%ok()) return
        if (.not. allocated(d%charts)) allocate (d%charts(0))
        allocate (grown(size(d%charts) + 1))
        grown(1:size(d%charts)) = d%charts
        grown(size(grown)) = chart
        call move_alloc(grown, d%charts)
        s%chart = size(d%charts)
        call nv_props(d, k, gf, s%id, s%name, s%action)
        sh = doc_add_shape(d, s)
    end function chart_frame

    integer function placeholder(d, k, sp) result(ph)
        !! The p:ph element of a shape, 0 for none.
        type(pptx_t), intent(in) :: d
        integer, intent(in) :: k, sp
        integer :: nv
        character(len=:), allocatable :: name
        ph = 0
        nv = d%parts(k)%xml%nodes(sp)%first
        do while (nv > 0)
            if (d%parts(k)%xml%nodes(nv)%kind == XML_ELEMENT) then
                name = xml_local(d%parts(k)%xml, nv)
                if (len(name) >= 2) then
                    if (name(1:2) == "nv") exit
                end if
            end if
            nv = d%parts(k)%xml%nodes(nv)%next
        end do
        if (nv <= 0) return
        ph = path(d, k, nv, [character(8) :: "nvPr", "ph"])
    end function placeholder

    integer function matching(d, k, ph) result(sp)
        !! The placeholder shape of part k matching placeholder ph of another
        !! part: by index, else by type.
        type(pptx_t), intent(in) :: d
        integer, intent(in) :: k
        integer, intent(in) :: ph(2)
        integer :: tree, c, p
        character(len=:), allocatable :: ty, idx, ty0, idx0
        sp = 0
        if (k <= 0) return
        ty0 = at(d, ph(1), ph(2), "type")
        idx0 = at(d, ph(1), ph(2), "idx")
        if (len(ty0) == 0) ty0 = "body"
        ! an orphan (idx 4294967295, left from a layout since changed) takes
        ! nothing from the layout, only from the master (PowerPoint)
        if (idx0 == "4294967295" .and. xml_local(d%parts(k)%xml, d%parts(k)%xml%root) == "sldLayout") return
        tree = path(d, k, d%parts(k)%xml%root, [character(8) :: "cSld", "spTree"])
        ! by index first, then by type; a master holds one placeholder of each
        ! type, and its indices are not those of the layouts (PowerPoint)
        c = d%parts(k)%xml%nodes(tree)%first
        if (xml_local(d%parts(k)%xml, d%parts(k)%xml%root) == "sldMaster") c = 0
        do while (c > 0)
            if (d%parts(k)%xml%nodes(c)%kind == XML_ELEMENT) then
                p = placeholder(d, k, c)
                if (p > 0 .and. len(idx0) > 0) then
                    idx = at(d, k, p, "idx")
                    if (idx == idx0) then
                        sp = c
                        return
                    end if
                end if
            end if
            c = d%parts(k)%xml%nodes(c)%next
        end do
        c = d%parts(k)%xml%nodes(tree)%first
        do while (c > 0)
            if (d%parts(k)%xml%nodes(c)%kind == XML_ELEMENT) then
                p = placeholder(d, k, c)
                if (p > 0) then
                    ty = at(d, k, p, "type")
                    if (len(ty) == 0) ty = "body"
                    if (ty == ty0 .or. (ty0 == "ctrTitle" .and. ty == "title") .or. &
                        (ty0 == "subTitle" .and. ty == "body") .or. (ty0 == "obj" .and. ty == "body")) then
                        sp = c
                        return
                    end if
                end if
            end if
            c = d%parts(k)%xml%nodes(c)%next
        end do
    end function matching

    integer function shape(d, k, sp, layout, master, defaults, tf) result(n)
        !! Shape element sp of part k as a model shape, 0 if it shows nothing.
        type(pptx_t), intent(inout) :: d
        integer, intent(in) :: k, sp, layout, master
        type(style9_t), intent(in) :: defaults
        real(8), intent(in) :: tf(4)
        type(shape_t) :: s
        type(style9_t) :: st9
        integer :: ph, lsp, msp, x, spr, geom, f, ln, tx, body, blip, ref
        character(len=:), allocatable :: ty, prst, style_image
        type(gradient_t) :: bg_gradient
        integer :: chain(3, 2), j
        ph = placeholder(d, k, sp)
        lsp = 0
        msp = 0
        if (ph > 0) then
            if (k /= layout) lsp = matching(d, layout, [k, ph])
            if (lsp > 0) then
                msp = matching(d, master, [layout, placeholder(d, layout, lsp)])
            else
                msp = matching(d, master, [k, ph])
            end if
        end if
        ! the frame: the shape's own, else its layout's, else its master's
        chain(:, 1) = [k, layout, master]
        chain(:, 2) = [sp, lsp, msp]
        x = 0
        do j = 1, 3
            if (chain(j, 2) <= 0) cycle
            x = xfrm(d, chain(j, 1), chain(j, 2))
            if (x > 0) then
                s%x = nint(tf(1) + tf(3) * num(at(d, chain(j, 1), child(d, chain(j, 1), x, "off"), "x")), int64)
                s%y = nint(tf(2) + tf(4) * num(at(d, chain(j, 1), child(d, chain(j, 1), x, "off"), "y")), int64)
                s%cx = nint(tf(3) * num(at(d, chain(j, 1), child(d, chain(j, 1), x, "ext"), "cx")), int64)
                s%cy = nint(tf(4) * num(at(d, chain(j, 1), child(d, chain(j, 1), x, "ext"), "cy")), int64)
                s%rotation = real(num(at(d, chain(j, 1), x, "rot"))) / 60000.0
                s%flip_h = at(d, chain(j, 1), x, "flipH") == "1"
                s%flip_v = at(d, chain(j, 1), x, "flipV") == "1"
                exit
            end if
        end do
        n = 0
        if (x <= 0) return
        spr = child(d, k, sp, "spPr")
        s%kind = SHAPE_RECT
        geom = child(d, k, spr, "prstGeom")
        if (geom > 0) then
            prst = at(d, k, geom, "prst")
            select case (prst)
            case ("ellipse"); s%kind = SHAPE_ELLIPSE
            case ("roundRect"); s%kind = SHAPE_ROUND_RECT
            case ("line", "straightConnector1"); s%kind = SHAPE_LINE
            case ("rect"); s%kind = SHAPE_RECT
            case default; s%kind = SHAPE_OTHER
            end select
            call shape_geometry(d, k, geom, preset_definition(prst), s)
        else
            geom = child(d, k, spr, "custGeom")
            if (geom > 0) then
                s%kind = SHAPE_OTHER
                call shape_geometry(d, k, geom, custom_definition(d, k, geom), s)
            end if
        end if
        s%fill = -1
        f = child(d, k, spr, "solidFill")
        if (f > 0) then
            s%fill = color_of(d, k, f)
            s%fill_alpha = alpha_of(d, k, f)
        end if
        if (f == 0) then
            f = child(d, k, spr, "gradFill")
            if (f > 0) then
                s%gradient = gradient_of(d, k, f, -1)
                if (size(s%gradient%colours) > 0) s%fill = mean_colour(s%gradient%colours)
            end if
        end if
        if (f == 0 .and. child(d, k, spr, "noFill") == 0) then
            ! a placeholder's fill from its layout's or master's
            if (lsp > 0) then
                f = path(d, layout, lsp, [character(10) :: "spPr", "solidFill"])
                if (f > 0) s%fill = color_of(d, layout, f)
                if (f > 0) s%fill_alpha = alpha_of(d, layout, f)
            end if
            if (f == 0 .and. msp > 0) then
                f = path(d, master, msp, [character(10) :: "spPr", "solidFill"])
                if (f > 0) s%fill = color_of(d, master, f)
                if (f > 0) s%fill_alpha = alpha_of(d, master, f)
            end if
        end if
        if (f == 0 .and. any(at(d, k, sp, "useBgFill") == ["1   ", "true"])) then
            ! filled with the background of the slide (or layout) it is on:
            ! a picture or gradient shows through
            f = sp
            call background_fill(d, k, layout, master, s%fill, bg_gradient, style_image)
            if (len(style_image) > 0) s%fill = -1
            if (allocated(bg_gradient%colours)) then
                if (size(bg_gradient%colours) > 0) s%fill = -1
            end if
        end if
        if (f == 0 .and. child(d, k, spr, "noFill") == 0 .and. child(d, k, spr, "blipFill") == 0) then
            ! a style's fill reference, unless a picture fills the shape
            f = path(d, k, sp, [character(8) :: "style", "fillRef"])
            if (f > 0) then
                if (num(at(d, k, f, "idx")) > 0) then
                    ref = color_of(d, k, f)
                    s%fill = ref
                    ! the theme's fill style, in the reference's colour
                    style_image = ""
                    call style_fill(d, "fillStyleLst", int(num(at(d, k, f, "idx"))), ref, s%fill, &
                        s%gradient, style_image)
                end if
            end if
        end if
        ! its shadow, glow, soft edges and reflection: the shape's own
        ! effects, else its style's from the theme
        f = child(d, k, spr, "effectLst")
        if (f > 0) then
            call effects_of(d, k, f, -1, s)
        else
            f = path(d, k, sp, [character(9) :: "style", "effectRef"])
            if (f > 0) call style_effects(d, int(num(at(d, k, f, "idx"))), color_of(d, k, f), s)
        end if
        ! its bevel: its own, else its effect style's
        f = path(d, k, spr, [character(8) :: "sp3d", "bevelT"])
        if (f > 0) then
            call bevel_of(d, k, f, s)
        else if (child(d, k, spr, "sp3d") == 0) then
            f = path(d, k, sp, [character(9) :: "style", "effectRef"])
            if (f > 0) call style_bevel(d, int(num(at(d, k, f, "idx"))), s)
        end if
        s%line = -1
        ln = child(d, k, spr, "ln")
        if (ln > 0) then
            if (xml_has_attr(d%parts(k)%xml, ln, "w")) s%line_w = int(num(at(d, k, ln, "w")), int64)
            f = child(d, k, ln, "solidFill")
            if (f > 0) s%line = color_of(d, k, f)
            ! its dash pattern and arrowheads
            f = child(d, k, ln, "prstDash")
            if (f > 0) s%dash = at(d, k, f, "val")
            if (s%dash == "solid") s%dash = ""
            f = child(d, k, ln, "headEnd")
            if (f > 0) call line_end(f, s%head, s%head_w, s%head_len)
            f = child(d, k, ln, "tailEnd")
            if (f > 0) call line_end(f, s%tail, s%tail_w, s%tail_len)
        end if
        ! an outline without its own fill (one giving only arrowheads or
        ! a width) takes the style's colour
        if (ln == 0 .or. (child(d, k, ln, "solidFill") == 0 .and. child(d, k, ln, "noFill") == 0 .and. &
            child(d, k, ln, "gradFill") == 0)) then
            if (xml_local(d%parts(k)%xml, sp) == "pic") then
                continue
            else
            f = path(d, k, sp, [character(8) :: "style", "lnRef"])
            if (f > 0) then
                if (num(at(d, k, f, "idx")) > 0) s%line = color_of(d, k, f)
            end if
            end if
        end if
        if (xml_local(d%parts(k)%xml, sp) == "pic") then
            call media_of()
            s%kind = SHAPE_PICTURE
            blip = path(d, k, sp, [character(8) :: "blipFill", "blip"])
            if (blip > 0) then
                s%image = target(d, k, at(d, k, blip, "r:embed"))
                call picture_props(d, k, blip, s)
            end if
        else if (spr > 0) then
            ! a shape filled with a picture (the icons of SmartArt, say)
            blip = path(d, k, spr, [character(8) :: "blipFill", "blip"])
            if (blip > 0) then
                s%image = target(d, k, at(d, k, blip, "r:embed"))
                call picture_props(d, k, blip, s)
            end if
        end if
        ! the text: master's, layout's and the shape's list styles over a
        ! placeholder's title, body or other style of the master over the
        ! presentation's
        tx = child(d, k, sp, "txBody")
        if (tx > 0) then
            st9 = defaults
            ty = ""
            if (ph > 0) ty = at(d, k, ph, "type")
            if (master > 0) then
                if (ph > 0 .and. (ty == "title" .or. ty == "ctrTitle")) then
                    call read_style(d, master, path(d, master, d%parts(master)%xml%root, &
                        [character(10) :: "txStyles", "titleStyle"]), st9)
                else if (ph > 0 .and. ty /= "dt" .and. ty /= "ftr" .and. ty /= "sldNum") then
                    call read_style(d, master, path(d, master, d%parts(master)%xml%root, &
                        [character(10) :: "txStyles", "bodyStyle"]), st9)
                else if (ph > 0) then
                    call read_style(d, master, path(d, master, d%parts(master)%xml%root, &
                        [character(10) :: "txStyles", "otherStyle"]), st9)
                end if
                ! a shape that is no placeholder keeps the presentation's
                ! default text style (PowerPoint 2024: 18 pt in a new shape,
                ! not otherStyle's 13.5 pt of a 4:3 Office theme)
            end if
            if (msp > 0) call read_style(d, master, path(d, master, msp, [character(8) :: "txBody", "lstStyle"]), st9)
            if (lsp > 0) call read_style(d, layout, path(d, layout, lsp, [character(8) :: "txBody", "lstStyle"]), st9)
            ! the style's font colour (p:style's fontRef) under the shape's
            ! own list styles and runs
            f = path(d, k, sp, [character(8) :: "style", "fontRef"])
            if (f > 0) then
                if (color_of(d, k, f) >= 0) st9%lvl(:)%rp%color = color_of(d, k, f)
            end if
            call read_style(d, k, child(d, k, tx, "lstStyle"), st9)
            body = child(d, k, tx, "bodyPr")
            call body_props(d, master, msp, s)
            call body_props(d, layout, lsp, s)
            call body_props(d, k, sp, s)
            allocate (s%blocks(0))
            call paragraphs(d, k, tx, st9, s)
        end if
        if (s%fill < 0 .and. s%line < 0 .and. s%kind /= SHAPE_PICTURE .and. .not. allocated(s%image)) then
            if (.not. allocated(s%blocks)) return
            if (size(s%blocks) == 0) return
        end if
        call nv_props(d, k, sp, s%id, s%name, s%action)
        ! a connector's glued ends
        if (xml_local(d%parts(k)%xml, sp) == "cxnSp") then
            f = path(d, k, sp, [character(10) :: "nvCxnSpPr", "cNvCxnSpPr", "stCxn"])
            if (f > 0) s%glued_from = nint(num(at(d, k, f, "id")))
            f = path(d, k, sp, [character(10) :: "nvCxnSpPr", "cNvCxnSpPr", "endCxn"])
            if (f > 0) s%glued_to = nint(num(at(d, k, f, "id")))
        end if
        n = doc_add_shape(d, s)
    contains
        subroutine media_of()
            !! A picture's video or sound: the part p14:media embeds, else
            !! the one a:videoFile or a:audioFile links inside the deck.
            integer :: nv, e, j
            character(len=:), allocatable :: id
            nv = path(d, k, sp, [character(8) :: "nvPicPr", "nvPr"])
            if (nv <= 0) return
            e = child(d, k, nv, "videoFile")
            s%video = e > 0
            if (e == 0) e = child(d, k, nv, "audioFile")
            if (e == 0) return
            id = at(d, k, e, "r:link")
            ! the embedded copy PowerPoint 2010 and later keep
            j = child(d, k, nv, "extLst")
            if (j > 0) j = d%parts(k)%xml%nodes(j)%first
            do while (j > 0)
                if (d%parts(k)%xml%nodes(j)%kind == XML_ELEMENT) then
                    if (child(d, k, j, "media") > 0) then
                        if (xml_has_attr(d%parts(k)%xml, child(d, k, j, "media"), "r:embed")) &
                            id = at(d, k, child(d, k, j, "media"), "r:embed")
                    end if
                end if
                j = d%parts(k)%xml%nodes(j)%next
            end do
            do j = 1, size(d%parts(k)%rels)
                if (d%parts(k)%rels(j)%id /= id) cycle
                if (d%parts(k)%rels(j)%external) return
                s%media = target(d, k, id)
                return
            end do
        end subroutine media_of

        subroutine line_end(e, kind, w, length)
            !! An a:headEnd or a:tailEnd: its type, "" for none, and size.
            integer, intent(in) :: e
            character(*), intent(inout) :: kind, w, length
            kind = at(d, k, e, "type")
            if (kind == "none") kind = ""
            if (len(at(d, k, e, "w")) > 0) w = at(d, k, e, "w")
            if (len(at(d, k, e, "len")) > 0) length = at(d, k, e, "len")
        end subroutine line_end
    end function shape

    integer function xfrm(d, k, sp) result(x)
        type(pptx_t), intent(in) :: d
        integer, intent(in) :: k, sp
        x = path(d, k, sp, [character(8) :: "spPr", "xfrm"])
        if (x == 0) x = path(d, k, sp, [character(8) :: "xfrm"])
    end function xfrm

    subroutine body_props(d, k, sp, s)
        !! a:bodyPr of shape sp (if any) over s: insets, anchor, wrapping and
        !! the fitted scale.
        type(pptx_t), intent(in) :: d
        integer, intent(in) :: k, sp
        type(shape_t), intent(inout) :: s
        integer :: b, f
        character(len=:), allocatable :: v
        if (k <= 0 .or. sp <= 0) return
        b = path(d, k, sp, [character(8) :: "txBody", "bodyPr"])
        if (b <= 0) return
        if (xml_has_attr(d%parts(k)%xml, b, "lIns")) s%insets(1) = int(num(at(d, k, b, "lIns")), int64)
        if (xml_has_attr(d%parts(k)%xml, b, "tIns")) s%insets(2) = int(num(at(d, k, b, "tIns")), int64)
        if (xml_has_attr(d%parts(k)%xml, b, "rIns")) s%insets(3) = int(num(at(d, k, b, "rIns")), int64)
        if (xml_has_attr(d%parts(k)%xml, b, "bIns")) s%insets(4) = int(num(at(d, k, b, "bIns")), int64)
        v = at(d, k, b, "anchor")
        select case (v)
        case ("t"); s%anchor = ANCHOR_TOP
        case ("ctr"); s%anchor = ANCHOR_MIDDLE
        case ("b"); s%anchor = ANCHOR_BOTTOM
        end select
        v = at(d, k, b, "wrap")
        if (len(v) > 0) s%wrap = v /= "none"
        v = at(d, k, b, "vert")
        select case (v)
        case ("horz"); s%text_turn = 0
        case ("vert", "eaVert", "wordArtVertRtl"); s%text_turn = 90
        case ("vert270"); s%text_turn = 270
        end select
        if (xml_has_attr(d%parts(k)%xml, b, "numCol")) s%columns = max(1, nint(num(at(d, k, b, "numCol"))))
        if (xml_has_attr(d%parts(k)%xml, b, "spcCol")) s%column_gap = int(num(at(d, k, b, "spcCol")), int64)
        f = child(d, k, b, "normAutofit")
        if (f > 0) then
            if (xml_has_attr(d%parts(k)%xml, f, "fontScale")) s%font_scale = real(num(at(d, k, f, "fontScale"))) / 100000.0
            if (xml_has_attr(d%parts(k)%xml, f, "lnSpcReduction")) &
                s%line_reduction = real(num(at(d, k, f, "lnSpcReduction"))) / 100000.0
        end if
    end subroutine body_props

    subroutine paragraphs(d, k, tx, st9, s)
        !! The a:p of text body tx as model paragraphs of shape s.
        type(pptx_t), intent(inout) :: d
        integer, intent(in) :: k, tx
        type(style9_t), intent(in) :: st9
        type(shape_t), intent(inout) :: s
        integer :: p, ppr, lvn, c, r, para, e, first_run
        type(level_t) :: lv
        type(rprops_t) :: rp, mark
        character(len=:), allocatable :: text
        ! automatic numbers per level: the scheme counted and the last number
        character(len=24) :: counting(9)
        integer :: number(9)
        counting = ""
        number = 0
        p = d%parts(k)%xml%nodes(tx)%first
        do while (p > 0)
            if (d%parts(k)%xml%nodes(p)%kind == XML_ELEMENT) then
                if (xml_local(d%parts(k)%xml, p) == "p") then
                    ppr = child(d, k, p, "pPr")
                    lvn = 1
                    if (ppr > 0) then
                        if (xml_has_attr(d%parts(k)%xml, ppr, "lvl")) lvn = nint(num(at(d, k, ppr, "lvl"))) + 1
                    end if
                    lvn = max(1, min(9, lvn))
                    lv = st9%lvl(lvn)
                    call read_ppr(d, k, ppr, lv)
                    if (lv%rp%size == UNSET) lv%rp%size = 36
                    if (len_trim(lv%rp%font) == 0) lv%rp%font = d%minor_font
                    lv%rp%size = max(2, nint(lv%rp%size * s%font_scale))
                    ! spacing in lines of the paragraph's own text
                    call finish(lv, first_size(p), s%line_reduction)
                    call note_font(d, trim(lv%rp%font))
                    ! its mark (a:endParaRPr) sizes it when it is empty
                    mark = lv%rp
                    e = child(d, k, p, "endParaRPr")
                    if (e > 0) then
                        call read_rpr(d, k, e, mark)
                        if (xml_has_attr(d%parts(k)%xml, e, "sz")) mark%size = max(2, nint(mark%size * s%font_scale))
                    end if
                    para = doc_add_para(d, lv%pp, mark)
                    d%paras(para)%part = k
                    d%paras(para)%node = p
                    ! a paragraph ends the numbering of the levels below it, and
                    ! of its own unless numbered in the same scheme; an empty one
                    ! gets no number and leaves the count alone (PowerPoint)
                    if (has_text(p)) then
                        counting(lvn + 1:) = ""
                        if (lv%bullet .and. .not. lv%no_bullet .and. len_trim(lv%auto_scheme) > 0) then
                            if (counting(lvn) == lv%auto_scheme) then
                                number(lvn) = number(lvn) + 1
                            else
                                counting(lvn) = lv%auto_scheme
                                number(lvn) = lv%auto_start
                            end if
                            lv%bullet_char = auto_label(lv%auto_scheme, number(lvn))
                        else
                            counting(lvn) = ""
                        end if
                    end if
                    if (lv%bullet .and. .not. lv%no_bullet .and. has_text(p)) then
                        ! the label in the first run's size, weight, slant and
                        ! colour, unless the bullet sets its own (PowerPoint)
                        rp = lv%rp
                        r = child(d, k, p, "r")
                        if (r > 0) then
                            call read_rpr(d, k, child(d, k, r, "rPr"), rp)
                            ! a hyperlink's colour is not the bullet's (PowerPoint)
                            if (child(d, k, child(d, k, r, "rPr"), "hlinkClick") > 0 .and. &
                                child(d, k, child(d, k, r, "rPr"), "solidFill") == 0) rp%color = lv%rp%color
                            if (child(d, k, r, "rPr") > 0) then
                                if (xml_has_attr(d%parts(k)%xml, child(d, k, r, "rPr"), "sz")) &
                                    rp%size = max(2, nint(rp%size * s%font_scale))
                            end if
                        end if
                        d%paras(para)%label = lv%bullet_char
                        d%paras(para)%label_rp = rp
                        if (lv%bullet_color >= 0) d%paras(para)%label_rp%color = lv%bullet_color
                        d%paras(para)%label_rp%size = max(2, nint(rp%size * lv%bullet_size))
                        if (lv%bullet_pts > 0) d%paras(para)%label_rp%size = lv%bullet_pts
                        if (len_trim(lv%auto_scheme) == 0 .and. len_trim(lv%bullet_font) > 0 .and. &
                            lv%bullet_font(1:1) /= "+") d%paras(para)%label_rp%font = lv%bullet_font
                        ! the text at the left margin, or right after a bullet that reaches past it
                        d%paras(para)%label_suffix = "margin"
                    end if
                    c = d%parts(k)%xml%nodes(p)%first
                    do while (c > 0)
                        if (d%parts(k)%xml%nodes(c)%kind == XML_ELEMENT) then
                            select case (xml_local(d%parts(k)%xml, c))
                            case ("r", "fld")
                                rp = lv%rp
                                call read_rpr(d, k, child(d, k, c, "rPr"), rp)
                                if (child(d, k, c, "rPr") > 0) then
                                    if (xml_has_attr(d%parts(k)%xml, child(d, k, c, "rPr"), "sz")) &
                                        rp%size = max(2, nint(rp%size * s%font_scale))
                                end if
                                text = xml_content(d%parts(k)%xml, child(d, k, c, "t"))
                                ! characters of a symbol font (a:sym or a:latin Wingdings,
                                ! Symbol) as the signs they show
                                e = path(d, k, c, [character(8) :: "rPr", "sym"])
                                if (e > 0) then
                                    text = symbol_text(text, at(d, k, e, "typeface"))
                                else
                                    text = symbol_text(text, trim(rp%font), .true.)
                                end if
                                if (xml_local(d%parts(k)%xml, c) == "fld") then
                                    if (at(d, k, c, "type") == "slidenum") text = itoa(d%slide_number)
                                end if
                                call note_font(d, trim(rp%font))
                                first_run = d%n_runs + 1
                                if (scan(text, achar(9) // achar(10) // achar(11) // achar(13)) == 0) then
                                    r = doc_add_run(d, RUN_TEXT, text, rp)
                                    d%runs(r)%part = k
                                    d%runs(r)%node = c
                                else
                                    call text_runs(text, rp)
                                end if
                                ! a hyperlink's action on a click in a slide show
                                e = path(d, k, c, [character(12) :: "rPr", "hlinkClick"])
                                if (e > 0) then
                                    do r = first_run, d%n_runs
                                        d%runs(r)%link = click_action(d, k, e)
                                    end do
                                end if
                            case ("br")
                                ! the break's own size sets its line's height
                                rp = lv%rp
                                call read_rpr(d, k, child(d, k, c, "rPr"), rp)
                                if (child(d, k, c, "rPr") > 0) then
                                    if (xml_has_attr(d%parts(k)%xml, child(d, k, c, "rPr"), "sz")) &
                                        rp%size = max(2, nint(rp%size * s%font_scale))
                                end if
                                r = doc_add_run(d, RUN_BREAK, "", rp)
                            case ("m")
                                ! an equation (a14:m): each m:oMath of it a math run
                                call slide_math(c)
                            end select
                        end if
                        c = d%parts(k)%xml%nodes(c)%next
                    end do
                    d%paras(para)%n_runs = d%n_runs - d%paras(para)%first_run + 1
                    call doc_add_block(d, BLOCK_PARA, para, s%blocks)
                end if
            end if
            p = d%parts(k)%xml%nodes(p)%next
        end do
    contains
        subroutine text_runs(text, rp)
            !! A run's text with tabs and line feeds (or vertical tabs, the
            !! soft returns of older decks) as tab and break runs, carriage
            !! returns dropped; its pieces keep no node, since an edit
            !! addresses the whole a:r.
            character(*), intent(in) :: text
            type(rprops_t), intent(in) :: rp
            integer :: i, j, r
            i = 1
            do
                j = scan(text(i:), achar(9) // achar(10) // achar(11) // achar(13))
                if (j == 0) then
                    if (i <= len(text)) r = doc_add_run(d, RUN_TEXT, text(i:), rp)
                    exit
                end if
                if (j > 1) r = doc_add_run(d, RUN_TEXT, text(i:i + j - 2), rp)
                select case (iachar(text(i + j - 1:i + j - 1)))
                case (9); r = doc_add_run(d, RUN_TAB, "", rp)
                case (10, 11); r = doc_add_run(d, RUN_BREAK, "", rp)
                end select
                i = i + j
            end do
        end subroutine text_runs

        subroutine slide_math(m)
            !! The equations of a14:m m as math runs in the size of their first
            !! run, shown apart (display) in an m:oMathPara.
            integer, intent(in) :: m
            integer :: e, j, u, root, rpr, om
            type(rprops_t) :: q
            logical :: display, inside
            e = d%parts(k)%xml%nodes(m)%first
            do while (e > 0)
                if (d%parts(k)%xml%nodes(e)%kind == XML_ELEMENT) exit
                e = d%parts(k)%xml%nodes(e)%next
            end do
            if (e <= 0) return
            display = xml_local(d%parts(k)%xml, e) == "oMathPara"
            ! an equation alone in a paragraph without a bullet or an
            ! alignment of its own stands centred, in its inline style
            ! (PowerPoint, measured)
            if (.not. display .and. .not. words_beside(p) .and. .not. (lv%bullet .and. .not. lv%no_bullet)) then
                if (len(at(d, k, child(d, k, p, "pPr"), "algn")) == 0) d%paras(para)%pp%align = ALIGN_CENTER
            end if
            ! the first a:rPr inside the equation
            q = lv%rp
            rpr = 0
            do j = e + 1, size(d%parts(k)%xml%nodes)
                inside = .false.
                u = d%parts(k)%xml%nodes(j)%parent
                do while (u > 0 .and. .not. inside)
                    inside = u == e
                    u = d%parts(k)%xml%nodes(u)%parent
                end do
                if (.not. inside) exit
                if (d%parts(k)%xml%nodes(j)%kind /= XML_ELEMENT) cycle
                if (xml_local(d%parts(k)%xml, j) == "rPr") then
                    rpr = j
                    exit
                end if
            end do
            if (rpr > 0) then
                call read_rpr(d, k, rpr, q)
                if (xml_has_attr(d%parts(k)%xml, rpr, "sz")) q%size = max(2, nint(q%size * s%font_scale))
            end if
            om = e
            if (xml_local(d%parts(k)%xml, e) == "oMathPara") om = d%parts(k)%xml%nodes(e)%first
            do while (om > 0)
                if (d%parts(k)%xml%nodes(om)%kind == XML_ELEMENT .and. &
                    xml_local(d%parts(k)%xml, om) == "oMath") then
                    root = math_read(d%omml, d%parts(k)%xml, om)
                    r = doc_add_run(d, RUN_MATH, math_plain(d%omml, root), q)
                    d%runs(r)%math = omml_list(d%omml, root, d%math)
                    d%runs(r)%display = display
                    d%runs(r)%part = k
                    d%runs(r)%node = om
                end if
                if (xml_local(d%parts(k)%xml, e) /= "oMathPara") exit
                om = d%parts(k)%xml%nodes(om)%next
            end do
        end subroutine slide_math

        logical function words_beside(p)
            !! Whether paragraph p has text other than blanks in runs or
            !! fields, beside its equations.
            integer, intent(in) :: p
            integer :: e
            words_beside = .false.
            e = d%parts(k)%xml%nodes(p)%first
            do while (e > 0)
                if (d%parts(k)%xml%nodes(e)%kind == XML_ELEMENT) then
                    if (xml_local(d%parts(k)%xml, e) == "r" .or. xml_local(d%parts(k)%xml, e) == "fld") then
                        if (len_trim(xml_content(d%parts(k)%xml, child(d, k, e, "t"))) > 0) words_beside = .true.
                    end if
                end if
                e = d%parts(k)%xml%nodes(e)%next
            end do
        end function words_beside

        logical function has_text(p)
            integer, intent(in) :: p
            integer :: e
            has_text = .false.
            e = d%parts(k)%xml%nodes(p)%first
            do while (e > 0)
                if (d%parts(k)%xml%nodes(e)%kind == XML_ELEMENT) then
                    if (xml_local(d%parts(k)%xml, e) == "r" .or. xml_local(d%parts(k)%xml, e) == "fld" .or. &
                        xml_local(d%parts(k)%xml, e) == "m") then
                        if (len(xml_content(d%parts(k)%xml, e)) > 0) has_text = .true.
                    end if
                end if
                e = d%parts(k)%xml%nodes(e)%next
            end do
        end function has_text
        integer function first_size(p) result(sz)
            !! The size of paragraph p's text: its first run's, else its
            !! mark's (a:endParaRPr), else its level's.
            integer, intent(in) :: p
            integer :: r, rpr
            type(rprops_t) :: q
            sz = lv%rp%size
            r = child(d, k, p, "r")
            rpr = 0
            if (r > 0) rpr = child(d, k, r, "rPr")
            if (r == 0) rpr = child(d, k, p, "endParaRPr")
            if (rpr <= 0) return
            if (.not. xml_has_attr(d%parts(k)%xml, rpr, "sz")) return
            q = lv%rp
            call read_rpr(d, k, rpr, q)
            sz = max(2, nint(q%size * s%font_scale))
        end function first_size
    end subroutine paragraphs

    subroutine finish(lv, size, reduction)
        !! Spacing given as shares of the line made twips at the level's size;
        !! line spacing in percent, less a fitted body's reduction.
        type(level_t), intent(inout) :: lv
        integer, intent(in) :: size
        real, intent(in) :: reduction
        real :: pct
        ! percent of the line (1.2 times the paragraph's size) in twips
        if (lv%pp%space_before /= UNSET .and. lv%pp%space_before < 0) &
            lv%pp%space_before = nint(-lv%pp%space_before / 100.0 * 1.2 * size * 10)
        if (lv%pp%space_after /= UNSET .and. lv%pp%space_after < 0) &
            lv%pp%space_after = nint(-lv%pp%space_after / 100.0 * 1.2 * size * 10)
        if (lv%pp%space_before == UNSET) lv%pp%space_before = 0
        if (lv%pp%space_after == UNSET) lv%pp%space_after = 0
        if (lv%pp%line_rule /= LINE_EXACT) then
            pct = 1.0
            if (lv%line_pct > 0) pct = lv%line_pct / 100000.0
            pct = max(0.1, pct - reduction)
            lv%pp%line = nint(240 * pct)
            lv%pp%line_rule = LINE_AUTO
        end if
        if (lv%pp%ind_left == UNSET) lv%pp%ind_left = 0
        if (lv%pp%ind_first == UNSET) lv%pp%ind_first = 0
        if (lv%pp%align == UNSET) lv%pp%align = ALIGN_LEFT
    end subroutine finish

    pure function itoa(v) result(s)
        integer, intent(in) :: v
        character(len=:), allocatable :: s
        character(len=16) :: b
        write (b, '(i0)') v
        s = trim(b)
    end function itoa

end module ooxml_pptx
