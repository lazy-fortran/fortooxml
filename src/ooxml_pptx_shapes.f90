submodule (ooxml_pptx) ooxml_pptx_shapes
    !! Shapes added, changed and deleted on a slide, and connectors glued
    !! between them, as PowerPoint writes them: a shape styled by the theme
    !! (p:style) unless given its own fill and outline, a connector with
    !! stCxn and endCxn at the connection sites that face each other, routed
    !! again whenever a shape it joins changes.
    use fortstd, only: STD_ERR_ARGUMENT
    use fortstd_xml, only: xml_patch_t, xml_serialize, xml_escape
    use ooxml_package, only: package_replace, package_has, package_add_rel, package_add_default, REL_IMAGE
    implicit none

    real, parameter :: PI = acos(-1.0)
    character(len=9), parameter :: FILLS(6) = [character(9) :: "solidFill", "noFill", "gradFill", "blipFill", &
        "pattFill", "grpFill"]
    ! PowerPoint's style of a shape and of a connector it inserts: theme
    ! fill and outline in accent 1, text in the light colour on shapes
    character(*), parameter :: SHAPE_STYLE = '<p:style><a:lnRef idx="2"><a:schemeClr val="accent1">' // &
        '<a:shade val="15000"/></a:schemeClr></a:lnRef><a:fillRef idx="1"><a:schemeClr val="accent1"/>' // &
        '</a:fillRef><a:effectRef idx="0"><a:schemeClr val="accent1"/></a:effectRef><a:fontRef idx="minor">' // &
        '<a:schemeClr val="lt1"/></a:fontRef></p:style>'
    character(*), parameter :: CONNECTOR_STYLE = '<p:style><a:lnRef idx="1"><a:schemeClr val="accent1"/>' // &
        '</a:lnRef><a:fillRef idx="0"><a:schemeClr val="accent1"/></a:fillRef><a:effectRef idx="0">' // &
        '<a:schemeClr val="accent1"/></a:effectRef><a:fontRef idx="minor"><a:schemeClr val="tx1"/></a:fontRef>' // &
        '</p:style>'

contains

    module subroutine pptx_shape_add(d, slide, spec, id, st)
        class(pptx_t), intent(inout) :: d
        integer, intent(in) :: slide
        type(shape_spec_t), intent(in) :: spec
        integer, intent(out) :: id
        type(status_t), intent(out) :: st
        integer :: k, tree
        character(len=:), allocatable :: geom, name
        integer(int64) :: x, y, cx, cy
        id = 0
        if (.not. sh_slide_ok(d, slide, k, tree, st)) return
        id = sh_next_id(d, k)
        geom = "rect"
        if (allocated(spec%geometry)) geom = spec%geometry
        if (len(preset_definition(geom)) == 0) then
            st = status_fail(STD_ERR_ARGUMENT, "no preset geometry " // geom)
            id = 0
            return
        end if
        name = sh_default_name(geom, id)
        if (allocated(spec%name)) name = spec%name
        ! a new shape of PowerPoint's default size in the slide's middle
        cx = 1828800
        cy = 914400
        if (spec%text_box) name = "TextBox " // itoa(id - 1)
        if (allocated(spec%name)) name = spec%name
        if (spec%cx /= SHAPE_UNSET) cx = spec%cx
        if (spec%cy /= SHAPE_UNSET) cy = spec%cy
        x = (d%slide_w - cx) / 2
        y = (d%slide_h - cy) / 2
        if (spec%x /= SHAPE_UNSET) x = spec%x
        if (spec%y /= SHAPE_UNSET) y = spec%y
        call sh_commit(d, k, [sh_patch(d%parts(k)%xml%nodes(tree)%close_lo, d%parts(k)%xml%nodes(tree)%close_lo - 1, &
            '<p:sp><p:nvSpPr><p:cNvPr id="' // itoa(id) // '" name="' // xml_escape(name) // '"/>' // &
            merge('<p:cNvSpPr txBox="1"/>', '<p:cNvSpPr/>          ', spec%text_box) // &
            '<p:nvPr/></p:nvSpPr><p:spPr>' // sh_xfrm(x, y, cx, cy, spec%rotation, .false., .false.) // &
            '<a:prstGeom prst="' // geom // '"><a:avLst/></a:prstGeom>' // sh_fill(spec%fill) // &
            sh_ln(spec%line, spec%line_w, sh_dash(spec%dash)) // '</p:spPr>' // trim(merge(repeat(" ", len(SHAPE_STYLE)), SHAPE_STYLE, &
            spec%text_box)) // sh_text_body(spec%text, spec%text_size, spec%text_color) // '</p:sp>')], st)
    end subroutine pptx_shape_add

    module subroutine pptx_table_add(d, slide, rows, cols, id, st)
        !! An empty table of `rows` by `cols` in the slide's middle, as
        !! PowerPoint inserts one: two thirds of the slide wide, rows of its
        !! default height (0.4 in), every cell lined thinly in the text colour.
        class(pptx_t), intent(inout) :: d
        integer, intent(in) :: slide, rows, cols
        integer, intent(out) :: id
        type(status_t), intent(out) :: st
        character(*), parameter :: LINE = '<a:solidFill><a:schemeClr val="tx1"/></a:solidFill>'
        character(len=:), allocatable :: xml, cell, edges
        integer(int64) :: x, y, cx, cy, col_w
        integer :: k, tree, r, c
        id = 0
        if (rows < 1 .or. cols < 1 .or. rows > 100 .or. cols > 75) then
            st = status_fail(STD_ERR_ARGUMENT, "a table has 1 to 100 rows and 1 to 75 columns")
            return
        end if
        if (.not. sh_slide_ok(d, slide, k, tree, st)) return
        id = sh_next_id(d, k)
        col_w = (2 * d%slide_w / 3) / cols
        cx = col_w * cols
        cy = 370840_int64 * rows
        x = (d%slide_w - cx) / 2
        y = max(0_int64, (d%slide_h - cy) / 2)
        edges = '<a:lnL w="12700">' // LINE // '</a:lnL><a:lnR w="12700">' // LINE // '</a:lnR>' // &
            '<a:lnT w="12700">' // LINE // '</a:lnT><a:lnB w="12700">' // LINE // '</a:lnB>'
        cell = '<a:tc><a:txBody><a:bodyPr/><a:lstStyle/><a:p><a:endParaRPr lang="en-US"/></a:p></a:txBody>' // &
            '<a:tcPr>' // edges // '</a:tcPr></a:tc>'
        xml = '<p:graphicFrame><p:nvGraphicFramePr><p:cNvPr id="' // itoa(id) // '" name="Table ' // &
            itoa(id - 1) // '"/><p:cNvGraphicFramePr><a:graphicFrameLocks noGrp="1"/></p:cNvGraphicFramePr>' // &
            '<p:nvPr/></p:nvGraphicFramePr><p:xfrm><a:off x="' // itoa(int(x)) // '" y="' // itoa(int(y)) // &
            '"/><a:ext cx="' // itoa(int(cx)) // '" cy="' // itoa(int(cy)) // '"/></p:xfrm><a:graphic>' // &
            '<a:graphicData uri="http://schemas.openxmlformats.org/drawingml/2006/table"><a:tbl>' // &
            '<a:tblPr firstRow="1" bandRow="1"/><a:tblGrid>'
        do c = 1, cols
            xml = xml // '<a:gridCol w="' // itoa(int(col_w)) // '"/>'
        end do
        xml = xml // '</a:tblGrid>'
        do r = 1, rows
            xml = xml // '<a:tr h="370840">' // repeat(cell, cols) // '</a:tr>'
        end do
        xml = xml // '</a:tbl></a:graphicData></a:graphic></p:graphicFrame>'
        call sh_commit(d, k, [sh_patch(d%parts(k)%xml%nodes(tree)%close_lo, d%parts(k)%xml%nodes(tree)%close_lo - 1, &
            xml)], st)
    end subroutine pptx_table_add

    module subroutine pptx_picture_add(d, slide, bytes, ext, cx, cy, id, st)
        !! A picture from `bytes` of an image with file extension `ext` (png,
        !! jpeg, gif, bmp), stored as a new media part and shown cx by cy EMU
        !! in the slide's middle, scaled down to fit the slide.
        class(pptx_t), intent(inout) :: d
        integer, intent(in) :: slide
        integer(int8), intent(in) :: bytes(:)
        character(*), intent(in) :: ext
        integer(int64), intent(in) :: cx, cy
        integer, intent(out) :: id
        type(status_t), intent(out) :: st
        character(len=:), allocatable :: media, ctype, rid
        integer(int64) :: w, h, x, y
        real :: f
        integer :: k, tree, n
        id = 0
        select case (ext)
        case ("png")
            ctype = "image/png"
        case ("jpg", "jpeg")
            ctype = "image/jpeg"
        case ("gif")
            ctype = "image/gif"
        case ("bmp")
            ctype = "image/bmp"
        case default
            st = status_fail(STD_ERR_ARGUMENT, "pictures of type " // ext // " are not supported")
            return
        end select
        if (.not. sh_slide_ok(d, slide, k, tree, st)) return
        n = 0
        do
            n = n + 1
            media = "ppt/media/image" // itoa(n) // "." // ext
            if (.not. package_has(d%pkg, media)) exit
        end do
        call package_replace(d%pkg, media, transfer(bytes, repeat(" ", size(bytes))))
        call package_add_default(d%pkg, ext, ctype)
        call package_add_rel(d%pkg, d%parts(k)%name, REL_IMAGE, "../media/image" // itoa(n) // "." // ext, rid)
        id = sh_next_id(d, k)
        w = max(1_int64, cx)
        h = max(1_int64, cy)
        f = min(1.0, real(d%slide_w) / real(w), real(d%slide_h) / real(h))
        w = int(w * f, int64)
        h = int(h * f, int64)
        x = (d%slide_w - w) / 2
        y = (d%slide_h - h) / 2
        call sh_commit(d, k, [sh_patch(d%parts(k)%xml%nodes(tree)%close_lo, d%parts(k)%xml%nodes(tree)%close_lo - 1, &
            '<p:pic><p:nvPicPr><p:cNvPr id="' // itoa(id) // '" name="Picture ' // itoa(id - 1) // '"/>' // &
            '<p:cNvPicPr><a:picLocks noChangeAspect="1"/></p:cNvPicPr><p:nvPr/></p:nvPicPr><p:blipFill>' // &
            '<a:blip r:embed="' // rid // '"/><a:stretch><a:fillRect/></a:stretch></p:blipFill><p:spPr>' // &
            sh_xfrm(x, y, w, h, 0.0, .false., .false.) // '<a:prstGeom prst="rect"><a:avLst/></a:prstGeom>' // &
            '</p:spPr></p:pic>')], st)
    end subroutine pptx_picture_add

    module subroutine pptx_shape_set(d, slide, id, spec, st)
        class(pptx_t), intent(inout) :: d
        integer, intent(in) :: slide, id
        type(shape_spec_t), intent(in) :: spec
        type(status_t), intent(out) :: st
        integer :: k, tree, el, spr, xf, geo, fill, ln, nv, j, n
        type(xml_patch_t), allocatable :: p(:)
        integer(int64) :: x, y, cx, cy
        real :: rot
        logical :: fh, fv
        if (.not. sh_slide_ok(d, slide, k, tree, st)) return
        el = sh_find(d, k, tree, id)
        if (el == 0) then
            st = status_fail(STD_ERR_ARGUMENT, "no shape " // itoa(id) // " on slide " // itoa(slide))
            return
        end if
        allocate (p(0))
        ! a graphic frame (a table, chart or diagram) has its frame in p:xfrm
        ! and no shape properties: only its place and size change
        if (xml_local(d%parts(k)%xml, el) == "graphicFrame") then
            xf = child(d, k, el, "xfrm")
            if (xf == 0) then
                st = status_fail(STD_ERR_ARGUMENT, "frame " // itoa(id) // " has no place to change")
                return
            end if
            call sh_frame(d, k, xf, x, y, cx, cy, rot, fh, fv)
            if (spec%x /= SHAPE_UNSET) x = spec%x
            if (spec%y /= SHAPE_UNSET) y = spec%y
            if (spec%cx /= SHAPE_UNSET) cx = spec%cx
            if (spec%cy /= SHAPE_UNSET) cy = spec%cy
            call sh_commit(d, k, [sh_patch(d%parts(k)%xml%nodes(xf)%open_lo, d%parts(k)%xml%nodes(xf)%close_hi, &
                '<p:xfrm><a:off x="' // itoa(int(x)) // '" y="' // itoa(int(y)) // '"/><a:ext cx="' // &
                itoa(int(cx)) // '" cy="' // itoa(int(cy)) // '"/></p:xfrm>')], st)
            return
        end if
        spr = child(d, k, el, "spPr")
        if (spr == 0) then
            st = status_fail(STD_ERR_ARGUMENT, "shape " // itoa(id) // " has no shape properties to change")
            return
        end if
        xf = child(d, k, spr, "xfrm")
        if (spec%x /= SHAPE_UNSET .or. spec%y /= SHAPE_UNSET .or. spec%cx /= SHAPE_UNSET .or. &
            spec%cy /= SHAPE_UNSET .or. spec%rotation > -1.0e29) then
            call sh_frame(d, k, xf, x, y, cx, cy, rot, fh, fv)
            if (spec%x /= SHAPE_UNSET) x = spec%x
            if (spec%y /= SHAPE_UNSET) y = spec%y
            if (spec%cx /= SHAPE_UNSET) cx = spec%cx
            if (spec%cy /= SHAPE_UNSET) cy = spec%cy
            if (spec%rotation > -1.0e29) rot = spec%rotation
            if (xf > 0) then
                p = [p, sh_patch(d%parts(k)%xml%nodes(xf)%open_lo, d%parts(k)%xml%nodes(xf)%close_hi, &
                    sh_xfrm(x, y, cx, cy, rot, fh, fv))]
            else
                p = [p, sh_patch(d%parts(k)%xml%nodes(spr)%open_hi + 1, d%parts(k)%xml%nodes(spr)%open_hi, &
                    sh_xfrm(x, y, cx, cy, rot, fh, fv))]
            end if
        end if
        geo = child(d, k, spr, "prstGeom")
        if (geo == 0) geo = child(d, k, spr, "custGeom")
        if (allocated(spec%geometry)) then
            if (len(preset_definition(spec%geometry)) == 0) then
                st = status_fail(STD_ERR_ARGUMENT, "no preset geometry " // spec%geometry)
                return
            end if
            if (geo > 0) p = [p, sh_patch(d%parts(k)%xml%nodes(geo)%open_lo, d%parts(k)%xml%nodes(geo)%close_hi, &
                '<a:prstGeom prst="' // spec%geometry // '"><a:avLst/></a:prstGeom>')]
        end if
        fill = 0
        do j = 1, size(FILLS)
            fill = child(d, k, spr, trim(FILLS(j)))
            if (fill > 0) exit
        end do
        if (allocated(spec%fill)) then
            if (fill > 0) then
                p = [p, sh_patch(d%parts(k)%xml%nodes(fill)%open_lo, d%parts(k)%xml%nodes(fill)%close_hi, &
                    sh_fill(spec%fill))]
            else
                ! after the geometry (or the frame), where the schema has it
                n = geo
                if (n == 0) n = xf
                if (n > 0) then
                    p = [p, sh_patch(d%parts(k)%xml%nodes(n)%close_hi + 1, d%parts(k)%xml%nodes(n)%close_hi, &
                        sh_fill(spec%fill))]
                else
                    p = [p, sh_patch(d%parts(k)%xml%nodes(spr)%open_hi + 1, d%parts(k)%xml%nodes(spr)%open_hi, &
                        sh_fill(spec%fill))]
                end if
            end if
        end if
        ln = child(d, k, spr, "ln")
        if (allocated(spec%line) .or. spec%line_w /= SHAPE_UNSET .or. allocated(spec%dash)) then
            if (ln > 0) then
                p = [p, sh_patch(d%parts(k)%xml%nodes(ln)%open_lo, d%parts(k)%xml%nodes(ln)%close_hi, &
                    sh_ln_changed(d, k, ln, spec))]
            else if (spr > 0 .and. d%parts(k)%xml%nodes(spr)%close_lo > d%parts(k)%xml%nodes(spr)%open_hi) then
                ! after the fill and geometry: at the end of the properties
                ! unless effects follow
                p = [p, sh_patch(sh_ln_place(d, k, spr), sh_ln_place(d, k, spr) - 1, &
                    sh_ln(spec%line, spec%line_w, sh_dash(spec%dash)))]
            end if
        end if
        if (allocated(spec%name)) then
            nv = sh_cnvpr(d, k, el)
            if (nv > 0) p = [p, sh_name_patch(d, k, nv, spec%name)]
        end if
        if (allocated(spec%text)) then
            n = child(d, k, el, "txBody")
            if (n > 0) then
                p = [p, sh_patch(d%parts(k)%xml%nodes(n)%open_lo, d%parts(k)%xml%nodes(n)%close_hi, &
                    sh_text_body(spec%text, spec%text_size, spec%text_color))]
            else
                p = [p, sh_patch(d%parts(k)%xml%nodes(el)%close_lo, d%parts(k)%xml%nodes(el)%close_lo - 1, &
                    sh_text_body(spec%text, spec%text_size, spec%text_color))]
            end if
        end if
        if (size(p) == 0) then
            st = status_t()
            return
        end if
        call sh_commit(d, k, p, st)
        if (st%ok()) call sh_reroute(d, slide, id, st)
    end subroutine pptx_shape_set

    module subroutine pptx_shape_delete(d, slide, id, st)
        class(pptx_t), intent(inout) :: d
        integer, intent(in) :: slide, id
        type(status_t), intent(out) :: st
        integer :: k, tree, el
        type(xml_patch_t), allocatable :: p(:)
        integer :: c, ends
        if (.not. sh_slide_ok(d, slide, k, tree, st)) return
        el = sh_find(d, k, tree, id)
        if (el == 0) then
            st = status_fail(STD_ERR_ARGUMENT, "no shape " // itoa(id) // " on slide " // itoa(slide))
            return
        end if
        p = [sh_patch(d%parts(k)%xml%nodes(el)%open_lo, d%parts(k)%xml%nodes(el)%close_hi, "")]
        ! connectors lose their glue to it, as in PowerPoint
        c = d%parts(k)%xml%nodes(tree)%first
        do while (c > 0)
            if (d%parts(k)%xml%nodes(c)%kind == XML_ELEMENT .and. c /= el) then
                if (xml_local(d%parts(k)%xml, c) == "cxnSp") then
                    ends = path(d, k, c, [character(10) :: "nvCxnSpPr", "cNvCxnSpPr", "stCxn"])
                    if (ends > 0) then
                        if (nint(num(at(d, k, ends, "id"))) == id) p = [p, sh_patch(d%parts(k)%xml%nodes(ends)%open_lo, &
                            d%parts(k)%xml%nodes(ends)%close_hi, "")]
                    end if
                    ends = path(d, k, c, [character(10) :: "nvCxnSpPr", "cNvCxnSpPr", "endCxn"])
                    if (ends > 0) then
                        if (nint(num(at(d, k, ends, "id"))) == id) p = [p, sh_patch(d%parts(k)%xml%nodes(ends)%open_lo, &
                            d%parts(k)%xml%nodes(ends)%close_hi, "")]
                    end if
                end if
            end if
            c = d%parts(k)%xml%nodes(c)%next
        end do
        call sh_commit(d, k, p, st)
    end subroutine pptx_shape_delete

    module subroutine pptx_shape_order(d, slide, id, where, st)
        !! Shape id of the slide drawn in front of all others (front),
        !! behind all (back), or one step forward or backward among the
        !! slide's shapes.
        class(pptx_t), intent(inout) :: d
        integer, intent(in) :: slide, id
        character(*), intent(in) :: where
        type(status_t), intent(out) :: st
        integer :: k, tree, el, c, n, at
        integer, allocatable :: kids(:)
        type(xml_patch_t), allocatable :: p(:)
        character(len=:), allocatable :: moved
        if (.not. sh_slide_ok(d, slide, k, tree, st)) return
        el = sh_find(d, k, tree, id)
        if (el == 0) then
            st = status_fail(STD_ERR_ARGUMENT, "no shape " // itoa(id) // " on slide " // itoa(slide))
            return
        end if
        ! the drawn children of the tree, in order
        allocate (kids(0))
        c = d%parts(k)%xml%nodes(tree)%first
        do while (c > 0)
            if (d%parts(k)%xml%nodes(c)%kind == XML_ELEMENT) then
                select case (xml_local(d%parts(k)%xml, c))
                case ("sp", "pic", "grpSp", "graphicFrame", "cxnSp", "AlternateContent", "contentPart")
                    kids = [kids, c]
                end select
            end if
            c = d%parts(k)%xml%nodes(c)%next
        end do
        n = size(kids)
        at = findloc(kids, el, 1)
        select case (where)
        case ("front"); c = kids(n)
        case ("back"); c = kids(1)
        case ("forward"); c = kids(min(n, at + 1))
        case ("backward"); c = kids(max(1, at - 1))
        case default
            st = status_fail(STD_ERR_ARGUMENT, "order is front, back, forward or backward")
            return
        end select
        if (c == el) return
        associate (x => d%parts(k)%xml)
            moved = x%text(x%nodes(el)%open_lo:x%nodes(el)%close_hi)
            if (findloc(kids, c, 1) > at) then
                ! after the shape it passes
                p = [sh_patch(x%nodes(el)%open_lo, x%nodes(el)%close_hi, ""), &
                    sh_patch(x%nodes(c)%close_hi + 1, x%nodes(c)%close_hi, moved)]
            else
                p = [sh_patch(x%nodes(c)%open_lo, x%nodes(c)%open_lo - 1, moved), &
                    sh_patch(x%nodes(el)%open_lo, x%nodes(el)%close_hi, "")]
            end if
        end associate
        call sh_commit(d, k, p, st)
    end subroutine pptx_shape_order

    module subroutine pptx_shape_connect(d, slide, from, to, spec, id, st)
        class(pptx_t), intent(inout) :: d
        integer, intent(in) :: slide, from, to
        type(shape_spec_t), intent(in) :: spec
        integer, intent(out) :: id
        type(status_t), intent(out) :: st
        integer :: k, tree, a, b, ia, ib
        character(len=:), allocatable :: route, name
        real, allocatable :: segs(:, :), boxes(:, :)
        id = 0
        if (.not. sh_slide_ok(d, slide, k, tree, st)) return
        a = sh_model(d, slide, from)
        b = sh_model(d, slide, to)
        if (a == 0 .or. b == 0 .or. from == to) then
            st = status_fail(STD_ERR_ARGUMENT, "a connector joins two shapes of slide " // itoa(slide) // &
                "; no shape " // itoa(merge(from, to, a == 0)))
            return
        end if
        route = "straight"
        if (allocated(spec%route)) route = spec%route
        if (all(route /= [character(8) :: "straight", "elbow", "curved"])) then
            st = status_fail(STD_ERR_ARGUMENT, "a connector is straight, elbow or curved, not " // route)
            return
        end if
        call sh_scene(d, k, tree, slide, 0, a, b, segs, boxes)
        if (allocated(spec%from_side) .and. allocated(spec%to_side)) then
            call sh_sites(d%shapes(a), d%shapes(b), route, sh_busy(d, k, tree, from, 0), sh_busy(d, k, tree, to, 0), &
                segs, boxes, ia, ib, side_a=spec%from_side, side_b=spec%to_side)
        else if (allocated(spec%from_side)) then
            call sh_sites(d%shapes(a), d%shapes(b), route, sh_busy(d, k, tree, from, 0), sh_busy(d, k, tree, to, 0), &
                segs, boxes, ia, ib, side_a=spec%from_side)
        else if (allocated(spec%to_side)) then
            call sh_sites(d%shapes(a), d%shapes(b), route, sh_busy(d, k, tree, from, 0), sh_busy(d, k, tree, to, 0), &
                segs, boxes, ia, ib, side_b=spec%to_side)
        else
            call sh_sites(d%shapes(a), d%shapes(b), route, sh_busy(d, k, tree, from, 0), sh_busy(d, k, tree, to, 0), &
                segs, boxes, ia, ib)
        end if
        id = sh_next_id(d, k)
        name = "Connector " // itoa(id - 1)
        if (allocated(spec%name)) name = spec%name
        call sh_commit(d, k, [sh_patch(d%parts(k)%xml%nodes(tree)%close_lo, d%parts(k)%xml%nodes(tree)%close_lo - 1, &
            '<p:cxnSp><p:nvCxnSpPr><p:cNvPr id="' // itoa(id) // '" name="' // xml_escape(name) // '"/>' // &
            '<p:cNvCxnSpPr><a:stCxn id="' // itoa(from) // '" idx="' // itoa(ia - 1) // '"/><a:endCxn id="' // &
            itoa(to) // '" idx="' // itoa(ib - 1) // '"/></p:cNvCxnSpPr><p:nvPr/></p:nvCxnSpPr><p:spPr>' // &
            sh_route(d%shapes(a), ia, d%shapes(b), ib, route) // &
            sh_ln(spec%line, spec%line_w, sh_dash(spec%dash) // sh_ends(spec%head, spec%tail)) // '</p:spPr>' // &
            CONNECTOR_STYLE // &
            '</p:cxnSp>')], st)
    end subroutine pptx_shape_connect

    ! --- connectors ---------------------------------------------------------------------------

    subroutine sh_reroute(d, slide, id, st)
        !! The connectors glued to shape `id` routed again from where their
        !! shapes now stand, at the sites that now face each other.
        class(pptx_t), intent(inout) :: d
        integer, intent(in) :: slide, id
        type(status_t), intent(out) :: st
        integer :: k, tree, c, s0, s1, a, b, ia, ib, sp, xf, g
        type(xml_patch_t), allocatable :: p(:)
        character(len=:), allocatable :: route
        real, allocatable :: segs(:, :), boxes(:, :)
        st = status_t()
        if (.not. sh_slide_ok(d, slide, k, tree, st)) return
        allocate (p(0))
        c = d%parts(k)%xml%nodes(tree)%first
        do while (c > 0)
            if (d%parts(k)%xml%nodes(c)%kind == XML_ELEMENT) then
                if (xml_local(d%parts(k)%xml, c) == "cxnSp") then
                    s0 = path(d, k, c, [character(10) :: "nvCxnSpPr", "cNvCxnSpPr", "stCxn"])
                    s1 = path(d, k, c, [character(10) :: "nvCxnSpPr", "cNvCxnSpPr", "endCxn"])
                    if (s0 > 0 .and. s1 > 0) then
                        if (nint(num(at(d, k, s0, "id"))) == id .or. nint(num(at(d, k, s1, "id"))) == id) then
                            a = sh_model(d, slide, nint(num(at(d, k, s0, "id"))))
                            b = sh_model(d, slide, nint(num(at(d, k, s1, "id"))))
                            sp = child(d, k, c, "spPr")
                            xf = child(d, k, sp, "xfrm")
                            g = child(d, k, sp, "prstGeom")
                            if (a > 0 .and. b > 0 .and. xf > 0 .and. g > 0) then
                                route = "straight"
                                if (index(at(d, k, g, "prst"), "bent") == 1) route = "elbow"
                                if (index(at(d, k, g, "prst"), "curved") == 1) route = "curved"
                                call sh_scene(d, k, tree, slide, c, a, b, segs, boxes)
                                call sh_sites(d%shapes(a), d%shapes(b), route, &
                                    sh_busy(d, k, tree, nint(num(at(d, k, s0, "id"))), c), &
                                    sh_busy(d, k, tree, nint(num(at(d, k, s1, "id"))), c), segs, boxes, ia, ib)
                                p = [p, sh_patch(d%parts(k)%xml%nodes(s0)%open_lo, d%parts(k)%xml%nodes(s0)%close_hi, &
                                    '<a:stCxn id="' // at(d, k, s0, "id") // '" idx="' // itoa(ia - 1) // '"/>'), &
                                    sh_patch(d%parts(k)%xml%nodes(s1)%open_lo, d%parts(k)%xml%nodes(s1)%close_hi, &
                                    '<a:endCxn id="' // at(d, k, s1, "id") // '" idx="' // itoa(ib - 1) // '"/>'), &
                                    sh_patch(d%parts(k)%xml%nodes(xf)%open_lo, d%parts(k)%xml%nodes(g)%close_hi, &
                                    sh_route(d%shapes(a), ia, d%shapes(b), ib, route))]
                                ! its label (a text box named after it) beside its new end
                                call follow(c, b, ib)
                            end if
                        end if
                    end if
                end if
            end if
            c = d%parts(k)%xml%nodes(c)%next
        end do
        if (size(p) > 0) call sh_commit(d, k, p, st)
    contains
        subroutine follow(cxn, b, ib)
            !! The text box named "<connector's name> label", if there is
            !! one, moved to just before the connector's end at site ib of
            !! shape b: above the way into a top side, beside the others.
            integer, intent(in) :: cxn, b, ib
            integer :: nv, el, m, lxf
            real, allocatable :: sites(:, :)
            real :: q(2), n(2), w, h, x, y
            real, parameter :: GAP = 2.0 * 12700.0
            nv = sh_cnvpr(d, k, cxn)
            if (nv == 0) return
            el = sh_find_name(d, k, tree, at(d, k, nv, "name") // " label")
            if (el == 0) return
            m = sh_model(d, slide, nint(num(at(d, k, sh_cnvpr(d, k, el), "id"))))
            lxf = child(d, k, child(d, k, el, "spPr"), "xfrm")
            if (m == 0 .or. lxf == 0) return
            sites = sh_site_points(d%shapes(b))
            q = sites(:, ib)
            n = sh_side(d%shapes(b), q)
            w = real(d%shapes(m)%cx)
            h = real(d%shapes(m)%cy)
            x = q(1) + 2 * GAP
            y = q(2) - h - GAP
            if (n(2) > 0.0) y = q(2) + GAP
            if (n(1) < 0.0) x = q(1) - w - GAP
            if (n(1) > 0.0) x = q(1) + GAP
            p = [p, sh_patch(d%parts(k)%xml%nodes(lxf)%open_lo, d%parts(k)%xml%nodes(lxf)%close_hi, &
                sh_xfrm(nint(x, int64), nint(y, int64), d%shapes(m)%cx, d%shapes(m)%cy, -1.0e30, .false., .false.))]
        end subroutine follow
    end subroutine sh_reroute

    integer function sh_find_name(d, k, tree, name) result(el)
        !! The element of the shape named `name` in the shape tree, 0 if none.
        class(pptx_t), intent(in) :: d
        integer, intent(in) :: k, tree
        character(*), intent(in) :: name
        integer :: n, c
        el = 0
        do n = tree + 1, subtree_end(d, k, tree)
            if (d%parts(k)%xml%nodes(n)%kind /= XML_ELEMENT) cycle
            select case (xml_local(d%parts(k)%xml, n))
            case ("sp", "cxnSp", "pic", "graphicFrame", "grpSp")
                c = sh_cnvpr(d, k, n)
                if (c == 0) cycle
                if (at(d, k, c, "name") == name) then
                    el = n
                    return
                end if
            end select
        end do
    end function sh_find_name

    subroutine sh_sites(a, b, route, busy_a, busy_b, segs, boxes, ia, ib, side_a, side_b)
        !! The connection sites of shapes a and b a connector of `route`
        !! joins: of all pairs, the shortest way that leaves and enters each
        !! shape across the side its site is on, with the fewest bends for
        !! an elbow or curve (one where the sides allow it, as from a
        !! decision's corner down onto the next step), leaving towards the
        !! other shape, avoiding the diagonal sites of ellipses, sites other
        !! connectors take, crossing or running along other connectors and
        !! passing through other shapes.
        type(shape_t), intent(in) :: a, b
        character(*), intent(in) :: route
        ! sites (from 1) other connectors already use on a and b
        integer, intent(in) :: busy_a(:), busy_b(:)
        ! the other connectors' segments and the other shapes' frames on the
        ! slide (x1, y1, x2, y2), which a good way neither crosses nor runs
        ! along or through
        real, intent(in) :: segs(:, :), boxes(:, :)
        integer, intent(out) :: ia, ib
        ! the sides asked for, if any
        character(*), intent(in), optional :: side_a, side_b
        real, allocatable :: sa(:, :), sb(:, :)
        real :: best, cost, d(2), n1(2), n2(2), scale, towards(2)
        integer :: i, j
        sa = sh_site_points(a)
        sb = sh_site_points(b)
        scale = (real(a%cx) + real(a%cy) + real(b%cx) + real(b%cy)) / 4
        ia = 1
        ib = 1
        best = huge(1.0)
        do i = 1, size(sa, 2)
            n1 = sh_side(a, sa(:, i))
            do j = 1, size(sb, 2)
                n2 = sh_side(b, sb(:, j))
                d = sb(:, j) - sa(:, i)
                if (route == "straight") then
                    cost = norm2(d)
                    if (dot_product(n1, d) <= 0.0) cost = cost + 10 * scale
                    if (dot_product(n2, -d) <= 0.0) cost = cost + 10 * scale
                else
                    cost = abs(d(1)) + abs(d(2)) + sh_bends(n1, n2, d, scale)
                end if
                if (all(n1 == 0.0)) cost = cost + 2 * scale
                if (all(n2 == 0.0)) cost = cost + 2 * scale
                cost = cost + sh_clash(sh_way(sa(:, i), n1, sb(:, j), n2, route), segs, boxes, scale)
                if (present(side_a)) then
                    if (.not. on_side(n1, side_a)) cost = cost + 100 * scale
                end if
                if (present(side_b)) then
                    if (.not. on_side(n2, side_b)) cost = cost + 100 * scale
                end if
                if (any(busy_a == i)) cost = cost + 0.8 * scale
                if (any(busy_b == j)) cost = cost + 0.8 * scale
                ! out of each shape towards the other's centre
                towards = [real(b%x - a%x) + real(b%cx - a%cx) / 2, real(b%y - a%y) + real(b%cy - a%cy) / 2]
                if (norm2(towards) > 0.0) then
                    towards = towards / norm2(towards)
                    cost = cost + 0.3 * scale * (2.0 - dot_product(n1, towards) + dot_product(n2, towards))
                end if
                if (cost < best - 1.0) then
                    best = cost
                    ia = i
                    ib = j
                end if
            end do
        end do
    contains
        logical function on_side(n, side)
            real, intent(in) :: n(2)
            character(*), intent(in) :: side
            select case (side)
            case ("top"); on_side = n(2) < 0.0
            case ("bottom"); on_side = n(2) > 0.0
            case ("left"); on_side = n(1) < 0.0
            case ("right"); on_side = n(1) > 0.0
            case default; on_side = .true.
            end select
        end function on_side
    end subroutine sh_sites

    function sh_way(p1, n1, p2, n2, route) result(w)
        !! The corners of a connector's way from p1 leaving along n1 to p2
        !! entered against n2, as the connector presets draw it (the middle
        !! of a two-bend way halfway).
        real, intent(in) :: p1(2), n1(2), p2(2), n2(2)
        character(*), intent(in) :: route
        real, allocatable :: w(:, :)
        real :: m
        if (route == "straight" .or. all(n1 == 0.0) .or. all(n2 == 0.0)) then
            w = reshape([p1, p2], [2, 2])
        else if (n1(1) /= 0.0 .and. n2(2) /= 0.0) then
            w = reshape([p1, p2(1), p1(2), p2], [2, 3])
        else if (n1(2) /= 0.0 .and. n2(1) /= 0.0) then
            w = reshape([p1, p1(1), p2(2), p2], [2, 3])
        else if (n1(1) /= 0.0) then
            m = (p1(1) + p2(1)) / 2
            w = reshape([p1, m, p1(2), m, p2(2), p2], [2, 4])
        else
            m = (p1(2) + p2(2)) / 2
            w = reshape([p1, p1(1), m, p2(1), m, p2], [2, 4])
        end if
    end function sh_way

    real function sh_clash(w, segs, boxes, scale) result(c)
        !! What way w costs for each crossing of another connector, each
        !! stretch along one and each shape it passes through.
        real, intent(in) :: w(:, :), segs(:, :), boxes(:, :), scale
        integer :: i, j
        c = 0.0
        do i = 1, size(w, 2) - 1
            do j = 1, size(segs, 2)
                if (sh_along(w(:, i), w(:, i + 1), segs(1:2, j), segs(3:4, j))) then
                    c = c + 2.0 * scale
                else if (sh_cross(w(:, i), w(:, i + 1), segs(1:2, j), segs(3:4, j))) then
                    c = c + 1.0 * scale
                end if
            end do
            do j = 1, size(boxes, 2)
                if (sh_through(w(:, i), w(:, i + 1), boxes(:, j))) c = c + 3.0 * scale
            end do
        end do
    end function sh_clash

    logical function sh_cross(a, b, p, q)
        !! Whether segments ab and pq cross or meet (within half a point).
        real, intent(in) :: a(2), b(2), p(2), q(2)
        real :: d1, d2, d3, d4
        integer :: k
        real :: t
        d1 = turn(p, q, a)
        d2 = turn(p, q, b)
        d3 = turn(a, b, p)
        d4 = turn(a, b, q)
        sh_cross = d1 * d2 < 0.0 .and. d3 * d4 < 0.0
        if (sh_cross) return
        ! or meet: a corner of one on the other reads as a crossing too
        do k = 0, 16
            t = real(k) / 16.0
            if (gap(a + t * (b - a), p, q) < 6350.0 .or. gap(p + t * (q - p), a, b) < 6350.0) then
                sh_cross = .true.
                return
            end if
        end do
    contains
        real function gap(x, e0, e1)
            !! The distance of x from segment e0 e1.
            real, intent(in) :: x(2), e0(2), e1(2)
            real :: u, l2
            l2 = sum((e1 - e0)**2)
            u = 0.0
            if (l2 > 0.0) u = max(0.0, min(1.0, dot_product(x - e0, e1 - e0) / l2))
            gap = norm2(x - (e0 + u * (e1 - e0)))
        end function gap

        real function turn(o, e, x)
            real, intent(in) :: o(2), e(2), x(2)
            turn = (e(1) - o(1)) * (x(2) - o(2)) - (e(2) - o(2)) * (x(1) - o(1))
        end function turn
    end function sh_cross

    logical function sh_along(a, b, p, q)
        !! Whether horizontal or vertical segments ab and pq lie on one line
        !! and share more than a point (a quarter point).
        real, intent(in) :: a(2), b(2), p(2), q(2)
        real, parameter :: TOL = 3175.0
        sh_along = .false.
        if (abs(a(2) - b(2)) < TOL .and. abs(p(2) - q(2)) < TOL .and. abs(a(2) - p(2)) < TOL) then
            sh_along = min(max(a(1), b(1)), max(p(1), q(1))) - max(min(a(1), b(1)), min(p(1), q(1))) > TOL
        else if (abs(a(1) - b(1)) < TOL .and. abs(p(1) - q(1)) < TOL .and. abs(a(1) - p(1)) < TOL) then
            sh_along = min(max(a(2), b(2)), max(p(2), q(2))) - max(min(a(2), b(2)), min(p(2), q(2))) > TOL
        end if
    end function sh_along

    logical function sh_through(a, b, box)
        !! Whether segment ab passes through the inside of frame box (x1,
        !! y1, x2, y2), sampled along its length.
        real, intent(in) :: a(2), b(2), box(4)
        integer :: k
        real :: t, x(2)
        sh_through = .false.
        do k = 1, 15
            t = real(k) / 16.0
            x = a + t * (b - a)
            if (x(1) > box(1) .and. x(1) < box(3) .and. x(2) > box(2) .and. x(2) < box(4)) then
                sh_through = .true.
                return
            end if
        end do
    end function sh_through

    subroutine sh_scene(d, k, tree, slide, skip, a, b, segs, boxes)
        !! The slide's other connectors' segments (all glued ones but
        !! element `skip` and those leaving a for another shape or entering
        !! b from another) and the frames of its shapes but a and b.
        class(pptx_t), intent(in) :: d
        integer, intent(in) :: k, tree, slide, skip, a, b
        real, allocatable, intent(out) :: segs(:, :), boxes(:, :)
        integer :: c, e0, e1, sa, sb, q, j, ia, ib
        real, allocatable :: pa(:, :), pb(:, :), w(:, :)
        character(len=:), allocatable :: route, prst
        allocate (segs(4, 0), boxes(4, 0))
        c = d%parts(k)%xml%nodes(tree)%first
        do while (c > 0)
            if (d%parts(k)%xml%nodes(c)%kind == XML_ELEMENT .and. c /= skip) then
                if (xml_local(d%parts(k)%xml, c) == "cxnSp") then
                    e0 = path(d, k, c, [character(10) :: "nvCxnSpPr", "cNvCxnSpPr", "stCxn"])
                    e1 = path(d, k, c, [character(10) :: "nvCxnSpPr", "cNvCxnSpPr", "endCxn"])
                    if (e0 > 0 .and. e1 > 0) then
                        sa = sh_model(d, slide, nint(num(at(d, k, e0, "id"))))
                        sb = sh_model(d, slide, nint(num(at(d, k, e1, "id"))))
                        ! connectors fanning out of the same shape to another,
                        ! or into the same one from another, may share their
                        ! first or last stretch
                        if ((sa == a) .neqv. (sb == b)) then
                            sa = 0
                            sb = 0
                        end if
                        if (sa > 0 .and. sb > 0) then
                            pa = sh_site_points(d%shapes(sa))
                            pb = sh_site_points(d%shapes(sb))
                            ia = nint(num(at(d, k, e0, "idx"))) + 1
                            ib = nint(num(at(d, k, e1, "idx"))) + 1
                            prst = at(d, k, path(d, k, c, [character(8) :: "spPr", "prstGeom"]), "prst")
                            route = "straight"
                            if (index(prst, "bent") == 1) route = "elbow"
                            if (index(prst, "curved") == 1) route = "curved"
                            if (ia >= 1 .and. ia <= size(pa, 2) .and. ib >= 1 .and. ib <= size(pb, 2)) then
                                w = sh_way(pa(:, ia), sh_side(d%shapes(sa), pa(:, ia)), pb(:, ib), &
                                    sh_side(d%shapes(sb), pb(:, ib)), route)
                                do j = 1, size(w, 2) - 1
                                    segs = reshape([segs, w(:, j), w(:, j + 1)], [4, size(segs, 2) + 1])
                                end do
                            end if
                        end if
                    end if
                end if
            end if
            c = d%parts(k)%xml%nodes(c)%next
        end do
        if (slide < 1 .or. slide > size(d%slides)) return
        do q = 1, size(d%slides(slide)%shapes)
            j = d%slides(slide)%shapes(q)
            if (j == a .or. j == b) cycle
            if (allocated(d%shapes(j)%paths)) then
                ! connectors and lines are no obstacles
                if (size(d%shapes(j)%paths) > 0) then
                    if (d%shapes(j)%paths(1)%fill == PATH_FILL_NONE) cycle
                end if
            end if
            if (d%shapes(j)%fill < 0 .and. .not. allocated(d%shapes(j)%blocks)) cycle
            boxes = reshape([boxes, real(d%shapes(j)%x), real(d%shapes(j)%y), real(d%shapes(j)%x + d%shapes(j)%cx), &
                real(d%shapes(j)%y + d%shapes(j)%cy)], [4, size(boxes, 2) + 1])
        end do
    end subroutine sh_scene

    function sh_busy(d, k, tree, id, skip) result(sites)
        !! The sites (from 1) of shape `id` that connectors other than
        !! element `skip` are glued to.
        class(pptx_t), intent(in) :: d
        integer, intent(in) :: k, tree, id, skip
        integer, allocatable :: sites(:)
        integer :: c, e, j
        character(len=6), parameter :: ENDS(2) = [character(6) :: "stCxn", "endCxn"]
        allocate (sites(0))
        c = d%parts(k)%xml%nodes(tree)%first
        do while (c > 0)
            if (d%parts(k)%xml%nodes(c)%kind == XML_ELEMENT .and. c /= skip) then
                if (xml_local(d%parts(k)%xml, c) == "cxnSp") then
                    do j = 1, 2
                        e = path(d, k, c, [character(10) :: "nvCxnSpPr", "cNvCxnSpPr", ENDS(j)])
                        if (e == 0) cycle
                        if (nint(num(at(d, k, e, "id"))) == id) sites = [sites, nint(num(at(d, k, e, "idx"))) + 1]
                    end do
                end if
            end if
            c = d%parts(k)%xml%nodes(c)%next
        end do
    end function sh_busy

    function sh_side(s, p) result(n)
        !! The outward axis of the side point p of shape s lies on: (1, 0)
        !! right, (0, -1) top, ...; zero for a diagonal site.
        type(shape_t), intent(in) :: s
        real, intent(in) :: p(2)
        real :: n(2), u, v
        u = (p(1) - (real(s%x) + real(s%cx) / 2)) / max(1.0, real(s%cx) / 2)
        v = (p(2) - (real(s%y) + real(s%cy) / 2)) / max(1.0, real(s%cy) / 2)
        n = 0.0
        if (abs(u) > 1.25 * abs(v)) then
            n(1) = sign(1.0, u)
        else if (abs(v) > 1.25 * abs(u)) then
            n(2) = sign(1.0, v)
        end if
    end function sh_side

    real function sh_bends(n1, n2, d, scale) result(c)
        !! The cost beyond its length of an orthogonal way by d leaving
        !! along n1 and entering against n2: 0.6 of the shapes' size per
        !! bend, so one bend beats a longer way of two, and much more where
        !! the way would have to turn back.
        real, intent(in) :: n1(2), n2(2), d(2), scale
        logical :: h1, h2
        c = 0.0
        if (all(n1 == 0.0) .or. all(n2 == 0.0)) return
        h1 = n1(1) /= 0.0
        h2 = n2(1) /= 0.0
        if (h1 .neqv. h2) then
            ! one bend: out along n1, in against n2
            if (h1) then
                if (d(1) * n1(1) <= 0.0 .or. d(2) * n2(2) >= 0.0) c = 10 * scale
            else
                if (d(2) * n1(2) <= 0.0 .or. d(1) * n2(1) >= 0.0) c = 10 * scale
            end if
            c = c + 0.6 * scale
        else
            ! two bends, none when the sites line up
            if (h1) then
                if (d(1) * n1(1) <= 0.0 .or. d(1) * n2(1) >= 0.0) c = 10 * scale
                if (abs(d(2)) > 1.0) c = c + 1.2 * scale
            else
                if (d(2) * n1(2) <= 0.0 .or. d(2) * n2(2) >= 0.0) c = 10 * scale
                if (abs(d(1)) > 1.0) c = c + 1.2 * scale
            end if
        end if
    end function sh_bends

    function sh_site_points(s) result(xy)
        !! Shape s's connection sites on the slide (EMU), its frame's four
        !! sides' middles for a shape without its own.
        type(shape_t), intent(in) :: s
        real, allocatable :: xy(:, :)
        integer :: j
        real :: u, v, c, sn
        if (allocated(s%sites)) then
            if (size(s%sites, 2) > 0) then
                xy = s%sites
            else
                xy = reshape([real(s%cx) / 2, 0.0, 0.0, real(s%cy) / 2, real(s%cx) / 2, real(s%cy), &
                    real(s%cx), real(s%cy) / 2], [2, 4])
            end if
        else
            xy = reshape([real(s%cx) / 2, 0.0, 0.0, real(s%cy) / 2, real(s%cx) / 2, real(s%cy), &
                real(s%cx), real(s%cy) / 2], [2, 4])
        end if
        c = cos(s%rotation * PI / 180)
        sn = sin(s%rotation * PI / 180)
        do j = 1, size(xy, 2)
            u = xy(1, j)
            v = xy(2, j)
            if (s%flip_h) u = real(s%cx) - u
            if (s%flip_v) v = real(s%cy) - v
            u = u - real(s%cx) / 2
            v = v - real(s%cy) / 2
            xy(1, j) = real(s%x) + real(s%cx) / 2 + c * u - sn * v
            xy(2, j) = real(s%y) + real(s%cy) / 2 + sn * u + c * v
        end do
    end function sh_site_points

    function sh_route(a, ia, b, ib, route) result(x)
        !! A connector's frame and geometry from site ia of a to site ib of
        !! b: a straight line, or an elbow or curve leaving each shape
        !! across its side; PowerPoint's connector presets, turned a quarter
        !! and flipped so that their start lies at the first site.
        type(shape_t), intent(in) :: a, b
        integer, intent(in) :: ia, ib
        character(*), intent(in) :: route
        character(len=:), allocatable :: x, prst
        real, allocatable :: sa(:, :), sb(:, :)
        real :: p1(2), p2(2), ctr(2), w, h, s(2), e(2), na(2), nb(2)
        logical :: ha, hb, quarter, fh, fv, found
        integer :: f
        sa = sh_site_points(a)
        sb = sh_site_points(b)
        p1 = sa(:, ia)
        p2 = sb(:, ib)
        ctr = (p1 + p2) / 2
        ! each end leaves across a side: horizontally from a left or right
        ! side, vertically from a top or bottom one
        ha = sh_horizontal(a, p1)
        hb = sh_horizontal(b, p2)
        na = sh_side(a, p1)
        nb = sh_side(b, p2)
        if (any(na /= 0.0)) ha = na(1) /= 0.0
        if (any(nb /= 0.0)) hb = nb(1) /= 0.0
        quarter = .false.
        select case (route)
        case ("elbow")
            if (ha .eqv. hb) then
                prst = "bentConnector3"
                quarter = .not. ha
            else
                prst = "bentConnector2"
                quarter = .not. ha
            end if
        case ("curved")
            if (ha .eqv. hb) then
                prst = "curvedConnector3"
                quarter = .not. ha
            else
                prst = "curvedConnector2"
                quarter = .not. ha
            end if
        case default
            prst = "straightConnector1"
        end select
        w = abs(p2(1) - p1(1))
        h = abs(p2(2) - p1(2))
        if (quarter) then
            w = abs(p2(2) - p1(2))
            h = abs(p2(1) - p1(1))
        end if
        ! the flips that bring the preset's start (its frame's top left) to
        ! p1 and its end (bottom right) to p2
        found = .false.
        do f = 0, 3
            fh = btest(f, 0)
            fv = btest(f, 1)
            s = place([0.0, 0.0])
            e = place([w, h])
            if (norm2(s - p1) < 2.0 .and. norm2(e - p2) < 2.0) then
                found = .true.
                exit
            end if
        end do
        if (.not. found) then
            fh = .false.
            fv = .false.
        end if
        x = sh_xfrm(nint(ctr(1) - w / 2, int64), nint(ctr(2) - h / 2, int64), nint(w, int64), nint(h, int64), &
            merge(90.0, 0.0, quarter), fh, fv) // '<a:prstGeom prst="' // prst // '"><a:avLst/></a:prstGeom>'
    contains
        function place(q) result(g)
            real, intent(in) :: q(2)
            real :: g(2), u, v
            u = q(1) - w / 2
            v = q(2) - h / 2
            if (fh) u = -u
            if (fv) v = -v
            if (quarter) then
                g = ctr + [-v, u]
            else
                g = ctr + [u, v]
            end if
        end function place
    end function sh_route

    logical function sh_horizontal(s, p)
        !! Whether point p on shape s's outline lies on a left or right side
        !! rather than on the top or bottom.
        type(shape_t), intent(in) :: s
        real, intent(in) :: p(2)
        real :: dx, dy
        dx = abs(p(1) - (real(s%x) + real(s%cx) / 2)) / max(1.0, real(s%cx))
        dy = abs(p(2) - (real(s%y) + real(s%cy) / 2)) / max(1.0, real(s%cy))
        sh_horizontal = dx >= dy
    end function sh_horizontal

    function sh_dash(dash) result(x)
        !! A preset dash for an outline ("solid" for none), "" for none asked.
        character(len=:), allocatable, intent(in) :: dash
        character(len=:), allocatable :: x
        x = ""
        if (.not. allocated(dash)) return
        if (len(dash) == 0) return
        x = '<a:prstDash val="' // dash // '"/>'
    end function sh_dash

    function sh_ends(head, tail) result(x)
        !! A line's arrowheads at its start (head) and end (tail).
        logical, intent(in) :: head, tail
        character(len=:), allocatable :: x
        x = ""
        if (head) x = x // '<a:headEnd type="triangle"/>'
        if (tail) x = x // '<a:tailEnd type="triangle"/>'
    end function sh_ends

    ! --- the slide's XML ----------------------------------------------------------------------

    logical function sh_slide_ok(d, slide, k, tree, st) result(ok)
        class(pptx_t), intent(in) :: d
        integer, intent(in) :: slide
        integer, intent(out) :: k, tree
        type(status_t), intent(out) :: st
        st = status_t()
        k = 0
        tree = 0
        ok = .false.
        if (.not. allocated(d%slide_part)) then
            st = status_fail(STD_ERR_ARGUMENT, "no slides")
            return
        end if
        if (slide < 1 .or. slide > size(d%slide_part)) then
            st = status_fail(STD_ERR_ARGUMENT, "no slide " // itoa(slide) // "; the deck has " // &
                itoa(size(d%slide_part)))
            return
        end if
        k = d%slide_part(slide)
        tree = path(d, k, d%parts(k)%xml%root, [character(8) :: "cSld", "spTree"])
        if (tree == 0) then
            st = status_fail(STD_ERR_ARGUMENT, "slide " // itoa(slide) // " has no shape tree")
            return
        end if
        if (d%parts(k)%xml%nodes(tree)%close_lo <= d%parts(k)%xml%nodes(tree)%open_hi) then
            st = status_fail(STD_ERR_ARGUMENT, "slide " // itoa(slide) // " has an empty shape tree")
            return
        end if
        ok = .true.
    end function sh_slide_ok

    integer function sh_find(d, k, tree, id) result(el)
        !! The element of the shape with id `id` in shape tree `tree`, in
        !! groups too.
        class(pptx_t), intent(in) :: d
        integer, intent(in) :: k, tree, id
        integer :: n, c
        el = 0
        do n = tree + 1, subtree_end(d, k, tree)
            if (d%parts(k)%xml%nodes(n)%kind /= XML_ELEMENT) cycle
            select case (xml_local(d%parts(k)%xml, n))
            case ("sp", "cxnSp", "pic", "graphicFrame", "grpSp")
                c = sh_cnvpr(d, k, n)
                if (c == 0) cycle
                if (nint(num(at(d, k, c, "id"))) == id) then
                    el = n
                    return
                end if
            end select
        end do
    end function sh_find

    integer function sh_cnvpr(d, k, el) result(c)
        !! A shape element's p:cNvPr.
        class(pptx_t), intent(in) :: d
        integer, intent(in) :: k, el
        integer :: nv
        c = 0
        nv = d%parts(k)%xml%nodes(el)%first
        do while (nv > 0)
            if (d%parts(k)%xml%nodes(nv)%kind == XML_ELEMENT) then
                if (index(xml_local(d%parts(k)%xml, nv), "nv") == 1) exit
            end if
            nv = d%parts(k)%xml%nodes(nv)%next
        end do
        if (nv > 0) c = child(d, k, nv, "cNvPr")
    end function sh_cnvpr

    integer function sh_next_id(d, k) result(id)
        !! One more than the largest shape id on slide part k.
        class(pptx_t), intent(in) :: d
        integer, intent(in) :: k
        integer :: n
        id = 1
        do n = 1, d%parts(k)%xml%n
            if (d%parts(k)%xml%nodes(n)%kind /= XML_ELEMENT) cycle
            if (xml_local(d%parts(k)%xml, n) /= "cNvPr") cycle
            id = max(id, nint(num(at(d, k, n, "id"))))
        end do
        id = id + 1
    end function sh_next_id

    integer function sh_model(d, slide, id) result(j)
        !! The model's shape with id `id` on the slide, 0 if none.
        class(pptx_t), intent(in) :: d
        integer, intent(in) :: slide, id
        integer :: q
        j = 0
        if (slide < 1 .or. slide > size(d%slides)) return
        if (.not. allocated(d%slides(slide)%shapes)) return
        do q = 1, size(d%slides(slide)%shapes)
            if (d%shapes(d%slides(slide)%shapes(q))%id == id) then
                j = d%slides(slide)%shapes(q)
                return
            end if
        end do
    end function sh_model

    subroutine sh_frame(d, k, xf, x, y, cx, cy, rot, fh, fv)
        !! The frame an a:xfrm gives, zeros without one.
        class(pptx_t), intent(in) :: d
        integer, intent(in) :: k, xf
        integer(int64), intent(out) :: x, y, cx, cy
        real, intent(out) :: rot
        logical, intent(out) :: fh, fv
        x = 0
        y = 0
        cx = 0
        cy = 0
        rot = 0
        fh = .false.
        fv = .false.
        if (xf == 0) return
        x = nint(num(at(d, k, child(d, k, xf, "off"), "x")), int64)
        y = nint(num(at(d, k, child(d, k, xf, "off"), "y")), int64)
        cx = nint(num(at(d, k, child(d, k, xf, "ext"), "cx")), int64)
        cy = nint(num(at(d, k, child(d, k, xf, "ext"), "cy")), int64)
        rot = real(num(at(d, k, xf, "rot"))) / 60000.0
        fh = at(d, k, xf, "flipH") == "1"
        fv = at(d, k, xf, "flipV") == "1"
    end subroutine sh_frame

    integer function sh_ln_place(d, k, spr) result(pos)
        !! Where a new a:ln goes in spPr: before its effects, else at its end.
        class(pptx_t), intent(in) :: d
        integer, intent(in) :: k, spr
        integer :: c
        pos = d%parts(k)%xml%nodes(spr)%close_lo
        c = d%parts(k)%xml%nodes(spr)%first
        do while (c > 0)
            if (d%parts(k)%xml%nodes(c)%kind == XML_ELEMENT) then
                select case (xml_local(d%parts(k)%xml, c))
                case ("effectLst", "effectDag", "scene3d", "sp3d", "extLst")
                    pos = d%parts(k)%xml%nodes(c)%open_lo
                    return
                end select
            end if
            c = d%parts(k)%xml%nodes(c)%next
        end do
    end function sh_ln_place

    function sh_ln_changed(d, k, ln, spec) result(x)
        !! An a:ln with the width, colour and dash asked for, its other
        !! children (joins, arrowheads) kept.
        class(pptx_t), intent(in) :: d
        integer, intent(in) :: k, ln
        type(shape_spec_t), intent(in) :: spec
        character(len=:), allocatable :: x, rest, colour, dash
        integer :: c
        integer(int64) :: w
        rest = ""
        colour = ""
        dash = ""
        c = d%parts(k)%xml%nodes(ln)%first
        do while (c > 0)
            if (d%parts(k)%xml%nodes(c)%kind == XML_ELEMENT) then
                if (any(xml_local(d%parts(k)%xml, c) == FILLS)) then
                    colour = d%parts(k)%xml%text(d%parts(k)%xml%nodes(c)%open_lo:d%parts(k)%xml%nodes(c)%close_hi)
                else if (xml_local(d%parts(k)%xml, c) == "prstDash" .or. xml_local(d%parts(k)%xml, c) == "custDash") then
                    dash = d%parts(k)%xml%text(d%parts(k)%xml%nodes(c)%open_lo:d%parts(k)%xml%nodes(c)%close_hi)
                else
                    rest = rest // d%parts(k)%xml%text(d%parts(k)%xml%nodes(c)%open_lo:d%parts(k)%xml%nodes(c)%close_hi)
                end if
            end if
            c = d%parts(k)%xml%nodes(c)%next
        end do
        w = spec%line_w
        if (w == SHAPE_UNSET .and. len(at(d, k, ln, "w")) > 0) w = nint(num(at(d, k, ln, "w")), int64)
        if (allocated(spec%line)) colour = sh_fill(spec%line)
        if (allocated(spec%dash)) dash = sh_dash(spec%dash)
        x = "<a:ln"
        if (w /= SHAPE_UNSET) x = x // ' w="' // itoa(int(w)) // '"'
        ! the schema's order: fill, dash, then joins and ends
        x = x // ">" // colour // dash // rest // "</a:ln>"
    end function sh_ln_changed

    function sh_name_patch(d, k, c, name) result(p)
        class(pptx_t), intent(in) :: d
        integer, intent(in) :: k, c
        character(*), intent(in) :: name
        type(xml_patch_t) :: p
        integer :: j
        p = sh_patch(d%parts(k)%xml%nodes(c)%open_lo, d%parts(k)%xml%nodes(c)%open_lo - 1, "")
        do j = d%parts(k)%xml%nodes(c)%attr_first, d%parts(k)%xml%nodes(c)%attr_first + &
            d%parts(k)%xml%nodes(c)%attr_count - 1
            associate (a => d%parts(k)%xml%attrs(j))
                if (d%parts(k)%xml%text(a%name_lo:a%name_hi) == "name") then
                    p = sh_patch(a%value_lo, a%value_hi, xml_escape(name))
                    return
                end if
            end associate
        end do
    end function sh_name_patch

    subroutine sh_commit(d, k, patches, st)
        !! The patches applied to part k and the deck read again.
        class(pptx_t), intent(inout) :: d
        integer, intent(in) :: k
        type(xml_patch_t), intent(in) :: patches(:)
        type(status_t), intent(out) :: st
        call package_replace(d%pkg, d%parts(k)%name, xml_serialize(d%parts(k)%xml, patches))
        select type (d)
        type is (pptx_t)
            call pptx_reload(d, st)
        end select
    end subroutine sh_commit

    type(xml_patch_t) function sh_patch(lo, hi, text) result(p)
        integer, intent(in) :: lo, hi
        character(*), intent(in) :: text
        p%lo = lo
        p%hi = hi
        p%text = text
    end function sh_patch

    ! --- written XML --------------------------------------------------------------------------

    function sh_xfrm(x, y, cx, cy, rot, fh, fv) result(s)
        integer(int64), intent(in) :: x, y, cx, cy
        real, intent(in) :: rot
        logical, intent(in) :: fh, fv
        character(len=:), allocatable :: s
        s = "<a:xfrm"
        if (rot > -1.0e29 .and. abs(rot) > 1.0e-3) s = s // ' rot="' // itoa(nint(modulo(rot, 360.0) * 60000)) // '"'
        if (fh) s = s // ' flipH="1"'
        if (fv) s = s // ' flipV="1"'
        s = s // '><a:off x="' // itoa(int(x)) // '" y="' // itoa(int(y)) // '"/><a:ext cx="' // itoa(int(cx)) // &
            '" cy="' // itoa(int(cy)) // '"/></a:xfrm>'
    end function sh_xfrm

    function sh_fill(c) result(s)
        !! A fill of colour c (RRGGBB, a theme colour or none), "" for the
        !! theme's (no colour given). A theme colour may carry a share
        !! towards white, as PowerPoint's "Lighter 80 %": accent1:80, or
        !! towards black with a minus: tx1:-25; it follows the deck's theme.
        character(len=:), allocatable, intent(in) :: c
        character(len=:), allocatable :: s, name
        integer :: k, pct, ios
        s = ""
        if (.not. allocated(c)) return
        if (len(c) == 0) return
        name = c
        pct = 0
        k = index(c, ":")
        if (k > 0) then
            name = c(:k - 1)
            read (c(k + 1:), *, iostat=ios) pct
            if (ios /= 0) pct = 0
            pct = max(-100, min(100, pct))
        end if
        select case (name)
        case ("none")
            s = "<a:noFill/>"
        case ("accent1", "accent2", "accent3", "accent4", "accent5", "accent6", "tx1", "tx2", "bg1", "bg2", &
            "dk1", "dk2", "lt1", "lt2", "hlink", "folHlink")
            if (pct > 0) then
                s = '<a:solidFill><a:schemeClr val="' // name // '"><a:lumMod val="' // itoa(1000 * (100 - pct)) // &
                    '"/><a:lumOff val="' // itoa(1000 * pct) // '"/></a:schemeClr></a:solidFill>'
            else if (pct < 0) then
                s = '<a:solidFill><a:schemeClr val="' // name // '"><a:lumMod val="' // itoa(1000 * (100 + pct)) // &
                    '"/></a:schemeClr></a:solidFill>'
            else
                s = '<a:solidFill><a:schemeClr val="' // name // '"/></a:solidFill>'
            end if
        case default
            s = '<a:solidFill><a:srgbClr val="' // sh_hex(c) // '"/></a:solidFill>'
        end select
    end function sh_fill

    function sh_hex(c) result(h)
        !! RRGGBB from "#RRGGBB" or "RRGGBB", upper case.
        character(*), intent(in) :: c
        character(len=:), allocatable :: h
        integer :: j
        h = c
        if (len(h) > 0) then
            if (h(1:1) == "#") h = h(2:)
        end if
        do j = 1, len(h)
            if (h(j:j) >= "a" .and. h(j:j) <= "f") h(j:j) = achar(iachar(h(j:j)) - 32)
        end do
    end function sh_hex

    function sh_ln(c, w, ends) result(s)
        !! An outline of colour c and width w with arrowheads `ends`, "" when
        !! nothing is asked for (the theme's).
        character(len=:), allocatable, intent(in) :: c
        integer(int64), intent(in) :: w
        character(*), intent(in) :: ends
        character(len=:), allocatable :: s
        s = ""
        if (.not. allocated(c) .and. w == SHAPE_UNSET .and. len(ends) == 0) return
        s = "<a:ln"
        if (w /= SHAPE_UNSET) s = s // ' w="' // itoa(int(w)) // '"'
        s = s // ">" // sh_fill(c) // ends // "</a:ln>"
    end function sh_ln

    function sh_text_body(text, size, colour) result(s)
        !! A shape's text, centred as PowerPoint centres a new shape's, a
        !! paragraph per line, at `size` points (the theme's for 0), in
        !! `colour` if given.
        character(len=:), allocatable, intent(in) :: text, colour
        real, intent(in) :: size
        character(len=:), allocatable :: s, t, rpr, attrs, fill
        integer :: a, b
        s = '<p:txBody><a:bodyPr rtlCol="0" anchor="ctr"/><a:lstStyle/>'
        attrs = ' lang="en-US" dirty="0"'
        if (size > 0.0) attrs = ' lang="en-US" sz="' // itoa(nint(size * 100)) // '" dirty="0"'
        fill = sh_fill(colour)
        if (len(fill) > 0) then
            rpr = '<a:rPr' // attrs // '>' // fill // '</a:rPr>'
        else
            rpr = '<a:rPr' // attrs // '/>'
        end if
        t = ""
        if (allocated(text)) t = text
        a = 1
        do
            b = index(t(a:), achar(10))
            if (b == 0) then
                b = len(t) + 1
            else
                b = a + b - 1
            end if
            s = s // '<a:p><a:pPr algn="ctr"/>'
            if (b > a) s = s // '<a:r>' // rpr // '<a:t>' // xml_escape(t(a:b - 1)) // '</a:t></a:r>'
            s = s // '<a:endParaRPr' // attrs // '/></a:p>'
            a = b + 1
            if (a > len(t)) exit
        end do
        s = s // '</p:txBody>'
    end function sh_text_body

    function sh_default_name(geom, id) result(name)
        !! PowerPoint's name for a new shape: its kind and a number.
        character(*), intent(in) :: geom
        integer, intent(in) :: id
        character(len=:), allocatable :: name
        select case (geom)
        case ("rect"); name = "Rectangle"
        case ("roundRect"); name = "Rectangle: Rounded Corners"
        case ("ellipse"); name = "Oval"
        case default; name = geom
        end select
        name = name // " " // itoa(id - 1)
    end function sh_default_name

end submodule ooxml_pptx_shapes
