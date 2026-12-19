submodule (ooxml_pptx) ooxml_pptx_shapes
    !! Shapes added, changed and deleted on a slide, and connectors glued
    !! between them, as PowerPoint writes them: a shape styled by the theme
    !! (p:style) unless given its own fill and outline, a connector with
    !! stCxn and endCxn at the connection sites that face each other, routed
    !! again whenever a shape it joins changes.
    use fortstd, only: STD_ERR_ARGUMENT
    use fortstd_xml, only: xml_patch_t, xml_serialize, xml_escape
    use ooxml_package, only: package_replace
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
        if (spec%cx /= SHAPE_UNSET) cx = spec%cx
        if (spec%cy /= SHAPE_UNSET) cy = spec%cy
        x = (d%slide_w - cx) / 2
        y = (d%slide_h - cy) / 2
        if (spec%x /= SHAPE_UNSET) x = spec%x
        if (spec%y /= SHAPE_UNSET) y = spec%y
        call sh_commit(d, k, [sh_patch(d%parts(k)%xml%nodes(tree)%close_lo, d%parts(k)%xml%nodes(tree)%close_lo - 1, &
            '<p:sp><p:nvSpPr><p:cNvPr id="' // itoa(id) // '" name="' // xml_escape(name) // '"/><p:cNvSpPr/>' // &
            '<p:nvPr/></p:nvSpPr><p:spPr>' // sh_xfrm(x, y, cx, cy, spec%rotation, .false., .false.) // &
            '<a:prstGeom prst="' // geom // '"><a:avLst/></a:prstGeom>' // sh_fill(spec%fill) // &
            sh_ln(spec%line, spec%line_w, "") // '</p:spPr>' // SHAPE_STYLE // sh_text_body(spec%text) // '</p:sp>')], st)
    end subroutine pptx_shape_add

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
        if (allocated(spec%line) .or. spec%line_w /= SHAPE_UNSET) then
            if (ln > 0) then
                p = [p, sh_patch(d%parts(k)%xml%nodes(ln)%open_lo, d%parts(k)%xml%nodes(ln)%close_hi, &
                    sh_ln_changed(d, k, ln, spec))]
            else if (spr > 0 .and. d%parts(k)%xml%nodes(spr)%close_lo > d%parts(k)%xml%nodes(spr)%open_hi) then
                ! after the fill and geometry: at the end of the properties
                ! unless effects follow
                p = [p, sh_patch(sh_ln_place(d, k, spr), sh_ln_place(d, k, spr) - 1, &
                    sh_ln(spec%line, spec%line_w, ""))]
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
                    sh_text_body(spec%text))]
            else
                p = [p, sh_patch(d%parts(k)%xml%nodes(el)%close_lo, d%parts(k)%xml%nodes(el)%close_lo - 1, &
                    sh_text_body(spec%text))]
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

    module subroutine pptx_shape_connect(d, slide, from, to, spec, id, st)
        class(pptx_t), intent(inout) :: d
        integer, intent(in) :: slide, from, to
        type(shape_spec_t), intent(in) :: spec
        integer, intent(out) :: id
        type(status_t), intent(out) :: st
        integer :: k, tree, a, b, ia, ib
        character(len=:), allocatable :: route, name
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
        call sh_sites(d%shapes(a), d%shapes(b), ia, ib)
        id = sh_next_id(d, k)
        name = "Connector " // itoa(id - 1)
        if (allocated(spec%name)) name = spec%name
        call sh_commit(d, k, [sh_patch(d%parts(k)%xml%nodes(tree)%close_lo, d%parts(k)%xml%nodes(tree)%close_lo - 1, &
            '<p:cxnSp><p:nvCxnSpPr><p:cNvPr id="' // itoa(id) // '" name="' // xml_escape(name) // '"/>' // &
            '<p:cNvCxnSpPr><a:stCxn id="' // itoa(from) // '" idx="' // itoa(ia - 1) // '"/><a:endCxn id="' // &
            itoa(to) // '" idx="' // itoa(ib - 1) // '"/></p:cNvCxnSpPr><p:nvPr/></p:nvCxnSpPr><p:spPr>' // &
            sh_route(d%shapes(a), ia, d%shapes(b), ib, route) // &
            sh_ln(spec%line, spec%line_w, sh_ends(spec%head, spec%tail)) // '</p:spPr>' // CONNECTOR_STYLE // &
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
                                call sh_sites(d%shapes(a), d%shapes(b), ia, ib)
                                p = [p, sh_patch(d%parts(k)%xml%nodes(s0)%open_lo, d%parts(k)%xml%nodes(s0)%close_hi, &
                                    '<a:stCxn id="' // at(d, k, s0, "id") // '" idx="' // itoa(ia - 1) // '"/>'), &
                                    sh_patch(d%parts(k)%xml%nodes(s1)%open_lo, d%parts(k)%xml%nodes(s1)%close_hi, &
                                    '<a:endCxn id="' // at(d, k, s1, "id") // '" idx="' // itoa(ib - 1) // '"/>'), &
                                    sh_patch(d%parts(k)%xml%nodes(xf)%open_lo, d%parts(k)%xml%nodes(g)%close_hi, &
                                    sh_route(d%shapes(a), ia, d%shapes(b), ib, route))]
                            end if
                        end if
                    end if
                end if
            end if
            c = d%parts(k)%xml%nodes(c)%next
        end do
        if (size(p) > 0) call sh_commit(d, k, p, st)
    end subroutine sh_reroute

    subroutine sh_sites(a, b, ia, ib)
        !! The connection sites of shapes a and b that face each other: of
        !! the pairs whose sites lie on the sides turned to the other shape,
        !! the closest.
        type(shape_t), intent(in) :: a, b
        integer, intent(out) :: ia, ib
        real, allocatable :: sa(:, :), sb(:, :)
        real :: best, dist, ca(2), cb(2), da(2), db(2)
        integer :: i, j
        sa = sh_site_points(a)
        sb = sh_site_points(b)
        ca = [real(a%x) + real(a%cx) / 2, real(a%y) + real(a%cy) / 2]
        cb = [real(b%x) + real(b%cx) / 2, real(b%y) + real(b%cy) / 2]
        ia = 1
        ib = 1
        best = huge(1.0)
        do i = 1, size(sa, 2)
            do j = 1, size(sb, 2)
                da = sa(:, i) - ca
                db = sb(:, j) - cb
                dist = norm2(sa(:, i) - sb(:, j))
                ! a site turned away from the other shape costs its detour
                if (dot_product(da, cb - ca) <= 0.0) dist = dist + 2 * norm2(da)
                if (dot_product(db, ca - cb) <= 0.0) dist = dist + 2 * norm2(db)
                if (dist < best) then
                    best = dist
                    ia = i
                    ib = j
                end if
            end do
        end do
    end subroutine sh_sites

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
        real :: p1(2), p2(2), ctr(2), w, h, s(2), e(2)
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
        !! An a:ln with the width and colour asked for, its other children
        !! (dashes, joins, arrowheads) kept.
        class(pptx_t), intent(in) :: d
        integer, intent(in) :: k, ln
        type(shape_spec_t), intent(in) :: spec
        character(len=:), allocatable :: x, rest, colour
        integer :: c
        integer(int64) :: w
        rest = ""
        colour = ""
        c = d%parts(k)%xml%nodes(ln)%first
        do while (c > 0)
            if (d%parts(k)%xml%nodes(c)%kind == XML_ELEMENT) then
                if (any(xml_local(d%parts(k)%xml, c) == FILLS)) then
                    colour = d%parts(k)%xml%text(d%parts(k)%xml%nodes(c)%open_lo:d%parts(k)%xml%nodes(c)%close_hi)
                else
                    rest = rest // d%parts(k)%xml%text(d%parts(k)%xml%nodes(c)%open_lo:d%parts(k)%xml%nodes(c)%close_hi)
                end if
            end if
            c = d%parts(k)%xml%nodes(c)%next
        end do
        w = spec%line_w
        if (w == SHAPE_UNSET .and. len(at(d, k, ln, "w")) > 0) w = nint(num(at(d, k, ln, "w")), int64)
        if (allocated(spec%line)) colour = sh_fill(spec%line)
        x = "<a:ln"
        if (w /= SHAPE_UNSET) x = x // ' w="' // itoa(int(w)) // '"'
        x = x // ">" // colour // rest // "</a:ln>"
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
        !! theme's (no colour given).
        character(len=:), allocatable, intent(in) :: c
        character(len=:), allocatable :: s
        s = ""
        if (.not. allocated(c)) return
        if (len(c) == 0) return
        select case (c)
        case ("none")
            s = "<a:noFill/>"
        case ("accent1", "accent2", "accent3", "accent4", "accent5", "accent6", "tx1", "tx2", "bg1", "bg2", &
            "dk1", "dk2", "lt1", "lt2", "hlink", "folHlink")
            s = '<a:solidFill><a:schemeClr val="' // c // '"/></a:solidFill>'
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

    function sh_text_body(text) result(s)
        !! A shape's text, centred as PowerPoint centres a new shape's, a
        !! paragraph per line.
        character(len=:), allocatable, intent(in) :: text
        character(len=:), allocatable :: s, t
        integer :: a, b
        s = '<p:txBody><a:bodyPr rtlCol="0" anchor="ctr"/><a:lstStyle/>'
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
            if (b > a) s = s // '<a:r><a:rPr lang="en-US" dirty="0"/><a:t>' // xml_escape(t(a:b - 1)) // '</a:t></a:r>'
            s = s // '<a:endParaRPr lang="en-US" dirty="0"/></a:p>'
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
