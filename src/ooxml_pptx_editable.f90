submodule (ooxml_pptx) ooxml_pptx_editable
    !! The format-independent edits of fortdoc_edit on a PowerPoint deck's
    !! text: runs, paragraphs, their formatting and bullets, patched into the
    !! slide part and the deck read again. PowerPoint keeps no tracked
    !! changes, so an author is ignored.
    use fortdoc_edit, only: PROP_BOLD, PROP_ITALIC, PROP_UNDERLINE, PROP_STRIKE, PROP_SIZE, PROP_COLOR, &
        PROP_HIGHLIGHT, PROP_FONT, PROP_VALIGN, PARA_ALIGN, PARA_INDENT_LEFT, PARA_INDENT_RIGHT, &
        PARA_INDENT_FIRST, PARA_SPACE_BEFORE, PARA_SPACE_AFTER, PARA_LINE
    use fortstd, only: STD_ERR_ARGUMENT
    use fortstd_xml, only: xml_patch_t, xml_serialize, xml_escape, xml_name
    use ooxml_package, only: package_replace, package_save
    implicit none

    character(len=*), parameter :: NO_RUN = "slides keep their text in runs of shapes only"

contains

    ! --- the edits ------------------------------------------------------------------------------

    module subroutine pptx_e_insert(d, at, text, st, author)
        class(pptx_t), intent(inout) :: d
        type(edit_place_t), intent(in) :: at
        character(*), intent(in) :: text
        type(status_t), intent(out) :: st
        character(*), intent(in), optional :: author
        integer :: k, p, r, ep, before
        character(len=:), allocatable :: t, rpr
        if (.not. ed_para_ok(d, at%para, st)) return
        k = d%paras(at%para)%part
        p = d%paras(at%para)%node
        r = ed_run_node(d, at%para, at%run)
        if (r == 0) then
            ! a paragraph without runs: a run in its end mark's formatting
            ep = ed_kid(d, k, p, "endParaRPr")
            rpr = ""
            if (ep > 0) rpr = ed_renamed(ed_xml_of(d, k, ep), "endParaRPr", "rPr")
            before = d%parts(k)%xml%nodes(p)%close_lo
            if (ep > 0) before = d%parts(k)%xml%nodes(ep)%open_lo
            if (ed_empty_tag(d, k, p)) then
                call ed_commit(d, k, [ed_patch(d%parts(k)%xml%nodes(p)%open_lo, d%parts(k)%xml%nodes(p)%close_hi, &
                    ed_open_tag(d, k, p) // ed_runs_xml(d, k, p, rpr, text) // "</" // xml_name(d%parts(k)%xml, p) // &
                    ">")], st)
            else
                call ed_commit(d, k, [ed_patch(before, before - 1, ed_runs_xml(d, k, p, rpr, text))], st)
            end if
            return
        end if
        if (xml_local(d%parts(k)%xml, r) /= "r") then
            st = status_fail(STD_ERR_ARGUMENT, "a field's text is generated and cannot be edited")
            return
        end if
        t = ed_run_text(d, k, r)
        if (at%offset < 0 .or. at%offset > len(t)) then
            st = status_fail(STD_ERR_ARGUMENT, "no such place in the run")
            return
        end if
        t = t(1:at%offset) // text // t(at%offset + 1:)
        call ed_commit(d, k, [ed_patch(d%parts(k)%xml%nodes(r)%open_lo, d%parts(k)%xml%nodes(r)%close_hi, &
            ed_runs_xml(d, k, p, ed_run_props(d, k, r), t))], st)
    end subroutine pptx_e_insert

    module subroutine pptx_e_delete(d, from, to, st, author)
        !! The text between two places, across paragraphs of one text body:
        !! the first paragraph keeps its head and takes the last one's tail.
        class(pptx_t), intent(inout) :: d
        type(edit_place_t), intent(in) :: from, to
        type(status_t), intent(out) :: st
        character(*), intent(in), optional :: author
        type(edit_place_t) :: a, b
        integer :: k, pa, pb
        character(len=:), allocatable :: x
        a = from
        b = to
        if (b%para < a%para .or. (b%para == a%para .and. (b%run < a%run .or. (b%run == a%run .and. &
            b%offset < a%offset)))) then
            a = to
            b = from
        end if
        if (.not. ed_para_ok(d, a%para, st)) return
        if (.not. ed_para_ok(d, b%para, st)) return
        k = d%paras(a%para)%part
        pa = d%paras(a%para)%node
        pb = d%paras(b%para)%node
        if (d%paras(b%para)%part /= k .or. d%parts(k)%xml%nodes(pa)%parent /= d%parts(k)%xml%nodes(pb)%parent) then
            st = status_fail(STD_ERR_ARGUMENT, "a deletion stays within one text body")
            return
        end if
        x = ed_open_tag(d, k, pa) // ed_props_of(d, k, pa) // ed_head(d, a) // ed_tail(d, b) // &
            "</" // xml_name(d%parts(k)%xml, pa) // ">"
        call ed_commit(d, k, [ed_patch(d%parts(k)%xml%nodes(pa)%open_lo, d%parts(k)%xml%nodes(pb)%close_hi, x)], st)
    end subroutine pptx_e_delete

    module subroutine pptx_e_split(d, at, st, author)
        !! The paragraph split at a place, both parts with its properties.
        class(pptx_t), intent(inout) :: d
        type(edit_place_t), intent(in) :: at
        type(status_t), intent(out) :: st
        character(*), intent(in), optional :: author
        integer :: k, p, ep
        character(len=:), allocatable :: close, mark
        if (.not. ed_para_ok(d, at%para, st)) return
        k = d%paras(at%para)%part
        p = d%paras(at%para)%node
        close = "</" // xml_name(d%parts(k)%xml, p) // ">"
        ep = ed_kid(d, k, p, "endParaRPr")
        mark = ""
        if (ep > 0) mark = ed_xml_of(d, k, ep)
        call ed_commit(d, k, [ed_patch(d%parts(k)%xml%nodes(p)%open_lo, d%parts(k)%xml%nodes(p)%close_hi, &
            ed_open_tag(d, k, p) // ed_props_of(d, k, p) // ed_head(d, at) // mark // close // &
            ed_open_tag(d, k, p) // ed_props_of(d, k, p) // ed_tail(d, at) // close)], st)
    end subroutine pptx_e_split

    module subroutine pptx_e_format(d, from, to, prop, value, st)
        !! A run property on the text between two places: runs cut at the
        !! places, the property set in each selected run's a:rPr.
        class(pptx_t), intent(inout) :: d
        type(edit_place_t), intent(in) :: from, to
        integer, intent(in) :: prop
        character(*), intent(in) :: value
        type(status_t), intent(out) :: st
        type(xml_patch_t), allocatable :: patches(:)
        integer :: q, j, k, r, lo, hi, n
        character(len=:), allocatable :: t, rp, x
        if (.not. ed_para_ok(d, from%para, st)) return
        if (.not. ed_para_ok(d, to%para, st)) return
        k = d%paras(from%para)%part
        allocate (patches(0))
        do q = from%para, to%para
            if (d%paras(q)%part /= k) cycle
            do j = d%paras(q)%first_run, d%paras(q)%first_run + d%paras(q)%n_runs - 1
                r = d%runs(j)%node
                if (r <= 0) cycle
                if (xml_local(d%parts(k)%xml, r) /= "r") cycle
                t = ed_run_text(d, k, r)
                n = len(t)
                lo = 0
                hi = n
                if (q == from%para .and. j < from%run) cycle
                if (q == to%para .and. j > to%run .and. to%run > 0) cycle
                if (q == from%para .and. j == from%run) lo = from%offset
                if (q == to%para .and. j == to%run) hi = to%offset
                if (hi <= lo) cycle
                rp = ed_run_props(d, k, r)
                x = ""
                if (lo > 0) x = x // ed_run_xml(d, k, r, rp, t(1:lo))
                x = x // ed_run_xml(d, k, r, ed_with_rpr(rp, prop, value), t(lo + 1:hi))
                if (hi < n) x = x // ed_run_xml(d, k, r, rp, t(hi + 1:n))
                patches = [patches, ed_patch(d%parts(k)%xml%nodes(r)%open_lo, d%parts(k)%xml%nodes(r)%close_hi, x)]
            end do
        end do
        if (size(patches) == 0) then
            st = status_t()
            return
        end if
        call ed_commit(d, k, patches, st)
    end subroutine pptx_e_format

    module subroutine pptx_e_para_style(d, para, style, st)
        class(pptx_t), intent(inout) :: d
        integer, intent(in) :: para
        character(*), intent(in) :: style
        type(status_t), intent(out) :: st
        st = status_fail(STD_ERR_ARGUMENT, "slides have no paragraph styles; set formatting, alignment and " // &
            "spacing directly")
    end subroutine pptx_e_para_style

    module subroutine pptx_e_para_prop(d, para, prop, value, st)
        !! A paragraph property in its a:pPr: alignment, indents (points),
        !! space before and after (points), line spacing (a multiple).
        class(pptx_t), intent(inout) :: d
        integer, intent(in) :: para, prop
        character(*), intent(in) :: value
        type(status_t), intent(out) :: st
        character(len=:), allocatable :: pp
        real :: v
        integer :: ios
        if (.not. ed_para_ok(d, para, st)) return
        pp = ed_props_of(d, ed_para_part(d, para), d%paras(para)%node)
        if (len(pp) == 0) pp = "<a:pPr/>"
        v = 0.0
        read (value, *, iostat=ios) v
        select case (prop)
        case (PARA_ALIGN)
            select case (value)
            case ("left"); pp = ed_set_attr(pp, "algn", "l")
            case ("center"); pp = ed_set_attr(pp, "algn", "ctr")
            case ("right"); pp = ed_set_attr(pp, "algn", "r")
            case ("justify"); pp = ed_set_attr(pp, "algn", "just")
            case default
                st = status_fail(STD_ERR_ARGUMENT, "alignment is left, center, right or justify")
                return
            end select
        case (PARA_INDENT_LEFT); pp = ed_set_attr(pp, "marL", ed_itoa(nint(v * 12700)))
        case (PARA_INDENT_RIGHT); pp = ed_set_attr(pp, "marR", ed_itoa(nint(v * 12700)))
        case (PARA_INDENT_FIRST); pp = ed_set_attr(pp, "indent", ed_itoa(nint(v * 12700)))
        case (PARA_SPACE_BEFORE)
            pp = ed_set_child(pp, "spcBef", "<a:spcBef><a:spcPts val=""" // ed_itoa(nint(v * 100)) // """/></a:spcBef>")
        case (PARA_SPACE_AFTER)
            pp = ed_set_child(pp, "spcAft", "<a:spcAft><a:spcPts val=""" // ed_itoa(nint(v * 100)) // """/></a:spcAft>")
        case (PARA_LINE)
            pp = ed_set_child(pp, "lnSpc", "<a:lnSpc><a:spcPct val=""" // ed_itoa(nint(v * 100000)) // """/></a:lnSpc>")
        case default
            st = status_fail(STD_ERR_ARGUMENT, "no such paragraph property")
            return
        end select
        call ed_put_props(d, para, pp, st)
    end subroutine pptx_e_para_prop

    module subroutine pptx_e_list(d, first, last, kind, st)
        !! Paragraphs first..last with bullets, numbers or neither, as their
        !! a:pPr's bullet elements; an indent is added where none is set.
        class(pptx_t), intent(inout) :: d
        integer, intent(in) :: first, last
        character(*), intent(in) :: kind
        type(status_t), intent(out) :: st
        character(len=:), allocatable :: pp
        integer :: q
        do q = first, last
            if (.not. ed_para_ok(d, q, st)) return
            pp = ed_props_of(d, ed_para_part(d, q), d%paras(q)%node)
            if (len(pp) == 0) pp = "<a:pPr/>"
            pp = ed_drop_child(ed_drop_child(ed_drop_child(ed_drop_child(ed_drop_child(ed_drop_child(pp, "buNone"), &
                "buAutoNum"), "buChar"), "buBlip"), "buFont"), "buFontTx")
            select case (kind)
            case ("bullet")
                pp = ed_set_child(pp, "buChar", "<a:buFont typeface=""Arial""/><a:buChar char=""" // &
                    achar(226) // achar(128) // achar(162) // """/>")
            case ("number")
                pp = ed_set_child(pp, "buAutoNum", "<a:buAutoNum type=""arabicPeriod""/>")
            case ("")
                pp = ed_set_child(pp, "buNone", "<a:buNone/>")
                pp = ed_set_attr(ed_set_attr(pp, "marL", "0"), "indent", "0")
            case default
                st = status_fail(STD_ERR_ARGUMENT, "a list is bullet, number or none")
                return
            end select
            if (kind /= "" .and. index(pp, " marL=") == 0) pp = ed_set_attr(ed_set_attr(pp, "marL", "342900"), &
                "indent", "-342900")
            call ed_put_props(d, q, pp, st)
            if (.not. st%ok()) return
        end do
    end subroutine pptx_e_list

    module subroutine pptx_e_review(d, accept, first, last, st)
        class(pptx_t), intent(inout) :: d
        logical, intent(in) :: accept
        integer, intent(in) :: first, last
        type(status_t), intent(out) :: st
        ! PowerPoint keeps no tracked changes: nothing to accept or reject
        st = status_t()
    end subroutine pptx_e_review

    module subroutine pptx_e_insert_picture(d, at, bytes, ext, cx, cy, st)
        class(pptx_t), intent(inout) :: d
        type(edit_place_t), intent(in) :: at
        integer(int8), intent(in) :: bytes(:)
        character(*), intent(in) :: ext
        integer(int64), intent(in) :: cx, cy
        type(status_t), intent(out) :: st
        integer :: id
        ! a shape of its own on the slide of the place
        call pptx_picture_add(d, slide_of_para(d, at%para), bytes, ext, cx, cy, id, st)
    end subroutine pptx_e_insert_picture

    module subroutine pptx_e_insert_table(d, para, rows, cols, st)
        class(pptx_t), intent(inout) :: d
        integer, intent(in) :: para, rows, cols
        type(status_t), intent(out) :: st
        integer :: id
        ! a shape of its own on the paragraph's slide
        call pptx_table_add(d, slide_of_para(d, para), rows, cols, id, st)
    end subroutine pptx_e_insert_table

    integer function slide_of_para(d, para) result(s)
        !! The slide that holds paragraph `para`, 0 for none.
        class(pptx_t), intent(in) :: d
        integer, intent(in) :: para
        integer :: j
        s = 0
        if (para < 1 .or. para > d%n_paras .or. .not. allocated(d%slide_part)) return
        do j = 1, size(d%slide_part)
            if (d%slide_part(j) == d%paras(para)%part) s = j
        end do
    end function slide_of_para

    module subroutine pptx_e_insert_row(d, para, below, st)
        !! A row like the paragraph's, its cells empty but formatted as
        !! theirs, below or above it; the table's frame grows by its height.
        class(pptx_t), intent(inout) :: d
        integer, intent(in) :: para
        logical, intent(in) :: below
        type(status_t), intent(out) :: st
        integer :: k, tr, tc, pr, frame_ext, pos
        integer(int64) :: h
        character(len=:), allocatable :: row, span
        if (.not. row_of(d, para, k, tr, frame_ext, st)) return
        associate (x => d%parts(k)%xml)
            h = int(num(at(d, k, tr, "h")), int64)
            row = '<a:tr h="' // itoa(int(h)) // '">'
            tc = x%nodes(tr)%first
            do while (tc > 0)
                if (x%nodes(tc)%kind == XML_ELEMENT) then
                    if (xml_local(x, tc) == "tc") then
                        span = ""
                        if (len(at(d, k, tc, "gridSpan")) > 0) span = span // ' gridSpan="' // &
                            at(d, k, tc, "gridSpan") // '"'
                        if (len(at(d, k, tc, "hMerge")) > 0) span = span // ' hMerge="' // &
                            at(d, k, tc, "hMerge") // '"'
                        row = row // '<a:tc' // span // '><a:txBody><a:bodyPr/><a:lstStyle/><a:p>' // &
                            '<a:endParaRPr lang="en-US"/></a:p></a:txBody>'
                        pr = child(d, k, tc, "tcPr")
                        if (pr > 0) row = row // x%text(x%nodes(pr)%open_lo:x%nodes(pr)%close_hi)
                        row = row // '</a:tc>'
                    end if
                end if
                tc = x%nodes(tc)%next
            end do
            row = row // '</a:tr>'
            pos = x%nodes(tr)%open_lo
            if (below) pos = x%nodes(tr)%close_hi + 1
            call ed_commit(d, k, [frame_grown(d, k, frame_ext, h), ed_patch(pos, pos - 1, row)], st)
        end associate
    end subroutine pptx_e_insert_row

    module subroutine pptx_e_delete_row(d, para, st)
        !! The paragraph's row deleted, the table's frame shrunk by its
        !! height; the last row stays.
        class(pptx_t), intent(inout) :: d
        integer, intent(in) :: para
        type(status_t), intent(out) :: st
        integer :: k, tr, frame_ext, n, c
        integer(int64) :: h
        if (.not. row_of(d, para, k, tr, frame_ext, st)) return
        associate (x => d%parts(k)%xml)
            n = 0
            c = x%nodes(x%nodes(tr)%parent)%first
            do while (c > 0)
                if (x%nodes(c)%kind == XML_ELEMENT) then
                    if (xml_local(x, c) == "tr") n = n + 1
                end if
                c = x%nodes(c)%next
            end do
            if (n <= 1) then
                st = status_fail(STD_ERR_ARGUMENT, "a table keeps its last row")
                return
            end if
            h = int(num(at(d, k, tr, "h")), int64)
            call ed_commit(d, k, [frame_grown(d, k, frame_ext, -h), &
                ed_patch(x%nodes(tr)%open_lo, x%nodes(tr)%close_hi, "")], st)
        end associate
    end subroutine pptx_e_delete_row

    logical function row_of(d, para, k, tr, frame_ext, st) result(ok)
        !! The table row (a:tr) of a cell's paragraph and the a:ext of its
        !! graphic frame's p:xfrm (0 where there is none), in part k.
        class(pptx_t), intent(in) :: d
        integer, intent(in) :: para
        integer, intent(out) :: k, tr, frame_ext
        type(status_t), intent(out) :: st
        integer :: n, frame, xf
        ok = .false.
        tr = 0
        frame_ext = 0
        k = 0
        if (.not. ed_para_ok(d, para, st)) return
        k = d%paras(para)%part
        associate (x => d%parts(k)%xml)
            n = d%paras(para)%node
            do while (n > 0)
                if (x%nodes(n)%kind == XML_ELEMENT) then
                    if (xml_local(x, n) == "tr") exit
                end if
                n = x%nodes(n)%parent
            end do
            if (n == 0) then
                st = status_fail(STD_ERR_ARGUMENT, "the paragraph is in no table")
                return
            end if
            tr = n
            frame = n
            do while (frame > 0)
                if (x%nodes(frame)%kind == XML_ELEMENT) then
                    if (xml_local(x, frame) == "graphicFrame") exit
                end if
                frame = x%nodes(frame)%parent
            end do
            if (frame > 0) then
                xf = child(d, k, frame, "xfrm")
                if (xf > 0) frame_ext = child(d, k, xf, "ext")
            end if
        end associate
        ok = .true.
    end function row_of

    type(xml_patch_t) function frame_grown(d, k, ext, dh) result(p)
        !! The frame's a:ext with its height changed by dh EMU (no change
        !! where there is no frame).
        class(pptx_t), intent(in) :: d
        integer, intent(in) :: k, ext
        integer(int64), intent(in) :: dh
        integer(int64) :: cx, cy
        p = ed_patch(1, 0, "")
        if (ext == 0) return
        cx = int(num(at(d, k, ext, "cx")), int64)
        cy = max(0_int64, int(num(at(d, k, ext, "cy")), int64) + dh)
        p = ed_patch(d%parts(k)%xml%nodes(ext)%open_lo, d%parts(k)%xml%nodes(ext)%close_hi, &
            '<a:ext cx="' // itoa(int(cx)) // '" cy="' // itoa(int(cy)) // '"/>')
    end function frame_grown

    module subroutine pptx_e_save(d, path, st)
        class(pptx_t), intent(in) :: d
        character(*), intent(in) :: path
        type(status_t), intent(out) :: st
        call package_save(d%pkg, path, st)
    end subroutine pptx_e_save

    module integer function pptx_e_n_parts(d)
        class(pptx_t), intent(in) :: d
        pptx_e_n_parts = d%n_parts
    end function pptx_e_n_parts

    module subroutine pptx_e_part(d, k, name, text)
        class(pptx_t), intent(in) :: d
        integer, intent(in) :: k
        character(len=:), allocatable, intent(out) :: name, text
        name = d%parts(k)%name
        text = d%parts(k)%xml%text
    end subroutine pptx_e_part

    module subroutine pptx_e_restore(d, name, text, st)
        class(pptx_t), intent(inout) :: d
        character(*), intent(in) :: name, text
        type(status_t), intent(out) :: st
        call package_replace(d%pkg, name, text)
        call pptx_reload(d, st)
    end subroutine pptx_e_restore

    ! --- the pieces -----------------------------------------------------------------------------

    logical function ed_para_ok(d, q, st) result(ok)
        class(pptx_t), intent(in) :: d
        integer, intent(in) :: q
        type(status_t), intent(out) :: st
        st = status_t()
        ok = q >= 1 .and. q <= d%n_paras
        if (ok) ok = d%paras(q)%node > 0 .and. d%paras(q)%part > 0
        if (.not. ok) st = status_fail(STD_ERR_ARGUMENT, "no such paragraph: " // NO_RUN)
    end function ed_para_ok

    integer function ed_para_part(d, q) result(k)
        class(pptx_t), intent(in) :: d
        integer, intent(in) :: q
        k = d%paras(q)%part
    end function ed_para_part

    integer function ed_run_node(d, q, r) result(node)
        !! The XML element of run r of paragraph q, 0 for its start.
        class(pptx_t), intent(in) :: d
        integer, intent(in) :: q, r
        node = 0
        if (r < d%paras(q)%first_run .or. r > d%paras(q)%first_run + d%paras(q)%n_runs - 1) return
        node = d%runs(r)%node
    end function ed_run_node

    subroutine ed_commit(d, k, patches, st)
        !! The patches applied to part k and the deck read again.
        class(pptx_t), intent(inout) :: d
        integer, intent(in) :: k
        type(xml_patch_t), intent(in) :: patches(:)
        type(status_t), intent(out) :: st
        call package_replace(d%pkg, d%parts(k)%name, xml_serialize(d%parts(k)%xml, patches))
        call pptx_reload(d, st)
    end subroutine ed_commit

    type(xml_patch_t) function ed_patch(lo, hi, text) result(p)
        integer, intent(in) :: lo, hi
        character(*), intent(in) :: text
        p%lo = lo
        p%hi = hi
        p%text = text
    end function ed_patch

    function ed_head(d, at) result(x)
        !! A paragraph's content before a place: its children before the
        !! place's run as they are, that run cut to its first part.
        class(pptx_t), intent(in) :: d
        type(edit_place_t), intent(in) :: at
        character(len=:), allocatable :: x, t
        integer :: k, p, r, c
        k = d%paras(at%para)%part
        p = d%paras(at%para)%node
        r = ed_run_node(d, at%para, at%run)
        x = ""
        if (r == 0) return
        c = d%parts(k)%xml%nodes(p)%first
        do while (c > 0 .and. c /= r)
            if (ed_content_kid(d, k, c)) x = x // ed_xml_of(d, k, c)
            c = d%parts(k)%xml%nodes(c)%next
        end do
        if (xml_local(d%parts(k)%xml, r) == "r") then
            t = ed_run_text(d, k, r)
            if (at%offset > 0) x = x // ed_run_xml(d, k, r, ed_run_props(d, k, r), t(1:min(at%offset, len(t))))
        else
            x = x // ed_xml_of(d, k, r)
        end if
    end function ed_head

    function ed_tail(d, at) result(x)
        !! A paragraph's content from a place on, with its end mark: the
        !! place's run cut to its second part, the following children whole.
        class(pptx_t), intent(in) :: d
        type(edit_place_t), intent(in) :: at
        character(len=:), allocatable :: x, t
        integer :: k, p, r, c
        k = d%paras(at%para)%part
        p = d%paras(at%para)%node
        r = ed_run_node(d, at%para, at%run)
        x = ""
        c = d%parts(k)%xml%nodes(p)%first
        if (r > 0) then
            if (xml_local(d%parts(k)%xml, r) == "r") then
                t = ed_run_text(d, k, r)
                if (at%offset < len(t)) x = ed_run_xml(d, k, r, ed_run_props(d, k, r), t(at%offset + 1:))
            end if
            c = d%parts(k)%xml%nodes(r)%next
        end if
        do while (c > 0)
            if (ed_content_kid(d, k, c) .or. xml_local(d%parts(k)%xml, c) == "endParaRPr") x = x // ed_xml_of(d, k, c)
            c = d%parts(k)%xml%nodes(c)%next
        end do
    end function ed_tail

    logical function ed_content_kid(d, k, c) result(yes)
        !! A child of a:p that is content (a run, break or field).
        class(pptx_t), intent(in) :: d
        integer, intent(in) :: k, c
        yes = .false.
        if (d%parts(k)%xml%nodes(c)%kind /= XML_ELEMENT) return
        select case (xml_local(d%parts(k)%xml, c))
        case ("r", "br", "fld")
            yes = .true.
        end select
    end function ed_content_kid

    function ed_runs_xml(d, k, p, rpr, text) result(x)
        !! Text as runs of a paragraph in properties rpr: a line feed is a
        !! line break (a:br) between runs.
        class(pptx_t), intent(in) :: d
        integer, intent(in) :: k, p
        character(*), intent(in) :: rpr, text
        character(len=:), allocatable :: x, pre
        integer :: a, b
        pre = ed_prefix(xml_name(d%parts(k)%xml, p))
        x = ""
        a = 1
        do
            b = index(text(a:), achar(10))
            if (b == 0) then
                if (a <= len(text)) x = x // "<" // pre // "r>" // rpr // "<" // pre // "t>" // &
                    xml_escape(text(a:)) // "</" // pre // "t></" // pre // "r>"
                exit
            end if
            if (b > 1) x = x // "<" // pre // "r>" // rpr // "<" // pre // "t>" // xml_escape(text(a:a + b - 2)) // &
                "</" // pre // "t></" // pre // "r>"
            x = x // "<" // pre // "br>" // rpr // "</" // pre // "br>"
            a = a + b
        end do
    end function ed_runs_xml

    function ed_run_xml(d, k, r, rpr, text) result(x)
        !! Run r again with properties rpr and `text`.
        class(pptx_t), intent(in) :: d
        integer, intent(in) :: k, r
        character(*), intent(in) :: rpr, text
        character(len=:), allocatable :: x
        x = ed_runs_xml(d, k, r, rpr, text)
    end function ed_run_xml

    function ed_run_text(d, k, r) result(t)
        !! The text of run r as its a:t holds it, unescaped.
        class(pptx_t), intent(in) :: d
        integer, intent(in) :: k, r
        character(len=:), allocatable :: t
        integer :: c
        t = ""
        c = ed_kid(d, k, r, "t")
        if (c > 0) t = xml_content(d%parts(k)%xml, c)
    end function ed_run_text

    function ed_run_props(d, k, r) result(x)
        class(pptx_t), intent(in) :: d
        integer, intent(in) :: k, r
        character(len=:), allocatable :: x
        integer :: c
        x = ""
        c = ed_kid(d, k, r, "rPr")
        if (c > 0) x = ed_xml_of(d, k, c)
    end function ed_run_props

    function ed_props_of(d, k, p) result(x)
        class(pptx_t), intent(in) :: d
        integer, intent(in) :: k, p
        character(len=:), allocatable :: x
        integer :: c
        x = ""
        c = ed_kid(d, k, p, "pPr")
        if (c > 0) x = ed_xml_of(d, k, c)
    end function ed_props_of

    subroutine ed_put_props(d, q, pp, st)
        !! Paragraph q's a:pPr replaced by pp, or pp put first.
        class(pptx_t), intent(inout) :: d
        integer, intent(in) :: q
        character(*), intent(in) :: pp
        type(status_t), intent(out) :: st
        integer :: k, p, c
        k = d%paras(q)%part
        p = d%paras(q)%node
        c = ed_kid(d, k, p, "pPr")
        if (c > 0) then
            call ed_commit(d, k, [ed_patch(d%parts(k)%xml%nodes(c)%open_lo, d%parts(k)%xml%nodes(c)%close_hi, pp)], st)
        else if (ed_empty_tag(d, k, p)) then
            call ed_commit(d, k, [ed_patch(d%parts(k)%xml%nodes(p)%open_lo, d%parts(k)%xml%nodes(p)%close_hi, &
                ed_open_tag(d, k, p) // pp // "</" // xml_name(d%parts(k)%xml, p) // ">")], st)
        else
            call ed_commit(d, k, [ed_patch(d%parts(k)%xml%nodes(p)%open_hi + 1, d%parts(k)%xml%nodes(p)%open_hi, pp)], st)
        end if
    end subroutine ed_put_props

    integer function ed_kid(d, k, node, local) result(c)
        class(pptx_t), intent(in) :: d
        integer, intent(in) :: k, node
        character(*), intent(in) :: local
        c = d%parts(k)%xml%nodes(node)%first
        do while (c > 0)
            if (d%parts(k)%xml%nodes(c)%kind == XML_ELEMENT) then
                if (xml_local(d%parts(k)%xml, c) == local) return
            end if
            c = d%parts(k)%xml%nodes(c)%next
        end do
    end function ed_kid

    function ed_xml_of(d, k, c) result(x)
        class(pptx_t), intent(in) :: d
        integer, intent(in) :: k, c
        character(len=:), allocatable :: x
        x = d%parts(k)%xml%text(d%parts(k)%xml%nodes(c)%open_lo:d%parts(k)%xml%nodes(c)%close_hi)
    end function ed_xml_of

    function ed_open_tag(d, k, c) result(x)
        !! Element c's start tag, open also where the element is empty.
        class(pptx_t), intent(in) :: d
        integer, intent(in) :: k, c
        character(len=:), allocatable :: x
        x = d%parts(k)%xml%text(d%parts(k)%xml%nodes(c)%open_lo:d%parts(k)%xml%nodes(c)%open_hi)
        if (len(x) >= 2) then
            if (x(len(x) - 1:) == "/>") x = x(1:len(x) - 2) // ">"
        end if
    end function ed_open_tag

    logical function ed_empty_tag(d, k, c)
        class(pptx_t), intent(in) :: d
        integer, intent(in) :: k, c
        ed_empty_tag = d%parts(k)%xml%nodes(c)%close_lo == d%parts(k)%xml%nodes(c)%open_lo
    end function ed_empty_tag

    function ed_prefix(qname) result(p)
        !! "a:" of "a:p", "" without a prefix.
        character(*), intent(in) :: qname
        character(len=:), allocatable :: p
        p = qname(1:index(qname, ":"))
    end function ed_prefix

    function ed_renamed(x, from, to) result(y)
        !! Element x with its name `from` (start and end tag) as `to`.
        character(*), intent(in) :: x, from, to
        character(len=:), allocatable :: y
        integer :: k
        y = x
        do
            k = index(y, from)
            if (k == 0) exit
            y = y(1:k - 1) // to // y(k + len(from):)
        end do
    end function ed_renamed

    ! --- properties as XML ----------------------------------------------------------------------

    function ed_with_rpr(rp, prop, value) result(x)
        !! Run properties rp (an a:rPr element or "") with one property set.
        character(*), intent(in) :: rp
        integer, intent(in) :: prop
        character(*), intent(in) :: value
        character(len=:), allocatable :: x, v
        x = rp
        if (len(x) == 0) x = "<a:rPr/>"
        v = value
        select case (prop)
        case (PROP_BOLD); x = ed_set_attr(x, "b", merge("1", "0", v /= "off"))
        case (PROP_ITALIC); x = ed_set_attr(x, "i", merge("1", "0", v /= "off"))
        case (PROP_UNDERLINE)
            if (v == "off") then
                x = ed_set_attr(x, "u", "none")
            else
                x = ed_set_attr(x, "u", "sng")
            end if
        case (PROP_STRIKE)
            if (v == "off") then
                x = ed_set_attr(x, "strike", "noStrike")
            else
                x = ed_set_attr(x, "strike", "sngStrike")
            end if
        case (PROP_SIZE); x = ed_set_attr(x, "sz", ed_itoa(nint(ed_real_of(v) * 100)))
        case (PROP_COLOR)
            x = ed_drop_child(ed_drop_child(ed_drop_child(x, "solidFill"), "noFill"), "gradFill")
            if (len(v) > 0) x = ed_set_child(x, "solidFill", "<a:solidFill><a:srgbClr val=""" // ed_upper(v) // &
                """/></a:solidFill>")
        case (PROP_HIGHLIGHT)
            x = ed_drop_child(x, "highlight")
            if (len(v) > 0) x = ed_set_child(x, "highlight", "<a:highlight><a:srgbClr val=""" // ed_upper(v) // &
                """/></a:highlight>")
        case (PROP_FONT)
            x = ed_drop_child(x, "latin")
            if (len(v) > 0) x = ed_set_child(x, "latin", "<a:latin typeface=""" // xml_escape(v, .true.) // """/>")
        case (PROP_VALIGN)
            select case (v)
            case ("super"); x = ed_set_attr(x, "baseline", "30000")
            case ("sub"); x = ed_set_attr(x, "baseline", "-25000")
            case default; x = ed_set_attr(x, "baseline", "0")
            end select
        end select
    end function ed_with_rpr

    function ed_set_attr(el, name, value) result(x)
        !! Element el (one start tag, maybe with content) with attribute
        !! `name` set to `value`.
        character(*), intent(in) :: el, name, value
        character(len=:), allocatable :: x
        integer :: e, a, q1, q2
        e = index(el, ">")
        if (el(e - 1:e - 1) == "/") e = e - 1
        a = index(el(1:e), " " // name // "=")
        if (a > 0) then
            q1 = a + len(name) + 2
            q2 = q1 + index(el(q1 + 1:), el(q1:q1))
            x = el(1:q1) // value // el(q2:)
        else
            x = el(1:e - 1) // " " // name // "=""" // value // """" // el(e:)
        end if
    end function ed_set_attr

    function ed_drop_child(el, local) result(x)
        !! Element el without its child element `local` (with any prefix).
        character(*), intent(in) :: el, local
        character(len=:), allocatable :: x, pre
        integer :: a, b, depth, j
        x = el
        a = ed_find_open(x, local)
        if (a == 0) return
        ! an empty child ends at its "/>", else at its end tag
        j = index(x(a:), ">") + a - 1
        if (x(j - 1:j - 1) == "/") then
            x = x(1:a - 1) // x(j + 1:)
            return
        end if
        pre = x(a + 1:a + index(x(a + 1:), local) - 1)
        b = index(x(j:), "</" // pre // local // ">")
        depth = 0
        if (b == 0) return
        b = j + b - 1 + len("</" // pre // local // ">") - 1
        x = x(1:a - 1) // x(b + 1:)
    end function ed_drop_child

    function ed_set_child(el, local, child) result(x)
        !! Element el with `child` in place of its child `local`, put in the
        !! schema's order of a:pPr and a:rPr children.
        character(*), intent(in) :: el, local, child
        character(len=:), allocatable :: x
        character(len=16), parameter :: ORDER(24) = [character(16) :: "ln", "lnSpc", "spcBef", "spcAft", &
            "noFill", "solidFill", "gradFill", "buClrTx", "buClr", "buSzTx", "buSzPct", "buSzPts", "buFontTx", &
            "buFont", "buNone", "buAutoNum", "buChar", "buBlip", "effectLst", "highlight", "tabLst", "latin", &
            "defRPr", "extLst"]
        integer :: me, j, at, e
        x = ed_drop_child(el, local)
        ! an empty element opens to take the child
        e = index(x, ">")
        if (x(e - 1:e - 1) == "/") then
            x = x(1:e - 2) // ">" // child // "</" // ed_element_name(x) // ">"
            return
        end if
        me = findloc([(trim(ORDER(j)) == local, j = 1, size(ORDER))], .true., 1)
        at = 0
        do j = me + 1, size(ORDER)
            at = ed_find_open(x, trim(ORDER(j)))
            if (at > 0) exit
        end do
        if (at == 0) at = index(x, "</", back=.true.)
        x = x(1:at - 1) // child // x(at:)
    end function ed_set_child

    integer function ed_find_open(x, local) result(a)
        !! Where the start tag of child `local` (any prefix) begins, 0 if none.
        character(*), intent(in) :: x, local
        integer :: from, k, c
        a = 0
        from = index(x, ">") + 1
        do
            k = index(x(from:), "<")
            if (k == 0) return
            k = from + k - 1
            c = k + 1
            if (x(c:c) /= "/") then
                ! the local name after any prefix
                if (index(x(c:min(len(x), c + 40)), local) > 0) then
                    if (matches(x, c, local)) then
                        a = k
                        return
                    end if
                end if
            end if
            from = k + 1
        end do
    contains
        logical function matches(s, c0, name)
            character(*), intent(in) :: s, name
            integer, intent(in) :: c0
            integer :: colon, endn
            endn = c0
            do while (endn <= len(s))
                if (index(" />", s(endn:endn)) > 0) exit
                endn = endn + 1
            end do
            colon = index(s(c0:endn - 1), ":")
            matches = s(c0 + colon:endn - 1) == name
        end function matches
    end function ed_find_open

    function ed_element_name(x) result(n)
        character(*), intent(in) :: x
        character(len=:), allocatable :: n
        integer :: e
        e = 2
        do while (e <= len(x))
            if (index(" />", x(e:e)) > 0) exit
            e = e + 1
        end do
        n = x(2:e - 1)
    end function ed_element_name

    real function ed_real_of(s) result(v)
        character(*), intent(in) :: s
        integer :: ios
        v = 0.0
        read (s, *, iostat=ios) v
    end function ed_real_of

    function ed_upper(s) result(u)
        character(*), intent(in) :: s
        character(len=len(s)) :: u
        integer :: i
        u = s
        if (len(u) > 0) then
            if (u(1:1) == "#") u = u(2:) // " "
        end if
        do i = 1, len(u)
            if (u(i:i) >= "a" .and. u(i:i) <= "f") u(i:i) = achar(iachar(u(i:i)) - 32)
        end do
        u = trim(u)
    end function ed_upper

    pure function ed_itoa(v) result(s)
        integer, intent(in) :: v
        character(len=:), allocatable :: s
        character(len=16) :: buf
        write (buf, '(i0)') v
        s = trim(buf)
    end function ed_itoa

end submodule ooxml_pptx_editable
