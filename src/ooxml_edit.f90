module ooxml_edit
    !! Text edits of a Word document. A place is a paragraph, a run of it and
    !! a byte offset in the run's text (0 before, 1 after a tab, break or
    !! picture; run 0 is the start of the paragraph). Each edit patches the
    !! XML of one part around the runs' elements, stores the part in the
    !! package and reads the document again, so that every other byte and
    !! part stays as it was.
    use iso_fortran_env, only: int8, int64
    use fortstd, only: status_t, status_fail, builder_t, bytes_to_str, STD_ERR_ARGUMENT
    use ooxml_xml, only: xml_doc_t, xml_patch_t, xml_serialize, xml_escape, xml_name, xml_local, xml_child, &
        xml_attr, xml_content, xml_parse, xml_ns_number, XML_ELEMENT
    use ooxml_package, only: package_t, package_replace, package_save, package_has, package_add_rel, &
        package_add_default, package_part, REL_IMAGE, REL_NUMBERING, package_add_override
    use fortdoc_edit, only: edit_place_t, doc_place_index, doc_place_at, doc_run_length
    use ooxml_props, only: twips
    use fortdoc, only: BLOCK_PARA, UNSET, section_t
    use ooxml_docx, only: docx_t, run_t, docx_load, RUN_TEXT, CHANGE_INSERT, CHANGE_DELETE, rel_target
    implicit none
    private

    public :: edit_place_t

    public :: docx_insert, docx_delete, docx_split, docx_restore, docx_save, docx_reload, &
        docx_place_index, docx_place_at, docx_format, docx_para_style, docx_review, &
        docx_insert_picture, docx_insert_row, docx_delete_row, docx_next_cell, docx_para_prop, docx_list, &
        docx_insert_table, docx_page_setup

    integer :: last_id = 0      ! the last id given to a tracked change or drawing

    type :: binding_t
        !! A bound plain-text control: the n-th bound one of its part, its
        !! data store, the path of its value there and the path's prefixes.
        integer :: part = 0, nth = 0
        character(len=:), allocatable :: store, xpath, prefixes
    end type binding_t

    character(*), parameter :: WP_NS = 'xmlns:wp="http://schemas.openxmlformats.org/drawingml/2006/' // &
        'wordprocessingDrawing"', A_NS = 'xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main"', &
        PIC_NS = 'xmlns:pic="http://schemas.openxmlformats.org/drawingml/2006/picture"', &
        R_NS = 'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"', &
        PIC_URI = "http://schemas.openxmlformats.org/drawingml/2006/picture"

    ! w:rPr children in schema order (CT_RPr), which Word requires
    character(len=16), parameter :: RPR_ORDER(38) = [character(len=16) :: "rStyle", "rFonts", &
        "b", "bCs", "i", "iCs", "caps", "smallCaps", "strike", "dstrike", "outline", "shadow", &
        "emboss", "imprint", "noProof", "snapToGrid", "vanish", "webHidden", "color", "spacing", &
        "w", "kern", "position", "sz", "szCs", "highlight", "u", "effect", "bdr", "shd", "fitText", &
        "vertAlign", "rtl", "cs", "em", "lang", "eastAsianLayout", "specVanish"]

contains

    subroutine docx_insert(d, at, text, st, author)
        !! `text` inserted at a place; TAB becomes a tab and LF a line break,
        !! in the formatting of the run at the place. With `author` the
        !! insertion is a tracked change (w:ins) by that author.
        type(docx_t), intent(inout) :: d
        type(edit_place_t), intent(in) :: at
        character(*), intent(in) :: text
        type(status_t), intent(out) :: st
        character(*), intent(in), optional :: author
        character(len=:), allocatable :: wrapped, rold, close, open
        integer :: wr
        type(xml_doc_t) :: x
        type(run_t) :: r
        type(xml_patch_t) :: patch
        type(xml_patch_t), allocatable :: patches(:)
        type(edit_place_t) :: p
        integer :: part, pe, ppr, rpr
        character(len=:), allocatable :: pre, inner
        p = normal(d, at)
        if (p%para < 1 .or. p%para > d%n_paras) then
            st = status_fail(STD_ERR_ARGUMENT, "no paragraph to insert into")
            return
        end if
        part = d%paras(p%para)%part
        x = d%parts(part)%xml
        if (p%run == 0) then
            ! a paragraph without runs gets one in its mark's formatting
            pe = d%paras(p%para)%node
            pre = prefix(x, pe)
            ppr = xml_child(x, pe, d%w, "pPr")
            inner = ""
            if (ppr > 0) then
                rpr = xml_child(x, ppr, d%w, "rPr")
                if (rpr > 0) inner = "<" // qualified(pre, "rPr") // ">" // children(x, rpr) // "</" // qualified(pre, "rPr") // ">"
            end if
            inner = "<" // qualified(pre, "r") // ">" // inner // runs_xml(pre, text) // "</" // qualified(pre, "r") // ">"
            if (present(author)) inner = change_open(x, pre, "ins", author) // inner // "</" // qualified(pre, "ins") // ">"
            if (x%nodes(pe)%close_lo == x%nodes(pe)%open_lo) then
                call set(patch, x%nodes(pe)%open_lo, x%nodes(pe)%close_hi, open_tag(x, pe) // inner // "</" // xml_name(x, pe) // ">")
            else
                call set(patch, x%nodes(pe)%close_lo, x%nodes(pe)%close_lo - 1, inner)
            end if
        else if (.not. editable(d, p%run)) then
            st = status_fail(STD_ERR_ARGUMENT, "generated text cannot be edited")
            return
        else if (d%runs(p%run)%change == CHANGE_DELETE) then
            ! text typed into a tracked deletion would be deleted with it
            st = status_fail(STD_ERR_ARGUMENT, "deleted text cannot be edited")
            return
        else
            r = d%runs(p%run)
            if (present(author) .and. r%change /= CHANGE_INSERT) then
                ! the text in an inserted run of its own between the run's parts
                wr = r%node
                pre = prefix(x, wr)
                rold = ""
                rpr = xml_child(x, wr, d%w, "rPr")
                if (rpr > 0) rold = x%text(x%nodes(rpr)%open_lo:x%nodes(rpr)%close_hi)
                close = "</" // xml_name(x, wr) // ">"
                open = "<" // xml_name(x, wr) // ">"
                wrapped = close // change_open(x, pre, "ins", author) // open // rold // runs_xml(pre, text) // &
                    close // "</" // qualified(pre, "ins") // ">" // open // rold
                if (r%kind == RUN_TEXT) then
                    patch = span_patch(d, p%run, r%text(1:p%offset) // achar(0) // r%text(p%offset + 1:), "", wrapped)
                else if (p%offset == 0) then
                    call set(patch, x%nodes(r%t_first)%open_lo, x%nodes(r%t_first)%open_lo - 1, wrapped)
                else
                    call set(patch, x%nodes(r%t_last)%close_hi + 1, x%nodes(r%t_last)%close_hi, wrapped)
                end if
            else if (r%kind == RUN_TEXT) then
                patch = span_patch(d, p%run, r%text(1:p%offset) // achar(0) // r%text(p%offset + 1:), text)
            else if (p%offset == 0) then
                call set(patch, x%nodes(r%t_first)%open_lo, x%nodes(r%t_first)%open_lo - 1, runs_xml(prefix(x, r%node), text))
            else
                call set(patch, x%nodes(r%t_last)%close_hi + 1, x%nodes(r%t_last)%close_hi, runs_xml(prefix(x, r%node), text))
            end if
        end if
        allocate (patches(0))
        call push_patch(patches, patch)
        if (p%run > 0) then
            call apply(d, part, patches, st, node=d%runs(p%run)%node)
        else
            call apply(d, part, patches, st, node=d%paras(p%para)%node)
        end if
    end subroutine docx_insert

    subroutine docx_delete(d, from, to, st, author)
        !! The text between two places removed; across paragraphs the first
        !! paragraph keeps its properties and takes the rest of the last, and
        !! everything between them goes. Both paragraphs must share a parent
        !! (the body, one table cell, one text box). With `author` the text
        !! stays as a tracked deletion (w:del) instead (see tracked_delete).
        type(docx_t), intent(inout) :: d
        type(edit_place_t), intent(in) :: from, to
        type(status_t), intent(out) :: st
        character(*), intent(in), optional :: author
        type(xml_doc_t) :: x
        type(run_t) :: r
        type(edit_place_t) :: a, b
        type(xml_patch_t), allocatable :: patches(:)
        integer :: part, j, j_lo, j_hi, n, p1, p2, start, lo, hi
        integer, allocatable :: hit(:)
        a = normal(d, from)
        b = normal(d, to)
        if (later(a, b)) then
            a = normal(d, to)
            b = normal(d, from)
        end if
        if (a%para < 1 .or. b%para > d%n_paras) then
            st = status_fail(STD_ERR_ARGUMENT, "no paragraph to delete from")
            return
        end if
        if (present(author)) then
            call tracked_delete(d, a, b, author, st)
            return
        end if
        part = d%paras(a%para)%part
        p1 = d%paras(a%para)%node
        p2 = d%paras(b%para)%node
        x = d%parts(part)%xml
        if (a%para /= b%para) then
            if (d%paras(b%para)%part /= part .or. x%nodes(p1)%parent /= x%nodes(p2)%parent) then
                st = status_fail(STD_ERR_ARGUMENT, "a deletion cannot join these paragraphs")
                return
            end if
        end if
        allocate (patches(0), hit(0))
        ! runs from the first place to the end of its paragraph, or to the
        ! second place, and from the start of the last paragraph to it
        do n = 1, 2
            if (n == 2 .and. a%para == b%para) exit
            if (n == 1) then
                j_lo = max(a%run, d%paras(a%para)%first_run)
                j_hi = d%paras(a%para)%first_run + d%paras(a%para)%n_runs - 1
                if (a%para == b%para) j_hi = b%run
            else
                j_lo = d%paras(b%para)%first_run
                j_hi = b%run
            end if
            do j = j_lo, j_hi
                if (.not. editable(d, j)) cycle
                if (j > j_lo) then
                    if (d%runs(j)%t_first == d%runs(j - 1)%t_first) cycle
                end if
                r = d%runs(j)
                if (r%kind == RUN_TEXT) then
                    ! bytes lo:hi of the run's text go
                    lo = 1
                    hi = len(r%text)
                    if (j == a%run) lo = a%offset + 1
                    if (j == b%run) hi = min(hi, b%offset)
                    if (hi < lo) cycle
                    call push_patch(patches, span_patch(d, j, r%text(1:lo - 1) // r%text(hi + 1:), ""))
                else
                    if (j == a%run .and. a%offset > 0) cycle
                    if (j == b%run .and. b%offset == 0) cycle
                    call push(patches, x%nodes(r%t_first)%open_lo, x%nodes(r%t_last)%close_hi, "")
                end if
                hit = [hit, r%node]
            end do
        end do
        if (a%para /= b%para) then
            ! the first paragraph's end tag through the last one's properties
            start = content_start(d, x, p2)
            if (x%nodes(p1)%close_lo == x%nodes(p1)%open_lo) then
                call push(patches, x%nodes(p1)%open_lo, start - 1, open_tag(x, p1))
            else if (x%nodes(p2)%close_lo == x%nodes(p2)%open_lo) then
                call push(patches, x%nodes(p1)%close_lo, x%nodes(p2)%close_hi, x%text(x%nodes(p1)%close_lo:x%nodes(p1)%close_hi))
            else
                call push(patches, x%nodes(p1)%close_lo, start - 1, "")
            end if
        end if
        if (size(patches) == 0) return
        ! the runs that lose text name the controls whose data changes; the
        ! first place may lie just before a control, outside it
        call apply(d, part, patches, st, node=p1, more=hit)
    end subroutine docx_delete

    subroutine docx_split(d, at, st, author)
        !! The paragraph split at a place: the text after it moves into a new
        !! paragraph with the same properties, which also takes over a
        !! section break the paragraph ends. With `author` the new paragraph
        !! mark (ending the first part) is a tracked insertion.
        type(docx_t), intent(inout) :: d
        type(edit_place_t), intent(in) :: at
        type(status_t), intent(out) :: st
        character(*), intent(in), optional :: author
        type(xml_doc_t) :: x
        type(run_t) :: r
        type(edit_place_t) :: p
        type(xml_patch_t), allocatable :: patches(:)
        integer :: sdt
        logical :: bound, plain, multi
        integer :: part, pe, ppr, sect, a, chain(16), n, k
        character(len=:), allocatable :: closes, opens, pre
        p = normal(d, at)
        if (p%para < 1 .or. p%para > d%n_paras) then
            st = status_fail(STD_ERR_ARGUMENT, "no paragraph to split")
            return
        end if
        part = d%paras(p%para)%part
        ! a plain-text content control holds one paragraph: Enter makes a
        ! line break where it may hold several lines, else nothing
        if (p%run > 0) then
            call control_of(d, part, d%runs(p%run)%node, sdt, bound, plain, multi)
        else
            call control_of(d, part, d%paras(p%para)%node, sdt, bound, plain, multi)
        end if
        if (plain) then
            if (multi) then
                call docx_insert(d, p, achar(10), st)
            else
                st = status_fail(STD_ERR_ARGUMENT, "a plain-text content control holds one paragraph")
            end if
            return
        end if
        pe = d%paras(p%para)%node
        allocate (patches(0))
        x = d%parts(part)%xml
        pre = prefix(x, pe)
        ppr = xml_child(x, pe, d%w, "pPr")
        sect = 0
        if (ppr > 0) sect = xml_child(x, ppr, d%w, "sectPr")
        if (p%run == 0) then
            ! a paragraph without runs: an empty copy before it
            if (x%nodes(pe)%close_lo == x%nodes(pe)%open_lo) then
                opens = "<" // xml_name(x, pe) // "/>"
            else
                opens = "<" // qualified(pre, "p") // ">"
                if (ppr > 0) opens = opens // without(x, ppr, sect)
                opens = opens // "</" // qualified(pre, "p") // ">"
            end if
            call push(patches, x%nodes(pe)%open_lo, x%nodes(pe)%open_lo - 1, opens)
        else if (.not. editable(d, p%run)) then
            st = status_fail(STD_ERR_ARGUMENT, "generated text cannot be edited")
            return
        else
            ! close the run and its ancestors up to the paragraph, then
            ! open them again (paragraph and run with their properties)
            n = 0
            a = d%runs(p%run)%node
            do while (a > 0 .and. n < size(chain))
                n = n + 1
                chain(n) = a
                if (a == pe) exit
                a = x%nodes(a)%parent
            end do
            closes = ""
            opens = ""
            do k = 1, n
                closes = closes // x%text(x%nodes(chain(k))%close_lo:x%nodes(chain(k))%close_hi)
            end do
            do k = n, 1, -1
                if (chain(k) == pe) then
                    opens = opens // "<" // qualified(pre, "p") // ">"
                    if (ppr > 0) opens = opens // x%text(x%nodes(ppr)%open_lo:x%nodes(ppr)%close_hi)
                else if (k == 1) then
                    opens = opens // "<" // xml_name(x, chain(k)) // ">"
                    a = xml_child(x, chain(k), d%w, "rPr")
                    if (a > 0) opens = opens // x%text(x%nodes(a)%open_lo:x%nodes(a)%close_hi)
                else
                    opens = opens // open_tag(x, chain(k))
                end if
            end do
            r = d%runs(p%run)
            if (r%kind == RUN_TEXT) then
                call push_patch(patches, span_patch(d, p%run, r%text(1:p%offset) // achar(0) // r%text(p%offset + 1:), "", closes // opens))
            else if (p%offset == 0) then
                call push(patches, x%nodes(r%t_first)%open_lo, x%nodes(r%t_first)%open_lo - 1, closes // opens)
            else
                call push(patches, x%nodes(r%t_last)%close_hi + 1, x%nodes(r%t_last)%close_hi, closes // opens)
            end if
            if (present(author)) call mark_paragraph(d, x, pe, change_open(x, pre, "ins", author, empty=.true.), &
                patches)
            ! the section break moves to the second paragraph
            if (sect > 0) call push(patches, x%nodes(sect)%open_lo, x%nodes(sect)%close_hi, "")
        end if
        call apply(d, part, patches, st)
    end subroutine docx_split

    subroutine docx_restore(d, name, text, st)
        !! Part `name` set to `text` (an earlier state, for undo).
        type(docx_t), intent(inout) :: d
        character(*), intent(in) :: name, text
        type(status_t), intent(out) :: st
        call package_replace(d%pkg, name, text)
        call docx_reload(d, st)
    end subroutine docx_restore

    subroutine docx_save(d, path, st)
        type(docx_t), intent(in) :: d
        character(*), intent(in) :: path
        type(status_t), intent(out) :: st
        call package_save(d%pkg, path, st)
    end subroutine docx_save

    subroutine docx_reload(d, st)
        !! The model read again from the package with its replaced parts.
        type(docx_t), intent(inout) :: d
        type(status_t), intent(out) :: st
        type(package_t), allocatable :: pkg
        allocate (pkg, source=d%pkg)
        call clear(d)
        d%pkg = pkg
        call docx_load(d, st)
    end subroutine docx_reload

    subroutine clear(d)
        type(docx_t), intent(out) :: d
    end subroutine clear

    subroutine docx_format(d, from, to, name, value, st)
        !! Run property `name` (b, i, u, strike, sz, color, highlight, ...) set
        !! on the text between two places: `<w:name/>` for value "", else with
        !! w:val = value; for rFonts the family `value` for Latin and complex
        !! script text. Runs split at the places; a run selected whole keeps
        !! its element.
        type(docx_t), intent(inout) :: d
        type(edit_place_t), intent(in) :: from, to
        character(*), intent(in) :: name, value
        type(status_t), intent(out) :: st
        type(edit_place_t) :: a, b
        type(xml_doc_t) :: x
        type(xml_patch_t), allocatable :: patches(:)
        integer :: part, k, j, lo, hi, wr, rpr
        logical :: alone
        character(len=:), allocatable :: pre, tname, old, new, body, close, open
        a = normal(d, from)
        b = normal(d, to)
        if (later(a, b)) then
            a = normal(d, to)
            b = normal(d, from)
        end if
        if (a%para < 1 .or. b%para > d%n_paras .or. a%run == 0) return
        part = d%paras(a%para)%part
        x = d%parts(part)%xml
        allocate (patches(0))
        do k = a%para, b%para
            if (d%paras(k)%part /= part) cycle
            if (k == b%para .and. b%run == 0) exit
            do j = d%paras(k)%first_run, d%paras(k)%first_run + d%paras(k)%n_runs - 1
                if (j < a%run) cycle
                if (j > b%run) exit
                if (d%runs(j)%kind /= RUN_TEXT .or. .not. editable(d, j)) cycle
                lo = 1
                hi = len(d%runs(j)%text)
                if (j == a%run) lo = a%offset + 1
                if (j == b%run) hi = min(hi, b%offset)
                if (hi < lo) cycle
                wr = d%runs(j)%node
                pre = prefix(x, wr)
                rpr = xml_child(x, wr, d%w, "rPr")
                old = ""
                if (rpr > 0) old = x%text(x%nodes(rpr)%open_lo:x%nodes(rpr)%close_hi)
                new = with_prop(x, rpr, pre, name, value)
                alone = .true.
                if (j > 1) alone = .not. (d%runs(j - 1)%node == wr .and. d%runs(j - 1)%part == part)
                if (j < d%n_runs) alone = alone .and. .not. (d%runs(j + 1)%node == wr .and. &
                    d%runs(j + 1)%part == part)
                if (alone .and. lo == 1 .and. hi == len(d%runs(j)%text)) then
                    if (rpr > 0) then
                        call push(patches, x%nodes(rpr)%open_lo, x%nodes(rpr)%close_hi, new)
                    else
                        call push(patches, x%nodes(wr)%open_hi + 1, x%nodes(wr)%open_hi, new)
                    end if
                    cycle
                end if
                ! the selected text in a run of its own between the rest
                tname = "t"
                if (xml_local(x, d%runs(j)%t_first) == "delText") tname = "delText"
                close = "</" // xml_name(x, wr) // ">"
                open = "<" // xml_name(x, wr) // ">"
                body = runs_xml(pre, d%runs(j)%text(1:lo - 1), tname) // close // open // new // &
                    runs_xml(pre, d%runs(j)%text(lo:hi), tname) // close // open // old // &
                    runs_xml(pre, d%runs(j)%text(hi + 1:), tname)
                call push(patches, x%nodes(d%runs(j)%t_first)%open_lo, x%nodes(d%runs(j)%t_last)%close_hi, body)
            end do
        end do
        if (size(patches) == 0) return
        call apply(d, part, patches, st)
    end subroutine docx_format

    subroutine docx_para_style(d, para, style, st)
        !! Paragraph style `style` (a style id) set on a paragraph; "" removes
        !! the paragraph's style, which leaves the default one.
        type(docx_t), intent(inout) :: d
        integer, intent(in) :: para
        character(*), intent(in) :: style
        type(status_t), intent(out) :: st
        type(xml_doc_t) :: x
        type(xml_patch_t), allocatable :: patches(:)
        integer :: part, pe, ppr, ps
        character(len=:), allocatable :: pre, el
        if (para < 1 .or. para > d%n_paras) return
        part = d%paras(para)%part
        x = d%parts(part)%xml
        pe = d%paras(para)%node
        pre = prefix(x, pe)
        el = ""
        if (len(style) > 0) el = "<" // qualified(pre, "pStyle") // " " // qualified(pre, "val") // '="' // &
            xml_escape(style, .true.) // '"/>'
        ppr = xml_child(x, pe, d%w, "pPr")
        ps = 0
        if (ppr > 0) ps = xml_child(x, ppr, d%w, "pStyle")
        allocate (patches(0))
        if (ps > 0) then
            call push(patches, x%nodes(ps)%open_lo, x%nodes(ps)%close_hi, el)
        else if (len(el) == 0) then
            return
        else if (ppr > 0) then
            if (x%nodes(ppr)%close_lo == x%nodes(ppr)%open_lo) then
                call push(patches, x%nodes(ppr)%open_lo, x%nodes(ppr)%close_hi, open_tag(x, ppr) // el // &
                    "</" // xml_name(x, ppr) // ">")
            else
                call push(patches, x%nodes(ppr)%open_hi + 1, x%nodes(ppr)%open_hi, el)
            end if
        else
            el = "<" // qualified(pre, "pPr") // ">" // el // "</" // qualified(pre, "pPr") // ">"
            if (x%nodes(pe)%close_lo == x%nodes(pe)%open_lo) then
                call push(patches, x%nodes(pe)%open_lo, x%nodes(pe)%close_hi, open_tag(x, pe) // el // &
                    "</" // xml_name(x, pe) // ">")
            else
                call push(patches, x%nodes(pe)%open_hi + 1, x%nodes(pe)%open_hi, el)
            end if
        end if
        call apply(d, part, patches, st)
    end subroutine docx_para_style

    subroutine docx_para_prop(d, para, name, attrs, st, inner)
        !! Paragraph property `name` (jc, ind, spacing, ...) set on a paragraph
        !! as an element with the attributes of `attrs`, "key=value" pairs
        !! separated by spaces ("val=center", "left=720 hanging=360"), in the
        !! document's namespace prefix and in schema order; "" for `attrs`
        !! removes the property. With `inner`, the element holds that XML
        !! (w:numPr's w:ilvl and w:numId).
        type(docx_t), intent(inout) :: d
        integer, intent(in) :: para
        character(*), intent(in) :: name, attrs
        type(status_t), intent(out) :: st
        character(*), intent(in), optional :: inner
        character(*), parameter :: ORDER = " pStyle keepNext keepLines pageBreakBefore framePr widowControl " // &
            "numPr suppressLineNumbers pBdr shd tabs suppressAutoHyphens kinsoku wordWrap overflowPunct " // &
            "topLinePunct autoSpaceDE autoSpaceDN bidi adjustRightInd snapToGrid spacing ind " // &
            "contextualSpacing mirrorIndents suppressOverlap jc textDirection textAlignment " // &
            "textboxTightWrap outlineLvl divId cnfStyle rPr sectPr pPrChange "
        type(xml_doc_t) :: x
        type(xml_patch_t), allocatable :: patches(:)
        integer :: part, pe, ppr, c, at, rank_new, lo, k, eq
        character(len=:), allocatable :: pre, el, body, pair
        logical :: placed
        if (para < 1 .or. para > d%n_paras) return
        part = d%paras(para)%part
        x = d%parts(part)%xml
        pe = d%paras(para)%node
        pre = prefix(x, pe)
        el = ""
        if (present(inner)) then
            el = "<" // qualified(pre, name) // ">" // inner // "</" // qualified(pre, name) // ">"
        else if (len_trim(attrs) > 0) then
            el = "<" // qualified(pre, name)
            lo = 1
            do while (lo <= len_trim(attrs))
                k = index(attrs(lo:), " ")
                if (k == 0) then
                    pair = trim(attrs(lo:))
                    lo = len(attrs) + 1
                else
                    pair = attrs(lo:lo + k - 2)
                    lo = lo + k
                end if
                eq = index(pair, "=")
                if (eq < 2) cycle
                el = el // " " // qualified(pre, pair(1:eq - 1)) // '="' // xml_escape(pair(eq + 1:), .true.) // '"'
            end do
            el = el // "/>"
        end if
        rank_new = index(ORDER, " " // name // " ")
        if (rank_new == 0) rank_new = len(ORDER)
        ppr = xml_child(x, pe, d%w, "pPr")
        allocate (patches(0))
        if (ppr == 0) then
            if (len(el) == 0) return
            el = "<" // qualified(pre, "pPr") // ">" // el // "</" // qualified(pre, "pPr") // ">"
            if (x%nodes(pe)%close_lo == x%nodes(pe)%open_lo) then
                call push(patches, x%nodes(pe)%open_lo, x%nodes(pe)%close_hi, open_tag(x, pe) // el // &
                    "</" // xml_name(x, pe) // ">")
            else
                call push(patches, x%nodes(pe)%open_hi + 1, x%nodes(pe)%open_hi, el)
            end if
            call apply(d, part, patches, st)
            return
        end if
        ! the pPr again, the property put at its place or replaced
        body = ""
        placed = .false.
        c = x%nodes(ppr)%first
        do while (c > 0)
            if (x%nodes(c)%kind == XML_ELEMENT) then
                at = index(ORDER, " " // xml_local(x, c) // " ")
                if (at == 0) at = len(ORDER)
                if (.not. placed .and. at > rank_new) then
                    body = body // el
                    placed = .true.
                end if
                if (xml_local(x, c) /= name) body = body // x%text(x%nodes(c)%open_lo:x%nodes(c)%close_hi)
            end if
            c = x%nodes(c)%next
        end do
        if (.not. placed) body = body // el
        call push(patches, x%nodes(ppr)%open_lo, x%nodes(ppr)%close_hi, "<" // xml_name(x, ppr) // ">" // &
            body // "</" // xml_name(x, ppr) // ">")
        call apply(d, part, patches, st)
    end subroutine docx_para_prop

    subroutine docx_list(d, first, last, kind, st)
        !! Paragraphs `first` to `last` made a bulleted ("bullet") or numbered
        !! ("number") list at level 0, or taken out of their list (""). The
        !! list definitions are added to the numbering part once, which is
        !! made where the document has none.
        type(docx_t), intent(inout) :: d
        integer, intent(in) :: first, last
        character(*), intent(in) :: kind
        type(status_t), intent(out) :: st
        character(len=:), allocatable :: name, text, id, pre
        integer :: num, k, part
        type(xml_doc_t) :: x
        type(xml_patch_t), allocatable :: patches(:)
        if (first < 1 .or. last > d%n_paras .or. first > last) return
        num = 0
        if (len(kind) > 0) then
            name = rel_target(d, 1, "", REL_NUMBERING)
            if (len(name) == 0) then
                name = "word/numbering.xml"
                call package_replace(d%pkg, name, '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>' // &
                    '<w:numbering xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">' // &
                    '</w:numbering>')
                call package_add_rel(d%pkg, d%parts(1)%name, REL_NUMBERING, "numbering.xml", id)
                call package_add_override(d%pkg, name, "application/vnd.openxmlformats-officedocument." // &
                    "wordprocessingml.numbering+xml")
            end if
            call package_part(d%pkg, name, text, st)
            if (.not. st%ok()) return
            call list_definition(text, kind, num)
            call package_replace(d%pkg, name, text)
            call docx_reload(d, st)
            if (.not. st%ok()) return
        end if
        ! each paragraph's w:numPr, in the paragraph's part
        do k = first, last
            part = d%paras(k)%part
            x = d%parts(part)%xml
            pre = prefix(x, d%paras(k)%node)
            if (num > 0) then
                call docx_para_prop(d, k, "numPr", "", st, inner="<" // qualified(pre, "ilvl") // " " // &
                    qualified(pre, "val") // '="0"/><' // qualified(pre, "numId") // " " // qualified(pre, "val") // &
                    '="' // itoa(num) // '"/>')
            else if (d%paras(k)%pp%num_id > 0 .and. xml_child(x, xml_child(x, d%paras(k)%node, d%w, "pPr"), &
                d%w, "numPr") == 0) then
                ! a list of the paragraph's style ends with number 0
                call docx_para_prop(d, k, "numPr", "", st, inner="<" // qualified(pre, "numId") // " " // &
                    qualified(pre, "val") // '="0"/>')
            else
                call docx_para_prop(d, k, "numPr", "", st)
            end if
            if (.not. st%ok()) return
        end do
        if (allocated(patches)) continue
    end subroutine docx_list

    subroutine list_definition(text, kind, num)
        !! The w:num of numbering part `text` for a list of `kind`, added with
        !! its w:abstractNum (named "fortoffice bullet" or "fortoffice number")
        !! where the part does not have it yet.
        character(len=:), allocatable, intent(inout) :: text
        character(*), intent(in) :: kind
        integer, intent(out) :: num
        character(len=:), allocatable :: abs, lvls, label, fmt, tag
        integer :: a, at, k, ab, i
        tag = 'w:val="fortoffice ' // kind // '"'
        a = index(text, tag)
        if (a > 0) then
            ! its abstract number, then the w:num that refers to it
            i = index(text(1:a), 'w:abstractNumId="', back=.true.)
            ab = number_after(text, i + 16)
            i = index(text, '<w:abstractNumId w:val="' // itoa(ab) // '"/>')
            if (i > 0) then
                k = index(text(1:i), 'w:numId="', back=.true.)
                num = number_after(text, k + 8)
                return
            end if
        else
            ab = largest(text, 'w:abstractNumId="') + 1
        end if
        lvls = ""
        do k = 0, 8
            if (kind == "bullet") then
                fmt = "bullet"
                label = merge(achar(226) // achar(128) // achar(162), "o" // repeat(" ", 2), mod(k, 2) == 0)
                label = trim(label)
            else
                fmt = trim(merge("decimal    ", "lowerLetter", mod(k, 3) == 0))
                if (mod(k, 3) == 2) fmt = "lowerRoman"
                label = "%" // itoa(k + 1) // "."
            end if
            lvls = lvls // '<w:lvl w:ilvl="' // itoa(k) // '"><w:start w:val="1"/><w:numFmt w:val="' // fmt // &
                '"/><w:lvlText w:val="' // label // '"/><w:lvlJc w:val="left"/><w:pPr><w:ind w:left="' // &
                itoa(720 * (k + 1)) // '" w:hanging="360"/></w:pPr></w:lvl>'
        end do
        abs = '<w:abstractNum w:abstractNumId="' // itoa(ab) // '"><w:multiLevelType w:val="hybridMultilevel"/>' // &
            '<w:name ' // tag // '/>' // lvls // '</w:abstractNum>'
        ! abstract numbers come before the w:num elements
        at = index(text, "<w:num ")
        if (at == 0) at = index(text, "</w:numbering>")
        if (at == 0) return
        text = text(1:at - 1) // abs // text(at:)
        num = largest(text, 'w:numId="') + 1
        at = index(text, "</w:numbering>", back=.true.)
        text = text(1:at - 1) // '<w:num w:numId="' // itoa(num) // '"><w:abstractNumId w:val="' // itoa(ab) // &
            '"/></w:num>' // text(at:)
    contains
        integer function largest(t, key) result(v)
            character(*), intent(in) :: t, key
            integer :: p, q
            v = 0
            p = 1
            do
                q = index(t(p:), key)
                if (q == 0) exit
                v = max(v, number_after(t, p + q - 1 + len(key) - 1))
                p = p + q + len(key) - 1
            end do
        end function largest
    end subroutine list_definition

    integer function number_after(t, at) result(v)
        !! The digits after position `at` (the quote before them).
        character(*), intent(in) :: t
        integer, intent(in) :: at
        integer :: e, ios
        v = 0
        e = at + 1
        do while (e <= len(t))
            if (t(e:e) < "0" .or. t(e:e) > "9") exit
            e = e + 1
        end do
        if (e > at + 1) read (t(at + 1:e - 1), *, iostat=ios) v
    end function number_after

    subroutine docx_page_setup(d, width, height, margins, st)
        !! Every section of the main text on a page `width` by `height` points,
        !! landscape when wider than high, with `margins` top, right, bottom
        !! and left in points; a value below 0 keeps the section's own.
        type(docx_t), intent(inout) :: d
        real, intent(in) :: width, height, margins(4)
        type(status_t), intent(out) :: st
        type(xml_doc_t) :: x
        type(xml_patch_t), allocatable :: patches(:)
        character(len=:), allocatable :: pre, t
        character(*), parameter :: SIDES(4) = [character(6) :: "top", "right", "bottom", "left"]
        character(*), parameter :: BEFORE(5) = [character(15) :: "headerReference", "footerReference", &
            "footnotePr", "endnotePr", "type"]
        integer :: part, e, sz, mar, k, c, at, w, h, n
        type(section_t) :: sec
        st = status_t()
        n = 0
        if (d%n_blocks == 0 .or. .not. allocated(d%body)) return
        if (size(d%body) == 0) return
        ! the part of the main text: its first block's
        if (d%blocks(d%body(1))%kind == BLOCK_PARA) then
            part = d%paras(d%blocks(d%body(1))%index)%part
        else
            part = 1
        end if
        x = d%parts(part)%xml
        allocate (patches(0))
        do e = 1, x%n
            if (x%nodes(e)%kind /= XML_ELEMENT) cycle
            if (x%nodes(e)%ns /= d%w .or. xml_local(x, e) /= "sectPr") cycle
            ! a section's earlier properties, kept by a tracked change
            if (x%nodes(e)%parent > 0) then
                if (xml_local(x, x%nodes(e)%parent) == "sectPrChange") cycle
            end if
            pre = prefix(x, e)
            sz = xml_child(x, e, d%w, "pgSz")
            mar = xml_child(x, e, d%w, "pgMar")
            ! what is kept comes from the section as read, with Word's
            ! defaults where its properties say nothing
            n = n + 1
            if (allocated(d%sections)) then
                if (size(d%sections) > 0) sec = d%sections(min(n, size(d%sections)))
            end if
            w = nint(20 * width)
            h = nint(20 * height)
            if (width < 0.0) w = sec%page_w
            if (height < 0.0) h = sec%page_h
            t = "<" // qualified(pre, "pgSz") // " " // qualified(pre, "w") // '="' // itoa(w) // '" ' // &
                qualified(pre, "h") // '="' // itoa(h) // '"'
            if (w > h) t = t // " " // qualified(pre, "orient") // '="landscape"'
            t = t // "/><" // qualified(pre, "pgMar")
            do k = 1, 4
                c = nint(20 * margins(k))
                if (margins(k) < 0.0) c = side(k)
                t = t // " " // qualified(pre, trim(SIDES(k))) // '="' // itoa(c) // '"'
            end do
            ! the header's and footer's distances and the gutter as they were
            t = t // " " // qualified(pre, "header") // '="' // itoa(sec%header) // '" ' // &
                qualified(pre, "footer") // '="' // itoa(sec%footer) // '" ' // &
                qualified(pre, "gutter") // '="' // itoa(kept(mar, "gutter", 0)) // '"/>'
            if (sz > 0 .and. mar > 0 .and. x%nodes(mar)%open_lo > x%nodes(sz)%close_hi) then
                ! both in place, in order: replaced together with what lies between
                call push(patches, x%nodes(sz)%open_lo, x%nodes(sz)%close_hi, first_tag(t))
                call push(patches, x%nodes(mar)%open_lo, x%nodes(mar)%close_hi, second_tag(t))
            else
                if (sz > 0) call push(patches, x%nodes(sz)%open_lo, x%nodes(sz)%close_hi, "")
                if (mar > 0) call push(patches, x%nodes(mar)%open_lo, x%nodes(mar)%close_hi, "")
                ! the page after the references, notes' properties and type, as
                ! the schema orders a section's properties
                at = x%nodes(e)%open_hi + 1
                if (x%nodes(e)%close_lo == x%nodes(e)%open_lo) then
                    call push(patches, x%nodes(e)%open_lo, x%nodes(e)%close_hi, open_tag(x, e) // t // &
                        "</" // xml_name(x, e) // ">")
                    cycle
                end if
                c = x%nodes(e)%first
                do while (c > 0)
                    if (x%nodes(c)%kind == XML_ELEMENT) then
                        if (any(BEFORE == xml_local(x, c))) at = x%nodes(c)%close_hi + 1
                    end if
                    c = x%nodes(c)%next
                end do
                call push(patches, at, at - 1, t)
            end if
        end do
        if (size(patches) == 0) return
        call sort_patches(patches)
        call apply(d, part, patches, st)
    contains
        integer function side(q) result(v)
            !! The section's margin q: top, right, bottom or left.
            integer, intent(in) :: q
            select case (q)
            case (1); v = sec%top
            case (2); v = sec%right
            case (3); v = sec%bottom
            case default; v = sec%left
            end select
        end function side

        integer function kept(node, name, default) result(v)
            integer, intent(in) :: node, default
            character(*), intent(in) :: name
            v = twips(x, node, name)
            if (v == UNSET) v = default
        end function kept

        function first_tag(u) result(r)
            character(*), intent(in) :: u
            character(len=:), allocatable :: r
            r = u(1:index(u, "/>"))
            r = r // ">"
        end function first_tag

        function second_tag(u) result(r)
            character(*), intent(in) :: u
            character(len=:), allocatable :: r
            r = u(index(u, "/>") + 2:)
        end function second_tag
    end subroutine docx_page_setup

    subroutine sort_patches(list)
        !! Patches in the order of their places in the text.
        type(xml_patch_t), intent(inout) :: list(:)
        type(xml_patch_t) :: p
        integer :: i, j
        do i = 2, size(list)
            p = list(i)
            j = i - 1
            do while (j >= 1)
                if (list(j)%lo <= p%lo) exit
                list(j + 1) = list(j)
                j = j - 1
            end do
            list(j + 1) = p
        end do
    end subroutine sort_patches

    subroutine docx_insert_table(d, para, rows, cols, st)
        !! A table of `rows` by `cols` empty cells with single borders after
        !! paragraph `para`, as wide as the section's text; a paragraph
        !! follows it where nothing would.
        type(docx_t), intent(inout) :: d
        integer, intent(in) :: para, rows, cols
        type(status_t), intent(out) :: st
        type(xml_doc_t) :: x
        type(xml_patch_t), allocatable :: patches(:)
        character(len=:), allocatable :: pre, t, edge
        integer :: part, pe, width, colw, r, c, nxt
        character(*), parameter :: EDGES(6) = [character(7) :: "top", "left", "bottom", "right", "insideH", "insideV"]
        if (para < 1 .or. para > d%n_paras .or. rows < 1 .or. cols < 1) return
        part = d%paras(para)%part
        x = d%parts(part)%xml
        pe = d%paras(para)%node
        pre = prefix(x, pe)
        width = 9026
        if (allocated(d%sections)) then
            if (size(d%sections) > 0) width = d%sections(size(d%sections))%page_w - &
                d%sections(size(d%sections))%left - d%sections(size(d%sections))%right
        end if
        colw = max(200, width / cols)
        t = "<" // qualified(pre, "tbl") // "><" // qualified(pre, "tblPr") // "><" // qualified(pre, "tblW") // &
            " " // qualified(pre, "w") // '="0" ' // qualified(pre, "type") // '="auto"/><' // &
            qualified(pre, "tblBorders") // ">"
        do c = 1, size(EDGES)
            edge = "<" // qualified(pre, trim(EDGES(c))) // " " // qualified(pre, "val") // '="single" ' // &
                qualified(pre, "sz") // '="4" ' // qualified(pre, "space") // '="0" ' // qualified(pre, "color") // &
                '="auto"/>'
            t = t // edge
        end do
        t = t // "</" // qualified(pre, "tblBorders") // "></" // qualified(pre, "tblPr") // "><" // &
            qualified(pre, "tblGrid") // ">"
        do c = 1, cols
            t = t // "<" // qualified(pre, "gridCol") // " " // qualified(pre, "w") // '="' // itoa(colw) // '"/>'
        end do
        t = t // "</" // qualified(pre, "tblGrid") // ">"
        do r = 1, rows
            t = t // "<" // qualified(pre, "tr") // ">"
            do c = 1, cols
                t = t // "<" // qualified(pre, "tc") // "><" // qualified(pre, "tcPr") // "><" // &
                    qualified(pre, "tcW") // " " // qualified(pre, "w") // '="' // itoa(colw) // '" ' // &
                    qualified(pre, "type") // '="dxa"/></' // qualified(pre, "tcPr") // "><" // qualified(pre, "p") // &
                    "/></" // qualified(pre, "tc") // ">"
            end do
            t = t // "</" // qualified(pre, "tr") // ">"
        end do
        t = t // "</" // qualified(pre, "tbl") // ">"
        nxt = x%nodes(pe)%next
        do while (nxt > 0)
            if (x%nodes(nxt)%kind == XML_ELEMENT) exit
            nxt = x%nodes(nxt)%next
        end do
        if (nxt == 0) then
            t = t // "<" // qualified(pre, "p") // "/>"
        else if (xml_local(x, nxt) /= "p") then
            t = t // "<" // qualified(pre, "p") // "/>"
        end if
        allocate (patches(0))
        call push(patches, x%nodes(pe)%close_hi + 1, x%nodes(pe)%close_hi, t)
        call apply(d, part, patches, st)
    end subroutine docx_insert_table

    pure function itoa(v) result(s)
        integer, intent(in) :: v
        character(len=:), allocatable :: s
        character(len=16) :: buf
        write (buf, '(i0)') v
        s = trim(buf)
    end function itoa

    function with_prop(x, rpr, pre, name, value) result(s)
        !! A w:rPr like rpr (0 for none) with property `name` set, its
        !! children kept in schema order.
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: rpr
        character(*), intent(in) :: pre, name, value
        character(len=:), allocatable :: s, el, tag
        integer :: c, rank_new
        logical :: placed
        rank_new = rank(name)
        el = "<" // qualified(pre, name)
        if (name == "rFonts") then
            ! a family for Latin text, also where it is set apart as complex script
            el = el // " " // qualified(pre, "ascii") // '="' // xml_escape(value, .true.) // '" ' // &
                qualified(pre, "hAnsi") // '="' // xml_escape(value, .true.) // '" ' // qualified(pre, "cs") // &
                '="' // xml_escape(value, .true.) // '"'
        else if (name == "highlight" .and. value == "none") then
            el = el // " " // qualified(pre, "val") // '="none"'
        else if (len(value) > 0) then
            el = el // " " // qualified(pre, "val") // '="' // xml_escape(value, .true.) // '"'
        end if
        el = el // "/>"
        tag = qualified(pre, "rPr")
        if (rpr > 0) tag = xml_name(x, rpr)
        s = "<" // tag // ">"
        placed = .false.
        if (rpr > 0) then
            c = x%nodes(rpr)%first
            do while (c > 0)
                if (x%nodes(c)%kind == XML_ELEMENT) then
                    if (.not. placed .and. rank(xml_local(x, c)) > rank_new) then
                        s = s // el
                        placed = .true.
                    end if
                    if (xml_local(x, c) /= name) s = s // x%text(x%nodes(c)%open_lo:x%nodes(c)%close_hi)
                end if
                c = x%nodes(c)%next
            end do
        end if
        if (.not. placed) s = s // el
        s = s // "</" // tag // ">"
    end function with_prop

    integer function rank(local)
        !! Position in w:rPr's schema order; extensions and the change record
        !! come last.
        character(*), intent(in) :: local
        integer :: k
        rank = 900
        if (local == "rPrChange") rank = 999
        do k = 1, size(RPR_ORDER)
            if (trim(RPR_ORDER(k)) == local) rank = k
        end do
    end function rank

    subroutine tracked_delete(d, a, b, author, st)
        !! The text between two places marked deleted by `author`: each run's
        !! selected part in a w:del as w:delText, the paragraph marks between
        !! marked deleted; text the author's own tracked insertion holds goes.
        type(docx_t), intent(inout) :: d
        type(edit_place_t), intent(in) :: a, b
        character(*), intent(in) :: author
        type(status_t), intent(out) :: st
        type(xml_doc_t) :: x
        type(xml_patch_t), allocatable :: patches(:)
        integer :: part, k, j, j_lo, j_hi, lo, hi, wr, rpr, t1, t2
        character(len=:), allocatable :: pre, rold, close, open, tname, text
        part = d%paras(a%para)%part
        x = d%parts(part)%xml
        allocate (patches(0))
        do k = a%para, b%para
            if (d%paras(k)%part /= part) cycle
            j_lo = d%paras(k)%first_run
            j_hi = d%paras(k)%first_run + d%paras(k)%n_runs - 1
            if (k == a%para) j_lo = max(a%run, j_lo)
            if (k == b%para) j_hi = b%run
            if (k == b%para .and. b%run == 0) j_hi = j_lo - 1
            do j = j_lo, j_hi
                if (.not. editable(d, j)) cycle
                if (d%runs(j)%change == CHANGE_DELETE) cycle
                if (j > j_lo) then
                    if (d%runs(j)%t_first == d%runs(j - 1)%t_first) cycle
                end if
                t1 = d%runs(j)%t_first
                t2 = d%runs(j)%t_last
                if (d%runs(j)%kind == RUN_TEXT) then
                    lo = 1
                    hi = len(d%runs(j)%text)
                    if (j == a%run) lo = a%offset + 1
                    if (j == b%run) hi = min(hi, b%offset)
                    if (hi < lo) cycle
                else
                    if (j == a%run .and. a%offset > 0) cycle
                    if (j == b%run .and. b%offset == 0) cycle
                end if
                if (d%runs(j)%change == CHANGE_INSERT) then
                    if (d%runs(j)%kind == RUN_TEXT) then
                        call push_patch(patches, span_patch(d, j, d%runs(j)%text(1:lo - 1) // &
                            d%runs(j)%text(hi + 1:), ""))
                    else
                        call push(patches, x%nodes(t1)%open_lo, x%nodes(t2)%close_hi, "")
                    end if
                    cycle
                end if
                wr = d%runs(j)%node
                pre = prefix(x, wr)
                rold = ""
                rpr = xml_child(x, wr, d%w, "rPr")
                if (rpr > 0) rold = x%text(x%nodes(rpr)%open_lo:x%nodes(rpr)%close_hi)
                close = "</" // xml_name(x, wr) // ">"
                open = "<" // xml_name(x, wr) // ">"
                if (d%runs(j)%kind == RUN_TEXT) then
                    tname = "t"
                    text = d%runs(j)%text
                    call push(patches, x%nodes(t1)%open_lo, x%nodes(t2)%close_hi, &
                        runs_xml(pre, text(1:lo - 1), tname) // close // change_open(x, pre, "del", author) // &
                        open // rold // runs_xml(pre, text(lo:hi), "delText") // close // "</" // &
                        qualified(pre, "del") // ">" // open // rold // runs_xml(pre, text(hi + 1:), tname))
                else
                    call push(patches, x%nodes(t1)%open_lo, x%nodes(t2)%close_hi, &
                        close // change_open(x, pre, "del", author) // open // rold // &
                        x%text(x%nodes(t1)%open_lo:x%nodes(t2)%close_hi) // close // "</" // &
                        qualified(pre, "del") // ">" // open // rold)
                end if
            end do
            if (k < b%para) call mark_paragraph(d, x, d%paras(k)%node, &
                change_open(x, prefix(x, d%paras(k)%node), "del", author, empty=.true.), patches)
        end do
        if (size(patches) == 0) return
        if (a%run > 0) then
            call apply(d, part, patches, st, node=d%runs(a%run)%node)
        else
            call apply(d, part, patches, st, node=d%paras(a%para)%node)
        end if
    end subroutine tracked_delete

    subroutine mark_paragraph(d, x, pe, el, patches)
        !! Element `el` (w:ins or w:del) as the first property of the mark of
        !! paragraph pe, which makes its paragraph mark a tracked change.
        type(docx_t), intent(in) :: d
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: pe
        character(*), intent(in) :: el
        type(xml_patch_t), allocatable, intent(inout) :: patches(:)
        character(len=:), allocatable :: pre, rpr_el
        integer :: ppr, rpr, at
        pre = prefix(x, pe)
        rpr_el = "<" // qualified(pre, "rPr") // ">" // el // "</" // qualified(pre, "rPr") // ">"
        ppr = xml_child(x, pe, d%w, "pPr")
        if (ppr == 0) then
            rpr_el = "<" // qualified(pre, "pPr") // ">" // rpr_el // "</" // qualified(pre, "pPr") // ">"
            if (x%nodes(pe)%close_lo == x%nodes(pe)%open_lo) then
                call push(patches, x%nodes(pe)%open_lo, x%nodes(pe)%close_hi, open_tag(x, pe) // rpr_el // &
                    "</" // xml_name(x, pe) // ">")
            else
                call push(patches, x%nodes(pe)%open_hi + 1, x%nodes(pe)%open_hi, rpr_el)
            end if
            return
        end if
        rpr = xml_child(x, ppr, d%w, "rPr")
        if (rpr > 0) then
            if (x%nodes(rpr)%close_lo == x%nodes(rpr)%open_lo) then
                call push(patches, x%nodes(rpr)%open_lo, x%nodes(rpr)%close_hi, open_tag(x, rpr) // el // &
                    "</" // xml_name(x, rpr) // ">")
            else
                call push(patches, x%nodes(rpr)%open_hi + 1, x%nodes(rpr)%open_hi, el)
            end if
        else if (x%nodes(ppr)%close_lo == x%nodes(ppr)%open_lo) then
            call push(patches, x%nodes(ppr)%open_lo, x%nodes(ppr)%close_hi, open_tag(x, ppr) // rpr_el // &
                "</" // xml_name(x, ppr) // ">")
        else
            ! w:rPr comes before w:sectPr and w:pPrChange
            at = xml_child(x, ppr, d%w, "sectPr")
            if (at == 0) at = xml_child(x, ppr, d%w, "pPrChange")
            if (at > 0) then
                at = x%nodes(at)%open_lo
            else
                at = x%nodes(ppr)%close_lo
            end if
            call push(patches, at, at - 1, rpr_el)
        end if
    end subroutine mark_paragraph

    function change_open(x, pre, name, author, empty) result(s)
        !! The start tag of a tracked change (w:ins, w:del) with a new id,
        !! the author and the local time; `empty` for an empty element.
        type(xml_doc_t), intent(in) :: x
        character(*), intent(in) :: pre, name, author
        logical, intent(in), optional :: empty
        character(len=:), allocatable :: s
        character(len=8) :: day
        character(len=10) :: time
        character(len=12) :: id
        write (id, '(i0)') next_id(x)
        call date_and_time(day, time)
        s = "<" // qualified(pre, name) // " " // qualified(pre, "id") // '="' // trim(id) // '" ' // &
            qualified(pre, "author") // '="' // xml_escape(author, .true.) // '" ' // qualified(pre, "date") // &
            '="' // day(1:4) // "-" // day(5:6) // "-" // day(7:8) // "T" // time(1:2) // ":" // time(3:4) // &
            ":" // time(5:6) // '"'
        if (present(empty)) then
            if (empty) then
                s = s // "/>"
                return
            end if
        end if
        s = s // ">"
    end function change_open

    subroutine docx_review(d, accept, first, last, st)
        !! Tracked changes accepted or rejected: in paragraphs first..last of
        !! one part, or in every part for first = 0. Insertions and deletions
        !! of text, of paragraph marks (joining paragraphs) and changes of
        !! run and paragraph properties; other change records are dropped
        !! on accepting.
        type(docx_t), intent(inout) :: d
        logical, intent(in) :: accept
        integer, intent(in) :: first, last
        type(status_t), intent(out) :: st
        type(xml_patch_t), allocatable :: patches(:)
        integer :: part, lo, hi
        logical :: changed
        changed = .false.
        do part = 1, d%n_parts
            if (first > 0) then
                if (d%paras(first)%part /= part) cycle
                lo = d%parts(part)%xml%nodes(d%paras(first)%node)%open_lo
                hi = d%parts(part)%xml%nodes(d%paras(max(first, last))%node)%close_hi
            else
                lo = 1
                hi = len(d%parts(part)%xml%text)
            end if
            call review_part(d, d%parts(part)%xml, accept, lo, hi, patches)
            if (size(patches) == 0) cycle
            call package_replace(d%pkg, d%parts(part)%name, xml_serialize(d%parts(part)%xml, outermost(patches)))
            changed = .true.
        end do
        if (changed) call docx_reload(d, st)
    end subroutine docx_review

    subroutine review_part(d, x, accept, lo, hi, patches)
        type(docx_t), intent(in) :: d
        type(xml_doc_t), intent(in) :: x
        logical, intent(in) :: accept
        integer, intent(in) :: lo, hi
        type(xml_patch_t), allocatable, intent(out) :: patches(:)
        integer :: e, par, c, nxt
        character(len=:), allocatable :: name, pre, keep
        logical :: mark
        allocate (patches(0))
        do e = 1, x%n
            if (x%nodes(e)%kind /= XML_ELEMENT .or. x%nodes(e)%ns /= d%w) cycle
            if (x%nodes(e)%open_lo < lo .or. x%nodes(e)%close_hi > hi) cycle
            name = xml_local(x, e)
            par = x%nodes(e)%parent
            mark = .false.
            if (par > 0) then
                if (xml_local(x, par) == "rPr" .and. x%nodes(par)%parent > 0) &
                    mark = xml_local(x, x%nodes(par)%parent) == "pPr"
            end if
            select case (name)
            case ("ins", "moveTo", "del", "moveFrom")
                if (mark) then
                    ! a paragraph mark: kept means the marker goes, removed
                    ! means its paragraph joins the next one
                    call whole(e)
                    if (accept .eqv. (name == "del" .or. name == "moveFrom")) then
                        c = x%nodes(x%nodes(par)%parent)%parent
                        nxt = next_element(x, c)
                        if (nxt > 0) then
                            if (xml_local(x, nxt) == "p" .and. x%nodes(c)%close_lo /= x%nodes(c)%open_lo) &
                                call push(patches, x%nodes(c)%close_lo, content_start(d, x, nxt) - 1, "")
                        end if
                    end if
                else if (accept .eqv. (name == "ins" .or. name == "moveTo")) then
                    call unwrap(e)
                else
                    call whole(e)
                end if
            case ("rPrChange", "pPrChange")
                if (accept) then
                    call whole(e)
                else
                    c = xml_child(x, e, d%w, name(1:3))
                    pre = prefix(x, par)
                    keep = ""
                    if (c > 0) keep = children(x, c)
                    if (name == "pPrChange") then
                        c = xml_child(x, par, d%w, "rPr")
                        if (c > 0) keep = keep // x%text(x%nodes(c)%open_lo:x%nodes(c)%close_hi)
                        c = xml_child(x, par, d%w, "sectPr")
                        if (c > 0) keep = keep // x%text(x%nodes(c)%open_lo:x%nodes(c)%close_hi)
                    end if
                    call push(patches, x%nodes(par)%open_lo, x%nodes(par)%close_hi, "<" // xml_name(x, par) // &
                        ">" // keep // "</" // xml_name(x, par) // ">")
                end if
            case ("numberingChange", "tblPrChange", "tblGridChange", "trPrChange", "tcPrChange", &
                "sectPrChange", "cellIns", "cellDel")
                if (accept) call whole(e)
            case ("delText", "delInstrText")
                ! text of a deletion that is rejected becomes text again
                if (.not. accept .and. x%nodes(e)%close_lo /= x%nodes(e)%open_lo) then
                    pre = prefix(x, e)
                    name = merge("t        ", "instrText", name == "delText")
                    call push(patches, x%nodes(e)%open_lo, x%nodes(e)%close_hi, "<" // &
                        qualified(pre, trim(name)) // ' xml:space="preserve">' // children(x, e) // "</" // &
                        qualified(pre, trim(name)) // ">")
                end if
            end select
        end do
    contains
        subroutine whole(n)
            integer, intent(in) :: n
            call push(patches, x%nodes(n)%open_lo, x%nodes(n)%close_hi, "")
        end subroutine whole

        subroutine unwrap(n)
            integer, intent(in) :: n
            if (x%nodes(n)%close_lo == x%nodes(n)%open_lo) then
                call whole(n)
            else
                call push(patches, x%nodes(n)%open_lo, x%nodes(n)%open_hi, "")
                call push(patches, x%nodes(n)%close_lo, x%nodes(n)%close_hi, "")
            end if
        end subroutine unwrap
    end subroutine review_part

    integer function next_element(x, e) result(n)
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: e
        n = x%nodes(e)%next
        do while (n > 0)
            if (x%nodes(n)%kind == XML_ELEMENT) return
            n = x%nodes(n)%next
        end do
    end function next_element

    function outermost(patches) result(kept)
        !! The patches that no other one encloses (it replaces their bytes).
        type(xml_patch_t), intent(in) :: patches(:)
        type(xml_patch_t), allocatable :: kept(:)
        integer :: i, j
        logical :: inside
        allocate (kept(0))
        do i = 1, size(patches)
            inside = .false.
            do j = 1, size(patches)
                if (i == j .or. patches(j)%hi < patches(j)%lo) cycle
                if (patches(j)%lo <= patches(i)%lo .and. patches(i)%hi <= patches(j)%hi .and. &
                    (patches(j)%hi - patches(j)%lo > patches(i)%hi - patches(i)%lo .or. j < i)) then
                    inside = .true.
                    exit
                end if
            end do
            if (.not. inside) call push_patch(kept, patches(i))
        end do
    end function outermost

    subroutine docx_insert_picture(d, at, bytes, ext, cx, cy, st)
        !! A picture inline at a place: `bytes` of an image with file
        !! extension `ext` (png, jpeg, gif, bmp), shown cx by cy EMU, stored
        !! as a new media part.
        type(docx_t), intent(inout) :: d
        type(edit_place_t), intent(in) :: at
        integer(int8), intent(in) :: bytes(:)
        character(*), intent(in) :: ext
        integer(int64), intent(in) :: cx, cy
        type(status_t), intent(out) :: st
        character(len=:), allocatable :: media, folder, id, ctype, run, size
        character(len=12) :: num
        integer :: n, part, slash, pid
        type(edit_place_t) :: p
        p = normal(d, at)
        if (p%para < 1 .or. p%para > d%n_paras) then
            st = status_fail(STD_ERR_ARGUMENT, "no paragraph for the picture")
            return
        end if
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
        n = 0
        do
            n = n + 1
            write (num, '(i0)') n
            media = "word/media/picture" // trim(num) // "." // ext
            if (.not. package_has(d%pkg, media)) exit
        end do
        call package_replace(d%pkg, media, bytes_to_str(bytes))
        call package_add_default(d%pkg, ext, ctype)
        part = d%paras(p%para)%part
        slash = index(d%parts(part)%name, "/", back=.true.)
        folder = d%parts(part)%name(1:slash)
        call package_add_rel(d%pkg, d%parts(part)%name, REL_IMAGE, media(len(folder) + 1:), id)
        pid = next_id(d%parts(part)%xml)
        write (num, '(i0)') pid
        size = 'cx="' // itoa64(cx) // '" cy="' // itoa64(cy) // '"'
        run = "<w:drawing><wp:inline " // WP_NS // ' distT="0" distB="0" distL="0" distR="0"><wp:extent ' // &
            size // '/><wp:docPr id="' // trim(num) // '" name="Picture ' // trim(num) // '"/>' // &
            "<a:graphic " // A_NS // '><a:graphicData uri="' // PIC_URI // '"><pic:pic ' // PIC_NS // &
            '><pic:nvPicPr><pic:cNvPr id="0" name="' // media(index(media, "/", back=.true.) + 1:) // '"/><pic:cNvPicPr/></pic:nvPicPr>' // &
            "<pic:blipFill><a:blip " // R_NS // ' r:embed="' // id // '"/><a:stretch><a:fillRect/>' // &
            '</a:stretch></pic:blipFill><pic:spPr><a:xfrm><a:off x="0" y="0"/><a:ext ' // size // &
            '/></a:xfrm><a:prstGeom prst="rect"><a:avLst/></a:prstGeom></pic:spPr></pic:pic>' // &
            "</a:graphicData></a:graphic></wp:inline></w:drawing>"
        call insert_content(d, p, run, st)
    end subroutine docx_insert_picture

    subroutine insert_content(d, p, content, st)
        !! Run content (XML with the w prefix) in a run of its own at a place,
        !! in the formatting of the run there.
        type(docx_t), intent(inout) :: d
        type(edit_place_t), intent(in) :: p
        character(*), intent(in) :: content
        type(status_t), intent(out) :: st
        type(xml_doc_t) :: x
        type(xml_patch_t), allocatable :: patches(:)
        type(run_t) :: r
        integer :: part, pe, wr, rpr
        character(len=:), allocatable :: pre, rold, close, open, body
        part = d%paras(p%para)%part
        x = d%parts(part)%xml
        allocate (patches(0))
        if (p%run == 0) then
            pe = d%paras(p%para)%node
            pre = prefix(x, pe)
            body = "<" // qualified(pre, "r") // ">" // with_prefix(content, pre) // "</" // qualified(pre, "r") // ">"
            if (x%nodes(pe)%close_lo == x%nodes(pe)%open_lo) then
                call push(patches, x%nodes(pe)%open_lo, x%nodes(pe)%close_hi, open_tag(x, pe) // body // &
                    "</" // xml_name(x, pe) // ">")
            else
                call push(patches, x%nodes(pe)%close_lo, x%nodes(pe)%close_lo - 1, body)
            end if
        else if (.not. editable(d, p%run)) then
            st = status_fail(STD_ERR_ARGUMENT, "generated text cannot be edited")
            return
        else
            r = d%runs(p%run)
            wr = r%node
            pre = prefix(x, wr)
            rold = ""
            rpr = xml_child(x, wr, d%w, "rPr")
            if (rpr > 0) rold = x%text(x%nodes(rpr)%open_lo:x%nodes(rpr)%close_hi)
            close = "</" // xml_name(x, wr) // ">"
            open = "<" // xml_name(x, wr) // ">"
            body = close // open // rold // with_prefix(content, pre) // close // open // rold
            if (r%kind == RUN_TEXT) then
                call push_patch(patches, span_patch(d, p%run, r%text(1:p%offset) // achar(0) // &
                    r%text(p%offset + 1:), "", body))
            else if (p%offset == 0) then
                call push(patches, x%nodes(r%t_first)%open_lo, x%nodes(r%t_first)%open_lo - 1, body)
            else
                call push(patches, x%nodes(r%t_last)%close_hi + 1, x%nodes(r%t_last)%close_hi, body)
            end if
        end if
        call apply(d, part, patches, st)
    end subroutine insert_content

    function with_prefix(content, pre) result(s)
        !! `content` written with prefix "w:" given the document's prefix.
        character(*), intent(in) :: content, pre
        character(len=:), allocatable :: s
        integer :: k
        s = content
        if (pre == "w") return
        s = ""
        k = 1
        do while (k <= len(content))
            if (k + 2 <= len(content)) then
                if (content(k:k + 2) == "<w:" .or. (k + 3 <= len(content) .and. content(k:min(k + 3, len(content))) &
                    == "</w:")) then
                    if (content(k + 1:k + 1) == "/") then
                        s = s // "</" // qualified(pre, "")
                        k = k + 4
                    else
                        s = s // "<" // qualified(pre, "")
                        k = k + 3
                    end if
                    cycle
                end if
            end if
            s = s // content(k:k)
            k = k + 1
        end do
    end function with_prefix

    subroutine docx_insert_row(d, para, below, st)
        !! An empty row above or below the row that holds a paragraph, with
        !! its row and cell properties (vertical merges left out) and each
        !! cell's first paragraph's properties.
        type(docx_t), intent(inout) :: d
        integer, intent(in) :: para
        logical, intent(in) :: below
        type(status_t), intent(out) :: st
        type(xml_doc_t) :: x
        type(xml_patch_t), allocatable :: patches(:)
        integer :: part, tr, c, tcpr, p, ppr, c2
        character(len=:), allocatable :: pre, row
        tr = ancestor(d, para, "tr")
        if (tr == 0) then
            st = status_fail(STD_ERR_ARGUMENT, "the caret is not in a table")
            return
        end if
        part = d%paras(para)%part
        x = d%parts(part)%xml
        pre = prefix(x, tr)
        row = "<" // qualified(pre, "tr") // ">"
        c = xml_child(x, tr, d%w, "trPr")
        if (c > 0) row = row // x%text(x%nodes(c)%open_lo:x%nodes(c)%close_hi)
        c = x%nodes(tr)%first
        do while (c > 0)
            if (x%nodes(c)%kind == XML_ELEMENT) then
                if (xml_local(x, c) == "tc") then
                    row = row // "<" // qualified(pre, "tc") // ">"
                    tcpr = xml_child(x, c, d%w, "tcPr")
                    if (tcpr > 0) row = row // without(x, tcpr, xml_child(x, tcpr, d%w, "vMerge"))
                    row = row // "<" // qualified(pre, "p") // ">"
                    p = xml_child(x, c, d%w, "p")
                    if (p > 0) then
                        ppr = xml_child(x, p, d%w, "pPr")
                        if (ppr > 0) then
                            c2 = xml_child(x, ppr, d%w, "rPr")
                            row = row // without(x, ppr, c2)
                        end if
                    end if
                    row = row // "</" // qualified(pre, "p") // "></" // qualified(pre, "tc") // ">"
                end if
            end if
            c = x%nodes(c)%next
        end do
        row = row // "</" // qualified(pre, "tr") // ">"
        allocate (patches(0))
        if (below) then
            call push(patches, x%nodes(tr)%close_hi + 1, x%nodes(tr)%close_hi, row)
        else
            call push(patches, x%nodes(tr)%open_lo, x%nodes(tr)%open_lo - 1, row)
        end if
        call apply(d, part, patches, st)
    end subroutine docx_insert_row

    subroutine docx_delete_row(d, para, st)
        !! The row that holds a paragraph removed; the table goes with its
        !! last row.
        type(docx_t), intent(inout) :: d
        integer, intent(in) :: para
        type(status_t), intent(out) :: st
        type(xml_doc_t) :: x
        type(xml_patch_t), allocatable :: patches(:)
        integer :: part, tr, tbl, c, rows
        tr = ancestor(d, para, "tr")
        if (tr == 0) then
            st = status_fail(STD_ERR_ARGUMENT, "the caret is not in a table")
            return
        end if
        part = d%paras(para)%part
        x = d%parts(part)%xml
        tbl = x%nodes(tr)%parent
        rows = 0
        c = x%nodes(tbl)%first
        do while (c > 0)
            if (x%nodes(c)%kind == XML_ELEMENT) then
                if (xml_local(x, c) == "tr") rows = rows + 1
            end if
            c = x%nodes(c)%next
        end do
        allocate (patches(0))
        if (rows > 1 .or. xml_local(x, tbl) /= "tbl") then
            call push(patches, x%nodes(tr)%open_lo, x%nodes(tr)%close_hi, "")
        else
            call push(patches, x%nodes(tbl)%open_lo, x%nodes(tbl)%close_hi, "")
        end if
        call apply(d, part, patches, st)
    end subroutine docx_delete_row

    integer function docx_next_cell(d, para, dir) result(k)
        !! The first paragraph of the cell after (dir 1) or before (dir -1)
        !! the cell that holds a paragraph, across rows; 0 at the table's ends.
        type(docx_t), intent(in) :: d
        integer, intent(in) :: para, dir
        integer :: tc, tr, cell, row, part, p
        k = 0
        tc = ancestor(d, para, "tc")
        if (tc == 0) return
        part = d%paras(para)%part
        associate (x => d%parts(part)%xml)
            tr = x%nodes(tc)%parent
            cell = sibling(x, tc, dir, "tc")
            row = tr
            do while (cell == 0)
                row = sibling(x, row, dir, "tr")
                if (row == 0) return
                if (dir > 0) then
                    cell = xml_child(x, row, d%w, "tc")
                else
                    cell = last_child(x, row, "tc")
                end if
            end do
            p = xml_child(x, cell, d%w, "p")
        end associate
        do k = 1, d%n_paras
            if (d%paras(k)%part == part .and. d%paras(k)%node == p) return
        end do
        k = 0
    end function docx_next_cell

    integer function ancestor(d, para, local) result(a)
        !! The nearest enclosing element `local` of a paragraph, 0 if none.
        type(docx_t), intent(in) :: d
        integer, intent(in) :: para
        character(*), intent(in) :: local
        a = 0
        if (para < 1 .or. para > d%n_paras) return
        associate (x => d%parts(d%paras(para)%part)%xml)
            a = x%nodes(d%paras(para)%node)%parent
            do while (a > 0)
                if (x%nodes(a)%kind == XML_ELEMENT) then
                    if (xml_local(x, a) == local) return
                    if (xml_local(x, a) == "body" .or. xml_local(x, a) == "txbxContent") exit
                end if
                a = x%nodes(a)%parent
            end do
        end associate
        a = 0
    end function ancestor

    integer function sibling(x, e, dir, local) result(s)
        !! The next (dir 1) or previous (dir -1) sibling element `local` of e.
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: e, dir
        character(*), intent(in) :: local
        integer :: c
        s = 0
        if (dir > 0) then
            c = x%nodes(e)%next
            do while (c > 0)
                if (x%nodes(c)%kind == XML_ELEMENT) then
                    if (xml_local(x, c) == local) then
                        s = c
                        return
                    end if
                end if
                c = x%nodes(c)%next
            end do
        else
            c = x%nodes(x%nodes(e)%parent)%first
            do while (c > 0 .and. c /= e)
                if (x%nodes(c)%kind == XML_ELEMENT) then
                    if (xml_local(x, c) == local) s = c
                end if
                c = x%nodes(c)%next
            end do
        end if
    end function sibling

    integer function last_child(x, e, local) result(s)
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: e
        character(*), intent(in) :: local
        integer :: c
        s = 0
        c = x%nodes(e)%first
        do while (c > 0)
            if (x%nodes(c)%kind == XML_ELEMENT) then
                if (xml_local(x, c) == local) s = c
            end if
            c = x%nodes(c)%next
        end do
    end function last_child

    integer function next_id(x) result(id)
        !! A number above every numeric id attribute of the part (and the
        !! ids given before), for change marks and drawings.
        type(xml_doc_t), intent(in) :: x
        integer :: e, v, ios
        character(len=:), allocatable :: a
        do e = 1, x%n
            if (x%nodes(e)%kind /= XML_ELEMENT) cycle
            a = xml_attr(x, e, "id")
            if (len(a) == 0 .or. len(a) > 9) cycle
            if (verify(a, "0123456789") /= 0) cycle
            read (a, *, iostat=ios) v
            if (ios == 0) last_id = max(last_id, v)
        end do
        last_id = last_id + 1
        id = last_id
    end function next_id

    pure function itoa64(v) result(s)
        integer(int64), intent(in) :: v
        character(len=:), allocatable :: s
        character(len=24) :: buf
        write (buf, '(i0)') v
        s = trim(buf)
    end function itoa64

    ! --- content controls bound to data ------------------------------------------

    subroutine control_of(d, part, node, sdt, bound, plain, multi)
        !! The content control (w:sdt) around element `node`, 0 if none: is
        !! it bound to data (w:dataBinding), a plain-text control (w:text),
        !! and may that hold several lines.
        type(docx_t), intent(in) :: d
        integer, intent(in) :: part, node
        integer, intent(out) :: sdt
        logical, intent(out) :: bound, plain, multi
        integer :: pr, t
        character(len=:), allocatable :: v
        bound = .false.
        plain = .false.
        multi = .false.
        associate (x => d%parts(part)%xml)
            sdt = node
            do while (sdt > 0)
                if (x%nodes(sdt)%kind == XML_ELEMENT .and. x%nodes(sdt)%ns == d%w) then
                    if (xml_local(x, sdt) == "sdt") exit
                    if (xml_local(x, sdt) == "body") then
                        sdt = 0
                        exit
                    end if
                end if
                sdt = x%nodes(sdt)%parent
            end do
            if (sdt == 0) return
            pr = xml_child(x, sdt, d%w, "sdtPr")
            if (pr == 0) return
            bound = xml_child(x, pr, d%w, "dataBinding") > 0
            t = xml_child(x, pr, d%w, "text")
            plain = t > 0
            if (plain) then
                v = xml_attr(x, t, "multiLine")
                multi = v == "1" .or. v == "true" .or. v == "on"
            end if
        end associate
    end subroutine control_of

    subroutine binding_of(d, part, node, b)
        !! The data binding of a plain-text control around `node` (b%nth = 0
        !! for none): its place among the part's bound controls and where its
        !! value is stored.
        type(docx_t), intent(in) :: d
        integer, intent(in) :: part, node
        type(binding_t), intent(out) :: b
        integer :: sdt, e, db
        logical :: bound, plain, multi
        if (node <= 0) return
        call control_of(d, part, node, sdt, bound, plain, multi)
        if (.not. (bound .and. plain)) return
        associate (x => d%parts(part)%xml)
            b%part = part
            do e = 1, sdt
                if (is_bound(d, x, e)) b%nth = b%nth + 1
            end do
            db = xml_child(x, xml_child(x, sdt, d%w, "sdtPr"), d%w, "dataBinding")
            b%store = xml_attr(x, db, "storeItemID")
            b%xpath = xml_attr(x, db, "xpath")
            b%prefixes = xml_attr(x, db, "prefixMappings")
        end associate
    end subroutine binding_of

    logical function is_bound(d, x, e)
        type(docx_t), intent(in) :: d
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: e
        is_bound = .false.
        if (x%nodes(e)%kind /= XML_ELEMENT .or. x%nodes(e)%ns /= d%w) return
        if (xml_local(x, e) /= "sdt") return
        is_bound = xml_child(x, xml_child(x, e, d%w, "sdtPr"), d%w, "dataBinding") > 0
    end function is_bound

    subroutine store_binding(d, b)
        !! The text of the b%nth bound control written to the data it is
        !! bound to, which Word shows when it opens the document.
        type(docx_t), intent(inout) :: d
        type(binding_t), intent(in) :: b
        type(builder_t) :: text
        type(xml_doc_t) :: data
        type(status_t) :: st
        character(len=:), allocatable :: name, content
        integer :: e, n, sdt, at, paras
        sdt = 0
        n = 0
        associate (x => d%parts(b%part)%xml)
            do e = 1, x%n
                if (.not. is_bound(d, x, e)) cycle
                n = n + 1
                if (n == b%nth) then
                    sdt = e
                    exit
                end if
            end do
            if (sdt == 0) return
            ! the control's text: its w:t, paragraphs on lines of their own
            paras = 0
            do e = sdt + 1, x%n
                if (x%nodes(e)%open_lo > x%nodes(sdt)%close_hi) exit
                if (x%nodes(e)%kind /= XML_ELEMENT .or. x%nodes(e)%ns /= d%w) cycle
                if (xml_local(x, e) == "p") then
                    paras = paras + 1
                    if (paras > 1) call text%add(achar(10))
                else if (xml_local(x, e) == "t") then
                    call text%add(xml_content(x, e))
                end if
            end do
        end associate
        name = data_part(d, b%store)
        if (len(name) == 0) return
        call package_part(d%pkg, name, content, st)
        if (.not. st%ok()) return
        call xml_parse(content, data, st)
        if (.not. st%ok()) return
        at = xpath_element(data, b%xpath, b%prefixes)
        if (at == 0) return
        if (data%nodes(at)%close_lo == data%nodes(at)%open_lo) then
            content = content(1:data%nodes(at)%open_lo - 1) // open_tag(data, at) // xml_escape(text%str()) // &
                "</" // xml_name(data, at) // ">" // content(data%nodes(at)%close_hi + 1:)
        else
            content = content(1:data%nodes(at)%open_hi) // xml_escape(text%str()) // &
                content(data%nodes(at)%close_lo:)
        end if
        call package_replace(d%pkg, name, content)
        call show_binding(d, b, sdt, text%str())
    end subroutine store_binding

    subroutine show_binding(d, b, edited, value)
        !! The other plain-text controls of the part bound to the same data
        !! show its new value, as Word shows them when it opens the document:
        !! the value in their first w:t, their other w:t emptied, and their
        !! placeholder ended.
        type(docx_t), intent(inout) :: d
        type(binding_t), intent(in) :: b
        integer, intent(in) :: edited
        character(*), intent(in) :: value
        type(xml_patch_t), allocatable :: patches(:)
        type(xml_patch_t) :: p
        type(status_t) :: st
        integer :: e, c, t, db, pr
        logical :: first
        allocate (patches(0))
        associate (x => d%parts(b%part)%xml)
            do e = 1, x%n
                if (e == edited .or. .not. is_bound(d, x, e)) cycle
                pr = xml_child(x, e, d%w, "sdtPr")
                if (xml_child(x, pr, d%w, "text") == 0) cycle
                db = xml_child(x, pr, d%w, "dataBinding")
                if (upper(xml_attr(x, db, "storeItemID")) /= upper(b%store) .or. &
                    xml_attr(x, db, "xpath") /= b%xpath) cycle
                c = xml_child(x, e, d%w, "sdtContent")
                if (c == 0) cycle
                first = .true.
                do t = c + 1, x%n
                    if (x%nodes(t)%open_lo > x%nodes(c)%close_hi) exit
                    if (x%nodes(t)%kind /= XML_ELEMENT .or. x%nodes(t)%ns /= d%w) cycle
                    if (xml_local(x, t) /= "t") cycle
                    if (first) then
                        call set(p, x%nodes(t)%open_lo, x%nodes(t)%close_hi, "<" // xml_name(x, t) // &
                            ' xml:space="preserve">' // xml_escape(value) // "</" // xml_name(x, t) // ">")
                        first = .false.
                    else
                        call set(p, x%nodes(t)%open_lo, x%nodes(t)%close_hi, "")
                    end if
                    call push_patch(patches, p)
                end do
                if (.not. first) call end_placeholder(d, b%part, c, patches)
            end do
            if (size(patches) == 0) return
            call package_replace(d%pkg, d%parts(b%part)%name, xml_serialize(x, patches))
        end associate
        call docx_reload(d, st)
    end subroutine show_binding

    function data_part(d, store) result(name)
        !! The part with data store `store`: the core and extended document
        !! properties by their fixed ids, else the custom XML item whose
        !! properties name it.
        type(docx_t), intent(in) :: d
        character(*), intent(in) :: store
        character(len=:), allocatable :: name, id, props
        type(status_t) :: st
        integer :: k, at
        name = ""
        id = upper(store)
        if (id == "{6C3C8BC8-F283-45AE-878A-BAB7291924A1}") then
            name = "docProps/core.xml"
            return
        else if (id == "{6668398D-A668-4E3E-A5EB-62B293D839F1}") then
            name = "docProps/app.xml"
            return
        end if
        do k = 1, d%pkg%zip%n
            associate (entry => d%pkg%zip%entries(k)%name)
                at = index(entry, "/itemProps")
                if (at == 0 .or. index(entry, "customXml/") /= 1) cycle
                call package_part(d%pkg, entry, props, st)
                if (.not. st%ok()) cycle
                if (index(upper(props), id) == 0) cycle
                name = entry(1:at) // "item" // entry(at + 10:)
                return
            end associate
        end do
    end function data_part

    integer function xpath_element(x, path, prefixes) result(e)
        !! The element of a positional path such as /ns0:root[1]/ns1:title[1]
        !! with prefixes declared as in w:prefixMappings; 0 if absent.
        type(xml_doc_t), intent(in) :: x
        character(*), intent(in) :: path, prefixes
        character(len=:), allocatable :: step, local, pfx
        integer :: lo, hi, nth, colon, bra, c, seen, ns
        e = 0
        lo = 1
        do while (lo <= len(path))
            if (path(lo:lo) == "/") then
                lo = lo + 1
                cycle
            end if
            hi = index(path(lo:), "/")
            if (hi == 0) then
                hi = len(path)
            else
                hi = lo + hi - 2
            end if
            step = path(lo:hi)
            lo = hi + 2
            nth = 1
            bra = index(step, "[")
            if (bra > 0) then
                read (step(bra + 1:index(step, "]") - 1), *, err=9) nth
                step = step(1:bra - 1)
            end if
            colon = index(step, ":")
            pfx = step(1:max(0, colon - 1))
            local = step(colon + 1:)
            ns = 0
            if (len(pfx) > 0) ns = xml_ns_number(x, prefix_uri(prefixes, pfx))
            if (e == 0) then
                c = x%root
            else
                c = x%nodes(e)%first
            end if
            seen = 0
            e = 0
            do while (c > 0)
                if (x%nodes(c)%kind == XML_ELEMENT) then
                    if (xml_local(x, c) == local .and. (len(pfx) == 0 .or. x%nodes(c)%ns == ns)) then
                        seen = seen + 1
                        if (seen == nth) then
                            e = c
                            exit
                        end if
                    end if
                end if
                if (c == x%root) exit
                c = x%nodes(c)%next
            end do
            if (e == 0) return
        end do
        return
9       e = 0
    end function xpath_element

    function prefix_uri(prefixes, pfx) result(uri)
        !! The URI of `pfx` in "xmlns:p='uri' xmlns:q='uri'".
        character(*), intent(in) :: prefixes, pfx
        character(len=:), allocatable :: uri
        integer :: at, q
        character :: quote
        uri = ""
        at = index(prefixes, "xmlns:" // pfx // "=")
        if (at == 0) return
        at = at + len("xmlns:" // pfx // "=")
        quote = prefixes(at:at)
        q = index(prefixes(at + 1:), quote)
        if (q == 0) return
        uri = prefixes(at + 1:at + q - 1)
    end function prefix_uri

    pure function upper(s) result(u)
        character(*), intent(in) :: s
        character(len=len(s)) :: u
        integer :: k
        u = s
        do k = 1, len(s)
            if (s(k:k) >= "a" .and. s(k:k) <= "z") u(k:k) = achar(iachar(s(k:k)) - 32)
        end do
    end function upper

    ! --- places ----------------------------------------------------------------

    integer function docx_place_index(d, at) result(k)
        !! The place as a byte index in its paragraph's text as
        !! doc_para_text gives it, which edits inside the paragraph keep.
        type(docx_t), intent(in) :: d
        type(edit_place_t), intent(in) :: at
        k = doc_place_index(d, at)
    end function docx_place_index

    type(edit_place_t) function docx_place_at(d, para, index) result(at)
        !! The place at byte `index` of a paragraph's text: in the run that
        !! holds it, at the end of a run rather than the start of the next.
        type(docx_t), intent(in) :: d
        integer, intent(in) :: para, index
        at = doc_place_at(d, para, index)
    end function docx_place_at

    type(edit_place_t) function normal(d, at) result(p)
        !! Run 0 of a paragraph with runs as the start of its first run, and
        !! an offset inside a UTF-8 sequence moved back to the character's
        !! start, so that no edit splits a character.
        type(docx_t), intent(in) :: d
        type(edit_place_t), intent(in) :: at
        p = at
        if (p%para < 1 .or. p%para > d%n_paras) return
        if (p%run == 0 .and. d%paras(p%para)%n_runs > 0) then
            p%run = d%paras(p%para)%first_run
            p%offset = 0
        end if
        if (p%run < 1 .or. p%run > d%n_runs) return
        if (d%runs(p%run)%kind /= RUN_TEXT .or. .not. allocated(d%runs(p%run)%text)) return
        p%offset = max(0, min(p%offset, len(d%runs(p%run)%text)))
        do while (p%offset > 0 .and. p%offset < len(d%runs(p%run)%text))
            if (iand(iachar(d%runs(p%run)%text(p%offset + 1:p%offset + 1)), 192) /= 128) exit
            p%offset = p%offset - 1
        end do
    end function normal

    logical function later(a, b)
        type(edit_place_t), intent(in) :: a, b
        later = a%para > b%para .or. (a%para == b%para .and. (a%run > b%run .or. (a%run == b%run .and. a%offset > b%offset)))
    end function later

    logical function editable(d, j)
        type(docx_t), intent(in) :: d
        integer, intent(in) :: j
        editable = .false.
        if (j < 1 .or. j > d%n_runs) return
        editable = d%runs(j)%t_first > 0
    end function editable

    ! --- XML -------------------------------------------------------------------

    function span_patch(d, j, text, insert, mark) result(patch)
        !! The elements of run j replaced by `text` as runs' content; a NUL in
        !! `text` stands for `insert`, and for `mark` (raw XML) after it.
        type(docx_t), intent(in) :: d
        integer, intent(in) :: j
        character(*), intent(in) :: text, insert
        character(*), intent(in), optional :: mark
        type(xml_patch_t) :: patch
        character(len=:), allocatable :: pre, name, body
        integer :: k, part, lo, hi
        part = d%runs(j)%part
        pre = prefix(d%parts(part)%xml, d%runs(j)%node)
        name = "t"
        if (xml_local(d%parts(part)%xml, d%runs(j)%t_first) == "delText") name = "delText"
        lo = d%parts(part)%xml%nodes(d%runs(j)%t_first)%open_lo
        hi = d%parts(part)%xml%nodes(d%runs(j)%t_last)%close_hi
        k = index(text, achar(0))
        if (k == 0) then
            body = runs_xml(pre, text, name)
        else if (present(mark)) then
            body = runs_xml(pre, text(1:k - 1) // insert, name) // mark // runs_xml(pre, text(k + 1:), name)
        else
            body = runs_xml(pre, text(1:k - 1) // insert // text(k + 1:), name)
        end if
        patch%lo = lo
        patch%hi = hi
        patch%text = body
    end function span_patch

    function runs_xml(pre, text, name) result(s)
        !! Run content for `text`: text elements, w:tab for TAB, w:br for LF,
        !! a page break for FF.
        character(*), intent(in) :: pre, text
        character(*), intent(in), optional :: name
        character(len=:), allocatable :: s
        type(builder_t) :: b
        character(len=:), allocatable :: t
        integer :: lo, k
        t = "t"
        if (present(name)) t = name
        lo = 1
        do k = 1, len(text) + 1
            if (k <= len(text)) then
                if (text(k:k) /= achar(9) .and. text(k:k) /= achar(10) .and. text(k:k) /= achar(12)) cycle
            end if
            if (k > lo) call b%add("<" // qualified(pre, t) // ' xml:space="preserve">' // xml_escape(text(lo:k - 1)) // "</" // qualified(pre, t) // ">")
            if (k <= len(text)) then
                if (text(k:k) == achar(9)) call b%add("<" // qualified(pre, "tab") // "/>")
                if (text(k:k) == achar(10)) call b%add("<" // qualified(pre, "br") // "/>")
                if (text(k:k) == achar(12)) call b%add("<" // qualified(pre, "br") // " " // &
                    qualified(pre, "type") // '="page"/>')
            end if
            lo = k + 1
        end do
        s = b%str()
    end function runs_xml

    function prefix(x, e) result(pre)
        !! The namespace prefix of element e ("" for none).
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: e
        character(len=:), allocatable :: pre, name
        integer :: k
        name = xml_name(x, e)
        k = index(name, ":")
        pre = name(1:max(0, k - 1))
    end function prefix

    pure function qualified(pre, local) result(s)
        character(*), intent(in) :: pre, local
        character(len=:), allocatable :: s
        if (len(pre) == 0) then
            s = local
        else
            s = pre // ":" // local
        end if
    end function qualified

    function open_tag(x, e) result(s)
        !! The start tag of e, as a start tag also when e is empty.
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: e
        character(len=:), allocatable :: s
        s = x%text(x%nodes(e)%open_lo:x%nodes(e)%open_hi)
        if (x%nodes(e)%close_lo == x%nodes(e)%open_lo) then
            s = s(1:len(s) - 2)
            s = trim(s) // ">"
        end if
    end function open_tag

    function children(x, e) result(s)
        !! The content of e between its tags.
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: e
        character(len=:), allocatable :: s
        s = ""
        if (x%nodes(e)%close_lo /= x%nodes(e)%open_lo) s = x%text(x%nodes(e)%open_hi + 1:x%nodes(e)%close_lo - 1)
    end function children

    function without(x, e, cut) result(s)
        !! Element e as text without its child `cut` (0 for none).
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: e, cut
        character(len=:), allocatable :: s
        if (cut == 0) then
            s = x%text(x%nodes(e)%open_lo:x%nodes(e)%close_hi)
        else
            s = x%text(x%nodes(e)%open_lo:x%nodes(cut)%open_lo - 1) // x%text(x%nodes(cut)%close_hi + 1:x%nodes(e)%close_hi)
        end if
    end function without

    integer function content_start(d, x, p) result(k)
        !! The first byte of paragraph p after its start tag and properties.
        type(docx_t), intent(in) :: d
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: p
        integer :: ppr
        ppr = xml_child(x, p, d%w, "pPr")
        if (ppr > 0) then
            k = x%nodes(ppr)%close_hi + 1
        else
            k = x%nodes(p)%open_hi + 1
        end if
    end function content_start

    subroutine set(p, lo, hi, text)
        type(xml_patch_t), intent(out) :: p
        integer, intent(in) :: lo, hi
        character(*), intent(in) :: text
        p%lo = lo
        p%hi = hi
        p%text = text
    end subroutine set

    subroutine push(list, lo, hi, text)
        type(xml_patch_t), allocatable, intent(inout) :: list(:)
        integer, intent(in) :: lo, hi
        character(*), intent(in) :: text
        type(xml_patch_t) :: p
        call set(p, lo, hi, text)
        call push_patch(list, p)
    end subroutine push

    subroutine push_patch(list, p)
        type(xml_patch_t), allocatable, intent(inout) :: list(:)
        type(xml_patch_t), intent(in) :: p
        type(xml_patch_t), allocatable :: grown(:)
        integer :: k
        allocate (grown(size(list) + 1))
        do k = 1, size(list)
            grown(k) = list(k)
        end do
        grown(size(list) + 1) = p
        call move_alloc(grown, list)
    end subroutine push_patch

    subroutine apply(d, part, patches, st, node, more)
        !! The patches applied to a part and the document read again; with
        !! `node` (and `more`), the elements whose text changed, the data
        !! binding of each content control around them gets its new text.
        type(docx_t), intent(inout) :: d
        integer, intent(in) :: part
        type(xml_patch_t), intent(in) :: patches(:)
        type(status_t), intent(out) :: st
        integer, intent(in), optional :: node, more(:)
        type(binding_t), allocatable :: bs(:)
        type(xml_patch_t), allocatable :: all(:)
        integer, allocatable :: nodes(:), sdts(:)
        integer :: k, sdt
        logical :: bound, plain, multi
        all = patches
        allocate (nodes(0), sdts(0), bs(0))
        if (present(node)) nodes = [nodes, node]
        if (present(more)) nodes = [nodes, more]
        do k = 1, size(nodes)
            if (nodes(k) <= 0) cycle
            call control_of(d, part, nodes(k), sdt, bound, plain, multi)
            if (sdt == 0 .or. any(sdts == sdt)) cycle
            sdts = [sdts, sdt]
            bs = [bs, binding_t()]
            call binding_of(d, part, nodes(k), bs(size(bs)))
            call end_placeholder(d, part, nodes(k), all)
        end do
        call package_replace(d%pkg, d%parts(part)%name, xml_serialize(d%parts(part)%xml, all))
        call docx_reload(d, st)
        if (.not. st%ok()) return
        do k = 1, size(bs)
            if (bs(k)%nth > 0) call store_binding(d, bs(k))
        end do
    end subroutine apply

    subroutine end_placeholder(d, part, node, patches)
        !! Text edited in a content control that shows its placeholder
        !! (w:showingPlcHdr) is the control's content from then on, as when
        !! typing in Word: the mark goes, and so does the placeholder style
        !! (the style named Placeholder Text) of its runs; else Word would
        !! still show the placeholder or grey the text.
        type(docx_t), intent(in) :: d
        integer, intent(in) :: part, node
        type(xml_patch_t), allocatable, intent(inout) :: patches(:)
        type(xml_patch_t) :: cut
        integer :: sdt, pr, mark, content, e, k
        logical :: bound, plain, multi
        character(len=:), allocatable :: style
        call control_of(d, part, node, sdt, bound, plain, multi)
        if (sdt == 0) return
        associate (x => d%parts(part)%xml)
            pr = xml_child(x, sdt, d%w, "sdtPr")
            if (pr == 0) return
            mark = xml_child(x, pr, d%w, "showingPlcHdr")
            if (mark == 0) return
            call set(cut, x%nodes(mark)%open_lo, x%nodes(mark)%close_hi, "")
            call push_patch(patches, cut)
            style = ""
            do k = 1, size(d%styles)
                if (upper(trim(d%styles(k)%name)) == "PLACEHOLDER TEXT") style = trim(d%styles(k)%id)
            end do
            content = xml_child(x, sdt, d%w, "sdtContent")
            if (len(style) == 0 .or. content == 0) return
            do e = content + 1, x%n
                if (x%nodes(e)%open_lo > x%nodes(content)%close_hi) exit
                if (x%nodes(e)%kind /= XML_ELEMENT .or. x%nodes(e)%ns /= d%w) cycle
                if (xml_local(x, e) /= "rStyle") cycle
                if (xml_attr(x, e, "val") /= style) cycle
                call set(cut, x%nodes(e)%open_lo, x%nodes(e)%close_hi, "")
                call push_patch(patches, cut)
            end do
        end associate
    end subroutine end_placeholder

end module ooxml_edit
