module ooxml_write
    !! A fortdoc document written as a new Word document, for Save as,
    !! conversion from OpenDocument and new documents. The model holds
    !! resolved properties, so every paragraph and run states all of its own
    !! formatting over document defaults and no styles: the file reads back
    !! as the same model whatever styles the original used. List labels are
    !! the model's: a numbering instance starts where a list's numbers do not
    !! go on by one.
    use iso_fortran_env, only: int8, int64
    use fortstd, only: status_t, builder_t, write_file, str_to_bytes, replace_all
    use fortstd_xml, only: xml_escape
    use fortzip, only: zip_writer_t, zip_add, zip_finish
    use fortdoc
    use fortmath_markup, only: noad_to_omml
    implicit none
    private
    public :: docx_write

    character(*), parameter :: NSW = 'xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main" ' // &
        'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships" ' // &
        'xmlns:wp="http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing" ' // &
        'xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" ' // &
        'xmlns:pic="http://schemas.openxmlformats.org/drawingml/2006/picture" ' // &
        'xmlns:wps="http://schemas.microsoft.com/office/word/2010/wordprocessingShape" ' // &
        'xmlns:m="http://schemas.openxmlformats.org/officeDocument/2006/math"'
    character(*), parameter :: RELS = "http://schemas.openxmlformats.org/officeDocument/2006/relationships", &
        PKG_RELS = "http://schemas.openxmlformats.org/package/2006/relationships", &
        CT_MAIN = "application/vnd.openxmlformats-officedocument.wordprocessingml."
    ! w:tab kinds by TAB_* (left to clear)
    character(len=7), parameter :: TAB_NAMES(6) = [character(len=7) :: "left", "center", "right", "decimal", &
        "bar", "clear"]
    ! the first number of tracked changes, past the comments'
    integer, parameter :: CHANGE_IDS = 100000
    ! Word's highlight colours by name and colour
    character(len=11), parameter :: HL_NAMES(16) = [character(len=11) :: "black", "blue", "cyan", "green", &
        "magenta", "red", "yellow", "white", "darkBlue", "darkCyan", "darkGreen", "darkMagenta", "darkRed", &
        "darkYellow", "darkGray", "lightGray"]
    integer, parameter :: HL_RGB(16) = [int(z'000000'), int(z'0000FF'), int(z'00FFFF'), int(z'00FF00'), &
        int(z'FF00FF'), int(z'FF0000'), int(z'FFFF00'), int(z'FFFFFF'), int(z'000080'), int(z'008080'), &
        int(z'008000'), int(z'800080'), int(z'800000'), int(z'808000'), int(z'808080'), int(z'C0C0C0')]

    ! a transparent picture of one pixel, for pictures the source lacks
    integer(int8), parameter :: EMPTY_PNG(70) = int([-119, 80, 78, 71, 13, 10, 26, 10, 0, 0, 0, 13, 73, 72, 68, &
        82, 0, 0, 0, 1, 0, 0, 0, 1, 8, 6, 0, 0, 0, 31, 21, -60, -119, 0, 0, 0, 13, 73, 68, 65, 84, 120, -100, 99, &
        96, 96, 96, 96, 0, 0, 0, 5, 0, 1, -91, -10, 69, 64, 0, 0, 0, 0, 73, 69, 78, 68, -82, 66, 96, -126], int8)

    type :: abstract_t
        !! A written abstract list: its levels' patterns (format, text and
        !! suffix), first numbers and w:lvl elements.
        character(len=256) :: pattern(0:8) = ""
        character(len=1024) :: lvl(0:8) = ""
        integer :: start(0:8) = 1
    end type abstract_t

    type :: writer_t
        type(builder_t) :: rels, types, numbering, nums, notes, endnotes
        ! relationships of the footnotes, endnotes, the header or footer
        ! being written and the comments, for `part` 1 to 4 (0 the main
        ! document's)
        type(builder_t) :: part_rels(4)
        integer :: part = 0
        ! the comments' part, and each comment's first and last run
        type(builder_t) :: comments
        integer, allocatable :: c_first(:), c_last(:)
        type(zip_writer_t) :: zip
        integer :: n_rels = 0, n_pictures = 0, n_shapes = 0, n_headers = 0
        ! tracked changes written, numbered from CHANGE_IDS on, apart from
        ! the comments' numbers
        integer :: n_changes = 0
        ! numbering: instances made so far, the last labelled paragraph's
        ! list, label pattern and number, and its instance
        ! numbering: abstract lists, one per list of the model; the
        ! instance in use, and the numbers Word has reached at each level
        type(abstract_t), allocatable :: abstracts(:)
        integer :: n_abstracts = 0, n_nums = 0, cur_list = -999, cur_num = 0
        integer :: counters(0:8) = 0
        logical :: any_notes = .false., any_endnotes = .false.
    end type writer_t

contains

    subroutine docx_write(d, path, st)
        !! Document d as the Word document `path`.
        class(document_t), intent(in) :: d
        character(*), intent(in) :: path
        type(status_t), intent(out) :: st
        type(writer_t) :: w
        type(builder_t) :: body
        integer(int8), allocatable :: bytes(:)
        character(len=:), allocatable :: sect, id
        integer :: k, j
        allocate (w%abstracts(8), w%c_first(d%n_comments), w%c_last(d%n_comments))
        do k = 1, d%n_comments
            call doc_comment_range(d, k, w%c_first(k), w%c_last(k))
        end do
        call w%types%add('<Default Extension="rels" ContentType="application/vnd.openxmlformats-package.' // &
            'relationships+xml"/><Default Extension="xml" ContentType="application/xml"/>')
        id = rel(w, "styles", "styles.xml")
        id = rel(w, "settings", "settings.xml")
        if (allocated(d%body)) call body_blocks(d, w, body)
        sect = section(d, w, n_sections(d))
        call add_part(w, "word/document.xml", '<w:document ' // NSW // '><w:body>' // body%str() // sect // &
            '</w:body></w:document>', CT_MAIN // "document.main+xml")
        call add_part(w, "word/styles.xml", '<w:styles ' // NSW // '>' // doc_defaults(d) // &
            '<w:style w:type="paragraph" w:default="1" w:styleId="Normal"><w:name w:val="Normal"/></w:style>' // &
            '</w:styles>', CT_MAIN // "styles+xml")
        call add_part(w, "word/settings.xml", '<w:settings ' // NSW // '><w:defaultTabStop w:val="' // &
            itoa(d%default_tab) // '"/>' // trim(merge("<w:evenAndOddHeaders/>", "                      ", d%even_odd)) // &
            '<w:compat><w:compatSetting w:name="compatibilityMode" ' // &
            'w:uri="http://schemas.microsoft.com/office/word" w:val="15"/></w:compat></w:settings>', &
            CT_MAIN // "settings+xml")
        if (w%n_nums > 0) then
            id = rel(w, "numbering", "numbering.xml")
            ! Word wants the abstract definitions before the instances
            do k = 1, w%n_abstracts
                call w%numbering%add('<w:abstractNum w:abstractNumId="' // itoa(k) // '"><w:multiLevelType ' // &
                    'w:val="multilevel"/>')
                do j = 0, 8
                    call w%numbering%add(trim(w%abstracts(k)%lvl(j)))
                end do
                call w%numbering%add('</w:abstractNum>')
            end do
            call add_part(w, "word/numbering.xml", '<w:numbering ' // NSW // '>' // w%numbering%str() // &
                w%nums%str() // '</w:numbering>', CT_MAIN // "numbering+xml")
        end if
        if (w%any_notes) then
            id = rel(w, "footnotes", "footnotes.xml")
            call add_part(w, "word/footnotes.xml", '<w:footnotes ' // NSW // '>' // separators("footnote") // &
                w%notes%str() // '</w:footnotes>', CT_MAIN // "footnotes+xml")
        end if
        if (w%any_endnotes) then
            id = rel(w, "endnotes", "endnotes.xml")
            call add_part(w, "word/endnotes.xml", '<w:endnotes ' // NSW // '>' // separators("endnote") // &
                w%endnotes%str() // '</w:endnotes>', CT_MAIN // "endnotes+xml")
        end if
        if (w%comments%n > 0) then
            id = rel(w, "comments", "comments.xml")
            call add_part(w, "word/comments.xml", '<w:comments ' // NSW // '>' // w%comments%str() // &
                '</w:comments>', CT_MAIN // "comments+xml")
            call part_rels(w, 4, "word/_rels/comments.xml.rels")
        end if
        call part_rels(w, 1, "word/_rels/footnotes.xml.rels")
        call part_rels(w, 2, "word/_rels/endnotes.xml.rels")
        call zip_add(w%zip, "word/_rels/document.xml.rels", str_to_bytes(decl() // '<Relationships xmlns="' // &
            PKG_RELS // '">' // w%rels%str() // '</Relationships>'))
        call zip_add(w%zip, "_rels/.rels", str_to_bytes(decl() // '<Relationships xmlns="' // PKG_RELS // &
            '"><Relationship Id="rId1" Type="' // RELS // '/officeDocument" Target="word/document.xml"/>' // &
            '</Relationships>'))
        call zip_add(w%zip, "[Content_Types].xml", str_to_bytes(decl() // '<Types xmlns="http://schemas.' // &
            'openxmlformats.org/package/2006/content-types">' // w%types%str() // '</Types>'))
        call zip_finish(w%zip, bytes)
        call write_file(path, bytes, st)
    end subroutine docx_write

    ! --- body ----------------------------------------------------------------

    subroutine body_blocks(d, w, b)
        !! The body; each section but the last ends in the paragraph that
        !! holds its section properties, as Word keeps them.
        class(document_t), intent(in) :: d
        type(writer_t), intent(inout) :: w
        type(builder_t), intent(inout) :: b
        integer :: k, s
        s = 1
        do k = 1, size(d%body)
            associate (blk => d%blocks(d%body(k)))
                if (s < n_sections(d) .and. k == d%sections(s)%last_block) then
                    if (blk%kind == BLOCK_PARA) then
                        call paragraph(d, w, blk%index, b, section(d, w, s))
                    else
                        ! Word keeps a section's end in a paragraph: one with
                        ! a hidden mark one point high, which readers drop
                        call table(d, w, blk%index, b)
                        call b%add('<w:p><w:pPr><w:spacing w:before="0" w:after="0" w:line="20" ' // &
                            'w:lineRule="exact"/><w:rPr><w:vanish/><w:sz w:val="2"/><w:szCs w:val="2"/></w:rPr>' // &
                            section(d, w, s) // '</w:pPr></w:p>')
                    end if
                    s = s + 1
                else if (blk%kind == BLOCK_TABLE) then
                    call table(d, w, blk%index, b)
                else
                    call paragraph(d, w, blk%index, b)
                end if
            end associate
        end do
    end subroutine body_blocks

    integer function n_sections(d) result(n)
        class(document_t), intent(in) :: d
        n = 0
        if (allocated(d%sections)) n = size(d%sections)
    end function n_sections

    recursive subroutine blocks(d, w, list, b)
        class(document_t), intent(in) :: d
        type(writer_t), intent(inout) :: w
        integer, intent(in) :: list(:)
        type(builder_t), intent(inout) :: b
        integer :: k
        do k = 1, size(list)
            if (d%blocks(list(k))%kind == BLOCK_TABLE) then
                call table(d, w, d%blocks(list(k))%index, b)
            else
                call paragraph(d, w, d%blocks(list(k))%index, b)
            end if
        end do
    end subroutine blocks

    recursive subroutine paragraph(d, w, p, b, sect)
        !! Paragraph p, with the section properties `sect` of the section it ends.
        class(document_t), intent(in) :: d
        type(writer_t), intent(inout) :: w
        integer, intent(in) :: p
        type(builder_t), intent(inout) :: b
        character(*), intent(in), optional :: sect
        integer :: j
        call b%add('<w:p><w:pPr>' // para_props(d%paras(p)%pp, numbering_of(d, w, p)))
        if (d%paras(p)%level >= 0 .and. d%paras(p)%level < 9) &
            call b%add('<w:outlineLvl w:val="' // itoa(d%paras(p)%level) // '"/>')
        call b%add('<w:rPr>' // mark_tracked(d, w, p) // run_props(d%paras(p)%mark, d%default_rp) // '</w:rPr>')
        if (present(sect)) call b%add(sect)
        call b%add('</w:pPr>')
        ! OpenDocument's column break before a paragraph: Word's at its start
        if (on(d%paras(p)%pp%column_break_before) .and. .not. on(d%paras(p)%pp%page_break_before)) &
            call b%add('<w:r><w:br w:type="column"/></w:r>')
        do j = d%paras(p)%first_run, d%paras(p)%first_run + d%paras(p)%n_runs - 1
            if (w%part == 0) call comment_starts(d, w, p, j, b)
            call run(d, w, j, b)
            if (w%part == 0) call comment_ends(d, w, j, b)
        end do
        if (w%part == 0) call comment_tail(d, w, p, b)
        call b%add('</w:p>')
    end subroutine paragraph

    recursive subroutine comment_tail(d, w, p, b)
        !! The comments on no text at the end of paragraph p.
        class(document_t), intent(in) :: d
        type(writer_t), intent(inout) :: w
        integer, intent(in) :: p
        type(builder_t), intent(inout) :: b
        integer :: c, lo, hi
        lo = d%paras(p)%first_run
        hi = lo + d%paras(p)%n_runs - 1
        do c = 1, d%n_comments
            if (d%comments(c)%para /= p .or. w%c_last(c) >= w%c_first(c)) cycle
            if (w%c_first(c) >= lo .and. w%c_first(c) <= hi) cycle
            call b%add('<w:commentRangeStart w:id="' // itoa(c) // '"/>')
            call comment_end(d, w, c, b)
        end do
    end subroutine comment_tail

    recursive subroutine comment_starts(d, w, p, r, b)
        !! The ranges that start before run r, and the comments on no text
        !! that stand there.
        class(document_t), intent(in) :: d
        type(writer_t), intent(inout) :: w
        integer, intent(in) :: p, r
        type(builder_t), intent(inout) :: b
        integer :: c
        do c = 1, d%n_comments
            if (w%c_first(c) /= r) cycle
            if (w%c_last(c) < r .and. d%comments(c)%para > 0 .and. d%comments(c)%para /= p) cycle
            call b%add('<w:commentRangeStart w:id="' // itoa(c) // '"/>')
            if (w%c_last(c) < r) call comment_end(d, w, c, b)
        end do
    end subroutine comment_starts

    recursive subroutine comment_ends(d, w, r, b)
        !! The ranges that end after run r.
        class(document_t), intent(in) :: d
        type(writer_t), intent(inout) :: w
        integer, intent(in) :: r
        type(builder_t), intent(inout) :: b
        integer :: c
        do c = 1, d%n_comments
            if (w%c_last(c) == r .and. w%c_first(c) <= r) call comment_end(d, w, c, b)
        end do
    end subroutine comment_ends

    recursive subroutine comment_end(d, w, c, b)
        !! The end of comment c's range, its reference, and its text in the
        !! comments' part.
        class(document_t), intent(in) :: d
        type(writer_t), intent(inout) :: w
        integer, intent(in) :: c
        type(builder_t), intent(inout) :: b
        type(builder_t) :: inner
        integer :: saved
        call b%add('<w:commentRangeEnd w:id="' // itoa(c) // '"/><w:r><w:commentReference w:id="' // &
            itoa(c) // '"/></w:r>')
        saved = w%part
        w%part = 4
        if (allocated(d%comments(c)%blocks)) call blocks(d, w, d%comments(c)%blocks, inner)
        w%part = saved
        if (inner%n == 0) call inner%add('<w:p/>')
        call w%comments%add('<w:comment w:id="' // itoa(c) // '" w:author="' // &
            xml_escape(trim(d%comments(c)%author), attribute=.true.) // '">' // inner%str() // '</w:comment>')
    end subroutine comment_end

    recursive subroutine run(d, w, r, b)
        class(document_t), intent(in) :: d
        type(writer_t), intent(inout) :: w
        integer, intent(in) :: r
        type(builder_t), intent(inout) :: b
        character(len=:), allocatable :: inner, rpr
        type(builder_t) :: nb
        associate (x => d%runs(r))
            rpr = '<w:rPr>' // run_props(x%rp, d%default_rp) // '</w:rPr>'
            select case (x%kind)
            case (RUN_TEXT)
                if (x%note > 0 .and. x%note <= d%n_notes) then
                    if (allocated(x%text)) then
                        call note(d, w, x%note, rpr, x%text, nb)
                    else
                        call note(d, w, x%note, rpr, "", nb)
                    end if
                    call b%add(tracked(d, w, r, nb%str()))
                    return
                end if
                inner = ""
                if (allocated(x%text)) inner = '<w:t xml:space="preserve">' // xml_escape(x%text) // '</w:t>'
                if (x%field == "page" .or. x%field == "numpages") then
                    call b%add('<w:fldSimple w:instr=" ' // trim(merge("PAGE    ", "NUMPAGES", x%field == "page")) // &
                        ' ">' // tracked(d, w, r, '<w:r>' // rpr // inner // '</w:r>') // '</w:fldSimple>')
                    return
                end if
            case (RUN_TAB)
                inner = '<w:tab/>'
            case (RUN_BREAK)
                inner = '<w:br/>'
            case (RUN_PAGE_BREAK)
                inner = '<w:br w:type="page"/>'
            case (RUN_COLUMN_BREAK)
                inner = '<w:br w:type="column"/>'
            case (RUN_IMAGE, RUN_BOX)
                inner = drawing(d, w, r)
            case (RUN_MATH)
                ! Office Math stands in the paragraph, not in a run
                inner = noad_to_omml(d%math, x%math, rpr)
                ! an empty equation keeps its formatting in an empty run
                if (len(inner) == 0) inner = '<m:r>' // rpr // '<m:t></m:t></m:r>'
                ! a tracked equation: its content in the insertion or deletion
                if (x%change /= CHANGE_NONE) then
                    w%n_changes = w%n_changes + 1
                    inner = '<w:' // trim(merge("ins", "del", x%change == CHANGE_INSERT)) // ' w:id="' // &
                        itoa(CHANGE_IDS + w%n_changes) // '" w:author="' // &
                        xml_escape(trim(x%author), attribute=.true.) // '">' // inner // '</w:' // &
                        trim(merge("ins", "del", x%change == CHANGE_INSERT)) // '>'
                end if
                inner = '<m:oMath>' // inner // '</m:oMath>'
                if (x%display) inner = '<m:oMathPara>' // inner // '</m:oMathPara>'
                call b%add(linked(w, x%link, inner))
                return
            case default
                inner = ""
            end select
            if (len(inner) == 0) return
            call b%add(linked(w, x%link, tracked(d, w, r, '<w:r>' // rpr // inner // '</w:r>')))
        end associate
    end subroutine run

    function tracked(d, w, r, runs) result(s)
        !! Runs of run r as its tracked insertion or deletion.
        class(document_t), intent(in) :: d
        type(writer_t), intent(inout) :: w
        integer, intent(in) :: r
        character(*), intent(in) :: runs
        character(len=:), allocatable :: s
        s = runs
        if (d%runs(r)%change == CHANGE_NONE) return
        w%n_changes = w%n_changes + 1
        if (d%runs(r)%change == CHANGE_INSERT) then
            s = '<w:ins w:id="' // itoa(CHANGE_IDS + w%n_changes) // '" w:author="' // &
                xml_escape(trim(d%runs(r)%author), attribute=.true.) // '">' // s // '</w:ins>'
        else
            s = replace_all(replace_all(s, '<w:t ', '<w:delText '), '</w:t>', '</w:delText>')
            s = '<w:del w:id="' // itoa(CHANGE_IDS + w%n_changes) // '" w:author="' // &
                xml_escape(trim(d%runs(r)%author), attribute=.true.) // '">' // s // '</w:del>'
        end if
    end function tracked

    function mark_tracked(d, w, p) result(s)
        !! Paragraph p's mark as a tracked insertion or deletion, by the
        !! author of its last changed run.
        class(document_t), intent(in) :: d
        type(writer_t), intent(inout) :: w
        integer, intent(in) :: p
        character(len=:), allocatable :: s, author
        integer :: j
        s = ""
        if (d%paras(p)%mark_change == CHANGE_NONE) return
        author = ""
        do j = d%paras(p)%first_run, d%paras(p)%first_run + d%paras(p)%n_runs - 1
            if (d%runs(j)%change /= CHANGE_NONE) author = trim(d%runs(j)%author)
        end do
        w%n_changes = w%n_changes + 1
        s = '<w:' // trim(merge("ins", "del", d%paras(p)%mark_change == CHANGE_INSERT)) // ' w:id="' // &
            itoa(CHANGE_IDS + w%n_changes) // '" w:author="' // xml_escape(author, attribute=.true.) // '"/>'
    end function mark_tracked

    function linked(w, link, runs) result(s)
        !! Runs inside a hyperlink to `link`: a bookmark ("#name") or an
        !! address outside the document.
        type(writer_t), intent(inout) :: w
        character(len=:), allocatable, intent(in) :: link
        character(*), intent(in) :: runs
        character(len=:), allocatable :: s
        s = runs
        if (.not. allocated(link)) return
        if (len(link) == 0) return
        if (link(1:1) == "#") then
            s = '<w:hyperlink w:anchor="' // xml_escape(link(2:), attribute=.true.) // '">' // runs // '</w:hyperlink>'
        else
            s = '<w:hyperlink r:id="' // rel(w, "hyperlink", link, .true.) // '">' // runs // '</w:hyperlink>'
        end if
    end function linked

    recursive subroutine note(d, w, n, rpr, text, b)
        !! A footnote or endnote reference cited as `text`, its text in the
        !! notes part.
        class(document_t), intent(in) :: d
        type(writer_t), intent(inout) :: w
        integer, intent(in) :: n
        character(*), intent(in) :: rpr, text
        type(builder_t), intent(inout) :: b
        type(builder_t) :: inner
        character(len=:), allocatable :: kind
        integer :: saved
        kind = trim(merge("endnote ", "footnote", d%notes(n)%endnote))
        saved = w%part
        w%part = merge(2, 1, d%notes(n)%endnote)
        if (allocated(d%notes(n)%blocks)) call blocks(d, w, d%notes(n)%blocks, inner)
        w%part = saved
        if (inner%n == 0) call inner%add('<w:p/>')
        if (d%notes(n)%endnote) then
            w%any_endnotes = .true.
            call w%endnotes%add('<w:endnote w:id="' // itoa(n) // '">' // inner%str() // '</w:endnote>')
        else
            w%any_notes = .true.
            call w%notes%add('<w:footnote w:id="' // itoa(n) // '">' // inner%str() // '</w:footnote>')
        end if
        ! a citation other than the note's number in its format: Word's own
        ! mark, the text that follows the reference
        if (text /= number_in(d%notes(n)%number, trim(merge(d%endnote_format, d%footnote_format, &
            d%notes(n)%endnote))) .or. len(text) == 0) then
            call b%add('<w:r>' // rpr // '<w:' // kind // 'Reference w:customMarkFollows="1" w:id="' // itoa(n) // &
                '"/><w:t xml:space="preserve">' // xml_escape(text) // '</w:t></w:r>')
        else
            call b%add('<w:r>' // rpr // '<w:' // kind // 'Reference w:id="' // itoa(n) // '"/></w:r>')
        end if
    end subroutine note

    function number_in(v, fmt) result(s)
        !! A note number in a Word number format.
        integer, intent(in) :: v
        character(*), intent(in) :: fmt
        character(len=:), allocatable :: s
        character(len=:), allocatable :: l
        select case (fmt)
        case ("lowerRoman", "upperRoman")
            s = roman(v)
            if (fmt == "upperRoman") s = upper(s)
        case ("lowerLetter", "upperLetter")
            l = achar(iachar("a") + mod(v - 1, 26))
            s = repeat(l, (v - 1) / 26 + 1)
            if (fmt == "upperLetter") s = upper(s)
        case default
            s = itoa(v)
        end select
    end function number_in

    function roman(n) result(r)
        integer, intent(in) :: n
        character(len=:), allocatable :: r
        integer, parameter :: VALS(13) = [1000, 900, 500, 400, 100, 90, 50, 40, 10, 9, 5, 4, 1]
        character(len=2), parameter :: SYMS(13) = ["m ", "cm", "d ", "cd", "c ", "xc", "l ", "xl", &
            "x ", "ix", "v ", "iv", "i "]
        integer :: k, rest
        r = ""
        rest = max(1, n)
        do k = 1, 13
            do while (rest >= VALS(k))
                r = r // trim(SYMS(k))
                rest = rest - VALS(k)
            end do
        end do
    end function roman

    function upper(s) result(t)
        character(*), intent(in) :: s
        character(len=:), allocatable :: t
        integer :: k
        t = s
        do k = 1, len(t)
            if (t(k:k) >= "a" .and. t(k:k) <= "z") t(k:k) = achar(iachar(t(k:k)) - 32)
        end do
    end function upper

    recursive function drawing(d, w, r) result(s)
        !! A picture or a text box: inline, or floating at its offsets with
        !! its wrapping.
        class(document_t), intent(in) :: d
        type(writer_t), intent(inout) :: w
        integer, intent(in) :: r
        character(len=:), allocatable :: s, data, ext, id, graphic, src
        type(builder_t) :: inner
        type(status_t) :: st
        integer :: dot, me
        s = ""
        associate (x => d%runs(r))
            ! its number before those of the drawings in a text box
            w%n_shapes = w%n_shapes + 1
            me = w%n_shapes
            if (x%kind == RUN_IMAGE) then
                if (.not. allocated(x%image)) return
                src = x%image
                if (len(src) > 2) then
                    if (src(1:2) == "./") src = src(3:)
                end if
                call d%image(src, data, st)
                dot = index(src, ".", back=.true.)
                ext = "png"
                if (dot > index(src, "/", back=.true.)) ext = to_ext(src(dot + 1:))
                w%n_pictures = w%n_pictures + 1
                if (st%ok()) then
                    call add_part(w, "word/media/image" // itoa(w%n_pictures) // "." // ext, data, "")
                else
                    ! a picture the source lacks: its frame, empty
                    ext = "png"
                    call zip_add(w%zip, "word/media/image" // itoa(w%n_pictures) // ".png", EMPTY_PNG)
                end if
                call default_type(w, ext)
                id = rel(w, "image", "media/image" // itoa(w%n_pictures) // "." // ext)
                graphic = '<a:graphic><a:graphicData uri="http://schemas.openxmlformats.org/drawingml/2006/' // &
                    'picture"><pic:pic><pic:nvPicPr><pic:cNvPr id="' // itoa(me) // '" name="Picture ' // &
                    itoa(me) // '"/><pic:cNvPicPr/></pic:nvPicPr><pic:blipFill><a:blip r:embed="' // id // &
                    '"/><a:stretch><a:fillRect/></a:stretch></pic:blipFill><pic:spPr><a:xfrm><a:off x="0" y="0"/>' // &
                    '<a:ext cx="' // i64(x%cx) // '" cy="' // i64(x%cy) // '"/></a:xfrm><a:prstGeom prst="rect">' // &
                    '<a:avLst/></a:prstGeom></pic:spPr></pic:pic></a:graphicData></a:graphic>'
            else
                if (allocated(x%blocks)) call blocks(d, w, x%blocks, inner)
                if (inner%n == 0) call inner%add('<w:p/>')
                graphic = '<a:graphic><a:graphicData uri="http://schemas.microsoft.com/office/word/2010/' // &
                    'wordprocessingShape"><wps:wsp><wps:cNvSpPr txBox="1"/><wps:spPr><a:xfrm><a:off x="0" y="0"/>' // &
                    '<a:ext cx="' // i64(x%cx) // '" cy="' // i64(x%cy) // '"/></a:xfrm><a:prstGeom prst="rect">' // &
                    '<a:avLst/></a:prstGeom><a:noFill/></wps:spPr><wps:txbx><w:txbxContent>' // inner%str() // &
                    '</w:txbxContent></wps:txbx><wps:bodyPr/></wps:wsp></a:graphicData></a:graphic>'
            end if
            if (x%floating) then
                s = '<w:drawing><wp:anchor distT="0" distB="0" distL="0" distR="0" simplePos="0" relativeHeight="' // &
                    itoa(me) // '" behindDoc="' // trim(merge("1", "0", x%behind)) // '" locked="0" ' // &
                    'layoutInCell="1" allowOverlap="1"><wp:simplePos x="0" y="0"/><wp:positionH relativeFrom="' // &
                    trim(x%h_rel) // '"><wp:posOffset>' // i64(x%h_off) // '</wp:posOffset></wp:positionH>' // &
                    '<wp:positionV relativeFrom="' // trim(x%v_rel) // '"><wp:posOffset>' // i64(x%v_off) // &
                    '</wp:posOffset></wp:positionV><wp:extent cx="' // i64(x%cx) // '" cy="' // i64(x%cy) // '"/>' // &
                    wrap_xml(x%wrap, x%wrap_side) // '<wp:docPr id="' // itoa(me) // '" name="Shape ' // &
                    itoa(me) // '"/>' // graphic // '</wp:anchor></w:drawing>'
            else
                s = '<w:drawing><wp:inline distT="0" distB="0" distL="0" distR="0"><wp:extent cx="' // i64(x%cx) // &
                    '" cy="' // i64(x%cy) // '"/><wp:docPr id="' // itoa(me) // '" name="Shape ' // &
                    itoa(me) // '"/>' // graphic // '</wp:inline></w:drawing>'
            end if
        end associate
    end function drawing

    function wrap_xml(wrap, side) result(s)
        character(*), intent(in) :: wrap, side
        character(len=:), allocatable :: s
        select case (trim(wrap))
        case ("none"); s = '<wp:wrapNone/>'
        case ("topAndBottom"); s = '<wp:wrapTopAndBottom/>'
        case ("tight"); s = '<wp:wrapTight wrapText="' // trim(side) // '"><wp:wrapPolygon edited="0">' // &
            '<wp:start x="0" y="0"/><wp:lineTo x="0" y="21600"/><wp:lineTo x="21600" y="21600"/>' // &
            '<wp:lineTo x="21600" y="0"/><wp:lineTo x="0" y="0"/></wp:wrapPolygon></wp:wrapTight>'
        case default; s = '<wp:wrapSquare wrapText="' // trim(side) // '"/>'
        end select
    end function wrap_xml

    recursive subroutine table(d, w, t, b)
        class(document_t), intent(in) :: d
        type(writer_t), intent(inout) :: w
        integer, intent(in) :: t
        type(builder_t), intent(inout) :: b
        integer :: r, c, j
        type(builder_t) :: inner
        associate (x => d%tables(t))
            call b%add('<w:tbl><w:tblPr><w:tblW w:w="' // itoa(x%width) // '" w:type="' // &
                trim(merge("pct ", "dxa ", x%width_type == WIDTH_PCT)) // '"/>')
            if (x%indent /= 0) call b%add('<w:tblInd w:w="' // itoa(x%indent) // '" w:type="dxa"/>')
            call b%add('<w:tblLayout w:type="' // trim(merge("fixed  ", "autofit", x%fixed)) // '"/></w:tblPr>' // &
                '<w:tblGrid>')
            if (allocated(x%grid)) then
                do j = 1, size(x%grid)
                    call b%add('<w:gridCol w:w="' // itoa(x%grid(j)) // '"/>')
                end do
            end if
            call b%add('</w:tblGrid>')
            do r = 1, size(x%rows)
                call b%add('<w:tr>')
                if (x%rows(r)%height > 0) call b%add('<w:trPr><w:trHeight w:val="' // itoa(x%rows(r)%height) // &
                    '" w:hRule="' // trim(merge("exact  ", "atLeast", x%rows(r)%exact)) // '"/></w:trPr>')
                do c = 1, size(x%rows(r)%cells)
                    associate (cell => x%rows(r)%cells(c))
                        call b%add('<w:tc><w:tcPr><w:tcW w:w="' // itoa(cell%width) // '" w:type="dxa"/>')
                        if (cell%span > 1) call b%add('<w:gridSpan w:val="' // itoa(cell%span) // '"/>')
                        if (cell%vmerge == VMERGE_RESTART) call b%add('<w:vMerge w:val="restart"/>')
                        if (cell%vmerge == VMERGE_CONTINUE) call b%add('<w:vMerge/>')
                        call b%add(cell_props(cell%tc) // '</w:tcPr>')
                        call inner%clear()
                        if (allocated(cell%blocks)) call blocks(d, w, cell%blocks, inner)
                        ! a cell ends with a paragraph
                        if (.not. ends_in_para(d, cell%blocks)) call inner%add('<w:p/>')
                        call b%add(inner%str() // '</w:tc>')
                    end associate
                end do
                call b%add('</w:tr>')
            end do
            call b%add('</w:tbl>')
        end associate
    end subroutine table

    logical function ends_in_para(d, list)
        class(document_t), intent(in) :: d
        integer, allocatable, intent(in) :: list(:)
        ends_in_para = .false.
        if (.not. allocated(list)) return
        if (size(list) == 0) return
        ends_in_para = d%blocks(list(size(list)))%kind == BLOCK_PARA
    end function ends_in_para

    ! --- properties ----------------------------------------------------------

    function run_props(r, base) result(s)
        !! A run's formatting in schema order; on/off properties also where
        !! they switch off what the document's defaults switch on.
        type(rprops_t), intent(in) :: r, base
        character(len=:), allocatable :: s, fonts, shd
        s = ""
        fonts = ""
        if (len_trim(r%font) > 0) fonts = ' w:ascii="' // xml_escape(trim(r%font), attribute=.true.) // &
            '" w:hAnsi="' // xml_escape(trim(r%font), attribute=.true.) // '"'
        if (len_trim(r%font_ea) > 0) fonts = fonts // ' w:eastAsia="' // xml_escape(trim(r%font_ea), attribute=.true.) // '"'
        if (len_trim(r%font_cs) > 0) fonts = fonts // ' w:cs="' // xml_escape(trim(r%font_cs), attribute=.true.) // '"'
        if (len(fonts) > 0) s = '<w:rFonts' // fonts // '/>'
        s = s // onoff("b", r%bold, base%bold) // onoff("i", r%italic, base%italic) // &
            onoff("caps", r%caps, base%caps) // onoff("smallCaps", r%small_caps, base%small_caps) // &
            onoff("strike", r%strike, base%strike) // onoff("vanish", r%vanish, base%vanish)
        if (r%color /= UNSET .and. r%color >= 0) s = s // '<w:color w:val="' // hex(r%color) // '"/>'
        if (r%spacing /= UNSET) s = s // '<w:spacing w:val="' // itoa(r%spacing) // '"/>'
        if (r%scale /= UNSET .and. r%scale > 0) s = s // '<w:w w:val="' // itoa(r%scale) // '"/>'
        if (r%kern /= UNSET) s = s // '<w:kern w:val="' // itoa(max(0, r%kern)) // '"/>'
        if (r%size /= UNSET .and. r%size > 0) s = s // '<w:sz w:val="' // itoa(r%size) // '"/><w:szCs w:val="' // &
            itoa(r%size) // '"/>'
        shd = ""
        if (r%highlight /= UNSET .and. r%highlight >= 0) then
            if (any(HL_RGB == r%highlight)) then
                s = s // '<w:highlight w:val="' // trim(HL_NAMES(findloc(HL_RGB, r%highlight, 1))) // '"/>'
            else
                shd = hex(r%highlight)
            end if
        else if (r%shade /= UNSET .and. r%shade >= 0) then
            shd = hex(r%shade)
        end if
        if (r%underline /= UNSET .and. r%underline > 0) s = s // '<w:u w:val="single"/>'
        if (len(shd) > 0) s = s // '<w:shd w:val="clear" w:color="auto" w:fill="' // shd // '"/>'
        select case (r%valign)
        case (VALIGN_SUPER); s = s // '<w:vertAlign w:val="superscript"/>'
        case (VALIGN_SUB); s = s // '<w:vertAlign w:val="subscript"/>'
        end select
        if (len_trim(r%lang) > 0) s = s // '<w:lang w:val="' // trim(r%lang) // '"/>'
    end function run_props

    function onoff(name, v, base) result(s)
        character(*), intent(in) :: name
        integer, intent(in) :: v, base
        character(len=:), allocatable :: s
        s = ""
        if (v /= UNSET .and. v > 0) then
            s = '<w:' // name // '/>'
        else if (base /= UNSET .and. base > 0) then
            s = '<w:' // name // ' w:val="0"/>'
        end if
    end function onoff

    function para_props(p, numpr) result(s)
        !! Paragraph properties in schema order, with the numbering `numpr`.
        type(pprops_t), intent(in) :: p
        character(*), intent(in) :: numpr
        character(len=:), allocatable :: s
        character(len=6), parameter :: SIDES(4) = [character(len=6) :: "top", "left", "bottom", "right"]
        integer :: e, t
        s = ""
        if (on(p%keep_next)) s = s // '<w:keepNext/>'
        if (on(p%keep_lines)) s = s // '<w:keepLines/>'
        if (on(p%page_break_before)) s = s // '<w:pageBreakBefore/>'
        s = s // numpr
        if (any(p%border(1:4)%style /= UNSET .and. p%border(1:4)%style /= BORDER_NONE)) then
            s = s // '<w:pBdr>'
            do e = 1, 4
                if (p%border(e)%style /= UNSET .and. p%border(e)%style /= BORDER_NONE) &
                    s = s // edge(SIDES(e), p%border(e))
            end do
            s = s // '</w:pBdr>'
        end if
        if (p%n_tabs > 0) then
            s = s // '<w:tabs>'
            do t = 1, p%n_tabs
                s = s // '<w:tab w:val="' // trim(TAB_NAMES(min(6, max(1, p%tab_kind(t))))) // '"'
                select case (p%tab_leader(t))
                case (46); s = s // ' w:leader="dot"'
                case (45); s = s // ' w:leader="hyphen"'
                case (95); s = s // ' w:leader="underscore"'
                case (183); s = s // ' w:leader="middleDot"'
                end select
                s = s // ' w:pos="' // itoa(p%tab_pos(t)) // '"/>'
            end do
            s = s // '</w:tabs>'
        end if
        s = s // '<w:spacing w:before="' // itoa(set(p%space_before)) // '" w:after="' // itoa(set(p%space_after)) // '"'
        if (p%line /= UNSET) then
            select case (p%line_rule)
            case (LINE_EXACT); s = s // ' w:line="' // itoa(p%line) // '" w:lineRule="exact"'
            case (LINE_AT_LEAST); s = s // ' w:line="' // itoa(p%line) // '" w:lineRule="atLeast"'
            case default; s = s // ' w:line="' // itoa(p%line) // '" w:lineRule="auto"'
            end select
        end if
        s = s // '/><w:ind w:left="' // itoa(set(p%ind_left)) // '" w:right="' // itoa(set(p%ind_right)) // '"'
        if (set(p%ind_first) < 0) then
            s = s // ' w:hanging="' // itoa(-p%ind_first) // '"/>'
        else
            s = s // ' w:firstLine="' // itoa(set(p%ind_first)) // '"/>'
        end if
        select case (p%align)
        case (ALIGN_CENTER); s = s // '<w:jc w:val="center"/>'
        case (ALIGN_RIGHT); s = s // '<w:jc w:val="right"/>'
        case (ALIGN_BOTH); s = s // '<w:jc w:val="both"/>'
        case default; s = s // '<w:jc w:val="left"/>'
        end select
    end function para_props

    function cell_props(tc) result(s)
        !! w:tcPr after w:vMerge, in schema order.
        type(tcprops_t), intent(in) :: tc
        character(len=:), allocatable :: s
        character(len=6), parameter :: SIDES(4) = [character(len=6) :: "top", "left", "bottom", "right"]
        integer :: e
        s = '<w:tcBorders>'
        do e = 1, 4
            s = s // edge(SIDES(e), tc%edge(e))
        end do
        s = s // '</w:tcBorders>'
        if (tc%fill /= UNSET .and. tc%fill >= 0) s = s // '<w:shd w:val="clear" w:color="auto" w:fill="' // &
            hex(tc%fill) // '"/>'
        ! all four: Word's are 108 twips at the sides where unset, others' none
        s = s // '<w:tcMar>'
        do e = 1, 4
            s = s // '<w:' // trim(SIDES(e)) // ' w:w="' // itoa(set(tc%margin(e))) // '" w:type="dxa"/>'
        end do
        s = s // '</w:tcMar>'
        select case (tc%valign)
        case (CELL_TOP); s = s // '<w:vAlign w:val="top"/>'
        case (CELL_CENTER); s = s // '<w:vAlign w:val="center"/>'
        case (CELL_BOTTOM); s = s // '<w:vAlign w:val="bottom"/>'
        end select
    end function cell_props

    function edge(name, e) result(s)
        !! A border line of a cell or paragraph.
        character(*), intent(in) :: name
        type(border_t), intent(in) :: e
        character(len=:), allocatable :: s, kind
        if (e%style == UNSET .or. e%style == BORDER_NONE) then
            s = '<w:' // trim(name) // ' w:val="nil"/>'
            return
        end if
        select case (e%style)
        case (BORDER_DOUBLE); kind = "double"
        case (BORDER_DOTTED); kind = "dotted"
        case (BORDER_DASHED); kind = "dashed"
        case default; kind = "single"
        end select
        s = '<w:' // trim(name) // ' w:val="' // kind // '" w:sz="' // itoa(e%size) // '" w:space="' // &
            itoa(e%space) // '" w:color="' // trim(merge("auto  ", hex(max(0, e%color)), e%color < 0)) // '"/>'
    end function edge

    ! --- numbering -----------------------------------------------------------

    function numbering_of(d, w, p) result(s)
        !! w:numPr of a labelled paragraph at its level. Each list of the
        !! model is one abstract list with a level for each level it uses,
        !! labelled as its first paragraph there is. Numbers go on as Word
        !! counts them: a level counts on from its last number and starts
        !! again after a paragraph above it; where the model's number is
        !! another, a new instance starts that level at it.
        class(document_t), intent(in) :: d
        type(writer_t), intent(inout) :: w
        integer, intent(in) :: p
        character(len=:), allocatable :: s, label, fmt, text, pattern
        integer :: lo, hi, v, l, expected
        type(abstract_t), allocatable :: grown(:)
        s = ""
        if (.not. allocated(d%paras(p)%label)) return
        label = d%paras(p)%label
        if (len(label) == 0) return
        l = 0
        if (d%paras(p)%pp%ilvl /= UNSET) l = max(0, min(8, d%paras(p)%pp%ilvl))
        call parse_label(label, fmt, lo, hi, v)
        if (len(fmt) == 0) then
            fmt = "bullet"
            text = label
            v = 1
        else
            text = escape_percent(label(:lo - 1)) // "%" // itoa(l + 1) // escape_percent(label(hi + 1:))
        end if
        pattern = fmt // "|" // text // "|" // trim(d%paras(p)%label_suffix)
        ! another list, or a level labelled otherwise: a new abstract list
        if (d%paras(p)%list /= w%cur_list .or. w%n_abstracts == 0) then
            call new_abstract()
        else if (len_trim(w%abstracts(w%n_abstracts)%pattern(l)) > 0 .and. &
            trim(w%abstracts(w%n_abstracts)%pattern(l)) /= pattern) then
            call new_abstract()
        end if
        associate (a => w%abstracts(w%n_abstracts))
            if (len_trim(a%pattern(l)) == 0) then
                a%pattern(l) = pattern
                a%start(l) = v
                a%lvl(l) = '<w:lvl w:ilvl="' // itoa(l) // '"><w:start w:val="' // itoa(v) // '"/><w:numFmt w:val="' // &
                    word_format(fmt) // '"/><w:suff w:val="' // suffix(d%paras(p)%label_suffix) // &
                    '"/><w:lvlText w:val="' // xml_escape(text, attribute=.true.) // '"/><w:lvlJc w:val="left"/></w:lvl>'
                w%counters(l) = 0
            end if
            if (w%counters(l) > 0) then
                expected = w%counters(l) + 1
            else
                expected = a%start(l)
            end if
            if (fmt /= "bullet" .and. v /= expected) then
                ! a new instance of the list that starts this level here
                w%n_nums = w%n_nums + 1
                w%cur_num = w%n_nums
                call w%nums%add('<w:num w:numId="' // itoa(w%n_nums) // '"><w:abstractNumId w:val="' // &
                    itoa(w%n_abstracts) // '"/><w:lvlOverride w:ilvl="' // itoa(l) // '"><w:startOverride w:val="' // &
                    itoa(v) // '"/></w:lvlOverride></w:num>')
            end if
        end associate
        w%counters(l) = v
        ! a level starts again after a paragraph above it
        if (l < 8) w%counters(l + 1:) = 0
        s = '<w:numPr><w:ilvl w:val="' // itoa(l) // '"/><w:numId w:val="' // itoa(w%cur_num) // '"/></w:numPr>'
    contains
        subroutine new_abstract()
            if (w%n_abstracts == size(w%abstracts)) then
                allocate (grown(2 * w%n_abstracts))
                grown(1:w%n_abstracts) = w%abstracts(1:w%n_abstracts)
                call move_alloc(grown, w%abstracts)
            end if
            w%n_abstracts = w%n_abstracts + 1
            w%abstracts(w%n_abstracts) = abstract_t()
            w%n_nums = w%n_nums + 1
            w%cur_num = w%n_nums
            call w%nums%add('<w:num w:numId="' // itoa(w%n_nums) // '"><w:abstractNumId w:val="' // &
                itoa(w%n_abstracts) // '"/></w:num>')
            w%cur_list = d%paras(p)%list
            w%counters = 0
        end subroutine new_abstract
    end function numbering_of

    function word_format(fmt) result(s)
        character(*), intent(in) :: fmt
        character(len=:), allocatable :: s
        select case (fmt)
        case ("1"); s = "decimal"
        case ("a"); s = "lowerLetter"
        case ("A"); s = "upperLetter"
        case ("i"); s = "lowerRoman"
        case ("I"); s = "upperRoman"
        case default; s = "bullet"
        end select
    end function word_format

    function suffix(s) result(t)
        character(*), intent(in) :: s
        character(len=:), allocatable :: t
        select case (trim(s))
        case ("space"); t = "space"
        case ("nothing"); t = "nothing"
        case default; t = "tab"
        end select
    end function suffix

    function escape_percent(s) result(t)
        !! Literal text of w:lvlText, where % starts a level's number.
        character(*), intent(in) :: s
        character(len=:), allocatable :: t
        integer :: k
        t = ""
        do k = 1, len(s)
            if (s(k:k) == "%") then
                t = t // "%%"
            else
                t = t // s(k:k)
            end if
        end do
    end function escape_percent

    subroutine parse_label(label, fmt, lo, hi, v)
        !! A numbered label's number: its format ("1", "a", "A", "i", "I",
        !! "" for a bullet), its bytes lo..hi and its value: the last run of
        !! digits, else one letter or a Roman numeral between marks.
        character(*), intent(in) :: label
        character(len=:), allocatable, intent(out) :: fmt
        integer, intent(out) :: lo, hi, v
        character(*), parameter :: LETTERS = "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ"
        integer :: ios
        fmt = ""
        lo = 0
        v = 0
        hi = scan(label, "0123456789", back=.true.)
        if (hi > 0) then
            lo = hi
            do while (lo > 1)
                if (scan(label(lo - 1:lo - 1), "0123456789") == 0) exit
                lo = lo - 1
            end do
            read (label(lo:hi), *, iostat=ios) v
            if (ios == 0) fmt = "1"
            return
        end if
        lo = scan(label, LETTERS)
        if (lo == 0 .or. len(label) < 2) return
        hi = lo + verify(label(lo:), LETTERS) - 2
        if (hi < lo) hi = len(label)
        if (scan(label(hi + 1:), LETTERS // "0123456789") > 0) return
        if (verify(label(lo:hi), "ivxlcdm") == 0 .and. (hi > lo .or. scan(label(lo:lo), "ivx") > 0)) then
            fmt = "i"
            v = roman_value(label(lo:hi))
        else if (verify(label(lo:hi), "IVXLCDM") == 0 .and. (hi > lo .or. scan(label(lo:lo), "IVX") > 0)) then
            fmt = "I"
            v = roman_value(label(lo:hi))
        else if (hi == lo .and. scan(label(lo:lo), LETTERS(1:26)) > 0) then
            fmt = "a"
            v = iachar(label(lo:lo)) - iachar("a") + 1
        else if (hi == lo) then
            fmt = "A"
            v = iachar(label(lo:lo)) - iachar("A") + 1
        end if
    end subroutine parse_label

    integer function roman_value(s) result(v)
        character(*), intent(in) :: s
        integer :: k, a, b
        v = 0
        do k = 1, len(s)
            a = digit(s(k:k))
            b = 0
            if (k < len(s)) b = digit(s(k + 1:k + 1))
            v = v + merge(-a, a, a < b)
        end do
    contains
        integer function digit(c)
            character, intent(in) :: c
            select case (c)
            case ("i", "I"); digit = 1
            case ("v", "V"); digit = 5
            case ("x", "X"); digit = 10
            case ("l", "L"); digit = 50
            case ("c", "C"); digit = 100
            case ("d", "D"); digit = 500
            case ("m", "M"); digit = 1000
            case default; digit = 0
            end select
        end function digit
    end function roman_value

    ! --- document parts ------------------------------------------------------

    function doc_defaults(d) result(s)
        class(document_t), intent(in) :: d
        character(len=:), allocatable :: s
        type(rprops_t) :: none
        s = '<w:docDefaults><w:rPrDefault><w:rPr>' // run_props(d%default_rp, none) // &
            '</w:rPr></w:rPrDefault><w:pPrDefault><w:pPr>' // para_props(d%default_pp, "") // &
            '</w:pPr></w:pPrDefault></w:docDefaults>'
    end function doc_defaults

    function section(d, w, k) result(s)
        !! Section k's start, page, margins, columns, header and footer (a
        !! default section where the model has none).
        class(document_t), intent(in) :: d
        type(writer_t), intent(inout) :: w
        integer, intent(in) :: k
        character(len=:), allocatable :: s, refs
        type(section_t) :: sec
        if (k >= 1 .and. k <= n_sections(d)) sec = d%sections(k)
        refs = header_footer(d, w, sec%header_blocks, "header", "default") // &
            header_footer(d, w, sec%footer_blocks, "footer", "default")
        ! also those the settings leave unshown, which Word keeps
        refs = refs // header_footer(d, w, sec%first_header_blocks, "header", "first") // &
            header_footer(d, w, sec%first_footer_blocks, "footer", "first") // &
            header_footer(d, w, sec%even_header_blocks, "header", "even") // &
            header_footer(d, w, sec%even_footer_blocks, "footer", "even")
        s = '<w:sectPr>' // refs // '<w:footnotePr><w:numFmt w:val="' // trim(d%footnote_format) // &
            '"/></w:footnotePr><w:endnotePr><w:numFmt w:val="' // trim(d%endnote_format) // &
            '"/></w:endnotePr><w:type w:val="' // trim(sec%start) // '"/><w:pgSz w:w="' // itoa(sec%page_w) // '" w:h="' // itoa(sec%page_h) // '"/>' // &
            '<w:pgMar w:top="' // itoa(sec%top) // '" w:right="' // itoa(sec%right) // '" w:bottom="' // &
            itoa(sec%bottom) // '" w:left="' // itoa(sec%left) // '" w:header="' // itoa(sec%header) // &
            '" w:footer="' // itoa(sec%footer) // '" w:gutter="0"/>'
        if (sec%columns > 1) s = s // '<w:cols w:num="' // itoa(sec%columns) // '" w:space="' // &
            itoa(sec%column_space) // '"/>'
        if (sec%title_page) s = s // '<w:titlePg/>'
        s = s // '</w:sectPr>'
    end function section

    function header_footer(d, w, list, kind, which) result(s)
        !! A header or footer part of `which` pages (default, first, even).
        class(document_t), intent(in) :: d
        type(writer_t), intent(inout) :: w
        integer, allocatable, intent(in) :: list(:)
        character(*), intent(in) :: kind, which
        character(len=:), allocatable :: s, id
        type(builder_t) :: b
        integer :: saved
        s = ""
        if (.not. allocated(list)) return
        if (size(list) == 0) return
        saved = w%part
        w%part = 3
        call w%part_rels(3)%clear()
        call blocks(d, w, list, b)
        w%part = saved
        w%n_headers = w%n_headers + 1
        call part_rels(w, 3, "word/_rels/" // kind // itoa(w%n_headers) // ".xml.rels")
        call add_part(w, "word/" // kind // itoa(w%n_headers) // ".xml", '<w:' // &
            trim(merge("hdr", "ftr", kind == "header")) // ' ' // NSW // '>' // b%str() // '</w:' // &
            trim(merge("hdr", "ftr", kind == "header")) // '>', CT_MAIN // kind // "+xml")
        id = rel(w, kind, kind // itoa(w%n_headers) // ".xml")
        s = '<w:' // kind // 'Reference w:type="' // which // '" r:id="' // id // '"/>'
    end function header_footer

    function separators(kind) result(s)
        character(*), intent(in) :: kind
        character(len=:), allocatable :: s
        s = '<w:' // kind // ' w:type="separator" w:id="-1"><w:p><w:r><w:separator/></w:r></w:p></w:' // kind // &
            '><w:' // kind // ' w:type="continuationSeparator" w:id="0"><w:p><w:r><w:continuationSeparator/>' // &
            '</w:r></w:p></w:' // kind // '>'
    end function separators

    subroutine add_part(w, name, text, content_type)
        !! A part of the package; an XML part with its declaration and its
        !! content type.
        type(writer_t), intent(inout) :: w
        character(*), intent(in) :: name, text, content_type
        if (len(content_type) == 0) then
            call zip_add(w%zip, name, str_to_bytes(text))
            return
        end if
        call zip_add(w%zip, name, str_to_bytes(decl() // text))
        call w%types%add('<Override PartName="/' // name // '" ContentType="' // content_type // '"/>')
    end subroutine add_part

    subroutine default_type(w, ext)
        !! The content type of a picture extension, once.
        type(writer_t), intent(inout) :: w
        character(*), intent(in) :: ext
        character(len=:), allocatable :: s
        s = '<Default Extension="' // ext // '"'
        if (index(w%types%str(), s) > 0) return
        if (ext == "jpg") then
            call w%types%add(s // ' ContentType="image/jpeg"/>')
        else
            call w%types%add(s // ' ContentType="image/' // ext // '"/>')
        end if
    end subroutine default_type

    function rel(w, kind, target, external) result(id)
        !! A relationship of the part being written; `external` for a target
        !! outside the package (a hyperlink's).
        type(writer_t), intent(inout) :: w
        character(*), intent(in) :: kind, target
        logical, intent(in), optional :: external
        character(len=:), allocatable :: id, entry
        w%n_rels = w%n_rels + 1
        id = "rId" // itoa(w%n_rels)
        entry = '<Relationship Id="' // id // '" Type="' // RELS // '/' // kind // '" Target="' // &
            xml_escape(target, attribute=.true.) // '"'
        if (present(external)) then
            if (external) entry = entry // ' TargetMode="External"'
        end if
        entry = entry // '/>'
        if (w%part == 0) then
            call w%rels%add(entry)
        else
            call w%part_rels(w%part)%add(entry)
        end if
    end function rel

    subroutine part_rels(w, k, name)
        !! The relationships of part k, where it has any.
        type(writer_t), intent(inout) :: w
        integer, intent(in) :: k
        character(*), intent(in) :: name
        if (w%part_rels(k)%n == 0) return
        call zip_add(w%zip, name, str_to_bytes(decl() // '<Relationships xmlns="' // PKG_RELS // '">' // &
            w%part_rels(k)%str() // '</Relationships>'))
        call w%part_rels(k)%clear()
    end subroutine part_rels

    function to_ext(e) result(s)
        character(*), intent(in) :: e
        character(len=:), allocatable :: s
        integer :: k
        s = e
        do k = 1, len(s)
            if (s(k:k) >= "A" .and. s(k:k) <= "Z") s(k:k) = achar(iachar(s(k:k)) + 32)
        end do
    end function to_ext

    ! --- helpers -------------------------------------------------------------

    function decl() result(s)
        character(len=:), allocatable :: s
        s = '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>' // achar(13) // achar(10)
    end function decl

    logical function on(v)
        integer, intent(in) :: v
        on = v /= UNSET .and. v > 0
    end function on

    integer function set(v)
        integer, intent(in) :: v
        set = v
        if (v == UNSET) set = 0
    end function set

    function hex(c) result(s)
        integer, intent(in) :: c
        character(len=6) :: s
        write (s, '(z6.6)') c
    end function hex

    function itoa(i) result(s)
        integer, intent(in) :: i
        character(len=:), allocatable :: s
        character(len=16) :: buf
        write (buf, '(i0)') i
        s = trim(buf)
    end function itoa

    function i64(i) result(s)
        integer(int64), intent(in) :: i
        character(len=:), allocatable :: s
        character(len=24) :: buf
        write (buf, '(i0)') i
        s = trim(buf)
    end function i64

end module ooxml_write
