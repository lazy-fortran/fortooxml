program test_fortooxml
    !! XML read and written without loss and patched in place, a package
    !! saved unchanged byte for byte, and the generated sample document read
    !! into paragraphs, runs, lists, a table, an image and a section with
    !! the properties Word gives them. Where helpy is installed its
    !! `docx read --json` must give the same paragraph texts and styles, and
    !! where LibreOffice is installed it must open the saved package.
    use iso_fortran_env, only: int8
    use fortstd, only: status_t, write_file, read_file, utf8_encode
    use fortooxml
    use ooxml_sample, only: docx_sample
    implicit none
    integer :: failures, checked
    character(len=:), allocatable :: dir

    failures = 0
    checked = 0
    dir = scratch_dir()
    call check_xml()
    call check_package()
    call check_document()
    call check_helpy()
    write (*, '(a, i0, a, i0, a)') "fortooxml: ", checked, " checks, ", failures, " failures"
    if (failures > 0) error stop 1

contains

    subroutine check(ok, what)
        logical, intent(in) :: ok
        character(*), intent(in) :: what
        checked = checked + 1
        if (ok) return
        failures = failures + 1
        write (*, '(a)') "FAIL: " // what
    end subroutine check

    subroutine check_xml()
        type(xml_doc_t) :: x
        type(status_t) :: st
        character(len=:), allocatable :: src, out
        integer :: w, p, t
        src = '<?xml version="1.0"?>' // achar(10) // '<!-- head --><q:doc xmlns:q="urn:w" ' // &
            "a='1 &amp; 2'><q:p id=" // '"x">Tom &lt;&amp;&gt; Jerry&#xE9;&#233;</q:p>' // &
            '<q:p/><![CDATA[<raw>]]></q:doc>' // achar(10)
        call xml_parse(src, x, st)
        call check(st%ok(), "XML with comment, entities and CDATA parses")
        if (.not. st%ok()) return
        w = xml_ns_number(x, "urn:w")
        p = xml_child(x, x%root, w, "p")
        call check(xml_is(x, x%root, w, "doc") .and. p > 0, "elements resolve by namespace")
        call check(xml_attr(x, x%root, "a") == "1 & 2", "attribute decoded")
        call check(xml_content(x, p) == "Tom <&> Jerry" // utf8_encode(233) // utf8_encode(233), &
            "text decoded with character references")
        call check(xml_serialize(x) == src, "unpatched serialisation is the input")
        t = x%nodes(p)%first
        out = xml_serialize(x, [xml_patch_t(lo=x%nodes(t)%open_lo, hi=x%nodes(t)%open_hi, &
            text=xml_escape("Spike & Tyke"))])
        call check(out == replace_once(src, "Tom &lt;&amp;&gt; Jerry&#xE9;&#233;", "Spike &amp; Tyke"), &
            "a patch changes only its bytes")
        call xml_parse('<a><b></a>', x, st)
        call check(.not. st%ok(), "a mismatched end tag is an error")
    end subroutine check_xml

    function replace_once(s, what, with) result(t)
        character(*), intent(in) :: s, what, with
        character(len=:), allocatable :: t
        integer :: k
        k = index(s, what)
        t = s(1:k - 1) // with // s(k + len(what):)
    end function replace_once

    function sample() result(bytes)
        integer(int8), allocatable :: bytes(:)
        call docx_sample(bytes)
    end function sample

    subroutine check_package()
        type(package_t) :: pkg
        type(status_t) :: st
        integer(int8), allocatable :: orig(:), again(:)
        character(len=:), allocatable :: main, text
        orig = sample()
        call package_open(orig, pkg, st)
        call check(st%ok(), "the sample package opens")
        call package_main(pkg, main, st)
        call check(main == "word/document.xml", "main document from the package relationships")
        call check(package_content_type(pkg, "/word/media/image1.png") == "image/png", &
            "content type from Default")
        call check(index(package_content_type(pkg, "word/styles.xml"), "styles+xml") > 0, &
            "content type from Override")
        call check(resolve_target("word/document.xml", "../customXml/item1.xml") == &
            "customXml/item1.xml", "relative targets resolve")
        call package_save(pkg, dir // "/same.docx", st)
        call read_file(dir // "/same.docx", again, st)
        call check(size(again) == size(orig), "unchanged save has the original size")
        if (size(again) == size(orig)) call check(all(again == orig), "unchanged save is byte-identical")
        call package_part(pkg, "word/document.xml", text, st)
        call package_replace(pkg, "word/document.xml", replace_once(text, "Coil design review", &
            "Coil review"))
        call package_save(pkg, dir // "/edited.docx", st)
        call check(st%ok(), "a package with one replaced part saves")
        if (run("command -v soffice > /dev/null")) then
            call check(run("cd " // dir // " && soffice --headless --convert-to txt:Text " // &
                "edited.docx > /dev/null 2>&1 && grep -q 'Coil review' edited.txt"), &
                "LibreOffice opens the edited package and sees the edit")
        end if
    end subroutine check_package

    subroutine check_document()
        type(docx_t) :: d
        type(status_t) :: st
        integer, allocatable :: body(:)
        integer :: k, h1, list1, list3, bul, tb, img, ins, fld, last
        call docx_open(sample(), d, st)
        call check(st%ok(), "the sample opens as a Word document")
        if (.not. st%ok()) then
            write (*, '(a)') st%message
            return
        end if
        body = docx_body_paras(d)
        h1 = body(1)
        call check(docx_para_text(d, h1) == "Coil design review", "first heading text")
        call check(d%paras(h1)%level == 0, "heading level from outlineLvl of the style")
        call check(d%runs(d%paras(h1)%first_run)%rp%size == 32, "heading size from its style")
        call check(trim(d%runs(d%paras(h1)%first_run)%rp%font) == "Caladea", "major theme font")
        call check(d%runs(d%paras(h1)%first_run)%rp%color == int(z'2F5496'), "style colour")
        k = body(2)
        call check(docx_para_text(d, k) == "The field is strong and steady, see the report.", &
            "paragraph text through a hyperlink")
        call check(d%runs(d%paras(k)%first_run + 1)%rp%bold == 1, "direct bold")
        call check(d%runs(d%paras(k)%first_run + 3)%rp%italic == 1 .and. &
            d%runs(d%paras(k)%first_run + 3)%rp%color == int(z'C00000'), "direct italic and colour")
        call check(trim(d%runs(d%paras(k)%first_run)%rp%font) == "Carlito" .and. &
            d%runs(d%paras(k)%first_run)%rp%size == 22, "defaults: minor theme font, 11 pt")
        call check(d%runs(d%paras(k)%first_run + 5)%link == "https://example.org/" .and. &
            d%runs(d%paras(k)%first_run + 5)%rp%underline == 1, "hyperlink target and style")
        call check(d%paras(k)%pp%space_after == 160 .and. d%paras(k)%pp%line == 259, &
            "paragraph spacing from the defaults")
        call check(docx_para_text(d, body(3)) == "Name" // achar(9) // "Value" // achar(10) // &
            "second line", "tab and line break")
        list1 = body(4)
        list3 = body(7)
        call check(d%paras(list1)%label == "1." .and. d%paras(body(5))%label == "2." .and. &
            d%paras(body(6))%label == "a)" .and. d%paras(list3)%label == "3.", "numbered list labels")
        call check(d%paras(list1)%pp%ind_left == 720 .and. d%paras(list1)%pp%ind_first == -360, &
            "list indents from the numbering level")
        bul = body(8)
        call check(d%paras(bul)%label == utf8_encode(8226), "Symbol bullet becomes U+2022")
        tb = 0
        do k = 1, size(d%body)
            if (d%blocks(d%body(k))%kind == BLOCK_TABLE) tb = d%blocks(d%body(k))%index
        end do
        call check(tb > 0, "the table is a body block")
        if (tb > 0) then
            associate (t => d%tables(tb))
                call check(size(t%grid) == 3 .and. size(t%rows) == 2, "table grid and rows")
                call check(t%borders, "table borders from the Table Grid style")
                call check(t%rows(1)%header .and. t%rows(1)%cells(1)%fill == int(z'D9E2F3'), &
                    "header row and cell shading")
                call check(t%rows(2)%cells(1)%span == 2, "merged cell spans two columns")
                call check(docx_para_text(d, d%blocks(t%rows(2)%cells(2)%blocks(1))%index) == "2.5 T", &
                    "cell paragraph text")
            end associate
        end if
        ins = body(10)
        call check(docx_para_text(d, ins) == "Kept inserted text.", "insertions shown, deletions not")
        fld = body(11)
        call check(docx_para_text(d, fld) == "Date: 15 December 2026", "field result without its code")
        img = d%paras(body(12))%first_run
        call check(d%runs(img)%kind == RUN_IMAGE .and. d%runs(img)%image == "word/media/image1.png", &
            "inline image part")
        call check(d%runs(img)%cx == 1828800 .and. d%runs(img)%cy == 914400, "image extent")
        call check(d%paras(body(13))%level == 1, "second heading level")
        call check(d%runs(d%paras(body(14))%first_run + 1)%kind == RUN_PAGE_BREAK, "page break")
        last = body(size(body))
        call check(d%paras(last)%pp%align == ALIGN_BOTH, "justified last paragraph")
        call check(size(d%sections) == 1, "one section")
        call check(d%sections(1)%top == 1417 .and. d%sections(1)%bottom == 1134 .and. &
            d%sections(1)%page_w == 11906, "page size and margins")
        call check(size(d%sections(1)%header_blocks) == 1, "default header")
        if (size(d%sections(1)%header_blocks) == 1) then
            k = d%blocks(d%sections(1)%header_blocks(1))%index
            call check(docx_para_text(d, k) == "Confidential draft" .and. d%paras(k)%part > 1, &
                "header text anchored in the header part")
        end if
        call check(d%runs(d%paras(h1)%first_run)%node > 0 .and. d%paras(h1)%node > 0, &
            "runs and paragraphs keep their XML elements as anchors")
    end subroutine check_document

    subroutine check_helpy()
        !! helpy's paragraph texts and styles of the body, from its JSON output.
        type(docx_t) :: d
        type(status_t) :: st
        integer(int8), allocatable :: out(:)
        character(len=:), allocatable :: json, expect
        integer, allocatable :: body(:)
        integer :: k, at
        logical :: same
        if (.not. run("command -v helpy > /dev/null")) then
            write (*, '(a)') "helpy missing: comparison skipped"
            return
        end if
        call write_file(dir // "/sample.docx", sample(), st)
        call check(run("helpy --json docx read " // dir // "/sample.docx > " // dir // "/helpy.json"), &
            "helpy reads the sample")
        call read_file(dir // "/helpy.json", out, st)
        allocate (character(len=size(out)) :: json)
        do k = 1, size(out)
            json(k:k) = achar(iand(int(out(k)), 255))
        end do
        call docx_open(sample(), d, st)
        body = docx_body_paras(d)
        same = .true.
        at = 1
        do k = 1, size(body)
            expect = '"text": "' // json_escape(docx_para_text(d, body(k))) // '"'
            at = index(json(at:), expect) + at - 1
            if (at < 1 .or. index(json, expect) == 0) then
                same = .false.
                write (*, '(a)') "helpy differs at paragraph: " // expect
                exit
            end if
        end do
        call check(same, "every body paragraph text equals helpy's, in order")
        call check(index(json, '"style": "Heading1"') > 0 .and. index(json, '"style": "Heading2"') > 0, &
            "helpy sees the same heading styles")
    end subroutine check_helpy

    function json_escape(s) result(t)
        !! JSON as Go's encoder writes it (HTML characters as \u escapes).
        character(*), intent(in) :: s
        character(len=:), allocatable :: t
        integer :: k
        t = ""
        do k = 1, len(s)
            select case (s(k:k))
            case ('"')
                t = t // '\"'
            case ('\')
                t = t // '\\'
            case (achar(9))
                t = t // '\t'
            case (achar(10))
                t = t // '\n'
            case ('&')
                t = t // '\u0026'
            case ('<')
                t = t // '\u003c'
            case ('>')
                t = t // '\u003e'
            case default
                t = t // s(k:k)
            end select
        end do
    end function json_escape

    logical function run(command)
        character(*), intent(in) :: command
        integer :: stat, cstat
        call execute_command_line(command, exitstat=stat, cmdstat=cstat)
        run = stat == 0 .and. cstat == 0
    end function run

    function scratch_dir() result(d)
        character(len=:), allocatable :: d
        character(len=256) :: base
        integer :: n
        call get_environment_variable("TMPDIR", base, n)
        if (n == 0) base = "/tmp"
        d = trim(base) // "/fortooxml-test"
        if (.not. run("rm -rf " // d // " && mkdir -p " // d)) error stop "no scratch folder"
    end function scratch_dir

end program test_fortooxml
