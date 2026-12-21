program test_fortooxml
    !! XML read and written without loss and patched in place, a package
    !! saved unchanged byte for byte, and the generated sample document read
    !! into paragraphs, runs, lists, a table, an image and a section with
    !! the properties Word gives them. Where helpy is installed its
    !! `docx read --json` must give the same paragraph texts and styles, and
    !! where LibreOffice is installed it must open the saved package.
    use iso_fortran_env, only: int8, int64
    use fortstd, only: status_t, write_file, read_file, utf8_encode
    use fortooxml
    use fortmath_list, only: NOAD_FRAC, NOAD_OP, FIELD_LIST
    use ooxml_sample, only: docx_sample
    use fortdoc_chart
    use fortdoc, only: SHAPE_CHART, SHAPE_PICTURE, document_t, doc_add_para, doc_add_run, doc_add_block, BLOCK_PARA, doc_add_note
    use fortdoc_edit
    use fortdoc_compare, only: doc_diff
    implicit none
    integer :: failures, checked
    character(len=:), allocatable :: dir

    failures = 0
    checked = 0
    dir = scratch_dir()
    call check_package()
    call check_document()
    call check_table_style()
    call check_lists()
    call check_edit()
    call check_editable()
    call check_inner_edits()
    call check_written()
    call check_format()
    call check_page_setup_defaults()
    call check_arial_width()
    call check_track()
    call check_tables_pictures()
    call check_binding()
    call check_placeholder()
    call check_binding_edge()
    call check_bound_copies()
    call check_vml_and_breaks()
    call check_toc_links()
    call check_nary_limits()
    call check_presentation()
    call check_slide_diagram()
    call check_slide_fills_math()
    call check_slide_numbers()
    call check_slide_builds()
    call check_slide_effects()
    call check_slide_actions()
    call check_bevels()
    call check_slide_ops()
    call check_slide_table()
    call check_slide_media()
    call check_slide_edits()
    call check_geometry()
    call check_slide_geometry()
    call check_slide_spacing()
    call check_slide_shapes()
    call check_plain_shape_style()
    call check_workbook()
    call check_chart()
    call check_helpy()
    write (*, '(a, i0, a, i0, a)') "fortooxml: ", checked, " checks, ", failures, " failures"
    if (failures > 0) error stop 1

contains

    function COLUMN_CHART() result(t)
        character(len=:), allocatable :: t
        t = '<c:chartSpace xmlns:c="http://schemas.openxmlformats.org/drawingml/2006/chart" ' // &
            'xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main"><c:chart><c:title><c:tx><c:rich>' // &
            '<a:p><a:r><a:t>Sales</a:t></a:r></a:p></c:rich></c:tx></c:title><c:plotArea><c:barChart>' // &
            '<c:barDir val="col"/><c:grouping val="stacked"/><c:ser><c:idx val="0"/><c:tx><c:strRef><c:strCache>' // &
            '<c:pt idx="0"><c:v>First</c:v></c:pt></c:strCache></c:strRef></c:tx><c:dPt><c:idx val="0"/><c:spPr>' // &
            '<a:solidFill><a:schemeClr val="accent1"><a:lumMod val="50000"/></a:schemeClr></a:solidFill></c:spPr>' // &
            '</c:dPt><c:cat><c:strRef><c:strCache><c:ptCount val="3"/><c:pt idx="0"><c:v>a</c:v></c:pt><c:pt idx="1">' // &
            '<c:v>b</c:v></c:pt><c:pt idx="2"><c:v>c</c:v></c:pt></c:strCache></c:strRef></c:cat><c:val><c:numRef>' // &
            '<c:numCache><c:ptCount val="3"/><c:pt idx="0"><c:v>1</c:v></c:pt><c:pt idx="2"><c:v>3.5</c:v></c:pt>' // &
            '</c:numCache></c:numRef></c:val></c:ser><c:ser><c:idx val="1"/><c:spPr><a:solidFill><a:srgbClr ' // &
            'val="FF0000"/></a:solidFill></c:spPr><c:val><c:numLit><c:ptCount val="3"/><c:pt idx="0"><c:v>2</c:v>' // &
            '</c:pt></c:numLit></c:val></c:ser></c:barChart><c:catAx><c:axId val="1"/></c:catAx><c:valAx>' // &
            '<c:scaling><c:max val="10"/></c:scaling><c:majorGridlines/></c:valAx></c:plotArea><c:legend>' // &
            '<c:legendPos val="b"/></c:legend></c:chart></c:chartSpace>'
    end function COLUMN_CHART

    function PIE_CHART() result(t)
        character(len=:), allocatable :: t
        t = '<c:chartSpace xmlns:c="http://schemas.openxmlformats.org/drawingml/2006/chart"><c:chart><c:title/>' // &
            '<c:plotArea><c:pieChart><c:varyColors val="1"/><c:ser><c:tx><c:v>Share</c:v></c:tx>' // &
            '<c:explosion val="5"/><c:dPt><c:idx val="1"/><c:explosion val="20"/></c:dPt><c:dLbls><c:showVal ' // &
            'val="0"/><c:showPercent val="1"/></c:dLbls><c:val><c:numLit>' // &
            '<c:ptCount val="2"/><c:pt idx="0"><c:v>1</c:v></c:pt><c:pt idx="1"><c:v>3</c:v></c:pt></c:numLit>' // &
            '</c:val></c:ser></c:pieChart></c:plotArea></c:chart></c:chartSpace>'
    end function PIE_CHART

    subroutine check(ok, what)
        logical, intent(in) :: ok
        character(*), intent(in) :: what
        checked = checked + 1
        if (ok) return
        failures = failures + 1
        write (*, '(a)') "FAIL: " // what
    end subroutine check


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
        call check(docx_font(d, d%paras(h1)%mark) == "Caladea", "the paragraph mark in the major theme font")
        call check(d%runs(d%paras(h1)%first_run)%rp%color == int(z'2F5496'), "style colour")
        k = body(2)
        call check(docx_para_text(d, k) == "The field is strong and steady, see the report.", &
            "paragraph text through a hyperlink")
        call check(d%runs(d%paras(k)%first_run + 1)%rp%bold == 1, "direct bold")
        call check(d%runs(d%paras(k)%first_run + 3)%rp%italic == 1 .and. &
            d%runs(d%paras(k)%first_run + 3)%rp%color == int(z'C00000'), "direct italic and colour")
        call check(trim(d%runs(d%paras(k)%first_run)%rp%font) == "Carlito" .and. &
            d%runs(d%paras(k)%first_run)%rp%size == 22, "defaults: minor theme font, 11 pt")
        d%lang_ea = "ja-JP"
        call check(docx_font_ea(d, d%runs(d%paras(k)%first_run)%rp) == "Yu Mincho", &
            "East Asian characters in the theme's font of the language's script")
        d%lang_ea = "ko-KR"
        call check(docx_font_ea(d, d%runs(d%paras(k)%first_run)%rp) == "Batang", &
            "else in Windows' standard font of the language")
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
                call check(t%rows(1)%cells(1)%tc%edge(1)%style == 1 .and. t%rows(2)%cells(2)%tc%edge(2)%style == 1, "table borders from the Table Grid style")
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

    subroutine check_table_style()
        !! A table as pandoc writes it: style "Table" draws only the line under
        !! the first row (a conditional format), 100 % width, a grid narrower
        !! than the text, no page size (A4), no compatibility mode.
        use fortstd, only: str_to_bytes
        use fortzip, only: zip_writer_t, zip_add, zip_finish
        character(*), parameter :: NSW = 'xmlns:w="http://schemas.openxmlformats.org/' // &
            'wordprocessingml/2006/main"'
        character(*), parameter :: RELS = 'http://schemas.openxmlformats.org/officeDocument/2006/' // &
            'relationships/'
        type(zip_writer_t) :: z
        integer(int8), allocatable :: bytes(:)
        type(docx_t) :: d
        type(status_t) :: st
        character(len=:), allocatable :: row
        integer :: k, tb
        ! the second cell inside a content control, as cover pages have them
        row = '<w:tr><w:tc><w:p><w:r><w:t>a</w:t></w:r></w:p></w:tc>' // &
            '<w:sdt><w:sdtPr/><w:sdtContent><w:tc><w:p><w:r><w:t>b</w:t></w:r></w:p></w:tc>' // &
            '</w:sdtContent></w:sdt></w:tr>'
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?>' // &
            '<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">' // &
            '<Default Extension="rels" ContentType="application/vnd.openxmlformats-package.' // &
            'relationships+xml"/><Default Extension="xml" ContentType="application/xml"/>' // &
            '<Override PartName="/word/document.xml" ContentType="application/vnd.' // &
            'openxmlformats-officedocument.wordprocessingml.document.main+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes('<?xml version="1.0"?>' // &
            '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">' // &
            '<Relationship Id="rId1" Type="' // RELS // 'officeDocument" Target="word/document.xml"/>' // &
            '</Relationships>'))
        call zip_add(z, "word/_rels/document.xml.rels", str_to_bytes('<?xml version="1.0"?>' // &
            '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">' // &
            '<Relationship Id="rId1" Type="' // RELS // 'styles" Target="styles.xml"/>' // &
            '<Relationship Id="rId2" Type="' // RELS // 'fontTable" Target="fontTable.xml"/>' // &
            '<Relationship Id="rId3" Type="' // RELS // 'footnotes" Target="footnotes.xml"/>' // &
            '</Relationships>'))
        call zip_add(z, "word/footnotes.xml", str_to_bytes('<?xml version="1.0"?><w:footnotes ' // NSW // &
            '><w:footnote w:type="separator" w:id="-1"><w:p/></w:footnote><w:footnote w:id="7"><w:p>' // &
            '<w:r><w:footnoteRef/></w:r><w:r><w:t xml:space="preserve"> A note.</w:t></w:r></w:p>' // &
            '</w:footnote></w:footnotes>'))
        call zip_add(z, "word/fontTable.xml", str_to_bytes('<?xml version="1.0"?><w:fonts ' // NSW // &
            '><w:font w:name="Times Roman"><w:altName w:val="Times New Roman"/><w:family ' // &
            'w:val="roman"/></w:font><w:font w:name="Helv"><w:family w:val="swiss"/></w:font>' // &
            '<w:font w:name="Vivaldi"><w:family w:val="script"/></w:font>' // &
            '<w:font w:name="CMR10"><w:family w:val="auto"/><w:sig w:usb0="3" w:csb0="1"/></w:font>' // &
            '<w:font w:name="Charter"><w:family w:val="roman"/></w:font></w:fonts>'))
        call zip_add(z, "word/styles.xml", str_to_bytes('<?xml version="1.0"?><w:styles ' // NSW // '>' // &
            '<w:docDefaults><w:rPrDefault><w:rPr><w:rFonts w:eastAsiaTheme="minorEastAsia"/>' // &
            '<w:lang w:val="en-US" w:eastAsia="zh-CN"/></w:rPr></w:rPrDefault></w:docDefaults>' // &
            '<w:style w:type="table" w:default="1" w:styleId="Table"><w:name w:val="Table"/>' // &
            '<w:tblPr><w:tblCellMar><w:left w:w="108" w:type="dxa"/><w:right w:w="108" ' // &
            'w:type="dxa"/></w:tblCellMar></w:tblPr><w:tblStylePr w:type="firstRow"><w:rPr><w:b/>' // &
            '</w:rPr><w:tcPr><w:tcBorders><w:bottom w:val="single"/></w:tcBorders><w:vAlign ' // &
            'w:val="bottom"/></w:tcPr></w:tblStylePr></w:style></w:styles>'))
        call zip_add(z, "word/document.xml", str_to_bytes('<?xml version="1.0"?><w:document ' // &
            NSW // '><w:body><w:tbl><w:tblPr><w:tblStyle w:val="Table"/><w:tblW w:type="pct" ' // &
            'w:w="5000"/><w:tblLayout w:type="fixed"/><w:tblLook w:firstRow="1" w:val="0000"/>' // &
            '</w:tblPr><w:tblGrid><w:gridCol w:w="1980"/><w:gridCol w:w="1980"/></w:tblGrid>' // &
            row // row // row // '</w:tbl>' // &
            '<w:p><w:pPr><w:tabs><w:tab w:val="right" w:leader="dot" w:pos="9000"/><w:tab w:val="left" ' // &
            'w:pos="720"/><w:tab w:val="clear" w:pos="720"/></w:tabs>' // &
            '<w:pBdr><w:top w:val="single" w:sz="8" w:space="4"/><w:between ' // &
            'w:val="double" w:sz="4" w:space="1"/></w:pBdr>' // &
            '<w:rPr><w:sz w:val="40"/></w:rPr><w:sectPr><w:type w:val="nextPage"/>' // &
            '</w:sectPr></w:pPr></w:p>' // &
            '<w:p><w:r><w:drawing><wp:anchor behindDoc="1" xmlns:wp="http://schemas.openxmlformats.org/' // &
            'drawingml/2006/wordprocessingDrawing"><wp:positionH relativeFrom="page"><wp:align>right' // &
            '</wp:align></wp:positionH><wp:positionV relativeFrom="paragraph"><wp:posOffset>12700' // &
            '</wp:posOffset></wp:positionV><wp:extent cx="914400" cy="457200"/><wp:wrapTopAndBottom/>' // &
            '<a:graphic xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main"><a:graphicData>' // &
            '<a:blip r:embed="rIdX" xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/' // &
            'relationships"/><a:srcRect l="10000" b="25000"/><a:spPr><a:ln w="25400"><a:solidFill>' // &
            '<a:srgbClr val="0000FF"/></a:solidFill></a:ln></a:spPr>' // &
            '</a:graphicData></a:graphic></wp:anchor></w:drawing></w:r></w:p>' // &
            '<w:p><w:r><w:drawing><wp:anchor xmlns:wp="http://schemas.openxmlformats.org/drawingml/' // &
            '2006/wordprocessingDrawing"><wp:positionH relativeFrom="margin"><wp:posOffset>127000' // &
            '</wp:posOffset></wp:positionH><wp:positionV relativeFrom="paragraph"><wp:posOffset>0' // &
            '</wp:posOffset></wp:positionV><wp:extent cx="1270000" cy="635000"/><wp:wrapSquare/>' // &
            '<a:graphic xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main"><a:graphicData>' // &
            '<wps:wsp xmlns:wps="http://schemas.microsoft.com/office/word/2010/wordprocessingShape">' // &
            '<wps:spPr><a:solidFill><a:schemeClr val="accent1"/></a:solidFill><a:ln w="12700">' // &
            '<a:solidFill><a:srgbClr val="FF0000"/></a:solidFill></a:ln></wps:spPr><wps:txbx>' // &
            '<w:txbxContent><w:p><w:r><w:t>boxed</w:t></w:r></w:p></w:txbxContent></wps:txbx>' // &
            '<wps:bodyPr lIns="0"/></wps:wsp></a:graphicData></a:graphic></wp:anchor></w:drawing></w:r>' // &
            '<w:r><w:pict><v:rect xmlns:v="urn:schemas-microsoft-com:vml" style="position:absolute;' // &
            'margin-left:10pt;margin-top:1in;width:2cm;height:20pt" fillcolor="#00ff00"><v:textbox>' // &
            '<w:txbxContent><w:p><w:r><w:t>vml</w:t></w:r></w:p></w:txbxContent></v:textbox></v:rect>' // &
            '</w:pict></w:r><w:r><w:t>after</w:t></w:r><w:r><w:footnoteReference w:id="7"/></w:r>' // &
            '<w:r><w:drawing><wp:anchor xmlns:wp="http://schemas.openxmlformats.org/drawingml/2006/' // &
            'wordprocessingDrawing"><wp:positionH relativeFrom="page"><wp:posOffset>0</wp:posOffset>' // &
            '</wp:positionH><wp:positionV relativeFrom="page"><wp:posOffset>0</wp:posOffset>' // &
            '</wp:positionV><wp:extent cx="2000" cy="1000"/><wp:wrapNone/><a:graphic xmlns:a="http://' // &
            'schemas.openxmlformats.org/drawingml/2006/main"><a:graphicData><wpg:wgp xmlns:wpg="http://' // &
            'schemas.microsoft.com/office/word/2010/wordprocessingGroup" xmlns:wps="http://schemas.' // &
            'microsoft.com/office/word/2010/wordprocessingShape"><wpg:grpSpPr><a:xfrm><a:off x="0" ' // &
            'y="0"/><a:ext cx="2000" cy="1000"/><a:chOff x="0" y="0"/><a:chExt cx="200" cy="100"/>' // &
            '</a:xfrm></wpg:grpSpPr><wps:wsp><wps:spPr><a:xfrm><a:off x="0" y="10"/><a:ext cx="50" ' // &
            'cy="50"/></a:xfrm><a:solidFill><a:schemeClr val="bg1"><a:lumMod val="50000"/></a:schemeClr>' // &
            '</a:solidFill></wps:spPr><wps:bodyPr/></wps:wsp><wps:wsp><wps:spPr><a:xfrm><a:off ' // &
            'x="60" y="0"/><a:ext cx="140" cy="100"/></a:xfrm></wps:spPr><wps:bodyPr/></wps:wsp>' // &
            '</wpg:wgp></a:graphicData></a:graphic></wp:anchor></w:drawing></w:r>' // &
            '</w:p>' // &
            '<w:p><w:fldSimple w:instr=" PAGE "><w:r><w:t>3</w:t></w:r></w:fldSimple><w:r><w:fldChar ' // &
            'w:fldCharType="begin"/></w:r><w:r><w:instrText> NUMPAGES </w:instrText></w:r><w:r>' // &
            '<w:fldChar w:fldCharType="end"/></w:r></w:p>' // &
            '<w:sectPr><w:type w:val="continuous"/><w:cols w:num="2" w:space="360"/><w:titlePg/>' // &
            '<w:pgNumType w:start="5" w:fmt="lowerRoman"/>' // &
            '<w:pgBorders w:offsetFrom="text"><w:top w:val="double" w:sz="8" w:space="4"/>' // &
            '</w:pgBorders>' // &
            '</w:sectPr>' // &
            '</w:body></w:document>'))
        call zip_finish(z, bytes)
        call docx_open(bytes, d, st)
        call check(st%ok(), "pandoc table opens")
        call check(d%default_rp%size == 20, "document defaults without a size: Word's 10 pt")
        if (.not. st%ok()) return
        tb = 0
        do k = 1, size(d%body)
            if (d%blocks(d%body(k))%kind == BLOCK_TABLE) tb = d%blocks(d%body(k))%index
        end do
        call check(tb > 0, "pandoc table is a body block")
        if (tb == 0) return
        associate (t => d%tables(tb))
            call check(t%width_type == WIDTH_PCT .and. t%width == 5000 .and. t%fixed, &
                "preferred width 100 % and fixed layout")
            call check(size(t%rows(1)%cells) == 2, "a cell inside a content control")
            call check(t%rows(1)%cells(2)%tc%edge(EDGE_BOTTOM)%style == BORDER_SINGLE .and. &
                t%rows(1)%cells(2)%tc%edge(EDGE_BOTTOM)%size == 4, "first row's line from the style")
            call check(t%rows(1)%cells(1)%tc%edge(EDGE_TOP)%style == UNSET .and. &
                t%rows(2)%cells(1)%tc%edge(EDGE_BOTTOM)%style == UNSET, "no other lines")
            call check(t%rows(1)%cells(1)%tc%valign == CELL_BOTTOM .and. &
                t%rows(2)%cells(1)%tc%valign == CELL_TOP, "vertical alignment of the first row only")
            call check(t%rows(1)%cells(1)%tc%margin(EDGE_LEFT) == 108 .and. &
                t%rows(1)%cells(1)%tc%margin(EDGE_TOP) == 0, "cell margins")
            call check(t%rows(2)%cells(2)%col == 2, "grid column of a cell")
            k = d%blocks(t%rows(1)%cells(1)%blocks(1))%index
            call check(d%runs(d%paras(k)%first_run)%rp%bold == 1, "first row bold from the style")
            k = d%blocks(t%rows(2)%cells(1)%blocks(1))%index
            call check(d%runs(d%paras(k)%first_run)%rp%bold /= 1, "other rows not bold")
            call check(d%paras(k)%pp%widow_control == UNSET, "widow control unset without w:widowControl")
            call check(d%runs(d%paras(k)%first_run)%rp%cjk_lang == 1 .and. &
                d%runs(d%paras(k)%first_run)%rp%cjk_font == 1, "East Asian language and font from the defaults")
        end associate
        call check(d%sections(1)%page_w == 11906 .and. d%sections(1)%page_h == 16838, &
            "A4 without a page size")
        call check(d%compat == 12, "compatibility mode before Word 2013 without settings")
        call check(size(d%sections) == 2, "a paragraph's sectPr ends a section")
        if (size(d%sections) == 2) then
            call check(trim(d%sections(2)%start) == "continuous" .and. d%sections(2)%columns == 2 &
                .and. d%sections(2)%column_space == 360, "continuous section with two columns")
            call check(trim(d%sections(1)%start) == "nextPage" .and. d%sections(1)%columns == 1, &
                "first section on a new page, one column")
        end if
        k = body_para_from_end(d, 4)
        call check(d%paras(k)%mark%size == 40 .and. d%paras(k)%n_runs == 0, &
            "an empty paragraph's mark keeps its own size")
        call check(d%paras(k)%pp%border(1)%style == BORDER_SINGLE .and. d%paras(k)%pp%border(1)%size == 8 &
            .and. d%paras(k)%pp%border(1)%space == 4 .and. d%paras(k)%pp%border(5)%style == BORDER_DOUBLE &
            .and. d%paras(k)%pp%border(3)%style == UNSET, "paragraph borders with their spacing")
        call check(d%paras(k)%pp%n_tabs == 1 .and. d%paras(k)%pp%tab_pos(1) == 9000 .and. &
            d%paras(k)%pp%tab_kind(1) == TAB_RIGHT .and. d%paras(k)%pp%tab_leader(1) == 46, &
            "tab stops with their leader, a cleared one removed")
        call check(d%default_tab == 720, "default tab stops every half inch without settings")
        if (size(d%sections) == 2) call check(d%sections(2)%title_page .and. &
            .not. d%sections(1)%title_page, "title page of a section")
        ! Word 2024 draws missing fonts of no alternative in Cambria, also
        ! swiss ones, those of no class with a signature in Calibri
        call check(docx_font_alternative(d, "Times Roman") == "Times New Roman" .and. &
            docx_font_alternative(d, "Helv") == "Cambria" .and. docx_font_alternative(d, "Other") == "Cambria" .and. &
            docx_font_alternative(d, "Vivaldi") == "Calibri" .and. docx_font_alternative(d, "CMR10") == "Calibri" &
            .and. docx_font_alternative(d, "Charter") == "Cambria", "font alternatives from the font table")
        k = body_para_from_end(d, 2)
        call check(d%n_notes == 1, "one note referenced")
        if (d%n_notes == 1) then
            call check(d%runs(d%paras(k)%first_run + 3)%note == 1 .and. &
                d%runs(d%paras(k)%first_run + 3)%text == "1", "the reference shows its number")
            call check(size(d%notes(1)%blocks) == 1, "the note's paragraph")
            if (size(d%notes(1)%blocks) == 1) call check(docx_para_text(d, &
                d%blocks(d%notes(1)%blocks(1))%index) == "1 A note.", "the note's number and text")
        end if
        associate (g1 => d%runs(d%paras(k)%first_run + 4), g2 => d%runs(d%paras(k)%first_run + 5))
            call check(g1%kind == RUN_BOX .and. g1%dx == 0 .and. g1%dy == 100 .and. g1%cx == 500 .and. &
                g1%fill == int(z'808080'), "a group's first shape: offset, size, theme colour at 50 %")
            call check(g2%kind == RUN_BOX .and. g2%dx == 600 .and. g2%cx == 1400 .and. g2%cy == 1000, &
                "a group's second shape")
        end associate
        call check(d%paras(k)%n_runs == 6 .and. d%runs(d%paras(k)%first_run)%kind == RUN_BOX .and. &
            d%runs(d%paras(k)%first_run + 2)%text == "after", "boxes keep their paragraph's runs together")
        associate (box => d%runs(d%paras(k)%first_run), vml => d%runs(d%paras(k)%first_run + 1))
            call check(box%floating .and. box%fill == int(z'4472C4') .and. box%line == int(z'FF0000') &
                .and. box%line_w == 12700 .and. box%insets(1) == 0 .and. trim(box%wrap) == "square" &
                .and. box%cx == 1270000, "a DrawingML text box: theme fill, outline, insets, wrapping")
            call check(size(box%blocks) == 1, "the text box's paragraph")
            if (size(box%blocks) == 1) call check(docx_para_text(d, d%blocks(box%blocks(1))%index) == &
                "boxed" .and. d%paras(d%blocks(box%blocks(1))%index)%in_box, "text box paragraph text")
            call check(vml%kind == RUN_BOX .and. vml%floating .and. vml%fill == int(z'00FF00') .and. &
                vml%h_off == 127000 .and. vml%v_off == 914400 .and. abs(vml%cx - 720000) < 20, &
                "a VML text box: position, size and fill")
        end associate
        k = d%paras(body_para_from_end(d, 1))%first_run
        call check(d%paras(body_para_from_end(d, 1))%n_runs == 2 .and. trim(d%runs(k)%field) == "page" .and. &
            d%runs(k)%text == "3" .and. trim(d%runs(k + 1)%field) == "numpages", &
            "page fields: a stored result and one without")
        if (size(d%sections) == 2) call check(d%sections(2)%page_border(1)%style == BORDER_DOUBLE .and. &
            d%sections(2)%page_border(1)%space == 4 .and. d%sections(2)%border_from_text .and. &
            d%sections(2)%page_border(2)%style == UNSET, "page borders")
        if (size(d%sections) == 2) call check(d%sections(2)%page_start == 5 .and. &
            trim(d%sections(2)%page_format) == "lowerRoman", "page numbering of a section")
        k = d%paras(body_para_from_end(d, 3))%first_run
        call check(d%runs(k)%floating .and. trim(d%runs(k)%h_rel) == "page" .and. &
            trim(d%runs(k)%h_align) == "right" .and. trim(d%runs(k)%v_rel) == "paragraph" .and. &
            d%runs(k)%v_off == 12700 .and. trim(d%runs(k)%wrap) == "topAndBottom" .and. d%runs(k)%behind, &
            "anchored picture: position, wrapping and stacking")
        call check(all(d%runs(k)%crop == [10000, 0, 0, 25000]) .and. d%runs(k)%line == int(z'0000FF') &
            .and. d%runs(k)%line_w == 25400, "a picture's crop and outline")
    end subroutine check_table_style

    integer function body_para_from_end(d, nth) result(k)
        !! The nth paragraph of the body counted from its end.
        type(docx_t), intent(in) :: d
        integer, intent(in) :: nth
        integer :: j, n
        k = 0
        n = 0
        do j = size(d%body), 1, -1
            if (d%blocks(d%body(j))%kind /= BLOCK_PARA) cycle
            n = n + 1
            if (n == nth) then
                k = d%blocks(d%body(j))%index
                return
            end if
        end do
    end function body_para_from_end

    subroutine check_lists()
        !! Numbers 1 and 2 by list instance 1, 3 by instance 2 of the same
        !! abstract list, 1 again by instance 3 with a start override; a legal
        !! second level shows 2.1 although it is lettered; a space suffix.
        use fortstd, only: str_to_bytes
        use fortzip, only: zip_writer_t, zip_add, zip_finish
        character(*), parameter :: NSW = 'xmlns:w="http://schemas.openxmlformats.org/' // &
            'wordprocessingml/2006/main"'
        character(*), parameter :: RELS = 'http://schemas.openxmlformats.org/officeDocument/2006/' // &
            'relationships/'
        type(zip_writer_t) :: z
        integer(int8), allocatable :: bytes(:)
        type(docx_t) :: d, e
        type(status_t) :: st
        integer, allocatable :: body(:)
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?>' // &
            '<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">' // &
            '<Default Extension="rels" ContentType="application/vnd.openxmlformats-package.' // &
            'relationships+xml"/><Default Extension="xml" ContentType="application/xml"/>' // &
            '<Override PartName="/word/document.xml" ContentType="application/vnd.' // &
            'openxmlformats-officedocument.wordprocessingml.document.main+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes('<?xml version="1.0"?>' // &
            '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">' // &
            '<Relationship Id="rId1" Type="' // RELS // 'officeDocument" Target="word/document.xml"/>' // &
            '</Relationships>'))
        call zip_add(z, "word/_rels/document.xml.rels", str_to_bytes('<?xml version="1.0"?>' // &
            '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">' // &
            '<Relationship Id="rId1" Type="' // RELS // 'numbering" Target="numbering.xml"/>' // &
            '<Relationship Id="rId2" Type="' // RELS // 'comments" Target="comments.xml"/>' // &
            '</Relationships>'))
        call zip_add(z, "word/comments.xml", str_to_bytes('<?xml version="1.0"?><w:comments ' // NSW // &
            '><w:comment w:id="4" w:author="Ann"><w:p><w:r><w:t>Why?</w:t></w:r></w:p></w:comment>' // &
            '</w:comments>'))
        call zip_add(z, "word/numbering.xml", str_to_bytes('<?xml version="1.0"?><w:numbering ' // &
            NSW // '><w:abstractNum w:abstractNumId="0"><w:lvl w:ilvl="0"><w:start w:val="1"/>' // &
            '<w:numFmt w:val="decimal"/><w:lvlText w:val="%1."/><w:suff w:val="space"/></w:lvl>' // &
            '<w:lvl w:ilvl="1"><w:start w:val="1"/><w:numFmt w:val="lowerLetter"/><w:isLgl/>' // &
            '<w:lvlText w:val="%1.%2"/></w:lvl></w:abstractNum>' // &
            '<w:abstractNum w:abstractNumId="1"><w:lvl w:ilvl="0"><w:numFmt w:val="bullet"/>' // &
            '<w:lvlText w:val="' // achar(239) // achar(130) // achar(174) // '"/><w:rPr><w:rFonts ' // &
            'w:ascii="Symbol" w:hAnsi="Symbol"/></w:rPr></w:lvl></w:abstractNum>' // &
            '<w:num w:numId="4"><w:abstractNumId w:val="1"/></w:num>' // &
            '<w:num w:numId="1"><w:abstractNumId w:val="0"/></w:num>' // &
            '<w:num w:numId="2"><w:abstractNumId w:val="0"/></w:num>' // &
            '<w:num w:numId="3"><w:abstractNumId w:val="0"/><w:lvlOverride w:ilvl="0">' // &
            '<w:startOverride w:val="1"/></w:lvlOverride></w:num></w:numbering>'))
        call zip_add(z, "word/document.xml", str_to_bytes('<?xml version="1.0"?><w:document ' // &
            NSW // '><w:body>' // item(1, 0) // item(1, 0) // item(2, 0) // item(2, 1) // item(3, 0) // &
            '<w:p><w:pPr><w:bidi/></w:pPr><w:r><w:rPr><w:rFonts w:eastAsia="SimSun" w:cs="Arial"/><w:rtl/><w:szCs ' // &
            'w:val="28"/><w:bCs/><w:shd w:fill="FFFF00"/><w:spacing w:val="39.99999999999994"/>' // &
            '<w:position w:val="-6"/><w:kern w:val="28"/><w:w w:val="95"/></w:rPr><w:t>abc</w:t>' // &
            '</w:r><w:r><w:fldChar w:fldCharType="begin"><w:ffData><w:checkBox><w:default w:val="1"/>' // &
            '</w:checkBox></w:ffData></w:fldChar></w:r><w:r><w:instrText> FORMCHECKBOX </w:instrText>' // &
            '</w:r><w:r><w:fldChar w:fldCharType="end"/></w:r></w:p>' // &
            '<w:p><w:commentRangeStart w:id="4"/><w:r><w:t>old</w:t></w:r><w:commentRangeEnd w:id="4"/>' // &
            '<w:ins w:author="Bo"><w:r><w:t>new</w:t></w:r></w:ins><w:del w:author="Cy"><w:r>' // &
            '<w:delText>gone</w:delText></w:r></w:del></w:p>' // &
            '<w:p><m:oMathPara xmlns:m="http://schemas.openxmlformats.org/officeDocument/2006/math">' // &
            '<m:oMath><m:f><m:num><m:r><m:t>a</m:t></m:r></m:num><m:den><m:r><m:t>b</m:t></m:r></m:den>' // &
            '</m:f></m:oMath></m:oMathPara></w:p>' // &
            '<w:p><w:r><w:t xml:space="preserve">so </w:t></w:r><m:oMath xmlns:m="http://schemas.' // &
            'openxmlformats.org/officeDocument/2006/math"><m:sSup><m:e><m:r><m:t>x</m:t></m:r></m:e>' // &
            '<m:sup><m:r><m:t>2</m:t></m:r></m:sup></m:sSup></m:oMath></w:p>' // &
            '<w:p><w:pPr><w:spacing w:before="100" w:beforeAutospacing="1" w:after="100" ' // &
            'w:afterAutospacing="1"/></w:pPr><w:r><w:t>web</w:t></w:r></w:p>' // &
            '<w:p><w:pPr><w:numPr><w:ilvl w:val="0"/><w:numId w:val="2"/></w:numPr><w:rPr><w:b/>' // &
            '<w:sz w:val="30"/></w:rPr></w:pPr><w:r><w:t>y</w:t></w:r></w:p>' // &
            '<w:p><w:pPr><w:numPr><w:ilvl w:val="0"/><w:numId w:val="4"/></w:numPr></w:pPr><w:r>' // &
            '<w:t>z</w:t></w:r></w:p>' // &
            '</w:body></w:document>'))
        call zip_finish(z, bytes)
        call docx_open(bytes, d, st)
        call check(st%ok(), "list document opens")
        if (.not. st%ok()) return
        ! equations written as Office Math read back as the same
        call docx_write(d, dir // "/lists.docx", st)
        call docx_open_file(dir // "/lists.docx", e, st)
        call check(st%ok() .and. doc_diff(d, e) == "", "equations written as Office Math read back the same: " // &
            doc_diff(d, e))
        body = docx_body_paras(d)
        call check(d%paras(body(1))%label == "1." .and. d%paras(body(2))%label == "2." .and. &
            d%paras(body(3))%label == "3.", "list instances of one abstract list count on")
        call check(d%paras(body(4))%label == "3.1", "a legal level shows decimals")
        call check(d%paras(body(5))%label == "1.", "a start override restarts the count")
        call check(trim(d%paras(body(1))%label_suffix) == "space", "the label's suffix")
        call check(d%paras(body(size(body)))%label == utf8_encode(8594), &
            "a Symbol-font bullet is that font's character (U+F0AE an arrow)")
        call check(trim(d%paras(body(size(body)))%label_face) == "Symbol", "the label's own font is kept")
        associate (r => d%runs(d%paras(body(6))%first_run))
            call check(r%rp%shade == int(z'FFFF00') .and. r%rp%spacing == 40, "run shading and spacing, decimals rounded")
            call check(r%rp%position == -6 .and. trim(r%rp%font_ea) == "SimSun", &
                "a run's lowered position and East Asian font")
            call check(r%rp%kern == 28, "a run's kerning threshold")
            call check(r%rp%scale == 95, "a run's character width")
            call check(r%rp%rtl == 1 .and. r%rp%size_cs == 28 .and. r%rp%bold_cs == 1 .and. &
                docx_font_cs(d, r%rp) == "Arial" .and. d%paras(body(6))%pp%bidi == 1, &
                "right-to-left text with its complex-script font, size and bold")
        end associate
        call check(docx_para_text(d, body(6)) == "abc" // utf8_encode(9746), "a checked form checkbox")
        associate (f => d%paras(body(7))%first_run)
            call check(d%paras(body(7))%n_runs == 3 .and. d%runs(f)%comment == 1 .and. &
                d%runs(f + 1)%change == CHANGE_INSERT .and. trim(d%runs(f + 1)%author) == "Bo" .and. &
                d%runs(f + 2)%change == CHANGE_DELETE .and. d%runs(f + 2)%text == "gone", &
                "tracked changes with their authors, deleted text kept, a comment's range")
            call check(docx_para_text(d, body(7)) == "oldnew", "plain text without deletions")
        end associate
        call check(d%n_comments == 1, "one comment")
        if (d%n_comments == 1) call check(trim(d%comments(1)%author) == "Ann" .and. &
            docx_para_text(d, d%blocks(d%comments(1)%blocks(1))%index) == "Why?", "the comment's author and text")
        associate (r => d%runs(d%paras(body(8))%first_run))
            call check(r%kind == RUN_MATH .and. r%display .and. r%text == "ab", "a display equation")
            call check(d%math%noads(r%math)%kind == NOAD_FRAC, "its fraction")
        end associate
        associate (r => d%runs(d%paras(body(9))%first_run + 1))
            call check(r%kind == RUN_MATH .and. .not. r%display .and. r%text == "x2", "an inline equation")
            call check(d%math%noads(r%math)%sup%kind == FIELD_LIST, "its superscript")
        end associate
        call check(d%paras(body(10))%pp%auto_before == 1 .and. d%paras(body(10))%pp%auto_after == 1 .and. &
            .not. d%no_html_spacing, "HTML's automatic spacing")
        call check(d%paras(body(11))%label_rp%bold == 1 .and. d%paras(body(11))%label_rp%size == 30, &
            "a number in the paragraph mark's formatting")
    end subroutine check_lists

    subroutine check_edit()
        !! Typing, deleting, splitting and joining paragraphs of the sample,
        !! undo by an earlier part text, and the saved package read again.
        type(docx_t) :: d, e
        type(status_t) :: st
        type(edit_place_t) :: at
        integer, allocatable :: body(:)
        integer :: k, first, h1, n
        character(len=:), allocatable :: before
        call docx_open(sample(), d, st)
        body = docx_body_paras(d)
        h1 = body(1)
        k = body(2)
        n = size(body)
        first = d%paras(k)%first_run
        call docx_insert(d, edit_place_t(k, first + 1, 0), "very ", st)
        call check(st%ok() .and. docx_para_text(d, k) == "The field is very strong and steady, see the report.", &
            "text typed into a run")
        call check(d%runs(first + 1)%text == "very strong" .and. d%runs(first + 1)%rp%bold == 1, &
            "typed text takes the run's formatting")
        call check(docx_para_text(d, h1) == "Coil design review", "other paragraphs unchanged")
        call check(docx_place_index(d, edit_place_t(k, first + 1, 5)) == 18, "place as index in its paragraph")
        at = docx_place_at(d, k, 18)
        call check(at%run == first + 1 .and. at%offset == 5, "index as place")
        at = docx_place_at(d, k, 13)
        call check(at%run == first .and. at%offset == 13, "an index between runs ends the earlier run")
        before = d%parts(1)%xml%text
        call docx_delete(d, edit_place_t(k, first, 4), edit_place_t(k, first + 2, 2), st)
        call check(st%ok() .and. docx_para_text(d, k) == "The nd steady, see the report.", "deletion across runs")
        call docx_restore(d, d%parts(1)%name, before, st)
        call check(st%ok() .and. docx_para_text(d, k) == "The field is very strong and steady, see the report.", &
            "undo by the earlier part text")
        call docx_insert(d, edit_place_t(k, first, 3), achar(9), st)
        call check(st%ok() .and. d%runs(first + 1)%kind == RUN_TAB .and. d%runs(first)%text == "The", &
            "a typed tab becomes a tab")
        call docx_delete(d, edit_place_t(k, first, 3), edit_place_t(k, first + 1, 1), st)
        call check(st%ok() .and. docx_para_text(d, k) == "The field is very strong and steady, see the report.", &
            "a tab deleted")
        call docx_split(d, edit_place_t(k, first + 1, 5), st)
        body = docx_body_paras(d)
        call check(st%ok() .and. size(body) == n + 1, "Enter adds a paragraph")
        call check(docx_para_text(d, body(2)) == "The field is very " .and. &
            docx_para_text(d, body(3)) == "strong and steady, see the report.", "the paragraph split at the place")
        call check(d%runs(d%paras(body(3))%first_run)%rp%bold == 1, "the second half keeps its formatting")
        call docx_delete(d, edit_place_t(body(2), d%paras(body(2))%first_run + 1, 5), &
            edit_place_t(body(3), 0, 0), st)
        body = docx_body_paras(d)
        call check(st%ok() .and. size(body) == n .and. docx_para_text(d, body(2)) == &
            "The field is very strong and steady, see the report.", "deleting the paragraph mark joins paragraphs")
        call docx_split(d, edit_place_t(h1, d%paras(h1)%first_run, 18), st)
        body = docx_body_paras(d)
        call check(st%ok() .and. docx_para_text(d, body(2)) == "" .and. d%paras(body(2))%n_runs == 0, &
            "Enter at a paragraph's end gives an empty paragraph")
        call docx_insert(d, edit_place_t(body(2), 0, 0), "Summary", st)
        call check(st%ok() .and. docx_para_text(d, body(2)) == "Summary" .and. &
            d%runs(d%paras(body(2))%first_run)%rp%size == 32, "typing into an empty paragraph in its style")
        ! "ü" is two bytes; places inside it mean the place before it
        call docx_insert(d, edit_place_t(body(2), 0, 0), "Grüße ", st)
        call docx_delete(d, edit_place_t(body(2), d%paras(body(2))%first_run, 3), &
            edit_place_t(body(2), d%paras(body(2))%first_run, 6), st)
        call check(st%ok() .and. docx_para_text(d, body(2)) == "Gre Summary", &
            "an edit never splits a UTF-8 character")
        call docx_delete(d, edit_place_t(body(2), d%paras(body(2))%first_run, 0), &
            edit_place_t(body(2), d%paras(body(2))%first_run, 4), st)
        call docx_save(d, dir // "/typed.docx", st)
        call check(st%ok(), "the edited document saves")
        call docx_open_file(dir // "/typed.docx", e, st)
        body = docx_body_paras(e)
        call check(st%ok() .and. docx_para_text(e, body(2)) == "Summary" .and. &
            docx_para_text(e, body(3)) == "The field is very strong and steady, see the report.", &
            "the saved document reads back with its edits")
        if (run("command -v soffice > /dev/null")) &
            call check(run("cd " // dir // " && soffice --headless --convert-to txt typed.docx > /dev/null 2>&1 " // &
                "&& grep -q 'Summary' typed.txt && grep -q 'very strong' typed.txt"), &
                "LibreOffice opens the edited document and sees the edits")
    end subroutine check_edit

    subroutine check_editable()
        !! The sample edited only through the format-independent interface,
        !! saved and read again.
        class(editable_t), allocatable :: d
        type(docx_t) :: w, e
        type(status_t) :: st
        integer, allocatable :: body(:)
        integer :: k, first
        character(len=:), allocatable :: name, text
        call docx_open(sample(), w, st)
        allocate (d, source=w)
        body = doc_body_paras(d)
        k = body(2)
        first = d%paras(k)%first_run
        call d%insert(edit_place_t(k, first, 0), "Now ", st)
        call check(st%ok() .and. doc_para_text(d, k) == "Now The field is strong and steady, see the report.", &
            "typing through the interface")
        call d%format(doc_place_at(d, k, 0), doc_place_at(d, k, 3), PROP_BOLD, "on", st)
        call check(st%ok() .and. d%runs(d%paras(k)%first_run)%rp%bold == 1, "bold through the interface")
        call d%format(doc_place_at(d, k, 0), doc_place_at(d, k, 3), PROP_SIZE, "14", st)
        call check(st%ok() .and. d%runs(d%paras(k)%first_run)%rp%size == 28, "a size in points")
        call d%para_prop(k, PARA_ALIGN, "justify", st)
        call check(st%ok() .and. d%paras(k)%pp%align == ALIGN_BOTH, "justified through the interface")
        call d%para_prop(k, PARA_INDENT_FIRST, "-18", st)
        call d%para_prop(k, PARA_INDENT_LEFT, "36", st)
        call check(st%ok() .and. d%paras(k)%pp%ind_left == 720 .and. d%paras(k)%pp%ind_first == -360, &
            "a hanging indent kept when the left indent changes")
        call d%para_prop(k, PARA_SPACE_AFTER, "6", st)
        call check(st%ok() .and. d%paras(k)%pp%space_after == 120 .and. d%paras(k)%pp%ind_left == 720, &
            "spacing set, the indent kept")
        call d%para_style(k, "heading 1", st)
        call check(st%ok() .and. d%paras(k)%level == 0, "a paragraph style by the name Word shows")
        call d%para_style(k, "Heading 4", st)
        call d%part_text(1, name, text)
        call check(st%ok() .and. index(text, 'w:val="Heading4"') > 0, "a built-in style not defined yet by its id")
        call d%part_text(1, name, text)
        call check(d%part_count() >= 1 .and. name == "word/document.xml" .and. index(text, ">Now<") > 0, &
            "the parts for undo")
        call d%save(dir // "/editable.docx", st)
        call docx_open_file(dir // "/editable.docx", e, st)
        body = doc_body_paras(e)
        call check(st%ok() .and. doc_para_text(e, body(2)) == doc_para_text(d, k) .and. &
            doc_diff(d, e) == "", "the saved document reads as edited")
    end subroutine check_editable

    subroutine check_inner_edits()
        !! A word typed, made bold, split after and joined again in a table
        !! cell, a note and a header whose paragraph starts with a picture;
        !! the saved file reads back as edited.
        use fortdoc, only: doc_add_table, BLOCK_TABLE, RUN_IMAGE
        type(document_t) :: m
        type(docx_t) :: w
        class(editable_t), allocatable :: d
        type(status_t) :: st
        integer :: p, r, t, n, h
        integer, allocatable :: blocks(:)
        allocate (m%body(0), m%sections(1))
        m%default_rp%size = 24
        m%default_rp%font = "Calibri"
        p = doc_add_para(m, pprops_t(), rprops_t())
        r = doc_add_run(m, RUN_TEXT, "body", rprops_t())
        n = doc_add_note(m, .false.)
        r = doc_add_run(m, RUN_TEXT, "1", rprops_t(valign=1))
        m%runs(r)%note = n
        m%paras(p)%n_runs = 2
        call doc_add_block(m, BLOCK_PARA, p, m%body)
        call text_para(m, "note text", blocks)
        m%notes(n)%blocks = blocks
        t = doc_add_table(m)
        m%tables(t)%grid = [2880]
        deallocate (m%tables(t)%rows)
        allocate (m%tables(t)%rows(1))
        allocate (m%tables(t)%rows(1)%cells(1))
        m%tables(t)%rows(1)%cells(1)%width = 2880
        call text_para(m, "cell text", blocks)
        call text_para(m, "more", blocks)
        m%tables(t)%rows(1)%cells(1)%blocks = blocks
        call doc_add_block(m, BLOCK_TABLE, t, m%body)
        ! the header's paragraph: a picture, then its text
        h = doc_add_para(m, pprops_t(), rprops_t())
        r = doc_add_run(m, RUN_IMAGE, "", rprops_t())
        m%runs(r)%image = "media/logo.png"
        m%runs(r)%cx = 914400
        m%runs(r)%cy = 457200
        r = doc_add_run(m, RUN_TEXT, "Head text", rprops_t())
        m%paras(h)%n_runs = 2
        blocks = [integer ::]
        call doc_add_block(m, BLOCK_PARA, h, blocks)
        m%sections(1)%header_blocks = blocks
        call docx_write(m, dir // "/inner.docx", st)
        call docx_open_file(dir // "/inner.docx", w, st)
        call check(st%ok(), "a document with a table, a note and a header")
        allocate (d, source=w)
        call edit_in(d, "cell text", "cell Zqx text")
        call edit_in(d, "note text", "note Zqx text")
        call edit_in(d, "Head text", "Head Zqx text")
    end subroutine check_inner_edits

    subroutine text_para(m, text, list)
        !! A paragraph of `text` added to `list` ("more" adds to it, other
        !! texts start it anew).
        type(document_t), intent(inout) :: m
        character(*), intent(in) :: text
        integer, allocatable, intent(inout) :: list(:)
        integer :: q, j
        if (text /= "more") list = [integer ::]
        q = doc_add_para(m, pprops_t(), rprops_t())
        j = doc_add_run(m, RUN_TEXT, text, rprops_t())
        m%paras(q)%n_runs = 1
        call doc_add_block(m, BLOCK_PARA, q, list)
    end subroutine text_para

    subroutine edit_in(doc, text, expect)
        !! "Zqx " typed after the first word of the paragraph with `text`,
        !! made bold, the paragraph split after it and joined again, saved.
        class(editable_t), intent(inout) :: doc
        character(*), intent(in) :: text, expect
        class(editable_t), allocatable :: back
        type(docx_t) :: b
        type(status_t) :: st
        integer :: q, k, at
        q = 0
        do k = 1, doc%n_paras
            if (doc_para_text(doc, k) == text) q = k
        end do
        at = index(text, " ")
        call doc%insert(doc_place_at(doc, q, at), "Zqx ", st)
        call doc%format(doc_place_at(doc, q, at), doc_place_at(doc, q, at + 4), PROP_BOLD, "on", st)
        call doc%split(doc_place_at(doc, q, at + 4), st)
        call check(st%ok() .and. doc_para_text(doc, q) == expect(:at + 4), "split in the " // text)
        call doc%delete(doc_place_at(doc, q, at + 4), edit_place_t(next_para(doc, q, expect(at + 5:)), 0, 0), st)
        call check(st%ok() .and. doc_para_text(doc, q) == expect, "typed, bold, split and joined in the " // &
            text // ": " // doc_para_text(doc, q))
        call doc%save(dir // "/inner_edited.docx", st)
        call docx_open_file(dir // "/inner_edited.docx", b, st)
        allocate (back, source=b)
        call check(st%ok() .and. doc_diff(doc, back) == "", "the edit in the " // text // " saved: " // &
            doc_diff(doc, back))
    end subroutine edit_in

    integer function next_para(doc, q, rest) result(nx)
        !! The paragraph the split made: the one other than q with the
        !! rest of the text.
        class(editable_t), intent(in) :: doc
        integer, intent(in) :: q
        character(*), intent(in) :: rest
        integer :: k
        nx = 0
        do k = 1, doc%n_paras
            if (k /= q .and. doc_para_text(doc, k) == rest) nx = k
        end do
    end function next_para


    subroutine check_written()
        !! The sample written as a new Word document reads back as the same
        !! model, and LibreOffice opens it.
        type(docx_t) :: d, e
        type(status_t) :: st
        character(len=:), allocatable :: diff
        call docx_open(sample(), d, st)
        call docx_write(d, dir // "/written.docx", st)
        call check(st%ok(), "the model is written as a Word document")
        call docx_open_file(dir // "/written.docx", e, st)
        diff = "not read"
        if (st%ok()) diff = doc_diff(d, e)
        call check(diff == "", "the written Word document reads back as the same model: " // diff)
        if (run("command -v soffice > /dev/null")) &
            call check(run("cd " // dir // " && soffice --headless --convert-to txt written.docx > /dev/null 2>&1 " // &
                "&& grep -q 'Coil design review' written.txt"), "LibreOffice opens the written Word document")
        call check_column_before()
        call check_notes_written()
        call check_levels_written()
        call check_formatting_written()
        call check_changes_written()
        call check_drawing_ids()
    end subroutine check_written

    subroutine check_formatting_written()
        !! Character, paragraph and cell formatting, links to an address and
        !! to a bookmark (also in a header), a white highlight, a comment over
        !! two paragraphs, one inside it, one on no text and one at the end of
        !! a paragraph, and a first-page header written and read back the same.
        use fortdoc, only: doc_add_table, BLOCK_TABLE, TAB_RIGHT, EDGE_BOTTOM, border_t, BORDER_SINGLE, &
            CELL_CENTER, comment_t
        type(document_t) :: m
        type(docx_t) :: e
        type(status_t) :: st
        integer :: p, q, q2, r, t, h, web
        integer, allocatable :: blocks(:)
        allocate (m%body(0), m%sections(1))
        m%default_rp%size = 24
        m%default_rp%font = "Calibri"
        m%default_rp%lang = "en-US"
        p = doc_add_para(m, pprops_t(), rprops_t())
        m%paras(p)%pp%n_tabs = 1
        m%paras(p)%pp%tab_pos(1) = 4320
        m%paras(p)%pp%tab_kind(1) = TAB_RIGHT
        m%paras(p)%pp%tab_leader(1) = iachar(".")
        m%paras(p)%pp%border(EDGE_BOTTOM) = border_t(style=BORDER_SINGLE, size=8, color=255)
        r = doc_add_run(m, RUN_TEXT, "Gesperrt " // char(228) // char(184) // char(173), &
            rprops_t(spacing=20, scale=90, kern=16, lang="de-AT", font_ea="SimSun", font_cs="Arial"))
        r = doc_add_run(m, RUN_TEXT, "web", rprops_t(highlight=int(z'FFFFFF')))
        web = r
        m%runs(r)%link = "https://example.org/a?b=1&c=2"
        r = doc_add_run(m, RUN_TEXT, "mark", rprops_t())
        m%runs(r)%link = "#_Toc1"
        m%runs(r)%comment = 1
        m%paras(p)%n_runs = 3
        call doc_add_block(m, BLOCK_PARA, p, m%body)
        q = doc_add_para(m, pprops_t(), rprops_t())
        r = doc_add_run(m, RUN_TEXT, "noted", rprops_t())
        m%runs(r)%comment = 1
        r = doc_add_run(m, RUN_TEXT, " after", rprops_t())
        q2 = r
        m%paras(q)%n_runs = 2
        call doc_add_block(m, BLOCK_PARA, q, m%body)
        t = doc_add_table(m)
        m%tables(t)%grid = [2880]
        deallocate (m%tables(t)%rows)
        allocate (m%tables(t)%rows(1))
        allocate (m%tables(t)%rows(1)%cells(1))
        m%tables(t)%rows(1)%cells(1)%width = 2880
        m%tables(t)%rows(1)%cells(1)%tc%valign = CELL_CENTER
        m%tables(t)%rows(1)%cells(1)%tc%margin = [0, 57, 0, 57]
        h = doc_add_para(m, pprops_t(), rprops_t())
        r = doc_add_run(m, RUN_TEXT, "cell", rprops_t())
        m%paras(h)%n_runs = 1
        allocate (blocks(0))
        call doc_add_block(m, BLOCK_PARA, h, blocks)
        m%tables(t)%rows(1)%cells(1)%blocks = blocks
        call doc_add_block(m, BLOCK_TABLE, t, m%body)
        h = doc_add_para(m, pprops_t(), rprops_t())
        r = doc_add_run(m, RUN_TEXT, "first", rprops_t())
        m%runs(r)%link = "https://example.org/"
        m%paras(h)%n_runs = 1
        blocks = [integer ::]
        call doc_add_block(m, BLOCK_PARA, h, blocks)
        m%sections(1)%first_header_blocks = blocks
        m%sections(1)%title_page = .true.
        allocate (m%comments(4))
        m%n_comments = 4
        m%comments(1) = comment_t(id=1, author="A. Reviewer")
        h = doc_add_para(m, pprops_t(), rprops_t())
        r = doc_add_run(m, RUN_TEXT, "why?", rprops_t())
        m%paras(h)%n_runs = 1
        blocks = [integer ::]
        call doc_add_block(m, BLOCK_PARA, h, blocks)
        m%comments(1)%blocks = blocks
        ! a comment on no text, before " after"
        m%comments(4) = comment_t(id=4, author="B. Reader", run=q2)
        h = doc_add_para(m, pprops_t(), rprops_t())
        r = doc_add_run(m, RUN_TEXT, "here", rprops_t())
        m%paras(h)%n_runs = 1
        blocks = [integer ::]
        call doc_add_block(m, BLOCK_PARA, h, blocks)
        m%comments(4)%blocks = blocks
        ! one on "mark" inside comment 1, and one at the end of the first
        ! paragraph
        m%comments(2) = comment_t(id=2, author="C", run=web + 1, last=web + 1, blocks=blocks)
        m%comments(3) = comment_t(id=3, author="D", run=q2 - 1, para=p, blocks=blocks)
        call docx_write(m, dir // "/formatting.docx", st)
        call docx_open_file(dir // "/formatting.docx", e, st)
        call check(st%ok() .and. doc_diff(m, e) == "", "formatting, links, comments and a first-page header " // &
            "written and read back: " // doc_diff(m, e))
        if (e%n_comments == 4) call check(e%comments(3)%para == 1 .and. e%comments(3)%last < e%comments(3)%run, &
            "a comment on no text at the end of a paragraph")
    end subroutine check_formatting_written

    subroutine check_changes_written()
        !! Tracked insertions and deletions of text, of an equation and of a
        !! paragraph mark, a link on an equation, and a section that ends
        !! with a table, written and read back the same.
        use fortdoc, only: doc_add_table, BLOCK_TABLE, CHANGE_INSERT, CHANGE_DELETE, RUN_MATH, section_t
        use fortmath_tex, only: latex_math_parse
        type(document_t) :: m
        type(docx_t) :: e
        type(status_t) :: st
        integer :: p, r, t, h, head
        integer, allocatable :: blocks(:)
        allocate (m%body(0), m%sections(2))
        m%default_rp%size = 24
        m%default_rp%font = "Calibri"
        p = doc_add_para(m, pprops_t(), rprops_t())
        r = doc_add_run(m, RUN_TEXT, "kept ", rprops_t())
        r = doc_add_run(m, RUN_TEXT, "new", rprops_t())
        m%runs(r)%change = CHANGE_INSERT
        m%runs(r)%author = "A"
        r = doc_add_run(m, RUN_TEXT, " gone", rprops_t())
        m%runs(r)%change = CHANGE_DELETE
        m%runs(r)%author = "B"
        call latex_math_parse("x^2", m%math, head)
        r = doc_add_run(m, RUN_MATH, "x2", rprops_t())
        m%runs(r)%math = head
        m%runs(r)%change = CHANGE_DELETE
        m%runs(r)%author = "B"
        r = doc_add_run(m, RUN_MATH, "x2", rprops_t())
        m%runs(r)%math = head
        m%runs(r)%link = "https://example.org/"
        m%paras(p)%n_runs = 5
        m%paras(p)%mark_change = CHANGE_INSERT
        call doc_add_block(m, BLOCK_PARA, p, m%body)
        ! a table that ends the first section
        t = doc_add_table(m)
        m%tables(t)%grid = [2880]
        deallocate (m%tables(t)%rows)
        allocate (m%tables(t)%rows(1))
        allocate (m%tables(t)%rows(1)%cells(1))
        m%tables(t)%rows(1)%cells(1)%width = 2880
        h = doc_add_para(m, pprops_t(), rprops_t())
        r = doc_add_run(m, RUN_TEXT, "cell", rprops_t())
        m%paras(h)%n_runs = 1
        allocate (blocks(0))
        call doc_add_block(m, BLOCK_PARA, h, blocks)
        m%tables(t)%rows(1)%cells(1)%blocks = blocks
        call doc_add_block(m, BLOCK_TABLE, t, m%body)
        m%sections(1)%last_block = 2
        m%sections(2)%start = "nextPage"
        m%sections(2)%top = 2880
        h = doc_add_para(m, pprops_t(), rprops_t())
        r = doc_add_run(m, RUN_TEXT, "next", rprops_t())
        m%paras(h)%n_runs = 1
        call doc_add_block(m, BLOCK_PARA, h, m%body)
        call docx_write(m, dir // "/changes.docx", st)
        call docx_open_file(dir // "/changes.docx", e, st)
        call check(st%ok() .and. doc_diff(m, e) == "", "tracked changes, an equation's link and a section " // &
            "ending with a table written and read back: " // doc_diff(m, e))
    end subroutine check_changes_written

    subroutine check_drawing_ids()
        !! A text box that holds a picture: each drawing has its own number,
        !! which Word needs to open the file.
        use fortdoc, only: RUN_BOX, RUN_IMAGE
        type(document_t) :: m
        type(docx_t) :: e
        type(status_t) :: st
        integer :: p, r, q, k, at, n
        integer, allocatable :: blocks(:), ids(:)
        character(len=:), allocatable :: name, xml
        allocate (m%body(0), m%sections(1))
        p = doc_add_para(m, pprops_t(), rprops_t())
        r = doc_add_run(m, RUN_BOX, "", rprops_t())
        m%runs(r)%cx = 914400
        m%runs(r)%cy = 914400
        m%paras(p)%n_runs = 1
        call doc_add_block(m, BLOCK_PARA, p, m%body)
        q = doc_add_para(m, pprops_t(), rprops_t())
        k = doc_add_run(m, RUN_IMAGE, "", rprops_t())
        m%runs(k)%image = "media/none.png"
        m%runs(k)%cx = 12700
        m%runs(k)%cy = 12700
        m%paras(q)%n_runs = 1
        allocate (blocks(0))
        call doc_add_block(m, BLOCK_PARA, q, blocks)
        m%runs(r)%blocks = blocks
        call docx_write(m, dir // "/box.docx", st)
        call docx_open_file(dir // "/box.docx", e, st)
        xml = ""
        do k = 1, e%n_parts
            call e%part_text(k, name, xml)
            if (name == "word/document.xml") exit
        end do
        allocate (ids(0))
        at = index(xml, '<wp:docPr id="')
        do while (at > 0)
            xml = xml(at + 14:)
            read (xml(:index(xml, '"') - 1), *) n
            ids = [ids, n]
            at = index(xml, '<wp:docPr id="')
        end do
        call check(size(ids) == 2, "two drawings")
        if (size(ids) == 2) call check(ids(1) /= ids(2), "a text box and its picture with numbers of their own")
    end subroutine check_drawing_ids

    subroutine check_levels_written()
        !! A two-level list written with Word's counting: one instance where
        !! the numbers go on as Word counts, labels and levels as they were.
        character(len=4), parameter :: LABELS(6) = [character(len=4) :: "1.", "a)", "b)", "2.", "a)", "c)"]
        integer, parameter :: LEVELS(6) = [0, 1, 1, 0, 1, 1]
        type(document_t) :: m
        type(docx_t) :: e
        type(status_t) :: st
        integer :: p, r, k
        character(len=:), allocatable :: text
        allocate (m%body(0), m%sections(1))
        m%default_rp%size = 24
        m%default_rp%font = "Calibri"
        do k = 1, size(LABELS)
            p = doc_add_para(m, pprops_t(ind_left=720 * (LEVELS(k) + 1), ind_first=-360, ilvl=LEVELS(k)), rprops_t())
            m%paras(p)%label = trim(LABELS(k))
            m%paras(p)%list = 1
            r = doc_add_run(m, RUN_TEXT, "item", rprops_t())
            m%paras(p)%n_runs = 1
            call doc_add_block(m, BLOCK_PARA, p, m%body)
        end do
        ! the last label skips b): its level starts anew there
        m%paras(6)%label = "c)"
        call docx_write(m, dir // "/levels.docx", st)
        call docx_open_file(dir // "/levels.docx", e, st)
        call check(st%ok() .and. doc_diff(m, e) == "" .and. all(e%paras(1:6)%pp%ilvl == LEVELS), &
            "a two-level list written with its labels and levels: " // doc_diff(m, e))
        call package_part(e%pkg, "word/numbering.xml", text, st)
        call check(count_text(text, "<w:abstractNum ") == 1 .and. count_text(text, "<w:num ") == 2, &
            "one list, a second instance only where Word would count otherwise")
    end subroutine check_levels_written

    integer function count_text(s, what) result(n)
        character(*), intent(in) :: s, what
        integer :: k, j
        n = 0
        k = 1
        do
            j = index(s(k:), what)
            if (j == 0) return
            n = n + 1
            k = k + j + len(what) - 1
        end do
    end function count_text

    subroutine check_notes_written()
        !! Roman footnote numbers and a note with its own mark come back.
        type(document_t) :: m
        type(docx_t) :: e
        type(status_t) :: st
        integer :: p, r, n, k
        character(len=4), parameter :: MARKS(3) = [character(len=4) :: "i", "*", ""]
        allocate (m%body(0), m%sections(1))
        m%default_rp%size = 24
        m%default_rp%font = "Calibri"
        m%footnote_format = "lowerRoman"
        p = doc_add_para(m, pprops_t(), rprops_t())
        r = doc_add_run(m, RUN_TEXT, "text", rprops_t())
        do k = 1, 3
            n = doc_add_note(m, .false.)
            r = doc_add_run(m, RUN_TEXT, trim(MARKS(k)), rprops_t(valign=1))
            m%runs(r)%note = n
        end do
        m%paras(p)%n_runs = 4
        call doc_add_block(m, BLOCK_PARA, p, m%body)
        call docx_write(m, dir // "/notes.docx", st)
        call docx_open_file(dir // "/notes.docx", e, st)
        call check(st%ok() .and. count(e%runs(1:e%n_runs)%note > 0) == 3, "every note keeps its citation run")
        call check(st%ok() .and. doc_diff(m, e) == "" .and. e%footnote_format == "lowerRoman", &
            "Roman footnote numbers and notes' own marks, one empty: " // doc_diff(m, e))
        ! a picture whose bytes the model cannot give keeps its place
        r = doc_add_run(m, RUN_IMAGE, "", rprops_t())
        m%runs(r)%image = "Pictures/missing.png"
        m%runs(r)%cx = 914400
        m%runs(r)%cy = 914400
        m%paras(p)%n_runs = 5
        call docx_write(m, dir // "/missing.docx", st)
        call docx_open_file(dir // "/missing.docx", e, st)
        call check(st%ok() .and. doc_diff(m, e) == "", "a missing picture keeps its frame")
    end subroutine check_notes_written

    subroutine check_column_before()
        !! A column break before a paragraph (OpenDocument's) is written as
        !! one at its start, which compares equal.
        type(document_t) :: m
        type(docx_t) :: e
        type(status_t) :: st
        integer :: p, r, k
        allocate (m%body(0), m%sections(1))
        m%default_rp%size = 24
        m%default_rp%font = "Calibri"
        do k = 1, 2
            p = doc_add_para(m, pprops_t(), rprops_t())
            r = doc_add_run(m, RUN_TEXT, "part", rprops_t())
            m%paras(p)%n_runs = 1
            call doc_add_block(m, BLOCK_PARA, p, m%body)
        end do
        m%paras(2)%pp%column_break_before = 1
        call docx_write(m, dir // "/column.docx", st)
        call docx_open_file(dir // "/column.docx", e, st)
        call check(st%ok() .and. doc_diff(m, e) == "", "a column break before a paragraph written: " // doc_diff(m, e))
        m%default_rp%font = ""
        call docx_write(m, dir // "/nofont.docx", st)
        call docx_open_file(dir // "/nofont.docx", e, st)
        call check(st%ok() .and. trim(e%runs(e%paras(1)%first_run)%rp%font) == "Calibri", &
            "text in no named font is Calibri, as layout draws it")
    end subroutine check_column_before

    subroutine check_format()
        !! Bold on part of a run splits it, italic on a whole run keeps it with
        !! its properties in schema order, a paragraph style set and removed,
        !! alignment and indents set in schema order, a page break typed,
        !! paragraphs bulleted, numbered and taken out of their list, a table
        !! inserted.
        type(docx_t) :: d
        type(status_t) :: st
        integer, allocatable :: body(:)
        integer :: k, first, n_tables
        call docx_open(sample(), d, st)
        body = docx_body_paras(d)
        k = body(2)
        first = d%paras(k)%first_run
        call docx_format(d, edit_place_t(k, first, 4), edit_place_t(k, first, 9), "b", "", st)
        call check(st%ok() .and. docx_para_text(d, k) == "The field is strong and steady, see the report.", &
            "formatting keeps the text")
        call check(d%runs(first)%text == "The " .and. d%runs(first)%rp%bold /= 1 .and. &
            d%runs(first + 1)%text == "field" .and. d%runs(first + 1)%rp%bold == 1 .and. &
            d%runs(first + 2)%text == " is " .and. d%runs(first + 2)%rp%bold /= 1, &
            "bold on part of a run splits it")
        call docx_format(d, edit_place_t(k, first + 3, 0), edit_place_t(k, first + 3, 6), "i", "", st)
        call check(d%runs(first + 3)%text == "strong" .and. d%runs(first + 3)%rp%bold == 1 .and. &
            d%runs(first + 3)%rp%italic == 1, "italic added to a bold run")
        call check(index(d%parts(1)%xml%text, "<w:rPr><w:b/><w:i/></w:rPr><w:t>strong") > 0 .or. &
            index(d%parts(1)%xml%text, '<w:rPr><w:b/><w:i/></w:rPr><w:t xml:space="preserve">strong') > 0, &
            "run properties in schema order")
        call docx_format(d, edit_place_t(k, first + 3, 0), edit_place_t(k, first + 3, 6), "b", "0", st)
        call check(d%runs(first + 3)%rp%bold == 0, "bold switched off")
        call docx_format(d, edit_place_t(k, first + 3, 0), edit_place_t(k, first + 3, 6), "rFonts", "Arial", st)
        call docx_format(d, edit_place_t(k, first + 3, 0), edit_place_t(k, first + 3, 6), "color", "FF0000", st)
        call docx_format(d, edit_place_t(k, first + 3, 0), edit_place_t(k, first + 3, 6), "highlight", "yellow", st)
        call check(trim(d%runs(first + 3)%rp%font) == "Arial" .and. d%runs(first + 3)%rp%color == int(z'FF0000') &
            .and. d%runs(first + 3)%rp%highlight == int(z'FFFF00'), "font family, colour and highlight set")
        call check(docx_next_style(d, "Heading1") == "Normal" .and. docx_next_style(d, "Heading2") == "Heading2", &
            "Enter after a heading 1 begins Normal text (w:next), after a style without w:next the same style")
        call docx_para_style(d, k, "Heading1", st)
        call check(st%ok() .and. d%paras(k)%level == 0, "a paragraph style set")
        call docx_para_style(d, k, "", st)
        call check(st%ok() .and. d%paras(k)%level == -1, "the paragraph style removed")
        call docx_para_prop(d, k, "ind", "left=720 hanging=360", st)
        call docx_para_prop(d, k, "jc", "val=center", st)
        call check(st%ok() .and. d%paras(k)%pp%align == ALIGN_CENTER .and. d%paras(k)%pp%ind_left == 720 .and. &
            d%paras(k)%pp%ind_first == -360, "alignment and indents set")
        call check(index(d%parts(1)%xml%text, '<w:ind w:left="720" w:hanging="360"/><w:jc w:val="center"/>') > 0, &
            "paragraph properties in schema order")
        call docx_para_prop(d, k, "jc", "", st)
        call check(st%ok() .and. d%paras(k)%pp%align /= ALIGN_CENTER, "alignment removed")
        call docx_list(d, k, k + 1, "bullet", st)
        call check(st%ok() .and. len(d%paras(k)%label) > 0 .and. d%paras(k)%label == d%paras(k + 1)%label, &
            "two paragraphs bulleted")
        call docx_list(d, k, k, "number", st)
        call check(st%ok() .and. d%paras(k)%label == "1.", "a paragraph numbered")
        call docx_list(d, k, k + 1, "", st)
        call check(st%ok() .and. len(d%paras(k)%label) == 0 .and. len(d%paras(k + 1)%label) == 0, &
            "paragraphs out of their list")
        n_tables = d%n_tables
        call docx_insert_table(d, k, 2, 3, st)
        call check(st%ok() .and. d%n_tables == n_tables + 1, "a table inserted")
        if (d%n_tables == n_tables + 1) call check(size(d%tables(n_tables + 1)%rows) == 2 .and. &
            size(d%tables(n_tables + 1)%rows(1)%cells) == 3, "of 2 rows and 3 columns")
        ! A4 across, the margins kept; then 1 inch margins, the size kept
        call d%page_setup(841.9, 595.3, [-1.0, -1.0, -1.0, -1.0], st)
        call check(st%ok() .and. size(d%sections) > 0, "the pages set up")
        if (size(d%sections) > 0) then
            associate (sec => d%sections(size(d%sections)))
                call check(sec%page_w == 16838 .and. sec%page_h == 11906, "A4 landscape: 16838 by 11906 twips")
            end associate
        end if
        call check(index(d%parts(1)%xml%text, 'w:orient="landscape"') > 0, "marked landscape")
        call d%page_setup(-1.0, -1.0, [72.0, 72.0, 72.0, 72.0], st)
        if (size(d%sections) > 0) then
            associate (sec => d%sections(size(d%sections)))
                call check(st%ok() .and. sec%page_w == 16838 .and. sec%top == 1440 .and. sec%left == 1440 .and. &
                    sec%bottom == 1440 .and. sec%right == 1440, "1 inch margins on the same page")
            end associate
        end if
        call docx_insert(d, edit_place_t(k, first, 0), "a" // achar(12) // "b", st)
        call check(st%ok() .and. any(d%runs(d%paras(k)%first_run:d%paras(k)%first_run + d%paras(k)%n_runs - 1)%kind &
            == RUN_PAGE_BREAK), "a page break typed")
        call docx_save(d, dir // "/formatted.docx", st)
        if (run("command -v soffice > /dev/null")) &
            call check(run("cd " // dir // " && soffice --headless --convert-to txt formatted.docx > /dev/null " // &
                "2>&1 && grep -q 'The field is strong' formatted.txt"), "LibreOffice opens the formatted document")
    end subroutine check_format

    subroutine check_page_setup_defaults()
        !! A section that leaves its page to the defaults (A4, 1 inch margins)
        !! turned across: the margins it never wrote stay 1 inch.
        type(package_t) :: pkg
        type(docx_t) :: d
        type(status_t) :: st
        character(len=:), allocatable :: text
        integer :: a, b
        call package_open(sample(), pkg, st)
        call package_part(pkg, "word/document.xml", text, st)
        a = index(text, "<w:sectPr")
        b = index(text, "</w:sectPr>", back=.true.)
        if (a == 0 .or. b == 0) return
        call package_replace(pkg, "word/document.xml", text(1:a - 1) // "<w:sectPr/>" // text(b + 11:))
        call package_save(pkg, dir // "/bare_section.docx", st)
        call docx_open_file(dir // "/bare_section.docx", d, st)
        call check(st%ok(), "a document with a bare section opens")
        call d%page_setup(841.9, 595.3, [-1.0, -1.0, -1.0, -1.0], st)
        call check(st%ok() .and. size(d%sections) > 0, "its pages set up")
        if (size(d%sections) > 0) then
            associate (sec => d%sections(size(d%sections)))
                call check(sec%page_w == 16838 .and. sec%left == 1440 .and. sec%top == 1440, &
                    "turned across with the default margins kept")
            end associate
        end if
    end subroutine check_page_setup_defaults

    subroutine check_track()
        !! Typing and deleting as tracked changes, deleting one's own
        !! insertion, paragraph marks inserted and deleted, and the changes
        !! rejected and accepted.
        type(docx_t) :: d
        type(status_t) :: st
        integer, allocatable :: body(:)
        integer :: k, first, n
        character(*), parameter :: ORIGINAL = "The field is strong and steady, see the report."
        call docx_open(sample(), d, st)
        body = docx_body_paras(d)
        k = body(2)
        n = size(body)
        first = d%paras(k)%first_run
        call docx_insert(d, edit_place_t(k, first + 1, 0), "very ", st, author="Tester")
        call check(st%ok() .and. d%runs(first + 1)%text == "very " .and. d%runs(first + 1)%change == CHANGE_INSERT &
            .and. d%runs(first + 1)%author == "Tester", "typing as a tracked insertion")
        call check(d%runs(first + 2)%text == "strong" .and. d%runs(first + 2)%change == CHANGE_NONE, &
            "the run typed into keeps its text")
        call docx_delete(d, edit_place_t(k, first + 1, 0), edit_place_t(k, first + 1, 5), st, author="Tester")
        call check(st%ok() .and. d%runs(first + 1)%text == "strong", "deleting one's own insertion removes it")
        call docx_delete(d, edit_place_t(k, first, 4), edit_place_t(k, first, 10), st, author="Tester")
        call check(st%ok() .and. d%runs(first)%text == "The " .and. d%runs(first + 1)%text == "field " .and. &
            d%runs(first + 1)%change == CHANGE_DELETE .and. d%runs(first + 2)%text == "is ", &
            "deleting as a tracked deletion")
        call docx_insert(d, edit_place_t(k, first + 1, 2), "x", st)
        call check(.not. st%ok() .and. d%runs(first + 1)%text == "field ", "no typing into a tracked deletion")
        call docx_review(d, .false., 0, 0, st)
        call check(st%ok() .and. docx_para_text(d, k) == ORIGINAL .and. all(d%runs(1:d%n_runs)%change == &
            CHANGE_NONE), "a rejected deletion is text again")
        call docx_delete(d, docx_place_at(d, k, 4), docx_place_at(d, k, 10), st, author="Tester")
        call docx_review(d, .true., k, k, st)
        call check(st%ok() .and. docx_para_text(d, k) == "The is strong and steady, see the report.", &
            "an accepted deletion is gone")
        call docx_split(d, edit_place_t(k, d%paras(k)%first_run, 3), st, author="Tester")
        body = docx_body_paras(d)
        call check(st%ok() .and. size(body) == n + 1 .and. index(d%parts(1)%xml%text, &
            '<w:pPr><w:rPr><w:ins w:id=') > 0, "Enter as a tracked paragraph mark")
        call docx_review(d, .false., 0, 0, st)
        body = docx_body_paras(d)
        call check(st%ok() .and. size(body) == n .and. docx_para_text(d, body(2)) == &
            "The is strong and steady, see the report.", "a rejected paragraph mark joins the paragraphs")
        k = body(2)
        call docx_delete(d, edit_place_t(k, d%paras(k)%first_run + d%paras(k)%n_runs - 1, 1), &
            edit_place_t(body(3), 0, 0), st, author="Tester")
        body = docx_body_paras(d)
        call check(st%ok() .and. size(body) == n, "a tracked deletion of a paragraph mark keeps the paragraphs")
        call docx_review(d, .true., 0, 0, st)
        body = docx_body_paras(d)
        call check(st%ok() .and. size(body) == n - 1 .and. index(docx_para_text(d, body(2)), "report.Name") > 0, &
            "an accepted deletion of a paragraph mark joins the paragraphs")
        call docx_save(d, dir // "/tracked.docx", st)
        if (run("command -v soffice > /dev/null")) &
            call check(run("cd " // dir // " && soffice --headless --convert-to txt tracked.docx > /dev/null " // &
                "2>&1 && grep -q 'report.Name' tracked.txt"), "LibreOffice opens the reviewed document")
    end subroutine check_track

    subroutine check_tables_pictures()
        !! Moving between table cells, a row inserted and deleted, and a
        !! picture inserted as a new media part that the saved file keeps.
        type(docx_t) :: d, e
        type(status_t) :: st
        integer, allocatable :: body(:)
        integer :: k, cell, next, rows, j
        logical :: found
        character(len=:), allocatable :: png
        call docx_open(sample(), d, st)
        cell = 0
        do k = 1, d%n_paras
            if (d%paras(k)%part /= 1) cycle
            if (xml_local(d%parts(1)%xml, d%parts(1)%xml%nodes(d%paras(k)%node)%parent) == "tc") then
                cell = k
                exit
            end if
        end do
        call check(cell > 0, "the sample has a table")
        if (cell == 0) return
        next = docx_next_cell(d, cell, 1)
        call check(next > cell .and. docx_next_cell(d, next, -1) == cell, "Tab and Shift+Tab between cells")
        call check(docx_next_cell(d, cell, -1) == 0, "no cell before the first")
        rows = count_of(d%parts(1)%xml%text, "<w:tr>") + count_of(d%parts(1)%xml%text, "<w:tr ")
        call docx_insert_row(d, cell, .true., st)
        call check(st%ok() .and. count_of(d%parts(1)%xml%text, "<w:tr>") + count_of(d%parts(1)%xml%text, &
            "<w:tr ") == rows + 1, "a row inserted below")
        ! the first cell of the next row (three columns)
        next = docx_next_cell(d, docx_next_cell(d, docx_next_cell(d, cell, 1), 1), 1)
        call check(next > 0 .and. docx_para_text(d, max(next, 1)) == "", "the new row is empty")
        call docx_delete_row(d, next, st)
        call check(st%ok() .and. count_of(d%parts(1)%xml%text, "<w:tr>") + count_of(d%parts(1)%xml%text, &
            "<w:tr ") == rows, "the row deleted")
        call package_part(d%pkg, "word/media/image1.png", png, st)
        body = docx_body_paras(d)
        k = body(2)
        call docx_insert_picture(d, edit_place_t(k, d%paras(k)%first_run, 3), str_bytes(png), "png", &
            914400_int64, 457200_int64, st)
        found = .false.
        do j = d%paras(k)%first_run, d%paras(k)%first_run + d%paras(k)%n_runs - 1
            if (d%runs(j)%kind == RUN_IMAGE) found = d%runs(j)%image == "word/media/picture1.png" .and. &
                d%runs(j)%cx == 914400 .and. d%runs(j)%cy == 457200
        end do
        call check(st%ok() .and. found .and. docx_para_text(d, k) == &
            "The field is strong and steady, see the report.", "a picture inserted in the text")
        call docx_save(d, dir // "/picture.docx", st)
        call docx_open_file(dir // "/picture.docx", e, st)
        found = .false.
        do j = 1, e%n_runs
            if (e%runs(j)%kind == RUN_IMAGE) found = found .or. e%runs(j)%image == "word/media/picture1.png"
        end do
        call check(st%ok() .and. found .and. package_has(e%pkg, "word/media/picture1.png") .and. &
            package_content_type(e%pkg, "word/media/picture1.png") == "image/png", &
            "the saved package holds the new picture")
        if (run("command -v soffice > /dev/null")) &
            call check(run("cd " // dir // " && soffice --headless --convert-to txt picture.docx > /dev/null " // &
                "2>&1 && grep -q 'The field is strong' picture.txt"), "LibreOffice opens the document with the picture")
    end subroutine check_tables_pictures

    integer function count_of(s, what) result(n)
        character(*), intent(in) :: s, what
        integer :: at, k
        n = 0
        k = 1
        do
            at = index(s(k:), what)
            if (at == 0) return
            n = n + 1
            k = k + at
        end do
    end function count_of

    function str_bytes(s) result(b)
        character(*), intent(in) :: s
        integer(int8), allocatable :: b(:)
        integer :: k
        allocate (b(len(s)))
        do k = 1, len(s)
            b(k) = transfer(s(k:k), b(k))
        end do
    end function str_bytes

    subroutine check_binding()
        !! A title control bound to the core properties: typing and deleting
        !! in it change the stored title, which Word shows on opening, and
        !! Enter cannot split the one-paragraph control.
        use fortstd, only: str_to_bytes
        use fortzip, only: zip_writer_t, zip_add, zip_finish
        character(*), parameter :: NSW = 'xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main"'
        character(*), parameter :: CORE = 'http://schemas.openxmlformats.org/package/2006/metadata/core-properties'
        type(zip_writer_t) :: z
        integer(int8), allocatable :: bytes(:)
        type(docx_t) :: d
        type(status_t) :: st
        character(len=:), allocatable :: core_xml
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?>' // &
            '<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">' // &
            '<Default Extension="rels" ContentType="application/vnd.openxmlformats-package.' // &
            'relationships+xml"/><Default Extension="xml" ContentType="application/xml"/>' // &
            '<Override PartName="/word/document.xml" ContentType="application/vnd.' // &
            'openxmlformats-officedocument.wordprocessingml.document.main+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes('<?xml version="1.0"?>' // &
            '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">' // &
            '<Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/' // &
            'relationships/officeDocument" Target="word/document.xml"/></Relationships>'))
        call zip_add(z, "docProps/core.xml", str_to_bytes('<?xml version="1.0"?><cp:coreProperties ' // &
            'xmlns:cp="' // CORE // '" xmlns:dc="http://purl.org/dc/elements/1.1/"><dc:title>Old title' // &
            '</dc:title></cp:coreProperties>'))
        call zip_add(z, "word/document.xml", str_to_bytes('<?xml version="1.0"?><w:document ' // NSW // &
            '><w:body><w:sdt><w:sdtPr><w:alias w:val="Title"/><w:id w:val="1"/><w:dataBinding ' // &
            'w:prefixMappings="xmlns:ns0=''http://purl.org/dc/elements/1.1/'' xmlns:ns1=''' // CORE // &
            '''" w:xpath="/ns1:coreProperties[1]/ns0:title[1]" w:storeItemID=' // &
            '"{6C3C8BC8-F283-45AE-878A-BAB7291924A1}"/><w:text/></w:sdtPr><w:sdtContent><w:p><w:r>' // &
            '<w:t>Old title</w:t></w:r></w:p></w:sdtContent></w:sdt><w:p><w:r><w:t>Body</w:t></w:r></w:p>' // &
            '</w:body></w:document>'))
        call zip_finish(z, bytes)
        call docx_open(bytes, d, st)
        call check(st%ok() .and. docx_para_text(d, 1) == "Old title", "a bound title control")
        call docx_insert(d, edit_place_t(1, d%paras(1)%first_run, 0), "New ", st)
        call package_part(d%pkg, "docProps/core.xml", core_xml, st)
        call check(index(core_xml, "<dc:title>New Old title</dc:title>") > 0, "typing changes the bound title")
        call docx_delete(d, edit_place_t(1, d%paras(1)%first_run, 0), edit_place_t(1, d%paras(1)%first_run, 4), st)
        call package_part(d%pkg, "docProps/core.xml", core_xml, st)
        call check(index(core_xml, "<dc:title>Old title</dc:title>") > 0, "deleting changes it back")
        call docx_split(d, edit_place_t(1, d%paras(1)%first_run, 3), st)
        call check(.not. st%ok() .and. d%n_paras == 2, "Enter cannot split a plain-text control")
        call docx_insert(d, edit_place_t(2, d%paras(2)%first_run, 0), "x", st)
        call package_part(d%pkg, "docProps/core.xml", core_xml, st)
        call check(index(core_xml, "<dc:title>Old title</dc:title>") > 0, "text outside the control leaves the data")
    end subroutine check_binding

    subroutine check_placeholder()
        !! A content control showing its placeholder in the style named
        !! Placeholder Text: text typed into it ends the placeholder, so Word
        !! shows the text instead of the placeholder and in the run's own
        !! formatting; a control without placeholder keeps its run styles.
        use fortstd, only: str_to_bytes
        use fortzip, only: zip_writer_t, zip_add, zip_finish
        character(*), parameter :: NSW = 'xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main"'
        character(*), parameter :: RELS = 'http://schemas.openxmlformats.org/officeDocument/2006/relationships/'
        type(zip_writer_t) :: z
        integer(int8), allocatable :: bytes(:)
        type(docx_t) :: d
        type(status_t) :: st
        character(len=:), allocatable :: xml
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?>' // &
            '<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">' // &
            '<Default Extension="rels" ContentType="application/vnd.openxmlformats-package.' // &
            'relationships+xml"/><Default Extension="xml" ContentType="application/xml"/>' // &
            '<Override PartName="/word/document.xml" ContentType="application/vnd.' // &
            'openxmlformats-officedocument.wordprocessingml.document.main+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes('<?xml version="1.0"?>' // &
            '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">' // &
            '<Relationship Id="rId1" Type="' // RELS // 'officeDocument" Target="word/document.xml"/>' // &
            '</Relationships>'))
        call zip_add(z, "word/_rels/document.xml.rels", str_to_bytes('<?xml version="1.0"?>' // &
            '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">' // &
            '<Relationship Id="rId1" Type="' // RELS // 'styles" Target="styles.xml"/></Relationships>'))
        call zip_add(z, "word/styles.xml", str_to_bytes('<?xml version="1.0"?><w:styles ' // NSW // '>' // &
            '<w:style w:type="character" w:styleId="Platzhaltertext"><w:name w:val="Placeholder Text"/>' // &
            '<w:rPr><w:color w:val="808080"/></w:rPr></w:style>' // &
            '<w:style w:type="character" w:styleId="Strong"><w:name w:val="Strong"/></w:style></w:styles>'))
        call zip_add(z, "word/document.xml", str_to_bytes('<?xml version="1.0"?><w:document ' // NSW // &
            '><w:body><w:p><w:r><w:t xml:space="preserve">Name: </w:t></w:r><w:sdt><w:sdtPr><w:id w:val="1"/>' // &
            '<w:showingPlcHdr/><w:text/></w:sdtPr><w:sdtContent><w:r><w:rPr><w:rStyle w:val="Platzhaltertext"/>' // &
            '</w:rPr><w:t>....</w:t></w:r></w:sdtContent></w:sdt></w:p>' // &
            '<w:p><w:sdt><w:sdtPr><w:id w:val="2"/><w:text/></w:sdtPr><w:sdtContent><w:r><w:rPr>' // &
            '<w:rStyle w:val="Strong"/></w:rPr><w:t>Kept</w:t></w:r></w:sdtContent></w:sdt></w:p>' // &
            '</w:body></w:document>'))
        call zip_finish(z, bytes)
        call docx_open(bytes, d, st)
        call check(st%ok() .and. docx_para_text(d, 1) == "Name: ....", "a control showing its placeholder")
        call docx_insert(d, edit_place_t(1, d%paras(1)%first_run + 1, 1), "Ann", st)
        call package_part(d%pkg, "word/document.xml", xml, st)
        call check(st%ok() .and. docx_para_text(d, 1) == "Name: .Ann...", "text typed into the placeholder")
        call check(index(xml, "showingPlcHdr") == 0, "typing ends the placeholder")
        call check(index(xml, '"Platzhaltertext"') == 0, "the text loses the placeholder style")
        call docx_insert(d, edit_place_t(2, d%paras(2)%first_run, 4), "!", st)
        call package_part(d%pkg, "word/document.xml", xml, st)
        call check(st%ok() .and. index(xml, '<w:rStyle w:val="Strong"/>') > 0, &
            "a control without placeholder keeps its run style")
    end subroutine check_placeholder

    subroutine check_binding_edge()
        !! A deletion that starts at the end of the text before a bound
        !! control, at the control's edge, still writes the control's new
        !! text to its data.
        use fortstd, only: str_to_bytes
        use fortzip, only: zip_writer_t, zip_add, zip_finish
        character(*), parameter :: NSW = 'xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main"'
        character(*), parameter :: CORE = 'http://schemas.openxmlformats.org/package/2006/metadata/core-properties'
        type(zip_writer_t) :: z
        integer(int8), allocatable :: bytes(:)
        type(docx_t) :: d
        type(status_t) :: st
        character(len=:), allocatable :: core_xml
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?>' // &
            '<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">' // &
            '<Default Extension="rels" ContentType="application/vnd.openxmlformats-package.' // &
            'relationships+xml"/><Default Extension="xml" ContentType="application/xml"/>' // &
            '<Override PartName="/word/document.xml" ContentType="application/vnd.' // &
            'openxmlformats-officedocument.wordprocessingml.document.main+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes('<?xml version="1.0"?>' // &
            '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">' // &
            '<Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/' // &
            'relationships/officeDocument" Target="word/document.xml"/></Relationships>'))
        call zip_add(z, "docProps/core.xml", str_to_bytes('<?xml version="1.0"?><cp:coreProperties ' // &
            'xmlns:cp="' // CORE // '"><cp:category>Ann</cp:category></cp:coreProperties>'))
        call zip_add(z, "word/document.xml", str_to_bytes('<?xml version="1.0"?><w:document ' // NSW // &
            '><w:body><w:p><w:r><w:t xml:space="preserve">Name: </w:t></w:r><w:sdt><w:sdtPr><w:id w:val="1"/>' // &
            '<w:dataBinding w:prefixMappings="xmlns:ns1=''' // CORE // '''" w:xpath="/ns1:coreProperties[1]/' // &
            'ns1:category[1]" w:storeItemID="{6C3C8BC8-F283-45AE-878A-BAB7291924A1}"/><w:text/></w:sdtPr>' // &
            '<w:sdtContent><w:r><w:t>Ann</w:t></w:r></w:sdtContent></w:sdt></w:p></w:body></w:document>'))
        call zip_finish(z, bytes)
        call docx_open(bytes, d, st)
        call check(st%ok() .and. docx_para_text(d, 1) == "Name: Ann", "a bound control after text")
        call docx_delete(d, edit_place_t(1, d%paras(1)%first_run, 6), edit_place_t(1, d%paras(1)%first_run + 1, 1), st)
        call package_part(d%pkg, "docProps/core.xml", core_xml, st)
        call check(docx_para_text(d, 1) == "Name: nn", "its first letter deleted")
        call check(index(core_xml, "<cp:category>nn</cp:category>") > 0, &
            "a deletion from the control's edge updates its data: " // core_xml)
    end subroutine check_binding_edge

    subroutine check_bound_copies()
        !! Two controls bound to the same data, the second showing its
        !! placeholder: text typed into the first shows in the second too, as
        !! Word shows it when it opens the document.
        use fortstd, only: str_to_bytes
        use fortzip, only: zip_writer_t, zip_add, zip_finish
        character(*), parameter :: NSW = 'xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main"'
        character(*), parameter :: CORE = 'http://schemas.openxmlformats.org/package/2006/metadata/core-properties'
        character(*), parameter :: BIND = '<w:dataBinding w:prefixMappings="xmlns:ns1=''' // CORE // &
            '''" w:xpath="/ns1:coreProperties[1]/ns1:category[1]" w:storeItemID=' // &
            '"{6C3C8BC8-F283-45AE-878A-BAB7291924A1}"/>'
        type(zip_writer_t) :: z
        integer(int8), allocatable :: bytes(:)
        type(docx_t) :: d
        type(status_t) :: st
        character(len=:), allocatable :: xml
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?>' // &
            '<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">' // &
            '<Default Extension="rels" ContentType="application/vnd.openxmlformats-package.' // &
            'relationships+xml"/><Default Extension="xml" ContentType="application/xml"/>' // &
            '<Override PartName="/word/document.xml" ContentType="application/vnd.' // &
            'openxmlformats-officedocument.wordprocessingml.document.main+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes('<?xml version="1.0"?>' // &
            '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">' // &
            '<Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/' // &
            'relationships/officeDocument" Target="word/document.xml"/></Relationships>'))
        call zip_add(z, "docProps/core.xml", str_to_bytes('<?xml version="1.0"?><cp:coreProperties ' // &
            'xmlns:cp="' // CORE // '"><cp:category></cp:category></cp:coreProperties>'))
        call zip_add(z, "word/document.xml", str_to_bytes('<?xml version="1.0"?><w:document ' // NSW // &
            '><w:body><w:p><w:sdt><w:sdtPr><w:id w:val="1"/>' // BIND // '<w:text/></w:sdtPr>' // &
            '<w:sdtContent><w:r><w:t>A</w:t></w:r></w:sdtContent></w:sdt></w:p>' // &
            '<w:p><w:r><w:t xml:space="preserve">Again: </w:t></w:r><w:sdt><w:sdtPr><w:id w:val="2"/>' // &
            '<w:showingPlcHdr/>' // BIND // '<w:text/></w:sdtPr><w:sdtContent><w:r><w:t>..</w:t></w:r>' // &
            '<w:r><w:t>..</w:t></w:r></w:sdtContent></w:sdt></w:p></w:body></w:document>'))
        call zip_finish(z, bytes)
        call docx_open(bytes, d, st)
        call check(st%ok() .and. docx_para_text(d, 2) == "Again: ....", "two controls bound to the same data")
        call docx_insert(d, edit_place_t(1, d%paras(1)%first_run, 1), "nn", st)
        call package_part(d%pkg, "word/document.xml", xml, st)
        call check(st%ok() .and. docx_para_text(d, 1) == "Ann", "text typed into the first")
        call check(docx_para_text(d, 2) == "Again: Ann", "shows in the second: " // docx_para_text(d, 2))
        call check(index(xml, "showingPlcHdr") == 0, "which no longer shows its placeholder")
        call package_part(d%pkg, "docProps/core.xml", xml, st)
        call check(index(xml, "<cp:category>Ann</cp:category>") > 0, "and the data holds it")
    end subroutine check_bound_copies

    subroutine check_vml_and_breaks()
        !! A paragraph mark deleted as a tracked change, a column break, and a
        !! table floating centred on the margins at 767 twips above the page,
        !! and a VML picture floating at 20 pt from the page's left edge with
        !! square wrapping on its largest side and 9 pt kept free to its left,
        !! and a shape with a gradient from black to white; settings with
        !! automatic hyphenation, one paragraph excluded, a run in de-AT.
        use fortstd, only: str_to_bytes
        use fortzip, only: zip_writer_t, zip_add, zip_finish
        character(*), parameter :: NSW = 'xmlns:w="http://schemas.openxmlformats.org/' // &
            'wordprocessingml/2006/main" xmlns:v="urn:schemas-microsoft-com:vml" ' // &
            'xmlns:w10="urn:schemas-microsoft-com:office:word" ' // &
            'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"'
        character(*), parameter :: RELS = 'http://schemas.openxmlformats.org/officeDocument/2006/' // &
            'relationships/'
        type(zip_writer_t) :: z
        integer(int8), allocatable :: bytes(:)
        type(docx_t) :: d
        type(status_t) :: st
        integer :: j, pic, colbr, box
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?>' // &
            '<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">' // &
            '<Default Extension="rels" ContentType="application/vnd.openxmlformats-package.' // &
            'relationships+xml"/><Default Extension="xml" ContentType="application/xml"/>' // &
            '<Override PartName="/word/document.xml" ContentType="application/vnd.' // &
            'openxmlformats-officedocument.wordprocessingml.document.main+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes('<?xml version="1.0"?>' // &
            '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">' // &
            '<Relationship Id="rId1" Type="' // RELS // 'officeDocument" Target="word/document.xml"/>' // &
            '</Relationships>'))
        call zip_add(z, "word/_rels/document.xml.rels", str_to_bytes('<?xml version="1.0"?>' // &
            '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">' // &
            '<Relationship Id="rId1" Type="' // RELS // 'image" Target="media/a.png"/>' // &
            '<Relationship Id="rId2" Type="' // RELS // 'settings" Target="settings.xml"/>' // &
            '<Relationship Id="rId3" Type="' // RELS // 'chart" Target="charts/chart1.xml"/>' // &
            '<Relationship Id="rId4" Type="' // RELS // 'diagramData" Target="diagrams/data1.xml"/>' // &
            '<Relationship Id="rId5" Type="http://schemas.microsoft.com/office/2007/relationships/' // &
            'diagramDrawing" Target="diagrams/drawing1.xml"/></Relationships>'))
        call zip_add(z, "word/diagrams/data1.xml", str_to_bytes('<?xml version="1.0"?><dgm:dataModel ' // &
            'xmlns:dgm="http://schemas.openxmlformats.org/drawingml/2006/diagram"><dgm:extLst><a:ext ' // &
            'xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main"><dsp:dataModelExt xmlns:dsp=' // &
            '"http://schemas.microsoft.com/office/drawing/2008/diagram" relId="rId5"/></a:ext></dgm:extLst>' // &
            '</dgm:dataModel>'))
        call zip_add(z, "word/settings.xml", str_to_bytes('<?xml version="1.0"?><w:settings ' // NSW // &
            '><w:autoHyphenation/><w:hyphenationZone w:val="425"/><w:doNotHyphenateCaps/>' // &
            '<w:themeFontLang w:val="en-US" w:eastAsia="zh-CN"/></w:settings>'))
        call zip_add(z, "word/document.xml", str_to_bytes('<?xml version="1.0"?><w:document ' // NSW // &
            '><w:body><w:p><w:pPr><w:suppressAutoHyphens/><w:rPr><w:del w:id="1" w:author="a"/></w:rPr>' // &
            '</w:pPr><w:r><w:rPr><w:lang w:val="de-AT"/></w:rPr><w:t>a' // &
            '</w:t></w:r></w:p><w:p><w:r><w:t>b</w:t><w:br w:type="column"/><w:t>c</w:t></w:r></w:p>' // &
            '<w:tbl><w:tblPr><w:tblpPr w:leftFromText="141" w:vertAnchor="page" w:horzAnchor="margin" ' // &
            'w:tblpXSpec="center" w:tblpY="-767"/></w:tblPr><w:tblGrid><w:gridCol w:w="100"/></w:tblGrid>' // &
            '<w:tr><w:tc><w:p/></w:tc></w:tr></w:tbl><w:p>' // &
            '<w:r><w:pict><v:shape style="position:absolute;margin-left:20pt;margin-top:0;' // &
            'width:100pt;height:50pt;mso-position-horizontal-relative:page;' // &
            'mso-wrap-distance-left:9pt"><v:imagedata r:id="rId1" cropleft="16384f"/><w10:wrap ' // &
            'type="square" side="largest"/></v:shape></w:pict></w:r><w:r><w:drawing><wp:anchor ' // &
            'xmlns:wp="http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing" ' // &
            'behindDoc="0"><wp:positionH relativeFrom="page"><wp:posOffset>0</wp:posOffset>' // &
            '</wp:positionH><wp:positionV relativeFrom="page"><wp:posOffset>0</wp:posOffset></wp:positionV>' // &
            '<wp:extent cx="12700" cy="12700"/><wp:wrapNone/><a:graphic xmlns:a="http://schemas.' // &
            'openxmlformats.org/drawingml/2006/main"><a:graphicData><wps:wsp xmlns:wps="http://schemas.' // &
            'microsoft.com/office/word/2010/wordprocessingShape"><wps:spPr><a:gradFill><a:gsLst><a:gs ' // &
            'pos="0"><a:srgbClr val="000000"/></a:gs><a:gs pos="100000"><a:srgbClr val="FFFFFF"/></a:gs>' // &
            '</a:gsLst></a:gradFill></wps:spPr></wps:wsp></a:graphicData></a:graphic></wp:anchor>' // &
            '</w:drawing></w:r></w:p><w:p><w:r><w:drawing><wp:inline xmlns:wp="http://schemas.' // &
            'openxmlformats.org/drawingml/2006/wordprocessingDrawing"><wp:extent cx="5486400" ' // &
            'cy="3200400"/><a:graphic xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main">' // &
            '<a:graphicData><c:chart xmlns:c="http://schemas.openxmlformats.org/drawingml/2006/chart" ' // &
            'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships" r:id="rId3"/>' // &
            '</a:graphicData></a:graphic></wp:inline></w:drawing></w:r></w:p>' // &
            '<w:p><w:r><w:drawing><wp:inline xmlns:wp="http://schemas.openxmlformats.org/drawingml/2006/' // &
            'wordprocessingDrawing"><wp:extent cx="5760000" cy="2340000"/><a:graphic xmlns:a="http://' // &
            'schemas.openxmlformats.org/drawingml/2006/main"><a:graphicData><dgm:relIds xmlns:dgm="http://' // &
            'schemas.openxmlformats.org/drawingml/2006/diagram" xmlns:r="http://schemas.openxmlformats.org/' // &
            'officeDocument/2006/relationships" r:dm="rId4"/></a:graphicData></a:graphic></wp:inline>' // &
            '</w:drawing></w:r></w:p></w:body></w:document>'))
        call zip_finish(z, bytes)
        call docx_open(bytes, d, st)
        call check(st%ok(), "a document with VML opens")
        associate (r => d%runs(d%paras(d%n_paras - 1)%first_run))
            call check(r%kind == RUN_IMAGE .and. r%image == "word/charts/chart1.xml" .and. r%cx == 5486400, &
                "a chart as a picture of its chart part")
        end associate
        associate (r => d%runs(d%paras(d%n_paras)%first_run))
            call check(r%kind == RUN_IMAGE .and. r%image == "word/diagrams/drawing1.xml", &
                "SmartArt as a picture of its drawing part")
        end associate
        if (.not. st%ok()) return
        call check(d%paras(1)%mark_change == CHANGE_DELETE .and. d%paras(2)%mark_change == CHANGE_NONE, &
            "a deleted paragraph mark")
        call check(trim(d%lang_ea) == "zh-CN" .and. docx_font_ea(d, d%runs(d%paras(1)%first_run)%rp) == "SimSun", &
            "the East Asian language of the settings and its standard font")
        pic = 0
        colbr = 0
        box = 0
        do j = 1, d%n_runs
            if (d%runs(j)%kind == RUN_BOX) box = j
            if (d%runs(j)%kind == RUN_IMAGE .and. pic == 0) pic = j
            if (d%runs(j)%kind == RUN_COLUMN_BREAK) colbr = j
        end do
        call check(colbr > 0, "a column break")
        call check(d%auto_hyphens .and. d%hyphen_zone == 425 .and. d%no_caps_hyphens, "hyphenation settings")
        call check(d%paras(1)%pp%no_hyphens == 1 .and. d%paras(2)%pp%no_hyphens /= 1, &
            "a paragraph without hyphenation")
        call check(trim(d%runs(d%paras(1)%first_run)%rp%lang) == "de-AT", "a run's language")
        ! a list in a document without a numbering part, kept through saving
        call docx_list(d, 2, 2, "bullet", st)
        call docx_save(d, dir // "/listed.docx", st)
        call docx_open_file(dir // "/listed.docx", d, st)
        call check(st%ok() .and. d%paras(2)%label == achar(226) // achar(128) // achar(162), &
            "a bullet list where the document had no numbering")
        call check(box > 0, "a shape")
        if (box > 0) call check(d%runs(box)%fill == int(z'7F7F7F'), "a gradient as the mean of its ends")
        call check(d%n_tables == 1, "a floating table")
        if (d%n_tables == 1) call check(d%tables(1)%floating .and. trim(d%tables(1)%v_anchor) == "page" .and. &
            trim(d%tables(1)%h_anchor) == "margin" .and. trim(d%tables(1)%x_spec) == "center" .and. &
            d%tables(1)%y == -767 .and. d%tables(1)%from_text(1) == 141, "a floating table's place")
        call check(pic > 0, "a VML picture")
        if (pic == 0) return
        associate (r => d%runs(pic))
            call check(r%image == "word/media/a.png" .and. r%cx == 100_int64 * 12700 .and. &
                r%cy == 50_int64 * 12700, "a VML picture's part and size")
            call check(r%floating .and. trim(r%h_rel) == "page" .and. r%h_off == 20_int64 * 12700, &
                "a VML picture's position")
            call check(trim(r%wrap) == "square" .and. trim(r%wrap_side) == "largest" .and. &
                r%dist(1) == 9_int64 * 12700, "a VML picture's wrapping")
            call check(r%crop(1) == 25000, "a VML picture's crop")
        end associate
    end subroutine check_vml_and_breaks

    subroutine check_nary_limits()
        !! Without m:limLoc, a sum's limits go under and over it, an
        !! integral's beside it (Word's naryLim and intLim defaults); a skewed
        !! fraction keeps its type.
        use fortstd, only: str_to_bytes
        use fortzip, only: zip_writer_t, zip_add, zip_finish
        character(*), parameter :: NSW = 'xmlns:w="http://schemas.openxmlformats.org/' // &
            'wordprocessingml/2006/main"'
        character(*), parameter :: NSM = 'xmlns:m="http://schemas.openxmlformats.org/officeDocument/2006/math"'
        character(*), parameter :: RELS = 'http://schemas.openxmlformats.org/officeDocument/2006/' // &
            'relationships/'
        type(zip_writer_t) :: z
        integer(int8), allocatable :: bytes(:)
        type(docx_t) :: d
        type(status_t) :: st
        integer :: root
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?>' // &
            '<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">' // &
            '<Default Extension="rels" ContentType="application/vnd.openxmlformats-package.' // &
            'relationships+xml"/><Default Extension="xml" ContentType="application/xml"/>' // &
            '<Override PartName="/word/document.xml" ContentType="application/vnd.' // &
            'openxmlformats-officedocument.wordprocessingml.document.main+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes('<?xml version="1.0"?>' // &
            '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">' // &
            '<Relationship Id="rId1" Type="' // RELS // 'officeDocument" Target="word/document.xml"/>' // &
            '</Relationships>'))
        call zip_add(z, "word/document.xml", str_to_bytes('<?xml version="1.0"?><w:document ' // NSW // &
            ' ' // NSM // '><w:body><w:p><m:oMathPara><m:oMath><m:nary><m:naryPr><m:chr m:val="' // &
            achar(226) // achar(136) // achar(145) // '"/></m:naryPr><m:sub><m:r><w:rPr><w:sz w:val="18"/></w:rPr><m:t>i</m:t></m:r></m:sub>' // &
            '<m:sup/><m:e><m:r><m:t>x</m:t></m:r></m:e></m:nary><m:nary><m:sub><m:r><m:t>0</m:t></m:r>' // &
            '</m:sub><m:sup/><m:e><m:r><m:t>y</m:t></m:r></m:e></m:nary><m:r><m:rPr><m:scr m:val="double-struck"/>' // &
            '<m:nor/></m:rPr><m:t>F G</m:t></m:r></m:oMath></m:oMathPara></w:p>' // &
            '<w:p><m:oMath><m:f><m:fPr><m:type m:val="skw"/></m:fPr><m:num><m:r><m:t>1</m:t></m:r></m:num>' // &
            '<m:den><m:r><m:t>2</m:t></m:r></m:den></m:f></m:oMath></w:p>' // &
            '</w:body></w:document>'))
        call zip_finish(z, bytes)
        call docx_open(bytes, d, st)
        call check(st%ok(), "a sum and an integral open")
        if (.not. st%ok()) return
        root = d%runs(d%paras(1)%first_run)%math
        call check(d%runs(d%paras(1)%first_run)%rp%size == 18, "an equation sized by its first math run")
        ! the sum, its summand, the integral, its integrand, then F and G
        associate (sum => d%math%noads(root), int => d%math%noads(d%math%noads(d%math%noads(root)%next)%next))
            call check(sum%kind == NOAD_OP .and. sum%limits .and. int%kind == NOAD_OP .and. .not. int%limits, &
                "limits under a sum, beside an integral, by default")
            associate (run => d%math%noads(int%next)%next)
                call check(run > 0, "the run after the integral")
                if (run > 0) call check(d%math%noads(run)%text_run .and. d%math%noads(run)%nucleus%text == "F G", &
                    "a run's normal text, one text run with its space")
            end associate
        end associate
        associate (r => d%runs(d%paras(2)%first_run))
            call check(r%kind == RUN_MATH .and. d%math%noads(r%math)%kind == NOAD_FRAC .and. &
                d%math%noads(r%math)%skewed, "a skewed fraction")
        end associate
    end subroutine check_nary_limits

    subroutine check_presentation()
        !! A presentation of one slide with a filled shape holding a bulleted
        !! paragraph of a bold run: the slide size, the shape's frame, fill
        !! and text, the run's size and the bullet. Ink in an alternate
        !! content is read as the picture of its fallback.
        use fortstd, only: str_to_bytes
        use fortzip, only: zip_writer_t, zip_add, zip_finish
        use fortdoc, only: SHAPE_RECT, SHAPE_PICTURE
        character(*), parameter :: NSP = 'xmlns:p="http://schemas.openxmlformats.org/presentationml/2006/main" ' // &
            'xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" ' // &
            'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"'
        character(*), parameter :: RELS = 'http://schemas.openxmlformats.org/officeDocument/2006/relationships/'
        type(zip_writer_t) :: z
        integer(int8), allocatable :: bytes(:)
        type(pptx_t) :: d
        type(status_t) :: st
        integer :: sh, p
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?><Types ' // &
            'xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default Extension="xml" ' // &
            'ContentType="application/xml"/><Default Extension="rels" ContentType="application/' // &
            'vnd.openxmlformats-package.relationships+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes('<Relationships xmlns="http://schemas.openxmlformats.org/' // &
            'package/2006/relationships"><Relationship Id="rId1" Type="' // RELS // 'officeDocument" ' // &
            'Target="ppt/presentation.xml"/></Relationships>'))
        call zip_add(z, "ppt/_rels/presentation.xml.rels", str_to_bytes('<Relationships xmlns="http://schemas.' // &
            'openxmlformats.org/package/2006/relationships"><Relationship Id="rId2" Type="' // RELS // 'slide" ' // &
            'Target="slides/slide1.xml"/></Relationships>'))
        call zip_add(z, "ppt/presentation.xml", str_to_bytes('<p:presentation ' // NSP // '><p:sldIdLst>' // &
            '<p:sldId id="256" r:id="rId2"/></p:sldIdLst><p:sldSz cx="9144000" cy="6858000"/></p:presentation>'))
        call zip_add(z, "ppt/slides/slide1.xml", str_to_bytes('<p:sld ' // NSP // '><p:cSld><p:spTree>' // &
            '<p:sp><p:nvSpPr><p:cNvPr id="2" name="Box"/><p:cNvSpPr/><p:nvPr/></p:nvSpPr><p:spPr><a:xfrm>' // &
            '<a:off x="914400" y="457200"/><a:ext cx="1828800" cy="914400"/></a:xfrm><a:prstGeom prst="rect"/>' // &
            '<a:solidFill><a:srgbClr val="FF0000"/></a:solidFill></p:spPr><p:txBody><a:bodyPr anchor="ctr"/>' // &
            '<a:p><a:pPr marL="342900" indent="-342900"><a:buChar char="' // achar(226) // achar(128) // &
            achar(162) // '"/></a:pPr><a:r><a:rPr lang="de-AT" sz="2400" b="1" kern="1200"/><a:t>Hello</a:t></a:r></a:p></p:txBody>' // &
            '</p:sp><p:graphicFrame><p:nvGraphicFramePr><p:cNvPr id="3" name="Chart"/><p:cNvGraphicFramePr/>' // &
            '<p:nvPr/></p:nvGraphicFramePr><p:xfrm><a:off x="0" y="3657600"/><a:ext cx="4572000" cy="2743200"/>' // &
            '</p:xfrm><a:graphic><a:graphicData uri="http://schemas.openxmlformats.org/drawingml/2006/chart">' // &
            '<c:chart xmlns:c="http://schemas.openxmlformats.org/drawingml/2006/chart" r:id="rId1"/>' // &
            '</a:graphicData></a:graphic></p:graphicFrame><mc:AlternateContent xmlns:mc="http://schemas.' // &
            'openxmlformats.org/markup-compatibility/2006"><mc:Choice xmlns:p14="http://schemas.microsoft.com/' // &
            'office/powerpoint/2010/main" Requires="p14"><p:contentPart r:id="rId3"/></mc:Choice><mc:Fallback>' // &
            '<p:pic><p:nvPicPr><p:cNvPr id="4" name="Ink"/><p:cNvPicPr/><p:nvPr/></p:nvPicPr><p:blipFill>' // &
            '<a:blip r:embed="rId2"><a:alphaModFix amt="50000"/><a:lum bright="70000" contrast="-70000"/>' // &
            '<a:grayscl/></a:blip><a:srcRect l="10000" r="25000" b="50000"/><a:stretch><a:fillRect/></a:stretch>' // &
            '</p:blipFill><p:spPr><a:xfrm>' // &
            '<a:off x="4572000" y="0"/><a:ext cx="914400" cy="914400"/></a:xfrm><a:prstGeom prst="rect"/>' // &
            '</p:spPr></p:pic></mc:Fallback></mc:AlternateContent></p:spTree></p:cSld></p:sld>'))
        call zip_add(z, "ppt/slides/_rels/slide1.xml.rels", str_to_bytes('<Relationships xmlns="http://schemas.' // &
            'openxmlformats.org/package/2006/relationships"><Relationship Id="rId1" Type="' // RELS // 'chart" ' // &
            'Target="../charts/chart1.xml"/><Relationship Id="rId2" Type="' // RELS // 'image" ' // &
            'Target="../media/ink.png"/></Relationships>'))
        call zip_add(z, "ppt/charts/chart1.xml", str_to_bytes(PIE_CHART()))
        call zip_finish(z, bytes)
        call pptx_open(bytes, d, st)
        call check(st%ok(), "a presentation opens")
        if (.not. st%ok()) return
        call check(size(d%slides) == 1 .and. d%slide_w == 9144000 .and. d%slide_h == 6858000, &
            "one slide of 10 by 7.5 inches")
        if (size(d%slides) /= 1) return
        call check(size(d%slides(1)%shapes) == 3, "a shape, a chart and ink")
        if (size(d%slides(1)%shapes) /= 3) return
        sh = d%slides(1)%shapes(3)
        call check(d%shapes(sh)%kind == SHAPE_PICTURE .and. d%shapes(sh)%x == 4572000, &
            "ink drawn as the picture of its fallback")
        call check(all(abs(d%shapes(sh)%crop - [0.1, 0.0, 0.25, 0.5]) < 1.0e-6) .and. &
            d%shapes(sh)%bright == 70000 .and. d%shapes(sh)%contrast == -70000 .and. &
            d%shapes(sh)%alpha == 50000 .and. d%shapes(sh)%gray, "a picture's crop, washout, opacity and grey")
        sh = d%slides(1)%shapes(2)
        call check(d%shapes(sh)%kind == SHAPE_CHART .and. d%shapes(sh)%y == 3657600 .and. &
            d%shapes(sh)%image == "ppt/charts/chart1.xml" .and. d%charts(d%shapes(sh)%chart)%kind == CHART_PIE, &
            "a chart's frame, part and type")
        sh = d%slides(1)%shapes(1)
        call check(d%shapes(sh)%kind == SHAPE_RECT .and. d%shapes(sh)%x == 914400 .and. &
            d%shapes(sh)%cx == 1828800 .and. d%shapes(sh)%fill == int(z'FF0000') .and. d%shapes(sh)%anchor == 1, &
            "its frame, fill and anchor")
        p = d%blocks(d%shapes(sh)%blocks(1))%index
        call check(d%runs(d%paras(p)%first_run)%text == "Hello" .and. d%runs(d%paras(p)%first_run)%rp%size == 48 &
            .and. d%runs(d%paras(p)%first_run)%rp%bold == 1, "a bold run of 24 pt")
        call check(trim(d%runs(d%paras(p)%first_run)%rp%lang) == "de-AT", "a slide run's language")
        call check(d%runs(d%paras(p)%first_run)%rp%kern == 24, "kerned from 12 pt on")
        call check(d%paras(p)%label == achar(226) // achar(128) // achar(162) .and. d%paras(p)%pp%ind_left == 540 &
            .and. d%paras(p)%pp%ind_first == -540, "a bullet at the hanging indent")
    end subroutine check_presentation

    subroutine check_slide_diagram()
        !! A slide with a yellow background: a shape filled with the
        !! background (useBgFill) is yellow, and a SmartArt diagram's shapes
        !! come from its drawing part, placed in the graphic frame.
        use fortstd, only: str_to_bytes
        use fortzip, only: zip_writer_t, zip_add, zip_finish
        use fortdoc, only: SHAPE_RECT
        character(*), parameter :: NSP = 'xmlns:p="http://schemas.openxmlformats.org/presentationml/2006/main" ' // &
            'xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" ' // &
            'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"'
        character(*), parameter :: RELS = 'http://schemas.openxmlformats.org/officeDocument/2006/relationships/'
        character(*), parameter :: PKG = '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/' // &
            'relationships">'
        type(zip_writer_t) :: z
        integer(int8), allocatable :: bytes(:)
        type(pptx_t) :: d
        type(status_t) :: st
        integer :: sh
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?><Types ' // &
            'xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default Extension="xml" ' // &
            'ContentType="application/xml"/><Default Extension="rels" ContentType="application/' // &
            'vnd.openxmlformats-package.relationships+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes(PKG // '<Relationship Id="rId1" Type="' // RELS // &
            'officeDocument" Target="ppt/presentation.xml"/></Relationships>'))
        call zip_add(z, "ppt/_rels/presentation.xml.rels", str_to_bytes(PKG // '<Relationship Id="rId2" ' // &
            'Type="' // RELS // 'slide" Target="slides/slide1.xml"/></Relationships>'))
        call zip_add(z, "ppt/presentation.xml", str_to_bytes('<p:presentation ' // NSP // '><p:sldIdLst>' // &
            '<p:sldId id="256" r:id="rId2"/></p:sldIdLst><p:sldSz cx="9144000" cy="6858000"/></p:presentation>'))
        call zip_add(z, "ppt/slides/slide1.xml", str_to_bytes('<p:sld ' // NSP // '><p:cSld><p:bg><p:bgPr>' // &
            '<a:solidFill><a:srgbClr val="FFFF00"/></a:solidFill></p:bgPr></p:bg><p:spTree>' // &
            '<p:sp useBgFill="1"><p:nvSpPr><p:cNvPr id="2" name="Cover"/><p:cNvSpPr/><p:nvPr/></p:nvSpPr>' // &
            '<p:spPr><a:xfrm><a:off x="0" y="0"/><a:ext cx="9144000" cy="6858000"/></a:xfrm>' // &
            '<a:prstGeom prst="rect"/></p:spPr><p:style><a:fillRef idx="1"><a:srgbClr val="0000FF"/>' // &
            '</a:fillRef></p:style></p:sp><p:graphicFrame><p:nvGraphicFramePr><p:cNvPr id="3" name="Art"/>' // &
            '<p:cNvGraphicFramePr/><p:nvPr/></p:nvGraphicFramePr><p:xfrm><a:off x="914400" y="914400"/>' // &
            '<a:ext cx="4572000" cy="2743200"/></p:xfrm><a:graphic><a:graphicData uri="http://schemas.' // &
            'openxmlformats.org/drawingml/2006/diagram"><dgm:relIds xmlns:dgm="http://schemas.' // &
            'openxmlformats.org/drawingml/2006/diagram" r:dm="rId3" r:lo="rId4" r:qs="rId4" r:cs="rId4"/>' // &
            '</a:graphicData></a:graphic></p:graphicFrame></p:spTree></p:cSld></p:sld>'))
        call zip_add(z, "ppt/slides/_rels/slide1.xml.rels", str_to_bytes(PKG // '<Relationship Id="rId3" ' // &
            'Type="' // RELS // 'diagramData" Target="../diagrams/data1.xml"/><Relationship Id="rId5" ' // &
            'Type="http://schemas.microsoft.com/office/2007/relationships/diagramDrawing" ' // &
            'Target="../diagrams/drawing1.xml"/></Relationships>'))
        call zip_add(z, "ppt/diagrams/data1.xml", str_to_bytes('<dgm:dataModel xmlns:dgm="http://schemas.' // &
            'openxmlformats.org/drawingml/2006/diagram"><dgm:extLst><a:ext xmlns:a="http://schemas.' // &
            'openxmlformats.org/drawingml/2006/main" uri="http://schemas.microsoft.com/office/drawing/2008/' // &
            'diagram"><dsp:dataModelExt xmlns:dsp="http://schemas.microsoft.com/office/drawing/2008/' // &
            'diagram" relId="rId5"/></a:ext></dgm:extLst></dgm:dataModel>'))
        call zip_add(z, "ppt/diagrams/drawing1.xml", str_to_bytes('<dsp:drawing xmlns:dsp="http://schemas.' // &
            'microsoft.com/office/drawing/2008/diagram" xmlns:a="http://schemas.openxmlformats.org/drawingml/' // &
            '2006/main"><dsp:spTree><dsp:nvGrpSpPr><dsp:cNvPr id="0" name=""/><dsp:cNvGrpSpPr/></dsp:nvGrpSpPr>' // &
            '<dsp:grpSpPr/><dsp:sp modelId="{1}"><dsp:nvSpPr><dsp:cNvPr id="0" name=""/><dsp:cNvSpPr/>' // &
            '</dsp:nvSpPr><dsp:spPr><a:xfrm><a:off x="0" y="457200"/><a:ext cx="1828800" cy="914400"/>' // &
            '</a:xfrm><a:prstGeom prst="rect"/><a:solidFill><a:srgbClr val="00FF00"/></a:solidFill></dsp:spPr>' // &
            '</dsp:sp><dsp:sp modelId="{2}"><dsp:nvSpPr><dsp:cNvPr id="0" name=""/><dsp:cNvSpPr/></dsp:nvSpPr>' // &
            '<dsp:spPr><a:xfrm><a:off x="0" y="0"/><a:ext cx="914400" cy="457200"/></a:xfrm><a:prstGeom ' // &
            'prst="rect"/><a:solidFill><a:srgbClr val="156082"><a:tint val="40000"/></a:srgbClr></a:solidFill>' // &
            '</dsp:spPr></dsp:sp><dsp:sp modelId="{3}"><dsp:nvSpPr><dsp:cNvPr id="0" name=""/><dsp:cNvSpPr/>' // &
            '</dsp:nvSpPr><dsp:spPr><a:xfrm><a:off x="0" y="0"/><a:ext cx="914400" cy="457200"/></a:xfrm>' // &
            '<a:prstGeom prst="rect"/><a:solidFill><a:srgbClr val="156082"><a:shade val="50000"/></a:srgbClr>' // &
            '</a:solidFill></dsp:spPr></dsp:sp><dsp:sp modelId="{4}"><dsp:nvSpPr><dsp:cNvPr id="0" name=""/>' // &
            '<dsp:cNvSpPr/></dsp:nvSpPr><dsp:spPr><a:xfrm><a:off x="0" y="0"/><a:ext cx="457200" cy="457200"/>' // &
            '</a:xfrm><a:prstGeom prst="rect"/><a:blipFill><a:blip r:embed="rId1" xmlns:r="http://schemas.' // &
            'openxmlformats.org/officeDocument/2006/relationships"/><a:stretch><a:fillRect/></a:stretch>' // &
            '</a:blipFill></dsp:spPr></dsp:sp></dsp:spTree></dsp:drawing>'))
        call zip_add(z, "ppt/diagrams/_rels/drawing1.xml.rels", str_to_bytes(PKG // '<Relationship Id="rId1" ' // &
            'Type="' // RELS // 'image" Target="../media/icon.png"/></Relationships>'))
        call zip_finish(z, bytes)
        call pptx_open(bytes, d, st)
        call check(st%ok(), "a slide with a diagram opens")
        if (.not. st%ok()) return
        call check(size(d%slides(1)%shapes) == 5, "a cover and the diagram's four shapes")
        if (size(d%slides(1)%shapes) /= 5) return
        call check(d%shapes(d%slides(1)%shapes(3))%fill == int(z'CCD2D8') .and. &
            d%shapes(d%slides(1)%shapes(4))%fill == int(z'0C445E'), "tint and shade in linear light")
        call check(d%shapes(d%slides(1)%shapes(5))%image == "ppt/media/icon.png", "a shape filled with a picture")
        sh = d%slides(1)%shapes(1)
        call check(d%shapes(sh)%fill == int(z'FFFF00'), "a shape filled with the slide's background")
        sh = d%slides(1)%shapes(2)
        call check(d%shapes(sh)%kind == SHAPE_RECT .and. d%shapes(sh)%x == 914400 .and. &
            d%shapes(sh)%y == 1371600 .and. d%shapes(sh)%fill == int(z'00FF00'), "a diagram's shape in its frame")
    end subroutine check_slide_diagram

    subroutine check_slide_fills_math()
        !! A slide with a gradient background, a shape and text filled with
        !! gradients and an equation shown apart, and a slide with a picture
        !! background.
        use fortstd, only: str_to_bytes
        use fortzip, only: zip_writer_t, zip_add, zip_finish
        character(*), parameter :: NSP = 'xmlns:p="http://schemas.openxmlformats.org/presentationml/2006/main" ' // &
            'xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" ' // &
            'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"'
        character(*), parameter :: RELS = 'http://schemas.openxmlformats.org/officeDocument/2006/relationships/'
        character(*), parameter :: PKG = '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/' // &
            'relationships">'
        character(*), parameter :: GRAD = '<a:gradFill><a:gsLst><a:gs pos="100000"><a:srgbClr val="0000FF"/>' // &
            '</a:gs><a:gs pos="0"><a:srgbClr val="FF0000"/></a:gs></a:gsLst><a:lin ang="5400000" scaled="1"/>' // &
            '</a:gradFill>'
        type(zip_writer_t) :: z
        integer(int8), allocatable :: bytes(:)
        type(pptx_t) :: d
        type(status_t) :: st
        integer :: sh
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?><Types ' // &
            'xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default Extension="xml" ' // &
            'ContentType="application/xml"/><Default Extension="rels" ContentType="application/' // &
            'vnd.openxmlformats-package.relationships+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes(PKG // '<Relationship Id="rId1" Type="' // RELS // &
            'officeDocument" Target="ppt/presentation.xml"/></Relationships>'))
        call zip_add(z, "ppt/_rels/presentation.xml.rels", str_to_bytes(PKG // '<Relationship Id="rId2" ' // &
            'Type="' // RELS // 'slide" Target="slides/slide1.xml"/><Relationship Id="rId3" Type="' // RELS // &
            'slide" Target="slides/slide2.xml"/></Relationships>'))
        call zip_add(z, "ppt/presentation.xml", str_to_bytes('<p:presentation ' // NSP // '><p:sldIdLst>' // &
            '<p:sldId id="256" r:id="rId2"/><p:sldId id="257" r:id="rId3"/></p:sldIdLst>' // &
            '<p:sldSz cx="9144000" cy="6858000"/></p:presentation>'))
        call zip_add(z, "ppt/slides/slide1.xml", str_to_bytes('<p:sld ' // NSP // '><p:cSld><p:bg><p:bgPr>' // &
            GRAD // '</p:bgPr></p:bg><p:spTree><p:sp><p:nvSpPr><p:cNvPr id="2" name="Band"/><p:cNvSpPr/>' // &
            '<p:nvPr/></p:nvSpPr><p:spPr><a:xfrm><a:off x="0" y="0"/><a:ext cx="914400" cy="914400"/>' // &
            '</a:xfrm><a:prstGeom prst="rect"/>' // GRAD // '</p:spPr><p:txBody><a:bodyPr/>' // &
            '<a:p><a:pPr><a:buFont typeface="Wingdings 3"/><a:buChar char="' // &
            achar(239) // achar(129) // achar(189) // '"/></a:pPr><a:r><a:rPr>' // GRAD // '</a:rPr><a:t>Hi</a:t></a:r><a:br><a:rPr sz="1000"/>' // &
            '</a:br></a:p><a:p><a14:m xmlns:a14="http://schemas.microsoft.com/office/drawing/2010/main">' // &
            '<m:oMathPara xmlns:m="http://schemas.openxmlformats.org/officeDocument/2006/math"><m:oMath><m:f>' // &
            '<m:num><m:r><a:rPr sz="2000"/><m:t>cos' // achar(226) // achar(129) // achar(161) // '</m:t></m:r></m:num><m:den><m:r><m:t>2</m:t></m:r></m:den>' // &
            '</m:f></m:oMath></m:oMathPara></a14:m></a:p><a:p><a:endParaRPr sz="1000"/></a:p><a:p><a:r><a:rPr><a:solidFill>' // &
            '<a:srgbClr val="00FF00"/></a:solidFill><a:hlinkClick r:id=""/></a:rPr><a:t>go</a:t></a:r><a:r><a:rPr>' // &
            '<a:solidFill><a:srgbClr val="00FF00"/></a:solidFill><a:hlinkClick r:id=""><a:extLst><a:ext uri="x">' // &
            '<ahyp:hlinkClr xmlns:ahyp="http://schemas.microsoft.com/office/drawing/2018/hyperlinkcolor" ' // &
            'val="tx"/></a:ext></a:extLst></a:hlinkClick></a:rPr><a:t>on</a:t></a:r><a:r><a:rPr><a:sym ' // &
            'typeface="Wingdings"/></a:rPr><a:t>' // achar(239) // achar(131) // achar(160) // '</a:t></a:r>' // &
            '<a:r><a:rPr><a:latin typeface="Wingdings"/></a:rPr><a:t> ' // achar(195) // achar(160) // &
            '</a:t></a:r></a:p>' // &
            '<a:p><a:r><a:t> </a:t></a:r><a14:m xmlns:a14="http://schemas.microsoft.com/office/drawing/2010/main">' // &
            '<m:oMath xmlns:m="http://schemas.openxmlformats.org/officeDocument/2006/math"><m:r><m:t>x</m:t></m:r>' // &
            '</m:oMath></a14:m></a:p><a:p><a:r><a:t>so </a:t></a:r><a14:m xmlns:a14="http://schemas.microsoft.' // &
            'com/office/drawing/2010/main"><m:oMath xmlns:m="http://schemas.openxmlformats.org/officeDocument/' // &
            '2006/math"><m:r><m:t>y</m:t></m:r></m:oMath></a14:m></a:p></p:txBody></p:sp></p:spTree></p:cSld></p:sld>'))
        call zip_add(z, "ppt/slides/slide2.xml", str_to_bytes('<p:sld ' // NSP // '><p:cSld><p:bg><p:bgPr>' // &
            '<a:blipFill><a:blip r:embed="rId1"/><a:stretch><a:fillRect/></a:stretch></a:blipFill></p:bgPr>' // &
            '</p:bg><p:spTree><p:sp useBgFill="1"><p:nvSpPr><p:cNvPr id="2" name="Cover"/><p:cNvSpPr/>' // &
            '<p:nvPr/></p:nvSpPr><p:spPr><a:xfrm><a:off x="0" y="0"/><a:ext cx="9144000" cy="6858000"/>' // &
            '</a:xfrm><a:prstGeom prst="rect"/></p:spPr></p:sp><p:sp><p:nvSpPr><p:cNvPr id="3" name="Fade"/>' // &
            '<p:cNvSpPr/><p:nvPr/></p:nvSpPr><p:spPr><a:xfrm><a:off x="0" y="0"/><a:ext cx="914400" ' // &
            'cy="914400"/></a:xfrm><a:prstGeom prst="rect"/><a:gradFill><a:gsLst><a:gs pos="0"><a:srgbClr ' // &
            'val="FFFFFF"/></a:gs><a:gs pos="100000"><a:srgbClr val="FFFFFF"><a:alpha val="0"/></a:srgbClr>' // &
            '</a:gs></a:gsLst></a:gradFill></p:spPr></p:sp><p:sp><p:nvSpPr><p:cNvPr id="4" name="Veil"/>' // &
            '<p:cNvSpPr/><p:nvPr/></p:nvSpPr><p:spPr><a:xfrm><a:off x="0" y="0"/><a:ext cx="914400" ' // &
            'cy="914400"/></a:xfrm><a:prstGeom prst="rect"/><a:solidFill><a:srgbClr val="000000"><a:alpha ' // &
            'val="40000"/></a:srgbClr></a:solidFill></p:spPr></p:sp><p:graphicFrame><p:nvGraphicFramePr><p:cNvPr id="5" name="Object 1"/><p:cNvGraphicFramePr/><p:nvPr/>' // &
            '</p:nvGraphicFramePr><p:xfrm><a:off x="0" y="0"/><a:ext cx="914400" cy="914400"/></p:xfrm><a:graphic>' // &
            '<a:graphicData uri="http://schemas.openxmlformats.org/presentationml/2006/ole"><p:oleObj r:id="rId2">' // &
            '<p:embed/><p:pic><p:nvPicPr><p:cNvPr id="5" name="Object 1"/><p:cNvPicPr/><p:nvPr/></p:nvPicPr>' // &
            '<p:blipFill><a:blip r:embed="rId1"/><a:stretch/></p:blipFill><p:spPr><a:xfrm><a:off x="0" y="0"/>' // &
            '<a:ext cx="914400" cy="914400"/></a:xfrm><a:prstGeom prst="rect"/></p:spPr></p:pic></p:oleObj>' // &
            '</a:graphicData></a:graphic></p:graphicFrame><mc:AlternateContent ' // &
            'xmlns:mc="http://schemas.openxmlformats.org/markup-compatibility/2006"><mc:Choice Requires="v">' // &
            '<p:graphicFrame><p:nvGraphicFramePr><p:cNvPr id="6" name="Object 2"/><p:cNvGraphicFramePr/><p:nvPr/>' // &
            '</p:nvGraphicFramePr><p:xfrm><a:off x="0" y="0"/><a:ext cx="914400" cy="914400"/></p:xfrm><a:graphic>' // &
            '<a:graphicData uri="http://schemas.openxmlformats.org/presentationml/2006/ole"><p:oleObj r:id="rId2">' // &
            '<p:embed/></p:oleObj></a:graphicData></a:graphic></p:graphicFrame></mc:Choice><mc:Fallback><p:graphicFrame><p:nvGraphicFramePr><p:cNvPr id="6" name="Object 2"/><p:cNvGraphicFramePr/><p:nvPr/>' // &
            '</p:nvGraphicFramePr><p:xfrm><a:off x="0" y="0"/><a:ext cx="914400" cy="914400"/></p:xfrm><a:graphic>' // &
            '<a:graphicData uri="http://schemas.openxmlformats.org/presentationml/2006/ole"><p:oleObj r:id="rId2">' // &
            '<p:embed/><p:pic><p:nvPicPr><p:cNvPr id="6" name="Object 2"/><p:cNvPicPr/><p:nvPr/></p:nvPicPr>' // &
            '<p:blipFill><a:blip r:embed="rId1"/><a:stretch/></p:blipFill><p:spPr><a:xfrm><a:off x="0" y="0"/>' // &
            '<a:ext cx="914400" cy="914400"/></a:xfrm><a:prstGeom prst="rect"/></p:spPr></p:pic></p:oleObj>' // &
            '</a:graphicData></a:graphic></p:graphicFrame></mc:Fallback></mc:AlternateContent>' // &
            '<p:sp><p:nvSpPr><p:cNvPr id="7" name="Banner"/><p:cNvSpPr/><p:nvPr/></p:nvSpPr><p:spPr><a:xfrm>' // &
            '<a:off x="0" y="0"/><a:ext cx="914400" cy="914400"/></a:xfrm><a:prstGeom prst="rect"/><a:blipFill>' // &
            '<a:blip r:embed="rId1"><a:alphaModFix amt="36000"/><a:duotone><a:srgbClr val="000080"/>' // &
            '<a:srgbClr val="FFFF00"/></a:duotone></a:blip><a:stretch/></a:blipFill></p:spPr>' // &
            '<p:style><a:lnRef idx="0"><a:srgbClr val="000000"/></a:lnRef><a:fillRef idx="1"><a:srgbClr ' // &
            'val="0000FF"/></a:fillRef><a:effectRef idx="0"><a:srgbClr val="000000"/></a:effectRef><a:fontRef ' // &
            'idx="minor"><a:srgbClr val="000000"/></a:fontRef></p:style></p:sp>' // &
            '<p:sp><p:nvSpPr><p:cNvPr id="8" name="Raised"/><p:cNvSpPr/><p:nvPr/></p:nvSpPr><p:spPr><a:xfrm>' // &
            '<a:off x="0" y="0"/><a:ext cx="914400" cy="914400"/></a:xfrm><a:prstGeom prst="rect"/><a:solidFill>' // &
            '<a:srgbClr val="FFFFFF"/></a:solidFill><a:effectLst><a:outerShdw blurRad="50800" dist="38100" ' // &
            'dir="2700000" sx="102000" sy="98000"><a:srgbClr val="000000"><a:alpha val="40000"/></a:srgbClr>' // &
            '</a:outerShdw><a:glow rad="63500"><a:srgbClr val="00FF00"/></a:glow><a:reflection stA="50000" ' // &
            'endA="0" endPos="35000" dist="12700"/><a:softEdge rad="25400"/></a:effectLst></p:spPr></p:sp>' // &
            '</p:spTree></p:cSld></p:sld>'))
        call zip_add(z, "ppt/slides/_rels/slide2.xml.rels", str_to_bytes(PKG // '<Relationship Id="rId1" ' // &
            'Type="' // RELS // 'image" Target="../media/sky.png"/></Relationships>'))
        call zip_finish(z, bytes)
        call pptx_open(bytes, d, st)
        call check(st%ok(), "a deck with gradients opens")
        if (.not. st%ok()) return
        associate (g => d%slides(1)%background_gradient)
            call check(size(g%colours) == 2, "a gradient background's two stops")
            if (size(g%colours) /= 2) return
            call check(g%colours(1) == int(z'FF0000') .and. g%colours(2) == int(z'0000FF') .and. &
                g%at(1) == 0.0 .and. g%at(2) == 1.0, "the stops in order of position")
            call check(abs(g%angle - 90.0) < 1e-4 .and. g%scaled .and. .not. g%radial, "a scaled linear angle")
        end associate
        call check(d%slides(1)%background == int(z'800080'), &
            "a gradient background's mean colour")
        sh = d%slides(1)%shapes(1)
        call check(size(d%shapes(sh)%gradient%colours) == 2 .and. d%shapes(sh)%fill >= 0, "a shape's gradient fill")
        call check(d%runs(d%paras(d%blocks(d%shapes(sh)%blocks(1))%index)%first_run)%rp%color == &
            d%slides(1)%background, "gradient text in its mean colour")
        call check(d%runs(d%paras(d%blocks(d%shapes(sh)%blocks(1))%index)%first_run + 1)%rp%size == 20, &
            "a line break in its own size")
        call check(d%paras(d%blocks(d%shapes(sh)%blocks(1))%index)%label == achar(226) // achar(150) // achar(184), &
            "a Wingdings 3 bullet in the private use area as the triangle it shows")
        call check(size(d%shapes(sh)%blocks) == 6, "a paragraph of an equation, an empty one, links and two more " // &
            "equations")
        if (size(d%shapes(sh)%blocks) /= 6) return
        associate (r => d%runs(d%paras(d%blocks(d%shapes(sh)%blocks(4))%index)%first_run:))
            call check(r(1)%rp%underline == 1 .and. r(1)%rp%color == d%theme_colors(11) .and. &
                r(2)%rp%underline == 1 .and. r(2)%rp%color == int(z'00FF00'), &
                "a hyperlink underlined in the theme's link colour, or its own when it asks")
            call check(r(3)%text == utf8_encode(int(z'1F86A')), "a Wingdings arrow in text as the arrow it shows")
            call check(r(4)%text == " " // utf8_encode(int(z'1F86A')), &
                "text in Wingdings as its signs, a space as a space")
        end associate
        call check(d%paras(d%blocks(d%shapes(sh)%blocks(3))%index)%mark%size == 20, &
            "an empty paragraph in its mark's size")
        associate (r => d%runs(d%paras(d%blocks(d%shapes(sh)%blocks(2))%index)%first_run))
            call check(r%kind == RUN_MATH .and. r%display .and. r%math > 0 .and. r%text == "cos2" .and. &
                r%rp%size == 40, "an equation shown apart, in its first run's size, without invisible operators")
        end associate
        associate (b => d%shapes(sh)%blocks)
            if (size(b) == 6) then
                call check(d%paras(d%blocks(b(5))%index)%pp%align == ALIGN_CENTER .and. .not. &
                    any(d%runs(d%paras(d%blocks(b(5))%index)%first_run:d%paras(d%blocks(b(5))%index)%first_run + &
                    d%paras(d%blocks(b(5))%index)%n_runs - 1)%display), "an equation alone in its paragraph centred, " // &
                    "in its inline style")
                call check(.not. any(d%runs(d%paras(d%blocks(b(6))%index)%first_run:d%paras(d%blocks(b(6))%index)%first_run &
                    + d%paras(d%blocks(b(6))%index)%n_runs - 1)%display), "an equation beside words inline")
            end if
        end associate
        call check(d%slides(2)%background_image == "ppt/media/sky.png", "a picture background")
        ! a shape with nothing to draw is no shape of the slide
        call check(size(d%slides(2)%shapes) >= 2, "a picture background shows through useBgFill")
        if (size(d%slides(2)%shapes) < 2) return
        associate (g => d%shapes(d%slides(2)%shapes(1))%gradient)
            call check(allocated(g%alphas), "a gradient's see-through stops")
            if (allocated(g%alphas)) call check(all(g%alphas == [100000, 0]), "each stop's opacity")
        end associate
        call check(d%shapes(d%slides(2)%shapes(2))%fill_alpha == 40000, "a see-through fill's opacity")
        call check(size(d%slides(2)%shapes) == 6, "two embedded objects, a picture-filled and a raised shape")
        if (size(d%slides(2)%shapes) /= 6) return
        associate (sh => d%shapes(d%slides(2)%shapes(6))%shadow)
            call check(sh%color == 0 .and. sh%alpha == 40000 .and. abs(sh%blur - 4.0) < 1e-4 .and. &
                abs(sh%dist - 3.0) < 1e-4 .and. abs(sh%dir - 45.0) < 1e-4 .and. abs(sh%sx - 1.02) < 1e-4 .and. &
                abs(sh%sy - 0.98) < 1e-4, "an outer shadow's colour, opacity, blur, distance, direction and size")
        end associate
        call check(d%shapes(d%slides(2)%shapes(5))%shadow%color == -1, "no shadow without one")
        associate (r => d%shapes(d%slides(2)%shapes(6)))
            call check(r%glow == int(z'00FF00') .and. abs(r%glow_radius - 5.0) < 1e-4 .and. &
                abs(r%soft_edge - 2.0) < 1e-4, "a green glow of 5 pt and soft edges of 2 pt")
            call check(abs(r%reflect_start - 0.5) < 1e-4 .and. abs(r%reflect_stop) < 1e-4 .and. &
                abs(r%reflect_end - 0.35) < 1e-4 .and. abs(r%reflect_dist - 1.0) < 1e-4, &
                "a reflection from half opacity to none over 35 %, 1 pt below")
        end associate
        call check(d%shapes(d%slides(2)%shapes(5))%fill == -1 .and. d%shapes(d%slides(2)%shapes(5))%alpha == 36000, &
            "a picture fill replaces the style's colour fill, so a faded picture shows no colour behind it")
        call check(all(d%shapes(d%slides(2)%shapes(5))%duotone == [int(z'000080'), int(z'FFFF00')]), &
            "a picture's duotone")
        call check(d%shapes(d%slides(2)%shapes(3))%image == "ppt/media/sky.png" .and. &
            d%shapes(d%slides(2)%shapes(4))%image == "ppt/media/sky.png", &
            "embedded objects as their pictures, also from a fallback")
    end subroutine check_slide_fills_math

    subroutine check_slide_numbers()
        !! Automatic numbers counted per level as PowerPoint counts them, in
        !! the first run's weight and size, and a placeholder's anchor taken
        !! from the master's placeholder of its type, not of its index.
        use fortstd, only: str_to_bytes
        use fortzip, only: zip_writer_t, zip_add, zip_finish
        use fortdoc, only: ANCHOR_TOP, RUN_TAB, RUN_BREAK, TAB_RIGHT
        character(*), parameter :: NSP = 'xmlns:p="http://schemas.openxmlformats.org/presentationml/2006/main" ' // &
            'xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" ' // &
            'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"'
        character(*), parameter :: RELS = 'http://schemas.openxmlformats.org/officeDocument/2006/relationships/'
        character(*), parameter :: PKG = '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/' // &
            'relationships">'
        character(*), parameter :: TREE = '<p:nvGrpSpPr><p:cNvPr id="1" name=""/><p:cNvGrpSpPr/><p:nvPr/>' // &
            '</p:nvGrpSpPr><p:grpSpPr/>'
        type(zip_writer_t) :: z
        integer(int8), allocatable :: bytes(:)
        type(pptx_t) :: d
        type(status_t) :: st
        character(len=8) :: labels(6)
        integer :: sh, b, q, n
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?><Types ' // &
            'xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default Extension="xml" ' // &
            'ContentType="application/xml"/><Default Extension="rels" ContentType="application/' // &
            'vnd.openxmlformats-package.relationships+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes(PKG // '<Relationship Id="rId1" Type="' // RELS // &
            'officeDocument" Target="ppt/presentation.xml"/></Relationships>'))
        call zip_add(z, "ppt/_rels/presentation.xml.rels", str_to_bytes(PKG // '<Relationship Id="rId2" ' // &
            'Type="' // RELS // 'slide" Target="slides/slide1.xml"/></Relationships>'))
        call zip_add(z, "ppt/presentation.xml", str_to_bytes('<p:presentation ' // NSP // '><p:sldIdLst>' // &
            '<p:sldId id="256" r:id="rId2"/></p:sldIdLst><p:sldSz cx="9144000" cy="6858000"/><p:defaultTextStyle>' // &
            '<a:lvl1pPr defTabSz="457200"/></p:defaultTextStyle></p:presentation>'))
        call zip_add(z, "ppt/slideMasters/slideMaster1.xml", str_to_bytes('<p:sldMaster ' // NSP // '><p:cSld>' // &
            '<p:spTree>' // TREE // '<p:sp><p:nvSpPr><p:cNvPr id="2" name="Body"/><p:cNvSpPr/><p:nvPr>' // &
            '<p:ph type="body" idx="1"/></p:nvPr></p:nvSpPr><p:spPr/><p:txBody><a:bodyPr anchor="t"/><a:p/>' // &
            '</p:txBody></p:sp><p:sp><p:nvSpPr><p:cNvPr id="3" name="Date"/><p:cNvSpPr/><p:nvPr>' // &
            '<p:ph type="dt" idx="2"/></p:nvPr></p:nvSpPr><p:spPr/><p:txBody><a:bodyPr anchor="ctr"/><a:p/>' // &
            '</p:txBody></p:sp></p:spTree></p:cSld></p:sldMaster>'))
        call zip_add(z, "ppt/slideMasters/_rels/slideMaster1.xml.rels", str_to_bytes(PKG // '<Relationship ' // &
            'Id="rId1" Type="' // RELS // 'theme" Target="../theme/theme1.xml"/></Relationships>'))
        call zip_add(z, "ppt/theme/theme1.xml", str_to_bytes('<a:theme xmlns:a="http://schemas.openxmlformats.' // &
            'org/drawingml/2006/main"><a:themeElements><a:clrScheme name="t"><a:accent1><a:srgbClr ' // &
            'val="112233"/></a:accent1></a:clrScheme></a:themeElements><a:extraClrSchemeLst><a:extraClrScheme>' // &
            '<a:clrScheme name="x"><a:accent1><a:srgbClr val="445566"/></a:accent1></a:clrScheme>' // &
            '</a:extraClrScheme></a:extraClrSchemeLst></a:theme>'))
        call zip_add(z, "ppt/slideLayouts/slideLayout1.xml", str_to_bytes('<p:sldLayout ' // NSP // '><p:cSld>' // &
            '<p:spTree>' // TREE // '<p:sp><p:nvSpPr><p:cNvPr id="3" name="Low"/><p:cNvSpPr/><p:nvPr><p:ph ' // &
            'type="body" idx="1"/></p:nvPr></p:nvSpPr><p:spPr/><p:txBody><a:bodyPr anchor="b"/><a:p/></p:txBody>' // &
            '</p:sp><p:sp><p:nvSpPr><p:cNvPr id="2" name="Right"/><p:cNvSpPr/><p:nvPr>' // &
            '<p:ph sz="half" idx="2"/></p:nvPr></p:nvSpPr><p:spPr/><p:txBody><a:bodyPr/><a:p/></p:txBody>' // &
            '</p:sp>' // &
            '</p:spTree></p:cSld></p:sldLayout>'))
        call zip_add(z, "ppt/slideLayouts/_rels/slideLayout1.xml.rels", str_to_bytes(PKG // '<Relationship ' // &
            'Id="rId1" Type="' // RELS // 'slideMaster" Target="../slideMasters/slideMaster1.xml"/></Relationships>'))
        call zip_add(z, "ppt/slides/slide1.xml", str_to_bytes('<p:sld ' // NSP // '><p:cSld><p:spTree>' // TREE // &
            '<p:sp><p:nvSpPr><p:cNvPr id="5" name="Orphan"/><p:cNvSpPr/><p:nvPr><p:ph type="body" ' // &
            'idx="4294967295"/></p:nvPr></p:nvSpPr><p:spPr><a:xfrm><a:off x="0" y="0"/><a:ext cx="914400" ' // &
            'cy="914400"/></a:xfrm></p:spPr><p:txBody><a:bodyPr/><a:p><a:r><a:t>o</a:t></a:r></a:p></p:txBody>' // &
            '</p:sp>' // &
            '<p:sp><p:nvSpPr><p:cNvPr id="4" name="List"/><p:cNvSpPr/><p:nvPr><p:ph sz="half" idx="2"/>' // &
            '</p:nvPr></p:nvSpPr><p:spPr><a:xfrm><a:off x="0" y="0"/><a:ext cx="4572000" cy="4572000"/>' // &
            '</a:xfrm></p:spPr><p:txBody><a:bodyPr vert="vert270" numCol="2" spcCol="91440"/>' // &
            '<a:p><a:pPr><a:buAutoNum type="arabicParenR" startAt="3"/></a:pPr><a:r><a:rPr sz="1100" b="1"/>' // &
            '<a:t>three</a:t></a:r></a:p>' // &
            '<a:p><a:pPr><a:buAutoNum type="arabicParenR" startAt="3"/></a:pPr><a:r><a:t>four</a:t></a:r></a:p>' // &
            '<a:p><a:pPr lvl="1"><a:buAutoNum type="romanLcPeriod"/></a:pPr><a:r><a:t>one</a:t></a:r></a:p>' // &
            '<a:p><a:pPr><a:buAutoNum type="arabicParenR" startAt="3"/></a:pPr><a:r><a:t>five</a:t></a:r></a:p>' // &
            '<a:p><a:pPr><a:buAutoNum type="arabicParenR" startAt="3"/></a:pPr></a:p>' // &
            '<a:p><a:pPr><a:buAutoNum type="arabicParenR" startAt="3"/></a:pPr><a:r><a:t>six</a:t></a:r></a:p>' // &
            '<a:p><a:pPr><a:buNone/><a:tabLst><a:tab pos="1270000" algn="r"/></a:tabLst></a:pPr><a:r><a:rPr>' // &
            '<a:effectLst><a:outerShdw dist="38100" dir="5400000"><a:srgbClr val="FF0000"/></a:outerShdw>' // &
            '</a:effectLst></a:rPr><a:t>a' // &
            achar(9) // 'b' // achar(13) // achar(10) // 'c</a:t></a:r></a:p>' // &
            '</p:txBody></p:sp></p:spTree></p:cSld><p:transition spd="slow"><p:fade/></p:transition></p:sld>'))
        call zip_add(z, "ppt/notesSlides/notesSlide1.xml", str_to_bytes('<p:notes ' // NSP // '><p:cSld><p:spTree>' // &
            TREE // '<p:sp><p:nvSpPr><p:cNvPr id="2" name="Notes"/><p:cNvSpPr/><p:nvPr><p:ph type="body" ' // &
            'idx="1"/></p:nvPr></p:nvSpPr><p:spPr/><p:txBody><a:bodyPr/><a:p><a:r><a:t>Say hello</a:t></a:r>' // &
            '</a:p></p:txBody></p:sp></p:spTree></p:cSld></p:notes>'))
        call zip_add(z, "ppt/slides/_rels/slide1.xml.rels", str_to_bytes(PKG // '<Relationship Id="rId1" ' // &
            'Type="' // RELS // 'slideLayout" Target="../slideLayouts/slideLayout1.xml"/><Relationship ' // &
            'Id="rId2" Type="' // RELS // 'notesSlide" Target="../notesSlides/notesSlide1.xml"/></Relationships>'))
        call zip_finish(z, bytes)
        call pptx_open(bytes, d, st)
        call check(st%ok(), "a slide with numbered paragraphs opens")
        if (.not. st%ok()) return
        sh = d%slides(1)%shapes(size(d%slides(1)%shapes))
        n = 0
        labels = ""
        do b = 1, min(6, size(d%shapes(sh)%blocks))
            q = d%blocks(d%shapes(sh)%blocks(b))%index
            n = n + 1
            if (allocated(d%paras(q)%label)) labels(n) = d%paras(q)%label
        end do
        call check(n == 6 .and. all(labels == [character(8) :: "3)", "4)", "i.", "5)", "", "6)"]), &
            "numbers counted per level from startAt, an empty paragraph unnumbered")
        q = d%blocks(d%shapes(sh)%blocks(1))%index
        call check(d%paras(q)%label_rp%bold == 1 .and. d%paras(q)%label_rp%size == 22, &
            "a number in its first run's weight and size")
        call check(trim(d%paras(q)%label_suffix) == "margin", &
            "a slide's text at its margin or right after its label, not at the next tab stop")
        call check(d%shapes(sh)%text_turn == 270 .and. d%shapes(sh)%columns == 2 .and. &
            d%shapes(sh)%column_gap == 91440, "text turned counterclockwise in two columns")
        call check(d%slides(1)%transition == "fade" .and. d%slides(1)%transition_ms == 1000, "a slow fade")
        call check(d%theme_colors(5) == int(z'112233'), "the theme's own accent, not an extra scheme's")
        call check(size(d%slides(1)%notes) == 1, "the slide's notes")
        if (size(d%slides(1)%notes) == 1) then
            q = d%blocks(d%slides(1)%notes(1))%index
            call check(d%runs(d%paras(q)%first_run)%text == "Say hello", "the notes' text")
        end if
        call check(d%shapes(sh)%anchor == ANCHOR_TOP, "a placeholder anchored as the master's of its type")
        call check(d%shapes(d%slides(1)%shapes(size(d%slides(1)%shapes) - 1))%anchor == ANCHOR_TOP, &
            "an orphan placeholder (idx 4294967295) from the master, not the layout")
        q = d%blocks(d%shapes(sh)%blocks(7))%index
        b = d%paras(q)%first_run
        call check(d%paras(q)%n_runs == 5 .and. d%runs(b + 1)%kind == RUN_TAB .and. d%runs(b + 2)%text == "b" &
            .and. d%runs(b + 3)%kind == RUN_BREAK .and. d%runs(b + 4)%text == "c" &
            .and. d%paras(q)%pp%n_tabs == 1 .and. d%paras(q)%pp%tab_pos(1) == 2000 .and. &
            d%paras(q)%pp%tab_kind(1) == TAB_RIGHT .and. d%default_tab == 720, &
            "a tab and a line feed in a run as tab and break runs, to the paragraph's stops and the deck's default ones")
        call check(d%runs(b)%rp%shadow == int(z'FF0000') .and. d%runs(b)%rp%shadow_dx == 0 .and. &
            d%runs(b)%rp%shadow_dy == 300, "a run's text shadow three points below it")
    end subroutine check_slide_numbers

    subroutine check_slide_builds()
        !! A slide's main sequence of three clicks: a shape appears on the
        !! first, a text's first paragraph on the second, its other two on
        !! the third, together with the first shape's exit.
        use fortstd, only: str_to_bytes
        use fortzip, only: zip_writer_t, zip_add, zip_finish
        character(*), parameter :: NSP = 'xmlns:p="http://schemas.openxmlformats.org/presentationml/2006/main" ' // &
            'xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" ' // &
            'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"'
        character(*), parameter :: RELS = 'http://schemas.openxmlformats.org/officeDocument/2006/relationships/'
        character(*), parameter :: PKG = '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/' // &
            'relationships">'
        type(zip_writer_t) :: z
        integer(int8), allocatable :: bytes(:)
        type(pptx_t) :: d
        type(status_t) :: st
        integer :: box, text, b, q(3)
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?><Types ' // &
            'xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default Extension="xml" ' // &
            'ContentType="application/xml"/><Default Extension="rels" ContentType="application/' // &
            'vnd.openxmlformats-package.relationships+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes(PKG // '<Relationship Id="rId1" Type="' // RELS // &
            'officeDocument" Target="ppt/presentation.xml"/></Relationships>'))
        call zip_add(z, "ppt/_rels/presentation.xml.rels", str_to_bytes(PKG // '<Relationship Id="rId2" ' // &
            'Type="' // RELS // 'slide" Target="slides/slide1.xml"/></Relationships>'))
        call zip_add(z, "ppt/presentation.xml", str_to_bytes('<p:presentation ' // NSP // '><p:sldIdLst>' // &
            '<p:sldId id="256" r:id="rId2"/></p:sldIdLst><p:sldSz cx="9144000" cy="6858000"/></p:presentation>'))
        call zip_add(z, "ppt/slides/slide1.xml", str_to_bytes('<p:sld ' // NSP // '><p:cSld><p:spTree>' // &
            '<p:sp><p:nvSpPr><p:cNvPr id="2" name="Box"/><p:cNvSpPr/><p:nvPr/></p:nvSpPr><p:spPr><a:xfrm>' // &
            '<a:off x="0" y="0"/><a:ext cx="914400" cy="914400"/></a:xfrm><a:prstGeom prst="rect"/>' // &
            '<a:solidFill><a:srgbClr val="FF0000"/></a:solidFill></p:spPr></p:sp>' // &
            '<p:sp><p:nvSpPr><p:cNvPr id="3" name="Text"/><p:cNvSpPr/><p:nvPr/></p:nvSpPr><p:spPr><a:xfrm>' // &
            '<a:off x="0" y="914400"/><a:ext cx="4572000" cy="2743200"/></a:xfrm></p:spPr><p:txBody>' // &
            '<a:bodyPr/><a:p><a:r><a:t>one</a:t></a:r></a:p><a:p><a:r><a:t>two</a:t></a:r></a:p>' // &
            '<a:p><a:r><a:t>three</a:t></a:r></a:p></p:txBody></p:sp></p:spTree></p:cSld><p:timing><p:tnLst>' // &
            '<p:par><p:cTn id="1" nodeType="tmRoot"><p:childTnLst><p:seq><p:cTn id="2" nodeType="mainSeq">' // &
            '<p:childTnLst>' // timing_click(3, "entr", "clickEffect", 2, "") // timing_click(10, "entr", "clickEffect", 3, &
            '<p:txEl><p:pRg st="0" end="0"/></p:txEl>') // '<p:par><p:cTn id="20"><p:childTnLst><p:par>' // &
            '<p:cTn id="21"><p:childTnLst>' // timing_effect(22, "entr", "clickEffect", 3, '<p:txEl><p:pRg st="1" ' // &
            'end="2"/></p:txEl>') // timing_effect(23, "exit", "withEffect", 2, "") // '</p:childTnLst></p:cTn>' // &
            '</p:par></p:childTnLst></p:cTn></p:par></p:childTnLst></p:cTn></p:seq></p:childTnLst></p:cTn>' // &
            '</p:par></p:tnLst></p:timing></p:sld>'))
        call zip_finish(z, bytes)
        call pptx_open(bytes, d, st)
        call check(st%ok(), "a slide with builds opens")
        if (.not. st%ok()) return
        call check(d%slides(1)%steps == 3, "three clicks")
        box = d%slides(1)%shapes(1)
        text = d%slides(1)%shapes(2)
        call check(d%shapes(box)%id == 2 .and. d%shapes(box)%appear == 1 .and. d%shapes(box)%leave == 3, &
            "a shape shown on the first click and removed on the third")
        do b = 1, 3
            q(b) = d%blocks(d%shapes(text)%blocks(b))%index
        end do
        call check(d%shapes(text)%appear == 0 .and. all(d%paras(q)%appear == [2, 3, 3]), &
            "paragraphs shown by their ranges")
    end subroutine check_slide_builds

    subroutine check_slide_ops()
        !! Three slides with a layout: the third moved first, the old first
        !! deleted, a slide duplicated and a new one added on the layout.
        use fortstd, only: str_to_bytes
        use fortzip, only: zip_writer_t, zip_add, zip_finish
        character(*), parameter :: NSP = 'xmlns:p="http://schemas.openxmlformats.org/presentationml/2006/main" ' // &
            'xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" ' // &
            'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"'
        character(*), parameter :: RELS = 'http://schemas.openxmlformats.org/officeDocument/2006/relationships/'
        character(*), parameter :: PKG = '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/' // &
            'relationships">'
        type(zip_writer_t) :: z
        integer(int8), allocatable :: bytes(:)
        type(pptx_t) :: d, e
        type(status_t) :: st
        type(shape_spec_t) :: spec
        integer :: k, t, q
        character(len=8) :: names(3) = [character(8) :: "one", "two", "three"]
        ! a PNG of one green pixel
        integer(int8), parameter :: PNG(69) = int([-119, 80, 78, 71, 13, 10, 26, 10, 0, 0, 0, 13, 73, 72, 68, 82, &
            0, 0, 0, 1, 0, 0, 0, 1, 8, 2, 0, 0, 0, -112, 119, 83, -34, 0, 0, 0, 12, 73, 68, 65, 84, 120, -100, 99, &
            -8, -49, -64, 0, 0, 3, 1, 1, 0, -55, -2, -110, -17, 0, 0, 0, 0, 73, 69, 78, 68, -82, 66, 96, -126], int8)
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?><Types ' // &
            'xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default Extension="xml" ' // &
            'ContentType="application/xml"/><Default Extension="rels" ContentType="application/' // &
            'vnd.openxmlformats-package.relationships+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes(PKG // '<Relationship Id="rId1" Type="' // RELS // &
            'officeDocument" Target="ppt/presentation.xml"/></Relationships>'))
        call zip_add(z, "ppt/_rels/presentation.xml.rels", str_to_bytes(PKG // '<Relationship Id="rId2" ' // &
            'Type="' // RELS // 'slide" Target="slides/slide1.xml"/><Relationship Id="rId3" Type="' // RELS // &
            'slide" Target="slides/slide2.xml"/><Relationship Id="rId4" Type="' // RELS // &
            'slide" Target="slides/slide3.xml"/></Relationships>'))
        call zip_add(z, "ppt/presentation.xml", str_to_bytes('<p:presentation ' // NSP // '><p:sldIdLst>' // &
            '<p:sldId id="256" r:id="rId2"/><p:sldId id="257" r:id="rId3"/><p:sldId id="258" r:id="rId4"/>' // &
            '</p:sldIdLst><p:sldSz cx="9144000" cy="6858000"/></p:presentation>'))
        call zip_add(z, "ppt/slideLayouts/slideLayout1.xml", str_to_bytes('<p:sldLayout ' // NSP // '><p:cSld>' // &
            '<p:spTree><p:sp><p:nvSpPr><p:cNvPr id="2" name="Title 1"/><p:cNvSpPr/><p:nvPr><p:ph type="title"/>' // &
            '</p:nvPr></p:nvSpPr><p:spPr><a:xfrm><a:off x="0" y="0"/><a:ext cx="9144000" cy="914400"/></a:xfrm>' // &
            '</p:spPr></p:sp></p:spTree></p:cSld></p:sldLayout>'))
        do k = 1, 3
            call zip_add(z, "ppt/slides/slide" // achar(48 + k) // ".xml", str_to_bytes('<p:sld ' // NSP // &
                '><p:cSld><p:spTree><p:sp><p:nvSpPr><p:cNvPr id="2" name="T"/><p:cNvSpPr/><p:nvPr/></p:nvSpPr>' // &
                '<p:spPr><a:xfrm><a:off x="0" y="0"/><a:ext cx="914400" cy="914400"/></a:xfrm></p:spPr><p:txBody>' // &
                '<a:bodyPr/><a:p><a:r><a:t>' // trim(names(k)) // '</a:t></a:r></a:p></p:txBody></p:sp>' // &
                '</p:spTree></p:cSld></p:sld>'))
            call zip_add(z, "ppt/slides/_rels/slide" // achar(48 + k) // ".xml.rels", str_to_bytes(PKG // &
                '<Relationship Id="rId1" Type="' // RELS // 'slideLayout" Target="../slideLayouts/slideLayout1.xml"/>' // &
                '</Relationships>'))
        end do
        call zip_finish(z, bytes)
        call pptx_open(bytes, d, st)
        call check(st%ok() .and. size(d%slides) == 3, "three slides")
        if (.not. st%ok()) return
        call pptx_slide_move(d, 3, 1, st)
        call check(st%ok() .and. first_text(d, 1) == "three" .and. first_text(d, 2) == "one", "the third slide first")
        call pptx_slide_delete(d, 2, st)
        call check(st%ok() .and. size(d%slides) == 2 .and. first_text(d, 2) == "two", "the old first deleted")
        call pptx_slide_duplicate(d, 1, st)
        call check(st%ok() .and. size(d%slides) == 3 .and. first_text(d, 2) == "three" .and. first_text(d, 3) == "two", &
            "the first slide duplicated after it")
        call pptx_slide_new(d, 3, st)
        call check(st%ok() .and. size(d%slides) == 4, "a new slide at the end")
        if (size(d%slides) == 4) call check(size(d%slides(4)%shapes) == 1, "with the layout's title placeholder")
        ! a table and a picture inserted on the first slide, kept in the file
        call pptx_table_add(d, 1, 2, 3, k, st)
        call check(st%ok() .and. k > 0, "a table inserted on a slide")
        ! the table's frame moved to the top left corner
        spec = shape_spec_t()
        spec%x = 12700_int64
        spec%y = 25400_int64
        call d%shape_set(1, k, spec, st)
        call check(st%ok(), "a table's frame moved")
        call pptx_picture_add(d, 1, PNG, "png", 914400_int64, 457200_int64, k, st)
        call check(st%ok() .and. k > 0, "a picture inserted on a slide")
        call d%save(dir // "/inserts.pptx", st)
        call pptx_open_file(dir // "/inserts.pptx", e, st)
        call check(st%ok(), "the deck with them opens again")
        if (.not. st%ok()) return
        t = 0
        do k = 1, size(e%slides(1)%shapes)
            associate (sh => e%shapes(e%slides(1)%shapes(k)))
                if (.not. allocated(sh%blocks)) cycle
                if (size(sh%blocks) == 0) cycle
                if (e%blocks(sh%blocks(1))%kind == BLOCK_TABLE) then
                    t = e%blocks(sh%blocks(1))%index
                    call check(sh%x == 12700 .and. sh%y == 25400, "the table where it was moved")
                end if
            end associate
        end do
        call check(t > 0, "its table")
        if (t > 0) call check(size(e%tables(t)%rows) == 2 .and. size(e%tables(t)%rows(1)%cells) == 3, &
            "of two rows and three columns")
        if (t > 0) then
            ! a row added below the first and one deleted again
            q = e%blocks(e%tables(t)%rows(1)%cells(1)%blocks(1))%index
            call e%insert_row(q, .true., st)
            call check(st%ok() .and. size(e%tables(t)%rows) == 3 .and. size(e%tables(t)%rows(2)%cells) == 3, &
                "a row inserted into a slide table")
            q = e%blocks(e%tables(t)%rows(2)%cells(1)%blocks(1))%index
            call e%delete_row(q, st)
            call check(st%ok() .and. size(e%tables(t)%rows) == 2, "and deleted")
        end if
        call check(count(e%shapes(e%slides(1)%shapes)%kind == SHAPE_PICTURE) == 1, "and its picture")
    end subroutine check_slide_ops

    function first_text(d, k) result(t)
        !! The first run's text of slide k's first shape.
        type(pptx_t), intent(in) :: d
        integer, intent(in) :: k
        character(len=:), allocatable :: t
        integer :: q
        t = ""
        if (k > size(d%slides)) return
        if (size(d%slides(k)%shapes) == 0) return
        associate (sh => d%shapes(d%slides(k)%shapes(1)))
            if (.not. allocated(sh%blocks)) return
            if (size(sh%blocks) == 0) return
            q = d%blocks(sh%blocks(1))%index
            t = d%runs(d%paras(q)%first_run)%text
        end associate
    end function first_text

    subroutine check_bevels()
        !! A shape bevelled at an angle 5 points wide, and a picture with
        !! the default bevel.
        use fortstd, only: str_to_bytes
        use fortzip, only: zip_writer_t, zip_add, zip_finish
        character(*), parameter :: NSP = 'xmlns:p="http://schemas.openxmlformats.org/presentationml/2006/main" ' // &
            'xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" ' // &
            'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"'
        character(*), parameter :: RELS = 'http://schemas.openxmlformats.org/officeDocument/2006/relationships/'
        character(*), parameter :: PKG = '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/' // &
            'relationships">'
        type(zip_writer_t) :: z
        integer(int8), allocatable :: bytes(:)
        type(pptx_t) :: d
        type(status_t) :: st
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?><Types ' // &
            'xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default Extension="xml" ' // &
            'ContentType="application/xml"/><Default Extension="rels" ContentType="application/' // &
            'vnd.openxmlformats-package.relationships+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes(PKG // '<Relationship Id="rId1" Type="' // RELS // &
            'officeDocument" Target="ppt/presentation.xml"/></Relationships>'))
        call zip_add(z, "ppt/_rels/presentation.xml.rels", str_to_bytes(PKG // '<Relationship Id="rId2" ' // &
            'Type="' // RELS // 'slide" Target="slides/slide1.xml"/></Relationships>'))
        call zip_add(z, "ppt/presentation.xml", str_to_bytes('<p:presentation ' // NSP // '><p:sldIdLst>' // &
            '<p:sldId id="256" r:id="rId2"/></p:sldIdLst><p:sldSz cx="9144000" cy="6858000"/></p:presentation>'))
        call zip_add(z, "ppt/slides/_rels/slide1.xml.rels", str_to_bytes(PKG // '<Relationship Id="rId1" ' // &
            'Type="' // RELS // 'image" Target="../media/a.png"/></Relationships>'))
        call zip_add(z, "ppt/slides/slide1.xml", str_to_bytes('<p:sld ' // NSP // '><p:cSld><p:spTree>' // &
            '<p:sp><p:nvSpPr><p:cNvPr id="2" name="Box"/><p:cNvSpPr/><p:nvPr/></p:nvSpPr><p:spPr><a:xfrm>' // &
            '<a:off x="0" y="0"/><a:ext cx="914400" cy="914400"/></a:xfrm><a:prstGeom prst="rect"/>' // &
            '<a:solidFill><a:srgbClr val="FF0000"/></a:solidFill><a:sp3d><a:bevelT w="63500" prst="angle"/>' // &
            '</a:sp3d></p:spPr></p:sp><p:pic><p:nvPicPr><p:cNvPr id="3" name="Pic"/><p:cNvPicPr/><p:nvPr/>' // &
            '</p:nvPicPr><p:blipFill><a:blip r:embed="rId1"/></p:blipFill><p:spPr><a:xfrm><a:off x="0" ' // &
            'y="914400"/><a:ext cx="914400" cy="914400"/></a:xfrm><a:prstGeom prst="ellipse"/><a:sp3d>' // &
            '<a:bevelT/></a:sp3d></p:spPr></p:pic></p:spTree></p:cSld></p:sld>'))
        call zip_finish(z, bytes)
        call pptx_open(bytes, d, st)
        call check(st%ok(), "a slide with bevels opens")
        if (.not. st%ok()) return
        call check(d%shapes(d%slides(1)%shapes(1))%bevel == "angle" .and. &
            d%shapes(d%slides(1)%shapes(1))%bevel_w == 63500, "a shape bevelled at an angle 5 points wide")
        call check(d%shapes(d%slides(1)%shapes(2))%bevel == "circle" .and. &
            d%shapes(d%slides(1)%shapes(2))%bevel_w == 76200, "a picture with the default bevel")
    end subroutine check_bevels

    subroutine check_slide_actions()
        !! Clicks in a slide show: a shape that jumps to the second slide,
        !! one that ends the show, and a run linked to a web address.
        use fortstd, only: str_to_bytes
        use fortzip, only: zip_writer_t, zip_add, zip_finish
        character(*), parameter :: NSP = 'xmlns:p="http://schemas.openxmlformats.org/presentationml/2006/main" ' // &
            'xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" ' // &
            'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"'
        character(*), parameter :: RELS = 'http://schemas.openxmlformats.org/officeDocument/2006/relationships/'
        character(*), parameter :: PKG = '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/' // &
            'relationships">'
        type(zip_writer_t) :: z
        integer(int8), allocatable :: bytes(:)
        type(pptx_t) :: d
        type(status_t) :: st
        integer :: q
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?><Types ' // &
            'xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default Extension="xml" ' // &
            'ContentType="application/xml"/><Default Extension="rels" ContentType="application/' // &
            'vnd.openxmlformats-package.relationships+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes(PKG // '<Relationship Id="rId1" Type="' // RELS // &
            'officeDocument" Target="ppt/presentation.xml"/></Relationships>'))
        call zip_add(z, "ppt/_rels/presentation.xml.rels", str_to_bytes(PKG // '<Relationship Id="rId2" ' // &
            'Type="' // RELS // 'slide" Target="slides/slide1.xml"/><Relationship Id="rId3" Type="' // RELS // &
            'slide" Target="slides/slide2.xml"/></Relationships>'))
        call zip_add(z, "ppt/presentation.xml", str_to_bytes('<p:presentation ' // NSP // '><p:sldIdLst>' // &
            '<p:sldId id="256" r:id="rId2"/><p:sldId id="257" r:id="rId3"/></p:sldIdLst><p:sldSz cx="9144000" ' // &
            'cy="6858000"/></p:presentation>'))
        call zip_add(z, "ppt/slides/_rels/slide1.xml.rels", str_to_bytes(PKG // '<Relationship Id="rId1" ' // &
            'Type="' // RELS // 'slide" Target="slide2.xml"/><Relationship Id="rId2" Type="' // RELS // &
            'hyperlink" Target="https://example.org/" TargetMode="External"/></Relationships>'))
        call zip_add(z, "ppt/slides/slide1.xml", str_to_bytes('<p:sld ' // NSP // '><p:cSld><p:spTree>' // &
            '<p:sp><p:nvSpPr><p:cNvPr id="2" name="Jump"><a:hlinkClick r:id="rId1" action="ppaction://' // &
            'hlinksldjump"/></p:cNvPr><p:cNvSpPr/><p:nvPr/></p:nvSpPr><p:spPr><a:xfrm><a:off x="0" y="0"/>' // &
            '<a:ext cx="914400" cy="914400"/></a:xfrm><a:prstGeom prst="rect"/><a:solidFill><a:srgbClr ' // &
            'val="FF0000"/></a:solidFill></p:spPr></p:sp><p:sp><p:nvSpPr><p:cNvPr id="3" name="End">' // &
            '<a:hlinkClick r:id="" action="ppaction://hlinkshowjump?jump=endshow"/></p:cNvPr><p:cNvSpPr/>' // &
            '<p:nvPr/></p:nvSpPr><p:spPr><a:xfrm><a:off x="0" y="914400"/><a:ext cx="914400" cy="914400"/>' // &
            '</a:xfrm><a:prstGeom prst="rect"/></p:spPr><p:txBody><a:bodyPr/><a:p><a:pPr><a:buChar char="-"/>' // &
            '</a:pPr><a:r><a:rPr><a:solidFill><a:srgbClr val="112233"/></a:solidFill></a:rPr><a:t></a:t></a:r>' // &
            '<a:r><a:rPr>' // &
            '<a:hlinkClick r:id="rId2"/></a:rPr><a:t>web</a:t></a:r></a:p><a:p><a:pPr><a:buChar char="-"/>' // &
            '</a:pPr><a:r><a:rPr><a:hlinkClick r:id="rId2"/></a:rPr><a:t>link</a:t></a:r></a:p>' // &
            '</p:txBody></p:sp></p:spTree>' // &
            '</p:cSld></p:sld>'))
        call zip_add(z, "ppt/slides/slide2.xml", str_to_bytes('<p:sld ' // NSP // '><p:cSld><p:spTree/>' // &
            '</p:cSld></p:sld>'))
        call zip_finish(z, bytes)
        call pptx_open(bytes, d, st)
        call check(st%ok(), "a slide with actions opens")
        if (.not. st%ok()) return
        call check(d%shapes(d%slides(1)%shapes(1))%action == "slide:2", "a shape that jumps to the second slide")
        call check(d%shapes(d%slides(1)%shapes(2))%action == "end", "a shape that ends the show")
        q = d%blocks(d%shapes(d%slides(1)%shapes(2))%blocks(1))%index
        call check(d%runs(d%paras(q)%first_run + 1)%link == "url:https://example.org/", "a run linked to a web address")
        q = d%blocks(d%shapes(d%slides(1)%shapes(2))%blocks(2))%index
        call check(d%paras(q)%label_rp%color /= d%theme_colors(11), "a bullet before a link not in the link's colour")
        call check(.not. d%para_space_max, "slides add a paragraph's space before to the space after the one above")
    end subroutine check_slide_actions

    subroutine check_slide_effects()
        !! A slide pushed in upwards that goes on by itself after three
        !! seconds, in a show that loops: on the first click a shape flies
        !! in from the bottom, and after it, without a click, it fades out
        !! a quarter second after the fly ends; on the second it moves
        !! along a line and a curve.
        use fortstd, only: str_to_bytes
        use fortzip, only: zip_writer_t, zip_add, zip_finish
        character(*), parameter :: NSP = 'xmlns:p="http://schemas.openxmlformats.org/presentationml/2006/main" ' // &
            'xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" ' // &
            'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"'
        character(*), parameter :: RELS = 'http://schemas.openxmlformats.org/officeDocument/2006/relationships/'
        character(*), parameter :: PKG = '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/' // &
            'relationships">'
        type(zip_writer_t) :: z
        integer(int8), allocatable :: bytes(:)
        type(pptx_t) :: d
        type(status_t) :: st
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?><Types ' // &
            'xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default Extension="xml" ' // &
            'ContentType="application/xml"/><Default Extension="rels" ContentType="application/' // &
            'vnd.openxmlformats-package.relationships+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes(PKG // '<Relationship Id="rId1" Type="' // RELS // &
            'officeDocument" Target="ppt/presentation.xml"/></Relationships>'))
        call zip_add(z, "ppt/_rels/presentation.xml.rels", str_to_bytes(PKG // '<Relationship Id="rId2" ' // &
            'Type="' // RELS // 'slide" Target="slides/slide1.xml"/><Relationship Id="rId3" Type="' // RELS // &
            'presProps" Target="presProps.xml"/></Relationships>'))
        call zip_add(z, "ppt/presProps.xml", str_to_bytes('<p:presentationPr ' // NSP // '><p:showPr ' // &
            'loop="1" showNarration="1"/></p:presentationPr>'))
        call zip_add(z, "ppt/presentation.xml", str_to_bytes('<p:presentation ' // NSP // '><p:sldIdLst>' // &
            '<p:sldId id="256" r:id="rId2"/></p:sldIdLst><p:sldSz cx="9144000" cy="6858000"/></p:presentation>'))
        call zip_add(z, "ppt/slides/slide1.xml", str_to_bytes('<p:sld ' // NSP // '><p:cSld><p:spTree>' // &
            '<p:sp><p:nvSpPr><p:cNvPr id="2" name="Box"/><p:cNvSpPr/><p:nvPr/></p:nvSpPr><p:spPr><a:xfrm>' // &
            '<a:off x="0" y="0"/><a:ext cx="914400" cy="914400"/></a:xfrm><a:prstGeom prst="rect"/>' // &
            '<a:solidFill><a:srgbClr val="FF0000"/></a:solidFill></p:spPr></p:sp></p:spTree></p:cSld>' // &
            '<p:transition spd="med" advTm="3000"><p:push dir="u"/>' // &
            '</p:transition><p:timing><p:tnLst><p:par><p:cTn id="1" nodeType="tmRoot"><p:childTnLst><p:seq>' // &
            '<p:cTn id="2" nodeType="mainSeq"><p:childTnLst><p:par><p:cTn id="3" fill="hold"><p:stCondLst>' // &
            '<p:cond delay="indefinite"/></p:stCondLst><p:childTnLst><p:par><p:cTn id="4" fill="hold">' // &
            '<p:stCondLst><p:cond delay="0"/></p:stCondLst><p:childTnLst><p:par><p:cTn id="5" presetID="2" ' // &
            'presetClass="entr" presetSubtype="4" nodeType="clickEffect"><p:stCondLst><p:cond delay="0"/>' // &
            '</p:stCondLst><p:childTnLst><p:set><p:cBhvr><p:cTn id="6" dur="1"/><p:tgtEl><p:spTgt spid="2"/>' // &
            '</p:tgtEl><p:attrNameLst><p:attrName>style.visibility</p:attrName></p:attrNameLst></p:cBhvr><p:to>' // &
            '<p:strVal val="visible"/></p:to></p:set><p:anim calcmode="lin" valueType="num"><p:cBhvr ' // &
            'additive="base"><p:cTn id="7" dur="500" decel="100000"/><p:tgtEl><p:spTgt spid="2"/></p:tgtEl>' // &
            '<p:attrNameLst><p:attrName>ppt_y</p:attrName></p:attrNameLst></p:cBhvr><p:tavLst><p:tav tm="0">' // &
            '<p:val><p:strVal val="1+#ppt_h/2"/></p:val></p:tav><p:tav tm="100000"><p:val><p:strVal ' // &
            'val="#ppt_y"/></p:val></p:tav></p:tavLst></p:anim></p:childTnLst></p:cTn></p:par></p:childTnLst>' // &
            '</p:cTn></p:par></p:childTnLst></p:cTn></p:par><p:par><p:cTn id="8" fill="hold"><p:stCondLst>' // &
            '<p:cond delay="indefinite"/></p:stCondLst><p:childTnLst><p:par><p:cTn id="9"><p:stCondLst>' // &
            '<p:cond delay="250"/></p:stCondLst><p:childTnLst><p:par><p:cTn id="10" presetID="10" ' // &
            'presetClass="exit" nodeType="afterEffect"><p:childTnLst><p:animEffect transition="out" ' // &
            'filter="fade"><p:cBhvr><p:cTn id="11" dur="400"/><p:tgtEl><p:spTgt spid="2"/></p:tgtEl></p:cBhvr>' // &
            '</p:animEffect></p:childTnLst></p:cTn></p:par></p:childTnLst></p:cTn></p:par></p:childTnLst>' // &
            '</p:cTn></p:par><p:par><p:cTn id="12" fill="hold"><p:stCondLst><p:cond delay="indefinite"/>' // &
            '</p:stCondLst><p:childTnLst><p:par><p:cTn id="13"><p:childTnLst><p:par><p:cTn id="14" ' // &
            'presetID="0" presetClass="path" nodeType="clickEffect"><p:childTnLst><p:animMotion origin="layout" ' // &
            'path="M 0 0 L 0.25 0 C 0.25 0.1 0.25 0.1 0.25 0.2 E"><p:cBhvr><p:cTn id="15" dur="2000"/><p:tgtEl>' // &
            '<p:spTgt spid="2"/></p:tgtEl></p:cBhvr></p:animMotion><p:animClr clrSpc="hsl" dir="cw"><p:cBhvr>' // &
            '<p:cTn id="16" dur="500"/><p:tgtEl><p:spTgt spid="2"/></p:tgtEl><p:attrNameLst><p:attrName>' // &
            'fillcolor</p:attrName></p:attrNameLst></p:cBhvr><p:by><p:hsl h="0" s="12549" l="25098"/></p:by>' // &
            '</p:animClr></p:childTnLst></p:cTn></p:par>' // &
            '</p:childTnLst></p:cTn></p:par></p:childTnLst></p:cTn></p:par></p:childTnLst></p:cTn></p:seq>' // &
            '</p:childTnLst></p:cTn></p:par></p:tnLst></p:timing></p:sld>'))
        call zip_finish(z, bytes)
        call pptx_open(bytes, d, st)
        call check(st%ok(), "a slide with effects opens")
        if (.not. st%ok()) return
        call check(d%show_loop, "the show loops")
        call check(d%slides(1)%transition == "push" .and. d%slides(1)%transition_dir == "u" .and. &
            d%slides(1)%transition_ms == 750 .and. d%slides(1)%advance_ms == 3000, &
            "pushed up in 750 ms, on after three seconds")
        call check(size(d%slides(1)%effects) == 3, "three effects")
        if (size(d%slides(1)%effects) /= 3) return
        associate (path => d%slides(1)%effects(3))
            call check(path%class == "path" .and. path%step == 2 .and. size(path%motions) == 2, &
                "a motion path and a colour change on the second click")
            if (size(path%motions) == 2) call check(path%motions(2)%kind == "colour" .and. &
                path%motions(2)%attr == "fillcolor" .and. abs(path%motions(2)%hsl_by(3) - 0.25098) < 1e-5 .and. &
                path%motions(2)%colour_to == -1, "the fill lightened by a quarter")
            if (size(path%motions) == 2) call check(path%motions(1)%kind == "motion" .and. &
                size(path%motions(1)%path, 2) == 18 .and. all(abs(path%motions(1)%path(:, 2) - [0.25, 0.0]) < 1e-6) &
                .and. all(abs(path%motions(1)%path(:, 18) - [0.25, 0.2]) < 1e-6), &
                "its line and its curve flattened into points")
        end associate
        associate (fly => d%slides(1)%effects(1), fade => d%slides(1)%effects(2))
            call check(fly%class == "entr" .and. fly%preset == 2 .and. fly%subtype == 4 .and. fly%step == 1 .and. &
                fly%start_ms == 0 .and. fly%shape == d%slides(1)%shapes(1), "the fly in on the first click")
            call check(size(fly%motions) == 2, "the fly sets and moves")
            if (size(fly%motions) == 2) then
                call check(fly%motions(1)%kind == "set" .and. fly%motions(1)%values(1) == "visible", &
                    "the fly shows the shape")
                call check(fly%motions(2)%kind == "anim" .and. fly%motions(2)%attr == "ppt_y" .and. &
                    fly%motions(2)%dur_ms == 500 .and. abs(fly%motions(2)%decel - 1.0) < 1e-6 .and. &
                    fly%motions(2)%values(1) == "1+#ppt_h/2" .and. fly%motions(2)%values(2) == "#ppt_y" .and. &
                    abs(fly%motions(2)%times(2) - 1.0) < 1e-6, "the fly moves up from below the slide")
            end if
            call check(fade%class == "exit" .and. fade%step == 1 .and. fade%start_ms == 750, &
                "the fade follows the fly a quarter second after it ends, without a click")
            call check(size(fade%motions) == 1, "the fade has one filter")
            if (size(fade%motions) == 1) call check(fade%motions(1)%kind == "filter" .and. &
                fade%motions(1)%filter == "fade" .and. fade%motions(1)%out .and. fade%motions(1)%dur_ms == 400, &
                "the fade filter runs out in 400 ms")
        end associate
    end subroutine check_slide_effects

    function timing_click(id, cls, node, spid, range) result(x)
        !! One click's group of a single effect.
        integer, intent(in) :: id, spid
        character(*), intent(in) :: cls, node, range
        character(len=:), allocatable :: x
        x = '<p:par><p:cTn id="' // timing_num(100 + id) // '" fill="hold"><p:childTnLst><p:par><p:cTn id="' // &
            timing_num(200 + id) // '"><p:childTnLst>' // timing_effect(id, cls, node, spid, range) // &
            '</p:childTnLst></p:cTn></p:par></p:childTnLst></p:cTn></p:par>'
    end function timing_click
    function timing_effect(id, cls, node, spid, range) result(x)
        integer, intent(in) :: id, spid
        character(*), intent(in) :: cls, node, range
        character(len=:), allocatable :: x
        x = '<p:par><p:cTn id="' // timing_num(id) // '" presetID="1" presetClass="' // cls // '" nodeType="' // &
            node // '"><p:childTnLst><p:set><p:cBhvr><p:cTn id="' // timing_num(300 + id) // '"/><p:tgtEl>' // &
            '<p:spTgt spid="' // timing_num(spid) // '">' // range // '</p:spTgt></p:tgtEl></p:cBhvr></p:set>' // &
            '</p:childTnLst></p:cTn></p:par>'
    end function timing_effect
    function timing_num(n) result(s)
        integer, intent(in) :: n
        character(len=:), allocatable :: s
        character(len=12) :: t
        write (t, '(i0)') n
        s = trim(t)
    end function timing_num

    subroutine check_slide_media()
        !! A slide with a video embedded through p14:media that starts by
        !! itself, and a sound linked outside the deck, which is left out.
        use fortstd, only: str_to_bytes
        use fortzip, only: zip_writer_t, zip_add, zip_finish
        character(*), parameter :: NSP = 'xmlns:p="http://schemas.openxmlformats.org/presentationml/2006/main" ' // &
            'xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" ' // &
            'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships" ' // &
            'xmlns:p14="http://schemas.microsoft.com/office/powerpoint/2010/main"'
        character(*), parameter :: RELS = 'http://schemas.openxmlformats.org/officeDocument/2006/relationships/'
        character(*), parameter :: PKG = '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/' // &
            'relationships">'
        character(*), parameter :: PIC = '<p:blipFill><a:blip r:embed="rId3"/><a:stretch/></p:blipFill><p:spPr>' // &
            '<a:xfrm><a:off x="0" y="0"/><a:ext cx="914400" cy="914400"/></a:xfrm><a:prstGeom prst="rect"/>' // &
            '</p:spPr></p:pic>'
        type(zip_writer_t) :: z
        integer(int8), allocatable :: bytes(:)
        type(pptx_t) :: d
        type(status_t) :: st
        integer :: v
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?><Types ' // &
            'xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default Extension="xml" ' // &
            'ContentType="application/xml"/><Default Extension="rels" ContentType="application/' // &
            'vnd.openxmlformats-package.relationships+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes(PKG // '<Relationship Id="rId1" Type="' // RELS // &
            'officeDocument" Target="ppt/presentation.xml"/></Relationships>'))
        call zip_add(z, "ppt/_rels/presentation.xml.rels", str_to_bytes(PKG // '<Relationship Id="rId2" ' // &
            'Type="' // RELS // 'slide" Target="slides/slide1.xml"/></Relationships>'))
        call zip_add(z, "ppt/presentation.xml", str_to_bytes('<p:presentation ' // NSP // '><p:sldIdLst>' // &
            '<p:sldId id="256" r:id="rId2"/></p:sldIdLst><p:sldSz cx="9144000" cy="6858000"/></p:presentation>'))
        call zip_add(z, "ppt/slides/slide1.xml", str_to_bytes('<p:sld ' // NSP // '><p:cSld><p:spTree>' // &
            '<p:pic><p:nvPicPr><p:cNvPr id="4" name="Clip"/><p:cNvPicPr/><p:nvPr><a:videoFile r:link="rId1"/>' // &
            '<p:extLst><p:ext uri="{DAA4B4D4-6D71-4841-9C94-3DE7FCFB9230}"><p14:media r:embed="rId2"/></p:ext>' // &
            '</p:extLst></p:nvPr></p:nvPicPr>' // PIC // &
            '<p:pic><p:nvPicPr><p:cNvPr id="5" name="Tune"/><p:cNvPicPr/><p:nvPr><a:audioFile r:link="rId4"/>' // &
            '</p:nvPr></p:nvPicPr>' // PIC // '</p:spTree></p:cSld><p:timing><p:tnLst><p:par><p:cTn id="1" ' // &
            'nodeType="tmRoot"><p:childTnLst><p:seq><p:cTn id="2" nodeType="mainSeq"><p:childTnLst><p:par>' // &
            '<p:cTn id="3"><p:stCondLst><p:cond delay="indefinite"/><p:cond evt="onBegin" delay="0"/>' // &
            '</p:stCondLst><p:childTnLst><p:par><p:cTn id="4" presetClass="mediacall" nodeType="afterEffect">' // &
            '<p:childTnLst><p:cmd type="call" cmd="playFrom(0.0)"><p:cBhvr><p:cTn id="5" dur="1"/><p:tgtEl>' // &
            '<p:spTgt spid="4"/></p:tgtEl></p:cBhvr></p:cmd></p:childTnLst></p:cTn></p:par></p:childTnLst>' // &
            '</p:cTn></p:par></p:childTnLst></p:cTn></p:seq></p:childTnLst></p:cTn></p:par></p:tnLst>' // &
            '</p:timing></p:sld>'))
        call zip_add(z, "ppt/slides/_rels/slide1.xml.rels", str_to_bytes(PKG // '<Relationship Id="rId1" ' // &
            'Type="' // RELS // 'video" Target="../media/clip.mp4"/><Relationship Id="rId2" Type="http://' // &
            'schemas.microsoft.com/office/2007/relationships/media" Target="../media/clip.mp4"/><Relationship ' // &
            'Id="rId3" Type="' // RELS // 'image" Target="../media/poster.png"/><Relationship Id="rId4" Type="' // &
            RELS // 'audio" Target="file:///C:/tune.mp3" TargetMode="External"/></Relationships>'))
        call zip_finish(z, bytes)
        call pptx_open(bytes, d, st)
        call check(st%ok(), "a slide with a video opens")
        if (.not. st%ok()) return
        call check(size(d%slides(1)%shapes) == 2, "the video and the sound as pictures")
        if (size(d%slides(1)%shapes) /= 2) return
        v = d%slides(1)%shapes(1)
        call check(allocated(d%shapes(v)%media), "the video's part")
        if (allocated(d%shapes(v)%media)) call check(d%shapes(v)%media == "ppt/media/clip.mp4" .and. &
            d%shapes(v)%video .and. d%shapes(v)%autoplay, "an embedded video that starts by itself")
        call check(.not. allocated(d%shapes(d%slides(1)%shapes(2))%media), "a sound outside the deck left out")
    end subroutine check_slide_media

    subroutine check_slide_table()
        !! A table of three rows on a slide with the deck's table style: the
        !! frame, the grid in twips, the header row's fill and bold white
        !! text from the style, a banded row's fill, a cell spanning two
        !! columns, one spanning two rows, and a cell's own margin and bottom
        !! line.
        use fortstd, only: str_to_bytes
        use fortzip, only: zip_writer_t, zip_add, zip_finish
        use fortdoc, only: SHAPE_TABLE, EDGE_LEFT, EDGE_BOTTOM, BORDER_SINGLE
        character(*), parameter :: NSP = 'xmlns:p="http://schemas.openxmlformats.org/presentationml/2006/main" ' // &
            'xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" ' // &
            'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"'
        character(*), parameter :: RELS = 'http://schemas.openxmlformats.org/officeDocument/2006/relationships/'
        character(*), parameter :: PKG = '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/' // &
            'relationships">'
        type(zip_writer_t) :: z
        integer(int8), allocatable :: bytes(:)
        type(pptx_t) :: d
        type(status_t) :: st
        integer :: sh, t, q
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?><Types ' // &
            'xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default Extension="xml" ' // &
            'ContentType="application/xml"/><Default Extension="rels" ContentType="application/' // &
            'vnd.openxmlformats-package.relationships+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes(PKG // '<Relationship Id="rId1" Type="' // RELS // &
            'officeDocument" Target="ppt/presentation.xml"/></Relationships>'))
        call zip_add(z, "ppt/_rels/presentation.xml.rels", str_to_bytes(PKG // '<Relationship Id="rId2" ' // &
            'Type="' // RELS // 'slide" Target="slides/slide1.xml"/></Relationships>'))
        call zip_add(z, "ppt/presentation.xml", str_to_bytes('<p:presentation ' // NSP // '><p:sldIdLst>' // &
            '<p:sldId id="256" r:id="rId2"/></p:sldIdLst><p:sldSz cx="9144000" cy="6858000"/></p:presentation>'))
        call zip_add(z, "ppt/tableStyles.xml", str_to_bytes('<a:tblStyleLst xmlns:a="http://schemas.' // &
            'openxmlformats.org/drawingml/2006/main" def="{S1}"><a:tblStyle styleId="{S1}" styleName="Test">' // &
            '<a:wholeTbl><a:tcStyle><a:fill><a:solidFill><a:srgbClr val="EEEEEE"/></a:solidFill></a:fill>' // &
            '</a:tcStyle></a:wholeTbl><a:band1H><a:tcStyle><a:fill><a:solidFill><a:srgbClr val="CCCCCC"/>' // &
            '</a:solidFill></a:fill></a:tcStyle></a:band1H><a:firstRow><a:tcTxStyle b="on"><a:srgbClr ' // &
            'val="FFFFFF"/></a:tcTxStyle><a:tcStyle><a:fill><a:solidFill><a:srgbClr val="0000FF"/></a:solidFill>' // &
            '</a:fill></a:tcStyle></a:firstRow></a:tblStyle></a:tblStyleLst>'))
        call zip_add(z, "ppt/slides/slide1.xml", str_to_bytes('<p:sld ' // NSP // '><p:cSld><p:spTree>' // &
            '<p:graphicFrame><p:nvGraphicFramePr><p:cNvPr id="4" name="Table"/><p:cNvGraphicFramePr/><p:nvPr/>' // &
            '</p:nvGraphicFramePr><p:xfrm><a:off x="914400" y="914400"/><a:ext cx="3048000" cy="741680"/>' // &
            '</p:xfrm><a:graphic><a:graphicData uri="http://schemas.openxmlformats.org/drawingml/2006/table">' // &
            '<a:tbl><a:tblPr firstRow="1" bandRow="1"><a:tableStyleId>{S1}</a:tableStyleId></a:tblPr><a:tblGrid><a:gridCol w="1524000"/><a:gridCol ' // &
            'w="1524000"/></a:tblGrid><a:tr h="370840"><a:tc gridSpan="2"><a:txBody><a:bodyPr/><a:p><a:r>' // &
            '<a:t>Head</a:t></a:r></a:p></a:txBody><a:tcPr/></a:tc><a:tc hMerge="1"><a:txBody><a:bodyPr/>' // &
            '<a:p/></a:txBody><a:tcPr/></a:tc></a:tr><a:tr h="370840"><a:tc rowSpan="2"><a:txBody><a:bodyPr/><a:p><a:r>' // &
            '<a:t>a</a:t></a:r></a:p></a:txBody><a:tcPr marL="182880"><a:lnB w="25400"><a:solidFill>' // &
            '<a:srgbClr val="FF0000"/></a:solidFill></a:lnB></a:tcPr></a:tc><a:tc><a:txBody><a:bodyPr/><a:p>' // &
            '<a:r><a:t>b</a:t></a:r></a:p></a:txBody><a:tcPr/></a:tc></a:tr><a:tr h="370840"><a:tc vMerge="1">' // &
            '<a:txBody><a:bodyPr/><a:p/></a:txBody><a:tcPr/></a:tc><a:tc><a:txBody><a:bodyPr/><a:p><a:r>' // &
            '<a:t>d</a:t></a:r></a:p></a:txBody><a:tcPr/></a:tc></a:tr></a:tbl></a:graphicData>' // &
            '</a:graphic></p:graphicFrame><p:graphicFrame><p:nvGraphicFramePr><p:cNvPr id="5" name="Plain"/>' // &
            '<p:cNvGraphicFramePr/><p:nvPr/></p:nvGraphicFramePr><p:xfrm><a:off x="914400" y="2743200"/>' // &
            '<a:ext cx="1524000" cy="370840"/></p:xfrm><a:graphic><a:graphicData uri="http://schemas.' // &
            'openxmlformats.org/drawingml/2006/table"><a:tbl><a:tblPr firstRow="1"/><a:tblGrid><a:gridCol ' // &
            'w="1524000"/></a:tblGrid><a:tr h="370840"><a:tc><a:txBody><a:bodyPr/><a:p><a:r><a:t>c</a:t></a:r>' // &
            '</a:p></a:txBody><a:tcPr/></a:tc></a:tr></a:tbl></a:graphicData></a:graphic></p:graphicFrame>' // &
            '<p:graphicFrame><p:nvGraphicFramePr><p:cNvPr id="6" name="Grid"/><p:cNvGraphicFramePr/><p:nvPr/>' // &
            '</p:nvGraphicFramePr><p:xfrm><a:off x="914400" y="3657600"/><a:ext cx="1524000" cy="370840"/></p:xfrm>' // &
            '<a:graphic><a:graphicData uri="http://schemas.openxmlformats.org/drawingml/2006/table"><a:tbl><a:tblPr>' // &
            '<a:tableStyleId>{5940675A-B579-460E-94D1-54222C63F5DA}</a:tableStyleId></a:tblPr><a:tblGrid>' // &
            '<a:gridCol w="1524000"/></a:tblGrid><a:tr h="370840"><a:tc><a:txBody><a:bodyPr/><a:p><a:r><a:t>g' // &
            '</a:t></a:r></a:p></a:txBody><a:tcPr/></a:tc></a:tr></a:tbl></a:graphicData></a:graphic>' // &
            '</p:graphicFrame>' // &
            '</p:spTree></p:cSld></p:sld>'))
        call zip_finish(z, bytes)
        call pptx_open(bytes, d, st)
        call check(st%ok(), "a slide with a table opens")
        if (.not. st%ok()) return
        call check(size(d%slides(1)%shapes) == 3, "the tables' frames shapes")
        if (size(d%slides(1)%shapes) /= 3) return
        q = d%shapes(d%slides(1)%shapes(3))%table
        if (q > 0) call check(all(d%tables(q)%rows(1)%cells(1)%tc%edge(1:4)%style == BORDER_SINGLE), &
            "PowerPoint's Table Grid style, named but not defined, lines every cell")
        q = d%shapes(d%slides(1)%shapes(2))%table
        if (q > 0) call check(d%tables(q)%rows(1)%cells(1)%fill < 0, "a table without a style id plain")
        sh = d%slides(1)%shapes(1)
        t = d%shapes(sh)%table
        call check(d%shapes(sh)%kind == SHAPE_TABLE .and. d%shapes(sh)%x == 914400 .and. t > 0, &
            "a table shape at its frame")
        if (t <= 0) return
        call check(all(d%tables(t)%grid == [2400, 2400]) .and. size(d%tables(t)%rows) == 3, &
            "its grid of 2400 twips a column and three rows")
        if (size(d%tables(t)%rows) /= 3) return
        call check(d%tables(t)%rows(3)%cells(1)%fill == int(z'CCCCCC') .and. &
            d%tables(t)%rows(3)%cells(2)%fill == int(z'EEEEEE'), &
            "a merged cell in its first row's band all the way down, the cell beside it in its own")
        call check(size(d%tables(t)%rows(1)%cells) == 1 .and. d%tables(t)%rows(1)%cells(1)%span == 2, &
            "a header cell spanning both columns")
        q = d%blocks(d%tables(t)%rows(1)%cells(1)%blocks(1))%index
        call check(d%tables(t)%rows(1)%cells(1)%fill == int(z'0000FF') .and. &
            d%runs(d%paras(q)%first_run)%rp%bold == 1 .and. d%runs(d%paras(q)%first_run)%rp%color == &
            int(z'FFFFFF'), "the first row's fill and bold white text from the style")
        call check(d%tables(t)%rows(2)%cells(1)%fill == int(z'CCCCCC') .and. &
            d%tables(t)%rows(2)%cells(1)%tc%margin(EDGE_LEFT) == 288, "a banded row's fill, a cell's margin")
        call check(d%tables(t)%rows(2)%cells(1)%tc%edge(EDGE_BOTTOM)%style == BORDER_SINGLE .and. &
            d%tables(t)%rows(2)%cells(1)%tc%edge(EDGE_BOTTOM)%color == int(z'FF0000') .and. &
            d%tables(t)%rows(2)%cells(1)%tc%edge(EDGE_BOTTOM)%size == 16, "a cell's own bottom line of 2 pt")
    end subroutine check_slide_table

    subroutine check_slide_edits()
        !! A slide's text edited through fortdoc_edit's interface: typing
        !! into a bold run keeps it bold, part of it made regular splits the
        !! run, a paragraph split and joined again, centred, numbered, and the
        !! deck saved and read back as edited.
        use fortstd, only: str_to_bytes
        use fortzip, only: zip_writer_t, zip_add, zip_finish
        use fortdoc, only: edit_place_t, doc_para_text, PROP_BOLD, PARA_ALIGN, ALIGN_CENTER
        character(*), parameter :: NSP = 'xmlns:p="http://schemas.openxmlformats.org/presentationml/2006/main" ' // &
            'xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" ' // &
            'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"'
        character(*), parameter :: RELS = 'http://schemas.openxmlformats.org/officeDocument/2006/relationships/'
        character(*), parameter :: PKG = '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/' // &
            'relationships">'
        type(zip_writer_t) :: z
        integer(int8), allocatable :: bytes(:)
        type(pptx_t) :: d, back
        type(status_t) :: st
        integer :: q, r
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?><Types ' // &
            'xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default Extension="xml" ' // &
            'ContentType="application/xml"/><Default Extension="rels" ContentType="application/' // &
            'vnd.openxmlformats-package.relationships+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes(PKG // '<Relationship Id="rId1" Type="' // RELS // &
            'officeDocument" Target="ppt/presentation.xml"/></Relationships>'))
        call zip_add(z, "ppt/_rels/presentation.xml.rels", str_to_bytes(PKG // '<Relationship Id="rId2" ' // &
            'Type="' // RELS // 'slide" Target="slides/slide1.xml"/></Relationships>'))
        call zip_add(z, "ppt/presentation.xml", str_to_bytes('<p:presentation ' // NSP // '><p:sldIdLst>' // &
            '<p:sldId id="256" r:id="rId2"/></p:sldIdLst><p:sldSz cx="9144000" cy="6858000"/></p:presentation>'))
        call zip_add(z, "ppt/slides/slide1.xml", str_to_bytes('<p:sld ' // NSP // '><p:cSld><p:spTree>' // &
            '<p:sp><p:nvSpPr><p:cNvPr id="2" name="Box"/><p:cNvSpPr/><p:nvPr/></p:nvSpPr><p:spPr><a:xfrm>' // &
            '<a:off x="914400" y="457200"/><a:ext cx="4572000" cy="914400"/></a:xfrm><a:prstGeom prst="rect"/>' // &
            '</p:spPr><p:txBody><a:bodyPr/><a:p><a:r><a:rPr lang="en-US" sz="2400" b="1"/><a:t>Hello</a:t>' // &
            '</a:r><a:endParaRPr lang="en-US"/></a:p></p:txBody></p:sp></p:spTree></p:cSld></p:sld>'))
        call zip_finish(z, bytes)
        call pptx_open(bytes, d, st)
        call check(st%ok(), "a slide to edit opens")
        if (.not. st%ok()) return
        q = 1
        r = d%paras(q)%first_run
        call d%insert(edit_place_t(q, r, 5), " world & co", st)
        call check(st%ok() .and. doc_para_text(d, 1) == "Hello world & co" .and. &
            d%runs(d%paras(1)%first_run)%rp%bold == 1, "typing into a bold run")
        r = d%paras(1)%first_run
        call d%format(edit_place_t(1, r, 6), edit_place_t(1, r, 11), PROP_BOLD, "off", st)
        call check(st%ok() .and. d%paras(1)%n_runs == 3 .and. doc_para_text(d, 1) == "Hello world & co", &
            "part of a run made regular: three runs")
        if (d%paras(1)%n_runs == 3) call check(d%runs(d%paras(1)%first_run + 1)%rp%bold == 0 .and. &
            d%runs(d%paras(1)%first_run + 1)%text == "world" .and. d%runs(d%paras(1)%first_run + 2)%rp%bold == 1, &
            "the middle run regular, the others bold")
        r = d%paras(1)%first_run
        call d%split(edit_place_t(1, r, 5), st)
        call check(st%ok() .and. d%n_paras >= 2 .and. doc_para_text(d, 1) == "Hello" .and. &
            doc_para_text(d, 2) == " world & co", "a paragraph split")
        call d%delete(edit_place_t(1, d%paras(1)%first_run, 5), edit_place_t(2, d%paras(2)%first_run, 0), st)
        call check(st%ok() .and. doc_para_text(d, 1) == "Hello world & co", "and joined again")
        call d%para_prop(1, PARA_ALIGN, "center", st)
        call check(st%ok() .and. d%paras(1)%pp%align == ALIGN_CENTER, "a paragraph centred")
        call d%list(1, 1, "number", st)
        call check(st%ok() .and. label_of(d, 1) == "1.", "a paragraph numbered")
        call d%save("build/slide_edits.pptx", st)
        call pptx_open_file("build/slide_edits.pptx", back, st)
        call check(st%ok() .and. doc_para_text(back, 1) == "Hello world & co" .and. label_of(back, 1) == "1." &
            .and. back%paras(1)%pp%align == ALIGN_CENTER, "the edited deck saved and read back")
    end subroutine check_slide_edits

    subroutine check_geometry()
        !! Preset geometries evaluated: an ellipse of 2 by 1 inch through its
        !! four extreme points, the midpoints of its Béziers on the ellipse
        !! within 0.03 % of its size, its text box the inscribed rectangle;
        !! a rounded rectangle at full adjust a stadium; an unknown preset
        !! nothing.
        use ooxml_geometry, only: geometry_eval, preset_definition
        use fortdoc, only: geom_path_t, PATH_MOVE, PATH_CUBIC, PATH_CLOSE
        type(geom_path_t), allocatable :: paths(:)
        integer(int64) :: box(4)
        real, allocatable :: sites(:, :)
        character(len=32) :: none(0)
        real :: worst, x, y, t
        integer :: j, q
        real, parameter :: A = 914400.0, B = 457200.0
        call geometry_eval(preset_definition("ellipse"), 1828800_int64, 914400_int64, none, none, paths, box, sites)
        call check(size(paths) == 1, "an ellipse is one path")
        if (size(paths) /= 1) return
        call check(paths(1)%ops(1) == PATH_MOVE .and. all(abs(paths(1)%pts(:, 1) - [0.0, B]) < 1.0) .and. &
            count(paths(1)%ops == PATH_CUBIC) == 4 .and. paths(1)%ops(size(paths(1)%ops)) == PATH_CLOSE, &
            "from its left end in four quarter arcs, closed")
        worst = 0
        q = 2
        do j = 2, size(paths(1)%ops)
            if (paths(1)%ops(j) /= PATH_CUBIC) cycle
            ! the curve at t = 1/2 from its start, controls and end
            associate (p0 => paths(1)%pts(:, q - 1), p1 => paths(1)%pts(:, q), p2 => paths(1)%pts(:, q + 1), &
                p3 => paths(1)%pts(:, q + 2))
                t = 0.5
                x = (p0(1) + 3 * p1(1) + 3 * p2(1) + p3(1)) / 8
                y = (p0(2) + 3 * p1(2) + 3 * p2(2) + p3(2)) / 8
                worst = max(worst, abs(sqrt(((x - A) / A)**2 + ((y - B) / B)**2) - 1), &
                    abs(sqrt(((p3(1) - A) / A)**2 + ((p3(2) - B) / B)**2) - 1))
            end associate
            q = q + 3
        end do
        call check(worst < 3.0e-4, "its curves on the ellipse")
        call check(all(abs(box - nint([A - A / sqrt(2.0), B - B / sqrt(2.0), A + A / sqrt(2.0), &
            B + B / sqrt(2.0)], int64)) <= 2) .and. size(sites, 2) == 8, &
            "its text in the inscribed rectangle, eight connection sites")
        call geometry_eval(preset_definition("roundRect"), 1828800_int64, 914400_int64, ["adj"], ["val 50000"], &
            paths, box, sites)
        call check(size(paths) == 1, "a rounded rectangle")
        if (size(paths) == 1) call check(minval(paths(1)%pts(2, :)) > -1.0 .and. &
            any(abs(paths(1)%pts(1, :) - B) < 1.0 .and. abs(paths(1)%pts(2, :)) < 1.0), &
            "at full adjust its corners of the short side's half")
        call check(len(preset_definition("noSuchShape")) == 0, "no definition for an unknown preset")
    end subroutine check_geometry

    subroutine check_slide_geometry()
        !! Shapes read with their geometry: a preset ellipse with paths, a
        !! rectangle without, and a custom triangle in its path's own units
        !! scaled to the frame.
        use fortstd, only: str_to_bytes
        use fortzip, only: zip_writer_t, zip_add, zip_finish
        use fortdoc, only: PATH_LINE
        character(*), parameter :: NSP = 'xmlns:p="http://schemas.openxmlformats.org/presentationml/2006/main" ' // &
            'xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" ' // &
            'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"'
        character(*), parameter :: RELS = 'http://schemas.openxmlformats.org/officeDocument/2006/relationships/'
        character(*), parameter :: PKG = '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/' // &
            'relationships">'
        character(*), parameter :: XF = '<a:xfrm><a:off x="0" y="0"/><a:ext cx="1000000" cy="500000"/></a:xfrm>'
        character(*), parameter :: RED = '<a:solidFill><a:srgbClr val="FF0000"/></a:solidFill>'
        type(zip_writer_t) :: z
        integer(int8), allocatable :: bytes(:)
        type(pptx_t) :: d
        type(status_t) :: st
        integer :: j, ell, box, tri
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?><Types ' // &
            'xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default Extension="xml" ' // &
            'ContentType="application/xml"/><Default Extension="rels" ContentType="application/' // &
            'vnd.openxmlformats-package.relationships+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes(PKG // '<Relationship Id="rId1" Type="' // RELS // &
            'officeDocument" Target="ppt/presentation.xml"/></Relationships>'))
        call zip_add(z, "ppt/_rels/presentation.xml.rels", str_to_bytes(PKG // '<Relationship Id="rId2" ' // &
            'Type="' // RELS // 'slide" Target="slides/slide1.xml"/></Relationships>'))
        call zip_add(z, "ppt/presentation.xml", str_to_bytes('<p:presentation ' // NSP // '><p:sldIdLst>' // &
            '<p:sldId id="256" r:id="rId2"/></p:sldIdLst><p:sldSz cx="9144000" cy="6858000"/></p:presentation>'))
        call zip_add(z, "ppt/slides/slide1.xml", str_to_bytes('<p:sld ' // NSP // '><p:cSld><p:spTree>' // &
            '<p:sp><p:nvSpPr><p:cNvPr id="2" name="E"/><p:cNvSpPr/><p:nvPr/></p:nvSpPr><p:spPr>' // XF // &
            '<a:prstGeom prst="ellipse"><a:avLst/></a:prstGeom>' // RED // '</p:spPr></p:sp>' // &
            '<p:sp><p:nvSpPr><p:cNvPr id="3" name="R"/><p:cNvSpPr/><p:nvPr/></p:nvSpPr><p:spPr>' // XF // &
            '<a:prstGeom prst="rect"><a:avLst/></a:prstGeom>' // RED // '</p:spPr></p:sp>' // &
            '<p:sp><p:nvSpPr><p:cNvPr id="4" name="T"/><p:cNvSpPr/><p:nvPr/></p:nvSpPr><p:spPr>' // XF // &
            '<a:custGeom><a:avLst/><a:gdLst/><a:rect l="l" t="t" r="r" b="b"/><a:pathLst><a:path w="100" ' // &
            'h="100"><a:moveTo><a:pt x="50" y="0"/></a:moveTo><a:lnTo><a:pt x="100" y="100"/></a:lnTo>' // &
            '<a:lnTo><a:pt x="0" y="100"/></a:lnTo><a:close/></a:path></a:pathLst></a:custGeom>' // RED // '</p:spPr></p:sp>' // &
            '</p:spTree></p:cSld></p:sld>'))
        call zip_finish(z, bytes)
        call pptx_open(bytes, d, st)
        call check(st%ok(), "a slide of geometries opens")
        if (.not. st%ok()) return
        ell = 0
        box = 0
        tri = 0
        do j = 1, d%n_shapes
            if (d%shapes(j)%id == 2) ell = j
            if (d%shapes(j)%id == 3) box = j
            if (d%shapes(j)%id == 4) tri = j
        end do
        call check(ell > 0 .and. box > 0 .and. tri > 0, "its three shapes")
        if (ell == 0 .or. box == 0 .or. tri == 0) return
        call check(allocated(d%shapes(ell)%paths), "the ellipse with its outline")
        if (allocated(d%shapes(ell)%paths)) call check(size(d%shapes(ell)%paths) == 1, "of one path")
        call check(.not. allocated(d%shapes(box)%paths), "the rectangle without paths")
        call check(allocated(d%shapes(tri)%paths), "the custom triangle with its outline")
        if (.not. allocated(d%shapes(tri)%paths)) return
        associate (p => d%shapes(tri)%paths(1))
            call check(size(p%ops) == 4 .and. p%ops(2) == PATH_LINE .and. all(abs(p%pts(:, 1) - [500000.0, 0.0]) < &
                1.0) .and. all(abs(p%pts(:, 2) - [1000000.0, 500000.0]) < 1.0), &
                "its corners scaled from its path's 100 units to the frame")
        end associate
    end subroutine check_slide_geometry

    subroutine check_slide_spacing()
        !! Space before a paragraph as a share of its line: half a line of
        !! its 24 pt text is 14.4 pt (288 twips), whatever its level's size.
        use fortstd, only: str_to_bytes
        use fortzip, only: zip_writer_t, zip_add, zip_finish
        character(*), parameter :: NSP = 'xmlns:p="http://schemas.openxmlformats.org/presentationml/2006/main" ' // &
            'xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" ' // &
            'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"'
        character(*), parameter :: RELS = 'http://schemas.openxmlformats.org/officeDocument/2006/relationships/'
        character(*), parameter :: PKG = '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/' // &
            'relationships">'
        type(zip_writer_t) :: z
        integer(int8), allocatable :: bytes(:)
        type(pptx_t) :: d
        type(status_t) :: st
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?><Types ' // &
            'xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default Extension="xml" ' // &
            'ContentType="application/xml"/><Default Extension="rels" ContentType="application/' // &
            'vnd.openxmlformats-package.relationships+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes(PKG // '<Relationship Id="rId1" Type="' // RELS // &
            'officeDocument" Target="ppt/presentation.xml"/></Relationships>'))
        call zip_add(z, "ppt/_rels/presentation.xml.rels", str_to_bytes(PKG // '<Relationship Id="rId2" ' // &
            'Type="' // RELS // 'slide" Target="slides/slide1.xml"/></Relationships>'))
        call zip_add(z, "ppt/presentation.xml", str_to_bytes('<p:presentation ' // NSP // '><p:sldIdLst>' // &
            '<p:sldId id="256" r:id="rId2"/></p:sldIdLst><p:sldSz cx="9144000" cy="6858000"/></p:presentation>'))
        call zip_add(z, "ppt/slides/slide1.xml", str_to_bytes('<p:sld ' // NSP // '><p:cSld><p:spTree>' // &
            '<p:sp><p:nvSpPr><p:cNvPr id="2" name="T"/><p:cNvSpPr txBox="1"/><p:nvPr/></p:nvSpPr><p:spPr>' // &
            '<a:xfrm><a:off x="0" y="0"/><a:ext cx="4000000" cy="2000000"/></a:xfrm><a:prstGeom prst="rect">' // &
            '<a:avLst/></a:prstGeom></p:spPr><p:txBody><a:bodyPr/><a:p><a:pPr><a:spcBef><a:spcPct ' // &
            'val="50000"/></a:spcBef></a:pPr><a:r><a:rPr lang="en-US" sz="2400"/><a:t>half</a:t></a:r></a:p>' // &
            '</p:txBody></p:sp></p:spTree></p:cSld></p:sld>'))
        call zip_finish(z, bytes)
        call pptx_open(bytes, d, st)
        call check(st%ok() .and. d%n_paras >= 1, "a slide with spaced text opens")
        if (.not. st%ok() .or. d%n_paras < 1) return
        call check(d%paras(1)%pp%space_before == 288, "half a line of its own 24 pt text before it")
    end subroutine check_slide_spacing

    subroutine check_slide_shapes()
        !! Shapes added, connected, moved and deleted: two boxes side by
        !! side joined by an elbow connector from the first's right side to
        !! the second's left; the second moved below the first, the
        !! connector then from the first's bottom to the second's top; the
        !! first deleted, the connector loose at its start; all saved and
        !! read back.
        use fortstd, only: str_to_bytes
        use fortzip, only: zip_writer_t, zip_add, zip_finish
        character(*), parameter :: NSP = 'xmlns:p="http://schemas.openxmlformats.org/presentationml/2006/main" ' // &
            'xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" ' // &
            'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"'
        character(*), parameter :: RELS = 'http://schemas.openxmlformats.org/officeDocument/2006/relationships/'
        character(*), parameter :: PKG = '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/' // &
            'relationships">'
        integer(int64), parameter :: IN = 914400
        type(zip_writer_t) :: z
        integer(int8), allocatable :: bytes(:)
        type(pptx_t) :: d, back
        type(status_t) :: st
        type(shape_spec_t) :: spec
        integer :: a, b, c, j
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?><Types ' // &
            'xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default Extension="xml" ' // &
            'ContentType="application/xml"/><Default Extension="rels" ContentType="application/' // &
            'vnd.openxmlformats-package.relationships+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes(PKG // '<Relationship Id="rId1" Type="' // RELS // &
            'officeDocument" Target="ppt/presentation.xml"/></Relationships>'))
        call zip_add(z, "ppt/_rels/presentation.xml.rels", str_to_bytes(PKG // '<Relationship Id="rId2" ' // &
            'Type="' // RELS // 'slide" Target="slides/slide1.xml"/></Relationships>'))
        call zip_add(z, "ppt/presentation.xml", str_to_bytes('<p:presentation ' // NSP // '><p:sldIdLst>' // &
            '<p:sldId id="256" r:id="rId2"/></p:sldIdLst><p:sldSz cx="9144000" cy="6858000"/></p:presentation>'))
        call zip_add(z, "ppt/slides/slide1.xml", str_to_bytes('<p:sld ' // NSP // '><p:cSld><p:spTree>' // &
            '<p:nvGrpSpPr><p:cNvPr id="1" name=""/><p:cNvGrpSpPr/><p:nvPr/></p:nvGrpSpPr><p:grpSpPr/>' // &
            '</p:spTree></p:cSld></p:sld>'))
        call zip_finish(z, bytes)
        call pptx_open(bytes, d, st)
        call check(st%ok(), "an empty slide opens")
        if (.not. st%ok()) return
        spec = shape_spec_t(x=IN, y=IN, cx=2 * IN, cy=IN, fill="4472C4", text_size=12.0, text_color="FFFF00")
        spec%text = "Start"
        call d%shape_add(1, spec, a, st)
        call check(st%ok() .and. a == 2, "a box added as shape 2")
        j = shape_by_id(d, a)
        if (j > 0) call check(d%runs(d%paras(d%blocks(d%shapes(j)%blocks(1))%index)%first_run)%rp%size == 24, &
            "its text at the size asked for")
        if (j > 0) call check(d%runs(d%paras(d%blocks(d%shapes(j)%blocks(1))%index)%first_run)%rp%color == &
            int(z'FFFF00'), "and in the colour asked for")
        spec = shape_spec_t(x=5 * IN, y=IN, cx=2 * IN, cy=IN, fill="4472C4")
        spec%geometry = "ellipse"
        call d%shape_add(1, spec, b, st)
        call check(st%ok() .and. b == 3, "an ellipse added as shape 3")
        ! the ellipse sent behind the box and brought to the front again
        call d%shape_order(1, b, "back", st)
        call check(st%ok() .and. d%shapes(d%slides(1)%shapes(1))%id == b .and. &
            d%shapes(d%slides(1)%shapes(2))%id == a, "the ellipse behind the box")
        call d%shape_order(1, b, "front", st)
        call check(st%ok() .and. d%shapes(d%slides(1)%shapes(2))%id == b, "and in front again")
        ! (a black line: the test deck has no theme for the style's colour)
        spec = shape_spec_t(line="000000")
        spec%route = "elbow"
        call d%shape_connect(1, a, b, spec, c, st)
        call check(st%ok() .and. c == 4, "an elbow connector between them as shape 4")
        j = shape_by_id(d, c)
        call check(j > 0, "the connector in the model")
        if (j > 0) call check(d%shapes(j)%glued_from == a .and. d%shapes(j)%glued_to == b, &
            "glued to the box and the ellipse")
        if (j == 0) return
        ! from the box's right side (3, 1.5) in to the ellipse's left (5, 1.5)
        call check(abs(d%shapes(j)%x - 3 * IN) < 2 .and. abs(d%shapes(j)%cx - 2 * IN) < 2 .and. d%shapes(j)%cy < 2 &
            .and. abs(d%shapes(j)%y - 3 * IN / 2) < 2, "from the box's right side to the ellipse's left")
        ! a label named after the connector, which moves with it
        spec = shape_spec_t(x=7 * IN, y=6 * IN, cx=IN / 2, cy=IN / 4, text_box=.true.)
        spec%name = "Connector 3 label"
        spec%text = "yes"
        call d%shape_add(1, spec, j, st)
        spec = shape_spec_t(x=IN, y=4 * IN)
        call d%shape_set(1, b, spec, st)
        call check(st%ok(), "the ellipse moved below the box: " // msg(st))
        j = shape_by_id(d, c)
        if (j == 0) return
        ! now from the box's bottom (2, 2) down to the ellipse's top (2, 4):
        ! a quarter-turned connector of 2 inches
        call check(abs(d%shapes(j)%rotation - 90.0) < 1.0e-3 .and. abs(d%shapes(j)%cx - 2 * IN) < 2 .and. &
            d%shapes(j)%cy < 2 .and. abs(d%shapes(j)%x + d%shapes(j)%cx / 2 - 2 * IN) < 2 .and. &
            abs(d%shapes(j)%y + d%shapes(j)%cy / 2 - 3 * IN) < 2, "the connector routed again, bottom to top")
        j = shape_by_id(d, 5)
        if (j > 0) call check(d%shapes(j)%y + d%shapes(j)%cy < 4 * IN .and. d%shapes(j)%y > 3 * IN .and. &
            d%shapes(j)%x > 2 * IN .and. d%shapes(j)%x < 3 * IN, "its label just above where it enters the ellipse")
        ! a theme colour 80 % lighter, as PowerPoint writes it
        spec = shape_spec_t(x=4 * IN, y=6 * IN, cx=IN, cy=IN / 2, fill="accent1:80")
        call d%shape_add(1, spec, j, st)
        call check(st%ok() .and. index(slide_xml(d), '<a:schemeClr val="accent1"><a:lumMod val="20000"/>' // &
            '<a:lumOff val="80000"/></a:schemeClr>') > 0, "a theme colour's tint")
        ! a text box: no style, PowerPoint's txBox mark
        spec = shape_spec_t(x=4 * IN, y=5 * IN, cx=IN, cy=IN / 2, text_box=.true.)
        spec%text = "label"
        call d%shape_add(1, spec, j, st)
        call check(st%ok() .and. index(slide_xml(d), '<p:cNvSpPr txBox="1"/>') > 0 .and. &
            count_of(slide_xml(d), "<p:style>") == count_of(slide_xml(d), "<p:sp>") + &
            count_of(slide_xml(d), "<p:cxnSp>") - 2, "two text boxes (a label, this one) without a style")
        ! asked to leave the box by its left side: its site 1 (rect's
        ! sites: top, left, bottom, right)
        spec = shape_spec_t(line="000000")
        spec%from_side = "left"
        call d%shape_connect(1, a, b, spec, j, st)
        call check(st%ok() .and. index(slide_xml(d), '<a:stCxn id="2" idx="1"/>') > 0, &
            "a connector leaving by the side asked for")
        ! a second connector from the box to the ellipse takes other sites
        ! than the first, and does not run along it
        spec = shape_spec_t(line="000000")
        spec%route = "elbow"
        call d%shape_connect(1, a, b, spec, j, st)
        call check(st%ok() .and. count_of(slide_xml(d), '<a:stCxn id="2" idx="2"/>') == 1, &
            "a second elbow from the box leaves by another site")
        ! a dashed connector
        spec = shape_spec_t(line="000000")
        spec%dash = "dash"
        call d%shape_connect(1, a, b, spec, j, st)
        call check(st%ok() .and. index(slide_xml(d), '<a:prstDash val="dash"/>') > 0, "a dashed connector written")
        if (st%ok()) call check(d%shapes(shape_by_id(d, j))%dash == "dash", "and read")
        spec = shape_spec_t()
        spec%dash = "sysDot"
        call d%shape_set(1, j, spec, st)
        call check(st%ok() .and. d%shapes(shape_by_id(d, j))%dash == "sysDot" .and. &
            count_of(slide_xml(d), "prstDash") == 1, "its dash changed in place")
        call d%shape_delete(1, a, st)
        call check(st%ok() .and. shape_by_id(d, a) == 0 .and. shape_by_id(d, b) > 0, "the box deleted")
        call d%save("build/slide_shapes.pptx", st)
        call pptx_open_file("build/slide_shapes.pptx", back, st)
        call check(st%ok() .and. shape_by_id(back, b) > 0 .and. shape_by_id(back, c) > 0 .and. &
            shape_by_id(back, a) == 0, "saved and read back")
        call d%shape_delete(1, 99, st)
        call check(.not. st%ok(), "no shape 99 to delete")
    end subroutine check_slide_shapes

    subroutine check_plain_shape_style()
        !! A shape that is no placeholder: its text in the presentation's
        !! default size (18 pt), not the master's other style (13.5 pt), and
        !! an outline giving only an arrowhead in the style's line colour.
        use fortstd, only: str_to_bytes
        use fortzip, only: zip_writer_t, zip_add, zip_finish
        character(*), parameter :: NSP = 'xmlns:p="http://schemas.openxmlformats.org/presentationml/2006/main" ' // &
            'xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" ' // &
            'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"'
        character(*), parameter :: RELS = 'http://schemas.openxmlformats.org/officeDocument/2006/relationships/'
        character(*), parameter :: PKG = '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/' // &
            'relationships">'
        character(*), parameter :: TREE = '<p:nvGrpSpPr><p:cNvPr id="1" name=""/><p:cNvGrpSpPr/><p:nvPr/>' // &
            '</p:nvGrpSpPr><p:grpSpPr/>'
        type(zip_writer_t) :: z
        integer(int8), allocatable :: bytes(:)
        type(pptx_t) :: d
        type(status_t) :: st
        integer :: box, arrow, q
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?><Types ' // &
            'xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default Extension="xml" ' // &
            'ContentType="application/xml"/><Default Extension="rels" ContentType="application/' // &
            'vnd.openxmlformats-package.relationships+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes(PKG // '<Relationship Id="rId1" Type="' // RELS // &
            'officeDocument" Target="ppt/presentation.xml"/></Relationships>'))
        call zip_add(z, "ppt/_rels/presentation.xml.rels", str_to_bytes(PKG // '<Relationship Id="rId2" ' // &
            'Type="' // RELS // 'slide" Target="slides/slide1.xml"/></Relationships>'))
        call zip_add(z, "ppt/presentation.xml", str_to_bytes('<p:presentation ' // NSP // '><p:sldIdLst>' // &
            '<p:sldId id="256" r:id="rId2"/></p:sldIdLst><p:sldSz cx="9144000" cy="6858000"/>' // &
            '<p:defaultTextStyle><a:lvl1pPr><a:defRPr sz="1800"/></a:lvl1pPr></p:defaultTextStyle></p:presentation>'))
        call zip_add(z, "ppt/slideMasters/slideMaster1.xml", str_to_bytes('<p:sldMaster ' // NSP // '><p:cSld>' // &
            '<p:spTree>' // TREE // '</p:spTree></p:cSld><p:txStyles><p:otherStyle><a:lvl1pPr><a:defRPr ' // &
            'sz="1350"/></a:lvl1pPr></p:otherStyle></p:txStyles></p:sldMaster>'))
        call zip_add(z, "ppt/slideLayouts/slideLayout1.xml", str_to_bytes('<p:sldLayout ' // NSP // '><p:cSld>' // &
            '<p:spTree>' // TREE // '</p:spTree></p:cSld></p:sldLayout>'))
        call zip_add(z, "ppt/slideLayouts/_rels/slideLayout1.xml.rels", str_to_bytes(PKG // '<Relationship ' // &
            'Id="rId1" Type="' // RELS // 'slideMaster" Target="../slideMasters/slideMaster1.xml"/></Relationships>'))
        call zip_add(z, "ppt/slides/slide1.xml", str_to_bytes('<p:sld ' // NSP // '><p:cSld><p:spTree>' // TREE // &
            '<p:sp><p:nvSpPr><p:cNvPr id="2" name="Box"/><p:cNvSpPr/><p:nvPr/></p:nvSpPr><p:spPr><a:xfrm>' // &
            '<a:off x="0" y="0"/><a:ext cx="1828800" cy="914400"/></a:xfrm><a:prstGeom prst="rect"><a:avLst/>' // &
            '</a:prstGeom><a:solidFill><a:srgbClr val="4472C4"/></a:solidFill></p:spPr><p:txBody><a:bodyPr/>' // &
            '<a:p><a:r><a:t>Box</a:t></a:r></a:p></p:txBody></p:sp>' // &
            '<p:cxnSp><p:nvCxnSpPr><p:cNvPr id="3" name="Arrow"/><p:cNvCxnSpPr/><p:nvPr/></p:nvCxnSpPr><p:spPr>' // &
            '<a:xfrm><a:off x="0" y="1828800"/><a:ext cx="914400" cy="0"/></a:xfrm><a:prstGeom ' // &
            'prst="straightConnector1"><a:avLst/></a:prstGeom><a:ln><a:tailEnd type="triangle"/></a:ln></p:spPr>' // &
            '<p:style><a:lnRef idx="1"><a:srgbClr val="FF0000"/></a:lnRef><a:fillRef idx="0"><a:srgbClr ' // &
            'val="FF0000"/></a:fillRef><a:effectRef idx="0"><a:srgbClr val="FF0000"/></a:effectRef><a:fontRef ' // &
            'idx="minor"><a:srgbClr val="000000"/></a:fontRef></p:style></p:cxnSp></p:spTree></p:cSld></p:sld>'))
        call zip_add(z, "ppt/slides/_rels/slide1.xml.rels", str_to_bytes(PKG // '<Relationship Id="rId1" ' // &
            'Type="' // RELS // 'slideLayout" Target="../slideLayouts/slideLayout1.xml"/></Relationships>'))
        call zip_finish(z, bytes)
        call pptx_open(bytes, d, st)
        call check(st%ok(), "a slide of a box and an arrow opens")
        if (.not. st%ok()) return
        box = shape_by_id(d, 2)
        arrow = shape_by_id(d, 3)
        call check(box > 0 .and. arrow > 0, "both read")
        if (box == 0 .or. arrow == 0) return
        q = d%blocks(d%shapes(box)%blocks(1))%index
        call check(d%runs(d%paras(q)%first_run)%rp%size == 36, "a plain shape's text in the default 18 pt")
        call check(d%shapes(arrow)%line == int(z'FF0000'), "an arrowhead-only outline in the style's colour")
        call check(d%shapes(arrow)%tail == "triangle" .and. d%shapes(arrow)%head == "" .and. &
            d%shapes(arrow)%tail_w == "med", "its arrowhead at its end")
    end subroutine check_plain_shape_style

    function slide_xml(e) result(x)
        !! The first slide's part as it stands.
        type(pptx_t), intent(in) :: e
        character(len=:), allocatable :: x, name
        call e%part_text(e%slide_part(1), name, x)
    end function slide_xml

    integer function shape_by_id(e, id) result(k)
        !! The model's shape with id `id`, 0 if none.
        type(pptx_t), intent(in) :: e
        integer, intent(in) :: id
        integer :: q
        k = 0
        do q = 1, e%n_shapes
            if (e%shapes(q)%id == id) k = q
        end do
    end function shape_by_id

    function msg(s) result(m)
        type(status_t), intent(in) :: s
        character(len=:), allocatable :: m
        m = ""
        if (allocated(s%message)) m = s%message
    end function msg

    function label_of(d, q) result(s)
        !! Paragraph q's list label, "" without one.
        type(pptx_t), intent(in) :: d
        integer, intent(in) :: q
        character(len=:), allocatable :: s
        s = ""
        if (q > d%n_paras) return
        if (allocated(d%paras(q)%label)) s = d%paras(q)%label
    end function label_of

    subroutine check_arial_width()
        !! A workbook in Arial 10: the default 64 px column prints with Arial's
        !! 46.3-dot digit as 46 dots at 600 dpi, 5.1 % wider (50.47 pt).
        use fortstd, only: str_to_bytes
        use fortzip, only: zip_writer_t, zip_add, zip_finish
        use fortdoc, only: COND_SCALE, COND_EXPRESSION
        character(*), parameter :: NSS = 'xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main" ' // &
            'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"'
        character(*), parameter :: RELS = 'http://schemas.openxmlformats.org/officeDocument/2006/relationships/'
        type(zip_writer_t) :: z
        integer(int8), allocatable :: bytes(:)
        type(xlsx_t) :: d
        type(status_t) :: st
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?><Types ' // &
            'xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default Extension="xml" ' // &
            'ContentType="application/xml"/><Default Extension="rels" ContentType="application/' // &
            'vnd.openxmlformats-package.relationships+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes('<Relationships xmlns="http://schemas.openxmlformats.org/' // &
            'package/2006/relationships"><Relationship Id="rId1" Type="' // RELS // 'officeDocument" ' // &
            'Target="xl/workbook.xml"/></Relationships>'))
        call zip_add(z, "xl/_rels/workbook.xml.rels", str_to_bytes('<Relationships xmlns="http://schemas.' // &
            'openxmlformats.org/package/2006/relationships"><Relationship Id="rId1" Type="' // RELS // &
            'worksheet" Target="worksheets/sheet1.xml"/><Relationship Id="rId3" Type="' // RELS // &
            'styles" Target="styles.xml"/></Relationships>'))
        call zip_add(z, "xl/workbook.xml", str_to_bytes('<workbook ' // NSS // '><sheets><sheet name="A" ' // &
            'sheetId="1" r:id="rId1"/></sheets></workbook>'))
        call zip_add(z, "xl/styles.xml", str_to_bytes('<styleSheet ' // NSS // '><fonts><font><sz val="10"/>' // &
            '<name val="Arial"/></font></fonts><cellXfs><xf numFmtId="0" fontId="0"/></cellXfs><dxfs><dxf><font>' // &
            '<b/><color rgb="FF9C0006"/></font><fill><patternFill><bgColor rgb="FFFFC7CE"/></patternFill></fill>' // &
            '</dxf></dxfs></styleSheet>'))
        call zip_add(z, "xl/worksheets/sheet1.xml", str_to_bytes('<worksheet ' // NSS // '><sheetData><row r="1">' // &
            '<c r="A1"><v>1</v></c><c r="B1"><v>0.1</v></c><c r="C1"><v>2153.2142857142858</v></c>' // &
            '<c r="D1"><v>-1.5E-3</v></c></row></sheetData><conditionalFormatting sqref="A1:B2 D4">' // &
            '<cfRule type="expression" dxfId="0" priority="2"><formula>$A1&gt;0</formula></cfRule></conditionalFormatting>' // &
            '<conditionalFormatting sqref="C1:C3"><cfRule type="colorScale" priority="1"><colorScale><cfvo type="min"/>' // &
            '<cfvo type="max"/><color rgb="FFF8696B"/><color rgb="FF63BE7B"/></colorScale></cfRule>' // &
            '</conditionalFormatting><pageMargins left="0.7" right="0.7" ' // &
            'top="0.78740157499999996" bottom="0.75" header="0.3" footer="0.3"/></worksheet>'))
        call zip_finish(z, bytes)
        call xlsx_open(bytes, d, st)
        call check(st%ok() .and. size(d%sheets) == 1, "an Arial workbook opens")
        if (size(d%sheets) /= 1) return
        ! numbers read exactly as Fortran reads them, margins in points
        call check(d%sheets(1)%cells(2)%value == 0.1d0 .and. d%sheets(1)%cells(3)%value == 2153.2142857142858d0 &
            .and. d%sheets(1)%cells(4)%value == -1.5d-3, "cell numbers read to the last bit")
        call check(abs(d%sheets(1)%margins(1) - 50.4) < 1.0e-3 .and. abs(d%sheets(1)%margins(3) - 56.6929) < 1.0e-3, &
            "page margins in points")
        ! conditional formats in priority order: the colour scale, then the
        ! expression over two ranges with its dxf's fill, colour and bold
        call check(allocated(d%sheets(1)%conds), "conditional formats read")
        if (.not. allocated(d%sheets(1)%conds)) return
        call check(size(d%sheets(1)%conds) == 2, "two conditional formats")
        if (size(d%sheets(1)%conds) /= 2) return
        associate (a => d%sheets(1)%conds(1), b => d%sheets(1)%conds(2))
            call check(a%kind == COND_SCALE .and. a%n_points == 2 .and. a%point_kind(1) == "min" .and. &
                a%point_colour(1) == int(z'F8696B') .and. a%point_colour(2) == int(z'63BE7B') .and. &
                all(a%ranges(:, 1) == [1, 3, 3, 3]), "a colour scale from red to green over C1:C3")
            call check(b%kind == COND_EXPRESSION .and. b%formula == "$A1>0" .and. size(b%ranges, 2) == 2 .and. &
                b%fill == int(z'FFC7CE') .and. b%colour == int(z'9C0006') .and. b%bold == 1, &
                "an expression over A1:B2 and D4 with its look")
        end associate
        call check(abs(d%sheets(1)%default_width - 48.0 * 46.0 * 0.12 / 5.25) < 1.0e-3, &
            "Arial 10's columns print 5.1 % wider")
    end subroutine check_arial_width

    subroutine check_workbook()
        !! Excel's number formats on known values, and a workbook of one sheet
        !! with a shared string, a styled number, a column width and a merge.
        use fortstd, only: str_to_bytes
        use fortzip, only: zip_writer_t, zip_add, zip_finish
        use fortdoc, only: CELL_STRING, CELL_EMPTY, CELL_NUMBER
        character(*), parameter :: NSS = 'xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main" ' // &
            'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"'
        character(*), parameter :: RELS = 'http://schemas.openxmlformats.org/officeDocument/2006/relationships/'
        type(zip_writer_t) :: z
        integer(int8), allocatable :: bytes(:)
        type(xlsx_t) :: d
        type(status_t) :: st
        call check(excel_format(1234.5678d0, "General", .false.) == "1234.5678" .and. &
            excel_format(0.1d0 + 0.2d0, "General", .false.) == "0.3" .and. &
            excel_format(42d0, "General", .false.) == "42", "General")
        call check(excel_format(3.14159d0, "0.00", .false.) == "3.14" .and. &
            excel_format(1234567d0, "#,##0", .false.) == "1,234,567" .and. &
            excel_format(0.256d0, "0%", .false.) == "26%", "decimals, thousands, percent")
        call excel_locale(",", ".")
        call check(excel_format(1234.5d0, "#,##0.00", .false.) == "1.234,50" .and. &
            excel_format(0.5d0, "General", .false.) == "0,5" .and. &
            excel_format(1234.5d0, '#,##0.00 "a.b"', .false.) == "1.234,50 a.b", "a German locale's separators")
        call excel_locale(".", ",")
        call check(excel_format(45000d0, "dd.mm.yyyy", .false.) == "15.03.2023" .and. &
            excel_format(45000.75d0, "hh:mm", .false.) == "18:00", "dates and times")
        call check(excel_format(-5d0, "#,##0;(#,##0)", .false.) == "(5)" .and. &
            excel_format(12345d0, "0.00E+00", .false.) == "1.23E+04", "negative section, scientific")
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?><Types ' // &
            'xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default Extension="xml" ' // &
            'ContentType="application/xml"/><Default Extension="rels" ContentType="application/' // &
            'vnd.openxmlformats-package.relationships+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes('<Relationships xmlns="http://schemas.openxmlformats.org/' // &
            'package/2006/relationships"><Relationship Id="rId1" Type="' // RELS // 'officeDocument" ' // &
            'Target="xl/workbook.xml"/></Relationships>'))
        call zip_add(z, "xl/_rels/workbook.xml.rels", str_to_bytes('<Relationships xmlns="http://schemas.' // &
            'openxmlformats.org/package/2006/relationships"><Relationship Id="rId1" Type="' // RELS // &
            'worksheet" Target="worksheets/sheet1.xml"/><Relationship Id="rId2" Type="' // RELS // &
            'sharedStrings" Target="sharedStrings.xml"/><Relationship Id="rId3" Type="' // RELS // &
            'styles" Target="styles.xml"/></Relationships>'))
        call zip_add(z, "xl/workbook.xml", str_to_bytes('<workbook ' // NSS // '><sheets><sheet name="Data" ' // &
            'sheetId="1" r:id="rId1"/></sheets></workbook>'))
        call zip_add(z, "xl/sharedStrings.xml", str_to_bytes('<sst ' // NSS // '><si><t>Total</t></si></sst>'))
        call zip_add(z, "xl/styles.xml", str_to_bytes('<styleSheet ' // NSS // '><fonts><font><sz val="11"/>' // &
            '<b val="false"/><u val="none"/><strike val="0"/><name val="Calibri"/></font><font><b/><sz val="11"/><name val="Calibri"/></font></fonts><fills>' // &
            '<fill><patternFill patternType="none"/></fill><fill><patternFill patternType="gray125"/></fill>' // &
            '</fills><borders><border/></borders><cellXfs><xf numFmtId="0" fontId="0" fillId="0" borderId="0"/>' // &
            '<xf numFmtId="4" fontId="1" fillId="0" borderId="0"/></cellXfs></styleSheet>'))
        call zip_add(z, "xl/worksheets/sheet1.xml", str_to_bytes('<worksheet ' // NSS // '><cols><col min="1" ' // &
            'max="1" width="20" customWidth="1"/></cols><sheetData><row r="1"><c r="A1" t="s"><v>0</v></c>' // &
            '<c r="B1" s="1"><v>1234.5</v></c><c r="C1" t="inlineStr"/></row></sheetData><mergeCells><mergeCell ref="A2:B3"/>' // &
            '</mergeCells><drawing r:id="rId1"/></worksheet>'))
        call zip_add(z, "xl/worksheets/_rels/sheet1.xml.rels", str_to_bytes('<Relationships xmlns="http://' // &
            'schemas.openxmlformats.org/package/2006/relationships"><Relationship Id="rId1" Type="' // RELS // &
            'drawing" Target="../drawings/drawing1.xml"/></Relationships>'))
        call zip_add(z, "xl/drawings/drawing1.xml", str_to_bytes('<xdr:wsDr xmlns:xdr="http://schemas.' // &
            'openxmlformats.org/drawingml/2006/spreadsheetDrawing" xmlns:a="http://schemas.openxmlformats.org/' // &
            'drawingml/2006/main" xmlns:c="http://schemas.openxmlformats.org/drawingml/2006/chart" ' // &
            'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"><xdr:twoCellAnchor>' // &
            '<xdr:from><xdr:col>1</xdr:col><xdr:colOff>12700</xdr:colOff><xdr:row>2</xdr:row><xdr:rowOff>0' // &
            '</xdr:rowOff></xdr:from><xdr:to><xdr:col>3</xdr:col><xdr:colOff>0</xdr:colOff><xdr:row>4</xdr:row>' // &
            '<xdr:rowOff>0</xdr:rowOff></xdr:to><xdr:graphicFrame><a:graphic><a:graphicData><c:chart r:id="rId1"/>' // &
            '</a:graphicData></a:graphic></xdr:graphicFrame></xdr:twoCellAnchor></xdr:wsDr>'))
        call zip_add(z, "xl/drawings/_rels/drawing1.xml.rels", str_to_bytes('<Relationships xmlns="http://' // &
            'schemas.openxmlformats.org/package/2006/relationships"><Relationship Id="rId1" Type="' // RELS // &
            'chart" Target="../charts/chart1.xml"/></Relationships>'))
        call zip_add(z, "xl/charts/chart1.xml", str_to_bytes(PIE_CHART()))
        call zip_finish(z, bytes)
        call xlsx_open(bytes, d, st)
        call check(st%ok(), "a workbook opens")
        if (.not. st%ok()) return
        call check(size(d%sheets) == 1, "one sheet")
        if (size(d%sheets) /= 1) return
        associate (s => d%sheets(1))
            call check(s%name == "Data" .and. s%n_cells == 3, "its name and three cells, one an empty inline string")
            call check(s%cells(1)%kind == CELL_STRING .and. s%cells(1)%text == "Total", "a shared string")
            if (s%cells(1)%style >= 1 .and. s%cells(1)%style <= size(d%cell_styles)) then
                associate (f => d%cell_styles(s%cells(1)%style)%font)
                    call check(f%strike == 0 .and. f%underline /= 1 .and. f%bold == 0, &
                        "strike, underline and bold switched off by their val")
                end associate
            else
                call check(.false., "the shared string's style")
            end if
            call check(s%cells(2)%kind == CELL_NUMBER .and. s%cells(2)%text == "1,234.50" .and. &
                d%cell_styles(s%cells(2)%style)%font%bold == 1, "a bold number with thousands and two decimals")
            ! a width of 20 with a 7 px digit: 140 px, 105 pt on screen; the
            ! default 64 px, 48 pt; printed with 47-dot digits at 600 dpi
            ! (5.64 pt for 5.25), so 112.8 pt and 51.57 pt
            call check(abs(s%col_width(1) - 112.8) < 1.0e-3 .and. abs(s%default_width - 51.5657) < 1.0e-3, &
                "column widths in printed points")
            call check(size(s%merges, 2) == 1 .and. all(s%merges(:, 1) == [2, 1, 3, 2]), "a merged range")
            ! from B3 + 1 pt to D5: x 105 + 1 pt, y 2 rows of 15 pt; 95 pt wide (B, C less 1 pt),
            ! 30 pt high on screen; printed 7.43 % wider, in automatic rows 3.2 % lower
            call check(size(s%shapes) == 1, "a drawing of one chart")
            if (size(s%shapes) == 1) then
                associate (sh => d%shapes(s%shapes(1)))
                    call check(sh%kind == SHAPE_CHART .and. abs(sh%x - 106 * 12700 * 5.64 / 5.25) < 2 .and. &
                        abs(sh%y - 30 * 12700 * 0.968) < 2 .and. abs(sh%cx - 95 * 12700 * 5.64 / 5.25) < 2 .and. &
                        abs(sh%cy - 30 * 12700 * 0.968) < 2, "the chart's frame from its anchor cells, as printed")
                    call check(d%charts(sh%chart)%kind == CHART_PIE .and. sh%image == "xl/charts/chart1.xml", &
                        "the chart read, its part named")
                end associate
            end if
        end associate
        ! edits: a number over a text keeps the cell's place, a text in a new
        ! row, a formula, and an emptied cell; all saved and read back
        call xlsx_set_cell(d, 1, 1, 1, "42", st)
        call check(st%ok(), "a cell set")
        call xlsx_set_cell(d, 1, 5, 2, "R&D <new>", st)
        call xlsx_set_cell(d, 1, 1, 4, "=A1*2", st)
        call xlsx_set_cell(d, 1, 1, 2, "", st)
        associate (s => d%sheets(1))
            call check(find_cell(s, 1, 1) > 0, "the number in A1")
            if (find_cell(s, 1, 1) > 0) call check(s%cells(find_cell(s, 1, 1))%kind == CELL_NUMBER .and. &
                s%cells(find_cell(s, 1, 1))%value == 42d0, "A1 now 42")
            if (find_cell(s, 5, 2) > 0) call check(s%cells(find_cell(s, 5, 2))%text == "R&D <new>", &
                "a text in a new fifth row, escaped and back")
            call check(find_cell(s, 5, 2) > 0, "B5 written")
            if (find_cell(s, 1, 4) > 0) call check(s%cells(find_cell(s, 1, 4))%formula == "A1*2", "a formula in D1")
            call check(find_cell(s, 1, 2) == 0 .or. s%cells(max(1, find_cell(s, 1, 2)))%kind == CELL_EMPTY, &
                "B1 emptied")
        end associate
        ! the formula's result stored as its cached value, the formula kept
        call xlsx_set_results(d, 1, [1], [4], [CELL_NUMBER], [84d0], [character(1) :: ""], st)
        call check(st%ok(), "a result stored")
        associate (s => d%sheets(1))
            if (find_cell(s, 1, 4) > 0) call check(s%cells(find_cell(s, 1, 4))%formula == "A1*2" .and. &
                s%cells(find_cell(s, 1, 4))%kind == CELL_NUMBER .and. s%cells(find_cell(s, 1, 4))%value == 84d0, &
                "D1 keeps its formula and shows 84")
        end associate
        ! a row inserted above: the cells and the formula's reference move down
        call xlsx_insert(d, 1, .true., 1, 1, st)
        call check(st%ok(), "a row inserted")
        associate (s => d%sheets(1))
            call check(find_cell(s, 2, 1) > 0 .and. find_cell(s, 2, 4) > 0, "A1 and D1 now in the second row")
            if (find_cell(s, 2, 4) > 0) call check(s%cells(find_cell(s, 2, 4))%formula == "A2*2", &
                "the formula follows its cell: " // s%cells(find_cell(s, 2, 4))%formula)
        end associate
        ! column C deleted: D2 moves to C2, its formula still reads A2
        call xlsx_insert(d, 1, .false., 3, -1, st)
        associate (s => d%sheets(1))
            call check(find_cell(s, 2, 3) > 0, "D2 now C2")
            if (find_cell(s, 2, 3) > 0) call check(s%cells(find_cell(s, 2, 3))%formula == "A2*2", &
                "a reference before the deleted column unchanged")
        end associate
        ! the row deleted again
        call xlsx_insert(d, 1, .true., 1, -1, st)
        associate (s => d%sheets(1))
            call check(find_cell(s, 1, 1) > 0 .and. find_cell(s, 1, 3) > 0, "back in the first row")
            if (find_cell(s, 1, 3) > 0) call check(s%cells(find_cell(s, 1, 3))%formula == "A1*2", &
                "the formula back at A1")
        end associate
        ! a filter hiding the second of rows 2 and 3, then the top row frozen
        call xlsx_filter(d, 1, 1, 1, 3, 4, [.false., .true.], st)
        call check(st%ok(), "a filter set")
        if (allocated(d%sheets(1)%row_hidden)) then
            if (size(d%sheets(1)%row_hidden) >= 3) call check(d%sheets(1)%row_hidden(3) .and. &
                .not. d%sheets(1)%row_hidden(2), "the filtered row hidden, the other shown")
        end if
        call check(index(sheet_xml(d), '<autoFilter ref="A1:D3"/>') > 0, "the filter's range written")
        call check(all(d%sheets(1)%filter == [1, 1, 3, 4]), "and read into the sheet")
        call xlsx_freeze(d, 1, 2, 1, st)
        call check(st%ok() .and. index(sheet_xml(d), 'ySplit="1"') > 0 .and. index(sheet_xml(d), 'state="frozen"') > 0, &
            "the top row frozen")
        call check(d%sheets(1)%freeze_rows == 1 .and. d%sheets(1)%freeze_cols == 0, "the sheet's frozen row read")
        call xlsx_filter(d, 1, 1, 1, 3, 4, [.false., .false.], st)
        call check(index(sheet_xml(d), "<autoFilter") == 0, "the filter taken away")
        call xlsx_save(d, "/tmp/fortooxml-edited.xlsx", st)
        call check(st%ok(), "the edited workbook saves")
        call xlsx_open_file("/tmp/fortooxml-edited.xlsx", d, st)
        call check(st%ok(), "and opens again")
        if (st%ok()) call check(find_cell(d%sheets(1), 5, 2) > 0, "with its edits")
    end subroutine check_workbook

    function sheet_xml(d) result(t)
        !! The first sheet's XML as the package now holds it.
        use ooxml_package, only: package_part
        type(xlsx_t), intent(in) :: d
        character(len=:), allocatable :: t
        type(status_t) :: st
        call package_part(d%pkg, trim(d%sheet_parts(1)), t, st)
    end function sheet_xml

    integer function find_cell(s, row, col) result(k)
        !! The cell (row, col) of sheet s, 0 for none.
        use fortdoc, only: sheet_t
        type(sheet_t), intent(in) :: s
        integer, intent(in) :: row, col
        integer :: j
        k = 0
        do j = 1, s%n_cells
            if (s%cells(j)%row == row .and. s%cells(j)%col == col) k = j
        end do
    end function find_cell

    subroutine check_chart()
        !! A column chart of two series over three categories, the second
        !! series red, a scheme-coloured first point, a fixed axis maximum, a
        !! title and a bottom legend; a pie without title text names its series.
        type(chart_t) :: c
        type(status_t) :: st
        integer :: theme(12)
        theme = 0
        theme(5) = int(z'4472C4')
        call chart_read(COLUMN_CHART(), theme, c, st)
        call check(st%ok() .and. c%kind == CHART_COLUMN .and. c%grouping == GROUP_STACKED, "a stacked column chart")
        call check(all(c%plot == -1.0), "the plot area laid out automatically")
        call chart_read('<c:chartSpace xmlns:c="http://schemas.openxmlformats.org/drawingml/2006/chart"><c:chart>' // &
            '<c:plotArea><c:layout><c:manualLayout><c:layoutTarget val="inner"/><c:xMode val="edge"/><c:yMode ' // &
            'val="edge"/><c:x val="0.25"/><c:y val="0.2"/><c:w val="0.5"/><c:h val="0.6"/></c:manualLayout>' // &
            '</c:layout><c:pieChart><c:ser><c:val><c:numRef><c:numCache><c:pt idx="0"><c:v>1</c:v></c:pt>' // &
            '</c:numCache></c:numRef></c:val></c:ser></c:pieChart></c:plotArea></c:chart></c:chartSpace>', &
            theme, c, st)
        call check(st%ok() .and. all(abs(c%plot - [0.25, 0.2, 0.5, 0.6]) < 1e-6), "a plot area placed by hand")
        call chart_read(COLUMN_CHART(), theme, c, st)
        call check(size(c%series) == 2 .and. size(c%categories) == 3, "two series over three categories")
        if (size(c%series) /= 2 .or. size(c%categories) /= 3) return
        call check(c%categories(2)%s == "b" .and. c%series(1)%name == "First" .and. &
            c%series(1)%values(3) == 3.5d0 .and. isnan(c%series(1)%values(2)), "labels, names, values, a gap")
        call check(c%series(2)%fill == int(z'FF0000') .and. c%series(1)%fill == -1 .and. &
            c%series(1)%point_fill(1) == int(z'223962'), "series and point colours")
        call check(c%title == "Sales" .and. c%legend == LEGEND_BOTTOM .and. c%overlap == 100, &
            "title, legend, stacked bars overlap")
        call check(c%series(1)%idx == 0 .and. c%series(2)%idx == 1 .and. .not. c%numeric_categories, &
            "series indices, text categories")
        call check(.not. c%val_axis%auto_max .and. c%val_axis%max == 10d0 .and. c%val_axis%gridlines .and. &
            .not. c%cat_axis%gridlines, "the value axis's maximum and gridlines")
        call chart_read('<c:chartSpace xmlns:c="http://schemas.openxmlformats.org/drawingml/2006/chart"><c:chart>' // &
            '<c:plotArea><c:scatterChart><c:ser><c:xVal><c:numRef><c:numCache><c:formatCode>dd.mm.yyyy' // &
            '</c:formatCode><c:ptCount val="2"/><c:pt idx="0"><c:v>45000</c:v></c:pt><c:pt idx="1"><c:v>45001' // &
            '</c:v></c:pt></c:numCache></c:numRef></c:xVal><c:yVal><c:numLit><c:ptCount val="2"/><c:pt idx="0">' // &
            '<c:v>1</c:v></c:pt></c:numLit></c:yVal></c:ser></c:scatterChart></c:plotArea></c:chart></c:chartSpace>', &
            theme, c, st)
        call check(c%kind == CHART_SCATTER .and. size(c%categories) == 2 .and. c%numeric_categories .and. &
            c%series(1)%x(2) == 45001d0 .and. c%cat_axis%num_fmt == "dd.mm.yyyy", "a scatter chart's x values and format")
        call chart_read(PIE_CHART(), theme, c, st)
        call check(c%kind == CHART_PIE .and. c%title == "Share" .and. c%vary_colors, "a pie titled by its series")
        call check(c%series(1)%label_percent .and. .not. c%series(1)%label_value .and. c%series(1)%explosion == 5 &
            .and. all(c%series(1)%point_explosion == [-1, 20]), "a pie's percentages and its pulled-out slices")
    end subroutine check_chart

    subroutine check_toc_links()
        !! Hyperlinks of a table of contents (paragraph style "toc 1") show
        !! without the Hyperlink character style, as in Word; others with it.
        use fortstd, only: str_to_bytes
        use fortzip, only: zip_writer_t, zip_add, zip_finish
        character(*), parameter :: NSW = 'xmlns:w="http://schemas.openxmlformats.org/' // &
            'wordprocessingml/2006/main"'
        character(*), parameter :: RELS = 'http://schemas.openxmlformats.org/officeDocument/2006/' // &
            'relationships/'
        type(zip_writer_t) :: z
        integer(int8), allocatable :: bytes(:)
        type(docx_t) :: d
        type(status_t) :: st
        character(len=:), allocatable :: link
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?>' // &
            '<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">' // &
            '<Default Extension="rels" ContentType="application/vnd.openxmlformats-package.' // &
            'relationships+xml"/><Default Extension="xml" ContentType="application/xml"/>' // &
            '<Override PartName="/word/document.xml" ContentType="application/vnd.' // &
            'openxmlformats-officedocument.wordprocessingml.document.main+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes('<?xml version="1.0"?>' // &
            '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">' // &
            '<Relationship Id="rId1" Type="' // RELS // 'officeDocument" Target="word/document.xml"/>' // &
            '</Relationships>'))
        call zip_add(z, "word/_rels/document.xml.rels", str_to_bytes('<?xml version="1.0"?>' // &
            '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">' // &
            '<Relationship Id="rId1" Type="' // RELS // 'styles" Target="styles.xml"/></Relationships>'))
        call zip_add(z, "word/styles.xml", str_to_bytes('<?xml version="1.0"?><w:styles ' // NSW // '>' // &
            '<w:style w:type="paragraph" w:styleId="Verzeichnis1"><w:name w:val="toc 1"/></w:style>' // &
            '<w:style w:type="character" w:styleId="Hyperlink"><w:name w:val="Hyperlink"/><w:rPr>' // &
            '<w:color w:val="0563C1"/><w:u w:val="single"/></w:rPr></w:style></w:styles>'))
        link = '<w:hyperlink w:anchor="a"><w:r><w:rPr><w:rStyle w:val="Hyperlink"/></w:rPr><w:t>x</w:t>' // &
            '</w:r></w:hyperlink>'
        call zip_add(z, "word/document.xml", str_to_bytes('<?xml version="1.0"?><w:document ' // NSW // &
            '><w:body><w:p><w:pPr><w:pStyle w:val="Verzeichnis1"/></w:pPr>' // link // '</w:p>' // &
            '<w:p>' // link // '</w:p><w:p><w:pPr><w:rPr><w:rStyle w:val="Hyperlink"/></w:rPr></w:pPr>' // &
            '</w:p><w:p><w:r><w:rPr><w:rFonts w:ascii="Symbol" w:hAnsi="Symbol"/></w:rPr><w:t>a' // &
            achar(239) // achar(129) // achar(162) // '</w:t></w:r><w:r><w:sym w:font="Symbol" w:char="F067"/>' // &
            '</w:r></w:p></w:body></w:document>'))
        call zip_finish(z, bytes)
        call docx_open(bytes, d, st)
        call check(st%ok(), "a table of contents opens")
        if (.not. st%ok()) return
        call check(d%runs(d%paras(1)%first_run)%rp%color == UNSET .and. &
            d%runs(d%paras(2)%first_run)%rp%color == int(z'0563C1'), &
            "contents entries without the Hyperlink style, other links with it")
        call check(d%paras(3)%mark%color == int(z'0563C1'), "a paragraph mark's character style")
        ! no document defaults: Word 2024's own, 8 pt after, lines of 278/240,
        ! 12 pt text
        call check(d%default_pp%space_after == 160 .and. d%default_pp%line == 278 .and. d%default_rp%size == 24, &
            "Word's own defaults where the document gives none")
        ! the Symbol font's a and U+F062 are alpha and beta, w:sym F067 gamma
        call check(docx_para_text(d, 4) == achar(206) // achar(177) // achar(206) // achar(178) // &
            achar(206) // achar(179) .and. trim(d%runs(d%paras(4)%first_run)%rp%font) == "Times New Roman", &
            "the Symbol font's letters in Unicode")
    end subroutine check_toc_links

    function item(num, level) result(x)
        integer, intent(in) :: num, level
        character(len=:), allocatable :: x
        character(len=8) :: a, b
        write (a, '(i0)') num
        write (b, '(i0)') level
        x = '<w:p><w:pPr><w:numPr><w:ilvl w:val="' // trim(b) // '"/><w:numId w:val="' // &
            trim(a) // '"/></w:numPr></w:pPr><w:r><w:t>x</w:t></w:r></w:p>'
    end function item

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
