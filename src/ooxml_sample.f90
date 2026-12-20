module ooxml_sample
    !! A Word document generated in code, with an element of every kind the
    !! reader handles, for tests and demonstrations: headings, direct and
    !! styled formatting, theme fonts, a hyperlink, tabs and breaks, numbered
    !! and bulleted lists, a table with borders, shading and a merged cell,
    !! tracked changes, a field, an inline image, a header and a page break.
    !! The styles part uses the prefix `x:` instead of `w:` on purpose.
    use iso_fortran_env, only: int8
    use fortstd, only: str_to_bytes
    use fortzip, only: zip_writer_t, zip_add, zip_finish, zlib_compress, crc32
    use iso_fortran_env, only: int32, int64
    implicit none
    private

    public :: docx_sample, sample_png

    character(*), parameter :: W = &
        'xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main" ' // &
        'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships" ' // &
        'xmlns:wp="http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing" ' // &
        'xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" ' // &
        'xmlns:pic="http://schemas.openxmlformats.org/drawingml/2006/picture"'
    character(*), parameter :: RELS = "http://schemas.openxmlformats.org/officeDocument/2006/relationships/"
    character(*), parameter :: Q = '"'

contains

    subroutine docx_sample(bytes)
        !! The document as a package.
        integer(int8), allocatable, intent(out) :: bytes(:)
        type(zip_writer_t) :: z
        call zip_add(z, "[Content_Types].xml", str_to_bytes(content_types()))
        call zip_add(z, "_rels/.rels", str_to_bytes(&
            '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>' // &
            '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">' // &
            '<Relationship Id="rId1" Type="' // RELS // 'officeDocument" Target="word/document.xml"/>' // &
            '</Relationships>'))
        call zip_add(z, "word/document.xml", str_to_bytes(document()))
        call zip_add(z, "word/_rels/document.xml.rels", str_to_bytes(&
            '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>' // &
            '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">' // &
            rel("rId1", "styles", "styles.xml") // rel("rId2", "numbering", "numbering.xml") // &
            rel("rId3", "theme", "theme/theme1.xml") // rel("rId4", "image", "media/image1.png") // &
            rel("rId5", "header", "header1.xml") // &
            '<Relationship Id="rId6" Type="' // RELS // 'hyperlink" Target="https://example.org/" ' // &
            'TargetMode="External"/></Relationships>'))
        call zip_add(z, "word/styles.xml", str_to_bytes(styles()))
        call zip_add(z, "word/numbering.xml", str_to_bytes(numbering()))
        call zip_add(z, "word/theme/theme1.xml", str_to_bytes(&
            '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>' // &
            '<a:theme xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" name="Office">' // &
            '<a:themeElements><a:fontScheme name="Office"><a:majorFont><a:latin typeface="Caladea"/>' // &
            '</a:majorFont><a:minorFont><a:latin typeface="Carlito"/><a:ea typeface=""/>' // &
            '<a:font script="Jpan" typeface="Yu Mincho"/></a:minorFont></a:fontScheme>' // &
            '</a:themeElements></a:theme>'))
        call zip_add(z, "word/header1.xml", str_to_bytes(&
            '<?xml version="1.0" encoding="UTF-8" standalone="yes"?><w:hdr ' // W // '>' // &
            '<w:p><w:pPr><w:jc w:val="right"/></w:pPr><w:r><w:t>Confidential draft</w:t></w:r></w:p>' // &
            '</w:hdr>'))
        call zip_add(z, "word/media/image1.png", sample_png(160, 80), level=0)
        call zip_finish(z, bytes)
    end subroutine docx_sample

    function sample_png(width, height) result(png)
        !! An RGB PNG of a colour gradient with a dark diagonal.
        integer, intent(in) :: width, height
        integer(int8), allocatable :: png(:), raw(:), z(:)
        integer :: x, y, k
        allocate (raw(height * (1 + 3 * width)))
        k = 0
        do y = 1, height
            k = k + 1
            raw(k) = 0
            do x = 1, width
                if (abs(x * height - y * width) < 2 * width) then
                    raw(k + 1:k + 3) = int([20, 20, 60], int8)
                else
                    raw(k + 1) = byte(255 * x / width)
                    raw(k + 2) = byte(255 * y / height)
                    raw(k + 3) = byte(200)
                end if
                k = k + 3
            end do
        end do
        call zlib_compress(raw, z, level=6)
        png = [int([-119, 80, 78, 71, 13, 10, 26, 10], int8), &
            chunk("IHDR", [be32(width), be32(height), int([8, 2, 0, 0, 0], int8)]), &
            chunk("IDAT", z), chunk("IEND", [integer(int8) ::])]
    end function sample_png

    function chunk(kind, data) result(c)
        character(len=4), intent(in) :: kind
        integer(int8), intent(in) :: data(:)
        integer(int8), allocatable :: c(:), typed(:)
        typed = [str_to_bytes(kind), data]
        c = [be32(size(data)), typed, be32i(crc32(typed))]
    end function chunk

    function be32(v) result(b)
        integer, intent(in) :: v
        integer(int8) :: b(4)
        b = [byte(ishft(v, -24)), byte(iand(ishft(v, -16), 255)), byte(iand(ishft(v, -8), 255)), &
            byte(iand(v, 255))]
    end function be32

    function be32i(v) result(b)
        integer(int32), intent(in) :: v
        integer(int8) :: b(4)
        integer(int64) :: u
        u = iand(int(v, int64), 4294967295_int64)
        b = [byte(int(ishft(u, -24))), byte(int(iand(ishft(u, -16), 255_int64))), &
            byte(int(iand(ishft(u, -8), 255_int64))), byte(int(iand(u, 255_int64)))]
    end function be32i

    elemental integer(int8) function byte(v)
        integer, intent(in) :: v
        integer :: m
        m = iand(v, 255)
        byte = int(merge(m - 256, m, m > 127), int8)
    end function byte

    function rel(id, kind, target) result(s)
        character(*), intent(in) :: id, kind, target
        character(len=:), allocatable :: s
        s = '<Relationship Id="' // id // '" Type="' // RELS // kind // '" Target="' // target // '"/>'
    end function rel

    function content_types() result(s)
        character(len=:), allocatable :: s
        character(*), parameter :: M = "application/vnd.openxmlformats-officedocument."
        s = '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>' // &
            '<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">' // &
            '<Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>' // &
            '<Default Extension="xml" ContentType="application/xml"/>' // &
            '<Default Extension="png" ContentType="image/png"/>' // &
            '<Override PartName="/word/document.xml" ContentType="' // M // &
            'wordprocessingml.document.main+xml"/>' // &
            '<Override PartName="/word/styles.xml" ContentType="' // M // 'wordprocessingml.styles+xml"/>' // &
            '<Override PartName="/word/numbering.xml" ContentType="' // M // &
            'wordprocessingml.numbering+xml"/>' // &
            '<Override PartName="/word/header1.xml" ContentType="' // M // 'wordprocessingml.header+xml"/>' // &
            '<Override PartName="/word/theme/theme1.xml" ContentType="' // M // 'theme+xml"/>' // &
            '</Types>'
    end function content_types

    function para(style, runs, extra) result(s)
        character(*), intent(in) :: style, runs
        character(*), intent(in), optional :: extra
        character(len=:), allocatable :: s
        s = '<w:p>'
        if (len(style) > 0 .or. present(extra)) then
            s = s // '<w:pPr>'
            if (len(style) > 0) s = s // '<w:pStyle w:val="' // style // '"/>'
            if (present(extra)) s = s // extra
            s = s // '</w:pPr>'
        end if
        s = s // runs // '</w:p>'
    end function para

    function run(text, props) result(s)
        character(*), intent(in) :: text
        character(*), intent(in), optional :: props
        character(len=:), allocatable :: s
        s = '<w:r>'
        if (present(props)) s = s // '<w:rPr>' // props // '</w:rPr>'
        s = s // '<w:t xml:space="preserve">' // text // '</w:t></w:r>'
    end function run

    function item(num, level, text) result(s)
        integer, intent(in) :: num, level
        character(*), intent(in) :: text
        character(len=:), allocatable :: s
        s = para("ListParagraph", run(text), '<w:numPr><w:ilvl w:val="' // achar(48 + level) // &
            '"/><w:numId w:val="' // achar(48 + num) // '"/></w:numPr>')
    end function item

    function cell(width, text, extra) result(s)
        integer, intent(in) :: width
        character(*), intent(in) :: text
        character(*), intent(in), optional :: extra
        character(len=:), allocatable :: s
        character(len=8) :: buf
        write (buf, '(i0)') width
        s = '<w:tc><w:tcPr><w:tcW w:w="' // trim(buf) // '" w:type="dxa"/>'
        if (present(extra)) s = s // extra
        s = s // '</w:tcPr>' // para("", run(text)) // '</w:tc>'
    end function cell

    function document() result(s)
        character(len=:), allocatable :: s
        s = '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>' // &
            '<w:document ' // W // '><w:body>' // &
            para("Heading1", run("Coil design review")) // &
            para("", run("The field is ") // run("strong", '<w:b/>') // run(" and ") // &
                run("steady", '<w:i/><w:color w:val="C00000"/>') // run(", see ") // &
                '<w:hyperlink r:id="rId6"><w:r><w:rPr><w:rStyle w:val="Hyperlink"/></w:rPr>' // &
                '<w:t>the report</w:t></w:r></w:hyperlink>' // run(".")) // &
            para("", '<w:r><w:t>Name</w:t><w:tab/><w:t>Value</w:t><w:br/><w:t>second line</w:t></w:r>') // &
            item(1, 0, "First step") // item(1, 0, "Second step") // item(1, 1, "Detail") // &
            item(1, 0, "Third step") // item(2, 0, "Apples") // item(2, 0, "Pears") // &
            '<w:tbl><w:tblPr><w:tblStyle w:val="TableGrid"/><w:tblW w:w="0" w:type="auto"/></w:tblPr>' // &
            '<w:tblGrid><w:gridCol w:w="3000"/><w:gridCol w:w="3000"/><w:gridCol w:w="3000"/></w:tblGrid>' // &
            '<w:tr><w:trPr><w:tblHeader/></w:trPr>' // cell(3000, "Quantity", '<w:shd w:val="clear" w:fill="D9E2F3"/>') // &
            cell(3000, "Unit") // cell(3000, "Value") // '</w:tr>' // &
            '<w:tr>' // cell(6000, "Field on axis", '<w:gridSpan w:val="2"/>') // cell(3000, "2.5 T") // &
            '</w:tr></w:tbl>' // &
            para("", run("Kept ") // '<w:ins w:id="1" w:author="A" w:date="2026-12-15T00:00:00Z">' // &
                run("inserted ") // '</w:ins><w:del w:id="2" w:author="A" w:date="2026-12-15T00:00:00Z">' // &
                '<w:r><w:delText>deleted </w:delText></w:r></w:del>' // run("text.")) // &
            para("", run("Date: ") // '<w:r><w:fldChar w:fldCharType="begin"/></w:r>' // &
                '<w:r><w:instrText xml:space="preserve"> DATE </w:instrText></w:r>' // &
                '<w:r><w:fldChar w:fldCharType="separate"/></w:r>' // run("15 December 2026") // &
                '<w:r><w:fldChar w:fldCharType="end"/></w:r>') // &
            para("", '<w:r><w:drawing><wp:inline><wp:extent cx="1828800" cy="914400"/>' // &
                '<wp:docPr id="1" name="Picture 1"/><a:graphic><a:graphicData uri="' // &
                'http://schemas.openxmlformats.org/drawingml/2006/picture"><pic:pic><pic:blipFill>' // &
                '<a:blip r:embed="rId4"/></pic:blipFill></pic:pic></a:graphicData></a:graphic>' // &
                '</wp:inline></w:drawing></w:r>', '<w:jc w:val="center"/>') // &
            para("Heading2", run("Results &amp; outlook")) // &
            para("", run("Before the break.") // '<w:r><w:br w:type="page"/></w:r>') // &
            para("", run("After the break."), '<w:jc w:val="both"/>') // &
            '<w:sectPr><w:headerReference w:type="default" r:id="rId5"/>' // &
            '<w:pgSz w:w="11906" w:h="16838"/><w:pgMar w:top="1417" w:right="1417" w:bottom="1134" ' // &
            'w:left="1417" w:header="708" w:footer="708" w:gutter="0"/></w:sectPr>' // &
            '</w:body></w:document>'
    end function document

    function styles() result(s)
        character(len=:), allocatable :: s
        s = '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>' // &
            '<x:styles xmlns:x="http://schemas.openxmlformats.org/wordprocessingml/2006/main">' // &
            '<x:docDefaults><x:rPrDefault><x:rPr><x:rFonts x:asciiTheme="minorHAnsi" ' // &
            'x:hAnsiTheme="minorHAnsi"/><x:sz x:val="22"/></x:rPr></x:rPrDefault>' // &
            '<x:pPrDefault><x:pPr><x:spacing x:after="160" x:line="259" x:lineRule="auto"/></x:pPr>' // &
            '</x:pPrDefault></x:docDefaults>' // &
            '<x:style x:type="paragraph" x:default="1" x:styleId="Normal"><x:name x:val="Normal"/></x:style>' // &
            '<x:style x:type="paragraph" x:styleId="Heading1"><x:name x:val="heading 1"/>' // &
            '<x:basedOn x:val="Normal"/><x:next x:val="Normal"/><x:pPr><x:keepNext/><x:spacing x:before="240" ' // &
            'x:after="0"/>' // &
            '<x:outlineLvl x:val="0"/></x:pPr><x:rPr><x:rFonts x:asciiTheme="majorHAnsi"/>' // &
            '<x:color x:val="2F5496"/><x:sz x:val="32"/></x:rPr></x:style>' // &
            '<x:style x:type="paragraph" x:styleId="Heading2"><x:name x:val="heading 2"/>' // &
            '<x:basedOn x:val="Heading1"/><x:pPr><x:outlineLvl x:val="1"/></x:pPr>' // &
            '<x:rPr><x:sz x:val="26"/></x:rPr></x:style>' // &
            '<x:style x:type="paragraph" x:styleId="ListParagraph"><x:name x:val="List Paragraph"/>' // &
            '<x:basedOn x:val="Normal"/><x:pPr><x:ind x:left="720"/><x:contextualSpacing/></x:pPr></x:style>' // &
            '<x:style x:type="character" x:styleId="Hyperlink"><x:name x:val="Hyperlink"/>' // &
            '<x:rPr><x:color x:val="0563C1"/><x:u x:val="single"/></x:rPr></x:style>' // &
            '<x:style x:type="table" x:styleId="TableGrid"><x:name x:val="Table Grid"/><x:tblPr>' // &
            '<x:tblBorders><x:top x:val="single" x:sz="4"/><x:left x:val="single" x:sz="4"/>' // &
            '<x:bottom x:val="single" x:sz="4"/><x:right x:val="single" x:sz="4"/>' // &
            '<x:insideH x:val="single" x:sz="4"/><x:insideV x:val="single" x:sz="4"/></x:tblBorders>' // &
            '</x:tblPr></x:style></x:styles>'
    end function styles

    function numbering() result(s)
        character(len=:), allocatable :: s
        s = '<?xml version="1.0" encoding="UTF-8" standalone="yes"?><w:numbering ' // W // '>' // &
            '<w:abstractNum w:abstractNumId="0">' // &
            '<w:lvl w:ilvl="0"><w:start w:val="1"/><w:numFmt w:val="decimal"/><w:lvlText w:val="%1."/>' // &
            '<w:pPr><w:ind w:left="720" w:hanging="360"/></w:pPr></w:lvl>' // &
            '<w:lvl w:ilvl="1"><w:start w:val="1"/><w:numFmt w:val="lowerLetter"/>' // &
            '<w:lvlText w:val="%2)"/><w:pPr><w:ind w:left="1440" w:hanging="360"/></w:pPr></w:lvl>' // &
            '</w:abstractNum><w:abstractNum w:abstractNumId="1">' // &
            '<w:lvl w:ilvl="0"><w:numFmt w:val="bullet"/><w:lvlText w:val="' // char_f0b7() // '"/>' // &
            '<w:pPr><w:ind w:left="720" w:hanging="360"/></w:pPr><w:rPr><w:rFonts w:ascii="Symbol" ' // &
            'w:hAnsi="Symbol" w:hint="default"/></w:rPr></w:lvl></w:abstractNum>' // &
            '<w:num w:numId="1"><w:abstractNumId w:val="0"/></w:num>' // &
            '<w:num w:numId="2"><w:abstractNumId w:val="1"/></w:num></w:numbering>'
    end function numbering

    function char_f0b7() result(s)
        !! U+F0B7, the bullet of the Symbol font, in UTF-8.
        character(len=3) :: s
        s = achar(239) // achar(130) // achar(183)
    end function char_f0b7

end module ooxml_sample
