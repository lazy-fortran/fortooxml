module ooxml_docx
    !! Word documents (WordprocessingML) as a tree of blocks: paragraphs of
    !! runs and tables of cells, each run and paragraph with its effective
    !! properties after document defaults, styles, numbering and direct
    !! formatting, and with its element in the part's XML as an anchor for
    !! edits. Tracked insertions show and deletions do not, as Word shows the
    !! final document.
    use iso_fortran_env, only: int8, int64
    use fortstd, only: status_t, status_fail, STD_ERR_FORMAT, builder_t, str_map_t, utf8_encode, &
        utf8_next, read_file
    use ooxml_xml, only: xml_doc_t, xml_parse, xml_child, xml_next, xml_attr, xml_local, xml_is, &
        xml_content, xml_ns_number, xml_has_attr, XML_ELEMENT
    use ooxml_package, only: package_t, package_open, package_part, package_rels, package_main, rel_t, &
        REL_STYLES, REL_SETTINGS, REL_FONT_TABLE, REL_FOOTNOTES, REL_ENDNOTES, REL_COMMENTS, REL_NUMBERING, REL_THEME, REL_HEADER, REL_FOOTER, REL_HYPERLINK, REL_IMAGE
    use ooxml_math, only: math_t, math_read, M_TEXT
    use ooxml_props, only: LINE_AUTO, rprops_t, pprops_t, tcprops_t, merge_r, merge_p, merge_tc, read_rprops, &
        read_pprops, read_tcprops, border_t, read_border_of, UNSET, twips, hex_color, on_off, EDGE_TOP, EDGE_LEFT, EDGE_BOTTOM, &
        EDGE_RIGHT, EDGE_INSIDE_H, EDGE_INSIDE_V
    implicit none
    private

    character(*), parameter :: NS_W = "http://schemas.openxmlformats.org/wordprocessingml/2006/main"
    character(*), parameter :: NS_W_STRICT = "http://purl.oclc.org/ooxml/wordprocessingml/main"
    character(*), parameter :: NS_MC = "http://schemas.openxmlformats.org/markup-compatibility/2006"

    integer, parameter, public :: RUN_TEXT = 1, RUN_TAB = 2, RUN_BREAK = 3, RUN_PAGE_BREAK = 4, &
        RUN_IMAGE = 5, RUN_BOX = 6, RUN_MATH = 7, RUN_COLUMN_BREAK = 8
    integer, parameter, public :: BLOCK_PARA = 1, BLOCK_TABLE = 2
    integer, parameter, public :: CHANGE_NONE = 0, CHANGE_INSERT = 1, CHANGE_DELETE = 2
    integer, parameter, public :: VMERGE_NONE = 0, VMERGE_RESTART = 1, VMERGE_CONTINUE = 2

    type, public :: run_t
        integer :: kind = RUN_TEXT
        character(len=:), allocatable :: text
        type(rprops_t) :: rp
        ! Anchor: the part (1 the main document) and its w:r element.
        integer :: part = 1, node = 0
        ! Images: part name and extent in EMU (914400 per inch).
        character(len=:), allocatable :: image, link
        integer(int64) :: cx = 0, cy = 0
        logical :: floating = .false.
        ! Anchored pictures: offsets in EMU from the frame named by `*_rel`
        ! ("page", "margin", "column", "paragraph", ...), or an alignment
        ! ("left", "center", "right", "top", "bottom") instead; the wrapping
        ! ("none", "square", "tight", "through", "topAndBottom") and whether
        ! the picture lies behind the text.
        character(len=16) :: h_rel = "column", v_rel = "paragraph", h_align = "", v_align = ""
        character(len=16) :: wrap = "none"
        ! the side text wraps on ("bothSides", "left", "right", "largest")
        ! and the space kept free around the picture, left, top, right and
        ! bottom in EMU
        character(len=16) :: wrap_side = "bothSides"
        integer(int64) :: dist(4) = 0
        integer(int64) :: h_off = 0, v_off = 0
        logical :: behind = .false.
        ! The result of a field that layout computes: "page", "numpages",
        ! "sectionpages", else "".
        character(len=12) :: field = ""
        ! RUN_BOX, a shape or text box: fill and outline colour (0xRRGGBB, -1
        ! none), outline width in EMU, text insets in EMU (left, top, right,
        ! bottom), and the blocks of its text box; `box_node` and `box_part`
        ! hold the text box's element until its paragraphs are read
        integer :: fill = -1, line = -1
        integer(int64) :: line_w = 0, insets(4) = [91440_int64, 45720_int64, 91440_int64, 45720_int64]
        integer, allocatable :: blocks(:)
        integer :: box_node = 0, box_part = 0
        integer :: note = 0                 ! a footnote or endnote reference: its note
        ! a shape of a group: its offset in EMU from the group's place
        integer(int64) :: dx = 0, dy = 0
        ! RUN_MATH: the root node of its equation in docx_t%math, and whether
        ! it is a display equation of m:oMathPara (a line of its own)
        integer :: math = 0
        logical :: display = .false.
        ! a tracked change: CHANGE_INSERT or CHANGE_DELETE, by its author; the
        ! comment whose range holds the run (index into docx_t%comments)
        integer :: change = CHANGE_NONE
        ! the first and last child element of the w:r that the run comes from
        ! (its w:t elements, a w:tab, a w:drawing, ...), the span an edit
        ! replaces; 0 for text that layout or numbering generates
        integer :: t_first = 0, t_last = 0
        character(len=64) :: author = ""
        integer :: comment = 0
        ! pictures: the cropped share of each edge (left, top, right, bottom)
        ! in thousandths of a percent, from a:srcRect
        integer :: crop(4) = 0
    end type run_t

    type, public :: comment_t
        integer :: id = -1
        character(len=64) :: author = ""
        integer, allocatable :: blocks(:)
    end type comment_t

    type, public :: note_t
        !! A footnote or endnote: its id in its part, number as referenced,
        !! whether it is an endnote, and its blocks.
        integer :: id = 0, number = 0
        logical :: endnote = .false.
        integer, allocatable :: blocks(:)
    end type note_t

    type, public :: para_t
        type(pprops_t) :: pp
        type(rprops_t) :: mark          ! properties of the paragraph's text before runs
        integer :: first_run = 1, n_runs = 0, part = 1, node = 0
        integer :: level = -1           ! outline level 0..8, -1 body text
        character(len=:), allocatable :: label  ! list number or bullet
        type(rprops_t) :: label_rp
        integer :: label_indent = 0     ! twips from the left indent to the text
        character(len=8) :: label_suffix = "tab", label_jc = "left"
        ! the font the level gives its label when it draws it in another
        ! (a Symbol or Wingdings bullet in the paragraph mark's font)
        character(len=32) :: label_face = ""
        logical :: in_box = .false.     ! in a text box, not the document's main text
        ! the paragraph mark as a tracked change: CHANGE_DELETE joins the
        ! paragraph with the next one once the change is accepted
        integer :: mark_change = CHANGE_NONE
    end type para_t

    integer, parameter, public :: WIDTH_AUTO = 0, WIDTH_TWIPS = 1, WIDTH_PCT = 2

    type, public :: cell_t
        !! `tc` holds the cell's effective properties after the table style,
        !! its conditional formats and direct formatting: its four edges with
        !! the table's outer or inside borders where the cell sets none, its
        !! margins with the table's defaults, its fill and vertical alignment.
        integer :: width = 0, span = 1, vmerge = VMERGE_NONE, fill = -1, node = 0
        integer :: col = 1                  ! first grid column
        type(tcprops_t) :: tc
        integer, allocatable :: blocks(:)
    end type cell_t

    type, public :: row_t
        type(cell_t), allocatable :: cells(:)
        integer :: height = 0, node = 0
        logical :: exact = .false., header = .false., cant_split = .false.
    end type row_t

    type, public :: table_t
        integer, allocatable :: grid(:)
        type(row_t), allocatable :: rows(:)
        integer :: indent = 0, node = 0, part = 1, align = 0
        ! Preferred width: WIDTH_TWIPS in twips, WIDTH_PCT in fiftieths of a percent.
        integer :: width_type = WIDTH_AUTO, width = 0
        logical :: fixed = .false.
        type(tcprops_t) :: tc               ! table-wide borders and cell margins
        ! w:tblpPr, a table floating at its own place with text around it:
        ! the frames its x and y count from ("text", "margin", "page"), the
        ! offsets in twips or an alignment ("left", "center", "right", "top",
        ! "bottom", ...), and the space kept free left, top, right and bottom
        logical :: floating = .false.
        character(len=8) :: h_anchor = "text", v_anchor = "text", x_spec = "", y_spec = ""
        integer :: x = 0, y = 0
        integer :: from_text(4) = 0
    end type table_t

    ! Conditional formats of table styles, in the order Word applies them.
    integer, parameter :: N_COND = 13
    character(*), parameter :: COND_NAMES(N_COND) = [character(10) :: "wholeTable", "band1Vert", &
        "band2Vert", "band1Horz", "band2Horz", "firstCol", "lastCol", "firstRow", "lastRow", &
        "nwCell", "neCell", "swCell", "seCell"]
    integer, parameter :: C_WHOLE = 1, C_BAND1V = 2, C_BAND2V = 3, C_BAND1H = 4, C_BAND2H = 5, &
        C_FIRST_COL = 6, C_LAST_COL = 7, C_FIRST_ROW = 8, C_LAST_ROW = 9, C_NW = 10, C_NE = 11, &
        C_SW = 12, C_SE = 13

    type :: cond_t
        logical :: present = .false.
        type(rprops_t) :: rp
        type(pprops_t) :: pp
        type(tcprops_t) :: tc
    end type cond_t

    type, public :: block_t
        integer :: kind = BLOCK_PARA, index = 0
    end type block_t

    type, public :: section_t
        ! A4 without w:pgSz, the European default.
        integer :: page_w = 11906, page_h = 16838
        integer :: top = 1440, bottom = 1440, left = 1440, right = 1440
        integer :: header = 708, footer = 708
        ! How the section starts ("nextPage", "continuous", "evenPage",
        ! "oddPage", "nextColumn"), its columns and the space between them.
        character(len=16) :: start = "nextPage"
        integer :: columns = 1, column_space = 720
        ! w:docGrid of type lines or linesAndChars: lines snap to multiples of
        ! this pitch (twips), 0 without such a grid
        integer :: line_pitch = 0
        ! w:pgNumType: the first page number (UNSET: go on) and its format
        integer :: page_start = UNSET
        character(len=16) :: page_format = "decimal"
        integer :: last_block = 0      ! last body block of the section
        integer, allocatable :: header_blocks(:), footer_blocks(:)
        character(len=:), allocatable :: header_part, footer_part
        ! w:titlePg: the section's first page shows the "first" header and
        ! footer (none when the section has none of that type)
        logical :: title_page = .false.
        integer, allocatable :: first_header_blocks(:), first_footer_blocks(:)
        character(len=:), allocatable :: first_header_part, first_footer_part
        ! headers and footers of even pages, when the settings ask for them
        integer, allocatable :: even_header_blocks(:), even_footer_blocks(:)
        character(len=:), allocatable :: even_header_part, even_footer_part
        ! w:pgBorders: top, left, bottom, right, measured from the page's edge
        ! (`border_from_text` false) or from the text
        type(border_t) :: page_border(4)
        logical :: border_from_text = .false.
    end type section_t

    type, public :: part_t
        character(len=:), allocatable :: name
        type(xml_doc_t) :: xml
        type(rel_t), allocatable :: rels(:)
    end type part_t

    type :: style_t
        character(len=64) :: id = "", based_on = "", kind = ""
        character(len=128) :: name = ""
        type(rprops_t) :: rp
        type(pprops_t) :: pp
        type(tcprops_t) :: tbl              ! table styles: w:tblPr
        type(cond_t) :: cond(N_COND)        ! table styles: w:tblStylePr
        integer :: band_rows = UNSET, band_cols = UNSET
        logical :: default = .false.
    end type style_t

    type :: level_t
        character(len=16) :: fmt = "decimal"
        character(len=:), allocatable :: text
        integer :: start = 1
        ! after the label: "tab", "space" or "nothing"; its alignment at the
        ! number position; the level it restarts after (UNSET: any higher,
        ! 0: never); legal numbering shows all levels as decimals
        character(len=8) :: suffix = "tab", jc = "left"
        integer :: restart = UNSET
        logical :: legal = .false.
        type(pprops_t) :: pp
        type(rprops_t) :: rp
    end type level_t

    type :: abstract_t
        integer :: id = -1
        type(level_t) :: lvl(0:8)
        ! Word counts the list instances of one abstract list together
        integer :: counter(0:8) = 0
        logical :: started(0:8) = .false.
    end type abstract_t

    type :: num_t
        integer :: id = -1, abstract = -1
        integer :: start_override(0:8) = UNSET
        logical :: overridden(0:8) = .false.   ! its start override was applied
    end type num_t

    type, public :: docx_t
        type(package_t) :: pkg
        type(part_t), allocatable :: parts(:)
        integer :: n_parts = 0
        type(run_t), allocatable :: runs(:)
        type(para_t), allocatable :: paras(:)
        type(table_t), allocatable :: tables(:)
        type(block_t), allocatable :: blocks(:)
        integer :: n_runs = 0, n_paras = 0, n_tables = 0, n_blocks = 0
        integer, allocatable :: body(:)
        type(section_t), allocatable :: sections(:)
        type(rprops_t) :: default_rp
        type(pprops_t) :: default_pp
        type(style_t), allocatable :: styles(:)
        type(str_map_t) :: style_index
        type(abstract_t), allocatable :: abstracts(:)
        type(num_t), allocatable :: nums(:)
        character(len=64) :: major_font = "", minor_font = ""
        ! the theme's East Asian fonts, major (1) and minor (2): a:ea, then
        ! those of the scripts Hans, Hant, Jpan and Hang
        character(len=64) :: theme_ea(2, 5) = ""
        ! the theme's complex-script fonts (a:cs), major and minor
        character(len=64) :: theme_cs(2) = ""
        ! the East Asian language of theme fonts (w:themeFontLang w:eastAsia)
        character(len=16) :: lang_ea = ""
        ! theme colours dk1, lt1, dk2, lt2, accent1..6, hlink, folHlink (0xRRGGBB)
        integer :: theme_colors(12) = [0, int(z'FFFFFF'), int(z'44546A'), int(z'E7E6E6'), &
            int(z'4472C4'), int(z'ED7D31'), int(z'A5A5A5'), int(z'FFC000'), int(z'5B9BD5'), &
            int(z'70AD47'), int(z'0563C1'), int(z'954F72')]
        ! The font table: names with their alternative name and family class
        ! ("roman", "swiss", "modern", "script", "decorative", "auto").
        character(len=64), allocatable :: font_names(:), font_alts(:), font_classes(:)
        ! with a Unicode and code page signature, with a PANOSE number not 0
        logical, allocatable :: font_sigs(:), font_panose(:)
        integer :: w = 0, mc = 0, footnote_count = 0
        type(note_t), allocatable :: notes(:)
        integer :: n_notes = 0
        integer :: note_now = 0             ! the note being read, for its w:footnoteRef
        ! Word's compatibility mode (15 for Word 2013 and later); before 15
        ! a table's left edge sits a cell margin left of its indent.
        integer :: compat = 12
        integer :: default_tab = 720        ! twips between default tab stops
        logical :: even_odd = .false.       ! w:evenAndOddHeaders
        ! automatic hyphenation: on, the hyphenation zone in twips (the space
        ! a line may leave free before a word is hyphenated), capitals
        ! excluded, and the most hyphens in a row (0 any number)
        logical :: auto_hyphens = .false., no_caps_hyphens = .false.
        ! w:doNotUseHTMLParagraphAutoSpacing: automatic spacing switched off
        logical :: no_html_spacing = .false.
        integer :: hyphen_zone = 360, hyphen_limit = 0
        type(math_t) :: math                ! equations of all RUN_MATH runs
        type(comment_t), allocatable :: comments(:)
        integer :: n_comments = 0
        ! while reading: the change being read and its author, the open comments
        integer :: change_now = CHANGE_NONE
        character(len=64) :: author_now = ""
        integer, allocatable :: open_comments(:)
        ! the outermost field being read: its code, the kind of its result,
        ! and whether a result run was seen
        character(len=:), allocatable :: field_code
        character(len=12) :: field_kind = ""
        logical :: field_result = .false.
        integer :: field_checkbox = -1      ! a form checkbox field: 0 clear, 1 checked
        ! the paragraph being read is an entry of a table of contents (style
        ! "toc N"), whose hyperlinks Word shows without the Hyperlink style
        logical :: toc_entry = .false.
    end type docx_t

    public :: docx_open, docx_open_file, docx_load, docx_para_text, docx_body_paras, docx_font, rel_target, &
        docx_font_alternative, docx_font_ea, docx_font_ea_default, docx_font_cs

contains

    subroutine docx_open_file(path, d, st)
        !! The Word document in file `path`.
        character(*), intent(in) :: path
        type(docx_t), intent(out) :: d
        type(status_t), intent(out) :: st
        integer(int8), allocatable :: bytes(:)
        call read_file(path, bytes, st)
        if (.not. st%ok()) return
        call docx_open(bytes, d, st)
    end subroutine docx_open_file

    subroutine docx_open(bytes, d, st)
        !! The Word document held in `bytes`; the package stays open in `d%pkg`
        !! so that edits can save it with untouched parts copied.
        integer(int8), intent(in) :: bytes(:)
        type(docx_t), intent(out) :: d
        type(status_t), intent(out) :: st
        call package_open(bytes, d%pkg, st)
        if (.not. st%ok()) return
        call docx_load(d, st)
    end subroutine docx_open

    subroutine docx_load(d, st)
        !! The document model of the package in d%pkg (read again after edits
        !! replaced its parts).
        type(docx_t), intent(inout) :: d
        type(status_t), intent(out) :: st
        character(len=:), allocatable :: main
        integer :: body, k
        allocate (d%parts(4), d%runs(256), d%paras(64), d%tables(8), d%blocks(64))
        allocate (d%styles(0), d%abstracts(0), d%nums(0), d%sections(0))
        call package_main(d%pkg, main, st)
        if (.not. st%ok()) return
        call add_part(d, main, st)
        if (.not. st%ok()) return
        d%w = xml_ns_number(d%parts(1)%xml, NS_W)
        if (d%w == 0) d%w = xml_ns_number(d%parts(1)%xml, NS_W_STRICT)
        d%mc = xml_ns_number(d%parts(1)%xml, NS_MC)
        if (d%w == 0) then
            st = status_fail(STD_ERR_FORMAT, main // " is not a WordprocessingML document")
            return
        end if
        call load_theme(d)
        call load_font_table(d)
        call load_settings(d)
        call load_styles(d)
        call load_numbering(d)
        body = xml_child(d%parts(1)%xml, d%parts(1)%xml%root, d%w, "body")
        if (body == 0) then
            st = status_fail(STD_ERR_FORMAT, "the document has no body")
            return
        end if
        allocate (d%body(0))
        call parse_blocks(d, 1, body, d%body, rprops_t(), pprops_t())
        if (size(d%sections) == 0) then
            call add_section(d, 1, 0)
        end if
        d%sections(size(d%sections))%last_block = size(d%body)
        do k = 1, size(d%sections)
            call load_header_footer(d, k)
        end do
        call load_comments(d)
        call load_notes(d, REL_FOOTNOTES, .false.)
        call load_notes(d, REL_ENDNOTES, .true.)
    end subroutine docx_load

    ! --- parts, theme, styles, numbering -------------------------------------

    subroutine add_part(d, name, st)
        type(docx_t), intent(inout) :: d
        character(*), intent(in) :: name
        type(status_t), intent(out) :: st
        type(part_t), allocatable :: grown(:)
        character(len=:), allocatable :: text
        type(status_t) :: rst
        if (d%n_parts == size(d%parts)) then
            allocate (grown(2 * d%n_parts))
            grown(1:d%n_parts) = d%parts(1:d%n_parts)
            call move_alloc(grown, d%parts)
        end if
        call package_part(d%pkg, name, text, st)
        if (.not. st%ok()) return
        d%n_parts = d%n_parts + 1
        associate (p => d%parts(d%n_parts))
            p%name = name
            call xml_parse(text, p%xml, st)
            call package_rels(d%pkg, name, p%rels, rst)
        end associate
    end subroutine add_part

    function rel_target(d, part, id, rtype) result(target)
        !! Target of relationship `id` of a part, or of the first one of type `rtype`.
        type(docx_t), intent(in) :: d
        integer, intent(in) :: part
        character(*), intent(in) :: id
        character(*), intent(in), optional :: rtype
        character(len=:), allocatable :: target
        integer :: k
        target = ""
        do k = 1, size(d%parts(part)%rels)
            associate (r => d%parts(part)%rels(k))
                if (present(rtype)) then
                    if (r%type == rtype) then
                        target = r%target
                        return
                    end if
                else if (r%id == id) then
                    target = r%target
                    return
                end if
            end associate
        end do
    end function rel_target

    subroutine load_theme(d)
        !! Major and minor Latin fonts of the theme, for `asciiTheme` fonts.
        type(docx_t), intent(inout) :: d
        type(xml_doc_t) :: x
        character(len=:), allocatable :: name, text
        type(status_t) :: st
        integer :: k
        name = rel_target(d, 1, "", REL_THEME)
        if (len(name) == 0) return
        call package_part(d%pkg, name, text, st)
        if (.not. st%ok()) return
        call xml_parse(text, x, st)
        if (.not. st%ok()) return
        do k = 1, x%n
            if (x%nodes(k)%kind /= XML_ELEMENT) cycle
            if (x%nodes(k)%parent > 0) then
                if (xml_local(x, x%nodes(k)%parent) == "clrScheme") call theme_color(k)
            end if
            if (x%nodes(k)%parent == 0) cycle
            if (xml_local(x, k) == "ea" .or. xml_local(x, k) == "font") call theme_ea(k)
            if (xml_local(x, k) == "cs") then
                select case (xml_local(x, x%nodes(k)%parent))
                case ("majorFont")
                    d%theme_cs(1) = xml_attr(x, k, "typeface")
                case ("minorFont")
                    d%theme_cs(2) = xml_attr(x, k, "typeface")
                end select
            end if
            if (xml_local(x, k) /= "latin") cycle
            select case (xml_local(x, x%nodes(k)%parent))
            case ("majorFont")
                d%major_font = xml_attr(x, k, "typeface")
            case ("minorFont")
                d%minor_font = xml_attr(x, k, "typeface")
            end select
        end do
    contains
        subroutine theme_ea(e)
            integer, intent(in) :: e
            integer :: which, slot
            select case (xml_local(x, x%nodes(e)%parent))
            case ("majorFont")
                which = 1
            case ("minorFont")
                which = 2
            case default
                return
            end select
            slot = 0
            if (xml_local(x, e) == "ea") then
                slot = 1
            else
                select case (xml_attr(x, e, "script"))
                case ("Hans")
                    slot = 2
                case ("Hant")
                    slot = 3
                case ("Jpan")
                    slot = 4
                case ("Hang")
                    slot = 5
                end select
            end if
            if (slot > 0) d%theme_ea(which, slot) = xml_attr(x, e, "typeface")
        end subroutine theme_ea

        subroutine theme_color(e)
            integer, intent(in) :: e
            character(*), parameter :: NAMES(12) = [character(8) :: "dk1", "lt1", "dk2", "lt2", &
                "accent1", "accent2", "accent3", "accent4", "accent5", "accent6", "hlink", "folHlink"]
            integer :: j, c
            j = findloc(NAMES, xml_local(x, e), 1)
            if (j == 0) return
            c = x%nodes(e)%first
            do while (c > 0)
                if (x%nodes(c)%kind == XML_ELEMENT) then
                    if (xml_local(x, c) == "srgbClr") d%theme_colors(j) = hex_color(xml_attr(x, c, "val"))
                    if (xml_local(x, c) == "sysClr") d%theme_colors(j) = hex_color(xml_attr(x, c, "lastClr"))
                end if
                c = x%nodes(c)%next
            end do
        end subroutine theme_color
    end subroutine load_theme

    subroutine load_font_table(d)
        type(docx_t), intent(inout) :: d
        type(xml_doc_t) :: x
        character(len=:), allocatable :: name, text
        type(status_t) :: st
        integer :: c, e, n, w
        allocate (d%font_names(0), d%font_alts(0), d%font_classes(0), d%font_sigs(0), d%font_panose(0))
        name = rel_target(d, 1, "", REL_FONT_TABLE)
        if (len(name) == 0) return
        call package_part(d%pkg, name, text, st)
        if (.not. st%ok()) return
        call xml_parse(text, x, st)
        if (.not. st%ok()) return
        w = xml_ns_number(x, NS_W)
        if (w == 0) w = xml_ns_number(x, NS_W_STRICT)
        n = 0
        c = x%nodes(x%root)%first
        do while (c > 0)
            if (xml_is(x, c, w, "font")) n = n + 1
            c = xml_next(x, c)
        end do
        deallocate (d%font_names, d%font_alts, d%font_classes, d%font_sigs, d%font_panose)
        allocate (d%font_names(n), d%font_alts(n), d%font_classes(n), d%font_sigs(n), d%font_panose(n))
        n = 0
        c = x%nodes(x%root)%first
        do while (c > 0)
            if (xml_is(x, c, w, "font")) then
                n = n + 1
                d%font_names(n) = xml_attr(x, c, "name")
                d%font_alts(n) = ""
                d%font_classes(n) = ""
                e = xml_child(x, c, w, "altName")
                if (e > 0) d%font_alts(n) = xml_attr(x, e, "val")
                e = xml_child(x, c, w, "family")
                if (e > 0) d%font_classes(n) = xml_attr(x, e, "val")
                d%font_sigs(n) = xml_child(x, c, w, "sig") > 0
                e = xml_child(x, c, w, "panose1")
                d%font_panose(n) = .false.
                if (e > 0) d%font_panose(n) = verify(xml_attr(x, e, "val"), "0") > 0
            end if
            c = xml_next(x, c)
        end do
    end subroutine load_font_table

    function docx_font_alternative(d, family) result(alt)
        !! What Word 2024 draws when `family` is not installed: the font
        !! table's alternative name; the document's own font for script and
        !! decorative fonts; Calibri for a font of no class with a signature
        !! or a PANOSE number; else Cambria, also for roman, swiss and modern
        !! ones. (Word matches some signatures with other fonts, such as
        !! Helvetica Neue's with Sylfaen.)
        type(docx_t), intent(in) :: d
        character(*), intent(in) :: family
        character(len=:), allocatable :: alt
        integer :: k
        alt = "Cambria"
        if (.not. allocated(d%font_names)) return
        do k = 1, size(d%font_names)
            if (trim(d%font_names(k)) /= family) cycle
            alt = trim(d%font_alts(k))
            if (len(alt) > 0) return
            select case (trim(d%font_classes(k)))
            case ("script", "decorative")
                ! no standard font of the class: the document's own font
                alt = trim(d%default_rp%font)
                if (len(alt) == 0) alt = trim(d%minor_font)
                if (len(alt) == 0) alt = "Calibri"
            case ("auto", "")
                alt = merge("Calibri", "Cambria", d%font_sigs(k) .or. d%font_panose(k))
            case default
                alt = "Cambria"
            end select
            return
        end do
    end function docx_font_alternative

    subroutine load_settings(d)
        !! The compatibility mode of `w:compat/w:compatSetting`.
        type(docx_t), intent(inout) :: d
        type(xml_doc_t) :: x
        character(len=:), allocatable :: name, text
        type(status_t) :: st
        integer :: k, v, ios
        name = rel_target(d, 1, "", REL_SETTINGS)
        if (len(name) == 0) return
        call package_part(d%pkg, name, text, st)
        if (.not. st%ok()) return
        call xml_parse(text, x, st)
        if (.not. st%ok()) return
        do k = 1, x%n
            if (x%nodes(k)%kind /= XML_ELEMENT) cycle
            if (xml_local(x, k) == "evenAndOddHeaders") d%even_odd = on_off(x, k) == 1
            if (xml_local(x, k) == "themeFontLang") d%lang_ea = xml_attr(x, k, "eastAsia")
            if (xml_local(x, k) == "autoHyphenation") d%auto_hyphens = on_off(x, k) == 1
            if (xml_local(x, k) == "doNotUseHTMLParagraphAutoSpacing") d%no_html_spacing = on_off(x, k) == 1
            if (xml_local(x, k) == "doNotHyphenateCaps") d%no_caps_hyphens = on_off(x, k) == 1
            if (xml_local(x, k) == "hyphenationZone") then
                v = twips(x, k, "val")
                if (v /= UNSET .and. v >= 0) d%hyphen_zone = v
            end if
            if (xml_local(x, k) == "consecutiveHyphenLimit") then
                v = twips(x, k, "val")
                if (v /= UNSET .and. v >= 0) d%hyphen_limit = v
            end if
            if (xml_local(x, k) == "defaultTabStop") then
                v = twips(x, k, "val")
                if (v /= UNSET .and. v > 0) d%default_tab = v
                cycle
            end if
            if (xml_local(x, k) /= "compatSetting") cycle
            if (xml_attr(x, k, "name") /= "compatibilityMode") cycle
            text = xml_attr(x, k, "val")
            read (text, *, iostat=ios) v
            if (ios == 0) d%compat = v
        end do
    end subroutine load_settings

    subroutine load_styles(d)
        type(docx_t), intent(inout) :: d
        type(xml_doc_t) :: x
        character(len=:), allocatable :: name, text
        type(status_t) :: st
        type(style_t), allocatable :: all(:)
        integer :: c, w, n, dd, e, tblpr
        ! where the document gives none, Word 2024's own defaults: 12 pt text,
        ! 8 pt after a paragraph and lines of 278/240 (1.16)
        d%default_rp%size = 24
        d%default_pp%space_after = 160
        d%default_pp%line = 278
        d%default_pp%line_rule = LINE_AUTO
        name = rel_target(d, 1, "", REL_STYLES)
        if (len(name) == 0) return
        call package_part(d%pkg, name, text, st)
        if (.not. st%ok()) return
        call xml_parse(text, x, st)
        if (.not. st%ok()) return
        w = xml_ns_number(x, NS_W)
        if (w == 0) w = xml_ns_number(x, NS_W_STRICT)
        dd = xml_child(x, x%root, w, "docDefaults")
        if (dd > 0) then
            if (xml_child(x, dd, w, "rPrDefault") > 0) then
                e = xml_child(x, xml_child(x, dd, w, "rPrDefault"), w, "rPr")
                d%default_rp = read_rprops(x, e, w)
            end if
            if (xml_child(x, dd, w, "pPrDefault") > 0) then
                e = xml_child(x, xml_child(x, dd, w, "pPrDefault"), w, "pPr")
                d%default_pp = read_pprops(x, e, w)
            end if
        end if
        allocate (all(x%n))
        n = 0
        c = x%nodes(x%root)%first
        do while (c > 0)
            if (xml_is(x, c, w, "style")) then
                n = n + 1
                all(n)%id = xml_attr(x, c, "styleId")
                all(n)%kind = xml_attr(x, c, "type")
                all(n)%default = xml_attr(x, c, "default") == "1" .or. &
                    xml_attr(x, c, "default") == "true"
                e = xml_child(x, c, w, "name")
                if (e > 0) all(n)%name = xml_attr(x, e, "val")
                e = xml_child(x, c, w, "basedOn")
                if (e > 0) all(n)%based_on = xml_attr(x, e, "val")
                all(n)%rp = read_rprops(x, xml_child(x, c, w, "rPr"), w)
                all(n)%pp = read_pprops(x, xml_child(x, c, w, "pPr"), w)
                all(n)%pp%style = ""
                all(n)%rp%style = ""
                tblpr = xml_child(x, c, w, "tblPr")
                all(n)%tbl = read_tcprops(x, tblpr, w, "tblBorders", "tblCellMar")
                all(n)%band_rows = twips(x, xml_child(x, tblpr, w, "tblStyleRowBandSize"), "val")
                all(n)%band_cols = twips(x, xml_child(x, tblpr, w, "tblStyleColBandSize"), "val")
                call read_conds(x, c, w, all(n))
                call d%style_index%set(trim(all(n)%id), int(n, int64))
            end if
            c = xml_next(x, c)
        end do
        deallocate (d%styles)
        allocate (d%styles(n))
        d%styles = all(1:n)
    end subroutine load_styles

    subroutine read_conds(x, style, w, st)
        !! The `w:tblStylePr` conditional formats of a table style.
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: style, w
        type(style_t), intent(inout) :: st
        integer :: c, k
        c = x%nodes(style)%first
        do while (c > 0)
            if (xml_is(x, c, w, "tblStylePr")) then
                k = findloc(COND_NAMES, xml_attr(x, c, "type"), 1)
                if (k > 0) then
                    st%cond(k)%present = .true.
                    st%cond(k)%rp = read_rprops(x, xml_child(x, c, w, "rPr"), w)
                    st%cond(k)%pp = read_pprops(x, xml_child(x, c, w, "pPr"), w)
                    st%cond(k)%pp%style = ""
                    st%cond(k)%rp%style = ""
                    st%cond(k)%tc = merge_tc(read_tcprops(x, xml_child(x, c, w, "tblPr"), w, &
                        "tblBorders", "tblCellMar"), &
                        read_tcprops(x, xml_child(x, c, w, "tcPr"), w, "tcBorders", "tcMar"))
                end if
            end if
            c = xml_next(x, c)
        end do
    end subroutine read_conds

    integer function style_of(d, id, kind) result(k)
        !! Index of style `id`, or of the default style of `kind` when `id` is empty.
        type(docx_t), intent(in) :: d
        character(*), intent(in) :: id, kind
        integer(int64) :: v
        k = 0
        if (len_trim(id) > 0) then
            if (d%style_index%get(trim(id), v)) k = int(v)
            return
        end if
        do k = 1, size(d%styles)
            if (d%styles(k)%default .and. d%styles(k)%kind == kind) return
        end do
        k = 0
    end function style_of

    recursive subroutine style_chain(d, k, rp, pp, depth)
        !! Properties of style k after its basedOn ancestors.
        type(docx_t), intent(in) :: d
        integer, intent(in) :: k, depth
        type(rprops_t), intent(inout) :: rp
        type(pprops_t), intent(inout) :: pp
        integer :: base
        if (k == 0 .or. depth > 16) return
        base = style_of(d, d%styles(k)%based_on, d%styles(k)%kind)
        if (len_trim(d%styles(k)%based_on) > 0 .and. base /= k) &
            call style_chain(d, base, rp, pp, depth + 1)
        rp = merge_r(rp, d%styles(k)%rp)
        pp = merge_p(pp, d%styles(k)%pp)
    end subroutine style_chain

    subroutine load_numbering(d)
        type(docx_t), intent(inout) :: d
        type(xml_doc_t) :: x
        character(len=:), allocatable :: name, text
        type(status_t) :: st
        integer :: c, w, na, nn, l, ilvl, e, o
        name = rel_target(d, 1, "", REL_NUMBERING)
        if (len(name) == 0) return
        call package_part(d%pkg, name, text, st)
        if (.not. st%ok()) return
        call xml_parse(text, x, st)
        if (.not. st%ok()) return
        w = xml_ns_number(x, NS_W)
        if (w == 0) w = xml_ns_number(x, NS_W_STRICT)
        na = 0
        nn = 0
        c = x%nodes(x%root)%first
        do while (c > 0)
            if (xml_is(x, c, w, "abstractNum")) na = na + 1
            if (xml_is(x, c, w, "num")) nn = nn + 1
            c = xml_next(x, c)
        end do
        deallocate (d%abstracts, d%nums)
        allocate (d%abstracts(na), d%nums(nn))
        na = 0
        nn = 0
        c = x%nodes(x%root)%first
        do while (c > 0)
            if (xml_is(x, c, w, "abstractNum")) then
                na = na + 1
                d%abstracts(na)%id = twips(x, c, "abstractNumId")
                do ilvl = 0, 8
                    d%abstracts(na)%lvl(ilvl)%text = ""
                end do
                l = xml_child(x, c, w, "lvl")
                do while (l > 0)
                    if (xml_is(x, l, w, "lvl")) then
                        ilvl = twips(x, l, "ilvl")
                        if (ilvl >= 0 .and. ilvl <= 8) then
                            associate (lv => d%abstracts(na)%lvl(ilvl))
                                e = xml_child(x, l, w, "numFmt")
                                if (e > 0) lv%fmt = xml_attr(x, e, "val")
                                e = xml_child(x, l, w, "lvlText")
                                if (e > 0) lv%text = xml_attr(x, e, "val")
                                e = twips(x, xml_child(x, l, w, "start"), "val")
                                if (e /= UNSET) lv%start = e
                                lv%pp = read_pprops(x, xml_child(x, l, w, "pPr"), w)
                                lv%rp = read_rprops(x, xml_child(x, l, w, "rPr"), w)
                                e = xml_child(x, l, w, "suff")
                                if (e > 0) lv%suffix = xml_attr(x, e, "val", "tab")
                                e = xml_child(x, l, w, "lvlJc")
                                if (e > 0) lv%jc = xml_attr(x, e, "val", "left")
                                if (trim(lv%jc) == "start") lv%jc = "left"
                                if (trim(lv%jc) == "end") lv%jc = "right"
                                lv%restart = twips(x, xml_child(x, l, w, "lvlRestart"), "val")
                                lv%legal = on_off(x, xml_child(x, l, w, "isLgl")) == 1
                            end associate
                        end if
                    end if
                    l = xml_next(x, l)
                end do
            else if (xml_is(x, c, w, "num")) then
                nn = nn + 1
                d%nums(nn)%id = twips(x, c, "numId")
                d%nums(nn)%abstract = twips(x, xml_child(x, c, w, "abstractNumId"), "val")
                o = xml_child(x, c, w, "lvlOverride")
                do while (o > 0)
                    if (xml_is(x, o, w, "lvlOverride")) then
                        ilvl = twips(x, o, "ilvl")
                        e = twips(x, xml_child(x, o, w, "startOverride"), "val")
                        if (ilvl >= 0 .and. ilvl <= 8) d%nums(nn)%start_override(ilvl) = e
                    end if
                    o = xml_next(x, o)
                end do
            end if
            c = xml_next(x, c)
        end do
    end subroutine load_numbering

    subroutine numbering_of(d, num_id, ilvl, num, abs)
        type(docx_t), intent(in) :: d
        integer, intent(in) :: num_id, ilvl
        integer, intent(out) :: num, abs
        integer :: k
        num = 0
        abs = 0
        if (num_id == UNSET .or. num_id == 0 .or. ilvl < 0 .or. ilvl > 8) return
        do k = 1, size(d%nums)
            if (d%nums(k)%id == num_id) num = k
        end do
        if (num == 0) return
        do k = 1, size(d%abstracts)
            if (d%abstracts(k)%id == d%nums(num)%abstract) abs = k
        end do
        if (abs == 0) num = 0
    end subroutine numbering_of

    function list_label(d, num, abs, ilvl) result(label)
        !! Advances the counters of list `num` at level `ilvl` and gives its label.
        type(docx_t), intent(inout) :: d
        integer, intent(in) :: num, abs, ilvl
        character(len=:), allocatable :: label, pattern
        type(builder_t) :: b
        integer :: k, j, lv
        associate (n => d%nums(num), a => d%abstracts(abs))
            ! a start override restarts the shared counter once, at this instance
            if (n%start_override(ilvl) /= UNSET .and. .not. n%overridden(ilvl)) then
                a%counter(ilvl) = n%start_override(ilvl) - 1
                a%started(ilvl) = .true.
                n%overridden(ilvl) = .true.
            end if
            do k = 0, 8
                if (.not. a%started(k)) a%counter(k) = a%lvl(k)%start - 1
            end do
            a%counter(ilvl) = a%counter(ilvl) + 1
            a%started(ilvl) = .true.
            do k = ilvl + 1, 8
                ! lower levels restart after this one, unless they say otherwise
                if (a%lvl(k)%restart == UNSET) then
                    a%started(k) = .false.
                else if (a%lvl(k)%restart > 0 .and. ilvl <= a%lvl(k)%restart - 1) then
                    a%started(k) = .false.
                end if
            end do
            if (a%lvl(ilvl)%fmt == "bullet") then
                ! a bullet in the Symbol font is that font's character
                ! (U+F0AE an arrow); other private-use bullets as Wingdings'
                if (trim(a%lvl(ilvl)%rp%font) == "Symbol") then
                    label = symbol_unicode(a%lvl(ilvl)%text)
                else
                    label = bullet(a%lvl(ilvl)%text)
                end if
                return
            end if
            if (a%lvl(ilvl)%fmt == "none") then
                label = ""
                return
            end if
            pattern = a%lvl(ilvl)%text
            k = 1
            do while (k <= len(pattern))
                if (pattern(k:k) == '%' .and. k < len(pattern)) then
                    j = index('123456789', pattern(k + 1:k + 1))
                    if (j > 0) then
                        lv = j - 1
                        if (a%lvl(ilvl)%legal) then
                            call b%add(format_number(a%counter(lv), "decimal"))
                        else
                            call b%add(format_number(a%counter(lv), a%lvl(lv)%fmt))
                        end if
                        k = k + 2
                        cycle
                    end if
                end if
                call b%add(pattern(k:k))
                k = k + 1
            end do
            label = b%str()
        end associate
    end function list_label

    function bullet(text) result(s)
        !! Bullets of the Symbol and Wingdings private-use area as Unicode.
        character(*), intent(in) :: text
        character(len=:), allocatable :: s
        integer :: k, cp
        s = text
        if (len(text) == 0) then
            s = utf8_encode(8226)
            return
        end if
        k = 1
        call utf8_next(text, k, cp)
        select case (cp)
        case (61623)                    ! Symbol bullet
            s = utf8_encode(8226)
        case (61548)                    ! Wingdings filled circle
            s = utf8_encode(9679)
        case (61550)                    ! Wingdings filled square
            s = utf8_encode(9632)
        case (61553)                    ! Wingdings shadowed box
            s = utf8_encode(10065)
        case (61557)                    ! Wingdings diamond
            s = utf8_encode(9670)
        case (61558)                    ! Wingdings four diamonds
            s = utf8_encode(10070)
        case (61607)                    ! Wingdings small square
            s = utf8_encode(9642)
        case (61601)                    ! Wingdings circle
            s = utf8_encode(9675)
        case (61656)                    ! Wingdings arrowhead
            s = utf8_encode(10146)
        case (61659)                    ! Wingdings arrow
            s = utf8_encode(10132)
        case (61691)                    ! Wingdings ballot x
            s = utf8_encode(10007)
        case (61692)                    ! Wingdings check
            s = utf8_encode(10003)
        case (61485)                    ! Symbol minus
            s = utf8_encode(8211)
        case default
            if (cp >= 61472 .and. cp <= 61695) s = utf8_encode(8226)
        end select
    end function bullet

    function symbol_unicode(s) result(t)
        !! UTF-8 text in the Symbol font (its characters at U+F020 to U+F0FF or
        !! at their byte codes) in Unicode: a is alpha, b beta, and so on.
        character(*), intent(in) :: s
        character(len=:), allocatable :: t
        integer, parameter :: UPPER(65:90) = [913, 914, 935, 916, 917, 934, 915, 919, 921, 977, 922, 923, &
            924, 925, 927, 928, 920, 929, 931, 932, 933, 962, 937, 926, 936, 918]
        integer, parameter :: LOWER(97:122) = [945, 946, 967, 948, 949, 966, 947, 951, 953, 981, 954, 955, &
            956, 957, 959, 960, 952, 961, 963, 964, 965, 982, 969, 958, 968, 950]
        integer, parameter :: HIGH(160:254) = [8364, 978, 8242, 8804, 8260, 8734, 402, 9827, 9830, 9829, &
            9824, 8596, 8592, 8593, 8594, 8595, 176, 177, 8243, 8805, 215, 8733, 8706, 8226, 247, 8800, &
            8801, 8776, 8230, 9168, 9135, 8629, 8501, 8465, 8476, 8472, 8855, 8853, 8709, 8745, 8746, &
            8835, 8839, 8836, 8834, 8838, 8712, 8713, 8736, 8711, 174, 169, 8482, 8719, 8730, 8901, 172, &
            8743, 8744, 8660, 8656, 8657, 8658, 8659, 9674, 9001, 174, 169, 8482, 8721, 9115, 9116, 9117, &
            9121, 9122, 9123, 9127, 9128, 9129, 9130, 63743, 9002, 8747, 8992, 9134, 8993, 9118, 9119, &
            9120, 9124, 9125, 9126, 9131, 9132, 9133]
        integer :: i, c, n, b0, k
        t = ""
        i = 1
        do while (i <= len(s))
            b0 = iachar(s(i:i))
            if (b0 < 128) then
                n = 0
                c = b0
            else if (b0 >= 240) then
                n = 3
                c = iand(b0, 7)
            else if (b0 >= 224) then
                n = 2
                c = iand(b0, 15)
            else
                n = 1
                c = iand(b0, 31)
            end if
            do k = 1, n
                if (i + k <= len(s)) c = c * 64 + iand(iachar(s(i + k:i + k)), 63)
            end do
            i = i + n + 1
            if (c >= 61472 .and. c <= 61695) c = c - 61440
            select case (c)
            case (65:90)
                c = UPPER(c)
            case (97:122)
                c = LOWER(c)
            case (160:254)
                c = HIGH(c)
            case (34)
                c = 8704
            case (36)
                c = 8707
            case (39)
                c = 8715
            case (42)
                c = 8727
            case (45)
                c = 8722
            case (64)
                c = 8773
            case (92)
                c = 8756
            case (94)
                c = 8869
            case (96)
                c = 8254
            case (126)
                c = 8764
            end select
            t = t // utf8_encode(c)
        end do
    end function symbol_unicode

    function format_number(v, fmt) result(s)
        integer, intent(in) :: v
        character(*), intent(in) :: fmt
        character(len=:), allocatable :: s
        character(len=16) :: buf
        select case (fmt)
        case ("lowerLetter")
            s = letters(v, 96)
        case ("upperLetter")
            s = letters(v, 64)
        case ("lowerRoman")
            s = roman(v, .true.)
        case ("upperRoman")
            s = roman(v, .false.)
        case ("decimalZero")
            write (buf, '(i2.2)') v
            s = trim(buf)
        case default
            write (buf, '(i0)') v
            s = trim(buf)
        end select
    end function format_number

    function letters(v, base) result(s)
        !! a..z, then aa..zz, as Word counts.
        integer, intent(in) :: v, base
        character(len=:), allocatable :: s
        integer :: reps
        s = ""
        if (v < 1) return
        reps = (v - 1) / 26 + 1
        s = repeat(achar(base + mod(v - 1, 26) + 1), reps)
    end function letters

    function roman(v, lower) result(s)
        integer, intent(in) :: v
        logical, intent(in) :: lower
        character(len=:), allocatable :: s
        integer, parameter :: VAL(13) = [1000, 900, 500, 400, 100, 90, 50, 40, 10, 9, 5, 4, 1]
        character(len=2), parameter :: SYM(13) = ["M ", "CM", "D ", "CD", "C ", "XC", "L ", "XL", &
            "X ", "IX", "V ", "IV", "I "]
        integer :: k, r, c
        s = ""
        r = v
        do k = 1, 13
            do while (r >= VAL(k))
                s = s // trim(SYM(k))
                r = r - VAL(k)
            end do
        end do
        if (lower) then
            do k = 1, len(s)
                c = iachar(s(k:k))
                s(k:k) = achar(c + 32)
            end do
        end if
    end function roman

    ! --- blocks -------------------------------------------------------------

    recursive subroutine parse_blocks(d, part, container, list, base_rp, base_pp)
        !! Paragraphs and tables among the children of `container`, appended to `list`.
        type(docx_t), intent(inout) :: d
        integer, intent(in) :: part, container
        integer, allocatable, intent(inout) :: list(:)
        type(rprops_t), intent(in) :: base_rp
        type(pprops_t), intent(in) :: base_pp
        integer :: c, e
        c = d%parts(part)%xml%nodes(container)%first
        do while (c > 0)
            if (d%parts(part)%xml%nodes(c)%kind == XML_ELEMENT) then
                associate (x => d%parts(part)%xml)
                    if (xml_is(x, c, d%w, "p")) then
                        call parse_paragraph(d, part, c, list, base_rp, base_pp)
                    else if (xml_is(x, c, d%w, "tbl")) then
                        call parse_table(d, part, c, list)
                    else if (xml_is(x, c, d%w, "sdt")) then
                        e = xml_child(x, c, d%w, "sdtContent")
                        if (e > 0) call parse_blocks(d, part, e, list, base_rp, base_pp)
                    else if (xml_is(x, c, d%w, "customXml") .or. xml_is(x, c, d%w, "ins")) then
                        call parse_blocks(d, part, c, list, base_rp, base_pp)
                    else if (xml_is(x, c, d%w, "sectPr") .and. part == 1 .and. &
                        container == xml_child(x, x%root, d%w, "body")) then
                        call add_section(d, part, c)
                    end if
                end associate
            end if
            c = d%parts(part)%xml%nodes(c)%next
        end do
    end subroutine parse_blocks

    subroutine add_block(d, kind, index, list)
        type(docx_t), intent(inout) :: d
        integer, intent(in) :: kind, index
        integer, allocatable, intent(inout) :: list(:)
        type(block_t), allocatable :: grown(:)
        integer, allocatable :: l2(:)
        if (d%n_blocks == size(d%blocks)) then
            allocate (grown(2 * d%n_blocks))
            grown(1:d%n_blocks) = d%blocks(1:d%n_blocks)
            call move_alloc(grown, d%blocks)
        end if
        d%n_blocks = d%n_blocks + 1
        d%blocks(d%n_blocks) = block_t(kind=kind, index=index)
        allocate (l2(size(list) + 1))
        l2(1:size(list)) = list
        l2(size(list) + 1) = d%n_blocks
        call move_alloc(l2, list)
    end subroutine add_block

    subroutine add_section(d, part, sect)
        !! A section ending here, with the page of `w:sectPr` element `sect`.
        type(docx_t), intent(inout) :: d
        integer, intent(in) :: part, sect
        type(section_t), allocatable :: grown(:)
        type(section_t) :: s
        integer :: e, n
        if (sect > 0) then
            associate (x => d%parts(part)%xml)
                e = xml_child(x, sect, d%w, "pgSz")
                if (twips(x, e, "w") /= UNSET) s%page_w = twips(x, e, "w")
                if (twips(x, e, "h") /= UNSET) s%page_h = twips(x, e, "h")
                e = xml_child(x, sect, d%w, "pgMar")
                if (twips(x, e, "top") /= UNSET) s%top = abs(twips(x, e, "top"))
                if (twips(x, e, "bottom") /= UNSET) s%bottom = abs(twips(x, e, "bottom"))
                if (twips(x, e, "left") /= UNSET) s%left = twips(x, e, "left")
                if (twips(x, e, "right") /= UNSET) s%right = twips(x, e, "right")
                if (twips(x, e, "header") /= UNSET) s%header = twips(x, e, "header")
                if (twips(x, e, "footer") /= UNSET) s%footer = twips(x, e, "footer")
                e = xml_child(x, sect, d%w, "type")
                if (e > 0) s%start = xml_attr(x, e, "val", "nextPage")
                e = xml_child(x, sect, d%w, "pgBorders")
                if (e > 0) then
                    s%page_border = page_borders(x, e, d%w)
                    s%border_from_text = xml_attr(x, e, "offsetFrom") == "text"
                end if
                e = xml_child(x, sect, d%w, "pgNumType")
                if (e > 0) then
                    s%page_start = twips(x, e, "start")
                    s%page_format = xml_attr(x, e, "fmt", "decimal")
                end if
                e = xml_child(x, sect, d%w, "docGrid")
                if (e > 0) then
                    select case (xml_attr(x, e, "type"))
                    case ("lines", "linesAndChars", "snapToChars")
                        if (twips(x, e, "linePitch") /= UNSET) s%line_pitch = max(0, twips(x, e, "linePitch"))
                    end select
                end if
                e = xml_child(x, sect, d%w, "cols")
                if (twips(x, e, "num") /= UNSET) s%columns = max(1, twips(x, e, "num"))
                if (twips(x, e, "space") /= UNSET) s%column_space = max(0, twips(x, e, "space"))
            end associate
        end if
        allocate (s%header_blocks(0), s%footer_blocks(0), s%first_header_blocks(0), &
            s%first_footer_blocks(0), s%even_header_blocks(0), s%even_footer_blocks(0))
        s%even_header_part = ""
        s%even_footer_part = ""
        s%header_part = ""
        s%footer_part = ""
        s%first_header_part = ""
        s%first_footer_part = ""
        if (sect > 0) s%title_page = on_off(d%parts(part)%xml, xml_child(d%parts(part)%xml, sect, d%w, &
            "titlePg")) == 1
        s%last_block = 0
        if (allocated(d%body)) s%last_block = size(d%body)
        n = size(d%sections)
        allocate (grown(n + 1))
        grown(1:n) = d%sections
        grown(n + 1) = s
        call move_alloc(grown, d%sections)
        call keep_sect(d, n + 1, part, sect)
    end subroutine add_section

    function page_borders(x, e, w) result(b)
        !! top, left, bottom, right of w:pgBorders.
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: e, w
        type(border_t) :: b(4)
        character(*), parameter :: SIDES(4) = [character(6) :: "top", "left", "bottom", "right"]
        integer :: k, c
        do k = 1, 4
            c = xml_child(x, e, w, trim(SIDES(k)))
            if (c > 0) b(k) = read_border_of(x, c)
        end do
    end function page_borders

    subroutine keep_sect(d, k, part, sect)
        !! Header and footer references of a section, read once all styles are known.
        type(docx_t), intent(inout) :: d
        integer, intent(in) :: k, part, sect
        integer :: c
        character(len=:), allocatable :: kind, target
        if (sect == 0 .or. part /= 1) return
        c = d%parts(part)%xml%nodes(sect)%first
        do while (c > 0)
            associate (x => d%parts(part)%xml)
                if (xml_is(x, c, d%w, "headerReference") .or. xml_is(x, c, d%w, "footerReference")) then
                    kind = xml_attr(x, c, "type", "default")
                    target = rel_target(d, part, xml_attr(x, c, "id"))
                    if (kind == "default") then
                        if (xml_local(x, c) == "headerReference") then
                            d%sections(k)%header_part = target
                        else
                            d%sections(k)%footer_part = target
                        end if
                    else if (kind == "first") then
                        if (xml_local(x, c) == "headerReference") then
                            d%sections(k)%first_header_part = target
                        else
                            d%sections(k)%first_footer_part = target
                        end if
                    else if (kind == "even") then
                        if (xml_local(x, c) == "headerReference") then
                            d%sections(k)%even_header_part = target
                        else
                            d%sections(k)%even_footer_part = target
                        end if
                    end if
                end if
            end associate
            c = d%parts(part)%xml%nodes(c)%next
        end do
    end subroutine keep_sect

    subroutine load_header_footer(d, k)
        !! The section's headers and footers; a section without a reference of
        !! a kind goes on with the one of the section before, as in Word.
        type(docx_t), intent(inout) :: d
        integer, intent(in) :: k
        if (k > 1) then
            associate (s => d%sections(k), b => d%sections(k - 1))
                if (len(s%header_part) == 0) s%header_part = b%header_part
                if (len(s%footer_part) == 0) s%footer_part = b%footer_part
                if (len(s%first_header_part) == 0) s%first_header_part = b%first_header_part
                if (len(s%first_footer_part) == 0) s%first_footer_part = b%first_footer_part
                if (len(s%even_header_part) == 0) s%even_header_part = b%even_header_part
                if (len(s%even_footer_part) == 0) s%even_footer_part = b%even_footer_part
            end associate
        end if
        call load(d%sections(k)%header_part, d%sections(k)%header_blocks)
        call load(d%sections(k)%footer_part, d%sections(k)%footer_blocks)
        call load(d%sections(k)%first_header_part, d%sections(k)%first_header_blocks)
        call load(d%sections(k)%first_footer_part, d%sections(k)%first_footer_blocks)
        call load(d%sections(k)%even_header_part, d%sections(k)%even_header_blocks)
        call load(d%sections(k)%even_footer_part, d%sections(k)%even_footer_blocks)
    contains
        subroutine load(name, blocks)
            character(*), intent(in) :: name
            integer, allocatable, intent(inout) :: blocks(:)
            type(status_t) :: st
            integer :: j
            if (len(name) == 0) return
            call add_part(d, name, st)
            if (.not. st%ok()) return
            j = d%n_parts
            call parse_blocks(d, j, d%parts(j)%xml%root, blocks, rprops_t(), pprops_t())
        end subroutine load
    end subroutine load_header_footer

    ! --- paragraphs and runs ------------------------------------------------

    recursive subroutine parse_paragraph(d, part, p, list, base_rp, base_pp)
        type(docx_t), intent(inout) :: d
        integer, intent(in) :: part, p
        integer, allocatable, intent(inout) :: list(:)
        type(rprops_t), intent(in) :: base_rp
        type(pprops_t), intent(in) :: base_pp
        type(para_t), allocatable :: grown(:)
        type(pprops_t) :: direct, styled, unused
        type(rprops_t) :: srp, mark_rp, crp
        integer :: ppr, k, num, abs, sect, field_depth, field_hidden, e, cs
        character(len=:), allocatable :: link
        if (d%n_paras == size(d%paras)) then
            allocate (grown(2 * d%n_paras))
            grown(1:d%n_paras) = d%paras(1:d%n_paras)
            call move_alloc(grown, d%paras)
        end if
        d%n_paras = d%n_paras + 1
        k = d%n_paras
        associate (x => d%parts(part)%xml)
            ppr = xml_child(x, p, d%w, "pPr")
            direct = read_pprops(x, ppr, d%w)
            sect = xml_child(x, ppr, d%w, "sectPr")
        end associate
        srp = merge_r(d%default_rp, base_rp)
        styled = merge_p(d%default_pp, base_pp)
        call style_chain(d, style_of(d, direct%style, "paragraph"), srp, styled, 0)
        d%paras(k) = para_t(part=part, node=p, first_run=d%n_runs + 1)
        d%paras(k)%pp = merge_p(styled, direct)
        d%paras(k)%pp%style = direct%style
        ! the paragraph mark's own run properties size an empty paragraph
        associate (x => d%parts(part)%xml)
            ! with its character style, as a run's
            mark_rp = read_rprops(x, xml_child(x, ppr, d%w, "rPr"), d%w)
            crp = rprops_t()
            cs = style_of(d, mark_rp%style, "character")
            if (len_trim(mark_rp%style) > 0 .and. cs > 0) call style_chain(d, cs, crp, unused, 0)
            d%paras(k)%mark = merge_r(merge_r(srp, crp), mark_rp)
            if (xml_child(x, xml_child(x, ppr, d%w, "rPr"), d%w, "del") > 0) then
                d%paras(k)%mark_change = CHANGE_DELETE
            else if (xml_child(x, xml_child(x, ppr, d%w, "rPr"), d%w, "ins") > 0) then
                d%paras(k)%mark_change = CHANGE_INSERT
            end if
        end associate
        d%paras(k)%label = ""
        call numbering_of(d, d%paras(k)%pp%num_id, max(0, d%paras(k)%pp%ilvl), num, abs)
        if (num > 0) then
            associate (lv => d%abstracts(abs)%lvl(max(0, d%paras(k)%pp%ilvl)))
                d%paras(k)%pp = merge_p(merge_p(styled, lv%pp), direct)
                d%paras(k)%pp%style = direct%style
                d%paras(k)%label = list_label(d, num, abs, max(0, d%paras(k)%pp%ilvl))
                d%paras(k)%label_suffix = lv%suffix
                d%paras(k)%label_jc = lv%jc
                ! the number in the paragraph mark's formatting, as Word draws it
                d%paras(k)%label_rp = merge_r(d%paras(k)%mark, lv%rp)
                if (index(lv%rp%font, "Symbol") > 0 .or. index(lv%rp%font, "Wingdings") > 0) then
                    d%paras(k)%label_face = lv%rp%font
                    d%paras(k)%label_rp%font = d%paras(k)%mark%font
                end if
            end associate
        end if
        d%paras(k)%level = heading_level(d, d%paras(k)%pp)
        link = ""
        field_depth = 0
        field_hidden = 0
        d%toc_entry = .false.
        e = style_of(d, d%paras(k)%pp%style, "paragraph")
        if (e > 0) d%toc_entry = index(ascii_lower(trim(d%styles(e)%name)), "toc ") == 1
        call parse_inline(d, part, p, srp, link, field_depth, field_hidden)
        d%toc_entry = .false.
        d%paras(k)%n_runs = d%n_runs - d%paras(k)%first_run + 1
        call add_block(d, BLOCK_PARA, k, list)
        call read_boxes(d, d%paras(k)%first_run, d%n_runs)
        if (sect > 0 .and. part == 1) call add_section(d, part, sect)
    end subroutine parse_paragraph

    recursive subroutine read_boxes(d, first, last)
        !! The paragraphs of the text boxes among runs first..last, read after
        !! their paragraph so that its runs stay together.
        type(docx_t), intent(inout) :: d
        integer, intent(in) :: first, last
        integer :: j, before, box_part, box_node
        integer, allocatable :: blocks(:)
        do j = first, last
            if (d%runs(j)%kind /= RUN_BOX .or. d%runs(j)%box_node == 0) cycle
            allocate (blocks(0))
            before = d%n_paras
            ! copies: reading the box may grow d%runs
            box_part = d%runs(j)%box_part
            box_node = d%runs(j)%box_node
            d%runs(j)%box_node = 0
            call parse_blocks(d, box_part, box_node, blocks, rprops_t(), pprops_t())
            d%paras(before + 1:d%n_paras)%in_box = .true.
            call move_alloc(blocks, d%runs(j)%blocks)
        end do
    end subroutine read_boxes

    integer function heading_level(d, pp) result(level)
        !! Outline level from the properties, else from a "heading N" style.
        type(docx_t), intent(in) :: d
        type(pprops_t), intent(in) :: pp
        integer :: s, ios, n
        character(len=128) :: name
        level = -1
        if (pp%outline /= UNSET .and. pp%outline >= 0 .and. pp%outline <= 8) then
            level = pp%outline
            return
        end if
        s = style_of(d, pp%style, "paragraph")
        if (s == 0) return
        name = d%styles(s)%name
        if (name(1:8) == "heading " .or. name(1:8) == "Heading ") then
            read (name(9:), *, iostat=ios) n
            if (ios == 0 .and. n >= 1 .and. n <= 9) level = n - 1
        else if (name == "Title" .or. name == "title") then
            level = 0
        end if
    end function heading_level

    recursive subroutine parse_inline(d, part, node, base, link, field_depth, field_hidden)
        !! Runs among the descendants of a paragraph, through hyperlinks,
        !! insertions, fields and content controls.
        type(docx_t), intent(inout) :: d
        integer, intent(in) :: part, node
        type(rprops_t), intent(in) :: base
        character(*), intent(in) :: link
        integer, intent(inout) :: field_depth, field_hidden
        integer :: c, e
        character(len=:), allocatable :: here
        c = d%parts(part)%xml%nodes(node)%first
        do while (c > 0)
            if (d%parts(part)%xml%nodes(c)%kind == XML_ELEMENT) then
                associate (x => d%parts(part)%xml)
                    if (xml_local(x, c) == "oMathPara") then
                        call math_runs(d, part, c, base, link, .true.)
                    else if (xml_local(x, c) == "oMath") then
                        call math_runs(d, part, c, base, link, .false.)
                    else if (xml_is(x, c, d%w, "r")) then
                        call parse_run(d, part, c, base, link, field_depth, field_hidden)
                    else if (xml_is(x, c, d%w, "hyperlink")) then
                        here = rel_target(d, part, xml_attr(x, c, "id"))
                        if (len(here) == 0) here = "#" // xml_attr(x, c, "anchor")
                        call parse_inline(d, part, c, base, here, field_depth, field_hidden)
                    else if (xml_is(x, c, d%w, "sdt")) then
                        e = xml_child(x, c, d%w, "sdtContent")
                        if (e > 0) call parse_inline(d, part, e, base, link, field_depth, field_hidden)
                    else if (xml_is(x, c, d%w, "fldSimple")) then
                        d%field_kind = computed_field(xml_attr(x, c, "instr"))
                        d%field_result = .false.
                        call parse_inline(d, part, c, base, link, field_depth, field_hidden)
                        if (len_trim(d%field_kind) > 0 .and. .not. d%field_result) &
                            call add_run(d, RUN_TEXT, "1", base, part, c, link)
                        d%field_kind = ""
                    else if (xml_is(x, c, d%w, "ins") .or. xml_is(x, c, d%w, "moveTo")) then
                        call tracked(CHANGE_INSERT)
                    else if (xml_is(x, c, d%w, "del") .or. xml_is(x, c, d%w, "moveFrom")) then
                        call tracked(CHANGE_DELETE)
                    else if (xml_is(x, c, d%w, "commentRangeStart")) then
                        call open_comment(d, twips(x, c, "id"))
                    else if (xml_is(x, c, d%w, "commentRangeEnd")) then
                        call close_comment(d, twips(x, c, "id"))
                    else if (xml_is(x, c, d%w, "smartTag") .or. &
                        xml_is(x, c, d%w, "customXml") .or. xml_is(x, c, d%w, "dir") .or. &
                        xml_is(x, c, d%w, "bdo")) then
                        call parse_inline(d, part, c, base, link, field_depth, field_hidden)
                    else if (xml_is(x, c, d%mc, "AlternateContent")) then
                        e = xml_child(x, c, d%mc, "Choice")
                        if (e > 0) call parse_inline(d, part, e, base, link, field_depth, field_hidden)
                    end if
                end associate
            end if
            c = d%parts(part)%xml%nodes(c)%next
        end do
    contains
        recursive subroutine tracked(kind)
            integer, intent(in) :: kind
            integer :: before
            character(len=64) :: who
            before = d%change_now
            who = d%author_now
            d%change_now = kind
            d%author_now = xml_attr(d%parts(part)%xml, c, "author")
            call parse_inline(d, part, c, base, link, field_depth, field_hidden)
            d%change_now = before
            d%author_now = who
        end subroutine tracked
    end subroutine parse_inline

    subroutine math_runs(d, part, e, base, link, display)
        !! An equation as a math run, or each equation of an m:oMathPara as a
        !! display run; the run's text is the equation's plain text.
        type(docx_t), intent(inout) :: d
        integer, intent(in) :: part, e
        type(rprops_t), intent(in) :: base
        character(*), intent(in) :: link
        logical, intent(in) :: display
        integer :: c, root
        associate (x => d%parts(part)%xml)
            if (.not. display) then
                root = math_read(d%math, x, e)
                call add_run(d, RUN_MATH, plain(root), base, part, e, link)
                d%runs(d%n_runs)%math = root
                return
            end if
            c = x%nodes(e)%first
            do while (c > 0)
                if (x%nodes(c)%kind == XML_ELEMENT) then
                    if (xml_local(x, c) == "oMath") then
                        root = math_read(d%math, x, c)
                        call add_run(d, RUN_MATH, plain(root), base, part, c, link)
                        d%runs(d%n_runs)%math = root
                        d%runs(d%n_runs)%display = .true.
                    end if
                end if
                c = x%nodes(c)%next
            end do
        end associate
    contains
        recursive function plain(k) result(t)
            integer, intent(in) :: k
            character(len=:), allocatable :: t
            integer :: j
            t = ""
            if (d%math%nodes(k)%kind == M_TEXT) then
                t = d%math%nodes(k)%text
                return
            end if
            do j = 1, size(d%math%nodes(k)%kids)
                t = t // plain(d%math%nodes(k)%kids(j))
            end do
        end function plain
    end subroutine math_runs

    recursive subroutine parse_run(d, part, r, base, link, field_depth, field_hidden)
        type(docx_t), intent(inout) :: d
        integer, intent(in) :: part, r
        type(rprops_t), intent(in) :: base
        character(*), intent(in) :: link
        integer, intent(inout) :: field_depth, field_hidden
        type(rprops_t) :: direct, rp, crp
        type(pprops_t) :: unused
        type(builder_t) :: text
        integer :: c, e, s, t_first, t_last, n0
        character(len=:), allocatable :: kind, v
        t_first = 0
        t_last = 0
        associate (x => d%parts(part)%xml)
            direct = read_rprops(x, xml_child(x, r, d%w, "rPr"), d%w)
        end associate
        crp = rprops_t()
        s = style_of(d, direct%style, "character")
        if (d%toc_entry .and. s > 0) then
            if (ascii_lower(trim(d%styles(s)%name)) == "hyperlink") s = 0
        end if
        if (len_trim(direct%style) > 0 .and. s > 0) call style_chain(d, s, crp, unused, 0)
        rp = merge_r(merge_r(base, crp), direct)
        call resolve_font(d, rp)
        c = d%parts(part)%xml%nodes(r)%first
        do while (c > 0)
            if (d%parts(part)%xml%nodes(c)%kind == XML_ELEMENT) then
                n0 = d%n_runs
                associate (x => d%parts(part)%xml)
                    if (xml_is(x, c, d%w, "fldChar")) then
                        kind = xml_attr(x, c, "fldCharType")
                        if (kind == "begin") then
                            call flush()
                            if (field_depth == 0) then
                                d%field_code = ""
                                d%field_kind = ""
                                d%field_result = .false.
                                d%field_checkbox = checkbox_state(x, c, d%w)
                            end if
                            field_depth = field_depth + 1
                            field_hidden = field_hidden + 1
                        else if (kind == "separate") then
                            if (field_hidden > 0) field_hidden = field_hidden - 1
                            if (field_depth == 1) d%field_kind = computed_field(d%field_code)
                        else if (kind == "end") then
                            call flush()
                            if (field_depth == 1) then
                                ! a page field without a stored result shows its value
                                if (len_trim(d%field_kind) == 0) d%field_kind = computed_field(d%field_code)
                                if (len_trim(d%field_kind) > 0 .and. .not. d%field_result) &
                                    call add_run(d, RUN_TEXT, "1", rp, part, r, link)
                                d%field_kind = ""
                                ! a form checkbox shows its box
                                if (d%field_checkbox >= 0) call add_run(d, RUN_TEXT, &
                                    merge(utf8_encode(9746), utf8_encode(9744), d%field_checkbox == 1), &
                                    rp, part, r, link)
                                d%field_checkbox = -1
                            end if
                            if (field_depth > 0) field_depth = field_depth - 1
                            field_hidden = min(field_hidden, field_depth)
                        end if
                    else if (xml_is(x, c, d%w, "instrText")) then
                        if (field_depth == 1 .and. allocated(d%field_code)) &
                            d%field_code = d%field_code // xml_content(x, c)
                    else if (field_hidden > 0 .or. rp%vanish == 1) then
                        continue
                    else if (xml_is(x, c, d%w, "t") .or. xml_is(x, c, d%w, "delText")) then
                        if (text%n == 0) t_first = c
                        t_last = c
                        call text%add(xml_content(x, c))
                    else if (xml_is(x, c, d%w, "tab") .or. xml_is(x, c, d%w, "ptab")) then
                        call flush()
                        call add_run(d, RUN_TAB, "", rp, part, r, link)
                    else if (xml_is(x, c, d%w, "br")) then
                        call flush()
                        v = xml_attr(x, c, "type", "textWrapping")
                        if (v == "page") then
                            call add_run(d, RUN_PAGE_BREAK, "", rp, part, r, link)
                        else if (v == "column") then
                            call add_run(d, RUN_COLUMN_BREAK, "", rp, part, r, link)
                        else
                            call add_run(d, RUN_BREAK, "", rp, part, r, link)
                        end if
                    else if (xml_is(x, c, d%w, "cr")) then
                        call flush()
                        call add_run(d, RUN_BREAK, "", rp, part, r, link)
                    else if (xml_is(x, c, d%w, "noBreakHyphen")) then
                        if (text%n == 0) t_first = c
                        t_last = c
                        call text%add("-")
                    else if (xml_is(x, c, d%w, "sym")) then
                        if (text%n == 0) t_first = c
                        t_last = c
                        if (xml_attr(x, c, "font") == "Symbol") then
                            call text%add(symbol_unicode(utf8_encode(hex_value(xml_attr(x, c, "char")))))
                        else
                            call text%add(bullet(utf8_encode(hex_value(xml_attr(x, c, "char")))))
                        end if
                    else if (xml_is(x, c, d%w, "footnoteRef") .or. xml_is(x, c, d%w, "endnoteRef")) then
                        ! a note's own number mark
                        call flush()
                        if (d%note_now > 0) then
                            crp = rp
                            if (crp%valign == UNSET) crp%valign = 1
                            call add_run(d, RUN_TEXT, itoa(d%notes(d%note_now)%number), crp, part, r, link)
                        end if
                    else if (xml_is(x, c, d%w, "footnoteReference") .or. &
                        xml_is(x, c, d%w, "endnoteReference")) then
                        call flush()
                        call add_note(d, twips(x, c, "id"), xml_local(x, c) == "endnoteReference")
                        crp = rp
                        if (crp%valign == UNSET) crp%valign = 1
                        call add_run(d, RUN_TEXT, note_label(d, d%n_notes), crp, part, r, link)
                        d%runs(d%n_runs)%note = d%n_notes
                    else if (xml_is(x, c, d%w, "drawing")) then
                        call flush()
                        call parse_drawing(d, part, c, rp, r, link)
                    else if (xml_is(x, c, d%mc, "AlternateContent")) then
                        e = xml_child(x, c, d%mc, "Choice")
                        if (e > 0) then
                            e = xml_child(x, e, d%w, "drawing")
                            if (e > 0) then
                                call flush()
                                call parse_drawing(d, part, e, rp, r, link)
                            end if
                        end if
                    else if (xml_is(x, c, d%w, "pict") .or. xml_is(x, c, d%w, "object")) then
                        call flush()
                        call parse_pict(d, part, c, rp, r, link)
                    end if
                    ! runs of this element (not text flushed before it, nor
                    ! a field's computed result) span the element
                    if (.not. xml_is(x, c, d%w, "fldChar")) then
                        do e = n0 + 1, d%n_runs
                            if (d%runs(e)%t_first == 0) then
                                d%runs(e)%t_first = c
                                d%runs(e)%t_last = c
                            end if
                        end do
                    end if
                end associate
            end if
            c = d%parts(part)%xml%nodes(c)%next
        end do
        call flush()
    contains
        subroutine flush()
            type(rprops_t) :: srp
            if (text%n == 0) return
            if (trim(rp%font) == "Symbol") then
                ! the Symbol font's Greek letters and signs as Unicode, in a
                ! font that has them
                srp = rp
                srp%font = "Times New Roman"
                call add_run(d, RUN_TEXT, symbol_unicode(text%str()), srp, part, r, link)
            else
                call add_run(d, RUN_TEXT, text%str(), rp, part, r, link)
            end if
            d%runs(d%n_runs)%t_first = t_first
            d%runs(d%n_runs)%t_last = t_last
            call text%clear()
        end subroutine flush
    end subroutine parse_run

    subroutine resolve_font(d, rp)
        !! Theme fonts replaced by the theme's family.
        type(docx_t), intent(in) :: d
        type(rprops_t), intent(inout) :: rp
        if (len_trim(rp%font_ea) == 0 .and. len_trim(rp%font_ea_theme) > 0) &
            rp%font_ea = d%theme_ea(merge(1, 2, rp%font_ea_theme(1:5) == "major"), 1)
        if (len_trim(rp%font) > 0) return
        if (rp%font_theme(1:5) == "major") then
            rp%font = d%major_font
        else if (len_trim(rp%font_theme) > 0) then
            rp%font = d%minor_font
        else if (len_trim(d%minor_font) > 0) then
            rp%font = d%minor_font
        end if
    end subroutine resolve_font

    subroutine parse_pict(d, part, pict, rp, r, link)
        !! VML shapes of a w:pict: those with a text box or a fill become boxes.
        type(docx_t), intent(inout) :: d
        integer, intent(in) :: part, pict, r
        type(rprops_t), intent(in) :: rp
        character(*), intent(in) :: link
        integer :: k
        character(len=:), allocatable :: name
        associate (x => d%parts(part)%xml)
            k = x%nodes(pict)%first
            do while (k > 0)
                if (x%nodes(k)%kind == XML_ELEMENT) then
                    name = xml_local(x, k)
                    if (name == "shape" .or. name == "rect" .or. name == "roundrect") then
                        if (first_named(x, k, "txbxContent") > 0) then
                            call vml_box(d, part, k, rp, r, link)
                        else if (first_named(x, k, "imagedata") > 0) then
                            call vml_picture(d, part, k, rp, r, link)
                        else if (name /= "shape" .and. (xml_attr(x, k, "filled", "t") /= "f" .or. &
                            xml_attr(x, k, "stroked", "t") /= "f")) then
                            call vml_box(d, part, k, rp, r, link)
                        end if
                    end if
                end if
                k = x%nodes(k)%next
            end do
        end associate
    end subroutine parse_pict

    subroutine parse_drawing(d, part, drawing, rp, r, link)
        !! An inline or anchored picture: its extent and the image part of its
        !! blip, or the chart part of a chart, which the application draws.
        type(docx_t), intent(inout) :: d
        integer, intent(in) :: part, drawing, r
        type(rprops_t), intent(in) :: rp
        character(*), intent(in) :: link
        integer :: holder, ext, blip, k
        character(len=:), allocatable :: target
        holder = 0
        ext = 0
        blip = 0
        associate (x => d%parts(part)%xml)
            holder = x%nodes(drawing)%first
            do while (holder > 0)
                if (x%nodes(holder)%kind == XML_ELEMENT) exit
                holder = x%nodes(holder)%next
            end do
            if (holder == 0) return
            k = x%nodes(holder)%first
            do while (k > 0)
                if (x%nodes(k)%kind == XML_ELEMENT) then
                    if (xml_local(x, k) == "extent") ext = k
                end if
                k = x%nodes(k)%next
            end do
            ! a group draws its shapes and pictures each at its place
            if (first_named(x, holder, "wgp") > 0) then
                call shape_box(d, part, holder, ext, rp, r, link)
                return
            end if
            do k = holder, x%n
                if (x%nodes(k)%kind == XML_ELEMENT) then
                    if (xml_local(x, k) == "blip") then
                        blip = k
                        exit
                    end if
                    ! a chart: its chart part stands for the picture
                    if (xml_local(x, k) == "chart" .and. xml_has_attr(x, k, "id")) then
                        blip = k
                        exit
                    end if
                    ! SmartArt: the drawing Word stores beside its data
                    if (xml_local(x, k) == "relIds" .and. xml_has_attr(x, k, "dm")) then
                        blip = k
                        exit
                    end if
                end if
                if (k > holder .and. .not. inside(x, k, holder)) exit
            end do
            if (blip == 0) then
                call shape_box(d, part, holder, ext, rp, r, link)
                return
            end if
            if (xml_local(x, blip) == "chart") then
                target = rel_target(d, part, xml_attr(x, blip, "id"))
            else if (xml_local(x, blip) == "relIds") then
                target = diagram_drawing(d, part, rel_target(d, part, xml_attr(x, blip, "dm")))
                if (len(target) == 0) then
                    call shape_box(d, part, holder, ext, rp, r, link)
                    return
                end if
            else
                target = rel_target(d, part, xml_attr(x, blip, "embed"))
            end if
            call add_run(d, RUN_IMAGE, "", rp, part, r, link)
            d%runs(d%n_runs)%image = target
            d%runs(d%n_runs)%floating = xml_local(x, holder) == "anchor"
            if (d%runs(d%n_runs)%floating) call read_anchor(x, holder, d%runs(d%n_runs))
            if (ext > 0) then
                d%runs(d%n_runs)%cx = big_attr(x, ext, "cx")
                d%runs(d%n_runs)%cy = big_attr(x, ext, "cy")
            end if
            call picture_frame(d, x, holder, d%runs(d%n_runs))
        end associate
    end subroutine parse_drawing

    function diagram_drawing(d, part, data_part) result(target)
        !! The drawing part of a SmartArt diagram: its data part names the
        !! relationship of `part` to it (dsp:dataModelExt relId), "" when absent.
        type(docx_t), intent(in) :: d
        integer, intent(in) :: part
        character(*), intent(in) :: data_part
        character(len=:), allocatable :: target, text
        type(status_t) :: st
        integer :: k, e
        target = ""
        if (len(data_part) == 0) return
        call package_part(d%pkg, data_part, text, st)
        if (.not. st%ok()) return
        k = index(text, "dataModelExt")
        if (k == 0) return
        e = index(text(k:), 'relId="')
        if (e == 0) return
        k = k + e + 6
        e = index(text(k:), '"')
        if (e <= 1) return
        target = rel_target(d, part, text(k:k + e - 2))
    end function diagram_drawing

    subroutine picture_frame(d, x, holder, run)
        !! A picture's crop (a:srcRect) and outline (pic:spPr/a:ln).
        type(docx_t), intent(in) :: d
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: holder
        type(run_t), intent(inout) :: run
        character(*), parameter :: SIDES(4) = [character(1) :: "l", "t", "r", "b"]
        integer :: e, k, ln, fill
        e = first_named(x, holder, "srcRect")
        if (e > 0) then
            do k = 1, 4
                if (xml_has_attr(x, e, SIDES(k))) run%crop(k) = int(big_attr(x, e, SIDES(k)))
            end do
        end if
        e = first_named(x, holder, "spPr")
        if (e == 0) return
        ln = direct_named(x, e, "ln")
        if (ln == 0) return
        if (direct_named(x, ln, "noFill") > 0) return
        fill = direct_named(x, ln, "solidFill")
        if (fill == 0) return
        run%line = color_of(d, x, fill)
        run%line_w = big_attr(x, ln, "w")
        if (run%line_w == 0) run%line_w = 9525
    end subroutine picture_frame

    subroutine shape_box(d, part, holder, ext, rp, r, link)
        !! DrawingML shapes (wps:wsp) as box runs: a single shape, or each
        !! shape of a group (wpg:wgp) at its place in the group, scaled from
        !! the group's child coordinates to its extent.
        type(docx_t), intent(inout) :: d
        integer, intent(in) :: part, holder, ext, r
        type(rprops_t), intent(in) :: rp
        character(*), intent(in) :: link
        integer :: k, grp, gsp, xf, e, c
        integer(int64) :: off(2), size(2), choff(2), chext(2), gext(2), cx, cy
        real :: sx, sy
        associate (x => d%parts(part)%xml)
            gext = 0
            if (ext > 0) gext = [big_attr(x, ext, "cx"), big_attr(x, ext, "cy")]
            grp = first_named(x, holder, "wgp")
            if (grp == 0) then
                k = first_named(x, holder, "wsp")
                if (k > 0) call one_shape(d, part, holder, k, [0_int64, 0_int64], gext, rp, r, link)
                return
            end if
            ! the group's child space
            choff = 0
            chext = gext
            gsp = direct_named(x, grp, "grpSpPr")
            if (gsp > 0) then
                xf = direct_named(x, gsp, "xfrm")
                if (xf > 0) then
                    e = direct_named(x, xf, "chOff")
                    if (e > 0) choff = [big_attr(x, e, "x"), big_attr(x, e, "y")]
                    e = direct_named(x, xf, "chExt")
                    if (e > 0) chext = [big_attr(x, e, "cx"), big_attr(x, e, "cy")]
                end if
            end if
            sx = 1.0
            sy = 1.0
            if (chext(1) > 0) sx = real(gext(1)) / real(chext(1))
            if (chext(2) > 0) sy = real(gext(2)) / real(chext(2))
            c = x%nodes(grp)%first
            do while (c > 0)
                if (x%nodes(c)%kind == XML_ELEMENT) then
                    if (xml_local(x, c) == "wsp" .or. xml_local(x, c) == "pic") then
                        off = 0
                        size = 0
                        xf = first_named(x, c, "xfrm")
                        if (xf > 0) then
                            e = direct_named(x, xf, "off")
                            if (e > 0) off = [big_attr(x, e, "x"), big_attr(x, e, "y")]
                            e = direct_named(x, xf, "ext")
                            if (e > 0) size = [big_attr(x, e, "cx"), big_attr(x, e, "cy")]
                        end if
                        cx = nint(real(size(1)) * sx, int64)
                        cy = nint(real(size(2)) * sy, int64)
                        if (xml_local(x, c) == "pic") then
                            call group_picture(d, part, holder, c, [nint(real(off(1) - choff(1)) * sx, &
                                int64), nint(real(off(2) - choff(2)) * sy, int64)], [cx, cy], rp, r, link)
                        else
                            call one_shape(d, part, holder, c, [nint(real(off(1) - choff(1)) * sx, int64), &
                                nint(real(off(2) - choff(2)) * sy, int64)], [cx, cy], rp, r, link)
                        end if
                    end if
                end if
                c = x%nodes(c)%next
            end do
        end associate
    end subroutine shape_box

    subroutine group_picture(d, part, holder, pic, offset, extent, rp, r, link)
        !! A picture of a group as an image run at its place in the group.
        type(docx_t), intent(inout) :: d
        integer, intent(in) :: part, holder, pic, r
        integer(int64), intent(in) :: offset(2), extent(2)
        type(rprops_t), intent(in) :: rp
        character(*), intent(in) :: link
        integer :: blip
        character(len=:), allocatable :: target
        associate (x => d%parts(part)%xml)
            blip = first_named(x, pic, "blip")
            if (blip == 0) return
            target = rel_target(d, part, xml_attr(x, blip, "embed"))
            call add_run(d, RUN_IMAGE, "", rp, part, r, link)
            d%runs(d%n_runs)%image = target
            d%runs(d%n_runs)%floating = xml_local(x, holder) == "anchor"
            if (d%runs(d%n_runs)%floating) call read_anchor(x, holder, d%runs(d%n_runs))
            d%runs(d%n_runs)%cx = extent(1)
            d%runs(d%n_runs)%cy = extent(2)
            d%runs(d%n_runs)%dx = offset(1)
            d%runs(d%n_runs)%dy = offset(2)
            call picture_frame(d, x, pic, d%runs(d%n_runs))
        end associate
    end subroutine group_picture

    subroutine one_shape(d, part, holder, wsp, offset, extent, rp, r, link)
        !! One shape as a box run: the anchor of `holder`, its offset in the
        !! group and extent, fill, outline, insets and text box.
        type(docx_t), intent(inout) :: d
        integer, intent(in) :: part, holder, wsp, r
        integer(int64), intent(in) :: offset(2), extent(2)
        type(rprops_t), intent(in) :: rp
        character(*), intent(in) :: link
        integer :: k, sppr, txbx, body, e, st
        associate (x => d%parts(part)%xml)
            call add_run(d, RUN_BOX, "", rp, part, r, link)
            associate (run => d%runs(d%n_runs))
                run%floating = xml_local(x, holder) == "anchor"
                if (run%floating) call read_anchor(x, holder, run)
                run%cx = extent(1)
                run%cy = extent(2)
                run%dx = offset(1)
                run%dy = offset(2)
                sppr = direct_named(x, wsp, "spPr")
                run%fill = -1
                run%line = -1
                if (sppr > 0) then
                    e = direct_named(x, sppr, "solidFill")
                    if (e > 0) run%fill = color_of(d, x, e)
                    e = direct_named(x, sppr, "gradFill")
                    if (e > 0) run%fill = gradient_color(x, e)
                    e = direct_named(x, sppr, "ln")
                    if (e > 0) then
                        if (direct_named(x, e, "noFill") == 0) then
                            run%line_w = big_attr(x, e, "w")
                            if (run%line_w == 0) run%line_w = 9525
                            k = direct_named(x, e, "solidFill")
                            run%line = 0
                            if (k > 0) run%line = color_of(d, x, k)
                        end if
                    end if
                end if
                ! without a fill or outline of its own, the shape's style gives them
                st = direct_named(x, wsp, "style")
                if (st > 0) then
                    if (.not. has_fill(x, sppr)) then
                        e = direct_named(x, st, "fillRef")
                        if (e > 0) then
                            if (xml_attr(x, e, "idx", "0") /= "0") run%fill = color_of(d, x, e)
                        end if
                    end if
                    if (direct_named(x, sppr, "ln") == 0) then
                        e = direct_named(x, st, "lnRef")
                        if (e > 0) then
                            if (xml_attr(x, e, "idx", "0") /= "0") then
                                run%line = color_of(d, x, e)
                                run%line_w = 9525
                            end if
                        end if
                    end if
                end if
                body = first_named(x, wsp, "bodyPr")
                if (body > 0) then
                    if (xml_has_attr(x, body, "lIns")) run%insets(1) = big_attr(x, body, "lIns")
                    if (xml_has_attr(x, body, "tIns")) run%insets(2) = big_attr(x, body, "tIns")
                    if (xml_has_attr(x, body, "rIns")) run%insets(3) = big_attr(x, body, "rIns")
                    if (xml_has_attr(x, body, "bIns")) run%insets(4) = big_attr(x, body, "bIns")
                end if
                txbx = first_named(x, wsp, "txbxContent")
                if (txbx > 0) then
                    run%box_node = txbx
                    run%box_part = part
                end if
            end associate
        end associate
    contains
        logical function has_fill(xd, sp)
            type(xml_doc_t), intent(in) :: xd
            integer, intent(in) :: sp
            has_fill = .false.
            if (sp <= 0) return
            has_fill = direct_named(xd, sp, "solidFill") > 0 .or. direct_named(xd, sp, "gradFill") > 0 .or. &
                direct_named(xd, sp, "noFill") > 0 .or. direct_named(xd, sp, "blipFill") > 0 .or. &
                direct_named(xd, sp, "pattFill") > 0
        end function has_fill

        integer function gradient_color(xd, g) result(c)
            !! A gradient drawn as the mean of its first and last stops.
            type(xml_doc_t), intent(in) :: xd
            integer, intent(in) :: g
            integer :: lst, gs, c1, c2, n
            c = -1
            lst = direct_named(xd, g, "gsLst")
            if (lst == 0) return
            c1 = -1
            c2 = -1
            n = 0
            gs = xd%nodes(lst)%first
            do while (gs > 0)
                if (xd%nodes(gs)%kind == XML_ELEMENT) then
                    n = n + 1
                    if (n == 1) c1 = color_of(d, xd, gs)
                    c2 = color_of(d, xd, gs)
                end if
                gs = xd%nodes(gs)%next
            end do
            if (c1 < 0 .or. c2 < 0) then
                c = max(c1, c2)
                return
            end if
            c = ior(ior(ishft((ibits(c1, 16, 8) + ibits(c2, 16, 8)) / 2, 16), &
                ishft((ibits(c1, 8, 8) + ibits(c2, 8, 8)) / 2, 8)), (ibits(c1, 0, 8) + ibits(c2, 0, 8)) / 2)
        end function gradient_color
    end subroutine one_shape

    subroutine vml_picture(d, part, shape, rp, r, link)
        !! A VML picture (v:imagedata of a v:shape, also the preview of an
        !! embedded object): its image part, size, crop and position.
        type(docx_t), intent(inout) :: d
        integer, intent(in) :: part, shape, r
        type(rprops_t), intent(in) :: rp
        character(*), intent(in) :: link
        character(len=:), allocatable :: style, target
        character(*), parameter :: SIDES(4) = [character(10) :: "cropleft", "croptop", "cropright", &
            "cropbottom"]
        integer :: img, k
        associate (x => d%parts(part)%xml)
            img = first_named(x, shape, "imagedata")
            target = rel_target(d, part, xml_attr(x, img, "id"))
            if (len(target) == 0) return
            style = xml_attr(x, shape, "style")
            call add_run(d, RUN_IMAGE, "", rp, part, r, link)
            associate (run => d%runs(d%n_runs))
                run%image = target
                run%cx = nint(12700.0 * css_points(style, "width"), int64)
                run%cy = nint(12700.0 * css_points(style, "height"), int64)
                call vml_place(x, shape, style, run)
                ! crops as fractions, "0.25" or in 1/65536 as "16384f"
                do k = 1, 4
                    run%crop(k) = nint(100000.0 * fraction_of(xml_attr(x, img, trim(SIDES(k)), "0")))
                end do
            end associate
        end associate
    contains
        real function fraction_of(v) result(f)
            character(*), intent(in) :: v
            integer :: ios
            f = 0.0
            if (len(v) == 0) return
            if (v(len(v):len(v)) == "f") then
                read (v(1:len(v) - 1), *, iostat=ios) f
                f = f / 65536.0
            else
                read (v, *, iostat=ios) f
            end if
            if (ios /= 0) f = 0.0
        end function fraction_of
    end subroutine vml_picture

    subroutine vml_place(x, shape, style, run)
        !! Position and wrapping of a VML shape from its style and w10:wrap.
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: shape
        character(*), intent(in) :: style
        type(run_t), intent(inout) :: run
        integer :: wr
        run%floating = index(style, "position:absolute") > 0
        run%h_off = nint(12700.0 * css_points(style, "margin-left"), int64)
        run%v_off = nint(12700.0 * css_points(style, "margin-top"), int64)
        run%h_rel = css_value(style, "mso-position-horizontal-relative", "column")
        run%v_rel = css_value(style, "mso-position-vertical-relative", "paragraph")
        run%h_align = css_value(style, "mso-position-horizontal", "")
        run%v_align = css_value(style, "mso-position-vertical", "")
        if (trim(run%h_align) == "absolute") run%h_align = ""
        if (trim(run%v_align) == "absolute") run%v_align = ""
        if (trim(run%h_rel) == "text") run%h_rel = "column"
        if (trim(run%v_rel) == "text") run%v_rel = "paragraph"
        run%behind = index(style, "z-index:-") > 0
        run%wrap = "none"
        wr = first_named(x, shape, "wrap")
        if (wr > 0) then
            select case (xml_attr(x, wr, "type"))
            case ("square", "tight", "through")
                run%wrap = xml_attr(x, wr, "type")
            case ("topAndBottom")
                run%wrap = "topAndBottom"
            end select
            select case (xml_attr(x, wr, "side"))
            case ("left", "right", "largest")
                run%wrap_side = xml_attr(x, wr, "side")
            end select
        else if (run%floating) then
            ! a floating shape without w10:wrap lies in front of the text
            run%wrap = "none"
        end if
        run%dist = nint(12700.0 * [css_points(style, "mso-wrap-distance-left"), &
            css_points(style, "mso-wrap-distance-top"), css_points(style, "mso-wrap-distance-right"), &
            css_points(style, "mso-wrap-distance-bottom")], int64)
    end subroutine vml_place

    subroutine vml_box(d, part, shape, rp, r, link)
        !! A VML shape (v:shape, v:rect, v:roundrect) with a text box: the
        !! absolute position and size of its style, fill and outline colours.
        type(docx_t), intent(inout) :: d
        integer, intent(in) :: part, shape, r
        type(rprops_t), intent(in) :: rp
        character(*), intent(in) :: link
        character(len=:), allocatable :: style
        integer :: txbx
        associate (x => d%parts(part)%xml)
            style = xml_attr(x, shape, "style")
            call add_run(d, RUN_BOX, "", rp, part, r, link)
            associate (run => d%runs(d%n_runs))
                run%cx = nint(12700.0 * css_points(style, "width"), int64)
                run%cy = nint(12700.0 * css_points(style, "height"), int64)
                call vml_place(x, shape, style, run)
                run%fill = -1
                if (xml_attr(x, shape, "filled", "t") /= "f" .and. xml_attr(x, shape, "filled", "t") /= "false") &
                    run%fill = vml_color(xml_attr(x, shape, "fillcolor", "#ffffff"))
                run%line = -1
                if (xml_attr(x, shape, "stroked", "t") /= "f" .and. xml_attr(x, shape, "stroked", "t") /= "false") then
                    run%line = vml_color(xml_attr(x, shape, "strokecolor", "#000000"))
                    run%line_w = 9525
                    if (xml_has_attr(x, shape, "strokeweight")) run%line_w = max(1_int64, &
                        nint(12700.0 * css_points("w:" // xml_attr(x, shape, "strokeweight"), "w"), int64))
                end if
                txbx = first_named(x, shape, "txbxContent")
                if (txbx > 0) then
                    run%box_node = txbx
                    run%box_part = part
                end if
            end associate
        end associate
    end subroutine vml_box

    integer function color_of(d, x, fill) result(c)
        !! The colour of a solidFill: srgbClr, or a scheme colour of the theme.
        type(docx_t), intent(in) :: d
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: fill
        character(*), parameter :: NAMES(16) = [character(8) :: "dk1", "lt1", "dk2", "lt2", &
            "accent1", "accent2", "accent3", "accent4", "accent5", "accent6", "hlink", "folHlink", &
            "tx1", "bg1", "tx2", "bg2"]
        integer :: e, j
        c = -1
        e = direct_named(x, fill, "srgbClr")
        if (e > 0) then
            c = modified(hex_color(xml_attr(x, e, "val")), e)
            return
        end if
        e = direct_named(x, fill, "schemeClr")
        if (e > 0) then
            j = findloc(NAMES, xml_attr(x, e, "val"), 1)
            if (j > 12) j = j - 12
            if (j > 0) c = modified(d%theme_colors(j), e)
        end if
    contains
        integer function modified(base, clr) result(v)
            !! lumMod, lumOff, shade and tint of a colour element, per channel.
            integer, intent(in) :: base, clr
            real :: ch(3), f
            integer :: k, m
            v = base
            if (base < 0) return
            ch = [real(iand(ishft(base, -16), 255)), real(iand(ishft(base, -8), 255)), real(iand(base, 255))]
            m = x%nodes(clr)%first
            do while (m > 0)
                if (x%nodes(m)%kind == XML_ELEMENT) then
                    f = real(big_attr(x, m, "val")) / 100000.0
                    select case (xml_local(x, m))
                    case ("lumMod", "shade")
                        ch = ch * f
                    case ("lumOff")
                        ch = ch + 255.0 * f
                    case ("tint")
                        ch = ch + (255.0 - ch) * (1.0 - f)
                    end select
                end if
                m = x%nodes(m)%next
            end do
            ch = min(255.0, max(0.0, ch))
            v = 0
            do k = 1, 3
                v = v * 256 + nint(ch(k))
            end do
        end function modified
    end function color_of

    integer function vml_color(v) result(c)
        character(*), intent(in) :: v
        character(len=:), allocatable :: t
        t = adjustl(v)
        c = -1
        if (len(t) >= 7) then
            if (t(1:1) == "#") c = hex_color(t(2:7))
        else if (len(t) == 4) then
            if (t(1:1) == "#") c = hex_color(t(2:2) // t(2:2) // t(3:3) // t(3:3) // t(4:4) // t(4:4))
        end if
        if (t == "white") c = int(z'FFFFFF')
        if (t == "black") c = 0
    end function vml_color

    function css_value(style, key, default) result(v)
        !! The value of `key` in a CSS style string, or `default`.
        character(*), intent(in) :: style, key, default
        character(len=:), allocatable :: v
        integer :: k, e
        v = default
        k = index(";" // style, ";" // key // ":")
        if (k == 0) return
        k = k + len(key) + 1
        e = index(style(k:), ";")
        if (e == 0) then
            v = trim(style(k:))
        else
            v = trim(style(k:k + e - 2))
        end if
    end function css_value

    real function css_points(style, key) result(pt)
        !! A CSS length in points (pt, in, cm, mm, px; plain numbers as pt).
        character(*), intent(in) :: style, key
        character(len=:), allocatable :: v
        real :: num
        integer :: ios, n
        pt = 0.0
        v = css_value(style, key, "")
        n = len(v)
        if (n == 0) return
        if (n > 2) then
            read (v(:n - 2), *, iostat=ios) num
            if (ios == 0) then
                select case (v(n - 1:n))
                case ("pt")
                    pt = num
                case ("in")
                    pt = 72.0 * num
                case ("cm")
                    pt = 72.0 * num / 2.54
                case ("mm")
                    pt = 72.0 * num / 25.4
                case ("px")
                    pt = 0.75 * num
                case default
                    ios = 1
                end select
                if (ios == 0) return
            end if
        end if
        read (v, *, iostat=ios) num
        if (ios == 0) pt = num
    end function css_points

    integer function first_named(x, top, name) result(k)
        !! The first element named `name` below `top`.
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: top
        character(*), intent(in) :: name
        do k = top + 1, x%n
            if (.not. inside(x, k, top)) exit
            if (x%nodes(k)%kind /= XML_ELEMENT) cycle
            if (xml_local(x, k) == name) return
        end do
        k = 0
    end function first_named

    integer function direct_named(x, parent, name) result(k)
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: parent
        character(*), intent(in) :: name
        k = 0
        if (parent <= 0) return
        k = x%nodes(parent)%first
        do while (k > 0)
            if (x%nodes(k)%kind == XML_ELEMENT) then
                if (xml_local(x, k) == name) return
            end if
            k = x%nodes(k)%next
        end do
        k = 0
    end function direct_named

    subroutine read_anchor(x, anchor, run)
        !! Position, wrapping and stacking of a `wp:anchor` element.
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: anchor
        type(run_t), intent(inout) :: run
        integer :: k, c
        character(len=:), allocatable :: name, digits
        run%behind = xml_attr(x, anchor, "behindDoc") == "1" .or. xml_attr(x, anchor, "behindDoc") == "true"
        run%dist = [to_big(xml_attr(x, anchor, "distL", "0")), to_big(xml_attr(x, anchor, "distT", "0")), &
            to_big(xml_attr(x, anchor, "distR", "0")), to_big(xml_attr(x, anchor, "distB", "0"))]
        k = x%nodes(anchor)%first
        do while (k > 0)
            if (x%nodes(k)%kind == XML_ELEMENT) then
                name = xml_local(x, k)
                select case (name)
                case ("positionH", "positionV")
                    c = x%nodes(k)%first
                    do while (c > 0)
                        if (x%nodes(c)%kind == XML_ELEMENT) then
                            digits = trim(xml_content(x, c))
                            if (name == "positionH") then
                                run%h_rel = xml_attr(x, k, "relativeFrom", "column")
                                if (xml_local(x, c) == "posOffset") run%h_off = to_big(digits)
                                if (xml_local(x, c) == "align") run%h_align = digits
                            else
                                run%v_rel = xml_attr(x, k, "relativeFrom", "paragraph")
                                if (xml_local(x, c) == "posOffset") run%v_off = to_big(digits)
                                if (xml_local(x, c) == "align") run%v_align = digits
                            end if
                        end if
                        c = x%nodes(c)%next
                    end do
                case ("wrapNone", "wrapSquare", "wrapTight", "wrapThrough", "wrapTopAndBottom")
                    run%wrap_side = xml_attr(x, k, "wrapText", "bothSides")
                    select case (name)
                    case ("wrapNone")
                        run%wrap = "none"
                    case ("wrapSquare")
                        run%wrap = "square"
                    case ("wrapTight")
                        run%wrap = "tight"
                    case ("wrapThrough")
                        run%wrap = "through"
                    case ("wrapTopAndBottom")
                        run%wrap = "topAndBottom"
                    end select
                end select
            end if
            k = x%nodes(k)%next
        end do
    contains
        integer(int64) function to_big(s) result(v)
            character(*), intent(in) :: s
            integer :: ios
            read (s, *, iostat=ios) v
            if (ios /= 0) v = 0
        end function to_big
    end subroutine read_anchor

    integer(int64) function big_attr(x, node, name) result(v)
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: node
        character(*), intent(in) :: name
        integer :: ios
        character(len=:), allocatable :: raw
        raw = xml_attr(x, node, name, "0")
        read (raw, *, iostat=ios) v
        if (ios /= 0) v = 0
    end function big_attr

    logical function inside(x, k, ancestor)
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: k, ancestor
        integer :: a
        inside = .false.
        a = x%nodes(k)%parent
        do while (a > 0)
            if (a == ancestor) then
                inside = .true.
                return
            end if
            a = x%nodes(a)%parent
        end do
    end function inside

    subroutine add_run(d, kind, text, rp, part, node, link)
        type(docx_t), intent(inout) :: d
        integer, intent(in) :: kind, part, node
        character(*), intent(in) :: text, link
        type(rprops_t), intent(in) :: rp
        type(run_t), allocatable :: grown(:)
        if (d%n_runs == size(d%runs)) then
            allocate (grown(2 * d%n_runs))
            grown(1:d%n_runs) = d%runs(1:d%n_runs)
            call move_alloc(grown, d%runs)
        end if
        d%n_runs = d%n_runs + 1
        d%runs(d%n_runs) = run_t(kind=kind, rp=rp, part=part, node=node)
        d%runs(d%n_runs)%text = text
        d%runs(d%n_runs)%link = link
        d%runs(d%n_runs)%image = ""
        d%runs(d%n_runs)%change = d%change_now
        if (d%change_now /= CHANGE_NONE) d%runs(d%n_runs)%author = d%author_now
        if (allocated(d%open_comments)) then
            if (size(d%open_comments) > 0) d%runs(d%n_runs)%comment = &
                comment_index(d, d%open_comments(size(d%open_comments)))
        end if
        if (kind == RUN_TEXT .and. len_trim(d%field_kind) > 0) then
            d%runs(d%n_runs)%field = d%field_kind
            d%field_result = .true.
        end if
    end subroutine add_run

    subroutine open_comment(d, id)
        type(docx_t), intent(inout) :: d
        integer, intent(in) :: id
        if (.not. allocated(d%open_comments)) allocate (d%open_comments(0))
        d%open_comments = [d%open_comments, id]
        if (comment_index(d, id) == 0) call add_comment(d, id)
    end subroutine open_comment

    subroutine close_comment(d, id)
        type(docx_t), intent(inout) :: d
        integer, intent(in) :: id
        integer :: k
        if (.not. allocated(d%open_comments)) return
        k = findloc(d%open_comments, id, 1, back=.true.)
        if (k > 0) d%open_comments = [d%open_comments(1:k - 1), d%open_comments(k + 1:)]
    end subroutine close_comment

    subroutine add_comment(d, id)
        type(docx_t), intent(inout) :: d
        integer, intent(in) :: id
        type(comment_t), allocatable :: grown(:)
        if (.not. allocated(d%comments)) allocate (d%comments(4))
        if (d%n_comments == size(d%comments)) then
            allocate (grown(2 * d%n_comments))
            grown(1:d%n_comments) = d%comments(1:d%n_comments)
            call move_alloc(grown, d%comments)
        end if
        d%n_comments = d%n_comments + 1
        d%comments(d%n_comments) = comment_t(id=id)
        allocate (d%comments(d%n_comments)%blocks(0))
    end subroutine add_comment

    integer function comment_index(d, id) result(k)
        type(docx_t), intent(in) :: d
        integer, intent(in) :: id
        do k = 1, d%n_comments
            if (d%comments(k)%id == id) return
        end do
        k = 0
    end function comment_index

    subroutine load_comments(d)
        !! Authors and texts of the comments whose ranges the document holds.
        type(docx_t), intent(inout) :: d
        character(len=:), allocatable :: name
        type(status_t) :: st
        integer :: j, c, k
        name = rel_target(d, 1, "", REL_COMMENTS)
        if (len(name) == 0 .or. d%n_comments == 0) return
        call add_part(d, name, st)
        if (.not. st%ok()) return
        j = d%n_parts
        c = d%parts(j)%xml%nodes(d%parts(j)%xml%root)%first
        do while (c > 0)
            if (d%parts(j)%xml%nodes(c)%kind == XML_ELEMENT) then
                k = comment_index(d, twips(d%parts(j)%xml, c, "id"))
                if (k > 0) then
                    d%comments(k)%author = xml_attr(d%parts(j)%xml, c, "author")
                    call parse_blocks(d, j, c, d%comments(k)%blocks, rprops_t(), pprops_t())
                end if
            end if
            c = d%parts(j)%xml%nodes(c)%next
        end do
    end subroutine load_comments

    subroutine add_note(d, id, endnote)
        !! A note referenced here, numbered in order of reference per kind.
        type(docx_t), intent(inout) :: d
        integer, intent(in) :: id
        logical, intent(in) :: endnote
        type(note_t), allocatable :: grown(:)
        integer :: k, number
        if (.not. allocated(d%notes)) allocate (d%notes(8))
        if (d%n_notes == size(d%notes)) then
            allocate (grown(2 * d%n_notes))
            grown(1:d%n_notes) = d%notes(1:d%n_notes)
            call move_alloc(grown, d%notes)
        end if
        number = 1
        do k = 1, d%n_notes
            if (d%notes(k)%endnote .eqv. endnote) number = number + 1
        end do
        d%n_notes = d%n_notes + 1
        d%notes(d%n_notes) = note_t(id=id, number=number, endnote=endnote)
        allocate (d%notes(d%n_notes)%blocks(0))
        d%footnote_count = d%footnote_count + 1
    end subroutine add_note

    function note_label(d, k) result(s)
        !! Footnotes count 1, 2, 3; endnotes i, ii, iii as in Word.
        type(docx_t), intent(in) :: d
        integer, intent(in) :: k
        character(len=:), allocatable :: s
        if (d%notes(k)%endnote) then
            s = lower_roman(d%notes(k)%number)
        else
            s = itoa(d%notes(k)%number)
        end if
    end function note_label

    pure function ascii_lower(s) result(t)
        character(*), intent(in) :: s
        character(len=len(s)) :: t
        integer :: i
        t = s
        do i = 1, len(s)
            if (s(i:i) >= "A" .and. s(i:i) <= "Z") t(i:i) = achar(iachar(s(i:i)) + 32)
        end do
    end function ascii_lower

    function lower_roman(n) result(r)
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
    end function lower_roman

    subroutine load_notes(d, rtype, endnote)
        !! The texts of the referenced notes of one kind, in their part.
        type(docx_t), intent(inout) :: d
        character(*), intent(in) :: rtype
        logical, intent(in) :: endnote
        character(len=:), allocatable :: name
        type(status_t) :: st
        integer :: j, c, id, k
        name = rel_target(d, 1, "", rtype)
        if (len(name) == 0 .or. d%n_notes == 0) return
        call add_part(d, name, st)
        if (.not. st%ok()) return
        j = d%n_parts
        c = d%parts(j)%xml%nodes(d%parts(j)%xml%root)%first
        do while (c > 0)
            if (d%parts(j)%xml%nodes(c)%kind == XML_ELEMENT) then
                id = twips(d%parts(j)%xml, c, "id")
                do k = 1, d%n_notes
                    if (d%notes(k)%id /= id .or. (d%notes(k)%endnote .neqv. endnote)) cycle
                    d%note_now = k
                    call parse_blocks(d, j, c, d%notes(k)%blocks, rprops_t(), pprops_t())
                    d%note_now = 0
                end do
            end if
            c = d%parts(j)%xml%nodes(c)%next
        end do
    end subroutine load_notes

    integer function checkbox_state(x, fld, w) result(state)
        !! -1 unless fldChar `fld` begins a form checkbox; else 1 when checked.
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: fld, w
        integer :: ff, cb, e
        state = -1
        ff = xml_child(x, fld, w, "ffData")
        if (ff == 0) return
        cb = xml_child(x, ff, w, "checkBox")
        if (cb == 0) return
        state = 0
        e = xml_child(x, cb, w, "default")
        if (e > 0) state = merge(1, 0, on_off(x, e) == 1)
        e = xml_child(x, cb, w, "checked")
        if (e > 0) state = merge(1, 0, on_off(x, e) == 1)
    end function checkbox_state

    function computed_field(code) result(kind)
        !! The kind of a field whose value layout computes, from its code.
        character(*), intent(in) :: code
        character(len=12) :: kind
        character(len=:), allocatable :: word
        integer :: k
        word = adjustl(code)
        k = index(word, " ")
        if (k > 0) word = word(:k - 1)
        do k = 1, len(word)
            if (word(k:k) >= "a" .and. word(k:k) <= "z") word(k:k) = achar(iachar(word(k:k)) - 32)
        end do
        select case (word)
        case ("PAGE")
            kind = "page"
        case ("NUMPAGES")
            kind = "numpages"
        case ("SECTIONPAGES")
            kind = "sectionpages"
        case default
            kind = ""
        end select
    end function computed_field

    ! --- tables -------------------------------------------------------------

    recursive subroutine parse_table(d, part, tbl, list)
        type(docx_t), intent(inout) :: d
        integer, intent(in) :: part, tbl
        integer, allocatable, intent(inout) :: list(:)
        type(table_t), allocatable :: grown(:)
        type(table_t) :: t
        type(rprops_t) :: trp
        type(pprops_t) :: tpp
        type(cond_t) :: cond(N_COND)
        logical :: look(6)
        integer :: tblpr, e, c, r, nr, nc, s, bands(2)
        integer, allocatable :: rows(:)
        character(len=:), allocatable :: v
        associate (x => d%parts(part)%xml)
            tblpr = xml_child(x, tbl, d%w, "tblPr")
            e = xml_child(x, tblpr, d%w, "tblStyle")
            v = ""
            if (e > 0) v = xml_attr(x, e, "val")
            s = style_of(d, v, "table")
            bands = 1
            if (s > 0) then
                call style_chain(d, s, trp, tpp, 0)
                call table_style(d, s, t%tc, cond, bands, 0)
            end if
            t%tc = merge_tc(t%tc, read_tcprops(x, tblpr, d%w, "tblBorders", "tblCellMar"))
            look = table_look(x, xml_child(x, tblpr, d%w, "tblLook"))
            t%indent = twips(x, xml_child(x, tblpr, d%w, "tblInd"), "w")
            if (t%indent == UNSET) t%indent = 0
            e = xml_child(x, tblpr, d%w, "tblW")
            if (e > 0) then
                v = xml_attr(x, e, "type", "dxa")
                if (v == "dxa") then
                    t%width_type = WIDTH_TWIPS
                    t%width = max(0, twips(x, e, "w"))
                else if (v == "pct") then
                    t%width_type = WIDTH_PCT
                    t%width = percent(xml_attr(x, e, "w"))
                end if
                if (t%width <= 0) t%width_type = WIDTH_AUTO
            end if
            e = xml_child(x, tblpr, d%w, "tblpPr")
            if (e > 0) then
                t%floating = .true.
                t%h_anchor = xml_attr(x, e, "horzAnchor", "text")
                t%v_anchor = xml_attr(x, e, "vertAnchor", "text")
                t%x_spec = xml_attr(x, e, "tblpXSpec", "")
                t%y_spec = xml_attr(x, e, "tblpYSpec", "")
                t%x = twips(x, e, "tblpX")
                t%y = twips(x, e, "tblpY")
                t%from_text = [twips(x, e, "leftFromText"), twips(x, e, "topFromText"), &
                    twips(x, e, "rightFromText"), twips(x, e, "bottomFromText")]
                if (t%x == UNSET) t%x = 0
                if (t%y == UNSET) t%y = 0
                where (t%from_text == UNSET) t%from_text = 0
            end if
            e = xml_child(x, tblpr, d%w, "tblLayout")
            if (e > 0) t%fixed = xml_attr(x, e, "type") == "fixed"
            e = xml_child(x, tblpr, d%w, "jc")
            if (e > 0) then
                v = xml_attr(x, e, "val")
                if (v == "center") t%align = 1
                if (v == "right" .or. v == "end") t%align = 2
            end if
            t%node = tbl
            t%part = part
            nc = 0
            e = xml_child(x, tbl, d%w, "tblGrid")
            c = xml_child(x, e, d%w, "gridCol")
            do while (c > 0)
                if (xml_is(x, c, d%w, "gridCol")) nc = nc + 1
                c = xml_next(x, c)
            end do
            allocate (t%grid(nc))
            nc = 0
            c = xml_child(x, e, d%w, "gridCol")
            do while (c > 0)
                if (xml_is(x, c, d%w, "gridCol")) then
                    nc = nc + 1
                    t%grid(nc) = max(0, twips(x, c, "w"))
                end if
                c = xml_next(x, c)
            end do
            rows = wrapped_children(x, tbl, d%w, "tr")
        end associate
        allocate (t%rows(size(rows)))
        do nr = 1, size(rows)
            call parse_row(d, part, rows(nr), t%rows(nr), trp, tpp)
        end do
        call resolve_cells(d, part, t, cond, look, bands, trp, tpp)
        if (d%n_tables == size(d%tables)) then
            allocate (grown(2 * d%n_tables))
            grown(1:d%n_tables) = d%tables(1:d%n_tables)
            call move_alloc(grown, d%tables)
        end if
        d%n_tables = d%n_tables + 1
        d%tables(d%n_tables) = t
        call add_block(d, BLOCK_TABLE, d%n_tables, list)
    end subroutine parse_table

    recursive subroutine table_style(d, k, tc, cond, bands, depth)
        !! Table-wide properties and conditional formats of style k after its
        !! basedOn ancestors.
        type(docx_t), intent(in) :: d
        integer, intent(in) :: k, depth
        type(tcprops_t), intent(inout) :: tc
        type(cond_t), intent(inout) :: cond(N_COND)
        integer, intent(inout) :: bands(2)
        integer :: base, j
        if (k == 0 .or. depth > 16) return
        base = style_of(d, d%styles(k)%based_on, "table")
        if (len_trim(d%styles(k)%based_on) > 0 .and. base /= k) &
            call table_style(d, base, tc, cond, bands, depth + 1)
        tc = merge_tc(tc, d%styles(k)%tbl)
        if (d%styles(k)%band_rows /= UNSET) bands(1) = max(1, d%styles(k)%band_rows)
        if (d%styles(k)%band_cols /= UNSET) bands(2) = max(1, d%styles(k)%band_cols)
        do j = 1, N_COND
            if (.not. d%styles(k)%cond(j)%present) cycle
            cond(j)%present = .true.
            cond(j)%rp = merge_r(cond(j)%rp, d%styles(k)%cond(j)%rp)
            cond(j)%pp = merge_p(cond(j)%pp, d%styles(k)%cond(j)%pp)
            cond(j)%tc = merge_tc(cond(j)%tc, d%styles(k)%cond(j)%tc)
        end do
    end subroutine table_style

    function table_look(x, e) result(look)
        !! `w:tblLook`: first row, last row, first column, last column, no
        !! horizontal bands, no vertical bands; attributes before the bit mask.
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: e
        logical :: look(6)
        character(*), parameter :: NAMES(6) = [character(11) :: "firstRow", "lastRow", &
            "firstColumn", "lastColumn", "noHBand", "noVBand"]
        integer, parameter :: BITS(6) = [int(z'0020'), int(z'0040'), int(z'0080'), int(z'0100'), &
            int(z'0200'), int(z'0400')]
        integer :: k, mask, ios
        character(len=:), allocatable :: v
        look = .false.
        if (e == 0) return
        mask = 0
        if (xml_has_attr(x, e, "val")) then
            v = xml_attr(x, e, "val")
            read (v, '(z8)', iostat=ios) mask
            if (ios /= 0) mask = 0
        end if
        do k = 1, 6
            look(k) = iand(mask, BITS(k)) /= 0
            if (xml_has_attr(x, e, trim(NAMES(k)))) then
                v = xml_attr(x, e, trim(NAMES(k)))
                look(k) = v == "1" .or. v == "true" .or. v == "on"
            end if
        end do
    end function table_look

    integer function percent(s) result(v)
        !! A percentage width in fiftieths of a percent, from "5000" or "100%".
        character(*), intent(in) :: s
        real :: r
        integer :: ios
        v = 0
        if (len(s) == 0) return
        if (s(len(s):len(s)) == "%") then
            read (s(:len(s) - 1), *, iostat=ios) r
            if (ios == 0) v = nint(50.0 * r)
        else
            read (s, *, iostat=ios) v
            if (ios /= 0) v = 0
        end if
    end function percent

    recursive subroutine resolve_cells(d, part, t, cond, look, bands, trp, tpp)
        !! Each cell's effective properties: the table style's conditional
        !! formats that apply to it in Word's order, then its own tcPr; edges
        !! it leaves unset come from the table's outer borders or inside lines.
        !! The cell's blocks are read with the formats' run and paragraph
        !! properties under their own styles.
        type(docx_t), intent(inout) :: d
        integer, intent(in) :: part
        type(table_t), intent(inout) :: t
        type(cond_t), intent(in) :: cond(N_COND)
        logical, intent(in) :: look(6)
        integer, intent(in) :: bands(2)
        type(rprops_t), intent(in) :: trp
        type(pprops_t), intent(in) :: tpp
        type(rprops_t) :: crp
        type(pprops_t) :: cpp
        type(tcprops_t) :: tc, own
        integer :: r, c, nr, ncol, last, j, rr, cc
        logical :: on(N_COND), top, bottom, left, right
        nr = size(t%rows)
        ncol = size(t%grid)
        do r = 1, nr
            do c = 1, size(t%rows(r)%cells)
                ncol = max(ncol, t%rows(r)%cells(c)%col + t%rows(r)%cells(c)%span - 1)
            end do
        end do
        do r = 1, nr
            do c = 1, size(t%rows(r)%cells)
                associate (cell => t%rows(r)%cells(c))
                    last = cell%col + cell%span - 1
                    on = .false.
                    on(C_WHOLE) = .true.
                    on(C_FIRST_ROW) = look(1) .and. r == 1
                    on(C_LAST_ROW) = look(2) .and. r == nr
                    on(C_FIRST_COL) = look(3) .and. cell%col == 1
                    on(C_LAST_COL) = look(4) .and. last == ncol
                    if (.not. look(5) .and. .not. on(C_FIRST_ROW) .and. .not. on(C_LAST_ROW)) then
                        rr = r - 1 - merge(1, 0, look(1))
                        on(C_BAND1H) = mod(rr / bands(1), 2) == 0
                        on(C_BAND2H) = .not. on(C_BAND1H)
                    end if
                    if (.not. look(6) .and. .not. on(C_FIRST_COL) .and. .not. on(C_LAST_COL)) then
                        cc = cell%col - 1 - merge(1, 0, look(3))
                        on(C_BAND1V) = mod(cc / bands(2), 2) == 0
                        on(C_BAND2V) = .not. on(C_BAND1V)
                    end if
                    on(C_NW) = on(C_FIRST_ROW) .and. on(C_FIRST_COL)
                    on(C_NE) = on(C_FIRST_ROW) .and. on(C_LAST_COL)
                    on(C_SW) = on(C_LAST_ROW) .and. on(C_FIRST_COL)
                    on(C_SE) = on(C_LAST_ROW) .and. on(C_LAST_COL)
                    top = r == 1
                    bottom = r == nr
                    left = cell%col == 1
                    right = last == ncol
                    ! table-wide borders: outer edges or inside lines
                    tc = tcprops_t()
                    tc%margin = t%tc%margin
                    tc%edge(EDGE_TOP) = t%tc%edge(merge(EDGE_TOP, EDGE_INSIDE_H, top))
                    tc%edge(EDGE_BOTTOM) = t%tc%edge(merge(EDGE_BOTTOM, EDGE_INSIDE_H, bottom))
                    tc%edge(EDGE_LEFT) = t%tc%edge(merge(EDGE_LEFT, EDGE_INSIDE_V, left))
                    tc%edge(EDGE_RIGHT) = t%tc%edge(merge(EDGE_RIGHT, EDGE_INSIDE_V, right))
                    tc%fill = t%tc%fill
                    crp = trp
                    cpp = tpp
                    do j = 1, N_COND
                        if (.not. (on(j) .and. cond(j)%present)) cycle
                        crp = merge_r(crp, cond(j)%rp)
                        cpp = merge_p(cpp, cond(j)%pp)
                        own = cond(j)%tc
                        ! a region's inside lines are the edges between its cells
                        if (j == C_WHOLE .or. j >= C_FIRST_ROW .or. j == C_BAND1H .or. &
                            j == C_BAND2H) then
                            if (.not. left) own%edge(EDGE_LEFT) = pick_edge(own, EDGE_LEFT, EDGE_INSIDE_V)
                            if (.not. right) own%edge(EDGE_RIGHT) = pick_edge(own, EDGE_RIGHT, EDGE_INSIDE_V)
                        end if
                        if (j == C_WHOLE .or. (j >= C_BAND1V .and. j <= C_BAND2V) .or. &
                            j == C_FIRST_COL .or. j == C_LAST_COL) then
                            if (.not. top) own%edge(EDGE_TOP) = pick_edge(own, EDGE_TOP, EDGE_INSIDE_H)
                            if (.not. bottom) own%edge(EDGE_BOTTOM) = pick_edge(own, EDGE_BOTTOM, EDGE_INSIDE_H)
                        end if
                        tc = merge_tc(tc, own)
                    end do
                    cell%tc = merge_tc(tc, cell%tc)
                    if (cell%tc%margin(EDGE_TOP) == UNSET) cell%tc%margin(EDGE_TOP) = 0
                    if (cell%tc%margin(EDGE_BOTTOM) == UNSET) cell%tc%margin(EDGE_BOTTOM) = 0
                    if (cell%tc%margin(EDGE_LEFT) == UNSET) cell%tc%margin(EDGE_LEFT) = 108
                    if (cell%tc%margin(EDGE_RIGHT) == UNSET) cell%tc%margin(EDGE_RIGHT) = 108
                    if (cell%tc%valign == UNSET) cell%tc%valign = 0
                    cell%fill = -1
                    if (cell%tc%fill /= UNSET) cell%fill = cell%tc%fill
                end associate
                allocate (t%rows(r)%cells(c)%blocks(0))
                call parse_blocks(d, part, t%rows(r)%cells(c)%node, t%rows(r)%cells(c)%blocks, crp, cpp)
            end do
        end do
    contains
        type(border_t) function pick_edge(p, side, inside) result(b)
            type(tcprops_t), intent(in) :: p
            integer, intent(in) :: side, inside
            b = p%edge(side)
            if (b%style == UNSET) b = p%edge(inside)
        end function pick_edge
    end subroutine resolve_cells

    recursive subroutine parse_row(d, part, tr, row, trp, tpp)
        type(docx_t), intent(inout) :: d
        integer, intent(in) :: part, tr
        type(row_t), intent(out) :: row
        type(rprops_t), intent(in) :: trp
        type(pprops_t), intent(in) :: tpp
        integer :: trpr, e, c, n, tcpr, col
        integer, allocatable :: cells(:)
        character(len=:), allocatable :: v
        associate (x => d%parts(part)%xml)
            row%node = tr
            trpr = xml_child(x, tr, d%w, "trPr")
            e = xml_child(x, trpr, d%w, "trHeight")
            if (e > 0) then
                row%height = max(0, twips(x, e, "val"))
                row%exact = xml_attr(x, e, "hRule") == "exact"
            end if
            row%header = on_off(x, xml_child(x, trpr, d%w, "tblHeader")) == 1
            row%cant_split = on_off(x, xml_child(x, trpr, d%w, "cantSplit")) == 1
            col = 1 + max(0, twips(x, xml_child(x, trpr, d%w, "gridBefore"), "val"))
            cells = wrapped_children(x, tr, d%w, "tc")
        end associate
        allocate (row%cells(size(cells)))
        do n = 1, size(cells)
            c = cells(n)
            block
                associate (x => d%parts(part)%xml, cell => row%cells(n))
                    cell%node = c
                    cell%col = col
                    tcpr = xml_child(x, c, d%w, "tcPr")
                    e = xml_child(x, tcpr, d%w, "tcW")
                    if (e > 0) then
                        if (xml_attr(x, e, "type", "dxa") == "dxa") cell%width = max(0, twips(x, e, "w"))
                    end if
                    e = twips(x, xml_child(x, tcpr, d%w, "gridSpan"), "val")
                    if (e /= UNSET) cell%span = max(1, e)
                    e = xml_child(x, tcpr, d%w, "vMerge")
                    if (e > 0) then
                        v = xml_attr(x, e, "val", "continue")
                        cell%vmerge = merge(VMERGE_RESTART, VMERGE_CONTINUE, v == "restart")
                    end if
                    cell%tc = read_tcprops(x, tcpr, d%w, "tcBorders", "tcMar")
                    col = col + cell%span
                end associate
            end block
        end do
    end subroutine parse_row

    recursive function wrapped_children(x, parent, w, name) result(list)
        !! The child elements `name` of `parent`, also those inside content
        !! controls (w:sdt/w:sdtContent) and custom XML (w:customXml) there.
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: parent, w
        character(*), intent(in) :: name
        integer, allocatable :: list(:)
        integer :: c
        allocate (list(0))
        c = x%nodes(parent)%first
        do while (c > 0)
            if (x%nodes(c)%kind == XML_ELEMENT) then
                if (xml_is(x, c, w, name)) then
                    list = [list, c]
                else if (xml_is(x, c, w, "sdt")) then
                    list = [list, wrapped_children(x, xml_child(x, c, w, "sdtContent"), w, name)]
                else if (xml_is(x, c, w, "customXml") .or. xml_is(x, c, w, "sdtContent")) then
                    list = [list, wrapped_children(x, c, w, name)]
                end if
            end if
            c = x%nodes(c)%next
        end do
    end function wrapped_children

    ! --- queries ------------------------------------------------------------

    function docx_para_text(d, k) result(s)
        !! Text of paragraph k: tabs as TAB, breaks as LF, images left out.
        type(docx_t), intent(in) :: d
        integer, intent(in) :: k
        character(len=:), allocatable :: s
        type(builder_t) :: b
        integer :: j
        do j = d%paras(k)%first_run, d%paras(k)%first_run + d%paras(k)%n_runs - 1
            if (d%runs(j)%change == CHANGE_DELETE) cycle
            select case (d%runs(j)%kind)
            case (RUN_TEXT)
                call b%add(d%runs(j)%text)
            case (RUN_TAB)
                call b%add(achar(9))
            case (RUN_BREAK, RUN_PAGE_BREAK, RUN_COLUMN_BREAK)
                call b%add(achar(10))
            end select
        end do
        s = b%str()
    end function docx_para_text

    function docx_body_paras(d) result(list)
        !! Paragraphs directly in the body, in order (tables left out).
        type(docx_t), intent(in) :: d
        integer, allocatable :: list(:)
        integer :: k, n
        n = 0
        do k = 1, size(d%body)
            if (d%blocks(d%body(k))%kind == BLOCK_PARA) n = n + 1
        end do
        allocate (list(n))
        n = 0
        do k = 1, size(d%body)
            if (d%blocks(d%body(k))%kind == BLOCK_PARA) then
                n = n + 1
                list(n) = d%blocks(d%body(k))%index
            end if
        end do
    end function docx_body_paras

    function docx_font(d, rp) result(family)
        !! Family of a run's font, theme fonts resolved (also for properties
        !! not resolved at parsing, such as a paragraph mark's).
        type(docx_t), intent(in) :: d
        type(rprops_t), intent(in) :: rp
        character(len=:), allocatable :: family
        family = trim(rp%font)
        if (len(family) == 0 .and. rp%font_theme(1:5) == "major") family = trim(d%major_font)
        if (len(family) == 0) family = trim(d%minor_font)
    end function docx_font

    function docx_font_ea(d, rp) result(family)
        !! Family of a run's Chinese, Japanese and Korean characters: its East
        !! Asian font, else the theme's for the document's East Asian
        !! language, else Windows' standard font of that language.
        type(docx_t), intent(in) :: d
        type(rprops_t), intent(in) :: rp
        character(len=:), allocatable :: family
        family = trim(rp%font_ea)
        if (len(family) == 0) family = docx_font_ea_default(d, rp)
    end function docx_font_ea

    function docx_font_cs(d, rp) result(family)
        !! Family of a run's right-to-left text and its Arabic and Hebrew
        !! characters: its complex-script font, the theme's for a theme slot,
        !! else Times New Roman, Word's default.
        type(docx_t), intent(in) :: d
        type(rprops_t), intent(in) :: rp
        character(len=:), allocatable :: family
        family = trim(rp%font_cs)
        if (len(family) == 0 .and. len_trim(rp%font_cs_theme) > 0) &
            family = trim(d%theme_cs(merge(1, 2, rp%font_cs_theme(1:5) == "major")))
        if (len(family) == 0) family = "Times New Roman"
    end function docx_font_cs

    function docx_font_ea_default(d, rp) result(family)
        !! The font Word links for Chinese, Japanese and Korean characters a
        !! run's own font lacks: the theme's minor font of the East Asian
        !! language's script, else Windows' standard font of the language.
        type(docx_t), intent(in) :: d
        type(rprops_t), intent(in) :: rp
        character(len=:), allocatable :: family, lang
        integer :: slot
        lang = trim(d%lang_ea)
        if (len(lang) == 0) lang = trim(rp%lang)
        slot = 2
        if (len(lang) >= 2) then
            select case (lang(1:2))
            case ("ja")
                slot = 4
            case ("ko")
                slot = 5
            case ("zh")
                if (index(lang, "TW") > 0 .or. index(lang, "HK") > 0 .or. index(lang, "MO") > 0) slot = 3
            end select
        end if
        family = trim(d%theme_ea(2, slot))
        if (len(family) > 0) return
        select case (slot)
        case (3)
            family = "PMingLiU"
        case (4)
            family = "MS Mincho"
        case (5)
            family = "Batang"
        case default
            family = "SimSun"
        end select
    end function docx_font_ea_default

    integer function hex_value(s) result(v)
        character(*), intent(in) :: s
        integer :: ios
        read (s, '(z8)', iostat=ios) v
        if (ios /= 0) v = 63
    end function hex_value

    function itoa(i) result(s)
        integer, intent(in) :: i
        character(len=:), allocatable :: s
        character(len=16) :: buf
        write (buf, '(i0)') i
        s = trim(buf)
    end function itoa

end module ooxml_docx
