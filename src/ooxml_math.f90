module ooxml_math
    !! Office Math (OMML, m:oMath) as a tree of nodes: rows of text, fractions,
    !! scripts, radicals, delimiters, n-ary operators, functions, accents,
    !! bars, group characters, limits, boxes, matrices and equation arrays.
    !! Each node keeps its children, characters and flags; a run of the
    !! document refers to the root of its equation.
    use ooxml_xml, only: xml_doc_t, xml_attr, xml_local, xml_content, XML_ELEMENT
    implicit none
    private

    integer, parameter, public :: M_ROW = 1, M_TEXT = 2, M_FRAC = 3, M_SUP = 4, M_SUB = 5, &
        M_SUBSUP = 6, M_PRE = 7, M_RAD = 8, M_DELIM = 9, M_NARY = 10, M_FUNC = 11, M_ACC = 12, &
        M_BAR = 13, M_GROUP = 14, M_LIMLOW = 15, M_LIMUPP = 16, M_BOX = 17, M_MATRIX = 18, &
        M_EQARR = 19

    type, public :: math_node_t
        integer :: kind = M_ROW
        ! children: for each kind its arguments in a fixed order (see math_read)
        integer, allocatable :: kids(:)
        character(len=:), allocatable :: text   ! M_TEXT; chr of nary, acc, group
        character(len=8) :: beg = "(", sep = "|", end = ")"   ! M_DELIM
        logical :: plain = .false.              ! M_TEXT upright (m:sty p, m:nor)
        logical :: normal = .false.             ! M_TEXT normal text (m:nor), spaces kept
        ! M_TEXT math alphabet (m:scr): roman, script, fraktur, double-struck,
        ! sans-serif, monospace
        character(len=16) :: script = "roman"
        logical :: bold = .false.
        logical :: below = .false.              ! limits under/over (nary undOvr), bar/group below
        ! nary without m:limLoc: Word's default, under and over for sums and
        ! products in display equations, beside integrals and in text
        logical :: lim_auto = .false.
        logical :: hide = .false.               ! radical without degree, nary without sub/sup
        logical :: no_bar = .false., linear = .false., skewed = .false.   ! fractions
        integer :: rows = 0, cols = 0            ! M_MATRIX, M_EQARR
    end type math_node_t

    type, public :: math_t
        type(math_node_t), allocatable :: nodes(:)
        integer :: n = 0
    end type math_t

    public :: math_read

contains

    integer function new_node(mt, kind) result(k)
        type(math_t), intent(inout) :: mt
        integer, intent(in) :: kind
        type(math_node_t), allocatable :: grown(:)
        if (.not. allocated(mt%nodes)) allocate (mt%nodes(64))
        if (mt%n == size(mt%nodes)) then
            allocate (grown(2 * mt%n))
            grown(1:mt%n) = mt%nodes(1:mt%n)
            call move_alloc(grown, mt%nodes)
        end if
        mt%n = mt%n + 1
        k = mt%n
        mt%nodes(k) = math_node_t(kind=kind)
        allocate (mt%nodes(k)%kids(0))
        mt%nodes(k)%text = ""
    end function new_node

    subroutine add_kid(mt, parent, kid)
        type(math_t), intent(inout) :: mt
        integer, intent(in) :: parent, kid
        mt%nodes(parent)%kids = [mt%nodes(parent)%kids, kid]
    end subroutine add_kid

    recursive integer function math_read(mt, x, e) result(k)
        !! The row of the children of element e (m:oMath, m:e, m:num, ...).
        type(math_t), intent(inout) :: mt
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: e
        integer :: c, kid
        k = new_node(mt, M_ROW)
        c = x%nodes(e)%first
        do while (c > 0)
            if (x%nodes(c)%kind == XML_ELEMENT) then
                kid = read_item(mt, x, c)
                if (kid > 0) call add_kid(mt, k, kid)
            end if
            c = x%nodes(c)%next
        end do
    end function math_read

    recursive integer function read_item(mt, x, c) result(k)
        !! One math element as a node, 0 for properties and unknown ones.
        type(math_t), intent(inout) :: mt
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: c
        character(len=:), allocatable :: name, v
        integer :: pr, a
        k = 0
        name = xml_local(x, c)
        pr = child(x, c, name // "Pr")
        select case (name)
        case ("oMath", "e", "oMathPara", "ins", "del")
            ! tracked insertions and deletions: their content
            k = math_read(mt, x, c)
        case ("r")
            k = new_node(mt, M_TEXT)
            mt%nodes(k)%text = run_text(x, c)
            a = child(x, c, "rPr")
            if (a > 0) then
                if (child(x, a, "nor") > 0) then
                    v = xml_attr(x, child(x, a, "nor"), "val")
                    if (v /= "0" .and. v /= "off" .and. v /= "false") then
                        mt%nodes(k)%plain = .true.
                        mt%nodes(k)%normal = .true.
                    end if
                end if
                v = prop(x, a, "scr")
                if (len(v) > 0) mt%nodes(k)%script = v
                v = prop(x, a, "sty")
                if (v == "p" .or. v == "b") mt%nodes(k)%plain = .true.
                if (v == "b" .or. v == "bi") mt%nodes(k)%bold = .true.
            end if
        case ("f")
            k = new_node(mt, M_FRAC)
            call arg(k, "num")
            call arg(k, "den")
            v = prop(x, pr, "type")
            mt%nodes(k)%no_bar = v == "noBar"
            mt%nodes(k)%linear = v == "lin"
            mt%nodes(k)%skewed = v == "skw"
        case ("sSup")
            k = new_node(mt, M_SUP)
            call arg(k, "e")
            call arg(k, "sup")
        case ("sSub")
            k = new_node(mt, M_SUB)
            call arg(k, "e")
            call arg(k, "sub")
        case ("sSubSup")
            k = new_node(mt, M_SUBSUP)
            call arg(k, "e")
            call arg(k, "sub")
            call arg(k, "sup")
        case ("sPre")
            k = new_node(mt, M_PRE)
            call arg(k, "e")
            call arg(k, "sub")
            call arg(k, "sup")
        case ("rad")
            k = new_node(mt, M_RAD)
            call arg(k, "e")
            call arg(k, "deg")
            mt%nodes(k)%hide = prop(x, pr, "degHide") == "1" .or. prop(x, pr, "degHide") == "on"
        case ("d")
            k = new_node(mt, M_DELIM)
            if (pr > 0) then
                if (child(x, pr, "begChr") > 0) mt%nodes(k)%beg = prop(x, pr, "begChr")
                if (child(x, pr, "sepChr") > 0) mt%nodes(k)%sep = prop(x, pr, "sepChr")
                if (child(x, pr, "endChr") > 0) mt%nodes(k)%end = prop(x, pr, "endChr")
            end if
            call args(k, "e")
        case ("nary")
            k = new_node(mt, M_NARY)
            mt%nodes(k)%text = prop(x, pr, "chr")
            if (len(mt%nodes(k)%text) == 0) mt%nodes(k)%text = achar(226) // achar(136) // achar(171)
            mt%nodes(k)%below = prop(x, pr, "limLoc") == "undOvr"
            if (len(prop(x, pr, "limLoc")) == 0) then
                mt%nodes(k)%lim_auto = .true.
                mt%nodes(k)%below = .not. integral(mt%nodes(k)%text)
            end if
            mt%nodes(k)%hide = prop(x, pr, "subHide") == "1" .and. prop(x, pr, "supHide") == "1"
            call arg(k, "e")
            call arg(k, "sub")
            call arg(k, "sup")
        case ("func")
            k = new_node(mt, M_FUNC)
            call arg(k, "fName")
            call arg(k, "e")
        case ("acc")
            k = new_node(mt, M_ACC)
            mt%nodes(k)%text = prop(x, pr, "chr")
            if (len(mt%nodes(k)%text) == 0) mt%nodes(k)%text = achar(203) // achar(134)
            call arg(k, "e")
        case ("bar")
            k = new_node(mt, M_BAR)
            mt%nodes(k)%below = prop(x, pr, "pos") /= "top"
            call arg(k, "e")
        case ("groupChr")
            k = new_node(mt, M_GROUP)
            mt%nodes(k)%text = prop(x, pr, "chr")
            if (len(mt%nodes(k)%text) == 0) mt%nodes(k)%text = achar(226) // achar(143) // achar(159)
            mt%nodes(k)%below = prop(x, pr, "pos") /= "top"
            call arg(k, "e")
        case ("limLow")
            k = new_node(mt, M_LIMLOW)
            call arg(k, "e")
            call arg(k, "lim")
        case ("limUpp")
            k = new_node(mt, M_LIMUPP)
            call arg(k, "e")
            call arg(k, "lim")
        case ("box", "borderBox", "phant")
            k = new_node(mt, M_BOX)
            call arg(k, "e")
        case ("m")
            k = new_node(mt, M_MATRIX)
            call matrix_rows(k, c, "mr")
        case ("eqArr")
            k = new_node(mt, M_EQARR)
            call args(k, "e")
            mt%nodes(k)%rows = size(mt%nodes(k)%kids)
            mt%nodes(k)%cols = 1
        end select
    contains
        recursive subroutine arg(node, name)
            !! The argument element `name` of c as a row (empty when absent).
            integer, intent(in) :: node
            character(*), intent(in) :: name
            integer :: e, kid
            e = child(x, c, name)
            if (e > 0) then
                kid = math_read(mt, x, e)
            else
                kid = new_node(mt, M_ROW)
            end if
            call add_kid(mt, node, kid)
        end subroutine arg

        recursive subroutine args(node, name)
            !! Every argument element `name` of c.
            integer, intent(in) :: node
            character(*), intent(in) :: name
            integer :: e
            e = x%nodes(c)%first
            do while (e > 0)
                if (x%nodes(e)%kind == XML_ELEMENT) then
                    if (xml_local(x, e) == name) call add_kid(mt, node, math_read(mt, x, e))
                end if
                e = x%nodes(e)%next
            end do
        end subroutine args

        recursive subroutine matrix_rows(node, m, rowname)
            integer, intent(in) :: node, m
            character(*), intent(in) :: rowname
            integer :: r, e, ncols
            ncols = 0
            r = x%nodes(m)%first
            do while (r > 0)
                if (x%nodes(r)%kind == XML_ELEMENT) then
                    if (xml_local(x, r) == rowname) then
                        mt%nodes(node)%rows = mt%nodes(node)%rows + 1
                        ncols = 0
                        e = x%nodes(r)%first
                        do while (e > 0)
                            if (x%nodes(e)%kind == XML_ELEMENT) then
                                if (xml_local(x, e) == "e") then
                                    call add_kid(mt, node, math_read(mt, x, e))
                                    ncols = ncols + 1
                                end if
                            end if
                            e = x%nodes(e)%next
                        end do
                        mt%nodes(node)%cols = max(mt%nodes(node)%cols, ncols)
                    end if
                end if
                r = x%nodes(r)%next
            end do
        end subroutine matrix_rows
    end function read_item

    integer function child(x, e, name) result(k)
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: e
        character(*), intent(in) :: name
        k = 0
        if (e <= 0) return
        k = x%nodes(e)%first
        do while (k > 0)
            if (x%nodes(k)%kind == XML_ELEMENT) then
                if (xml_local(x, k) == name) return
            end if
            k = x%nodes(k)%next
        end do
        k = 0
    end function child

    logical function integral(chr)
        !! The integral signs (U+222B to U+2233), whose limits Word sets beside them.
        character(*), intent(in) :: chr
        integral = .false.
        if (len(chr) /= 3) return
        integral = chr(1:2) == achar(226) // achar(136) .and. iachar(chr(3:3)) >= 171 .and. iachar(chr(3:3)) <= 179
    end function integral

    function prop(x, pr, name) result(v)
        !! The m:val of property `name` of properties element pr ("" if none).
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: pr
        character(*), intent(in) :: name
        character(len=:), allocatable :: v
        integer :: e
        v = ""
        e = child(x, pr, name)
        if (e > 0) v = xml_attr(x, e, "val")
    end function prop

    function run_text(x, r) result(s)
        !! The m:t text of a math run, without the invisible operators
        !! (U+2061 to U+2064: function application, times, separator, plus)
        !! that only mark structure.
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: r
        character(len=:), allocatable :: s, t
        integer :: c, j
        s = ""
        c = x%nodes(r)%first
        do while (c > 0)
            if (x%nodes(c)%kind == XML_ELEMENT) then
                if (xml_local(x, c) == "t") s = s // xml_content(x, c)
            end if
            c = x%nodes(c)%next
        end do
        t = ""
        j = 1
        do while (j <= len(s))
            if (j + 2 <= len(s)) then
                if (s(j:j + 1) == achar(226) // achar(129) .and. iachar(s(j + 2:j + 2)) >= 161 .and. &
                    iachar(s(j + 2:j + 2)) <= 164) then
                    j = j + 3
                    cycle
                end if
            end if
            t = t // s(j:j)
            j = j + 1
        end do
        s = t
    end function run_text

end module ooxml_math
