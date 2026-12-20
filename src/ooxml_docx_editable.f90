submodule (ooxml_docx) ooxml_docx_editable
    !! The format-independent edits of fortdoc_edit on a Word document: run
    !! and paragraph properties translated to WordprocessingML, everything
    !! else passed to ooxml_edit.
    use fortdoc_edit, only: PROP_BOLD, PROP_ITALIC, PROP_UNDERLINE, PROP_STRIKE, PROP_SIZE, PROP_COLOR, &
        PROP_HIGHLIGHT, PROP_FONT, PROP_VALIGN, PARA_ALIGN, PARA_INDENT_LEFT, PARA_INDENT_RIGHT, &
        PARA_INDENT_FIRST, PARA_SPACE_BEFORE, PARA_SPACE_AFTER, PARA_LINE
    use fortstd, only: STD_ERR_ARGUMENT, to_lower
    use ooxml_edit, only: docx_insert, docx_delete, docx_split, docx_format, docx_para_style, docx_para_prop, &
        docx_list, docx_review, docx_insert_picture, docx_insert_table, docx_insert_row, docx_delete_row, &
        docx_save, docx_restore, docx_page_setup
    use ooxml_props, only: LINE_EXACT, LINE_AT_LEAST, ALIGN_LEFT, ALIGN_CENTER, ALIGN_RIGHT, ALIGN_BOTH
    implicit none

    ! Word's highlight colours (w:highlight) by name and colour
    character(len=11), parameter :: HL_NAMES(16) = [character(len=11) :: "black", "blue", "cyan", "green", &
        "magenta", "red", "yellow", "white", "darkBlue", "darkCyan", "darkGreen", "darkMagenta", "darkRed", &
        "darkYellow", "darkGray", "lightGray"]
    integer, parameter :: HL_RGB(16) = [int(z'000000'), int(z'0000FF'), int(z'00FFFF'), int(z'00FF00'), &
        int(z'FF00FF'), int(z'FF0000'), int(z'FFFF00'), int(z'FFFFFF'), int(z'000080'), int(z'008080'), &
        int(z'008000'), int(z'800080'), int(z'800000'), int(z'808000'), int(z'808080'), int(z'C0C0C0')]

contains

    module subroutine docx_e_insert(d, at, text, st, author)
        class(docx_t), intent(inout) :: d
        type(edit_place_t), intent(in) :: at
        character(*), intent(in) :: text
        type(status_t), intent(out) :: st
        character(*), intent(in), optional :: author
        call docx_insert(d, at, text, st, author)
    end subroutine docx_e_insert

    module subroutine docx_e_delete(d, from, to, st, author)
        class(docx_t), intent(inout) :: d
        type(edit_place_t), intent(in) :: from, to
        type(status_t), intent(out) :: st
        character(*), intent(in), optional :: author
        call docx_delete(d, from, to, st, author)
    end subroutine docx_e_delete

    module subroutine docx_e_split(d, at, st, author)
        class(docx_t), intent(inout) :: d
        type(edit_place_t), intent(in) :: at
        type(status_t), intent(out) :: st
        character(*), intent(in), optional :: author
        call docx_split(d, at, st, author)
    end subroutine docx_e_split

    module subroutine docx_e_format(d, from, to, prop, value, st)
        class(docx_t), intent(inout) :: d
        type(edit_place_t), intent(in) :: from, to
        integer, intent(in) :: prop
        character(*), intent(in) :: value
        type(status_t), intent(out) :: st
        select case (prop)
        case (PROP_BOLD)
            call docx_format(d, from, to, "b", word_on_off(value), st)
        case (PROP_ITALIC)
            call docx_format(d, from, to, "i", word_on_off(value), st)
        case (PROP_STRIKE)
            call docx_format(d, from, to, "strike", word_on_off(value), st)
        case (PROP_UNDERLINE)
            call docx_format(d, from, to, "u", merge("single", "none  ", value == "on"), st)
        case (PROP_SIZE)
            call docx_format(d, from, to, "sz", itoa(nint(2 * real_of(value))), st)
        case (PROP_COLOR)
            call docx_format(d, from, to, "color", merge("auto  ", value // "", value == ""), st)
        case (PROP_HIGHLIGHT)
            if (value == "") then
                call docx_format(d, from, to, "highlight", "none", st)
            else
                call docx_format(d, from, to, "highlight", trim(nearest_highlight(value)), st)
            end if
        case (PROP_FONT)
            call docx_format(d, from, to, "rFonts", value, st)
        case (PROP_VALIGN)
            select case (value)
            case ("super")
                call docx_format(d, from, to, "vertAlign", "superscript", st)
            case ("sub")
                call docx_format(d, from, to, "vertAlign", "subscript", st)
            case default
                call docx_format(d, from, to, "vertAlign", "baseline", st)
            end select
        case default
            st = status_fail(STD_ERR_ARGUMENT, "no such run property")
        end select
    end subroutine docx_e_format

    module subroutine docx_e_para_style(d, para, style, st)
        !! The style is found by its name as Word shows it or by its id, or
        !! taken as a built-in style the document does not define yet.
        class(docx_t), intent(inout) :: d
        integer, intent(in) :: para
        character(*), intent(in) :: style
        type(status_t), intent(out) :: st
        integer :: k
        if (style == "") then
            call docx_para_style(d, para, "", st)
            return
        end if
        do k = 1, size(d%styles)
            if (d%styles(k)%kind /= "paragraph") cycle
            if (to_lower(trim(d%styles(k)%name)) == to_lower(style) .or. trim(d%styles(k)%id) == style) then
                call docx_para_style(d, para, trim(d%styles(k)%id), st)
                return
            end if
        end do
        ! a built-in style the document does not define yet: Word's id is
        ! its name without spaces ("Heading 1" is Heading1)
        call docx_para_style(d, para, without_spaces(style), st)
    end subroutine docx_e_para_style

    function without_spaces(s) result(t)
        character(*), intent(in) :: s
        character(len=:), allocatable :: t
        integer :: k
        t = ""
        do k = 1, len(s)
            if (s(k:k) /= " ") t = t // s(k:k)
        end do
    end function without_spaces

    module subroutine docx_e_para_prop(d, para, prop, value, st)
        !! Indents and spacing are written whole (w:ind, w:spacing) from the
        !! paragraph's values with the one changed.
        class(docx_t), intent(inout) :: d
        integer, intent(in) :: para, prop
        character(*), intent(in) :: value
        type(status_t), intent(out) :: st
        integer :: left, right, first, before, after, line, rule
        character(len=:), allocatable :: attrs
        if (para < 1 .or. para > d%n_paras) then
            st = status_fail(STD_ERR_ARGUMENT, "no such paragraph")
            return
        end if
        associate (pp => d%paras(para)%pp)
            left = set_or(pp%ind_left, 0)
            right = set_or(pp%ind_right, 0)
            first = set_or(pp%ind_first, 0)
            before = set_or(pp%space_before, 0)
            after = set_or(pp%space_after, 0)
            line = set_or(pp%line, 240)
            rule = set_or(pp%line_rule, LINE_AUTO)
        end associate
        select case (prop)
        case (PARA_ALIGN)
            select case (value)
            case ("left", "center", "right")
                call docx_para_prop(d, para, "jc", "val=" // value, st)
            case ("justify")
                call docx_para_prop(d, para, "jc", "val=both", st)
            case ("")
                call docx_para_prop(d, para, "jc", "", st)
            case default
                st = status_fail(STD_ERR_ARGUMENT, "no alignment " // value)
            end select
            return
        case (PARA_INDENT_LEFT)
            left = pt_twips(value)
        case (PARA_INDENT_RIGHT)
            right = pt_twips(value)
        case (PARA_INDENT_FIRST)
            first = pt_twips(value)
        case (PARA_SPACE_BEFORE)
            before = pt_twips(value)
        case (PARA_SPACE_AFTER)
            after = pt_twips(value)
        case (PARA_LINE)
            line = nint(240 * real_of(value))
            rule = LINE_AUTO
        case default
            st = status_fail(STD_ERR_ARGUMENT, "no such paragraph property")
            return
        end select
        select case (prop)
        case (PARA_INDENT_LEFT, PARA_INDENT_RIGHT, PARA_INDENT_FIRST)
            attrs = "left=" // itoa(left) // " right=" // itoa(right)
            if (first < 0) then
                attrs = attrs // " hanging=" // itoa(-first)
            else
                attrs = attrs // " firstLine=" // itoa(first)
            end if
            call docx_para_prop(d, para, "ind", attrs, st)
        case default
            attrs = "before=" // itoa(before) // " after=" // itoa(after) // " line=" // itoa(line)
            select case (rule)
            case (LINE_EXACT)
                attrs = attrs // " lineRule=exact"
            case (LINE_AT_LEAST)
                attrs = attrs // " lineRule=atLeast"
            case default
                attrs = attrs // " lineRule=auto"
            end select
            call docx_para_prop(d, para, "spacing", attrs, st)
        end select
    end subroutine docx_e_para_prop

    module subroutine docx_e_list(d, first, last, kind, st)
        class(docx_t), intent(inout) :: d
        integer, intent(in) :: first, last
        character(*), intent(in) :: kind
        type(status_t), intent(out) :: st
        call docx_list(d, first, last, kind, st)
    end subroutine docx_e_list

    module subroutine docx_e_review(d, accept, first, last, st)
        class(docx_t), intent(inout) :: d
        logical, intent(in) :: accept
        integer, intent(in) :: first, last
        type(status_t), intent(out) :: st
        call docx_review(d, accept, first, last, st)
    end subroutine docx_e_review

    module subroutine docx_e_insert_picture(d, at, bytes, ext, cx, cy, st)
        class(docx_t), intent(inout) :: d
        type(edit_place_t), intent(in) :: at
        integer(int8), intent(in) :: bytes(:)
        character(*), intent(in) :: ext
        integer(int64), intent(in) :: cx, cy
        type(status_t), intent(out) :: st
        call docx_insert_picture(d, at, bytes, ext, cx, cy, st)
    end subroutine docx_e_insert_picture

    module subroutine docx_e_insert_table(d, para, rows, cols, st)
        class(docx_t), intent(inout) :: d
        integer, intent(in) :: para, rows, cols
        type(status_t), intent(out) :: st
        call docx_insert_table(d, para, rows, cols, st)
    end subroutine docx_e_insert_table

    module subroutine docx_e_insert_row(d, para, below, st)
        class(docx_t), intent(inout) :: d
        integer, intent(in) :: para
        logical, intent(in) :: below
        type(status_t), intent(out) :: st
        call docx_insert_row(d, para, below, st)
    end subroutine docx_e_insert_row

    module subroutine docx_e_delete_row(d, para, st)
        class(docx_t), intent(inout) :: d
        integer, intent(in) :: para
        type(status_t), intent(out) :: st
        call docx_delete_row(d, para, st)
    end subroutine docx_e_delete_row

    module subroutine docx_e_page_setup(d, width, height, margins, st)
        class(docx_t), intent(inout) :: d
        real, intent(in) :: width, height, margins(4)
        type(status_t), intent(out) :: st
        call docx_page_setup(d, width, height, margins, st)
    end subroutine docx_e_page_setup

    module subroutine docx_e_save(d, path, st)
        class(docx_t), intent(in) :: d
        character(*), intent(in) :: path
        type(status_t), intent(out) :: st
        call docx_save(d, path, st)
    end subroutine docx_e_save

    module integer function docx_e_n_parts(d)
        class(docx_t), intent(in) :: d
        docx_e_n_parts = d%n_parts
    end function docx_e_n_parts

    module subroutine docx_e_part(d, k, name, text)
        class(docx_t), intent(in) :: d
        integer, intent(in) :: k
        character(len=:), allocatable, intent(out) :: name, text
        name = d%parts(k)%name
        text = d%parts(k)%xml%text
    end subroutine docx_e_part

    module subroutine docx_e_restore(d, name, text, st)
        class(docx_t), intent(inout) :: d
        character(*), intent(in) :: name, text
        type(status_t), intent(out) :: st
        call docx_restore(d, name, text, st)
    end subroutine docx_e_restore

    function word_on_off(value) result(v)
        !! "" sets an on/off property (<w:b/>), "0" switches it off.
        character(*), intent(in) :: value
        character(len=:), allocatable :: v
        v = ""
        if (value == "off") v = "0"
    end function word_on_off

    function nearest_highlight(rgb) result(name)
        !! The highlight colour of Word's sixteen nearest to RRGGBB.
        character(*), intent(in) :: rgb
        character(len=11) :: name
        integer :: c, k, best, dist, bd, ios
        read (rgb, '(z6)', iostat=ios) c
        if (ios /= 0) c = HL_RGB(7)
        best = 1
        bd = huge(1)
        do k = 1, size(HL_RGB)
            dist = (ishft(c, -16) - ishft(HL_RGB(k), -16))**2 + &
                (iand(ishft(c, -8), 255) - iand(ishft(HL_RGB(k), -8), 255))**2 + &
                (iand(c, 255) - iand(HL_RGB(k), 255))**2
            if (dist < bd) then
                bd = dist
                best = k
            end if
        end do
        name = HL_NAMES(best)
    end function nearest_highlight

    integer function pt_twips(points)
        character(*), intent(in) :: points
        pt_twips = nint(20 * real_of(points))
    end function pt_twips

    real function real_of(s)
        character(*), intent(in) :: s
        integer :: ios
        read (s, *, iostat=ios) real_of
        if (ios /= 0) real_of = 0
    end function real_of

    integer function set_or(v, default)
        integer, intent(in) :: v, default
        set_or = v
        if (v == UNSET) set_or = default
    end function set_or

end submodule ooxml_docx_editable
