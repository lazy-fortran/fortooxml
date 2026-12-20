module ooxml_omml
    !! Office Math (the m:oMath tree of ooxml_math) as a fortmath math list,
    !! the common model's form of equations: letters italic, characters
    !! with LaTeX's classes, Office's constructs as noads, Word's own
    !! choices marked for the layout (normal text as text runs, the elements
    !! of delimiters with separators inline, equation arrays aligned at
    !! their & marks).
    use fortstd, only: utf8_next
    use ooxml_math, only: math_t, M_ROW, M_TEXT, M_FRAC, M_SUP, M_SUB, M_SUBSUP, M_PRE, M_RAD, &
        M_DELIM, M_NARY, M_FUNC, M_ACC, M_BAR, M_GROUP, M_LIMLOW, M_LIMUPP, M_BOX, M_MATRIX, M_EQARR
    use fortmath_list, only: math_arena_t, new_noad, math_field_t, MATHLIST_NULL, FIELD_CHAR, FIELD_LIST, &
        FIELD_TEXT, NOAD_ORD, NOAD_OP, NOAD_FRAC, NOAD_RADICAL, NOAD_ACC, NOAD_OVER, NOAD_FENCE, &
        NOAD_MATRIX, NOAD_GLUE, NOAD_STYLE, MS_TEXT, MV_ITALIC, MV_UPRIGHT, MV_BOLD, MV_BOLDITALIC, &
        MV_CAL, MV_FRAK, MV_BB, MV_SANS, MV_MONO
    use fortmath_symbols, only: symbol_class
    implicit none
    private
    public :: omml_list

contains

    integer function omml_list(mt, root, a) result(head)
        !! The math list of equation `root` of tree mt, built in arena a.
        type(math_t), intent(in) :: mt
        integer, intent(in) :: root
        type(math_arena_t), intent(inout) :: a
        head = row(mt, a, root)
    end function omml_list


    recursive integer function row(mt, a, k) result(head)
        !! The noads of node k in a list: a row's children in turn, any other
        !! node as one or more noads.
        type(math_t), intent(in) :: mt
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: k
        integer :: tail, j
        head = MATHLIST_NULL
        tail = MATHLIST_NULL
        if (k < 1) return
        if (mt%nodes(k)%kind == M_ROW) then
            do j = 1, size(mt%nodes(k)%kids)
                call node(mt, a, mt%nodes(k)%kids(j), head, tail)
            end do
        else
            call node(mt, a, k, head, tail)
        end if
    end function row

    recursive subroutine node(mt, a, k, head, tail)
        !! The noads of node k appended to the list head..tail. Lists are
        !! built before a noad refers to them: building grows the arena.
        type(math_t), intent(in) :: mt
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: k
        integer, intent(inout) :: head, tail
        integer :: id, j, body, sep, r1, r2, r3, g
        associate (n => mt%nodes(k))
            select case (n%kind)
            case (M_ROW)
                do j = 1, size(n%kids)
                    call node(mt, a, n%kids(j), head, tail)
                end do
            case (M_TEXT)
                call text(a, n%text, n%plain, n%bold, n%normal, trim(n%script), head, tail)
            case (M_FRAC)
                r1 = row(mt, a, n%kids(1))
                r2 = row(mt, a, n%kids(2))
                if (n%linear) then
                    g = group(a, r1)
                    call append(a, head, tail, g)
                    g = char_noad(a, 47, MV_UPRIGHT)
                    call append(a, head, tail, g)
                    g = group(a, r2)
                    call append(a, head, tail, g)
                else
                    id = new_noad(a)
                    a%noads(id)%kind = NOAD_FRAC
                    a%noads(id)%num_id = r1
                    a%noads(id)%den_id = r2
                    a%noads(id)%fraction_rule = .not. n%no_bar
                    a%noads(id)%skewed = n%skewed
                    call append(a, head, tail, id)
                end if
            case (M_SUP, M_SUB, M_SUBSUP)
                id = base(mt, a, n%kids(1))
                r2 = row(mt, a, n%kids(2))
                r3 = MATHLIST_NULL
                if (n%kind == M_SUBSUP) r3 = row(mt, a, n%kids(3))
                if (n%kind == M_SUP) then
                    a%noads(id)%sup = list_field(r2)
                else
                    a%noads(id)%sub = list_field(r2)
                    if (n%kind == M_SUBSUP) a%noads(id)%sup = list_field(r3)
                end if
                call append(a, head, tail, id)
            case (M_PRE)
                ! scripts before the base: on an empty nucleus
                r1 = row(mt, a, n%kids(1))
                r2 = row(mt, a, n%kids(2))
                r3 = row(mt, a, n%kids(3))
                id = new_noad(a)
                a%noads(id)%nucleus = list_field(MATHLIST_NULL)
                a%noads(id)%sub = list_field(r2)
                a%noads(id)%sup = list_field(r3)
                call append(a, head, tail, id)
                g = group(a, r1)
                call append(a, head, tail, g)
            case (M_RAD)
                r1 = row(mt, a, n%kids(1))
                r2 = MATHLIST_NULL
                if (.not. n%hide) r2 = row(mt, a, n%kids(2))
                id = new_noad(a)
                a%noads(id)%kind = NOAD_RADICAL
                a%noads(id)%body_id = r1
                a%noads(id)%index_id = r2
                call append(a, head, tail, id)
            case (M_DELIM)
                body = MATHLIST_NULL
                sep = MATHLIST_NULL
                if (size(n%kids) > 1) then
                    ! elements between separators are inline math (Word)
                    g = new_noad(a)
                    a%noads(g)%kind = NOAD_STYLE
                    a%noads(g)%style = MS_TEXT
                    call append(a, body, sep, g)
                end if
                do j = 1, size(n%kids)
                    if (j > 1 .and. len_trim(n%sep) > 0) then
                        g = char_noad(a, first_cp(trim(n%sep)), MV_UPRIGHT)
                        call append(a, body, sep, g)
                    end if
                    r1 = row(mt, a, n%kids(j))
                    g = group(a, r1)
                    call append(a, body, sep, g)
                end do
                id = new_noad(a)
                a%noads(id)%kind = NOAD_FENCE
                a%noads(id)%body_id = body
                a%noads(id)%left_delim_cp = first_cp(trim(n%beg))
                a%noads(id)%right_delim_cp = first_cp(trim(n%end))
                call append(a, head, tail, id)
            case (M_NARY)
                r1 = row(mt, a, n%kids(1))
                r2 = MATHLIST_NULL
                r3 = MATHLIST_NULL
                if (.not. n%hide) then
                    if (.not. empty(mt, n%kids(2))) r2 = row(mt, a, n%kids(2))
                    if (.not. empty(mt, n%kids(3))) r3 = row(mt, a, n%kids(3))
                end if
                id = new_noad(a)
                a%noads(id)%kind = NOAD_OP
                a%noads(id)%atom_class = NOAD_OP
                a%noads(id)%nucleus = math_field_t(kind=FIELD_CHAR, codepoint=first_cp(n%text), &
                    variant=MV_UPRIGHT)
                a%noads(id)%limits = n%below
                if (r2 /= MATHLIST_NULL) a%noads(id)%sub = list_field(r2)
                if (r3 /= MATHLIST_NULL) a%noads(id)%sup = list_field(r3)
                call append(a, head, tail, id)
                g = group(a, r1)
                call append(a, head, tail, g)
            case (M_FUNC)
                ! the function name an operator, so a thin space follows it
                r1 = row(mt, a, n%kids(1))
                r2 = row(mt, a, n%kids(2))
                id = group(a, r1)
                a%noads(id)%kind = NOAD_OP
                a%noads(id)%atom_class = NOAD_OP
                call append(a, head, tail, id)
                g = group(a, r2)
                call append(a, head, tail, g)
            case (M_ACC)
                r1 = row(mt, a, n%kids(1))
                id = new_noad(a)
                a%noads(id)%kind = NOAD_ACC
                a%noads(id)%body_id = r1
                a%noads(id)%accent_cp = first_cp(n%text)
                call append(a, head, tail, id)
            case (M_BAR, M_GROUP)
                r1 = row(mt, a, n%kids(1))
                id = new_noad(a)
                a%noads(id)%kind = NOAD_OVER
                a%noads(id)%body_id = r1
                if (n%kind == M_BAR) then
                    a%noads(id)%accent_cp = merge(-2, -1, n%below)
                else
                    a%noads(id)%accent_cp = first_cp(n%text)
                    a%noads(id)%below = n%below
                end if
                call append(a, head, tail, id)
            case (M_LIMLOW, M_LIMUPP)
                r1 = row(mt, a, n%kids(1))
                r2 = row(mt, a, n%kids(2))
                id = group(a, r1)
                a%noads(id)%stack = .true.
                if (n%kind == M_LIMLOW) then
                    a%noads(id)%sub = list_field(r2)
                else
                    a%noads(id)%sup = list_field(r2)
                end if
                call append(a, head, tail, id)
            case (M_BOX)
                r1 = row(mt, a, n%kids(1))
                g = group(a, r1)
                call append(a, head, tail, g)
            case (M_MATRIX)
                block
                    integer, allocatable :: cells(:)
                    allocate (cells(max(1, n%rows) * max(1, n%cols)))
                    cells = MATHLIST_NULL
                    do j = 1, min(size(n%kids), size(cells))
                        cells(j) = row(mt, a, n%kids(j))
                    end do
                    id = new_noad(a)
                    a%noads(id)%kind = NOAD_MATRIX
                    a%noads(id)%matrix_nrows = max(1, n%rows)
                    a%noads(id)%matrix_ncols = max(1, n%cols)
                    call move_alloc(cells, a%noads(id)%matrix_cells)
                end block
                call append(a, head, tail, id)
            case (M_EQARR)
                call equation_array(mt, a, n%kids, id)
                call append(a, head, tail, id)
            end select
        end associate
    end subroutine node

    recursive subroutine equation_array(mt, a, rows, id)
        !! Rows aligned at their & marks: the pieces between marks are
        !! columns, right and left aligned in turn.
        type(math_t), intent(in) :: mt
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: rows(:)
        integer, intent(out) :: id
        integer, allocatable :: heads(:), cells(:, :)
        integer :: nr, nc, i, j, cur, nxt, c, g
        logical :: marked
        nr = max(1, size(rows))
        allocate (heads(nr))
        heads = MATHLIST_NULL
        nc = 1
        marked = .false.
        do i = 1, size(rows)
            heads(i) = row(mt, a, rows(i))
            c = 1
            cur = heads(i)
            do while (cur /= MATHLIST_NULL)
                if (a%noads(cur)%kind == NOAD_GLUE) c = c + 1
                cur = a%noads(cur)%next
            end do
            nc = max(nc, c)
        end do
        marked = nc > 1
        allocate (cells(nc, nr))
        cells = MATHLIST_NULL
        do i = 1, size(rows)
            ! cut the row's list at its marks
            c = 1
            cur = heads(i)
            cells(1, i) = cur
            j = MATHLIST_NULL
            do while (cur /= MATHLIST_NULL)
                nxt = a%noads(cur)%next
                if (a%noads(cur)%kind == NOAD_GLUE) then
                    if (j /= MATHLIST_NULL) then
                        a%noads(j)%next = MATHLIST_NULL
                    else
                        cells(c, i) = MATHLIST_NULL
                    end if
                    c = c + 1
                    ! an empty atom before the piece, so a relation after a
                    ! mark keeps its space (TeX's {}= in align)
                    g = new_noad(a)
                    a%noads(g)%nucleus = list_field(MATHLIST_NULL)
                    a%noads(g)%next = nxt
                    cells(c, i) = g
                    j = MATHLIST_NULL
                else
                    j = cur
                end if
                cur = nxt
            end do
        end do
        id = new_noad(a)
        a%noads(id)%kind = NOAD_MATRIX
        a%noads(id)%matrix_nrows = nr
        a%noads(id)%matrix_ncols = nc
        a%noads(id)%matrix_align = marked
        a%noads(id)%matrix_cells = reshape(cells, [nr * nc])
    end subroutine equation_array

    recursive integer function base(mt, a, k) result(id)
        !! The nucleus for scripts: a single character's own noad (so its
        !! italic correction and cut-ins count), else the row as a group.
        type(math_t), intent(in) :: mt
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: k
        integer :: head
        head = row(mt, a, k)
        if (head /= MATHLIST_NULL) then
            if (a%noads(head)%next == MATHLIST_NULL .and. a%noads(head)%kind == NOAD_ORD .and. &
                a%noads(head)%nucleus%kind == FIELD_CHAR .and. &
                a%noads(head)%sup%kind == 0 .and. a%noads(head)%sub%kind == 0) then
                id = head
                return
            end if
        end if
        id = group(a, head)
    end function base

    logical function empty(mt, k)
        type(math_t), intent(in) :: mt
        integer, intent(in) :: k
        empty = .true.
        if (k < 1) return
        if (mt%nodes(k)%kind /= M_ROW) then
            empty = .false.
        else
            empty = size(mt%nodes(k)%kids) == 0
        end if
    end function empty

    subroutine text(a, s, plain, bold, normal, script, head, tail)
        !! A math run: one noad per character, letters italic unless plain or
        !! in another alphabet, each with the class of its character; spaces
        !! count only in normal text.
        type(math_arena_t), intent(inout) :: a
        character(*), intent(in) :: s, script
        logical, intent(in) :: plain, bold, normal
        integer, intent(inout) :: head, tail
        integer :: pos, cp, variant, id
        if (normal) then
            ! normal text: one run in the text font, spaces and all
            if (len(s) == 0) return
            id = new_noad(a)
            a%noads(id)%nucleus%kind = FIELD_TEXT
            a%noads(id)%nucleus%text = s
            a%noads(id)%nucleus%variant = MV_UPRIGHT
            a%noads(id)%text_run = .true.
            call append(a, head, tail, id)
            return
        end if
        pos = 1
        do while (pos <= len(s))
            call utf8_next(s, pos, cp)
            if (cp == 32 .and. .not. normal) cycle
            if (cp == 38) then
                ! an alignment mark of an equation array
                id = new_noad(a)
                a%noads(id)%kind = NOAD_GLUE
                call append(a, head, tail, id)
                cycle
            end if
            variant = MV_UPRIGHT
            if (letter(cp)) then
                if (plain) then
                    variant = merge(MV_BOLD, MV_UPRIGHT, bold)
                else
                    variant = merge(MV_BOLDITALIC, MV_ITALIC, bold)
                end if
            else if (bold) then
                variant = MV_BOLD
            end if
            if (letter(cp) .or. (cp >= 48 .and. cp <= 57)) then
                select case (script)
                case ("script"); variant = MV_CAL
                case ("fraktur"); variant = MV_FRAK
                case ("double-struck"); variant = MV_BB
                case ("sans-serif"); variant = MV_SANS
                case ("monospace"); variant = MV_MONO
                end select
            end if
            id = char_noad(a, cp, variant)
            a%noads(id)%kind = max(0, min(7, symbol_class(cp) - 1))
            a%noads(id)%atom_class = a%noads(id)%kind
            call append(a, head, tail, id)
        end do
    end subroutine text

    pure logical function letter(cp)
        integer, intent(in) :: cp
        letter = (cp >= 65 .and. cp <= 90) .or. (cp >= 97 .and. cp <= 122) .or. &
            (cp >= int(z'391') .and. cp <= int(z'3C9'))
    end function letter

    integer function char_noad(a, cp, variant) result(id)
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: cp, variant
        id = new_noad(a)
        a%noads(id)%nucleus = math_field_t(kind=FIELD_CHAR, codepoint=cp, variant=variant)
    end function char_noad

    integer function group(a, head) result(id)
        !! An ordinary noad holding a list.
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: head
        id = new_noad(a)
        a%noads(id)%nucleus = list_field(head)
    end function group

    type(math_field_t) function list_field(head) result(f)
        integer, intent(in) :: head
        f = math_field_t(kind=FIELD_LIST, list_id=head)
    end function list_field

    subroutine append(a, head, tail, id)
        type(math_arena_t), intent(inout) :: a
        integer, intent(inout) :: head, tail
        integer, intent(in) :: id
        if (id == MATHLIST_NULL) return
        if (head == MATHLIST_NULL) then
            head = id
        else
            a%noads(tail)%next = id
        end if
        tail = id
        do while (a%noads(tail)%next /= MATHLIST_NULL)
            tail = a%noads(tail)%next
        end do
    end subroutine append

    integer function first_cp(s) result(cp)
        !! The first character of s, 0 for an empty string (no delimiter).
        character(*), intent(in) :: s
        integer :: pos
        cp = 0
        if (len(s) == 0) return
        pos = 1
        call utf8_next(s, pos, cp)
    end function first_cp

end module ooxml_omml
