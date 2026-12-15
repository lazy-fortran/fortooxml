module ooxml_xml
    !! XML documents kept as their original bytes plus a node tree of byte
    !! spans, so reading changes nothing and an edit replaces exactly the
    !! bytes it means to change. Elements resolve their namespace by the
    !! `xmlns` declarations in scope, so `w:p` matches under any prefix.
    use fortstd, only: builder_t, str_map_t, utf8_encode, status_t, status_fail, STD_ERR_FORMAT
    use iso_fortran_env, only: int64
    implicit none
    private

    integer, parameter, public :: XML_ELEMENT = 1, XML_TEXT = 2, XML_CDATA = 3, XML_OTHER = 4

    type, public :: xml_node_t
        integer :: kind = 0, parent = 0, first = 0, last = 0, next = 0
        ! Element: qualified name, start tag, end tag (equal to the start tag
        ! when empty), attributes `attr_first:attr_first + attr_count - 1`,
        ! namespace number (0 for none). Text and CDATA: the content.
        integer :: name_lo = 0, name_hi = -1, open_lo = 0, open_hi = -1
        integer :: close_lo = 0, close_hi = -1, attr_first = 0, attr_count = 0
        integer :: ns = 0, local_lo = 0
    end type xml_node_t

    type, public :: xml_attr_t
        integer :: name_lo = 0, name_hi = -1, value_lo = 0, value_hi = -1
    end type xml_attr_t

    type, public :: xml_doc_t
        character(len=:), allocatable :: text
        type(xml_node_t), allocatable :: nodes(:)
        type(xml_attr_t), allocatable :: attrs(:)
        integer :: n = 0, na = 0, root = 0
        ! Namespace URIs by number.
        type(str_map_t) :: ns_ids
        character(len=256), allocatable :: ns_uri(:)
        integer :: n_ns = 0
    end type xml_doc_t

    type, public :: xml_patch_t
        !! Bytes `lo:hi` of the original replaced by `text` (`hi = lo - 1` inserts).
        integer :: lo = 0, hi = -1
        character(len=:), allocatable :: text
    end type xml_patch_t

    public :: xml_parse, xml_name, xml_local, xml_is, xml_attr, xml_has_attr, xml_content
    public :: xml_child, xml_next, xml_serialize, xml_escape, xml_ns_number, xml_decode

contains

    subroutine xml_parse(text, doc, st)
        !! The tree of `text`; a well-formedness defect gives a status with its
        !! byte position.
        character(*), intent(in) :: text
        type(xml_doc_t), intent(out) :: doc
        type(status_t), intent(out) :: st
        integer :: k, e, cur, node
        doc%text = text
        allocate (doc%nodes(max(64, len(text) / 16)), doc%attrs(max(64, len(text) / 16)))
        allocate (doc%ns_uri(8))
        cur = 0
        k = 1
        if (len(text) >= 3) then
            if (text(1:3) == achar(239) // achar(187) // achar(191)) k = 4
        end if
        do while (k <= len(text))
            if (text(k:k) /= '<') then
                e = index(text(k:), '<')
                if (e == 0) then
                    e = len(text)
                else
                    e = k + e - 2
                end if
                if (cur > 0) then
                    node = add(doc, XML_TEXT, cur)
                    doc%nodes(node)%open_lo = k
                    doc%nodes(node)%open_hi = e
                else if (len_trim(text(k:e)) > 0 .and. .not. blank(text(k:e))) then
                    st = fail_at(k, "text outside the root element")
                    return
                end if
                k = e + 1
            else if (starts(text, k, '<?')) then
                e = find(text, k, '?>')
                if (e == 0) then
                    st = fail_at(k, "unterminated processing instruction")
                    return
                end if
                if (cur > 0) call other(doc, cur, k, e + 1)
                k = e + 2
            else if (starts(text, k, '<!--')) then
                e = find(text, k + 4, '-->')
                if (e == 0) then
                    st = fail_at(k, "unterminated comment")
                    return
                end if
                if (cur > 0) call other(doc, cur, k, e + 2)
                k = e + 3
            else if (starts(text, k, '<![CDATA[')) then
                e = find(text, k + 9, ']]>')
                if (e == 0 .or. cur == 0) then
                    st = fail_at(k, "bad CDATA section")
                    return
                end if
                node = add(doc, XML_CDATA, cur)
                doc%nodes(node)%open_lo = k + 9
                doc%nodes(node)%open_hi = e - 1
                k = e + 3
            else if (starts(text, k, '<!')) then
                e = find(text, k, '>')
                if (e == 0) then
                    st = fail_at(k, "unterminated declaration")
                    return
                end if
                k = e + 1
            else if (starts(text, k, '</')) then
                e = find(text, k, '>')
                if (e == 0 .or. cur == 0) then
                    st = fail_at(k, "unexpected end tag")
                    return
                end if
                associate (c => doc%nodes(cur))
                    if (trim(text(k + 2:e - 1)) /= text(c%name_lo:c%name_hi)) then
                        st = fail_at(k, "end tag does not match " // text(c%name_lo:c%name_hi))
                        return
                    end if
                    c%close_lo = k
                    c%close_hi = e
                end associate
                cur = doc%nodes(cur)%parent
                k = e + 1
            else
                call start_tag(doc, k, cur, st)
                if (.not. st%ok()) return
            end if
        end do
        if (cur /= 0) then
            st = fail_at(len(text), "unclosed element " // &
                text(doc%nodes(cur)%name_lo:doc%nodes(cur)%name_hi))
            return
        end if
        if (doc%root == 0) then
            st = fail_at(1, "no root element")
            return
        end if
        call resolve_namespaces(doc)
    end subroutine xml_parse

    subroutine start_tag(doc, k, cur, st)
        !! The element whose start tag begins at `k`; becomes current unless empty.
        type(xml_doc_t), intent(inout) :: doc
        integer, intent(inout) :: k, cur
        type(status_t), intent(inout) :: st
        integer :: p, q, node, a
        character :: quote
        node = add(doc, XML_ELEMENT, cur)
        if (cur == 0) then
            if (doc%root /= 0) then
                st = fail_at(k, "second root element")
                return
            end if
            doc%root = node
        end if
        p = k + 1
        q = p
        do while (q <= len(doc%text))
            if (is_space(doc%text(q:q)) .or. doc%text(q:q) == '>' .or. doc%text(q:q) == '/') exit
            q = q + 1
        end do
        doc%nodes(node)%name_lo = p
        doc%nodes(node)%name_hi = q - 1
        doc%nodes(node)%attr_first = doc%na + 1
        p = q
        do
            do while (p <= len(doc%text))
                if (.not. is_space(doc%text(p:p))) exit
                p = p + 1
            end do
            if (p > len(doc%text)) then
                st = fail_at(k, "unterminated start tag")
                return
            end if
            if (doc%text(p:p) == '>') then
                doc%nodes(node)%open_lo = k
                doc%nodes(node)%open_hi = p
                cur = node
                k = p + 1
                return
            end if
            if (starts(doc%text, p, '/>')) then
                doc%nodes(node)%open_lo = k
                doc%nodes(node)%open_hi = p + 1
                doc%nodes(node)%close_lo = k
                doc%nodes(node)%close_hi = p + 1
                k = p + 2
                return
            end if
            q = p
            do while (q <= len(doc%text))
                if (doc%text(q:q) == '=' .or. is_space(doc%text(q:q))) exit
                q = q + 1
            end do
            a = add_attr(doc)
            doc%attrs(a)%name_lo = p
            doc%attrs(a)%name_hi = q - 1
            p = index(doc%text(q:), '=')
            if (p == 0) then
                st = fail_at(q, "attribute without value")
                return
            end if
            p = q + p
            do while (p <= len(doc%text))
                if (.not. is_space(doc%text(p:p))) exit
                p = p + 1
            end do
            quote = doc%text(p:p)
            if (quote /= '"' .and. quote /= "'") then
                st = fail_at(p, "unquoted attribute value")
                return
            end if
            q = index(doc%text(p + 1:), quote)
            if (q == 0) then
                st = fail_at(p, "unterminated attribute value")
                return
            end if
            doc%attrs(a)%value_lo = p + 1
            doc%attrs(a)%value_hi = p + q - 1
            doc%nodes(node)%attr_count = doc%nodes(node)%attr_count + 1
            p = p + q + 1
        end do
    end subroutine start_tag

    subroutine other(doc, cur, lo, hi)
        type(xml_doc_t), intent(inout) :: doc
        integer, intent(in) :: cur, lo, hi
        integer :: node
        node = add(doc, XML_OTHER, cur)
        doc%nodes(node)%open_lo = lo
        doc%nodes(node)%open_hi = hi
    end subroutine other

    integer function add(doc, kind, parent) result(node)
        type(xml_doc_t), intent(inout) :: doc
        integer, intent(in) :: kind, parent
        type(xml_node_t), allocatable :: grown(:)
        if (doc%n == size(doc%nodes)) then
            allocate (grown(2 * doc%n))
            grown(1:doc%n) = doc%nodes(1:doc%n)
            call move_alloc(grown, doc%nodes)
        end if
        doc%n = doc%n + 1
        node = doc%n
        doc%nodes(node) = xml_node_t(kind=kind, parent=parent)
        if (parent > 0) then
            if (doc%nodes(parent)%last > 0) then
                doc%nodes(doc%nodes(parent)%last)%next = node
            else
                doc%nodes(parent)%first = node
            end if
            doc%nodes(parent)%last = node
        end if
    end function add

    integer function add_attr(doc) result(a)
        type(xml_doc_t), intent(inout) :: doc
        type(xml_attr_t), allocatable :: grown(:)
        if (doc%na == size(doc%attrs)) then
            allocate (grown(2 * doc%na))
            grown(1:doc%na) = doc%attrs(1:doc%na)
            call move_alloc(grown, doc%attrs)
        end if
        doc%na = doc%na + 1
        a = doc%na
    end function add_attr

    subroutine resolve_namespaces(doc)
        !! Namespace numbers of all elements, from the declarations in scope.
        type(xml_doc_t), intent(inout) :: doc
        character(len=:), allocatable :: prefix, aname
        integer :: k, a, colon, anc, uri
        do k = 1, doc%n
            if (doc%nodes(k)%kind /= XML_ELEMENT) cycle
            associate (nd => doc%nodes(k))
                colon = index(doc%text(nd%name_lo:nd%name_hi), ':')
                if (colon > 0) then
                    prefix = doc%text(nd%name_lo:nd%name_lo + colon - 2)
                    nd%local_lo = nd%name_lo + colon
                else
                    prefix = ""
                    nd%local_lo = nd%name_lo
                end if
            end associate
            uri = 0
            anc = k
            do while (anc > 0 .and. uri == 0)
                do a = doc%nodes(anc)%attr_first, doc%nodes(anc)%attr_first + &
                    doc%nodes(anc)%attr_count - 1
                    aname = doc%text(doc%attrs(a)%name_lo:doc%attrs(a)%name_hi)
                    if ((len(prefix) == 0 .and. aname == "xmlns") .or. &
                        (len(prefix) > 0 .and. aname == "xmlns:" // prefix)) then
                        uri = ns_number(doc, doc%text(doc%attrs(a)%value_lo:doc%attrs(a)%value_hi))
                        exit
                    end if
                end do
                anc = doc%nodes(anc)%parent
            end do
            doc%nodes(k)%ns = uri
        end do
    end subroutine resolve_namespaces

    integer function ns_number(doc, uri) result(id)
        type(xml_doc_t), intent(inout) :: doc
        character(*), intent(in) :: uri
        integer(int64) :: v
        character(len=256), allocatable :: grown(:)
        if (doc%ns_ids%get(uri, v)) then
            id = int(v)
            return
        end if
        if (doc%n_ns == size(doc%ns_uri)) then
            allocate (grown(2 * doc%n_ns))
            grown(1:doc%n_ns) = doc%ns_uri(1:doc%n_ns)
            call move_alloc(grown, doc%ns_uri)
        end if
        doc%n_ns = doc%n_ns + 1
        id = doc%n_ns
        doc%ns_uri(id) = uri
        call doc%ns_ids%set(uri, int(id, int64))
    end function ns_number

    integer function xml_ns_number(doc, uri) result(id)
        !! Number of a namespace URI in this document, 0 if it does not occur.
        type(xml_doc_t), intent(in) :: doc
        character(*), intent(in) :: uri
        integer(int64) :: v
        id = 0
        if (doc%ns_ids%get(uri, v)) id = int(v)
    end function xml_ns_number

    function xml_name(doc, node) result(s)
        type(xml_doc_t), intent(in) :: doc
        integer, intent(in) :: node
        character(len=:), allocatable :: s
        s = doc%text(doc%nodes(node)%name_lo:doc%nodes(node)%name_hi)
    end function xml_name

    function xml_local(doc, node) result(s)
        type(xml_doc_t), intent(in) :: doc
        integer, intent(in) :: node
        character(len=:), allocatable :: s
        s = doc%text(doc%nodes(node)%local_lo:doc%nodes(node)%name_hi)
    end function xml_local

    logical function xml_is(doc, node, ns, local)
        !! Element `node` has namespace number `ns` and local name `local`.
        type(xml_doc_t), intent(in) :: doc
        integer, intent(in) :: node, ns
        character(*), intent(in) :: local
        xml_is = .false.
        if (node <= 0) return
        if (doc%nodes(node)%kind /= XML_ELEMENT) return
        if (doc%nodes(node)%ns /= ns) return
        associate (nd => doc%nodes(node))
            xml_is = doc%text(nd%local_lo:nd%name_hi) == local
        end associate
    end function xml_is

    integer function attr_index(doc, node, qname) result(a)
        !! The attribute of `node` named `qname` (or with that local name
        !! after any prefix when `qname` has none), 0 if absent.
        type(xml_doc_t), intent(in) :: doc
        integer, intent(in) :: node
        character(*), intent(in) :: qname
        integer :: colon
        do a = doc%nodes(node)%attr_first, doc%nodes(node)%attr_first + doc%nodes(node)%attr_count - 1
            associate (at => doc%attrs(a))
                if (doc%text(at%name_lo:at%name_hi) == qname) return
                colon = index(doc%text(at%name_lo:at%name_hi), ':')
                if (colon > 0 .and. index(qname, ':') == 0) then
                    if (doc%text(at%name_lo + colon:at%name_hi) == qname) return
                end if
            end associate
        end do
        a = 0
    end function attr_index

    logical function xml_has_attr(doc, node, qname)
        type(xml_doc_t), intent(in) :: doc
        integer, intent(in) :: node
        character(*), intent(in) :: qname
        xml_has_attr = attr_index(doc, node, qname) > 0
    end function xml_has_attr

    function xml_attr(doc, node, qname, default) result(v)
        !! Decoded value of an attribute; `default` (or "") when absent.
        type(xml_doc_t), intent(in) :: doc
        integer, intent(in) :: node
        character(*), intent(in) :: qname
        character(*), intent(in), optional :: default
        character(len=:), allocatable :: v
        integer :: a
        a = attr_index(doc, node, qname)
        if (a > 0) then
            v = xml_decode(doc%text(doc%attrs(a)%value_lo:doc%attrs(a)%value_hi))
        else if (present(default)) then
            v = default
        else
            v = ""
        end if
    end function xml_attr

    function xml_content(doc, node) result(s)
        !! Decoded character data of a node and its descendants.
        type(xml_doc_t), intent(in) :: doc
        integer, intent(in) :: node
        character(len=:), allocatable :: s
        type(builder_t) :: b
        call gather(node)
        s = b%str()
    contains
        recursive subroutine gather(m)
            integer, intent(in) :: m
            integer :: c
            select case (doc%nodes(m)%kind)
            case (XML_TEXT)
                call b%add(xml_decode(doc%text(doc%nodes(m)%open_lo:doc%nodes(m)%open_hi)))
            case (XML_CDATA)
                call b%add(doc%text(doc%nodes(m)%open_lo:doc%nodes(m)%open_hi))
            case (XML_ELEMENT)
                c = doc%nodes(m)%first
                do while (c > 0)
                    call gather(c)
                    c = doc%nodes(c)%next
                end do
            end select
        end subroutine gather
    end function xml_content

    integer function xml_child(doc, node, ns, local) result(c)
        !! First child element with that namespace and local name, 0 if none.
        type(xml_doc_t), intent(in) :: doc
        integer, intent(in) :: node, ns
        character(*), intent(in) :: local
        c = 0
        if (node <= 0) return
        c = doc%nodes(node)%first
        do while (c > 0)
            if (xml_is(doc, c, ns, local)) return
            c = doc%nodes(c)%next
        end do
    end function xml_child

    integer function xml_next(doc, node) result(c)
        !! The next sibling element (skipping text and comments), 0 if none.
        type(xml_doc_t), intent(in) :: doc
        integer, intent(in) :: node
        c = doc%nodes(node)%next
        do while (c > 0)
            if (doc%nodes(c)%kind == XML_ELEMENT) return
            c = doc%nodes(c)%next
        end do
    end function xml_next

    function xml_decode(raw) result(s)
        !! Character and entity references replaced (the five predefined ones
        !! and numeric references, written as UTF-8).
        character(*), intent(in) :: raw
        character(len=:), allocatable :: s, ref
        type(builder_t) :: b
        integer :: k, e, cp, ios
        if (index(raw, '&') == 0) then
            s = raw
            return
        end if
        k = 1
        do while (k <= len(raw))
            if (raw(k:k) /= '&') then
                e = index(raw(k:), '&')
                if (e == 0) then
                    call b%add(raw(k:))
                    exit
                end if
                call b%add(raw(k:k + e - 2))
                k = k + e - 1
                cycle
            end if
            e = index(raw(k:), ';')
            if (e == 0) then
                call b%add(raw(k:))
                exit
            end if
            ref = raw(k + 1:k + e - 2)
            select case (ref)
            case ('amp')
                call b%add('&')
            case ('lt')
                call b%add('<')
            case ('gt')
                call b%add('>')
            case ('quot')
                call b%add('"')
            case ('apos')
                call b%add("'")
            case default
                cp = -1
                if (len(ref) > 1) then
                    if (ref(1:2) == '#x' .or. ref(1:2) == '#X') then
                        read (ref(3:), '(z8)', iostat=ios) cp
                        if (ios /= 0) cp = -1
                    else if (ref(1:1) == '#') then
                        read (ref(2:), *, iostat=ios) cp
                        if (ios /= 0) cp = -1
                    end if
                end if
                if (cp >= 0) then
                    call b%add(utf8_encode(cp))
                else
                    call b%add(raw(k:k + e - 1))
                end if
            end select
            k = k + e
        end do
        s = b%str()
    end function xml_decode

    function xml_escape(s, attribute) result(t)
        !! Text for element content, or for an attribute value in double quotes.
        character(*), intent(in) :: s
        logical, intent(in), optional :: attribute
        character(len=:), allocatable :: t
        type(builder_t) :: b
        logical :: attr
        integer :: k
        attr = .false.
        if (present(attribute)) attr = attribute
        do k = 1, len(s)
            select case (s(k:k))
            case ('&')
                call b%add('&amp;')
            case ('<')
                call b%add('&lt;')
            case ('>')
                call b%add('&gt;')
            case ('"')
                if (attr) then
                    call b%add('&quot;')
                else
                    call b%add('"')
                end if
            case default
                call b%add(s(k:k))
            end select
        end do
        t = b%str()
    end function xml_escape

    function xml_serialize(doc, patches) result(s)
        !! The original bytes with the patches applied, which must not
        !! overlap. Without patches the original comes back unchanged.
        type(xml_doc_t), intent(in) :: doc
        type(xml_patch_t), intent(in), optional :: patches(:)
        character(len=:), allocatable :: s
        type(builder_t) :: b
        integer, allocatable :: order(:)
        integer :: k, j, pos, best
        logical, allocatable :: used(:)
        if (.not. present(patches)) then
            s = doc%text
            return
        end if
        allocate (order(size(patches)), used(size(patches)))
        used = .false.
        do k = 1, size(patches)
            best = 0
            do j = 1, size(patches)
                if (used(j)) cycle
                if (best == 0) then
                    best = j
                else if (patches(j)%lo < patches(best)%lo) then
                    best = j
                end if
            end do
            used(best) = .true.
            order(k) = best
        end do
        pos = 1
        do k = 1, size(order)
            associate (p => patches(order(k)))
                if (p%lo > pos) call b%add(doc%text(pos:p%lo - 1))
                call b%add(p%text)
                pos = max(pos, p%hi + 1)
            end associate
        end do
        if (pos <= len(doc%text)) call b%add(doc%text(pos:))
        s = b%str()
    end function xml_serialize

    pure logical function starts(s, k, prefix)
        character(*), intent(in) :: s, prefix
        integer, intent(in) :: k
        starts = .false.
        if (k + len(prefix) - 1 > len(s)) return
        starts = s(k:k + len(prefix) - 1) == prefix
    end function starts

    pure integer function find(s, k, what) result(at)
        !! Position of `what` at or after `k`, 0 if absent.
        character(*), intent(in) :: s, what
        integer, intent(in) :: k
        at = index(s(k:), what)
        if (at > 0) at = k + at - 1
    end function find

    pure logical function is_space(c)
        character, intent(in) :: c
        is_space = c == ' ' .or. c == achar(9) .or. c == achar(10) .or. c == achar(13)
    end function is_space

    pure logical function blank(s)
        character(*), intent(in) :: s
        integer :: k
        blank = .true.
        do k = 1, len(s)
            if (.not. is_space(s(k:k))) blank = .false.
        end do
    end function blank

    function fail_at(pos, message) result(st)
        integer, intent(in) :: pos
        character(*), intent(in) :: message
        type(status_t) :: st
        character(len=16) :: buf
        write (buf, '(i0)') pos
        st = status_fail(STD_ERR_FORMAT, "XML at byte " // trim(buf) // ": " // message)
    end function fail_at

end module ooxml_xml
