module ooxml_package
    !! Open Packaging Conventions (ECMA-376 Part 2): parts in a ZIP archive,
    !! their content types and the relationships between them. Saving copies
    !! every part that was not replaced byte for byte and adds new parts.
    use iso_fortran_env, only: int8
    use fortstd, only: status_t, status_fail, STD_ERR_FORMAT, STD_ERR_NOT_FOUND, bytes_to_str, &
        str_to_bytes, read_file, write_file
    use fortzip, only: zip_archive_t, zip_writer_t, zip_open, zip_read, zip_add, zip_copy, &
        zip_finish, ZIP_OK
    use ooxml_xml, only: xml_doc_t, xml_parse, xml_attr, xml_local, xml_next, XML_ELEMENT
    implicit none
    private

    character(*), parameter, public :: REL_OFFICE_DOCUMENT = &
        "http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument"
    character(*), parameter, public :: REL_STYLES = &
        "http://schemas.openxmlformats.org/officeDocument/2006/relationships/styles"
    character(*), parameter, public :: REL_SETTINGS = &
        "http://schemas.openxmlformats.org/officeDocument/2006/relationships/settings"
    character(*), parameter, public :: REL_NUMBERING = &
        "http://schemas.openxmlformats.org/officeDocument/2006/relationships/numbering"
    character(*), parameter, public :: REL_FONT_TABLE = &
        "http://schemas.openxmlformats.org/officeDocument/2006/relationships/fontTable"
    character(*), parameter, public :: REL_THEME = &
        "http://schemas.openxmlformats.org/officeDocument/2006/relationships/theme"
    character(*), parameter, public :: REL_IMAGE = &
        "http://schemas.openxmlformats.org/officeDocument/2006/relationships/image"
    character(*), parameter, public :: REL_HYPERLINK = &
        "http://schemas.openxmlformats.org/officeDocument/2006/relationships/hyperlink"
    character(*), parameter, public :: REL_HEADER = &
        "http://schemas.openxmlformats.org/officeDocument/2006/relationships/header"
    character(*), parameter, public :: REL_COMMENTS = &
        "http://schemas.openxmlformats.org/officeDocument/2006/relationships/comments"
    character(*), parameter, public :: REL_FOOTNOTES = &
        "http://schemas.openxmlformats.org/officeDocument/2006/relationships/footnotes"
    character(*), parameter, public :: REL_ENDNOTES = &
        "http://schemas.openxmlformats.org/officeDocument/2006/relationships/endnotes"
    character(*), parameter, public :: REL_FOOTER = &
        "http://schemas.openxmlformats.org/officeDocument/2006/relationships/footer"

    type, public :: rel_t
        character(len=:), allocatable :: id, type, target
        logical :: external = .false.
    end type rel_t

    type, public :: changed_t
        integer(int8), allocatable :: bytes(:)
    end type changed_t

    type, public :: package_t
        type(zip_archive_t) :: zip
        ! Parts replaced since opening, by name, with their new bytes.
        character(len=256), allocatable :: changed(:)
        type(changed_t), allocatable :: changed_data(:)
        integer :: n_changed = 0
    end type package_t

    public :: package_open, package_open_file, package_part, package_has, package_rels
    public :: package_main, package_content_type, package_replace, package_save, resolve_target
    public :: package_add_rel, package_add_default, package_add_override, rels_name

contains

    subroutine package_open(bytes, pkg, st)
        integer(int8), intent(in) :: bytes(:)
        type(package_t), intent(out) :: pkg
        type(status_t), intent(out) :: st
        integer :: zst
        call zip_open(bytes, pkg%zip, zst)
        if (zst /= ZIP_OK) then
            st = status_fail(STD_ERR_FORMAT, "not a ZIP package")
            return
        end if
        if (pkg%zip%find("[Content_Types].xml") == 0) &
            st = status_fail(STD_ERR_FORMAT, "no [Content_Types].xml: not an OOXML package")
        allocate (pkg%changed(0), pkg%changed_data(0))
    end subroutine package_open

    subroutine package_open_file(path, pkg, st)
        character(*), intent(in) :: path
        type(package_t), intent(out) :: pkg
        type(status_t), intent(out) :: st
        integer(int8), allocatable :: bytes(:)
        call read_file(path, bytes, st)
        if (.not. st%ok()) return
        call package_open(bytes, pkg, st)
    end subroutine package_open_file

    logical function package_has(pkg, name)
        type(package_t), intent(in) :: pkg
        character(*), intent(in) :: name
        integer :: k
        package_has = pkg%zip%find(strip_slash(name)) > 0
        do k = 1, pkg%n_changed
            if (pkg%changed(k) == strip_slash(name)) package_has = .true.
        end do
    end function package_has

    subroutine package_part(pkg, name, text, st)
        !! The bytes of part `name` (with or without a leading slash) as a string.
        type(package_t), intent(in) :: pkg
        character(*), intent(in) :: name
        character(len=:), allocatable, intent(out) :: text
        type(status_t), intent(out) :: st
        integer(int8), allocatable :: d(:)
        integer :: k, zst
        do k = 1, pkg%n_changed
            if (pkg%changed(k) == strip_slash(name)) then
                text = bytes_to_str(pkg%changed_data(k)%bytes)
                return
            end if
        end do
        k = pkg%zip%find(strip_slash(name))
        if (k == 0) then
            text = ""
            st = status_fail(STD_ERR_NOT_FOUND, "no part " // name)
            return
        end if
        call zip_read(pkg%zip, k, d, zst)
        if (zst /= ZIP_OK) then
            text = ""
            st = status_fail(STD_ERR_FORMAT, "part " // name // " is damaged")
            return
        end if
        text = bytes_to_str(d)
    end subroutine package_part

    function rels_name(part) result(name)
        !! `word/document.xml` -> `word/_rels/document.xml.rels`, "" -> `_rels/.rels`.
        character(*), intent(in) :: part
        character(len=:), allocatable :: name, p
        integer :: slash
        p = strip_slash(part)
        slash = index(p, '/', back=.true.)
        name = p(1:slash) // "_rels/" // p(slash + 1:) // ".rels"
    end function rels_name

    subroutine package_rels(pkg, part, rels, st)
        !! Relationships of `part` ("" for the package), targets resolved to
        !! part names unless external.
        type(package_t), intent(in) :: pkg
        character(*), intent(in) :: part
        type(rel_t), allocatable, intent(out) :: rels(:)
        type(status_t), intent(out) :: st
        type(xml_doc_t) :: doc
        character(len=:), allocatable :: text
        type(status_t) :: pst
        integer :: c, n
        allocate (rels(0))
        call package_part(pkg, rels_name(part), text, pst)
        if (.not. pst%ok()) return
        call xml_parse(text, doc, st)
        if (.not. st%ok()) return
        n = 0
        c = doc%nodes(doc%root)%first
        do while (c > 0)
            if (doc%nodes(c)%kind == XML_ELEMENT) then
                if (xml_local(doc, c) == "Relationship") n = n + 1
            end if
            c = doc%nodes(c)%next
        end do
        deallocate (rels)
        allocate (rels(n))
        n = 0
        c = doc%nodes(doc%root)%first
        do while (c > 0)
            if (doc%nodes(c)%kind == XML_ELEMENT) then
                if (xml_local(doc, c) == "Relationship") then
                    n = n + 1
                    rels(n)%id = xml_attr(doc, c, "Id")
                    rels(n)%type = xml_attr(doc, c, "Type")
                    rels(n)%external = xml_attr(doc, c, "TargetMode") == "External"
                    if (rels(n)%external) then
                        rels(n)%target = xml_attr(doc, c, "Target")
                    else
                        rels(n)%target = resolve_target(part, xml_attr(doc, c, "Target"))
                    end if
                end if
            end if
            c = doc%nodes(c)%next
        end do
    end subroutine package_rels

    function resolve_target(source, target) result(name)
        !! Part name of a relative target seen from `source`, `..` and `.` resolved.
        character(*), intent(in) :: source, target
        character(len=:), allocatable :: name, base, seg
        character(len=256) :: parts(64)
        integer :: n, k, slash
        if (len(target) > 0) then
            if (target(1:1) == '/') then
                name = strip_slash(target)
                return
            end if
        end if
        base = strip_slash(source)
        slash = index(base, '/', back=.true.)
        base = base(1:slash) // target
        n = 0
        k = 1
        do while (k <= len(base))
            slash = index(base(k:), '/')
            if (slash == 0) then
                seg = base(k:)
                k = len(base) + 1
            else
                seg = base(k:k + slash - 2)
                k = k + slash
            end if
            if (seg == "..") then
                n = max(0, n - 1)
            else if (seg /= "." .and. len(seg) > 0) then
                n = n + 1
                parts(n) = seg
            end if
        end do
        name = ""
        do k = 1, n
            if (k > 1) name = name // "/"
            name = name // trim(parts(k))
        end do
    end function resolve_target

    subroutine package_main(pkg, main, st)
        !! Part name of the main document (word/document.xml, xl/workbook.xml, ...).
        type(package_t), intent(in) :: pkg
        character(len=:), allocatable, intent(out) :: main
        type(status_t), intent(out) :: st
        type(rel_t), allocatable :: rels(:)
        integer :: k
        call package_rels(pkg, "", rels, st)
        main = ""
        if (.not. st%ok()) return
        do k = 1, size(rels)
            if (rels(k)%type == REL_OFFICE_DOCUMENT) then
                main = rels(k)%target
                return
            end if
        end do
        st = status_fail(STD_ERR_FORMAT, "the package names no main document")
    end subroutine package_main

    function package_content_type(pkg, name) result(ctype)
        !! Content type of a part: its Override, else the Default for its extension.
        type(package_t), intent(in) :: pkg
        character(*), intent(in) :: name
        character(len=:), allocatable :: ctype, text, ext
        type(xml_doc_t) :: doc
        type(status_t) :: st
        integer :: c, dot
        ctype = ""
        call package_part(pkg, "[Content_Types].xml", text, st)
        if (.not. st%ok()) return
        call xml_parse(text, doc, st)
        if (.not. st%ok()) return
        dot = index(name, '.', back=.true.)
        ext = ""
        if (dot > 0) ext = to_lower_ascii(name(dot + 1:))
        c = doc%nodes(doc%root)%first
        do while (c > 0)
            if (doc%nodes(c)%kind == XML_ELEMENT) then
                if (xml_local(doc, c) == "Override") then
                    if (strip_slash(xml_attr(doc, c, "PartName")) == strip_slash(name)) then
                        ctype = xml_attr(doc, c, "ContentType")
                        return
                    end if
                else if (xml_local(doc, c) == "Default" .and. len(ctype) == 0) then
                    if (to_lower_ascii(xml_attr(doc, c, "Extension")) == ext) &
                        ctype = xml_attr(doc, c, "ContentType")
                end if
            end if
            c = xml_next(doc, c)
        end do
    end function package_content_type

    subroutine package_replace(pkg, name, text)
        !! New content for part `name`, written by the next save.
        type(package_t), intent(inout) :: pkg
        character(*), intent(in) :: name
        character(*), intent(in) :: text
        character(len=256), allocatable :: names(:)
        type(changed_t), allocatable :: datas(:)
        integer :: k
        do k = 1, pkg%n_changed
            if (pkg%changed(k) == strip_slash(name)) then
                pkg%changed_data(k)%bytes = str_to_bytes(text)
                return
            end if
        end do
        allocate (names(pkg%n_changed + 1), datas(pkg%n_changed + 1))
        names(1:pkg%n_changed) = pkg%changed(1:pkg%n_changed)
        datas(1:pkg%n_changed) = pkg%changed_data(1:pkg%n_changed)
        pkg%n_changed = pkg%n_changed + 1
        names(pkg%n_changed) = strip_slash(name)
        datas(pkg%n_changed)%bytes = str_to_bytes(text)
        call move_alloc(names, pkg%changed)
        call move_alloc(datas, pkg%changed_data)
    end subroutine package_replace

    subroutine package_save(pkg, path, st)
        !! The package with replaced parts deflated anew and every other part
        !! copied unchanged.
        type(package_t), intent(in) :: pkg
        character(*), intent(in) :: path
        type(status_t), intent(out) :: st
        type(zip_writer_t) :: w
        integer(int8), allocatable :: bytes(:)
        integer :: k, j, zst
        logical :: replaced
        do k = 1, pkg%zip%n
            replaced = .false.
            do j = 1, pkg%n_changed
                if (pkg%changed(j) == pkg%zip%entries(k)%name) then
                    call zip_add(w, pkg%zip%entries(k)%name, pkg%changed_data(j)%bytes)
                    replaced = .true.
                end if
            end do
            if (.not. replaced) then
                call zip_copy(w, pkg%zip, k, zst)
                if (zst /= ZIP_OK) then
                    st = status_fail(STD_ERR_FORMAT, "cannot copy " // pkg%zip%entries(k)%name)
                    return
                end if
            end if
        end do
        ! parts added since opening
        do j = 1, pkg%n_changed
            if (pkg%zip%find(trim(pkg%changed(j))) == 0) &
                call zip_add(w, trim(pkg%changed(j)), pkg%changed_data(j)%bytes)
        end do
        call zip_finish(w, bytes, pkg%zip%comment)
        call write_file(path, bytes, st)
    end subroutine package_save

    subroutine package_add_rel(pkg, part, rtype, target, id)
        !! A relationship of `part` of type `rtype` to `target` (relative to
        !! the part's folder), with a new id.
        type(package_t), intent(inout) :: pkg
        character(*), intent(in) :: part, rtype, target
        character(len=:), allocatable, intent(out) :: id
        character(len=:), allocatable :: text
        type(status_t) :: st
        type(rel_t), allocatable :: rels(:)
        integer :: n, k, at
        character(len=12) :: num
        call package_rels(pkg, part, rels, st)
        n = size(rels)
        do
            n = n + 1
            write (num, '(i0)') n
            id = "rId" // trim(num)
            if (.not. any([(rels(k)%id == id, k = 1, size(rels))])) exit
        end do
        call package_part(pkg, rels_name(part), text, st)
        if (.not. st%ok()) text = '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>' // &
            '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">' // &
            '</Relationships>'
        at = index(text, "</Relationships>", back=.true.)
        if (at == 0) return
        text = text(1:at - 1) // '<Relationship Id="' // id // '" Type="' // rtype // '" Target="' // &
            target // '"/>' // text(at:)
        call package_replace(pkg, rels_name(part), text)
    end subroutine package_add_rel

    subroutine package_add_override(pkg, name, ctype)
        !! An Override content type for part `name`, unless the package has one.
        type(package_t), intent(inout) :: pkg
        character(*), intent(in) :: name, ctype
        character(len=:), allocatable :: text
        type(status_t) :: st
        integer :: at
        call package_part(pkg, "[Content_Types].xml", text, st)
        if (.not. st%ok()) return
        if (index(text, 'PartName="/' // strip_slash(name) // '"') > 0) return
        at = index(text, "</Types>", back=.true.)
        if (at == 0) return
        text = text(1:at - 1) // '<Override PartName="/' // strip_slash(name) // '" ContentType="' // ctype // &
            '"/>' // text(at:)
        call package_replace(pkg, "[Content_Types].xml", text)
    end subroutine package_add_override

    subroutine package_add_default(pkg, ext, ctype)
        !! A Default content type for parts with extension `ext`, unless the
        !! package has one.
        type(package_t), intent(inout) :: pkg
        character(*), intent(in) :: ext, ctype
        character(len=:), allocatable :: text
        type(status_t) :: st
        integer :: at
        if (len(package_content_type(pkg, "x." // ext)) > 0) return
        call package_part(pkg, "[Content_Types].xml", text, st)
        if (.not. st%ok()) return
        at = index(text, "</Types>", back=.true.)
        if (at == 0) return
        text = text(1:at - 1) // '<Default Extension="' // ext // '" ContentType="' // ctype // '"/>' // text(at:)
        call package_replace(pkg, "[Content_Types].xml", text)
    end subroutine package_add_default

    pure function strip_slash(name) result(s)
        character(*), intent(in) :: name
        character(len=:), allocatable :: s
        s = name
        if (len(s) > 0) then
            if (s(1:1) == '/') s = s(2:)
        end if
    end function strip_slash

    pure function to_lower_ascii(s) result(t)
        character(*), intent(in) :: s
        character(len=len(s)) :: t
        integer :: k, c
        t = s
        do k = 1, len(s)
            c = iachar(s(k:k))
            if (c >= 65 .and. c <= 90) t(k:k) = achar(c + 32)
        end do
    end function to_lower_ascii

end module ooxml_package
