submodule (fortodf_text) fortodf_editable
    !! The format-independent edits of fortdoc_edit on an OpenDocument text.
    !! An edit writes the edited paragraph's content anew and patches it
    !! into its part, so every other byte of the package stays as read.
    !!
    !! A paragraph's content is written by one walk over its inline elements
    !! that keeps the parts of it between places: text runs encoded with
    !! their spaces as ODF reads them (a space at a run's start or after a
    !! space as text:s, which whitespace collapsing leaves alone), spans and
    !! links around the kept text, other elements (fields, notes, frames,
    !! bookmarks) whole where they start inside the kept part, and text that
    !! whitespace collapsing removed left out. Splitting, joining, deleting
    !! and formatting are such walks over parts of paragraphs.
    use fortstd, only: STD_ERR_ARGUMENT, to_lower, write_file, str_to_bytes, builder_t
    use fortstd_xml, only: xml_patch_t, xml_serialize, xml_escape, xml_name, xml_ns_number
    use fortzip, only: zip_writer_t, zip_add, zip_copy, zip_finish
    use fortodf_xmltext, only: encode
    use fortdoc_edit, only: PROP_BOLD, PROP_ITALIC, PROP_UNDERLINE, PROP_STRIKE, PROP_SIZE, PROP_COLOR, &
        PROP_HIGHLIGHT, PROP_FONT, PROP_VALIGN, PARA_ALIGN, PARA_INDENT_LEFT, PARA_INDENT_RIGHT, &
        PARA_INDENT_FIRST, PARA_SPACE_BEFORE, PARA_SPACE_AFTER, PARA_LINE, doc_run_length, doc_place_index, &
        doc_place_at
    implicit none

    ! places as the walk sees them: run 0 is the paragraph's start, run -1
    ! its end
    integer, parameter :: AT_START = 0, AT_END = -1

    type :: walk_t
        !! What a walk keeps of a paragraph: the parts between from(k) and
        !! to(k); text inserted at a place; the kept text inside
        !! [wrap_from, wrap_to) in a span of style `wrap`.
        integer :: n = 0
        type(edit_place_t) :: from(2), to(2)
        type(edit_place_t) :: at
        character(len=:), allocatable :: insert, wrap
        type(edit_place_t) :: wrap_from, wrap_to
        ! the inserted text is markup (a frame), not text to encode
        logical :: raw = .false.
        ! elements left out (change marks a review removes)
        integer :: drop(4) = 0
    end type walk_t

    character(*), parameter :: NOT_YET = "not yet supported for OpenDocument texts"

contains

    ! --- edits ---------------------------------------------------------------

    module subroutine odt_e_insert(d, at, text, st, author)
        class(odt_t), intent(inout) :: d
        type(edit_place_t), intent(in) :: at
        character(*), intent(in) :: text
        type(status_t), intent(out) :: st
        character(*), intent(in), optional :: author
        type(walk_t) :: w
        type(edit_place_t) :: p
        type(xml_patch_t), allocatable :: patches(:)
        character(len=:), allocatable :: id
        logical :: own
        if (index(text, achar(12)) > 0) then
            call insert_breaks(d, at, text, st, author)
            return
        end if
        p = normal(d, at)
        if (.not. para_ok(d, p%para, st)) return
        own = .false.
        if (p%run > 0) then
            if (.not. text_like(d, p%para, p%run)) then
                st = status_fail(STD_ERR_ARGUMENT, "generated text cannot be edited")
                return
            end if
            if (d%runs(p%run)%change == CHANGE_DELETE) then
                st = status_fail(STD_ERR_ARGUMENT, "deleted text cannot be edited")
                return
            end if
            ! typing into one's own insertion goes on with it
            if (present(author)) own = d%runs(p%run)%change == CHANGE_INSERT .and. &
                trim(d%runs(p%run)%author) == author
        end if
        w = whole()
        w%at = p
        w%insert = text
        if (.not. present(author) .or. own) then
            call rewrite(d, p%para, w, st)
            return
        end if
        if (.not. tracked_ok(d, p%para, st)) return
        allocate (patches(0))
        call change_region(d, "insertion", author, "", id, patches)
        w%raw = .true.
        w%insert = change_mark("change-start", id) // encode(text, prefix_of(d, 1)) // change_mark("change-end", id)
        patches = [patches, para_patch(d, p%para, w)]
        call commit(d, 1, patches, st)
    end subroutine odt_e_insert

    subroutine insert_breaks(d, at, text, st, author)
        !! Text with page breaks (form feeds): the paragraph split at each,
        !! the part after it breaking the page before, as OpenDocument has
        !! page breaks only before paragraphs.
        class(odt_t), intent(inout) :: d
        type(edit_place_t), intent(in) :: at
        character(*), intent(in) :: text
        type(status_t), intent(out) :: st
        character(*), intent(in), optional :: author
        type(edit_place_t) :: p
        character(len=:), allocatable :: rest
        integer :: para, idx, j, k, next, ff
        p = normal(d, at)
        if (.not. para_ok(d, p%para, st)) return
        para = p%para
        idx = doc_place_index(d, p)
        rest = text
        do
            ff = index(rest, achar(12))
            if (ff == 0) then
                if (len(rest) > 0) call d%insert(doc_place_at(d, para, idx), rest, st, author)
                return
            end if
            if (ff > 1) call d%insert(doc_place_at(d, para, idx), rest(:ff - 1), st, author)
            if (.not. st%ok()) return
            idx = idx + ff - 1
            k = d%paras(para)%part
            call d%split(doc_place_at(d, para, idx), st, author)
            if (.not. st%ok()) return
            ! the new paragraph: the first after the split one's element (in
            ! a list, in the next item)
            next = d%xml(k)%nodes(d%paras(para)%node)%close_hi
            do j = para + 1, d%n_paras
                if (d%paras(j)%part == k .and. d%xml(k)%nodes(d%paras(j)%node)%open_lo > next) exit
            end do
            if (j > d%n_paras) return
            para = j
            call set_para_attr(d, para, "fo:break-before", "page", st)
            if (.not. st%ok()) return
            idx = 0
            rest = rest(ff + 1:)
        end do
    end subroutine insert_breaks

    module subroutine odt_e_delete(d, from, to, st, author)
        !! Across paragraphs the first keeps its start and the last its end,
        !! joined into the first; they must lie in the same element.
        class(odt_t), intent(inout) :: d
        type(edit_place_t), intent(in) :: from, to
        type(status_t), intent(out) :: st
        character(*), intent(in), optional :: author
        type(edit_place_t) :: a, b
        type(walk_t) :: w
        type(xml_patch_t) :: patch(1)
        integer :: k, pa, pb
        a = normal(d, from)
        b = normal(d, to)
        if (later(a, b)) then
            a = normal(d, to)
            b = normal(d, from)
        end if
        if (.not. para_ok(d, a%para, st)) return
        if (.not. para_ok(d, b%para, st)) return
        if (present(author)) then
            ! deleting one's own insertion removes it; anything else is a
            ! tracked deletion
            if (.not. own_insertion(d, a, b, author)) then
                call tracked_delete(d, a, b, author, st)
                return
            end if
        end if
        if (a%para == b%para) then
            w%n = 2
            w%from = [edit_place_t(a%para, AT_START, 0), b]
            w%to = [a, edit_place_t(a%para, AT_END, 0)]
            call rewrite(d, a%para, w, st)
            return
        end if
        pa = d%paras(a%para)%node
        pb = d%paras(b%para)%node
        k = d%paras(a%para)%part
        if (d%paras(b%para)%part /= k) then
            st = status_fail(STD_ERR_ARGUMENT, "paragraphs in different parts cannot be joined")
            return
        end if
        associate (x => d%xml(k))
            patch(1)%lo = x%nodes(pa)%open_lo
            patch(1)%text = open_tag(x, pa) // walked(d, a%para, part_of(a%para, AT_START, a)) // &
                walked(d, b%para, part_of(b%para, b, AT_END)) // close_tag(x, pa)
            if (x%nodes(pa)%parent == x%nodes(pb)%parent) then
                patch(1)%hi = x%nodes(pb)%close_hi
            else if (items_join(x, pa, pb)) then
                ! the last paragraph's list item goes with it
                patch(1)%hi = x%nodes(x%nodes(pb)%parent)%close_hi
                patch(1)%text = patch(1)%text // close_tag(x, x%nodes(pa)%parent)
            else
                st = status_fail(STD_ERR_ARGUMENT, "paragraphs in different elements cannot be joined")
                return
            end if
        end associate
        call commit(d, k, patch, st)
    end subroutine odt_e_delete

    module subroutine odt_e_split(d, at, st, author)
        !! The new paragraph takes the element and style of the split one; in
        !! a list item of its own where the paragraph ends its list item.
        class(odt_t), intent(inout) :: d
        type(edit_place_t), intent(in) :: at
        type(status_t), intent(out) :: st
        character(*), intent(in), optional :: author
        type(edit_place_t) :: p
        type(xml_patch_t) :: patch(1)
        integer :: k, pe, li
        character(len=:), allocatable :: second, start_mark, end_mark, id
        type(xml_patch_t), allocatable :: patches(:)
        p = normal(d, at)
        if (.not. para_ok(d, p%para, st)) return
        k = d%paras(p%para)%part
        pe = d%paras(p%para)%node
        allocate (patches(0))
        start_mark = ""
        end_mark = ""
        if (present(author)) then
            ! a tracked paragraph mark: an insertion from the end of the first
            ! part to the start of the second
            if (.not. tracked_ok(d, p%para, st)) return
            call change_region(d, "insertion", author, "", id, patches)
            start_mark = change_mark("change-start", id)
            end_mark = change_mark("change-end", id)
        end if
        associate (x => d%xml(k))
            second = without_ids(open_tag(x, pe)) // end_mark // walked(d, p%para, part_of(p%para, p, AT_END)) // &
                close_tag(x, pe)
            li = x%nodes(pe)%parent
            if (xml_local(x, li) == "list-item" .and. last_element(x, li) == pe) &
                second = close_tag(x, li) // without_ids(without_attr(open_tag(x, li), "text:start-value")) // &
                second
            patch(1)%lo = x%nodes(pe)%open_lo
            patch(1)%hi = x%nodes(pe)%close_hi
            patch(1)%text = open_tag(x, pe) // walked(d, p%para, part_of(p%para, AT_START, p)) // start_mark // &
                close_tag(x, pe) // second
        end associate
        patches = [patches, patch(1)]
        call commit(d, k, patches, st)
    end subroutine odt_e_split

    module subroutine odt_e_format(d, from, to, prop, value, st)
        !! The text in a span of an automatic text style that sets only the
        !! property; spans nest, so the text keeps its other formatting.
        class(odt_t), intent(inout) :: d
        type(edit_place_t), intent(in) :: from, to
        integer, intent(in) :: prop
        character(*), intent(in) :: value
        type(status_t), intent(out) :: st
        type(edit_place_t) :: a, b
        type(xml_patch_t), allocatable :: patches(:)
        type(walk_t) :: w
        character(len=:), allocatable :: props, name, style_xml
        integer :: k, p
        a = normal(d, from)
        b = normal(d, to)
        if (later(a, b)) then
            a = normal(d, to)
            b = normal(d, from)
        end if
        if (.not. para_ok(d, a%para, st)) return
        if (.not. para_ok(d, b%para, st)) return
        props = text_properties(prop, value, st)
        if (.not. st%ok()) return
        k = d%paras(a%para)%part
        call auto_style(d, k, "text", "", "<style:text-properties" // props // "/>", name, style_xml)
        allocate (patches(0))
        if (len(style_xml) > 0) call add_style_patch(d, k, style_xml, patches)
        do p = a%para, b%para
            if (d%paras(p)%part /= k) cycle
            w = whole()
            w%wrap = name
            w%wrap_from = edit_place_t(p, AT_START, 0)
            w%wrap_to = edit_place_t(p, AT_END, 0)
            if (p == a%para) w%wrap_from = a
            if (p == b%para) w%wrap_to = b
            patches = [patches, para_patch(d, p, w)]
        end do
        call commit(d, k, patches, st)
    end subroutine odt_e_format

    module subroutine odt_e_para_style(d, para, style, st)
        !! The style is found by the name LibreOffice shows or its own name. A
        !! paragraph with direct formatting gets a copy of its automatic
        !! style on the new parent; a heading style makes it a text:h.
        class(odt_t), intent(inout) :: d
        integer, intent(in) :: para
        character(*), intent(in) :: style
        type(status_t), intent(out) :: st
        integer :: j, k, cur, level
        character(len=:), allocatable :: name, target, style_xml
        type(xml_patch_t), allocatable :: patches(:)
        if (.not. para_ok(d, para, st)) return
        k = d%paras(para)%part
        target = ""
        level = 0
        if (len(style) > 0) then
            do j = 1, d%n_styles
                if (trim(d%styles(j)%family) /= "paragraph") cycle
                if (in_automatic(d, j)) cycle
                if (to_lower(trim(d%styles(j)%name)) == to_lower(style) .or. &
                    to_lower(attr(d, d%styles(j)%doc, d%styles(j)%node, "style:display-name")) == to_lower(style)) then
                    target = trim(d%styles(j)%name)
                    level = int_attr(attr(d, d%styles(j)%doc, d%styles(j)%node, "style:default-outline-level"))
                    exit
                end if
            end do
            if (len(target) == 0) then
                st = status_fail(STD_ERR_ARGUMENT, "no paragraph style " // style)
                return
            end if
        end if
        allocate (patches(0))
        name = target
        cur = style_of(d, "paragraph", attr(d, k, d%paras(para)%node, "text:style-name"))
        if (cur > 0) then
            if (in_automatic(d, cur) .and. d%styles(cur)%doc == k) then
                call auto_style(d, k, "paragraph", target, own_children(d, cur), name, style_xml)
                if (len(style_xml) > 0) call add_style_patch(d, k, style_xml, patches)
            end if
        end if
        patches = [patches, retag(d, para, name, level)]
        call commit(d, k, patches, st)
    end subroutine odt_e_para_style

    module subroutine odt_e_para_prop(d, para, prop, value, st)
        !! A new automatic paragraph style: the paragraph's own one with the
        !! property set, on the same parent.
        class(odt_t), intent(inout) :: d
        integer, intent(in) :: para, prop
        character(*), intent(in) :: value
        type(status_t), intent(out) :: st
        character(len=:), allocatable :: qname, v
        if (.not. para_ok(d, para, st)) return
        select case (prop)
        case (PARA_ALIGN)
            qname = "fo:text-align"
            select case (value)
            case ("left"); v = "start"
            case ("right"); v = "end"
            case ("center", "justify", ""); v = value
            case default
                st = status_fail(STD_ERR_ARGUMENT, "no alignment " // value)
                return
            end select
        case (PARA_INDENT_LEFT)
            qname = "fo:margin-left"
        case (PARA_INDENT_RIGHT)
            qname = "fo:margin-right"
        case (PARA_INDENT_FIRST)
            qname = "fo:text-indent"
        case (PARA_SPACE_BEFORE)
            qname = "fo:margin-top"
        case (PARA_SPACE_AFTER)
            qname = "fo:margin-bottom"
        case (PARA_LINE)
            qname = "fo:line-height"
            v = ""
            if (len(value) > 0) v = num_text(100 * real_of(value)) // "%"
        case default
            st = status_fail(STD_ERR_ARGUMENT, "no such paragraph property")
            return
        end select
        if (.not. allocated(v)) then
            v = ""
            if (len(value) > 0) v = num_text(real_of(value)) // "pt"
        end if
        call set_para_attr(d, para, qname, v, st)
    end subroutine odt_e_para_prop

    subroutine set_para_attr(d, para, qname, v, st)
        !! A new automatic paragraph style: the paragraph's own one with
        !! attribute qname of its paragraph properties set to v ("" removes
        !! it), on the same parent.
        class(odt_t), intent(inout) :: d
        integer, intent(in) :: para
        character(*), intent(in) :: qname, v
        type(status_t), intent(out) :: st
        integer :: k, cur, level
        character(len=:), allocatable :: parent, children, name, style_xml
        type(xml_patch_t), allocatable :: patches(:)
        k = d%paras(para)%part
        parent = ""
        children = ""
        cur = style_of(d, "paragraph", attr(d, k, d%paras(para)%node, "text:style-name"))
        if (cur > 0) then
            if (in_automatic(d, cur) .and. d%styles(cur)%doc == k) then
                parent = trim(d%styles(cur)%parent)
                children = own_children(d, cur)
            else
                parent = trim(d%styles(cur)%name)
            end if
        end if
        children = with_property(children, "style:paragraph-properties", qname, v)
        call auto_style(d, k, "paragraph", parent, children, name, style_xml)
        allocate (patches(0))
        if (len(style_xml) > 0) call add_style_patch(d, k, style_xml, patches)
        level = -1
        patches = [patches, retag(d, para, name, level)]
        call commit(d, k, patches, st)
    end subroutine set_para_attr

    module subroutine odt_e_list(d, first, last, kind, st)
        !! Paragraphs first..last made a list of their own ("bullet" or
        !! "number"), or a list's style changed, or ("") taken out of their
        !! lists, which keep their other items.
        class(odt_t), intent(inout) :: d
        integer, intent(in) :: first, last
        character(*), intent(in) :: kind
        type(status_t), intent(out) :: st
        type(xml_patch_t), allocatable :: patches(:)
        character(len=:), allocatable :: name, style_xml, items
        integer :: k, p, lst, a, b
        if (.not. para_ok(d, first, st)) return
        if (.not. para_ok(d, last, st)) return
        k = d%paras(first)%part
        allocate (patches(0))
        associate (x => d%xml(k))
            lst = outer_list(x, d%paras(first)%node)
            if (kind == "") then
                if (lst == 0) return
                ! each list that holds a selected paragraph, rebuilt
                do p = first, last
                    if (d%paras(p)%part /= k) cycle
                    lst = outer_list(x, d%paras(p)%node)
                    if (lst == 0) cycle
                    if (any(patches(:)%lo == x%nodes(lst)%open_lo)) cycle
                    patches = [patches, unlisted(d, k, lst, first, last)]
                end do
                call commit(d, k, patches, st)
                return
            end if
            if (kind /= "bullet" .and. kind /= "number") then
                st = status_fail(STD_ERR_ARGUMENT, "no list kind " // kind)
                return
            end if
            call auto_list(d, k, kind, name, style_xml)
            if (len(style_xml) > 0) call add_style_patch(d, k, style_xml, patches)
            if (lst > 0) then
                ! already a list: its style changed
                patches = [patches, patch_of(x%nodes(lst)%open_lo, x%nodes(lst)%open_hi, &
                    set_attr(open_tag(x, lst), "text:style-name", name))]
                call commit(d, k, patches, st)
                return
            end if
            a = d%paras(first)%node
            b = d%paras(last)%node
            if (x%nodes(a)%parent /= x%nodes(b)%parent) then
                st = status_fail(STD_ERR_ARGUMENT, "paragraphs in different elements cannot form a list")
                return
            end if
            items = ""
            p = a
            do while (p > 0)
                if (x%nodes(p)%kind == XML_ELEMENT) then
                    if (xml_local(x, p) /= "p" .and. xml_local(x, p) /= "h") then
                        st = status_fail(STD_ERR_ARGUMENT, "only paragraphs form a list")
                        return
                    end if
                    items = items // "<text:list-item>" // x%text(x%nodes(p)%open_lo:x%nodes(p)%close_hi) // &
                        "</text:list-item>"
                end if
                if (p == b) exit
                p = x%nodes(p)%next
            end do
            patches = [patches, patch_of(x%nodes(a)%open_lo, x%nodes(b)%close_hi, &
                '<text:list text:style-name="' // name // '">' // items // "</text:list>")]
        end associate
        call commit(d, k, patches, st)
    end subroutine odt_e_list

    module subroutine odt_e_review(d, accept, first, last, st)
        !! Tracked insertions and deletions in paragraphs first..last (0 and
        !! 0: all) accepted or rejected, one changed region after another.
        class(odt_t), intent(inout) :: d
        logical, intent(in) :: accept
        integer, intent(in) :: first, last
        type(status_t), intent(out) :: st
        integer :: g, rounds
        logical :: done
        st = status_t()
        do rounds = 1, 100000
            done = .true.
            do g = 1, size(d%region_ids)
                if (d%region_kinds(g) == CHANGE_NONE) cycle
                if (.not. in_range(d, g, first, last)) cycle
                call review_region(d, g, accept, st)
                if (.not. st%ok()) return
                done = .false.
                exit
            end do
            if (done) return
        end do
    end subroutine odt_e_review

    module subroutine odt_e_insert_picture(d, at, bytes, ext, cx, cy, st)
        !! The picture stored as a new part under Pictures/ and shown in the
        !! line at the place, cx by cy EMU.
        class(odt_t), intent(inout) :: d
        type(edit_place_t), intent(in) :: at
        integer(int8), intent(in) :: bytes(:)
        character(*), intent(in) :: ext
        integer(int64), intent(in) :: cx, cy
        type(status_t), intent(out) :: st
        type(edit_place_t) :: p
        type(walk_t) :: w
        type(added_t), allocatable :: grown(:)
        character(len=:), allocatable :: name, data
        integer :: n
        p = normal(d, at)
        if (.not. para_ok(d, p%para, st)) return
        n = 0
        if (allocated(d%added)) n = size(d%added)
        name = "Pictures/added" // num_text(real(n + 1)) // "." // ext
        allocate (character(len=size(bytes)) :: data)
        if (size(bytes) > 0) data = transfer(bytes, data)
        allocate (grown(n + 1))
        if (n > 0) grown(1:n) = d%added
        grown(n + 1)%name = name
        grown(n + 1)%data = data
        call move_alloc(grown, d%added)
        w = whole()
        w%at = p
        w%raw = .true.
        w%insert = '<draw:frame text:anchor-type="as-char" svg:width="' // num_text(real(cx) / 12700.0) // &
            'pt" svg:height="' // num_text(real(cy) / 12700.0) // 'pt"><draw:image xlink:href="' // name // &
            '" xlink:type="simple" xlink:show="embed" xlink:actuate="onLoad"/></draw:frame>'
        call rewrite(d, p%para, w, st)
    end subroutine odt_e_insert_picture

    module subroutine odt_e_insert_table(d, para, rows, cols, st)
        !! A table of rows by cols empty cells with thin borders after the
        !! paragraph; a paragraph follows it where nothing would.
        class(odt_t), intent(inout) :: d
        integer, intent(in) :: para, rows, cols
        type(status_t), intent(out) :: st
        type(xml_patch_t), allocatable :: patches(:)
        character(len=:), allocatable :: name, style_xml, row, t
        integer :: k, pe, r, c, n
        if (.not. para_ok(d, para, st)) return
        if (rows < 1 .or. cols < 1) then
            st = status_fail(STD_ERR_ARGUMENT, "a table needs rows and columns")
            return
        end if
        k = d%paras(para)%part
        pe = d%paras(para)%node
        allocate (patches(0))
        call auto_style(d, k, "table-cell", "", '<style:table-cell-properties fo:padding="0.049cm" ' // &
            'fo:border="0.5pt solid #000000"/>', name, style_xml)
        if (len(style_xml) > 0) call add_style_patch(d, k, style_xml, patches)
        row = "<table:table-row>"
        do c = 1, cols
            row = row // '<table:table-cell table:style-name="' // name // '" office:value-type="string"><text:p/>' // &
                '</table:table-cell>'
        end do
        row = row // "</table:table-row>"
        n = 1
        do while (index(d%xml(k)%text, 'table:name="Table' // num_text(real(n)) // '"') > 0)
            n = n + 1
        end do
        t = '<table:table table:name="Table' // num_text(real(n)) // '"><table:table-column ' // &
            'table:number-columns-repeated="' // num_text(real(cols)) // '"/>'
        do r = 1, rows
            t = t // row
        end do
        t = t // "</table:table>"
        associate (x => d%xml(k))
            if (next_element(x, pe) == 0) t = t // "<text:p/>"
            patches = [patches, patch_of(x%nodes(pe)%close_hi + 1, x%nodes(pe)%close_hi, t)]
        end associate
        call commit(d, k, patches, st)
    end subroutine odt_e_insert_table

    module subroutine odt_e_insert_row(d, para, below, st)
        !! An empty row above or below the row that holds the paragraph, with
        !! the cells' styles and spans; cells covered by a span above take
        !! their place as plain cells.
        class(odt_t), intent(inout) :: d
        integer, intent(in) :: para
        logical, intent(in) :: below
        type(status_t), intent(out) :: st
        type(xml_patch_t) :: patch(1)
        character(len=:), allocatable :: row, tag
        integer :: k, tr, c, p
        if (.not. para_ok(d, para, st)) return
        k = d%paras(para)%part
        associate (x => d%xml(k))
            tr = ancestor(x, d%paras(para)%node, "table-row")
            if (tr == 0) then
                st = status_fail(STD_ERR_ARGUMENT, "the paragraph is in no table")
                return
            end if
            row = without_ids(open_tag(x, tr))
            c = x%nodes(tr)%first
            do while (c > 0)
                if (x%nodes(c)%kind == XML_ELEMENT) then
                    if (xml_local(x, c) == "table-cell") then
                        tag = without_attr(without_ids(open_tag(x, c)), "table:number-rows-spanned")
                        p = first_paragraph(x, c)
                        row = row // tag
                        if (p > 0) then
                            row = row // without_ids(open_tag(x, p)) // close_tag(x, p)
                        else
                            row = row // "<text:p/>"
                        end if
                        row = row // close_tag(x, c)
                    else if (xml_local(x, c) == "covered-table-cell") then
                        row = row // '<table:table-cell office:value-type="string"><text:p/></table:table-cell>'
                    end if
                end if
                c = x%nodes(c)%next
            end do
            row = row // close_tag(x, tr)
            if (below) then
                patch(1) = patch_of(x%nodes(tr)%close_hi + 1, x%nodes(tr)%close_hi, row)
            else
                patch(1) = patch_of(x%nodes(tr)%open_lo, x%nodes(tr)%open_lo - 1, row)
            end if
        end associate
        call commit(d, k, patch, st)
    end subroutine odt_e_insert_row

    module subroutine odt_e_delete_row(d, para, st)
        !! The row that holds the paragraph removed; the table with its last
        !! row.
        class(odt_t), intent(inout) :: d
        integer, intent(in) :: para
        type(status_t), intent(out) :: st
        type(xml_patch_t) :: patch(1)
        integer :: k, tr, tb, n, c
        if (.not. para_ok(d, para, st)) return
        k = d%paras(para)%part
        associate (x => d%xml(k))
            tr = ancestor(x, d%paras(para)%node, "table-row")
            tb = ancestor(x, d%paras(para)%node, "table")
            if (tr == 0 .or. tb == 0) then
                st = status_fail(STD_ERR_ARGUMENT, "the paragraph is in no table")
                return
            end if
            n = 0
            do c = tb + 1, x%n
                if (c > x%nodes(tb)%close_hi) exit
                if (x%nodes(c)%kind /= XML_ELEMENT) cycle
                if (x%nodes(c)%open_lo > x%nodes(tb)%close_hi) exit
                if (xml_local(x, c) == "table-row" .and. ancestor(x, c, "table") == tb) n = n + 1
            end do
            if (n <= 1) then
                patch(1) = patch_of(x%nodes(tb)%open_lo, x%nodes(tb)%close_hi, "")
            else
                patch(1) = patch_of(x%nodes(tr)%open_lo, x%nodes(tr)%close_hi, "")
            end if
        end associate
        call commit(d, k, patch, st)
    end subroutine odt_e_delete_row

    module subroutine odt_e_save(d, path, st)
        !! Edited parts deflated anew, added ones with them and in the
        !! manifest, every other entry copied as read (the mimetype first and
        !! stored, as ODF requires).
        class(odt_t), intent(in) :: d
        character(*), intent(in) :: path
        type(status_t), intent(out) :: st
        type(zip_writer_t) :: w
        integer(int8), allocatable :: bytes(:)
        character(len=:), allocatable :: manifest, entries
        integer :: k, zst, j, n_added
        n_added = 0
        if (allocated(d%added)) n_added = size(d%added)
        do k = 1, d%zip%n
            if (d%zip%entries(k)%name == "content.xml" .and. d%edited(1)) then
                call zip_add(w, "content.xml", str_to_bytes(d%xml(1)%text))
            else if (d%zip%entries(k)%name == "styles.xml" .and. d%edited(2)) then
                call zip_add(w, "styles.xml", str_to_bytes(d%xml(2)%text))
            else if (d%zip%entries(k)%name == "META-INF/manifest.xml" .and. n_added > 0) then
                call part(d, "META-INF/manifest.xml", manifest, st)
                entries = ""
                do j = 1, n_added
                    entries = entries // '<manifest:file-entry manifest:full-path="' // d%added(j)%name // &
                        '" manifest:media-type="image/' // d%added(j)%name(index(d%added(j)%name, ".", back=.true.) + &
                        1:) // '"/>'
                end do
                j = index(manifest, "</manifest:manifest>", back=.true.)
                if (j > 0) manifest = manifest(:j - 1) // entries // manifest(j:)
                call zip_add(w, "META-INF/manifest.xml", str_to_bytes(manifest))
            else
                call zip_copy(w, d%zip, k, zst)
                if (zst /= ZIP_OK) then
                    st = status_fail(STD_ERR_FORMAT, "cannot copy " // d%zip%entries(k)%name)
                    return
                end if
            end if
        end do
        do j = 1, n_added
            call zip_add(w, d%added(j)%name, str_to_bytes(d%added(j)%data))
        end do
        if (allocated(d%zip%comment)) then
            call zip_finish(w, bytes, d%zip%comment)
        else
            call zip_finish(w, bytes)
        end if
        call write_file(path, bytes, st)
    end subroutine odt_e_save

    module integer function odt_e_part_count(d)
        class(odt_t), intent(in) :: d
        odt_e_part_count = 2
    end function odt_e_part_count

    module subroutine odt_e_part_text(d, k, name, text)
        class(odt_t), intent(in) :: d
        integer, intent(in) :: k
        character(len=:), allocatable, intent(out) :: name, text
        name = merge("content.xml", "styles.xml ", k == 1)
        name = trim(name)
        text = d%xml(k)%text
    end subroutine odt_e_part_text

    module subroutine odt_e_restore(d, name, text, st)
        class(odt_t), intent(inout) :: d
        character(*), intent(in) :: name, text
        type(status_t), intent(out) :: st
        select case (name)
        case ("content.xml")
            call odt_reload(d, text, d%xml(2)%text, st)
        case ("styles.xml")
            call odt_reload(d, d%xml(1)%text, text, st)
        case default
            st = status_fail(STD_ERR_ARGUMENT, "no part " // name)
        end select
    end subroutine odt_e_restore

    ! --- writing a paragraph's content ---------------------------------------

    type(walk_t) function whole() result(w)
        w%n = 1
        w%from(1)%run = AT_START
        w%to(1)%run = AT_END
    end function whole

    type(walk_t) function part_of(para, a, b) result(w)
        !! A walk that keeps a paragraph from a to b.
        integer, intent(in) :: para
        class(*), intent(in) :: a, b
        w%n = 1
        w%from(1) = place_or(para, a)
        w%to(1) = place_or(para, b)
    end function part_of

    type(edit_place_t) function place_or(para, a) result(p)
        integer, intent(in) :: para
        class(*), intent(in) :: a
        select type (a)
        type is (integer)
            p = edit_place_t(para, a, 0)
        type is (edit_place_t)
            p = a
        end select
    end function place_or

    subroutine rewrite(d, para, w, st)
        !! The paragraph's content written anew by walk w.
        class(odt_t), intent(inout) :: d
        integer, intent(in) :: para
        type(walk_t), intent(in) :: w
        type(status_t), intent(out) :: st
        type(xml_patch_t) :: patch(1)
        patch(1) = para_patch(d, para, w)
        call commit(d, d%paras(para)%part, patch, st)
    end subroutine rewrite

    type(xml_patch_t) function para_patch(d, para, w) result(patch)
        class(odt_t), intent(in) :: d
        integer, intent(in) :: para
        type(walk_t), intent(in) :: w
        integer :: k, pe
        k = d%paras(para)%part
        pe = d%paras(para)%node
        associate (x => d%xml(k))
            patch%lo = x%nodes(pe)%open_lo
            patch%hi = x%nodes(pe)%close_hi
            patch%text = open_tag(x, pe) // walked(d, para, w) // close_tag(x, pe)
        end associate
    end function para_patch

    function walked(d, para, w) result(s)
        !! The content of a paragraph that walk w keeps.
        class(odt_t), intent(in) :: d
        integer, intent(in) :: para
        type(walk_t), intent(in) :: w
        character(len=:), allocatable :: s
        type(builder_t) :: b
        integer :: k
        k = d%paras(para)%part
        call walk_inline(d, para, k, d%paras(para)%node, w, b)
        ! text typed into a paragraph without runs
        if (allocated(w%insert) .and. d%paras(para)%n_runs == 0) call b%add(inserted(w, prefix_of(d, k)))
        s = b%str()
    end function walked

    recursive subroutine walk_inline(d, para, k, node, w, b)
        class(odt_t), intent(in) :: d
        integer, intent(in) :: para, k, node
        type(walk_t), intent(in) :: w
        type(builder_t), intent(inout) :: b
        type(builder_t) :: inner
        character(len=:), allocatable :: s, local
        integer :: c, r
        c = d%xml(k)%nodes(node)%first
        do while (c > 0)
            r = run_at(d, para, k, c)
            if (r > 0) then
                call b%add(run_xml(d, para, r, w, prefix_of(d, k)))
            else if (d%xml(k)%nodes(c)%kind == XML_ELEMENT) then
                local = xml_local(d%xml(k), c)
                if (local == "span" .or. local == "a") then
                    call inner%clear()
                    call walk_inline(d, para, k, c, w, inner)
                    s = inner%str()
                    if (len(s) > 0 .or. kept(d, para, k, c, w)) call b%add(open_tag(d%xml(k), c) // s // &
                        close_tag(d%xml(k), c))
                else if (kept(d, para, k, c, w)) then
                    call b%add(d%xml(k)%text(d%xml(k)%nodes(c)%open_lo:end_of(d%xml(k), c)))
                end if
            else if (d%xml(k)%nodes(c)%kind /= XML_TEXT) then
                ! comments, processing instructions and CDATA
                if (kept(d, para, k, c, w)) call b%add(d%xml(k)%text(d%xml(k)%nodes(c)%open_lo:end_of(d%xml(k), c)))
            end if
            ! text no run holds was removed by whitespace collapsing
            c = d%xml(k)%nodes(c)%next
        end do
    end subroutine walk_inline

    function run_xml(d, para, r, w, tp) result(s)
        !! The part of run r a walk keeps, with inserted text and the span.
        class(odt_t), intent(in) :: d
        integer, intent(in) :: para, r
        type(walk_t), intent(in) :: w
        character(*), intent(in) :: tp
        character(len=:), allocatable :: s, text, ins, raw
        integer :: n, j, lo, hi, wlo, whi, at
        logical :: element
        element = d%runs(r)%kind /= RUN_TEXT
        n = doc_run_length(d, r)
        text = ""
        if (.not. element) text = d%runs(r)%text
        ! where text is inserted into this run, by its offset (-1 none)
        at = -1
        ins = ""
        if (allocated(w%insert)) then
            if (w%at%run == r) then
                at = w%at%offset
                ins = w%insert
            end if
        end if
        s = ""
        do j = 1, w%n
            lo = bound(w%from(j), r, n)
            hi = bound(w%to(j), r, n)
            if (hi < lo) cycle
            if (element) then
                raw = d%xml(d%runs(r)%part)%text(d%xml(d%runs(r)%part)%nodes(d%runs(r)%node)%open_lo: &
                    end_of(d%xml(d%runs(r)%part), d%runs(r)%node))
                ! the insertion goes in once, in the first part that holds it
                if (at == 0) then
                    s = s // inserted(w, tp)
                    at = -1
                end if
                if (hi > lo) s = s // wrapped(raw, r, w, lo, hi, n, tp)
                if (at == 1 .and. hi >= 1) then
                    s = s // inserted(w, tp)
                    at = -1
                end if
            else if (allocated(w%wrap)) then
                wlo = max(lo, bound(w%wrap_from, r, n))
                whi = min(hi, bound(w%wrap_to, r, n))
                if (whi > wlo) then
                    s = s // encode(text(lo + 1:wlo), tp) // span_open(tp, w%wrap) // &
                        encode(text(wlo + 1:whi), tp) // "</" // tp // ":span>" // encode(text(whi + 1:hi), tp)
                else
                    s = s // encode(text(lo + 1:hi), tp)
                end if
            else if (at >= lo .and. at <= hi .and. w%raw) then
                s = s // encode(text(lo + 1:at), tp) // ins // encode(text(at + 1:hi), tp)
                at = -1
            else if (at >= lo .and. at <= hi) then
                s = s // encode(text(lo + 1:at) // ins // text(at + 1:hi), tp)
                at = -1
            else
                s = s // encode(text(lo + 1:hi), tp)
            end if
        end do
    end function run_xml

    function wrapped(raw, r, w, lo, hi, n, tp) result(s)
        !! An element run (a tab, a line break), in the span where formatted.
        character(*), intent(in) :: raw, tp
        integer, intent(in) :: r, lo, hi, n
        type(walk_t), intent(in) :: w
        character(len=:), allocatable :: s
        s = raw
        if (.not. allocated(w%wrap)) return
        if (max(lo, bound(w%wrap_from, r, n)) < min(hi, bound(w%wrap_to, r, n))) &
            s = span_open(tp, w%wrap) // raw // "</" // tp // ":span>"
    end function wrapped

    integer function bound(p, r, n) result(o)
        !! The offset in run r (of length n) that place p bounds it at.
        type(edit_place_t), intent(in) :: p
        integer, intent(in) :: r, n
        if (p%run == AT_START) then
            o = 0
        else if (p%run == AT_END) then
            o = n
        else if (p%run == r) then
            o = max(0, min(n, p%offset))
        else if (p%run < r) then
            o = 0
        else
            o = n
        end if
    end function bound

    logical function kept(d, para, k, c, w)
        !! An element that is not a run is kept where it starts inside a
        !! kept part: after a place in a run, or at a run's start.
        class(odt_t), intent(in) :: d
        integer, intent(in) :: para, k, c
        type(walk_t), intent(in) :: w
        integer :: j, s
        character(len=:), allocatable :: local
        s = d%xml(k)%nodes(c)%open_lo
        kept = .false.
        if (any(w%drop == c)) return
        ! a change mark stays where the walk cuts text around it: the change
        ! it bounds goes on outside the cut
        local = xml_local(d%xml(k), c)
        if (local == "change-start" .or. local == "change-end" .or. local == "change") then
            kept = s >= byte_of(d, k, w%from(1)) .and. s < byte_of(d, k, w%to(w%n))
            return
        end if
        do j = 1, w%n
            if (s >= byte_of(d, k, w%from(j)) .and. s < byte_of(d, k, w%to(j))) kept = .true.
        end do
    end function kept

    integer function byte_of(d, k, p) result(s)
        !! The byte a place stands at for elements that are not runs.
        class(odt_t), intent(in) :: d
        integer, intent(in) :: k
        type(edit_place_t), intent(in) :: p
        if (p%run == AT_START) then
            s = -huge(1)
        else if (p%run == AT_END) then
            s = huge(1)
        else
            s = d%xml(k)%nodes(d%runs(p%run)%node)%open_lo
            if (p%offset > 0) s = s + 1
        end if
    end function byte_of

    integer function run_at(d, para, k, c) result(r)
        !! The paragraph's run that XML node c holds, 0 if none.
        class(odt_t), intent(in) :: d
        integer, intent(in) :: para, k, c
        integer :: j
        r = 0
        do j = d%paras(para)%first_run, d%paras(para)%first_run + d%paras(para)%n_runs - 1
            if (d%runs(j)%part == k .and. d%runs(j)%node == c .and. text_like(d, para, j)) then
                r = j
                return
            end if
        end do
    end function run_at

    logical function text_like(d, para, r)
        !! A run of paragraph para of text, spaces, a tab or a line break
        !! that edits rewrite: not generated text (fields, note citations,
        !! list labels), nor text of shapes or frames inside the paragraph.
        class(odt_t), intent(in) :: d
        integer, intent(in) :: para, r
        integer :: k, e
        text_like = .false.
        if (r < 1 .or. r > d%n_runs) return
        if (d%runs(r)%node <= 0) return
        k = d%runs(r)%part
        select case (d%runs(r)%kind)
        case (RUN_TEXT)
            if (d%xml(k)%nodes(d%runs(r)%node)%kind == XML_TEXT) then
                text_like = .true.
            else if (d%xml(k)%nodes(d%runs(r)%node)%kind == XML_ELEMENT) then
                text_like = xml_local(d%xml(k), d%runs(r)%node) == "s"
            end if
        case (RUN_TAB, RUN_BREAK)
            text_like = .true.
        end select
        if (.not. text_like) return
        ! only spans and links lie between the run and its paragraph; text
        ! in ruby, fields and other elements is not rewritten
        e = d%xml(k)%nodes(d%runs(r)%node)%parent
        do while (e > 0)
            if (e == d%paras(para)%node) return
            select case (xml_local(d%xml(k), e))
            case ("span", "a")
                e = d%xml(k)%nodes(e)%parent
            case default
                exit
            end select
        end do
        text_like = .false.
    end function text_like


    ! --- styles --------------------------------------------------------------

    function text_properties(prop, value, st) result(a)
        !! The attributes of style:text-properties for a run property.
        integer, intent(in) :: prop
        character(*), intent(in) :: value
        type(status_t), intent(out) :: st
        character(len=:), allocatable :: a, v
        a = ""
        select case (prop)
        case (PROP_BOLD)
            v = merge("bold  ", "normal", value == "on")
            a = three("font-weight", trim(v))
        case (PROP_ITALIC)
            v = merge("italic", "normal", value == "on")
            a = three("font-style", trim(v))
        case (PROP_UNDERLINE)
            if (value == "on") then
                a = ' style:text-underline-style="solid" style:text-underline-width="auto"' // &
                    ' style:text-underline-color="font-color"'
            else
                a = ' style:text-underline-style="none"'
            end if
        case (PROP_STRIKE)
            v = merge("solid", "none ", value == "on")
            a = ' style:text-line-through-style="' // trim(v) // '"'
        case (PROP_SIZE)
            a = three("font-size", num_text(real_of(value)) // "pt")
        case (PROP_COLOR)
            if (value == "") then
                a = ' style:use-window-font-color="true"'
            else
                a = ' fo:color="#' // to_lower(value) // '"'
            end if
        case (PROP_HIGHLIGHT)
            if (value == "") then
                a = ' fo:background-color="transparent"'
            else
                a = ' fo:background-color="#' // to_lower(value) // '"'
            end if
        case (PROP_FONT)
            a = ' fo:font-family="' // xml_escape(value, attribute=.true.) // '"'
        case (PROP_VALIGN)
            select case (value)
            case ("super"); a = ' style:text-position="super 58%"'
            case ("sub"); a = ' style:text-position="sub 58%"'
            case default; a = ' style:text-position="0% 100%"'
            end select
        case default
            st = status_fail(STD_ERR_ARGUMENT, "no such run property")
        end select
    end function text_properties

    function three(name, v) result(a)
        !! A property for Western, Asian and complex text alike.
        character(*), intent(in) :: name, v
        character(len=:), allocatable :: a
        a = ' fo:' // name // '="' // v // '" style:' // name // '-asian="' // v // '" style:' // name // &
            '-complex="' // v // '"'
    end function three

    subroutine auto_style(d, k, family, parent, children, name, style_xml)
        !! An automatic style of part k with these children and parent: an
        !! existing one alike, else a new one whose XML `style_xml` the edit
        !! adds ("" when it exists).
        class(odt_t), intent(in) :: d
        integer, intent(in) :: k
        character(*), intent(in) :: family, parent, children
        character(len=:), allocatable, intent(out) :: name, style_xml
        integer :: j, n
        character(len=:), allocatable :: head
        style_xml = ""
        do j = 1, d%n_styles
            if (trim(d%styles(j)%family) /= family .or. d%styles(j)%doc /= k) cycle
            if (.not. in_automatic(d, j)) cycle
            if (trim(d%styles(j)%parent) /= parent) cycle
            if (own_children(d, j) /= children) cycle
            name = trim(d%styles(j)%name)
            return
        end do
        n = 1
        do
            name = merge("T", "P", family == "text") // num_text(real(n))
            if (all(d%styles(1:d%n_styles)%name /= name)) exit
            n = n + 1
        end do
        head = '<style:style style:name="' // name // '" style:family="' // family // '"'
        if (len(parent) > 0) head = head // ' style:parent-style-name="' // xml_escape(parent, attribute=.true.) // '"'
        style_xml = head // ">" // children // "</style:style>"
    end subroutine auto_style

    subroutine add_style_patch(d, k, style_xml, patches)
        !! The style added at the end of part k's automatic styles, which are
        !! made before the body or master styles where the part has none.
        class(odt_t), intent(in) :: d
        integer, intent(in) :: k
        character(*), intent(in) :: style_xml
        type(xml_patch_t), allocatable, intent(inout) :: patches(:)
        type(xml_patch_t) :: p
        integer :: auto, before
        associate (x => d%xml(k))
            auto = find(d, k, x%root, N_OFFICE, "automatic-styles")
            if (auto > 0) then
                if (x%nodes(auto)%close_lo == x%nodes(auto)%open_lo) then
                    p%lo = x%nodes(auto)%open_lo
                    p%hi = x%nodes(auto)%close_hi
                    p%text = "<office:automatic-styles>" // style_xml // "</office:automatic-styles>"
                else
                    p%lo = x%nodes(auto)%close_lo
                    p%hi = p%lo - 1
                    p%text = style_xml
                end if
            else
                before = find(d, k, x%root, N_OFFICE, trim(merge("body         ", "master-styles", k == 1)))
                if (before == 0) before = x%nodes(x%root)%first
                p%lo = x%nodes(before)%open_lo
                p%hi = p%lo - 1
                p%text = "<office:automatic-styles>" // style_xml // "</office:automatic-styles>"
            end if
        end associate
        patches = [patches, p]
    end subroutine add_style_patch

    logical function in_automatic(d, j)
        class(odt_t), intent(in) :: d
        integer, intent(in) :: j
        in_automatic = xml_local(d%xml(d%styles(j)%doc), d%xml(d%styles(j)%doc)%nodes(d%styles(j)%node)%parent) &
            == "automatic-styles"
    end function in_automatic

    function own_children(d, j) result(s)
        !! The XML inside style j's element.
        class(odt_t), intent(in) :: d
        integer, intent(in) :: j
        character(len=:), allocatable :: s
        integer :: k, e
        k = d%styles(j)%doc
        e = d%styles(j)%node
        s = ""
        if (d%xml(k)%nodes(e)%close_lo > d%xml(k)%nodes(e)%open_hi + 1) &
            s = d%xml(k)%text(d%xml(k)%nodes(e)%open_hi + 1:d%xml(k)%nodes(e)%close_lo - 1)
    end function own_children

    function with_property(children, element, qname, value) result(s)
        !! Style children with attribute qname of `element` set to value
        !! ("" removes it); the element is added where missing.
        character(*), intent(in) :: children, element, qname, value
        character(len=:), allocatable :: s, tag
        integer :: lo, hi
        lo = index(children, "<" // element)
        if (lo == 0) then
            s = children
            if (len(value) > 0) s = "<" // element // " " // qname // '="' // value // '"/>' // children
            return
        end if
        hi = lo + index(children(lo:), ">") - 1
        tag = set_attr(children(lo:hi), qname, value)
        s = children(:lo - 1) // tag // children(hi + 1:)
    end function with_property

    function set_attr(tag, qname, value) result(t)
        !! A start tag with attribute qname set to value, "" removing it.
        character(*), intent(in) :: tag, qname, value
        character(len=:), allocatable :: t
        integer :: e
        t = without_attr(tag, qname)
        if (len(value) == 0) return
        e = len(t) - 1
        if (t(e:e) == "/") e = e - 1
        t = t(:e) // " " // qname // '="' // xml_escape(value, attribute=.true.) // '"' // t(e + 1:)
    end function set_attr

    function without_attr(tag, qname) result(t)
        !! A start tag without attribute qname.
        character(*), intent(in) :: tag, qname
        character(len=:), allocatable :: t
        integer :: a, v, e
        character :: quote
        t = tag
        a = index(t, " " // qname // "=")
        if (a == 0) return
        v = a + len(qname) + 2
        quote = t(v:v)
        e = v + index(t(v + 1:), quote)
        t = t(:a - 1) // t(e + 1:)
    end function without_attr

    function without_ids(tag) result(t)
        !! A copied start tag without the ids that must stay unique.
        character(*), intent(in) :: tag
        character(len=:), allocatable :: t
        t = without_attr(without_attr(tag, "xml:id"), "text:id")
    end function without_ids

    type(xml_patch_t) function retag(d, para, style, level) result(patch)
        !! The paragraph's start tag with style `style`; level > 0 makes it a
        !! heading of that outline level, 0 a text:p, -1 keeps its element.
        class(odt_t), intent(in) :: d
        integer, intent(in) :: para, level
        character(*), intent(in) :: style
        character(len=:), allocatable :: tag, name, tp, inner
        integer :: k, pe
        k = d%paras(para)%part
        pe = d%paras(para)%node
        associate (x => d%xml(k))
            tag = set_attr(open_tag(x, pe), "text:style-name", style)
            name = xml_name(x, pe)
            tp = prefix_of(d, k)
            if (level > 0) then
                tag = set_attr(rename(tag, name, tp // ":h"), "text:outline-level", num_text(real(level)))
                name = tp // ":h"
            else if (level == 0 .and. xml_local(x, pe) == "h") then
                tag = without_attr(rename(tag, name, tp // ":p"), "text:outline-level")
                name = tp // ":p"
            end if
            patch%lo = x%nodes(pe)%open_lo
            patch%hi = x%nodes(pe)%close_hi
            inner = ""
            if (x%nodes(pe)%close_lo > x%nodes(pe)%open_hi) &
                inner = x%text(x%nodes(pe)%open_hi + 1:x%nodes(pe)%close_lo - 1)
            if (tag(len(tag) - 1:) == "/>") then
                patch%text = tag
            else
                patch%text = tag // inner // "</" // name // ">"
            end if
        end associate
    end function retag

    function rename(tag, old, new) result(t)
        character(*), intent(in) :: tag, old, new
        character(len=:), allocatable :: t
        t = "<" // new // tag(len(old) + 2:)
    end function rename

    ! --- tracked changes ------------------------------------------------------

    logical function own_insertion(d, a, b, author)
        !! All text between two places is the author's own tracked insertion.
        class(odt_t), intent(in) :: d
        type(edit_place_t), intent(in) :: a, b
        character(*), intent(in) :: author
        integer :: r, lo, hi
        own_insertion = .false.
        if (a%para /= b%para .or. a%run <= 0 .or. b%run <= 0) return
        lo = a%run
        ! a place at a run's end stands before the next run
        if (a%offset >= doc_run_length(d, lo) .and. lo < b%run) lo = lo + 1
        hi = b%run
        if (b%offset == 0 .and. hi > lo) hi = hi - 1
        do r = lo, hi
            if (d%runs(r)%change /= CHANGE_INSERT .or. trim(d%runs(r)%author) /= author) return
        end do
        own_insertion = .true.
    end function own_insertion

    subroutine tracked_delete(d, a, b, author, st)
        !! The text between two places replaced by a change mark, the text
        !! itself kept in a deletion region; across paragraphs the first and
        !! the last are joined at the mark, the deleted paragraphs kept whole.
        class(odt_t), intent(inout) :: d
        type(edit_place_t), intent(in) :: a, b
        character(*), intent(in) :: author
        type(status_t), intent(out) :: st
        type(xml_patch_t), allocatable :: patches(:)
        type(walk_t) :: w
        character(len=:), allocatable :: id, content, tp
        integer :: pa, pb
        if (.not. tracked_ok(d, a%para, st)) return
        if (.not. tracked_ok(d, b%para, st)) return
        tp = prefix_of(d, 1)
        allocate (patches(0))
        pa = d%paras(a%para)%node
        pb = d%paras(b%para)%node
        associate (x => d%xml(1))
            if (a%para == b%para) then
                content = "<" // tp // ":p>" // walked(d, a%para, part_of(a%para, a, b)) // "</" // tp // ":p>"
            else
                if (x%nodes(pa)%parent /= x%nodes(pb)%parent) then
                    st = status_fail(STD_ERR_ARGUMENT, "paragraphs in different elements cannot be joined")
                    return
                end if
                content = "<" // tp // ":p>" // walked(d, a%para, part_of(a%para, a, AT_END)) // "</" // tp // ":p>"
                if (x%nodes(pb)%open_lo > x%nodes(pa)%close_hi + 1) &
                    content = content // x%text(x%nodes(pa)%close_hi + 1:x%nodes(pb)%open_lo - 1)
                content = content // "<" // tp // ":p>" // walked(d, b%para, part_of(b%para, AT_START, b)) // &
                    "</" // tp // ":p>"
            end if
            call change_region(d, "deletion", author, content, id, patches)
            if (a%para == b%para) then
                w%n = 2
                w%from = [edit_place_t(a%para, AT_START, 0), b]
                w%to = [a, edit_place_t(a%para, AT_END, 0)]
                w%at = a
                w%raw = .true.
                w%insert = change_mark("change", id)
                if (a%run <= 0) then
                    ! at the paragraph's start: the mark before its content
                    w%at = edit_place_t(a%para, d%paras(a%para)%first_run, 0)
                end if
                patches = [patches, para_patch(d, a%para, w)]
            else
                patches = [patches, patch_of(x%nodes(pa)%open_lo, x%nodes(pb)%close_hi, open_tag(x, pa) // &
                    walked(d, a%para, part_of(a%para, AT_START, a)) // change_mark("change", id) // &
                    walked(d, b%para, part_of(b%para, b, AT_END)) // close_tag(x, pa))]
            end if
        end associate
        call commit(d, 1, patches, st)
    end subroutine tracked_delete

    logical function tracked_ok(d, para, st)
        !! Changes are tracked in the text's body (content.xml).
        class(odt_t), intent(in) :: d
        integer, intent(in) :: para
        type(status_t), intent(out) :: st
        tracked_ok = d%paras(para)%part == 1
        if (.not. tracked_ok) st = status_fail(STD_ERR_ARGUMENT, "changes in headers and footers are not tracked")
    end function tracked_ok

    subroutine change_region(d, kind, author, content, id, patches)
        !! A new changed region (an insertion or a deletion with its content)
        !! by the author now, at the end of the text's tracked changes, which
        !! are made where it has none; its id.
        class(odt_t), intent(in) :: d
        character(*), intent(in) :: kind, author, content
        character(len=:), allocatable, intent(out) :: id
        type(xml_patch_t), allocatable, intent(inout) :: patches(:)
        character(len=:), allocatable :: reg, tp
        integer :: n, body, otext, tc
        n = 1
        do
            id = "ct" // num_text(real(n))
            if (index(d%xml(1)%text, '"' // id // '"') == 0) exit
            n = n + 1
        end do
        tp = prefix_of(d, 1)
        reg = "<" // tp // ':changed-region xml:id="' // id // '" ' // tp // ':id="' // id // '"><' // tp // ":" // &
            kind // "><office:change-info><dc:creator>" // xml_escape(author) // "</dc:creator><dc:date>" // &
            iso_now() // "</dc:date></office:change-info>" // content // "</" // tp // ":" // kind // "></" // tp // &
            ":changed-region>"
        associate (x => d%xml(1))
            ! the Dublin Core namespace of the author and date, where missing
            if (xml_ns_number(x, "http://purl.org/dc/elements/1.1/") == 0) &
                patches = [patches, patch_of(x%nodes(x%root)%open_hi, x%nodes(x%root)%open_hi - 1, &
                ' xmlns:dc="http://purl.org/dc/elements/1.1/"')]
            body = find(d, 1, x%root, N_OFFICE, "body")
            otext = find(d, 1, body, N_OFFICE, "text")
            tc = find(d, 1, otext, N_TEXT, "tracked-changes")
            if (tc > 0) then
                if (x%nodes(tc)%close_lo == x%nodes(tc)%open_lo) then
                    patches = [patches, patch_of(x%nodes(tc)%open_lo, x%nodes(tc)%close_hi, open_tag(x, tc) // reg // &
                        close_tag(x, tc))]
                else
                    patches = [patches, patch_of(x%nodes(tc)%close_lo, x%nodes(tc)%close_lo - 1, reg)]
                end if
            else
                patches = [patches, patch_of(x%nodes(otext)%open_hi + 1, x%nodes(otext)%open_hi, "<" // tp // &
                    ":tracked-changes>" // reg // "</" // tp // ":tracked-changes>")]
            end if
        end associate
    end subroutine change_region

    function change_mark(local, id) result(s)
        character(*), intent(in) :: local, id
        character(len=:), allocatable :: s
        s = '<text:' // local // ' text:change-id="' // id // '"/>'
    end function change_mark

    function iso_now() result(s)
        !! The time now as xsd:dateTime.
        character(len=:), allocatable :: s
        integer :: v(8)
        character(len=19) :: buf
        call date_and_time(values=v)
        write (buf, '(i4.4,"-",i2.2,"-",i2.2,"T",i2.2,":",i2.2,":",i2.2)') v(1), v(2), v(3), v(5), v(6), v(7)
        s = buf
    end function iso_now

    integer function find_mark(d, id, local) result(m)
        !! The change mark of region id (change-start, change-end, change).
        class(odt_t), intent(in) :: d
        character(*), intent(in) :: id, local
        do m = 1, d%xml(1)%n
            if (d%xml(1)%nodes(m)%kind /= XML_ELEMENT) cycle
            if (xml_local(d%xml(1), m) /= local) cycle
            if (attr(d, 1, m, "text:change-id") == id) return
        end do
        m = 0
    end function find_mark

    integer function para_of_node(d, e) result(p)
        !! The paragraph whose element holds node e, 0 if none.
        class(odt_t), intent(in) :: d
        integer, intent(in) :: e
        integer :: a
        p = 0
        a = e
        do while (a > 0)
            if (d%xml(1)%nodes(a)%kind == XML_ELEMENT) then
                if (xml_local(d%xml(1), a) == "p" .or. xml_local(d%xml(1), a) == "h") exit
            end if
            a = d%xml(1)%nodes(a)%parent
        end do
        if (a == 0) return
        do p = 1, d%n_paras
            if (d%paras(p)%part == 1 .and. d%paras(p)%node == a) return
        end do
        p = 0
    end function para_of_node

    type(edit_place_t) function place_before(d, para, e) result(p)
        !! The place just before element e in paragraph para: the start of
        !! the first run after it, else the paragraph's end.
        class(odt_t), intent(in) :: d
        integer, intent(in) :: para, e
        integer :: r
        p = edit_place_t(para, AT_END, 0)
        do r = d%paras(para)%first_run, d%paras(para)%first_run + d%paras(para)%n_runs - 1
            if (d%runs(r)%part /= 1 .or. d%runs(r)%node <= 0) cycle
            if (d%xml(1)%nodes(d%runs(r)%node)%open_lo > d%xml(1)%nodes(e)%open_lo) then
                p = edit_place_t(para, r, 0)
                return
            end if
        end do
    end function place_before

    logical function in_range(d, g, first, last)
        !! Region g has a mark in paragraphs first..last (0 and 0: any).
        class(odt_t), intent(in) :: d
        integer, intent(in) :: g, first, last
        integer :: m, p
        character(len=:), allocatable :: id
        in_range = first == 0 .and. last == 0
        if (in_range) return
        id = trim(d%region_ids(g))
        m = find_mark(d, id, "change-start")
        if (m == 0) m = find_mark(d, id, "change")
        if (m == 0) return
        p = para_of_node(d, m)
        in_range = p >= first .and. p <= last
    end function in_range

    subroutine review_region(d, g, accept, st)
        !! Region g accepted or rejected: its marks and the region go, and a
        !! rejected insertion's text, or a rejected deletion's text comes back.
        class(odt_t), intent(inout) :: d
        integer, intent(in) :: g
        logical, intent(in) :: accept
        type(status_t), intent(out) :: st
        type(xml_patch_t), allocatable :: patches(:)
        type(walk_t) :: w
        character(len=:), allocatable :: id, inner
        integer :: s1, e1, c1, p1, p2, reg, j, n, first_p, last_p, pe
        allocate (patches(0))
        id = trim(d%region_ids(g))
        reg = d%xml(1)%nodes(d%region_nodes(g))%parent
        associate (x => d%xml(1))
            patches = [patches, patch_of(x%nodes(reg)%open_lo, x%nodes(reg)%close_hi, "")]
            if (d%region_kinds(g) == CHANGE_INSERT) then
                s1 = find_mark(d, id, "change-start")
                e1 = find_mark(d, id, "change-end")
                if (accept .or. s1 == 0 .or. e1 == 0) then
                    if (s1 > 0) patches = [patches, patch_of(x%nodes(s1)%open_lo, end_of(x, s1), "")]
                    if (e1 > 0) patches = [patches, patch_of(x%nodes(e1)%open_lo, end_of(x, e1), "")]
                else
                    p1 = para_of_node(d, s1)
                    p2 = para_of_node(d, e1)
                    if (p1 == 0 .or. p2 == 0) then
                        st = status_fail(STD_ERR_ARGUMENT, "an insertion outside paragraphs")
                        return
                    end if
                    if (p1 == p2) then
                        w%n = 2
                        w%from = [edit_place_t(p1, AT_START, 0), place_before(d, p1, e1)]
                        w%to = [place_before(d, p1, s1), edit_place_t(p1, AT_END, 0)]
                        w%drop(1:2) = [s1, e1]
                        patches = [patches, para_patch(d, p1, w)]
                    else
                        if (x%nodes(d%paras(p1)%node)%parent /= x%nodes(d%paras(p2)%node)%parent) then
                            st = status_fail(STD_ERR_ARGUMENT, "an insertion across elements")
                            return
                        end if
                        w = part_of(p1, AT_START, place_before(d, p1, s1))
                        w%drop(1) = s1
                        inner = walked(d, p1, w)
                        w = part_of(p2, place_before(d, p2, e1), AT_END)
                        w%drop(1) = e1
                        pe = d%paras(p1)%node
                        patches = [patches, patch_of(x%nodes(pe)%open_lo, x%nodes(d%paras(p2)%node)%close_hi, &
                            open_tag(x, pe) // inner // walked(d, p2, w) // close_tag(x, pe))]
                    end if
                end if
            else
                c1 = find_mark(d, id, "change")
                if (c1 > 0) then
                    if (accept) then
                        patches = [patches, patch_of(x%nodes(c1)%open_lo, end_of(x, c1), "")]
                    else
                        ! the deleted paragraphs: one goes back into the line,
                        ! several split the paragraph at the mark
                        n = 0
                        first_p = 0
                        last_p = 0
                        j = x%nodes(d%region_nodes(g))%first
                        do while (j > 0)
                            if (x%nodes(j)%kind == XML_ELEMENT) then
                                if (xml_local(x, j) == "p" .or. xml_local(x, j) == "h") then
                                    n = n + 1
                                    if (first_p == 0) first_p = j
                                    last_p = j
                                end if
                            end if
                            j = x%nodes(j)%next
                        end do
                        if (n <= 1) then
                            inner = ""
                            if (first_p > 0) inner = inside(x, first_p)
                            patches = [patches, patch_of(x%nodes(c1)%open_lo, end_of(x, c1), inner)]
                        else
                            p1 = para_of_node(d, c1)
                            pe = d%paras(p1)%node
                            w = part_of(p1, AT_START, place_before(d, p1, c1))
                            w%drop(1) = c1
                            inner = open_tag(x, pe) // walked(d, p1, w) // inside(x, first_p) // close_tag(x, pe)
                            if (x%nodes(last_p)%open_lo > x%nodes(first_p)%close_hi + 1) inner = inner // &
                                x%text(x%nodes(first_p)%close_hi + 1:x%nodes(last_p)%open_lo - 1)
                            w = part_of(p1, place_before(d, p1, c1), AT_END)
                            w%drop(1) = c1
                            inner = inner // without_ids(open_tag(x, pe)) // inside(x, last_p) // walked(d, p1, w) // &
                                close_tag(x, pe)
                            patches = [patches, patch_of(x%nodes(pe)%open_lo, x%nodes(pe)%close_hi, inner)]
                        end if
                    end if
                end if
            end if
        end associate
        call commit(d, 1, patches, st)
    contains
        function inside(x, e) result(t)
            type(xml_doc_t), intent(in) :: x
            integer, intent(in) :: e
            character(len=:), allocatable :: t
            t = ""
            if (x%nodes(e)%close_lo > x%nodes(e)%open_hi + 1) t = x%text(x%nodes(e)%open_hi + 1:x%nodes(e)%close_lo - 1)
        end function inside
    end subroutine review_region

    ! --- helpers -------------------------------------------------------------

    type(xml_patch_t) function patch_of(lo, hi, text) result(p)
        !! Bytes lo..hi replaced by text (hi = lo - 1 inserts).
        integer, intent(in) :: lo, hi
        character(*), intent(in) :: text
        p%lo = lo
        p%hi = hi
        p%text = text
    end function patch_of

    function inserted(w, tp) result(s)
        type(walk_t), intent(in) :: w
        character(*), intent(in) :: tp
        character(len=:), allocatable :: s
        if (w%raw) then
            s = w%insert
        else
            s = encode(w%insert, tp)
        end if
    end function inserted

    integer function outer_list(x, e) result(l)
        !! The outermost text:list that holds element e, 0 if none.
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: e
        integer :: p
        l = 0
        p = x%nodes(e)%parent
        do while (p > 0)
            if (x%nodes(p)%kind == XML_ELEMENT) then
                if (xml_local(x, p) == "list") l = p
                if (xml_local(x, p) == "table-cell" .or. xml_local(x, p) == "text-box" .or. &
                    xml_local(x, p) == "note-body") exit
            end if
            p = x%nodes(p)%parent
        end do
    end function outer_list

    integer function ancestor(x, e, local) result(a)
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: e
        character(*), intent(in) :: local
        a = x%nodes(e)%parent
        do while (a > 0)
            if (x%nodes(a)%kind == XML_ELEMENT) then
                if (xml_local(x, a) == local) return
            end if
            a = x%nodes(a)%parent
        end do
    end function ancestor

    integer function next_element(x, e) result(c)
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: e
        c = x%nodes(e)%next
        do while (c > 0)
            if (x%nodes(c)%kind == XML_ELEMENT) return
            c = x%nodes(c)%next
        end do
    end function next_element

    integer function first_paragraph(x, e) result(p)
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: e
        p = x%nodes(e)%first
        do while (p > 0)
            if (x%nodes(p)%kind == XML_ELEMENT) then
                if (xml_local(x, p) == "p" .or. xml_local(x, p) == "h") return
            end if
            p = x%nodes(p)%next
        end do
    end function first_paragraph

    type(xml_patch_t) function unlisted(d, k, lst, first, last) result(patch)
        !! List lst rebuilt without the items that hold paragraphs
        !! first..last: their content stands on its own, the items around
        !! them stay lists that go on counting.
        class(odt_t), intent(in) :: d
        integer, intent(in) :: k, lst, first, last
        character(len=:), allocatable :: s, open_list
        logical :: in_list, chosen
        integer :: c, p, groups
        associate (x => d%xml(k))
            s = ""
            in_list = .false.
            groups = 0
            open_list = open_tag(x, lst)
            c = x%nodes(lst)%first
            do while (c > 0)
                if (x%nodes(c)%kind == XML_ELEMENT) then
                    chosen = .false.
                    do p = first, last
                        if (d%paras(p)%part /= k) cycle
                        if (d%paras(p)%node == c) chosen = .true.
                        if (ancestor(x, d%paras(p)%node, "list-item") == c) chosen = .true.
                    end do
                    if (chosen) then
                        if (in_list) s = s // close_tag(x, lst)
                        in_list = .false.
                        if (x%nodes(c)%close_lo > x%nodes(c)%open_hi + 1) &
                            s = s // x%text(x%nodes(c)%open_hi + 1:x%nodes(c)%close_lo - 1)
                    else
                        if (.not. in_list) then
                            groups = groups + 1
                            if (groups == 1) then
                                s = s // open_list
                            else
                                s = s // set_attr(without_ids(open_list), "text:continue-numbering", "true")
                            end if
                        end if
                        in_list = .true.
                        s = s // x%text(x%nodes(c)%open_lo:end_of(x, c))
                    end if
                end if
                c = x%nodes(c)%next
            end do
            if (in_list) s = s // close_tag(x, lst)
            patch%lo = x%nodes(lst)%open_lo
            patch%hi = x%nodes(lst)%close_hi
            patch%text = s
        end associate
    end function unlisted

    subroutine auto_list(d, k, kind, name, style_xml)
        !! An automatic list style of bullets or of numbers 1., 2., ... with
        !! the label at 0.635 cm and the text at 1.27 cm, as LibreOffice's.
        class(odt_t), intent(in) :: d
        integer, intent(in) :: k
        character(*), intent(in) :: kind
        character(len=:), allocatable, intent(out) :: name, style_xml
        character(len=:), allocatable :: level, props
        integer :: n
        props = '<style:list-level-properties text:list-level-position-and-space-mode="label-alignment">' // &
            '<style:list-level-label-alignment text:label-followed-by="listtab" text:list-tab-stop-position=' // &
            '"1.27cm" fo:text-indent="-0.635cm" fo:margin-left="1.27cm"/></style:list-level-properties>'
        if (kind == "bullet") then
            level = '<text:list-level-style-bullet text:level="1" text:bullet-char="' // achar(226) // achar(128) // &
                achar(162) // '">' // props // '</text:list-level-style-bullet>'
        else
            level = '<text:list-level-style-number text:level="1" style:num-suffix="." style:num-format="1">' // &
                props // '</text:list-level-style-number>'
        end if
        style_xml = ""
        do n = 1, d%n_styles
            if (d%styles(n)%doc /= k) cycle
            if (xml_local(d%xml(k), d%styles(n)%node) /= "list-style") cycle
            if (.not. in_automatic(d, n)) cycle
            if (own_children(d, n) == level) then
                name = trim(d%styles(n)%name)
                return
            end if
        end do
        n = 1
        do
            name = "L" // num_text(real(n))
            if (all(d%styles(1:d%n_styles)%name /= name)) exit
            n = n + 1
        end do
        style_xml = '<text:list-style style:name="' // name // '">' // level // '</text:list-style>'
    end subroutine auto_list

    subroutine commit(d, k, patches, st)
        !! The patches applied to part k and the model read again.
        class(odt_t), intent(inout) :: d
        integer, intent(in) :: k
        type(xml_patch_t), intent(in) :: patches(:)
        type(status_t), intent(out) :: st
        character(len=:), allocatable :: text
        text = xml_serialize(d%xml(k), patches)
        if (k == 1) then
            call odt_reload(d, text, d%xml(2)%text, st)
        else
            call odt_reload(d, d%xml(1)%text, text, st)
        end if
    end subroutine commit

    logical function para_ok(d, para, st)
        !! An editable paragraph of the text (not a spreadsheet's).
        class(odt_t), intent(in) :: d
        integer, intent(in) :: para
        type(status_t), intent(out) :: st
        para_ok = para >= 1 .and. para <= d%n_paras
        if (.not. para_ok) then
            st = status_fail(STD_ERR_ARGUMENT, "no such paragraph")
            return
        end if
        para_ok = d%paras(para)%node > 0
        if (.not. para_ok) st = status_fail(STD_ERR_ARGUMENT, "the paragraph has no element to edit")
    end function para_ok

    type(edit_place_t) function normal(d, at) result(p)
        !! Run 0 of a paragraph with runs as its first run's start, and an
        !! offset inside a UTF-8 sequence moved back to the character's start.
        class(odt_t), intent(in) :: d
        type(edit_place_t), intent(in) :: at
        p = at
        if (p%para < 1 .or. p%para > d%n_paras) return
        if (p%run == 0 .and. d%paras(p%para)%n_runs > 0) then
            p%run = d%paras(p%para)%first_run
            p%offset = 0
        end if
        if (p%run < 1 .or. p%run > d%n_runs) return
        p%offset = max(0, min(p%offset, doc_run_length(d, p%run)))
        if (d%runs(p%run)%kind /= RUN_TEXT .or. .not. allocated(d%runs(p%run)%text)) return
        do while (p%offset > 0 .and. p%offset < len(d%runs(p%run)%text))
            if (iand(iachar(d%runs(p%run)%text(p%offset + 1:p%offset + 1)), 192) /= 128) exit
            p%offset = p%offset - 1
        end do
    end function normal

    logical function later(a, b)
        type(edit_place_t), intent(in) :: a, b
        later = a%para > b%para .or. (a%para == b%para .and. (a%run > b%run .or. (a%run == b%run .and. &
            a%offset > b%offset)))
    end function later

    function open_tag(x, e) result(s)
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: e
        character(len=:), allocatable :: s
        s = x%text(x%nodes(e)%open_lo:x%nodes(e)%open_hi)
        ! an empty element's tag opens it for content
        if (x%nodes(e)%close_lo == x%nodes(e)%open_lo) s = s(:len(s) - 2) // ">"
    end function open_tag

    function close_tag(x, e) result(s)
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: e
        character(len=:), allocatable :: s
        s = "</" // xml_name(x, e) // ">"
    end function close_tag

    integer function end_of(x, e) result(hi)
        !! The last byte of a node.
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: e
        hi = x%nodes(e)%close_hi
        if (x%nodes(e)%kind /= XML_ELEMENT .or. hi < x%nodes(e)%open_lo) hi = x%nodes(e)%open_hi
    end function end_of

    logical function items_join(x, pa, pb)
        !! Paragraph pa ends a list item and pb alone fills a later item of
        !! the same list, as Enter at the end of an item makes them.
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: pa, pb
        integer :: la, lb
        la = x%nodes(pa)%parent
        lb = x%nodes(pb)%parent
        items_join = .false.
        if (la <= 0 .or. lb <= 0) return
        if (xml_local(x, la) /= "list-item" .or. xml_local(x, lb) /= "list-item") return
        if (x%nodes(la)%parent /= x%nodes(lb)%parent) return
        items_join = last_element(x, la) == pa .and. last_element(x, lb) == pb .and. first_element(x, lb) == pb
    end function items_join

    integer function first_element(x, e) result(c)
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: e
        c = x%nodes(e)%first
        do while (c > 0)
            if (x%nodes(c)%kind == XML_ELEMENT) return
            c = x%nodes(c)%next
        end do
    end function first_element

    integer function last_element(x, e) result(c)
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: e
        integer :: j
        c = 0
        j = x%nodes(e)%first
        do while (j > 0)
            if (x%nodes(j)%kind == XML_ELEMENT) c = j
            j = x%nodes(j)%next
        end do
    end function last_element

    function prefix_of(d, k) result(tp)
        !! The prefix of the text namespace in part k.
        class(odt_t), intent(in) :: d
        integer, intent(in) :: k
        character(len=:), allocatable :: tp
        integer :: e
        tp = "text"
        e = find(d, k, d%xml(k)%root, N_OFFICE, "body")
        if (e > 0) then
            e = find(d, k, e, N_OFFICE, "text")
            if (e > 0) then
                e = d%xml(k)%nodes(e)%first
                do while (e > 0)
                    if (d%xml(k)%nodes(e)%kind == XML_ELEMENT) then
                        if (d%xml(k)%nodes(e)%ns == d%ns(k, N_TEXT) .and. index(xml_name(d%xml(k), e), ":") > 0) then
                            tp = xml_name(d%xml(k), e)
                            tp = tp(:index(tp, ":") - 1)
                            return
                        end if
                    end if
                    e = d%xml(k)%nodes(e)%next
                end do
            end if
        end if
    end function prefix_of

    function span_open(tp, style) result(s)
        character(*), intent(in) :: tp, style
        character(len=:), allocatable :: s
        s = "<" // tp // ':span ' // tp // ':style-name="' // xml_escape(style, attribute=.true.) // '">'
    end function span_open

    real function real_of(s)
        character(*), intent(in) :: s
        integer :: ios
        read (s, *, iostat=ios) real_of
        if (ios /= 0) real_of = 0
    end function real_of

    function num_text(v) result(s)
        !! A number without trailing zeros: 12, 10.5, -0.25.
        real, intent(in) :: v
        character(len=:), allocatable :: s
        character(len=32) :: buf
        write (buf, '(f0.3)') v
        s = trim(buf)
        do while (s(len(s):len(s)) == "0")
            s = s(:len(s) - 1)
        end do
        if (s(len(s):len(s)) == ".") s = s(:len(s) - 1)
        if (len(s) == 0 .or. s == "-") then
            s = "0"
        else if (s(1:1) == ".") then
            s = "0" // s
        else if (len(s) > 1) then
            if (s(1:2) == "-.") s = "-0" // s(2:)
        end if
    end function num_text

end submodule fortodf_editable
