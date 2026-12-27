module fortodf_text
    !! OpenDocument text documents (.odt) read into the common document model
    !! (fortdoc): paragraphs and headings with their styles resolved through
    !! their parents and the default style, spans, spaces, tabs, line
    !! breaks, links, lists with their labels and indents, tables with
    !! spanned and covered cells, footnotes and endnotes, pictures and text
    !! frames, page numbers, the page layout of the first master page with
    !! its header and footer. Lengths become twips, font sizes half points.
    !! Spreadsheets (.ods) become the model's sheets: cells with the text
    !! LibreOffice stored for them, their cell styles, column widths, row
    !! heights, spans, print ranges and each table's page style.
    use iso_fortran_env, only: int8, int64
    use fortstd, only: status_t, status_fail, STD_ERR_FORMAT, STD_ERR_IO, read_file, utf8_encode, utf8_next
    use fortstd_xml, only: xml_doc_t, xml_parse, xml_attr, xml_has_attr, xml_local, xml_next, xml_content, &
        xml_ns_number, xml_is, XML_ELEMENT, XML_TEXT, XML_CDATA, xml_patch_t, xml_serialize, xml_escape
    use fortzip, only: zip_archive_t, zip_open, zip_read, ZIP_OK
    use fortdoc
    use fortdoc_edit, only: editable_t, edit_place_t
    use fortodf_units, only: odf_twips, odf_percent, odf_color, odf_is_percent
    use fortodf_chart, only: odf_chart_read, is_odf_chart
    use fortmath_markup, only: mathml_parse
    use fortdoc_symbol, only: symbol_unicode
    implicit none
    private
    public :: odt_t, odt_open, odt_open_file, ods_set_cell, ods_insert

    character(*), parameter :: NS_OFFICE = "urn:oasis:names:tc:opendocument:xmlns:office:1.0", &
        NS_STYLE = "urn:oasis:names:tc:opendocument:xmlns:style:1.0", &
        NS_TEXT = "urn:oasis:names:tc:opendocument:xmlns:text:1.0", &
        NS_TABLE = "urn:oasis:names:tc:opendocument:xmlns:table:1.0", &
        NS_DRAW = "urn:oasis:names:tc:opendocument:xmlns:drawing:1.0", &
        NS_FO = "urn:oasis:names:tc:opendocument:xmlns:xsl-fo-compatible:1.0", &
        NS_SVG = "urn:oasis:names:tc:opendocument:xmlns:svg-compatible:1.0", &
        NS_LOEXT = "urn:org:documentfoundation:names:experimental:office:xmlns:loext:1.0", &
        NS_PRES = "urn:oasis:names:tc:opendocument:xmlns:presentation:1.0"
    integer, parameter :: N_OFFICE = 1, N_STYLE = 2, N_TEXT = 3, N_TABLE = 4, N_DRAW = 5, NFO = 6, NSVG = 7, &
        N_LOEXT = 8, N_PRES = 9
    integer, parameter :: EMU_PER_TWIP = 635
    ! the largest sheet LibreOffice opens
    integer, parameter :: MAX_COLS = 16384, MAX_ROWS = 1048576

    type :: ostyle_t
        !! A named style: its family, parent and element, resolved on demand.
        character(len=128) :: name = "", family = "", parent = "", list_style = "", master = ""
        integer :: doc = 0, node = 0
        logical :: resolved = .false., resolving = .false.
        type(rprops_t) :: rp
        type(pprops_t) :: pp
        type(tcprops_t) :: tc
        ! tables and their columns and rows: width (twips), relative width,
        ! alignment, row height and whether it is a minimum
        integer :: width = 0, rel_width = 0, align = 0, row_height = 0
        logical :: row_min = .true.
        ! graphics: wrap, anchors, alignment
        character(len=16) :: wrap = "", h_rel = "", v_rel = "", h_pos = "", v_pos = ""
        logical :: background = .false.
    end type ostyle_t

    type :: counter_t
        character(len=128) :: list = ""
        integer :: value(10) = 0
    end type counter_t

    type, public :: added_t
        !! A part an edit added to the package (a picture), by name.
        character(len=:), allocatable :: name, data
    end type added_t

    type, extends(editable_t) :: odt_t
        !! An OpenDocument text: the common model with the package and its
        !! content and styles XML.
        type(zip_archive_t) :: zip
        type(xml_doc_t) :: xml(2)            ! 1 content.xml, 2 styles.xml
        integer :: ns(2, 9) = 0
        type(ostyle_t), allocatable :: styles(:)
        integer :: n_styles = 0
        character(len=128), allocatable :: face_names(:), face_families(:)
        ! the text styles of the footnotes' and endnotes' own number marks
        character(len=128) :: mark_style(2) = ""
        type(counter_t), allocatable :: counters(:)
        integer :: n_lists = 0
        ! tab stops counted from the paragraph's indent (LibreOffice's default)
        logical :: tabs_from_indent = .true.
        ! notes and text boxes met in a paragraph, read once its runs are
        ! complete: the note or run, the document and the element
        integer, allocatable :: pending(:, :)
        integer :: n_pending = 0
        ! spreadsheets: the cell style names behind d%cell_styles
        character(len=128), allocatable :: cell_style_names(:)
        ! content.xml (1) and styles.xml (2) changed by edits, saved anew
        logical :: edited(2) = .false.
        ! parts edits added, saved with the package and listed in its manifest
        type(added_t), allocatable :: added(:)
        ! tracked changes: each changed region's id, kind (CHANGE_INSERT,
        ! CHANGE_DELETE, 0 for other changes), author and element; while
        ! reading, the change and author of the text being read
        character(len=64), allocatable :: region_ids(:), region_authors(:)
        integer, allocatable :: region_kinds(:), region_nodes(:)
        integer :: change_now = CHANGE_NONE
        ! the paragraph breaks of deletions in the paragraph being read: the
        ! run each starts with and the region's paragraph after the break
        integer, allocatable :: breaks(:, :)
        integer :: n_breaks = 0
        ! the comment whose range is being read, and the names of the
        ! comments' ranges by comment
        integer :: comment_now = 0
        ! sections while reading the body: the last that starts a page, the
        ! body's size where the current one starts, whether a text:section
        ! is being read or has just ended
        integer :: page_section = 1, section_start = 0
        logical :: in_body = .false., in_section = .false., after_section = .false.
        ! the section of each master page, by its style
        type(section_t), allocatable :: masters(:)
        logical, allocatable :: master_read(:)
        character(len=64), allocatable :: comment_names(:)
        character(len=64) :: author_now = ""
    contains
        procedure :: image => odt_image
        ! the format-independent edits (fortdoc_edit), in fortodf_editable
        procedure :: insert => odt_e_insert
        procedure :: delete => odt_e_delete
        procedure :: split => odt_e_split
        procedure :: format => odt_e_format
        procedure :: para_style => odt_e_para_style
        procedure :: para_prop => odt_e_para_prop
        procedure :: list => odt_e_list
        procedure :: review => odt_e_review
        procedure :: insert_picture => odt_e_insert_picture
        procedure :: insert_table => odt_e_insert_table
        procedure :: insert_row => odt_e_insert_row
        procedure :: delete_row => odt_e_delete_row
        procedure :: save => odt_e_save
        procedure :: part_count => odt_e_part_count
        procedure :: part_text => odt_e_part_text
        procedure :: restore => odt_e_restore
    end type odt_t

    interface
        module subroutine odt_e_insert(d, at, text, st, author)
            class(odt_t), intent(inout) :: d
            type(edit_place_t), intent(in) :: at
            character(*), intent(in) :: text
            type(status_t), intent(out) :: st
            character(*), intent(in), optional :: author
        end subroutine odt_e_insert
        module subroutine odt_e_delete(d, from, to, st, author)
            class(odt_t), intent(inout) :: d
            type(edit_place_t), intent(in) :: from, to
            type(status_t), intent(out) :: st
            character(*), intent(in), optional :: author
        end subroutine odt_e_delete
        module subroutine odt_e_split(d, at, st, author)
            class(odt_t), intent(inout) :: d
            type(edit_place_t), intent(in) :: at
            type(status_t), intent(out) :: st
            character(*), intent(in), optional :: author
        end subroutine odt_e_split
        module subroutine odt_e_format(d, from, to, prop, value, st)
            class(odt_t), intent(inout) :: d
            type(edit_place_t), intent(in) :: from, to
            integer, intent(in) :: prop
            character(*), intent(in) :: value
            type(status_t), intent(out) :: st
        end subroutine odt_e_format
        module subroutine odt_e_para_style(d, para, style, st)
            class(odt_t), intent(inout) :: d
            integer, intent(in) :: para
            character(*), intent(in) :: style
            type(status_t), intent(out) :: st
        end subroutine odt_e_para_style
        module subroutine odt_e_para_prop(d, para, prop, value, st)
            class(odt_t), intent(inout) :: d
            integer, intent(in) :: para, prop
            character(*), intent(in) :: value
            type(status_t), intent(out) :: st
        end subroutine odt_e_para_prop
        module subroutine odt_e_list(d, first, last, kind, st)
            class(odt_t), intent(inout) :: d
            integer, intent(in) :: first, last
            character(*), intent(in) :: kind
            type(status_t), intent(out) :: st
        end subroutine odt_e_list
        module subroutine odt_e_review(d, accept, first, last, st)
            class(odt_t), intent(inout) :: d
            logical, intent(in) :: accept
            integer, intent(in) :: first, last
            type(status_t), intent(out) :: st
        end subroutine odt_e_review
        module subroutine odt_e_insert_picture(d, at, bytes, ext, cx, cy, st)
            class(odt_t), intent(inout) :: d
            type(edit_place_t), intent(in) :: at
            integer(int8), intent(in) :: bytes(:)
            character(*), intent(in) :: ext
            integer(int64), intent(in) :: cx, cy
            type(status_t), intent(out) :: st
        end subroutine odt_e_insert_picture
        module subroutine odt_e_insert_table(d, para, rows, cols, st)
            class(odt_t), intent(inout) :: d
            integer, intent(in) :: para, rows, cols
            type(status_t), intent(out) :: st
        end subroutine odt_e_insert_table
        module subroutine odt_e_insert_row(d, para, below, st)
            class(odt_t), intent(inout) :: d
            integer, intent(in) :: para
            logical, intent(in) :: below
            type(status_t), intent(out) :: st
        end subroutine odt_e_insert_row
        module subroutine odt_e_delete_row(d, para, st)
            class(odt_t), intent(inout) :: d
            integer, intent(in) :: para
            type(status_t), intent(out) :: st
        end subroutine odt_e_delete_row
        module subroutine odt_e_save(d, path, st)
            class(odt_t), intent(in) :: d
            character(*), intent(in) :: path
            type(status_t), intent(out) :: st
        end subroutine odt_e_save
        module integer function odt_e_part_count(d)
            class(odt_t), intent(in) :: d
        end function odt_e_part_count
        module subroutine odt_e_part_text(d, k, name, text)
            class(odt_t), intent(in) :: d
            integer, intent(in) :: k
            character(len=:), allocatable, intent(out) :: name, text
        end subroutine odt_e_part_text
        module subroutine odt_e_restore(d, name, text, st)
            class(odt_t), intent(inout) :: d
            character(*), intent(in) :: name, text
            type(status_t), intent(out) :: st
        end subroutine odt_e_restore
    end interface


contains

    ! --- opening -------------------------------------------------------------

    subroutine odt_open_file(path, d, st)
        !! The OpenDocument text in file `path`.
        character(*), intent(in) :: path
        type(odt_t), intent(out) :: d
        type(status_t), intent(out) :: st
        integer(int8), allocatable :: bytes(:)
        call read_file(path, bytes, st)
        if (.not. st%ok()) return
        call odt_open(bytes, d, st)
    end subroutine odt_open_file

    subroutine odt_open(bytes, d, st)
        !! The OpenDocument text held in `bytes`.
        integer(int8), intent(in) :: bytes(:)
        type(odt_t), intent(out) :: d
        type(status_t), intent(out) :: st
        character(len=:), allocatable :: content, styles
        integer :: zst
        call zip_open(bytes, d%zip, zst)
        if (zst /= ZIP_OK) then
            st = status_fail(STD_ERR_FORMAT, "not a zip package")
            return
        end if
        call part(d, "content.xml", content, st)
        if (.not. st%ok()) return
        call part(d, "styles.xml", styles, st)
        if (.not. st%ok()) styles = "<office:document-styles xmlns:office='" // NS_OFFICE // "'/>"
        call odt_load(d, content, styles, st)
    end subroutine odt_open

    subroutine odt_load(d, content, styles, st)
        !! The model read from the texts of content.xml and styles.xml.
        type(odt_t), intent(inout) :: d
        character(*), intent(in) :: content, styles
        type(status_t), intent(out) :: st
        integer :: k, office_text
        call xml_parse(content, d%xml(1), st)
        if (.not. st%ok()) return
        call xml_parse(styles, d%xml(2), st)
        if (.not. st%ok()) return
        do k = 1, 2
            d%ns(k, N_OFFICE) = xml_ns_number(d%xml(k), NS_OFFICE)
            d%ns(k, N_STYLE) = xml_ns_number(d%xml(k), NS_STYLE)
            d%ns(k, N_TEXT) = xml_ns_number(d%xml(k), NS_TEXT)
            d%ns(k, N_TABLE) = xml_ns_number(d%xml(k), NS_TABLE)
            d%ns(k, N_DRAW) = xml_ns_number(d%xml(k), NS_DRAW)
            d%ns(k, NFO) = xml_ns_number(d%xml(k), NS_FO)
            d%ns(k, NSVG) = xml_ns_number(d%xml(k), NS_SVG)
            d%ns(k, N_LOEXT) = xml_ns_number(d%xml(k), NS_LOEXT)
            d%ns(k, N_PRES) = xml_ns_number(d%xml(k), NS_PRES)
        end do
        call settings(d)
        allocate (d%styles(64), d%face_names(0), d%face_families(0), d%counters(0))
        allocate (d%runs(256), d%paras(64), d%tables(8), d%blocks(64), d%body(0), d%sections(0))
        allocate (d%notes(8), d%comments(0))
        ! LibreOffice's layout is Word 2013's in the rules the layout follows
        d%compat = 15
        do k = 2, 1, -1
            call collect(d, k, d%xml(k)%root)
        end do
        call defaults(d)
        call page_setup(d)
        office_text = find(d, 1, d%xml(1)%root, N_OFFICE, "body")
        if (find(d, 1, office_text, N_OFFICE, "spreadsheet") > 0) then
            call sheets_of(d, find(d, 1, office_text, N_OFFICE, "spreadsheet"))
            return
        end if
        if (find(d, 1, office_text, N_OFFICE, "presentation") > 0) then
            call presentation_of(d, find(d, 1, office_text, N_OFFICE, "presentation"))
            return
        end if
        if (office_text > 0) office_text = find(d, 1, office_text, N_OFFICE, "text")
        if (office_text == 0) then
            st = status_fail(STD_ERR_FORMAT, "no office:text or office:spreadsheet in content.xml")
            return
        end if
        call regions_of(d, find(d, 1, office_text, N_TEXT, "tracked-changes"))
        d%in_body = .true.
        call blocks_of(d, 1, office_text, d%body, 0)
        d%in_body = .false.
        d%sections(size(d%sections))%last_block = size(d%body)
        ! even pages have their own headers where a page style the body
        ! uses gives them
        do k = 1, size(d%sections)
            if (size(d%sections(k)%even_header_blocks) + size(d%sections(k)%even_footer_blocks) > 0) &
                d%even_odd = .true.
        end do
    end subroutine odt_load

    subroutine odt_reload(d, content, styles, st)
        !! The model read again from new texts of content.xml and styles.xml;
        !! a text that differs from the one read is saved anew.
        type(odt_t), intent(inout) :: d
        character(*), intent(in) :: content, styles
        type(status_t), intent(out) :: st
        type(zip_archive_t), allocatable :: zip
        type(added_t), allocatable :: added(:)
        character(len=:), allocatable :: c, s
        logical :: edited(2)
        ! copies, as the texts may be the model's own
        c = content
        s = styles
        edited = d%edited
        if (content /= d%xml(1)%text .or. len(content) /= len(d%xml(1)%text)) edited(1) = .true.
        if (styles /= d%xml(2)%text .or. len(styles) /= len(d%xml(2)%text)) edited(2) = .true.
        allocate (zip, source=d%zip)
        if (allocated(d%added)) call move_alloc(d%added, added)
        call clear(d)
        d%zip = zip
        d%edited = edited
        if (allocated(added)) call move_alloc(added, d%added)
        call odt_load(d, c, s, st)
    end subroutine odt_reload

    subroutine clear(d)
        type(odt_t), intent(out) :: d
    end subroutine clear

    subroutine regions_of(d, tc)
        !! The changed regions of text:tracked-changes tc: insertions and
        !! deletions with their authors.
        type(odt_t), intent(inout) :: d
        integer, intent(in) :: tc
        integer :: c, e, n, info, who
        n = 0
        allocate (d%region_ids(0), d%region_authors(0), d%region_kinds(0), d%region_nodes(0))
        if (tc == 0) return
        c = d%xml(1)%nodes(tc)%first
        do while (c > 0)
            if (is(d, 1, c, N_TEXT, "changed-region")) then
                e = d%xml(1)%nodes(c)%first
                do while (e > 0)
                    if (d%xml(1)%nodes(e)%kind == XML_ELEMENT) exit
                    e = d%xml(1)%nodes(e)%next
                end do
                if (e > 0) then
                    info = find(d, 1, e, N_OFFICE, "change-info")
                    who = 0
                    if (info > 0) who = first_named(d, info, "creator")
                    d%region_ids = [character(len=64) :: d%region_ids, attr(d, 1, c, "text:id")]
                    if (len(attr(d, 1, c, "text:id")) == 0) d%region_ids(size(d%region_ids)) = attr(d, 1, c, "xml:id")
                    d%region_authors = [character(len=64) :: d%region_authors, xml_content(d%xml(1), who)]
                    select case (xml_local(d%xml(1), e))
                    case ("insertion"); d%region_kinds = [d%region_kinds, CHANGE_INSERT]
                    case ("deletion"); d%region_kinds = [d%region_kinds, CHANGE_DELETE]
                    case default; d%region_kinds = [d%region_kinds, CHANGE_NONE]
                    end select
                    d%region_nodes = [d%region_nodes, e]
                end if
            end if
            c = d%xml(1)%nodes(c)%next
        end do
    contains
        integer function first_named(d, e, local) result(c)
            type(odt_t), intent(in) :: d
            integer, intent(in) :: e
            character(*), intent(in) :: local
            c = d%xml(1)%nodes(e)%first
            do while (c > 0)
                if (d%xml(1)%nodes(c)%kind == XML_ELEMENT) then
                    if (xml_local(d%xml(1), c) == local) return
                end if
                c = d%xml(1)%nodes(c)%next
            end do
        end function first_named
    end subroutine regions_of

    integer function region(d, id) result(j)
        !! The changed region of an id, 0 if none.
        type(odt_t), intent(in) :: d
        character(*), intent(in) :: id
        do j = 1, size(d%region_ids)
            if (trim(d%region_ids(j)) == id) return
        end do
        j = 0
    end function region

    subroutine settings(d)
        !! LibreOffice's layout switches of settings.xml: paragraph spacing
        !! as the larger of the two (ParaSpaceMax, off in its own documents)
        !! and tab stops counted from the indent (TabsRelativeToIndent, on).
        type(odt_t), intent(inout) :: d
        character(len=:), allocatable :: text
        type(status_t) :: st
        d%para_space_max = .false.
        d%tabs_from_indent = .true.
        call part(d, "settings.xml", text, st)
        if (.not. st%ok()) return
        d%para_space_max = item(text, "ParaSpaceMax", d%para_space_max)
        d%tabs_from_indent = item(text, "TabsRelativeToIndent", d%tabs_from_indent)
    contains
        logical function item(text, name, default) result(v)
            character(*), intent(in) :: text, name
            logical, intent(in) :: default
            integer :: at, gt
            v = default
            at = index(text, 'config:name="' // name // '"')
            if (at == 0) return
            gt = index(text(at:), ">")
            if (gt == 0) return
            v = text(at + gt:min(len(text), at + gt + 3)) == "true"
        end function item
    end subroutine settings

    subroutine part(d, name, text, st)
        type(odt_t), intent(in) :: d
        character(*), intent(in) :: name
        character(len=:), allocatable, intent(out) :: text
        type(status_t), intent(out) :: st
        integer(int8), allocatable :: data(:)
        integer :: k, zst
        text = ""
        do k = 1, d%zip%n
            if (d%zip%entries(k)%name /= name) cycle
            call zip_read(d%zip, k, data, zst)
            if (zst /= ZIP_OK) exit
            deallocate (text)
            allocate (character(len=size(data)) :: text)
            text = transfer(data, text)
            st = status_t()
            return
        end do
        st = status_fail(STD_ERR_IO, "no part " // name)
    end subroutine part

    subroutine odt_image(self, name, data, st)
        !! A picture's bytes from the package.
        class(odt_t), intent(in) :: self
        character(*), intent(in) :: name
        character(len=:), allocatable, intent(out) :: data
        type(status_t), intent(out) :: st
        integer :: k
        if (allocated(self%added)) then
            do k = 1, size(self%added)
                if (self%added(k)%name /= name) cycle
                data = self%added(k)%data
                st = status_t()
                return
            end do
        end if
        call part(self, name, data, st)
    end subroutine odt_image

    ! --- elements ------------------------------------------------------------

    logical function is(d, k, node, ns, local)
        type(odt_t), intent(in) :: d
        integer, intent(in) :: k, node, ns
        character(*), intent(in) :: local
        is = .false.
        if (node <= 0) return
        if (d%xml(k)%nodes(node)%kind /= XML_ELEMENT) return
        is = xml_is(d%xml(k), node, d%ns(k, ns), local)
    end function is

    integer function find(d, k, node, ns, local) result(c)
        !! The first child element ns:local of node, 0 if none.
        type(odt_t), intent(in) :: d
        integer, intent(in) :: k, node, ns
        character(*), intent(in) :: local
        c = 0
        if (node <= 0) return
        c = d%xml(k)%nodes(node)%first
        do while (c > 0)
            if (is(d, k, c, ns, local)) return
            c = d%xml(k)%nodes(c)%next
        end do
    end function find

    function attr(d, k, node, qname) result(v)
        type(odt_t), intent(in) :: d
        integer, intent(in) :: k, node
        character(*), intent(in) :: qname
        character(len=:), allocatable :: v
        v = ""
        if (node <= 0) return
        v = xml_attr(d%xml(k), node, qname)
    end function attr

    ! --- styles --------------------------------------------------------------

    recursive subroutine collect(d, k, node)
        !! Font faces, styles, default styles, list styles, page layouts and
        !! master pages of document k.
        type(odt_t), intent(inout) :: d
        integer, intent(in) :: k, node
        integer :: c
        c = d%xml(k)%nodes(node)%first
        do while (c > 0)
            if (d%xml(k)%nodes(c)%kind == XML_ELEMENT) then
                select case (xml_local(d%xml(k), c))
                case ("font-face-decls", "styles", "automatic-styles", "master-styles")
                    call collect(d, k, c)
                case ("font-face")
                    d%face_names = [character(len=128) :: d%face_names, attr(d, k, c, "style:name")]
                    d%face_families = [character(len=128) :: d%face_families, &
                        unquote(attr(d, k, c, "svg:font-family"))]
                    call font_entry(d, unquote(attr(d, k, c, "svg:font-family")), &
                        attr(d, k, c, "style:font-family-generic"))
                case ("style", "default-style", "list-style", "outline-style", "page-layout", "master-page")
                    call add_style(d, k, c)
                case ("notes-configuration")
                    call note_format(d, k, c)
                end select
            end if
            c = d%xml(k)%nodes(c)%next
        end do
    end subroutine collect

    subroutine note_format(d, k, c)
        !! A note class's number format, by Word's name for it.
        type(odt_t), intent(inout) :: d
        integer, intent(in) :: k, c
        character(len=16) :: f
        d%mark_style(merge(2, 1, attr(d, k, c, "text:note-class") == "endnote")) = &
            attr(d, k, c, "text:citation-body-style-name")
        select case (attr(d, k, c, "style:num-format"))
        case ("i"); f = "lowerRoman"
        case ("I"); f = "upperRoman"
        case ("a"); f = "lowerLetter"
        case ("A"); f = "upperLetter"
        case ("1"); f = "decimal"
        case default; return
        end select
        if (attr(d, k, c, "text:note-class") == "endnote") then
            d%endnote_format = f
        else
            d%footnote_format = f
        end if
    end subroutine note_format

    subroutine add_style(d, k, node)
        type(odt_t), intent(inout) :: d
        integer, intent(in) :: k, node
        type(ostyle_t), allocatable :: grown(:)
        character(len=:), allocatable :: local
        if (d%n_styles == size(d%styles)) then
            allocate (grown(2 * d%n_styles))
            grown(1:d%n_styles) = d%styles(1:d%n_styles)
            call move_alloc(grown, d%styles)
        end if
        d%n_styles = d%n_styles + 1
        local = xml_local(d%xml(k), node)
        associate (s => d%styles(d%n_styles))
            s = ostyle_t()
            s%doc = k
            s%node = node
            s%name = attr(d, k, node, "style:name")
            s%parent = attr(d, k, node, "style:parent-style-name")
            s%list_style = attr(d, k, node, "style:list-style-name")
            s%master = attr(d, k, node, "style:master-page-name")
            select case (local)
            case ("style")
                s%family = attr(d, k, node, "style:family")
            case ("default-style")
                s%family = "default-" // attr(d, k, node, "style:family")
                s%name = ""
            case ("list-style")
                s%family = "list"
            case ("outline-style")
                s%family = "outline"
                s%name = "outline"
            case ("page-layout")
                s%family = "page-layout"
            case ("master-page")
                s%family = "master-page"
                s%master = attr(d, k, node, "style:page-layout-name")
            end select
        end associate
    end subroutine add_style

    subroutine font_entry(d, family, generic)
        !! The font table entry of a face: what LibreOffice on Linux draws
        !! when the family is not installed is fontconfig's default of its
        !! generic family (Noto Serif for roman, Noto Sans Mono for modern,
        !! else Noto Sans).
        type(odt_t), intent(inout) :: d
        character(*), intent(in) :: family, generic
        character(len=64) :: alt
        if (.not. allocated(d%font_names)) then
            allocate (d%font_names(0), d%font_alts(0), d%font_classes(0), d%font_sigs(0), d%font_panose(0))
        end if
        ! fontconfig's metric aliases first, as LibreOffice finds them
        select case (family)
        case ("Arial", "Helvetica", "Arial Unicode MS", "Helvetica Neue")
            alt = "Liberation Sans"
        case ("Times New Roman", "Times", "Times Roman")
            alt = "Liberation Serif"
        case ("Courier New", "Courier")
            alt = "Liberation Mono"
        case ("Calibri")
            alt = "Carlito"
        case ("Cambria")
            alt = "Caladea"
        case default
            select case (generic)
            case ("roman"); alt = "Noto Serif"
            case ("modern"); alt = "Noto Sans Mono"
            case default; alt = "Noto Sans"
            end select
        end select
        d%font_names = [character(len=64) :: d%font_names, family]
        d%font_alts = [character(len=64) :: d%font_alts, alt]
        d%font_classes = [character(len=64) :: d%font_classes, generic]
        d%font_sigs = [d%font_sigs, .false.]
        d%font_panose = [d%font_panose, .false.]
    end subroutine font_entry

    integer function style_of(d, family, name) result(j)
        !! The style of that family and name, 0 if none; automatic styles of
        !! content.xml (collected last) win over those of styles.xml.
        type(odt_t), intent(in) :: d
        character(*), intent(in) :: family, name
        do j = d%n_styles, 1, -1
            if (trim(d%styles(j)%family) == family .and. trim(d%styles(j)%name) == name) return
        end do
        j = 0
    end function style_of

    recursive subroutine resolve(d, j)
        !! Style j's properties over its parent's (or the family's default
        !! style's), sizes in percent of the parent's size.
        type(odt_t), intent(inout) :: d
        integer, intent(in) :: j
        integer :: p
        type(rprops_t) :: rp
        type(pprops_t) :: pp
        type(tcprops_t) :: tc
        if (j <= 0) return
        if (d%styles(j)%resolved .or. d%styles(j)%resolving) return
        d%styles(j)%resolving = .true.
        rp = d%default_rp
        pp = d%default_pp
        tc = tcprops_t()
        p = 0
        if (len_trim(d%styles(j)%parent) > 0) p = style_of(d, trim(d%styles(j)%family), trim(d%styles(j)%parent))
        if (p == 0 .and. d%styles(j)%family(1:min(8, len_trim(d%styles(j)%family))) /= "default-") &
            p = style_of(d, "default-" // trim(d%styles(j)%family), "")
        if (p > 0 .and. p /= j) then
            call resolve(d, p)
            rp = d%styles(p)%rp
            pp = d%styles(p)%pp
            tc = d%styles(p)%tc
            if (len_trim(d%styles(j)%list_style) == 0) d%styles(j)%list_style = d%styles(p)%list_style
        end if
        call read_props(d, d%styles(j)%doc, d%styles(j)%node, rp, pp, tc, d%styles(j))
        d%styles(j)%rp = rp
        d%styles(j)%pp = pp
        d%styles(j)%tc = tc
        d%styles(j)%resolved = .true.
        d%styles(j)%resolving = .false.
    end subroutine resolve

    subroutine read_props(d, k, node, rp, pp, tc, s)
        !! The text, paragraph, cell, table, column, row and graphic properties
        !! of a style element applied over rp, pp and tc.
        type(odt_t), intent(in) :: d
        integer, intent(in) :: k, node
        type(rprops_t), intent(inout) :: rp
        type(pprops_t), intent(inout) :: pp
        type(tcprops_t), intent(inout) :: tc
        type(ostyle_t), intent(inout) :: s
        integer :: c
        c = d%xml(k)%nodes(node)%first
        do while (c > 0)
            if (d%xml(k)%nodes(c)%kind == XML_ELEMENT) then
                select case (xml_local(d%xml(k), c))
                case ("text-properties")
                    call text_props(d, k, c, rp)
                case ("paragraph-properties")
                    call para_props(d, k, c, pp)
                case ("table-cell-properties")
                    call cell_props(d, k, c, tc)
                case ("table-properties")
                    s%width = odf_twips(attr(d, k, c, "style:width"))
                    select case (attr(d, k, c, "table:align"))
                    case ("center"); s%align = ALIGN_CENTER
                    case ("right"); s%align = ALIGN_RIGHT
                    case default; s%align = ALIGN_LEFT
                    end select
                    if (len(attr(d, k, c, "fo:margin-left")) > 0) s%rel_width = odf_twips(attr(d, k, c, "fo:margin-left"))
                case ("table-column-properties")
                    s%width = odf_twips(attr(d, k, c, "style:column-width"))
                    s%rel_width = int(odf_percent(trim(attr(d, k, c, "style:rel-column-width")) // "%"))
                    if (s%rel_width == 0) s%rel_width = rel_number(attr(d, k, c, "style:rel-column-width"))
                case ("table-row-properties")
                    if (len(attr(d, k, c, "style:row-height")) > 0) then
                        s%row_height = odf_twips(attr(d, k, c, "style:row-height"))
                        s%row_min = .false.
                    else if (len(attr(d, k, c, "style:min-row-height")) > 0) then
                        s%row_height = odf_twips(attr(d, k, c, "style:min-row-height"))
                    end if
                case ("graphic-properties")
                    s%wrap = attr(d, k, c, "style:wrap")
                    s%h_rel = attr(d, k, c, "style:horizontal-rel")
                    s%v_rel = attr(d, k, c, "style:vertical-rel")
                    s%h_pos = attr(d, k, c, "style:horizontal-pos")
                    s%v_pos = attr(d, k, c, "style:vertical-pos")
                    s%background = attr(d, k, c, "style:run-through") == "background"
                end select
            end if
            c = d%xml(k)%nodes(c)%next
        end do
    end subroutine read_props

    integer function rel_number(v) result(n)
        !! "1234*" as 1234.
        character(*), intent(in) :: v
        integer :: ios
        n = 0
        if (len_trim(v) < 2) return
        read (v(1:len_trim(v) - 1), *, iostat=ios) n
        if (ios /= 0) n = 0
    end function rel_number

    subroutine text_props(d, k, c, rp)
        type(odt_t), intent(in) :: d
        integer, intent(in) :: k, c
        type(rprops_t), intent(inout) :: rp
        character(len=:), allocatable :: v, lang, country
        v = attr(d, k, c, "fo:font-size")
        if (len(v) > 0) then
            if (odf_is_percent(v)) then
                if (rp%size /= UNSET) rp%size = nint(rp%size * odf_percent(v) / 100.0)
            else
                rp%size = nint(odf_twips(v) / 10.0)
            end if
        end if
        v = attr(d, k, c, "style:font-name")
        if (len(v) > 0) rp%font = face(d, v)
        v = attr(d, k, c, "fo:font-family")
        if (len(v) > 0) rp%font = unquote(v)
        v = attr(d, k, c, "style:font-name-asian")
        if (len(v) > 0) rp%font_ea = face(d, v)
        v = attr(d, k, c, "style:font-name-complex")
        if (len(v) > 0) rp%font_cs = face(d, v)
        v = attr(d, k, c, "style:font-family-asian")
        if (len(v) > 0) rp%font_ea = unquote(v)
        v = attr(d, k, c, "style:font-family-complex")
        if (len(v) > 0) rp%font_cs = unquote(v)
        ! pair kerning, on or off (Word's sets the size it starts at)
        v = attr(d, k, c, "style:letter-kerning")
        if (len(v) > 0) rp%kern = merge(2, 0, v == "true")
        v = attr(d, k, c, "fo:font-weight")
        if (len(v) > 0) rp%bold = merge(1, 0, v == "bold" .or. v == "600" .or. v == "700" .or. v == "800" &
            .or. v == "900")
        v = attr(d, k, c, "fo:font-style")
        if (len(v) > 0) rp%italic = merge(1, 0, v == "italic" .or. v == "oblique")
        v = attr(d, k, c, "style:text-underline-style")
        if (len(v) > 0) rp%underline = merge(0, 1, v == "none")
        v = attr(d, k, c, "style:text-line-through-style")
        if (len(v) > 0) rp%strike = merge(0, 1, v == "none")
        v = attr(d, k, c, "fo:color")
        if (len(v) > 0) rp%color = odf_color(v)
        if (attr(d, k, c, "style:use-window-font-color") == "true") rp%color = -1
        ! text background: Word's highlight and shading both become it
        v = attr(d, k, c, "fo:background-color")
        if (len(v) > 0) rp%highlight = odf_color(v)
        v = attr(d, k, c, "style:text-position")
        if (len(v) > 0) then
            if (v(1:min(5, len(v))) == "super") then
                rp%valign = VALIGN_SUPER
            else if (v(1:min(3, len(v))) == "sub") then
                rp%valign = VALIGN_SUB
            else if (v(1:1) == "-") then
                rp%valign = VALIGN_SUB
            else if (v(1:1) /= "0") then
                rp%valign = VALIGN_SUPER
            else
                rp%valign = VALIGN_BASE
            end if
        end if
        v = attr(d, k, c, "fo:font-variant")
        if (len(v) > 0) rp%small_caps = merge(1, 0, v == "small-caps")
        v = attr(d, k, c, "fo:text-transform")
        if (len(v) > 0) rp%caps = merge(1, 0, v == "uppercase")
        v = attr(d, k, c, "fo:letter-spacing")
        if (v == "normal") then
            rp%spacing = 0
        else if (len(v) > 0) then
            rp%spacing = odf_twips(v)
        end if
        v = attr(d, k, c, "style:text-scale")
        if (len(v) > 0) rp%scale = nint(odf_percent(v))
        v = attr(d, k, c, "text:display")
        if (v == "none") rp%vanish = 1
        if (v == "true") rp%vanish = 0
        lang = attr(d, k, c, "fo:language")
        country = attr(d, k, c, "fo:country")
        if (len(lang) > 0 .and. lang /= "zxx") then
            rp%lang = lang
            if (len(country) > 0 .and. country /= "none") rp%lang = lang // "-" // country
        end if
        v = attr(d, k, c, "fo:hyphenate")
        if (len(v) > 0) continue
    end subroutine text_props

    subroutine para_props(d, k, c, pp)
        type(odt_t), intent(in) :: d
        integer, intent(in) :: k, c
        type(pprops_t), intent(inout) :: pp
        character(len=:), allocatable :: v
        integer :: t, j
        v = attr(d, k, c, "fo:margin-left")
        if (len(v) > 0) pp%ind_left = odf_twips(v)
        v = attr(d, k, c, "fo:margin-right")
        if (len(v) > 0) pp%ind_right = odf_twips(v)
        v = attr(d, k, c, "fo:text-indent")
        if (len(v) > 0) pp%ind_first = odf_twips(v)
        v = attr(d, k, c, "fo:margin-top")
        if (len(v) > 0) pp%space_before = odf_twips(v)
        v = attr(d, k, c, "fo:margin-bottom")
        if (len(v) > 0) pp%space_after = odf_twips(v)
        v = attr(d, k, c, "fo:line-height")
        if (len(v) > 0) then
            if (odf_is_percent(v)) then
                pp%line = nint(240 * odf_percent(v) / 100.0)
                pp%line_rule = LINE_AUTO
            else if (v /= "normal") then
                pp%line = odf_twips(v)
                pp%line_rule = LINE_EXACT
            end if
        end if
        v = attr(d, k, c, "style:line-height-at-least")
        if (len(v) > 0) then
            pp%line = odf_twips(v)
            pp%line_rule = LINE_AT_LEAST
        end if
        select case (attr(d, k, c, "fo:text-align"))
        case ("start", "left"); pp%align = ALIGN_LEFT
        case ("end", "right"); pp%align = ALIGN_RIGHT
        case ("center"); pp%align = ALIGN_CENTER
        case ("justify"); pp%align = ALIGN_BOTH
        end select
        v = attr(d, k, c, "fo:break-before")
        if (len(v) > 0) then
            pp%page_break_before = merge(1, 0, v == "page")
            pp%column_break_before = merge(1, 0, v == "column")
        end if
        v = attr(d, k, c, "fo:keep-with-next")
        if (len(v) > 0) pp%keep_next = merge(1, 0, v == "always")
        v = attr(d, k, c, "fo:keep-together")
        if (len(v) > 0) pp%keep_lines = merge(1, 0, v == "always")
        v = attr(d, k, c, "fo:widows")
        if (len(v) > 0) pp%widow_control = merge(1, 0, v /= "0")
        v = attr(d, k, c, "style:contextual-spacing")
        if (len(v) > 0) pp%contextual = merge(1, 0, v == "true")
        call borders(d, k, c, pp%border(1:4))
        ! tab stops, positions from the paragraph's left indent
        t = find(d, k, c, N_STYLE, "tab-stops")
        if (t > 0) then
            pp%n_tabs = 0
            j = d%xml(k)%nodes(t)%first
            do while (j > 0 .and. pp%n_tabs < MAX_TABS)
                if (is(d, k, j, N_STYLE, "tab-stop")) then
                    pp%n_tabs = pp%n_tabs + 1
                    pp%tab_pos(pp%n_tabs) = odf_twips(attr(d, k, j, "style:position"))
                    select case (attr(d, k, j, "style:type"))
                    case ("center"); pp%tab_kind(pp%n_tabs) = TAB_CENTER
                    case ("right"); pp%tab_kind(pp%n_tabs) = TAB_RIGHT
                    case ("char"); pp%tab_kind(pp%n_tabs) = TAB_DECIMAL
                    case default; pp%tab_kind(pp%n_tabs) = TAB_LEFT
                    end select
                    v = attr(d, k, j, "style:leader-text")
                    if (len(v) > 0 .and. v /= " ") then
                        pp%tab_leader(pp%n_tabs) = iachar(v(1:1))
                    else if (attr(d, k, j, "style:leader-style") == "dotted") then
                        pp%tab_leader(pp%n_tabs) = 46
                    end if
                end if
                j = d%xml(k)%nodes(j)%next
            end do
        end if
    end subroutine para_props

    subroutine cell_props(d, k, c, tc)
        type(odt_t), intent(in) :: d
        integer, intent(in) :: k, c
        type(tcprops_t), intent(inout) :: tc
        character(len=:), allocatable :: v
        integer :: e
        call borders(d, k, c, tc%edge(1:4))
        v = attr(d, k, c, "fo:background-color")
        if (len(v) > 0) tc%fill = odf_color(v)
        select case (attr(d, k, c, "style:vertical-align"))
        case ("middle"); tc%valign = CELL_CENTER
        case ("bottom"); tc%valign = CELL_BOTTOM
        case ("top"); tc%valign = CELL_TOP
        end select
        v = attr(d, k, c, "fo:padding")
        if (len(v) > 0) tc%margin = odf_twips(v)
        do e = 1, 4
            v = attr(d, k, c, "fo:padding-" // trim(side(e)))
            if (len(v) > 0) tc%margin(e) = odf_twips(v)
        end do
    end subroutine cell_props

    pure function side(e) result(s)
        integer, intent(in) :: e
        character(len=6) :: s
        select case (e)
        case (1); s = "top"
        case (2); s = "left"
        case (3); s = "bottom"
        case default; s = "right"
        end select
    end function side

    subroutine borders(d, k, c, b)
        !! fo:border and fo:border-top/left/bottom/right of element c.
        type(odt_t), intent(in) :: d
        integer, intent(in) :: k, c
        type(border_t), intent(inout) :: b(4)
        character(len=:), allocatable :: v
        integer :: e
        v = attr(d, k, c, "fo:border")
        if (len(v) > 0) then
            do e = 1, 4
                b(e) = border(v)
            end do
        end if
        do e = 1, 4
            v = attr(d, k, c, "fo:border-" // trim(side(e)))
            if (len(v) > 0) b(e) = border(v)
        end do
    end subroutine borders

    type(border_t) function border(v) result(b)
        !! "0.5pt solid #000000" (width, style, colour in any order).
        character(*), intent(in) :: v
        character(len=64) :: w(3)
        integer :: ios, k, n
        w = ""
        read (v, *, iostat=ios) w
        b%style = BORDER_NONE
        n = 0
        do k = 1, 3
            select case (trim(w(k)))
            case ("none", "hidden")
                b%style = BORDER_NONE
                return
            case ("solid", "groove", "ridge", "inset", "outset")
                b%style = BORDER_SINGLE
            case ("double")
                b%style = BORDER_DOUBLE
            case ("dotted")
                b%style = BORDER_DOTTED
            case ("dashed")
                b%style = BORDER_DASHED
            case default
                if (len_trim(w(k)) > 0) then
                    if (w(k)(1:1) == "#") then
                        b%color = odf_color(trim(w(k)))
                    else
                        n = odf_twips(trim(w(k)))
                        b%size = max(2, nint(n * 8.0 / 20.0))
                    end if
                end if
            end select
        end do
    end function border

    function face(d, name) result(family)
        !! The family of a font face declaration, the name itself if none.
        type(odt_t), intent(in) :: d
        character(*), intent(in) :: name
        character(len=:), allocatable :: family
        integer :: j
        family = name
        do j = 1, size(d%face_names)
            if (trim(d%face_names(j)) == name) then
                family = trim(d%face_families(j))
                return
            end if
        end do
    end function face

    function unquote(s) result(t)
        character(*), intent(in) :: s
        character(len=:), allocatable :: t
        t = trim(adjustl(s))
        if (len(t) >= 2) then
            if ((t(1:1) == "'" .and. t(len(t):len(t)) == "'") .or. (t(1:1) == '"' .and. t(len(t):len(t)) == '"')) &
                t = t(2:len(t) - 1)
        end if
    end function unquote

    subroutine defaults(d)
        !! The default paragraph style's properties as the document's
        !! defaults, its tab stop distance the default tab.
        type(odt_t), intent(inout) :: d
        integer :: j, c
        type(tcprops_t) :: tc
        d%default_rp = rprops_t()
        d%default_pp = pprops_t()
        d%default_rp%size = 24
        d%default_rp%font = "Liberation Serif"
        j = style_of(d, "default-paragraph", "")
        if (j > 0) then
            call read_props(d, d%styles(j)%doc, d%styles(j)%node, d%default_rp, d%default_pp, tc, d%styles(j))
            c = find(d, d%styles(j)%doc, d%styles(j)%node, N_STYLE, "paragraph-properties")
            if (c > 0) then
                if (len(attr(d, d%styles(j)%doc, c, "style:tab-stop-distance")) > 0) &
                    d%default_tab = odf_twips(attr(d, d%styles(j)%doc, c, "style:tab-stop-distance"))
            end if
        end if
        if (d%default_pp%space_before == UNSET) d%default_pp%space_before = 0
        if (d%default_pp%space_after == UNSET) d%default_pp%space_after = 0
        if (d%default_pp%line == UNSET) then
            d%default_pp%line = 240
            d%default_pp%line_rule = LINE_AUTO
        end if
        if (j > 0) then
            d%styles(j)%rp = d%default_rp
            d%styles(j)%pp = d%default_pp
            d%styles(j)%resolved = .true.
        end if
    end subroutine defaults

    ! --- pages ---------------------------------------------------------------

    subroutine page_setup(d)
        !! The first section, of the master page "Standard" (else the first),
        !! and the sections of all master pages, read before the body so that
        !! the body's paragraphs keep their numbers whatever pages it uses.
        type(odt_t), intent(inout) :: d
        type(section_t) :: s
        integer :: k, j, m
        allocate (d%masters(d%n_styles), d%master_read(d%n_styles))
        d%master_read = .false.
        m = style_of(d, "master-page", "Standard")
        do j = 1, d%n_styles
            if (trim(d%styles(j)%family) /= "master-page") cycle
            call master_section(d, j, d%masters(j))
            d%master_read(j) = .true.
            if (m == 0) m = j
        end do
        if (m > 0) then
            s = d%masters(m)
        else
            call master_section(d, 0, s)
        end if
        k = doc_add_section(d, s)
        d%page_section = k
        d%section_start = 0
    end subroutine page_setup

    subroutine master_section(d, m0, s)
        !! The section of master page m0 (0: "Standard", else the first): its
        !! page layout, columns, headers and footers.
        type(odt_t), intent(inout) :: d
        integer, intent(in) :: m0
        type(section_t), intent(out) :: s
        integer :: m, pl, k, c, hs, j
        integer :: head_h, foot_h, mt, mb
        m = m0
        if (m == 0) m = style_of(d, "master-page", "Standard")
        if (m == 0) then
            do j = 1, d%n_styles
                if (trim(d%styles(j)%family) == "master-page") then
                    m = j
                    exit
                end if
            end do
        end if
        s = section_t()
        allocate (s%header_blocks(0), s%footer_blocks(0), s%first_header_blocks(0), s%first_footer_blocks(0), &
            s%even_header_blocks(0), s%even_footer_blocks(0))
        s%header_part = ""
        s%footer_part = ""
        head_h = 0
        foot_h = 0
        if (m > 0) then
            pl = style_of(d, "page-layout", trim(d%styles(m)%master))
            if (pl > 0) then
                k = d%styles(pl)%doc
                c = find(d, k, d%styles(pl)%node, N_STYLE, "page-layout-properties")
                if (c > 0) then
                    s%page_w = odf_twips(attr(d, k, c, "fo:page-width"))
                    s%page_h = odf_twips(attr(d, k, c, "fo:page-height"))
                    if (s%page_w <= 0) s%page_w = 11906
                    if (s%page_h <= 0) s%page_h = 16838
                    s%left = odf_twips(attr(d, k, c, "fo:margin-left"))
                    s%right = odf_twips(attr(d, k, c, "fo:margin-right"))
                    s%top = odf_twips(attr(d, k, c, "fo:margin-top"))
                    s%bottom = odf_twips(attr(d, k, c, "fo:margin-bottom"))
                    j = find(d, k, c, N_STYLE, "columns")
                    if (j > 0) then
                        s%columns = max(1, int_attr(attr(d, k, j, "fo:column-count")))
                        if (len(attr(d, k, j, "fo:column-gap")) > 0) s%column_space = odf_twips(attr(d, k, j, "fo:column-gap"))
                    end if
                end if
                hs = find(d, k, d%styles(pl)%node, N_STYLE, "header-style")
                head_h = header_room(d, k, hs, .true.)
                hs = find(d, k, d%styles(pl)%node, N_STYLE, "footer-style")
                foot_h = header_room(d, k, hs, .false.)
            end if
            k = d%styles(m)%doc
            c = find(d, k, d%styles(m)%node, N_STYLE, "header")
            if (c > 0 .and. head_h > 0) then
                call blocks_of(d, k, c, s%header_blocks, 0)
                s%header_part = "header"
            end if
            c = find(d, k, d%styles(m)%node, N_STYLE, "footer")
            if (c > 0 .and. foot_h > 0) then
                call blocks_of(d, k, c, s%footer_blocks, 0)
                s%footer_part = "footer"
            end if
            ! even (left) pages' and the first page's own, where shown
            c = variant(k, m, "header-left")
            if (c > 0 .and. head_h > 0) call blocks_of(d, k, c, s%even_header_blocks, 0)
            j = variant(k, m, "footer-left")
            if (j > 0 .and. foot_h > 0) call blocks_of(d, k, j, s%even_footer_blocks, 0)
            c = variant(k, m, "header-first")
            if (c > 0 .and. head_h > 0) call blocks_of(d, k, c, s%first_header_blocks, 0)
            j = variant(k, m, "footer-first")
            if (j > 0 .and. foot_h > 0) call blocks_of(d, k, j, s%first_footer_blocks, 0)
            s%title_page = (c > 0 .and. head_h > 0) .or. (j > 0 .and. foot_h > 0)
        end if
        ! the header stands at the page layout's top margin and the body
        ! below it; Word's model keeps the header's distance from the edge
        mt = s%top
        mb = s%bottom
        s%header = mt
        s%footer = mb
        s%top = mt + head_h
        s%bottom = mb + foot_h
    contains
        integer function variant(k, m, name) result(c)
            !! A master page's header or footer variant (also LibreOffice's
            !! older one), unless it shows the default one.
            integer, intent(in) :: k, m
            character(*), intent(in) :: name
            c = find(d, k, d%styles(m)%node, N_STYLE, name)
            if (c == 0) c = find(d, k, d%styles(m)%node, N_LOEXT, name)
            if (c > 0) then
                if (attr(d, k, c, "style:display") == "false") c = 0
            end if
        end function variant
    end subroutine master_section

    subroutine section_turn(d, k, c)
        !! Before body block c: a new page section where its style names a
        !! master page, or a section going on with the page's after a
        !! text:section.
        type(odt_t), intent(inout) :: d
        integer, intent(in) :: k, c
        type(section_t) :: s
        integer :: j, m, n, e
        m = 0
        j = 0
        ! a list's first paragraph
        e = c
        do while (is(d, k, e, N_TEXT, "list") .or. is(d, k, e, N_TEXT, "list-item") .or. &
            is(d, k, e, N_TEXT, "list-header"))
            e = d%xml(k)%nodes(e)%first
            do while (e > 0)
                if (d%xml(k)%nodes(e)%kind == XML_ELEMENT) exit
                e = d%xml(k)%nodes(e)%next
            end do
            if (e == 0) exit
        end do
        if (e == 0) then
            continue
        else if (is(d, k, e, N_TEXT, "p") .or. is(d, k, e, N_TEXT, "h")) then
            j = style_of(d, "paragraph", attr(d, k, e, "text:style-name"))
        else if (is(d, k, e, N_TABLE, "table")) then
            j = style_of(d, "table", attr(d, k, c, "table:style-name"))
        end if
        if (j > 0) then
            if (len_trim(d%styles(j)%master) > 0) m = style_of(d, "master-page", trim(d%styles(j)%master))
        end if
        n = size(d%sections)
        if (m > 0) then
            if (m > size(d%master_read)) return
            if (.not. d%master_read(m)) return
            s = d%masters(m)
            if (size(d%body) > d%section_start) then
                d%sections(n)%last_block = size(d%body)
                n = doc_add_section(d, s)
                d%section_start = size(d%body)
            else
                s%start = d%sections(n)%start
                d%sections(n) = s
            end if
            d%page_section = n
            d%after_section = .false.
        else if (d%after_section) then
            call continuous(d, (d%sections(d%page_section)%columns))
            d%after_section = .false.
        end if
    end subroutine section_turn

    subroutine continuous(d, columns)
        !! A section that goes on on the page of the last page section, with
        !! its own columns.
        type(odt_t), intent(inout) :: d
        integer, intent(in) :: columns
        type(section_t) :: s
        integer :: n
        n = size(d%sections)
        if (size(d%body) > d%section_start) then
            d%sections(n)%last_block = size(d%body)
            s = d%sections(d%page_section)
            s%start = "continuous"
            s%columns = columns
            n = doc_add_section(d, s)
            d%section_start = size(d%body)
        else
            d%sections(n)%columns = columns
        end if
    end subroutine continuous

    subroutine section_margins(d, k, c)
        !! Text:section c's indents from its page's side margins, or the page
        !! margins fortdoc writes for Word's sections that go on on a page.
        type(odt_t), intent(inout) :: d
        integer, intent(in) :: k, c
        integer :: j, e, n, m(4), ios
        character(len=:), allocatable :: v
        n = size(d%sections)
        j = style_of(d, "section", attr(d, k, c, "text:style-name"))
        if (j > 0) then
            e = find(d, d%styles(j)%doc, d%styles(j)%node, N_STYLE, "section-properties")
            if (e > 0) then
                d%sections(n)%left = d%sections(n)%left + odf_twips(attr(d, d%styles(j)%doc, e, "fo:margin-left"))
                d%sections(n)%right = d%sections(n)%right + odf_twips(attr(d, d%styles(j)%doc, e, "fo:margin-right"))
            end if
        end if
        v = attr(d, k, c, "fortdoc:page-margins")
        if (len(v) == 0) return
        read (v, *, iostat=ios) m
        if (ios /= 0) return
        d%sections(n)%top = m(1)
        d%sections(n)%right = m(2)
        d%sections(n)%bottom = m(3)
        d%sections(n)%left = m(4)
    end subroutine section_margins

    integer function section_columns(d, k, c) result(n)
        !! The columns of text:section c's style (1 without).
        type(odt_t), intent(in) :: d
        integer, intent(in) :: k, c
        integer :: j, e
        n = 1
        j = style_of(d, "section", attr(d, k, c, "text:style-name"))
        if (j == 0) return
        e = find(d, d%styles(j)%doc, d%styles(j)%node, N_STYLE, "section-properties")
        if (e > 0) e = find(d, d%styles(j)%doc, e, N_STYLE, "columns")
        if (e > 0) n = max(1, int_attr(attr(d, d%styles(j)%doc, e, "fo:column-count")))
    end function section_columns

    integer function header_room(d, k, hs, header) result(h)
        !! The height a header (or footer) takes from the body: its least
        !! height, which in LibreOffice includes its spacing to the body; 0
        !! without one.
        type(odt_t), intent(in) :: d
        integer, intent(in) :: k, hs
        logical, intent(in) :: header
        integer :: c
        h = 0
        if (hs <= 0) return
        c = find(d, k, hs, N_STYLE, "header-footer-properties")
        if (c <= 0) return
        h = odf_twips(attr(d, k, c, "fo:min-height"))
        if (h == 0) then
            if (header) then
                h = odf_twips(attr(d, k, c, "fo:margin-bottom"))
            else
                h = odf_twips(attr(d, k, c, "fo:margin-top"))
            end if
        end if
    end function header_room

    integer function int_attr(v) result(n)
        character(*), intent(in) :: v
        integer :: ios
        n = 0
        if (len_trim(v) == 0) return
        read (v, *, iostat=ios) n
        if (ios /= 0) n = 0
    end function int_attr

    ! --- blocks --------------------------------------------------------------

    recursive subroutine blocks_of(d, k, node, list, depth)
        !! The paragraphs, headings, lists and tables of element `node`.
        type(odt_t), intent(inout) :: d
        integer, intent(in) :: k, node, depth
        integer, allocatable, intent(inout) :: list(:)
        integer :: c, n
        logical :: top
        if (.not. allocated(list)) allocate (list(0))
        c = d%xml(k)%nodes(node)%first
        do while (c > 0)
            if (d%xml(k)%nodes(c)%kind == XML_ELEMENT) then
                ! the body's sections: page styles and text:sections
                top = k == 1 .and. depth == 0 .and. d%in_body .and. .not. d%in_section
                if (top) call section_turn(d, k, c)
                if (top .and. is(d, k, c, N_TEXT, "section")) then
                    n = size(d%sections)
                    call continuous(d, section_columns(d, k, c))
                    ! margins only of a section of its own
                    if (size(d%sections) > n) call section_margins(d, k, c)
                    d%in_section = .true.
                    call blocks_of(d, k, c, list, depth)
                    d%in_section = .false.
                    d%after_section = .true.
                else if (is(d, k, c, N_TEXT, "p") .or. is(d, k, c, N_TEXT, "h")) then
                    call paragraph(d, k, c, list, "", 0, .false.)
                else if (is(d, k, c, N_TEXT, "list")) then
                    call list_of(d, k, c, list, "", 1)
                else if (is(d, k, c, N_TABLE, "table")) then
                    call table_of(d, k, c, list)
                else if (is(d, k, c, N_TEXT, "section") .or. is(d, k, c, N_TEXT, "index-body") .or. &
                    is(d, k, c, N_TEXT, "table-of-content") .or. is(d, k, c, N_TEXT, "alphabetical-index") .or. &
                    is(d, k, c, N_TEXT, "illustration-index") .or. is(d, k, c, N_TEXT, "table-index") .or. &
                    is(d, k, c, N_TEXT, "bibliography") .or. is(d, k, c, N_TEXT, "user-index") .or. &
                    is(d, k, c, N_TEXT, "object-index")) then
                    call blocks_of(d, k, c, list, depth)
                end if
            end if
            c = d%xml(k)%nodes(c)%next
        end do
    end subroutine blocks_of

    recursive subroutine list_of(d, k, node, list, style0, level)
        !! The items of a text:list at nesting `level`, their first paragraphs
        !! labelled by the list style's level.
        type(odt_t), intent(inout) :: d
        integer, intent(in) :: k, node, level
        integer, allocatable, intent(inout) :: list(:)
        character(*), intent(in) :: style0
        character(len=:), allocatable :: lstyle
        integer :: item, c, ctr
        logical :: first
        lstyle = attr(d, k, node, "text:style-name")
        if (len(lstyle) == 0) lstyle = style0
        ctr = counter(d, lstyle)
        if (level == 1 .and. attr(d, k, node, "text:continue-numbering") /= "true" .and. &
            len(attr(d, k, node, "text:continue-list")) == 0 .and. ctr > 0) d%counters(ctr)%value = 0
        item = d%xml(k)%nodes(node)%first
        do while (item > 0)
            if (is(d, k, item, N_TEXT, "list-item") .or. is(d, k, item, N_TEXT, "list-header")) then
                first = is(d, k, item, N_TEXT, "list-item")
                if (first .and. len(attr(d, k, item, "text:start-value")) > 0 .and. ctr > 0) &
                    d%counters(ctr)%value(level) = int_attr(attr(d, k, item, "text:start-value")) - 1
                c = d%xml(k)%nodes(item)%first
                do while (c > 0)
                    if (is(d, k, c, N_TEXT, "p") .or. is(d, k, c, N_TEXT, "h")) then
                        if (first) then
                            call paragraph(d, k, c, list, lstyle, level, .true.)
                        else
                            call paragraph(d, k, c, list, lstyle, level, .false.)
                        end if
                        first = .false.
                    else if (is(d, k, c, N_TEXT, "list")) then
                        call list_of(d, k, c, list, lstyle, level + 1)
                        first = .false.
                    else if (is(d, k, c, N_TABLE, "table")) then
                        call table_of(d, k, c, list)
                    end if
                    c = d%xml(k)%nodes(c)%next
                end do
            end if
            item = d%xml(k)%nodes(item)%next
        end do
    end subroutine list_of

    integer function counter(d, lstyle) result(j)
        type(odt_t), intent(inout) :: d
        character(*), intent(in) :: lstyle
        do j = 1, size(d%counters)
            if (trim(d%counters(j)%list) == lstyle) return
        end do
        d%counters = [d%counters, counter_t(list=lstyle)]
        j = size(d%counters)
    end function counter

    recursive subroutine paragraph(d, k, node, list, lstyle, level, labelled)
        !! A text:p or text:h with its runs; in a list (`level` > 0) with its
        !! list level's indents, and its label when `labelled`.
        type(odt_t), intent(inout) :: d
        integer, intent(in) :: k, node, level
        integer, allocatable, intent(inout) :: list(:)
        character(*), intent(in) :: lstyle
        logical, intent(in) :: labelled
        integer :: j, p, outline, c, first_pending, first_break
        logical :: own_left, own_first
        type(pprops_t) :: pp
        type(rprops_t) :: rp
        logical :: space
        character(len=:), allocatable :: use_style
        j = style_of(d, "paragraph", attr(d, k, node, "text:style-name"))
        if (j > 0) then
            call resolve(d, j)
            pp = d%styles(j)%pp
            rp = d%styles(j)%rp
        else
            pp = d%default_pp
            rp = d%default_rp
        end if
        pp = merge_p(d%default_pp, pp)
        rp = merge_r(d%default_rp, rp)
        if (j > 0) pp%style = d%styles(j)%name
        p = doc_add_para(d, pp, rp)
        d%paras(p)%part = k
        d%paras(p)%node = node
        outline = 0
        if (is(d, k, node, N_TEXT, "h")) then
            outline = max(1, int_attr(attr(d, k, node, "text:outline-level")))
            d%paras(p)%level = outline - 1
        end if
        use_style = lstyle
        if (level == 0 .and. j > 0) then
            ! a paragraph style with a list style numbers its paragraphs
            if (len_trim(d%styles(j)%list_style) > 0 .and. outline == 0) use_style = trim(d%styles(j)%list_style)
        end if
        own_left = .false.
        own_first = .false.
        if (j > 0) then
            ! a paragraph's own indents (its automatic style) win over its
            ! list level's, as LibreOffice sets them
            c = find(d, d%styles(j)%doc, d%styles(j)%node, N_STYLE, "paragraph-properties")
            if (c > 0 .and. d%styles(j)%doc == 1) then
                own_left = len(attr(d, 1, c, "fo:margin-left")) > 0
                own_first = len(attr(d, 1, c, "fo:text-indent")) > 0
            end if
        end if
        if (level > 0 .or. len(use_style) > 0) then
            call list_level(d, p, use_style, max(1, level), labelled .or. level == 0, own_left, own_first)
        else if (outline > 0) then
            call list_level(d, p, "outline", outline, .true., own_left, own_first)
        end if
        if (d%tabs_from_indent .and. d%paras(p)%pp%n_tabs > 0 .and. d%paras(p)%pp%ind_left /= UNSET) &
            d%paras(p)%pp%tab_pos(1:d%paras(p)%pp%n_tabs) = d%paras(p)%pp%tab_pos(1:d%paras(p)%pp%n_tabs) + &
            d%paras(p)%pp%ind_left
        space = .false.
        first_pending = d%n_pending + 1
        first_break = d%n_breaks + 1
        call runs_of(d, k, node, rp, "", space)
        d%paras(p)%n_runs = d%n_runs - d%paras(p)%first_run + 1
        ! an insertion that goes on past the paragraph's end inserted its mark
        if (d%change_now == CHANGE_INSERT) d%paras(p)%mark_change = CHANGE_INSERT
        call doc_add_block(d, BLOCK_PARA, p, list)
        ! deleted paragraph marks: paragraphs that join the next once the
        ! deletion is accepted
        do j = first_break, d%n_breaks
            call split_off(d, p, d%breaks(1, j), d%breaks(2, j), list)
        end do
        d%n_breaks = first_break - 1
        call read_pending(d, first_pending)
    end subroutine paragraph

    subroutine add_break(d, r, node)
        type(odt_t), intent(inout) :: d
        integer, intent(in) :: r, node
        integer, allocatable :: grown(:, :)
        if (.not. allocated(d%breaks)) allocate (d%breaks(2, 4))
        if (d%n_breaks == size(d%breaks, 2)) then
            allocate (grown(2, 2 * d%n_breaks))
            grown(:, 1:d%n_breaks) = d%breaks(:, 1:d%n_breaks)
            call move_alloc(grown, d%breaks)
        end if
        d%n_breaks = d%n_breaks + 1
        d%breaks(:, d%n_breaks) = [r, node]
    end subroutine add_break

    subroutine split_off(d, p, r, node, list)
        !! The runs from r on of the last paragraph split off p as a new one
        !! in the style of the deleted paragraph `node` of content.xml, the
        !! mark before deleted.
        type(odt_t), intent(inout) :: d
        integer, intent(in) :: p, r, node
        integer, allocatable, intent(inout) :: list(:)
        integer :: last, q, j
        type(para_t) :: x
        last = p
        do j = 1, size(list)
            if (d%blocks(list(j))%kind == BLOCK_PARA) last = d%blocks(list(j))%index
        end do
        if (r < d%paras(last)%first_run .or. r > d%paras(last)%first_run + d%paras(last)%n_runs) return
        if (node < 0) then
            d%paras(last)%mark_change = CHANGE_DELETE
            d%paras(last)%joins_next = .true.
            return
        end if
        ! a copy, as adding a paragraph may move them
        x = d%paras(last)
        q = doc_add_para(d, x%pp, x%mark)
        d%paras(q) = x
        d%paras(q)%node = node
        d%paras(q)%label = ""
        d%paras(q)%mark_change = d%paras(last)%mark_change
        j = style_of(d, "paragraph", attr(d, 1, node, "text:style-name"))
        if (j > 0) then
            call resolve(d, j)
            d%paras(q)%pp = merge_p(d%default_pp, d%styles(j)%pp)
            d%paras(q)%pp%style = d%styles(j)%name
            d%paras(q)%mark = merge_r(d%default_rp, d%styles(j)%rp)
        end if
        d%paras(q)%first_run = r
        d%paras(q)%n_runs = d%paras(last)%first_run + d%paras(last)%n_runs - r
        d%paras(last)%n_runs = r - d%paras(last)%first_run
        d%paras(last)%mark_change = CHANGE_DELETE
        d%paras(last)%joins_next = .true.
        ! one element holds both, which edits of one would rewrite
        d%paras(last)%node = 0
        d%paras(q)%node = 0
        call doc_add_block(d, BLOCK_PARA, q, list)
    end subroutine split_off

    subroutine list_level(d, p, lstyle, level, labelled, own_left, own_first)
        !! Paragraph p in list style `lstyle` at `level`: the level's indents,
        !! and its label (number or bullet) when `labelled`.
        type(odt_t), intent(inout) :: d
        integer, intent(in) :: p, level
        character(*), intent(in) :: lstyle
        logical, intent(in) :: labelled, own_left, own_first
        integer :: ls, k, c, lv, props, la, ctr, j, shown
        character(len=:), allocatable :: fmt, prefix, suffix, label, followed
        if (trim(lstyle) == "outline") then
            ls = style_of(d, "outline", "outline")
        else
            ls = style_of(d, "list", lstyle)
        end if
        if (ls == 0) return
        k = d%styles(ls)%doc
        lv = 0
        c = d%xml(k)%nodes(d%styles(ls)%node)%first
        do while (c > 0)
            if (d%xml(k)%nodes(c)%kind == XML_ELEMENT) then
                if (int_attr(attr(d, k, c, "text:level")) == level) then
                    lv = c
                    exit
                end if
            end if
            c = d%xml(k)%nodes(c)%next
        end do
        if (lv == 0) return
        ! indents of the level: label alignment mode, else the older spacing
        followed = "listtab"
        props = find(d, k, lv, N_STYLE, "list-level-properties")
        if (props > 0) then
            la = find(d, k, props, N_STYLE, "list-level-label-alignment")
            if (la > 0) then
                if (len(attr(d, k, la, "fo:margin-left")) > 0 .and. .not. own_left) &
                    d%paras(p)%pp%ind_left = odf_twips(attr(d, k, la, "fo:margin-left"))
                if (len(attr(d, k, la, "fo:text-indent")) > 0 .and. .not. own_first) &
                    d%paras(p)%pp%ind_first = odf_twips(attr(d, k, la, "fo:text-indent"))
                if (len(attr(d, k, la, "text:label-followed-by")) > 0) followed = attr(d, k, la, "text:label-followed-by")
            else
                d%paras(p)%pp%ind_left = odf_twips(attr(d, k, props, "text:space-before")) + &
                    odf_twips(attr(d, k, props, "text:min-label-width"))
                d%paras(p)%pp%ind_first = -odf_twips(attr(d, k, props, "text:min-label-width"))
            end if
        end if
        d%paras(p)%list = ls
        d%paras(p)%pp%ilvl = level - 1
        if (.not. labelled) return
        select case (followed)
        case ("space"); d%paras(p)%label_suffix = "space"
        case ("nothing"); d%paras(p)%label_suffix = "nothing"
        case default; d%paras(p)%label_suffix = "tab"
        end select
        d%paras(p)%label_rp = d%paras(p)%mark
        if (xml_local(d%xml(k), lv) == "list-level-style-bullet") then
            label = attr(d, k, lv, "text:bullet-char")
            if (len(label) == 0) label = utf8_encode(8226)
            d%paras(p)%label = bullet_unicode(label)
            return
        end if
        fmt = attr(d, k, lv, "style:num-format")
        if (len(fmt) == 0) return
        ctr = counter(d, lstyle)
        d%counters(ctr)%value(level) = d%counters(ctr)%value(level) + 1
        if (level < 10) d%counters(ctr)%value(level + 1:) = 0
        prefix = attr(d, k, lv, "style:num-prefix")
        suffix = attr(d, k, lv, "style:num-suffix")
        shown = max(1, int_attr(attr(d, k, lv, "text:display-levels")))
        label = ""
        do j = max(1, level - shown + 1), level
            if (len(label) > 0) label = label // "."
            label = label // number(max(1, d%counters(ctr)%value(j)), fmt)
        end do
        d%paras(p)%label = prefix // label // suffix
    end subroutine list_level

    function bullet_unicode(s) result(t)
        !! Bullets of symbol fonts' private-use area as their Unicode forms.
        character(*), intent(in) :: s
        character(len=:), allocatable :: t
        integer :: pos, cp
        t = s
        pos = 1
        call utf8_next(s, pos, cp)
        select case (cp)
        case (int(z'F0B7'), int(z'E00C')); t = utf8_encode(8226)
        case (int(z'F0A7')); t = utf8_encode(9642)
        case (int(z'F0D8')); t = utf8_encode(10146)
        case (int(z'F0FC')); t = utf8_encode(10003)
        case (int(z'F076')); t = utf8_encode(10070)
        end select
    end function bullet_unicode

    function number(v, fmt) result(s)
        !! v as format fmt: "1", "a", "A", "i", "I".
        integer, intent(in) :: v
        character(*), intent(in) :: fmt
        character(len=:), allocatable :: s
        character(len=16) :: b
        select case (fmt)
        case ("a"); s = letters(v, 96)
        case ("A"); s = letters(v, 64)
        case ("i"); s = roman(v, .false.)
        case ("I"); s = roman(v, .true.)
        case default
            write (b, '(i0)') v
            s = trim(b)
        end select
    end function number

    function letters(v, base) result(s)
        integer, intent(in) :: v, base
        character(len=:), allocatable :: s
        integer :: n, r
        s = ""
        n = v
        do while (n > 0)
            r = mod(n - 1, 26)
            s = achar(base + 1 + r) // s
            n = (n - 1) / 26
        end do
    end function letters

    function roman(v, upper) result(s)
        integer, intent(in) :: v
        logical, intent(in) :: upper
        character(len=:), allocatable :: s
        integer, parameter :: vals(13) = [1000, 900, 500, 400, 100, 90, 50, 40, 10, 9, 5, 4, 1]
        character(len=2), parameter :: syms(13) = [character(2) :: "m", "cm", "d", "cd", "c", "xc", "l", "xl", &
            "x", "ix", "v", "iv", "i"]
        integer :: n, j, q
        s = ""
        n = v
        do j = 1, 13
            do while (n >= vals(j))
                s = s // trim(syms(j))
                n = n - vals(j)
            end do
        end do
        if (upper) then
            do q = 1, len(s)
                s(q:q) = achar(iachar(s(q:q)) - 32)
            end do
        end if
    end function roman

    ! --- runs ----------------------------------------------------------------

    recursive subroutine runs_of(d, k, node, rp, link, space)
        !! The runs of node's content with properties rp; `space` says the
        !! text so far ends in a space (whitespace collapses as ODF says).
        type(odt_t), intent(inout) :: d
        integer, intent(in) :: k, node
        type(rprops_t), intent(in) :: rp
        character(*), intent(in) :: link
        logical, intent(inout) :: space
        integer :: c, j, r, n, note, n0, n1, g, saved_change
        type(rprops_t) :: srp
        character(len=:), allocatable :: s
        character(len=64) :: saved_author
        c = d%xml(k)%nodes(node)%first
        do while (c > 0)
            n0 = d%n_runs
            select case (d%xml(k)%nodes(c)%kind)
            case (XML_TEXT, XML_CDATA)
                s = collapse(xml_content(d%xml(k), c), space)
                if (len(s) > 0) call text_run(d, s, rp, link, k, c)
            case (XML_ELEMENT)
                select case (xml_local(d%xml(k), c))
                case ("span")
                    srp = rp
                    j = style_of(d, "text", attr(d, k, c, "text:style-name"))
                    if (j > 0) call span_props(d, j, srp)
                    call runs_of(d, k, c, srp, link, space)
                case ("a")
                    call runs_of(d, k, c, rp, attr(d, k, c, "xlink:href"), space)
                case ("s")
                    n = max(1, int_attr(attr(d, k, c, "text:c")))
                    call text_run(d, repeat(" ", n), rp, link, k, c)
                    space = .true.
                case ("tab")
                    r = doc_add_run(d, RUN_TAB, "", rp)
                    d%runs(r)%part = k
                    d%runs(r)%node = c
                    d%runs(r)%link = link
                    space = .false.
                case ("line-break")
                    r = doc_add_run(d, RUN_BREAK, "", rp)
                    d%runs(r)%part = k
                    d%runs(r)%node = c
                    d%runs(r)%link = link
                    space = .true.
                case ("page-number")
                    call text_run(d, plain(d, k, c, space, .false.), rp, link, k, c)
                    d%runs(d%n_runs)%field = "page"
                case ("page-count")
                    call text_run(d, plain(d, k, c, space, .false.), rp, link, k, c)
                    d%runs(d%n_runs)%field = "numpages"
                case ("note")
                    note = note_of(d, k, c)
                    srp = rp
                    srp%valign = VALIGN_SUPER
                    call text_run(d, xml_content(d%xml(k), find(d, k, c, N_TEXT, "note-citation")), srp, link, k, c)
                    d%runs(d%n_runs)%note = note
                    space = .false.
                case ("frame")
                    n1 = d%n_runs
                    call frame(d, k, c, rp)
                    ! a picture or equation in a link
                    do j = n1 + 1, d%n_runs
                        if (d%runs(j)%kind == RUN_MATH .or. d%runs(j)%kind == RUN_IMAGE) d%runs(j)%link = link
                    end do
                case ("change-start", "change-end")
                    ! an insertion runs from its start to its end mark
                    g = 0
                    if (allocated(d%region_ids)) g = region(d, attr(d, k, c, "text:change-id"))
                    if (g > 0) then
                        if (d%region_kinds(g) == CHANGE_INSERT) then
                            if (xml_local(d%xml(k), c) == "change-start") then
                                d%change_now = CHANGE_INSERT
                                d%author_now = d%region_authors(g)
                            else
                                d%change_now = CHANGE_NONE
                            end if
                        end if
                    end if
                case ("change")
                    ! deleted text, kept in its changed region
                    g = 0
                    if (allocated(d%region_ids)) g = region(d, attr(d, k, c, "text:change-id"))
                    if (g > 0) then
                        if (d%region_kinds(g) == CHANGE_DELETE) then
                            saved_change = d%change_now
                            saved_author = d%author_now
                            d%change_now = CHANGE_DELETE
                            d%author_now = d%region_authors(g)
                            j = d%xml(1)%nodes(d%region_nodes(g))%first
                            n1 = 0
                            do while (j > 0)
                                if (is(d, 1, j, N_TEXT, "p") .or. is(d, 1, j, N_TEXT, "h")) then
                                    ! each paragraph after the first follows a
                                    ! deleted paragraph mark
                                    n1 = n1 + 1
                                    ! a mark deleted alone, as fortdoc writes
                                    ! one that joins no paragraph in the file
                                    if (n1 > 1 .and. attr(d, 1, d%region_nodes(g), "fortdoc:joins-next") == "true") then
                                        call add_break(d, d%n_runs + 1, -1)
                                    else if (n1 > 1) then
                                        call add_break(d, d%n_runs + 1, j)
                                    end if
                                    call runs_of(d, 1, j, rp, link, space)
                                end if
                                j = d%xml(1)%nodes(j)%next
                            end do
                            d%change_now = saved_change
                            d%author_now = saved_author
                        end if
                    end if
                case ("annotation")
                    if (is(d, k, c, N_OFFICE, "annotation")) call annotation(d, k, c)
                case ("annotation-end")
                    call annotation_end(d, attr(d, k, c, "office:name"))
                case ("bookmark", "bookmark-start", "bookmark-end", "soft-page-break", "reference-mark", "reference-mark-start", "reference-mark-end", &
                    "toc-mark", "alphabetical-index-mark", "sequence-decls", "tracked-changes")
                    continue
                case default
                    ! fields and other inline elements show their content
                    call runs_of(d, k, c, rp, link, space)
                end select
            end select
            ! the runs made here in the comment's range
            if (d%comment_now > 0) then
                do j = n0 + 1, d%n_runs
                    if (d%runs(j)%comment == 0) d%runs(j)%comment = d%comment_now
                end do
            end if
            ! the runs made here in the change being read
            if (d%change_now /= CHANGE_NONE) then
                do j = n0 + 1, d%n_runs
                    if (d%runs(j)%change /= CHANGE_NONE) cycle
                    d%runs(j)%change = d%change_now
                    d%runs(j)%author = d%author_now
                end do
            end if
            c = d%xml(k)%nodes(c)%next
        end do
    end subroutine runs_of

    recursive subroutine span_props(d, j, rp)
        !! A text style's own properties over rp (its parents' first).
        type(odt_t), intent(inout) :: d
        integer, intent(in) :: j
        type(rprops_t), intent(inout) :: rp
        type(pprops_t) :: pp
        type(tcprops_t) :: tc
        integer :: p
        if (len_trim(d%styles(j)%parent) > 0) then
            p = style_of(d, "text", trim(d%styles(j)%parent))
            if (p > 0 .and. p /= j) call span_props(d, p, rp)
        end if
        call read_props(d, d%styles(j)%doc, d%styles(j)%node, rp, pp, tc, d%styles(j))
    end subroutine span_props

    function collapse(s, space) result(t)
        !! XML whitespace as ODF reads it: runs of spaces, tabs and newlines
        !! become one space, none at the start of a paragraph.
        character(*), intent(in) :: s
        logical, intent(inout) :: space
        character(len=:), allocatable :: t
        integer :: j, n
        character :: ch
        allocate (character(len=len(s)) :: t)
        n = 0
        do j = 1, len(s)
            ch = s(j:j)
            if (ch == " " .or. ch == achar(9) .or. ch == achar(10) .or. ch == achar(13)) then
                if (space) cycle
                n = n + 1
                t(n:n) = " "
                space = .true.
            else
                n = n + 1
                t(n:n) = ch
                space = .false.
            end if
        end do
        t = t(1:n)
    end function collapse

    subroutine text_run(d, s, rp, link, k, node)
        type(odt_t), intent(inout) :: d
        character(*), intent(in) :: s, link
        type(rprops_t), intent(in) :: rp
        integer, intent(in) :: k, node
        integer :: r
        type(rprops_t) :: srp
        if (trim(rp%font) == "Symbol") then
            ! the Symbol font's Greek letters and signs as Unicode, in a font
            ! that has them, as the Word reader gives them
            srp = rp
            srp%font = "Times New Roman"
            r = doc_add_run(d, RUN_TEXT, symbol_unicode(s), srp)
        else
            r = doc_add_run(d, RUN_TEXT, s, rp)
        end if
        d%runs(r)%link = link
        d%runs(r)%part = k
        d%runs(r)%node = node
    end subroutine text_run

    integer function note_of(d, k, c) result(n)
        !! A text:note as a footnote or endnote of the model; its body is
        !! read once the paragraph that cites it is complete.
        type(odt_t), intent(inout) :: d
        integer, intent(in) :: k, c
        n = doc_add_note(d, attr(d, k, c, "text:note-class") == "endnote")
        call pend(d, 1, n, k, c)
    end function note_of

    subroutine annotation(d, k, c)
        !! A comment: its author, its text (read with the paragraph's
        !! pending parts) and, where named, the range up to its end mark.
        type(odt_t), intent(inout) :: d
        integer, intent(in) :: k, c
        type(comment_t), allocatable :: grown(:)
        integer :: j
        if (.not. allocated(d%comments)) allocate (d%comments(4))
        if (.not. allocated(d%comment_names)) allocate (d%comment_names(4))
        if (d%n_comments == size(d%comments)) then
            allocate (grown(max(4, 2 * d%n_comments)))
            grown(1:d%n_comments) = d%comments(1:d%n_comments)
            call move_alloc(grown, d%comments)
        end if
        if (size(d%comment_names) < size(d%comments)) d%comment_names = [character(len=64) :: d%comment_names, &
            (" ", j = 1, size(d%comments) - size(d%comment_names))]
        d%n_comments = d%n_comments + 1
        d%comments(d%n_comments) = comment_t(id=d%n_comments, run=d%n_runs + 1, para=d%n_paras)
        allocate (d%comments(d%n_comments)%blocks(0))
        d%comment_names(d%n_comments) = attr(d, k, c, "office:name")
        j = d%xml(k)%nodes(c)%first
        do while (j > 0)
            if (d%xml(k)%nodes(j)%kind == XML_ELEMENT) then
                if (xml_local(d%xml(k), j) == "creator") d%comments(d%n_comments)%author = xml_content(d%xml(k), j)
            end if
            j = d%xml(k)%nodes(j)%next
        end do
        call pend(d, 3, d%n_comments, k, c)
        ! a range open until its end (last -1)
        if (len_trim(d%comment_names(d%n_comments)) > 0) then
            d%comment_now = d%n_comments
            d%comments(d%n_comments)%last = -1
        end if
    end subroutine annotation

    subroutine annotation_end(d, name)
        !! The end of the range of the comment `name`; the runs that follow
        !! are in the latest range still open.
        type(odt_t), intent(inout) :: d
        character(*), intent(in) :: name
        integer :: j
        if (len(name) == 0) return
        do j = d%n_comments, 1, -1
            if (d%comments(j)%last /= -1 .or. trim(d%comment_names(j)) /= name) cycle
            d%comments(j)%last = d%n_runs
            exit
        end do
        d%comment_now = 0
        do j = d%n_comments, 1, -1
            if (d%comments(j)%last /= -1) cycle
            d%comment_now = j
            exit
        end do
    end subroutine annotation_end

    subroutine pend(d, kind, index, k, c)
        type(odt_t), intent(inout) :: d
        integer, intent(in) :: kind, index, k, c
        integer, allocatable :: grown(:, :)
        if (.not. allocated(d%pending)) allocate (d%pending(4, 16))
        if (d%n_pending == size(d%pending, 2)) then
            allocate (grown(4, 2 * d%n_pending))
            grown(:, 1:d%n_pending) = d%pending(:, 1:d%n_pending)
            call move_alloc(grown, d%pending)
        end if
        d%n_pending = d%n_pending + 1
        d%pending(:, d%n_pending) = [kind, index, k, c]
    end subroutine pend

    recursive subroutine read_pending(d, first)
        !! The notes and text boxes pended since `first`: their blocks.
        type(odt_t), intent(inout) :: d
        integer, intent(in) :: first
        integer :: j, kind, idx, k, c, body, first_para, last, j2, saved, saved_change
        type(rprops_t) :: crp
        character(len=:), allocatable :: lead, gap
        integer, allocatable :: blocks(:)
        last = d%n_pending
        ! notes and comments are in no range or change of the text around
        saved = d%comment_now
        d%comment_now = 0
        saved_change = d%change_now
        d%change_now = CHANGE_NONE
        do j = first, last
            kind = d%pending(1, j)
            idx = d%pending(2, j)
            k = d%pending(3, j)
            c = d%pending(4, j)
            if (kind == 1) then
                body = find(d, k, c, N_TEXT, "note-body")
                if (body <= 0) cycle
                first_para = d%n_paras + 1
                allocate (blocks(0))
                call blocks_of(d, k, body, blocks, 1)
                d%notes(idx)%blocks = blocks
                deallocate (blocks)
                if (first_para > d%n_paras) cycle
                ! the note's number before its text, as Word's footnoteRef does,
                ! in its mark style, and a space unless the text starts with one
                crp = d%paras(first_para)%mark
                crp%valign = VALIGN_SUPER
                j2 = style_of(d, "text", trim(d%mark_style(merge(2, 1, d%notes(idx)%endnote))))
                if (j2 > 0) call span_props(d, j2, crp)
                ! this note's own number style, as fortdoc writes it
                j2 = style_of(d, "text", attr(d, k, c, "fortdoc:citation-style"))
                if (j2 > 0) call span_props(d, j2, crp)
                lead = doc_para_text(d, first_para)
                gap = " "
                if (attr(d, k, c, "fortdoc:citation-space") == "false") gap = ""
                if (len(lead) > 0) then
                    if (lead(1:1) == " " .or. lead(1:1) == achar(9)) gap = ""
                end if
                call insert_run(d, first_para, xml_content(d%xml(k), find(d, k, c, N_TEXT, "note-citation")) // &
                    gap, crp)
            else if (kind == 3) then
                allocate (blocks(0))
                call blocks_of(d, k, c, blocks, 1)
                d%comments(idx)%blocks = blocks
                deallocate (blocks)
            else
                allocate (blocks(0))
                call blocks_of(d, k, c, blocks, 1)
                d%runs(idx)%blocks = blocks
                deallocate (blocks)
            end if
        end do
        d%comment_now = saved
        d%change_now = saved_change
        d%n_pending = first - 1
    end subroutine read_pending

    subroutine insert_run(d, p, s, rp)
        !! A text run at the start of paragraph p (runs of later paragraphs
        !! move along).
        type(odt_t), intent(inout) :: d
        integer, intent(in) :: p
        character(*), intent(in) :: s
        type(rprops_t), intent(in) :: rp
        integer :: r, j
        r = doc_add_run(d, RUN_TEXT, s, rp)
        d%runs(d%paras(p)%first_run + 1:d%n_runs) = d%runs(d%paras(p)%first_run:d%n_runs - 1)
        d%runs(d%paras(p)%first_run) = run_t(kind=RUN_TEXT, rp=rp)
        d%runs(d%paras(p)%first_run)%text = s
        d%runs(d%paras(p)%first_run)%link = ""
        d%runs(d%paras(p)%first_run)%image = ""
        d%paras(p)%n_runs = d%paras(p)%n_runs + 1
        do j = p + 1, d%n_paras
            d%paras(j)%first_run = d%paras(j)%first_run + 1
        end do
        ! and the comments' places
        do j = 1, d%n_comments
            if (d%comments(j)%run >= d%paras(p)%first_run) d%comments(j)%run = d%comments(j)%run + 1
            if (d%comments(j)%last >= d%paras(p)%first_run) d%comments(j)%last = d%comments(j)%last + 1
        end do
    end subroutine insert_run

    logical function formula(d, k, c, rp)
        !! A draw:object whose content is MathML, as an equation run.
        type(odt_t), intent(inout) :: d
        integer, intent(in) :: k, c
        type(rprops_t), intent(in) :: rp
        character(len=:), allocatable :: href, text
        type(status_t) :: st
        integer :: obj, r, head
        logical :: display
        formula = .false.
        obj = find(d, k, c, N_DRAW, "object")
        if (obj == 0) return
        href = attr(d, k, obj, "xlink:href")
        if (len(href) > 2) then
            if (href(1:2) == "./") href = href(3:)
        end if
        call part(d, href // "/content.xml", text, st)
        if (.not. st%ok()) return
        if (index(text, "Math/MathML") == 0) return
        call mathml_parse(text, d%math, head, display, st)
        ! an empty formula is still one
        if (.not. st%ok()) return
        r = doc_add_run(d, RUN_MATH, "", rp)
        d%runs(r)%math = head
        d%runs(r)%display = display
        d%runs(r)%part = k
        d%runs(r)%node = c
        formula = .true.
    end function formula

    subroutine frame(d, k, c, rp)
        !! A draw:frame: a picture or a text box, in the line when anchored
        !! as a character, else floating at its place.
        type(odt_t), intent(inout) :: d
        integer, intent(in) :: k, c
        type(rprops_t), intent(in) :: rp
        integer :: img, box, r, gs
        character(len=:), allocatable :: anchor
        img = find(d, k, c, N_DRAW, "image")
        box = find(d, k, c, N_DRAW, "text-box")
        ! a formula object: its equation, not its replacement picture
        if (formula(d, k, c, rp)) return
        if (img > 0) then
            r = doc_add_run(d, RUN_IMAGE, "", rp)
            d%runs(r)%image = attr(d, k, img, "xlink:href")
        else if (box > 0) then
            r = doc_add_run(d, RUN_BOX, "", rp)
            allocate (d%runs(r)%blocks(0))
            call pend(d, 2, r, k, box)
        else
            return
        end if
        d%runs(r)%cx = int(odf_twips(attr(d, k, c, "svg:width")), int64) * EMU_PER_TWIP
        d%runs(r)%cy = int(odf_twips(attr(d, k, c, "svg:height")), int64) * EMU_PER_TWIP
        if (d%runs(r)%cy == 0 .and. box > 0) &
            d%runs(r)%cy = int(odf_twips(attr(d, k, box, "fo:min-height")), int64) * EMU_PER_TWIP
        anchor = attr(d, k, c, "text:anchor-type")
        if (anchor == "as-char" .or. len(anchor) == 0) return
        d%runs(r)%floating = .true.
        d%runs(r)%h_off = int(odf_twips(attr(d, k, c, "svg:x")), int64) * EMU_PER_TWIP
        d%runs(r)%v_off = int(odf_twips(attr(d, k, c, "svg:y")), int64) * EMU_PER_TWIP
        d%runs(r)%h_rel = "column"
        d%runs(r)%v_rel = "paragraph"
        if (anchor == "page") then
            d%runs(r)%h_rel = "page"
            d%runs(r)%v_rel = "page"
        end if
        d%runs(r)%wrap = "square"
        gs = style_of(d, "graphic", attr(d, k, c, "draw:style-name"))
        if (gs > 0) then
            call resolve(d, gs)
            select case (trim(d%styles(gs)%wrap))
            case ("none"); d%runs(r)%wrap = "topAndBottom"
            case ("run-through")
                d%runs(r)%wrap = "none"
                d%runs(r)%behind = d%styles(gs)%background
            end select
            select case (trim(d%styles(gs)%h_rel))
            case ("page", "page-content", "page-start-margin", "page-end-margin")
                d%runs(r)%h_rel = merge("page  ", "margin", trim(d%styles(gs)%h_rel) == "page")
            end select
            select case (trim(d%styles(gs)%v_rel))
            case ("page"); d%runs(r)%v_rel = "page"
            case ("page-content"); d%runs(r)%v_rel = "margin"
            end select
            select case (trim(d%styles(gs)%h_pos))
            case ("center", "left", "right"); d%runs(r)%h_align = d%styles(gs)%h_pos
            end select
            select case (trim(d%styles(gs)%v_pos))
            case ("top", "bottom")
                d%runs(r)%v_align = d%styles(gs)%v_pos
            case ("middle")
                d%runs(r)%v_align = "center"
            end select
        end if
    end subroutine frame

    ! --- tables --------------------------------------------------------------

    recursive subroutine table_of(d, k, node, list)
        !! A table:table: its column grid, rows and cells, spans as cells
        !! wider than a column and covered cells under a taller one.
        type(odt_t), intent(inout) :: d
        integer, intent(in) :: k, node
        integer, allocatable, intent(inout) :: list(:)
        integer :: t, j, c, ncols, rep, w
        integer, allocatable :: grid(:), below(:), below_span(:)
        t = doc_add_table(d)
        d%tables(t)%part = k
        d%tables(t)%node = node
        j = style_of(d, "table", attr(d, k, node, "table:style-name"))
        if (j > 0) then
            call resolve(d, j)
            d%tables(t)%align = d%styles(j)%align
            if (d%styles(j)%width > 0) then
                d%tables(t)%width_type = WIDTH_TWIPS
                d%tables(t)%width = d%styles(j)%width
            end if
        end if
        allocate (grid(0))
        call columns(node)
        d%tables(t)%grid = grid
        d%tables(t)%fixed = .true.
        ncols = size(grid)
        allocate (below(max(1, ncols)), below_span(max(1, ncols)))
        below = 0
        below_span = 1
        call rows(node, .false.)
        call doc_add_block(d, BLOCK_TABLE, t, list)
    contains
        recursive subroutine columns(e)
            integer, intent(in) :: e
            integer :: c2, s
            c2 = d%xml(k)%nodes(e)%first
            do while (c2 > 0)
                if (is(d, k, c2, N_TABLE, "table-column")) then
                    rep = max(1, int_attr(attr(d, k, c2, "table:number-columns-repeated")))
                    s = style_of(d, "table-column", attr(d, k, c2, "table:style-name"))
                    w = 1440
                    if (s > 0) then
                        call resolve(d, s)
                        if (d%styles(s)%width > 0) w = d%styles(s)%width
                    end if
                    grid = [grid, spread(w, 1, rep)]
                else if (is(d, k, c2, N_TABLE, "table-columns") .or. is(d, k, c2, N_TABLE, "table-header-columns") &
                    .or. is(d, k, c2, N_TABLE, "table-column-group")) then
                    call columns(c2)
                end if
                c2 = d%xml(k)%nodes(c2)%next
            end do
        end subroutine columns

        recursive subroutine rows(e, header)
            integer, intent(in) :: e
            logical, intent(in) :: header
            integer :: r, s
            r = d%xml(k)%nodes(e)%first
            do while (r > 0)
                if (is(d, k, r, N_TABLE, "table-row")) then
                    rep = max(1, int_attr(attr(d, k, r, "table:number-rows-repeated")))
                    do s = 1, min(rep, 100)
                        call row(r, header)
                    end do
                else if (is(d, k, r, N_TABLE, "table-header-rows")) then
                    call rows(r, .true.)
                else if (is(d, k, r, N_TABLE, "table-rows") .or. is(d, k, r, N_TABLE, "table-row-group")) then
                    call rows(r, header)
                end if
                r = d%xml(k)%nodes(r)%next
            end do
        end subroutine rows

        recursive subroutine row(r, header)
            integer, intent(in) :: r
            logical, intent(in) :: header
            type(row_t) :: rw
            type(row_t), allocatable :: grown(:)
            type(cell_t) :: cell
            integer :: e, s, col, span, vspan, crep, q, skip
            rw%node = r
            rw%header = header
            allocate (rw%cells(0))
            s = style_of(d, "table-row", attr(d, k, r, "table:style-name"))
            if (s > 0) then
                call resolve(d, s)
                rw%height = d%styles(s)%row_height
                rw%exact = .not. d%styles(s)%row_min .and. d%styles(s)%row_height > 0
            end if
            col = 1
            skip = 0
            e = d%xml(k)%nodes(r)%first
            do while (e > 0)
                if (is(d, k, e, N_TABLE, "table-cell") .or. is(d, k, e, N_TABLE, "covered-table-cell")) then
                    crep = max(1, int_attr(attr(d, k, e, "table:number-columns-repeated")))
                    do q = 1, min(crep, 64)
                        if (skip > 0 .and. is(d, k, e, N_TABLE, "covered-table-cell")) then
                            skip = skip - 1
                            col = col + 1
                            cycle
                        end if
                        if (is(d, k, e, N_TABLE, "covered-table-cell")) then
                            ! under a cell spanning rows: a continued cell; else
                            ! part of a span to the left, which has its width
                            if (col <= size(below)) then
                                if (below(col) > 0) then
                                    ! as wide as the cell above, whose
                                    ! columns its covered cells take
                                    cell = cell_t(col=col, span=below_span(col), vmerge=VMERGE_CONTINUE, node=e)
                                    if (col <= ncols) cell%width = sum(grid(col:min(ncols, col + cell%span - 1)))
                                    allocate (cell%blocks(0))
                                    rw%cells = [rw%cells, cell]
                                    below(col) = below(col) - 1
                                    skip = cell%span - 1
                                    col = col + 1
                                    cycle
                                end if
                            end if
                            col = col + 1
                            cycle
                        end if
                        span = max(1, int_attr(attr(d, k, e, "table:number-columns-spanned")))
                        vspan = max(1, int_attr(attr(d, k, e, "table:number-rows-spanned")))
                        cell = cell_t(col=col, span=span, node=e)
                        if (vspan > 1) then
                            cell%vmerge = VMERGE_RESTART
                            if (col <= size(below)) then
                                below(col) = vspan - 1
                                below_span(col) = span
                            end if
                        end if
                        if (col <= ncols) cell%width = sum(grid(col:min(ncols, col + span - 1)))
                        s = style_of(d, "table-cell", attr(d, k, e, "table:style-name"))
                        if (s > 0) then
                            call resolve(d, s)
                            cell%tc = d%styles(s)%tc
                            cell%fill = d%styles(s)%tc%fill
                            if (cell%fill == UNSET) cell%fill = -1
                        end if
                        allocate (cell%blocks(0))
                        call blocks_of(d, k, e, cell%blocks, 1)
                        rw%cells = [rw%cells, cell]
                        ! the columns it spans each have a covered cell of their own
                        col = col + 1
                    end do
                end if
                e = d%xml(k)%nodes(e)%next
            end do
            if (.not. allocated(d%tables(t)%rows)) allocate (d%tables(t)%rows(0))
            allocate (grown(size(d%tables(t)%rows) + 1))
            grown(1:size(d%tables(t)%rows)) = d%tables(t)%rows
            grown(size(grown)) = rw
            call move_alloc(grown, d%tables(t)%rows)
        end subroutine row
    end subroutine table_of


    ! --- spreadsheets --------------------------------------------------------

    subroutine ods_set_cell(d, sheet, row, col, text, st, result_kind, result_num, result_text)
        !! Cell (row, col) of table number `sheet` set to `text`: a number
        !! when it reads as one, a formula when it starts with "=" (its A1
        !! references and commas turned into OpenFormula's [.A1] and
        !! semicolons), else a text; empty text empties it. Runs of repeated
        !! rows and cells are split around it; the cell keeps its style.
        type(odt_t), intent(inout) :: d
        integer, intent(in) :: sheet, row, col
        character(*), intent(in) :: text
        type(status_t), intent(out) :: st
        ! a formula's calculated result, stored as the cell's value: its
        ! CELL_* kind, number (1 for true) and text (an error's code)
        integer, intent(in), optional :: result_kind
        real(8), intent(in), optional :: result_num
        character(*), intent(in), optional :: result_text
        integer :: sp, t, n, r, at, rep, last, k
        integer, allocatable :: rows(:)
        character(len=:), allocatable :: x, ref
        type(xml_patch_t) :: p
        st = status_t()
        sp = find(d, 1, find(d, 1, d%xml(1)%root, N_OFFICE, "body"), N_OFFICE, "spreadsheet")
        if (sp <= 0 .or. sheet < 1 .or. row < 1 .or. col < 1) then
            st = status_fail(STD_ERR_FORMAT, "no such cell")
            return
        end if
        t = d%xml(1)%nodes(sp)%first
        n = 0
        do while (t > 0)
            if (is(d, 1, t, N_TABLE, "table")) then
                n = n + 1
                if (n == sheet) exit
            end if
            t = d%xml(1)%nodes(t)%next
        end do
        if (t <= 0) then
            st = status_fail(STD_ERR_FORMAT, "no such sheet")
            return
        end if
        allocate (rows(0))
        call collect_rows(t)
        ! the row element holding the row
        at = 0
        last = 0
        do k = 1, size(rows)
            rep = max(1, int_attr(attr(d, 1, rows(k), "table:number-rows-repeated")))
            if (at + rep >= row) exit
            at = at + rep
            last = rows(k)
        end do
        if (k <= size(rows)) then
            r = rows(k)
            ! the run split around the row: those before, it, those after
            x = ""
            if (row - at - 1 > 0) x = x // with_repeat(element(r), "table:number-rows-repeated", row - at - 1)
            x = x // new_row(element(r))
            if (at + rep - row > 0) x = x // with_repeat(element(r), "table:number-rows-repeated", at + rep - row)
            p = patch(d%xml(1)%nodes(r)%open_lo, d%xml(1)%nodes(r)%close_hi, x)
        else
            ! below the table's rows: empty ones up to it, then it
            x = ""
            if (row - at - 1 > 0) x = '<table:table-row table:number-rows-repeated="' // itoa(row - at - 1) // &
                '"><table:table-cell/></table:table-row>'
            x = x // new_row("<table:table-row></table:table-row>")
            if (last > 0) then
                p = patch(d%xml(1)%nodes(last)%close_hi + 1, d%xml(1)%nodes(last)%close_hi, x)
            else
                p = patch(d%xml(1)%nodes(t)%close_lo, d%xml(1)%nodes(t)%close_lo - 1, x)
            end if
        end if
        call odt_reload(d, xml_serialize(d%xml(1), [p]), d%xml(2)%text, st)
    contains
        recursive subroutine collect_rows(e)
            !! The table's row elements in order, also inside header rows and groups.
            integer, intent(in) :: e
            integer :: c
            c = d%xml(1)%nodes(e)%first
            do while (c > 0)
                if (is(d, 1, c, N_TABLE, "table-row")) then
                    rows = [rows, c]
                else if (is(d, 1, c, N_TABLE, "table-header-rows") .or. is(d, 1, c, N_TABLE, "table-rows") .or. &
                    is(d, 1, c, N_TABLE, "table-row-group")) then
                    call collect_rows(c)
                end if
                c = d%xml(1)%nodes(c)%next
            end do
        end subroutine collect_rows

        function element(e) result(s)
            integer, intent(in) :: e
            character(len=:), allocatable :: s
            s = d%xml(1)%text(d%xml(1)%nodes(e)%open_lo:d%xml(1)%nodes(e)%close_hi)
        end function element

        function new_row(old) result(s)
            !! Row element text `old` (one row) with the cell set.
            character(*), intent(in) :: old
            character(len=:), allocatable :: s, body, cells, tag
            type(xml_doc_t) :: rx
            type(status_t) :: rst
            integer :: c, cat, crep, open_end
            ! the row alone, parsed with the namespaces it needs
            call xml_parse('<w xmlns:table="urn:oasis:names:tc:opendocument:xmlns:table:1.0" ' // &
                'xmlns:office="urn:oasis:names:tc:opendocument:xmlns:office:1.0" ' // &
                'xmlns:text="urn:oasis:names:tc:opendocument:xmlns:text:1.0">' // old // '</w>', rx, rst)
            c = rx%nodes(rx%root)%first
            do while (c > 0)
                if (rx%nodes(c)%kind == XML_ELEMENT) exit
                c = rx%nodes(c)%next
            end do
            tag = with_repeat(rx%text(rx%nodes(c)%open_lo:rx%nodes(c)%open_hi), "table:number-rows-repeated", 1)
            if (rx%nodes(c)%close_lo == rx%nodes(c)%open_lo) then
                ! <table:table-row .../>: opened up
                open_end = len(tag) - 1
                if (tag(open_end:open_end) == "/") tag = tag(:open_end - 1) // ">"
            end if
            cells = ""
            cat = 0
            body = ""
            c = rx%nodes(c)%first
            do while (c > 0)
                if (rx%nodes(c)%kind == XML_ELEMENT) then
                    body = rx%text(rx%nodes(c)%open_lo:rx%nodes(c)%close_hi)
                    crep = max(1, int_attr(xml_attr(rx, c, "table:number-columns-repeated")))
                    if (cat < col .and. cat + crep >= col) then
                        if (col - cat - 1 > 0) cells = cells // with_repeat(body, "table:number-columns-repeated", &
                            col - cat - 1)
                        cells = cells // new_cell(xml_attr(rx, c, "table:style-name"))
                        if (cat + crep - col > 0) cells = cells // with_repeat(body, "table:number-columns-repeated", &
                            cat + crep - col)
                    else
                        cells = cells // body
                    end if
                    cat = cat + crep
                end if
                c = rx%nodes(c)%next
            end do
            if (cat < col) then
                if (col - cat - 1 > 0) cells = cells // '<table:table-cell table:number-columns-repeated="' // &
                    itoa(col - cat - 1) // '"/>'
                cells = cells // new_cell("")
            end if
            s = tag // cells // "</table:table-row>"
        end function new_row

        function new_cell(style) result(c)
            character(*), intent(in) :: style
            character(len=:), allocatable :: c, sty
            real(8) :: v
            integer :: ios
            sty = ""
            if (len(style) > 0) sty = ' table:style-name="' // style // '"'
            if (len(text) == 0) then
                c = "<table:table-cell" // sty // "/>"
                return
            end if
            read (text, *, iostat=ios) v
            if (text(1:1) == "=") then
                c = '<table:table-cell' // sty // ' table:formula="of:=' // xml_escape(open_formula(text(2:))) // &
                    '"' // result_xml()
            else if (ios == 0 .and. verify(trim(adjustl(text)), "0123456789.+-eE") == 0) then
                c = '<table:table-cell' // sty // ' office:value-type="float" office:value="' // &
                    trim(adjustl(text)) // '"><text:p>' // trim(adjustl(text)) // '</text:p></table:table-cell>'
            else
                c = '<table:table-cell' // sty // ' office:value-type="string"><text:p>' // xml_escape(text) // &
                    '</text:p></table:table-cell>'
            end if
        end function new_cell

        function result_xml() result(c)
            !! The rest of a formula cell: its result's value and text, or
            !! none.
            character(len=:), allocatable :: c, shown
            c = "/>"
            if (.not. present(result_kind)) return
            select case (result_kind)
            case (CELL_NUMBER)
                shown = shortest(result_num)
                c = ' office:value-type="float" office:value="' // shown // '"><text:p>' // shown // &
                    '</text:p></table:table-cell>'
            case (CELL_BOOL)
                shown = merge("TRUE ", "FALSE", result_num /= 0d0)
                c = ' office:value-type="boolean" office:boolean-value="' // merge("true ", "false", &
                    result_num /= 0d0) // '"><text:p>' // trim(shown) // '</text:p></table:table-cell>'
                c = replace_blank(c)
            case (CELL_STRING)
                c = ' office:value-type="string" office:string-value="' // xml_escape(result_text) // '"><text:p>' // &
                    xml_escape(result_text) // '</text:p></table:table-cell>'
            case (CELL_ERROR)
                c = '><text:p>' // xml_escape(result_text) // '</text:p></table:table-cell>'
            end select
        end function result_xml

        function shortest(x) result(t)
            !! x with the fewest decimals that read back as x.
            real(8), intent(in) :: x
            character(len=:), allocatable :: t
            character(len=48) :: w
            real(8) :: y
            integer :: dg, ios
            if (x == aint(x) .and. abs(x) < 1d15) then
                write (w, '(i0)') nint(x, 8)
                t = trim(w)
                return
            end if
            do dg = 1, 17
                write (w, '(es0.' // itoa(dg - 1) // 'e3)') x
                read (w, *, iostat=ios) y
                if (ios == 0 .and. y == x) exit
            end do
            if (abs(x) >= 1d-4 .and. abs(x) < 1d15) then
                write (w, '(f0.' // itoa(max(0, dg - 1 - floor(log10(abs(x))))) // ')') x
                t = trim(adjustl(w))
                if (t(1:1) == ".") t = "0" // t
                if (t(1:min(2, len(t))) == "-.") t = "-0" // t(2:)
            else
                t = trim(adjustl(w))
            end if
        end function shortest

        function replace_blank(t) result(u)
            !! The padding of "true " dropped inside the attribute.
            character(*), intent(in) :: t
            character(len=:), allocatable :: u
            integer :: i
            u = t
            i = index(u, 'boolean-value="true "')
            if (i > 0) u = u(:i + 18) // u(i + 20:)
        end function replace_blank
    end subroutine ods_set_cell

    subroutine ods_insert(d, sheet, rows, at, n, st)
        !! n rows (rows true) or columns inserted before row or column `at`
        !! of table number `sheet` (n < 0: -n of them deleted from `at`
        !! on). Runs of repeated rows, columns and cells are split where
        !! needed; the formulas of every table follow (references into
        !! deleted cells become #REF!).
        type(odt_t), intent(inout) :: d
        integer, intent(in) :: sheet, at, n
        logical, intent(in) :: rows
        type(status_t), intent(out) :: st
        type(xml_patch_t), allocatable :: ps(:)
        integer :: sp, t, k, e, table
        character(len=:), allocatable :: target, here, f
        st = status_t()
        sp = find(d, 1, find(d, 1, d%xml(1)%root, N_OFFICE, "body"), N_OFFICE, "spreadsheet")
        if (sp <= 0 .or. sheet < 1 .or. at < 1 .or. n == 0) then
            st = status_fail(STD_ERR_FORMAT, "no such table, row or column")
            return
        end if
        ! the table, and its name
        t = d%xml(1)%nodes(sp)%first
        k = 0
        table = 0
        do while (t > 0)
            if (is(d, 1, t, N_TABLE, "table")) then
                k = k + 1
                if (k == sheet) table = t
            end if
            t = d%xml(1)%nodes(t)%next
        end do
        if (table == 0) then
            st = status_fail(STD_ERR_FORMAT, "no such table")
            return
        end if
        target = attr(d, 1, table, "table:name")
        allocate (ps(0))
        if (rows) then
            call row_patches()
        else
            call column_patches()
        end if
        ! the formulas of every table, outside the parts already patched
        here = ""
        do e = 1, size(d%xml(1)%nodes)
            if (d%xml(1)%nodes(e)%kind /= XML_ELEMENT) cycle
            if (is(d, 1, e, N_TABLE, "table")) here = attr(d, 1, e, "table:name")
            if (.not. is(d, 1, e, N_TABLE, "table-cell")) cycle
            f = attr(d, 1, e, "table:formula")
            if (len(f) == 0) cycle
            if (inside_patch(e)) cycle
            ps = [ps, patch(d%xml(1)%nodes(e)%open_lo, d%xml(1)%nodes(e)%open_hi, &
                formula_tag(e, here))]
        end do
        call sort_patches(ps)
        call odt_reload(d, xml_serialize(d%xml(1), ps), d%xml(2)%text, st)
    contains
        function formula_tag(e, here) result(tag)
            !! Cell e's start tag with its formula moved.
            integer, intent(in) :: e
            character(*), intent(in) :: here
            character(len=:), allocatable :: tag
            tag = d%xml(1)%text(d%xml(1)%nodes(e)%open_lo:d%xml(1)%nodes(e)%open_hi)
            tag = with_formula(tag, moved_formula(attr(d, 1, e, "table:formula"), here))
        end function formula_tag

        function moved_formula(f0, here) result(g)
            character(*), intent(in) :: f0, here
            character(len=:), allocatable :: g
            g = "of:=" // open_formula(shift_formula(excel_formula(f0), here, target, rows, at, n))
        end function moved_formula

        function with_formula(tag, f0) result(out)
            !! A start tag with its table:formula attribute set to f0.
            character(*), intent(in) :: tag, f0
            character(len=:), allocatable :: out
            integer :: a, q1, q2
            a = index(tag, ' table:formula="')
            if (a == 0) then
                out = tag
                return
            end if
            q1 = a + len(' table:formula="')
            q2 = q1 + index(tag(q1:), '"') - 1
            out = tag(:q1 - 1) // xml_escape(f0) // tag(q2:)
        end function with_formula

        logical function inside_patch(e)
            !! Whether node e lies in a part an earlier patch replaces.
            integer, intent(in) :: e
            integer :: j
            inside_patch = .false.
            do j = 1, size(ps)
                if (d%xml(1)%nodes(e)%open_lo >= ps(j)%lo .and. d%xml(1)%nodes(e)%open_lo <= ps(j)%hi) then
                    inside_patch = .true.
                    return
                end if
            end do
        end function inside_patch

        subroutine row_patches()
            !! The table's rows: n empty rows before row `at`, or rows at ..
            !! at - n - 1 left out, runs of repeated rows split around them.
            integer :: r, first_row, rep, keep_before, keep_after, last
            character(len=:), allocatable :: el, blank
            logical :: done
            blank = '<table:table-row'
            if (abs(n) > 1) blank = blank // ' table:number-rows-repeated="' // itoa(abs(n)) // '"'
            blank = blank // '><table:table-cell/></table:table-row>'
            first_row = 1
            done = .false.
            r = d%xml(1)%nodes(table)%first
            do while (r > 0)
                if (is(d, 1, r, N_TABLE, "table-row")) then
                    rep = max(1, int_attr(attr(d, 1, r, "table:number-rows-repeated")))
                    last = first_row + rep - 1
                    el = d%xml(1)%text(d%xml(1)%nodes(r)%open_lo:d%xml(1)%nodes(r)%close_hi)
                    if (n > 0 .and. .not. done .and. at >= first_row .and. at <= last) then
                        keep_before = at - first_row
                        if (keep_before == 0) then
                            ps = [ps, patch(d%xml(1)%nodes(r)%open_lo, d%xml(1)%nodes(r)%open_lo - 1, blank)]
                        else
                            ps = [ps, patch(d%xml(1)%nodes(r)%open_lo, d%xml(1)%nodes(r)%close_hi, &
                                with_repeat(el, "table:number-rows-repeated", keep_before) // blank // &
                                with_repeat(el, "table:number-rows-repeated", rep - keep_before))]
                        end if
                        done = .true.
                    else if (n < 0 .and. last >= at .and. first_row <= at - n - 1) then
                        keep_before = max(0, at - first_row)
                        keep_after = max(0, last - (at - n - 1))
                        ps = [ps, patch(d%xml(1)%nodes(r)%open_lo, d%xml(1)%nodes(r)%close_hi, &
                            merge_repeat(el, keep_before) // merge_repeat(el, keep_after))]
                    end if
                    first_row = last + 1
                else if (is(d, 1, r, N_TABLE, "table-header-rows") .or. is(d, 1, r, N_TABLE, "table-row-group")) then
                    ! rows inside groups count but are left as they are
                    first_row = first_row + count_rows(r)
                end if
                r = d%xml(1)%nodes(r)%next
            end do
        end subroutine row_patches

        function merge_repeat(el, count) result(out)
            !! el repeated count times as one element, or nothing.
            character(*), intent(in) :: el
            integer, intent(in) :: count
            character(len=:), allocatable :: out
            out = ""
            if (count > 0) out = with_repeat(el, "table:number-rows-repeated", count)
        end function merge_repeat

        integer function count_rows(g) result(c)
            integer, intent(in) :: g
            integer :: q
            c = 0
            q = d%xml(1)%nodes(g)%first
            do while (q > 0)
                if (is(d, 1, q, N_TABLE, "table-row")) c = c + max(1, int_attr(attr(d, 1, q, &
                    "table:number-rows-repeated")))
                q = d%xml(1)%nodes(q)%next
            end do
        end function count_rows

        subroutine column_patches()
            !! In every row of the table, n empty cells before column `at`,
            !! or the cells of columns at .. at - n - 1 left out; the column
            !! definitions likewise.
            integer :: r
            r = d%xml(1)%nodes(table)%first
            do while (r > 0)
                if (is(d, 1, r, N_TABLE, "table-column")) then
                    call columns_of_parent(table, "table-column")
                    exit
                end if
                r = d%xml(1)%nodes(r)%next
            end do
            r = d%xml(1)%nodes(table)%first
            do while (r > 0)
                if (is(d, 1, r, N_TABLE, "table-row")) call columns_of_parent(r, "table-cell")
                r = d%xml(1)%nodes(r)%next
            end do
        end subroutine column_patches

        subroutine columns_of_parent(p, local)
            !! The children `local` of p (cells of a row, or the table's
            !! columns) split, added to or cut for the columns.
            integer, intent(in) :: p
            character(*), intent(in) :: local
            integer :: c, first_col, rep, last, keep_before, keep_after
            character(len=:), allocatable :: el, blank
            logical :: done
            blank = '<table:' // local
            if (abs(n) > 1) blank = blank // ' table:number-columns-repeated="' // itoa(abs(n)) // '"'
            blank = blank // '/>'
            first_col = 1
            done = .false.
            c = d%xml(1)%nodes(p)%first
            do while (c > 0)
                if (is(d, 1, c, N_TABLE, local) .or. (local == "table-cell" .and. &
                    is(d, 1, c, N_TABLE, "covered-table-cell"))) then
                    rep = max(1, int_attr(attr(d, 1, c, "table:number-columns-repeated")))
                    last = first_col + rep - 1
                    el = d%xml(1)%text(d%xml(1)%nodes(c)%open_lo:d%xml(1)%nodes(c)%close_hi)
                    if (n > 0 .and. .not. done .and. at >= first_col .and. at <= last) then
                        keep_before = at - first_col
                        if (keep_before == 0) then
                            ps = [ps, patch(d%xml(1)%nodes(c)%open_lo, d%xml(1)%nodes(c)%open_lo - 1, blank)]
                        else
                            ps = [ps, patch(d%xml(1)%nodes(c)%open_lo, d%xml(1)%nodes(c)%close_hi, &
                                with_repeat(el, "table:number-columns-repeated", keep_before) // blank // &
                                with_repeat(el, "table:number-columns-repeated", rep - keep_before))]
                        end if
                        done = .true.
                    else if (n < 0 .and. last >= at .and. first_col <= at - n - 1) then
                        keep_before = max(0, at - first_col)
                        keep_after = max(0, last - (at - n - 1))
                        el = ""
                        if (keep_before > 0) el = with_repeat(d%xml(1)%text(d%xml(1)%nodes(c)%open_lo: &
                            d%xml(1)%nodes(c)%close_hi), "table:number-columns-repeated", keep_before)
                        if (keep_after > 0) el = el // with_repeat(d%xml(1)%text(d%xml(1)%nodes(c)%open_lo: &
                            d%xml(1)%nodes(c)%close_hi), "table:number-columns-repeated", keep_after)
                        ps = [ps, patch(d%xml(1)%nodes(c)%open_lo, d%xml(1)%nodes(c)%close_hi, el)]
                    end if
                    first_col = last + 1
                end if
                c = d%xml(1)%nodes(c)%next
            end do
        end subroutine columns_of_parent

        subroutine sort_patches(list)
            type(xml_patch_t), intent(inout) :: list(:)
            type(xml_patch_t) :: tmp
            integer :: i, j
            do i = 2, size(list)
                tmp = list(i)
                j = i - 1
                do while (j >= 1)
                    if (list(j)%lo <= tmp%lo) exit
                    list(j + 1) = list(j)
                    j = j - 1
                end do
                list(j + 1) = tmp
            end do
        end subroutine sort_patches
    end subroutine ods_insert

    function with_repeat(el, name, n) result(s)
        !! Element text `el` with its attribute `name` set to n (removed for 1).
        character(*), intent(in) :: el, name
        integer, intent(in) :: n
        character(len=:), allocatable :: s
        integer :: a, q1, q2, gt
        s = el
        a = index(s, " " // name // "=")
        gt = index(s, ">")
        if (a > 0 .and. a < gt) then
            q1 = a + len(name) + 2
            q2 = q1 + index(s(q1 + 1:), s(q1:q1))
            s = s(:a - 1) // s(q2 + 1:)
        end if
        if (n == 1) return
        ! after the element's name
        a = scan(s(2:), " />") + 1
        s = s(:a - 1) // " " // name // '="' // itoa(n) // '"' // s(a:)
    end function with_repeat

    function excel_formula(f) result(s)
        !! An OpenFormula (of:=SUM([.A1:.B2];[$Sheet2.C3])) in the A1 style
        !! of xlsx without its = (SUM(A1:B2,Sheet2!C3)); quoted text kept.
        character(*), intent(in) :: f
        character(len=:), allocatable :: s, ref
        integer :: k, j, dot
        logical :: quoted
        s = ""
        k = 1
        if (index(f, "of:") == 1) k = 4
        if (k <= len(f)) then
            if (f(k:k) == "=") k = k + 1
        end if
        quoted = .false.
        do while (k <= len(f))
            if (f(k:k) == '"') then
                quoted = .not. quoted
                s = s // f(k:k)
                k = k + 1
            else if (.not. quoted .and. f(k:k) == "[") then
                j = index(f(k:), "]")
                if (j == 0) then
                    s = s // f(k:)
                    exit
                end if
                ref = f(k + 1:k + j - 2)
                s = s // a1(ref)
                k = k + j
            else if (.not. quoted .and. f(k:k) == ";") then
                s = s // ","
                k = k + 1
            else
                s = s // f(k:k)
                k = k + 1
            end if
        end do
    contains
        function a1(r) result(t)
            !! .A1, .A1:.B2, $Sheet.A1 or 'My sheet'.A1 as A1, A1:B2, Sheet!A1.
            character(*), intent(in) :: r
            character(len=:), allocatable :: t
            integer :: colon
            colon = index(r, ":.")
            if (colon == 0) colon = index(r, ":")
            if (colon > 0) then
                t = corner(r(:colon - 1)) // ":" // corner(r(colon + 1:))
            else
                t = corner(r)
            end if
        end function a1

        function corner(r) result(t)
            character(*), intent(in) :: r
            character(len=:), allocatable :: t, sheet
            dot = index(r, ".", back=.true.)
            if (dot <= 1) then
                t = r(dot + 1:)
                return
            end if
            sheet = r(:dot - 1)
            if (sheet(1:1) == "$") sheet = sheet(2:)
            t = sheet // "!" // r(dot + 1:)
        end function corner
    end function excel_formula

    function open_formula(f) result(s)
        !! An A1-style formula in OpenFormula: B3 as [.B3], A1:B2 as [.A1:.B2],
        !! commas between arguments as semicolons; quoted text unchanged.
        character(*), intent(in) :: f
        character(len=:), allocatable :: s, tok
        integer :: k, j
        logical :: quoted
        s = ""
        k = 1
        quoted = .false.
        do while (k <= len(f))
            if (f(k:k) == '"') then
                quoted = .not. quoted
                s = s // f(k:k)
                k = k + 1
                cycle
            end if
            if (.not. quoted .and. is_ref_start(k)) then
                j = k
                do while (j <= len(f))
                    if (scan(f(j:j), "ABCDEFGHIJKLMNOPQRSTUVWXYZ$") == 0) exit
                    j = j + 1
                end do
                do while (j <= len(f))
                    if (scan(f(j:j), "0123456789$") == 0) exit
                    j = j + 1
                end do
                tok = f(k:j - 1)
                if (j <= len(f) - 1) then
                    if (f(j:j) == ":" .and. is_ref_start(j + 1)) then
                        k = j + 1
                        j = k
                        do while (j <= len(f))
                            if (scan(f(j:j), "ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789$") == 0) exit
                            j = j + 1
                        end do
                        s = s // "[." // tok // ":." // f(k:j - 1) // "]"
                        k = j
                        cycle
                    end if
                end if
                s = s // "[." // tok // "]"
                k = j
                cycle
            end if
            if (.not. quoted .and. f(k:k) == ",") then
                s = s // ";"
            else
                s = s // f(k:k)
            end if
            k = k + 1
        end do
    contains
        logical function is_ref_start(i)
            !! Letters then digits at i, not part of a longer name.
            integer, intent(in) :: i
            integer :: m
            is_ref_start = .false.
            if (i > len(f)) return
            if (i > 1) then
                if (scan(f(i - 1:i - 1), "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz_.") > 0) return
            end if
            m = i
            if (f(m:m) == "$") m = m + 1
            if (m > len(f)) return
            if (scan(f(m:m), "ABCDEFGHIJKLMNOPQRSTUVWXYZ") == 0) return
            do while (m <= len(f))
                if (scan(f(m:m), "ABCDEFGHIJKLMNOPQRSTUVWXYZ") == 0) exit
                m = m + 1
            end do
            if (m <= len(f)) then
                if (f(m:m) == "$") m = m + 1
            end if
            if (m > len(f)) return
            is_ref_start = scan(f(m:m), "0123456789") > 0
            ! a function name is followed by "("
        end function is_ref_start
    end function open_formula

    function itoa(n) result(s)
        integer, intent(in) :: n
        character(len=:), allocatable :: s
        character(len=16) :: t
        write (t, '(i0)') n
        s = trim(t)
    end function itoa

    type(xml_patch_t) function patch(lo, hi, text) result(p)
        integer, intent(in) :: lo, hi
        character(*), intent(in) :: text
        p%lo = lo
        p%hi = hi
        p%text = text
    end function patch

    subroutine presentation_of(d, node)
        !! The draw:page elements of office:presentation `node` as slides:
        !! the master page's own shapes (not its placeholders), then the
        !! page's frames (text boxes and pictures), shapes, lines and groups,
        !! each filled, outlined and with its text as its styles say; the
        !! page's or master's fill as the background; the notes page's text
        !! as the slide's notes.
        type(odt_t), intent(inout) :: d
        integer, intent(in) :: node
        integer :: pg, mp, n
        type(slide_t) :: sl
        type(slide_t), allocatable :: grown(:)
        ! each shape's element in content.xml (0 for a master's)
        integer, allocatable :: source(:)
        allocate (source(0))
        allocate (d%slides(0))
        d%compat = 15
        call slide_size()
        pg = d%xml(1)%nodes(node)%first
        do while (pg > 0)
            if (is(d, 1, pg, N_DRAW, "page")) then
                sl = slide_t()
                allocate (sl%shapes(0), sl%notes(0))
                mp = master_page(attr(d, 1, pg, "draw:master-page-name"))
                sl%background = int(z'FFFFFF')
                if (mp > 0) call page_fill(2, attr(d, 2, mp, "draw:style-name"), sl%background)
                call page_fill(1, attr(d, 1, pg, "draw:style-name"), sl%background)
                if (mp > 0) call shapes_in(2, mp, sl%shapes, .true.)
                call shapes_in(1, pg, sl%shapes, .false.)
                n = find(d, 1, pg, N_PRES, "notes")
                if (n > 0) call notes_of(n, sl%notes)
                call transition_of(pg, sl)
                call effects_of(pg, sl)
                allocate (grown(size(d%slides) + 1))
                grown(1:size(d%slides)) = d%slides
                grown(size(grown)) = sl
                call move_alloc(grown, d%slides)
            end if
            pg = d%xml(1)%nodes(pg)%next
        end do
        call resolve_pages()
    contains
        subroutine resolve_pages()
            !! Jumps to a page by name as jumps to its slide's number.
            integer :: j, n, p
            character(len=:), allocatable :: name
            do j = 1, d%n_shapes
                if (index(d%shapes(j)%action, "page:") /= 1) cycle
                name = trim(d%shapes(j)%action(6:))
                d%shapes(j)%action = ""
                n = 0
                p = d%xml(1)%nodes(node)%first
                do while (p > 0)
                    if (is(d, 1, p, N_DRAW, "page")) then
                        n = n + 1
                        if (attr(d, 1, p, "draw:name") == name) then
                            write (d%shapes(j)%action, '("slide:", i0)') n
                            exit
                        end if
                    end if
                    p = d%xml(1)%nodes(p)%next
                end do
            end do
        end subroutine resolve_pages

        subroutine slide_size()
            !! The page size of the first master's page layout (not of the
            !! notes or handout pages).
            integer :: j, pl, m
            character(len=:), allocatable :: layout
            m = master_page("")
            layout = ""
            if (m > 0) layout = attr(d, 2, m, "style:page-layout-name")
            do j = 1, d%n_styles
                if (trim(d%styles(j)%family) /= "page-layout") cycle
                if (len(layout) > 0 .and. trim(d%styles(j)%name) /= layout) cycle
                pl = find(d, d%styles(j)%doc, d%styles(j)%node, N_STYLE, "page-layout-properties")
                if (pl <= 0) cycle
                if (len(attr(d, d%styles(j)%doc, pl, "fo:page-width")) == 0) cycle
                d%slide_w = int(odf_twips(attr(d, d%styles(j)%doc, pl, "fo:page-width")), int64) * EMU_PER_TWIP
                d%slide_h = int(odf_twips(attr(d, d%styles(j)%doc, pl, "fo:page-height")), int64) * EMU_PER_TWIP
                return
            end do
        end subroutine slide_size

        integer function master_page(name) result(m)
            !! The style:master-page of that name in styles.xml.
            character(*), intent(in) :: name
            integer :: j, ms
            m = 0
            ms = find(d, 2, d%xml(2)%root, N_OFFICE, "master-styles")
            if (ms <= 0) return
            j = d%xml(2)%nodes(ms)%first
            do while (j > 0)
                if (is(d, 2, j, N_STYLE, "master-page")) then
                    if (attr(d, 2, j, "style:name") == name .or. m == 0) m = j
                    if (attr(d, 2, j, "style:name") == name) return
                end if
                j = d%xml(2)%nodes(j)%next
            end do
        end function master_page

        subroutine page_fill(k, name, colour)
            !! A drawing-page style's solid fill as the background colour.
            integer, intent(in) :: k
            character(*), intent(in) :: name
            integer, intent(inout) :: colour
            character(len=:), allocatable :: v
            if (len(name) == 0) return
            v = gprop(k, "drawing-page", name, "draw:fill")
            if (v == "solid") colour = odf_color(gprop(k, "drawing-page", name, "draw:fill-color"))
        end subroutine page_fill

        recursive subroutine shapes_in(k, parent, list, master)
            !! The shapes in element `parent` of part k, appended to list; a
            !! master's placeholders left out.
            integer, intent(in) :: k, parent
            integer, allocatable, intent(inout) :: list(:)
            logical, intent(in) :: master
            integer :: c
            c = d%xml(k)%nodes(parent)%first
            do while (c > 0)
                if (d%xml(k)%nodes(c)%kind == XML_ELEMENT) then
                    if (is(d, k, c, N_DRAW, "g")) then
                        call shapes_in(k, c, list, master)
                    else if (is(d, k, c, N_DRAW, "frame") .or. is(d, k, c, N_DRAW, "custom-shape") .or. &
                        is(d, k, c, N_DRAW, "rect") .or. is(d, k, c, N_DRAW, "ellipse") .or. &
                        is(d, k, c, N_DRAW, "line") .or. is(d, k, c, N_DRAW, "connector")) then
                        if (.not. (master .and. len(attr(d, k, c, "presentation:class")) > 0)) call one_shape(k, c, list)
                    end if
                end if
                c = d%xml(k)%nodes(c)%next
            end do
        end subroutine shapes_in

        subroutine one_shape(k, c, list)
            !! Shape element c of part k as a model shape.
            integer, intent(in) :: k, c
            integer, allocatable, intent(inout) :: list(:)
            type(shape_t) :: sh
            integer :: img, box, j, b, first_para, q
            character(len=:), allocatable :: style, family, v, kind
            type(rprops_t) :: base
            type(pprops_t) :: pbase
            integer :: ps
            sh%x = int(odf_twips(attr(d, k, c, "svg:x")), int64) * EMU_PER_TWIP
            sh%y = int(odf_twips(attr(d, k, c, "svg:y")), int64) * EMU_PER_TWIP
            sh%cx = int(odf_twips(attr(d, k, c, "svg:width")), int64) * EMU_PER_TWIP
            sh%cy = int(odf_twips(attr(d, k, c, "svg:height")), int64) * EMU_PER_TWIP
            sh%insets = [int(0.25 / 2.54 * 1440, int64) * EMU_PER_TWIP, int(0.125 / 2.54 * 1440, int64) * EMU_PER_TWIP, &
                int(0.25 / 2.54 * 1440, int64) * EMU_PER_TWIP, int(0.125 / 2.54 * 1440, int64) * EMU_PER_TWIP]
            sh%kind = SHAPE_RECT
            sh%fill = -1
            sh%line = -1
            ! the style: a placeholder's presentation style, else its graphic one
            style = attr(d, k, c, "presentation:style-name")
            family = "presentation"
            if (len(style) == 0) then
                style = attr(d, k, c, "draw:style-name")
                family = "graphic"
            end if
            if (is(d, k, c, N_DRAW, "line") .or. is(d, k, c, N_DRAW, "connector")) then
                sh%kind = SHAPE_LINE
                sh%x = int(odf_twips(attr(d, k, c, "svg:x1")), int64) * EMU_PER_TWIP
                sh%y = int(odf_twips(attr(d, k, c, "svg:y1")), int64) * EMU_PER_TWIP
                sh%cx = int(odf_twips(attr(d, k, c, "svg:x2")), int64) * EMU_PER_TWIP - sh%x
                sh%cy = int(odf_twips(attr(d, k, c, "svg:y2")), int64) * EMU_PER_TWIP - sh%y
            end if
            if (is(d, k, c, N_DRAW, "ellipse")) sh%kind = SHAPE_ELLIPSE
            if (is(d, k, c, N_DRAW, "custom-shape")) then
                kind = attr(d, k, find(d, k, c, N_DRAW, "enhanced-geometry"), "draw:type")
                if (kind == "ellipse" .or. kind == "circle") sh%kind = SHAPE_ELLIPSE
            end if
            ! fill and outline: rectangles and shapes are filled unless their
            ! style says none; frames only when it says so
            if (len(style) > 0) then
                v = gprop(k, family, style, "draw:fill")
                if (v == "solid" .or. (len(v) == 0 .and. .not. is(d, k, c, N_DRAW, "frame") .and. &
                    sh%kind /= SHAPE_LINE)) then
                    sh%fill = odf_color(gprop(k, family, style, "draw:fill-color"))
                    if (len(gprop(k, family, style, "draw:fill-color")) == 0) sh%fill = int(z'729FCF')
                end if
                v = gprop(k, family, style, "draw:stroke")
                if (v == "solid" .or. v == "dash" .or. (len(v) == 0 .and. .not. is(d, k, c, N_DRAW, "frame"))) then
                    sh%line = odf_color(gprop(k, family, style, "svg:stroke-color"))
                    if (len(gprop(k, family, style, "svg:stroke-color")) == 0) sh%line = int(z'3465A4')
                    sh%line_w = max(9525_int64, int(odf_twips(gprop(k, family, style, "svg:stroke-width")), int64) * &
                        EMU_PER_TWIP)
                end if
                select case (gprop(k, family, style, "draw:textarea-vertical-align"))
                case ("middle"); sh%anchor = ANCHOR_MIDDLE
                case ("bottom"); sh%anchor = ANCHOR_BOTTOM
                end select
                if (len(gprop(k, family, style, "fo:padding-left")) > 0) then
                    sh%insets(1) = int(odf_twips(gprop(k, family, style, "fo:padding-left")), int64) * EMU_PER_TWIP
                    sh%insets(2) = int(odf_twips(gprop(k, family, style, "fo:padding-top")), int64) * EMU_PER_TWIP
                    sh%insets(3) = int(odf_twips(gprop(k, family, style, "fo:padding-right")), int64) * EMU_PER_TWIP
                    sh%insets(4) = int(odf_twips(gprop(k, family, style, "fo:padding-bottom")), int64) * EMU_PER_TWIP
                end if
            end if
            if (attr(d, k, c, "presentation:class") == "title") sh%anchor = ANCHOR_MIDDLE
            img = find(d, k, c, N_DRAW, "image")
            box = find(d, k, c, N_DRAW, "text-box")
            if (img > 0) then
                sh%kind = SHAPE_PICTURE
                sh%image = attr(d, k, img, "xlink:href")
                sh%fill = -1
                sh%line = -1
            end if
            ! the text: of a text box, else of the shape itself
            allocate (sh%blocks(0))
            first_para = d%n_paras + 1
            if (box > 0) then
                call blocks_of(d, k, box, sh%blocks, 1)
            else if (sh%kind /= SHAPE_PICTURE) then
                call blocks_of(d, k, c, sh%blocks, 1)
            end if
            ! the placeholder's or shape's text properties under the text's own
            if (len(style) > 0) then
                ps = style_of(d, family, style)
                if (ps > 0) then
                    call resolve(d, ps)
                    base = d%styles(ps)%rp
                    pbase = d%styles(ps)%pp
                    ! the style counts where the text's own properties are
                    ! still the document's defaults
                    do q = first_para, d%n_paras
                        d%paras(q)%pp = merge_p(pbase, d%paras(q)%pp)
                        call over_defaults(d%paras(q)%mark, base)
                        do j = d%paras(q)%first_run, d%paras(q)%first_run + d%paras(q)%n_runs - 1
                            call over_defaults(d%runs(j)%rp, base)
                        end do
                    end do
                end if
            end if
            if (attr(d, k, c, "presentation:placeholder") == "true") then
                if (size(sh%blocks) == 0) return
            end if
            if (sh%fill < 0 .and. sh%line < 0 .and. sh%kind /= SHAPE_PICTURE .and. size(sh%blocks) == 0) return
            sh%name = attr(d, k, c, "draw:name")
            sh%action = click_of(k, c)
            b = doc_add_shape(d, sh)
            list = [list, b]
            if (size(source) < b) source = [source, [(0, j = size(source) + 1, b)]]
            if (k == 1) source(b) = c
        end subroutine one_shape

        function click_of(k, c) result(action)
            !! What a click on shape c does in a slide show (its
            !! presentation:event-listener for dom:click): next, previous,
            !! first, last, end, page:NAME (resolved to slide:N once all
            !! pages are read) or url:ADDRESS.
            integer, intent(in) :: k, c
            character(len=:), allocatable :: action, href
            integer :: ls, e
            action = ""
            ls = find(d, k, c, N_OFFICE, "event-listeners")
            if (ls == 0) return
            e = d%xml(k)%nodes(ls)%first
            do while (e > 0)
                if (d%xml(k)%nodes(e)%kind == XML_ELEMENT) then
                    if (attr(d, k, e, "script:event-name") == "dom:click") then
                        href = attr(d, k, e, "xlink:href")
                        select case (attr(d, k, e, "presentation:action"))
                        case ("next-page"); action = "next"
                        case ("previous-page"); action = "previous"
                        case ("first-page"); action = "first"
                        case ("last-page"); action = "last"
                        case ("stop"); action = "end"
                        case ("show")
                            if (len(href) > 1 .and. href(1:1) == "#") then
                                action = "page:" // href(2:)
                            else if (len(href) > 0) then
                                action = "url:" // href
                            end if
                        end select
                        return
                    end if
                end if
                e = d%xml(k)%nodes(e)%next
            end do
        end function click_of

        subroutine transition_of(pg, sl)
            !! How page pg comes on (its style's smil:type and subtype as
            !! the matching PresentationML transition), in how long, and
            !! after how long it goes on by itself.
            integer, intent(in) :: pg
            type(slide_t), intent(inout) :: sl
            character(len=:), allocatable :: style, kind, sub, speed
            logical :: back
            integer :: t
            style = attr(d, 1, pg, "draw:style-name")
            if (len(style) == 0) return
            if (gprop(1, "drawing-page", style, "presentation:transition-type") == "automatic") &
                sl%advance_ms = nint(1000 * iso_seconds(gprop(1, "drawing-page", style, "presentation:duration")))
            kind = gprop(1, "drawing-page", style, "smil:type")
            if (len(kind) == 0) return
            sub = gprop(1, "drawing-page", style, "smil:subtype")
            back = gprop(1, "drawing-page", style, "smil:direction") == "reverse"
            select case (kind)
            case ("fade")
                sl%transition = "fade"
                sl%through_black = sub == "fadeOverColor" .or. sub == "fadeToColor" .or. sub == "fadeFromColor"
            case ("pushWipe", "slideWipe")
                sl%transition = merge("push ", "cover", kind == "pushWipe")
                if (kind == "slideWipe" .and. back) sl%transition = "pull"
                sl%transition_dir = side(sub)
            case ("barWipe")
                sl%transition = "wipe"
                sl%transition_dir = merge("r", "d", sub == "leftToRight")
                if (back) sl%transition_dir = merge("l", "u", sub == "leftToRight")
            case ("barnDoorWipe")
                sl%transition = "split"
                sl%transition_dir = merge("vert", "horz", sub == "vertical") // merge("-in ", "-out", back)
            case ("blindsWipe")
                sl%transition = "blinds"
                sl%transition_dir = merge("vert", "horz", sub == "vertical")
            case ("irisWipe", "ellipseWipe")
                sl%transition = "circle"
            case ("checkerBoardWipe")
                sl%transition = "checker"
            case ("randomBarWipe")
                sl%transition = "randomBar"
            case ("dissolve")
                sl%transition = "dissolve"
            case ("zoom")
                sl%transition = "zoom"
            case default
                sl%transition = "fade"
            end select
            speed = gprop(1, "drawing-page", style, "presentation:transition-speed")
            sl%transition_ms = 750
            if (speed == "slow") sl%transition_ms = 1000
            if (speed == "fast") sl%transition_ms = 500
            ! the duration LibreOffice writes on the page's own filter
            t = timing_root(pg)
            if (t > 0) then
                t = child_named(t, "transitionFilter")
                if (t > 0) then
                    if (len(attr(d, 1, t, "smil:dur")) > 0) sl%transition_ms = nint(1000 * seconds(attr(d, 1, t, "smil:dur")))
                end if
            end if
        end subroutine transition_of

        function side(sub) result(dir)
            !! The direction a page moves for a smil subtype (fromRight: left).
            character(*), intent(in) :: sub
            character(len=:), allocatable :: dir
            select case (sub)
            case ("fromLeft"); dir = "r"
            case ("fromTop"); dir = "d"
            case ("fromBottom"); dir = "u"
            case ("fromTopLeft"); dir = "rd"
            case ("fromTopRight"); dir = "ld"
            case ("fromBottomLeft"); dir = "ru"
            case ("fromBottomRight"); dir = "lu"
            case default; dir = "l"
            end select
        end function side

        integer function timing_root(pg) result(t)
            !! The anim:par of page pg that roots its timing, 0 for none.
            integer, intent(in) :: pg
            t = d%xml(1)%nodes(pg)%first
            do while (t > 0)
                if (d%xml(1)%nodes(t)%kind == XML_ELEMENT) then
                    if (xml_local(d%xml(1), t) == "par" .and. &
                        attr(d, 1, t, "presentation:node-type") == "timing-root") return
                end if
                t = d%xml(1)%nodes(t)%next
            end do
        end function timing_root

        integer function child_named(e, local) result(c)
            !! The first child element of e with that local name.
            integer, intent(in) :: e
            character(*), intent(in) :: local
            c = d%xml(1)%nodes(e)%first
            do while (c > 0)
                if (d%xml(1)%nodes(c)%kind == XML_ELEMENT) then
                    if (xml_local(d%xml(1), c) == local) return
                end if
                c = d%xml(1)%nodes(c)%next
            end do
        end function child_named

        integer function subtree_end(x) result(e)
            !! The last node of element x's subtree in content.xml.
            integer, intent(in) :: x
            integer :: y
            y = x
            do while (y > 0)
                if (d%xml(1)%nodes(y)%next > 0) then
                    e = d%xml(1)%nodes(y)%next - 1
                    return
                end if
                y = d%xml(1)%nodes(y)%parent
            end do
            e = size(d%xml(1)%nodes)
        end function subtree_end

        subroutine effects_of(pg, sl)
            !! The effects of page pg's main sequence: each group a click
            !! starts is a step, a group without a click follows the effects
            !! before it; each effect with its start and what it changes.
            integer, intent(in) :: pg
            type(slide_t), intent(inout) :: sl
            integer :: root, ms, g, e, step, offset, step_end, last
            logical :: clicked
            allocate (sl%effects(0))
            root = timing_root(pg)
            if (root == 0) return
            ms = 0
            do e = root, subtree_end(root)
                if (d%xml(1)%nodes(e)%kind /= XML_ELEMENT) cycle
                if (attr(d, 1, e, "presentation:node-type") == "main-sequence") then
                    ms = e
                    exit
                end if
            end do
            if (ms == 0) return
            step = 0
            step_end = 0
            g = d%xml(1)%nodes(ms)%first
            do while (g > 0)
                if (d%xml(1)%nodes(g)%kind == XML_ELEMENT) then
                    last = subtree_end(g)
                    clicked = .false.
                    do e = g, last
                        if (d%xml(1)%nodes(e)%kind /= XML_ELEMENT) cycle
                        if (attr(d, 1, e, "presentation:node-type") == "on-click") clicked = .true.
                    end do
                    if (clicked) then
                        step = step + 1
                        step_end = 0
                        offset = 0
                    else
                        offset = step_end
                    end if
                    do e = g, last
                        if (d%xml(1)%nodes(e)%kind /= XML_ELEMENT) cycle
                        if (len(attr(d, 1, e, "presentation:preset-class")) == 0) cycle
                        call effect(e, g, step, offset, step_end, sl)
                    end do
                end if
                g = d%xml(1)%nodes(g)%next
            end do
            sl%steps = max(sl%steps, step)
        end subroutine effects_of

        subroutine effect(e, g, step, offset, step_end, sl)
            !! Effect par e of click group g, on click `step`, `offset`
            !! ms after it, for each shape its target covers; step_end
            !! the end of the click's effects so far.
            integer, intent(in) :: e, g, step, offset
            integer, intent(inout) :: step_end
            type(slide_t), intent(inout) :: sl
            type(effect_t) :: fx
            type(motion_t) :: m
            integer :: b, up, j, tg, ends
            character(len=:), allocatable :: target
            select case (attr(d, 1, e, "presentation:preset-class"))
            case ("entrance"); fx%class = "entr"
            case ("exit"); fx%class = "exit"
            case ("emphasis"); fx%class = "emph"
            case ("motion-path"); fx%class = "path"
            case default; return
            end select
            fx%step = step
            fx%start_ms = offset
            up = e
            do while (up > 0 .and. up /= g)
                fx%start_ms = fx%start_ms + nint(1000 * seconds(attr(d, 1, up, "smil:begin")))
                up = d%xml(1)%nodes(up)%parent
            end do
            allocate (fx%motions(0))
            target = ""
            do b = e + 1, subtree_end(e)
                if (d%xml(1)%nodes(b)%kind /= XML_ELEMENT) cycle
                if (len(target) == 0) target = attr(d, 1, b, "smil:targetElement")
                if (.not. behaviour(b, m)) cycle
                call add_motion(fx%motions, m)
            end do
            if (len(target) == 0) return
            ends = fx%start_ms
            do j = 1, size(fx%motions)
                if (fx%motions(j)%repeats >= 1000.0) cycle
                ends = max(ends, fx%start_ms + fx%motions(j)%start_ms + nint(fx%motions(j)%dur_ms * &
                    fx%motions(j)%repeats * merge(2, 1, fx%motions(j)%reverse)))
            end do
            step_end = max(step_end, ends)
            tg = element_with_id(target)
            if (tg == 0) return
            do j = 1, size(source)
                if (source(j) < tg .or. source(j) > subtree_end(tg)) cycle
                fx%shape = j
                call add_effect(sl%effects, fx)
            end do
        end subroutine effect

        logical function behaviour(b, m) result(ok)
            !! Element b as one of an effect's behaviours.
            integer, intent(in) :: b
            type(motion_t), intent(out) :: m
            character(len=:), allocatable :: name, v
            integer :: k
            ok = .true.
            m%start_ms = nint(1000 * seconds(attr(d, 1, b, "smil:begin")))
            m%dur_ms = nint(1000 * seconds(attr(d, 1, b, "smil:dur")))
            m%accel = real(number(attr(d, 1, b, "smil:accelerate")))
            m%decel = real(number(attr(d, 1, b, "smil:decelerate")))
            m%reverse = attr(d, 1, b, "smil:autoReverse") == "true"
            v = attr(d, 1, b, "smil:repeatCount")
            if (v == "indefinite") then
                m%repeats = 1000.0
            else if (len(v) > 0) then
                m%repeats = real(number(v))
            end if
            name = attr(d, 1, b, "smil:attributeName")
            select case (xml_local(d%xml(1), b))
            case ("set")
                m%kind = "set"
                m%attr = attribute(name)
                m%times = [0.0]
                m%values = [character(80) :: attr(d, 1, b, "smil:to")]
                m%formulas = [character(80) :: ""]
            case ("transitionFilter")
                m%kind = "filter"
                m%filter = filter_of(attr(d, 1, b, "smil:type"), attr(d, 1, b, "smil:subtype"), &
                    attr(d, 1, b, "smil:direction") == "reverse")
                m%out = attr(d, 1, b, "smil:mode") == "out"
            case ("animate")
                m%kind = "anim"
                m%attr = attribute(name)
                m%discrete = attr(d, 1, b, "smil:calcMode") == "discrete"
                m%from = formula(attr(d, 1, b, "smil:from"))
                m%to = formula(attr(d, 1, b, "smil:to"))
                m%by = formula(attr(d, 1, b, "smil:by"))
                allocate (m%times(0), m%values(0), m%formulas(0))
                v = attr(d, 1, b, "smil:values")
                if (len(v) > 0) then
                    call split_list(v, m%values)
                    do k = 1, size(m%values)
                        m%values(k) = formula(trim(m%values(k)))
                    end do
                    deallocate (m%formulas)
                    allocate (m%formulas(size(m%values)))
                    m%formulas = formula(attr(d, 1, b, "anim:formula"))
                    call keys(attr(d, 1, b, "smil:keyTimes"), size(m%values), m%times)
                end if
            case ("animateTransform")
                v = attr(d, 1, b, "svg:type")
                if (v == "scale") then
                    m%kind = "scale"
                    if (len(attr(d, 1, b, "smil:by")) > 0) m%scale_by = pair(attr(d, 1, b, "smil:by"))
                    if (len(attr(d, 1, b, "smil:from")) > 0) m%scale_from = pair(attr(d, 1, b, "smil:from"))
                    if (len(attr(d, 1, b, "smil:to")) > 0) m%scale_to = pair(attr(d, 1, b, "smil:to"))
                else if (v == "rotate") then
                    m%kind = "rotate"
                    m%turn_by = real(number(attr(d, 1, b, "smil:by")))
                    if (len(attr(d, 1, b, "smil:to")) > 0) m%turn_by = real(number(attr(d, 1, b, "smil:to")))
                else
                    ok = .false.
                end if
            case ("animateMotion")
                m%kind = "motion"
                call motion_points(attr(d, 1, b, "svg:path"), m%path)
            case ("animateColor")
                m%kind = "colour"
            case default
                ok = .false.
            end select
        end function behaviour

        function attribute(name) result(a)
            !! An ODF animated attribute by PresentationML's name.
            character(*), intent(in) :: name
            character(len=:), allocatable :: a
            select case (name)
            case ("x"); a = "ppt_x"
            case ("y"); a = "ppt_y"
            case ("width"); a = "ppt_w"
            case ("height"); a = "ppt_h"
            case ("rotate"); a = "r"
            case ("opacity"); a = "style.opacity"
            case ("visibility"); a = "style.visibility"
            case default; a = name
            end select
        end function attribute

        function formula(f) result(r)
            !! An ODF formula with PresentationML's names (x as #ppt_x, ...).
            character(*), intent(in) :: f
            character(len=:), allocatable :: r, word
            integer :: i, j
            r = ""
            i = 1
            do while (i <= len(f))
                if (index("abcdefghijklmnopqrstuvwxyz", f(i:i)) > 0 .and. (i == 1 .or. f(max(1, i - 1):max(1, i - 1)) /= "#")) then
                    j = i
                    do while (j <= len(f))
                        if (index("abcdefghijklmnopqrstuvwxyz", f(j:j)) == 0) exit
                        j = j + 1
                    end do
                    word = f(i:j - 1)
                    select case (word)
                    case ("x"); r = r // "#ppt_x"
                    case ("y"); r = r // "#ppt_y"
                    case ("width"); r = r // "#ppt_w"
                    case ("height"); r = r // "#ppt_h"
                    case default; r = r // word
                    end select
                    i = j
                else
                    r = r // f(i:i)
                    i = i + 1
                end if
            end do
        end function formula

        function filter_of(kind, sub, back) result(f)
            !! An ODF transition filter as PresentationML's filter name.
            character(*), intent(in) :: kind, sub
            logical, intent(in) :: back
            character(len=:), allocatable :: f
            select case (kind)
            case ("barWipe")
                if (sub == "leftToRight") then
                    f = merge("wipe(left) ", "wipe(right)", back)
                else
                    f = merge("wipe(up)  ", "wipe(down)", back)
                end if
            case ("blindsWipe"); f = merge("blinds(vertical)  ", "blinds(horizontal)", sub == "vertical")
            case ("barnDoorWipe")
                f = "barn(" // merge("in ", "out", back) // merge("Vertical  ", "Horizontal", sub == "vertical") // ")"
            case ("irisWipe")
                f = merge("diamond(", "box(    ", sub == "diamond") // merge("in ", "out", back) // ")"
            case ("ellipseWipe"); f = "circle(" // merge("in ", "out", back) // ")"
            case ("fourBoxWipe"); f = "plus(" // merge("in ", "out", back) // ")"
            case ("checkerBoardWipe"); f = "checkerboard(across)"
            case ("randomBarWipe"); f = "randombar(horizontal)"
            case ("dissolve"); f = "dissolve"
            case ("clockWipe", "pinWheelWipe"); f = "wheel(1)"
            case ("fanWipe"); f = "wedge"
            case ("slideWipe"); f = "slide(" // trim(sub) // ")"
            case default; f = "fade"
            end select
            f = trim(f)
            do while (index(f, " ") > 0)
                f = f(:index(f, " ") - 1) // f(index(f, " ") + 1:)
            end do
        end function filter_of

        subroutine split_list(text, parts)
            !! A list separated by semicolons.
            character(*), intent(in) :: text
            character(len=80), allocatable, intent(inout) :: parts(:)
            integer :: a, b
            deallocate (parts)
            allocate (parts(0))
            a = 1
            do
                b = index(text(a:), ";")
                if (b == 0) then
                    parts = [character(80) :: parts, text(a:)]
                    return
                end if
                parts = [character(80) :: parts, text(a:a + b - 2)]
                a = a + b
            end do
        end subroutine split_list

        subroutine keys(text, n, times)
            !! smil:keyTimes, or n times spread evenly.
            character(*), intent(in) :: text
            integer, intent(in) :: n
            real, allocatable, intent(inout) :: times(:)
            character(len=80), allocatable :: parts(:)
            integer :: k
            allocate (parts(0))
            if (len(text) > 0) then
                call split_list(text, parts)
                if (size(parts) == n) then
                    times = [(real(number(trim(parts(k)))), k = 1, n)]
                    return
                end if
            end if
            times = [(real(k - 1) / real(max(1, n - 1)), k = 1, n)]
        end subroutine keys

        function pair(text) result(xy)
            !! "sx,sy" as two numbers.
            character(*), intent(in) :: text
            real :: xy(2)
            integer :: c
            c = index(text, ",")
            if (c == 0) then
                xy = real(number(text))
            else
                xy = [real(number(text(:c - 1))), real(number(text(c + 1:)))]
            end if
        end function pair

        integer function element_with_id(id) result(e)
            !! The element of content.xml whose draw:id or xml:id is id.
            character(*), intent(in) :: id
            do e = 1, size(d%xml(1)%nodes)
                if (d%xml(1)%nodes(e)%kind /= XML_ELEMENT) cycle
                if (attr(d, 1, e, "xml:id") == id .or. attr(d, 1, e, "draw:id") == id) return
            end do
            e = 0
        end function element_with_id

        subroutine add_motion(list, m)
            type(motion_t), allocatable, intent(inout) :: list(:)
            type(motion_t), intent(in) :: m
            type(motion_t), allocatable :: grown(:)
            integer :: k
            allocate (grown(size(list) + 1))
            do k = 1, size(list)
                grown(k) = list(k)
            end do
            grown(size(grown)) = m
            call move_alloc(grown, list)
        end subroutine add_motion

        subroutine add_effect(list, fx)
            type(effect_t), allocatable, intent(inout) :: list(:)
            type(effect_t), intent(in) :: fx
            type(effect_t), allocatable :: grown(:)
            integer :: k
            allocate (grown(size(list) + 1))
            do k = 1, size(list)
                grown(k) = list(k)
            end do
            grown(size(grown)) = fx
            call move_alloc(grown, list)
        end subroutine add_effect

        double precision function seconds(text) result(t)
            !! A SMIL clock value (0.5s, 2s, 500ms, 0:01.5) in seconds; 0
            !! for none, a click (next) or indefinite.
            character(*), intent(in) :: text
            t = 0.0d0
            if (len(text) == 0) return
            if (index(text, "ms") == len(text) - 1 .and. len(text) > 2) then
                t = number(text(:len(text) - 2)) / 1000.0d0
            else if (text(len(text):) == "s") then
                t = number(text(:len(text) - 1))
            else if (index(text, ":") > 0) then
                t = 60.0d0 * number(text(:index(text, ":", back=.true.) - 1)) + &
                    number(text(index(text, ":", back=.true.) + 1:))
            else
                t = number(text)
            end if
        end function seconds

        double precision function iso_seconds(text) result(t)
            !! An ISO duration (PT00H00M05S) in seconds.
            character(*), intent(in) :: text
            integer :: h, m, s0
            t = 0.0d0
            h = index(text, "H")
            m = index(text, "M", back=.true.)
            s0 = index(text, "S", back=.true.)
            if (h > 3) t = t + 3600.0d0 * number(text(3:h - 1))
            if (m > 0 .and. m > h) t = t + 60.0d0 * number(text(max(h + 1, 3):m - 1))
            if (s0 > 0 .and. s0 > max(h, m)) t = t + number(text(max(h, m, 2) + 1:s0 - 1))
        end function iso_seconds

        double precision function number(text) result(v)
            character(*), intent(in) :: text
            integer :: ios
            v = 0.0d0
            if (len_trim(text) == 0) return
            read (text, *, iostat=ios) v
            if (ios /= 0) v = 0.0d0
        end function number

        subroutine over_defaults(rp, base)
            !! rp with base's properties where rp has the default's or none.
            type(rprops_t), intent(inout) :: rp
            type(rprops_t), intent(in) :: base
            if (base%size /= UNSET .and. (rp%size == UNSET .or. rp%size == d%default_rp%size)) rp%size = base%size
            if (base%color /= UNSET .and. (rp%color == UNSET .or. rp%color == d%default_rp%color)) rp%color = base%color
            if (base%bold /= UNSET .and. (rp%bold == UNSET .or. rp%bold == d%default_rp%bold)) rp%bold = base%bold
            if (base%italic /= UNSET .and. (rp%italic == UNSET .or. rp%italic == d%default_rp%italic)) &
                rp%italic = base%italic
            if (len_trim(base%font) > 0 .and. (len_trim(rp%font) == 0 .or. rp%font == d%default_rp%font)) &
                rp%font = base%font
        end subroutine over_defaults

        subroutine notes_of(n, list)
            !! The text of the notes page's notes frame.
            integer, intent(in) :: n
            integer, allocatable, intent(inout) :: list(:)
            integer :: c, box
            c = d%xml(1)%nodes(n)%first
            do while (c > 0)
                if (is(d, 1, c, N_DRAW, "frame")) then
                    if (attr(d, 1, c, "presentation:class") == "notes") then
                        box = find(d, 1, c, N_DRAW, "text-box")
                        if (box > 0) call blocks_of(d, 1, box, list, 1)
                    end if
                end if
                c = d%xml(1)%nodes(c)%next
            end do
        end subroutine notes_of

        recursive function gprop(k, family, name, prop) result(v)
            !! Graphic or drawing-page property `prop` of style `name` of
            !! `family`, through its parents.
            integer, intent(in) :: k
            character(*), intent(in) :: family, name, prop
            character(len=:), allocatable :: v
            integer :: j, e, depth
            character(len=128) :: cur
            v = ""
            cur = name
            do depth = 1, 12
                j = style_of(d, family, trim(cur))
                if (j <= 0) return
                associate (st => d%styles(j))
                    e = d%xml(st%doc)%nodes(st%node)%first
                    do while (e > 0)
                        if (is(d, st%doc, e, N_STYLE, "graphic-properties") .or. &
                            is(d, st%doc, e, N_STYLE, "drawing-page-properties")) then
                            v = attr(d, st%doc, e, prop)
                            if (len(v) > 0) return
                        end if
                        e = d%xml(st%doc)%nodes(e)%next
                    end do
                    if (len_trim(st%parent) == 0) return
                    cur = st%parent
                end associate
            end do
        end function gprop
    end subroutine presentation_of

    subroutine sheets_of(d, node)
        !! The tables of office:spreadsheet `node` as the model's sheets.
        type(odt_t), intent(inout) :: d
        integer, intent(in) :: node
        integer :: c
        type(sheet_t), allocatable :: grown(:)
        allocate (d%sheets(0), d%cell_styles(0), d%cell_style_names(0))
        ! LibreOffice Calc's own default: Liberation Sans at 10 pt
        if (style_of(d, "default-paragraph", "") == 0) then
            d%default_rp%size = 20
            d%default_rp%font = "Liberation Sans"
        end if
        ! style 1: the default cell style, for cells without a style
        call cell_style(d, "Default", c)
        c = d%xml(1)%nodes(node)%first
        do while (c > 0)
            if (is(d, 1, c, N_TABLE, "table")) then
                allocate (grown(size(d%sheets) + 1))
                grown(1:size(d%sheets)) = d%sheets
                call move_alloc(grown, d%sheets)
                call read_table(d, c, d%sheets(size(d%sheets)))
            end if
            c = d%xml(1)%nodes(c)%next
        end do
    end subroutine sheets_of

    subroutine read_table(d, node, s)
        !! One table:table: its columns, rows, cells, spans, print range and
        !! page style.
        type(odt_t), intent(inout) :: d
        integer, intent(in) :: node
        type(sheet_t), intent(out) :: s
        character(len=128), allocatable :: col_style(:)
        real, allocatable :: cw(:), rh(:)
        logical, allocatable :: ch(:), rhid(:)
        integer :: row, ncol, maxr, maxc, j
        logical :: zeros
        s%name = attr(d, 1, node, "table:name")
        allocate (s%cells(64), s%merges(4, 0), col_style(0), cw(0), rh(0), ch(0), rhid(0), s%shapes(0))
        ! LibreOffice's default column width (2.258 cm) and row height (0.452 cm)
        s%default_width = 64.0
        s%default_height = 12.8
        s%header = ""
        s%footer = ""
        call page_style(d, style_of(d, "table", attr(d, 1, node, "table:style-name")), s, zeros)
        call print_range(attr(d, 1, node, "table:print-ranges"), s%area)
        ncol = 0
        row = 0
        call walk(node)
        maxr = 0
        maxc = 0
        do j = 1, s%n_cells
            maxr = max(maxr, s%cells(j)%row)
            maxc = max(maxc, s%cells(j)%col)
        end do
        do j = 1, size(s%merges, 2)
            maxr = max(maxr, s%merges(3, j))
            maxc = max(maxc, s%merges(4, j))
        end do
        maxc = min(maxc, size(cw))
        maxr = min(maxr, size(rh))
        s%col_width = cw(1:maxc)
        s%col_hidden = ch(1:maxc)
        s%row_height = rh(1:maxr)
        s%row_hidden = rhid(1:maxr)

    contains

        recursive subroutine walk(parent)
            integer, intent(in) :: parent
            integer :: c, n, k, st
            c = d%xml(1)%nodes(parent)%first
            do while (c > 0)
                if (d%xml(1)%nodes(c)%kind == XML_ELEMENT) then
                    select case (xml_local(d%xml(1), c))
                    case ("table-column-group", "table-header-columns", "table-columns", &
                        "table-row-group", "table-header-rows", "table-rows")
                        call walk(c)
                    case ("table-column")
                        n = max(1, int_attr(attr(d, 1, c, "table:number-columns-repeated")))
                        st = style_of(d, "table-column", attr(d, 1, c, "table:style-name"))
                        if (st > 0) call resolve(d, st)
                        do k = 1, min(n, MAX_COLS - ncol)
                            call grow_cols(ncol + 1)
                            ncol = ncol + 1
                            col_style(ncol) = attr(d, 1, c, "table:default-cell-style-name")
                            if (st > 0) cw(ncol) = d%styles(st)%width / 20.0
                            ch(ncol) = attr(d, 1, c, "table:visibility") == "collapse"
                        end do
                    case ("table-row")
                        call read_row(c)
                    case ("shapes")
                        ! shapes anchored to the sheet, placed from its origin
                        call cell_frames(c, 0, 0)
                    end select
                end if
                c = d%xml(1)%nodes(c)%next
            end do
        end subroutine walk

        subroutine read_row(r)
            integer, intent(in) :: r
            integer :: n, k, st, c, col, cols, rows, span_c, span_r, j, style, first_row
            character(len=:), allocatable :: name, text, kind
            logical :: hidden, content
            type(sheet_cell_t) :: cell
            n = max(1, int_attr(attr(d, 1, r, "table:number-rows-repeated")))
            st = style_of(d, "table-row", attr(d, 1, r, "table:style-name"))
            if (st > 0) call resolve(d, st)
            hidden = attr(d, 1, r, "table:visibility") == "collapse" .or. attr(d, 1, r, "table:visibility") == "filter"
            first_row = row + 1
            ! a run of repeated rows stores its height only where cells may be
            n = min(n, MAX_ROWS - row)
            if (n <= 0) return
            if (n > 84 .or. (n > 1 .and. .not. has_content(r))) then
                if (first_row + n - 1 <= size(rh) + 1024) then
                    do k = 1, n
                        call set_row(row + k, st, hidden)
                    end do
                end if
                row = row + n
                return
            end if
            do k = 1, n
                row = row + 1
                call set_row(row, st, hidden)
                col = 0
                c = d%xml(1)%nodes(r)%first
                do while (c > 0)
                    if (is(d, 1, c, N_TABLE, "table-cell") .or. is(d, 1, c, N_TABLE, "covered-table-cell")) then
                        cols = max(1, int_attr(attr(d, 1, c, "table:number-columns-repeated")))
                        ! charts and pictures anchored to the cell
                        if (d%xml(1)%nodes(c)%first > 0) call cell_frames(c, row, col + 1)
                        if (is(d, 1, c, N_TABLE, "covered-table-cell")) then
                            col = col + cols
                            c = d%xml(1)%nodes(c)%next
                            cycle
                        end if
                        name = attr(d, 1, c, "table:style-name")
                        if (len(name) == 0) name = attr(d, 1, r, "table:default-cell-style-name")
                        if (len(name) == 0 .and. col + 1 <= ncol) name = trim(col_style(col + 1))
                        if (len(name) == 0) name = "Default"
                        call cell_style(d, name, style)
                        kind = attr(d, 1, c, "office:value-type")
                        text = cell_text(d, c)
                        content = len(kind) > 0 .or. len(text) > 0 .or. len(attr(d, 1, c, "table:formula")) > 0
                        if (.not. content) then
                            ! formatted empty cells print their fill and borders,
                            ! except runs of over 30 alike (LibreOffice's
                            ! SC_COLUMNS_STOP) or of over 84 rows (SC_VISATTR_STOP)
                            if (.not. visible_format(d%cell_styles(style)) .or. cols > 30) then
                                col = col + cols
                                c = d%xml(1)%nodes(c)%next
                                cycle
                            end if
                        end if
                        span_c = max(1, int_attr(attr(d, 1, c, "table:number-columns-spanned")))
                        span_r = max(1, int_attr(attr(d, 1, c, "table:number-rows-spanned")))
                        do j = 1, cols
                            col = col + 1
                            cell = sheet_cell_t()
                            cell%row = row
                            cell%col = col
                            cell%style = style
                            cell%text = text
                            cell%formula = excel_formula(attr(d, 1, c, "table:formula"))
                            select case (kind)
                            case ("float", "percentage", "currency")
                                cell%kind = CELL_NUMBER
                                cell%value = real_attr(attr(d, 1, c, "office:value"))
                            case ("date", "time")
                                cell%kind = CELL_NUMBER
                            case ("boolean")
                                cell%kind = CELL_BOOL
                                cell%value = merge(1, 0, attr(d, 1, c, "office:boolean-value") == "true")
                            case ("string")
                                cell%kind = CELL_STRING
                            case default
                                cell%kind = CELL_EMPTY
                                if (len(text) > 0) cell%kind = CELL_STRING
                            end select
                            if (len(text) == 0 .and. cell%kind == CELL_NUMBER) &
                                cell%text = trim(attr(d, 1, c, "office:value"))
                            ! a formula not yet calculated shows itself
                            if (len(text) == 0 .and. len(kind) == 0 .and. len(cell%formula) > 0) then
                                cell%kind = CELL_STRING
                                cell%text = "=" // cell%formula
                            end if
                            ! a page style without zero values prints none
                            if (.not. zeros .and. cell%kind == CELL_NUMBER .and. cell%value == 0 .and. &
                                kind /= "date" .and. kind /= "time") cell%text = ""
                            if (len(cell%text) > 0 .and. cell%kind == CELL_EMPTY) cell%kind = CELL_STRING
                            if (cell%kind == CELL_STRING .and. len(cell%text) > 0) then
                                if (cell%text(1:1) == "#") cell%kind = merge(CELL_ERROR, CELL_STRING, &
                                    len(attr(d, 1, c, "table:formula")) > 0 .and. len(kind) == 0)
                            end if
                            call sheet_add_cell(s, cell)
                            if (span_c > 1 .or. span_r > 1) s%merges = reshape([s%merges, &
                                [row, col, row + span_r - 1, col + span_c - 1]], [4, size(s%merges, 2) + 1])
                        end do
                    end if
                    c = d%xml(1)%nodes(c)%next
                end do
            end do
        end subroutine read_row

        subroutine cell_frames(cell, row, col)
            !! The chart and picture frames of a cell (row, col), placed from
            !! its top left corner, or of the sheet's shapes (0, 0).
            integer, intent(in) :: cell, row, col
            integer :: f, o, k
            real :: x0, y0
            type(shape_t) :: sh
            character(len=:), allocatable :: href, text
            type(chart_t) :: chart
            type(chart_t), allocatable :: grown(:)
            type(status_t) :: st2
            x0 = 0
            y0 = 0
            do k = 1, col - 1
                if (k <= size(cw)) then
                    x0 = x0 + merge(cw(k), s%default_width, cw(k) > 0)
                else
                    x0 = x0 + s%default_width
                end if
            end do
            do k = 1, row - 1
                if (k <= size(rh)) then
                    y0 = y0 + merge(rh(k), s%default_height, rh(k) > 0)
                else
                    y0 = y0 + s%default_height
                end if
            end do
            f = d%xml(1)%nodes(cell)%first
            do while (f > 0)
                if (is(d, 1, f, N_DRAW, "frame")) then
                    sh = shape_t()
                    sh%x = nint((x0 + odf_twips(attr(d, 1, f, "svg:x")) / 20.0) * 12700.0, int64)
                    sh%y = nint((y0 + odf_twips(attr(d, 1, f, "svg:y")) / 20.0) * 12700.0, int64)
                    sh%cx = nint(odf_twips(attr(d, 1, f, "svg:width")) / 20.0 * 12700.0, int64)
                    sh%cy = nint(odf_twips(attr(d, 1, f, "svg:height")) / 20.0 * 12700.0, int64)
                    o = find(d, 1, f, N_DRAW, "object")
                    if (o > 0) then
                        href = attr(d, 1, o, "xlink:href")
                        if (len(href) > 2) then
                            if (href(1:2) == "./") href = href(3:)
                        end if
                        sh%kind = SHAPE_CHART
                        sh%image = href // "/content.xml"
                        call part(d, sh%image, text, st2)
                        if (st2%ok()) then
                            if (is_odf_chart(text)) then
                                call odf_chart_read(text, chart, st2)
                                if (.not. allocated(d%charts)) allocate (d%charts(0))
                                allocate (grown(size(d%charts) + 1))
                                grown(1:size(d%charts)) = d%charts
                                grown(size(grown)) = chart
                                call move_alloc(grown, d%charts)
                                sh%chart = size(d%charts)
                            end if
                        end if
                    else
                        o = find(d, 1, f, N_DRAW, "image")
                        if (o == 0) then
                            f = d%xml(1)%nodes(f)%next
                            cycle
                        end if
                        sh%kind = SHAPE_PICTURE
                        href = attr(d, 1, o, "xlink:href")
                        if (len(href) > 2) then
                            if (href(1:2) == "./") href = href(3:)
                        end if
                        sh%image = href
                    end if
                    k = doc_add_shape(d, sh)
                    s%shapes = [s%shapes, k]
                end if
                f = d%xml(1)%nodes(f)%next
            end do
        end subroutine cell_frames

        logical function has_content(r)
            !! Whether row r holds a value, text or a formatted cell.
            integer, intent(in) :: r
            integer :: c, style
            character(len=:), allocatable :: name
            has_content = .true.
            c = d%xml(1)%nodes(r)%first
            do while (c > 0)
                if (is(d, 1, c, N_TABLE, "table-cell")) then
                    if (len(attr(d, 1, c, "office:value-type")) > 0) return
                    if (d%xml(1)%nodes(c)%first > 0) return
                    name = attr(d, 1, c, "table:style-name")
                    if (len(name) > 0) then
                        call cell_style(d, name, style)
                        if (visible_format(d%cell_styles(style))) return
                    end if
                end if
                c = d%xml(1)%nodes(c)%next
            end do
            has_content = .false.
        end function has_content

        subroutine set_row(at, st, hidden)
            integer, intent(in) :: at, st
            logical, intent(in) :: hidden
            real, allocatable :: g(:)
            logical, allocatable :: h(:)
            integer :: n
            if (at > size(rh)) then
                n = max(2 * size(rh), at, 64)
                allocate (g(n), h(n))
                g = 0
                h = .false.
                g(1:size(rh)) = rh
                h(1:size(rh)) = rhid
                call move_alloc(g, rh)
                call move_alloc(h, rhid)
            end if
            if (st > 0) rh(at) = d%styles(st)%row_height / 20.0
            rhid(at) = hidden
        end subroutine set_row

        subroutine grow_cols(at)
            integer, intent(in) :: at
            real, allocatable :: g(:)
            logical, allocatable :: h(:)
            character(len=128), allocatable :: n(:)
            integer :: m
            if (at <= size(cw)) return
            m = max(2 * size(cw), at, 64)
            allocate (g(m), h(m), n(m))
            g = 0
            h = .false.
            n = ""
            g(1:size(cw)) = cw
            h(1:size(cw)) = ch
            n(1:size(cw)) = col_style
            call move_alloc(g, cw)
            call move_alloc(h, ch)
            call move_alloc(n, col_style)
        end subroutine grow_cols

    end subroutine read_table

    logical function visible_format(cs)
        !! Whether a cell style shows on an empty cell (a fill or a border).
        type(cell_style_t), intent(in) :: cs
        visible_format = cs%fill >= 0 .or. any(cs%edge%style /= BORDER_NONE)
    end function visible_format

    function cell_text(d, node) result(t)
        !! The paragraphs of a cell, one line each.
        type(odt_t), intent(in) :: d
        integer, intent(in) :: node
        character(len=:), allocatable :: t
        integer :: c
        logical :: space
        t = ""
        c = d%xml(1)%nodes(node)%first
        do while (c > 0)
            if (is(d, 1, c, N_TEXT, "p") .or. is(d, 1, c, N_TEXT, "h")) then
                if (len(t) > 0) t = t // achar(10)
                space = .true.
                t = t // plain(d, 1, c, space, .false.)
            end if
            c = d%xml(1)%nodes(c)%next
        end do
    end function cell_text

    recursive function plain(d, k, node, space, codes) result(t)
        !! The text of an element with ODF's white space rules; with `codes`,
        !! fields as Excel's header codes.
        type(odt_t), intent(in) :: d
        integer, intent(in) :: k, node
        logical, intent(inout) :: space
        logical, intent(in) :: codes
        character(len=:), allocatable :: t, s
        integer :: c
        t = ""
        c = d%xml(k)%nodes(node)%first
        do while (c > 0)
            select case (d%xml(k)%nodes(c)%kind)
            case (XML_TEXT, XML_CDATA)
                s = collapse(xml_content(d%xml(k), c), space)
                if (codes) s = amp(s)
                t = t // s
            case (XML_ELEMENT)
                select case (xml_local(d%xml(k), c))
                case ("s")
                    t = t // repeat(" ", max(1, int_attr(attr(d, k, c, "text:c"))))
                    space = .true.
                case ("tab")
                    t = t // " "
                    space = .true.
                case ("line-break")
                    t = t // achar(10)
                    space = .true.
                case ("annotation", "note")
                    continue
                case ("sheet-name")
                    t = t // field("&A")
                case ("page-number")
                    t = t // field("&P")
                case ("page-count")
                    t = t // field("&N")
                case ("date")
                    t = t // field("&D")
                case ("time")
                    t = t // field("&T")
                case ("title", "file-name")
                    t = t // field("&F")
                case default
                    t = t // plain(d, k, c, space, codes)
                end select
            end select
            c = d%xml(k)%nodes(c)%next
        end do

    contains

        function field(code) result(f)
            character(*), intent(in) :: code
            character(len=:), allocatable :: f
            if (codes) then
                f = code
            else
                f = xml_content(d%xml(k), c)
            end if
            space = .false.
        end function field

    end function plain

    function amp(s) result(t)
        !! s with each & doubled, as in Excel's header codes.
        character(*), intent(in) :: s
        character(len=:), allocatable :: t
        integer :: j
        t = ""
        do j = 1, len(s)
            t = t // s(j:j)
            if (s(j:j) == "&") t = t // "&"
        end do
    end function amp

    recursive subroutine cell_style(d, name, index)
        !! The index in d%cell_styles of the cell style `name`, added on first use.
        type(odt_t), intent(inout) :: d
        character(*), intent(in) :: name
        integer, intent(out) :: index
        type(cell_style_t) :: cs
        integer :: j
        character(len=:), allocatable :: v
        do index = 1, size(d%cell_style_names)
            if (trim(d%cell_style_names(index)) == name) return
        end do
        j = style_of(d, "table-cell", name)
        if (j == 0 .and. name /= "Default") then
            call cell_style(d, "Default", index)
            return
        end if
        cs = cell_style_t()
        cs%v_align = CELL_BOTTOM
        if (j > 0) then
            call resolve(d, j)
            cs%font = d%styles(j)%rp
            if (d%styles(j)%tc%fill /= UNSET) cs%fill = d%styles(j)%tc%fill
            cs%edge = d%styles(j)%tc%edge(1:4)
            where (cs%edge%style == UNSET) cs%edge%style = BORDER_NONE
            if (d%styles(j)%tc%valign /= UNSET) cs%v_align = d%styles(j)%tc%valign
            if (chain_attr(d, j, "table-cell-properties", "style:text-align-source") /= "value-type") then
                select case (chain_attr(d, j, "paragraph-properties", "fo:text-align"))
                case ("start", "left"); cs%h_align = HALIGN_LEFT
                case ("center"); cs%h_align = HALIGN_CENTER
                case ("end", "right"); cs%h_align = HALIGN_RIGHT
                case ("justify"); cs%h_align = HALIGN_JUSTIFY
                end select
            end if
            if (chain_attr(d, j, "table-cell-properties", "style:repeat-content") == "true") cs%h_align = HALIGN_FILL
            cs%wrap = chain_attr(d, j, "table-cell-properties", "fo:wrap-option") == "wrap"
            v = chain_attr(d, j, "table-cell-properties", "style:rotation-angle")
            if (len(v) > 0) then
                cs%rotation = mod(nint(real_attr(v)), 360)
                if (cs%rotation > 90) cs%rotation = max(0, 90 + 360 - cs%rotation)
                if (cs%rotation > 180) cs%rotation = 0
            end if
            if (chain_attr(d, j, "table-cell-properties", "style:direction") == "ttb") cs%rotation = 255
        else
            cs%font = d%default_rp
        end if
        if (cs%font%size == UNSET) cs%font%size = 20
        if (len_trim(cs%font%font) == 0) cs%font%font = "Liberation Sans"
        d%cell_styles = [d%cell_styles, cs]
        d%cell_style_names = [character(len=128) :: d%cell_style_names, name]
        index = size(d%cell_styles)
    end subroutine cell_style

    recursive function chain_attr(d, j, element, qname) result(v)
        !! Attribute qname of the child `element` of style j, else of its
        !! parents and its family's default style; "" if none sets it.
        type(odt_t), intent(in) :: d
        integer, intent(in) :: j
        character(*), intent(in) :: element, qname
        character(len=:), allocatable :: v
        integer :: c, p
        v = ""
        if (j <= 0) return
        c = d%xml(d%styles(j)%doc)%nodes(d%styles(j)%node)%first
        do while (c > 0)
            if (d%xml(d%styles(j)%doc)%nodes(c)%kind == XML_ELEMENT) then
                if (xml_local(d%xml(d%styles(j)%doc), c) == element) then
                    v = attr(d, d%styles(j)%doc, c, qname)
                    if (len(v) > 0) return
                end if
            end if
            c = d%xml(d%styles(j)%doc)%nodes(c)%next
        end do
        p = 0
        if (len_trim(d%styles(j)%parent) > 0) p = style_of(d, trim(d%styles(j)%family), trim(d%styles(j)%parent))
        if (p == 0 .and. index(d%styles(j)%family, "default-") /= 1) p = style_of(d, "default-" // trim(d%styles(j)%family), "")
        if (p > 0 .and. p /= j) v = chain_attr(d, p, element, qname)
    end function chain_attr

    subroutine page_style(d, table_style, s, zeros)
        !! A table's page style: its size, orientation, margins (LibreOffice's
        !! 2 cm where unset), header and footer, scale, grid, centring, page
        !! order and whether zeros print.
        type(odt_t), intent(inout) :: d
        integer, intent(in) :: table_style
        type(sheet_t), intent(inout) :: s
        logical, intent(out) :: zeros
        integer :: m, pl, k, c, mt, mb, head_h, foot_h, n
        character(len=:), allocatable :: v
        zeros = .true.
        if (table_style > 0) then
            s%hidden = chain_attr(d, table_style, "table-properties", "table:display") == "false"
            m = style_of(d, "master-page", trim(d%styles(table_style)%master))
        else
            m = 0
        end if
        if (m == 0) m = style_of(d, "master-page", "Default")
        if (m == 0) return
        pl = style_of(d, "page-layout", trim(d%styles(m)%master))
        if (pl == 0) return
        k = d%styles(pl)%doc
        c = find(d, k, d%styles(pl)%node, N_STYLE, "page-layout-properties")
        mt = 1134
        mb = 1134
        if (c > 0) then
            if (len(attr(d, k, c, "fo:page-width")) > 0) s%page_w = odf_twips(attr(d, k, c, "fo:page-width")) / 20.0
            if (len(attr(d, k, c, "fo:page-height")) > 0) s%page_h = odf_twips(attr(d, k, c, "fo:page-height")) / 20.0
            s%landscape = attr(d, k, c, "style:print-orientation") == "landscape"
            s%margins(1:2) = 1134 / 20.0
            if (len(attr(d, k, c, "fo:margin-left")) > 0) s%margins(1) = odf_twips(attr(d, k, c, "fo:margin-left")) / 20.0
            if (len(attr(d, k, c, "fo:margin-right")) > 0) s%margins(2) = odf_twips(attr(d, k, c, "fo:margin-right")) / 20.0
            if (len(attr(d, k, c, "fo:margin-top")) > 0) mt = odf_twips(attr(d, k, c, "fo:margin-top"))
            if (len(attr(d, k, c, "fo:margin-bottom")) > 0) mb = odf_twips(attr(d, k, c, "fo:margin-bottom"))
            v = attr(d, k, c, "style:print")
            s%gridlines = index(" " // v // " ", " grid ") > 0
            zeros = len(v) == 0 .or. index(" " // v // " ", " zero-values ") > 0
            select case (attr(d, k, c, "style:table-centering"))
            case ("horizontal"); s%center_h = .true.
            case ("vertical"); s%center_v = .true.
            case ("both"); s%center_h = .true.; s%center_v = .true.
            end select
            s%across = attr(d, k, c, "style:print-page-order") == "ltr"
            v = attr(d, k, c, "style:scale-to")
            if (len(v) > 0) s%scale = nint(odf_percent(v))
            n = int_attr(attr(d, k, c, "style:scale-to-pages"))
            if (n > 0) then
                s%fit_width = 1
                s%fit_height = n
            end if
            if (len(attr(d, k, c, "style:scale-to-X")) > 0 .or. len(attr(d, k, c, "style:scale-to-Y")) > 0) then
                s%fit_width = int_attr(attr(d, k, c, "style:scale-to-X"))
                s%fit_height = int_attr(attr(d, k, c, "style:scale-to-Y"))
            end if
        end if
        head_h = header_room(d, k, find(d, k, d%styles(pl)%node, N_STYLE, "header-style"), .true.)
        foot_h = header_room(d, k, find(d, k, d%styles(pl)%node, N_STYLE, "footer-style"), .false.)
        s%header = header_codes(d, d%styles(m)%doc, find(d, d%styles(m)%doc, d%styles(m)%node, N_STYLE, "header"))
        s%footer = header_codes(d, d%styles(m)%doc, find(d, d%styles(m)%doc, d%styles(m)%node, N_STYLE, "footer"))
        if (head_h == 0) s%header = ""
        if (foot_h == 0) s%footer = ""
        ! the header stands at the top margin, the cells below its height
        s%margins(5) = mt / 20.0
        s%margins(6) = mb / 20.0
        s%margins(3) = (mt + merge(head_h, 0, len(s%header) > 0)) / 20.0
        s%margins(4) = (mb + merge(foot_h, 0, len(s%footer) > 0)) / 20.0
    end subroutine page_style

    function header_codes(d, k, node) result(t)
        !! A master page's header or footer in Excel's codes.
        type(odt_t), intent(in) :: d
        integer, intent(in) :: k, node
        character(len=:), allocatable :: t
        integer :: c
        t = ""
        if (node <= 0) return
        if (attr(d, k, node, "style:display") == "false") return
        c = d%xml(k)%nodes(node)%first
        do while (c > 0)
            if (d%xml(k)%nodes(c)%kind == XML_ELEMENT) then
                select case (xml_local(d%xml(k), c))
                case ("region-left")
                    t = t // "&L" // region(c)
                case ("region-center")
                    t = t // "&C" // region(c)
                case ("region-right")
                    t = t // "&R" // region(c)
                case ("p")
                    t = t // "&C" // region(node)
                    return
                end select
            end if
            c = d%xml(k)%nodes(c)%next
        end do

    contains

        function region(r) result(x)
            integer, intent(in) :: r
            character(len=:), allocatable :: x
            integer :: p
            logical :: space
            x = ""
            p = d%xml(k)%nodes(r)%first
            do while (p > 0)
                if (is(d, k, p, N_TEXT, "p")) then
                    if (len(x) > 0) x = x // achar(10)
                    space = .true.
                    x = x // plain(d, k, p, space, .true.)
                end if
                p = d%xml(k)%nodes(p)%next
            end do
        end function region

    end function header_codes

    subroutine print_range(v, area)
        !! The first range of table:print-ranges ("Sheet1.A1:Sheet1.D10",
        !! "$Sheet1.$A$1:.$D$10") as first row, column, last row, column.
        character(*), intent(in) :: v
        integer, intent(out) :: area(4)
        character(len=:), allocatable :: r
        integer :: colon, blank
        area = 0
        r = trim(adjustl(v))
        if (len(r) == 0) return
        blank = index(r, " ")
        if (blank > 0) r = r(1:blank - 1)
        colon = index(r, ":")
        if (colon == 0) return
        call ref(r(1:colon - 1), area(1), area(2))
        call ref(r(colon + 1:), area(3), area(4))
        if (any(area <= 0)) area = 0

    contains

        subroutine ref(t, row, col)
            character(*), intent(in) :: t
            integer, intent(out) :: row, col
            integer :: j, dot, ios
            character(len=:), allocatable :: u
            dot = index(t, ".", back=.true.)
            u = ""
            do j = dot + 1, len(t)
                if (t(j:j) /= "$") u = u // t(j:j)
            end do
            col = 0
            row = 0
            j = 1
            do while (j <= len(u))
                if (u(j:j) < "A" .or. u(j:j) > "Z") exit
                col = 26 * col + iachar(u(j:j)) - iachar("A") + 1
                j = j + 1
            end do
            if (j <= len(u)) then
                read (u(j:), *, iostat=ios) row
                if (ios /= 0) row = 0
            end if
        end subroutine ref

    end subroutine print_range

    real(8) function real_attr(v) result(x)
        character(*), intent(in) :: v
        integer :: ios
        x = 0
        if (len_trim(v) == 0) return
        read (v, *, iostat=ios) x
        if (ios /= 0) x = 0
    end function real_attr

end module fortodf_text
