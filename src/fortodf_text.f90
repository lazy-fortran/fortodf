module fortodf_text
    !! OpenDocument text documents (.odt) read into the common document model
    !! (fortdoc): paragraphs and headings with their styles resolved through
    !! their parents and the default style, spans, spaces, tabs, line
    !! breaks, links, lists with their labels and indents, tables with
    !! spanned and covered cells, footnotes and endnotes, pictures and text
    !! frames, page numbers, the page layout of the first master page with
    !! its header and footer. Lengths become twips, font sizes half points.
    use iso_fortran_env, only: int8, int64
    use fortstd, only: status_t, status_fail, STD_ERR_FORMAT, STD_ERR_IO, read_file, utf8_encode, utf8_next
    use fortstd_xml, only: xml_doc_t, xml_parse, xml_attr, xml_has_attr, xml_local, xml_next, xml_content, &
        xml_ns_number, xml_is, XML_ELEMENT, XML_TEXT, XML_CDATA
    use fortzip, only: zip_archive_t, zip_open, zip_read, ZIP_OK
    use fortdoc
    use fortodf_units, only: odf_twips, odf_percent, odf_color, odf_is_percent
    implicit none
    private
    public :: odt_t, odt_open, odt_open_file

    character(*), parameter :: NS_OFFICE = "urn:oasis:names:tc:opendocument:xmlns:office:1.0", &
        NS_STYLE = "urn:oasis:names:tc:opendocument:xmlns:style:1.0", &
        NS_TEXT = "urn:oasis:names:tc:opendocument:xmlns:text:1.0", &
        NS_TABLE = "urn:oasis:names:tc:opendocument:xmlns:table:1.0", &
        NS_DRAW = "urn:oasis:names:tc:opendocument:xmlns:drawing:1.0", &
        NS_FO = "urn:oasis:names:tc:opendocument:xmlns:xsl-fo-compatible:1.0", &
        NS_SVG = "urn:oasis:names:tc:opendocument:xmlns:svg-compatible:1.0"
    integer, parameter :: N_OFFICE = 1, N_STYLE = 2, N_TEXT = 3, N_TABLE = 4, N_DRAW = 5, NFO = 6, NSVG = 7
    integer, parameter :: EMU_PER_TWIP = 635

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

    type, public, extends(document_t) :: odt_t
        !! An OpenDocument text: the common model with the package and its
        !! content and styles XML.
        type(zip_archive_t) :: zip
        type(xml_doc_t) :: xml(2)            ! 1 content.xml, 2 styles.xml
        integer :: ns(2, 7) = 0
        type(ostyle_t), allocatable :: styles(:)
        integer :: n_styles = 0
        character(len=128), allocatable :: face_names(:), face_families(:)
        type(counter_t), allocatable :: counters(:)
        integer :: n_lists = 0
        ! tab stops counted from the paragraph's indent (LibreOffice's default)
        logical :: tabs_from_indent = .true.
        ! notes and text boxes met in a paragraph, read once its runs are
        ! complete: the note or run, the document and the element
        integer, allocatable :: pending(:, :)
        integer :: n_pending = 0
    contains
        procedure :: image => odt_image
    end type odt_t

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
        character(len=:), allocatable :: text
        integer :: zst, k, office_text
        call zip_open(bytes, d%zip, zst)
        if (zst /= ZIP_OK) then
            st = status_fail(STD_ERR_FORMAT, "not a zip package")
            return
        end if
        call part(d, "content.xml", text, st)
        if (.not. st%ok()) return
        call xml_parse(text, d%xml(1), st)
        if (.not. st%ok()) return
        call part(d, "styles.xml", text, st)
        if (st%ok()) then
            call xml_parse(text, d%xml(2), st)
        else
            call xml_parse("<office:document-styles xmlns:office='" // NS_OFFICE // "'/>", d%xml(2), st)
        end if
        if (.not. st%ok()) return
        do k = 1, 2
            d%ns(k, N_OFFICE) = xml_ns_number(d%xml(k), NS_OFFICE)
            d%ns(k, N_STYLE) = xml_ns_number(d%xml(k), NS_STYLE)
            d%ns(k, N_TEXT) = xml_ns_number(d%xml(k), NS_TEXT)
            d%ns(k, N_TABLE) = xml_ns_number(d%xml(k), NS_TABLE)
            d%ns(k, N_DRAW) = xml_ns_number(d%xml(k), NS_DRAW)
            d%ns(k, NFO) = xml_ns_number(d%xml(k), NS_FO)
            d%ns(k, NSVG) = xml_ns_number(d%xml(k), NS_SVG)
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
        if (office_text > 0) office_text = find(d, 1, office_text, N_OFFICE, "text")
        if (office_text == 0) then
            st = status_fail(STD_ERR_FORMAT, "no office:text in content.xml")
            return
        end if
        call blocks_of(d, 1, office_text, d%body, 0)
        d%sections(size(d%sections))%last_block = size(d%body)
    end subroutine odt_open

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
                end select
            end if
            c = d%xml(k)%nodes(c)%next
        end do
    end subroutine collect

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
        v = attr(d, k, c, "fo:background-color")
        if (len(v) > 0) rp%shade = odf_color(v)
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
        if (len(v) > 0 .and. v /= "normal") rp%spacing = odf_twips(v)
        v = attr(d, k, c, "style:text-scale")
        if (len(v) > 0) rp%scale = nint(odf_percent(v))
        v = attr(d, k, c, "text:display")
        if (v == "none") rp%vanish = 1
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
        if (len(v) > 0) pp%page_break_before = merge(1, 0, v == "page")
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
        !! The section of the master page "Standard" (else the first): its
        !! page layout, columns, header and footer.
        type(odt_t), intent(inout) :: d
        type(section_t) :: s
        integer :: m, pl, k, c, hs, j
        integer :: head_h, foot_h, mt, mb
        m = style_of(d, "master-page", "Standard")
        if (m == 0) then
            do j = 1, d%n_styles
                if (trim(d%styles(j)%family) == "master-page") then
                    m = j
                    exit
                end if
            end do
        end if
        s = section_t()
        allocate (s%header_blocks(0), s%footer_blocks(0))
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
        end if
        ! the header stands at the page layout's top margin and the body
        ! below it; Word's model keeps the header's distance from the edge
        mt = s%top
        mb = s%bottom
        s%header = mt
        s%footer = mb
        s%top = mt + head_h
        s%bottom = mb + foot_h
        k = doc_add_section(d, s)
    end subroutine page_setup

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
        integer :: c
        if (.not. allocated(list)) allocate (list(0))
        c = d%xml(k)%nodes(node)%first
        do while (c > 0)
            if (d%xml(k)%nodes(c)%kind == XML_ELEMENT) then
                if (is(d, k, c, N_TEXT, "p") .or. is(d, k, c, N_TEXT, "h")) then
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
        integer :: j, p, outline, c, first_pending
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
        call runs_of(d, k, node, rp, "", space)
        d%paras(p)%n_runs = d%n_runs - d%paras(p)%first_run + 1
        call doc_add_block(d, BLOCK_PARA, p, list)
        call read_pending(d, first_pending)
    end subroutine paragraph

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
        integer :: c, j, r, n, note
        type(rprops_t) :: srp
        character(len=:), allocatable :: s
        c = d%xml(k)%nodes(node)%first
        do while (c > 0)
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
                    space = .false.
                case ("line-break")
                    r = doc_add_run(d, RUN_BREAK, "", rp)
                    space = .true.
                case ("page-number")
                    call text_run(d, xml_content(d%xml(k), c), rp, link, k, c)
                    d%runs(d%n_runs)%field = "page"
                    space = .false.
                case ("page-count")
                    call text_run(d, xml_content(d%xml(k), c), rp, link, k, c)
                    d%runs(d%n_runs)%field = "numpages"
                    space = .false.
                case ("note")
                    note = note_of(d, k, c)
                    srp = rp
                    srp%valign = VALIGN_SUPER
                    call text_run(d, xml_content(d%xml(k), find(d, k, c, N_TEXT, "note-citation")), srp, link, k, c)
                    d%runs(d%n_runs)%note = note
                    space = .false.
                case ("frame")
                    call frame(d, k, c, rp)
                case ("bookmark", "bookmark-start", "bookmark-end", "soft-page-break", "annotation", &
                    "annotation-end", "reference-mark", "reference-mark-start", "reference-mark-end", &
                    "change", "change-start", "change-end", "toc-mark", "alphabetical-index-mark", &
                    "sequence-decls", "tracked-changes")
                    continue
                case default
                    ! fields and other inline elements show their content
                    call runs_of(d, k, c, rp, link, space)
                end select
            end select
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
        r = doc_add_run(d, RUN_TEXT, s, rp)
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
        integer :: j, kind, idx, k, c, body, first_para, last
        type(rprops_t) :: crp
        integer, allocatable :: blocks(:)
        last = d%n_pending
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
                ! the note's number before its text, as Word's footnoteRef does
                crp = d%paras(first_para)%mark
                crp%valign = VALIGN_SUPER
                call insert_run(d, first_para, xml_content(d%xml(k), find(d, k, c, N_TEXT, "note-citation")) // &
                    " ", crp)
            else
                allocate (blocks(0))
                call blocks_of(d, k, c, blocks, 1)
                d%runs(idx)%blocks = blocks
                deallocate (blocks)
            end if
        end do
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
    end subroutine insert_run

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
        integer, allocatable :: grid(:), below(:)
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
        allocate (below(max(1, ncols)))
        below = 0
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
            integer :: e, s, col, span, vspan, crep, q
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
            e = d%xml(k)%nodes(r)%first
            do while (e > 0)
                if (is(d, k, e, N_TABLE, "table-cell") .or. is(d, k, e, N_TABLE, "covered-table-cell")) then
                    crep = max(1, int_attr(attr(d, k, e, "table:number-columns-repeated")))
                    do q = 1, min(crep, 64)
                        if (is(d, k, e, N_TABLE, "covered-table-cell")) then
                            ! under a cell spanning rows: a continued cell; else
                            ! part of a span to the left, which has its width
                            if (col <= size(below)) then
                                if (below(col) > 0) then
                                    cell = cell_t(col=col, vmerge=VMERGE_CONTINUE, node=e)
                                    if (col <= ncols) cell%width = grid(col)
                                    allocate (cell%blocks(0))
                                    rw%cells = [rw%cells, cell]
                                    below(col) = below(col) - 1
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
                            if (col <= size(below)) below(col) = vspan - 1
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
                        col = col + span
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

end module fortodf_text
