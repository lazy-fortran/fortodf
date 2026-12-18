module fortodf_write
    !! A fortdoc document written as a new OpenDocument text, for Save as,
    !! conversion from Word and new documents. The model holds resolved
    !! properties, so every paragraph gets an automatic style with all of
    !! its own and every run a span with all of its own: the file reads
    !! back as the same model whatever styles the original used. Lengths
    !! are written in points, which twips divide into exactly.
    use iso_fortran_env, only: int8
    use fortstd, only: status_t, status_fail, STD_ERR_IO, builder_t, write_file, str_to_bytes
    use fortstd_xml, only: xml_escape
    use fortzip, only: zip_writer_t, zip_add, zip_finish
    use fortdoc
    use fortodf_xmltext, only: encode
    use fortmath_markup, only: noad_to_mathml
    implicit none
    private
    public :: odt_write

    ! the break before a paragraph
    integer, parameter :: BREAK_NONE = 0, BREAK_PAGE = 1, BREAK_COLUMN = 2
    character(len=6), parameter :: SIDE(4) = [character(len=6) :: "top", "left", "bottom", "right"]

    character(*), parameter :: NS = 'xmlns:office="urn:oasis:names:tc:opendocument:xmlns:office:1.0" ' // &
        'xmlns:style="urn:oasis:names:tc:opendocument:xmlns:style:1.0" ' // &
        'xmlns:text="urn:oasis:names:tc:opendocument:xmlns:text:1.0" ' // &
        'xmlns:table="urn:oasis:names:tc:opendocument:xmlns:table:1.0" ' // &
        'xmlns:draw="urn:oasis:names:tc:opendocument:xmlns:drawing:1.0" ' // &
        'xmlns:fo="urn:oasis:names:tc:opendocument:xmlns:xsl-fo-compatible:1.0" ' // &
        'xmlns:xlink="http://www.w3.org/1999/xlink" ' // &
        'xmlns:svg="urn:oasis:names:tc:opendocument:xmlns:svg-compatible:1.0" ' // &
        'xmlns:config="urn:oasis:names:tc:opendocument:xmlns:config:1.0" ' // &
        'xmlns:dc="http://purl.org/dc/elements/1.1/" xmlns:fortdoc="urn:lazy-fortran:fortdoc" ' // &
        'office:version="1.3"'

    type :: styles_t
        !! Automatic styles by their XML, each written once under its name;
        !! the names of styles.xml's start with `tag`, so that they differ
        !! from content.xml's.
        character(len=:), allocatable :: xml, tag
        type(str_list_t), allocatable :: keys(:)
        integer :: n = 0
    end type styles_t

    type :: str_list_t
        character(len=:), allocatable :: s
    end type str_list_t

    type :: writer_t
        type(styles_t) :: auto
        type(builder_t) :: pictures_manifest
        type(zip_writer_t) :: zip
        integer :: n_tables = 0, n_pictures = 0, n_objects = 0
        ! a note's own number mark, which OpenDocument shows by itself
        integer :: skip_run = 0
        ! each comment's first and last run, and the depth of notes and
        ! comments being written inside the text
        integer, allocatable :: c_first(:), c_last(:)
        integer :: nested = 0
        ! the changed regions of the body's tracked changes, whether the
        ! body is being written (headers hold none), and the insertion of a
        ! paragraph mark that the next paragraph ends
        type(builder_t) :: changes
        integer :: n_changes = 0, mark_insert = 0
        logical :: tracking = .false., in_deletion = .false.
        ! the master page the next body paragraph or table starts
        character(len=:), allocatable :: master
    end type writer_t

contains

    subroutine odt_write(d, path, st)
        !! Document d as the OpenDocument text `path`.
        class(document_t), intent(in) :: d
        character(*), intent(in) :: path
        type(status_t), intent(out) :: st
        type(writer_t) :: w
        type(builder_t) :: body
        integer(int8), allocatable :: bytes(:)
        character(len=:), allocatable :: master, master_styles
        integer :: c
        allocate (w%c_first(d%n_comments), w%c_last(d%n_comments))
        do c = 1, d%n_comments
            call doc_comment_range(d, c, w%c_first(c), w%c_last(c))
        end do
        call new_styles(w%auto, "")
        ! ODF wants the mimetype first and stored
        call zip_add(w%zip, "mimetype", str_to_bytes("application/vnd.oasis.opendocument.text"), 0)
        w%tracking = .true.
        if (allocated(d%body)) call body_sections(d, w, body)
        if (w%mark_insert > 0) call body%add('<text:change-end text:change-id="ct' // itoa(w%mark_insert) // '"/>')
        w%tracking = .false.
        call master_page(d, w, master, master_styles)
        call zip_add(w%zip, "content.xml", str_to_bytes('<?xml version="1.0" encoding="UTF-8"?>' // &
            '<office:document-content ' // NS // '><office:automatic-styles>' // w%auto%xml // &
            '</office:automatic-styles><office:body><office:text>' // tracked_changes(w) // body%str() // &
            '</office:text></office:body></office:document-content>'))
        call zip_add(w%zip, "styles.xml", str_to_bytes('<?xml version="1.0" encoding="UTF-8"?>' // &
            '<office:document-styles ' // NS // '><office:styles>' // defaults(d) // '</office:styles>' // &
            '<office:automatic-styles>' // page_layouts(d) // master_styles // '</office:automatic-styles>' // &
            '<office:master-styles>' // master // '</office:master-styles></office:document-styles>'))
        call zip_add(w%zip, "settings.xml", str_to_bytes('<?xml version="1.0" encoding="UTF-8"?>' // &
            '<office:document-settings ' // NS // '><office:settings><config:config-item-set ' // &
            'config:name="ooo:configuration-settings">' // &
            setting("ParaSpaceMax", d%para_space_max) // setting("TabsRelativeToIndent", .false.) // &
            '</config:config-item-set></office:settings></office:document-settings>'))
        call zip_add(w%zip, "META-INF/manifest.xml", str_to_bytes('<?xml version="1.0" encoding="UTF-8"?>' // &
            '<manifest:manifest xmlns:manifest="urn:oasis:names:tc:opendocument:xmlns:manifest:1.0" ' // &
            'manifest:version="1.3"><manifest:file-entry manifest:full-path="/" manifest:version="1.3" ' // &
            'manifest:media-type="application/vnd.oasis.opendocument.text"/>' // &
            entry("content.xml", "text/xml") // entry("styles.xml", "text/xml") // &
            entry("settings.xml", "text/xml") // w%pictures_manifest%str() // '</manifest:manifest>'))
        call zip_finish(w%zip, bytes)
        call write_file(path, bytes, st)
    end subroutine odt_write

    ! --- body ----------------------------------------------------------------

    recursive subroutine blocks(d, w, list, b)
        !! Paragraphs, lists and tables of a block list.
        class(document_t), intent(in) :: d
        type(writer_t), intent(inout) :: w
        integer, intent(in) :: list(:)
        type(builder_t), intent(inout) :: b
        integer :: k
        integer, allocatable :: js(:)
        ! a page break that ends a paragraph: ODF breaks before the next one
        integer :: brk
        brk = BREAK_NONE
        k = 1
        do while (k <= size(list))
            associate (blk => d%blocks(list(k)))
                if (blk%kind == BLOCK_TABLE) then
                    call table(d, w, blk%index, b)
                    brk = BREAK_NONE
                    k = k + 1
                else if (labelled(d, blk%index)) then
                    call nested_list(d, w, list, k, b, brk)
                else
                    ! the paragraphs that a deleted mark joins it with
                    js = joined(d, w, list, k)
                    call paragraph(d, w, blk%index, b, brk, js)
                    k = k + 1 + size(js)
                end if
            end associate
        end do
    end subroutine blocks

    function joined(d, w, list, k) result(js)
        !! The paragraphs after block k of list that deleted marks join to
        !! paragraph block k, as OpenDocument keeps them: in one paragraph.
        class(document_t), intent(in) :: d
        type(writer_t), intent(in) :: w
        integer, intent(in) :: list(:), k
        integer, allocatable :: js(:)
        integer :: j, p
        allocate (js(0))
        if (.not. w%tracking .or. w%in_deletion) return
        p = d%blocks(list(k))%index
        j = k
        do while (d%paras(p)%mark_change == CHANGE_DELETE .and. j < size(list))
            if (d%blocks(list(j + 1))%kind /= BLOCK_PARA) exit
            p = d%blocks(list(j + 1))%index
            if (labelled(d, p)) exit
            js = [js, p]
            j = j + 1
        end do
    end function joined

    recursive subroutine nested_list(d, w, list, k, b, brk)
        !! The paragraphs of one list from block k on, nested by their
        !! levels, with one list style whose levels label as the first
        !! paragraph of each level is labelled; each item states its number,
        !! so the labels are the model's whatever interrupts the list. k ends
        !! after the list.
        class(document_t), intent(in) :: d
        type(writer_t), intent(inout) :: w
        integer, intent(in) :: list(:)
        integer, intent(inout) :: k
        type(builder_t), intent(inout) :: b
        integer, intent(inout) :: brk
        character(len=:), allocatable :: levels(:), lstyle, all_levels
        integer :: j, p, l, depth, last, first_list
        allocate (character(len=4096) :: levels(0:9))
        levels = ""
        ! the list's extent: its paragraphs whose level labels alike
        p = d%blocks(list(k))%index
        first_list = d%paras(p)%list
        last = k
        do j = k, size(list)
            if (d%blocks(list(j))%kind /= BLOCK_PARA) exit
            p = d%blocks(list(j))%index
            if (.not. labelled(d, p)) exit
            if (d%paras(p)%list /= first_list) exit
            l = level_of(d, p)
            if (len_trim(levels(l)) == 0) then
                levels(l) = level_style(d, p, l)
            else if (trim(levels(l)) /= level_style(d, p, l)) then
                exit
            end if
            last = j
        end do
        all_levels = ""
        do l = 0, 9
            all_levels = all_levels // trim(levels(l))
        end do
        lstyle = auto_style(w, "list", "L", all_levels)
        call b%add('<text:list text:style-name="' // lstyle // '">')
        depth = 0
        do j = k, last
            p = d%blocks(list(j))%index
            l = level_of(d, p) + 1
            if (depth >= l) then
                call b%add('</text:list-item>')
                do while (depth > l)
                    call b%add('</text:list></text:list-item>')
                    depth = depth - 1
                end do
            else
                ! deeper: lists in the item, items without a paragraph between
                do while (depth < l - 1)
                    if (depth > 0) call b%add('<text:list>')
                    call b%add('<text:list-item>')
                    depth = depth + 1
                end do
                if (depth > 0) call b%add('<text:list>')
                depth = l
            end if
            call b%add('<text:list-item' // start_value(d%paras(p)%label) // '>')
            call paragraph(d, w, p, b, brk)
        end do
        call b%add('</text:list-item>')
        do while (depth > 1)
            call b%add('</text:list></text:list-item>')
            depth = depth - 1
        end do
        call b%add('</text:list>')
        k = last + 1
    end subroutine nested_list

    integer function level_of(d, p) result(l)
        class(document_t), intent(in) :: d
        integer, intent(in) :: p
        l = 0
        if (d%paras(p)%pp%ilvl /= UNSET) l = max(0, min(9, d%paras(p)%pp%ilvl))
    end function level_of

    logical function labelled(d, p)
        class(document_t), intent(in) :: d
        integer, intent(in) :: p
        labelled = .false.
        if (allocated(d%paras(p)%label)) labelled = len(d%paras(p)%label) > 0
    end function labelled

    recursive subroutine paragraph(d, w, p, b, brk, join)
        !! Paragraph p, split at its page and column breaks into paragraphs
        !! that break before them (OpenDocument breaks only before a
        !! paragraph). `brk` is the break before p, and on return the break
        !! that ends p with nothing after it, for the next paragraph.
        class(document_t), intent(in) :: d
        type(writer_t), intent(inout) :: w
        integer, intent(in) :: p
        type(builder_t), intent(inout) :: b
        integer, intent(inout) :: brk
        ! the paragraphs that deleted marks join to p
        integer, intent(in), optional :: join(:)
        integer :: j, lo, first, last
        first = d%paras(p)%first_run
        last = first + d%paras(p)%n_runs - 1
        lo = first
        do j = first, last
            if (d%runs(j)%change == CHANGE_DELETE) cycle
            if (d%runs(j)%kind /= RUN_PAGE_BREAK .and. d%runs(j)%kind /= RUN_COLUMN_BREAK) cycle
            if (has_text(d, lo, j - 1) .or. (lo == first .and. .not. starts_with_break(d, p))) then
                call piece(d, w, p, lo, j - 1, b, brk)
                brk = BREAK_NONE
            end if
            brk = max(brk, merge(BREAK_PAGE, BREAK_COLUMN, d%runs(j)%kind == RUN_PAGE_BREAK))
            lo = j + 1
        end do
        if (has_text(d, lo, last) .or. lo == first) then
            call piece(d, w, p, lo, last, b, brk, join)
            brk = BREAK_NONE
        end if
    end subroutine paragraph

    recursive subroutine piece(d, w, p, lo, hi, b, brk, join)
        !! Runs lo..hi of paragraph p as a paragraph with break `brk` before.
        class(document_t), intent(in) :: d
        type(writer_t), intent(inout) :: w
        integer, intent(in) :: p, lo, hi, brk
        type(builder_t), intent(inout) :: b
        integer, intent(in), optional :: join(:)
        character(len=:), allocatable :: style, tag, last, next
        type(pprops_t) :: pp
        integer :: j, k, q, id
        pp = d%paras(p)%pp
        select case (max(brk, own_break(pp)))
        case (BREAK_PAGE)
            pp%page_break_before = 1
            pp%column_break_before = UNSET
        case (BREAK_COLUMN)
            pp%column_break_before = 1
            pp%page_break_before = UNSET
        end select
        style = para_style(d, w, p, pp, master_attr(w))
        tag = "text:p"
        if (d%paras(p)%level >= 0 .and. d%paras(p)%level < 10 .and. .not. labelled(d, p)) tag = "text:h"
        call b%add("<" // tag // ' text:style-name="' // style // '"')
        if (tag == "text:h") call b%add(' text:outline-level="' // itoa(d%paras(p)%level + 1) // '"')
        call b%add(">")
        ! the end of an inserted paragraph mark before
        if (w%mark_insert > 0 .and. lo == d%paras(p)%first_run) then
            call b%add('<text:change-end text:change-id="ct' // itoa(w%mark_insert) // '"/>')
            w%mark_insert = 0
        end if
        do j = lo, hi
            if (w%nested == 0) call comment_starts(d, w, p, j, b)
            call run(d, w, j, b)
            if (w%nested == 0) call comment_ends(d, w, j, b)
        end do
        if (w%nested == 0 .and. hi >= d%paras(p)%first_run + d%paras(p)%n_runs - 1) call comment_tail(d, w, p, b)
        ! paragraphs joined by deleted marks, each break a deletion
        q = p
        if (present(join)) then
            next = style
            do k = 1, size(join)
                q = join(k)
                last = next
                next = para_style(d, w, q, d%paras(q)%pp, "")
                id = new_region(w, CHANGE_DELETE, mark_author(d, merge(p, join(max(1, k - 1)), k == 1)), &
                    '<text:p text:style-name="' // last // '"/><text:p text:style-name="' // next // '"/>')
                call b%add('<text:change text:change-id="ct' // itoa(id) // '"/>')
                do j = d%paras(q)%first_run, d%paras(q)%first_run + d%paras(q)%n_runs - 1
                    if (w%nested == 0) call comment_starts(d, w, q, j, b)
                    call run(d, w, j, b)
                    if (w%nested == 0) call comment_ends(d, w, j, b)
                end do
                if (w%nested == 0) call comment_tail(d, w, q, b)
            end do
            if (size(join) > 0) q = join(size(join))
        end if
        ! a deleted mark that joins no paragraph here: its deletion alone
        if (w%tracking .and. .not. w%in_deletion .and. d%paras(q)%mark_change == CHANGE_DELETE .and. &
            hi >= d%paras(p)%first_run + d%paras(p)%n_runs - 1) then
            id = new_region(w, CHANGE_DELETE, mark_author(d, q), '<text:p/><text:p/>', ' fortdoc:joins-next="true"')
            call b%add('<text:change text:change-id="ct' // itoa(id) // '"/>')
        end if
        ! an inserted paragraph mark: an insertion from here into the next
        if (w%tracking .and. .not. w%in_deletion .and. d%paras(p)%mark_change == CHANGE_INSERT .and. &
            hi >= d%paras(p)%first_run + d%paras(p)%n_runs - 1 .and. w%mark_insert == 0) then
            w%mark_insert = new_region(w, CHANGE_INSERT, mark_author(d, p), "")
            call b%add('<text:change-start text:change-id="ct' // itoa(w%mark_insert) // '"/>')
        end if
        call b%add("</" // tag // ">")
    end subroutine piece

    recursive subroutine comment_tail(d, w, p, b)
        !! The comments on no text at the end of paragraph p.
        class(document_t), intent(in) :: d
        type(writer_t), intent(inout) :: w
        integer, intent(in) :: p
        type(builder_t), intent(inout) :: b
        integer :: c, lo, hi
        lo = d%paras(p)%first_run
        hi = lo + d%paras(p)%n_runs - 1
        do c = 1, d%n_comments
            if (d%comments(c)%para /= p .or. w%c_last(c) >= w%c_first(c)) cycle
            if (w%c_first(c) >= lo .and. w%c_first(c) <= hi) cycle
            call comment_start(d, w, c, b)
            call b%add('<office:annotation-end office:name="c' // itoa(c) // '"/>')
        end do
    end subroutine comment_tail

    recursive subroutine comment_starts(d, w, p, r, b)
        !! The comments whose ranges start before run r, and those on no text
        !! that stand there.
        class(document_t), intent(in) :: d
        type(writer_t), intent(inout) :: w
        integer, intent(in) :: p, r
        type(builder_t), intent(inout) :: b
        integer :: c
        do c = 1, d%n_comments
            if (w%c_first(c) /= r) cycle
            if (w%c_last(c) < r .and. d%comments(c)%para > 0 .and. d%comments(c)%para /= p) cycle
            call comment_start(d, w, c, b)
            if (w%c_last(c) < r) call b%add('<office:annotation-end office:name="c' // itoa(c) // '"/>')
        end do
    end subroutine comment_starts

    subroutine comment_ends(d, w, r, b)
        !! The ends of the ranges that end after run r.
        class(document_t), intent(in) :: d
        type(writer_t), intent(inout) :: w
        integer, intent(in) :: r
        type(builder_t), intent(inout) :: b
        integer :: c
        do c = 1, d%n_comments
            if (w%c_last(c) == r .and. w%c_first(c) <= r) &
                call b%add('<office:annotation-end office:name="c' // itoa(c) // '"/>')
        end do
    end subroutine comment_ends

    recursive subroutine comment_start(d, w, c, b)
        !! Comment c with its author and text, where its range starts.
        class(document_t), intent(in) :: d
        type(writer_t), intent(inout) :: w
        integer, intent(in) :: c
        type(builder_t), intent(inout) :: b
        type(builder_t) :: inner
        w%nested = w%nested + 1
        if (allocated(d%comments(c)%blocks)) call blocks(d, w, d%comments(c)%blocks, inner)
        w%nested = w%nested - 1
        call b%add('<office:annotation office:name="c' // itoa(c) // '"><dc:creator>' // &
            xml_escape(trim(d%comments(c)%author)) // '</dc:creator>' // inner%str() // '</office:annotation>')
    end subroutine comment_start

    logical function has_text(d, lo, hi)
        class(document_t), intent(in) :: d
        integer, intent(in) :: lo, hi
        integer :: j
        has_text = .false.
        do j = lo, hi
            if (d%runs(j)%change /= CHANGE_DELETE) has_text = .true.
        end do
    end function has_text

    logical function starts_with_break(d, p)
        class(document_t), intent(in) :: d
        integer, intent(in) :: p
        integer :: j
        starts_with_break = .false.
        do j = d%paras(p)%first_run, d%paras(p)%first_run + d%paras(p)%n_runs - 1
            if (d%runs(j)%change == CHANGE_DELETE) cycle
            starts_with_break = d%runs(j)%kind == RUN_PAGE_BREAK .or. d%runs(j)%kind == RUN_COLUMN_BREAK
            return
        end do
    end function starts_with_break

    integer function own_break(pp) result(k)
        type(pprops_t), intent(in) :: pp
        k = BREAK_NONE
        if (pp%column_break_before /= UNSET .and. pp%column_break_before > 0) k = BREAK_COLUMN
        if (pp%page_break_before /= UNSET .and. pp%page_break_before > 0) k = BREAK_PAGE
    end function own_break

    function mark_author(d, p) result(s)
        !! The author of paragraph p's last changed run.
        class(document_t), intent(in) :: d
        integer, intent(in) :: p
        character(len=:), allocatable :: s
        integer :: j
        s = ""
        do j = d%paras(p)%first_run, d%paras(p)%first_run + d%paras(p)%n_runs - 1
            if (d%runs(j)%change /= CHANGE_NONE) s = trim(d%runs(j)%author)
        end do
    end function mark_author

    function tracked_changes(w) result(s)
        type(writer_t), intent(in) :: w
        character(len=:), allocatable :: s
        s = ""
        if (w%n_changes > 0) s = '<text:tracked-changes>' // w%changes%str() // '</text:tracked-changes>'
    end function tracked_changes

    integer function new_region(w, kind, author, content, attrs) result(id)
        !! A changed region: an insertion, or a deletion of `content`.
        type(writer_t), intent(inout) :: w
        integer, intent(in) :: kind
        character(*), intent(in) :: author, content
        character(*), intent(in), optional :: attrs
        character(len=:), allocatable :: tag, more
        w%n_changes = w%n_changes + 1
        id = w%n_changes
        tag = trim(merge("insertion", "deletion ", kind == CHANGE_INSERT))
        more = ""
        if (present(attrs)) more = attrs
        call w%changes%add('<text:changed-region text:id="ct' // itoa(id) // '"><text:' // tag // more // &
            '><office:change-info><dc:creator>' // xml_escape(trim(author)) // '</dc:creator><dc:date>' // &
            '1970-01-01T00:00:00</dc:date></office:change-info>' // content // '</text:' // tag // &
            '></text:changed-region>')
    end function new_region

    recursive subroutine run(d, w, r, b)
        !! Run r; a tracked deletion as its mark in the text and its text in
        !! its changed region, an insertion between its start and end.
        class(document_t), intent(in) :: d
        type(writer_t), intent(inout) :: w
        integer, intent(in) :: r
        type(builder_t), intent(inout) :: b
        type(builder_t) :: gone
        integer :: id
        if (r == w%skip_run) return
        if (d%runs(r)%change == CHANGE_NONE .or. w%in_deletion) then
            call run_body(d, w, r, b)
        else if (.not. w%tracking) then
            if (d%runs(r)%change /= CHANGE_DELETE) call run_body(d, w, r, b)
        else if (d%runs(r)%change == CHANGE_DELETE) then
            w%in_deletion = .true.
            call run_body(d, w, r, gone)
            w%in_deletion = .false.
            id = new_region(w, CHANGE_DELETE, d%runs(r)%author, '<text:p>' // gone%str() // '</text:p>')
            call b%add('<text:change text:change-id="ct' // itoa(id) // '"/>')
        else
            id = new_region(w, CHANGE_INSERT, d%runs(r)%author, "")
            call b%add('<text:change-start text:change-id="ct' // itoa(id) // '"/>')
            call run_body(d, w, r, b)
            call b%add('<text:change-end text:change-id="ct' // itoa(id) // '"/>')
        end if
    end subroutine run

    recursive subroutine run_body(d, w, r, b)
        class(document_t), intent(in) :: d
        type(writer_t), intent(inout) :: w
        integer, intent(in) :: r
        type(builder_t), intent(inout) :: b
        character(len=:), allocatable :: style, inner, gap
        type(builder_t) :: note
        associate (x => d%runs(r))
            inner = ""
            select case (x%kind)
            case (RUN_TEXT)
                if (allocated(x%text)) inner = encode(x%text, "text")
                if (x%field == "page") inner = "<text:page-number>" // inner // "</text:page-number>"
                if (x%field == "numpages") inner = "<text:page-count>" // inner // "</text:page-count>"
                if (x%note > 0 .and. x%note <= d%n_notes) then
                    gap = ""
                    if (allocated(d%notes(x%note)%blocks)) then
                        w%skip_run = note_mark(d, x%note, inner)
                        ! readers put a space after the number unless the text
                        ! starts with one
                        if (w%skip_run > 0) then
                            if (.not. spaced(d, w%skip_run)) gap = ' fortdoc:citation-space="false"'
                            ! the number's own formatting where notes differ in it,
                            ! which OpenDocument's one style for all cannot hold
                            gap = gap // ' fortdoc:citation-style="' // auto_style(w, "text", "T", &
                                '<style:text-properties' // text_props(merge_r(d%default_rp, &
                                d%runs(w%skip_run)%rp)) // '/>') // '"'
                        end if
                        w%nested = w%nested + 1
                        call blocks(d, w, d%notes(x%note)%blocks, note)
                        w%nested = w%nested - 1
                        w%skip_run = 0
                    end if
                    inner = '<text:note text:note-class="' // trim(merge("endnote ", "footnote", &
                        d%notes(x%note)%endnote)) // '"' // gap // '><text:note-citation>' // inner // &
                        '</text:note-citation><text:note-body>' // note%str() // '</text:note-body></text:note>'
                end if
            case (RUN_TAB)
                inner = "<text:tab/>"
            case (RUN_BREAK, RUN_PAGE_BREAK, RUN_COLUMN_BREAK)
                inner = "<text:line-break/>"
            case (RUN_IMAGE, RUN_BOX)
                inner = frame(d, w, r)
            case (RUN_MATH)
                inner = formula(d, w, r)
            end select
            if (len(inner) == 0) return
            ! all of the run's formatting with the document's defaults, so
            ! that nothing comes from the paragraph mark's
            style = auto_style(w, "text", "T", '<style:text-properties' // &
                text_props(merge_r(d%default_rp, x%rp)) // '/>')
            inner = '<text:span text:style-name="' // style // '">' // inner // '</text:span>'
            if (allocated(x%link)) then
                if (len(x%link) > 0) inner = '<text:a xlink:type="simple" xlink:href="' // &
                    xml_escape(x%link, attribute=.true.) // '">' // inner // '</text:a>'
            end if
            call b%add(inner)
        end associate
    end subroutine run_body

    function para_style(d, w, p, pp, master) result(style)
        !! The automatic style of paragraph p with properties pp.
        class(document_t), intent(in) :: d
        type(writer_t), intent(inout) :: w
        integer, intent(in) :: p
        type(pprops_t), intent(in) :: pp
        character(*), intent(in) :: master
        character(len=:), allocatable :: style
        style = auto_style(w, "paragraph", "P", '<style:paragraph-properties' // para_props(pp) // &
            '>' // tab_stops(pp) // '</style:paragraph-properties><style:text-properties' // &
            text_props(mark_props(d, p)) // '/>', master)
    end function para_style

    function master_attr(w) result(a)
        !! The master page a body paragraph or table starts, once.
        type(writer_t), intent(inout) :: w
        character(len=:), allocatable :: a
        a = ""
        if (w%nested > 0 .or. .not. allocated(w%master)) return
        if (len(w%master) > 0) a = ' style:master-page-name="' // w%master // '"'
        w%master = ""
    end function master_attr

    subroutine body_sections(d, w, b)
        !! The body by sections: one that starts a page starts its master
        !! page, one that goes on on the page is a text:section with its
        !! columns.
        class(document_t), intent(in) :: d
        type(writer_t), intent(inout) :: w
        type(builder_t), intent(inout) :: b
        integer :: k, lo, hi, pg
        character(len=:), allocatable :: own
        if (n_sections(d) <= 1) then
            call blocks(d, w, d%body, b)
            return
        end if
        lo = 1
        pg = 1
        do k = 1, n_sections(d)
            hi = min(size(d%body), d%sections(k)%last_block)
            if (k == n_sections(d)) hi = size(d%body)
            w%master = ""
            if (page_start(d, k)) then
                if (k > 1) w%master = master_name(k)
                pg = k
                call blocks(d, w, d%body(lo:hi), b)
            else
                ! its own side margins as indents from the page's; all four,
                ! which Word uses on the pages that start in it, for readers
                ! that know them
                associate (x => d%sections(k), y => d%sections(pg))
                    own = ""
                    if (x%top /= y%top .or. x%bottom /= y%bottom .or. x%left /= y%left .or. x%right /= y%right) &
                        own = ' fortdoc:page-margins="' // itoa(x%top) // " " // itoa(x%right) // " " // &
                        itoa(x%bottom) // " " // itoa(x%left) // '"'
                    call b%add('<text:section text:name="Section' // itoa(k) // '" text:style-name="' // &
                        auto_style(w, "section", "Sect", '<style:section-properties fo:margin-left="' // &
                        pt(x%left - y%left) // '" fo:margin-right="' // pt(x%right - y%right) // &
                        '"><style:columns fo:column-count="' // itoa(max(1, x%columns)) // '" fo:column-gap="' // &
                        pt(x%column_space) // '"/></style:section-properties>') // '"' // own // '>')
                end associate
                call blocks(d, w, d%body(lo:hi), b)
                call b%add('</text:section>')
            end if
            lo = max(lo, hi + 1)
        end do
        w%master = ""
    end subroutine body_sections

    integer function n_sections(d) result(n)
        class(document_t), intent(in) :: d
        n = 0
        if (allocated(d%sections)) n = size(d%sections)
    end function n_sections

    logical function page_start(d, k)
        !! Whether section k starts a page (and has its own master page).
        class(document_t), intent(in) :: d
        integer, intent(in) :: k
        page_start = k == 1
        if (k > 1) page_start = trim(d%sections(k)%start) /= "continuous"
    end function page_start

    function master_name(k) result(s)
        integer, intent(in) :: k
        character(len=:), allocatable :: s
        s = "Standard"
        if (k > 1) s = "Section" // itoa(k)
    end function master_name

    logical function spaced(d, r)
        !! Whether run r ends with a space or tab or one follows it in its
        !! paragraph.
        class(document_t), intent(in) :: d
        integer, intent(in) :: r
        integer :: j, p
        spaced = .false.
        if (allocated(d%runs(r)%text)) then
            j = len(d%runs(r)%text)
            if (j > 0) spaced = d%runs(r)%text(j:j) == " " .or. d%runs(r)%text(j:j) == achar(9)
            if (spaced) return
        end if
        p = para_of(d, r)
        if (p == 0) return
        do j = r + 1, d%paras(p)%first_run + d%paras(p)%n_runs - 1
            if (d%runs(j)%change == CHANGE_DELETE) cycle
            if (d%runs(j)%kind == RUN_TAB) spaced = .true.
            if (d%runs(j)%kind /= RUN_TEXT) return
            if (.not. allocated(d%runs(j)%text)) cycle
            if (len(d%runs(j)%text) == 0) cycle
            spaced = d%runs(j)%text(1:1) == " " .or. d%runs(j)%text(1:1) == achar(9)
            return
        end do
    end function spaced

    integer function note_mark(d, n, cite) result(r)
        !! The run that begins note n with its citation `cite`, or 0.
        class(document_t), intent(in) :: d
        integer, intent(in) :: n
        character(*), intent(in) :: cite
        integer :: blk
        r = 0
        if (size(d%notes(n)%blocks) == 0) return
        blk = d%notes(n)%blocks(1)
        if (d%blocks(blk)%kind /= BLOCK_PARA) return
        associate (p => d%paras(d%blocks(blk)%index))
            if (p%n_runs == 0) return
            if (d%runs(p%first_run)%kind /= RUN_TEXT .or. .not. allocated(d%runs(p%first_run)%text)) return
            if (len_trim(cite) > 0 .and. trim(adjustl(d%runs(p%first_run)%text)) == trim(cite)) r = p%first_run
        end associate
    end function note_mark

    function formula(d, w, r) result(s)
        !! An equation as an embedded formula object (MathML), in the line.
        !! Its size is estimated from its characters; LibreOffice sets it
        !! anew when it formats the formula.
        class(document_t), intent(in) :: d
        type(writer_t), intent(inout) :: w
        integer, intent(in) :: r
        character(len=:), allocatable :: s, m, name
        integer :: size_pt, n
        m = noad_to_mathml(d%math, d%runs(r)%math)
        w%n_objects = w%n_objects + 1
        name = "Object " // itoa(w%n_objects)
        call zip_add(w%zip, name // "/content.xml", str_to_bytes('<?xml version="1.0" encoding="UTF-8"?>' // &
            '<math xmlns="http://www.w3.org/1998/Math/MathML"' // trim(merge(' display="block"', '                ', &
            d%runs(r)%display)) // '><semantics><mrow>' // m // '</mrow></semantics></math>'))
        call w%pictures_manifest%add(entry(name // "/", "application/vnd.oasis.opendocument.formula") // &
            entry(name // "/content.xml", "text/xml"))
        size_pt = 12
        if (d%runs(r)%rp%size /= UNSET .and. d%runs(r)%rp%size > 0) size_pt = d%runs(r)%rp%size / 2
        n = max(1, count_text(m))
        s = '<draw:frame draw:style-name="' // auto_style(w, "graphic", "G", '<style:graphic-properties/>') // &
            '" text:anchor-type="as-char" svg:width="' // pt(n * size_pt * 12) // '" svg:height="' // &
            pt(size_pt * 30) // '"><draw:object xlink:href="./' // name // &
            '" xlink:type="simple" xlink:show="embed" xlink:actuate="onLoad"/></draw:frame>'
    end function formula

    integer function count_text(m) result(n)
        !! The characters of markup outside its tags.
        character(*), intent(in) :: m
        integer :: k
        logical :: tag
        n = 0
        tag = .false.
        do k = 1, len(m)
            if (m(k:k) == "<") tag = .true.
            if (.not. tag .and. iand(iachar(m(k:k)), 192) /= 128) n = n + 1
            if (m(k:k) == ">") tag = .false.
        end do
    end function count_text

    recursive function frame(d, w, r) result(s)
        !! A picture or a text box: in the line, or floating at its offsets
        !! with its wrapping; a picture's bytes stored under Pictures/.
        class(document_t), intent(in) :: d
        type(writer_t), intent(inout) :: w
        integer, intent(in) :: r
        character(len=:), allocatable :: s, data, name, ext, src, wrap, anchor, content
        type(builder_t) :: inner
        type(status_t) :: st
        integer :: dot
        s = ""
        associate (x => d%runs(r))
            if (x%kind == RUN_IMAGE) then
                if (.not. allocated(x%image)) return
                src = x%image
                if (len(src) > 2) then
                    if (src(1:2) == "./") src = src(3:)
                end if
                call d%image(src, data, st)
                if (st%ok()) then
                    dot = index(src, ".", back=.true.)
                    ext = "png"
                    if (dot > index(src, "/", back=.true.)) ext = src(dot + 1:)
                    w%n_pictures = w%n_pictures + 1
                    name = "Pictures/image" // itoa(w%n_pictures) // "." // ext
                    call zip_add(w%zip, name, str_to_bytes(data))
                    call w%pictures_manifest%add(entry(name, "image/" // ext))
                else
                    ! a picture the original lacks: its reference, as it was
                    name = xml_escape(src, attribute=.true.)
                end if
                content = '<draw:image xlink:href="' // name // &
                    '" xlink:type="simple" xlink:show="embed" xlink:actuate="onLoad"/>'
            else
                if (allocated(x%blocks)) call blocks(d, w, x%blocks, inner)
                content = '<draw:text-box>' // inner%str() // '</draw:text-box>'
            end if
            anchor = ' text:anchor-type="as-char"'
            wrap = ""
            if (x%floating) then
                anchor = ' text:anchor-type="' // trim(merge("page     ", "paragraph", trim(x%h_rel) == "page")) // &
                    '" svg:x="' // pt(int(x%h_off / 635)) // '" svg:y="' // pt(int(x%v_off / 635)) // '"'
                select case (trim(x%wrap))
                case ("topAndBottom"); wrap = ' style:wrap="none"'
                case ("none")
                    wrap = ' style:wrap="run-through" style:run-through="' // &
                        trim(merge("background", "foreground", x%behind)) // '"'
                case default; wrap = ' style:wrap="parallel"'
                end select
            end if
            s = '<draw:frame draw:style-name="' // auto_style(w, "graphic", "G", '<style:graphic-properties' // &
                wrap // '/>') // '"' // anchor // ' svg:width="' // pt(int(x%cx / 635)) // '" svg:height="' // &
                pt(int(x%cy / 635)) // '">' // content // '</draw:frame>'
        end associate
    end function frame

    recursive subroutine table(d, w, t, b)
        !! A table: its columns, rows and cells, spanned cells covering
        !! those they span.
        class(document_t), intent(in) :: d
        type(writer_t), intent(inout) :: w
        integer, intent(in) :: t
        type(builder_t), intent(inout) :: b
        integer :: r, c, j, down
        character(len=:), allocatable :: style
        w%n_tables = w%n_tables + 1
        associate (x => d%tables(t))
            call b%add('<table:table table:name="Table' // itoa(w%n_tables) // '"')
            if (w%nested == 0 .and. allocated(w%master)) then
                if (len(w%master) > 0) call b%add(' table:style-name="' // auto_style(w, "table", "Ta", &
                    '<style:table-properties/>', master_attr(w)) // '"')
            end if
            call b%add('>')
            if (allocated(x%grid)) then
                do j = 1, size(x%grid)
                    style = auto_style(w, "table-column", "C", '<style:table-column-properties ' // &
                        'style:column-width="' // pt(x%grid(j)) // '"/>')
                    call b%add('<table:table-column table:style-name="' // style // '"/>')
                end do
            end if
            do r = 1, size(x%rows)
                if (x%rows(r)%height > 0) then
                    style = auto_style(w, "table-row", "R", '<style:table-row-properties style:' // &
                        trim(merge("row-height    ", "min-row-height", x%rows(r)%exact)) // '="' // &
                        pt(x%rows(r)%height) // '"/>')
                    call b%add('<table:table-row table:style-name="' // style // '">')
                else
                    call b%add('<table:table-row>')
                end if
                do c = 1, size(x%rows(r)%cells)
                    associate (cell => x%rows(r)%cells(c))
                        if (cell%vmerge == VMERGE_CONTINUE) then
                            call b%add(repeat('<table:covered-table-cell/>', max(1, cell%span)))
                            cycle
                        end if
                        style = auto_style(w, "table-cell", "Ce", '<style:table-cell-properties' // &
                            cell_props(cell%tc) // '/>')
                        call b%add('<table:table-cell table:style-name="' // style // '" office:value-type="string"')
                        if (cell%span > 1) call b%add(' table:number-columns-spanned="' // itoa(cell%span) // '"')
                        if (cell%vmerge == VMERGE_RESTART) then
                            down = rows_below(x, r, cell%col)
                            if (down > 1) call b%add(' table:number-rows-spanned="' // itoa(down) // '"')
                        end if
                        call b%add('>')
                        if (allocated(cell%blocks)) call blocks(d, w, cell%blocks, b)
                        call b%add('</table:table-cell>')
                        if (cell%span > 1) call b%add(repeat('<table:covered-table-cell/>', cell%span - 1))
                    end associate
                end do
                call b%add('</table:table-row>')
            end do
            call b%add('</table:table>')
        end associate
    end subroutine table

    integer function rows_below(x, r, col) result(n)
        !! The rows a vertically merged cell spans from row r.
        type(table_t), intent(in) :: x
        integer, intent(in) :: r, col
        integer :: rr, c
        logical :: more
        n = 1
        do rr = r + 1, size(x%rows)
            more = .false.
            do c = 1, size(x%rows(rr)%cells)
                if (x%rows(rr)%cells(c)%col == col .and. x%rows(rr)%cells(c)%vmerge == VMERGE_CONTINUE) more = .true.
            end do
            if (.not. more) return
            n = n + 1
        end do
    end function rows_below

    ! --- properties ----------------------------------------------------------

    type(rprops_t) function mark_props(d, p) result(m)
        !! Paragraph p's mark for its style's text properties, without the
        !! font, size and language that some run of it leaves unset: a run
        !! cannot unset what its paragraph's style sets.
        class(document_t), intent(in) :: d
        integer, intent(in) :: p
        type(rprops_t) :: r
        integer :: j
        m = d%paras(p)%mark
        do j = d%paras(p)%first_run, d%paras(p)%first_run + d%paras(p)%n_runs - 1
            if (d%runs(j)%change == CHANGE_DELETE) cycle
            r = merge_r(d%default_rp, d%runs(j)%rp)
            if (len_trim(r%font) == 0) m%font = ""
            if (len_trim(r%font_ea) == 0) m%font_ea = ""
            if (len_trim(r%font_cs) == 0) m%font_cs = ""
            if (len_trim(r%lang) == 0) m%lang = ""
            if (r%size == UNSET) m%size = UNSET
        end do
    end function mark_props

    function text_props(r) result(a)
        !! Every run property the model resolves, so nothing is inherited.
        type(rprops_t), intent(in) :: r
        character(len=:), allocatable :: a
        a = three("font-weight", trim(merge("bold  ", "normal", on(r%bold)))) // &
            three("font-style", trim(merge("italic", "normal", on(r%italic)))) // &
            ' style:text-underline-style="' // trim(merge("solid", "none ", on(r%underline))) // '"' // &
            ' style:text-line-through-style="' // trim(merge("solid", "none ", on(r%strike))) // '"' // &
            ' fo:font-variant="' // trim(merge("small-caps", "normal    ", on(r%small_caps))) // '"' // &
            ' fo:text-transform="' // trim(merge("uppercase", "none     ", on(r%caps))) // '"'
        if (r%size /= UNSET .and. r%size > 0) a = a // three("font-size", pt(10 * r%size))
        if (len_trim(r%font) > 0) a = a // ' fo:font-family="' // xml_escape(trim(r%font), attribute=.true.) // '"'
        if (r%color == UNSET .or. r%color < 0) then
            a = a // ' style:use-window-font-color="true"'
        else
            a = a // ' fo:color="' // hex(r%color) // '"'
        end if
        if (r%highlight /= UNSET .and. r%highlight >= 0) then
            a = a // ' fo:background-color="' // hex(r%highlight) // '"'
        else if (r%shade /= UNSET .and. r%shade >= 0) then
            a = a // ' fo:background-color="' // hex(r%shade) // '"'
        else
            ! none, also where the paragraph's mark has one
            a = a // ' fo:background-color="transparent"'
        end if
        select case (r%valign)
        case (VALIGN_SUPER)
            a = a // ' style:text-position="super 58%"'
        case (VALIGN_SUB)
            a = a // ' style:text-position="sub 58%"'
        case default
            a = a // ' style:text-position="0% 100%"'
        end select
        a = a // ' text:display="' // trim(merge("none", "true", on(r%vanish))) // '"'
        if (len_trim(r%font_ea) > 0) a = a // ' style:font-family-asian="' // &
            xml_escape(trim(r%font_ea), attribute=.true.) // '"'
        if (len_trim(r%font_cs) > 0) a = a // ' style:font-family-complex="' // &
            xml_escape(trim(r%font_cs), attribute=.true.) // '"'
        if (r%spacing /= UNSET .and. r%spacing /= 0) then
            a = a // ' fo:letter-spacing="' // pt(r%spacing) // '"'
        else
            a = a // ' fo:letter-spacing="normal"'
        end if
        a = a // ' style:text-scale="' // itoa(merge(r%scale, 100, r%scale /= UNSET .and. r%scale > 0)) // '%"'
        a = a // ' style:letter-kerning="' // trim(merge("true ", "false", r%kern /= UNSET .and. r%kern > 0)) // '"'
        if (len_trim(r%lang) > 0) then
            if (index(r%lang, "-") > 1) then
                a = a // ' fo:language="' // r%lang(:index(r%lang, "-") - 1) // '" fo:country="' // &
                    trim(r%lang(index(r%lang, "-") + 1:)) // '"'
            else
                a = a // ' fo:language="' // trim(r%lang) // '"'
            end if
        end if
    end function text_props

    function para_props(p) result(a)
        type(pprops_t), intent(in) :: p
        character(len=:), allocatable :: a
        integer :: e
        a = ' fo:margin-left="' // pt(set(p%ind_left)) // '" fo:margin-right="' // pt(set(p%ind_right)) // &
            '" fo:text-indent="' // pt(set(p%ind_first)) // '" fo:margin-top="' // pt(set(p%space_before)) // &
            '" fo:margin-bottom="' // pt(set(p%space_after)) // '"'
        select case (p%align)
        case (ALIGN_CENTER); a = a // ' fo:text-align="center"'
        case (ALIGN_RIGHT); a = a // ' fo:text-align="end"'
        case (ALIGN_BOTH); a = a // ' fo:text-align="justify"'
        case default; a = a // ' fo:text-align="start"'
        end select
        if (p%line /= UNSET) then
            select case (p%line_rule)
            case (LINE_EXACT)
                a = a // ' fo:line-height="' // pt(p%line) // '"'
            case (LINE_AT_LEAST)
                a = a // ' style:line-height-at-least="' // pt(p%line) // '"'
            case default
                a = a // ' fo:line-height="' // num(100.0 * p%line / 240.0) // '%"'
            end select
        end if
        if (on(p%keep_next)) a = a // ' fo:keep-with-next="always"'
        if (on(p%keep_lines)) a = a // ' fo:keep-together="always"'
        if (on(p%page_break_before)) then
            a = a // ' fo:break-before="page"'
        else if (on(p%column_break_before)) then
            a = a // ' fo:break-before="column"'
        end if
        do e = 1, 4
            if (p%border(e)%style /= UNSET .and. p%border(e)%style /= BORDER_NONE) &
                a = a // edge(SIDE(e), p%border(e))
        end do
    end function para_props

    function tab_stops(p) result(a)
        !! The paragraph's own stops; clearing ones have no OpenDocument form.
        type(pprops_t), intent(in) :: p
        character(len=:), allocatable :: a
        integer :: t
        a = ""
        do t = 1, p%n_tabs
            if (p%tab_kind(t) == TAB_CLEAR .or. p%tab_kind(t) == TAB_BAR) cycle
            a = a // '<style:tab-stop style:position="' // pt(p%tab_pos(t)) // '"'
            select case (p%tab_kind(t))
            case (TAB_CENTER); a = a // ' style:type="center"'
            case (TAB_RIGHT); a = a // ' style:type="right"'
            case (TAB_DECIMAL); a = a // ' style:type="char" style:char="."'
            end select
            if (p%tab_leader(t) > 0) a = a // ' style:leader-style="solid" style:leader-text="' // &
                xml_escape(achar(p%tab_leader(t)), attribute=.true.) // '"'
            a = a // '/>'
        end do
        if (len(a) > 0) a = '<style:tab-stops>' // a // '</style:tab-stops>'
    end function tab_stops

    function edge(name, e) result(a)
        character(*), intent(in) :: name
        type(border_t), intent(in) :: e
        character(len=:), allocatable :: a, kind
        if (e%style == UNSET .or. e%style == BORDER_NONE) then
            a = ' fo:border-' // trim(name) // '="none"'
            return
        end if
        select case (e%style)
        case (BORDER_DOUBLE); kind = "double"
        case (BORDER_DOTTED); kind = "dotted"
        case (BORDER_DASHED); kind = "dashed"
        case default; kind = "solid"
        end select
        a = ' fo:border-' // trim(name) // '="' // num(e%size / 8.0) // 'pt ' // kind // ' ' // &
            hex(max(0, e%color)) // '"'
    end function edge

    function cell_props(tc) result(a)
        type(tcprops_t), intent(in) :: tc
        character(len=:), allocatable :: a
        integer :: e
        a = ""
        if (tc%fill /= UNSET .and. tc%fill >= 0) a = a // ' fo:background-color="' // hex(tc%fill) // '"'
        do e = 1, 4
            a = a // edge(SIDE(e), tc%edge(e))
        end do
        select case (tc%valign)
        case (CELL_CENTER); a = a // ' style:vertical-align="middle"'
        case (CELL_BOTTOM); a = a // ' style:vertical-align="bottom"'
        case (CELL_TOP); a = a // ' style:vertical-align="top"'
        end select
        do e = 1, 4
            if (tc%margin(e) /= UNSET) a = a // ' fo:padding-' // trim(SIDE(e)) // '="' // pt(tc%margin(e)) // '"'
        end do
    end function cell_props

    function level_style(d, p, l) result(level)
        !! List level l (from 0) labelling as paragraph p is labelled: its
        !! bullet, or its number's format with the text around it (a label
        !! "1.4" is the number 4 after the text "1.").
        class(document_t), intent(in) :: d
        integer, intent(in) :: p, l
        character(len=:), allocatable :: level, fmt, before, after
        integer :: lo, hi, v
        call parse_label(d%paras(p)%label, fmt, lo, hi, v)
        if (len(fmt) > 0) then
            before = d%paras(p)%label(:lo - 1)
            after = d%paras(p)%label(hi + 1:)
            level = '<text:list-level-style-number text:level="' // itoa(l + 1) // '" style:num-format="' // fmt // '"' // &
                ' style:num-prefix="' // xml_escape(before, attribute=.true.) // '" style:num-suffix="' // &
                xml_escape(after, attribute=.true.) // '">'
        else
            level = '<text:list-level-style-bullet text:level="' // itoa(l + 1) // '" text:bullet-char="' // &
                xml_escape(first_char(d%paras(p)%label), attribute=.true.) // '">'
        end if
        level = level // '<style:list-level-properties text:list-level-position-and-space-mode="label-alignment">' // &
            '<style:list-level-label-alignment text:label-followed-by="' // followed(d%paras(p)%label_suffix) // &
            '" fo:text-indent="' // pt(set(d%paras(p)%pp%ind_first)) // '" fo:margin-left="' // &
            pt(set(d%paras(p)%pp%ind_left)) // '"/></style:list-level-properties>'
        if (len(fmt) > 0) then
            level = level // '</text:list-level-style-number>'
        else
            level = level // '</text:list-level-style-bullet>'
        end if
    end function level_style

    subroutine parse_label(label, fmt, lo, hi, v)
        !! A numbered label's number: its format ("1", "a", "A", "i", "I",
        !! "" for a bullet), its bytes lo..hi and its value. The number is the
        !! last run of digits; else one letter or a Roman numeral between
        !! marks ("(a)", "A-", "iv."). A lone letter ("o") is a bullet.
        character(*), intent(in) :: label
        character(len=:), allocatable, intent(out) :: fmt
        integer, intent(out) :: lo, hi, v
        integer :: ios
        fmt = ""
        lo = 0
        hi = 0
        v = 0
        hi = scan(label, "0123456789", back=.true.)
        if (hi > 0) then
            lo = hi
            do while (lo > 1)
                if (scan(label(lo - 1:lo - 1), "0123456789") == 0) exit
                lo = lo - 1
            end do
            read (label(lo:hi), *, iostat=ios) v
            if (ios == 0) fmt = "1"
            return
        end if
        ! letters between marks: "(a)", "A-", "iv."
        lo = scan(label, "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ")
        if (lo == 0 .or. len(label) < 2) return
        hi = lo + verify(label(lo:), "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ") - 2
        if (hi < lo) hi = len(label)
        if (scan(label(hi + 1:), "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789") > 0) then
            lo = 0
            hi = 0
            return
        end if
        if (verify(label(lo:hi), "ivxlcdm") == 0 .and. (hi > lo .or. scan(label(lo:lo), "ivx") > 0)) then
            fmt = "i"
            v = roman_value(label(lo:hi))
        else if (verify(label(lo:hi), "IVXLCDM") == 0 .and. (hi > lo .or. scan(label(lo:lo), "IVX") > 0)) then
            fmt = "I"
            v = roman_value(label(lo:hi))
        else if (hi == lo .and. scan(label(lo:lo), "abcdefghijklmnopqrstuvwxyz") > 0) then
            fmt = "a"
            v = iachar(label(lo:lo)) - iachar("a") + 1
        else if (hi == lo) then
            fmt = "A"
            v = iachar(label(lo:lo)) - iachar("A") + 1
        else
            lo = 0
            hi = 0
        end if
    end subroutine parse_label

    integer function roman_value(s) result(v)
        character(*), intent(in) :: s
        integer :: k, a, b
        v = 0
        do k = 1, len(s)
            a = digit(s(k:k))
            b = 0
            if (k < len(s)) b = digit(s(k + 1:k + 1))
            if (a < b) then
                v = v - a
            else
                v = v + a
            end if
        end do
    contains
        integer function digit(c)
            character, intent(in) :: c
            select case (c)
            case ("i", "I"); digit = 1
            case ("v", "V"); digit = 5
            case ("x", "X"); digit = 10
            case ("l", "L"); digit = 50
            case ("c", "C"); digit = 100
            case ("d", "D"); digit = 500
            case ("m", "M"); digit = 1000
            case default; digit = 0
            end select
        end function digit
    end function roman_value

    function start_value(label) result(s)
        !! The list item's own number, as its start value.
        character(*), intent(in) :: label
        character(len=:), allocatable :: s, fmt
        integer :: lo, hi, v
        call parse_label(label, fmt, lo, hi, v)
        s = ""
        if (len(fmt) > 0) s = ' text:start-value="' // itoa(v) // '"'
    end function start_value

    function first_char(s) result(c)
        !! The first UTF-8 character of s.
        character(*), intent(in) :: s
        character(len=:), allocatable :: c
        integer :: n
        n = 1
        if (len(s) == 0) then
            c = ""
            return
        end if
        if (iachar(s(1:1)) >= 240) then
            n = 4
        else if (iachar(s(1:1)) >= 224) then
            n = 3
        else if (iachar(s(1:1)) >= 192) then
            n = 2
        end if
        c = s(1:min(n, len(s)))
    end function first_char

    function followed(suffix) result(s)
        character(*), intent(in) :: suffix
        character(len=:), allocatable :: s
        select case (trim(suffix))
        case ("space"); s = "space"
        case ("nothing"); s = "nothing"
        case default; s = "listtab"
        end select
    end function followed

    ! --- styles and the page -------------------------------------------------

    function auto_style(w, family, prefix, children, attrs) result(name)
        !! The automatic style of this family with these children (and
        !! attributes), made once.
        type(writer_t), intent(inout) :: w
        character(*), intent(in) :: family, prefix, children
        character(*), intent(in), optional :: attrs
        character(len=:), allocatable :: name, key, more
        type(str_list_t), allocatable :: grown(:)
        integer :: k
        more = ""
        if (present(attrs)) more = attrs
        key = family // "|" // more // "|" // children
        do k = 1, w%auto%n
            if (w%auto%keys(k)%s == key) then
                name = w%auto%tag // prefix // itoa(k)
                return
            end if
        end do
        if (w%auto%n == size(w%auto%keys)) then
            allocate (grown(2 * w%auto%n))
            grown(1:w%auto%n) = w%auto%keys(1:w%auto%n)
            call move_alloc(grown, w%auto%keys)
        end if
        w%auto%n = w%auto%n + 1
        w%auto%keys(w%auto%n)%s = key
        name = w%auto%tag // prefix // itoa(w%auto%n)
        if (family == "list") then
            w%auto%xml = w%auto%xml // '<text:list-style style:name="' // name // '">' // children // &
                '</text:list-style>'
        else
            w%auto%xml = w%auto%xml // '<style:style style:name="' // name // '" style:family="' // family // &
                '"' // more // '>' // children // '</style:style>'
        end if
    end function auto_style

    function defaults(d) result(s)
        !! The default paragraph style: the document's defaults.
        class(document_t), intent(in) :: d
        character(len=:), allocatable :: s
        s = '<style:default-style style:family="paragraph"><style:paragraph-properties' // &
            ' style:tab-stop-distance="' // pt(d%default_tab) // '"/><style:text-properties' // &
            text_props(d%default_rp) // '/></style:default-style>' // &
            '<style:style style:name="Standard" style:family="paragraph"/>' // &
            mark_style(d, .false.) // mark_style(d, .true.) // &
            '<text:notes-configuration text:note-class="footnote" style:num-format="' // &
            odf_format(d%footnote_format) // '" text:start-value="0" text:footnotes-position="page" ' // &
            'text:start-numbering-at="document"' // mark_ref(d, .false.) // '/>' // &
            '<text:notes-configuration text:note-class="endnote" ' // &
            'style:num-format="' // odf_format(d%endnote_format) // '" text:start-value="0"' // &
            mark_ref(d, .true.) // '/>'
    end function defaults

    integer function first_mark(d, endnote) result(m)
        !! The own number mark of the first footnote (or endnote) that has
        !! one, or 0: its formatting stands for all of its class.
        class(document_t), intent(in) :: d
        logical, intent(in) :: endnote
        integer :: r, n
        m = 0
        do r = 1, d%n_runs
            n = d%runs(r)%note
            if (n <= 0 .or. n > d%n_notes) cycle
            if (d%notes(n)%endnote .neqv. endnote) cycle
            if (.not. allocated(d%notes(n)%blocks) .or. .not. allocated(d%runs(r)%text)) cycle
            m = note_mark(d, n, d%runs(r)%text)
            if (m > 0) return
        end do
    end function first_mark

    function mark_style(d, endnote) result(s)
        class(document_t), intent(in) :: d
        logical, intent(in) :: endnote
        character(len=:), allocatable :: s, mark
        integer :: m, k
        s = ""
        m = first_mark(d, endnote)
        if (m == 0) return
        ! what the mark has other than its paragraph's mark, which the
        ! reader starts from in each note
        mark = text_props(merge_r(d%default_rp, d%runs(m)%rp))
        s = other_attrs(mark, text_props(merge_r(d%default_rp, mark_props(d, para_of(d, m)))))
        ! a country only with its language
        k = index(mark, ' fo:language="')
        if (index(s, " fo:country=") > 0 .and. index(s, " fo:language=") == 0 .and. k > 0) &
            s = s // mark(k:k + 13 + index(mark(k + 14:), '"'))
        s = '<style:style style:name="' // trim(merge("Endnote_20_Mark ", "Footnote_20_Mark", endnote)) // &
            '" style:family="text"><style:text-properties' // s // '/></style:style>'
    end function mark_style

    integer function para_of(d, r) result(p)
        class(document_t), intent(in) :: d
        integer, intent(in) :: r
        do p = 1, d%n_paras
            if (r >= d%paras(p)%first_run .and. r < d%paras(p)%first_run + d%paras(p)%n_runs) return
        end do
        p = 0
    end function para_of

    function other_attrs(a, b) result(s)
        !! The attributes ` name="value"` of a that b lacks.
        character(*), intent(in) :: a, b
        character(len=:), allocatable :: s
        integer :: k, q
        s = ""
        k = 1
        do while (k < len(a))
            q = index(a(k:), '="')
            if (q == 0) exit
            q = k + q + 1
            q = q + index(a(q:), '"') - 1
            if (index(b, a(k:q)) == 0) s = s // a(k:q)
            k = q + 1
        end do
    end function other_attrs

    function mark_ref(d, endnote) result(s)
        class(document_t), intent(in) :: d
        logical, intent(in) :: endnote
        character(len=:), allocatable :: s
        s = ""
        if (first_mark(d, endnote) > 0) s = ' text:citation-body-style-name="' // &
            trim(merge("Endnote_20_Mark ", "Footnote_20_Mark", endnote)) // '"'
    end function mark_ref

    function odf_format(word) result(f)
        !! A Word number format as ODF's.
        character(*), intent(in) :: word
        character(len=:), allocatable :: f
        select case (trim(word))
        case ("lowerRoman"); f = "i"
        case ("upperRoman"); f = "I"
        case ("lowerLetter"); f = "a"
        case ("upperLetter"); f = "A"
        case default; f = "1"
        end select
    end function odf_format

    function page_layouts(d) result(s)
        !! The page layouts of the sections that start a page.
        class(document_t), intent(in) :: d
        character(len=:), allocatable :: s
        type(section_t) :: sec
        integer :: k
        if (n_sections(d) == 0) then
            s = page_layout(d, sec, 1)
            return
        end if
        s = ""
        do k = 1, n_sections(d)
            if (page_start(d, k)) s = s // page_layout(d, d%sections(k), k)
        end do
    end function page_layouts

    function page_layout(d, sec, k) result(s)
        class(document_t), intent(in) :: d
        type(section_t), intent(in) :: sec
        integer, intent(in) :: k
        character(len=:), allocatable :: s, head, foot, columns
        integer :: top, bottom
        ! a header stands at the page's margin and takes the room down to the
        ! body as its least height, where Word measures both from the edge
        top = sec%top
        bottom = sec%bottom
        head = ""
        foot = ""
        if (any_header(d, sec, .true.)) then
            top = min(sec%header, sec%top - 1)
            head = '<style:header-style><style:header-footer-properties fo:min-height="' // pt(sec%top - top) // &
                '" fo:margin-bottom="0pt" style:dynamic-spacing="false"/></style:header-style>'
        end if
        if (any_header(d, sec, .false.)) then
            bottom = min(sec%footer, sec%bottom - 1)
            foot = '<style:footer-style><style:header-footer-properties fo:min-height="' // &
                pt(sec%bottom - bottom) // '" fo:margin-top="0pt" style:dynamic-spacing="false"/></style:footer-style>'
        end if
        columns = ""
        if (sec%columns > 1) columns = '<style:columns fo:column-count="' // itoa(sec%columns) // &
            '" fo:column-gap="' // pt(sec%column_space) // '"/>'
        s = '<style:page-layout style:name="pm' // itoa(k) // '"><style:page-layout-properties fo:page-width="' // &
            pt(sec%page_w) // '" fo:page-height="' // pt(sec%page_h) // '" fo:margin-top="' // pt(top) // &
            '" fo:margin-bottom="' // pt(bottom) // '" fo:margin-left="' // pt(sec%left) // &
            '" fo:margin-right="' // pt(sec%right) // '">' // columns // '</style:page-layout-properties>' // &
            head // foot // '</style:page-layout>'
    end function page_layout

    logical function has(list)
        integer, allocatable, intent(in) :: list(:)
        has = .false.
        if (allocated(list)) has = size(list) > 0
    end function has

    subroutine new_styles(a, tag)
        type(styles_t), intent(out) :: a
        character(*), intent(in) :: tag
        a%xml = ""
        a%tag = tag
        allocate (a%keys(16))
    end subroutine new_styles

    subroutine master_page(d, w, s, auto)
        !! The master pages of the sections that start a page, with their
        !! headers and footers (also the first page's and even pages' ones
        !! where they show), and the automatic styles they use (styles.xml's
        !! own).
        class(document_t), intent(in) :: d
        type(writer_t), intent(inout) :: w
        character(len=:), allocatable, intent(out) :: s, auto
        type(styles_t) :: content
        type(section_t) :: none
        integer :: k
        content = w%auto
        call new_styles(w%auto, "M")
        s = ""
        if (n_sections(d) == 0) then
            s = one(none, 1)
        else
            do k = 1, n_sections(d)
                if (page_start(d, k)) s = s // one(d%sections(k), k)
            end do
        end if
        auto = w%auto%xml
        w%auto = content
    contains
        function one(sec, k) result(x)
            type(section_t), intent(in) :: sec
            integer, intent(in) :: k
            character(len=:), allocatable :: x
            x = '<style:master-page style:name="' // master_name(k) // '" style:page-layout-name="pm' // itoa(k) // '">'
            if (any_header(d, sec, .true.)) then
                x = x // part("style:header", sec%header_blocks)
                if (d%even_odd) x = x // part("style:header-left", sec%even_header_blocks)
                if (sec%title_page) x = x // part("style:header-first", sec%first_header_blocks)
            end if
            if (any_header(d, sec, .false.)) then
                x = x // part("style:footer", sec%footer_blocks)
                if (d%even_odd) x = x // part("style:footer-left", sec%even_footer_blocks)
                if (sec%title_page) x = x // part("style:footer-first", sec%first_footer_blocks)
            end if
            x = x // '</style:master-page>'
        end function one

        function part(tag, list) result(x)
            character(*), intent(in) :: tag
            integer, allocatable, intent(in) :: list(:)
            character(len=:), allocatable :: x
            type(builder_t) :: b
            if (has(list)) call blocks(d, w, list, b)
            x = '<' // tag // '>' // b%str() // '</' // tag // '>'
        end function part
    end subroutine master_page

    logical function any_header(d, sec, header) result(yes)
        !! Whether a page of the section shows a header (or a footer).
        class(document_t), intent(in) :: d
        type(section_t), intent(in) :: sec
        logical, intent(in) :: header
        if (header) then
            yes = has(sec%header_blocks) .or. (d%even_odd .and. has(sec%even_header_blocks)) .or. &
                (sec%title_page .and. has(sec%first_header_blocks))
        else
            yes = has(sec%footer_blocks) .or. (d%even_odd .and. has(sec%even_footer_blocks)) .or. &
                (sec%title_page .and. has(sec%first_footer_blocks))
        end if
    end function any_header

    ! --- helpers -------------------------------------------------------------

    function three(name, v) result(a)
        character(*), intent(in) :: name, v
        character(len=:), allocatable :: a
        a = ' fo:' // name // '="' // v // '" style:' // name // '-asian="' // v // '" style:' // name // &
            '-complex="' // v // '"'
    end function three

    function setting(name, v) result(s)
        character(*), intent(in) :: name
        logical, intent(in) :: v
        character(len=:), allocatable :: s
        s = '<config:config-item config:name="' // name // '" config:type="boolean">' // &
            trim(merge("true ", "false", v)) // '</config:config-item>'
    end function setting

    function entry(path, media) result(s)
        character(*), intent(in) :: path, media
        character(len=:), allocatable :: s
        s = '<manifest:file-entry manifest:full-path="' // path // '" manifest:media-type="' // media // '"/>'
    end function entry

    logical function on(v)
        integer, intent(in) :: v
        on = v /= UNSET .and. v > 0
    end function on

    integer function set(v)
        integer, intent(in) :: v
        set = v
        if (v == UNSET) set = 0
    end function set

    function pt(twips) result(s)
        !! Twips as points, exactly: twips are twentieths of a point.
        integer, intent(in) :: twips
        character(len=:), allocatable :: s
        s = num(twips / 20.0) // "pt"
    end function pt

    function num(v) result(s)
        real, intent(in) :: v
        character(len=:), allocatable :: s
        character(len=32) :: buf
        write (buf, '(f0.2)') v
        s = trim(buf)
        if (s(len(s) - 2:) == ".00") s = s(:len(s) - 3)
        if (len(s) == 0 .or. s == "-") then
            s = "0"
        else if (s(1:1) == ".") then
            s = "0" // s
        else if (len(s) > 1) then
            if (s(1:2) == "-.") s = "-0" // s(2:)
        end if
    end function num

    function hex(c) result(s)
        integer, intent(in) :: c
        character(len=7) :: s
        write (s, '("#",z6.6)') c
    end function hex

    function itoa(i) result(s)
        integer, intent(in) :: i
        character(len=:), allocatable :: s
        character(len=16) :: buf
        write (buf, '(i0)') i
        s = trim(buf)
    end function itoa

end module fortodf_write
