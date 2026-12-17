program test_fortodf
    !! An OpenDocument text built in memory read into the common model:
    !! styles through their parents and the default style, a heading, a
    !! bulleted list with its label and indents, spaces collapsed and kept,
    !! a table with a spanned cell, a footnote and the page layout.
    use iso_fortran_env, only: int8
    use fortstd, only: status_t, str_to_bytes
    use fortzip, only: zip_writer_t, zip_add, zip_finish
    use fortdoc
    use fortodf
    implicit none
    character(*), parameter :: NS = 'xmlns:office="urn:oasis:names:tc:opendocument:xmlns:office:1.0" ' // &
        'xmlns:style="urn:oasis:names:tc:opendocument:xmlns:style:1.0" ' // &
        'xmlns:text="urn:oasis:names:tc:opendocument:xmlns:text:1.0" ' // &
        'xmlns:table="urn:oasis:names:tc:opendocument:xmlns:table:1.0" ' // &
        'xmlns:fo="urn:oasis:names:tc:opendocument:xmlns:xsl-fo-compatible:1.0" ' // &
        'xmlns:svg="urn:oasis:names:tc:opendocument:xmlns:svg-compatible:1.0"'
    type(zip_writer_t) :: z
    integer(int8), allocatable :: bytes(:)
    type(odt_t) :: d
    type(status_t) :: st
    integer :: failures = 0, p, t
    call zip_add(z, "mimetype", str_to_bytes("application/vnd.oasis.opendocument.text"), 0)
    call zip_add(z, "styles.xml", str_to_bytes('<office:document-styles ' // NS // '>' // &
        '<office:font-face-decls><style:font-face style:name="Lib" svg:font-family="''Liberation Sans''"/>' // &
        '</office:font-face-decls><office:styles><style:default-style style:family="paragraph">' // &
        '<style:paragraph-properties style:tab-stop-distance="1.25cm"/><style:text-properties ' // &
        'style:font-name="Lib" fo:font-size="12pt"/></style:default-style>' // &
        '<style:style style:name="Standard" style:family="paragraph"/>' // &
        '<style:style style:name="Heading" style:family="paragraph" style:parent-style-name="Standard">' // &
        '<style:paragraph-properties fo:margin-top="0.423cm" fo:margin-bottom="0.212cm"/>' // &
        '<style:text-properties fo:font-size="140%" fo:font-weight="bold"/></style:style>' // &
        '<text:list-style style:name="L1"><text:list-level-style-bullet text:level="1" ' // &
        'text:bullet-char="' // achar(226) // achar(128) // achar(162) // '"><style:list-level-properties ' // &
        'text:list-level-position-and-space-mode="label-alignment"><style:list-level-label-alignment ' // &
        'text:label-followed-by="listtab" fo:text-indent="-0.635cm" fo:margin-left="1.27cm"/>' // &
        '</style:list-level-properties></text:list-level-style-bullet></text:list-style></office:styles>' // &
        '<office:automatic-styles><style:page-layout style:name="pm1"><style:page-layout-properties ' // &
        'fo:page-width="21cm" fo:page-height="29.7cm" fo:margin-top="2cm" fo:margin-bottom="2cm" ' // &
        'fo:margin-left="2cm" fo:margin-right="2cm"/></style:page-layout></office:automatic-styles>' // &
        '<office:master-styles><style:master-page style:name="Standard" style:page-layout-name="pm1"/>' // &
        '</office:master-styles></office:document-styles>'))
    call zip_add(z, "content.xml", str_to_bytes('<office:document-content ' // NS // '>' // &
        '<office:automatic-styles><style:style style:name="T1" style:family="text"><style:text-properties ' // &
        'fo:font-style="italic"/></style:style></office:automatic-styles><office:body><office:text>' // &
        '<text:h text:style-name="Heading" text:outline-level="1">Title</text:h>' // &
        '<text:p text:style-name="Standard">a  <text:span text:style-name="T1">b</text:span>' // &
        '<text:s text:c="2"/>c<text:note text:note-class="footnote"><text:note-citation>1</text:note-citation>' // &
        '<text:note-body><text:p>note</text:p></text:note-body></text:note></text:p>' // &
        '<text:list text:style-name="L1"><text:list-item><text:p>item</text:p></text:list-item></text:list>' // &
        '<table:table><table:table-column table:number-columns-repeated="2"/><table:table-row>' // &
        '<table:table-cell table:number-columns-spanned="2"><text:p>wide</text:p></table:table-cell>' // &
        '<table:covered-table-cell/></table:table-row></table:table>' // &
        '</office:text></office:body></office:document-content>'))
    call zip_finish(z, bytes)
    call odt_open(bytes, d, st)
    call check(st%ok(), "the document opens")
    if (.not. st%ok()) error stop 1
    call check(size(d%body) == 4, "a heading, a paragraph, a list item and a table")
    p = d%blocks(d%body(1))%index
    call check(d%paras(p)%level == 0 .and. d%paras(p)%pp%space_before == 240 .and. &
        d%runs(d%paras(p)%first_run)%rp%size == 34 .and. d%runs(d%paras(p)%first_run)%rp%bold == 1 .and. &
        trim(d%runs(d%paras(p)%first_run)%rp%font) == "Liberation Sans", &
        "a heading: its style over its parent's and the default style")
    p = d%blocks(d%body(2))%index
    call check(d%paras(p)%n_runs == 5 .and. d%runs(d%paras(p)%first_run)%text == "a " .and. &
        d%runs(d%paras(p)%first_run + 1)%rp%italic == 1 .and. d%runs(d%paras(p)%first_run + 2)%text == "  ", &
        "spaces collapse, text:s keeps them, a span's style")
    call check(d%n_notes == 1 .and. d%runs(d%paras(p)%first_run + 4)%note == 1, "a footnote")
    p = d%blocks(d%body(3))%index
    call check(d%paras(p)%label == achar(226) // achar(128) // achar(162) .and. d%paras(p)%pp%ind_left == 720 &
        .and. d%paras(p)%pp%ind_first == -360, "a bullet with its level's indents")
    t = d%blocks(d%body(4))%index
    call check(size(d%tables(t)%grid) == 2 .and. d%tables(t)%rows(1)%cells(1)%span == 2 .and. &
        size(d%tables(t)%rows(1)%cells) == 1, "a cell spanning two columns")
    call check(d%sections(1)%page_w == 11906 .and. d%sections(1)%left == 1134 .and. d%default_tab == 709, &
        "the page layout and the default tab stop")
    call check(.not. d%para_space_max, "LibreOffice adds the spaces between paragraphs")
    if (failures > 0) error stop 1
    print '(a)', "fortodf: all checks passed"
contains
    subroutine check(ok, what)
        logical, intent(in) :: ok
        character(*), intent(in) :: what
        if (ok) return
        failures = failures + 1
        print '(a)', "FAIL: " // what
    end subroutine check
end program test_fortodf
