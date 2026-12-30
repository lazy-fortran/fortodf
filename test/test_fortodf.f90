program test_fortodf
    !! An OpenDocument text built in memory read into the common model:
    !! styles through their parents and the default style, a heading, a
    !! bulleted list with its label and indents, spaces collapsed and kept,
    !! a table with a spanned cell, a footnote and the page layout.
    use iso_fortran_env, only: int8, int64
    use fortstd, only: status_t, str_to_bytes, read_file
    use fortzip, only: zip_writer_t, zip_add, zip_finish
    use fortdoc
    use fortodf
    use fortmath_tex, only: latex_math_parse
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
    call zip_add(z, "META-INF/manifest.xml", str_to_bytes('<manifest:manifest xmlns:manifest=' // &
        '"urn:oasis:names:tc:opendocument:xmlns:manifest:1.0" manifest:version="1.2"><manifest:file-entry ' // &
        'manifest:full-path="/" manifest:media-type="application/vnd.oasis.opendocument.text"/>' // &
        '<manifest:file-entry manifest:full-path="content.xml" manifest:media-type="text/xml"/>' // &
        '<manifest:file-entry manifest:full-path="styles.xml" manifest:media-type="text/xml"/>' // &
        '</manifest:manifest>'))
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
    call check_editing(bytes)
    call check_structure_editing(bytes)
    call check_writing(bytes)
    call check_inner_edits()
    call check_merged_cells()
    call check_symbol_and_display()
    call check_sheet()
    call check_presentation()
    call check_presentation_show()
    if (failures > 0) error stop 1
    print '(a)', "fortodf: all checks passed"
contains
    subroutine check_presentation_show()
        !! An Impress page pushed in from the right in half a second that
        !! goes on by itself after five seconds; on a click its box wipes
        !! in from the bottom, then, without a click, it flies in from the
        !! left in a second.
        type(zip_writer_t) :: z
        type(odt_t) :: p
        character(*), parameter :: DP = 'xmlns:draw="urn:oasis:names:tc:opendocument:xmlns:drawing:1.0" ' // &
            'xmlns:presentation="urn:oasis:names:tc:opendocument:xmlns:presentation:1.0" ' // &
            'xmlns:smil="urn:oasis:names:tc:opendocument:xmlns:smil-compatible:1.0" ' // &
            'xmlns:anim="urn:oasis:names:tc:opendocument:xmlns:animation:1.0"'
        call zip_add(z, "mimetype", str_to_bytes("application/vnd.oasis.opendocument.presentation"), 0)
        call zip_add(z, "styles.xml", str_to_bytes('<office:document-styles ' // NS // ' ' // DP // '>' // &
            '<office:automatic-styles><style:page-layout style:name="PM1"><style:page-layout-properties ' // &
            'fo:page-width="28cm" fo:page-height="15.75cm"/></style:page-layout></office:automatic-styles>' // &
            '<office:master-styles><style:master-page style:name="Default" style:page-layout-name="PM1"/>' // &
            '</office:master-styles></office:document-styles>'))
        call zip_add(z, "content.xml", str_to_bytes('<office:document-content ' // NS // ' ' // DP // '>' // &
            '<office:automatic-styles><style:style style:name="dp1" style:family="drawing-page">' // &
            '<style:drawing-page-properties presentation:transition-type="automatic" presentation:duration=' // &
            '"PT00H00M05S" presentation:transition-speed="fast" smil:type="pushWipe" smil:subtype="fromRight"/>' // &
            '</style:style><style:style style:name="gr1" style:family="graphic"><style:graphic-properties ' // &
            'draw:fill="solid" draw:fill-color="#ff0000"/></style:style></office:automatic-styles><office:body>' // &
            '<office:presentation><draw:page draw:name="One" draw:style-name="dp1" draw:master-page-name=' // &
            '"Default"><draw:rect draw:style-name="gr1" xml:id="id1" ' // &
            'draw:id="id1" svg:x="2cm" svg:y="2cm" svg:width="4cm" svg:height="3cm"><office:event-listeners>' // &
            '<presentation:event-listener script:event-name="dom:click" presentation:action="show" ' // &
            'xlink:href="#One" xmlns:script="urn:oasis:names:tc:opendocument:xmlns:script:1.0" ' // &
            'xmlns:xlink="http://www.w3.org/1999/xlink"/></office:event-listeners></draw:rect><anim:par ' // &
            'presentation:node-type="timing-root"><anim:transitionFilter smil:dur="0.5s" smil:type="pushWipe" ' // &
            'smil:subtype="fromRight"/><anim:seq presentation:node-type="main-sequence"><anim:par ' // &
            'smil:begin="next"><anim:par smil:begin="0s"><anim:par smil:begin="0s" presentation:node-type=' // &
            '"on-click" presentation:preset-class="entrance" presentation:preset-id="ooo-entrance-wipe">' // &
            '<anim:set smil:begin="0s" smil:dur="0.001s" smil:targetElement="id1" smil:attributeName=' // &
            '"visibility" smil:to="visible"/><anim:transitionFilter smil:dur="0.5s" smil:targetElement="id1" ' // &
            'smil:type="barWipe" smil:subtype="topToBottom" smil:direction="reverse"/></anim:par></anim:par>' // &
            '<anim:par smil:begin="0.5s"><anim:par smil:begin="0s" presentation:node-type="after-previous" ' // &
            'presentation:preset-class="entrance" presentation:preset-id="ooo-entrance-fly-in"><anim:animate ' // &
            'smil:dur="1s" smil:decelerate="1" smil:targetElement="id1" smil:attributeName="x" ' // &
            'smil:values="0-width/2;x" smil:keyTimes="0;1"/></anim:par></anim:par></anim:par></anim:seq>' // &
            '</anim:par></draw:page></office:presentation></office:body></office:document-content>'))
        call zip_finish(z, bytes)
        call odt_open(bytes, p, st)
        call check(st%ok(), "a presentation with effects opens")
        if (.not. st%ok()) return
        if (size(p%slides) /= 1) return
        associate (sl => p%slides(1))
            call check(sl%transition == "push" .and. sl%transition_dir == "l" .and. sl%transition_ms == 500 .and. &
                sl%advance_ms == 5000, "pushed in from the right in half a second, on after five seconds")
            call check(p%shapes(sl%shapes(1))%action == "slide:1", "a click on the box shows the page named One")
            call check(sl%steps == 1 .and. size(sl%effects) == 2, "one click of two effects")
            if (size(sl%effects) /= 2) return
            call check(sl%effects(1)%class == "entr" .and. sl%effects(1)%step == 1 .and. &
                sl%effects(1)%shape == sl%shapes(1) .and. size(sl%effects(1)%motions) == 2, "the wipe on the click")
            if (size(sl%effects(1)%motions) == 2) call check(sl%effects(1)%motions(2)%filter == "wipe(up)" .and. &
                sl%effects(1)%motions(2)%dur_ms == 500, "a wipe from the bottom in half a second")
            call check(sl%effects(2)%start_ms == 500 .and. size(sl%effects(2)%motions) == 1, &
                "the fly in after the wipe")
            if (size(sl%effects(2)%motions) == 1) call check(sl%effects(2)%motions(1)%attr == "ppt_x" .and. &
                sl%effects(2)%motions(1)%values(1) == "0-#ppt_w/2" .and. sl%effects(2)%motions(1)%values(2) == &
                "#ppt_x" .and. sl%effects(2)%motions(1)%dur_ms == 1000 .and. &
                abs(sl%effects(2)%motions(1)%decel - 1.0) < 1e-6, "from left of the page to its place")
        end associate
    end subroutine check_presentation_show

    subroutine check_presentation()
        !! An Impress file: a 28 by 15.75 cm page, a master with a blue band
        !! and a title placeholder, and a slide with a title in its 44 pt
        !! presentation style, a red ellipse with text, a picture and notes.
        type(zip_writer_t) :: z
        type(odt_t) :: p
        integer :: k, title, oval
        character(*), parameter :: DP = 'xmlns:draw="urn:oasis:names:tc:opendocument:xmlns:drawing:1.0" ' // &
            'xmlns:presentation="urn:oasis:names:tc:opendocument:xmlns:presentation:1.0" ' // &
            'xmlns:xlink="http://www.w3.org/1999/xlink"'
        call zip_add(z, "mimetype", str_to_bytes("application/vnd.oasis.opendocument.presentation"), 0)
        call zip_add(z, "styles.xml", str_to_bytes('<office:document-styles ' // NS // ' ' // DP // '>' // &
            '<office:styles><style:style style:name="Default-title" style:family="presentation">' // &
            '<style:text-properties fo:font-size="44pt"/></style:style><style:style style:name="band" ' // &
            'style:family="graphic"><style:graphic-properties draw:fill="solid" draw:fill-color="#0000ff" ' // &
            'draw:stroke="none"/></style:style></office:styles><office:automatic-styles><style:page-layout ' // &
            'style:name="PM0"><style:page-layout-properties fo:page-width="21cm" fo:page-height="29.7cm"/>' // &
            '</style:page-layout><style:page-layout ' // &
            'style:name="PM1"><style:page-layout-properties fo:page-width="28cm" fo:page-height="15.75cm"/>' // &
            '</style:page-layout></office:automatic-styles><office:master-styles><style:master-page ' // &
            'style:name="Default" style:page-layout-name="PM1"><draw:rect draw:style-name="band" svg:x="0cm" ' // &
            'svg:y="0cm" svg:width="28cm" svg:height="1cm"/><draw:frame presentation:class="title" ' // &
            'presentation:style-name="Default-title" svg:x="1cm" svg:y="1cm" svg:width="26cm" svg:height="3cm">' // &
            '<draw:text-box/></draw:frame></style:master-page></office:master-styles></office:document-styles>'))
        call zip_add(z, "content.xml", str_to_bytes('<office:document-content ' // NS // ' ' // DP // '>' // &
            '<office:automatic-styles><style:style style:name="gr1" style:family="graphic"><style:graphic-' // &
            'properties draw:fill="solid" draw:fill-color="#ff0000" draw:stroke="none" draw:textarea-vertical-' // &
            'align="middle"/></style:style></office:automatic-styles><office:body><office:presentation>' // &
            '<draw:page draw:name="One" draw:master-page-name="Default"><draw:frame presentation:class="title" ' // &
            'presentation:style-name="Default-title" svg:x="1cm" svg:y="1cm" svg:width="26cm" svg:height="3cm">' // &
            '<draw:text-box><text:p>Hello</text:p></draw:text-box></draw:frame><draw:custom-shape ' // &
            'draw:style-name="gr1" svg:x="2cm" svg:y="5cm" svg:width="4cm" svg:height="3cm"><text:p>Oval</text:p>' // &
            '<draw:enhanced-geometry draw:type="ellipse"/></draw:custom-shape><draw:frame svg:x="8cm" svg:y="5cm" ' // &
            'svg:width="4cm" svg:height="3cm"><draw:image xlink:href="Pictures/a.png"/></draw:frame>' // &
            '<presentation:notes><draw:frame presentation:class="notes" svg:x="1cm" svg:y="1cm" svg:width="10cm" ' // &
            'svg:height="5cm"><draw:text-box><text:p>Say it</text:p></draw:text-box></draw:frame>' // &
            '</presentation:notes></draw:page></office:presentation></office:body></office:document-content>'))
        call zip_finish(z, bytes)
        call odt_open(bytes, p, st)
        call check(st%ok(), "a presentation opens")
        if (.not. st%ok()) return
        call check(size(p%slides) == 1 .and. abs(p%slide_w - 28.0 / 2.54 * 914400) < 2000, "one slide of 28 cm, its master's page, not a handout's before it")
        if (size(p%slides) /= 1) return
        call check(size(p%slides(1)%shapes) == 4, "the master's band, the title, the oval and the picture")
        if (size(p%slides(1)%shapes) /= 4) return
        call check(p%shapes(p%slides(1)%shapes(1))%fill == int(z'0000FF'), "the master's blue band behind")
        title = p%slides(1)%shapes(2)
        oval = p%slides(1)%shapes(3)
        k = p%blocks(p%shapes(title)%blocks(1))%index
        call check(doc_para_text(p, k) == "Hello" .and. p%runs(p%paras(k)%first_run)%rp%size == 88, &
            "the title in its 44 pt style")
        call check(p%shapes(oval)%kind == SHAPE_ELLIPSE .and. p%shapes(oval)%fill == int(z'FF0000') .and. &
            p%shapes(oval)%anchor == ANCHOR_MIDDLE .and. size(p%shapes(oval)%blocks) == 1, "a red oval with its text")
        call check(p%shapes(p%slides(1)%shapes(4))%kind == SHAPE_PICTURE .and. &
            p%shapes(p%slides(1)%shapes(4))%image == "Pictures/a.png", "a picture")
        call check(size(p%slides(1)%notes) == 1, "the notes")
    end subroutine check_presentation

    subroutine check_sheet()
        !! A spreadsheet: a default cell style, a centred bold style, a column
        !! 3 cm wide repeated twice, a row repeated twice, a number with the
        !! text LibreOffice shows, a cell spanning two columns, empty rows
        !! repeated a million times, a print range and a header with the
        !! sheet name.
        type(zip_writer_t) :: z
        type(odt_t) :: b
        integer :: j
        call zip_add(z, "mimetype", str_to_bytes("application/vnd.oasis.opendocument.spreadsheet"), 0)
        call zip_add(z, "styles.xml", str_to_bytes('<office:document-styles ' // NS // '><office:styles>' // &
            '<style:style style:name="Default" style:family="table-cell"><style:text-properties ' // &
            'fo:font-family="Liberation Sans" fo:font-size="10pt"/></style:style></office:styles>' // &
            '<office:automatic-styles><style:page-layout style:name="pm1"><style:page-layout-properties ' // &
            'fo:page-width="21cm" fo:page-height="29.7cm" fo:margin-top="2cm" fo:margin-bottom="2cm" ' // &
            'fo:margin-left="2cm" fo:margin-right="2cm" style:print-page-order="ltr"/><style:header-style>' // &
            '<style:header-footer-properties fo:min-height="0.75cm" fo:margin-bottom="0.25cm"/>' // &
            '</style:header-style></style:page-layout></office:automatic-styles><office:master-styles>' // &
            '<style:master-page style:name="Default" style:page-layout-name="pm1"><style:header>' // &
            '<style:region-center><text:p>A&amp;<text:sheet-name>???</text:sheet-name></text:p>' // &
            '</style:region-center></style:header></style:master-page></office:master-styles>' // &
            '</office:document-styles>'))
        call zip_add(z, "content.xml", str_to_bytes('<office:document-content ' // NS // '>' // &
            '<office:automatic-styles><style:style style:name="co1" style:family="table-column">' // &
            '<style:table-column-properties style:column-width="3cm"/></style:style>' // &
            '<style:style style:name="ro1" style:family="table-row"><style:table-row-properties ' // &
            'style:row-height="1cm"/></style:style><style:style style:name="ce1" style:family="table-cell" ' // &
            'style:parent-style-name="Default"><style:table-cell-properties style:text-align-source="fix"/>' // &
            '<style:paragraph-properties fo:text-align="center"/><style:text-properties fo:font-weight="bold"/>' // &
            '</style:style></office:automatic-styles><office:body><office:spreadsheet>' // &
            '<table:table table:name="One" table:print-ranges="One.A1:One.$C$3">' // &
            '<table:table-column table:style-name="co1" table:number-columns-repeated="2"/>' // &
            '<table:table-column table:number-columns-repeated="1022"/>' // &
            '<table:table-row table:style-name="ro1" table:number-rows-repeated="2">' // &
            '<table:table-cell office:value-type="string" table:style-name="ce1"><text:p>a  b</text:p>' // &
            '</table:table-cell><table:table-cell office:value-type="float" office:value="1.5">' // &
            '<text:p>1,50</text:p></table:table-cell></table:table-row><table:table-row>' // &
            '<table:table-cell table:number-columns-spanned="2" office:value-type="string"><text:p>wide' // &
            '</text:p></table:table-cell><table:covered-table-cell/><table:table-cell><draw:frame ' // &
            'svg:x="1cm" svg:y="0cm" svg:width="8cm" svg:height="5cm" xmlns:draw="urn:oasis:names:tc:' // &
            'opendocument:xmlns:drawing:1.0" xmlns:xlink="http://www.w3.org/1999/xlink"><draw:object ' // &
            'xlink:href="./Object 1"/></draw:frame></table:table-cell></table:table-row>' // &
            '<table:table-row table:number-rows-repeated="1048573"><table:table-cell ' // &
            'table:number-columns-repeated="1024"/></table:table-row></table:table>' // &
            '</office:spreadsheet></office:body></office:document-content>'))
        call zip_add(z, "Object 1/content.xml", str_to_bytes('<office:document-content ' // NS // &
            ' xmlns:chart="urn:oasis:names:tc:opendocument:xmlns:chart:1.0" xmlns:draw="urn:oasis:names:tc:' // &
            'opendocument:xmlns:drawing:1.0"><office:automatic-styles><style:style style:name="ch3" ' // &
            'style:family="chart"><style:chart-properties chart:vertical="true" chart:stacked="true"/></style:style>' // &
            '<style:style style:name="ch7" style:family="chart"><style:graphic-properties draw:fill-color="#ff0000"/>' // &
            '</style:style></office:automatic-styles><office:body><office:chart><chart:chart chart:class=' // &
            '"chart:bar"><chart:title><text:p>Scores</text:p></chart:title><chart:legend chart:legend-position=' // &
            '"bottom"/><chart:plot-area chart:style-name="ch3"><chart:axis chart:dimension="x"/><chart:axis ' // &
            'chart:dimension="y"><chart:grid chart:class="major"/></chart:axis><chart:series chart:style-name=' // &
            '"ch7"/></chart:plot-area><table:table table:name="local-table"><table:table-header-rows><table:table-row>' // &
            '<table:table-cell/><table:table-cell office:value-type="string"><text:p>Average</text:p>' // &
            '</table:table-cell></table:table-row></table:table-header-rows><table:table-rows><table:table-row>' // &
            '<table:table-cell office:value-type="string"><text:p>Andy</text:p></table:table-cell><table:table-cell ' // &
            'office:value-type="float" office:value="10"/></table:table-row><table:table-row><table:table-cell ' // &
            'office:value-type="string"><text:p>Bruce</text:p></table:table-cell><table:table-cell office:value-type=' // &
            '"float" office:value="20"/></table:table-row></table:table-rows></table:table></chart:chart>' // &
            '</office:chart></office:body></office:document-content>'))
        call zip_finish(z, bytes)
        call odt_open(bytes, b, st)
        call check(st%ok(), "the spreadsheet opens")
        if (.not. st%ok()) return
        call check(size(b%sheets) == 1, "one sheet")
        if (size(b%sheets) /= 1) return
        associate (s => b%sheets(1))
            call check(s%name == "One" .and. s%n_cells == 5, "the sheet's name and its five cells")
            call check(size(s%col_width) == 2 .and. abs(s%col_width(1) - 85.04) < 0.05 .and. &
                size(s%row_height) == 3 .and. abs(s%row_height(2) - 28.35) < 0.05, &
                "column widths and row heights to the used range")
            j = s%cells(1)%style
            call check(s%cells(1)%text == "a b" .and. b%cell_styles(j)%h_align == HALIGN_CENTER .and. &
                b%cell_styles(j)%font%bold == 1 .and. b%cell_styles(j)%font%size == 20, &
                "a string in its style over the default cell style")
            call check(s%cells(2)%kind == CELL_NUMBER .and. s%cells(2)%value == 1.5d0 .and. &
                s%cells(2)%text == "1,50" .and. b%cell_styles(s%cells(2)%style)%h_align == HALIGN_GENERAL, &
                "a number with its shown text")
            call check(size(s%merges, 2) == 1 .and. all(s%merges(:, 1) == [3, 1, 3, 2]), "a spanned cell")
            call check(all(s%area == [1, 1, 3, 3]), "the print range")
            call check(s%header == "&CA&&&A" .and. s%across .and. abs(s%margins(5) - 56.69) < 0.05 .and. &
                abs(s%margins(3) - 77.95) < 0.05, "the header, its room and the page order")
            ! the chart in C3: 2 columns of 3 cm and 1 cm in, 2 rows of 1 cm down
            call check(size(s%shapes) == 1, "a chart frame in a cell")
            if (size(s%shapes) == 1) then
                associate (sh => b%shapes(s%shapes(1)))
                    call check(sh%kind == SHAPE_CHART .and. sh%image == "Object 1/content.xml" .and. &
                        abs(sh%x - 7.0 / 2.54 * 72 * 12700) < 3000 .and. abs(sh%y - 2.0 / 2.54 * 72 * 12700) < 3000 &
                        .and. abs(sh%cx - 8.0 / 2.54 * 72 * 12700) < 3000, "the chart's frame from its cell")
                    associate (c => b%charts(sh%chart))
                        call check(c%kind == CHART_BAR .and. c%grouping == GROUP_STACKED .and. c%title == "Scores" &
                            .and. c%legend == LEGEND_BOTTOM .and. c%val_axis%gridlines, "the chart's type and parts")
                        call check(size(c%series) == 1 .and. size(c%categories) == 2, "a series over two categories")
                        if (size(c%series) == 1 .and. size(c%categories) == 2) call check(c%series(1)%name == &
                            "Average" .and. c%series(1)%values(2) == 20d0 .and. c%categories(1)%s == "Andy" .and. &
                            c%series(1)%fill == int(z'FF0000'), "the chart's own table and colours")
                    end associate
                end associate
            end if
        end associate
        ! edits: the second of two repeated rows split out and set, a cell
        ! past a run of empty rows, a formula; saved and read back
        call ods_set_cell(b, 1, 2, 2, "7", st)
        call check(st%ok(), "a cell in a repeated row set")
        call ods_set_cell(b, 1, 5, 3, "x < y", st)
        call ods_set_cell(b, 1, 1, 4, "=SUM(B1:B2)", st)
        associate (s => b%sheets(1))
            call check(cell_text(s, 1, 2) == "1,50" .and. cell_text(s, 2, 2) == "7" .and. &
                cell_text(s, 2, 1) == "a b", "the row split: its twin keeps 1,50, it holds 7 beside its old text")
            call check(cell_text(s, 5, 3) == "x < y", "a text below the old rows")
            call check(cell_formula(s, 1, 4) == "SUM(B1:B2)", "a formula, read back in the A1 style")
        end associate
        ! the formula's calculated result stored with it
        call ods_set_cell(b, 1, 1, 4, "=SUM(B1:B2)", st, CELL_NUMBER, 8.5d0, "")
        associate (s => b%sheets(1))
            call check(cell_formula(s, 1, 4) == "SUM(B1:B2)" .and. cell_text(s, 1, 4) == "8.5", &
                "a formula's result shown, the formula kept")
        end associate
        ! a row inserted above, then a column before A, then both deleted
        call ods_insert(b, 1, .true., 1, 1, st)
        call check(st%ok(), "a row inserted")
        associate (s => b%sheets(1))
            call check(cell_formula(s, 2, 4) == "SUM(B2:B3)" .and. cell_text(s, 6, 3) == "x < y", &
                "the cells and the formula's references a row down: " // cell_formula(s, 2, 4))
        end associate
        call ods_insert(b, 1, .false., 1, 1, st)
        associate (s => b%sheets(1))
            call check(cell_formula(s, 2, 5) == "SUM(C2:C3)" .and. cell_text(s, 6, 4) == "x < y", &
                "and a column right: " // cell_formula(s, 2, 5))
        end associate
        call ods_insert(b, 1, .false., 1, -1, st)
        call ods_insert(b, 1, .true., 1, -1, st)
        associate (s => b%sheets(1))
            call check(cell_formula(s, 1, 4) == "SUM(B1:B2)" .and. cell_text(s, 5, 3) == "x < y" .and. &
                cell_text(s, 2, 2) == "7", "both deleted again: " // cell_formula(s, 1, 4))
        end associate
        call b%save("/tmp/fortodf-edited.ods", st)
        call check(st%ok(), "the edited spreadsheet saves")
        call odt_open_file("/tmp/fortodf-edited.ods", b, st)
        call check(st%ok(), "and opens again")
        if (st%ok()) call check(cell_text(b%sheets(1), 5, 3) == "x < y", "with its edits")
    end subroutine check_sheet

    function cell_text(s, row, col) result(t)
        !! The text of cell (row, col) of sheet s, "" for none.
        type(sheet_t), intent(in) :: s
        integer, intent(in) :: row, col
        character(len=:), allocatable :: t
        integer :: j
        t = ""
        do j = 1, s%n_cells
            if (s%cells(j)%row == row .and. s%cells(j)%col == col) t = s%cells(j)%text
        end do
    end function cell_text

    function cell_formula(s, row, col) result(t)
        type(sheet_t), intent(in) :: s
        integer, intent(in) :: row, col
        character(len=:), allocatable :: t
        integer :: j
        t = ""
        do j = 1, s%n_cells
            if (s%cells(j)%row == row .and. s%cells(j)%col == col) t = s%cells(j)%formula
        end do
    end function cell_formula

    subroutine check_editing(original)
        !! Edits through the format-independent interface: the unchanged
        !! save is the original, text typed into and deleted from runs and
        !! spans keeps its spaces and the footnote, a paragraph split and
        !! joined again, bold over a span, paragraph properties and a style,
        !! the saved file read as edited, and undo.
        integer(int8), intent(in) :: original(:)
        class(editable_t), allocatable :: e
        type(odt_t) :: o, back
        type(status_t) :: st
        integer(int8), allocatable :: saved(:)
        integer :: p, n, r
        character(len=:), allocatable :: dir, name, text
        dir = "build/test_fortodf_edit"
        call execute_command_line("mkdir -p " // dir)
        call odt_open(original, o, st)
        call o%save(dir // "/same.odt", st)
        call read_file(dir // "/same.odt", saved, st)
        call check(st%ok() .and. size(saved) == size(original), "an unchanged save has the original size")
        if (size(saved) == size(original)) call check(all(saved == original), "an unchanged save is the original")
        allocate (e, source=o)
        call e%part_text(1, name, text)
        p = e%blocks(e%body(2))%index
        n = size(e%body)
        call check(doc_para_text(e, p) == "a b  c1", "the paragraph's text before editing")
        call e%insert(doc_place_at(e, p, 1), "X", st)
        call check(st%ok() .and. doc_para_text(e, p) == "aX b  c1", "text typed into a run")
        call e%insert(doc_place_at(e, p, 0), "  ", st)
        call check(st%ok() .and. doc_para_text(e, p) == "  aX b  c1", "typed spaces are kept")
        call e%delete(doc_place_at(e, p, 3), doc_place_at(e, p, 6), st)
        call check(st%ok() .and. doc_para_text(e, p) == "  a  c1" .and. e%n_notes == 1, &
            "a deletion across a span keeps the footnote")
        call e%split(doc_place_at(e, p, 3), st)
        call check(st%ok() .and. size(e%body) == n + 1 .and. doc_para_text(e, p) == "  a" .and. &
            doc_para_text(e, e%blocks(e%body(3))%index) == "  c1", "a paragraph split")
        call e%delete(doc_place_at(e, p, 3), doc_place_at(e, e%blocks(e%body(3))%index, 0), st)
        call check(st%ok() .and. size(e%body) == n .and. doc_para_text(e, p) == "  a  c1", &
            "two paragraphs joined")
        r = e%blocks(e%body(3))%index
        call e%split(doc_place_at(e, r, 2), st)
        call check(st%ok() .and. size(e%body) == n + 1 .and. doc_para_text(e, r) == "it" .and. &
            e%paras(e%blocks(e%body(4))%index)%label == e%paras(r)%label, "Enter in a list item makes another item")
        call e%delete(doc_place_at(e, r, 2), edit_place_t(e%blocks(e%body(4))%index, 0, 0), st)
        call check(st%ok() .and. size(e%body) == n .and. doc_para_text(e, r) == "item", "two list items joined")
        call e%format(doc_place_at(e, p, 0), doc_place_at(e, p, 5), PROP_BOLD, "on", st)
        r = e%paras(p)%first_run
        call check(st%ok() .and. e%runs(r)%rp%bold == 1 .and. doc_para_text(e, p) == "  a  c1", "bold text")
        call e%format(doc_place_at(e, p, 0), doc_place_at(e, p, 3), PROP_BOLD, "on", st)
        call e%part_text(1, name, text)
        call check(count_of(text, 'style:family="text"') == 2, "an automatic style used again")
        call e%para_prop(p, PARA_ALIGN, "center", st)
        call e%para_prop(p, PARA_INDENT_LEFT, "36", st)
        call check(st%ok() .and. e%paras(p)%pp%align == ALIGN_CENTER .and. e%paras(p)%pp%ind_left == 720, &
            "paragraph properties kept in one automatic style")
        call e%para_style(p, "heading", st)
        call check(st%ok() .and. trim(e%paras(p)%pp%style) /= "Standard" .and. e%paras(p)%pp%align == ALIGN_CENTER &
            .and. e%paras(p)%pp%space_before == 240, "a style under the paragraph's own formatting")
        call e%save(dir // "/edited.odt", st)
        call odt_open_file(dir // "/edited.odt", back, st)
        call check(st%ok() .and. doc_diff(e, back) == "", "the saved file reads as edited")
        call execute_command_line("command -v soffice > /dev/null 2>&1 || exit 1", exitstat=n)
        if (n == 0) then
            call execute_command_line("cd " // dir // " && soffice -env:UserInstallation=file://$PWD/lo" // &
                " --headless --convert-to txt edited.odt " // &
                "> /dev/null 2>&1 && grep -q 'a  c1' edited.txt", exitstat=n)
            call check(n == 0, "LibreOffice opens the edited file and reads its text")
            n = size(e%body)
        end if
        call e%restore("content.xml", text, st)
        call check(st%ok() .and. doc_para_text(e, p) == "  a  c1" .and. e%paras(p)%pp%align /= ALIGN_CENTER, &
            "undo by an earlier part")
        call e%insert(doc_place_at(e, p, 1), "y" // achar(1) // "z", st)
        call check(st%ok() .and. doc_para_text(e, p) == " yz a  c1", "control characters are left out")
        n = size(e%body)
        call e%insert(doc_place_at(e, p, 1), achar(12), st)
        call check(st%ok() .and. size(e%body) == n + 1 .and. doc_para_text(e, p) == " " .and. &
            e%paras(e%blocks(e%body(3))%index)%pp%page_break_before == 1 .and. &
            doc_para_text(e, e%blocks(e%body(3))%index) == "yz a  c1", "a page break splits the paragraph")
        call check_tracked(original)
    end subroutine check_editing

    subroutine check_tracked(original)
        !! Typing, deleting and Enter as tracked changes, saved and read
        !! back, opened by LibreOffice, then rejected and accepted.
        integer(int8), intent(in) :: original(:)
        type(odt_t) :: o, back
        type(status_t) :: st
        integer :: p, n, r
        character(len=:), allocatable :: dir
        dir = "build/test_fortodf_edit"
        call odt_open(original, o, st)
        p = o%blocks(o%body(2))%index
        n = size(o%body)
        call o%insert(doc_place_at(o, p, 2), "new ", st, author="Tester")
        r = o%paras(p)%first_run
        call check(st%ok() .and. doc_para_text(o, p) == "a new b  c1" .and. &
            any(o%runs(r:r + o%paras(p)%n_runs - 1)%change == CHANGE_INSERT .and. &
            o%runs(r:r + o%paras(p)%n_runs - 1)%author == "Tester"), "typing as a tracked insertion")
        call o%insert(doc_place_at(o, p, 5), "er", st, author="Tester")
        call check(st%ok() .and. doc_para_text(o, p) == "a newer b  c1" .and. &
            count(o%runs(r:r + o%paras(p)%n_runs - 1)%change == CHANGE_INSERT) == 1, &
            "typing on in one's own insertion")
        call o%delete(doc_place_at(o, p, 9), doc_place_at(o, p, 10), st, author="Tester")
        r = o%paras(p)%first_run
        call check(st%ok() .and. doc_para_text(o, p) == "a newer b c1" .and. &
            any(o%runs(r:r + o%paras(p)%n_runs - 1)%change == CHANGE_DELETE), "deleting as a tracked deletion")
        call o%delete(doc_place_at(o, p, 2), doc_place_at(o, p, 4), st, author="Tester")
        call check(st%ok() .and. doc_para_text(o, p) == "a wer b c1", "deleting one's own insertion removes it")
        call o%split(doc_place_at(o, p, 1), st, author="Tester")
        call check(st%ok() .and. size(o%body) == n + 1 .and. o%paras(p)%mark_change == CHANGE_INSERT, &
            "Enter as a tracked paragraph mark")
        call o%save(dir // "/tracked.odt", st)
        call odt_open_file(dir // "/tracked.odt", back, st)
        call check(st%ok() .and. doc_diff(o, back) == "" .and. count(back%runs(1:back%n_runs)%change /= 0) == &
            count(o%runs(1:o%n_runs)%change /= 0), "the tracked changes saved and read back")
        call execute_command_line("command -v soffice > /dev/null 2>&1 || exit 1", exitstat=n)
        if (n == 0) then
            call execute_command_line("cd " // dir // " && soffice -env:UserInstallation=file://$PWD/lo" // &
                " --headless --convert-to txt tracked.odt " // &
                "> /dev/null 2>&1 && test -s tracked.txt", exitstat=n)
            call check(n == 0, "LibreOffice opens the tracked changes")
        end if
        call o%review(.false., 0, 0, st)
        p = o%blocks(o%body(2))%index
        call check(st%ok() .and. size(o%body) == size(back%body) - 1 .and. doc_para_text(o, p) == "a b  c1" .and. &
            all(o%runs(1:o%n_runs)%change == CHANGE_NONE), "every change rejected: the text as before")
        call o%insert(doc_place_at(o, p, 2), "x", st, author="Tester")
        call o%delete(doc_place_at(o, p, 4), doc_place_at(o, p, 5), st, author="Tester")
        call o%review(.true., p, p, st)
        p = o%blocks(o%body(2))%index
        call check(st%ok() .and. doc_para_text(o, p) == "a xb c1" .and. all(o%runs(1:o%n_runs)%change == &
            CHANGE_NONE), "the paragraph's changes accepted")
    end subroutine check_tracked

    subroutine check_structure_editing(original)
        !! Lists made and undone, a table with rows added and removed, a
        !! picture inserted and saved with the package.
        integer(int8), intent(in) :: original(:)
        type(odt_t) :: o, back
        type(status_t) :: st
        integer :: p, n, t, r
        integer(int8), allocatable :: png(:)
        character(len=:), allocatable :: dir
        dir = "build/test_fortodf_edit"
        call odt_open(original, o, st)
        p = o%blocks(o%body(2))%index
        call o%list(p, p, "number", st)
        call check(st%ok() .and. o%paras(o%blocks(o%body(2))%index)%label == "1.", "a paragraph made a numbered list")
        p = o%blocks(o%body(2))%index
        call o%list(p, p, "bullet", st)
        call check(st%ok() .and. o%paras(o%blocks(o%body(2))%index)%label == achar(226) // achar(128) // achar(162), &
            "the list made a bulleted one")
        p = o%blocks(o%body(2))%index
        call o%list(p, p, "", st)
        call check(st%ok() .and. len(lab(o, o%blocks(o%body(2))%index)) == 0 .and. &
            doc_para_text(o, o%blocks(o%body(2))%index) == "a b  c1", "the paragraph taken out of its list")
        n = size(o%body)
        p = o%blocks(o%body(1))%index
        call o%insert_table(p, 2, 3, st)
        t = o%blocks(o%body(2))%index
        call check(st%ok() .and. size(o%body) == n + 1 .and. o%blocks(o%body(2))%kind == BLOCK_TABLE .and. &
            size(o%tables(t)%rows) == 2 .and. size(o%tables(t)%rows(1)%cells) == 3, "a table of two rows and three columns")
        p = o%blocks(o%tables(t)%rows(1)%cells(1)%blocks(1))%index
        call o%insert_row(p, .true., st)
        t = o%blocks(o%body(2))%index
        call check(st%ok() .and. size(o%tables(t)%rows) == 3, "a row added below")
        p = o%blocks(o%tables(t)%rows(2)%cells(1)%blocks(1))%index
        call o%delete_row(p, st)
        t = o%blocks(o%body(2))%index
        call check(st%ok() .and. size(o%tables(t)%rows) == 2, "a row removed")
        png = [integer(int8) :: -119, 80, 78, 71, 13, 10, 26, 10]
        p = o%blocks(o%body(1))%index
        call o%insert_picture(edit_place_t(p, 0, 0), png, "png", 914400_int64, 914400_int64, st)
        r = o%paras(p)%first_run
        call check(st%ok() .and. any(o%runs(r:r + o%paras(p)%n_runs - 1)%kind == RUN_IMAGE), "a picture inserted")
        call o%save(dir // "/structure.odt", st)
        call odt_open_file(dir // "/structure.odt", back, st)
        call check(st%ok() .and. doc_diff(o, back) == "", "the edited structure saved and read back")
        call execute_command_line("cd " // dir // " && unzip -p structure.odt META-INF/manifest.xml | " // &
            "grep -q 'Pictures/added1.png'", exitstat=n)
        call check(n == 0, "the added picture listed in the manifest")
        call execute_command_line("command -v soffice > /dev/null 2>&1 || exit 1", exitstat=n)
        if (n == 0) then
            call execute_command_line("cd " // dir // " && soffice -env:UserInstallation=file://$PWD/lo" // &
                " --headless --convert-to txt structure.odt " // &
                "> /dev/null 2>&1 && grep -q 'Title' structure.txt", exitstat=n)
            call check(n == 0, "LibreOffice opens the edited structure")
        end if
    end subroutine check_structure_editing

    function lab(d, q) result(s)
        type(odt_t), intent(in) :: d
        integer, intent(in) :: q
        character(len=:), allocatable :: s
        s = ""
        if (allocated(d%paras(q)%label)) s = d%paras(q)%label
    end function lab

    subroutine check_writing(original)
        !! The model written as a new file reads back as the same model, and
        !! LibreOffice opens it.
        integer(int8), intent(in) :: original(:)
        type(odt_t) :: o, back
        type(status_t) :: st
        character(len=:), allocatable :: dir, diff
        integer :: n
        dir = "build/test_fortodf_edit"
        call execute_command_line("mkdir -p " // dir)
        call odt_open(original, o, st)
        call odt_write(o, dir // "/written.odt", st)
        call check(st%ok(), "the model is written")
        call odt_open_file(dir // "/written.odt", back, st)
        diff = "not read"
        if (st%ok()) diff = doc_diff(o, back)
        call check(diff == "", "the written file reads back as the same model: " // diff)
        o%footnote_format = "lowerRoman"
        call odt_write(o, dir // "/roman.odt", st)
        call odt_open_file(dir // "/roman.odt", back, st)
        call check(st%ok() .and. back%footnote_format == "lowerRoman" .and. back%endnote_format == "lowerRoman", &
            "note number formats written and read")
        call odt_open_file(dir // "/written.odt", back, st)
        call check(back%n_notes == 1 .and. back%paras(back%blocks(back%body(3))%index)%label == &
            o%paras(o%blocks(o%body(3))%index)%label, "the footnote and the list label are kept")
        call execute_command_line("command -v soffice > /dev/null 2>&1 || exit 1", exitstat=n)
        if (n == 0) then
            call execute_command_line("cd " // dir // " && soffice -env:UserInstallation=file://$PWD/lo" // &
                " --headless --convert-to txt written.odt " // &
                "> /dev/null 2>&1 && grep -q 'wide' written.txt", exitstat=n)
            call check(n == 0, "LibreOffice opens the written file")
        end if
        call check_page_break_written()
        call check_labels_written()
        call check_breaks_and_math_written()
        call check_formatting_written()
        call check_changes_written()
        call check_more_written()
        call check_sections_written()
    end subroutine check_writing

    subroutine check_sections_written()
        !! Three sections: the first, one going on on its page in two
        !! columns, and one on a new landscape page with its own header.
        type(document_t) :: m
        type(odt_t) :: back
        type(status_t) :: st
        integer :: k, p, r, h
        integer, allocatable :: blocks(:)
        allocate (m%body(0), m%sections(3))
        m%default_rp%size = 24
        m%default_rp%font = "Liberation Serif"
        do k = 1, 6
            p = doc_add_para(m, pprops_t(), rprops_t())
            r = doc_add_run(m, RUN_TEXT, "text", rprops_t())
            m%paras(p)%n_runs = 1
            call doc_add_block(m, BLOCK_PARA, p, m%body)
        end do
        m%sections(1)%last_block = 2
        m%sections(2)%last_block = 4
        m%sections(2)%start = "continuous"
        m%sections(2)%columns = 2
        m%sections(3)%last_block = 6
        m%sections(3)%page_w = 16838
        m%sections(3)%page_h = 11906
        h = doc_add_para(m, pprops_t(), rprops_t())
        r = doc_add_run(m, RUN_TEXT, "wide", rprops_t())
        m%paras(h)%n_runs = 1
        allocate (blocks(0))
        call doc_add_block(m, BLOCK_PARA, h, blocks)
        m%sections(3)%header_blocks = blocks
        call odt_write(m, "build/test_fortodf_edit/sections.odt", st)
        call odt_open_file("build/test_fortodf_edit/sections.odt", back, st)
        call check(st%ok() .and. doc_diff(m, back) == "", "three sections written and read back: " // &
            doc_diff(m, back))
        call check(st%ok() .and. size(back%sections) == 3 .and. all(back%sections%last_block == [2, 4, 6]), &
            "each section ends where it did")
    end subroutine check_sections_written

    subroutine check_inner_edits()
        !! A word typed, made bold, split after and joined again in a table
        !! cell, a note and a header whose paragraph starts with a picture;
        !! the saved file reads back as edited.
        type(document_t) :: m
        type(odt_t) :: o
        class(editable_t), allocatable :: d
        type(status_t) :: st
        integer :: p, r, t, n, h
        integer, allocatable :: blocks(:)
        allocate (m%body(0), m%sections(1))
        m%default_rp%size = 24
        m%default_rp%font = "Liberation Serif"
        p = doc_add_para(m, pprops_t(), rprops_t())
        r = doc_add_run(m, RUN_TEXT, "body", rprops_t())
        n = doc_add_note(m, .false.)
        r = doc_add_run(m, RUN_TEXT, "1", rprops_t(valign=VALIGN_SUPER))
        m%runs(r)%note = n
        m%paras(p)%n_runs = 2
        call doc_add_block(m, BLOCK_PARA, p, m%body)
        call text_para(m, "note text", blocks)
        m%notes(n)%blocks = blocks
        t = doc_add_table(m)
        m%tables(t)%grid = [2880]
        deallocate (m%tables(t)%rows)
        allocate (m%tables(t)%rows(1))
        allocate (m%tables(t)%rows(1)%cells(1))
        call text_para(m, "cell text", blocks)
        call text_para(m, "more", blocks)
        m%tables(t)%rows(1)%cells(1)%blocks = blocks
        call doc_add_block(m, BLOCK_TABLE, t, m%body)
        ! the header's paragraph: a picture, then its text
        h = doc_add_para(m, pprops_t(), rprops_t())
        r = doc_add_run(m, RUN_IMAGE, "", rprops_t())
        m%runs(r)%image = "Pictures/logo.png"
        m%runs(r)%cx = 914400
        m%runs(r)%cy = 457200
        r = doc_add_run(m, RUN_TEXT, "Head text", rprops_t())
        m%paras(h)%n_runs = 2
        blocks = [integer ::]
        call doc_add_block(m, BLOCK_PARA, h, blocks)
        m%sections(1)%header_blocks = blocks
        call odt_write(m, "build/test_fortodf_edit/inner.odt", st)
        call odt_open_file("build/test_fortodf_edit/inner.odt", o, st)
        call check(st%ok(), "a document with a table, a note and a header")
        allocate (d, source=o)
        call edit_in(d, "cell text", "cell Zqx text")
        call edit_in(d, "note text", "note Zqx text")
        call edit_in(d, "Head text", "Head Zqx text")
    end subroutine check_inner_edits

    subroutine text_para(m, text, list)
        !! A paragraph of `text` added to `list` ("more" adds to it, other
        !! texts start it anew).
        type(document_t), intent(inout) :: m
        character(*), intent(in) :: text
        integer, allocatable, intent(inout) :: list(:)
        integer :: q, j
        if (text /= "more" .or. .not. allocated(list)) list = [integer ::]
        q = doc_add_para(m, pprops_t(), rprops_t())
        j = doc_add_run(m, RUN_TEXT, text, rprops_t())
        m%paras(q)%n_runs = 1
        call doc_add_block(m, BLOCK_PARA, q, list)
    end subroutine text_para

    subroutine edit_in(doc, text, expect)
        !! "Zqx " typed after the first word of the paragraph that ends in
        !! `text` (a note's number comes first), made bold, the paragraph
        !! split after it and joined again, saved.
        class(editable_t), intent(inout) :: doc
        character(*), intent(in) :: text, expect
        class(editable_t), allocatable :: back
        type(odt_t) :: b
        type(status_t) :: st
        character(len=:), allocatable :: full, lead
        integer :: q, k, at
        q = 0
        do k = 1, doc%n_paras
            full = doc_para_text(doc, k)
            if (len(full) >= len(text)) then
                if (full(len(full) - len(text) + 1:) == text) q = k
            end if
        end do
        full = doc_para_text(doc, q)
        lead = full(:len(full) - len(text))
        at = len(lead) + index(text, " ")
        call doc%insert(doc_place_at(doc, q, at), "Zqx ", st)
        call doc%format(doc_place_at(doc, q, at), doc_place_at(doc, q, at + 4), PROP_BOLD, "on", st)
        call doc%split(doc_place_at(doc, q, at + 4), st)
        call check(st%ok() .and. doc_para_text(doc, q) == lead // expect(:at - len(lead) + 4), "split in the " // text)
        call doc%delete(doc_place_at(doc, q, at + 4), edit_place_t(split_off(doc, q, expect(at - len(lead) + 5:)), &
            0, 0), st)
        call check(st%ok() .and. doc_para_text(doc, q) == lead // expect, "typed, bold, split and joined in the " // &
            text // ": " // doc_para_text(doc, q))
        call doc%save("build/test_fortodf_edit/inner_edited.odt", st)
        call odt_open_file("build/test_fortodf_edit/inner_edited.odt", b, st)
        allocate (back, source=b)
        call check(st%ok() .and. doc_diff(doc, back) == "", "the edit in the " // text // " saved: " // &
            doc_diff(doc, back))
    end subroutine edit_in

    integer function split_off(doc, q, rest) result(nx)
        !! The paragraph the split made: the one other than q with the rest
        !! of the text.
        class(editable_t), intent(in) :: doc
        integer, intent(in) :: q
        character(*), intent(in) :: rest
        integer :: k
        nx = 0
        do k = 1, doc%n_paras
            if (k /= q .and. doc_para_text(doc, k) == rest) nx = k
        end do
    end function split_off

    subroutine check_formatting_written()
        !! Character, paragraph, cell, row and page formatting, a link over
        !! text and a tab, comments that overlap, on no text and at the end of a
        !! paragraph, headers of all pages, the first page and even
        !! pages, and a note's own number mark written and
        !! read back the same; the mark keeps its font, and no space is added
        !! before text that starts with one.
        type(document_t) :: m
        type(odt_t) :: back
        type(status_t) :: st
        type(rprops_t) :: rp
        integer :: p, r, t, n, h
        integer, allocatable :: blocks(:)
        allocate (m%body(0), m%sections(1))
        m%default_rp%size = 24
        m%default_rp%font = "Liberation Serif"
        m%default_rp%lang = "en-US"
        p = doc_add_para(m, pprops_t(), rprops_t())
        m%paras(p)%pp%n_tabs = 1
        m%paras(p)%pp%tab_pos(1) = 4320
        m%paras(p)%pp%tab_kind(1) = TAB_RIGHT
        m%paras(p)%pp%tab_leader(1) = iachar(".")
        m%paras(p)%pp%border(EDGE_BOTTOM) = border_t(style=BORDER_SINGLE, size=8, color=255)
        rp = rprops_t(spacing=20, scale=90, kern=16, lang="de-AT", font_ea="Noto Serif CJK SC")
        r = doc_add_run(m, RUN_TEXT, "Gesperrt " // char(228) // char(184) // char(173), rp)
        r = doc_add_run(m, RUN_TEXT, "link", rprops_t())
        m%runs(r)%link = "https://example.org/"
        m%runs(r)%comment = 1
        r = doc_add_run(m, RUN_TAB, "", rprops_t())
        m%runs(r)%link = "https://example.org/"
        ! a footnote whose text starts with its own number mark
        n = doc_add_note(m, .false.)
        r = doc_add_run(m, RUN_TEXT, "1", rprops_t(valign=VALIGN_SUPER))
        m%runs(r)%note = n
        m%paras(p)%n_runs = 4
        call doc_add_block(m, BLOCK_PARA, p, m%body)
        allocate (blocks(0))
        h = doc_add_para(m, pprops_t(), rprops_t())
        r = doc_add_run(m, RUN_TEXT, "1", rprops_t(valign=VALIGN_SUPER, font="Liberation Sans"))
        r = doc_add_run(m, RUN_TEXT, " note", rprops_t())
        m%paras(h)%n_runs = 2
        call doc_add_block(m, BLOCK_PARA, h, blocks)
        m%notes(n)%blocks = blocks
        t = doc_add_table(m)
        m%tables(t)%grid = [2880]
        deallocate (m%tables(t)%rows)
        allocate (m%tables(t)%rows(1))
        allocate (m%tables(t)%rows(1)%cells(1))
        m%tables(t)%rows(1)%height = 720
        m%tables(t)%rows(1)%exact = .true.
        m%tables(t)%rows(1)%cells(1)%tc%valign = CELL_CENTER
        m%tables(t)%rows(1)%cells(1)%tc%margin = [0, 115, 0, 115]
        h = doc_add_para(m, pprops_t(), rprops_t())
        r = doc_add_run(m, RUN_TEXT, "cell", rprops_t())
        m%paras(h)%n_runs = 1
        blocks = [integer ::]
        call doc_add_block(m, BLOCK_PARA, h, blocks)
        m%tables(t)%rows(1)%cells(1)%blocks = blocks
        call doc_add_block(m, BLOCK_TABLE, t, m%body)
        h = doc_add_para(m, pprops_t(), rprops_t())
        r = doc_add_run(m, RUN_TEXT, "head", rprops_t())
        m%paras(h)%n_runs = 1
        blocks = [integer ::]
        call doc_add_block(m, BLOCK_PARA, h, blocks)
        m%sections(1)%header_blocks = blocks
        m%sections(1)%columns = 2
        ! the first page's own header and even pages' own footer
        h = doc_add_para(m, pprops_t(), rprops_t())
        r = doc_add_run(m, RUN_TEXT, "title page", rprops_t())
        m%paras(h)%n_runs = 1
        blocks = [integer ::]
        call doc_add_block(m, BLOCK_PARA, h, blocks)
        m%sections(1)%first_header_blocks = blocks
        m%sections(1)%title_page = .true.
        h = doc_add_para(m, pprops_t(), rprops_t())
        r = doc_add_run(m, RUN_TEXT, "even", rprops_t())
        m%paras(h)%n_runs = 1
        blocks = [integer ::]
        call doc_add_block(m, BLOCK_PARA, h, blocks)
        m%sections(1)%even_footer_blocks = blocks
        m%even_odd = .true.
        ! a comment over the link
        allocate (m%comments(4))
        m%n_comments = 4
        m%comments(1) = comment_t(id=1, author="A. Reviewer")
        h = doc_add_para(m, pprops_t(), rprops_t())
        r = doc_add_run(m, RUN_TEXT, "why?", rprops_t())
        m%paras(h)%n_runs = 1
        blocks = [integer ::]
        call doc_add_block(m, BLOCK_PARA, h, blocks)
        m%comments(1)%blocks = blocks
        ! and one on no text, before the tab
        m%comments(3) = comment_t(id=3, author="B. Reader", run=3)
        h = doc_add_para(m, pprops_t(), rprops_t())
        r = doc_add_run(m, RUN_TEXT, "here", rprops_t())
        m%paras(h)%n_runs = 1
        blocks = [integer ::]
        call doc_add_block(m, BLOCK_PARA, h, blocks)
        m%comments(3)%blocks = blocks
        ! one more on the link, and one at the end of the first paragraph
        m%comments(2) = comment_t(id=2, author="C", run=2, last=2, blocks=blocks)
        m%comments(4) = comment_t(id=4, author="D", run=m%paras(p)%first_run + m%paras(p)%n_runs, para=p, &
            blocks=blocks)
        call odt_write(m, "build/test_fortodf_edit/formatting.odt", st)
        call odt_open_file("build/test_fortodf_edit/formatting.odt", back, st)
        call check(st%ok() .and. doc_diff(m, back) == "", "formatting written reads back the same: " // &
            doc_diff(m, back))
        blocks = doc_body_paras(back)
        if (back%n_comments == 4) call check(back%comments(4)%para == blocks(1) .and. &
            back%comments(4)%last < back%comments(4)%run, "a comment at the end of a paragraph")
    end subroutine check_formatting_written

    subroutine check_breaks_and_math_written()
        !! A column break inside a paragraph splits it; an equation is a
        !! formula object read back as the same equation.
        type(document_t) :: m
        type(odt_t) :: back
        type(status_t) :: st
        integer :: p, r, head
        allocate (m%body(0), m%sections(1))
        m%default_rp%size = 24
        m%default_rp%font = "Liberation Serif"
        call latex_math_parse("\frac{a}{b}+\sqrt{x^{2}}", m%math, head)
        p = doc_add_para(m, pprops_t(), rprops_t())
        r = doc_add_run(m, RUN_TEXT, "ab", rprops_t())
        r = doc_add_run(m, RUN_COLUMN_BREAK, "", rprops_t())
        r = doc_add_run(m, RUN_TEXT, "cd ", rprops_t())
        r = doc_add_run(m, RUN_MATH, "", rprops_t())
        m%runs(r)%math = head
        m%paras(p)%n_runs = 4
        call doc_add_block(m, BLOCK_PARA, p, m%body)
        call odt_write(m, "build/test_fortodf_edit/math.odt", st)
        call odt_open_file("build/test_fortodf_edit/math.odt", back, st)
        call check(st%ok() .and. size(back%body) == 2 .and. back%paras(2)%pp%column_break_before == 1, &
            "a column break inside a paragraph splits it")
        call check(st%ok() .and. any(back%runs(1:back%n_runs)%kind == RUN_MATH) .and. doc_diff(m, back) == "", &
            "an equation written as a formula object reads back the same: " // doc_diff(m, back))
    end subroutine check_breaks_and_math_written

    subroutine check_labels_written()
        !! List labels written exactly: numbers going on after an interruption,
        !! letters and Roman numerals between marks, multi-level numbers and
        !! bullets.
        character(len=8), parameter :: LABELS(7) = [character(len=8) :: "2.", "3.", "(b)", "iv.", "1.4", "A-", "o"]
        type(document_t) :: m
        type(odt_t) :: back
        type(status_t) :: st
        integer :: p, r, k
        logical :: same
        allocate (m%body(0), m%sections(1))
        m%default_rp%size = 24
        m%default_rp%font = "Liberation Serif"
        do k = 1, size(LABELS)
            p = doc_add_para(m, pprops_t(ind_left=720, ind_first=-360), rprops_t())
            m%paras(p)%label = trim(LABELS(k))
            m%paras(p)%list = 1
            r = doc_add_run(m, RUN_TEXT, "item", rprops_t())
            m%paras(p)%n_runs = 1
            call doc_add_block(m, BLOCK_PARA, p, m%body)
        end do
        call odt_write(m, "build/test_fortodf_edit/labels.odt", st)
        call odt_open_file("build/test_fortodf_edit/labels.odt", back, st)
        same = st%ok() .and. back%n_paras == size(LABELS)
        if (same) same = doc_diff(m, back) == ""
        call check(same, "list labels written exactly")
        call check_nested_written()
    end subroutine check_labels_written

    subroutine check_nested_written()
        !! A list with a second level comes back nested, labels and levels
        !! as they were.
        character(len=4), parameter :: LABELS(5) = [character(len=4) :: "1.", "a)", "b)", "2.", "c)"]
        integer, parameter :: LEVELS(5) = [0, 1, 1, 0, 1]
        type(document_t) :: m
        type(odt_t) :: back
        type(status_t) :: st
        integer :: p, r, k
        logical :: same
        allocate (m%body(0), m%sections(1))
        m%default_rp%size = 24
        m%default_rp%font = "Liberation Serif"
        do k = 1, size(LABELS)
            p = doc_add_para(m, pprops_t(ind_left=720 * (LEVELS(k) + 1), ind_first=-360, ilvl=LEVELS(k)), rprops_t())
            m%paras(p)%label = trim(LABELS(k))
            m%paras(p)%list = 1
            r = doc_add_run(m, RUN_TEXT, "item", rprops_t())
            m%paras(p)%n_runs = 1
            call doc_add_block(m, BLOCK_PARA, p, m%body)
        end do
        call odt_write(m, "build/test_fortodf_edit/nested.odt", st)
        call odt_open_file("build/test_fortodf_edit/nested.odt", back, st)
        same = st%ok() .and. back%n_paras == size(LABELS)
        if (same) same = doc_diff(m, back) == "" .and. all(back%paras(1:5)%pp%ilvl == LEVELS)
        call check(same, "a nested list written with its levels and labels")
        call execute_command_line("cd build/test_fortodf_edit && unzip -p nested.odt content.xml | " // &
            "grep -q '</text:p><text:list><text:list-item'", exitstat=k)
        call check(k == 0, "the second level a list inside the first level's item")
    end subroutine check_nested_written

    subroutine check_page_break_written()
        !! A page break ending a paragraph is written as one before the next.
        type(document_t) :: m
        type(odt_t) :: back
        type(status_t) :: st
        integer :: p, r
        allocate (m%body(0), m%sections(1))
        m%default_rp%size = 24
        m%default_rp%font = "Liberation Serif"
        p = doc_add_para(m, pprops_t(), rprops_t())
        r = doc_add_run(m, RUN_TEXT, "a", rprops_t())
        r = doc_add_run(m, RUN_PAGE_BREAK, "", rprops_t())
        m%paras(p)%n_runs = 2
        call doc_add_block(m, BLOCK_PARA, p, m%body)
        p = doc_add_para(m, pprops_t(), rprops_t())
        r = doc_add_run(m, RUN_TEXT, "b", rprops_t())
        m%paras(p)%n_runs = 1
        call doc_add_block(m, BLOCK_PARA, p, m%body)
        call odt_write(m, "build/test_fortodf_edit/break.odt", st)
        call odt_open_file("build/test_fortodf_edit/break.odt", back, st)
        call check(st%ok() .and. back%paras(2)%pp%page_break_before == 1 .and. doc_diff(m, back) == "", &
            "a page break ending a paragraph breaks before the next")
    end subroutine check_page_break_written

    subroutine check_symbol_and_display()
        !! Symbol-font text in Unicode; text shown again inside hidden text.
        type(zip_writer_t) :: zz
        integer(int8), allocatable :: b(:)
        type(odt_t) :: o
        type(status_t) :: st
        integer :: r
        call zip_add(zz, "mimetype", str_to_bytes("application/vnd.oasis.opendocument.text"), 0)
        call zip_add(zz, "content.xml", str_to_bytes('<office:document-content ' // NS // '>' // &
            '<office:automatic-styles><style:style style:name="S" style:family="text"><style:text-properties ' // &
            'fo:font-family="Symbol"/></style:style><style:style style:name="H" style:family="text">' // &
            '<style:text-properties text:display="none"/></style:style><style:style style:name="V" ' // &
            'style:family="text"><style:text-properties text:display="true"/></style:style>' // &
            '</office:automatic-styles><office:body><office:text><text:p><text:span text:style-name="S">p' // &
            '</text:span><text:span text:style-name="H">x<text:span text:style-name="V">y</text:span></text:span>' // &
            '</text:p></office:text></office:body></office:document-content>'))
        call zip_finish(zz, b)
        call odt_open(b, o, st)
        r = o%paras(1)%first_run
        call check(st%ok() .and. o%runs(r)%text == achar(207) // achar(128) .and. trim(o%runs(r)%rp%font) /= "Symbol", &
            "Symbol-font text in Unicode")
        call check(st%ok() .and. o%runs(r + 1)%rp%vanish == 1 .and. o%runs(r + 2)%rp%vanish == 0, &
            "shown text inside hidden text")
    end subroutine check_symbol_and_display

    subroutine check_merged_cells()
        !! A cell spanning two columns and two rows: the row below holds one
        !! continued cell as wide as it.
        type(zip_writer_t) :: zz
        integer(int8), allocatable :: b(:)
        type(odt_t) :: o
        type(status_t) :: st
        integer :: t
        call zip_add(zz, "mimetype", str_to_bytes("application/vnd.oasis.opendocument.text"), 0)
        call zip_add(zz, "content.xml", str_to_bytes('<office:document-content ' // NS // '><office:body>' // &
            '<office:text><table:table><table:table-column table:number-columns-repeated="3"/>' // &
            '<table:table-row><table:table-cell table:number-columns-spanned="2" table:number-rows-spanned="2">' // &
            '<text:p>big</text:p></table:table-cell><table:covered-table-cell/><table:table-cell><text:p>a' // &
            '</text:p></table:table-cell></table:table-row><table:table-row><table:covered-table-cell/>' // &
            '<table:covered-table-cell/><table:table-cell><text:p>b</text:p></table:table-cell></table:table-row>' // &
            '</table:table></office:text></office:body></office:document-content>'))
        call zip_finish(zz, b)
        call odt_open(b, o, st)
        t = o%blocks(o%body(1))%index
        call check(st%ok() .and. size(o%tables(t)%rows(2)%cells) == 2 .and. &
            o%tables(t)%rows(2)%cells(1)%span == 2 .and. o%tables(t)%rows(2)%cells(1)%vmerge == VMERGE_CONTINUE &
            .and. o%tables(t)%rows(2)%cells(2)%col == 3, "a continued cell as wide as the merged cell above")
        call check(st%ok() .and. o%tables(t)%rows(1)%cells(2)%col == 3, "a cell after a spanned one in its own column")
    end subroutine check_merged_cells

    integer function count_of(s, what) result(n)
        character(*), intent(in) :: s, what
        integer :: k, j
        n = 0
        k = 1
        do
            j = index(s(k:), what)
            if (j == 0) return
            n = n + 1
            k = k + j + len(what) - 1
        end do
    end function count_of

    subroutine check_changes_written()
        !! Tracked insertions and deletions of text and of paragraph marks:
        !! one that joins two paragraphs, one before a list item, an
        !! inserted mark, written and read back the same.
        type(document_t) :: m
        type(odt_t) :: back
        type(status_t) :: st
        integer :: p, r
        allocate (m%body(0), m%sections(1))
        m%default_rp%size = 24
        m%default_rp%font = "Liberation Serif"
        p = body_para(m, "kept ")
        r = doc_add_run(m, RUN_TEXT, "new", rprops_t())
        m%runs(r)%change = CHANGE_INSERT
        m%runs(r)%author = "A"
        r = doc_add_run(m, RUN_TEXT, " gone", rprops_t())
        m%runs(r)%change = CHANGE_DELETE
        m%runs(r)%author = "B"
        m%paras(p)%n_runs = 3
        m%paras(p)%mark_change = CHANGE_DELETE
        m%paras(p)%joins_next = .true.
        p = body_para(m, "joined")
        m%paras(p)%pp%align = ALIGN_CENTER
        m%paras(p)%mark_change = CHANGE_DELETE
        m%paras(p)%joins_next = .true.
        p = body_para(m, "item")
        m%paras(p)%label = "1."
        m%paras(p)%list = 1
        m%paras(p)%mark_change = CHANGE_INSERT
        p = body_para(m, "after")
        call odt_write(m, "build/test_fortodf_edit/changes.odt", st)
        call odt_open_file("build/test_fortodf_edit/changes.odt", back, st)
        call check(st%ok() .and. doc_diff(m, back) == "", "tracked changes written read back the same: " // &
            doc_diff(m, back))
    end subroutine check_changes_written

    subroutine check_more_written()
        !! Runs that leave spacing and language to their paragraph, a note
        !! without a space after its number and one whose number differs, a
        !! page number after a space, a link on an equation, a section that
        !! goes on on the page with its own margins, and a comment after a
        !! note, written and read back the same.
        type(document_t) :: m
        type(odt_t) :: back
        type(status_t) :: st
        integer :: p, r, n, h, head
        integer, allocatable :: blocks(:)
        allocate (m%body(0), m%sections(2))
        m%default_rp%size = 24
        m%default_rp%font = "Liberation Serif"
        p = body_para(m, "plain")
        m%paras(p)%mark%spacing = -20
        m%paras(p)%mark%lang = "de-AT"
        ! two notes, the first without a space after its number, the second's
        ! number larger
        do h = 1, 2
            n = doc_add_note(m, .false.)
            r = doc_add_run(m, RUN_TEXT, achar(48 + h), rprops_t(valign=VALIGN_SUPER))
            m%runs(r)%note = n
            m%paras(p)%n_runs = m%paras(p)%n_runs + 1
        end do
        ! an equation in a link
        call latex_math_parse("x^2", m%math, head)
        r = doc_add_run(m, RUN_MATH, "x2", rprops_t())
        m%runs(r)%math = head
        m%runs(r)%link = "https://example.org/"
        m%paras(p)%n_runs = m%paras(p)%n_runs + 1
        do h = 1, 2
            allocate (blocks(0))
            n = doc_add_para(m, pprops_t(), rprops_t())
            r = doc_add_run(m, RUN_TEXT, achar(48 + h), rprops_t(valign=VALIGN_SUPER, size=merge(20, 28, h == 1)))
            r = doc_add_run(m, RUN_TEXT, trim(merge("Note ", " note", h == 1)), rprops_t(size=20))
            m%paras(n)%n_runs = 2
            call doc_add_block(m, BLOCK_PARA, n, blocks)
            m%notes(h)%blocks = blocks
            deallocate (blocks)
        end do
        ! a comment over the next paragraph, past the notes' runs
        p = body_para(m, "noted")
        allocate (m%comments(1))
        m%n_comments = 1
        m%comments(1) = comment_t(id=1, author="C", run=m%paras(p)%first_run, last=m%paras(p)%first_run)
        allocate (m%comments(1)%blocks(0))
        n = doc_add_para(m, pprops_t(), rprops_t())
        r = doc_add_run(m, RUN_TEXT, "why", rprops_t())
        m%paras(n)%n_runs = 1
        call doc_add_block(m, BLOCK_PARA, n, m%comments(1)%blocks)
        m%sections(1)%last_block = size(m%body)
        m%sections(1)%top = 1440
        m%sections(1)%right = 1440
        ! the second section goes on on the page, with other margins
        m%sections(2) = m%sections(1)
        m%sections(2)%start = "continuous"
        m%sections(2)%top = 2880
        m%sections(2)%right = 2880
        p = body_para(m, "narrow")
        ! a page number after a space in the footer
        allocate (blocks(0))
        n = doc_add_para(m, pprops_t(), rprops_t())
        r = doc_add_run(m, RUN_TEXT, " 2", rprops_t())
        m%runs(r)%field = "page"
        m%paras(n)%n_runs = 1
        call doc_add_block(m, BLOCK_PARA, n, blocks)
        m%sections(1)%footer_blocks = blocks
        m%sections(2)%footer_blocks = blocks
        call odt_write(m, "build/test_fortodf_edit/more.odt", st)
        call odt_open_file("build/test_fortodf_edit/more.odt", back, st)
        call check(st%ok() .and. doc_diff(m, back) == "", "more formatting written reads back the same: " // &
            doc_diff(m, back))
    end subroutine check_more_written

    integer function body_para(m, text) result(p)
        !! A body paragraph of one run.
        type(document_t), intent(inout) :: m
        character(*), intent(in) :: text
        integer :: r
        p = doc_add_para(m, pprops_t(), rprops_t())
        r = doc_add_run(m, RUN_TEXT, text, rprops_t())
        m%paras(p)%n_runs = 1
        call doc_add_block(m, BLOCK_PARA, p, m%body)
    end function body_para

    subroutine check(ok, what)
        logical, intent(in) :: ok
        character(*), intent(in) :: what
        if (ok) return
        failures = failures + 1
        print '(a)', "FAIL: " // what
    end subroutine check
end program test_fortodf
