module fortodf_chart
    !! OpenDocument charts (the content.xml of an embedded chart object)
    !! read into the common chart model: the chart class with its stacking,
    !! the series with the values of the chart's own table (categories in its
    !! first column, a series in each further column under its name), series
    !! and point colours of their styles, the axes, title and legend.
    use iso_fortran_env, only: dp => real64
    use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan
    use fortstd, only: status_t
    use fortstd_xml, only: xml_doc_t, xml_parse, xml_attr, xml_local, xml_content, XML_ELEMENT
    use fortdoc_chart
    use fortodf_units, only: odf_color
    implicit none
    private

    public :: odf_chart_read, is_odf_chart

    ! LibreOffice's default series colours
    integer, parameter :: LO_PALETTE(6) = [int(z'004586'), int(z'FF420E'), int(z'FFD320'), int(z'579D1C'), &
        int(z'7E0021'), int(z'83CAFF')]

contains

    logical function is_odf_chart(data)
        !! The content of an OpenDocument chart object.
        character(*), intent(in) :: data
        is_odf_chart = index(data(1:min(len(data), 4000)), "office:chart") > 0
    end function is_odf_chart

    subroutine odf_chart_read(text, c, st)
        character(*), intent(in) :: text
        type(chart_t), intent(out) :: c
        type(status_t), intent(out) :: st
        type(xml_doc_t) :: x
        integer :: chart, plot, e, k, n_series, table
        character(len=:), allocatable :: cls
        call xml_parse(text, x, st)
        if (.not. st%ok()) return
        allocate (c%series(0), c%categories(0))
        c%palette = LO_PALETTE
        c%title = ""
        ! office:chart, then chart:chart within it
        chart = find_deep(x, x%root, "chart")
        if (find(x, chart, "chart") > 0) chart = find(x, chart, "chart")
        if (chart == 0) return
        cls = xml_attr(x, chart, "chart:class")
        select case (cls)
        case ("chart:bar"); c%kind = CHART_COLUMN
        case ("chart:line", "chart:stock"); c%kind = CHART_LINE
        case ("chart:area"); c%kind = CHART_AREA
        case ("chart:circle"); c%kind = CHART_PIE
        case ("chart:ring"); c%kind = CHART_DOUGHNUT
        case ("chart:scatter", "chart:bubble"); c%kind = CHART_SCATTER
        case ("chart:radar", "chart:filled-radar"); c%kind = CHART_RADAR
        case default; c%kind = CHART_OTHER
        end select
        c%vary_colors = c%kind == CHART_PIE .or. c%kind == CHART_DOUGHNUT
        e = find(x, chart, "title")
        if (e > 0) c%title = xml_content(x, find(x, e, "p"))
        c%legend = LEGEND_NONE
        e = find(x, chart, "legend")
        if (e > 0) then
            select case (xml_attr(x, e, "chart:legend-position"))
            case ("start"); c%legend = LEGEND_LEFT
            case ("top"); c%legend = LEGEND_TOP
            case ("bottom"); c%legend = LEGEND_BOTTOM
            case default; c%legend = LEGEND_RIGHT
            end select
        end if
        plot = find(x, chart, "plot-area")
        if (plot == 0) return
        ! stacking, direction and symbols from the plot area's style
        if (prop(plot, "chart-properties", "chart:vertical") == "true" .and. c%kind == CHART_COLUMN) c%kind = CHART_BAR
        if (prop(plot, "chart-properties", "chart:stacked") == "true") c%grouping = GROUP_STACKED
        if (prop(plot, "chart-properties", "chart:percentage") == "true") c%grouping = GROUP_PERCENT
        if (c%grouping /= GROUP_CLUSTERED .and. (c%kind == CHART_COLUMN .or. c%kind == CHART_BAR)) c%overlap = 100
        if (len(prop(plot, "chart-properties", "chart:gap-width")) > 0) &
            c%gap = int(num(prop(plot, "chart-properties", "chart:gap-width")))
        if (len(prop(plot, "chart-properties", "chart:overlap")) > 0) &
            c%overlap = int(num(prop(plot, "chart-properties", "chart:overlap")))
        table = find_deep(x, x%root, "table")
        n_series = 0
        k = x%nodes(plot)%first
        do while (k > 0)
            if (x%nodes(k)%kind == XML_ELEMENT) then
                select case (xml_local(x, k))
                case ("axis")
                    if (xml_attr(x, k, "chart:dimension") == "x") then
                        call axis(k, c%cat_axis)
                    else if (xml_attr(x, k, "chart:dimension") == "y" .and. &
                        index(xml_attr(x, k, "chart:name"), "secondary") == 0) then
                        call axis(k, c%val_axis)
                    end if
                case ("series")
                    n_series = n_series + 1
                    call series(k, n_series)
                end select
            end if
            k = x%nodes(k)%next
        end do
        call local_table(table)

    contains

        subroutine axis(node, a)
            integer, intent(in) :: node
            type(axis_t), intent(inout) :: a
            character(len=:), allocatable :: v
            integer :: g
            a%shown = prop(node, "chart-properties", "chart:visible") /= "false"
            a%labels = prop(node, "chart-properties", "chart:display-label") /= "false"
            g = x%nodes(node)%first
            do while (g > 0)
                if (x%nodes(g)%kind == XML_ELEMENT) then
                    if (xml_local(x, g) == "grid" .and. xml_attr(x, g, "chart:class") /= "minor") a%gridlines = .true.
                end if
                g = x%nodes(g)%next
            end do
            v = prop(node, "chart-properties", "chart:minimum")
            if (len(v) > 0) then
                a%auto_min = .false.
                a%min = num(v)
            end if
            v = prop(node, "chart-properties", "chart:maximum")
            if (len(v) > 0) then
                a%auto_max = .false.
                a%max = num(v)
            end if
            v = prop(node, "chart-properties", "chart:interval-major")
            if (len(v) > 0) then
                a%auto_major = .false.
                a%major = num(v)
            end if
            a%title = ""
            if (find(x, node, "title") > 0) a%title = xml_content(x, find(x, find(x, node, "title"), "p"))
            a%num_fmt = ""
        end subroutine axis

        subroutine series(node, idx)
            integer, intent(in) :: node, idx
            type(series_t) :: s
            type(series_t), allocatable :: grown(:)
            character(len=:), allocatable :: v, kind
            s%idx = idx - 1
            s%name = ""
            v = prop(node, "graphic-properties", "draw:fill-color")
            if (len(v) > 0) s%fill = odf_color(v)
            kind = xml_attr(x, node, "chart:class")
            if (len(kind) == 0) kind = cls
            if (kind == "chart:line" .or. kind == "chart:scatter" .or. kind == "chart:radar") then
                v = prop(node, "graphic-properties", "svg:stroke-color")
                if (len(v) > 0) s%fill = odf_color(v)
                s%markers = prop(node, "chart-properties", "chart:symbol-type") /= "none" .and. &
                    len(prop(node, "chart-properties", "chart:symbol-type")) > 0
                s%no_line = prop(node, "graphic-properties", "draw:stroke") == "none"
            end if
            allocate (s%values(0), s%point_fill(0))
            allocate (grown(size(c%series) + 1))
            grown(1:size(c%series)) = c%series
            grown(size(grown)) = s
            call move_alloc(grown, c%series)
        end subroutine series

        subroutine local_table(t)
            !! The chart's own table: categories in the first column, the
            !! series' names in the header row and their values below.
            integer, intent(in) :: t
            integer :: rows, r, cell, col, n, j, hdr
            real(dp), allocatable :: v(:, :)
            type(label_t), allocatable :: cats(:)
            character(len=16) :: buf
            if (t == 0) return
            rows = find(x, t, "table-rows")
            if (rows == 0) rows = t
            n = 0
            r = x%nodes(rows)%first
            do while (r > 0)
                if (x%nodes(r)%kind == XML_ELEMENT) then
                    if (xml_local(x, r) == "table-row") n = n + 1
                end if
                r = x%nodes(r)%next
            end do
            allocate (v(n, max(1, size(c%series))), cats(n))
            v = ieee_value(1.0_dp, ieee_quiet_nan)
            n = 0
            r = x%nodes(rows)%first
            do while (r > 0)
                if (x%nodes(r)%kind == XML_ELEMENT) then
                    if (xml_local(x, r) == "table-row") then
                        n = n + 1
                        col = 0
                        cell = x%nodes(r)%first
                        do while (cell > 0)
                            if (x%nodes(cell)%kind == XML_ELEMENT) then
                                if (xml_local(x, cell) == "table-cell") then
                                    col = col + 1
                                    if (col == 1) then
                                        cats(n)%s = xml_content(x, find(x, cell, "p"))
                                    else if (col - 1 <= size(v, 2)) then
                                        if (len(xml_attr(x, cell, "office:value")) > 0) &
                                            v(n, col - 1) = num(xml_attr(x, cell, "office:value"))
                                    end if
                                end if
                            end if
                            cell = x%nodes(cell)%next
                        end do
                        if (col == 0) cats(n)%s = ""
                    end if
                end if
                r = x%nodes(r)%next
            end do
            c%categories = cats
            ! the series' names: the header row's cells after the first
            hdr = find(x, find(x, t, "table-header-rows"), "table-row")
            col = 0
            if (hdr > 0) then
                cell = x%nodes(hdr)%first
                do while (cell > 0)
                    if (x%nodes(cell)%kind == XML_ELEMENT) then
                        col = col + 1
                        if (col >= 2 .and. col - 1 <= size(c%series)) &
                            c%series(col - 1)%name = xml_content(x, find(x, cell, "p"))
                    end if
                    cell = x%nodes(cell)%next
                end do
            end if
            do j = 1, size(c%series)
                c%series(j)%values = v(:, min(j, size(v, 2)))
                if (allocated(c%series(j)%point_fill)) deallocate (c%series(j)%point_fill)
                allocate (c%series(j)%point_fill(n))
                c%series(j)%point_fill = -1
                if (len(c%series(j)%name) == 0) then
                    write (buf, '(a, i0)') "Series", j
                    c%series(j)%name = trim(buf)
                end if
            end do
            ! scatter charts: the first column holds the x values
            if (c%kind == CHART_SCATTER) then
                c%numeric_categories = .true.
                do j = 1, size(c%series)
                    allocate (c%series(j)%x(n))
                    do r = 1, n
                        c%series(j)%x(r) = num(cats(r)%s)
                    end do
                end do
            end if
        end subroutine local_table

        function prop(node, element, name) result(v)
            !! Property `name` of the style the element names (chart:style-name).
            integer, intent(in) :: node
            character(*), intent(in) :: element, name
            character(len=:), allocatable :: v
            integer :: s, p
            v = ""
            s = style_of(xml_attr(x, node, "chart:style-name"))
            if (s == 0) return
            p = find(x, s, element)
            if (p == 0) return
            v = xml_attr(x, p, name)
        end function prop

        integer function style_of(name) result(s)
            character(*), intent(in) :: name
            integer :: styles
            s = 0
            if (len(name) == 0) return
            styles = find(x, x%root, "automatic-styles")
            s = x%nodes(max(styles, 1))%first
            if (styles == 0) s = 0
            do while (s > 0)
                if (x%nodes(s)%kind == XML_ELEMENT) then
                    if (xml_local(x, s) == "style" .and. xml_attr(x, s, "style:name") == name) return
                end if
                s = x%nodes(s)%next
            end do
        end function style_of

    end subroutine odf_chart_read

    integer function find(x, node, local) result(c)
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: node
        character(*), intent(in) :: local
        c = 0
        if (node <= 0) return
        c = x%nodes(node)%first
        do while (c > 0)
            if (x%nodes(c)%kind == XML_ELEMENT) then
                if (xml_local(x, c) == local) return
            end if
            c = x%nodes(c)%next
        end do
    end function find

    recursive integer function find_deep(x, node, local) result(c)
        !! The first element of that local name below node, depth first.
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: node
        character(*), intent(in) :: local
        integer :: k
        c = 0
        if (node <= 0) return
        k = x%nodes(node)%first
        do while (k > 0)
            if (x%nodes(k)%kind == XML_ELEMENT) then
                if (xml_local(x, k) == local) then
                    c = k
                    return
                end if
                c = find_deep(x, k, local)
                if (c > 0) return
            end if
            k = x%nodes(k)%next
        end do
    end function find_deep

    real(dp) function num(s) result(v)
        character(*), intent(in) :: s
        integer :: ios
        v = 0
        if (len_trim(s) == 0) return
        read (s, *, iostat=ios) v
        if (ios /= 0) v = 0
    end function num

end module fortodf_chart
