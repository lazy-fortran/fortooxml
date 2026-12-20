module ooxml_chart
    !! DrawingML charts (c:chartSpace parts of Excel, PowerPoint and Word)
    !! read into the common chart model: the first chart group's type and
    !! grouping with the series of all groups, cached categories and values,
    !! series and point colours, axes, title and legend. Scheme colours
    !! resolve through the document's theme colours.
    use iso_fortran_env, only: dp => real64
    use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan
    use fortstd, only: status_t
    use fortstd_xml, only: xml_doc_t, xml_parse, xml_attr, xml_local, xml_content, XML_ELEMENT
    use fortdoc_chart
    implicit none
    private

    public :: chart_read

contains

    subroutine chart_read(text, theme, c, st)
        !! The chart of a chart part's XML; theme holds dk1, lt1, dk2, lt2,
        !! accent1..6, hlink, folHlink (0xRRGGBB).
        character(*), intent(in) :: text
        integer, intent(in) :: theme(12)
        type(chart_t), intent(out) :: c
        type(status_t), intent(out) :: st
        type(xml_doc_t) :: x
        integer :: chart, plot, g, e, ax, n_val, sz
        logical :: first_group, titled
        character(len=:), allocatable :: cat_cache_format, val_cache_format
        call xml_parse(text, x, st)
        if (.not. st%ok()) return
        cat_cache_format = ""
        val_cache_format = ""
        allocate (c%series(0), c%categories(0))
        c%palette = theme(5:10)
        c%title = ""
        ! the chart's text size (hundredths of a point)
        sz = int(num(attr0(x, find(x, find(x, find(x, find(x, x%root, "txPr"), "p"), "pPr"), "defRPr"), "sz")))
        if (sz > 0) c%text_size = sz / 100.0
        e = find(x, x%root, "spPr")
        if (e > 0) call fill_of(x, e, theme, c%area_fill, c%area_line)
        chart = find(x, x%root, "chart")
        if (chart == 0) return
        e = find(x, chart, "title")
        titled = e > 0
        if (.not. titled .and. val(x, find(x, chart, "autoTitleDeleted")) == "0") c%title = "?"
        if (e > 0) then
            c%title = rich_text(x, find(x, e, "tx"))
            if (len(c%title) == 0) c%title = "?"
        end if
        if (val(x, find(x, chart, "autoTitleDeleted")) == "1") c%title = ""
        e = find(x, chart, "legend")
        c%legend = LEGEND_NONE
        if (e > 0) then
            select case (val(x, find(x, e, "legendPos")))
            case ("l"); c%legend = LEGEND_LEFT
            case ("t"); c%legend = LEGEND_TOP
            case ("b"); c%legend = LEGEND_BOTTOM
            case default; c%legend = LEGEND_RIGHT
            end select
        end if
        plot = find(x, chart, "plotArea")
        if (plot == 0) return
        ! the plot area placed by hand, from the chart's edges
        e = find(x, find(x, plot, "layout"), "manualLayout")
        if (e > 0) then
            if (val(x, find(x, e, "xMode")) == "edge" .and. val(x, find(x, e, "yMode")) == "edge" .and. &
                find(x, e, "w") > 0 .and. find(x, e, "h") > 0) c%plot = real([num(val(x, find(x, e, "x"))), &
                num(val(x, find(x, e, "y"))), num(val(x, find(x, e, "w"))), num(val(x, find(x, e, "h")))])
        end if
        e = find(x, plot, "spPr")
        if (e > 0) call fill_of(x, e, theme, c%plot_fill, sz)
        first_group = .true.
        n_val = 0
        g = x%nodes(plot)%first
        do while (g > 0)
            if (x%nodes(g)%kind == XML_ELEMENT) then
                select case (xml_local(x, g))
                case ("barChart", "bar3DChart", "lineChart", "line3DChart", "pieChart", "pie3DChart", "ofPieChart", &
                    "doughnutChart", "areaChart", "area3DChart", "scatterChart", "radarChart", "bubbleChart", &
                    "stockChart", "surfaceChart", "surface3DChart")
                    if (first_group) call group_kind(g)
                    first_group = .false.
                    call group_series(g)
                case ("catAx", "dateAx", "serAx")
                    call axis(g, c%cat_axis)
                    c%cat_axis%date = xml_local(x, g) == "dateAx"
                case ("valAx")
                    n_val = n_val + 1
                    ! scatter charts: the first value axis is the x axis
                    if (c%kind == CHART_SCATTER .and. n_val == 1) then
                        call axis(g, c%cat_axis)
                    else
                        call axis(g, c%val_axis)
                    end if
                end select
            end if
            g = x%nodes(g)%next
        end do
        ! source-linked formats: those of the cached categories and values
        if (.not. allocated(c%cat_axis%num_fmt)) c%cat_axis%num_fmt = ""
        if (.not. allocated(c%val_axis%num_fmt)) c%val_axis%num_fmt = ""
        if (len(c%cat_axis%num_fmt) == 0) c%cat_axis%num_fmt = cat_cache_format
        if (len(c%val_axis%num_fmt) == 0) c%val_axis%num_fmt = val_cache_format
        ! a date axis runs from the earliest date
        if (c%cat_axis%date .and. c%numeric_categories) call date_order()
        ! points vary their colours only in pies and charts of one series
        if (c%kind /= CHART_PIE .and. c%kind /= CHART_DOUGHNUT .and. size(c%series) > 1) c%vary_colors = .false.
        ! a title without text names the only series
        if (c%title == "?") then
            c%title = ""
            if (size(c%series) == 1) c%title = c%series(1)%name
        end if

    contains

        subroutine date_order()
            !! Categories and the points of every series in date order.
            integer :: i, j, n, k
            integer, allocatable :: order(:)
            real(dp), allocatable :: key(:)
            n = size(c%categories)
            allocate (order(n), key(n))
            do i = 1, n
                order(i) = i
                key(i) = num(c%categories(i)%s)
            end do
            do i = 2, n
                j = i
                do while (j > 1)
                    if (key(order(j - 1)) <= key(order(j))) exit
                    order(j - 1:j) = [order(j), order(j - 1)]
                    j = j - 1
                end do
            end do
            c%categories = c%categories(order)
            do k = 1, size(c%series)
                if (size(c%series(k)%values) /= n) cycle
                c%series(k)%values = c%series(k)%values(order)
                if (allocated(c%series(k)%point_fill)) then
                    if (size(c%series(k)%point_fill) == n) c%series(k)%point_fill = c%series(k)%point_fill(order)
                end if
            end do
        end subroutine date_order

        subroutine group_kind(g)
            integer, intent(in) :: g
            select case (xml_local(x, g))
            case ("barChart", "bar3DChart")
                c%kind = CHART_COLUMN
                if (val(x, find(x, g, "barDir")) == "bar") c%kind = CHART_BAR
            case ("lineChart", "line3DChart", "stockChart")
                c%kind = CHART_LINE
            case ("pieChart", "pie3DChart", "ofPieChart")
                c%kind = CHART_PIE
            case ("doughnutChart")
                c%kind = CHART_DOUGHNUT
                if (find(x, g, "holeSize") > 0) c%hole = int(num(val(x, find(x, g, "holeSize"))))
            case ("areaChart", "area3DChart")
                c%kind = CHART_AREA
            case ("scatterChart", "bubbleChart")
                c%kind = CHART_SCATTER
            case ("radarChart")
                c%kind = CHART_RADAR
            case default
                c%kind = CHART_OTHER
            end select
            select case (val(x, find(x, g, "grouping")))
            case ("stacked"); c%grouping = GROUP_STACKED
            case ("percentStacked"); c%grouping = GROUP_PERCENT
            case default; c%grouping = GROUP_CLUSTERED
            end select
            ! varyColors defaults to true where the element is empty
            if (find(x, g, "varyColors") > 0) c%vary_colors = val(x, find(x, g, "varyColors")) /= "0"
            if (find(x, g, "gapWidth") > 0) c%gap = int(num(val(x, find(x, g, "gapWidth"))))
            if (find(x, g, "overlap") > 0) c%overlap = int(num(val(x, find(x, g, "overlap"))))
            if (c%kind == CHART_BAR .or. c%kind == CHART_COLUMN) then
                if (c%grouping /= GROUP_CLUSTERED .and. find(x, g, "overlap") == 0) c%overlap = 100
            end if
        end subroutine group_kind

        subroutine group_series(g)
            integer, intent(in) :: g
            integer :: s, k, p, idx, line
            type(series_t) :: ser
            type(series_t), allocatable :: grown(:)
            type(label_t), allocatable :: cats(:)
            logical :: line_kind
            character(len=24) :: buf
            line_kind = any(xml_local(x, g) == [character(16) :: "lineChart", "line3DChart", "scatterChart", &
                "radarChart", "stockChart"])
            s = x%nodes(g)%first
            do while (s > 0)
                if (x%nodes(s)%kind == XML_ELEMENT) then
                    if (xml_local(x, s) == "ser") then
                        ser = series_t()
                        ser%idx = size(c%series)
                        if (find(x, s, "idx") > 0) ser%idx = int(num(val(x, find(x, s, "idx"))))
                        ser%name = rich_text(x, find(x, s, "tx"))
                        if (len(ser%name) == 0) then
                            write (buf, '(a, i0)') "Series", size(c%series) + 1
                            ser%name = trim(buf)
                        end if
                        e = find(x, s, "spPr")
                        if (e > 0) then
                            call fill_of(x, e, theme, ser%fill, line)
                            ser%line = line
                            if (find(x, find(x, e, "ln"), "noFill") > 0) ser%no_line = .true.
                            if (len(attr0(x, find(x, e, "ln"), "w")) > 0) &
                                ser%line_width = real(num(attr0(x, find(x, e, "ln"), "w")) / 12700.0)
                            ! a line series' colour is its line's
                            if (line_kind .and. ser%line >= 0) ser%fill = ser%line
                        end if
                        ser%markers = line_kind
                        if (val(x, find(x, find(x, s, "marker"), "symbol")) == "none") ser%markers = .false.
                        if (xml_local(x, g) == "scatterChart") then
                            if (index(val(x, find(x, g, "scatterStyle")), "Marker") == 0 .and. &
                                val(x, find(x, g, "scatterStyle")) /= "" .and. &
                                find(x, find(x, s, "marker"), "symbol") == 0) ser%markers = .false.
                        end if
                        if (xml_local(x, g) == "lineChart" .and. find(x, s, "marker") == 0) &
                            ser%markers = val(x, find(x, g, "marker")) /= "0"
                        ser%smooth = val(x, find(x, s, "smooth")) == "1"
                        call numbers(find(x, s, "val"), ser%values)
                        if (find(x, s, "yVal") > 0) call numbers(find(x, s, "yVal"), ser%values)
                        if (find(x, s, "xVal") > 0) then
                            call numbers(find(x, s, "xVal"), ser%x)
                            if (size(c%categories) == 0) then
                                call labels(find(x, s, "xVal"), cats)
                                c%categories = cats
                                e = find(x, s, "xVal")
                                c%numeric_categories = find(x, e, "numRef") > 0 .or. find(x, e, "numLit") > 0
                                cat_cache_format = xml_content(x, find(x, find(x, find(x, e, "numRef"), "numCache"), &
                                    "formatCode"))
                            end if
                        end if
                        if (find(x, s, "cat") > 0 .and. size(c%categories) == 0) then
                            call labels(find(x, s, "cat"), cats)
                            c%categories = cats
                            e = find(x, s, "cat")
                            c%numeric_categories = find(x, e, "numRef") > 0 .or. find(x, e, "numLit") > 0
                            cat_cache_format = xml_content(x, find(x, find(x, find(x, e, "numRef"), "numCache"), &
                                "formatCode"))
                            if (len(cat_cache_format) == 0) cat_cache_format = xml_content(x, &
                                find(x, find(x, e, "numLit"), "formatCode"))
                        end if
                        if (len(val_cache_format) == 0) val_cache_format = xml_content(x, find(x, find(x, &
                            find(x, find(x, s, "val"), "numRef"), "numCache"), "formatCode"))
                        ! data labels: the series', else the chart group's
                        e = find(x, s, "dLbls")
                        if (e == 0) e = find(x, g, "dLbls")
                        if (e > 0 .and. val(x, find(x, e, "delete")) /= "1") then
                            ser%label_value = val(x, find(x, e, "showVal")) == "1"
                            ser%label_percent = val(x, find(x, e, "showPercent")) == "1"
                            ser%label_category = val(x, find(x, e, "showCatName")) == "1"
                        end if
                        if (find(x, s, "explosion") > 0) ser%explosion = int(num(val(x, find(x, s, "explosion"))))
                        allocate (ser%point_explosion(size(ser%values)))
                        ser%point_explosion = -1
                        allocate (ser%point_fill(size(ser%values)))
                        ser%point_fill = -1
                        p = x%nodes(s)%first
                        do while (p > 0)
                            if (x%nodes(p)%kind == XML_ELEMENT) then
                                if (xml_local(x, p) == "dPt") then
                                    idx = int(num(val(x, find(x, p, "idx")))) + 1
                                    if (idx >= 1 .and. idx <= size(ser%point_fill) .and. find(x, p, "spPr") > 0) &
                                        call fill_of(x, find(x, p, "spPr"), theme, ser%point_fill(idx), k)
                                    if (idx >= 1 .and. idx <= size(ser%point_explosion) .and. &
                                        find(x, p, "explosion") > 0) &
                                        ser%point_explosion(idx) = int(num(val(x, find(x, p, "explosion"))))
                                end if
                            end if
                            p = x%nodes(p)%next
                        end do
                        allocate (grown(size(c%series) + 1))
                        grown(1:size(c%series)) = c%series
                        grown(size(grown)) = ser
                        call move_alloc(grown, c%series)
                    end if
                end if
                s = x%nodes(s)%next
            end do
        end subroutine group_series

        subroutine numbers(ref, v)
            !! The cached values of c:val, c:xVal or c:yVal (NaN where missing).
            integer, intent(in) :: ref
            real(dp), allocatable, intent(out) :: v(:)
            integer :: cache, p, n, idx
            cache = find(x, find(x, ref, "numRef"), "numCache")
            if (cache == 0) cache = find(x, ref, "numLit")
            if (cache == 0) cache = find(x, find(x, ref, "strRef"), "strCache")
            n = int(num(val(x, find(x, cache, "ptCount"))))
            p = x%nodes(max(cache, 1))%first
            if (cache == 0) p = 0
            ! points may outnumber ptCount in broken files
            do while (p > 0)
                if (x%nodes(p)%kind == XML_ELEMENT) then
                    if (xml_local(x, p) == "pt") n = max(n, int(num(xml_attr(x, p, "idx"))) + 1)
                end if
                p = x%nodes(p)%next
            end do
            allocate (v(n))
            v = ieee_value(1.0_dp, ieee_quiet_nan)
            if (cache == 0) return
            p = x%nodes(cache)%first
            do while (p > 0)
                if (x%nodes(p)%kind == XML_ELEMENT) then
                    if (xml_local(x, p) == "pt") then
                        idx = int(num(xml_attr(x, p, "idx"))) + 1
                        if (idx >= 1 .and. idx <= n) v(idx) = num(xml_content(x, find(x, p, "v")))
                    end if
                end if
                p = x%nodes(p)%next
            end do
        end subroutine numbers

        subroutine labels(ref, out)
            !! The cached category labels of c:cat (strings, numbers, or the
            !! first level of multi-level labels).
            integer, intent(in) :: ref
            type(label_t), allocatable, intent(out) :: out(:)
            integer :: cache, p, n, idx
            cache = find(x, find(x, ref, "strRef"), "strCache")
            if (cache == 0) cache = find(x, find(x, ref, "numRef"), "numCache")
            if (cache == 0) cache = find(x, ref, "strLit")
            if (cache == 0) cache = find(x, ref, "numLit")
            if (cache == 0) cache = find(x, find(x, find(x, ref, "multiLvlStrRef"), "multiLvlStrCache"), "lvl")
            n = int(num(val(x, find(x, cache, "ptCount"))))
            if (cache > 0) then
                p = x%nodes(cache)%first
                do while (p > 0)
                    if (x%nodes(p)%kind == XML_ELEMENT) then
                        if (xml_local(x, p) == "pt") n = max(n, int(num(xml_attr(x, p, "idx"))) + 1)
                    end if
                    p = x%nodes(p)%next
                end do
            end if
            allocate (out(n))
            do idx = 1, n
                out(idx)%s = ""
            end do
            if (cache == 0) return
            p = x%nodes(cache)%first
            do while (p > 0)
                if (x%nodes(p)%kind == XML_ELEMENT) then
                    if (xml_local(x, p) == "pt") then
                        idx = int(num(xml_attr(x, p, "idx"))) + 1
                        if (idx >= 1 .and. idx <= n) out(idx)%s = xml_content(x, find(x, p, "v"))
                    end if
                end if
                p = x%nodes(p)%next
            end do
        end subroutine labels

        subroutine axis(node, a)
            integer, intent(in) :: node
            type(axis_t), intent(inout) :: a
            integer :: s
            a%shown = val(x, find(x, node, "delete")) /= "1"
            a%gridlines = find(x, node, "majorGridlines") > 0
            s = find(x, node, "scaling")
            if (find(x, s, "min") > 0) then
                a%auto_min = .false.
                a%min = num(val(x, find(x, s, "min")))
            end if
            if (find(x, s, "max") > 0) then
                a%auto_max = .false.
                a%max = num(val(x, find(x, s, "max")))
            end if
            if (find(x, node, "majorUnit") > 0) then
                a%auto_major = .false.
                a%major = num(val(x, find(x, node, "majorUnit")))
            end if
            a%num_fmt = attr0(x, find(x, node, "numFmt"), "formatCode")
            ! a source-linked format is the cached data's, where it has one
            if (attr0(x, find(x, node, "numFmt"), "sourceLinked") == "1") a%num_fmt = ""
            a%title = ""
            if (find(x, node, "title") > 0) a%title = rich_text(x, find(x, find(x, node, "title"), "tx"))
            a%labels = val(x, find(x, node, "tickLblPos")) /= "none"
        end subroutine axis

    end subroutine chart_read

    subroutine fill_of(x, sppr, theme, fill, line)
        !! The solid fill and line colour of c:spPr (-1 automatic, -2 none).
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: sppr, theme(12)
        integer, intent(inout) :: fill, line
        integer :: f, ln
        f = find(x, sppr, "solidFill")
        if (f > 0) fill = color_of(x, f, theme)
        if (find(x, sppr, "noFill") > 0) fill = -2
        ln = find(x, sppr, "ln")
        if (ln > 0) then
            f = find(x, ln, "solidFill")
            if (f > 0) line = color_of(x, f, theme)
            if (find(x, ln, "noFill") > 0) line = -2
        end if
    end subroutine fill_of

    integer function color_of(x, fill, theme) result(rgb)
        !! a:srgbClr or a:schemeClr (with lumMod, lumOff, shade, tint) of a fill.
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: fill, theme(12)
        integer :: e, m, ch(3), j, ios
        real :: lmod, loff, shade, tint
        character(len=:), allocatable :: hex
        rgb = -1
        e = x%nodes(fill)%first
        do while (e > 0)
            if (x%nodes(e)%kind == XML_ELEMENT) exit
            e = x%nodes(e)%next
        end do
        if (e == 0) return
        select case (xml_local(x, e))
        case ("srgbClr")
            hex = xml_attr(x, e, "val")
            read (hex, '(z6)', iostat=ios) rgb
            if (ios /= 0) rgb = -1
        case ("schemeClr")
            select case (xml_attr(x, e, "val"))
            case ("dk1", "tx1"); rgb = theme(1)
            case ("lt1", "bg1"); rgb = theme(2)
            case ("dk2", "tx2"); rgb = theme(3)
            case ("lt2", "bg2"); rgb = theme(4)
            case ("accent1"); rgb = theme(5)
            case ("accent2"); rgb = theme(6)
            case ("accent3"); rgb = theme(7)
            case ("accent4"); rgb = theme(8)
            case ("accent5"); rgb = theme(9)
            case ("accent6"); rgb = theme(10)
            case ("hlink"); rgb = theme(11)
            case ("folHlink"); rgb = theme(12)
            end select
        case ("prstClr")
            select case (xml_attr(x, e, "val"))
            case ("black"); rgb = 0
            case ("white"); rgb = int(z'FFFFFF')
            case ("red"); rgb = int(z'FF0000')
            case ("green"); rgb = int(z'008000')
            case ("blue"); rgb = int(z'0000FF')
            case ("yellow"); rgb = int(z'FFFF00')
            case ("gray", "grey"); rgb = int(z'808080')
            end select
        case ("sysClr")
            hex = xml_attr(x, e, "lastClr")
            read (hex, '(z6)', iostat=ios) rgb
            if (ios /= 0) rgb = -1
        end select
        if (rgb < 0) return
        lmod = 1.0
        loff = 0.0
        shade = 1.0
        tint = 1.0
        m = x%nodes(e)%first
        do while (m > 0)
            if (x%nodes(m)%kind == XML_ELEMENT) then
                select case (xml_local(x, m))
                case ("lumMod"); lmod = real(num(xml_attr(x, m, "val"))) / 100000.0
                case ("lumOff"); loff = real(num(xml_attr(x, m, "val"))) / 100000.0
                case ("shade"); shade = real(num(xml_attr(x, m, "val"))) / 100000.0
                case ("tint"); tint = real(num(xml_attr(x, m, "val"))) / 100000.0
                end select
            end if
            m = x%nodes(m)%next
        end do
        ch = [ishft(rgb, -16), iand(ishft(rgb, -8), 255), iand(rgb, 255)]
        do j = 1, 3
            ch(j) = nint(ch(j) * lmod + 255 * loff)
            ch(j) = nint(ch(j) * shade)
            ch(j) = nint(255 - (255 - ch(j)) * tint)
            ch(j) = max(0, min(255, ch(j)))
        end do
        rgb = ior(ior(ishft(ch(1), 16), ishft(ch(2), 8)), ch(3))
    end function color_of

    function rich_text(x, tx) result(s)
        !! The text of c:tx: rich text paragraphs, else a string reference's cache.
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: tx
        character(len=:), allocatable :: s
        integer :: rich, p
        s = ""
        if (tx <= 0) return
        rich = find(x, tx, "rich")
        if (rich > 0) then
            p = x%nodes(rich)%first
            do while (p > 0)
                if (x%nodes(p)%kind == XML_ELEMENT) then
                    if (xml_local(x, p) == "p") then
                        if (len(s) > 0) s = s // achar(10)
                        s = s // xml_content(x, p)
                    end if
                end if
                p = x%nodes(p)%next
            end do
            return
        end if
        p = find(x, find(x, find(x, tx, "strRef"), "strCache"), "pt")
        if (p > 0) then
            s = xml_content(x, find(x, p, "v"))
            return
        end if
        s = xml_content(x, find(x, tx, "v"))
    end function rich_text

    integer function find(x, node, local) result(c)
        !! The first child element of that local name, 0 if none.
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

    function val(x, node) result(v)
        !! The val attribute of an element, "" without the element.
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: node
        character(len=:), allocatable :: v
        v = ""
        if (node <= 0) return
        v = xml_attr(x, node, "val")
    end function val

    function attr0(x, node, name) result(v)
        !! An attribute of an element, "" without the element.
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: node
        character(*), intent(in) :: name
        character(len=:), allocatable :: v
        v = ""
        if (node <= 0) return
        v = xml_attr(x, node, name)
    end function attr0

    real(dp) function num(s) result(v)
        character(*), intent(in) :: s
        integer :: ios
        v = 0
        if (len_trim(s) == 0) return
        read (s, *, iostat=ios) v
        if (ios /= 0) v = 0
    end function num

end module ooxml_chart
