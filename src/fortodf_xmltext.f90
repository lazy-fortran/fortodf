module fortodf_xmltext
    !! Text as OpenDocument content, shared by the editor and the writer.
    use fortstd, only: builder_t
    use fortstd_xml, only: xml_escape
    implicit none
    private
    public :: encode

contains

    function encode(t, tp) result(s)
        !! Text as ODF content: tabs, line breaks, and spaces as text:s where
        !! whitespace collapsing would drop them (at the start and after a
        !! space or line break).
        character(*), intent(in) :: t, tp
        character(len=:), allocatable :: s
        type(builder_t) :: b
        integer :: i, m
        logical :: after_space
        after_space = .true.
        i = 1
        do while (i <= len(t))
            select case (t(i:i))
            case (achar(9))
                call b%add("<" // tp // ":tab/>")
                after_space = .false.
                i = i + 1
            case (achar(10))
                call b%add("<" // tp // ":line-break/>")
                after_space = .true.
                i = i + 1
            case (" ")
                m = verify(t(i:), " ") - 1
                if (m < 0) m = len(t) - i + 1
                if (.not. after_space) then
                    call b%add(" ")
                    i = i + 1
                    m = m - 1
                end if
                if (m == 1) call b%add("<" // tp // ":s/>")
                if (m > 1) call b%add("<" // tp // ':s ' // tp // ':c="' // itoa(m) // '"/>')
                i = i + m
                after_space = .true.
            case default
                ! XML 1.0 has no other control characters
                if (iachar(t(i:i)) >= 32) call b%add(xml_escape(t(i:i)))
                after_space = .false.
                i = i + 1
            end select
        end do
        s = b%str()
    end function encode

    function itoa(i) result(s)
        integer, intent(in) :: i
        character(len=:), allocatable :: s
        character(len=16) :: buf
        write (buf, '(i0)') i
        s = trim(buf)
    end function itoa

end module fortodf_xmltext
