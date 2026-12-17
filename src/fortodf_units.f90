module fortodf_units
    !! OpenDocument values in the common model's units: lengths ("2.5cm",
    !! "0.5in", "12pt", "3mm", "1pc", "10px") in twips, colours "#RRGGBB" as
    !! 0xRRGGBB, percentages as numbers.
    implicit none
    private
    public :: odf_twips, odf_percent, odf_color, odf_is_percent

contains

    integer function odf_twips(s) result(t)
        !! A length in twips (1/1440 inch), 0 for an empty or unknown value.
        character(*), intent(in) :: s
        real :: v, f
        integer :: k, ios
        character(len=:), allocatable :: num, unit
        t = 0
        if (len_trim(s) == 0) return
        k = len_trim(s)
        do while (k > 0)
            if (index("0123456789.-+", s(k:k)) > 0) exit
            k = k - 1
        end do
        if (k == 0) return
        num = s(1:k)
        unit = adjustl(s(k + 1:len_trim(s)))
        read (num, *, iostat=ios) v
        if (ios /= 0) return
        select case (unit)
        case ("cm"); f = 1440.0 / 2.54
        case ("mm"); f = 144.0 / 2.54
        case ("in", "inch"); f = 1440.0
        case ("pt", ""); f = 20.0
        case ("pc"); f = 240.0
        case ("px"); f = 15.0
        case default; f = 20.0
        end select
        t = nint(v * f)
    end function odf_twips

    logical function odf_is_percent(s)
        character(*), intent(in) :: s
        odf_is_percent = .false.
        if (len_trim(s) == 0) return
        odf_is_percent = s(len_trim(s):len_trim(s)) == "%"
    end function odf_is_percent

    real function odf_percent(s) result(p)
        !! The number of "115%" (115.0), 0 when not a percentage.
        character(*), intent(in) :: s
        integer :: ios
        p = 0.0
        if (.not. odf_is_percent(s)) return
        read (s(1:len_trim(s) - 1), *, iostat=ios) p
        if (ios /= 0) p = 0.0
    end function odf_percent

    integer function odf_color(s) result(c)
        !! "#RRGGBB" as 0xRRGGBB, -1 for "transparent", "auto" or none.
        character(*), intent(in) :: s
        integer :: ios
        c = -1
        if (len_trim(s) /= 7) return
        if (s(1:1) /= "#") return
        read (s(2:7), '(z6)', iostat=ios) c
        if (ios /= 0) c = -1
    end function odf_color

end module fortodf_units
