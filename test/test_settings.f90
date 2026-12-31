program test_settings
    !! xfce4-terminal's spellings: GDK colours with 4 hex digits per channel,
    !! Pango font names with the size in points at the end.
    use iso_c_binding, only: c_int, c_char, c_null_char
    use iso_fortran_env, only: int32
    use fortterm_settings, only: parse_colour, parse_font, read_settings, settings_t
    implicit none

    integer(int32) :: c
    logical :: ok
    character(len=:), allocatable :: family
    real :: points
    integer :: failures = 0
    type(settings_t) :: user

    interface
        integer(c_int) function setenv(name, value, overwrite) bind(C)
            import :: c_int, c_char
            character(kind=c_char), intent(in) :: name(*), value(*)
            integer(c_int), value :: overwrite
        end function setenv
    end interface

    call parse_colour("#aaaaaaaaaaaa", c, ok)
    call check(ok .and. c == int(z'FFAAAAAA', int32), "GDK grey")
    call parse_colour("#46468282b4b4", c, ok)
    call check(ok .and. c == int(z'FFB48246', int32), "GDK steel blue")
    call parse_colour("#1e1e1e", c, ok)
    call check(ok .and. c == int(z'FF1E1E1E', int32), "six digits")
    call parse_colour("grey", c, ok)
    call check(.not. ok, "names are not colours")
    call parse_font("More Perfect DOS VGA 15", family, points)
    call check(family == "More Perfect DOS VGA" .and. points == 15.0, "family and points")
    call parse_font("Monospace", family, points)
    call check(family == "Monospace" .and. points == 0.0, "no size")

    call check(setenv("XDG_CONFIG_HOME" // c_null_char, "test/config" // c_null_char, 1_c_int) == 0, &
        "configuration folder")
    call read_settings(user)
    call check(user%found .and. user%font_points == 12.0, "settings in xfconf's file")
    call check(.not. user%allow_bold, "bold text is not allowed")
    call check(user%have_cursor .and. user%own_cursor, "a cursor colour of the user's own")

    if (failures > 0) error stop "settings tests failed"
    print *, "fortterm settings tests passed"

contains

    subroutine check(good, what)
        logical, intent(in) :: good
        character(*), intent(in) :: what
        if (.not. good) then
            print *, "FAIL: ", what
            failures = failures + 1
        end if
    end subroutine check

end program test_settings
