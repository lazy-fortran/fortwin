#if !defined(_WIN32) && !defined(__APPLE__)
program test_layouts
    !! The tables for FortOS against the keyboards of libxkbcommon.
    use iso_c_binding, only: c_int, c_char, c_null_char
    use fortwin_layouts, only: layout_keysyms, LAST_KEYCODE
    use fortwin_xkb, only: xkb_t, xkb_open_named, xkb_set_state, xkb_sym, xkb_close
    implicit none
    interface
        integer(c_int) function setenv(name, value, overwrite) bind(C, name="setenv")
            import :: c_int, c_char
            character(kind=c_char), intent(in) :: name(*), value(*)
            integer(c_int), value :: overwrite
        end function
    end interface
    integer, parameter :: SHIFT = 1, NUM_LOCK = 16, ALTGR = 128
    integer :: failures, checks

    failures = 0
    checks = 0
    call compare("us", .false.)
    call compare("de", .true.)
    if (failures > 0) error stop 1
    print '(a, i0, a)', "layouts: ", checks, " keys as in libxkbcommon"

contains

    subroutine compare(name, is_german)
        character(*), intent(in) :: name
        logical, intent(in) :: is_german
        type(xkb_t) :: k
        integer, allocatable :: table(:, :)
        integer :: code
        if (setenv("XKB_DEFAULT_LAYOUT" // c_null_char, name // c_null_char, 1_c_int) /= 0) error stop
        if (.not. xkb_open_named(k)) then
            print '(a)', "layouts: no libxkbcommon here, nothing to compare with"
            stop
        end if
        allocate (table(6, 8:LAST_KEYCODE))
        table = layout_keysyms(is_german)
        do code = lbound(table, 2), ubound(table, 2)
            if (table(1, code) == 0) cycle
            call check(k, name, code, table(:, code), 1, 0)
            if (code >= 79 .and. code <= 91) then
                call check(k, name, code, table(:, code), 2, NUM_LOCK)
                cycle
            end if
            call check(k, name, code, table(:, code), 2, SHIFT)
            if (is_german .and. table(5, code) /= 0) call check(k, name, code, table(:, code), 5, ALTGR)
        end do
        call xkb_close(k)
    end subroutine compare

    subroutine check(k, name, code, syms, column, state)
        type(xkb_t), intent(inout) :: k
        character(*), intent(in) :: name
        integer, intent(in) :: code, syms(:), column, state
        integer :: expected
        call xkb_set_state(k, state)
        expected = xkb_sym(k, code)
        checks = checks + 1
        if (syms(column) == expected) return
        failures = failures + 1
        print '(2a, i4, a, i4, 2(a, z8.8))', name, " key", code, " state", state, ": ", syms(column), &
            " instead of ", expected
    end subroutine check
end program test_layouts
#else
program test_layouts
end program test_layouts
#endif
