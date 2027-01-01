program test_native
#ifdef FORTWIN_FORTOS
    use iso_c_binding, only: c_int
    use iso_fortran_env, only: int8, int64
    use fortstd_system, only: time_steady
    use fortwin_screen
    use fortwin_wire, only: message_t
    implicit none
    integer :: w, h
    integer(int8), allocatable :: pixels(:,:,:)
    type(message_t) :: event
    integer :: areas(4,2)
    integer(int64) :: before
    logical :: got, moved, clicked
    if (.not. screen_open(w, h)) stop 1
    allocate (pixels(4, w, h))
    pixels(1,:,:) = 37
    pixels(2,:,:) = 123
    pixels(3,:,:) = 79
    pixels(4,:,:) = -1
    pixels(1,w/2+1:,:) = 92
    pixels(2,w/2+1:,:) = 41
    pixels(3,w/2+1:,:) = 107
    areas(:,1) = [0, 0, w/2, h]
    areas(:,2) = [w/2, 0, w-w/2, h]
    call screen_present(pixels, areas)
    moved = .false.
    clicked = .false.
    do
        before = time_steady()
        if (screen_wait(2000_c_int, -1_c_int)) stop 3
        if (time_steady() - before >= 2000000000_int64) stop 4
        call screen_next(event, got)
        if (.not. got) exit
        if (event%verb == 'pointer') moved = all(event%n(1:2) == [w/2+30, h/2+7])
        if (event%verb == 'down') clicked = all(event%n(1:3) == [1, w/2+30, h/2+7])
        if (event%verb == 'code' .and. all(event%n(1:2) == [103, 1])) exit
    end do
    call screen_close()
    if (.not. got .or. .not. moved .or. .not. clicked) stop 2
    print '(a)', 'FortWin screen, pointer, click and key OK'
#else
    use iso_c_binding, only: c_int8_t, c_int, c_ptr, c_associated
    use fortwin
#if defined(_WIN32) || defined(__APPLE__)
    implicit none
    type(window_t) :: w
    type(win_event_t) :: e
    integer(c_int8_t), allocatable :: pixels(:,:,:)
    character(:), allocatable :: previous
    integer :: n
    logical :: ready
    interface
        integer(c_int) function test_shown(window, x, y) bind(C)
            import :: c_ptr, c_int
            type(c_ptr), value :: window
            integer(c_int), value :: x, y
        end function test_shown
    end interface
    if (.not. win_open(w, "Fortwin native test", 320, 240, visible=.false.)) &
        error stop "native window opens"
    if (w%width <= 0 .or. w%height <= 0 .or. w%scale <= 0) error stop "native size"
    if (.not. c_associated(win_native_handle(w))) error stop "native parent handle"
    allocate(pixels(4,w%width,w%height))
    pixels = 0
    pixels(1,:,:) = 127
    pixels(4,:,:) = -1
    call win_present_pixels(w, pixels)
    call check_areas()
    previous = win_clipboard_get(w)
    call win_clipboard_set(w, "Photo äöü - 測試")
    if (win_clipboard_get(w) /= "Photo äöü - 測試") error stop "Unicode clipboard"
    call win_clipboard_set(w, "Photo", html="<b>Photo äöü</b>")
#ifdef __APPLE__
    if (win_clipboard_html(w) /= "<b>Photo äöü</b>") error stop "HTML clipboard"
#else
    if (win_clipboard_html(w) /= "") error stop "HTML clipboard"
#endif
    call win_clipboard_set(w, previous)
    call win_set_title(w, "Fortwin native resized")
    call win_set_cursor(w, WIN_CURSOR_TEXT)
    call win_set_cursor(w, WIN_CURSOR_POINTER)
    call win_set_cursor(w, WIN_CURSOR_DEFAULT)
    call win_set_size(w, 400, 300)
    do n = 1, 100
        ready = win_next_event(w, e)
        if (w%width == 400 .and. w%height == 300) exit
        call win_wait(w, 0.01)
    end do
    if (w%width /= 400 .or. w%height /= 300) error stop "native resize"
    call win_send_key(w, iachar("o"), 4)
    ready = .false.
    do n = 1, 100
        if (.not. win_next_event(w, e)) cycle
        if (e%kind /= WIN_EV_KEY_DOWN) cycle
        ready = e%codepoint == iachar("o") .and. e%mods == WIN_MOD_CTRL
        exit
    end do
    if (.not. ready) error stop "native key delivery"
    call win_wake()
    call win_wait(w, 0.01)
    call win_close(w)
    if (c_associated(win_native_handle(w))) error stop "closed parent handle"
    print '(a)', "Native window, bitmap, Unicode clipboard resize and key delivery passed"

contains

    subroutine check_areas()
        !! Only the named areas are copied, and every picture is whole all the
        !! same, whichever buffer it is in.
        integer :: areas(4, 2), frame, k, x, y, wrong
#ifdef _WIN32
        call win_set_visible(w, .true.) ! a hidden window has no pixels to read
        do k = 1, 50
            if (.not. win_next_event(w, e)) call win_wait(w, 0.01)
        end do
#endif
        do frame = 1, 9
            areas(:, 1) = [13 * frame, 17 * frame, 40, 70]
            areas(:, 2) = [w%width - 20 * frame, 3, 20 * frame, 31 + frame]
            do k = 1, 2
                associate (a => areas(:, k))
                    pixels(1, a(1) + 1:a(1) + a(3), a(2) + 1:a(2) + a(4)) = int(10 * frame + k, c_int8_t)
                    pixels(2, a(1) + 1:a(1) + a(3), a(2) + 1:a(2) + a(4)) = int(100 - frame, c_int8_t)
                    pixels(3, a(1) + 1:a(1) + a(3), a(2) + 1:a(2) + a(4)) = int(-k, c_int8_t)
                end associate
            end do
            call win_present_pixels(w, pixels, areas)
            wrong = 0
            do y = 0, w%height - 1, 5
                do x = 0, w%width - 1, 7
                    if (test_shown(win_native_handle(w), int(x, c_int), int(y, c_int)) /= colour(x, y)) &
                        wrong = wrong + 1
                end do
            end do
            if (wrong > 0) then
                print '(a,i0,a,i0)', "picture ", frame, ", wrong pixels: ", wrong
                error stop "a picture of which only areas were copied"
            end if
        end do
        call win_present_pixels(w, pixels, areas(:, :0))
    end subroutine check_areas

    integer function colour(x, y)
        integer, intent(in) :: x, y
        integer :: c(3)
        c = iand(int(pixels(1:3, x + 1, y + 1)), 255)
        colour = 65536 * c(1) + 256 * c(2) + c(3)
    end function colour
#else
    implicit none
    print '(a)', "Native host test applies to Windows and macOS"
#endif
#endif
end program
