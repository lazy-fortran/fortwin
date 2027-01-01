#if !defined(_WIN32) && !defined(__APPLE__)
program test_desk
    !! A window inside a desktop: this program plays the desktop in a thread of
    !! its own and looks at what the window sends and reports.
    use iso_c_binding, only: c_ptr, c_null_ptr, c_int, c_char, c_null_char
    use iso_fortran_env, only: int8, int64
    use fortstd_status, only: status_t
    use fortstd_network
    use fortstd_parallel, only: background_t, background_start, background_wait
    use fortstd_system, only: file_read_all, folder_create_temporary, folder_remove_tree, time_sleep
    use fortwin
    use fortwin_keys, only: WIN_KEY_LEFT
    use fortwin_wire
    implicit none
    interface
        integer(c_int) function setenv(name, value, overwrite) bind(C, name="setenv")
            import :: c_int, c_char
            character(kind=c_char), intent(in) :: name(*), value(*)
            integer(c_int), value :: overwrite
        end function
    end interface
    type(listener_t), save :: listener
    type(background_t) :: desktop
    type(status_t) :: status
    type(window_t) :: win
    type(win_event_t) :: ev
    character(len=:), allocatable, save :: folder, seen
    integer, volatile, save :: frames_read = 0
    integer(int8) :: pixels(4, 3, 2)
    integer, save :: failures = 0, drag_version = 0
    integer :: k
    integer(int64) :: before, after, rate

    call split_messages()
    call folder_create_temporary("fortwin", folder, status)
    call check(status%ok(), "folder")
    call network_listen_local(listener, folder // "/desk", status)
    call check(status%ok(), "the desktop listens")
    if (setenv("FORTDESK" // c_null_char, folder // "/desk" // c_null_char, 1_c_int) /= 0) error stop
    call background_start(desktop, play_desktop, c_null_ptr)

    call check(win_open(win, "First title", 3, 2), "the window opens")
    call check(win%scale == 1.5, "it has the scale of the desktop")
    call expect(WIN_EV_RESIZE)
    call check(win%width == 640 .and. win%height == 480, "it gets the size the desktop chose")
    call expect(WIN_EV_LOOK)
    call check(ev%text == "classic", "and the look of the desktop")
    call expect(WIN_EV_BUTTON_DOWN)
    call check(ev%button == 3 .and. ev%x == 11.0 .and. ev%y == 12.0, "a click with its place")
    call expect(WIN_EV_WHEEL)
    call check(ev%wheel_x == 0.0 .and. ev%wheel_y == -1.0, "the wheel towards the user")
    call expect(WIN_EV_KEY_DOWN)
    call check(ev%key == WIN_KEY_LEFT .and. ev%mods == WIN_MOD_CTRL .and. ev%repeat, "a named key")
    call expect(WIN_EV_TEXT)
    call check(ev%text == "ü", "a typed letter")

    ! The desktop gives the first frame back only after the fourth was asked for
    do k = 1, 4
        pixels = int(k, int8)
        call win_present_pixels(win, pixels)
    end do
    ! From here only one line changes, but each file has older pictures than that
    pixels(:, :, 2) = 5_int8
    call win_present_pixels(win, pixels, reshape([0, 1, 3, 1], [4, 1]))
    call win_present_pixels(win, pixels, reshape([integer ::], [4, 0]))
    pixels(:, 2, 1) = 6_int8
    call win_present_pixels(win, pixels, reshape([1, 0, 1, 1], [4, 1]))
    call system_clock(before, rate)
    call win_wait(win, 0.3)
    call system_clock(after)
    call check(real(after - before) / real(rate) > 0.25, "a returned frame does not end the wait")
    call win_clipboard_set(win, "two" // achar(10) // "lines")
    call check(win_clipboard_get(win) == "of the desktop", "the clipboard comes from the desktop")
    call expect(WIN_EV_CLOSE)
    call win_close(win)
    call background_wait(desktop)
    call check(index(seen, "[open 3 2 5 First title][show 1][frame 1 3 2]=1[frame 2 3 2]=2[frame 3 3 2]=3" // &
        "[frame 1 3 2]=4[frame 2 3 2]=445 1 1[frame 3 3 2]=465 0 1[copy 1 two" // achar(10) // "lines][paste 1]") == 1, "all requests in their order: " // seen)
    call check_states()
    call check_strips()
    call check_squares()
    call check_spans()
    call check_drag()
    call check_return()
    call check_two_windows()
    call network_close(listener, status)
    call folder_remove_tree(folder, status)
    if (failures > 0) error stop 1
    print '(a)', "ok"

contains

    subroutine check_states()
        !! Version 2 of the messages: size, scale, keys and visibility in one state with a number.
        integer(int64) :: before, after, rate
        seen = ""
        call background_start(desktop, play_states, c_null_ptr)
        call check(win_open(win, "States", 3, 2), "the window opens again")
        call expect(WIN_EV_RESIZE)
        call check(win%width == 640 .and. win%height == 480 .and. win%scale == 1.5, "the first state")
        call expect(WIN_EV_FOCUS_IN)
        pixels = 1_int8
        call win_present_pixels(win, pixels)
        call expect(WIN_EV_RESIZE)
        call check(win%width == 640 .and. win%scale == 2.0, "another scale alone")
        pixels = 2_int8
        call win_present_pixels(win, pixels)
        call expect(WIN_EV_FOCUS_OUT)
        call check(win%hidden, "nobody sees it")
        call system_clock(before, rate)
        do k = 3, 9
            pixels = int(k, int8)
            call win_present_pixels(win, pixels)
        end do
        call system_clock(after)
        call check(real(after - before) / real(rate) < 0.5, "nobody waits for a desktop that shows nothing")
        call win_set_title(win, "painted")
        call expect(WIN_EV_EXPOSE)
        call check(.not. win%hidden, "it is seen again")
        call win_present_pixels(win, pixels, reshape([integer ::], [4, 0]))
        call expect(WIN_EV_CLOSE)
        call win_close(win)
        call background_wait(desktop)
        call check(seen == "[1 of 1][2 of 2][title][9 of 4]", "the pictures and their states: " // seen)
    end subroutine check_states

    subroutine check_two_windows()
        !! Who waits for one window hears at once of a letter for the other.
        type(window_t) :: second
        integer(int64) :: before, after, rate
        logical :: has_come
        call background_start(desktop, play_two_windows, c_null_ptr)
        call check(win_open(win, "One", 3, 2) .and. win_open(second, "Two", 3, 2), "two windows open")
        call expect(WIN_EV_FOCUS_OUT)
        call win_wait(second, 0.2)
        do while (win_next_event(second, ev))        ! its first state
        end do
        call system_clock(before, rate)
        call win_wait(win, 5.0)
        call system_clock(after)
        call check(real(after - before) / real(rate) < 3.0, "a letter for the other window ends the wait")
        has_come = .false.
        do while (win_next_event(second, ev))
            has_come = has_come .or. ev%kind == WIN_EV_TEXT
        end do
        call check(has_come, "and that window has it")
        call system_clock(before)
        call win_wait(win, 0.3)
        call system_clock(after)
        call check(real(after - before) / real(rate) > 0.25, "nothing more ends the next wait")
        call win_close(second)
        call win_close(win)
        call background_wait(desktop)
    end subroutine check_two_windows

    subroutine check_strips()
        !! A change above and one below leave the strips between them as they were.
        integer(int8), target :: tall(4, 2, 100)
        type(window_t) :: win
        integer :: k
        seen = ""
        call background_start(desktop, play_strips, c_null_ptr)
        call check(win_open(win, "Strips", 2, 100), "a tall window")
        tall = 1_int8
        call win_present_pixels(win, tall)
        do k = 2, 6
            tall(:, :, [1, 100]) = int(k, int8)
            if (k > 3) tall(:, :, 40) = 9_int8              ! nobody is told, once each file is whole
            call win_present_pixels(win, tall, reshape([0, 0, 2, 1, 0, 99, 2, 1], [4, 2]))
        end do
        tall(:, :, 65) = 7_int8
        call win_present_pixels(win, tall, reshape([0, 64, 2, 1], [4, 1]))
        do k = 1, 5000                                          ! the files go with the window
            if (frames_read == 7) exit
            call time_sleep(1000000_int64)
        end do
        call win_close(win)
        call background_wait(desktop)
        call check(seen == "[0 100 1111 1 1 1 1][0 100 1001 2 1 1 2][0 100 1001 3 1 1 3][0 100 1001 4 1 1 4]" // &
            "[0 100 1001 5 1 1 5][0 100 1001 6 1 1 6][64 1 0010 6 1 7 6]", "only strips with changes: " // seen)
    end subroutine check_strips

    subroutine check_squares()
        !! Of a wide window only the squares of the lines that differ travel.
        integer(int8), target :: wide(4, 200, 40)
        type(window_t) :: win
        integer :: k
        seen = ""
        frames_read = 0
        call background_start(desktop, play_squares, c_null_ptr)
        call check(win_open(win, "Squares", 200, 40), "a wide window")
        wide = 1_int8
        call win_present_pixels(win, wide)
        do k = 2, 6
            wide(:, 70, 35) = int(k, int8)
            wide(:, 90, 36) = int(k, int8)
            if (k > 3) wide(:, 10, 35) = 9_int8             ! nobody is told, once each file is whole
            call win_present_pixels(win, wide, reshape([69, 34, 1, 1, 89, 35, 1, 1], [4, 2]))
        end do
        wide(:, 200, 1) = 7_int8
        call win_present_pixels(win, wide, reshape([199, 0, 1, 1], [4, 1]))
        do k = 1, 5000
            if (frames_read == 7) exit
            call time_sleep(1000000_int64)
        end do
        call win_close(win)
        call background_wait(desktop)
        call check(seen == "[001007001007 1 1 1 1][000000003003 2 2 1 1][000000003003 3 3 1 1][000000003003 4 4 1 1]" // &
            "[000000003003 5 5 1 1][000000003003 6 6 1 1][007007000000 6 6 1 7]", "only squares with changes: " // seen)
    end subroutine check_squares

    subroutine check_spans()
        !! What one side writes the other one reads, and nonsense means everything.
        integer :: spans(2, 3)
        spans = 0
        call wire_mark(spans, [40, 31, 100, 2])
        call check(all(spans == reshape([2, 5, 2, 5, 0, 0], [2, 3])), "an area marks all squares it touches")
        call wire_mark(spans, [0, 0, 1, 1])
        call wire_mark(spans, [0, 70, 0, 5])
        call check(all(spans == reshape([1, 5, 2, 5, 0, 0], [2, 3])), "areas add up, an empty one adds nothing")
        call check(all(wire_spans(wire_strips(spans, 5), 96, 5) == spans), "squares come back")
        call check(wire_strips(spans, 4) == "110", "an older desktop hears of strips")
        call check(all(wire_spans("110", 96, 4) == reshape([1, 4095, 1, 4095, 0, 0], [2, 3])), "and an older window tells them")
        call check(all(wire_spans("00500200x001", 96, 5) == reshape([1, 4095, 1, 4095, 1, 4095], [2, 3])), &
            "a strip without two sensible numbers may differ")
    end subroutine check_spans

    subroutine play_squares(context)
        type(c_ptr), intent(in) :: context
        associate (unused => context); end associate
        call play_frames(5)
    end subroutine play_squares

    subroutine play_strips(context)
        type(c_ptr), intent(in) :: context
        associate (unused => context); end associate
        call play_frames(1)
    end subroutine play_strips

    subroutine play_frames(version)
        integer, intent(in) :: version
        type(connection_t) :: c
        type(status_t) :: s
        type(message_t) :: m
        character(len=:), allocatable :: buffer, part, content
        character(len=60) :: line
        logical :: got, broken
        integer :: frames
        frames = 0
        buffer = ""
        call network_accept(c, listener, s, limit=5000000000_int64)
        do while (s%ok())
            call wire_take(buffer, m, got, broken)
            if (.not. got) then
                call network_receive(c, part, s, limit=5000000000_int64)
                if (len(part) == 0) exit
                buffer = buffer // part
                cycle
            end if
            if (m%verb == "open") call network_send(c, wire_message("welcome", [8, 100, version]), s)
            if (m%verb /= "frame") cycle
            call file_read_all(folder // "/desk-8-" // achar(48 + m%n(1)), content, s)
            if (version >= 5) then
                write (line, '("[", a, 4(1x, i0), "]")') m%text, iachar(content(at(70, 35):at(70, 35))), &
                    iachar(content(at(90, 36):at(90, 36))), iachar(content(at(10, 35):at(10, 35))), &
                    iachar(content(at(200, 1):at(200, 1)))
            else
                write (line, '("[", i0, 1x, i0, 1x, a, 4(1x, i0), "]")') m%n(4:5), m%text, &
                iachar(content(1:1)), iachar(content(8 * 39 + 1:8 * 39 + 1)), iachar(content(8 * 64 + 1:8 * 64 + 1)), &
                iachar(content(8 * 99 + 1:8 * 99 + 1))
            end if
            seen = seen // trim(line)
            frames = frames + 1
            frames_read = frames
            if (frames >= 3) call network_send(c, wire_message("taken", [modulo(frames, 3) + 1]), s)
        end do
        call network_close(c, s)
    end subroutine play_frames

    pure integer function at(x, y)
        !! In the file of a window 200 pixels wide.
        integer, intent(in) :: x, y
        at = 4 * (200 * (y - 1) + x - 1) + 1
    end function at

    subroutine play_two_windows(context)
        type(c_ptr), intent(in) :: context
        type(connection_t) :: c(2)
        type(status_t) :: s
        integer :: k
        character(len=:), allocatable :: part
        associate (unused => context); end associate
        do k = 1, 2
            call network_accept(c(k), listener, s, limit=5000000000_int64)
            call network_send(c(k), wire_message("welcome", [6 + k, 100, 2]) // &
                wire_message("state", [1, 640, 480, 100, STATE_HAS_KEYS + STATE_IS_SEEN]), s)
        end do
        call network_send(c(1), wire_message("state", [2, 640, 480, 100, STATE_IS_SEEN]), s)
        call time_sleep(1000000000_int64)
        call network_send(c(2), wire_message("key", [0, 252, 0, 0], "ü"), s)
        do k = 1, 2
            do
                call network_receive(c(k), part, s, limit=8000000000_int64)
                if (len(part) == 0) exit
            end do
            call network_close(c(k), s)
        end do
    end subroutine play_two_windows

    subroutine play_states(context)
        type(c_ptr), intent(in) :: context
        type(connection_t) :: c
        type(status_t) :: s
        type(message_t) :: m
        character(len=:), allocatable :: buffer, part, content
        character(len=40) :: line
        logical :: got, broken
        associate (unused => context); end associate
        buffer = ""
        call network_accept(c, listener, s, limit=5000000000_int64)
        do while (s%ok())
            call wire_take(buffer, m, got, broken)
            if (.not. got) then
                call network_receive(c, part, s, limit=5000000000_int64)
                if (len(part) == 0) exit
                buffer = buffer // part
                cycle
            end if
            select case (m%verb)
            case ("open")
                call network_send(c, wire_message("welcome", [6, 150, 2]) // &
                    wire_message("state", [1, 640, 480, 150, STATE_HAS_KEYS + STATE_IS_SEEN]), s)
            case ("frame")
                call file_read_all(folder // "/desk-6-" // achar(48 + m%n(1)), content, s)
                write (line, '("[", i0, " of ", i0, "]")') iachar(content(1:1)), m%n(6)
                seen = seen // trim(line)
                ! `taken` never comes, as nothing is shown here
                if (m%n(6) == 1) call network_send(c, wire_message("state", [2, 640, 480, 200, 3]), s)
                if (m%n(6) == 2) call network_send(c, wire_message("state", [3, 640, 480, 200, 0]), s)
                if (m%n(6) == 4) call network_send(c, wire_message("close"), s)
            case ("title")
                seen = seen // "[title]"
                call network_send(c, wire_message("state", [4, 640, 480, 200, STATE_IS_SEEN]), s)
            end select
        end do
        call network_close(c, s)
    end subroutine play_states

    subroutine check_drag()
        !! A text on its way out of the window and files that come in. A desktop
        !! before version 4 carries nothing.
        integer :: version
        do version = 3, 4
            drag_version = version
            seen = ""
            call background_start(desktop, play_drag, c_null_ptr)
            call check(win_open(win, "Drag", 3, 2), "the window opens, however late the desktop answers")
            call check(win_drag(win, WIN_DRAG_TEXT, "a" // achar(10) // "b") .eqv. version == 4, "the desktop carries the text")
            call win_set_title(win, "pulled")
            if (version == 4) then
                call expect(WIN_EV_DRAG)
                call check(ev%button == WIN_DRAG_FILES .and. ev%x == 21.0 .and. ev%y == 22.0, "files above the window")
                call expect(WIN_EV_DRAG)
                call check(ev%button == WIN_DRAG_NOTHING, "they leave it")
                call expect(WIN_EV_DROP)
                call check(ev%button == WIN_DRAG_FILES .and. ev%x == 31.0 .and. ev%y == 32.0, "they are let go")
                call check(ev%text == "/a b" // achar(10) // "/c", "their paths: " // ev%text)
            end if
            call expect(WIN_EV_CLOSE)
            call win_close(win)
            call background_wait(desktop)
            call check(seen == trim(merge("[drag 1 a" // achar(10) // "b]", repeat(" ", 12), version == 4)), &
                "what the desktop hears: " // seen)
        end do
    end subroutine check_drag

    subroutine play_drag(context)
        type(c_ptr), intent(in) :: context
        type(connection_t) :: c
        type(status_t) :: s
        type(message_t) :: m
        character(len=:), allocatable :: buffer, part
        logical :: got, broken
        associate (unused => context); end associate
        buffer = ""
        call network_accept(c, listener, s, limit=5000000000_int64)
        do while (s%ok())
            call wire_take(buffer, m, got, broken)
            if (.not. got) then
                call network_receive(c, part, s, limit=5000000000_int64)
                if (len(part) == 0) exit
                buffer = buffer // part
                cycle
            end if
            select case (m%verb)
            case ("open")
                ! Longer than the program waits for a single answer: a busy desktop has just begun
                if (drag_version == 4) call time_sleep(6000000000_int64)
                call network_send(c, wire_message("welcome", [7, 100, drag_version]) // &
                    wire_message("state", [1, 3, 2, 100, STATE_IS_SEEN]), s)
            case ("drag")
                seen = seen // "[drag " // achar(48 + m%n(1)) // " " // m%text // "]"
            case ("title")
                if (drag_version == 4) call network_send(c, wire_message("over", [21, 22, 2]) // &
                    wire_message("over", [0, 0, 0]) // wire_message("drop", [31, 32, 2], "/a b" // achar(10) // "/c"), s)
                call network_send(c, wire_message("close"), s)
            end select
        end do
        call network_close(c, s)
    end subroutine play_drag

    subroutine check_return()
        !! The desktop crashes and is there again: the window goes back to its place.
        integer(int8) :: larger(4, 3, 5)
        seen = ""
        call background_start(desktop, play_crash, c_null_ptr)
        call check(win_open(win, "Before", 3, 5), "the window opens for a crash")
        call expect(WIN_EV_FOCUS_IN)
        call win_set_title(win, "Title")
        call win_set_visible(win, .true.)
        call win_set_cursor(win, 2)
        larger = 1_int8
        call win_present_pixels(win, larger)
        call expect(WIN_EV_FOCUS_OUT)
        call check(win%hidden, "nobody sees it without a desktop")
        call expect(WIN_EV_EXPOSE)
        call check(.not. win%hidden, "until that is there again")
        pixels = 2_int8
        call win_present_pixels(win, pixels, reshape([integer ::], [4, 0]))
        call win_present_pixels(win, pixels, reshape([0, 0, 3, 1], [4, 1]))
        call expect(WIN_EV_CLOSE)
        call win_close(win)
        call background_wait(desktop)
        call check(seen == "[open 5 Before][show 1 ][memory 3 ][frame 1 60][open 5 Title][show 1 ][cursor 2 ][again 0 at 7 8]" // &
            "[memory 3 ][frame 1 24][frame 2 24]", "what both desktops hear: " // seen)
    end subroutine check_return

    subroutine play_crash(context)
        type(c_ptr), intent(in) :: context
        type(connection_t) :: c
        type(status_t) :: s
        type(message_t) :: m
        character(len=:), allocatable :: buffer, part, content
        character(len=40) :: line
        logical :: got, broken
        integer :: life
        associate (unused => context); end associate
        do life = 1, 2
            buffer = ""
            call network_accept(c, listener, s, limit=5000000000_int64)
            do while (s%ok())
                call wire_take(buffer, m, got, broken)
                if (.not. got) then
                    call network_receive(c, part, s, limit=5000000000_int64)
                    if (len(part) == 0) exit
                    buffer = buffer // part
                    cycle
                end if
                if (m%verb == "title" .or. (m%verb == "cursor" .and. life == 1)) cycle
                write (line, '(i0)') m%n(1)
                if (m%verb == "open") write (line, '(i0)') m%n(3)
                if (m%verb == "frame") then
                    call file_read_all(folder // "/desk-" // achar(48 + life) // "-" // achar(48 + m%n(1)), content, s)
                    write (line, '(i0, 1x, i0)') m%n(1), len(content)
                    call check(content == repeat(achar(life), len(content)), "a whole frame after a crash")
                    seen = seen // "[frame " // trim(line) // "]"
                    if (life == 2 .and. m%n(1) == 1) cycle
                    if (life == 2) call network_send(c, wire_message("end"), s)
                    exit
                end if
                seen = seen // "[" // trim(m%verb) // " " // trim(line) // " " // m%text // "]"
                if (m%verb == "open" .and. life == 1) call network_send(c, wire_message("welcome", [1, 100, 3]) // &
                    wire_message("state", [1, 3, 5, 100, 3]) // wire_message("place", text="at 7 8"), s)
                if (m%verb == "again") call network_send(c, wire_message("welcome", [2, 100, 3]) // &
                    wire_message("state", [1, 3, 2, 100, STATE_IS_SEEN]), s)
            end do
            call network_close(c, s)
            if (life == 2) exit
            call network_close(listener, s)
            call time_sleep(300000000_int64)
            call network_listen_local(listener, folder // "/desk", s)
        end do
    end subroutine play_crash

    subroutine check(is_right, what)
        logical, intent(in) :: is_right
        character(*), intent(in) :: what
        if (is_right) return
        failures = failures + 1
        print '(a)', "failed: " // what
    end subroutine check

    subroutine expect(kind)
        !! The next event of this kind. Others in between are of no interest.
        integer, intent(in) :: kind
        integer :: turns
        do turns = 1, 100
            do while (win_next_event(win, ev))
                if (ev%kind == kind) return
            end do
            call win_wait(win, 0.1)
        end do
        failures = failures + 1
        print '(a, i0)', "failed: no event of kind ", kind
    end subroutine expect

    subroutine split_messages()
        !! Messages that arrive in pieces, one behind the other or wrong.
        character(len=:), allocatable :: all, buffer
        type(message_t) :: m
        logical :: got, broken
        integer :: k, n, taken
        all = wire_message("title", text="a b" // achar(10) // "c") // wire_message("size", [7, -8])
        buffer = ""
        n = 0
        do k = 1, len(all)
            buffer = buffer // all(k:k)
            call wire_take(buffer, m, got, broken)
            call check(.not. broken, "a whole message is not broken")
            if (.not. got) cycle
            n = n + 1
            if (n == 1) call check(m%verb == "title" .and. m%text == "a b" // achar(10) // "c", "text")
            if (n == 2) call check(m%verb == "size" .and. m%n(1) == 7 .and. m%n(2) == -8, "numbers")
        end do
        call check(n == 2 .and. len(buffer) == 0, "two messages and nothing left")
        taken = 0
        call wire_take(all, m, got, broken, taken)
        call check(got .and. m%text == "a b" // achar(10) // "c", "the first one in place")
        n = taken
        call wire_take(all, m, got, broken, taken)
        call check(got .and. m%n(2) == -8 .and. taken == len(all) .and. n > 0 .and. n < taken, "the second one behind it")
        call wire_take(all, m, got, broken, taken)
        call check(.not. (got .or. broken) .and. taken == len(all), "and no third one")
        buffer = "size 1 2 3 4 5 6 -1" // achar(10)
        call wire_take(buffer, m, got, broken)
        call check(broken .and. .not. got, "a negative length is broken")
        buffer = repeat("x", 200)
        call wire_take(buffer, m, got, broken)
        call check(broken, "a line without an end is broken")
    end subroutine split_messages

    subroutine play_desktop(context)
        type(c_ptr), intent(in) :: context
        type(connection_t) :: c
        type(status_t) :: s
        type(message_t) :: m
        character(len=:), allocatable :: buffer, part, content
        character(len=40) :: line
        logical :: got, broken
        integer :: frames
        seen = ""
        buffer = ""
        frames = 0
        call network_accept(c, listener, s, limit=5000000000_int64)
        do while (s%ok())
            call wire_take(buffer, m, got, broken)
            if (.not. got) then
                call network_receive(c, part, s, limit=5000000000_int64)
                if (len(part) == 0) exit
                buffer = buffer // part
                cycle
            end if
            select case (m%verb)
            case ("open", "copy", "paste", "show", "frame")
                write (line, '(i0, 1x, i0, 1x, i0)') m%n(:3)
                if (m%verb == "show" .or. m%verb == "copy" .or. m%verb == "paste") line = line(:1)
                part = "[" // trim(m%verb) // " " // trim(line)
                if (m%verb == "open" .or. m%verb == "copy") part = part // " " // m%text
                seen = seen // part // "]"
            end select
            select case (m%verb)
            case ("open")
                call network_send(c, wire_message("welcome", [5, 150, 1]) // wire_message("size", [640, 480]) // &
                    wire_message("look", text="classic") // &
                    wire_message("down", [3, 11, 12, 0]) // wire_message("wheel", [1, 2, 0, 0, -100]) // &
                    wire_message("key", [WIN_KEY_LEFT, 0, WIN_MOD_CTRL, 1]) // &
                    wire_message("key", [0, 252, 0, 0], "ü"), s)
            case ("frame")
                frames = frames + 1
                call file_read_all(folder // "/desk-5-" // achar(48 + m%n(1)), content, s)
                seen = seen // "=" // achar(48 + iachar(content(1:1)))
                if (frames <= 4) call check(content == repeat(content(1:1), 24), "a whole frame")
                if (frames > 4) then
                    write (line, '(2(1x, i0))') m%n(4:5)
                    seen = seen // achar(48 + iachar(content(5:5))) // achar(48 + iachar(content(13:13))) // trim(line)
                end if
                if (frames >= 3) call network_send(c, wire_message("taken", [frames - 2]), s)
            case ("paste")
                call network_send(c, wire_message("clipboard", [1], "of the desktop") // &
                    wire_message("close"), s)
            end select
        end do
        call network_close(c, s)
    end subroutine play_desktop
end program test_desk
#else
program test_desk
end program test_desk
#endif
