module fortwin
#if defined(_WIN32) || defined(__APPLE__)
    use fortwin_native
    implicit none
    public
#else
    !! Windows on X11 through libxcb, in Fortran: one window with keyboard
    !! (XKB layouts and Compose through libxkbcommon, else the core keymap), pointer,
    !! wheel, clipboard and primary selection (owner and requester, incremental
    !! transfers), title, size, maximisation, full screen, visibility, display scale, and a
    !! wait that other threads can end through a pipe.
    !! With the environment variable FORTDESK the window stands in that desktop
    !! instead (fortwin_desk), and with FORTWIN=screen it is the whole screen of
    !! a computer without a display server (fortwin_screen).
    use iso_fortran_env, only: int8, int64
    use fortwin_xcb
    use fortwin_xkb
    use fortwin_events
    use fortwin_wire, only: message_t, STATE_HAS_KEYS, STATE_IS_SEEN
    use fortwin_desk
    use fortwin_screen
#ifdef FORTWIN_FORTOS
    use fortwin_layouts, only: layout_keysyms, LAYOUT_COLUMNS, LAST_KEYCODE
#endif
    use fortwin_keys, only: keysym_to_ucs, compose_dead, dead_alone, is_dead_key, WIN_KEY_NONE, &
        WIN_KEY_SPACE, named_key
    implicit none
    private
    public :: window_t, win_event_t, win_open, win_close, win_next_event, win_wait, &
        win_wake, win_set_title, win_set_size, win_set_visible, win_set_background, &
        win_maximize, win_set_fullscreen, win_set_cursor, &
        win_clipboard_set, win_clipboard_get, win_primary_set, win_primary_get, win_flush, &
        win_mods_down, win_time, win_send_key, win_native_handle, win_present_pixels, &
        win_lends_frames, win_has_frame, win_frame_place, win_frame_done, &
        win_takes_strips, win_show_strip, &
        win_pop_open_file, win_set_menu, win_clipboard_html, win_metal_layer, win_uri_paths, win_drag
    public :: WIN_EV_NONE, WIN_EV_CLOSE, WIN_EV_RESIZE, WIN_EV_EXPOSE, WIN_EV_MOTION, &
        WIN_EV_BUTTON_DOWN, WIN_EV_BUTTON_UP, WIN_EV_WHEEL, WIN_EV_KEY_DOWN, WIN_EV_KEY_UP, &
        WIN_EV_TEXT, WIN_EV_LEAVE, WIN_EV_FOCUS_IN, WIN_EV_FOCUS_OUT, WIN_EV_WAKE, WIN_EV_PINCH, &
        WIN_EV_MENU, WIN_EV_LOOK, WIN_EV_DRAG, WIN_EV_DROP
    public :: WIN_DRAG_NOTHING, WIN_DRAG_TEXT, WIN_DRAG_FILES
    public :: WIN_MOD_SHIFT, WIN_MOD_CTRL, WIN_MOD_ALT, WIN_MOD_META
    public :: WIN_CURSOR_DEFAULT, WIN_CURSOR_TEXT, WIN_CURSOR_POINTER, &
        WIN_CURSOR_CROSSHAIR, WIN_CURSOR_MOVE, WIN_CURSOR_RESIZE_EW, WIN_CURSOR_RESIZE_NS

    type :: selection_t
        character(len=:), allocatable :: text
        ! the same content as HTML for clients that keep formatting ("": none)
        character(len=:), allocatable :: html
        logical :: owned = .false.
    end type selection_t

    type :: window_t
        type(c_ptr) :: conn = c_null_ptr
        integer(c_int32_t) :: id = 0, root = 0
        integer :: width = 0, height = 0, depth = 24
        real :: scale = 1.0
        logical :: mapped = .false., visible = .false.
        ! Inside fortdesk: nobody can see it, so painting is of no use until
        ! WIN_EV_EXPOSE. Elsewhere the system does not say so.
        logical :: hidden = .false., has_keys = .false.
        ! The background the X server paints (-1: none), and whether a frame
        ! stands in for it until the window is mapped. The server tiles that
        ! frame over any larger area, such as a maximized window's.
        integer(c_int32_t) :: back_pixel = -1
        logical :: frame_background = .false., maximize_on_map = .false.
        integer :: mods = 0, cursor = WIN_CURSOR_DEFAULT
        integer(c_int32_t) :: cursor_font = 0, cursors(0:6) = 0
        ! atoms
        integer(c_int32_t) :: a_html = 0
        integer(c_int32_t) :: a_protocols = 0, a_delete = 0, a_clipboard = 0, a_primary = 1, &
            a_targets = 0, a_utf8 = 0, a_text = 0, a_incr = 0, a_property = 0, a_net_name = 0, &
            a_net_state = 0, a_max_h = 0, a_max_v = 0, a_timestamp = 0, a_fullscreen = 0
        ! drag and drop (XDND): its messages, selection, type and action
        integer(c_int32_t) :: a_dnd_aware = 0, a_dnd_enter = 0, a_dnd_position = 0, a_dnd_status = 0, &
            a_pid = 0, a_dnd_drop = 0, a_dnd_finished = 0, a_dnd_selection = 0, a_uri_list = 0, a_dnd_copy = 0
        type(selection_t) :: clipboard, primary
        ! keyboard
        integer :: min_keycode = 8, max_keycode = 255, per_keycode = 0
        integer, allocatable :: keysyms(:, :) ! (per_keycode, min_keycode:max_keycode)
        integer :: level3_mask = 0, numlock_mask = 0
        integer :: dead = 0 ! pending dead key keysym
        type(xkb_t) :: xkb
        logical :: has_xkb = .false. ! layouts and Compose from libxkbcommon
        logical :: down(0:255) = .false.
        integer(c_int32_t) :: last_time = 0
        ! events read ahead and kept for the caller
        type(win_event_t), allocatable :: pending(:)
        integer :: npending = 0
        ! The connection to the X server broke; its close was reported.
        logical :: lost = .false.
        integer(c_int) :: xfd = -1
        ! Shown by fortdesk (its number there) or as the whole screen, not by an X server.
        integer :: desk = 0
        logical :: on_screen = .false.
        ! The X server may have lost pixels, so the next frame is sent whole.
        logical :: needs_all = .true.
    end type window_t

#ifdef FORTWIN_FORTOS
    logical, save :: is_woken = .false.
#else
    integer(c_int), save :: wake_fds(2) = -1

    interface
        subroutine xcb_pixels(connection, window, pixels, width, area, depth, background) &
                bind(C, name="fortwin_xcb_pixels")
            import c_ptr, c_int32_t, c_int8_t, c_int
            type(c_ptr), value :: connection
            integer(c_int32_t), value :: window
            integer(c_int8_t), intent(in) :: pixels(*)
            integer(c_int), value :: width, depth, background
            integer(c_int), intent(in) :: area(4)
        end subroutine
    end interface
#endif

    ! files dropped on the windows, for win_pop_open_file
    type, public :: dropped_t
        character(len=:), allocatable :: path
    end type dropped_t
    type(dropped_t), allocatable, save :: drops(:)

contains
#ifdef FORTWIN_FORTOS
    subroutine xcb_pixels(connection, window, pixels, width, area, depth, background)
        !! Never reached: no window there has an X server.
        type(c_ptr), value :: connection
        integer(c_int32_t), value :: window
        integer(c_int8_t), intent(in) :: pixels(*)
        integer(c_int), value :: width, depth, background
        integer(c_int), intent(in) :: area(4)
        associate (a => connection, b => window, c => pixels(1), d => width, e => depth, f => background, g => area)
        end associate
    end subroutine xcb_pixels

#endif
    subroutine win_present_pixels(win, pixels, areas)
        !! Shows a frame. `areas` names what differs from the last one: x, y,
        !! width and height of each part, no part at all for the same frame.
        type(window_t), intent(inout) :: win
        integer(int8), intent(in), contiguous :: pixels(:, :, :)
        integer, intent(in), optional :: areas(:, :)
        integer, allocatable :: parts(:, :)
        integer :: k
        if (size(pixels, 1) /= 4) return
        parts = reshape([0, 0, size(pixels, 2), size(pixels, 3)], [4, 1])
        if (present(areas) .and. .not. win%needs_all) parts = areas
        win%needs_all = .false.
        if (win%desk > 0) then
            call desk_present(win%desk, pixels, parts)
            return
        end if
        if (win%on_screen) then
            call screen_present(pixels, parts)
            return
        end if
        if (win%visible) then
            do k = 1, size(parts, 2)
                call xcb_pixels(win%conn, win%id, pixels, int(size(pixels, 2), c_int), &
                    int(parts(:, k), c_int), int(win%depth, c_int), 0_c_int)
            end do
            return
        end if
        ! A hidden window maps with this frame as its background.
        call xcb_pixels(win%conn, win%id, pixels, int(size(pixels, 2), c_int), &
            int([0, 0, size(pixels, 2), size(pixels, 3)], c_int), int(win%depth, c_int), 1_c_int)
        win%frame_background = .true.
        win%needs_all = .true.
    end subroutine

    logical function win_lends_frames(win) result(answer)
        !! The program can paint where the desktop shows it, see win_frame_place,
        !! instead of win_present_pixels.
        type(window_t), intent(in) :: win
#ifdef FORTWIN_FORTOS
        answer = win%desk > 0
#else
        associate (unused => win); end associate
        answer = .false.
#endif
    end function win_lends_frames

    logical function win_has_frame(win, width, height) result(answer)
        !! There is a last frame, and the next one only paints what changes.
        type(window_t), intent(in) :: win
        integer, intent(in) :: width, height
#ifdef FORTWIN_FORTOS
        answer = .not. win%needs_all
        if (answer .and. win%desk > 0) answer = desk_has_frame(win%desk, width, height)
#else
        associate (a => win, b => width, c => height); end associate
        answer = .false.
#endif
    end function win_has_frame

    subroutine win_frame_place(win, width, height, areas, place)
        !! Memory of the next frame, R, G, B, A by lines, in which the program
        !! paints these areas (x, y, width, height) and then calls
        !! win_frame_done. It may hold anything there. Null: nothing changed or
        !! nobody sees the window.
        type(window_t), intent(inout) :: win
        integer, intent(in) :: width, height, areas(:, :)
        type(c_ptr), intent(out) :: place
        place = c_null_ptr
#ifdef FORTWIN_FORTOS
        win%needs_all = .false.
        call desk_frame_place(win%desk, width, height, areas, place)
#else
        associate (a => win, b => width, c => height, d => areas); end associate
#endif
    end subroutine win_frame_place

    subroutine win_frame_done(win)
        type(window_t), intent(in) :: win
#ifdef FORTWIN_FORTOS
        call desk_frame_done(win%desk)
#else
        associate (unused => win); end associate
#endif
    end subroutine win_frame_done

    logical function win_takes_strips(win) result(answer)
        !! The program can show what changes strip by strip, see win_show_strip,
        !! instead of win_present_pixels.
        type(window_t), intent(in) :: win
#ifdef FORTWIN_FORTOS
        answer = win%on_screen
#else
        associate (unused => win); end associate
        answer = .false.
#endif
    end function win_takes_strips

    subroutine win_show_strip(win, pixels, above, areas)
        !! The lines of a frame that come after `above` others, of which only
        !! these areas of the whole frame are shown.
        type(window_t), intent(inout) :: win
        integer(int8), intent(in), contiguous :: pixels(:, :, :)
        integer, intent(in) :: above, areas(:, :)
#ifdef FORTWIN_FORTOS
        win%needs_all = .false.
        call screen_strip(pixels, above, areas)
#else
        associate (a => win, b => pixels, c => above, d => areas); end associate
#endif
    end subroutine win_show_strip

    subroutine restore_background(win)
        !! The background colour again in place of a frame.
        type(window_t), intent(inout) :: win
        integer(c_int32_t) :: values(1)
        type(xcb_cookie_t) :: ck
        if (.not. win%frame_background) return
        win%frame_background = .false.
        if (win%back_pixel >= 0) then
            values(1) = win%back_pixel
            ck = xcb_change_window_attributes(win%conn, win%id, 2_c_int32_t, values) ! CW_BACK_PIXEL
        else
            values(1) = 0
            ck = xcb_change_window_attributes(win%conn, win%id, 1_c_int32_t, values) ! None
        end if
        if (xcb_flush(win%conn) > 0) continue
    end subroutine restore_background

    function win_native_handle(win) result(handle)
        type(window_t), intent(in) :: win
        type(c_ptr) :: handle
        handle = c_null_ptr
    end function win_native_handle

    function win_metal_layer(win) result(layer)
        !! None on X11, where the GPU draws through xcb (see the macOS host).
        type(window_t), intent(in) :: win
        type(c_ptr) :: layer
        layer = c_null_ptr
    end function win_metal_layer

    ! --- opening ---------------------------------------------------------------

    logical function win_open(win, title, width, height, visible, class) result(ok)
        !! A window of width x height pixels; hidden until win_set_visible when
        !! `visible` is false. `class` names the program for the window manager.
        type(window_t), intent(out) :: win
        character(*), intent(in) :: title
        integer, intent(in) :: width, height
        logical, intent(in), optional :: visible
        character(*), intent(in), optional :: class
        type(xcb_screen_iterator_t) :: it
        integer(c_int) :: nscreen
        integer(c_int8_t), pointer :: scr(:)
        integer(c_int32_t), target :: values(2), atoms(1), pid(1)
        integer(c_int32_t) :: visual
        type(xcb_cookie_t) :: ck
        character(len=:), allocatable, target :: wm_class
        integer(c_int32_t), parameter :: EVENTS = int(z'00000001', c_int32_t) + & ! KeyPress
            int(z'00000002', c_int32_t) + int(z'00000004', c_int32_t) + & ! KeyRelease, ButtonPress
            int(z'00000008', c_int32_t) + int(z'00000010', c_int32_t) + & ! ButtonRelease, Enter
            int(z'00000020', c_int32_t) + int(z'00000040', c_int32_t) + & ! Leave, PointerMotion
            int(z'00008000', c_int32_t) + int(z'00020000', c_int32_t) + & ! Exposure, StructureNotify
            int(z'00200000', c_int32_t) + int(z'00400000', c_int32_t) ! FocusChange, PropertyChange
        ok = .false.
        if (desk_is_there() .or. screen_is_asked()) then
            call open_elsewhere(win, title, width, height, ok)
            if (.not. ok) return
            if (present(visible)) then
                if (.not. visible) return
            end if
            call win_set_visible(win, .true.)
            return
        end if
        if (.not. xcb_load()) return
        win%conn = xcb_connect(c_null_ptr, nscreen)
        if (xcb_connection_has_error(win%conn) /= 0) then
            call xcb_disconnect(win%conn)
            win%conn = c_null_ptr
            return
        end if
        it = xcb_setup_roots_iterator(xcb_get_setup(win%conn))
        call c_f_pointer(it%data, scr, [40])
        win%root = transfer(scr(1:4), win%root)
        visual = transfer(scr(33:36), visual)
        win%depth = int(scr(39))
        win%id = xcb_generate_id(win%conn)
        ! Background none (no flicker on resize), then the events.
        values = [0_c_int32_t, EVENTS]
        ck = xcb_create_window(win%conn, 0_c_int8_t, win%id, win%root, 0_c_int16_t, &
            0_c_int16_t, int(max(1, width), c_int16_t), int(max(1, height), c_int16_t), &
            0_c_int16_t, 1_c_int16_t, visual, int(z'00000801', c_int32_t), values)
        win%width = max(1, width)
        win%height = max(1, height)
        call intern_atoms(win)
        atoms(1) = win%a_delete
        ck = xcb_change_property(win%conn, 0_c_int8_t, win%id, win%a_protocols, 4_c_int32_t, &
            32_c_int8_t, 1_c_int32_t, c_loc(atoms))
        ! files dropped on the window come as XDND, version 5
        atoms(1) = 5
        ck = xcb_change_property(win%conn, 0_c_int8_t, win%id, win%a_dnd_aware, 4_c_int32_t, &
            32_c_int8_t, 1_c_int32_t, c_loc(atoms))
        pid(1) = getpid_c()
        ck = xcb_change_property(win%conn, 0_c_int8_t, win%id, win%a_pid, &
            6_c_int32_t, 32_c_int8_t, 1_c_int32_t, c_loc(pid))
        if (present(class)) then
            ! WM_CLASS: instance and class, each NUL-terminated.
            wm_class = class // c_null_char // class // c_null_char
            ck = xcb_change_property(win%conn, 0_c_int8_t, win%id, 67_c_int32_t, 31_c_int32_t, &
                8_c_int8_t, int(len(wm_class), c_int32_t), c_loc(wm_class))
        end if
        call win_set_title(win, title)
        win%scale = display_scale(win)
        call load_keymap(win)
        win%has_xkb = xkb_open(win%xkb, win%conn)
        allocate (win%pending(16))
        win%xfd = xcb_get_file_descriptor(win%conn)
#ifndef FORTWIN_FORTOS
        call open_wakes()
#endif
        if (present(visible)) then
            if (visible) call win_set_visible(win, .true.)
        else
            call win_set_visible(win, .true.)
        end if
        ok = xcb_flush(win%conn) > 0
    end function win_open

#ifndef FORTWIN_FORTOS
    subroutine open_wakes()
        if (wake_fds(1) >= 0) return
        ! O_NONBLOCK | O_CLOEXEC
        if (c_pipe2(wake_fds, int(o'2004000', c_int)) /= 0) wake_fds = -1
    end subroutine open_wakes

#endif
    subroutine open_elsewhere(win, title, width, height, ok)
        !! In the desktop, else as the whole screen.
        type(window_t), intent(inout) :: win
        character(*), intent(in) :: title
        integer, intent(in) :: width, height
        logical, intent(out) :: ok
        win%width = max(1, width)
        win%height = max(1, height)
        win%clipboard%text = ""
        win%primary%text = ""
        allocate (win%pending(16))
#ifdef FORTWIN_FORTOS
        ! Only the attempt shows whether there is a desktop
        call desk_open(win%desk, title, win%width, win%height, win%scale)
        ok = win%desk > 0
        if (ok) return
        ok = screen_open(win%width, win%height)
        win%per_keycode = LAYOUT_COLUMNS
        win%max_keycode = LAST_KEYCODE
        win%level3_mask = 128
        win%numlock_mask = 16
        allocate (win%keysyms(LAYOUT_COLUMNS, win%min_keycode:LAST_KEYCODE))
        win%keysyms = layout_keysyms(screen_is_german())
#else
        if (desk_is_there()) then
            call desk_open(win%desk, title, win%width, win%height, win%scale)
            ok = win%desk > 0
            return
        end if
        call open_wakes()
        win%has_xkb = xkb_open_named(win%xkb)
        ok = win%has_xkb
        if (ok) ok = screen_open(win%width, win%height)
#endif
        win%on_screen = ok
        if (.not. ok) return
        ! As X toolkits choose it: twice as large from about 200 points per inch on
        if (win%height >= 2000) win%scale = 2.0
    end subroutine open_elsewhere

    subroutine win_close(win)
        type(window_t), intent(inout) :: win
        type(xcb_cookie_t) :: ck
        integer :: k
        if (win%desk > 0) call desk_close(win%desk)
        if (win%on_screen) call screen_close()
        if (win%has_xkb .and. win%on_screen) call xkb_close(win%xkb)
        win%desk = 0
        win%on_screen = .false.
        if (.not. c_associated(win%conn)) return
        do k = 0, 6
            if (win%cursors(k) /= 0 .and. associated(xcb_free_cursor)) &
                ck = xcb_free_cursor(win%conn, win%cursors(k))
            win%cursors(k) = 0
        end do
        if (win%cursor_font /= 0 .and. associated(xcb_close_font)) &
            ck = xcb_close_font(win%conn, win%cursor_font)
        win%cursor_font = 0
        win%cursor = WIN_CURSOR_DEFAULT
        if (win%id /= 0) ck = xcb_destroy_window(win%conn, win%id)
        if (xcb_flush(win%conn) > 0) continue
        call xkb_close(win%xkb)
        win%has_xkb = .false.
        call xcb_disconnect(win%conn)
        win%conn = c_null_ptr
        win%id = 0
        win%mapped = .false.
        win%visible = .false.
    end subroutine win_close

    integer(c_int32_t) function getpid_c()
#ifdef FORTWIN_FORTOS
        getpid_c = 0
#else
        interface
            integer(c_int) function c_getpid() bind(C, name="getpid")
                import :: c_int
            end function
        end interface
        getpid_c = c_getpid()
#endif
    end function getpid_c

    ! --- window properties --------------------------------------------------------

    subroutine win_set_title(win, title)
        type(window_t), intent(inout) :: win
        character(*), intent(in) :: title
        character(len=len(title)), target :: t
        type(xcb_cookie_t) :: ck
        if (win%desk > 0) then
            call desk_tell(win%desk, "title", text=title)
            return
        end if
        if (win%on_screen) return
        t = title
        ck = xcb_change_property(win%conn, 0_c_int8_t, win%id, 39_c_int32_t, 31_c_int32_t, &
            8_c_int8_t, int(len(t), c_int32_t), c_loc(t))
        ck = xcb_change_property(win%conn, 0_c_int8_t, win%id, win%a_net_name, win%a_utf8, &
            8_c_int8_t, int(len(t), c_int32_t), c_loc(t))
        if (xcb_flush(win%conn) > 0) continue
    end subroutine win_set_title

    subroutine win_set_size(win, width, height)
        type(window_t), intent(inout) :: win
        integer, intent(in) :: width, height
        integer(c_int32_t) :: values(2)
        type(xcb_cookie_t) :: ck
        if (win%desk > 0) then
            call desk_tell(win%desk, "size", [width, height])
            return
        end if
        if (win%on_screen) return
        values = [int(max(1, width), c_int32_t), int(max(1, height), c_int32_t)]
        ! CONFIG_WINDOW_WIDTH | CONFIG_WINDOW_HEIGHT
        ck = xcb_configure_window(win%conn, win%id, int(4 + 8, c_int16_t), values)
        if (xcb_flush(win%conn) > 0) continue
    end subroutine win_set_size

    subroutine win_set_background(win, rgb)
        !! The colour the X server fills the window with where nothing is drawn
        !! yet: when it is mapped and where a resize uncovers it. Without one, a
        !! compositor shows a freshly mapped window white until its first frame.
        !! rgb are 0 to 1 and map to a 24-bit TrueColor pixel.
        type(window_t), intent(inout) :: win
        real, intent(in) :: rgb(3)
        integer(c_int32_t) :: values(1)
        integer :: c(3)
        type(xcb_cookie_t) :: ck
        if (win%desk > 0 .or. win%on_screen) return
        c = nint(255.0 * max(0.0, min(1.0, rgb)))
        values(1) = int(c(1) * 65536 + c(2) * 256 + c(3), c_int32_t)
        win%back_pixel = values(1)
        win%frame_background = .false.
        ! CW_BACK_PIXEL
        ck = xcb_change_window_attributes(win%conn, win%id, 2_c_int32_t, values)
        if (xcb_flush(win%conn) > 0) continue
    end subroutine win_set_background

    subroutine win_set_visible(win, visible)
        type(window_t), intent(inout) :: win
        logical, intent(in) :: visible
        type(xcb_cookie_t) :: ck
        if (visible .eqv. win%visible) return
        win%needs_all = .true.
        if (win%desk > 0 .or. win%on_screen) then
            if (win%desk > 0) call desk_tell(win%desk, "show", [merge(1, 0, visible)])
            win%visible = visible
            win%mapped = visible
            return
        end if
        if (visible) then
            ! The window manager sizes a maximized window before mapping it.
            if (win%maximize_on_map) call restore_background(win)
            ck = xcb_map_window(win%conn, win%id)
        else
            ck = xcb_unmap_window(win%conn, win%id)
        end if
        win%visible = visible
        if (xcb_flush(win%conn) > 0) continue
    end subroutine win_set_visible

    subroutine win_set_cursor(win, kind)
        !! Pointer shape for the window (WIN_CURSOR_*).
        type(window_t), intent(inout) :: win
        integer, intent(in) :: kind
        integer :: k
        integer(c_int16_t) :: glyph
        integer(c_int32_t) :: values(1)
        type(xcb_cookie_t) :: ck
        if (win%desk > 0 .or. win%on_screen) then
            if (kind == win%cursor) return
            win%cursor = kind
            if (win%desk > 0) call desk_tell(win%desk, "cursor", [kind])
            if (win%on_screen) call screen_cursor(kind)
            return
        end if
        if (.not. c_associated(win%conn) .or. win%id == 0) return
        k = kind
        if (k < WIN_CURSOR_DEFAULT .or. k > WIN_CURSOR_RESIZE_NS) k = WIN_CURSOR_DEFAULT
        if (k == win%cursor) return
        win%cursor = k
        if (k == WIN_CURSOR_DEFAULT) then
            values(1) = 0_c_int32_t
        else
            if (win%cursors(k) == 0) then
                if (.not. associated(xcb_open_font) .or. .not. associated(xcb_create_glyph_cursor)) return
                if (win%cursor_font == 0) then
                    win%cursor_font = xcb_generate_id(win%conn)
                    ck = xcb_open_font(win%conn, win%cursor_font, 6_c_int16_t, "cursor")
                end if
                select case (k)
                case (WIN_CURSOR_TEXT); glyph = 152_c_int16_t
                case (WIN_CURSOR_POINTER); glyph = 60_c_int16_t
                case (WIN_CURSOR_CROSSHAIR); glyph = 34_c_int16_t
                case (WIN_CURSOR_MOVE); glyph = 52_c_int16_t
                case (WIN_CURSOR_RESIZE_EW); glyph = 108_c_int16_t
                case (WIN_CURSOR_RESIZE_NS); glyph = 116_c_int16_t
                case default; glyph = 68_c_int16_t
                end select
                win%cursors(k) = xcb_generate_id(win%conn)
                ck = xcb_create_glyph_cursor(win%conn, win%cursors(k), win%cursor_font, &
                    win%cursor_font, glyph, int(glyph + 1_c_int16_t, c_int16_t), &
                    0_c_int16_t, 0_c_int16_t, 0_c_int16_t, -1_c_int16_t, -1_c_int16_t, -1_c_int16_t)
            end if
            values(1) = win%cursors(k)
        end if
        ! XCB_CW_CURSOR
        ck = xcb_change_window_attributes(win%conn, win%id, 16384_c_int32_t, values)
        if (xcb_flush(win%conn) > 0) continue
    end subroutine win_set_cursor

    subroutine win_maximize(win)
        !! EWMH maximisation: a property before the window is shown, a request to
        !! the window manager afterwards.
        type(window_t), intent(inout) :: win
        integer(c_int32_t), target :: states(2)
        type(xcb_cookie_t) :: ck
        if (win%desk > 0) call desk_tell(win%desk, "maximize")
        if (win%desk > 0 .or. win%on_screen) return
        if (.not. win%visible) then
            win%maximize_on_map = .true.
            states = [win%a_max_v, win%a_max_h]
            ck = xcb_change_property(win%conn, 0_c_int8_t, win%id, win%a_net_state, 4_c_int32_t, &
                32_c_int8_t, 2_c_int32_t, c_loc(states))
        else
            call net_state(win, 1, win%a_max_v, win%a_max_h)
        end if
        if (xcb_flush(win%conn) > 0) continue
    end subroutine win_maximize

    subroutine win_set_fullscreen(win, on)
        !! The window over the whole screen, without frame and panels, or
        !! back to its place (EWMH _NET_WM_STATE_FULLSCREEN).
        type(window_t), intent(inout) :: win
        logical, intent(in) :: on
        integer(c_int32_t), target :: states(1)
        type(xcb_cookie_t) :: ck
        if (win%desk > 0) call desk_tell(win%desk, "fullscreen", [merge(1, 0, on)])
        if (win%desk > 0 .or. win%on_screen) return
        if (.not. win%visible) then
            states = [win%a_fullscreen]
            ck = xcb_change_property(win%conn, 0_c_int8_t, win%id, win%a_net_state, 4_c_int32_t, &
                32_c_int8_t, merge(1_c_int32_t, 0_c_int32_t, on), c_loc(states))
        else
            call net_state(win, merge(1, 0, on), win%a_fullscreen, 0_c_int32_t)
        end if
        if (xcb_flush(win%conn) > 0) continue
    end subroutine win_set_fullscreen

    subroutine net_state(win, action, first, second)
        !! A request to the window manager to remove (action 0) or add (1)
        !! up to two states of the shown window.
        type(window_t), intent(inout) :: win
        integer, intent(in) :: action
        integer(c_int32_t), intent(in) :: first, second
        integer(c_int8_t) :: ev(32)
        type(xcb_cookie_t) :: ck
        ev = 0
        ev(1) = 33 ! ClientMessage
        ev(2) = 32 ! format
        ev(5:8) = transfer(win%id, ev(1:4))
        ev(9:12) = transfer(win%a_net_state, ev(1:4))
        ev(13:16) = transfer(int(action, c_int32_t), ev(1:4))
        ev(17:20) = transfer(first, ev(1:4))
        ev(21:24) = transfer(second, ev(1:4))
        ev(25:28) = transfer(1_c_int32_t, ev(1:4)) ! source: application
        ! SubstructureRedirect | SubstructureNotify on the root window
        ck = xcb_send_event(win%conn, 0_c_int8_t, win%root, int(z'00180000', c_int32_t), ev)
    end subroutine net_state

    subroutine win_flush(win)
        type(window_t), intent(inout) :: win
        if (win%desk > 0 .or. win%on_screen) return
        if (xcb_flush(win%conn) > 0) continue
    end subroutine win_flush

    real function display_scale(win) result(scale)
        !! Xft.dpi from the RESOURCE_MANAGER property, relative to 96 dpi.
        type(window_t), intent(inout) :: win
        character(len=:), allocatable :: db
        integer :: k, e, dpi, ios
        scale = 1.0
        db = property_text(win, win%root, 23_c_int32_t, 31_c_int32_t)
        k = index(db, "Xft.dpi:")
        if (k == 0) return
        e = index(db(k:), achar(10))
        if (e == 0) e = len(db) - k + 2
        read (db(k + 8:k + e - 2), *, iostat=ios) dpi
        if (ios == 0 .and. dpi > 0) scale = real(dpi) / 96.0
    end function display_scale

    ! --- time and modifiers -------------------------------------------------------

    real(c_double) function win_time()
        !! Seconds on a monotonic clock.
        integer(int64) :: count, rate
        call system_clock(count, rate)
        win_time = real(count, c_double) / real(rate, c_double)
    end function win_time

    integer function win_mods_down(win)
        type(window_t), intent(in) :: win
        win_mods_down = win%mods
    end function win_mods_down

    ! --- events --------------------------------------------------------------------

    logical function win_next_event(win, ev) result(got)
        !! The next event without waiting; false when none is queued.
        type(window_t), intent(inout) :: win
        type(win_event_t), intent(out) :: ev
        type(c_ptr) :: p
        got = .false.
        if (win%desk > 0) call hear_desk(win)
        if (win%on_screen) call hear_screen(win)
        ! The X server went away (it ended, or the connection broke): the
        ! window is closed, once; else the application would draw forever.
        if (.not. win%lost .and. c_associated(win%conn)) then
            if (xcb_connection_has_error(win%conn) /= 0) then
                win%lost = .true.
                ev = win_event_t(kind=WIN_EV_CLOSE)
                got = .true.
                return
            end if
        end if
        if (win%lost .and. win%npending == 0) return
        do
            if (win%npending > 0) then
                ev = win%pending(1)
                win%pending(1:win%npending - 1) = win%pending(2:win%npending)
                win%npending = win%npending - 1
                got = .true.
                return
            end if
            if (win%desk > 0 .or. win%on_screen) return
            p = xcb_poll_for_event(win%conn)
            if (.not. c_associated(p)) return
            call translate(win, p, .true.)
            call c_free(p)
        end do
    end function win_next_event

    subroutine hear_desk(win)
        !! What the desktop has sent becomes events.
        type(window_t), intent(inout) :: win
        type(message_t) :: m
        type(win_event_t) :: ev
        logical :: got, gone
        do
            call desk_next(win%desk, m, got, gone)
            if (gone .and. .not. win%lost) then
                win%lost = .true.
                call push(win, win_event_t(kind=WIN_EV_CLOSE))
            end if
            if (.not. got) return
            ev = win_event_t()
            select case (m%verb)
            case ("close")
                ev%kind = WIN_EV_CLOSE
            case ("size")
                if (m%n(1) == win%width .and. m%n(2) == win%height) cycle
                win%width = max(1, m%n(1))
                win%height = max(1, m%n(2))
                ev%kind = WIN_EV_RESIZE
            case ("state")
                call take_state(win, m%n)
            case ("lost")       ! nobody sees it until the desktop is there again
                call take_state(win, [0, win%width, win%height, nint(100 * win%scale), 0, 0])
            case ("focus")
                ev%kind = merge(WIN_EV_FOCUS_IN, WIN_EV_FOCUS_OUT, m%n(1) /= 0)
            case ("leave")
                ev%kind = WIN_EV_LEAVE
            case ("look")
                ev = win_event_t(kind=WIN_EV_LOOK, text=m%text)
            case ("key")
                win%mods = m%n(3)
                ev%kind = WIN_EV_KEY_DOWN
                ev%key = m%n(1)
                ev%codepoint = m%n(2)
                ev%mods = m%n(3)
                ev%repeat = m%n(4) /= 0
                if (ev%key /= WIN_KEY_NONE .or. ev%codepoint /= 0) call push(win, ev)
                if (len(m%text) == 0) cycle
                ev = win_event_t(kind=WIN_EV_TEXT, mods=m%n(3), text=m%text)
            case default
                call pointer_event(win, m, ev)
            end select
            if (ev%kind /= WIN_EV_NONE) call push(win, ev)
        end do
    end subroutine hear_desk

    subroutine take_state(win, n)
        !! Its number, width, height, scale and flags. Only what differs is an event.
        type(window_t), intent(inout) :: win
        integer, intent(in) :: n(6)
        logical :: has_keys, was_hidden
        has_keys = iand(n(5), STATE_HAS_KEYS) /= 0
        was_hidden = win%hidden
        win%hidden = iand(n(5), STATE_IS_SEEN) == 0
        if (win%width /= n(2) .or. win%height /= n(3) .or. nint(100 * win%scale) /= n(4)) then
            win%width = max(1, n(2))
            win%height = max(1, n(3))
            win%scale = real(max(25, n(4))) / 100.0
            call push(win, win_event_t(kind=WIN_EV_RESIZE))
        end if
        if (was_hidden .and. .not. win%hidden) call push(win, win_event_t(kind=WIN_EV_EXPOSE))
        if (has_keys .neqv. win%has_keys) &
            call push(win, win_event_t(kind=merge(WIN_EV_FOCUS_IN, WIN_EV_FOCUS_OUT, has_keys)))
        win%has_keys = has_keys
    end subroutine take_state

    subroutine pointer_event(win, m, ev)
        type(window_t), intent(inout) :: win
        type(message_t), intent(in) :: m
        type(win_event_t), intent(out) :: ev
        integer :: at
        at = 1
        select case (m%verb)
        case ("pointer")
            ev%kind = WIN_EV_MOTION
        case ("down", "up")
            ev%kind = merge(WIN_EV_BUTTON_DOWN, WIN_EV_BUTTON_UP, m%verb == "down")
            ev%button = m%n(1)
            at = 2
        case ("wheel")
            ev%kind = WIN_EV_WHEEL
            ev%wheel_x = real(m%n(4)) / 100.0
            ev%wheel_y = real(m%n(5)) / 100.0
        case ("over", "drop")
            ev%kind = merge(WIN_EV_DRAG, WIN_EV_DROP, m%verb == "over")
            ev%button = m%n(3)
            if (m%verb == "drop") ev%text = m%text
            ev%x = real(m%n(1))
            ev%y = real(m%n(2))
            return
        case default
            return
        end select
        ev%x = real(m%n(at))
        ev%y = real(m%n(at + 1))
        if (win%desk > 0) win%mods = m%n(at + 2)
        ev%mods = win%mods
    end subroutine pointer_event

    subroutine hear_screen(win)
        !! What /dev/input has sent becomes events. Key codes of Linux are those
        !! of X less 8.
        type(window_t), intent(inout) :: win
        type(message_t) :: m
        type(win_event_t) :: ev
        logical :: got
        do
            call screen_next(m, got)
            if (.not. got) return
            if (m%verb == "code") then
                call hold_modifier(win, m%n(1), m%n(2))
                if (m%n(2) == 0) call key_release(win, m%n(1) + 8)
                if (m%n(2) /= 0) call key_press(win, m%n(1) + 8, held_state(win), m%n(2) == 2)
                cycle
            end if
            call pointer_event(win, m, ev)
            if (ev%kind /= WIN_EV_NONE) call push(win, ev)
        end do
    end subroutine hear_screen

    subroutine hold_modifier(win, code, state)
        !! `down` of the keys 0 to 7 is free, as X counts them from 8 on: 1 is
        !! Caps Lock and 2 Num Lock, which stay on until the next press.
        type(window_t), intent(inout) :: win
        integer, intent(in) :: code, state
        integer, parameter :: CAPS = 58, NUM = 69
        if (code < 0 .or. code > 247) return
        if (code == CAPS .and. state == 1) win%down(1) = .not. win%down(1)
        if (code == NUM .and. state == 1) win%down(2) = .not. win%down(2)
        win%down(code + 8) = state /= 0
        call set_mods(win, held_state(win))
    end subroutine hold_modifier

    integer function held_state(win) result(state)
        !! The modifier bits of X: Shift 1, Lock 2, Control 4, Alt 8, Num Lock 16,
        !! Meta 64, AltGr 128.
        type(window_t), intent(in) :: win
        state = 0
        associate (d => win%down)
            if (d(42 + 8) .or. d(54 + 8)) state = state + 1
            if (d(1)) state = state + 2
            if (d(29 + 8) .or. d(97 + 8)) state = state + 4
            if (d(56 + 8)) state = state + 8
            if (d(2)) state = state + 16
            if (d(125 + 8) .or. d(126 + 8)) state = state + 64
            if (d(100 + 8)) state = state + 128
        end associate
    end function held_state

    subroutine win_wait(win, timeout)
        !! Block until an X event arrives, another thread calls win_wake, or
        !! `timeout` seconds pass (negative: no limit).
        type(window_t), intent(inout) :: win
        real, intent(in) :: timeout
        integer(c_int) :: ms
        logical :: woken
#ifndef FORTWIN_FORTOS
        type(pollfd_t) :: fds(2)
        integer(c_int) :: n
        type(c_ptr) :: p
#endif
        if (win%npending > 0 .or. win%lost) return
#ifdef FORTWIN_FORTOS
        if (is_woken) then
            is_woken = .false.
            call push(win, win_event_t(kind=WIN_EV_WAKE))
            return
        end if
#endif
        if (win%desk > 0) then
            call desk_wait(win%desk, timeout, woken)
            if (woken) call push(win, win_event_t(kind=WIN_EV_WAKE))
            return
        end if
        ms = -1
        if (timeout >= 0.0) ms = int(timeout * 1000.0, c_int)
#ifdef FORTWIN_FORTOS
        if (screen_wait(ms)) call push(win, win_event_t(kind=WIN_EV_WAKE))
#else
        if (win%on_screen) then
            if (screen_wait(ms, wake_fds(1))) call drain_wakes(win)
            return
        end if
        if (c_associated(win%conn)) then
            if (xcb_connection_has_error(win%conn) /= 0) return
        end if
        ! Events already read by xcb must not wait for the socket.
        p = xcb_poll_for_event(win%conn)
        if (c_associated(p)) then
            call translate(win, p, .true.)
            call c_free(p)
            return
        end if
        if (xcb_flush(win%conn) > 0) continue
        fds(1) = pollfd_t(win%xfd, 1_c_short, 0_c_short) ! POLLIN
        fds(2) = pollfd_t(wake_fds(1), 1_c_short, 0_c_short)
        n = c_poll(fds, int(merge(2, 1, wake_fds(1) >= 0), c_long), ms)
        if (n > 0 .and. wake_fds(1) >= 0) then
            if (iand(int(fds(2)%revents), 1) /= 0) call drain_wakes(win)
        end if
#endif
    end subroutine win_wait

#ifndef FORTWIN_FORTOS
    subroutine drain_wakes(win)
        type(window_t), intent(inout) :: win
        integer(int8), target :: drain(64)
        do while (c_read(wake_fds(1), c_loc(drain), 64_c_size_t) > 0)
        end do
        call push(win, win_event_t(kind=WIN_EV_WAKE))
    end subroutine drain_wakes

#endif
    subroutine win_wake() bind(C)
        !! Ends a win_wait from any thread.
#ifdef FORTWIN_FORTOS
        is_woken = .true.
#else
        integer(int8), target, save :: one(1) = 1
        call desk_wake()
        if (wake_fds(2) >= 0) then
            if (c_write(wake_fds(2), c_loc(one), 1_c_size_t) < 0) continue
        end if
#endif
    end subroutine win_wake

    subroutine push(win, ev)
        type(window_t), intent(inout) :: win
        type(win_event_t), intent(in) :: ev
        if (win%npending == size(win%pending)) win%pending = [win%pending, win%pending]
        win%npending = win%npending + 1
        win%pending(win%npending) = ev
    end subroutine push

    recursive subroutine translate(win, p, peek)
        !! An xcb event into zero or more window events.
        type(window_t), intent(inout) :: win
        type(c_ptr), intent(in) :: p
        logical, intent(in) :: peek
        integer(c_int8_t), pointer :: b(:)
        integer :: kind, w, h, detail, state
        type(win_event_t) :: ev
        type(c_ptr) :: q
        integer(c_int8_t), pointer :: nb(:)
        call c_f_pointer(p, b, [32])
        kind = iand(int(b(1)), 127)
        detail = iand(int(b(2)), 255)
        if (win%has_xkb .and. kind == win%xkb%event_base) then
            ! XKB NewKeyboardNotify or MapNotify: another layout or keymap.
            if (detail <= 1) then
                call load_keymap(win)
                win%has_xkb = xkb_reload(win%xkb, win%conn)
            end if
            return
        end if
        select case (kind)
        case (2, 3) ! KeyPress, KeyRelease
            state = u16(b, 28)
            ! only the server's own times: a selection claimed with the made-up
            ! time of a sent event is refused by the server without a word
            if (b(1) >= 0) win%last_time = transfer(b(5:8), win%last_time)
            call set_mods(win, state)
            if (kind == 3 .and. peek) then
                ! Auto-repeat comes as release and press with one time stamp.
                q = xcb_poll_for_queued_event(win%conn)
                if (c_associated(q)) then
                    call c_f_pointer(q, nb, [32])
                    if (iand(int(nb(1)), 127) == 2 .and. iand(int(nb(2)), 255) == detail .and. &
                        all(nb(5:8) == b(5:8))) then
                        call key_press(win, detail, u16(nb, 28), .true.)
                        call c_free(q)
                        return
                    end if
                    call key_release(win, detail)
                    call translate(win, q, .true.)
                    call c_free(q)
                    return
                end if
            end if
            if (kind == 2) then
                ! A copy: key_press marks the key as down before it reads repeat.
                call key_press(win, detail, state, (win%down(detail)))
            else
                call key_release(win, detail)
            end if
        case (4, 5) ! ButtonPress, ButtonRelease
            call set_mods(win, u16(b, 28))
            ev%x = real(s16(b, 24))
            ev%y = real(s16(b, 26))
            ev%mods = win%mods
            select case (detail)
            case (4, 5, 6, 7)
                if (kind == 4) then
                    ev%kind = WIN_EV_WHEEL
                    if (detail == 4) ev%wheel_y = 1.0
                    if (detail == 5) ev%wheel_y = -1.0
                    if (detail == 6) ev%wheel_x = -1.0
                    if (detail == 7) ev%wheel_x = 1.0
                    call push(win, ev)
                end if
            case default
                ev%kind = merge(WIN_EV_BUTTON_DOWN, WIN_EV_BUTTON_UP, kind == 4)
                ev%button = detail
                call push(win, ev)
            end select
        case (6) ! MotionNotify
            call set_mods(win, u16(b, 28))
            ev%kind = WIN_EV_MOTION
            ev%x = real(s16(b, 24))
            ev%y = real(s16(b, 26))
            call push(win, ev)
        case (8) ! LeaveNotify
            ev%kind = WIN_EV_LEAVE
            call push(win, ev)
        case (9)
            ev%kind = WIN_EV_FOCUS_IN
            call push(win, ev)
        case (10)
            win%down = .false.
            win%mods = 0
            ev%kind = WIN_EV_FOCUS_OUT
            call push(win, ev)
        case (12) ! Expose
            if (u16(b, 16) == 0) then ! last of a series
                ev%kind = WIN_EV_EXPOSE
                win%needs_all = .true.
                call push(win, ev)
            end if
        case (17) ! DestroyNotify
            if (transfer(b(9:12), 0_c_int32_t) == win%id) then
                win%id = 0
                win%mapped = .false.
                win%visible = .false.
                ev%kind = WIN_EV_CLOSE
                call push(win, ev)
            end if
        case (19) ! MapNotify
            win%mapped = .true.
            ! Resizes uncover the background colour, not copies of the frame.
            call restore_background(win)
        case (18) ! UnmapNotify
            win%mapped = .false.
        case (22) ! ConfigureNotify
            w = u16(b, 20)
            h = u16(b, 22)
            if (w /= win%width .or. h /= win%height) then
                win%width = w
                win%height = h
                win%needs_all = .true.
                ev%kind = WIN_EV_RESIZE
                call push(win, ev)
            end if
        case (28) ! PropertyNotify
            continue
        case (29) ! SelectionClear
            call selection_cleared(win, transfer(b(13:16), 0_c_int32_t))
        case (30) ! SelectionRequest
            call answer_request(win, b)
        case (33) ! ClientMessage
            if (transfer(b(13:16), 0_c_int32_t) == win%a_delete) then
                ev%kind = WIN_EV_CLOSE
                call push(win, ev)
            else if (transfer(b(9:12), 0_c_int32_t) == win%a_dnd_position) then
                ! a drag over the window: files are taken, as copies
                call dnd_reply(win, transfer(b(13:16), 0_c_int32_t), win%a_dnd_status, 1_c_int32_t, &
                    win%a_dnd_copy, .true.)
            else if (transfer(b(9:12), 0_c_int32_t) == win%a_dnd_drop) then
                call dnd_drop(win, transfer(b(13:16), 0_c_int32_t), transfer(b(21:24), 0_c_int32_t))
            end if
        case (34) ! MappingNotify
            call load_keymap(win)
            if (win%has_xkb) win%has_xkb = xkb_reload(win%xkb, win%conn)
        end select
    end subroutine translate

    subroutine set_mods(win, state)
        type(window_t), intent(inout) :: win
        integer, intent(in) :: state
        win%mods = 0
        if (iand(state, 1) /= 0) win%mods = ior(win%mods, WIN_MOD_SHIFT)
        if (iand(state, 4) /= 0) win%mods = ior(win%mods, WIN_MOD_CTRL)
        if (iand(state, 8) /= 0) win%mods = ior(win%mods, WIN_MOD_ALT)
        if (iand(state, 64) /= 0) win%mods = ior(win%mods, WIN_MOD_META)
    end subroutine set_mods

    ! --- keyboard -------------------------------------------------------------------

    subroutine load_keymap(win)
        !! The core keyboard mapping and which modifier bits are AltGr and NumLock.
        type(window_t), intent(inout) :: win
        integer(c_int8_t), pointer :: setup(:), r(:)
        type(c_ptr) :: reply
        integer :: count, k, j, m, kpm, code, sym
        call c_f_pointer(xcb_get_setup(win%conn), setup, [40])
        win%min_keycode = iand(int(setup(35)), 255)
        win%max_keycode = iand(int(setup(36)), 255)
        count = win%max_keycode - win%min_keycode + 1
        reply = xcb_get_keyboard_mapping_reply(win%conn, xcb_get_keyboard_mapping(win%conn, &
            int(win%min_keycode, c_int8_t), int(count, c_int8_t)), c_null_ptr)
        if (.not. c_associated(reply)) return
        call c_f_pointer(reply, r, [32])
        win%per_keycode = iand(int(r(2)), 255)
        call c_f_pointer(reply, r, [32 + 4 * win%per_keycode * count])
        if (allocated(win%keysyms)) deallocate (win%keysyms)
        allocate (win%keysyms(win%per_keycode, win%min_keycode:win%max_keycode))
        do k = 0, count - 1
            do j = 1, win%per_keycode
                win%keysyms(j, win%min_keycode + k) = transfer(r(33 + 4 * (k * win%per_keycode + &
                    j - 1):36 + 4 * (k * win%per_keycode + j - 1)), 0_c_int32_t)
            end do
        end do
        call c_free(reply)
        ! Modifier bits of ISO_Level3_Shift / Mode_switch and Num_Lock.
        reply = xcb_get_modifier_mapping_reply(win%conn, xcb_get_modifier_mapping(win%conn), &
            c_null_ptr)
        if (.not. c_associated(reply)) return
        call c_f_pointer(reply, r, [32])
        kpm = iand(int(r(2)), 255)
        call c_f_pointer(reply, r, [32 + 8 * kpm])
        win%level3_mask = 0
        win%numlock_mask = 0
        do m = 0, 7
            do k = 0, kpm - 1
                code = iand(int(r(33 + m * kpm + k)), 255)
                if (code < win%min_keycode .or. code > win%max_keycode) cycle
                do j = 1, win%per_keycode
                    sym = win%keysyms(j, code)
                    if (sym == int(z'FE03') .or. sym == int(z'FF7E')) &
                        win%level3_mask = ior(win%level3_mask, ishft(1, m))
                    if (sym == int(z'FF7F')) win%numlock_mask = ior(win%numlock_mask, ishft(1, m))
                end do
            end do
        end do
        call c_free(reply)
    end subroutine load_keymap

    integer function keysym_of(win, code, state) result(sym)
        !! The keysym of a key in the given modifier state (core protocol
        !! rules with XKB's compatibility layout of levels 3 and 4 in columns 5, 6).
        type(window_t), intent(in) :: win
        integer, intent(in) :: code, state
        integer :: col
        logical :: shift, lock, level3
        sym = 0
        if (.not. allocated(win%keysyms)) return
        if (code < win%min_keycode .or. code > win%max_keycode) return
        shift = iand(state, 1) /= 0
        lock = iand(state, 2) /= 0
        level3 = win%level3_mask /= 0 .and. iand(state, win%level3_mask) /= 0
        col = 1
        if (level3 .and. win%per_keycode >= 5) col = 5
        if (shift) col = col + 1
        if (col > win%per_keycode) col = 1
        sym = win%keysyms(col, code)
        if (sym == 0 .and. col > 1) sym = win%keysyms(col - 1, code)
        ! Keypad keys with NumLock give their digits.
        if (iand(state, win%numlock_mask) /= 0 .and. win%numlock_mask /= 0) then
            if (win%keysyms(2, code) >= int(z'FFAA') .and. win%keysyms(2, code) <= int(z'FFB9')) &
                sym = win%keysyms(merge(1, 2, shift), code)
        end if
        ! Caps Lock: lower-case letters become capitals.
        if (lock .and. .not. shift .and. sym >= iachar("a") .and. sym <= iachar("z")) &
            sym = sym - 32
        if (lock .and. .not. shift .and. sym >= 224 .and. sym <= 254 .and. sym /= 247) &
            sym = sym - 32
    end function keysym_of

    subroutine key_press(win, code, state, repeat)
        type(window_t), intent(inout) :: win
        integer, intent(in) :: code, state
        logical, intent(in) :: repeat
        type(win_event_t) :: ev
        integer :: sym, status
        logical :: typing
        character(len=:), allocatable :: text
        win%down(code) = .true.
        if (win%has_xkb) then
            call xkb_set_state(win%xkb, state)
            sym = xkb_sym(win%xkb, code)
            ev%codepoint = xkb_shortcut_char(win%xkb, code)
        else
            sym = keysym_of(win, code, state)
            ev%codepoint = keysym_to_ucs(keysym_of(win, code, 0))
        end if
        ev%kind = WIN_EV_KEY_DOWN
        ev%key = named_key(sym)
        if (ev%codepoint >= iachar("A") .and. ev%codepoint <= iachar("Z")) &
            ev%codepoint = ev%codepoint + 32
        ev%mods = win%mods
        ev%repeat = repeat
        ! Text: printable characters without Ctrl, Alt or Super, dead keys composed.
        typing = iand(win%mods, WIN_MOD_CTRL + WIN_MOD_ALT + WIN_MOD_META) == 0
        if (.not. typing) then
            win%dead = 0
            if (win%has_xkb) call xkb_compose_reset(win%xkb)
            call push(win, ev)
            return
        end if
        if (win%has_xkb) then
            call compose_xkb(win, code, sym, status, text)
        else
            call compose_core(win, sym, status, text)
        end if
        ! A space that completes a dead key is no key of its own.
        if (status == XKB_COMPOSE_COMPOSED .and. ev%key == WIN_KEY_SPACE) ev%key = WIN_KEY_NONE
        call push(win, ev)
        if (len(text) == 0) return
        if (iachar(text(1:1)) < 32 .or. iachar(text(1:1)) == 127) return
        ev = win_event_t()
        ev%kind = WIN_EV_TEXT
        ev%mods = win%mods
        ev%text = text
        call push(win, ev)
    end subroutine key_press

    subroutine compose_xkb(win, code, sym, status, text)
        !! The text of a key with the Compose sequences of the locale. A dead
        !! key and a character that do not compose type both, as US
        !! International does elsewhere; other keys cancel a dead key.
        type(window_t), intent(inout) :: win
        integer, intent(in) :: code, sym
        integer, intent(out) :: status
        character(len=:), allocatable, intent(out) :: text
        integer :: dead
        text = ""
        status = xkb_feed(win%xkb, sym)
        select case (status)
        case (XKB_COMPOSE_NOTHING)
            text = xkb_text(win%xkb, code)
        case (XKB_COMPOSE_COMPOSING)
            ! Remember a lone dead key; a longer sequence has no fallback.
            win%dead = merge(sym, 0, is_dead(sym) .and. win%dead == 0)
        case (XKB_COMPOSE_COMPOSED)
            text = xkb_composed(win%xkb)
            if (len(text) == 0) text = xkb_text(win%xkb, code)
            call xkb_compose_reset(win%xkb)
            win%dead = 0
        case (XKB_COMPOSE_CANCELLED)
            dead = win%dead
            win%dead = 0
            call xkb_compose_reset(win%xkb)
            if (dead == 0) return
            if (is_dead(sym)) then
                text = xkb_alone(win%xkb, dead)
                if (xkb_feed(win%xkb, sym) == XKB_COMPOSE_COMPOSING) win%dead = sym
            else if (named_key(sym) == WIN_KEY_NONE .or. named_key(sym) == WIN_KEY_SPACE) then
                text = xkb_text(win%xkb, code)
                if (len(text) > 0) text = xkb_alone(win%xkb, dead) // text
            end if
        case default ! a modifier: the sequence goes on
            status = XKB_COMPOSE_NOTHING
        end select
    end subroutine compose_xkb

    subroutine compose_core(win, sym, status, text)
        !! The text of a key with fortwin's own dead keys (without libxkbcommon).
        type(window_t), intent(inout) :: win
        integer, intent(in) :: sym
        integer, intent(out) :: status
        character(len=:), allocatable, intent(out) :: text
        integer :: ucs
        text = ""
        status = XKB_COMPOSE_NOTHING
        ucs = keysym_to_ucs(sym)
        if (is_dead_key(sym)) then
            status = XKB_COMPOSE_COMPOSING
            if (win%dead /= 0) text = utf8(dead_alone(win%dead))
            win%dead = sym
        else if (ucs < 32 .or. ucs == 127) then
            ! Modifiers keep a pending dead key, named keys cancel it.
            if (named_key(sym) /= WIN_KEY_NONE) win%dead = 0
        else if (win%dead == 0) then
            text = utf8(ucs)
        else
            status = XKB_COMPOSE_COMPOSED
            if (ucs == 32 .or. compose_dead(win%dead, ucs) /= ucs) then
                text = utf8(compose_dead(win%dead, ucs))
            else
                text = utf8(dead_alone(win%dead)) // utf8(ucs)
            end if
            win%dead = 0
        end if
    end subroutine compose_core

    pure logical function is_dead(sym)
        !! Any dead keysym (dead_grave .. dead_greek and the newer ones).
        integer, intent(in) :: sym
        is_dead = sym >= int(z'FE50') .and. sym <= int(z'FE93')
    end function is_dead

    subroutine key_release(win, code)
        type(window_t), intent(inout) :: win
        integer, intent(in) :: code
        type(win_event_t) :: ev
        win%down(code) = .false.
        ev%kind = WIN_EV_KEY_UP
        ev%key = named_key(keysym_of(win, code, 0))
        if (win%has_xkb) then
            ev%codepoint = xkb_shortcut_char(win%xkb, code)
        else
            ev%codepoint = keysym_to_ucs(keysym_of(win, code, 0))
        end if
        if (ev%codepoint >= iachar("A") .and. ev%codepoint <= iachar("Z")) &
            ev%codepoint = ev%codepoint + 32
        ev%mods = win%mods
        call push(win, ev)
    end subroutine key_release

    subroutine win_send_key(win, codepoint, state)
        !! A synthetic key press and release of the key that types `codepoint`
        !! with modifier state `state` (X protocol bits), sent to the window
        !! itself (for tests and scripted input).
        type(window_t), intent(inout) :: win
        integer, intent(in) :: codepoint, state
        integer(c_int8_t) :: ev(32)
        integer :: code, k
        type(xcb_cookie_t) :: ck
        code = 0
        do k = win%min_keycode, win%max_keycode
            if (keysym_to_ucs(keysym_of(win, k, state)) == codepoint .or. &
                keysym_of(win, k, state) == codepoint) then
                code = k
                exit
            end if
        end do
        if (code == 0) return
        do k = 2, 3
            ev = 0
            ev(1) = int(k, c_int8_t)
            ev(2) = int(code - 256 * (code / 128), c_int8_t)
            ev(5:8) = transfer(int(k, c_int32_t), ev(1:4))
            ev(9:12) = transfer(win%root, ev(1:4))
            ev(13:16) = transfer(win%id, ev(1:4))
            ev(29:30) = transfer(int(state, c_int16_t), ev(1:2))
            ev(31) = 1
            ck = xcb_send_event(win%conn, 0_c_int8_t, win%id, 0_c_int32_t, ev)
        end do
        if (xcb_flush(win%conn) > 0) continue
    end subroutine win_send_key

    ! --- selections ------------------------------------------------------------------

    subroutine win_clipboard_set(win, text, html)
        !! `text` on the clipboard, and with `html` the same content as HTML
        !! for applications that keep formatting.
        type(window_t), intent(inout) :: win
        character(*), intent(in) :: text
        character(*), intent(in), optional :: html
        if (win%desk > 0 .or. win%on_screen) then
            if (win%desk > 0) call desk_tell(win%desk, "copy", [1], text)
            win%clipboard%text = text
            return
        end if
        call own(win, win%a_clipboard, text)
        win%clipboard%html = ""
        if (present(html)) win%clipboard%html = html
    end subroutine win_clipboard_set

    function win_clipboard_html(win) result(html)
        !! The clipboard's content as HTML, "" when it holds none.
        type(window_t), intent(inout) :: win
        character(len=:), allocatable :: html
        html = ""
        if (win%desk > 0 .or. win%on_screen) return
        if (win%clipboard%owned) then
            html = ""
            if (allocated(win%clipboard%html)) html = win%clipboard%html
        else
            html = from_utf16(request(win, win%a_clipboard, win%a_html))
        end if
    end function win_clipboard_html

    function from_utf16(s) result(t)
        !! HTML some browsers put on the clipboard as UTF-16 with a byte order
        !! mark, in UTF-8; other text unchanged.
        character(*), intent(in) :: s
        character(len=:), allocatable :: t
        integer :: k, u, lo
        logical :: le
        t = s
        if (len(s) < 2) return
        if (s(1:2) == achar(255) // achar(254)) then
            le = .true.
        else if (s(1:2) == achar(254) // achar(255)) then
            le = .false.
        else
            return
        end if
        t = ""
        k = 3
        do while (k + 1 <= len(s))
            if (le) then
                u = iachar(s(k:k)) + 256 * iachar(s(k + 1:k + 1))
            else
                u = 256 * iachar(s(k:k)) + iachar(s(k + 1:k + 1))
            end if
            k = k + 2
            if (u >= 55296 .and. u <= 56319 .and. k + 1 <= len(s)) then
                if (le) then
                    lo = iachar(s(k:k)) + 256 * iachar(s(k + 1:k + 1))
                else
                    lo = 256 * iachar(s(k:k)) + iachar(s(k + 1:k + 1))
                end if
                k = k + 2
                u = 65536 + (u - 55296) * 1024 + (lo - 56320)
            end if
            t = t // utf8(u)
        end do
    end function from_utf16

    subroutine win_primary_set(win, text)
        type(window_t), intent(inout) :: win
        character(*), intent(in) :: text
        if (win%desk > 0 .or. win%on_screen) then
            if (win%desk > 0) call desk_tell(win%desk, "copy", [2], text)
            win%primary%text = text
            return
        end if
        call own(win, win%a_primary, text)
    end subroutine win_primary_set

    logical function win_drag(win, what, text) result(is_carried)
        !! The pressed button of the pointer pulls this out of the window: a text
        !! (WIN_DRAG_TEXT) or the paths of files, one per line (WIN_DRAG_FILES),
        !! and WIN_DRAG_NOTHING gives it up. WIN_EV_DROP comes in the window where
        !! the button is let go, which can be this one. .false.: only inside
        !! fortdesk, a program can do no more than carry it within its window.
        type(window_t), intent(inout) :: win
        integer, intent(in) :: what
        character(*), intent(in) :: text
        is_carried = .false.
        if (win%desk > 0) is_carried = desk_drag(win%desk, what, text)
    end function win_drag

    function win_clipboard_get(win) result(text)
        type(window_t), intent(inout) :: win
        character(len=:), allocatable :: text
        if (win%desk > 0) then
            text = desk_paste(win%desk, 1)
            return
        end if
        if (win%clipboard%owned .or. win%on_screen) then
            text = win%clipboard%text
        else
            text = request(win, win%a_clipboard, win%a_utf8)
        end if
    end function win_clipboard_get

    function win_primary_get(win) result(text)
        type(window_t), intent(inout) :: win
        character(len=:), allocatable :: text
        if (win%desk > 0) then
            text = desk_paste(win%desk, 2)
            return
        end if
        if (win%primary%owned .or. win%on_screen) then
            text = win%primary%text
        else
            text = request(win, win%a_primary, win%a_utf8)
        end if
    end function win_primary_get

    subroutine own(win, selection, text)
        type(window_t), intent(inout) :: win
        integer(c_int32_t), intent(in) :: selection
        character(*), intent(in) :: text
        type(xcb_cookie_t) :: ck
        if (selection == win%a_clipboard) then
            win%clipboard%text = text
            win%clipboard%html = ""
            win%clipboard%owned = .true.
        else
            win%primary%text = text
            win%primary%html = ""
            win%primary%owned = .true.
        end if
        ck = xcb_set_selection_owner(win%conn, win%id, selection, win%last_time)
        if (xcb_flush(win%conn) > 0) continue
    end subroutine own

    subroutine selection_cleared(win, selection)
        type(window_t), intent(inout) :: win
        integer(c_int32_t), intent(in) :: selection
        if (selection == win%a_clipboard) win%clipboard%owned = .false.
        if (selection == win%a_primary) win%primary%owned = .false.
    end subroutine selection_cleared

    subroutine answer_request(win, b)
        !! Another client asks for our selection: UTF8_STRING, STRING or TEXT
        !! as one property (large texts are rare enough not to use INCR here),
        !! text/html where we hold HTML, TARGETS as the list of those.
        type(window_t), intent(inout) :: win
        integer(c_int8_t), intent(in) :: b(32)
        integer(c_int32_t) :: requestor, selection, target, property
        integer(c_int32_t), target :: targets(5)
        character(len=:), allocatable, target :: text, html
        integer(c_int32_t) :: n_targets
        integer(c_int8_t) :: ev(32)
        type(xcb_cookie_t) :: ck
        requestor = transfer(b(13:16), 0_c_int32_t)
        selection = transfer(b(17:20), 0_c_int32_t)
        target = transfer(b(21:24), 0_c_int32_t)
        property = transfer(b(25:28), 0_c_int32_t)
        if (property == 0) property = target
        text = ""
        html = ""
        if (selection == win%a_clipboard .and. win%clipboard%owned) then
            text = win%clipboard%text
            if (allocated(win%clipboard%html)) html = win%clipboard%html
        end if
        if (selection == win%a_primary .and. win%primary%owned) text = win%primary%text
        if (target == win%a_targets) then
            targets = [win%a_targets, win%a_utf8, 31_c_int32_t, win%a_text, win%a_html]
            n_targets = merge(5_c_int32_t, 4_c_int32_t, len(html) > 0)
            ck = xcb_change_property(win%conn, 0_c_int8_t, requestor, property, 4_c_int32_t, &
                32_c_int8_t, n_targets, c_loc(targets))
        else if (target == win%a_html .and. len(html) > 0) then
            ck = xcb_change_property(win%conn, 0_c_int8_t, requestor, property, win%a_html, &
                8_c_int8_t, int(len(html), c_int32_t), c_loc(html))
        else if (target == win%a_utf8 .or. target == 31 .or. target == win%a_text) then
            if (len(text) == 0) text = " "
            ck = xcb_change_property(win%conn, 0_c_int8_t, requestor, property, &
                merge(win%a_utf8, 31_c_int32_t, target /= 31), 8_c_int8_t, &
                int(len(text), c_int32_t), c_loc(text))
        else
            property = 0
        end if
        ev = 0
        ev(1) = 31 ! SelectionNotify
        ev(5:8) = b(5:8) ! time
        ev(9:12) = transfer(requestor, ev(1:4))
        ev(13:16) = transfer(selection, ev(1:4))
        ev(17:20) = transfer(target, ev(1:4))
        ev(21:24) = transfer(property, ev(1:4))
        ck = xcb_send_event(win%conn, 0_c_int8_t, requestor, 0_c_int32_t, ev)
        if (xcb_flush(win%conn) > 0) continue
    end subroutine answer_request

    function request(win, selection, target) result(text)
        !! The owner's content as `target` (UTF8_STRING, text/html), incremental
        !! transfers included, waiting up to two seconds; other events
        !! meanwhile are kept.
        type(window_t), intent(inout) :: win
        integer(c_int32_t), intent(in) :: selection, target
        character(len=:), allocatable :: text
        type(xcb_cookie_t) :: ck
        type(c_ptr) :: p
        integer(c_int8_t), pointer :: b(:)
        real(c_double) :: deadline
        integer :: kind
        type(pollfd_t) :: fds(1)
        logical :: incr
        text = ""
        ck = xcb_convert_selection(win%conn, win%id, selection, target, win%a_property, &
            win%last_time)
        if (xcb_flush(win%conn) > 0) continue
        deadline = win_time() + 2.0d0
        incr = .false.
        do while (win_time() < deadline)
            p = xcb_poll_for_event(win%conn)
            if (.not. c_associated(p)) then
                fds(1) = pollfd_t(win%xfd, 1_c_short, 0_c_short)
                if (c_poll(fds, 1_c_long, 50_c_int) < 0) exit
                cycle
            end if
            call c_f_pointer(p, b, [32])
            kind = iand(int(b(1)), 127)
            if (kind == 31 .and. .not. incr) then
                if (transfer(b(21:24), 0_c_int32_t) == 0) then
                    call c_free(p)
                    return
                end if
                text = take_property(win, incr)
                call c_free(p)
                if (.not. incr) return
            else if (kind == 28 .and. incr) then
                ! INCR: each new value of the property is the next piece.
                if (transfer(b(5:8), 0_c_int32_t) == win%id .and. &
                    transfer(b(9:12), 0_c_int32_t) == win%a_property .and. b(17) == 0) then
                    block
                        character(len=:), allocatable :: piece
                        logical :: more
                        piece = take_property(win, more)
                        call c_free(p)
                        if (len(piece) == 0) return
                        text = text // piece
                        cycle
                    end block
                end if
                call c_free(p)
            else
                call translate(win, p, .false.)
                call c_free(p)
            end if
        end do
    end function request

    subroutine dnd_reply(win, source, kind, accept, action, status)
        !! XdndStatus (status) or XdndFinished to the drag's source window.
        type(window_t), intent(inout) :: win
        integer(c_int32_t), intent(in) :: source, kind, accept, action
        logical, intent(in) :: status
        integer(c_int8_t), target :: ev(32)
        type(xcb_cookie_t) :: ck
        ev = 0
        ev(1) = 33
        ev(2) = 32
        ev(5:8) = transfer(source, ev(1:4))
        ev(9:12) = transfer(kind, ev(1:4))
        ev(13:16) = transfer(win%id, ev(1:4))
        ev(17:20) = transfer(accept, ev(1:4))
        if (status) then
            ev(29:32) = transfer(action, ev(1:4))
        else
            ev(21:24) = transfer(action, ev(1:4))
        end if
        ck = xcb_send_event(win%conn, 0_c_int8_t, source, 0_c_int32_t, ev)
        if (xcb_flush(win%conn) > 0) continue
    end subroutine dnd_reply

    subroutine dnd_drop(win, source, time)
        !! The files of a drop, read as text/uri-list, queued for
        !! win_pop_open_file; the source told the drop is done.
        type(window_t), intent(inout) :: win
        integer(c_int32_t), intent(in) :: source, time
        character(len=:), allocatable :: list
        type(dropped_t), allocatable :: paths(:)
        integer :: a
        integer(c_int32_t) :: was
        was = win%last_time
        if (time /= 0) win%last_time = time
        list = request(win, win%a_dnd_selection, win%a_uri_list)
        win%last_time = was
        call dnd_reply(win, source, win%a_dnd_finished, merge(1_c_int32_t, 0_c_int32_t, len(list) > 0), &
            win%a_dnd_copy, .false.)
        paths = win_uri_paths(list)
        do a = 1, size(paths)
            call queue_drop(paths(a)%path)
        end do
    end subroutine dnd_drop

    function win_uri_paths(list) result(paths)
        !! The local files of a text/uri-list: file:// lines, their host left
        !! out and their %XX escapes undone; comments and other schemes skipped.
        character(*), intent(in) :: list
        type(dropped_t), allocatable :: paths(:), grown(:)
        character(len=:), allocatable :: line
        integer :: a, b
        allocate (paths(0))
        a = 1
        do while (a <= len(list))
            b = index(list(a:), achar(10))
            if (b == 0) then
                line = list(a:)
                a = len(list) + 1
            else
                line = list(a:a + b - 2)
                a = a + b
            end if
            if (len(line) > 0) then
                if (line(len(line):len(line)) == achar(13)) line = line(1:len(line) - 1)
            end if
            if (len(line) < 8) cycle
            if (line(1:7) /= "file://") cycle
            line = line(8:)
            if (line(1:1) /= "/") then
                if (index(line, "/") == 0) cycle
                line = line(index(line, "/"):)
            end if
            allocate (grown(size(paths) + 1))
            grown(1:size(paths)) = paths
            grown(size(grown))%path = unescape(line)
            call move_alloc(grown, paths)
        end do
    end function win_uri_paths

    function unescape(s) result(t)
        !! %XX escapes of a URI as their bytes.
        character(*), intent(in) :: s
        character(len=:), allocatable :: t
        integer :: k, code, ios
        t = ""
        k = 1
        do while (k <= len(s))
            if (s(k:k) == "%" .and. k + 2 <= len(s)) then
                read (s(k + 1:k + 2), '(z2)', iostat=ios) code
                if (ios == 0) then
                    t = t // achar(code)
                    k = k + 3
                    cycle
                end if
            end if
            t = t // s(k:k)
            k = k + 1
        end do
    end function unescape

    subroutine queue_drop(path)
        character(*), intent(in) :: path
        type(dropped_t), allocatable :: grown(:)
        if (.not. allocated(drops)) allocate (drops(0))
        allocate (grown(size(drops) + 1))
        grown(1:size(drops)) = drops
        grown(size(drops) + 1)%path = path
        call move_alloc(grown, drops)
    end subroutine queue_drop

    function take_property(win, incr) result(text)
        !! Our selection property's value, deleted after reading; incr tells
        !! that the owner announced an incremental transfer instead.
        type(window_t), intent(inout) :: win
        logical, intent(out) :: incr
        character(len=:), allocatable :: text
        type(c_ptr) :: reply
        integer(c_int8_t), pointer :: r(:)
        integer :: n, typ, k
        type(xcb_cookie_t) :: ck
        incr = .false.
        text = ""
        reply = xcb_get_property_reply(win%conn, xcb_get_property(win%conn, 1_c_int8_t, &
            win%id, win%a_property, 0_c_int32_t, 0_c_int32_t, int(z'3FFFFFFF', c_int32_t)), &
            c_null_ptr)
        if (.not. c_associated(reply)) return
        call c_f_pointer(reply, r, [32])
        typ = transfer(r(9:12), 0_c_int32_t)
        n = transfer(r(17:20), 0_c_int32_t) * max(1, iand(int(r(2)), 255) / 8)
        if (typ == win%a_incr) then
            incr = .true.
            call c_free(reply)
            ck = xcb_delete_property(win%conn, win%id, win%a_property)
            if (xcb_flush(win%conn) > 0) continue
            return
        end if
        call c_f_pointer(reply, r, [32 + n])
        text = repeat(" ", n)
        do k = 1, n
            text(k:k) = achar(iand(int(r(32 + k)), 255))
        end do
        call c_free(reply)
    end function take_property

    function property_text(win, w, prop, typ) result(text)
        type(window_t), intent(inout) :: win
        integer(c_int32_t), intent(in) :: w, prop, typ
        character(len=:), allocatable :: text
        type(c_ptr) :: reply
        integer(c_int8_t), pointer :: r(:)
        integer :: n, k
        text = ""
        reply = xcb_get_property_reply(win%conn, xcb_get_property(win%conn, 0_c_int8_t, w, prop, &
            typ, 0_c_int32_t, 1048576_c_int32_t), c_null_ptr)
        if (.not. c_associated(reply)) return
        call c_f_pointer(reply, r, [32])
        n = transfer(r(17:20), 0_c_int32_t)
        call c_f_pointer(reply, r, [32 + n])
        text = repeat(" ", n)
        do k = 1, n
            text(k:k) = achar(iand(int(r(32 + k)), 255))
        end do
        call c_free(reply)
    end function property_text

    ! --- helpers ------------------------------------------------------------------------

    subroutine intern_atoms(win)
        !! The numbers of the names a window uses. All questions go out before the
        !! first answer is awaited, so they cost one way to the server, not one each.
        type(window_t), intent(inout) :: win
        character(len=28), parameter :: names(25) = [character(len=28) :: &
            "WM_PROTOCOLS", "WM_DELETE_WINDOW", "CLIPBOARD", &
            "TARGETS", "UTF8_STRING", "text/html", &
            "TEXT", "INCR", "FORTWIN_SELECTION", &
            "_NET_WM_NAME", "_NET_WM_STATE", "_NET_WM_STATE_MAXIMIZED_HORZ", &
            "_NET_WM_STATE_MAXIMIZED_VERT", "_NET_WM_STATE_FULLSCREEN", "TIMESTAMP", &
            "XdndAware", "XdndEnter", "XdndPosition", &
            "XdndStatus", "XdndDrop", "XdndFinished", &
            "XdndSelection", "text/uri-list", "XdndActionCopy", &
            "_NET_WM_PID"]
        type(xcb_cookie_t) :: asked(size(names))
        integer(c_int32_t) :: a(size(names))
        integer :: k
        do k = 1, size(names)
            asked(k) = xcb_intern_atom(win%conn, 0_c_int8_t, int(len_trim(names(k)), c_int16_t), names(k))
        end do
        do k = 1, size(names)
            a(k) = atom_of(win, asked(k))
        end do
        win%a_protocols = a(1)
        win%a_delete = a(2)
        win%a_clipboard = a(3)
        win%a_targets = a(4)
        win%a_utf8 = a(5)
        win%a_html = a(6)
        win%a_text = a(7)
        win%a_incr = a(8)
        win%a_property = a(9)
        win%a_net_name = a(10)
        win%a_net_state = a(11)
        win%a_max_h = a(12)
        win%a_max_v = a(13)
        win%a_fullscreen = a(14)
        win%a_timestamp = a(15)
        win%a_dnd_aware = a(16)
        win%a_dnd_enter = a(17)
        win%a_dnd_position = a(18)
        win%a_dnd_status = a(19)
        win%a_dnd_drop = a(20)
        win%a_dnd_finished = a(21)
        win%a_dnd_selection = a(22)
        win%a_uri_list = a(23)
        win%a_dnd_copy = a(24)
        win%a_pid = a(25)
    end subroutine intern_atoms

    integer(c_int32_t) function atom_of(win, asked) result(atom)
        type(window_t), intent(inout) :: win
        type(xcb_cookie_t), intent(in) :: asked
        type(c_ptr) :: r
        integer(c_int8_t), pointer :: b(:)
        atom = 0
        r = xcb_intern_atom_reply(win%conn, asked, c_null_ptr)
        if (.not. c_associated(r)) return
        call c_f_pointer(r, b, [12])
        atom = transfer(b(9:12), atom)
        call c_free(r)
    end function atom_of

    pure integer function u16(b, off)
        integer(c_int8_t), intent(in) :: b(:)
        integer, intent(in) :: off
        u16 = iand(int(b(off + 1)), 255) + 256 * iand(int(b(off + 2)), 255)
    end function u16

    pure integer function s16(b, off)
        integer(c_int8_t), intent(in) :: b(:)
        integer, intent(in) :: off
        s16 = u16(b, off)
        if (s16 >= 32768) s16 = s16 - 65536
    end function s16

    pure function utf8(ucs) result(s)
        integer, intent(in) :: ucs
        character(len=:), allocatable :: s
        if (ucs < 128) then
            s = achar(ucs)
        else if (ucs < 2048) then
            s = achar(192 + ishft(ucs, -6)) // achar(128 + iand(ucs, 63))
        else if (ucs < 65536) then
            s = achar(224 + ishft(ucs, -12)) // achar(128 + iand(ishft(ucs, -6), 63)) // &
                achar(128 + iand(ucs, 63))
        else
            s = achar(240 + ishft(ucs, -18)) // achar(128 + iand(ishft(ucs, -12), 63)) // &
                achar(128 + iand(ishft(ucs, -6), 63)) // achar(128 + iand(ucs, 63))
        end if
    end function utf8

    function win_pop_open_file() result(path)
        !! A file dropped on a window, the oldest first ("" none).
        character(len=:), allocatable :: path
        path = ""
        if (.not. allocated(drops)) return
        if (size(drops) == 0) return
        path = drops(1)%path
        drops = drops(2:)
    end function win_pop_open_file

    logical function win_set_menu(win, spec) result(native)
        !! X11 has no menu bar of the system: the application draws its menus.
        type(window_t), intent(inout) :: win
        character(*), intent(in) :: spec
        native = .false.
        if (len(spec) < 0 .or. win%id < 0) native = .false.
    end function win_set_menu

#endif
end module fortwin
