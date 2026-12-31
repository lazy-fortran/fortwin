module fortwin_screen
    !! The whole screen as one window. FortOS supplies screen and input through
    !! operations 46 to 48. On Linux, FORTWIN=screen selects /dev/fb0 and /dev/input.
    use iso_c_binding
    use iso_fortran_env, only: int8, int16, int32, int64
#ifdef FORTWIN_FORTOS
    use fortstd_wait_fortos, only: system_call, wait_for_any
#else
    use fortstd_status, only: status_t
    use fortstd_system, only: file_t, file_open, file_close, file_write_from, &
        folder_list, OPEN_READ, OPEN_WRITE
    use fortstd_string, only: string_list_t
    use fortwin_xcb, only: pollfd_t, c_poll, c_read
#endif
    use fortwin_events, only: WIN_CURSOR_TEXT, WIN_CURSOR_POINTER, WIN_CURSOR_CROSSHAIR, WIN_CURSOR_MOVE, &
        WIN_CURSOR_RESIZE_EW, WIN_CURSOR_RESIZE_NS
    use fortwin_wire, only: message_t
    implicit none
    private
#ifdef FORTWIN_FORTOS
    public :: screen_is_german
#endif
    public :: screen_is_asked, screen_open, screen_close, screen_next, screen_wait, &
        screen_present, screen_cursor

    integer, parameter :: POINTER_WIDTH = 17, POINTER_HEIGHT = 22
#ifdef FORTWIN_FORTOS
    integer(int64), parameter :: MOUSE_EVENT = 2_int64**48, MILLISECOND = 1000000_int64
    integer, parameter :: EXTENDED_KEYS(71:93) = [102, 103, 104, 0, 105, 0, 106, 0, 107, 108, 109, 110, 111, &
        0, 0, 0, 0, 0, 0, 0, 125, 126, 127]
    logical, save :: extended = .false., pressed(127) = .false.
    integer, save :: buttons = 0
#else
    integer, parameter :: MOST_DEVICES = 16
    integer, parameter :: EV_KEY = 1, EV_REL = 2, REL_X = 0, REL_Y = 1, REL_WHEEL = 8, &
        REL_HWHEEL = 6, BTN_LEFT = 272, BTN_RIGHT = 273, BTN_MIDDLE = 274
    ! struct input_event on 64-bit systems: two times of 8 bytes, then type, code and value
    integer, parameter :: EVENT_BYTES = 24

    type(file_t), save :: screen, devices(MOST_DEVICES)
    integer, save :: ndevices = 0
#endif
    integer, save :: width = 0, height = 0, stride = 0
    integer(int32), allocatable, target, save :: frame(:, :)    ! the last one, in the colours of the screen, without pointer
    integer, allocatable, save :: old(:, :)     ! first and last dot of each line that the screen does not show yet, 0: none
    integer, save :: px = 0, py = 0, shape = 0
    integer, parameter :: NOWHERE = -1000
    integer, save :: shown_at(3) = NOWHERE      ! dots left of the pointer on the screen, lines above it, and its shape
    logical, save :: has_pointer = .false.
    type(message_t), allocatable, save :: arrived(:)

    character(len=POINTER_WIDTH), parameter :: ARROW(POINTER_HEIGHT) = [character(POINTER_WIDTH) :: &
        "#", "##", "#.#", "#..#", "#...#", "#....#", "#.....#", "#......#", "#.......#", "#........#", &
        "#.....#####", "#..#..#", "#.# #..#", "##  #..#", "#    #..#", "     #..#", "      #..#", &
        "      #..#", "       ##", "", "", ""]
    character(len=POINTER_WIDTH), parameter :: BEAM(POINTER_HEIGHT) = [character(POINTER_WIDTH) :: &
        "### ###", "#..#..#", "###.###", "  #.#", "  #.#", "  #.#", "  #.#", "  #.#", "  #.#", "  #.#", &
        "  #.#", "  #.#", "  #.#", "  #.#", "###.###", "#..#..#", "### ###", "", "", "", "", ""]
    character(len=POINTER_WIDTH), parameter :: HAND(POINTER_HEIGHT) = [character(POINTER_WIDTH) :: &
        "    ##", "   #..#", "   #..#", "   #..#", "   #..#", "   #..###", "   #..#..##", " # #..#..#.##", &
        "#.##..#..#.#.#", "#..#.........#", "#............#", " #...........#", " #...........#", &
        "  #.........#", "  #.........#", "   #.......#", "   #.......#", "   #########", "", "", "", ""]
    character(len=POINTER_WIDTH), parameter :: MOVE(POINTER_HEIGHT) = [character(POINTER_WIDTH) :: &
        "       ###", "      ##.##", "     ##...##", "     #.....#", "     ###.###", "  ###  #.#  ###", &
        " ##.#  #.#  #.##", "##..####.####..##", "#...............#", "##..####.####..##", &
        " ##.#  #.#  #.##", "  ###  #.#  ###", "     ###.###", "     #.....#", "     ##...##", &
        "      ##.##", "       ###", "", "", "", "", ""]
    character(len=POINTER_WIDTH), parameter :: CROSS(POINTER_HEIGHT) = [character(POINTER_WIDTH) :: &
        "       #.#", "       #.#", "       #.#", "       #.#", "       #.#", "       #.#", "       #.#", &
        "########.########", ".................", "########.########", "       #.#", "       #.#", &
        "       #.#", "       #.#", "       #.#", "       #.#", "       #.#", "", "", "", "", ""]
    character(len=POINTER_WIDTH), parameter :: WIDE(POINTER_HEIGHT) = [character(POINTER_WIDTH) :: &
        "  ##    ##", " #.#    #.#", "#..######..#", "#..........#", "#..######..#", " #.#    #.#", &
        "  ##    ##", "", "", "", "", "", "", "", "", "", "", "", "", "", "", ""]
    character(len=POINTER_WIDTH), parameter :: TALL(POINTER_HEIGHT) = [character(POINTER_WIDTH) :: &
        "    ###", "   #...#", "  #.....#", " #...#...#", "  ###.###", "    #.#", "    #.#", "    #.#", &
        "    #.#", "    #.#", "    #.#", "    #.#", "  ###.###", " #...#...#", "  #.....#", "   #...#", &
        "    ###", "", "", "", "", ""]
    ! The dot of each shape that lies on the pointer, right and down of its first one, by WIN_CURSOR_*
    integer, parameter :: MARK(2, 0:6) = reshape([0, 0, 3, 8, 4, 0, 8, 8, 8, 8, 6, 3, 5, 8], [2, 7])

contains

    logical function screen_is_asked()
#ifdef FORTWIN_FORTOS
        screen_is_asked = .true.
#else
        character(len=16) :: v
        integer :: stat
        call get_environment_variable("FORTWIN", v, status=stat)
        screen_is_asked = stat == 0 .and. v == "screen"
#endif
    end function screen_is_asked

    logical function screen_open(w, h) result(ok)
        integer, intent(out) :: w, h
#ifdef FORTWIN_FORTOS
        integer(int64) :: dimensions
        ok = .false.
        w = 0
        h = 0
        if (allocated(frame)) return
        dimensions = system_call(46, 2_int64, 1_int64)
        if (dimensions == 0) return
        w = int(ibits(dimensions, 0, 16))
        h = int(ibits(dimensions, 16, 16))
        stride = 4 * int(ibits(dimensions, 32, 32))
        extended = .false.
        pressed = .false.
        buttons = 0
#else
        type(status_t) :: status
        integer :: bits
        character(*), parameter :: ABOUT = "/sys/class/graphics/fb0/"
        ok = .false.
        w = 0
        h = 0
        bits = 0
        stride = 0
        call numbers(ABOUT // "virtual_size", w, h)
        call numbers(ABOUT // "bits_per_pixel", bits)
        call numbers(ABOUT // "stride", stride)
        if (w <= 0 .or. h <= 0 .or. bits /= 32 .or. stride < 4 * w) return
        call file_open(screen, "/dev/fb0", OPEN_WRITE, status)
        if (.not. status%ok()) return
        call open_devices()
#endif
        width = w
        height = h
        allocate (frame(w, h), source=0_int32)
        allocate (arrived(0))
        allocate (old(2, h))
        old(1, :) = 1
        old(2, :) = w
        shown_at = NOWHERE
        px = w / 2
        py = h / 2
        has_pointer = .false.
        ok = .true.
    end function screen_open

#ifndef FORTWIN_FORTOS
    subroutine numbers(name, a, b)
        character(*), intent(in) :: name
        integer, intent(out) :: a
        integer, intent(out), optional :: b
        integer :: unit, stat
        a = 0
        if (present(b)) b = 0
        open (newunit=unit, file=name, status="old", action="read", iostat=stat)
        if (stat /= 0) return
        if (present(b)) read (unit, *, iostat=stat) a, b
        if (.not. present(b)) read (unit, *, iostat=stat) a
        close (unit)
    end subroutine numbers

    subroutine open_devices()
        type(string_list_t) :: names
        integer, allocatable :: kinds(:)
        type(status_t) :: status
        character(len=:), allocatable :: name
        integer :: k
        ndevices = 0
        call folder_list("/dev/input", names, kinds, status)
        if (.not. status%ok()) return
        do k = 1, names%n
            name = names%get(k)
            if (index(name, "event") /= 1 .or. ndevices == MOST_DEVICES) cycle
            call file_open(devices(ndevices + 1), "/dev/input/" // name, OPEN_READ, status)
            if (status%ok()) ndevices = ndevices + 1
        end do
    end subroutine open_devices

#endif
    subroutine screen_close()
#ifdef FORTWIN_FORTOS
        integer(int64) :: ignored
        if (allocated(frame)) ignored = system_call(46, 2_int64, 0_int64)
#else
        type(status_t) :: ignored
        integer :: k
        call file_close(screen, ignored)
        do k = 1, ndevices
            call file_close(devices(k), ignored)
        end do
        ndevices = 0
#endif
        if (allocated(frame)) deallocate (frame, arrived, old)
    end subroutine screen_close

    ! --- input --------------------------------------------------------------------

    subroutine screen_next(m, got)
        !! Verbs: `code CODE STATE` (a key of the keyboard by its number, STATE 0
        !! released, 1 pressed, 2 repeated), `pointer X Y`, `down B X Y`,
        !! `up B X Y`, `wheel X Y 0 DX DY`.
        type(message_t), intent(out) :: m
        logical, intent(out) :: got
#ifdef FORTWIN_FORTOS
        if (size(arrived) == 0) call read_fortos_input()
#else
        type(pollfd_t) :: fds(MOST_DEVICES)
        integer :: k
        if (size(arrived) == 0) then
            call list_devices(fds)
            if (ndevices > 0) then
                if (c_poll(fds, int(ndevices, c_long), 0_c_int) > 0) then
                    do k = 1, ndevices
                        if (iand(int(fds(k)%revents), 1) /= 0) call read_device(fds(k)%fd)
                    end do
                end if
            end if
        end if
#endif
        got = size(arrived) > 0
        if (.not. got) return
        m = arrived(1)
        arrived = arrived(2:)
    end subroutine screen_next

#ifdef FORTWIN_FORTOS
    logical function screen_is_german()
        screen_is_german = system_call(46, 2_int64, 3_int64) == 2
    end function screen_is_german

    logical function screen_wait(ms) result(woken)
        !! Until something is typed or moved or `ms` milliseconds have passed
        !! (-1: no limit). `woken`: a queue of this program has something, for
        !! which no thread could wait.
        integer(c_int), intent(in) :: ms
        woken = .false.
        if (size(arrived) > 0) return
        if (.not. wait_for_any(int(ms, int64) * MILLISECOND, .true.)) return
        call read_fortos_input()
        woken = size(arrived) == 0
    end function screen_wait

    subroutine read_fortos_input()
        integer(int64) :: event
        integer :: i
        do i = 1, 64
            event = system_call(48, 1_int64)
            if (event < 0) exit
            if (event >= MOUSE_EVENT) then
                call read_movement(event)
            else
                call read_key(int(event))
            end if
        end do
        if (i > 1) call show()
    end subroutine read_fortos_input

    subroutine read_key(event)
        integer, intent(in) :: event
        integer :: key, code, value
        logical :: was_extended
        was_extended = extended
        extended = event == 224
        if (event >= 224) return
        key = iand(event, 127)
        code = key
        if (was_extended) then
            code = 0
            select case (key)
            case (28:29)
                code = key + 68
            case (53)
                code = 98
            case (55:56)
                code = key + 44
            case (71:93)
                code = EXTENDED_KEYS(key)
            end select
        end if
        if (code == 0) return
        value = 0
        if (event < 128) value = merge(2, 1, pressed(code))
        pressed(code) = event < 128
        call add("code", [code, value])
    end subroutine read_key

    subroutine read_movement(event)
        integer(int64), intent(in) :: event
        integer, parameter :: button_number(0:2) = [1, 3, 2]
        integer :: dx, dy, wheel, next, i
        dy = int(ibits(event, 0, 16)) - 32768
        dx = int(ibits(event, 16, 16)) - 32768
        next = int(ibits(event, 32, 3))
        wheel = int(ibits(event, 40, 8)) - 128
        px = max(0, min(width - 1, px + dx))
        py = max(0, min(height - 1, py + dy))
        if (dx /= 0 .or. dy /= 0) call add("pointer", [px, py])
        if (wheel /= 0) call add("wheel", [px, py, 0, 0, 100*wheel])
        do i = 0, 2
            if (btest(ieor(next, buttons), i)) &
                call add(merge("down", "up  ", btest(next, i)), [button_number(i), px, py])
        end do
        buttons = next
        has_pointer = .true.
    end subroutine read_movement
#else
    subroutine list_devices(fds)
        type(pollfd_t), intent(out) :: fds(:)
        integer :: k
        do k = 1, ndevices
            fds(k) = pollfd_t(int(devices(k)%handle, c_int), 1_c_short, 0_c_short)    ! POLLIN
        end do
    end subroutine list_devices

    logical function screen_wait(ms, wake_fd) result(woken)
        !! Until something is typed or moved, a byte arrives at wake_fd, or ms
        !! milliseconds have passed (-1: no limit).
        integer(c_int), intent(in) :: ms, wake_fd
        type(pollfd_t) :: fds(MOST_DEVICES + 1)
        integer :: n
        woken = .false.
        if (size(arrived) > 0) return
        call list_devices(fds)
        n = ndevices
        if (wake_fd >= 0) then
            n = n + 1
            fds(n) = pollfd_t(wake_fd, 1_c_short, 0_c_short)
        end if
        if (c_poll(fds, int(n, c_long), ms) <= 0) return
        if (wake_fd >= 0) woken = iand(int(fds(n)%revents), 1) /= 0
    end function screen_wait

    subroutine read_device(fd)
        integer(c_int), intent(in) :: fd
        integer(int8), target :: bytes(EVENT_BYTES, 64)
        integer(c_long) :: n
        integer :: k, code, value
        integer(int16) :: small(2)
        logical :: moved
        moved = .false.
        n = c_read(fd, c_loc(bytes), int(size(bytes), c_size_t))
        do k = 1, int(n) / EVENT_BYTES
            small = transfer(bytes(17:20, k), small)
            value = int(transfer(bytes(21:24, k), 0_int32))
            code = int(small(2))
            select case (int(small(1)))
            case (EV_REL)
                if (code == REL_X) px = max(0, min(width - 1, px + value))
                if (code == REL_Y) py = max(0, min(height - 1, py + value))
                if (code == REL_X .or. code == REL_Y) moved = .true.
                if (code == REL_WHEEL) call add("wheel", [px, py, 0, 0, 100 * value])
                if (code == REL_HWHEEL) call add("wheel", [px, py, 0, 100 * value, 0])
            case (EV_KEY)
                ! A click belongs to the place where the pointer was by then.
                if (moved .and. code >= BTN_LEFT) call add("pointer", [px, py])
                if (code >= BTN_LEFT) moved = .false.
                select case (code)
                case (BTN_LEFT)
                    call add(merge("down", "up  ", value /= 0), [1, px, py])
                case (BTN_MIDDLE)
                    call add(merge("down", "up  ", value /= 0), [2, px, py])
                case (BTN_RIGHT)
                    call add(merge("down", "up  ", value /= 0), [3, px, py])
                case default
                    if (code < 248) call add("code", [code, value])
                end select
            end select
        end do
        if (moved) call add("pointer", [px, py])
        has_pointer = .true.
        call show()
    end subroutine read_device

#endif
    subroutine add(verb, n)
        character(*), intent(in) :: verb
        integer, intent(in) :: n(:)
        type(message_t) :: m
        m%verb = verb
        m%n(:size(n)) = n
        arrived = [arrived, m]
    end subroutine add

    ! --- output -------------------------------------------------------------------

    subroutine screen_present(pixels, areas)
        !! Of a frame only these areas are new.
        integer(int8), intent(in), contiguous :: pixels(:, :, :)
        integer, intent(in) :: areas(:, :)
        integer :: x, y, k, right
        if (.not. allocated(frame)) return
        do k = 1, size(areas, 2)
            right = min(width, size(pixels, 2), areas(1, k) + areas(3, k))
            !$omp parallel do private(x)
            do y = areas(2, k) + 1, min(height, size(pixels, 3), areas(2, k) + areas(4, k))
                do x = areas(1, k) + 1, right
                    frame(x, y) = ior(ior(ishft(iand(int(pixels(1, x, y), int32), 255), 16), &
                        ishft(iand(int(pixels(2, x, y), int32), 255), 8)), &
                        iand(int(pixels(3, x, y), int32), 255))
                end do
            end do
            !$omp end parallel do
            call touch(areas(1, k), areas(2, k), areas(3, k), areas(4, k))
        end do
        call show()
    end subroutine screen_present

    subroutine screen_cursor(kind)
        integer, intent(in) :: kind
        if (kind == shape .or. kind < 0 .or. kind > ubound(MARK, 2)) return
        shape = kind
        if (allocated(frame)) call show()
    end subroutine screen_cursor

    subroutine show()
        !! Sends what is new, where the pointer was and where it is now among it.
        !! The pointer is in the frame only meanwhile.
        integer :: now(3), y, first, left, right, top, bottom
        integer(int32) :: under(POINTER_WIDTH, POINTER_HEIGHT)
        now = NOWHERE
        if (has_pointer) now = [px - MARK(1, shape), py - MARK(2, shape), shape]
        if (any(now /= shown_at)) then
            call touch(shown_at(1), shown_at(2), POINTER_WIDTH, POINTER_HEIGHT)
            call touch(now(1), now(2), POINTER_WIDTH, POINTER_HEIGHT)
        end if
        shown_at = now
        left = max(1, now(1) + 1)
        right = min(width, now(1) + POINTER_WIDTH)
        top = max(1, now(2) + 1)
        bottom = min(height, now(2) + POINTER_HEIGHT)
        do y = top, bottom
            under(:right - left + 1, y - top + 1) = frame(left:right, y)
            call add_pointer(frame(:, y), y - now(2))
        end do
        first = 0
        do y = 1, height
            ! Whole lines go together
            if (old(1, y) == 1 .and. old(2, y) == width) then
                if (first == 0) first = y
                cycle
            end if
            if (first > 0) call send(first, y - 1)
            first = 0
            if (old(2, y) > 0) call write_pixels(old(1, y), y, 4_int64 * (old(2, y) - old(1, y) + 1))
        end do
        if (first > 0) call send(first, height)
        do y = top, bottom
            frame(left:right, y) = under(:right - left + 1, y - top + 1)
        end do
        old = 0
    end subroutine show

    subroutine touch(x, y, w, h)
        integer, intent(in) :: x, y, w, h
        integer :: left, right, k
        left = max(1, x + 1)
        right = min(width, x + w)
        if (left > right) return
        do k = max(1, y + 1), min(height, y + h)
            if (old(2, k) == 0) then
                old(:, k) = [left, right]
            else
                old(:, k) = [min(left, old(1, k)), max(right, old(2, k))]
            end if
        end do
    end subroutine touch

    subroutine add_pointer(line, row)
        integer(int32), intent(inout) :: line(:)
        integer, intent(in) :: row
        character(len=POINTER_WIDTH) :: dots
        integer :: k, x, left
        left = px - MARK(1, shape)
        select case (shape)
        case (WIN_CURSOR_TEXT)
            dots = BEAM(row)
        case (WIN_CURSOR_POINTER)
            dots = HAND(row)
        case (WIN_CURSOR_CROSSHAIR)
            dots = CROSS(row)
        case (WIN_CURSOR_MOVE)
            dots = MOVE(row)
        case (WIN_CURSOR_RESIZE_EW)
            dots = WIDE(row)
        case (WIN_CURSOR_RESIZE_NS)
            dots = TALL(row)
        case default
            dots = ARROW(row)
        end select
        do k = 1, POINTER_WIDTH
            x = left + k
            if (x < 1 .or. x > size(line)) cycle
            if (dots(k:k) == "#") line(x) = 0
            if (dots(k:k) == ".") line(x) = int(z'FFFFFF', int32)
        end do
    end subroutine add_pointer

    subroutine send(first, last)
        integer, intent(in) :: first, last
        integer :: y
        if (stride == 4 * width) then
            call write_pixels(1, first, int(last - first + 1, int64) * stride)
            return
        end if
        do y = first, last
            call write_pixels(1, y, 4_int64 * width)
        end do
    end subroutine send

    subroutine write_pixels(dot, row, bytes)
        integer, intent(in) :: dot, row
        integer(int64), intent(in) :: bytes
        integer(int64) :: offset
#ifdef FORTWIN_FORTOS
        integer(int64) :: ignored
#else
        type(status_t) :: ignored
#endif
        offset = int(row - 1, int64)*stride + 4 * (dot - 1)
#ifdef FORTWIN_FORTOS
        ignored = system_call(47, 2_int64, transfer(c_loc(frame(dot, row)), 0_int64), offset, bytes)
#else
        call file_write_from(screen, offset, c_loc(frame(dot, row)), bytes, ignored)
#endif
    end subroutine write_pixels
end module fortwin_screen
