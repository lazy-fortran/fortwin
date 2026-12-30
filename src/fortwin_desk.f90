module fortwin_desk
    !! Windows inside a desktop that shows them (fortdesk), instead of an X
    !! server: a local connection for each window, named by the environment
    !! variable FORTDESK, and three files with its last frames. On FortOS a
    !! service of the kernel and common memory.
    use iso_c_binding, only: c_loc, c_f_pointer
    use iso_fortran_env, only: int8, int32, int64
    use fortstd_status, only: status_t
    use fortstd_network, only: connection_t, network_connect_local, network_send, network_close
    use fortstd_program, only: queue_t, event_t, queue_open, queue_read, queue_wait, queue_wake, &
        queue_remove, EVENT_NONE, EVENT_DATA, EVENT_CLOSED
#ifdef FORTWIN_FORTOS
    use fortstd_shared, only: shared_memory_t, shared_create, shared_close
    use fortstd_wait_fortos, only: wait_for_any
#else
    use fortstd_system, only: file_t, file_open, file_close, file_write_from, file_remove, &
        OPEN_WRITE, CREATE_OR_EMPTY, CREATE_IF_MISSING
#endif
    use fortwin_wire, only: message_t, wire_message, wire_take, WIRE_VERSION, WIRE_SERVICE, STATE_IS_SEEN
    implicit none
    private
    public :: desk_is_there, desk_open, desk_close, desk_tell, desk_next, desk_wait, desk_wake, &
        desk_present, desk_paste

    integer, parameter :: MOST_WINDOWS = 32, FRAMES = 3
    integer(int64), parameter :: SECOND = 1000000000_int64

    type :: client_t
        logical :: used = .false., lost = .false.
        integer :: id = 0
        type(connection_t) :: connection
        character(len=:), allocatable :: arrived
        type(message_t), allocatable :: kept(:)     ! came while something else was waited for
        logical :: lent(FRAMES) = .false.           ! the desktop still reads this frame
        integer :: state = 0                        ! the last one that the program has heard of
        logical :: is_hidden = .false.              ! by the last one that has come
        integer :: width = 0, height = 0            ! of the pictures in the files
        ! First and last line that changed since the last message, and since each file was written
        integer :: news(2) = 0, old(2, FRAMES) = 0
#ifdef FORTWIN_FORTOS
        type(shared_memory_t) :: memory
#endif
    end type client_t

    type(client_t), save, target :: clients(MOST_WINDOWS)
    type(queue_t), save :: queue
    logical, save :: is_open = .false.

contains

    function socket() result(name)
        character(len=:), allocatable :: name
#ifdef FORTWIN_FORTOS
        name = WIRE_SERVICE
#else
        integer :: n, stat
        call get_environment_variable("FORTDESK", length=n, status=stat)
        if (stat /= 0) n = 0
        allocate (character(len=n) :: name)
        if (n > 0) call get_environment_variable("FORTDESK", name)
#endif
    end function socket

    logical function desk_is_there()
        desk_is_there = len(socket()) > 0
    end function desk_is_there

    subroutine desk_open(k, title, width, height, scale)
        !! k is the number of the window, 0 if the desktop does not answer.
        integer, intent(out) :: k
        character(*), intent(in) :: title
        integer, intent(in) :: width, height
        real, intent(out) :: scale
        type(status_t) :: status
        type(message_t) :: m
        logical :: got
        integer :: j
        k = 0
        scale = 1.0
        do j = MOST_WINDOWS, 1, -1
            if (.not. clients(j)%used) k = j
        end do
        if (k == 0) return
        if (.not. is_open) call queue_open(queue, status)
        if (.not. is_open) is_open = status%ok()
        clients(k) = client_t()
        associate (c => clients(k))
            c%arrived = ""
            allocate (c%kept(0))
            call network_connect_local(c%connection, socket(), status, limit=5 * SECOND)
            if (status%ok()) then
                c%used = .true.
                call queue_read(queue, c%connection, k, status)
                call desk_tell(k, "open", [width, height, WIRE_VERSION], title)
                call await(k, "welcome", m, got)
                if (got .and. m%n(3) >= 0 .and. m%n(3) <= WIRE_VERSION) then
                    c%id = m%n(1)
                    scale = real(max(25, m%n(2))) / 100.0
                    return
                end if
            end if
        end associate
        call desk_close(k)
        k = 0
    end subroutine desk_open

    subroutine desk_close(k)
        integer, intent(in) :: k
        type(status_t) :: ignored
#ifndef FORTWIN_FORTOS
        integer :: j
#endif
        if (.not. clients(k)%used) return
        call queue_remove(queue, k)
        call network_close(clients(k)%connection, ignored)
#ifdef FORTWIN_FORTOS
        if (clients(k)%width > 0) call shared_close(clients(k)%memory, ignored)
#else
        do j = 1, FRAMES
            if (clients(k)%id > 0) call file_remove(frame_name(clients(k)%id, j), ignored)
        end do
#endif
        clients(k)%used = .false.
    end subroutine desk_close

    function frame_name(id, k) result(name)
        integer, intent(in) :: id, k
        character(len=:), allocatable :: name
        character(len=40) :: tail
        write (tail, '("-", i0, "-", i0)') id, k
        name = socket() // trim(tail)
    end function frame_name

    subroutine desk_tell(k, verb, n, text)
        integer, intent(in) :: k
        character(*), intent(in) :: verb
        integer, intent(in), optional :: n(:)
        character(*), intent(in), optional :: text
        type(status_t) :: status
        if (clients(k)%lost) return
        call network_send(clients(k)%connection, wire_message(verb, n, text), status, limit=5 * SECOND)
        if (.not. status%ok()) clients(k)%lost = .true.
    end subroutine desk_tell

    subroutine desk_next(k, m, got, lost)
        !! The next message without waiting. `lost`: the desktop has gone.
        integer, intent(in) :: k
        type(message_t), intent(out) :: m
        logical, intent(out) :: got, lost
        call fetch(0_int64)
        call take_kept(k, m, got)
        if (.not. got) call take(k, m, got)
        if (got .and. m%verb == "state") clients(k)%state = m%n(1)
        lost = clients(k)%lost .and. .not. got
    end subroutine desk_next

    subroutine desk_wait(k, timeout, woken)
        !! Until something arrives for a window, another thread calls desk_wake
        !! or `timeout` seconds have passed (negative: no limit).
        integer, intent(in) :: k
        real, intent(in) :: timeout
        logical, intent(out) :: woken
        type(message_t) :: m
        integer(int64) :: now, rate, ending, rest
        logical :: got
        woken = .false.
        call system_clock(now, rate)
        ending = now + int(real(max(timeout, 0.0), kind(1d0)) * real(rate, kind(1d0)), int64)
        do
            ! A returned frame alone is no reason to go on: the program would
            ! draw the next one and get that back as well, without an end.
            call take(k, m, got)
            if (got) clients(k)%kept = [clients(k)%kept, m]
            if (woken .or. clients(k)%lost .or. size(clients(k)%kept) > 0) return
            if (timeout < 0.0) then
                call fetch(-1_int64, woken)
                cycle
            end if
            call system_clock(now)
            rest = int(real(ending - now, kind(1d0)) / real(rate, kind(1d0)) * 1d9, int64)
            if (rest <= 0) return
            call fetch(rest, woken)
        end do
    end subroutine desk_wait

    subroutine desk_wake()
        type(status_t) :: ignored
        if (is_open) call queue_wake(queue, ignored)
    end subroutine desk_wake

    subroutine fetch(limit, woken)
        !! What has arrived for any window. limit < 0 waits as long as it takes.
        integer(int64), intent(in) :: limit
        logical, intent(out), optional :: woken
        type(event_t) :: event
        type(status_t) :: status
        logical :: other
        other = .false.
        if (present(woken)) woken = .false.
#ifdef FORTWIN_FORTOS
        ! Without threads, other queues of the program end a wait as well
        if (present(woken)) other = wait_for_any(limit, .false.)
#endif
        if (limit < 0 .and. .not. other) call queue_wait(queue, event, status)
        if (limit >= 0 .or. other) call queue_wait(queue, event, status, merge(0_int64, limit, other))
        if (other) woken = event%kind == EVENT_NONE
        do while (status%ok() .and. event%kind /= EVENT_NONE)
            select case (event%kind)
            case (EVENT_DATA)
                clients(event%tag)%arrived = clients(event%tag)%arrived // event%text
            case (EVENT_CLOSED)
                clients(event%tag)%lost = .true.
            case default
                if (present(woken)) woken = .true.
            end select
            call queue_wait(queue, event, status, 0_int64)
        end do
    end subroutine fetch

    subroutine take(k, m, got)
        !! `taken` is only news for desk_present and goes no further.
        integer, intent(in) :: k
        type(message_t), intent(out) :: m
        logical, intent(out) :: got
        logical :: broken
        do
            call wire_take(clients(k)%arrived, m, got, broken)
            if (broken) clients(k)%lost = .true.
            if (.not. got) return
            if (m%verb == "state") clients(k)%is_hidden = iand(m%n(5), STATE_IS_SEEN) == 0
            if (m%verb /= "taken") return
            if (m%n(1) >= 1 .and. m%n(1) <= FRAMES) clients(k)%lent(m%n(1)) = .false.
        end do
    end subroutine take

    subroutine take_kept(k, m, got)
        integer, intent(in) :: k
        type(message_t), intent(out) :: m
        logical, intent(out) :: got
        got = size(clients(k)%kept) > 0
        if (.not. got) return
        m = clients(k)%kept(1)
        clients(k)%kept = clients(k)%kept(2:)
    end subroutine take_kept

    subroutine await(k, verb, m, got)
        !! The first message with this verb. The others are kept in their order.
        integer, intent(in) :: k
        character(*), intent(in) :: verb
        type(message_t), intent(out) :: m
        logical, intent(out) :: got
        integer :: turns
        do turns = 1, 50
            do
                call take(k, m, got)
                if (.not. got) exit
                if (m%verb == verb) return
                clients(k)%kept = [clients(k)%kept, m]
            end do
            if (clients(k)%lost) return
            call fetch(SECOND / 10)
        end do
    end subroutine await

    pure function span(a, b) result(lines)
        !! From the first to the last line of both, 0 0: none.
        integer, intent(in) :: a(2), b(2)
        integer :: lines(2)
        lines = [min(a(1), b(1)), max(a(2), b(2))]
        if (a(2) == 0) lines = b
        if (b(2) == 0) lines = a
    end function span

    subroutine desk_present(k, pixels, areas)
        !! One more frame, of which these areas changed. Without a free file the
        !! desktop is slower than the program, which then waits for it, at most
        !! a second. A window that cannot be seen keeps what changed for later.
        integer, intent(in) :: k, areas(:, :)
        integer(int8), intent(in), contiguous, target :: pixels(:, :, :)
        integer :: lines(2), j
        type(status_t) :: status
        type(message_t) :: m
        logical :: got
        integer :: f, turns
        lines = 0
        do j = 1, size(areas, 2)
            lines = span(lines, [areas(2, j) + 1, areas(2, j) + areas(4, j)])
        end do
        if (clients(k)%width /= size(pixels, 2) .or. clients(k)%height /= size(pixels, 3)) then
#ifdef FORTWIN_FORTOS
            call renew_memory(clients(k), size(pixels, 2), size(pixels, 3), status)
            if (.not. status%ok()) return
#endif
            clients(k)%width = size(pixels, 2)
            clients(k)%height = size(pixels, 3)
            lines = [1, clients(k)%height]
        end if
        clients(k)%news = span(clients(k)%news, lines)
        if (clients(k)%news(2) == 0) return
        do j = 1, FRAMES
            clients(k)%old(:, j) = span(clients(k)%old(:, j), lines)
        end do
        do turns = 1, 10
            call fetch(0_int64)
            do
                call take(k, m, got)
                if (.not. got) exit
                clients(k)%kept = [clients(k)%kept, m]
            end do
            f = findloc(clients(k)%lent, .false., dim=1)
            if (f > 0 .or. clients(k)%lost .or. clients(k)%is_hidden) exit
            call fetch(SECOND / 10)
        end do
        if (f == 0 .or. clients(k)%lost .or. clients(k)%is_hidden) return
        call write_frame(clients(k), f, clients(k)%old(:, f), pixels, status)
        if (.not. status%ok()) return
        clients(k)%lent(f) = .true.
        clients(k)%old(:, f) = 0
        lines = clients(k)%news
        clients(k)%news = 0
        call desk_tell(k, "frame", [f, size(pixels, 2), size(pixels, 3), lines(1) - 1, lines(2) - lines(1) + 1, &
            clients(k)%state])
    end subroutine desk_present

#ifdef FORTWIN_FORTOS
    subroutine renew_memory(c, width, height, status)
        type(client_t), intent(inout) :: c
        integer, intent(in) :: width, height
        type(status_t), intent(out) :: status
        type(status_t) :: ignored
        if (c%width > 0) call shared_close(c%memory, ignored)
        c%width = 0
        call shared_create(c%memory, 4_int64 * FRAMES * width * height, "frames", status)
        if (.not. status%ok()) return
        call network_send(c%connection, wire_message("memory", [width, height]), status, limit=5 * SECOND, &
            memory=c%memory)
        if (status%ok()) return
        call shared_close(c%memory, ignored)
        c%lost = .true.
    end subroutine renew_memory

    subroutine write_frame(c, f, lines, pixels, status)
        type(client_t), intent(in) :: c
        integer, intent(in) :: f, lines(2)
        integer(int8), intent(in), contiguous, target :: pixels(:, :, :)
        type(status_t), intent(out) :: status
        integer(int32), pointer, contiguous :: from(:, :), to(:, :, :)
        integer :: y
        call c_f_pointer(c_loc(pixels), from, [size(pixels, 2), size(pixels, 3)])
        call c_f_pointer(c%memory%address, to, [size(pixels, 2), size(pixels, 3), FRAMES])
        do y = lines(1), lines(2)
            to(:, y, f) = from(:, y)
        end do
    end subroutine write_frame
#else
    subroutine write_frame(c, f, lines, pixels, status)
        type(client_t), intent(in) :: c
        integer, intent(in) :: f, lines(2)
        integer(int8), intent(in), contiguous, target :: pixels(:, :, :)
        type(status_t), intent(out) :: status
        type(file_t) :: file
        type(status_t) :: ignored
        integer :: how
        how = CREATE_IF_MISSING
        if (all(lines == [1, c%height])) how = CREATE_OR_EMPTY
        call file_open(file, frame_name(c%id, f), OPEN_WRITE, status, creation=how)
        if (.not. status%ok()) return
        call file_write_from(file, 4_int64 * size(pixels, 2) * (lines(1) - 1), c_loc(pixels(1, 1, lines(1))), &
            4_int64 * size(pixels, 2) * (lines(2) - lines(1) + 1), status)
        call file_close(file, ignored)
    end subroutine write_frame
#endif

    function desk_paste(k, which) result(text)
        !! What the desktop has on the clipboard (1) or as the selection (2).
        integer, intent(in) :: k, which
        character(len=:), allocatable :: text
        type(message_t) :: m
        logical :: got
        call desk_tell(k, "paste", [which])
        call await(k, "clipboard", m, got)
        text = ""
        if (got) text = m%text
    end function desk_paste
end module fortwin_desk
