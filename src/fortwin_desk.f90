module fortwin_desk
    !! Windows inside a desktop that shows them (fortdesk), instead of an X
    !! server: a local connection for each window, named by the environment
    !! variable FORTDESK, and three files with its last frames. On FortOS a
    !! service of the kernel and common memory.
    use iso_c_binding, only: c_loc, c_f_pointer, c_ptr, c_null_ptr
    use iso_fortran_env, only: int8, int32, int64
    use fortstd_status, only: status_t
    use fortstd_system, only: time_steady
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
    use fortwin_wire, only: message_t, wire_message, wire_take, WIRE_VERSION, WIRE_SERVICE, WIRE_SQUARE, &
        STATE_IS_SEEN, wire_strips
    use fortwin_changes, only: change_t, add_area, next_part, bring_rest
    implicit none
    private
    public :: desk_is_there, desk_open, desk_close, desk_tell, desk_next, desk_wait, desk_wake, &
        desk_present, desk_paste, desk_drag
#ifdef FORTWIN_FORTOS
    public :: desk_has_frame, desk_frame_place, desk_frame_done
#endif

    integer, parameter :: MOST_WINDOWS = 32, FRAMES = 3
    integer(int64), parameter :: SECOND = 1000000000_int64, MOMENT = SECOND / 10
    integer(int64), parameter :: PATIENCE = 10 * SECOND     ! for a desktop that has crashed to be there again

    type :: client_t
        logical :: used = .false., lost = .false.
        logical :: is_over = .false.                ! no desktop is coming back
        integer :: id = 0, version = 0
        ! For a desktop that has crashed and is there again: what this one was
        ! told, and the place of the window in words that only it understands
        character(len=:), allocatable :: title, place
        integer :: shown = 0, cursor = 0
        integer(int64) :: lost_at = 0
        type(connection_t) :: connection
        character(len=:), allocatable :: arrived
        type(message_t), allocatable :: kept(:)     ! came while something else was waited for
        logical :: lent(FRAMES) = .false.           ! the desktop still reads this frame
        integer :: state = 0                        ! the last one that the program has heard of
        logical :: is_hidden = .false.              ! by the last one that has come
        integer :: width = 0, height = 0            ! of the pictures in the files
        type(change_t) :: news, old(FRAMES)         ! since the last message, and since each file was written
#ifdef FORTWIN_FORTOS
        type(shared_memory_t) :: memory
        integer :: last = 0                         ! the frame that has all that was painted so far, 0: none
        integer :: next = 0                         ! the one that is being painted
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
        clients(k)%title = title
        clients(k)%place = ""
        allocate (clients(k)%kept(0))
        call connect(k, width, height, 5 * SECOND, clients(k)%used)
        if (clients(k)%used) then
            ! A desktop that has just begun reads its fonts first, which may take any time
            call await(k, "welcome", m, got, huge(1))
            if (got .and. m%n(3) >= 0 .and. m%n(3) <= WIRE_VERSION) then
                scale = real(max(25, m%n(2))) / 100.0
                return
            end if
        end if
        call desk_close(k)
        k = 0
    end subroutine desk_open

    subroutine connect(k, width, height, limit, works)
        integer, intent(in) :: k, width, height
        integer(int64), intent(in) :: limit
        logical, intent(out) :: works
        type(status_t) :: status
        call network_connect_local(clients(k)%connection, socket(), status, limit=limit)
        works = status%ok()
        if (.not. works) return
        clients(k)%arrived = ""
        call queue_read(queue, clients(k)%connection, k, status)
        call desk_tell(k, "open", [width, height, WIRE_VERSION], clients(k)%title)
    end subroutine connect

    subroutine look_for_desktop(k)
        !! A desktop that has crashed is started again and gets the window back.
        !! Without a place from it, it cannot do that.
        integer, intent(in) :: k
        logical :: works
        associate (c => clients(k))
            if (.not. c%lost .or. c%is_over) return
            if (c%lost_at == 0) then
                call leave(k)
                c%lost_at = time_steady()
                c%state = 0
                c%is_hidden = .true.
                c%kept = [c%kept, message_t("lost", 0, "")]
            end if
            c%is_over = len(c%place) == 0 .or. time_steady() - c%lost_at > PATIENCE
            if (c%is_over) return
            c%lost = .false.
            call connect(k, 1, 1, MOMENT, works)
            if (works) then
                call desk_tell(k, "show", [c%shown])
                call desk_tell(k, "cursor", [c%cursor])
                call desk_tell(k, "again", text=c%place)
            end if
            c%lost = c%lost .or. .not. works
            if (.not. c%lost) c%lost_at = 0
        end associate
    end subroutine look_for_desktop

    subroutine desk_close(k)
        integer, intent(in) :: k
        if (.not. clients(k)%used) return
        if (clients(k)%lost_at == 0) call leave(k)
        clients(k)%used = .false.
    end subroutine desk_close

    subroutine leave(k)
        !! The connection and the pictures.
        integer, intent(in) :: k
        type(status_t) :: ignored
#ifndef FORTWIN_FORTOS
        integer :: j
#endif
        call queue_remove(queue, k)
        call network_close(clients(k)%connection, ignored)
#ifdef FORTWIN_FORTOS
        if (clients(k)%width > 0) call shared_close(clients(k)%memory, ignored)
        clients(k)%last = 0
#else
        do j = 1, FRAMES
            if (clients(k)%id > 0) call file_remove(frame_name(clients(k)%id, j), ignored)
        end do
#endif
        clients(k)%id = 0
        clients(k)%width = 0
        clients(k)%height = 0
        clients(k)%lent = .false.
    end subroutine leave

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
        select case (verb)
        case ("title")
            clients(k)%title = text
        case ("show")
            clients(k)%shown = n(1)
        case ("cursor")
            clients(k)%cursor = n(1)
        end select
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
        if (.not. got .and. clients(k)%lost) then
            call look_for_desktop(k)
            call take_kept(k, m, got)
        end if
        if (got .and. m%verb == "state") clients(k)%state = m%n(1)
        lost = clients(k)%is_over .and. .not. got
    end subroutine desk_next

    subroutine desk_wait(k, timeout, woken)
        !! Until something arrives for this window or another one of the
        !! program, another thread calls desk_wake or `timeout` seconds have
        !! passed (negative: no limit).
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
            if (clients(k)%lost) call look_for_desktop(k)
            if (woken .or. clients(k)%is_over .or. size(clients(k)%kept) > 0) return
            if (others_have_news(k)) return
            rest = -1
            if (timeout >= 0.0) then
                call system_clock(now)
                rest = int(real(ending - now, kind(1d0)) / real(rate, kind(1d0)) * 1d9, int64)
                if (rest <= 0) return
            end if
            if (clients(k)%lost) rest = merge(MOMENT, min(rest, MOMENT), rest < 0)
            call fetch(rest, woken)
        end do
    end subroutine desk_wait

    logical function others_have_news(k) result(answer)
        !! Only what nobody has seen yet, so a program that leaves the messages
        !! of a window alone still waits for the next one.
        integer, intent(in) :: k
        type(message_t) :: m
        logical :: got
        integer :: j
        answer = .false.
        do j = 1, MOST_WINDOWS
            if (j == k .or. .not. clients(j)%used .or. .not. allocated(clients(j)%kept)) cycle
            call take(j, m, got)
            if (got) clients(j)%kept = [clients(j)%kept, m]
            answer = answer .or. got
        end do
    end function others_have_news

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
        !! What only this module needs goes no further.
        integer, intent(in) :: k
        type(message_t), intent(out) :: m
        logical, intent(out) :: got
        logical :: broken
        do
            call wire_take(clients(k)%arrived, m, got, broken)
            if (broken) clients(k)%lost = .true.
            if (.not. got) return
            select case (m%verb)
            case ("taken")
                if (m%n(1) >= 1 .and. m%n(1) <= FRAMES) clients(k)%lent(m%n(1)) = .false.
            case ("place")
                clients(k)%place = m%text
            case ("end")
                clients(k)%place = ""
            case ("welcome")
                clients(k)%id = m%n(1)
                clients(k)%version = m%n(3)
                return
            case ("state")
                clients(k)%is_hidden = iand(m%n(5), STATE_IS_SEEN) == 0
                return
            case default
                return
            end select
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

    subroutine await(k, verb, m, got, moments)
        !! The first message with this verb. The others are kept in their order.
        !! None if the desktop has gone, or after so many tenths of a second.
        integer, intent(in) :: k
        character(*), intent(in) :: verb
        type(message_t), intent(out) :: m
        logical, intent(out) :: got
        integer, intent(in) :: moments
        integer :: turns
        do turns = 1, moments
            do
                call take(k, m, got)
                if (.not. got) exit
                if (m%verb == verb) return
                clients(k)%kept = [clients(k)%kept, m]
            end do
            if (clients(k)%lost) return
            call fetch(MOMENT)
        end do
    end subroutine await

    subroutine desk_present(k, pixels, areas)
        !! One more frame, of which these areas changed. A window that cannot be
        !! seen keeps what changed for later.
        integer, intent(in) :: k, areas(:, :)
        integer(int8), intent(in), contiguous, target :: pixels(:, :, :)
        type(status_t) :: status
        integer :: f
        call take_news(k, size(pixels, 2), size(pixels, 3), areas)
        if (clients(k)%news%lines(2) == 0) return
        f = free_frame(k)
        if (f == 0 .or. clients(k)%width /= size(pixels, 2) .or. clients(k)%height /= size(pixels, 3)) return
        call write_frame(clients(k), f, clients(k)%old(f), pixels, status)
        if (status%ok()) call send_frame(k, f)
    end subroutine desk_present

    subroutine take_news(k, width, height, areas)
        !! In the next frame, which has this size, these areas differ from the last one.
        integer, intent(in) :: k, width, height, areas(:, :)
#ifdef FORTWIN_FORTOS
        type(status_t) :: status
#endif
        integer :: j
        if (clients(k)%lost) return
        if (clients(k)%width /= width .or. clients(k)%height /= height) then
#ifdef FORTWIN_FORTOS
            call renew_memory(clients(k), width, height, status)
            if (.not. status%ok()) return
#else
            ! For the Linux layer of FortOS, which makes the files itself and has to know their size
            call desk_tell(k, "memory", [width, height])
#endif
            clients(k)%width = width
            clients(k)%height = height
            clients(k)%news = change_t()
            do j = 1, FRAMES
                clients(k)%old(j) = change_t()
            end do
            call note([0, 0, width, height])
        else
            do j = 1, size(areas, 2)
                call note(areas(:, j))
            end do
        end if
    contains
        subroutine note(area)
            integer, intent(in) :: area(4)
            integer :: i
            call add_area(clients(k)%news, area, height)
            do i = 1, FRAMES
                call add_area(clients(k)%old(i), area, height)
            end do
        end subroutine note
    end subroutine take_news

    integer function free_frame(k) result(f)
        !! 0: there is none. Then the desktop is slower than the program, which
        !! waits for it, at most a second, or nobody sees the window.
        integer, intent(in) :: k
        type(message_t) :: m
        logical :: got
        integer :: turns
        f = 0
        if (clients(k)%lost) return
        do turns = 1, 10
            call fetch(0_int64)
            do
                call take(k, m, got)
                if (.not. got) exit
                clients(k)%kept = [clients(k)%kept, m]
            end do
            f = findloc(clients(k)%lent, .false., dim=1)
            if (f > 0 .or. clients(k)%lost .or. clients(k)%is_hidden) exit
            call fetch(MOMENT)
        end do
        if (clients(k)%lost .or. clients(k)%is_hidden) f = 0
    end function free_frame

    subroutine send_frame(k, f)
        integer, intent(in) :: k, f
        type(change_t) :: now
        clients(k)%lent(f) = .true.
        clients(k)%old(f) = change_t()
        now = clients(k)%news
        clients(k)%news = change_t()
        call desk_tell(k, "frame", [f, clients(k)%width, clients(k)%height, now%lines(1) - 1, &
            now%lines(2) - now%lines(1) + 1, clients(k)%state], wire_strips(now%spans, clients(k)%version))
#ifdef FORTWIN_FORTOS
        clients(k)%last = f
#endif
    end subroutine send_frame

#ifdef FORTWIN_FORTOS
    logical function desk_has_frame(k, width, height) result(answer)
        !! There is a last frame of this size, so the next one only needs what changes.
        integer, intent(in) :: k, width, height
        answer = clients(k)%last > 0 .and. .not. clients(k)%lost .and. clients(k)%width == width .and. &
            clients(k)%height == height
    end function desk_has_frame

    subroutine desk_frame_place(k, width, height, areas, place)
        !! Where the program paints these areas of its next frame, all the rest is
        !! there. Null: nothing changed, or nobody sees it, and then it has no
        !! last frame any more.
        integer, intent(in) :: k, width, height, areas(:, :)
        type(c_ptr), intent(out) :: place
        integer(int32), pointer, contiguous :: frames_of(:, :, :)
        integer :: f
        place = c_null_ptr
        call take_news(k, width, height, areas)
        if (clients(k)%news%lines(2) == 0) return
        f = free_frame(k)
        clients(k)%next = f
        if (f == 0 .or. clients(k)%width /= width .or. clients(k)%height /= height) then
            clients(k)%last = 0
            return
        end if
        call c_f_pointer(clients(k)%memory%address, frames_of, [width, height, FRAMES])
        if (clients(k)%last > 0 .and. clients(k)%last /= f) call bring_rest(clients(k)%old(f), &
            areas, frames_of(:, :, clients(k)%last), frames_of(:, :, f))
        place = c_loc(frames_of(1, 1, f))
    end subroutine desk_frame_place

    subroutine desk_frame_done(k)
        integer, intent(in) :: k
        if (clients(k)%next > 0) call send_frame(k, clients(k)%next)
        clients(k)%next = 0
    end subroutine desk_frame_done

#endif
#ifdef FORTWIN_FORTOS
    subroutine renew_memory(c, width, height, status)
        type(client_t), intent(inout) :: c
        integer, intent(in) :: width, height
        type(status_t), intent(out) :: status
        type(status_t) :: ignored
        if (c%width > 0) call shared_close(c%memory, ignored)
        c%width = 0
        c%last = 0
        call shared_create(c%memory, 4_int64 * FRAMES * width * height, "frames", status)
        if (.not. status%ok()) return
        call network_send(c%connection, wire_message("memory", [width, height, 1]), status, limit=5 * SECOND, &
            memory=c%memory)
        if (status%ok()) return
        call shared_close(c%memory, ignored)
        c%lost = .true.
    end subroutine renew_memory

    subroutine write_frame(c, f, change, pixels, status)
        type(client_t), intent(in) :: c
        integer, intent(in) :: f
        type(change_t), intent(in) :: change
        integer(int8), intent(in), contiguous, target :: pixels(:, :, :)
        type(status_t), intent(out) :: status
        integer(int32), pointer, contiguous :: from(:, :), to(:, :, :)
        integer :: y, lines(2), columns(2)
        call c_f_pointer(c_loc(pixels), from, [size(pixels, 2), size(pixels, 3)])
        call c_f_pointer(c%memory%address, to, [size(pixels, 2), size(pixels, 3), FRAMES])
        lines = 0
        do
            call next_part(change, size(from, 1), lines, columns)
            if (lines(2) == 0) exit
            do y = lines(1), lines(2)
                to(columns(1):columns(2), y, f) = from(columns(1):columns(2), y)
            end do
        end do
    end subroutine write_frame
#else
    subroutine write_frame(c, f, change, pixels, status)
        type(client_t), intent(in) :: c
        integer, intent(in) :: f
        type(change_t), intent(in) :: change
        integer(int8), intent(in), contiguous, target :: pixels(:, :, :)
        type(status_t), intent(out) :: status
        type(file_t) :: file
        type(status_t) :: ignored
        integer :: how, lines(2), columns(2), at_once, y, wide
        how = CREATE_IF_MISSING
        wide = size(pixels, 2)
        lines = 0
        call next_part(change, wide, lines, columns)
        if (all(lines == [1, c%height]) .and. all(columns == [1, wide])) how = CREATE_OR_EMPTY
        call file_open(file, frame_name(c%id, f), OPEN_WRITE, status, creation=how)
        if (.not. status%ok()) return
        lines = 0
        do while (status%ok())
            call next_part(change, wide, lines, columns)
            if (lines(2) == 0) exit
            ! A call for each line costs less than what it leaves out, unless that is little
            at_once = 1
            if (4 * (columns(2) - columns(1) + 1) > wide) then
                columns = [1, wide]
                at_once = lines(2) - lines(1) + 1
            end if
            do y = lines(1), lines(2), at_once
                call file_write_from(file, 4_int64 * (int(wide, int64) * (y - 1) + columns(1) - 1), &
                    c_loc(pixels(1, columns(1), y)), 4_int64 * (columns(2) - columns(1) + 1) * at_once, status)
                if (.not. status%ok()) exit
            end do
        end do
        call file_close(file, ignored)
    end subroutine write_frame
#endif

    logical function desk_drag(k, what, text) result(is_carried)
        !! Whether the desktop knows how to carry something to another window.
        integer, intent(in) :: k, what
        character(*), intent(in) :: text
        is_carried = clients(k)%version >= 4 .and. .not. clients(k)%lost
        if (is_carried) call desk_tell(k, "drag", [what], text)
    end function desk_drag

    function desk_paste(k, which) result(text)
        !! What the desktop has on the clipboard (1) or as the selection (2).
        integer, intent(in) :: k, which
        character(len=:), allocatable :: text
        type(message_t) :: m
        logical :: got
        call desk_tell(k, "paste", [which])
        call await(k, "clipboard", m, got, 50)
        text = ""
        if (got) text = m%text
    end function desk_paste
end module fortwin_desk
