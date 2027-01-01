module fortwin_wire
    !! The messages between a window and the desktop that shows it (fortdesk),
    !! over a local connection in both directions. A message is one line with a
    !! verb, six numbers and the length of the bytes that follow the line.
    !!
    !! From the window:
    !!   open W H VERSION, text: title     the first message
    !!   title                     text: title
    !!   size W H                  a size it wants
    !!   show N, maximize, fullscreen N, cursor KIND
    !!   frame K W H FIRST N STATE, text: strips
    !!                             the file SOCKET-ID-K holds W x H pixels, RGBA8 from the top.
    !!                             It belongs to the desktop until `taken K`. Only the N lines
    !!                             from FIRST (0: the top one) differ from the last frame, N = 0: all may.
    !!                             It was painted for the state with this number, 0: not known.
    !!                             Strips tell for every WIRE_SQUARE lines from the top in which
    !!                             columns of the N lines something may differ, without a text in all.
    !!                             They are two numbers of three hexadecimal digits, the first and the
    !!                             last WIRE_SQUARE columns, counted from 1, and 000000 is none. Before
    !!                             version 5 they are one letter, "1" for a change in any column
    !!   again, text               `place` from a desktop that has crashed, for the one after it. Comes
    !!                             after `open` and `show`
    !!   memory W H                before the first frame and one of another size. On FortOS the
    !!                             common memory that comes along takes the place of the three
    !!                             files, one behind the other. Frames before it belong to the old one
    !!                             Elsewhere it only tells the size of the files
    !!   copy N, paste N           sets or asks for the clipboard (N = 1) or the selection (2)
    !!   drag N, text              the pressed button of the pointer pulls this out of the window: a text
    !!                             (N = 1) or the paths of files, one per line (2). 0: no longer
    !! From the desktop:
    !!   welcome ID SCALE VERSION  SCALE in percent
    !!   state N W H SCALE FLAGS   everything that decides about a picture, with a number that
    !!                             grows. Flags are 1: it has the keys, 2: it can be seen
    !!   taken K                   the picture has been shown. A window that cannot be seen gets
    !!                             it when it is seen again, so there is no use in painting before
    !!   place, text               where the window stands, in words of the desktop
    !!   end                       the desktop ends and none comes after it
    !!   size W H, focus N         instead of `state` before version 2, which knows no other scale
    !!   close, leave
    !!   pointer X Y MODS, down B X Y MODS, up B X Y MODS
    !!   wheel X Y MODS DX DY      in hundredths of a step
    !!   key KEY CODEPOINT MODS REPEAT, text: what it types
    !!   clipboard N, text         the answer to paste
    !!   over X Y N                a text or files (N as in `drag`) are pulled over this place of the
    !!                             window, N = 0: they have left it. Comes instead of `pointer`
    !!   drop X Y N, text          they are let go there
    !!   look, text                the name of the look the user has chosen, after `welcome` and
    !!                             whenever it changes. A window may keep its own
    !! Version 0 is the original unversioned exchange. Version 1 has the same messages,
    !! version 2 has `state`, version 3 has `place`, `again` and `end`, version 4 `drag`, `over` and `drop`,
    !! version 5 columns in `frame`.
    implicit none
    private
    public :: message_t, wire_message, wire_take, wire_mark, wire_strips, wire_spans

    integer, parameter, public :: WIRE_VERSION = 5
    integer, parameter, public :: WIRE_SQUARE = 32
    integer, parameter :: LAST_SQUARE = 4095
    integer, parameter, public :: STATE_HAS_KEYS = 1, STATE_IS_SEEN = 2
    integer, parameter, public :: DRAG_TEXT = 1, DRAG_FILES = 2
    character(len=*), parameter, public :: WIRE_SERVICE = "desk"    ! the name of the desktop on FortOS
    integer, parameter :: MOST = 64 * 1024 * 1024, LONGEST_LINE = 160

    type :: message_t
        character(len=16) :: verb = ""
        integer :: n(6) = 0
        character(len=:), allocatable :: text
    end type message_t

contains

    pure subroutine wire_mark(spans, area)
        !! Adds an area (x, y from 0, width, height) to the first and last
        !! changed square of each strip, 0: none.
        integer, intent(inout) :: spans(:, :)
        integer, intent(in) :: area(4)
        integer :: k, first, last
        if (area(3) < 1 .or. area(4) < 1) return
        first = area(1) / WIRE_SQUARE + 1
        last = (area(1) + area(3) - 1) / WIRE_SQUARE + 1
        do k = area(2) / WIRE_SQUARE + 1, min(size(spans, 2), (area(2) + area(4) - 1) / WIRE_SQUARE + 1)
            if (spans(1, k) == 0) then
                spans(:, k) = [first, last]
            else
                spans(:, k) = [min(spans(1, k), first), max(spans(2, k), last)]
            end if
        end do
    end subroutine wire_mark

    pure function wire_strips(spans, version) result(text)
        !! The text of `frame`.
        integer, intent(in) :: spans(:, :), version
        character(len=merge(6, 1, version >= 5) * size(spans, 2)) :: text
        integer :: k
        do k = 1, size(spans, 2)
            if (version >= 5) then
                write (text(6 * k - 5:6 * k), '(2z3.3)') min(spans(:, k), LAST_SQUARE)
            else
                text(k:k) = merge("1", "0", spans(1, k) > 0)
            end if
        end do
    end function wire_strips

    pure function wire_spans(text, lines, version) result(spans)
        !! What `text` says about a frame of so many lines. All of a strip that
        !! it says nothing sensible about may differ.
        character(*), intent(in) :: text
        integer, intent(in) :: lines, version
        integer :: spans(2, (lines + WIRE_SQUARE - 1) / WIRE_SQUARE)
        integer :: k, stat, found(2)
        do k = 1, size(spans, 2)
            spans(:, k) = [1, LAST_SQUARE]
            if (version < 5) then
                if (k <= len(text)) then
                    if (text(k:k) /= "1") spans(:, k) = 0
                end if
            else if (6 * k <= len(text)) then
                read (text(6 * k - 5:6 * k), '(2z3)', iostat=stat) found
                if (stat == 0 .and. (all(found == 0) .or. (found(1) >= 1 .and. found(2) >= found(1)))) spans(:, k) = found
            end if
        end do
    end function wire_spans

    function wire_message(verb, n, text) result(bytes)
        character(*), intent(in) :: verb
        integer, intent(in), optional :: n(:)
        character(*), intent(in), optional :: text
        character(len=:), allocatable :: bytes
        character(len=LONGEST_LINE) :: line
        integer :: numbers(7)
        numbers = 0
        if (present(n)) numbers(:size(n)) = n
        if (present(text)) numbers(7) = len(text)
        write (line, '(a, 7(1x, i0))') trim(verb), numbers
        bytes = trim(line) // new_line("a")
        if (present(text)) bytes = bytes // text
    end function wire_message

    subroutine wire_take(buffer, message, got, broken, taken)
        !! Takes the first message out of `buffer` once all of it is there. With
        !! `taken` the buffer stays as it is: so many of its bytes are read, now
        !! those of this message as well. Many messages then cost no copies.
        character(len=:), allocatable, intent(inout) :: buffer
        type(message_t), intent(out) :: message
        logical, intent(out) :: got, broken
        integer, intent(inout), optional :: taken
        integer :: line, length, stat, space, at
        got = .false.
        broken = .false.
        message%text = ""
        at = 0
        if (present(taken)) at = taken
        line = index(buffer(at + 1:min(len(buffer), at + LONGEST_LINE)), new_line("a"))
        broken = line == 0 .and. len(buffer) - at >= LONGEST_LINE
        if (line == 0) return
        space = index(buffer(at + 1:at + line), " ")
        broken = space < 2 .or. space > len(message%verb) + 1
        if (broken) return
        message%verb = buffer(at + 1:at + space - 1)
        line = at + line
        read (buffer(at + space:line - 1), *, iostat=stat) message%n, length
        broken = stat /= 0
        if (.not. broken) broken = length < 0 .or. length > MOST
        if (broken) return
        if (len(buffer) < line + length) return
        message%text = buffer(line + 1:line + length)
        if (present(taken)) taken = line + length
        if (.not. present(taken)) buffer = buffer(line + length + 1:)
        got = .true.
    end subroutine wire_take
end module fortwin_wire
