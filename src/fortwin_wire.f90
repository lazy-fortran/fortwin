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
    !!   frame K W H FIRST N       the file SOCKET-ID-K holds W x H pixels, RGBA8 from the top.
    !!                             It belongs to the desktop until `taken K`. Only the N lines
    !!                             from FIRST (0: the top one) differ from the last frame, N = 0: all may
    !!   memory W H                only on FortOS, before the first frame and one of another size: the
    !!                             common memory that comes along takes the place of the three
    !!                             files, one behind the other. Frames before it belong to the old one
    !!   copy N, paste N           sets or asks for the clipboard (N = 1) or the selection (2)
    !! From the desktop:
    !!   welcome ID SCALE VERSION  SCALE in percent
    !!   size W H, taken K, focus N, close, leave
    !!   pointer X Y MODS, down B X Y MODS, up B X Y MODS
    !!   wheel X Y MODS DX DY      in hundredths of a step
    !!   key KEY CODEPOINT MODS REPEAT, text: what it types
    !!   clipboard N, text         the answer to paste
    !!   look, text                the name of the look the user has chosen, after `welcome` and
    !!                             whenever it changes. A window may keep its own
    !! Version 0 is the original unversioned exchange. Version 1 has the same messages.
    implicit none
    private
    public :: message_t, wire_message, wire_take

    integer, parameter, public :: WIRE_VERSION = 1
    character(len=*), parameter, public :: WIRE_SERVICE = "desk"    ! the name of the desktop on FortOS
    integer, parameter :: MOST = 64 * 1024 * 1024, LONGEST_LINE = 160

    type :: message_t
        character(len=16) :: verb = ""
        integer :: n(6) = 0
        character(len=:), allocatable :: text
    end type message_t

contains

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

    subroutine wire_take(buffer, message, got, broken)
        !! Takes the first message out of `buffer` once all of it is there.
        character(len=:), allocatable, intent(inout) :: buffer
        type(message_t), intent(out) :: message
        logical, intent(out) :: got, broken
        integer :: line, length, stat, space
        got = .false.
        broken = .false.
        message%text = ""
        line = index(buffer(:min(len(buffer), LONGEST_LINE)), new_line("a"))
        broken = line == 0 .and. len(buffer) >= LONGEST_LINE
        if (line == 0) return
        space = index(buffer(:line), " ")
        broken = space < 2 .or. space > len(message%verb) + 1
        if (broken) return
        message%verb = buffer(:space - 1)
        read (buffer(space:line - 1), *, iostat=stat) message%n, length
        broken = stat /= 0
        if (.not. broken) broken = length < 0 .or. length > MOST
        if (broken) return
        if (len(buffer) < line + length) return
        message%text = buffer(line + 1:line + length)
        buffer = buffer(line + length + 1:)
        got = .true.
    end subroutine wire_take
end module fortwin_wire
