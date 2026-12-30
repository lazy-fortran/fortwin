module fortwin_events
    !! What a window reports, the same on X11, inside fortdesk and on a bare screen.
    use fortwin_keys, only: WIN_KEY_NONE
    implicit none
    public

    integer, parameter :: WIN_EV_NONE = 0, WIN_EV_CLOSE = 1, WIN_EV_RESIZE = 2, &
        WIN_EV_EXPOSE = 3, WIN_EV_MOTION = 4, WIN_EV_BUTTON_DOWN = 5, WIN_EV_BUTTON_UP = 6, &
        WIN_EV_WHEEL = 7, WIN_EV_KEY_DOWN = 8, WIN_EV_KEY_UP = 9, WIN_EV_TEXT = 10, &
        WIN_EV_LEAVE = 11, WIN_EV_FOCUS_IN = 12, WIN_EV_FOCUS_OUT = 13, WIN_EV_WAKE = 14, &
        WIN_EV_PINCH = 15
    ! Never sent on X11, which has no menu bar of the system (win_set_menu).
    integer, parameter :: WIN_EV_MENU = 16
    ! Only inside fortdesk: the look its user has chosen, by its name in `text`.
    integer, parameter :: WIN_EV_LOOK = 17
    ! Only inside fortdesk: something is pulled over this place of the window or
    ! let go there, with the button of the pointer. `button` tells what it is
    ! (WIN_DRAG_*), 0: it has left the window. `text` of a drop is the text, or
    ! the paths of the files, one per line.
    integer, parameter :: WIN_EV_DRAG = 18, WIN_EV_DROP = 19
    integer, parameter :: WIN_DRAG_NOTHING = 0, WIN_DRAG_TEXT = 1, WIN_DRAG_FILES = 2
    integer, parameter :: WIN_MOD_SHIFT = 1, WIN_MOD_CTRL = 2, WIN_MOD_ALT = 4, WIN_MOD_META = 8
    integer, parameter :: WIN_CURSOR_DEFAULT = 0, WIN_CURSOR_TEXT = 1, WIN_CURSOR_POINTER = 2, &
        WIN_CURSOR_CROSSHAIR = 3, WIN_CURSOR_MOVE = 4, WIN_CURSOR_RESIZE_EW = 5, &
        WIN_CURSOR_RESIZE_NS = 6

    type :: win_event_t
        integer :: kind = WIN_EV_NONE
        real :: x = 0, y = 0 ! pointer position in pixels
        integer :: button = 0 ! 1 left, 2 middle, 3 right
        real :: wheel_x = 0, wheel_y = 0 ! wheel steps, y positive away from the user
        real :: pinch = 1.0 ! multiplicative scale factor of WIN_EV_PINCH
        integer :: key = WIN_KEY_NONE ! a named key (WIN_KEY_*) or WIN_KEY_NONE
        integer :: codepoint = 0 ! the key's unshifted character, for shortcuts
        integer :: mods = 0 ! WIN_MOD_* held
        logical :: repeat = .false.
        character(len=:), allocatable :: text ! UTF-8 of WIN_EV_TEXT and WIN_EV_DROP, name of WIN_EV_LOOK
    end type win_event_t
end module fortwin_events
