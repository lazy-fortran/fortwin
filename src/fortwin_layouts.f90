module fortwin_layouts
    !! The keys of a PC keyboard as X keysyms, for a system without the
    !! libraries that know them: American and German with its dead keys.
    implicit none
    private
    public :: layout_keysyms

    ! As in the core protocol of X: plain, with Shift, two for a second group,
    ! with AltGr, with both
    integer, parameter, public :: LAYOUT_COLUMNS = 6
    ! The number of a key is that of Linux and 8 more
    integer, parameter :: FIRST_KEYCODE = 8, NONE = 0
    integer, parameter, public :: LAST_KEYCODE = 135
    integer, parameter :: CIRCUMFLEX = int(z'FE52'), ACUTE = int(z'FE51'), GRAVE = int(z'FE50')

    ! Unicode, which is the keysym too, of the keys 1 to 53 and 86, the one
    ! beside the left Shift
    integer, parameter :: AMERICAN(54) = [ &
        0, 49, 50, 51, 52, 53, 54, 55, 56, 57, 48, 45, 61, 0, 0, 113, 119, 101, 114, 116, 121, 117, 105, 111, 112, &
        91, 93, 0, 0, 97, 115, 100, 102, 103, 104, 106, 107, 108, 59, 39, 96, 0, 92, 122, 120, 99, 118, 98, 110, &
        109, 44, 46, 47, 60]
    integer, parameter :: AMERICAN_SHIFT(54) = [ &
        0, 33, 64, 35, 36, 37, 94, 38, 42, 40, 41, 95, 43, 0, 0, 81, 87, 69, 82, 84, 89, 85, 73, 79, 80, 123, 125, &
        0, 0, 65, 83, 68, 70, 71, 72, 74, 75, 76, 58, 34, 126, 0, 124, 90, 88, 67, 86, 66, 78, 77, 60, 62, 63, 62]
    integer, parameter :: GERMAN(54) = [ &
        0, 49, 50, 51, 52, 53, 54, 55, 56, 57, 48, 223, ACUTE, 0, 0, 113, 119, 101, 114, 116, 122, 117, 105, 111, &
        112, 252, 43, 0, 0, 97, 115, 100, 102, 103, 104, 106, 107, 108, 246, 228, CIRCUMFLEX, 0, 35, 121, 120, 99, &
        118, 98, 110, 109, 44, 46, 45, 60]
    integer, parameter :: GERMAN_SHIFT(54) = [ &
        0, 33, 34, 167, 36, 37, 38, 47, 40, 41, 61, 63, GRAVE, 0, 0, 81, 87, 69, 82, 84, 90, 85, 73, 79, 80, 220, &
        42, 0, 0, 65, 83, 68, 70, 71, 72, 74, 75, 76, 214, 196, 176, 0, 39, 89, 88, 67, 86, 66, 78, 77, 59, 58, 95, &
        62]
    integer, parameter :: GERMAN_ALTGR(54) = [ &
        0, 0, 178, 179, 0, 0, 0, 123, 91, 93, 125, 92, 0, 0, 0, 64, 0, int(z'20AC'), spread(0, 1, 8), 126, &
        spread(0, 1, 22), 181, 0, 0, 0, 124]

    ! The keypad from 71 to 83: without and with Num Lock
    integer, parameter :: PAD(71:83) = [int(z'FF95'), int(z'FF97'), int(z'FF9A'), int(z'FFAD'), int(z'FF96'), &
        int(z'FF9D'), int(z'FF98'), int(z'FFAB'), int(z'FF9C'), int(z'FF99'), int(z'FF9B'), int(z'FF9E'), int(z'FF9F')]
    integer, parameter :: PAD_DIGIT(71:83) = [int(z'FFB7'), int(z'FFB8'), int(z'FFB9'), int(z'FFAD'), int(z'FFB4'), &
        int(z'FFB5'), int(z'FFB6'), int(z'FFAB'), int(z'FFB1'), int(z'FFB2'), int(z'FFB3'), int(z'FFB0'), int(z'FFAE')]

    ! Number and keysym of the others: Escape, Backspace, Tab, Enter, Space,
    ! F11, F12, Enter and / of the keypad, *, Home to Delete
    integer, parameter :: OTHERS(2, 20) = reshape([1, int(z'FF1B'), 14, int(z'FF08'), 15, int(z'FF09'), &
        28, int(z'FF0D'), 57, 32, 87, int(z'FFC8'), 88, int(z'FFC9'), 96, int(z'FF8D'), 98, int(z'FFAF'), &
        55, int(z'FFAA'), 102, int(z'FF50'), 103, int(z'FF52'), 104, int(z'FF55'), 105, int(z'FF51'), &
        106, int(z'FF53'), 107, int(z'FF57'), 108, int(z'FF54'), 109, int(z'FF56'), 110, int(z'FF63'), &
        111, int(z'FFFF')], [2, 20])

contains

    pure function layout_keysyms(is_german) result(table)
        logical, intent(in) :: is_german
        integer :: table(LAYOUT_COLUMNS, FIRST_KEYCODE:LAST_KEYCODE)
        integer :: k, key
        table = NONE
        do k = 1, size(AMERICAN)
            key = merge(k, 86, k <= 53) + FIRST_KEYCODE
            if (is_german) then
                table([1, 2, 5], key) = [GERMAN(k), GERMAN_SHIFT(k), GERMAN_ALTGR(k)]
            else
                table(1:2, key) = [AMERICAN(k), AMERICAN_SHIFT(k)]
            end if
        end do
        do k = 1, size(OTHERS, 2)
            table(1:2, OTHERS(1, k) + FIRST_KEYCODE) = OTHERS(2, k)
        end do
        table(2, 15 + FIRST_KEYCODE) = int(z'FE20')            ! Shift and Tab
        do k = 1, 10
            table(1:2, 58 + k + FIRST_KEYCODE) = int(z'FFBD') + k
        end do
        table(1, lbound(PAD, 1) + FIRST_KEYCODE:ubound(PAD, 1) + FIRST_KEYCODE) = PAD
        table(2, lbound(PAD, 1) + FIRST_KEYCODE:ubound(PAD, 1) + FIRST_KEYCODE) = PAD_DIGIT
        if (is_german) table(2, ubound(PAD, 1) + FIRST_KEYCODE) = int(z'FFAC')         ! a comma
    end function layout_keysyms
end module fortwin_layouts
