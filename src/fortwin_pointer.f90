module fortwin_pointer
    !! Frames and the pointer of the mouse in the memory of a screen. Its dots
    !! are numbers with blue in the lowest byte, then green and red. Reading
    !! them is slow, so what the pointer covers is kept here.
    use iso_c_binding, only: c_loc, c_f_pointer
    use iso_fortran_env, only: int8, int32
    use fortwin_events, only: WIN_CURSOR_TEXT, WIN_CURSOR_POINTER, WIN_CURSOR_CROSSHAIR, WIN_CURSOR_MOVE, &
        WIN_CURSOR_RESIZE_EW, WIN_CURSOR_RESIZE_NS
    implicit none
    private
    public :: pointer_open, pointer_frame, pointer_strip, pointer_move

    integer, parameter :: POINTER_WIDTH = 17, POINTER_HEIGHT = 22
    integer, save :: left = 0, top = 0, shown = -1     ! dots left of the pointer, lines above it, and its shape, -1: none
    integer(int32), save :: under(POINTER_WIDTH, POINTER_HEIGHT) = 0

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

    subroutine pointer_open()
        !! On a new screen, which has no pointer.
        shown = -1
    end subroutine pointer_open

    subroutine pointer_frame(points, pixels, areas)
        !! Brings these areas (x, y, width, height) of a frame to the screen.
        integer(int32), intent(inout) :: points(:, :)
        integer(int8), intent(in), contiguous, target :: pixels(:, :, :)
        integer, intent(in) :: areas(:, :)
        integer(int32), pointer, contiguous :: dots(:, :)
        integer :: k, y, x0, x1, y0, y1
        if (size(pixels) == 0) return
        call c_f_pointer(c_loc(pixels), dots, [size(pixels, 2), size(pixels, 3)])
        do k = 1, size(areas, 2)
            x0 = max(1, areas(1, k) + 1)
            x1 = min(size(points, 1), size(dots, 1), areas(1, k) + areas(3, k))
            y0 = max(1, areas(2, k) + 1)
            y1 = min(size(points, 2), size(dots, 2), areas(2, k) + areas(4, k))
            !$omp parallel do
            do y = y0, y1
                call line(points(:, y), dots(:, y), x0, x1, y)
            end do
            !$omp end parallel do
        end do
    end subroutine pointer_frame

    subroutine pointer_strip(points, pixels, above, areas)
        !! The same with the lines of a frame that come after `above` others.
        integer(int32), intent(inout) :: points(:, :)
        integer(int8), intent(in), contiguous, target :: pixels(:, :, :)
        integer, intent(in) :: above, areas(:, :)
        integer(int32), pointer, contiguous :: dots(:, :)
        integer :: k, y, x0, x1
        if (size(pixels) == 0) return
        call c_f_pointer(c_loc(pixels), dots, [size(pixels, 2), size(pixels, 3)])
        do k = 1, size(areas, 2)
            x0 = max(1, areas(1, k) + 1)
            x1 = min(size(points, 1), size(dots, 1), areas(1, k) + areas(3, k))
            do y = max(above, 0, areas(2, k)) + 1, min(size(points, 2), above + size(dots, 2), areas(2, k) + areas(4, k))
                call line(points(:, y), dots(:, y - above), x0, x1, y)
            end do
        end do
    end subroutine pointer_strip

    subroutine line(points, dots, x0, x1, y)
        integer(int32), intent(inout), contiguous :: points(:)
        integer(int32), intent(in), contiguous :: dots(:)
        integer, intent(in) :: x0, x1, y
        integer :: x
        if (shown >= 0 .and. y > top .and. y <= top + POINTER_HEIGHT .and. x0 <= left + POINTER_WIDTH .and. x1 > left) then
            call cover(points, dots, x0, x1, y - top)
            return
        end if
        do x = x0, x1
            points(x) = colour(dots(x))
        end do
    end subroutine line

    subroutine pointer_move(points, px, py, shape, areas)
        !! `areas` are the two that are different then.
        integer(int32), intent(inout) :: points(:, :)
        integer, intent(in) :: px, py, shape
        integer, intent(out) :: areas(4, 2)
        integer :: x, y, x0, x1, y0, y1, now
        areas = 0
        now = shape
        if (now < 0 .or. now > ubound(MARK, 2)) now = 0
        if (now == shown .and. left == px - MARK(1, now) .and. top == py - MARK(2, now)) return
        if (shown >= 0) then
            call part_on_screen()
            do y = y0, y1
                points(left + x0:left + x1, top + y) = under(x0:x1, y)
            end do
            areas(:, 1) = [left, top, POINTER_WIDTH, POINTER_HEIGHT]
        end if
        shown = now
        left = px - MARK(1, now)
        top = py - MARK(2, now)
        call part_on_screen()
        do y = y0, y1
            under(x0:x1, y) = points(left + x0:left + x1, top + y)
            do x = x0, x1
                if (ink(x, y) >= 0) points(left + x, top + y) = ink(x, y)
            end do
        end do
        areas(:, 2) = [left, top, POINTER_WIDTH, POINTER_HEIGHT]
    contains
        subroutine part_on_screen()
            x0 = max(1, 1 - left)
            x1 = min(POINTER_WIDTH, size(points, 1) - left)
            y0 = max(1, 1 - top)
            y1 = min(POINTER_HEIGHT, size(points, 2) - top)
        end subroutine part_on_screen
    end subroutine pointer_move

    subroutine cover(line, dots, x0, x1, row)
        !! A line that goes through this row of the pointer.
        integer(int32), intent(inout) :: line(:)
        integer(int32), intent(in) :: dots(:)
        integer, intent(in) :: x0, x1, row
        integer :: x, k
        do x = x0, x1
            k = x - left
            if (k >= 1 .and. k <= POINTER_WIDTH) then
                under(k, row) = colour(dots(x))
                line(x) = merge(ink(k, row), under(k, row), ink(k, row) >= 0)
            else
                line(x) = colour(dots(x))
            end if
        end do
    end subroutine cover

    elemental integer(int32) function colour(dot)
        !! Red and blue change places.
        integer(int32), intent(in) :: dot
        colour = ior(iand(dot, int(z'FF00', int32)), ior(ishft(iand(dot, 255_int32), 16), iand(ishft(dot, -16), 255_int32)))
    end function colour

    integer(int32) function ink(x, row)
        !! Of the pointer at this dot, -1: none.
        integer, intent(in) :: x, row
        character :: dot
        select case (shown)
        case (WIN_CURSOR_TEXT)
            dot = BEAM(row)(x:x)
        case (WIN_CURSOR_POINTER)
            dot = HAND(row)(x:x)
        case (WIN_CURSOR_CROSSHAIR)
            dot = CROSS(row)(x:x)
        case (WIN_CURSOR_MOVE)
            dot = MOVE(row)(x:x)
        case (WIN_CURSOR_RESIZE_EW)
            dot = WIDE(row)(x:x)
        case (WIN_CURSOR_RESIZE_NS)
            dot = TALL(row)(x:x)
        case default
            dot = ARROW(row)(x:x)
        end select
        ink = -1
        if (dot == "#") ink = 0
        if (dot == ".") ink = int(z'FFFFFF', int32)
    end function ink
end module fortwin_pointer
