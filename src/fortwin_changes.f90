module fortwin_changes
    !! Which parts of a window differ between frames: lines, and in each strip
    !! of squares the first and the last one that changed.
    use iso_fortran_env, only: int32
    use fortwin_wire, only: WIRE_SQUARE, wire_mark
    implicit none
    private
    public :: change_t, add_area, next_part, bring_rest

    type :: change_t
        !! A letter in one line and the status line below leave most between them as it was.
        integer :: lines(2) = 0                     ! first and last one, 0: none
        integer, allocatable :: spans(:, :)         ! the first and last changed square of each strip
    end type change_t

contains

    pure subroutine add_area(change, area, height)
        type(change_t), intent(inout) :: change
        integer, intent(in) :: area(4), height
        if (any(area(3:) < 1)) return
        if (change%lines(2) == 0) then
            if (allocated(change%spans)) deallocate (change%spans)
            allocate (change%spans(2, (height + WIRE_SQUARE - 1) / WIRE_SQUARE), source=0)
        end if
        call wire_mark(change%spans, area)
        change%lines = span(change%lines, [area(2) + 1, area(2) + area(4)])
    end subroutine add_area

    pure subroutine next_part(change, width, lines, columns)
        !! From the lines before to the next ones that changed, in these
        !! columns, 0 behind the last. Neighbours that changed in the same
        !! columns come together.
        type(change_t), intent(in) :: change
        integer, intent(in) :: width
        integer, intent(inout) :: lines(2)
        integer, intent(out) :: columns(2)
        integer :: first, last
        first = (lines(2) + WIRE_SQUARE - 1) / WIRE_SQUARE + 1
        lines = 0
        columns = 0
        if (change%lines(2) == 0) return
        do while (first <= size(change%spans, 2))
            if (change%spans(1, first) > 0) exit
            first = first + 1
        end do
        if (first > size(change%spans, 2)) return
        last = first
        do while (last < size(change%spans, 2))
            if (any(change%spans(:, last + 1) /= change%spans(:, first))) exit
            last = last + 1
        end do
        lines = [max(change%lines(1), (first - 1) * WIRE_SQUARE + 1), min(change%lines(2), last * WIRE_SQUARE)]
        columns = [(change%spans(1, first) - 1) * WIRE_SQUARE + 1, min(width, change%spans(2, first) * WIRE_SQUARE)]
    end subroutine next_part

    pure subroutine bring_rest(old, areas, from, to)
        !! What changed since `to` was painted comes from the last frame, but not
        !! the strips that these areas paint anew.
        type(change_t), intent(in) :: old
        integer, intent(in) :: areas(:, :)
        integer(int32), intent(in), contiguous :: from(:, :)
        integer(int32), intent(inout), contiguous :: to(:, :)
        integer :: strip, y, left, right, top, bottom
        if (old%lines(2) == 0) return
        do strip = 1, size(old%spans, 2)
            if (old%spans(1, strip) == 0) cycle
            left = (old%spans(1, strip) - 1) * WIRE_SQUARE + 1
            right = min(size(to, 1), old%spans(2, strip) * WIRE_SQUARE)
            top = (strip - 1) * WIRE_SQUARE + 1
            bottom = min(size(to, 2), strip * WIRE_SQUARE)
            if (any(areas(1, :) < left .and. areas(1, :) + areas(3, :) >= right .and. &
                areas(2, :) < top .and. areas(2, :) + areas(4, :) >= bottom)) cycle
            do y = top, bottom
                to(left:right, y) = from(left:right, y)
            end do
        end do
    end subroutine bring_rest

    pure function span(a, b) result(lines)
        !! From the first to the last line of both, 0 0: none.
        integer, intent(in) :: a(2), b(2)
        integer :: lines(2)
        lines = [min(a(1), b(1)), max(a(2), b(2))]
        if (a(2) == 0) lines = b
        if (b(2) == 0) lines = a
    end function span

end module fortwin_changes
