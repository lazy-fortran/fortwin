program test_pointer
    !! A screen that got only what changed shows the same as one painted anew:
    !! the frame, and the pointer above it.
    use iso_fortran_env, only: int8, int32
    use fortwin_pointer, only: pointer_open, pointer_frame, pointer_strip, pointer_move
    implicit none
    integer, parameter :: W = 90, H = 70, SPARE = 6, STEPS = 2000
    integer(int8) :: pixels(4, W, H)
    integer(int32) :: points(W + SPARE, H), arrow(3, 3)
    integer :: step, areas(4, 2), ignored(4, 2), x, y, shape, k
    real :: r(9)
    logical :: has_pointer
    call random_init(repeatable=.true., image_distinct=.false.)
    points = -7
    pixels = 0
    call pointer_open()
    call pointer_frame(points(:W, :), pixels, reshape([0, 0, W, H], [4, 1]))
    has_pointer = .false.
    x = 0
    y = 0
    shape = 0
    do step = 1, STEPS
        call random_number(r)
        if (r(1) < 0.5) then
            has_pointer = .true.
            x = int(r(2) * W)
            y = int(r(3) * H)
            shape = int(r(4) * 7)
            call pointer_move(points(:W, :), x, y, shape, ignored)
        else
            do k = 1, 2
                call random_number(r)
                areas(:, k) = [int(r(1) * W) - 5, int(r(2) * H) - 5, int(r(3) * 40), int(r(4) * 40)]
                call paint(areas(:, k), int(r(5:7) * 256))
            end do
            if (r(8) < 0.5) then
                call pointer_frame(points(:W, :), pixels, areas)
            else
                do k = 0, H - 1, 16
                    call pointer_strip(points(:W, :), pixels(:, :, k + 1:min(H, k + 16)), k, areas)
                end do
            end if
        end if
        call check()
    end do
    ! Blue is in the lowest byte, and the arrow begins with its tip at the place of the mouse
    pixels(1, :, :) = 1_int8
    pixels(2, :, :) = 2_int8
    pixels(3, :, :) = 3_int8
    call pointer_frame(points(:W, :), pixels, reshape([0, 0, W, H], [4, 1]))
    call pointer_move(points(:W, :), 20, 30, 0, ignored)
    arrow = reshape([0, 66051, 66051, 0, 0, 66051, 0, 16777215, 0], [3, 3])
    if (any(points(21:23, 31:33) /= arrow)) error stop "the arrow and the colours"
    if (any(points(W + 1:, :) /= -7)) error stop "what lies behind a line of the screen"
    print "(i0, a)", STEPS, " steps as if painted anew"
contains
    subroutine paint(area, colour)
        integer, intent(in) :: area(4), colour(3)
        integer :: i, j, c
        do j = max(1, area(2) + 1), min(H, area(2) + area(4))
            do i = max(1, area(1) + 1), min(W, area(1) + area(3))
                do c = 1, 3
                    pixels(c, i, j) = transfer(char(modulo(colour(c) + i * c + j, 256)), 0_int8)
                end do
            end do
        end do
    end subroutine paint

    subroutine check()
        integer(int32) :: fresh(W, H)
        integer :: kept(4, 2), i, j
        do j = 1, H
            do i = 1, W
                fresh(i, j) = 65536 * iand(int(pixels(1, i, j)), 255) + 256 * iand(int(pixels(2, i, j)), 255) + &
                    iand(int(pixels(3, i, j)), 255)
            end do
        end do
        if (has_pointer) then
            ! Away and back again on a screen without one
            call pointer_open()
            call pointer_move(fresh, x, y, shape, kept)
        end if
        if (any(fresh /= points(:W, :))) then
            print *, "step", step, "wrong dots", count(fresh /= points(:W, :))
            error stop 1
        end if
    end subroutine check
end program test_pointer
