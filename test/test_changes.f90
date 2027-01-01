program test_changes
    !! Three frames in turn, each painted only where the last one changed, show
    !! the same as one that is painted anew.
    use iso_fortran_env, only: int32
    use fortwin_changes, only: change_t, add_area, bring_rest
    implicit none
    integer, parameter :: W = 200, H = 150, FRAMES = 3, STEPS = 3000
    integer(int32) :: wanted(W, H), frames_of(W, H, FRAMES)
    type(change_t) :: old(FRAMES)
    integer :: step, areas(4, 3), n, f, last, k, j
    real :: r(6)
    call random_init(repeatable=.true., image_distinct=.false.)
    wanted = 0
    frames_of = 0
    last = 1
    do step = 1, STEPS
        call random_number(r)
        n = 1 + int(3 * r(1))
        do k = 1, n
            call random_number(r)
            areas(:2, k) = int(r(1:2) * [W, H])
            areas(3:, k) = 1 + int(r(3:4) * merge([W, H], [20, 20], r(5) < 0.1))
            if (r(6) < 0.05) areas(:, k) = [0, 0, W, H]
            areas(3:, k) = min(areas(3:, k), [W, H] - areas(:2, k))
            do j = 1, FRAMES
                call add_area(old(j), areas(:, k), H)
            end do
            associate (a => areas(:, k))
                wanted(a(1) + 1:a(1) + a(3), a(2) + 1:a(2) + a(4)) = step
            end associate
        end do
        call random_number(r)
        f = 1 + modulo(last + int(2 * r(1)), FRAMES)    ! any but the last one
        call bring_rest(old(f), areas(:, :n), frames_of(:, :, last), frames_of(:, :, f))
        do k = 1, n
            associate (a => areas(:, k))
                frames_of(a(1) + 1:a(1) + a(3), a(2) + 1:a(2) + a(4), f) = step
            end associate
        end do
        if (any(frames_of(:, :, f) /= wanted)) then
            print "(a, i0)", "FAILED: a frame is not complete at step ", step
            error stop 1
        end if
        old(f) = change_t()
        last = f
    end do
    print "(i0, a)", STEPS, " frames as if painted anew"
end program test_changes
