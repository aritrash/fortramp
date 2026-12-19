program bench_hotspots
    use, intrinsic :: iso_fortran_env, only: int64
    use mna_core,        only: dp, i32
    use fast_linalg_mod, only: solve_3x3, solve_5x5, solve_12x12
    use capacitor_mod,   only: CAP_TRAP
    use sidiode_mod,     only: SI_1N4148, sidiode_t, sidiode_init, sidiode_reset, sidiode_stamp
    use lediode_mod,     only: LED_RED, lediode_t, lediode_init, lediode_reset, lediode_stamp
    use zendiode_mod,    only: zendiode_t, zendiode_init, zendiode_reset, zendiode_stamp
    use ecc83_mod,       only: ecc83_t, ecc83_init, ecc83_reset, ecc83_stamp
    use tube_6l6_mod,    only: tube_6l6_t, tube_6l6_init, tube_6l6_reset, tube_6l6_stamp
    use transformer_mod, only: transformer_t, transformer_init, transformer_reset, transformer_stamp
    implicit none

    integer(i32), parameter :: N_IT = 1000000_i32
    real(dp),     parameter :: DT   = 1.0_dp / (48000.0_dp * 4.0_dp)

    integer(int64) :: t0, t1, rate
    integer(i32)   :: k, i, j, info, isink, arg_n
    real(dp)       :: eps, sink, delta, x, ex_v, sh, ch

    real(dp) :: A3(3, 3), b3(3), x3(3)
    real(dp) :: A5(5, 5), b5(5), x5(5)
    real(dp) :: A12(12, 12), b12(12), x12(12)

    real(dp) :: G2(2, 2), r2(2), v_si(2), v_led(2), v_zen(2)
    real(dp) :: G3(3, 3), r3(3), v_ecc(3), v_ecc_on(3), v_6l6(3)
    real(dp) :: G5(5, 5), r5(5), v_ot(5)

    type(sidiode_t)     :: d_si
    type(lediode_t)     :: d_led
    type(zendiode_t)    :: d_zen
    type(ecc83_t)       :: t_ecc, t_ecc_on
    type(tube_6l6_t)    :: t_6l6
    type(transformer_t) :: ot

    logical :: lim

    ! Opaque tiny perturbation keeps -O3 from constant-folding loop bodies
    arg_n = command_argument_count()
    eps   = 1.0e-9_dp * real(arg_n, dp)
    sink  = 0.0_dp
    isink = 0_i32

    ! Linear system test matrices (diagonally dominant, non-singular)
    do j = 1_i32, 12_i32
        do i = 1_i32, 12_i32
            if (i == j) then
                A12(i, j) = 1.0_dp + 0.05_dp * real(i, dp) + eps
            else
                A12(i, j) = -0.02_dp
            end if
        end do
        b12(j) = 0.5_dp * real(j, dp)
    end do
    A5 = A12(1:5, 1:5); b5 = b12(1:5)
    A3 = A12(1:3, 1:3); b3 = b12(1:3)

    ! Initialize devices at realistic active-region operating points
    call sidiode_init(d_si,  1_i32, 0_i32, SI_1N4148)
    call lediode_init(d_led, 1_i32, 0_i32, LED_RED)
    call zendiode_init(d_zen, 1_i32, 0_i32, 6.8_dp)
    v_si  = [ 0.62_dp + eps, 0.0_dp ]
    v_led = [ 1.85_dp + eps, 0.0_dp ]
    v_zen = [ -6.85_dp - eps, 0.0_dp ]
    call sidiode_reset(d_si, v_si(1))
    call lediode_reset(d_led, v_led(1))
    call zendiode_reset(d_zen, v_zen(1))

    call ecc83_init(t_ecc, 2_i32, 1_i32, 3_i32, 1.0_dp)
    v_ecc = [ -1.5_dp + eps, 210.0_dp, 0.0_dp ]
    call ecc83_reset(t_ecc, v_ecc, 3_i32)

    call ecc83_init(t_ecc_on, 2_i32, 1_i32, 3_i32, 1.0_dp)
    v_ecc_on = [ 0.55_dp + eps, 120.0_dp, 0.0_dp ]
    call ecc83_reset(t_ecc_on, v_ecc_on, 3_i32)

    call tube_6l6_init(t_6l6, 1_i32, 2_i32, 3_i32, 0_i32, 1.0_dp)
    v_6l6 = [ 420.0_dp + eps, 440.0_dp, -35.0_dp ]
    call tube_6l6_reset(t_6l6, v_6l6, 3_i32)

    call transformer_init(ot, 1_i32, 2_i32, 3_i32, 4_i32, 0_i32, 5_i32, &
                          4000.0_dp, 8.0_dp, 20.0_dp, 0.85_dp)
    v_ot = [ 420.0_dp + eps, 450.0_dp, 480.0_dp, 10.0_dp, 200.0_dp ]
    call transformer_reset(ot, v_ot, 5_i32)

    ex_v = 0.4_dp + eps

    ! 1. Linear solvers
    call system_clock(t0, rate)
    do k = 1_i32, N_IT
        b3(1) = 0.5_dp + 1.0e-5_dp * real(iand(k, 255_i32), dp)
        call solve_3x3(A3, b3, x3, info)
        sink = sink + x3(1)
        isink = isink + info
    end do
    call system_clock(t1)
    call report("solve_3x3", t0, t1, rate)

    call system_clock(t0)
    do k = 1_i32, N_IT
        b5(1) = 0.5_dp + 1.0e-5_dp * real(iand(k, 255_i32), dp)
        call solve_5x5(A5, b5, x5, info)
        sink = sink + x5(1)
        isink = isink + info
    end do
    call system_clock(t1)
    call report("solve_5x5", t0, t1, rate)

    call system_clock(t0)
    do k = 1_i32, N_IT
        b12(1) = 0.5_dp + 1.0e-5_dp * real(iand(k, 255_i32), dp)
        call solve_12x12(A12, b12, x12, info)
        sink = sink + x12(1)
        isink = isink + info
    end do
    call system_clock(t1)
    call report("solve_12x12", t0, t1, rate)

    ! 2. Diode stamps (active knees)
    call system_clock(t0)
    do k = 1_i32, N_IT
        v_si(1) = 0.62_dp + 1.0e-5_dp * real(iand(k, 255_i32), dp)
        G2 = 0.0_dp; r2 = 0.0_dp
        call sidiode_stamp(d_si, G2, r2, 2_i32, v_si, lim)
        sink = sink + G2(1, 1) + r2(1)
        if (lim) isink = isink + 1_i32
    end do
    call system_clock(t1)
    call report("sidiode_stamp", t0, t1, rate)

    call system_clock(t0)
    do k = 1_i32, N_IT
        v_led(1) = 1.85_dp + 1.0e-5_dp * real(iand(k, 255_i32), dp)
        G2 = 0.0_dp; r2 = 0.0_dp
        call lediode_stamp(d_led, G2, r2, 2_i32, v_led, lim)
        sink = sink + G2(1, 1) + r2(1)
        if (lim) isink = isink + 1_i32
    end do
    call system_clock(t1)
    call report("lediode_stamp", t0, t1, rate)

    call system_clock(t0)
    do k = 1_i32, N_IT
        v_zen(1) = -6.85_dp - 1.0e-5_dp * real(iand(k, 255_i32), dp)
        G2 = 0.0_dp; r2 = 0.0_dp
        call zendiode_stamp(d_zen, G2, r2, 2_i32, v_zen, lim)
        sink = sink + G2(1, 1) + r2(1)
        if (lim) isink = isink + 1_i32
    end do
    call system_clock(t1)
    call report("zendiode_stamp", t0, t1, rate)

    ! 3. Tube & transformer stamps
    call system_clock(t0)
    do k = 1_i32, N_IT
        delta = 1.0e-5_dp * real(iand(k, 255_i32), dp)
        v_ecc(1) = -1.5_dp + delta
        G3 = 0.0_dp; r3 = 0.0_dp
        call ecc83_stamp(t_ecc, G3, r3, 3_i32, v_ecc, DT, CAP_TRAP, lim)
        sink = sink + G3(2, 1) + r3(2)
        if (lim) isink = isink + 1_i32
    end do
    call system_clock(t1)
    call report("ecc83_stamp (off)", t0, t1, rate)

    call system_clock(t0)
    do k = 1_i32, N_IT
        delta = 1.0e-5_dp * real(iand(k, 255_i32), dp)
        v_ecc_on(1) = 0.55_dp + delta
        G3 = 0.0_dp; r3 = 0.0_dp
        call ecc83_stamp(t_ecc_on, G3, r3, 3_i32, v_ecc_on, DT, CAP_TRAP, lim)
        sink = sink + G3(2, 1) + r3(2)
        if (lim) isink = isink + 1_i32
    end do
    call system_clock(t1)
    call report("ecc83_stamp (grid)", t0, t1, rate)

    call system_clock(t0)
    do k = 1_i32, N_IT
        delta = 1.0e-4_dp * real(iand(k, 255_i32), dp)
        v_6l6(1) = 420.0_dp + delta
        G3 = 0.0_dp; r3 = 0.0_dp
        call tube_6l6_stamp(t_6l6, G3, r3, 3_i32, v_6l6, DT, CAP_TRAP, lim)
        sink = sink + G3(1, 3) + r3(1)
        if (lim) isink = isink + 1_i32
    end do
    call system_clock(t1)
    call report("tube_6l6_stamp", t0, t1, rate)

    call system_clock(t0)
    do k = 1_i32, N_IT
        delta = 1.0e-3_dp * real(iand(k, 255_i32), dp)
        v_ot(5) = 200.0_dp + delta
        G5 = 0.0_dp; r5 = 0.0_dp
        call transformer_stamp(ot, G5, r5, 5_i32, v_ot, DT, CAP_TRAP)
        sink = sink + G5(5, 5) + r5(5)
    end do
    call system_clock(t1)
    call report("transformer_stamp", t0, t1, rate)

    ! 4. Raw libm baseline calls
    call system_clock(t0)
    do k = 1_i32, N_IT
        x = -2.0_dp + 0.01_dp * real(iand(k, 255_i32), dp) + eps
        sink = sink + exp(x)
    end do
    call system_clock(t1)
    call report("libm exp", t0, t1, rate)

    call system_clock(t0)
    do k = 1_i32, N_IT
        x = 1.1_dp + 0.01_dp * real(iand(k, 255_i32), dp) + eps
        sink = sink + log(x)
    end do
    call system_clock(t1)
    call report("libm log", t0, t1, rate)

    call system_clock(t0)
    do k = 1_i32, N_IT
        x = 1.1_dp + 0.05_dp * real(iand(k, 255_i32), dp) + eps
        sink = sink + x ** ex_v
    end do
    call system_clock(t1)
    call report("libm pow(x, 0.4)", t0, t1, rate)

    call system_clock(t0)
    do k = 1_i32, N_IT
        x = 0.5_dp + 0.02_dp * real(iand(k, 255_i32), dp) + eps
        sink = sink + atan(x)
    end do
    call system_clock(t1)
    call report("libm atan", t0, t1, rate)

    call system_clock(t0)
    do k = 1_i32, N_IT
        x = 0.2_dp + 0.005_dp * real(iand(k, 255_i32), dp) + eps
        sh = sinh(x); ch = cosh(x)
        sink = sink + sh + ch
    end do
    call system_clock(t1)
    call report("libm sinh+cosh", t0, t1, rate)

    write(*, '(A, ES12.4, A, I0)') "sink=", sink, "  isink=", isink

contains

    subroutine report(label, c0, c1, crate)
        character(*),   intent(in) :: label
        integer(int64), intent(in) :: c0, c1, crate
        real(dp) :: ns_per_call

        ns_per_call = (real(c1 - c0, dp) * 1.0e9_dp) / (real(crate, dp) * real(N_IT, dp))
        write(*, '(A20, F8.2, A)') label, ns_per_call, " ns/call"
    end subroutine report

end program bench_hotspots
