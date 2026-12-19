module clipper_bench_mod
    use, intrinsic :: iso_c_binding, only: c_float, c_int64_t
    use mna_core,      only: dp, i32, clear_system, stamp_current_source, solve_linear
    use resistor_mod,  only: resistor_t, resistor_init, resistor_stamp
    use capacitor_mod, only: CAP_BE, CAP_TRAP, capacitor_t, capacitor_init, &
                             capacitor_reset, capacitor_stamp, capacitor_commit
    use sidiode_mod,   only: SI_1N4148, sidiode_t, sidiode_init, &
                             sidiode_reset, sidiode_stamp
    use lediode_mod,   only: LED_RED, lediode_t, lediode_init, &
                             lediode_reset, lediode_stamp
    use zendiode_mod,  only: zendiode_t, zendiode_init, zendiode_reset, zendiode_stamp
    implicit none

    private
    public :: clipper_init
    public :: clipper_process
    public :: clipper_get_stats

    ! Node indices (0 = ground)
    integer(i32), parameter :: N_IN    = 1_i32
    integer(i32), parameter :: N_CLIP  = 2_i32
    integer(i32), parameter :: N_MID   = 3_i32
    integer(i32), parameter :: N_OUT   = 4_i32
    integer(i32), parameter :: N_NODES = 4_i32

    ! Newton-Raphson solver controls
    integer(i32), parameter :: MAX_NR_ITERS = 40_i32
    real(dp),     parameter :: V_NR_TOL     = 1.0e-7_dp
    real(dp),     parameter :: V_DIVERGE    = 1.0e6_dp

    ! Component instances (static storage, zero heap allocation)
    type(resistor_t),  save :: r_in, r_bias, r_bleed, r_lp, r_out
    type(capacitor_t), save :: c_in, c_lp
    type(sidiode_t),   save :: d_si
    type(lediode_t),   save :: d_led
    type(zendiode_t),  save :: d_zen

    ! Solver configuration and persistent state across buffer calls
    integer(i32),       save :: os_factor_s    = 4_i32
    integer(i32),       save :: cap_mode_s     = CAP_TRAP
    real(dp),           save :: dt_sub_s       = 1.0_dp / (48000.0_dp * 4.0_dp)
    real(dp),           save :: drive_v_s      = 12.0_dp
    real(dp),           save :: out_trim_s     = 0.25_dp
    real(dp),           save :: v_in_prev_s    = 0.0_dp
    real(dp),           save :: v_prev_sol(N_NODES) = 0.0_dp

    ! Diagnostics (inspect from harness to verify convergence)
    integer(i32),       save :: max_iters_s      = 0_i32
    integer(i32),       save :: fail_count_s     = 0_i32
    integer(c_int64_t), save :: total_substeps_s = 0_c_int64_t
    integer(c_int64_t), save :: total_iters_s    = 0_c_int64_t

contains

    ! Initialize circuit parts, oversampling step, integrator mode, and gain staging.
    !   fs_hz     : file or interface sample rate (e.g. 48000.0)
    !   os_factor : oversampling multiplier (e.g. 4 -> 192 kHz inner step)
    !   cap_mode  : 0 = Backward Euler (CAP_BE), 1 = Trapezoidal (CAP_TRAP)
    !   drive_v   : Volts mapped to full-scale input sample +/-1.0 (e.g. 12.0)
    !   out_trim  : output scaling applied to V(N_OUT) before float32 clamp (e.g. 0.25)
    subroutine clipper_init(fs_hz, os_factor, cap_mode, drive_v, out_trim) &
            bind(C, name="clipper_init")
        real(dp),     value, intent(in) :: fs_hz, drive_v, out_trim
        integer(i32), value, intent(in) :: os_factor, cap_mode

        real(dp)     :: fs_safe
        integer(i32) :: i

        if (fs_hz > 1000.0_dp) then
            fs_safe = fs_hz
        else
            fs_safe = 48000.0_dp
        end if

        if (os_factor >= 1_i32 .and. os_factor <= 32_i32) then
            os_factor_s = os_factor
        else
            os_factor_s = 4_i32
        end if

        if (cap_mode == CAP_BE) then
            cap_mode_s = CAP_BE
        else
            cap_mode_s = CAP_TRAP
        end if

        if (drive_v > 0.0_dp) then
            drive_v_s = drive_v
        else
            drive_v_s = 12.0_dp
        end if

        if (out_trim > 0.0_dp) then
            out_trim_s = out_trim
        else
            out_trim_s = 0.25_dp
        end if

        dt_sub_s = 1.0_dp / (fs_safe * real(os_factor_s, dp))

        ! Resistors (Ohms)
        call resistor_init(r_in,    N_IN,   0_i32, 10000.0_dp)
        call resistor_init(r_bias,  N_CLIP, 0_i32, 100000.0_dp)
        call resistor_init(r_bleed, N_MID,  0_i32, 1000000.0_dp)
        call resistor_init(r_lp,    N_CLIP, N_OUT, 10000.0_dp)
        call resistor_init(r_out,   N_OUT,  0_i32, 100000.0_dp)

        ! Capacitors (microfarads)
        call capacitor_init(c_in, N_IN,   N_CLIP, 0.022_dp)
        call capacitor_init(c_lp, N_OUT,  0_i32,  0.0047_dp)
        call capacitor_reset(c_in, 0.0_dp)
        call capacitor_reset(c_lp, 0.0_dp)

        ! Asymmetric diode clipper: -1.65 V (Red LED) vs. +3.0 V (1N4148 + 2.4 V Zener)
        call sidiode_init(d_si,   N_CLIP, N_MID,  SI_1N4148)
        call lediode_init(d_led,  0_i32,  N_CLIP, LED_RED)
        call zendiode_init(d_zen, 0_i32,  N_MID,  2.4_dp)
        call sidiode_reset(d_si,   0.0_dp)
        call lediode_reset(d_led,  0.0_dp)
        call zendiode_reset(d_zen, 0.0_dp)

        v_in_prev_s = 0.0_dp
        do i = 1_i32, N_NODES
            v_prev_sol(i) = 0.0_dp
        end do

        max_iters_s      = 0_i32
        fail_count_s     = 0_i32
        total_substeps_s = 0_c_int64_t
        total_iters_s    = 0_c_int64_t
    end subroutine clipper_init

    ! Internal helper: realign diode NR anchors to a known safe node vector v_ref.
    subroutine reset_diodes_to(v_ref)
        real(dp), intent(in) :: v_ref(N_NODES)

        call sidiode_reset(d_si,   v_ref(N_CLIP) - v_ref(N_MID))
        call lediode_reset(d_led,  -v_ref(N_CLIP))
        call zendiode_reset(d_zen, -v_ref(N_MID))
    end subroutine reset_diodes_to

    ! Solve one oversampled substep at input voltage v_in using Newton-Raphson.
    subroutine step_sub(v_in, v_out)
        real(dp), intent(in)  :: v_in
        real(dp), intent(out) :: v_out

        real(dp)     :: G(N_NODES, N_NODES), rhs(N_NODES)
        real(dp)     :: v_guess(N_NODES), v_next(N_NODES)
        real(dp)     :: i_in, max_dv, dv
        integer(i32) :: iter, i, info
        logical      :: lim_si, lim_led, lim_zen, any_lim, finite_ok, converged

        i_in = v_in * r_in%g

        ! Warm-start NR from last converged node voltages
        do i = 1_i32, N_NODES
            v_guess(i) = v_prev_sol(i)
        end do

        converged = .false.
        total_substeps_s = total_substeps_s + 1_c_int64_t

        do iter = 1_i32, MAX_NR_ITERS
            call clear_system(G, rhs, N_NODES)

            ! Linear resistors and Norton-transformed input voltage source (0 -> N_IN)
            call resistor_stamp(r_in,    G, N_NODES)
            call resistor_stamp(r_bias,  G, N_NODES)
            call resistor_stamp(r_bleed, G, N_NODES)
            call resistor_stamp(r_lp,    G, N_NODES)
            call resistor_stamp(r_out,   G, N_NODES)
            call stamp_current_source(rhs, N_NODES, 0_i32, N_IN, i_in)

            ! Reactive companion models (never mutated during NR iterations)
            call capacitor_stamp(c_in, G, rhs, N_NODES, dt_sub_s, cap_mode_s)
            call capacitor_stamp(c_lp, G, rhs, N_NODES, dt_sub_s, cap_mode_s)

            ! Nonlinear junctions (pnjlim flags keep NR from stopping while clamped)
            call sidiode_stamp(d_si,   G, rhs, N_NODES, v_guess, lim_si)
            call lediode_stamp(d_led,  G, rhs, N_NODES, v_guess, lim_led)
            call zendiode_stamp(d_zen, G, rhs, N_NODES, v_guess, lim_zen)
            any_lim = lim_si .or. lim_led .or. lim_zen

            call solve_linear(G, rhs, v_next, N_NODES, info)
            if (info /= 0_i32) exit

            ! Guard against NaN, Inf, or runaway steps before accepting v_next
            finite_ok = .true.
            max_dv    = 0.0_dp
            do i = 1_i32, N_NODES
                if (.not. (abs(v_next(i)) < V_DIVERGE)) then
                    finite_ok = .false.
                    exit
                end if
                dv = abs(v_next(i) - v_guess(i))
                if (dv > max_dv) max_dv = dv
            end do
            if (.not. finite_ok) exit

            do i = 1_i32, N_NODES
                v_guess(i) = v_next(i)
            end do

            if (max_dv <= V_NR_TOL .and. .not. any_lim) then
                converged = .true.
                exit
            end if
        end do

        if (converged) then
            total_iters_s = total_iters_s + int(iter, c_int64_t)
            if (iter > max_iters_s) max_iters_s = iter

            ! Commit reactive states strictly AFTER NR convergence
            call capacitor_commit(c_in, v_guess, N_NODES, dt_sub_s, cap_mode_s)
            call capacitor_commit(c_lp, v_guess, N_NODES, dt_sub_s, cap_mode_s)

            do i = 1_i32, N_NODES
                v_prev_sol(i) = v_guess(i)
            end do
        else
            ! Roll back diode anchors and hold previous state instead of committing junk
            fail_count_s = fail_count_s + 1_i32
            if (iter <= MAX_NR_ITERS) then
                total_iters_s = total_iters_s + int(iter, c_int64_t)
            else
                total_iters_s = total_iters_s + int(MAX_NR_ITERS, c_int64_t)
                max_iters_s   = MAX_NR_ITERS
            end if
            call reset_diodes_to(v_prev_sol)
        end if

        v_out = v_prev_sol(N_OUT)
    end subroutine step_sub

    ! Process an in-place mono float32 buffer of length n_samples.
    subroutine clipper_process(buf, n_samples) bind(C, name="clipper_process")
        integer(i32),  value, intent(in)    :: n_samples
        real(c_float),        intent(inout) :: buf(n_samples)

        integer(i32) :: i, k
        real(dp)     :: v_in_target, v_sub, frac, inv_os, v_out, scaled

        if (n_samples <= 0_i32) return
        inv_os = 1.0_dp / real(os_factor_s, dp)

        do i = 1_i32, n_samples
            v_in_target = real(buf(i), dp) * drive_v_s
            v_out       = 0.0_dp

            ! Linearly upsample across os_factor substeps; simple boxcar average on output
            ! (we'll replace boxcar decimation with a proper FIR filter once audio runs)
            do k = 1_i32, os_factor_s
                frac  = real(k, dp) * inv_os
                v_sub = v_in_prev_s + (v_in_target - v_in_prev_s) * frac
                call step_sub(v_sub, v_out)
            end do
            v_in_prev_s = v_in_target

            scaled = v_out * out_trim_s
            if (.not. (scaled >= -0.98_dp)) then
                if (scaled < -0.98_dp) then
                    scaled = -0.98_dp
                else
                    scaled = 0.0_dp
                end if
            else if (scaled > 0.98_dp) then
                scaled = 0.98_dp
            end if

            buf(i) = real(scaled, c_float)
        end do
    end subroutine clipper_process

    ! Retrieve convergence counters (call after processing a test file).
    subroutine clipper_get_stats(max_iters, fail_count, total_substeps, total_iters) &
            bind(C, name="clipper_get_stats")
        integer(i32),       intent(out) :: max_iters, fail_count
        integer(c_int64_t), intent(out) :: total_substeps, total_iters

        max_iters      = max_iters_s
        fail_count     = fail_count_s
        total_substeps = total_substeps_s
        total_iters    = total_iters_s
    end subroutine clipper_get_stats

end module clipper_bench_mod
