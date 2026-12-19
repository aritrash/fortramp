module triode_bench_mod
    use, intrinsic :: iso_c_binding, only: c_float, c_int64_t
    use mna_core,      only: dp, i32, clear_system, stamp_current_source, solve_linear
    use resistor_mod,  only: resistor_t, resistor_init, resistor_stamp
    use capacitor_mod, only: CAP_BE, CAP_TRAP, capacitor_t, capacitor_init, &
                             capacitor_reset, capacitor_stamp, capacitor_commit
    use sidiode_mod,   only: sidiode_reset
    use ecc83_mod,     only: ecc83_t, ecc83_init, ecc83_reset, ecc83_stamp, &
                             ecc83_commit, ecc83_plate_current, ecc83_grid_current
    implicit none

    private
    public :: triode_init
    public :: triode_process
    public :: triode_get_stats
    public :: triode_get_dc

    ! Node indices (0 = ground)
    integer(i32), parameter :: N_IN    = 1_i32
    integer(i32), parameter :: N_G0    = 2_i32
    integer(i32), parameter :: N_G     = 3_i32
    integer(i32), parameter :: N_P     = 4_i32
    integer(i32), parameter :: N_K     = 5_i32
    integer(i32), parameter :: N_OUTC  = 6_i32
    integer(i32), parameter :: N_OUT   = 7_i32
    integer(i32), parameter :: N_NODES = 7_i32

    ! Schematic tuning parameters (tweak here to voice the stage)
    real(dp), parameter :: B_PLUS_V = 300.0_dp     ! Plate supply rail (V)
    real(dp), parameter :: R_P_VAL  = 100000.0_dp  ! Plate load resistor (Ohms)
    real(dp), parameter :: R_K_VAL  = 1500.0_dp    ! Cathode bias resistor (Ohms)
    real(dp), parameter :: C_K_UF   = 22.0_dp      ! Cathode bypass cap (uF; 0 = unbypassed)
    real(dp), parameter :: R_GS_VAL = 68000.0_dp   ! Grid stopper (Ohms)
    real(dp), parameter :: K_HEALTH = 1.0_dp       ! 12AX7 emission scalar

    ! Newton-Raphson solver controls
    integer(i32), parameter :: MAX_DC_ITERS = 100_i32
    integer(i32), parameter :: MAX_NR_ITERS = 40_i32
    real(dp),     parameter :: V_DC_TOL     = 1.0e-8_dp
    real(dp),     parameter :: V_NR_TOL     = 1.0e-7_dp
    real(dp),     parameter :: V_DIVERGE    = 1.0e6_dp

    ! Component instances (static storage, zero heap allocation)
    type(resistor_t),  save :: r_in, r_leak, r_gs, r_p, r_k, r_lp, r_load
    type(capacitor_t), save :: c_in, c_k, c_out, c_lp
    type(ecc83_t),     save :: v1

    ! Solver configuration and persistent state
    integer(i32),       save :: os_factor_s = 4_i32
    integer(i32),       save :: cap_mode_s  = CAP_TRAP
    real(dp),           save :: dt_sub_s    = 1.0_dp / (48000.0_dp * 4.0_dp)
    real(dp),           save :: drive_v_s   = 2.0_dp
    real(dp),           save :: out_trim_s  = 0.008_dp
    real(dp),           save :: v_in_prev_s = 0.0_dp
    real(dp),           save :: v_prev_sol(N_NODES) = 0.0_dp

    ! DC bias snapshot (SI units: V and A)
    real(dp),           save :: dc_vp_s = 0.0_dp
    real(dp),           save :: dc_vg_s = 0.0_dp
    real(dp),           save :: dc_vk_s = 0.0_dp
    real(dp),           save :: dc_ip_s = 0.0_dp
    real(dp),           save :: dc_ig_s = 0.0_dp

    ! Convergence diagnostics
    integer(i32),       save :: max_iters_s      = 0_i32
    integer(i32),       save :: fail_count_s     = 0_i32
    integer(c_int64_t), save :: total_substeps_s = 0_c_int64_t
    integer(c_int64_t), save :: total_iters_s    = 0_c_int64_t

contains

    ! Stamp all resistors plus DC Norton rail current (B+ / Rp into plate).
    subroutine stamp_static_parts(G, rhs, i_in)
        real(dp), intent(inout) :: G(N_NODES, N_NODES)
        real(dp), intent(inout) :: rhs(N_NODES)
        real(dp), intent(in)    :: i_in

        call resistor_stamp(r_in,   G, N_NODES)
        call resistor_stamp(r_leak, G, N_NODES)
        call resistor_stamp(r_gs,   G, N_NODES)
        call resistor_stamp(r_p,    G, N_NODES)
        call resistor_stamp(r_k,    G, N_NODES)
        call resistor_stamp(r_lp,   G, N_NODES)
        call resistor_stamp(r_load, G, N_NODES)

        call stamp_current_source(rhs, N_NODES, 0_i32, N_IN, i_in)
        call stamp_current_source(rhs, N_NODES, 0_i32, N_P,  B_PLUS_V * r_p%g)
    end subroutine stamp_static_parts

    ! Solve resting DC operating point (all capacitors open: dt = 0).
    ! Uses gentle direction-preserving damping so even cold-clipper Rk values settle.
    subroutine solve_dc_bias(v_dc, converged)
        real(dp), intent(out) :: v_dc(N_NODES)
        logical,  intent(out) :: converged

        real(dp)     :: G(N_NODES, N_NODES), rhs(N_NODES)
        real(dp)     :: v_guess(N_NODES), v_next(N_NODES)
        real(dp)     :: max_dv, dv, alpha
        integer(i32) :: iter, i, info
        logical      :: lim_v1, finite_ok

        ! Seed near the active region (avoids starting at Vpk = 0 cutoff)
        do i = 1_i32, N_NODES
            v_guess(i) = 0.0_dp
            v_dc(i)    = 0.0_dp
        end do
        v_guess(N_P) = 0.5_dp * B_PLUS_V
        v_guess(N_K) = 1.5_dp
        call sidiode_reset(v1%grid_diode, v_guess(N_G) - v_guess(N_K))

        converged = .false.

        do iter = 1_i32, MAX_DC_ITERS
            call clear_system(G, rhs, N_NODES)
            call stamp_static_parts(G, rhs, 0.0_dp)

            ! dt = 0.0 skips cgp, cgk, and cpk automatically
            call ecc83_stamp(v1, G, rhs, N_NODES, v_guess, 0.0_dp, cap_mode_s, lim_v1)

            call solve_linear(G, rhs, v_next, N_NODES, info)
            if (info /= 0_i32) exit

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

            ! Smooth step damping preserves Newton direction on large early moves
            alpha = 1.0_dp / (1.0_dp + max_dv / 15.0_dp)
            do i = 1_i32, N_NODES
                v_guess(i) = v_guess(i) + alpha * (v_next(i) - v_guess(i))
            end do

            if (max_dv <= V_DC_TOL .and. .not. lim_v1) then
                converged = .true.
                exit
            end if
        end do

        if (converged) then
            do i = 1_i32, N_NODES
                v_dc(i) = v_guess(i)
            end do
        end if
    end subroutine solve_dc_bias

    ! Initialize circuit parts, solve DC bias, and preload all capacitor states.
    !   drive_v  : Volts at full-scale +/-1.0 input (e.g. 2.0 V = warm crunch/lead)
    !   out_trim : Output scaling on V(N_OUT) (e.g. 0.008 maps +/-100 V -> +/-0.8)
    subroutine triode_init(fs_hz, os_factor, cap_mode, drive_v, out_trim) &
            bind(C, name="triode_init")
        real(dp),     value, intent(in) :: fs_hz, drive_v, out_trim
        integer(i32), value, intent(in) :: os_factor, cap_mode

        real(dp)     :: fs_safe, v_dc(N_NODES)
        integer(i32) :: i
        logical      :: dc_ok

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
            drive_v_s = 2.0_dp
        end if

        if (out_trim > 0.0_dp) then
            out_trim_s = out_trim
        else
            out_trim_s = 0.008_dp
        end if

        dt_sub_s = 1.0_dp / (fs_safe * real(os_factor_s, dp))

        ! Resistors (Ohms)
        call resistor_init(r_in,   N_IN,   0_i32,  10000.0_dp)
        call resistor_init(r_leak, N_G0,   0_i32,  1000000.0_dp)
        call resistor_init(r_gs,   N_G0,   N_G,    R_GS_VAL)
        call resistor_init(r_p,    N_P,    0_i32,  R_P_VAL)
        call resistor_init(r_k,    N_K,    0_i32,  R_K_VAL)
        call resistor_init(r_lp,   N_OUTC, N_OUT,  47000.0_dp)
        call resistor_init(r_load, N_OUT,  0_i32,  470000.0_dp)

        ! Capacitors (microfarads)
        call capacitor_init(c_in,  N_IN,  N_G0,  0.022_dp)
        call capacitor_init(c_k,   N_K,   0_i32, C_K_UF)
        call capacitor_init(c_out, N_P,   N_OUTC, 0.022_dp)
        call capacitor_init(c_lp,  N_OUT, 0_i32, 0.001_dp)

        ! 12AX7 / ECC83 triode section
        call ecc83_init(v1, N_P, N_G, N_K, K_HEALTH)

        ! Reset diagnostics
        max_iters_s      = 0_i32
        fail_count_s     = 0_i32
        total_substeps_s = 0_c_int64_t
        total_iters_s    = 0_c_int64_t
        v_in_prev_s      = 0.0_dp

        ! Find resting DC bias and preload every capacitor (no power-on thump)
        call solve_dc_bias(v_dc, dc_ok)
        if (.not. dc_ok) fail_count_s = fail_count_s + 1_i32

        call capacitor_reset(c_in,  v_dc(N_IN) - v_dc(N_G0))
        call capacitor_reset(c_k,   v_dc(N_K))
        call capacitor_reset(c_out, v_dc(N_P)  - v_dc(N_OUTC))
        call capacitor_reset(c_lp,  v_dc(N_OUT))
        call ecc83_reset(v1, v_dc, N_NODES)

        do i = 1_i32, N_NODES
            v_prev_sol(i) = v_dc(i)
        end do

        dc_vp_s = v_dc(N_P)
        dc_vg_s = v_dc(N_G)
        dc_vk_s = v_dc(N_K)
        dc_ip_s = ecc83_plate_current(v1, v_dc, N_NODES)
        dc_ig_s = ecc83_grid_current(v1, v_dc, N_NODES)
    end subroutine triode_init

    ! Solve one oversampled substep at input voltage v_in using Newton-Raphson.
    subroutine step_sub(v_in, v_out)
        real(dp), intent(in)  :: v_in
        real(dp), intent(out) :: v_out

        real(dp)     :: G(N_NODES, N_NODES), rhs(N_NODES)
        real(dp)     :: v_guess(N_NODES), v_next(N_NODES)
        real(dp)     :: i_in, max_dv, dv
        integer(i32) :: iter, iters_used, i, info
        logical      :: lim_v1, finite_ok, converged

        i_in = v_in * r_in%g

        do i = 1_i32, N_NODES
            v_guess(i) = v_prev_sol(i)
        end do

        converged  = .false.
        iters_used = MAX_NR_ITERS
        total_substeps_s = total_substeps_s + 1_c_int64_t

        do iter = 1_i32, MAX_NR_ITERS
            iters_used = iter
            call clear_system(G, rhs, N_NODES)
            call stamp_static_parts(G, rhs, i_in)

            call capacitor_stamp(c_in,  G, rhs, N_NODES, dt_sub_s, cap_mode_s)
            call capacitor_stamp(c_k,   G, rhs, N_NODES, dt_sub_s, cap_mode_s)
            call capacitor_stamp(c_out, G, rhs, N_NODES, dt_sub_s, cap_mode_s)
            call capacitor_stamp(c_lp,  G, rhs, N_NODES, dt_sub_s, cap_mode_s)

            call ecc83_stamp(v1, G, rhs, N_NODES, v_guess, dt_sub_s, cap_mode_s, lim_v1)

            call solve_linear(G, rhs, v_next, N_NODES, info)
            if (info /= 0_i32) exit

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

            if (max_dv <= V_NR_TOL .and. .not. lim_v1) then
                converged = .true.
                exit
            end if
        end do

        total_iters_s = total_iters_s + int(iters_used, c_int64_t)
        if (iters_used > max_iters_s) max_iters_s = iters_used

        if (converged) then
            call capacitor_commit(c_in,  v_guess, N_NODES, dt_sub_s, cap_mode_s)
            call capacitor_commit(c_k,   v_guess, N_NODES, dt_sub_s, cap_mode_s)
            call capacitor_commit(c_out, v_guess, N_NODES, dt_sub_s, cap_mode_s)
            call capacitor_commit(c_lp,  v_guess, N_NODES, dt_sub_s, cap_mode_s)
            call ecc83_commit(v1, v_guess, N_NODES, dt_sub_s, cap_mode_s)

            do i = 1_i32, N_NODES
                v_prev_sol(i) = v_guess(i)
            end do
        else
            ! Roll back ONLY the grid-diode NR anchor so cap i_prev states stay intact
            fail_count_s = fail_count_s + 1_i32
            call sidiode_reset(v1%grid_diode, v_prev_sol(N_G) - v_prev_sol(N_K))
        end if

        v_out = v_prev_sol(N_OUT)
    end subroutine step_sub

    ! Process an in-place mono float32 buffer of length n_samples.
    subroutine triode_process(buf, n_samples) bind(C, name="triode_process")
        integer(i32),  value, intent(in)    :: n_samples
        real(c_float),        intent(inout) :: buf(n_samples)

        integer(i32) :: i, k
        real(dp)     :: v_in_target, v_sub, frac, inv_os, v_sub_out, v_sum, scaled

        if (n_samples <= 0_i32) return
        inv_os = 1.0_dp / real(os_factor_s, dp)

        do i = 1_i32, n_samples
            v_in_target = real(buf(i), dp) * drive_v_s
            v_sum       = 0.0_dp

            ! Linearly upsample across os_factor substeps; boxcar average on output
            do k = 1_i32, os_factor_s
                frac  = real(k, dp) * inv_os
                v_sub = v_in_prev_s + (v_in_target - v_in_prev_s) * frac
                call step_sub(v_sub, v_sub_out)
                v_sum = v_sum + v_sub_out
            end do
            v_in_prev_s = v_in_target

            scaled = (v_sum * inv_os) * out_trim_s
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
    end subroutine triode_process

    ! Retrieve convergence counters.
    subroutine triode_get_stats(max_iters, fail_count, total_substeps, total_iters) &
            bind(C, name="triode_get_stats")
        integer(i32),       intent(out) :: max_iters, fail_count
        integer(c_int64_t), intent(out) :: total_substeps, total_iters

        max_iters      = max_iters_s
        fail_count     = fail_count_s
        total_substeps = total_substeps_s
        total_iters    = total_iters_s
    end subroutine triode_get_stats

    ! Retrieve solved DC operating point (Volts and Amps) for datasheet checks.
    subroutine triode_get_dc(vp, vg, vk, ip, ig) bind(C, name="triode_get_dc")
        real(dp), intent(out) :: vp, vg, vk, ip, ig

        vp = dc_vp_s
        vg = dc_vg_s
        vk = dc_vk_s
        ip = dc_ip_s
        ig = dc_ig_s
    end subroutine triode_get_dc

end module triode_bench_mod
