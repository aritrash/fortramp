module preamp_mod
    use, intrinsic :: iso_c_binding, only: c_float, c_int64_t
    use mna_core,      only: dp, i32, clear_system, stamp_current_source, solve_linear
    use resistor_mod,  only: resistor_t, resistor_init, resistor_set_value, resistor_stamp
    use capacitor_mod, only: CAP_BE, CAP_TRAP, capacitor_t, capacitor_init, &
                             capacitor_reset, capacitor_stamp, capacitor_commit
    use sidiode_mod,   only: SI_1N4148, sidiode_t, sidiode_init, &
                             sidiode_reset, sidiode_stamp
    use lediode_mod,   only: LED_RED, lediode_t, lediode_init, &
                             lediode_reset, lediode_stamp
    use zendiode_mod,  only: zendiode_t, zendiode_init, zendiode_reset, zendiode_stamp
    use ecc83_mod,     only: ecc83_t, ecc83_init, ecc83_reset, ecc83_stamp, &
                             ecc83_commit, ecc83_plate_current, ecc83_grid_current
    implicit none

    private
    public :: preamp_init
    public :: preamp_set_voicing
    public :: preamp_process
    public :: preamp_get_stats
    public :: preamp_get_dc

    ! Supply rails (Volts)
    real(dp), parameter :: B_PLUS_V1 = 300.0_dp
    real(dp), parameter :: B_PLUS_V2 = 340.0_dp

    ! Block 1 (V1A tight input stage) node indices
    integer(i32), parameter :: A_IN  = 1_i32
    integer(i32), parameter :: A_G0  = 2_i32
    integer(i32), parameter :: A_G   = 3_i32
    integer(i32), parameter :: A_P   = 4_i32
    integer(i32), parameter :: A_K   = 5_i32
    integer(i32), parameter :: A_OUT = 6_i32
    integer(i32), parameter :: NA    = 6_i32

    ! Block 2 (V1B cold clipper + custom LED/Zener/Si flair) node indices
    integer(i32), parameter :: B_IN    = 1_i32
    integer(i32), parameter :: B_G     = 2_i32
    integer(i32), parameter :: B_P     = 3_i32
    integer(i32), parameter :: B_K     = 4_i32
    integer(i32), parameter :: B_OUT   = 5_i32
    integer(i32), parameter :: B_FLAIR = 6_i32
    integer(i32), parameter :: B_FMID  = 7_i32
    integer(i32), parameter :: NB      = 7_i32

    ! Block 3 (V2A + DC-coupled V2B cathode follower + FMV tone stack) node indices
    integer(i32), parameter :: C_IN   = 1_i32
    integer(i32), parameter :: C_G0   = 2_i32   ! Junction of c_c_in, r_c_leak, and r_c_gs
    integer(i32), parameter :: C_G1   = 3_i32   ! V2A control grid
    integer(i32), parameter :: C_P1   = 4_i32   ! V2A plate & V2B control grid (DC-coupled)
    integer(i32), parameter :: C_K1   = 5_i32   ! V2A cathode
    integer(i32), parameter :: C_K2   = 6_i32   ! V2B cathode -> FMV input
    integer(i32), parameter :: C_P2   = 7_i32   ! V2B plate via stiff 100 Ohm supply feed
    integer(i32), parameter :: TS_S   = 8_i32   ! Bottom of slope resistor
    integer(i32), parameter :: TS_T   = 9_i32   ! Top of Treble pot
    integer(i32), parameter :: TS_B   = 10_i32  ! Bottom of Treble / top of Bass pot
    integer(i32), parameter :: TS_M   = 11_i32  ! Junction of Mid cap, Bass, and Mid pot
    integer(i32), parameter :: TS_OUT = 12_i32  ! Treble wiper (preamp output)
    integer(i32), parameter :: NC     = 12_i32

    ! Solver limits
    integer(i32), parameter :: MAX_DC_ITERS = 150_i32
    integer(i32), parameter :: MAX_NR_ITERS = 50_i32
    real(dp),     parameter :: V_DC_TOL     = 1.0e-8_dp
    real(dp),     parameter :: V_NR_TOL     = 1.0e-6_dp
    real(dp),     parameter :: V_DIVERGE    = 1.0e6_dp

    ! Scales FMV output (~+/-30 V peak) cleanly into the caller's out_trim range
    real(dp),     parameter :: FMV_NORM     = 0.28_dp

    ! --- Block 1 parts ---
    type(resistor_t),  save :: r_a_in, r_a_leak, r_a_gs, r_a_p, r_a_k, r_a_load
    type(capacitor_t), save :: c_a_in, c_a_k, c_a_out
    type(ecc83_t),     save :: v1a

    ! --- Block 2 parts ---
    type(resistor_t),  save :: r_b_in, r_b_gs, r_b_p, r_b_k, r_b_load, r_b_flair, r_b_fmid
    type(capacitor_t), save :: c_b_out
    type(sidiode_t),   save :: d_b_si
    type(lediode_t),   save :: d_b_led
    type(zendiode_t),  save :: d_b_zen
    type(ecc83_t),     save :: v1b

    ! --- Block 3 parts ---
    type(resistor_t),  save :: r_c_in, r_c_leak, r_c_gs, r_c_p1, r_c_k1, r_c_p2, r_c_k2
    type(resistor_t),  save :: r_ts_slope, r_ts_ttop, r_ts_tbot, r_ts_bass, r_ts_mid, r_ts_load
    type(capacitor_t), save :: c_c_in, c_c_k1, c_ts_t, c_ts_b, c_ts_m
    type(ecc83_t),     save :: v2a, v2b

    ! Solver state & voicing knobs
    integer(i32), save :: os_factor_s = 4_i32
    integer(i32), save :: cap_mode_s  = CAP_TRAP
    real(dp),     save :: fs_hz_s     = 48000.0_dp
    real(dp),     save :: dt_sub_s    = 1.0_dp / (48000.0_dp * 4.0_dp)
    real(dp),     save :: drive_v_s   = 3.0_dp
    real(dp),     save :: gain_s      = 0.75_dp
    real(dp),     save :: out_trim_s  = 0.045_dp
    real(dp),     save :: v_in_prev_s = 0.0_dp

    ! Post-preamp 1-pole ~7.5 kHz anti-fizz LPF state (leaves presence open for cab IR)
    real(dp), save :: fizz_a_s  = 0.495_dp
    real(dp), save :: fizz_y1_s = 0.0_dp

    ! Last converged node vectors per block
    real(dp), save :: va_prev(NA) = 0.0_dp
    real(dp), save :: vb_prev(NB) = 0.0_dp
    real(dp), save :: vc_prev(NC) = 0.0_dp

    ! DC operating-point snapshot (V and A)
    real(dp), save :: dc_v1a_vp_s = 0.0_dp
    real(dp), save :: dc_v1b_vp_s = 0.0_dp
    real(dp), save :: dc_v2a_vp_s = 0.0_dp
    real(dp), save :: dc_v2b_vk_s = 0.0_dp
    real(dp), save :: dc_v2b_ig_s = 0.0_dp

    ! Convergence stats across all 3 blocks
    integer(i32),       save :: max_iters_s      = 0_i32
    integer(i32),       save :: fail_count_s     = 0_i32
    integer(c_int64_t), save :: total_substeps_s = 0_c_int64_t
    integer(c_int64_t), save :: total_iters_s    = 0_c_int64_t

contains

    ! Clamp x into [lo, hi]; NaN falls back to def_val.
    function clamp_val(x, lo, hi, def_val) result(y)
        real(dp), intent(in) :: x, lo, hi, def_val
        real(dp) :: y

        if (x >= lo .and. x <= hi) then
            y = x
        else if (x < lo) then
            y = lo
        else if (x > hi) then
            y = hi
        else
            y = def_val
        end if
    end function clamp_val

    ! Realign Block 2 nonlinear diode NR anchors to a reference node vector.
    subroutine reset_b2_diodes(v_ref)
        real(dp), intent(in) :: v_ref(NB)

        call sidiode_reset(v1b%grid_diode, v_ref(B_G) - v_ref(B_K))
        call sidiode_reset(d_b_si,  -v_ref(B_FLAIR))
        call lediode_reset(d_b_led, v_ref(B_FLAIR) - v_ref(B_FMID))
        call zendiode_reset(d_b_zen, -v_ref(B_FMID))
    end subroutine reset_b2_diodes

    ! Solve resting DC operating points across Block 1, Block 2, and Block 3.
    subroutine solve_all_dc()
        real(dp)     :: G_a(NA, NA), rhs_a(NA), va(NA), vn_a(NA)
        real(dp)     :: G_b(NB, NB), rhs_b(NB), vb(NB), vn_b(NB)
        real(dp)     :: G_c(NC, NC), rhs_c(NC), vc(NC), vn_c(NC)
        real(dp)     :: max_dv, dv, alpha
        integer(i32) :: iter, i, info
        logical      :: lim1, lim2, lim3, lim4, any_lim, ok, finite_ok

        ! --- Block 1 DC ---
        va = 0.0_dp
        va(A_P) = 0.65_dp * B_PLUS_V1
        va(A_K) = 1.6_dp
        call sidiode_reset(v1a%grid_diode, va(A_G) - va(A_K))
        ok = .false.
        do iter = 1_i32, MAX_DC_ITERS
            call clear_system(G_a, rhs_a, NA)
            call resistor_stamp(r_a_in,   G_a, NA)
            call resistor_stamp(r_a_leak, G_a, NA)
            call resistor_stamp(r_a_gs,   G_a, NA)
            call resistor_stamp(r_a_p,    G_a, NA)
            call resistor_stamp(r_a_k,    G_a, NA)
            call resistor_stamp(r_a_load, G_a, NA)
            call stamp_current_source(rhs_a, NA, 0_i32, A_P, B_PLUS_V1 * r_a_p%g)
            call ecc83_stamp(v1a, G_a, rhs_a, NA, va, 0.0_dp, cap_mode_s, lim1)
            call solve_linear(G_a, rhs_a, vn_a, NA, info)
            if (info /= 0_i32) exit
            finite_ok = .true.
            max_dv = 0.0_dp
            do i = 1_i32, NA
                if (.not. (abs(vn_a(i)) < V_DIVERGE)) then
                    finite_ok = .false.
                    exit
                end if
                dv = abs(vn_a(i) - va(i))
                if (dv > max_dv) max_dv = dv
            end do
            if (.not. finite_ok) exit
            alpha = 1.0_dp / (1.0_dp + max_dv / 15.0_dp)
            do i = 1_i32, NA
                va(i) = va(i) + alpha * (vn_a(i) - va(i))
            end do
            if (max_dv <= V_DC_TOL .and. .not. lim1) then
                ok = .true.
                exit
            end if
        end do
        if (.not. ok) fail_count_s = fail_count_s + 1_i32
        call capacitor_reset(c_a_in,  va(A_IN) - va(A_G0))
        call capacitor_reset(c_a_k,   va(A_K))
        call capacitor_reset(c_a_out, va(A_P)  - va(A_OUT))
        call ecc83_reset(v1a, va, NA)
        va_prev = va
        dc_v1a_vp_s = va(A_P)

        ! --- Block 2 DC ---
        vb = 0.0_dp
        vb(B_P) = 0.90_dp * B_PLUS_V1
        vb(B_K) = 3.5_dp
        call reset_b2_diodes(vb)
        ok = .false.
        do iter = 1_i32, MAX_DC_ITERS
            call clear_system(G_b, rhs_b, NB)
            call resistor_stamp(r_b_in,    G_b, NB)
            call resistor_stamp(r_b_gs,    G_b, NB)
            call resistor_stamp(r_b_p,     G_b, NB)
            call resistor_stamp(r_b_k,     G_b, NB)
            call resistor_stamp(r_b_load,  G_b, NB)
            call resistor_stamp(r_b_flair, G_b, NB)
            call resistor_stamp(r_b_fmid,  G_b, NB)
            call stamp_current_source(rhs_b, NB, 0_i32, B_P, B_PLUS_V1 * r_b_p%g)
            call ecc83_stamp(v1b, G_b, rhs_b, NB, vb, 0.0_dp, cap_mode_s, lim1)
            call sidiode_stamp(d_b_si,  G_b, rhs_b, NB, vb, lim2)
            call lediode_stamp(d_b_led, G_b, rhs_b, NB, vb, lim3)
            call zendiode_stamp(d_b_zen, G_b, rhs_b, NB, vb, lim4)
            any_lim = lim1 .or. lim2 .or. lim3 .or. lim4
            call solve_linear(G_b, rhs_b, vn_b, NB, info)
            if (info /= 0_i32) exit
            finite_ok = .true.
            max_dv = 0.0_dp
            do i = 1_i32, NB
                if (.not. (abs(vn_b(i)) < V_DIVERGE)) then
                    finite_ok = .false.
                    exit
                end if
                dv = abs(vn_b(i) - vb(i))
                if (dv > max_dv) max_dv = dv
            end do
            if (.not. finite_ok) exit
            alpha = 1.0_dp / (1.0_dp + max_dv / 15.0_dp)
            do i = 1_i32, NB
                vb(i) = vb(i) + alpha * (vn_b(i) - vb(i))
            end do
            if (max_dv <= V_DC_TOL .and. .not. any_lim) then
                ok = .true.
                exit
            end if
        end do
        if (.not. ok) fail_count_s = fail_count_s + 1_i32
        call capacitor_reset(c_b_out, vb(B_P) - vb(B_OUT))
        call ecc83_reset(v1b, vb, NB)
        call reset_b2_diodes(vb)
        vb_prev = vb
        dc_v1b_vp_s = vb(B_P)

        ! --- Block 3 DC (V2A + DC-coupled V2B cathode follower + FMV tone stack) ---
        vc = 0.0_dp
        vc(C_P1) = 235.0_dp
        vc(C_K1) = 2.0_dp
        vc(C_K2) = 235.0_dp
        vc(C_P2) = B_PLUS_V2 - 0.2_dp
        vc(TS_S) = 235.0_dp
        call sidiode_reset(v2a%grid_diode, vc(C_G1) - vc(C_K1))
        call sidiode_reset(v2b%grid_diode, vc(C_P1) - vc(C_K2))
        ok = .false.
        do iter = 1_i32, MAX_DC_ITERS
            call clear_system(G_c, rhs_c, NC)
            call resistor_stamp(r_c_in,     G_c, NC)
            call resistor_stamp(r_c_leak,   G_c, NC)
            call resistor_stamp(r_c_gs,     G_c, NC)
            call resistor_stamp(r_c_p1,     G_c, NC)
            call resistor_stamp(r_c_k1,     G_c, NC)
            call resistor_stamp(r_c_p2,     G_c, NC)
            call resistor_stamp(r_c_k2,     G_c, NC)
            call resistor_stamp(r_ts_slope, G_c, NC)
            call resistor_stamp(r_ts_ttop,  G_c, NC)
            call resistor_stamp(r_ts_tbot,  G_c, NC)
            call resistor_stamp(r_ts_bass,  G_c, NC)
            call resistor_stamp(r_ts_mid,   G_c, NC)
            call resistor_stamp(r_ts_load,  G_c, NC)
            call stamp_current_source(rhs_c, NC, 0_i32, C_P1, B_PLUS_V2 * r_c_p1%g)
            call stamp_current_source(rhs_c, NC, 0_i32, C_P2, B_PLUS_V2 * r_c_p2%g)
            call ecc83_stamp(v2a, G_c, rhs_c, NC, vc, 0.0_dp, cap_mode_s, lim1)
            call ecc83_stamp(v2b, G_c, rhs_c, NC, vc, 0.0_dp, cap_mode_s, lim2)
            any_lim = lim1 .or. lim2
            call solve_linear(G_c, rhs_c, vn_c, NC, info)
            if (info /= 0_i32) exit
            finite_ok = .true.
            max_dv = 0.0_dp
            do i = 1_i32, NC
                if (.not. (abs(vn_c(i)) < V_DIVERGE)) then
                    finite_ok = .false.
                    exit
                end if
                dv = abs(vn_c(i) - vc(i))
                if (dv > max_dv) max_dv = dv
            end do
            if (.not. finite_ok) exit
            alpha = 1.0_dp / (1.0_dp + max_dv / 15.0_dp)
            do i = 1_i32, NC
                vc(i) = vc(i) + alpha * (vn_c(i) - vc(i))
            end do
            if (max_dv <= V_DC_TOL .and. .not. any_lim) then
                ok = .true.
                exit
            end if
        end do
        if (.not. ok) fail_count_s = fail_count_s + 1_i32
        call capacitor_reset(c_c_in, vc(C_IN) - vc(C_G0))
        call capacitor_reset(c_c_k1, vc(C_K1))
        call capacitor_reset(c_ts_t, vc(C_K2) - vc(TS_T))
        call capacitor_reset(c_ts_b, vc(TS_S) - vc(TS_B))
        call capacitor_reset(c_ts_m, vc(TS_S) - vc(TS_M))
        call ecc83_reset(v2a, vc, NC)
        call ecc83_reset(v2b, vc, NC)
        vc_prev = vc
        dc_v2a_vp_s = vc(C_P1)
        dc_v2b_vk_s = vc(C_K2)
        dc_v2b_ig_s = ecc83_grid_current(v2b, vc, NC)
    end subroutine solve_all_dc

    ! Initialize preamp parts, default voicing knobs, and resting DC bias.
    subroutine preamp_init(fs_hz, os_factor, cap_mode, drive_v, out_trim) &
            bind(C, name="preamp_init")
        real(dp),     value, intent(in) :: fs_hz, drive_v, out_trim
        integer(i32), value, intent(in) :: os_factor, cap_mode

        real(dp) :: omega_fizz

        fs_hz_s     = clamp_val(fs_hz, 8000.0_dp, 384000.0_dp, 48000.0_dp)
        drive_v_s   = clamp_val(drive_v, 0.05_dp, 50.0_dp, 3.0_dp)
        out_trim_s  = clamp_val(out_trim, 1.0e-5_dp, 10.0_dp, 0.045_dp)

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

        dt_sub_s = 1.0_dp / (fs_hz_s * real(os_factor_s, dp))

        ! Gentle 1-pole ~7.5 kHz anti-fizz LPF (preserves pick bite & upper harmonics)
        omega_fizz = 6.283185307179586_dp * 7500.0_dp / fs_hz_s
        fizz_a_s   = omega_fizz / (1.0_dp + omega_fizz)
        fizz_y1_s  = 0.0_dp

        ! Block 1: V1A tight input gain stage (~150 Hz interstage HPF)
        call resistor_init(r_a_in,   A_IN,  0_i32,  10000.0_dp)
        call resistor_init(r_a_leak, A_G0,  0_i32,  1000000.0_dp)
        call resistor_init(r_a_gs,   A_G0,  A_G,    68000.0_dp)
        call resistor_init(r_a_p,    A_P,   0_i32,  100000.0_dp)
        call resistor_init(r_a_k,    A_K,   0_i32,  1800.0_dp)
        call resistor_init(r_a_load, A_OUT, 0_i32,  470000.0_dp)
        call capacitor_init(c_a_in,  A_IN,  A_G0,   0.022_dp)
        call capacitor_init(c_a_k,   A_K,   0_i32,  0.68_dp)
        call capacitor_init(c_a_out, A_P,   A_OUT,  0.0022_dp)
        call ecc83_init(v1a, A_P, A_G, A_K, 1.0_dp)

        ! Block 2: V1B cold clipper + custom LED/Zener/Si asymmetric voicing clamp
        call resistor_init(r_b_in,    B_IN,    0_i32,  10000.0_dp)
        call resistor_init(r_b_gs,    B_IN,    B_G,    470000.0_dp)
        call resistor_init(r_b_p,     B_P,     0_i32,  100000.0_dp)
        call resistor_init(r_b_k,     B_K,     0_i32,  39000.0_dp)
        call resistor_init(r_b_load,  B_OUT,   0_i32,  470000.0_dp)
        call resistor_init(r_b_flair, B_OUT,   B_FLAIR, 18000.0_dp)
        call resistor_init(r_b_fmid,  B_FMID,  0_i32,  1000000.0_dp)
        call capacitor_init(c_b_out,  B_P,     B_OUT,  0.0033_dp)
        call sidiode_init(d_b_si,     0_i32,   B_FLAIR, SI_1N4148)
        call lediode_init(d_b_led,    B_FLAIR, B_FMID,  LED_RED)
        call zendiode_init(d_b_zen,   0_i32,   B_FMID,  6.8_dp)
        call ecc83_init(v1b, B_P, B_G, B_K, 1.0_dp)

        ! Block 3: V2A (with series C_G0 grid stopper) + V2B CF + FMV tone stack
        call resistor_init(r_c_in,     C_IN,   0_i32,  10000.0_dp)
        call resistor_init(r_c_leak,   C_G0,   0_i32,  1000000.0_dp)
        call resistor_init(r_c_gs,     C_G0,   C_G1,   68000.0_dp)
        call resistor_init(r_c_p1,     C_P1,   0_i32,  100000.0_dp)
        call resistor_init(r_c_k1,     C_K1,   0_i32,  1800.0_dp)
        call resistor_init(r_c_p2,     C_P2,   0_i32,  100.0_dp)
        call resistor_init(r_c_k2,     C_K2,   0_i32,  100000.0_dp)
        call resistor_init(r_ts_slope, C_K2,   TS_S,   33000.0_dp)
        call resistor_init(r_ts_ttop,  TS_T,   TS_OUT, 100000.0_dp)
        call resistor_init(r_ts_tbot,  TS_OUT, TS_B,   150000.0_dp)
        call resistor_init(r_ts_bass,  TS_B,   TS_M,   268000.0_dp)
        call resistor_init(r_ts_mid,   TS_M,   0_i32,  6000.0_dp)
        call resistor_init(r_ts_load,  TS_OUT, 0_i32,  1000000.0_dp)
        call capacitor_init(c_c_in,    C_IN,   C_G0,   0.0047_dp)
        call capacitor_init(c_c_k1,    C_K1,   0_i32,  0.68_dp)
        call capacitor_init(c_ts_t,    C_K2,   TS_T,   0.00047_dp)
        call capacitor_init(c_ts_b,    TS_S,   TS_B,   0.022_dp)
        call capacitor_init(c_ts_m,    TS_S,   TS_M,   0.022_dp)
        call ecc83_init(v2a, C_P1, C_G1, C_K1, 1.0_dp)
        call ecc83_init(v2b, C_P2, C_P1, C_K2, 1.0_dp)

        call preamp_set_voicing(0.75_dp, 0.55_dp, 0.45_dp, 0.65_dp, 39000.0_dp, 18000.0_dp)
    end subroutine preamp_init

    ! Set live voicing controls (audio-taper law applied to Bass and Mid pots).
    subroutine preamp_set_voicing(gain, bass, mid, treb, cold_rk, flair_r) &
            bind(C, name="preamp_set_voicing")
        real(dp), value, intent(in) :: gain, bass, mid, treb, cold_rk, flair_r

        real(dp) :: b_val, m_val, t_val, b_log, m_log, rk_val, fl_val

        gain_s = clamp_val(gain, 0.0_dp, 2.0_dp, 0.75_dp)
        b_val  = clamp_val(bass, 0.0_dp, 1.0_dp, 0.55_dp)
        m_val  = clamp_val(mid,  0.0_dp, 1.0_dp, 0.45_dp)
        t_val  = clamp_val(treb, 0.0_dp, 1.0_dp, 0.65_dp)
        rk_val = clamp_val(cold_rk, 1000.0_dp, 100000.0_dp, 39000.0_dp)
        fl_val = clamp_val(flair_r, 1000.0_dp, 1.0e7_dp, 18000.0_dp)

        ! Audio/log taper emulation so 0.5 sits around ~15-25% of pot resistance
        b_log = b_val ** 2.2_dp
        m_log = m_val ** 1.8_dp

        call resistor_set_value(r_b_k,     rk_val)
        call resistor_set_value(r_b_flair, fl_val)
        call resistor_set_value(r_ts_bass, max(1000.0_dp, b_log * 1000000.0_dp))
        call resistor_set_value(r_ts_mid,  max(100.0_dp,  m_log * 25000.0_dp))
        call resistor_set_value(r_ts_ttop, max(100.0_dp,  (1.0_dp - t_val) * 250000.0_dp))
        call resistor_set_value(r_ts_tbot, max(100.0_dp,  t_val * 250000.0_dp))

        v_in_prev_s      = 0.0_dp
        fizz_y1_s        = 0.0_dp
        max_iters_s      = 0_i32
        fail_count_s     = 0_i32
        total_substeps_s = 0_c_int64_t
        total_iters_s    = 0_c_int64_t

        call solve_all_dc()
    end subroutine preamp_set_voicing

    ! Solve one substep of Block 1 (V1A).
    subroutine step_b1(v_in, v_out)
        real(dp), intent(in)  :: v_in
        real(dp), intent(out) :: v_out

        real(dp)     :: G(NA, NA), rhs(NA), vg(NA), vn(NA)
        real(dp)     :: i_in, max_dv, dv
        integer(i32) :: iter, iters_used, i, info
        logical      :: lim1, ok, fin

        i_in = v_in * r_a_in%g
        vg   = va_prev
        ok   = .false.
        iters_used = MAX_NR_ITERS
        total_substeps_s = total_substeps_s + 1_c_int64_t

        do iter = 1_i32, MAX_NR_ITERS
            iters_used = iter
            call clear_system(G, rhs, NA)
            call resistor_stamp(r_a_in,   G, NA)
            call resistor_stamp(r_a_leak, G, NA)
            call resistor_stamp(r_a_gs,   G, NA)
            call resistor_stamp(r_a_p,    G, NA)
            call resistor_stamp(r_a_k,    G, NA)
            call resistor_stamp(r_a_load, G, NA)
            call stamp_current_source(rhs, NA, 0_i32, A_IN, i_in)
            call stamp_current_source(rhs, NA, 0_i32, A_P,  B_PLUS_V1 * r_a_p%g)
            call capacitor_stamp(c_a_in,  G, rhs, NA, dt_sub_s, cap_mode_s)
            call capacitor_stamp(c_a_k,   G, rhs, NA, dt_sub_s, cap_mode_s)
            call capacitor_stamp(c_a_out, G, rhs, NA, dt_sub_s, cap_mode_s)
            call ecc83_stamp(v1a, G, rhs, NA, vg, dt_sub_s, cap_mode_s, lim1)

            call solve_linear(G, rhs, vn, NA, info)
            if (info /= 0_i32) exit
            fin = .true.
            max_dv = 0.0_dp
            do i = 1_i32, NA
                if (.not. (abs(vn(i)) < V_DIVERGE)) then
                    fin = .false.
                    exit
                end if
                dv = abs(vn(i) - vg(i))
                if (dv > max_dv) max_dv = dv
            end do
            if (.not. fin) exit
            vg = vn
            if (max_dv <= V_NR_TOL .and. .not. lim1) then
                ok = .true.
                exit
            end if
        end do

        total_iters_s = total_iters_s + int(iters_used, c_int64_t)
        if (iters_used > max_iters_s) max_iters_s = iters_used

        if (ok) then
            call capacitor_commit(c_a_in,  vg, NA, dt_sub_s, cap_mode_s)
            call capacitor_commit(c_a_k,   vg, NA, dt_sub_s, cap_mode_s)
            call capacitor_commit(c_a_out, vg, NA, dt_sub_s, cap_mode_s)
            call ecc83_commit(v1a, vg, NA, dt_sub_s, cap_mode_s)
            va_prev = vg
        else
            fail_count_s = fail_count_s + 1_i32
            call sidiode_reset(v1a%grid_diode, va_prev(A_G) - va_prev(A_K))
        end if

        v_out = va_prev(A_OUT)
    end subroutine step_b1

    ! Solve one substep of Block 2 (V1B cold clipper + LED/Zener/Si flair clamp).
    subroutine step_b2(v_in, v_out)
        real(dp), intent(in)  :: v_in
        real(dp), intent(out) :: v_out

        real(dp)     :: G(NB, NB), rhs(NB), vg(NB), vn(NB)
        real(dp)     :: i_in, max_dv, dv
        integer(i32) :: iter, iters_used, i, info
        logical      :: lim1, lim2, lim3, lim4, any_lim, ok, fin

        i_in = v_in * r_b_in%g
        vg   = vb_prev
        ok   = .false.
        iters_used = MAX_NR_ITERS
        total_substeps_s = total_substeps_s + 1_c_int64_t

        do iter = 1_i32, MAX_NR_ITERS
            iters_used = iter
            call clear_system(G, rhs, NB)
            call resistor_stamp(r_b_in,    G, NB)
            call resistor_stamp(r_b_gs,    G, NB)
            call resistor_stamp(r_b_p,     G, NB)
            call resistor_stamp(r_b_k,     G, NB)
            call resistor_stamp(r_b_load,  G, NB)
            call resistor_stamp(r_b_flair, G, NB)
            call resistor_stamp(r_b_fmid,  G, NB)
            call stamp_current_source(rhs, NB, 0_i32, B_IN, i_in)
            call stamp_current_source(rhs, NB, 0_i32, B_P,  B_PLUS_V1 * r_b_p%g)
            call capacitor_stamp(c_b_out, G, rhs, NB, dt_sub_s, cap_mode_s)
            call ecc83_stamp(v1b, G, rhs, NB, vg, dt_sub_s, cap_mode_s, lim1)
            call sidiode_stamp(d_b_si,   G, rhs, NB, vg, lim2)
            call lediode_stamp(d_b_led,  G, rhs, NB, vg, lim3)
            call zendiode_stamp(d_b_zen, G, rhs, NB, vg, lim4)
            any_lim = lim1 .or. lim2 .or. lim3 .or. lim4

            call solve_linear(G, rhs, vn, NB, info)
            if (info /= 0_i32) exit
            fin = .true.
            max_dv = 0.0_dp
            do i = 1_i32, NB
                if (.not. (abs(vn(i)) < V_DIVERGE)) then
                    fin = .false.
                    exit
                end if
                dv = abs(vn(i) - vg(i))
                if (dv > max_dv) max_dv = dv
            end do
            if (.not. fin) exit
            vg = vn
            if (max_dv <= V_NR_TOL .and. .not. any_lim) then
                ok = .true.
                exit
            end if
        end do

        total_iters_s = total_iters_s + int(iters_used, c_int64_t)
        if (iters_used > max_iters_s) max_iters_s = iters_used

        if (ok) then
            call capacitor_commit(c_b_out, vg, NB, dt_sub_s, cap_mode_s)
            call ecc83_commit(v1b, vg, NB, dt_sub_s, cap_mode_s)
            vb_prev = vg
        else
            fail_count_s = fail_count_s + 1_i32
            call reset_b2_diodes(vb_prev)
        end if

        v_out = vb_prev(B_OUT)
    end subroutine step_b2

    ! Solve one substep of Block 3 (V2A + DC-coupled V2B CF + FMV tone stack).
    subroutine step_b3(v_in, v_out)
        real(dp), intent(in)  :: v_in
        real(dp), intent(out) :: v_out

        real(dp)     :: G(NC, NC), rhs(NC), vg(NC), vn(NC)
        real(dp)     :: i_in, max_dv, dv
        integer(i32) :: iter, iters_used, i, info
        logical      :: lim1, lim2, any_lim, ok, fin

        i_in = v_in * r_c_in%g
        vg   = vc_prev
        ok   = .false.
        iters_used = MAX_NR_ITERS
        total_substeps_s = total_substeps_s + 1_c_int64_t

        do iter = 1_i32, MAX_NR_ITERS
            iters_used = iter
            call clear_system(G, rhs, NC)
            call resistor_stamp(r_c_in,     G, NC)
            call resistor_stamp(r_c_leak,   G, NC)
            call resistor_stamp(r_c_gs,     G, NC)
            call resistor_stamp(r_c_p1,     G, NC)
            call resistor_stamp(r_c_k1,     G, NC)
            call resistor_stamp(r_c_p2,     G, NC)
            call resistor_stamp(r_c_k2,     G, NC)
            call resistor_stamp(r_ts_slope, G, NC)
            call resistor_stamp(r_ts_ttop,  G, NC)
            call resistor_stamp(r_ts_tbot,  G, NC)
            call resistor_stamp(r_ts_bass,  G, NC)
            call resistor_stamp(r_ts_mid,   G, NC)
            call resistor_stamp(r_ts_load,  G, NC)
            call stamp_current_source(rhs, NC, 0_i32, C_IN, i_in)
            call stamp_current_source(rhs, NC, 0_i32, C_P1, B_PLUS_V2 * r_c_p1%g)
            call stamp_current_source(rhs, NC, 0_i32, C_P2, B_PLUS_V2 * r_c_p2%g)
            call capacitor_stamp(c_c_in, G, rhs, NC, dt_sub_s, cap_mode_s)
            call capacitor_stamp(c_c_k1, G, rhs, NC, dt_sub_s, cap_mode_s)
            call capacitor_stamp(c_ts_t, G, rhs, NC, dt_sub_s, cap_mode_s)
            call capacitor_stamp(c_ts_b, G, rhs, NC, dt_sub_s, cap_mode_s)
            call capacitor_stamp(c_ts_m, G, rhs, NC, dt_sub_s, cap_mode_s)
            call ecc83_stamp(v2a, G, rhs, NC, vg, dt_sub_s, cap_mode_s, lim1)
            call ecc83_stamp(v2b, G, rhs, NC, vg, dt_sub_s, cap_mode_s, lim2)
            any_lim = lim1 .or. lim2

            call solve_linear(G, rhs, vn, NC, info)
            if (info /= 0_i32) exit
            fin = .true.
            max_dv = 0.0_dp
            do i = 1_i32, NC
                if (.not. (abs(vn(i)) < V_DIVERGE)) then
                    fin = .false.
                    exit
                end if
                dv = abs(vn(i) - vg(i))
                if (dv > max_dv) max_dv = dv
            end do
            if (.not. fin) exit
            vg = vn
            if (max_dv <= V_NR_TOL .and. .not. any_lim) then
                ok = .true.
                exit
            end if
        end do

        total_iters_s = total_iters_s + int(iters_used, c_int64_t)
        if (iters_used > max_iters_s) max_iters_s = iters_used

        if (ok) then
            call capacitor_commit(c_c_in, vg, NC, dt_sub_s, cap_mode_s)
            call capacitor_commit(c_c_k1, vg, NC, dt_sub_s, cap_mode_s)
            call capacitor_commit(c_ts_t, vg, NC, dt_sub_s, cap_mode_s)
            call capacitor_commit(c_ts_b, vg, NC, dt_sub_s, cap_mode_s)
            call capacitor_commit(c_ts_m, vg, NC, dt_sub_s, cap_mode_s)
            call ecc83_commit(v2a, vg, NC, dt_sub_s, cap_mode_s)
            call ecc83_commit(v2b, vg, NC, dt_sub_s, cap_mode_s)
            vc_prev = vg
        else
            fail_count_s = fail_count_s + 1_i32
            call sidiode_reset(v2a%grid_diode, vc_prev(C_G1) - vc_prev(C_K1))
            call sidiode_reset(v2b%grid_diode, vc_prev(C_P1) - vc_prev(C_K2))
        end if

        v_out = vc_prev(TS_OUT)
    end subroutine step_b3

    ! Process an in-place mono float32 buffer of length n_samples.
    subroutine preamp_process(buf, n_samples) bind(C, name="preamp_process")
        integer(i32),  value, intent(in)    :: n_samples
        real(c_float),        intent(inout) :: buf(n_samples)

        integer(i32) :: i, k
        real(dp)     :: v_in_target, v_sub, frac, inv_os
        real(dp)     :: v_a, v_b, v_c, v_sum, v_dec, scaled

        if (n_samples <= 0_i32) return
        inv_os = 1.0_dp / real(os_factor_s, dp)

        do i = 1_i32, n_samples
            v_in_target = real(buf(i), dp) * drive_v_s
            v_sum       = 0.0_dp

            do k = 1_i32, os_factor_s
                frac  = real(k, dp) * inv_os
                v_sub = v_in_prev_s + (v_in_target - v_in_prev_s) * frac
                call step_b1(v_sub, v_a)
                call step_b2(v_a * gain_s, v_b)
                call step_b3(v_b, v_c)
                v_sum = v_sum + v_c
            end do
            v_in_prev_s = v_in_target

            ! Gentle 1-pole ~7.5 kHz anti-fizz filter at base sample rate
            v_dec     = v_sum * inv_os
            fizz_y1_s = fizz_y1_s + fizz_a_s * (v_dec - fizz_y1_s)

            scaled = fizz_y1_s * (FMV_NORM * out_trim_s)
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
    end subroutine preamp_process

    ! Retrieve aggregate NR convergence stats across all 3 blocks.
    subroutine preamp_get_stats(max_iters, fail_count, total_substeps, total_iters) &
            bind(C, name="preamp_get_stats")
        integer(i32),       intent(out) :: max_iters, fail_count
        integer(c_int64_t), intent(out) :: total_substeps, total_iters

        max_iters      = max_iters_s
        fail_count     = fail_count_s
        total_substeps = total_substeps_s
        total_iters    = total_iters_s
    end subroutine preamp_get_stats

    ! Retrieve solved DC operating points across all 4 triode sections (V and A).
    subroutine preamp_get_dc(v1a_vp, v1b_vp, v2a_vp, v2b_vk, v2b_ig) &
            bind(C, name="preamp_get_dc")
        real(dp), intent(out) :: v1a_vp, v1b_vp, v2a_vp, v2b_vk, v2b_ig

        v1a_vp = dc_v1a_vp_s
        v1b_vp = dc_v1b_vp_s
        v2a_vp = dc_v2a_vp_s
        v2b_vk = dc_v2b_vk_s
        v2b_ig = dc_v2b_ig_s
    end subroutine preamp_get_dc

end module preamp_mod
