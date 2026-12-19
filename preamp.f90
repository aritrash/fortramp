module preamp_mod
    use, intrinsic :: iso_c_binding, only: c_float, c_int64_t
    use mna_core,        only: dp, i32, clear_system, stamp_current_source, solve_linear
    use fast_linalg_mod, only: schur_factor, solve_3x3, solve_5x5
    use resistor_mod,    only: resistor_t, resistor_init, resistor_set_value, resistor_stamp
    use capacitor_mod,   only: CAP_BE, CAP_TRAP, capacitor_t, capacitor_init, &
                               capacitor_reset, capacitor_stamp, capacitor_commit
    use sidiode_mod,     only: sidiode_reset
    use lediode_mod,     only: LED_RED, LED_GREEN, lediode_t, lediode_init, &
                               lediode_reset, lediode_stamp
    use zendiode_mod,    only: zendiode_t, zendiode_init, zendiode_reset, zendiode_stamp
    use ecc83_mod,       only: ecc83_t, ecc83_init, ecc83_reset, ecc83_stamp, &
                               ecc83_commit, ecc83_grid_current
    implicit none

    private
    public :: preamp_init
    public :: preamp_set_voicing
    public :: preamp_process
    public :: preamp_get_stats
    public :: preamp_get_dc

    ! Supply rails (Volts)
    real(dp), parameter :: B_PLUS_V1 = 300.0_dp   ! V1A & V1B
    real(dp), parameter :: B_PLUS_V2 = 310.0_dp   ! V2A cold clipper
    real(dp), parameter :: B_PLUS_V3 = 340.0_dp   ! V2B & V3A cathode follower

    ! Interstage resistive voltage-divider ratios
    real(dp), parameter :: DIV_S2_TO_S3 = 0.22_dp   ! V1B -> V2A cold clipper (~-13 dB)
    real(dp), parameter :: DIV_S3_TO_S4 = 0.22_dp   ! V2A -> V2B stage 4 (~-13 dB)

    ! Block 1 (V1A tight input stage) full & Schur indices
    integer(i32), parameter :: A_IN  = 1_i32
    integer(i32), parameter :: A_G0  = 2_i32
    integer(i32), parameter :: A_G   = 3_i32
    integer(i32), parameter :: A_P   = 4_i32
    integer(i32), parameter :: A_K   = 5_i32
    integer(i32), parameter :: A_OUT = 6_i32
    integer(i32), parameter :: NA    = 6_i32
    integer(i32), parameter :: N1A   = 3_i32
    integer(i32), parameter :: N1B   = 3_i32
    integer(i32), parameter :: IDX1_A(N1A) = [ A_G, A_P, A_K ]
    integer(i32), parameter :: IDX1_B(N1B) = [ A_IN, A_G0, A_OUT ]

    ! Block 2 (V1B cascaded smooth gain stage 2) full & Schur indices
    integer(i32), parameter :: B_IN  = 1_i32
    integer(i32), parameter :: B_G   = 2_i32
    integer(i32), parameter :: B_P   = 3_i32
    integer(i32), parameter :: B_K   = 4_i32
    integer(i32), parameter :: B_OUT = 5_i32
    integer(i32), parameter :: NB    = 5_i32
    integer(i32), parameter :: N2A   = 3_i32
    integer(i32), parameter :: N2B   = 2_i32
    integer(i32), parameter :: IDX2_A(N2A) = [ B_G, B_P, B_K ]
    integer(i32), parameter :: IDX2_B(N2B) = [ B_IN, B_OUT ]

    ! Block 3 (V2A 39k cold clipper + smooth LED/Zener flair) full & Schur indices
    integer(i32), parameter :: C_IN    = 1_i32
    integer(i32), parameter :: C_G     = 2_i32
    integer(i32), parameter :: C_P     = 3_i32
    integer(i32), parameter :: C_K     = 4_i32
    integer(i32), parameter :: C_OUT   = 5_i32
    integer(i32), parameter :: C_FLAIR = 6_i32
    integer(i32), parameter :: C_FMID  = 7_i32
    integer(i32), parameter :: NC      = 7_i32
    integer(i32), parameter :: N3A     = 5_i32
    integer(i32), parameter :: N3B     = 2_i32
    integer(i32), parameter :: IDX3_A(N3A) = [ C_G, C_P, C_K, C_FLAIR, C_FMID ]
    integer(i32), parameter :: IDX3_B(N3B) = [ C_IN, C_OUT ]

    ! Block 4 (V2B stage 4 + DC-coupled V3A CF + FMV tone stack) full & Schur indices
    integer(i32), parameter :: D_IN   = 1_i32
    integer(i32), parameter :: D_G0   = 2_i32
    integer(i32), parameter :: D_G1   = 3_i32
    integer(i32), parameter :: D_P1   = 4_i32   ! V2B plate & V3A control grid
    integer(i32), parameter :: D_K1   = 5_i32   ! V2B cathode
    integer(i32), parameter :: D_K2   = 6_i32   ! V3A cathode -> FMV input
    integer(i32), parameter :: D_P2   = 7_i32   ! V3A plate via 100 Ohm supply feed
    integer(i32), parameter :: TS_S   = 8_i32   ! Bottom of slope resistor
    integer(i32), parameter :: TS_T   = 9_i32   ! Top of Treble pot
    integer(i32), parameter :: TS_B   = 10_i32  ! Bottom of Treble / top of Bass pot
    integer(i32), parameter :: TS_M   = 11_i32  ! Junction of Mid cap, Bass, and Mid pot
    integer(i32), parameter :: TS_OUT = 12_i32  ! Treble wiper (preamp output)
    integer(i32), parameter :: ND     = 12_i32
    integer(i32), parameter :: N4A    = 5_i32
    integer(i32), parameter :: N4B    = 7_i32
    integer(i32), parameter :: IDX4_A(N4A) = [ D_G1, D_P1, D_K1, D_K2, D_P2 ]
    integer(i32), parameter :: IDX4_B(N4B) = [ D_IN, D_G0, TS_S, TS_T, TS_B, TS_M, TS_OUT ]

    ! Solver controls
    integer(i32), parameter :: MAX_DC_ITERS = 150_i32
    integer(i32), parameter :: MAX_NR_ITERS = 60_i32
    real(dp),     parameter :: V_DC_TOL     = 1.0e-8_dp
    real(dp),     parameter :: V_NR_TOL     = 1.0e-5_dp
    real(dp),     parameter :: V_DIVERGE    = 1.0e6_dp
    real(dp),     parameter :: V_STEP_MAX   = 50.0_dp
    real(dp),     parameter :: DAMP_MIN     = 0.15_dp

    ! Scales FMV output (~+/-30-35 Vpk) cleanly into the caller's out_trim range
    real(dp), parameter :: FMV_NORM = 0.25_dp

    ! --- Full-index parts (used once at init/voicing for exact DC operating point) ---
    type(resistor_t),  save :: r_a_in, r_a_leak, r_a_gs, r_a_p, r_a_k, r_a_load
    type(capacitor_t), save :: c_a_in, c_a_k, c_a_snub, c_a_out
    type(ecc83_t),     save :: v1a

    type(resistor_t),  save :: r_b_in, r_b_leak, r_b_gs, r_b_p, r_b_k, r_b_load
    type(capacitor_t), save :: c_b_k, c_b_snub, c_b_out
    type(ecc83_t),     save :: v1b

    type(resistor_t),  save :: r_c_in, r_c_leak, r_c_gs, r_c_p, r_c_k, r_c_load
    type(resistor_t),  save :: r_c_flair, r_c_fmid
    type(capacitor_t), save :: c_c_snub, c_c_out
    type(lediode_t),   save :: d_c_led_neg, d_c_led_pos
    type(zendiode_t),  save :: d_c_zen
    type(ecc83_t),     save :: v2a

    type(resistor_t),  save :: r_d_in, r_d_leak, r_d_gs, r_d_p1, r_d_k1, r_d_p2, r_d_k2
    type(resistor_t),  save :: r_ts_slope, r_ts_ttop, r_ts_tbot, r_ts_bass, r_ts_mid, r_ts_load
    type(capacitor_t), save :: c_d_in, c_d_k1, c_d_snub, c_ts_t, c_ts_b, c_ts_m
    type(ecc83_t),     save :: v2b, v3a

    ! --- Shadow local-indexed parts for Schur transient solves ---
    type(capacitor_t), save :: c_a_in_r, c_a_k_r, c_a_snub_r, c_a_out_r
    type(ecc83_t),     save :: v1a_r

    type(capacitor_t), save :: c_b_k_r, c_b_snub_r, c_b_out_r
    type(ecc83_t),     save :: v1b_r

    type(capacitor_t), save :: c_c_snub_r, c_c_out_r
    type(lediode_t),   save :: d_c_led_neg_r, d_c_led_pos_r
    type(zendiode_t),  save :: d_c_zen_r
    type(ecc83_t),     save :: v2a_r

    type(capacitor_t), save :: c_d_in_r, c_d_k1_r, c_d_snub_r, c_ts_t_r, c_ts_b_r, c_ts_m_r
    type(ecc83_t),     save :: v2b_r, v3a_r

    ! --- Precomputed Schur factors per block ---
    real(dp), save :: S1_0(N1A, N1A), P1(N1A, N1B), W1(N1B, N1A), B1inv(N1B, N1B)
    real(dp), save :: S2_0(N2A, N2A), P2(N2A, N2B), W2(N2B, N2A), B2inv(N2B, N2B)
    real(dp), save :: S3_0(N3A, N3A), P3(N3A, N3B), W3(N3B, N3A), B3inv(N3B, N3B)
    real(dp), save :: S4_0(N4A, N4A), P4(N4A, N4B), W4(N4B, N4A), B4inv(N4B, N4B)

    ! Solver state & voicing knobs
    integer(i32), save :: os_factor_s = 4_i32
    integer(i32), save :: cap_mode_s  = CAP_TRAP
    real(dp),     save :: fs_hz_s     = 48000.0_dp
    real(dp),     save :: dt_sub_s    = 1.0_dp / (48000.0_dp * 4.0_dp)
    real(dp),     save :: drive_v_s   = 2.8_dp
    real(dp),     save :: g_tap_s     = 0.15_dp
    real(dp),     save :: out_trim_s  = 0.045_dp
    real(dp),     save :: v_in_prev_s = 0.0_dp

    ! Gentle 1-pole ~6.0 kHz post-preamp anti-fizz LPF
    real(dp), save :: fizz_a_s  = 0.440_dp
    real(dp), save :: fizz_y1_s = 0.0_dp

    ! Last converged partitioned vectors per block
    real(dp), save :: va1_prev(N1A), xb1_prev(N1B)
    real(dp), save :: va2_prev(N2A), xb2_prev(N2B)
    real(dp), save :: va3_prev(N3A), xb3_prev(N3B)
    real(dp), save :: va4_prev(N4A), xb4_prev(N4B)

    ! DC snapshot (V and A)
    real(dp), save :: dc_v1a_vp_s = 0.0_dp
    real(dp), save :: dc_v1b_vp_s = 0.0_dp
    real(dp), save :: dc_v2b_vp_s = 0.0_dp
    real(dp), save :: dc_v3a_vk_s = 0.0_dp
    real(dp), save :: dc_v3a_ig_s = 0.0_dp

    ! Aggregate convergence diagnostics across all 4 blocks
    integer(i32),       save :: max_iters_s      = 0_i32
    integer(i32),       save :: fail_count_s     = 0_i32
    integer(c_int64_t), save :: total_substeps_s = 0_c_int64_t
    integer(c_int64_t), save :: total_iters_s    = 0_c_int64_t

contains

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

    ! Stamp a 2-node shadow capacitor's linear conductance into G_lin (once per voicing).
    subroutine scatter_cap_G(cap_r, n1, n2, G_lin, n)
        type(capacitor_t), intent(in)    :: cap_r
        integer(i32),      intent(in)    :: n1, n2, n
        real(dp),          intent(inout) :: G_lin(n, n)

        real(dp) :: G2(2, 2), rhs2(2)

        G2(1, 1) = 0.0_dp; G2(2, 1) = 0.0_dp
        G2(1, 2) = 0.0_dp; G2(2, 2) = 0.0_dp
        rhs2(1)  = 0.0_dp; rhs2(2)  = 0.0_dp

        call capacitor_stamp(cap_r, G2, rhs2, 2_i32, dt_sub_s, cap_mode_s)

        G_lin(n1, n1) = G_lin(n1, n1) + G2(1, 1)
        if (n2 > 0_i32) then
            G_lin(n2, n1) = G_lin(n2, n1) + G2(2, 1)
            G_lin(n1, n2) = G_lin(n1, n2) + G2(1, 2)
            G_lin(n2, n2) = G_lin(n2, n2) + G2(2, 2)
        end if
    end subroutine scatter_cap_G

    ! Add a 2-node shadow capacitor's history RHS current into r_full (once per substep).
    subroutine scatter_cap_rhs(cap_r, n1, n2, r_full, n)
        type(capacitor_t), intent(in)    :: cap_r
        integer(i32),      intent(in)    :: n1, n2, n
        real(dp),          intent(inout) :: r_full(n)

        real(dp) :: G2(2, 2), rhs2(2)

        G2(1, 1) = 0.0_dp; G2(2, 1) = 0.0_dp
        G2(1, 2) = 0.0_dp; G2(2, 2) = 0.0_dp
        rhs2(1)  = 0.0_dp; rhs2(2)  = 0.0_dp

        call capacitor_stamp(cap_r, G2, rhs2, 2_i32, dt_sub_s, cap_mode_s)

        r_full(n1) = r_full(n1) + rhs2(1)
        if (n2 > 0_i32) r_full(n2) = r_full(n2) + rhs2(2)
    end subroutine scatter_cap_rhs

    subroutine commit_cap_r(cap_r, v1, v2)
        type(capacitor_t), intent(inout) :: cap_r
        real(dp),          intent(in)    :: v1, v2

        real(dp) :: v2_vec(2)

        v2_vec(1) = v1
        v2_vec(2) = v2
        call capacitor_commit(cap_r, v2_vec, 2_i32, dt_sub_s, cap_mode_s)
    end subroutine commit_cap_r

    subroutine reset_b3_diodes(v_ref)
        real(dp), intent(in) :: v_ref(NC)

        call sidiode_reset(v2a%grid_diode, v_ref(C_G) - v_ref(C_K))
        call lediode_reset(d_c_led_neg, -v_ref(C_FLAIR))
        call lediode_reset(d_c_led_pos, v_ref(C_FLAIR) - v_ref(C_FMID))
        call zendiode_reset(d_c_zen, -v_ref(C_FMID))
    end subroutine reset_b3_diodes

    subroutine reset_b3_diodes_r(va_ref)
        real(dp), intent(in) :: va_ref(N3A)

        call sidiode_reset(v2a_r%grid_diode, va_ref(1) - va_ref(3))
        call lediode_reset(d_c_led_neg_r, -va_ref(4))
        call lediode_reset(d_c_led_pos_r, va_ref(4) - va_ref(5))
        call zendiode_reset(d_c_zen_r, -va_ref(5))
    end subroutine reset_b3_diodes_r

    ! Precompute exact Schur complements for all 4 preamp blocks.
    subroutine setup_all_schur()
        real(dp)     :: G1(NA, NA), r1(NA)
        real(dp)     :: G2(NB, NB), r2(NB)
        real(dp)     :: G3(NC, NC), r3(NC)
        real(dp)     :: G4(ND, ND), r4(ND)
        integer(i32) :: info

        ! Block 1: 6x6 -> 3x3
        call clear_system(G1, r1, NA)
        call resistor_stamp(r_a_in,   G1, NA)
        call resistor_stamp(r_a_leak, G1, NA)
        call resistor_stamp(r_a_gs,   G1, NA)
        call resistor_stamp(r_a_p,    G1, NA)
        call resistor_stamp(r_a_k,    G1, NA)
        call resistor_stamp(r_a_load, G1, NA)
        call scatter_cap_G(c_a_in_r,   A_IN, A_G0,  G1, NA)
        call scatter_cap_G(c_a_k_r,    A_K,  0_i32, G1, NA)
        call scatter_cap_G(c_a_snub_r, A_P,  0_i32, G1, NA)
        call scatter_cap_G(c_a_out_r,  A_P,  A_OUT, G1, NA)
        call schur_factor(G1, NA, IDX1_A, N1A, IDX1_B, N1B, S1_0, P1, W1, B1inv, info)
        if (info /= 0_i32) fail_count_s = fail_count_s + 1_i32

        ! Block 2: 5x5 -> 3x3
        call clear_system(G2, r2, NB)
        call resistor_stamp(r_b_in,   G2, NB)
        call resistor_stamp(r_b_leak, G2, NB)
        call resistor_stamp(r_b_gs,   G2, NB)
        call resistor_stamp(r_b_p,    G2, NB)
        call resistor_stamp(r_b_k,    G2, NB)
        call resistor_stamp(r_b_load, G2, NB)
        call scatter_cap_G(c_b_k_r,    B_K, 0_i32, G2, NB)
        call scatter_cap_G(c_b_snub_r, B_P, 0_i32, G2, NB)
        call scatter_cap_G(c_b_out_r,  B_P, B_OUT, G2, NB)
        call schur_factor(G2, NB, IDX2_A, N2A, IDX2_B, N2B, S2_0, P2, W2, B2inv, info)
        if (info /= 0_i32) fail_count_s = fail_count_s + 1_i32

        ! Block 3: 7x7 -> 5x5
        call clear_system(G3, r3, NC)
        call resistor_stamp(r_c_in,    G3, NC)
        call resistor_stamp(r_c_leak,  G3, NC)
        call resistor_stamp(r_c_gs,    G3, NC)
        call resistor_stamp(r_c_p,     G3, NC)
        call resistor_stamp(r_c_k,     G3, NC)
        call resistor_stamp(r_c_load,  G3, NC)
        call resistor_stamp(r_c_flair, G3, NC)
        call resistor_stamp(r_c_fmid,  G3, NC)
        call scatter_cap_G(c_c_snub_r, C_P, 0_i32, G3, NC)
        call scatter_cap_G(c_c_out_r,  C_P, C_OUT, G3, NC)
        call schur_factor(G3, NC, IDX3_A, N3A, IDX3_B, N3B, S3_0, P3, W3, B3inv, info)
        if (info /= 0_i32) fail_count_s = fail_count_s + 1_i32

        ! Block 4: 12x12 -> 5x5
        call clear_system(G4, r4, ND)
        call resistor_stamp(r_d_in,     G4, ND)
        call resistor_stamp(r_d_leak,   G4, ND)
        call resistor_stamp(r_d_gs,     G4, ND)
        call resistor_stamp(r_d_p1,     G4, ND)
        call resistor_stamp(r_d_k1,     G4, ND)
        call resistor_stamp(r_d_p2,     G4, ND)
        call resistor_stamp(r_d_k2,     G4, ND)
        call resistor_stamp(r_ts_slope, G4, ND)
        call resistor_stamp(r_ts_ttop,  G4, ND)
        call resistor_stamp(r_ts_tbot,  G4, ND)
        call resistor_stamp(r_ts_bass,  G4, ND)
        call resistor_stamp(r_ts_mid,   G4, ND)
        call resistor_stamp(r_ts_load,  G4, ND)
        call scatter_cap_G(c_d_in_r,   D_IN, D_G0,  G4, ND)
        call scatter_cap_G(c_d_k1_r,   D_K1, 0_i32, G4, ND)
        call scatter_cap_G(c_d_snub_r, D_P1, 0_i32, G4, ND)
        call scatter_cap_G(c_ts_t_r,   D_K2, TS_T,  G4, ND)
        call scatter_cap_G(c_ts_b_r,   TS_S, TS_B,  G4, ND)
        call scatter_cap_G(c_ts_m_r,   TS_S, TS_M,  G4, ND)
        call schur_factor(G4, ND, IDX4_A, N4A, IDX4_B, N4B, S4_0, P4, W4, B4inv, info)
        if (info /= 0_i32) fail_count_s = fail_count_s + 1_i32
    end subroutine setup_all_schur

    ! Solve resting DC bias for all 4 blocks (dt = 0) and sync shadow devices.
    subroutine solve_all_dc()
        real(dp)     :: G_a(NA, NA), rhs_a(NA), va(NA), vn_a(NA)
        real(dp)     :: G_b(NB, NB), rhs_b(NB), vb(NB), vn_b(NB)
        real(dp)     :: G_c(NC, NC), rhs_c(NC), vc(NC), vn_c(NC)
        real(dp)     :: G_d(ND, ND), rhs_d(ND), vd(ND), vn_d(ND)
        real(dp)     :: max_dv, dv, alpha
        integer(i32) :: iter, i, info
        logical      :: lim1, lim2, lim3, lim4, any_lim, ok, fin

        ! --- Block 1 DC (V1A) ---
        do i = 1_i32, NA
            va(i) = 0.0_dp
        end do
        va(A_P) = 0.68_dp * B_PLUS_V1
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
            fin = .true.
            max_dv = 0.0_dp
            do i = 1_i32, NA
                if (.not. (abs(vn_a(i)) < V_DIVERGE)) then
                    fin = .false.
                    exit
                end if
                dv = abs(vn_a(i) - va(i))
                if (dv > max_dv) max_dv = dv
            end do
            if (.not. fin) exit
            if (max_dv <= V_DC_TOL .and. .not. lim1) then
                do i = 1_i32, NA
                    va(i) = vn_a(i)
                end do
                ok = .true.
                exit
            end if
            alpha = 1.0_dp / (1.0_dp + max_dv / 15.0_dp)
            do i = 1_i32, NA
                va(i) = va(i) + alpha * (vn_a(i) - va(i))
            end do
        end do
        if (.not. ok) fail_count_s = fail_count_s + 1_i32
        do i = 1_i32, N1A
            va1_prev(i) = va(IDX1_A(i))
        end do
        do i = 1_i32, N1B
            xb1_prev(i) = va(IDX1_B(i))
        end do
        call capacitor_reset(c_a_in_r,   va(A_IN) - va(A_G0))
        call capacitor_reset(c_a_k_r,    va(A_K))
        call capacitor_reset(c_a_snub_r, va(A_P))
        call capacitor_reset(c_a_out_r,  va(A_P) - va(A_OUT))
        call ecc83_reset(v1a_r, va1_prev, N1A)
        dc_v1a_vp_s = va(A_P)

        ! --- Block 2 DC (V1B) ---
        do i = 1_i32, NB
            vb(i) = 0.0_dp
        end do
        vb(B_P) = 0.68_dp * B_PLUS_V1
        vb(B_K) = 1.6_dp
        call sidiode_reset(v1b%grid_diode, vb(B_G) - vb(B_K))
        ok = .false.
        do iter = 1_i32, MAX_DC_ITERS
            call clear_system(G_b, rhs_b, NB)
            call resistor_stamp(r_b_in,   G_b, NB)
            call resistor_stamp(r_b_leak, G_b, NB)
            call resistor_stamp(r_b_gs,   G_b, NB)
            call resistor_stamp(r_b_p,    G_b, NB)
            call resistor_stamp(r_b_k,    G_b, NB)
            call resistor_stamp(r_b_load, G_b, NB)
            call stamp_current_source(rhs_b, NB, 0_i32, B_P, B_PLUS_V1 * r_b_p%g)
            call ecc83_stamp(v1b, G_b, rhs_b, NB, vb, 0.0_dp, cap_mode_s, lim1)
            call solve_linear(G_b, rhs_b, vn_b, NB, info)
            if (info /= 0_i32) exit
            fin = .true.
            max_dv = 0.0_dp
            do i = 1_i32, NB
                if (.not. (abs(vn_b(i)) < V_DIVERGE)) then
                    fin = .false.
                    exit
                end if
                dv = abs(vn_b(i) - vb(i))
                if (dv > max_dv) max_dv = dv
            end do
            if (.not. fin) exit
            if (max_dv <= V_DC_TOL .and. .not. lim1) then
                do i = 1_i32, NB
                    vb(i) = vn_b(i)
                end do
                ok = .true.
                exit
            end if
            alpha = 1.0_dp / (1.0_dp + max_dv / 15.0_dp)
            do i = 1_i32, NB
                vb(i) = vb(i) + alpha * (vn_b(i) - vb(i))
            end do
        end do
        if (.not. ok) fail_count_s = fail_count_s + 1_i32
        do i = 1_i32, N2A
            va2_prev(i) = vb(IDX2_A(i))
        end do
        do i = 1_i32, N2B
            xb2_prev(i) = vb(IDX2_B(i))
        end do
        call capacitor_reset(c_b_k_r,    vb(B_K))
        call capacitor_reset(c_b_snub_r, vb(B_P))
        call capacitor_reset(c_b_out_r,  vb(B_P) - vb(B_OUT))
        call ecc83_reset(v1b_r, va2_prev, N2A)
        dc_v1b_vp_s = vb(B_P)

        ! --- Block 3 DC (V2A cold clipper + soft-knee LED/Zener flair) ---
        do i = 1_i32, NC
            vc(i) = 0.0_dp
        end do
        vc(C_P) = 0.94_dp * B_PLUS_V2
        vc(C_K) = 3.6_dp
        call reset_b3_diodes(vc)
        ok = .false.
        do iter = 1_i32, MAX_DC_ITERS
            call clear_system(G_c, rhs_c, NC)
            call resistor_stamp(r_c_in,    G_c, NC)
            call resistor_stamp(r_c_leak,  G_c, NC)
            call resistor_stamp(r_c_gs,    G_c, NC)
            call resistor_stamp(r_c_p,     G_c, NC)
            call resistor_stamp(r_c_k,     G_c, NC)
            call resistor_stamp(r_c_load,  G_c, NC)
            call resistor_stamp(r_c_flair, G_c, NC)
            call resistor_stamp(r_c_fmid,  G_c, NC)
            call stamp_current_source(rhs_c, NC, 0_i32, C_P, B_PLUS_V2 * r_c_p%g)
            call ecc83_stamp(v2a, G_c, rhs_c, NC, vc, 0.0_dp, cap_mode_s, lim1)
            call lediode_stamp(d_c_led_neg, G_c, rhs_c, NC, vc, lim2)
            call lediode_stamp(d_c_led_pos, G_c, rhs_c, NC, vc, lim3)
            call zendiode_stamp(d_c_zen,    G_c, rhs_c, NC, vc, lim4)
            any_lim = lim1 .or. lim2 .or. lim3 .or. lim4
            call solve_linear(G_c, rhs_c, vn_c, NC, info)
            if (info /= 0_i32) exit
            fin = .true.
            max_dv = 0.0_dp
            do i = 1_i32, NC
                if (.not. (abs(vn_c(i)) < V_DIVERGE)) then
                    fin = .false.
                    exit
                end if
                dv = abs(vn_c(i) - vc(i))
                if (dv > max_dv) max_dv = dv
            end do
            if (.not. fin) exit
            if (max_dv <= V_DC_TOL .and. .not. any_lim) then
                do i = 1_i32, NC
                    vc(i) = vn_c(i)
                end do
                ok = .true.
                exit
            end if
            alpha = 1.0_dp / (1.0_dp + max_dv / 15.0_dp)
            do i = 1_i32, NC
                vc(i) = vc(i) + alpha * (vn_c(i) - vc(i))
            end do
        end do
        if (.not. ok) fail_count_s = fail_count_s + 1_i32
        do i = 1_i32, N3A
            va3_prev(i) = vc(IDX3_A(i))
        end do
        do i = 1_i32, N3B
            xb3_prev(i) = vc(IDX3_B(i))
        end do
        call capacitor_reset(c_c_snub_r, vc(C_P))
        call capacitor_reset(c_c_out_r,  vc(C_P) - vc(C_OUT))
        call ecc83_reset(v2a_r, va3_prev, N3A)
        call reset_b3_diodes_r(va3_prev)

        ! --- Block 4 DC (V2B + DC-coupled V3A CF + FMV tone stack) ---
        do i = 1_i32, ND
            vd(i) = 0.0_dp
        end do
        vd(D_P1) = 235.0_dp
        vd(D_K1) = 2.0_dp
        vd(D_K2) = 235.0_dp
        vd(D_P2) = B_PLUS_V3 - 0.2_dp
        vd(TS_S) = 235.0_dp
        call sidiode_reset(v2b%grid_diode, vd(D_G1) - vd(D_K1))
        call sidiode_reset(v3a%grid_diode, vd(D_P1) - vd(D_K2))
        ok = .false.
        do iter = 1_i32, MAX_DC_ITERS
            call clear_system(G_d, rhs_d, ND)
            call resistor_stamp(r_d_in,     G_d, ND)
            call resistor_stamp(r_d_leak,   G_d, ND)
            call resistor_stamp(r_d_gs,     G_d, ND)
            call resistor_stamp(r_d_p1,     G_d, ND)
            call resistor_stamp(r_d_k1,     G_d, ND)
            call resistor_stamp(r_d_p2,     G_d, ND)
            call resistor_stamp(r_d_k2,     G_d, ND)
            call resistor_stamp(r_ts_slope, G_d, ND)
            call resistor_stamp(r_ts_ttop,  G_d, ND)
            call resistor_stamp(r_ts_tbot,  G_d, ND)
            call resistor_stamp(r_ts_bass,  G_d, ND)
            call resistor_stamp(r_ts_mid,   G_d, ND)
            call resistor_stamp(r_ts_load,  G_d, ND)
            call stamp_current_source(rhs_d, ND, 0_i32, D_P1, B_PLUS_V3 * r_d_p1%g)
            call stamp_current_source(rhs_d, ND, 0_i32, D_P2, B_PLUS_V3 * r_d_p2%g)
            call ecc83_stamp(v2b, G_d, rhs_d, ND, vd, 0.0_dp, cap_mode_s, lim1)
            call ecc83_stamp(v3a, G_d, rhs_d, ND, vd, 0.0_dp, cap_mode_s, lim2)
            any_lim = lim1 .or. lim2
            call solve_linear(G_d, rhs_d, vn_d, ND, info)
            if (info /= 0_i32) exit
            fin = .true.
            max_dv = 0.0_dp
            do i = 1_i32, ND
                if (.not. (abs(vn_d(i)) < V_DIVERGE)) then
                    fin = .false.
                    exit
                end if
                dv = abs(vn_d(i) - vd(i))
                if (dv > max_dv) max_dv = dv
            end do
            if (.not. fin) exit
            if (max_dv <= V_DC_TOL .and. .not. any_lim) then
                do i = 1_i32, ND
                    vd(i) = vn_d(i)
                end do
                ok = .true.
                exit
            end if
            alpha = 1.0_dp / (1.0_dp + max_dv / 15.0_dp)
            do i = 1_i32, ND
                vd(i) = vd(i) + alpha * (vn_d(i) - vd(i))
            end do
        end do
        if (.not. ok) fail_count_s = fail_count_s + 1_i32
        do i = 1_i32, N4A
            va4_prev(i) = vd(IDX4_A(i))
        end do
        do i = 1_i32, N4B
            xb4_prev(i) = vd(IDX4_B(i))
        end do
        call capacitor_reset(c_d_in_r,   vd(D_IN) - vd(D_G0))
        call capacitor_reset(c_d_k1_r,   vd(D_K1))
        call capacitor_reset(c_d_snub_r, vd(D_P1))
        call capacitor_reset(c_ts_t_r,   vd(D_K2) - vd(TS_T))
        call capacitor_reset(c_ts_b_r,   vd(TS_S) - vd(TS_B))
        call capacitor_reset(c_ts_m_r,   vd(TS_S) - vd(TS_M))
        call ecc83_reset(v2b_r, va4_prev, N4A)
        call ecc83_reset(v3a_r, va4_prev, N4A)
        dc_v2b_vp_s = vd(D_P1)
        dc_v3a_vk_s = vd(D_K2)
        dc_v3a_ig_s = ecc83_grid_current(v3a_r, va4_prev, N4A)
    end subroutine solve_all_dc

    ! Initialize 4-gain-stage + CF preamp with default early-2000s scooped Recto voicing.
    subroutine preamp_init(fs_hz, os_factor, cap_mode, drive_v, out_trim) &
            bind(C, name="preamp_init")
        real(dp),     value, intent(in) :: fs_hz, drive_v, out_trim
        integer(i32), value, intent(in) :: os_factor, cap_mode

        real(dp) :: omega_fizz

        fs_hz_s    = clamp_val(fs_hz,    8000.0_dp, 384000.0_dp, 48000.0_dp)
        drive_v_s  = clamp_val(drive_v,  0.05_dp,   50.0_dp,     2.8_dp)
        out_trim_s = clamp_val(out_trim, 1.0e-5_dp, 10.0_dp,     0.045_dp)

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

        omega_fizz = 6.283185307179586_dp * 6000.0_dp / fs_hz_s
        fizz_a_s   = omega_fizz / (1.0_dp + omega_fizz)
        fizz_y1_s  = 0.0_dp

        ! Block 1: V1A tight input stage
        call resistor_init(r_a_in,   A_IN,  0_i32,  10000.0_dp)
        call resistor_init(r_a_leak, A_G0,  0_i32,  1000000.0_dp)
        call resistor_init(r_a_gs,   A_G0,  A_G,    68000.0_dp)
        call resistor_init(r_a_p,    A_P,   0_i32,  100000.0_dp)
        call resistor_init(r_a_k,    A_K,   0_i32,  1800.0_dp)
        call resistor_init(r_a_load, A_OUT, 0_i32,  470000.0_dp)
        call capacitor_init(c_a_in,   A_IN, A_G0,  0.010_dp)
        call capacitor_init(c_a_k,    A_K,  0_i32, 0.68_dp)
        call capacitor_init(c_a_snub, A_P,  0_i32, 0.00047_dp)
        call capacitor_init(c_a_out,  A_P,  A_OUT, 0.0022_dp)
        call ecc83_init(v1a, A_P, A_G, A_K, 1.0_dp)

        call capacitor_init(c_a_in_r,   1_i32, 2_i32, 0.010_dp)
        call capacitor_init(c_a_k_r,    1_i32, 0_i32, 0.68_dp)
        call capacitor_init(c_a_snub_r, 1_i32, 0_i32, 0.00047_dp)
        call capacitor_init(c_a_out_r,  1_i32, 2_i32, 0.0022_dp)
        call ecc83_init(v1a_r, 2_i32, 1_i32, 3_i32, 1.0_dp)

        ! Block 2: V1B cascaded smooth gain stage 2
        call resistor_init(r_b_in,   B_IN,  0_i32,  10000.0_dp)
        call resistor_init(r_b_leak, B_G,   0_i32,  1000000.0_dp)
        call resistor_init(r_b_gs,   B_IN,  B_G,    220000.0_dp)
        call resistor_init(r_b_p,    B_P,   0_i32,  100000.0_dp)
        call resistor_init(r_b_k,    B_K,   0_i32,  1800.0_dp)
        call resistor_init(r_b_load, B_OUT, 0_i32,  470000.0_dp)
        call capacitor_init(c_b_k,    B_K, 0_i32, 1.0_dp)
        call capacitor_init(c_b_snub, B_P, 0_i32, 0.00047_dp)
        call capacitor_init(c_b_out,  B_P, B_OUT, 0.0047_dp)
        call ecc83_init(v1b, B_P, B_G, B_K, 1.0_dp)

        call capacitor_init(c_b_k_r,    1_i32, 0_i32, 1.0_dp)
        call capacitor_init(c_b_snub_r, 1_i32, 0_i32, 0.00047_dp)
        call capacitor_init(c_b_out_r,  1_i32, 2_i32, 0.0047_dp)
        call ecc83_init(v1b_r, 2_i32, 1_i32, 3_i32, 1.0_dp)

        ! Block 3: V2A 39k cold clipper + smooth LED_GREEN / LED_RED+Zener flair
        call resistor_init(r_c_in,    C_IN,    0_i32,   10000.0_dp)
        call resistor_init(r_c_leak,  C_G,     0_i32,   1000000.0_dp)
        call resistor_init(r_c_gs,    C_IN,    C_G,     220000.0_dp)
        call resistor_init(r_c_p,     C_P,     0_i32,   100000.0_dp)
        call resistor_init(r_c_k,     C_K,     0_i32,   39000.0_dp)
        call resistor_init(r_c_load,  C_OUT,   0_i32,   470000.0_dp)
        call resistor_init(r_c_flair, C_OUT,   C_FLAIR, 120000.0_dp)
        call resistor_init(r_c_fmid,  C_FMID,  0_i32,   1000000.0_dp)
        call capacitor_init(c_c_snub, C_P,     0_i32,   0.00056_dp)
        call capacitor_init(c_c_out,  C_P,     C_OUT,   0.0047_dp)
        call lediode_init(d_c_led_neg, 0_i32,   C_FLAIR, LED_GREEN)
        call lediode_init(d_c_led_pos, C_FLAIR, C_FMID,  LED_RED)
        call zendiode_init(d_c_zen,    0_i32,   C_FMID,  6.8_dp)
        call ecc83_init(v2a, C_P, C_G, C_K, 1.0_dp)

        call capacitor_init(c_c_snub_r, 1_i32, 0_i32, 0.00056_dp)
        call capacitor_init(c_c_out_r,  1_i32, 2_i32, 0.0047_dp)
        call lediode_init(d_c_led_neg_r, 0_i32, 4_i32, LED_GREEN)
        call lediode_init(d_c_led_pos_r, 4_i32, 5_i32, LED_RED)
        call zendiode_init(d_c_zen_r,    0_i32, 5_i32, 6.8_dp)
        call ecc83_init(v2a_r, 2_i32, 1_i32, 3_i32, 1.0_dp)

        ! Block 4: V2B stage 4 + DC-coupled V3A cathode follower + FMV tone stack
        call resistor_init(r_d_in,     D_IN,   0_i32,  10000.0_dp)
        call resistor_init(r_d_leak,   D_G0,   0_i32,  1000000.0_dp)
        call resistor_init(r_d_gs,     D_G0,   D_G1,   220000.0_dp)
        call resistor_init(r_d_p1,     D_P1,   0_i32,  100000.0_dp)
        call resistor_init(r_d_k1,     D_K1,   0_i32,  1800.0_dp)
        call resistor_init(r_d_p2,     D_P2,   0_i32,  100.0_dp)
        call resistor_init(r_d_k2,     D_K2,   0_i32,  100000.0_dp)
        call resistor_init(r_ts_slope, D_K2,   TS_S,   33000.0_dp)
        call resistor_init(r_ts_ttop,  TS_T,   TS_OUT, 105000.0_dp)
        call resistor_init(r_ts_tbot,  TS_OUT, TS_B,   145000.0_dp)
        call resistor_init(r_ts_bass,  TS_B,   TS_M,   173000.0_dp)
        call resistor_init(r_ts_mid,   TS_M,   0_i32,  2860.0_dp)
        call resistor_init(r_ts_load,  TS_OUT, 0_i32,  1000000.0_dp)
        call capacitor_init(c_d_in,    D_IN,   D_G0,   0.0047_dp)
        call capacitor_init(c_d_k1,    D_K1,   0_i32,  0.68_dp)
        call capacitor_init(c_d_snub,  D_P1,   0_i32,  0.00068_dp)
        call capacitor_init(c_ts_t,    D_K2,   TS_T,   0.00050_dp)
        call capacitor_init(c_ts_b,    TS_S,   TS_B,   0.020_dp)
        call capacitor_init(c_ts_m,    TS_S,   TS_M,   0.020_dp)
        call ecc83_init(v2b, D_P1, D_G1, D_K1, 1.0_dp)
        call ecc83_init(v3a, D_P2, D_P1, D_K2, 1.0_dp)

        call capacitor_init(c_d_in_r,   1_i32, 2_i32, 0.0047_dp)
        call capacitor_init(c_d_k1_r,   1_i32, 0_i32, 0.68_dp)
        call capacitor_init(c_d_snub_r, 1_i32, 0_i32, 0.00068_dp)
        call capacitor_init(c_ts_t_r,   1_i32, 2_i32, 0.00050_dp)
        call capacitor_init(c_ts_b_r,   1_i32, 2_i32, 0.020_dp)
        call capacitor_init(c_ts_m_r,   1_i32, 2_i32, 0.020_dp)
        call ecc83_init(v2b_r, 2_i32, 1_i32, 3_i32, 1.0_dp)
        call ecc83_init(v3a_r, 5_i32, 2_i32, 4_i32, 1.0_dp)

        call preamp_set_voicing(0.70_dp, 0.45_dp, 0.30_dp, 0.58_dp, 39000.0_dp, 120000.0_dp)
    end subroutine preamp_init

    ! Set live voicing controls, rebuild Schur factors, and re-solve DC bias.
    subroutine preamp_set_voicing(gain, bass, mid, treb, cold_rk, flair_r) &
            bind(C, name="preamp_set_voicing")
        real(dp), value, intent(in) :: gain, bass, mid, treb, cold_rk, flair_r

        real(dp) :: g_val, b_val, m_val, t_val, b_log, m_log, rk_val, fl_val

        g_val  = clamp_val(gain,    0.0_dp,    1.0_dp,      0.70_dp)
        b_val  = clamp_val(bass,    0.0_dp,    1.0_dp,      0.45_dp)
        m_val  = clamp_val(mid,     0.0_dp,    1.0_dp,      0.30_dp)
        t_val  = clamp_val(treb,    0.0_dp,    1.0_dp,      0.58_dp)
        rk_val = clamp_val(cold_rk, 1000.0_dp, 100000.0_dp, 39000.0_dp)
        fl_val = clamp_val(flair_r, 1000.0_dp, 1.0e7_dp,    120000.0_dp)

        g_tap_s = 0.03_dp + 0.25_dp * (g_val * g_val)

        b_log = b_val ** 2.2_dp
        m_log = m_val ** 1.8_dp

        call resistor_set_value(r_c_k,     rk_val)
        call resistor_set_value(r_c_flair, fl_val)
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

        call setup_all_schur()
        call solve_all_dc()
    end subroutine preamp_set_voicing

    ! Block 1 substep: exact 3x3 Schur-reduced NR (V1A).
    subroutine step_b1(v_in, v_out)
        real(dp), intent(in)  :: v_in
        real(dp), intent(out) :: v_out

        real(dp)     :: r_full(NA), rB(N1B), rA_eff(N1A), xb0(N1B)
        real(dp)     :: S(N1A, N1A), rhs_a(N1A), vg(N1A), vn(N1A)
        real(dp)     :: acc, max_dv, prev_dv, dv, damp, alpha, step_dv, dot, prev_step(N1A)
        integer(i32) :: iter, iters_used, i, j, info, mono_cnt, n_osc
        logical      :: lim1, ok, fin

        do i = 1_i32, NA
            r_full(i) = 0.0_dp
        end do
        r_full(A_IN) = v_in * r_a_in%g
        r_full(A_P)  = B_PLUS_V1 * r_a_p%g
        call scatter_cap_rhs(c_a_in_r,   A_IN, A_G0,  r_full, NA)
        call scatter_cap_rhs(c_a_k_r,    A_K,  0_i32, r_full, NA)
        call scatter_cap_rhs(c_a_snub_r, A_P,  0_i32, r_full, NA)
        call scatter_cap_rhs(c_a_out_r,  A_P,  A_OUT, r_full, NA)

        do j = 1_i32, N1B
            rB(j) = r_full(IDX1_B(j))
        end do
        do i = 1_i32, N1A
            acc = r_full(IDX1_A(i))
            do j = 1_i32, N1B
                acc = acc - P1(i, j) * rB(j)
            end do
            rA_eff(i) = acc
            vg(i)     = va1_prev(i)
        end do

        ok         = .false.
        damp       = 1.0_dp
        prev_dv    = 1.0e30_dp
        mono_cnt   = 0_i32
        n_osc      = 0_i32
        do i = 1_i32, N1A
            prev_step(i) = 0.0_dp
        end do
        iters_used = MAX_NR_ITERS
        total_substeps_s = total_substeps_s + 1_c_int64_t

        do iter = 1_i32, MAX_NR_ITERS
            iters_used = iter
            do j = 1_i32, N1A
                do i = 1_i32, N1A
                    S(i, j) = S1_0(i, j)
                end do
                rhs_a(j) = rA_eff(j)
            end do

            call ecc83_stamp(v1a_r, S, rhs_a, N1A, vg, dt_sub_s, cap_mode_s, lim1)
            call solve_3x3(S, rhs_a, vn, info)
            if (info /= 0_i32) exit

            fin    = .true.
            max_dv = 0.0_dp
            dot    = 0.0_dp
            do i = 1_i32, N1A
                if (.not. (abs(vn(i)) < V_DIVERGE)) then
                    fin = .false.
                    exit
                end if
                step_dv = vn(i) - vg(i)
                dot     = dot + step_dv * prev_step(i)
                dv      = abs(step_dv)
                if (dv > max_dv) max_dv = dv
            end do
            if (.not. fin) exit

            if (max_dv <= V_NR_TOL .and. .not. lim1) then
                do i = 1_i32, N1A
                    vg(i) = vn(i)
                end do
                ok = .true.
                exit
            end if

            if (iter >= 6_i32 .and. (.not. lim1 .or. iter >= 20_i32)) then
                if (max_dv > 1.02_dp * prev_dv .or. &
                    (dot < 0.0_dp .and. max_dv > 0.75_dp * prev_dv)) then
                    damp     = max(DAMP_MIN, 0.5_dp * damp)
                    mono_cnt = 0_i32
                    n_osc    = n_osc + 1_i32
                else if (damp < 1.0_dp .and. dot > 0.0_dp .and. max_dv <= prev_dv) then
                    mono_cnt = mono_cnt + 1_i32
                    if (mono_cnt >= 2_i32 .and. n_osc < 3_i32) then
                        damp     = min(1.0_dp, 2.0_dp * damp)
                        mono_cnt = 0_i32
                    end if
                else
                    mono_cnt = 0_i32
                end if
                prev_dv = max_dv
                do i = 1_i32, N1A
                    prev_step(i) = vn(i) - vg(i)
                end do
            else if (lim1) then
                prev_dv  = 1.0e30_dp
                damp     = 1.0_dp
                mono_cnt = 0_i32
                do i = 1_i32, N1A
                    prev_step(i) = 0.0_dp
                end do
            else
                prev_dv  = max_dv
                damp     = 1.0_dp
                mono_cnt = 0_i32
                do i = 1_i32, N1A
                    prev_step(i) = vn(i) - vg(i)
                end do
            end if

            alpha = damp
            if (max_dv > V_STEP_MAX) alpha = min(alpha, V_STEP_MAX / max_dv)
            if (alpha >= 1.0_dp) then
                do i = 1_i32, N1A
                    vg(i) = vn(i)
                end do
            else
                do i = 1_i32, N1A
                    vg(i) = vg(i) + alpha * (vn(i) - vg(i))
                end do
            end if
        end do

        total_iters_s = total_iters_s + int(iters_used, c_int64_t)
        if (iters_used > max_iters_s) max_iters_s = iters_used

        if (ok) then
            do i = 1_i32, N1B
                acc = 0.0_dp
                do j = 1_i32, N1B
                    acc = acc + B1inv(i, j) * rB(j)
                end do
                do j = 1_i32, N1A
                    acc = acc - W1(i, j) * vg(j)
                end do
                xb0(i) = acc
            end do

            call commit_cap_r(c_a_in_r,   xb0(1), xb0(2))
            call commit_cap_r(c_a_k_r,    vg(3),  0.0_dp)
            call commit_cap_r(c_a_snub_r, vg(2),  0.0_dp)
            call commit_cap_r(c_a_out_r,  vg(2),  xb0(3))
            call ecc83_commit(v1a_r, vg, N1A, dt_sub_s, cap_mode_s)

            do i = 1_i32, N1A
                va1_prev(i) = vg(i)
            end do
            do i = 1_i32, N1B
                xb1_prev(i) = xb0(i)
            end do
        else
            fail_count_s = fail_count_s + 1_i32
            call sidiode_reset(v1a_r%grid_diode, va1_prev(1) - va1_prev(3))
        end if

        v_out = xb1_prev(3)
    end subroutine step_b1

    ! Block 2 substep: exact 3x3 Schur-reduced NR (V1B).
    subroutine step_b2(v_in, v_out)
        real(dp), intent(in)  :: v_in
        real(dp), intent(out) :: v_out

        real(dp)     :: r_full(NB), rB(N2B), rA_eff(N2A), xb0(N2B)
        real(dp)     :: S(N2A, N2A), rhs_a(N2A), vg(N2A), vn(N2A)
        real(dp)     :: acc, max_dv, prev_dv, dv, damp, alpha, step_dv, dot, prev_step(N2A)
        integer(i32) :: iter, iters_used, i, j, info, mono_cnt, n_osc
        logical      :: lim1, ok, fin

        do i = 1_i32, NB
            r_full(i) = 0.0_dp
        end do
        r_full(B_IN) = v_in * r_b_in%g
        r_full(B_P)  = B_PLUS_V1 * r_b_p%g
        call scatter_cap_rhs(c_b_k_r,    B_K, 0_i32, r_full, NB)
        call scatter_cap_rhs(c_b_snub_r, B_P, 0_i32, r_full, NB)
        call scatter_cap_rhs(c_b_out_r,  B_P, B_OUT, r_full, NB)

        do j = 1_i32, N2B
            rB(j) = r_full(IDX2_B(j))
        end do
        do i = 1_i32, N2A
            acc = r_full(IDX2_A(i))
            do j = 1_i32, N2B
                acc = acc - P2(i, j) * rB(j)
            end do
            rA_eff(i) = acc
            vg(i)     = va2_prev(i)
        end do

        ok         = .false.
        damp       = 1.0_dp
        prev_dv    = 1.0e30_dp
        mono_cnt   = 0_i32
        n_osc      = 0_i32
        do i = 1_i32, N2A
            prev_step(i) = 0.0_dp
        end do
        iters_used = MAX_NR_ITERS
        total_substeps_s = total_substeps_s + 1_c_int64_t

        do iter = 1_i32, MAX_NR_ITERS
            iters_used = iter
            do j = 1_i32, N2A
                do i = 1_i32, N2A
                    S(i, j) = S2_0(i, j)
                end do
                rhs_a(j) = rA_eff(j)
            end do

            call ecc83_stamp(v1b_r, S, rhs_a, N2A, vg, dt_sub_s, cap_mode_s, lim1)
            call solve_3x3(S, rhs_a, vn, info)
            if (info /= 0_i32) exit

            fin    = .true.
            max_dv = 0.0_dp
            dot    = 0.0_dp
            do i = 1_i32, N2A
                if (.not. (abs(vn(i)) < V_DIVERGE)) then
                    fin = .false.
                    exit
                end if
                step_dv = vn(i) - vg(i)
                dot     = dot + step_dv * prev_step(i)
                dv      = abs(step_dv)
                if (dv > max_dv) max_dv = dv
            end do
            if (.not. fin) exit

            if (max_dv <= V_NR_TOL .and. .not. lim1) then
                do i = 1_i32, N2A
                    vg(i) = vn(i)
                end do
                ok = .true.
                exit
            end if

            if (iter >= 6_i32 .and. (.not. lim1 .or. iter >= 20_i32)) then
                if (max_dv > 1.02_dp * prev_dv .or. &
                    (dot < 0.0_dp .and. max_dv > 0.75_dp * prev_dv)) then
                    damp     = max(DAMP_MIN, 0.5_dp * damp)
                    mono_cnt = 0_i32
                    n_osc    = n_osc + 1_i32
                else if (damp < 1.0_dp .and. dot > 0.0_dp .and. max_dv <= prev_dv) then
                    mono_cnt = mono_cnt + 1_i32
                    if (mono_cnt >= 2_i32 .and. n_osc < 3_i32) then
                        damp     = min(1.0_dp, 2.0_dp * damp)
                        mono_cnt = 0_i32
                    end if
                else
                    mono_cnt = 0_i32
                end if
                prev_dv = max_dv
                do i = 1_i32, N2A
                    prev_step(i) = vn(i) - vg(i)
                end do
            else if (lim1) then
                prev_dv  = 1.0e30_dp
                damp     = 1.0_dp
                mono_cnt = 0_i32
                do i = 1_i32, N2A
                    prev_step(i) = 0.0_dp
                end do
            else
                prev_dv  = max_dv
                damp     = 1.0_dp
                mono_cnt = 0_i32
                do i = 1_i32, N2A
                    prev_step(i) = vn(i) - vg(i)
                end do
            end if

            alpha = damp
            if (max_dv > V_STEP_MAX) alpha = min(alpha, V_STEP_MAX / max_dv)
            if (alpha >= 1.0_dp) then
                do i = 1_i32, N2A
                    vg(i) = vn(i)
                end do
            else
                do i = 1_i32, N2A
                    vg(i) = vg(i) + alpha * (vn(i) - vg(i))
                end do
            end if
        end do

        total_iters_s = total_iters_s + int(iters_used, c_int64_t)
        if (iters_used > max_iters_s) max_iters_s = iters_used

        if (ok) then
            do i = 1_i32, N2B
                acc = 0.0_dp
                do j = 1_i32, N2B
                    acc = acc + B2inv(i, j) * rB(j)
                end do
                do j = 1_i32, N2A
                    acc = acc - W2(i, j) * vg(j)
                end do
                xb0(i) = acc
            end do

            call commit_cap_r(c_b_k_r,    vg(3), 0.0_dp)
            call commit_cap_r(c_b_snub_r, vg(2), 0.0_dp)
            call commit_cap_r(c_b_out_r,  vg(2), xb0(2))
            call ecc83_commit(v1b_r, vg, N2A, dt_sub_s, cap_mode_s)

            do i = 1_i32, N2A
                va2_prev(i) = vg(i)
            end do
            do i = 1_i32, N2B
                xb2_prev(i) = xb0(i)
            end do
        else
            fail_count_s = fail_count_s + 1_i32
            call sidiode_reset(v1b_r%grid_diode, va2_prev(1) - va2_prev(3))
        end if

        v_out = xb2_prev(2)
    end subroutine step_b2

    ! Block 3 substep: exact 5x5 Schur-reduced NR (V2A cold clipper + LED/Zener flair).
    subroutine step_b3(v_in, v_out)
        real(dp), intent(in)  :: v_in
        real(dp), intent(out) :: v_out

        real(dp)     :: r_full(NC), rB(N3B), rA_eff(N3A), xb0(N3B)
        real(dp)     :: S(N3A, N3A), rhs_a(N3A), vg(N3A), vn(N3A)
        real(dp)     :: acc, max_dv, prev_dv, dv, damp, alpha, step_dv, dot, prev_step(N3A)
        integer(i32) :: iter, iters_used, i, j, info, mono_cnt, n_osc
        logical      :: lim1, lim2, lim3, lim4, any_lim, ok, fin

        do i = 1_i32, NC
            r_full(i) = 0.0_dp
        end do
        r_full(C_IN) = v_in * r_c_in%g
        r_full(C_P)  = B_PLUS_V2 * r_c_p%g
        call scatter_cap_rhs(c_c_snub_r, C_P, 0_i32, r_full, NC)
        call scatter_cap_rhs(c_c_out_r,  C_P, C_OUT, r_full, NC)

        do j = 1_i32, N3B
            rB(j) = r_full(IDX3_B(j))
        end do
        do i = 1_i32, N3A
            acc = r_full(IDX3_A(i))
            do j = 1_i32, N3B
                acc = acc - P3(i, j) * rB(j)
            end do
            rA_eff(i) = acc
            vg(i)     = va3_prev(i)
        end do

        ok         = .false.
        damp       = 1.0_dp
        prev_dv    = 1.0e30_dp
        mono_cnt   = 0_i32
        n_osc      = 0_i32
        do i = 1_i32, N3A
            prev_step(i) = 0.0_dp
        end do
        iters_used = MAX_NR_ITERS
        total_substeps_s = total_substeps_s + 1_c_int64_t

        do iter = 1_i32, MAX_NR_ITERS
            iters_used = iter
            do j = 1_i32, N3A
                do i = 1_i32, N3A
                    S(i, j) = S3_0(i, j)
                end do
                rhs_a(j) = rA_eff(j)
            end do

            call ecc83_stamp(v2a_r, S, rhs_a, N3A, vg, dt_sub_s, cap_mode_s, lim1)
            call lediode_stamp(d_c_led_neg_r, S, rhs_a, N3A, vg, lim2)
            call lediode_stamp(d_c_led_pos_r, S, rhs_a, N3A, vg, lim3)
            call zendiode_stamp(d_c_zen_r,    S, rhs_a, N3A, vg, lim4)
            any_lim = lim1 .or. lim2 .or. lim3 .or. lim4

            call solve_5x5(S, rhs_a, vn, info)
            if (info /= 0_i32) exit

            fin    = .true.
            max_dv = 0.0_dp
            dot    = 0.0_dp
            do i = 1_i32, N3A
                if (.not. (abs(vn(i)) < V_DIVERGE)) then
                    fin = .false.
                    exit
                end if
                step_dv = vn(i) - vg(i)
                dot     = dot + step_dv * prev_step(i)
                dv      = abs(step_dv)
                if (dv > max_dv) max_dv = dv
            end do
            if (.not. fin) exit

            if (max_dv <= V_NR_TOL .and. .not. any_lim) then
                do i = 1_i32, N3A
                    vg(i) = vn(i)
                end do
                ok = .true.
                exit
            end if

            if (iter >= 6_i32 .and. (.not. any_lim .or. iter >= 20_i32)) then
                if (max_dv > 1.02_dp * prev_dv .or. &
                    (dot < 0.0_dp .and. max_dv > 0.75_dp * prev_dv)) then
                    damp     = max(DAMP_MIN, 0.5_dp * damp)
                    mono_cnt = 0_i32
                    n_osc    = n_osc + 1_i32
                else if (damp < 1.0_dp .and. dot > 0.0_dp .and. max_dv <= prev_dv) then
                    mono_cnt = mono_cnt + 1_i32
                    if (mono_cnt >= 2_i32 .and. n_osc < 3_i32) then
                        damp     = min(1.0_dp, 2.0_dp * damp)
                        mono_cnt = 0_i32
                    end if
                else
                    mono_cnt = 0_i32
                end if
                prev_dv = max_dv
                do i = 1_i32, N3A
                    prev_step(i) = vn(i) - vg(i)
                end do
            else if (any_lim) then
                prev_dv  = 1.0e30_dp
                damp     = 1.0_dp
                mono_cnt = 0_i32
                do i = 1_i32, N3A
                    prev_step(i) = 0.0_dp
                end do
            else
                prev_dv  = max_dv
                damp     = 1.0_dp
                mono_cnt = 0_i32
                do i = 1_i32, N3A
                    prev_step(i) = vn(i) - vg(i)
                end do
            end if

            alpha = damp
            if (max_dv > V_STEP_MAX) alpha = min(alpha, V_STEP_MAX / max_dv)
            if (alpha >= 1.0_dp) then
                do i = 1_i32, N3A
                    vg(i) = vn(i)
                end do
            else
                do i = 1_i32, N3A
                    vg(i) = vg(i) + alpha * (vn(i) - vg(i))
                end do
            end if
        end do

        total_iters_s = total_iters_s + int(iters_used, c_int64_t)
        if (iters_used > max_iters_s) max_iters_s = iters_used

        if (ok) then
            do i = 1_i32, N3B
                acc = 0.0_dp
                do j = 1_i32, N3B
                    acc = acc + B3inv(i, j) * rB(j)
                end do
                do j = 1_i32, N3A
                    acc = acc - W3(i, j) * vg(j)
                end do
                xb0(i) = acc
            end do

            call commit_cap_r(c_c_snub_r, vg(2), 0.0_dp)
            call commit_cap_r(c_c_out_r,  vg(2), xb0(2))
            call ecc83_commit(v2a_r, vg, N3A, dt_sub_s, cap_mode_s)

            do i = 1_i32, N3A
                va3_prev(i) = vg(i)
            end do
            do i = 1_i32, N3B
                xb3_prev(i) = xb0(i)
            end do
        else
            fail_count_s = fail_count_s + 1_i32
            call reset_b3_diodes_r(va3_prev)
        end if

        v_out = xb3_prev(2)
    end subroutine step_b3

    ! Block 4 substep: exact 5x5 Schur-reduced NR (V2B + V3A CF + FMV tone stack).
    subroutine step_b4(v_in, v_out)
        real(dp), intent(in)  :: v_in
        real(dp), intent(out) :: v_out

        real(dp)     :: r_full(ND), rB(N4B), rA_eff(N4A), xb0(N4B)
        real(dp)     :: S(N4A, N4A), rhs_a(N4A), vg(N4A), vn(N4A)
        real(dp)     :: acc, max_dv, prev_dv, dv, damp, alpha, step_dv, dot, prev_step(N4A)
        integer(i32) :: iter, iters_used, i, j, info, mono_cnt, n_osc
        logical      :: lim1, lim2, any_lim, ok, fin

        do i = 1_i32, ND
            r_full(i) = 0.0_dp
        end do
        r_full(D_IN) = v_in * r_d_in%g
        r_full(D_P1) = B_PLUS_V3 * r_d_p1%g
        r_full(D_P2) = B_PLUS_V3 * r_d_p2%g
        call scatter_cap_rhs(c_d_in_r,   D_IN, D_G0,  r_full, ND)
        call scatter_cap_rhs(c_d_k1_r,   D_K1, 0_i32, r_full, ND)
        call scatter_cap_rhs(c_d_snub_r, D_P1, 0_i32, r_full, ND)
        call scatter_cap_rhs(c_ts_t_r,   D_K2, TS_T,  r_full, ND)
        call scatter_cap_rhs(c_ts_b_r,   TS_S, TS_B,  r_full, ND)
        call scatter_cap_rhs(c_ts_m_r,   TS_S, TS_M,  r_full, ND)

        do j = 1_i32, N4B
            rB(j) = r_full(IDX4_B(j))
        end do
        do i = 1_i32, N4A
            acc = r_full(IDX4_A(i))
            do j = 1_i32, N4B
                acc = acc - P4(i, j) * rB(j)
            end do
            rA_eff(i) = acc
            vg(i)     = va4_prev(i)
        end do

        ok         = .false.
        damp       = 1.0_dp
        prev_dv    = 1.0e30_dp
        mono_cnt   = 0_i32
        n_osc      = 0_i32
        do i = 1_i32, N4A
            prev_step(i) = 0.0_dp
        end do
        iters_used = MAX_NR_ITERS
        total_substeps_s = total_substeps_s + 1_c_int64_t

        do iter = 1_i32, MAX_NR_ITERS
            iters_used = iter
            do j = 1_i32, N4A
                do i = 1_i32, N4A
                    S(i, j) = S4_0(i, j)
                end do
                rhs_a(j) = rA_eff(j)
            end do

            call ecc83_stamp(v2b_r, S, rhs_a, N4A, vg, dt_sub_s, cap_mode_s, lim1)
            call ecc83_stamp(v3a_r, S, rhs_a, N4A, vg, dt_sub_s, cap_mode_s, lim2)
            any_lim = lim1 .or. lim2

            call solve_5x5(S, rhs_a, vn, info)
            if (info /= 0_i32) exit

            fin    = .true.
            max_dv = 0.0_dp
            dot    = 0.0_dp
            do i = 1_i32, N4A
                if (.not. (abs(vn(i)) < V_DIVERGE)) then
                    fin = .false.
                    exit
                end if
                step_dv = vn(i) - vg(i)
                dot     = dot + step_dv * prev_step(i)
                dv      = abs(step_dv)
                if (dv > max_dv) max_dv = dv
            end do
            if (.not. fin) exit

            if (max_dv <= V_NR_TOL .and. .not. any_lim) then
                do i = 1_i32, N4A
                    vg(i) = vn(i)
                end do
                ok = .true.
                exit
            end if

            if (iter >= 6_i32 .and. (.not. any_lim .or. iter >= 20_i32)) then
                if (max_dv > 1.02_dp * prev_dv .or. &
                    (dot < 0.0_dp .and. max_dv > 0.75_dp * prev_dv)) then
                    damp     = max(DAMP_MIN, 0.5_dp * damp)
                    mono_cnt = 0_i32
                    n_osc    = n_osc + 1_i32
                else if (damp < 1.0_dp .and. dot > 0.0_dp .and. max_dv <= prev_dv) then
                    mono_cnt = mono_cnt + 1_i32
                    if (mono_cnt >= 2_i32 .and. n_osc < 3_i32) then
                        damp     = min(1.0_dp, 2.0_dp * damp)
                        mono_cnt = 0_i32
                    end if
                else
                    mono_cnt = 0_i32
                end if
                prev_dv = max_dv
                do i = 1_i32, N4A
                    prev_step(i) = vn(i) - vg(i)
                end do
            else if (any_lim) then
                prev_dv  = 1.0e30_dp
                damp     = 1.0_dp
                mono_cnt = 0_i32
                do i = 1_i32, N4A
                    prev_step(i) = 0.0_dp
                end do
            else
                prev_dv  = max_dv
                damp     = 1.0_dp
                mono_cnt = 0_i32
                do i = 1_i32, N4A
                    prev_step(i) = vn(i) - vg(i)
                end do
            end if

            alpha = damp
            if (max_dv > V_STEP_MAX) alpha = min(alpha, V_STEP_MAX / max_dv)
            if (alpha >= 1.0_dp) then
                do i = 1_i32, N4A
                    vg(i) = vn(i)
                end do
            else
                do i = 1_i32, N4A
                    vg(i) = vg(i) + alpha * (vn(i) - vg(i))
                end do
            end if
        end do

        total_iters_s = total_iters_s + int(iters_used, c_int64_t)
        if (iters_used > max_iters_s) max_iters_s = iters_used

        if (ok) then
            do i = 1_i32, N4B
                acc = 0.0_dp
                do j = 1_i32, N4B
                    acc = acc + B4inv(i, j) * rB(j)
                end do
                do j = 1_i32, N4A
                    acc = acc - W4(i, j) * vg(j)
                end do
                xb0(i) = acc
            end do

            call commit_cap_r(c_d_in_r,   xb0(1), xb0(2))
            call commit_cap_r(c_d_k1_r,   vg(3),  0.0_dp)
            call commit_cap_r(c_d_snub_r, vg(2),  0.0_dp)
            call commit_cap_r(c_ts_t_r,   vg(4),  xb0(4))
            call commit_cap_r(c_ts_b_r,   xb0(3), xb0(5))
            call commit_cap_r(c_ts_m_r,   xb0(3), xb0(6))
            call ecc83_commit(v2b_r, vg, N4A, dt_sub_s, cap_mode_s)
            call ecc83_commit(v3a_r, vg, N4A, dt_sub_s, cap_mode_s)

            do i = 1_i32, N4A
                va4_prev(i) = vg(i)
            end do
            do i = 1_i32, N4B
                xb4_prev(i) = xb0(i)
            end do
        else
            fail_count_s = fail_count_s + 1_i32
            call sidiode_reset(v2b_r%grid_diode, va4_prev(1) - va4_prev(3))
            call sidiode_reset(v3a_r%grid_diode, va4_prev(2) - va4_prev(4))
        end if

        v_out = xb4_prev(7)
    end subroutine step_b4

    subroutine preamp_process(buf, n_samples) bind(C, name="preamp_process")
        integer(i32),  value, intent(in)    :: n_samples
        real(c_float),        intent(inout) :: buf(n_samples)

        integer(i32) :: i, k
        real(dp)     :: v_in_target, v_sub, frac, inv_os
        real(dp)     :: v_a, v_b, v_c, v_d, v_sum, v_dec, scaled

        if (n_samples <= 0_i32) return
        inv_os = 1.0_dp / real(os_factor_s, dp)

        do i = 1_i32, n_samples
            v_in_target = real(buf(i), dp) * drive_v_s
            v_sum       = 0.0_dp

            do k = 1_i32, os_factor_s
                frac  = real(k, dp) * inv_os
                v_sub = v_in_prev_s + (v_in_target - v_in_prev_s) * frac
                call step_b1(v_sub, v_a)
                call step_b2(v_a * g_tap_s, v_b)
                call step_b3(v_b * DIV_S2_TO_S3, v_c)
                call step_b4(v_c * DIV_S3_TO_S4, v_d)
                v_sum = v_sum + v_d
            end do
            v_in_prev_s = v_in_target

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

    subroutine preamp_get_stats(max_iters, fail_count, total_substeps, total_iters) &
            bind(C, name="preamp_get_stats")
        integer(i32),       intent(out) :: max_iters, fail_count
        integer(c_int64_t), intent(out) :: total_substeps, total_iters

        max_iters      = max_iters_s
        fail_count     = fail_count_s
        total_substeps = total_substeps_s
        total_iters    = total_iters_s
    end subroutine preamp_get_stats

    subroutine preamp_get_dc(v1a_vp, v1b_vp, v2a_vp, v2b_vk, v2b_ig) &
            bind(C, name="preamp_get_dc")
        real(dp), intent(out) :: v1a_vp, v1b_vp, v2a_vp, v2b_vk, v2b_ig

        v1a_vp = dc_v1a_vp_s
        v1b_vp = dc_v1b_vp_s
        v2a_vp = dc_v2b_vp_s
        v2b_vk = dc_v3a_vk_s
        v2b_ig = dc_v3a_ig_s
    end subroutine preamp_get_dc

end module preamp_mod
