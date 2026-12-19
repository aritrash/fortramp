module poweramp_mod
    use, intrinsic :: iso_c_binding, only: c_float, c_int64_t
    use mna_core,        only: dp, i32, clear_system, stamp_current_source, solve_linear
    use resistor_mod,    only: resistor_t, resistor_init, resistor_set_value, resistor_stamp
    use capacitor_mod,   only: CAP_BE, CAP_TRAP, capacitor_t, capacitor_init, &
                               capacitor_reset, capacitor_stamp, capacitor_commit
    use sidiode_mod,     only: sidiode_reset
    use ecc83_mod,       only: ecc83_t, ecc83_init, ecc83_reset, ecc83_stamp, &
                               ecc83_commit, ecc83_plate_current
    use tube_6l6_mod,    only: tube_6l6_t, tube_6l6_init, tube_6l6_reset, tube_6l6_stamp, &
                               tube_6l6_commit, tube_6l6_plate_current, tube_6l6_screen_current
    use transformer_mod, only: transformer_t, transformer_init, transformer_reset, &
                               transformer_stamp, transformer_commit, transformer_flux
    implicit none

    private
    public :: RECT_SILICON, RECT_TUBE
    public :: poweramp_init
    public :: poweramp_set_voicing
    public :: poweramp_process
    public :: poweramp_get_stats
    public :: poweramp_get_dc

    ! Rectifier selector constants
    integer(i32), parameter :: RECT_SILICON = 0_i32
    integer(i32), parameter :: RECT_TUBE    = 1_i32

    ! Power-supply constants
    real(dp), parameter :: V_TX_SI    = 460.0_dp
    real(dp), parameter :: R_SAG_SI   = 50.0_dp
    real(dp), parameter :: V_TX_TUBE  = 455.0_dp
    real(dp), parameter :: R_SAG_TUBE = 350.0_dp
    real(dp), parameter :: C_RES_F    = 220.0e-6_dp   ! Main reservoir cap (220 uF)
    real(dp), parameter :: PI_RATIO   = 0.86_dp       ! PI B+ rail as fraction of main B+
    real(dp), parameter :: V_BIAS_NEG = -46.0_dp      ! Fixed negative 6L6 bias rail (V)

    ! Node indices (0 = ground)
    integer(i32), parameter :: P_IN    = 1_i32   ! Input Norton node
    integer(i32), parameter :: P_G1    = 2_i32   ! PI non-inverting grid
    integer(i32), parameter :: P_KBIAS = 3_i32   ! LTP grid-return / bias-tail junction
    integer(i32), parameter :: P_K     = 4_i32   ! Shared LTP cathodes
    integer(i32), parameter :: P_G2    = 5_i32   ! PI inverting grid
    integer(i32), parameter :: P_FB    = 6_i32   ! NFB / Presence divider node
    integer(i32), parameter :: P_PRES  = 7_i32   ! Junction of r_pres_r and c_pres
    integer(i32), parameter :: P_P1    = 8_i32   ! PI plate 1 (82 kOhm)
    integer(i32), parameter :: P_P2    = 9_i32   ! PI plate 2 (100 kOhm)
    integer(i32), parameter :: Q1_G0   = 10_i32  ! Q1 grid-leak / stopper junction
    integer(i32), parameter :: Q1_G    = 11_i32  ! Q1 control grid
    integer(i32), parameter :: Q1_P    = 12_i32  ! Q1 plate (OT dot end)
    integer(i32), parameter :: Q1_S    = 13_i32  ! Q1 screen grid
    integer(i32), parameter :: Q2_G0   = 14_i32  ! Q2 grid-leak / stopper junction
    integer(i32), parameter :: Q2_G    = 15_i32  ! Q2 control grid
    integer(i32), parameter :: Q2_P    = 16_i32  ! Q2 plate
    integer(i32), parameter :: Q2_S    = 17_i32  ! Q2 screen grid
    integer(i32), parameter :: N_BCT   = 18_i32  ! OT center tap (B+ feed)
    integer(i32), parameter :: N_OUT   = 19_i32  ! OT secondary hot (8 Ohm tap)
    integer(i32), parameter :: N_E     = 20_i32  ! OT auxiliary unknown: e = d(lambda)/dt
    integer(i32), parameter :: NP      = 20_i32

    ! Solver limits
    integer(i32), parameter :: MAX_DC_OUTER = 12_i32
    integer(i32), parameter :: MAX_DC_ITERS = 150_i32
    integer(i32), parameter :: MAX_NR_ITERS = 60_i32
    real(dp),     parameter :: V_DC_TOL     = 1.0e-7_dp
    real(dp),     parameter :: V_NR_TOL     = 1.0e-5_dp
    real(dp),     parameter :: V_DIVERGE    = 1.0e6_dp

    ! Component instances (static storage, zero heap allocation)
    type(resistor_t),    save :: r_in, r_g1, r_g2, r_bias, r_tail, r_p1, r_p2
    type(resistor_t),    save :: r_pres_gnd, r_pres_r, r_nfb
    type(resistor_t),    save :: r_gl1, r_gs1, r_sc1, r_gl2, r_gs2, r_sc2
    type(resistor_t),    save :: r_ct, r_spk
    type(capacitor_t),   save :: c_in, c_g2, c_pres, c_cp1, c_cp2
    type(ecc83_t),       save :: v_pi1, v_pi2
    type(tube_6l6_t),    save :: q1, q2
    type(transformer_t), save :: ot

    ! Solver configuration and persistent state
    integer(i32), save :: os_factor_s = 4_i32
    integer(i32), save :: cap_mode_s  = CAP_TRAP
    real(dp),     save :: fs_hz_s     = 48000.0_dp
    real(dp),     save :: dt_sub_s    = 1.0_dp / (48000.0_dp * 4.0_dp)
    real(dp),     save :: drive_v_s   = 10.0_dp
    real(dp),     save :: out_trim_s  = 0.03_dp
    real(dp),     save :: v_in_prev_s = 0.0_dp

    ! Dual-rate B+ sag state
    real(dp), save :: v_tx_s    = V_TX_SI
    real(dp), save :: r_sag_s   = R_SAG_SI
    real(dp), save :: v_bplus_s = 450.0_dp
    real(dp), save :: lam_sat_s = 0.70_dp
    real(dp), save :: mm_s      = 0.0_dp

    ! Last converged node vector
    real(dp), save :: vp_prev(NP) = 0.0_dp

    ! DC operating-point snapshot (V, A, Wb)
    real(dp), save :: dc_bplus_s = 0.0_dp
    real(dp), save :: dc_pi_p1_s = 0.0_dp
    real(dp), save :: dc_q1_ip_s = 0.0_dp
    real(dp), save :: dc_q2_ip_s = 0.0_dp
    real(dp), save :: dc_flux_s  = 0.0_dp

    ! Convergence stats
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

    ! Realign all 4 tube grid-diode NR anchors without wiping reactive cap/OT states.
    subroutine reset_grid_diodes(v_ref)
        real(dp), intent(in) :: v_ref(NP)

        call sidiode_reset(v_pi1%grid_diode, v_ref(P_G1) - v_ref(P_K))
        call sidiode_reset(v_pi2%grid_diode, v_ref(P_G2) - v_ref(P_K))
        call sidiode_reset(q1%grid_diode,    v_ref(Q1_G))
        call sidiode_reset(q2%grid_diode,    v_ref(Q2_G))
    end subroutine reset_grid_diodes

    ! Stamp all linear resistors and Norton DC/input rail sources.
    subroutine stamp_static_parts(G, rhs, i_in, v_bp)
        real(dp), intent(inout) :: G(NP, NP)
        real(dp), intent(inout) :: rhs(NP)
        real(dp), intent(in)    :: i_in, v_bp

        real(dp) :: v_pi_rail

        v_pi_rail = PI_RATIO * v_bp

        call resistor_stamp(r_in,       G, NP)
        call resistor_stamp(r_g1,       G, NP)
        call resistor_stamp(r_g2,       G, NP)
        call resistor_stamp(r_bias,     G, NP)
        call resistor_stamp(r_tail,     G, NP)
        call resistor_stamp(r_p1,       G, NP)
        call resistor_stamp(r_p2,       G, NP)
        call resistor_stamp(r_pres_gnd, G, NP)
        call resistor_stamp(r_pres_r,   G, NP)
        call resistor_stamp(r_nfb,      G, NP)
        call resistor_stamp(r_gl1,      G, NP)
        call resistor_stamp(r_gs1,      G, NP)
        call resistor_stamp(r_sc1,      G, NP)
        call resistor_stamp(r_gl2,      G, NP)
        call resistor_stamp(r_gs2,      G, NP)
        call resistor_stamp(r_sc2,      G, NP)
        call resistor_stamp(r_ct,       G, NP)
        call resistor_stamp(r_spk,      G, NP)

        call stamp_current_source(rhs, NP, 0_i32, P_IN,  i_in)
        call stamp_current_source(rhs, NP, 0_i32, P_P1,  v_pi_rail * r_p1%g)
        call stamp_current_source(rhs, NP, 0_i32, P_P2,  v_pi_rail * r_p2%g)
        call stamp_current_source(rhs, NP, 0_i32, Q1_G0, V_BIAS_NEG * r_gl1%g)
        call stamp_current_source(rhs, NP, 0_i32, Q2_G0, V_BIAS_NEG * r_gl2%g)
        call stamp_current_source(rhs, NP, 0_i32, Q1_S,  v_bp * r_sc1%g)
        call stamp_current_source(rhs, NP, 0_i32, Q2_S,  v_bp * r_sc2%g)
        call stamp_current_source(rhs, NP, 0_i32, N_BCT, v_bp * r_ct%g)
    end subroutine stamp_static_parts

    ! Compute total instantaneous DC current drawn from the main B+ reservoir (A).
    function measure_bplus_draw(v_sol) result(i_draw)
        real(dp), intent(in) :: v_sol(NP)
        real(dp) :: i_draw

        i_draw = tube_6l6_plate_current(q1, v_sol, NP)  + &
                 tube_6l6_screen_current(q1, v_sol, NP) + &
                 tube_6l6_plate_current(q2, v_sol, NP)  + &
                 tube_6l6_screen_current(q2, v_sol, NP) + &
                 ecc83_plate_current(v_pi1, v_sol, NP)  + &
                 ecc83_plate_current(v_pi2, v_sol, NP)

        if (.not. (i_draw > 0.0_dp)) i_draw = 0.0_dp
    end function measure_bplus_draw

    ! Solve coupled DC operating point of PI + 6L6 pair + OT + B+ sag equilibrium.
    subroutine solve_all_dc()
        real(dp)     :: G(NP, NP), rhs(NP), vg(NP), vn(NP)
        real(dp)     :: max_dv, dv, alpha, i_draw, v_bp_target
        integer(i32) :: outer, iter, i, info
        logical      :: lim1, lim2, lim3, lim4, any_lim, inner_ok, fin

        ! Initial guess near expected Class AB operating point
        v_bplus_s = clamp_val(v_tx_s - 0.090_dp * r_sag_s, 200.0_dp, 500.0_dp, 440.0_dp)

        vg          = 0.0_dp
        vg(P_KBIAS) = 32.0_dp
        vg(P_G1)    = 32.0_dp
        vg(P_G2)    = 32.0_dp
        vg(P_K)     = 33.0_dp
        vg(P_P1)    = 285.0_dp
        vg(P_P2)    = 265.0_dp
        vg(Q1_G0)   = V_BIAS_NEG
        vg(Q1_G)    = V_BIAS_NEG
        vg(Q2_G0)   = V_BIAS_NEG
        vg(Q2_G)    = V_BIAS_NEG
        vg(Q1_P)    = v_bplus_s - 3.0_dp
        vg(Q2_P)    = v_bplus_s - 3.0_dp
        vg(Q1_S)    = v_bplus_s - 3.0_dp
        vg(Q2_S)    = v_bplus_s - 3.0_dp
        vg(N_BCT)   = v_bplus_s - 1.0_dp

        inner_ok = .false.

        do outer = 1_i32, MAX_DC_OUTER
            call reset_grid_diodes(vg)
            inner_ok = .false.

            do iter = 1_i32, MAX_DC_ITERS
                call clear_system(G, rhs, NP)
                call stamp_static_parts(G, rhs, 0.0_dp, v_bplus_s)

                ! dt = 0.0 leaves all capacitors open and pins OT EMF e = 0 V
                call ecc83_stamp(v_pi1, G, rhs, NP, vg, 0.0_dp, cap_mode_s, lim1)
                call ecc83_stamp(v_pi2, G, rhs, NP, vg, 0.0_dp, cap_mode_s, lim2)
                call tube_6l6_stamp(q1, G, rhs, NP, vg, 0.0_dp, cap_mode_s, lim3)
                call tube_6l6_stamp(q2, G, rhs, NP, vg, 0.0_dp, cap_mode_s, lim4)
                call transformer_stamp(ot, G, rhs, NP, vg, 0.0_dp, cap_mode_s)
                any_lim = lim1 .or. lim2 .or. lim3 .or. lim4

                call solve_linear(G, rhs, vn, NP, info)
                if (info /= 0_i32) exit

                fin    = .true.
                max_dv = 0.0_dp
                do i = 1_i32, NP
                    if (.not. (abs(vn(i)) < V_DIVERGE)) then
                        fin = .false.
                        exit
                    end if
                    dv = abs(vn(i) - vg(i))
                    if (dv > max_dv) max_dv = dv
                end do
                if (.not. fin) exit

                alpha = 1.0_dp / (1.0_dp + max_dv / 15.0_dp)
                do i = 1_i32, NP
                    vg(i) = vg(i) + alpha * (vn(i) - vg(i))
                end do

                if (max_dv <= V_DC_TOL .and. .not. any_lim) then
                    inner_ok = .true.
                    exit
                end if
            end do

            if (.not. inner_ok) exit

            i_draw      = measure_bplus_draw(vg)
            v_bp_target = clamp_val(v_tx_s - i_draw * r_sag_s, 200.0_dp, 500.0_dp, v_bplus_s)
            if (abs(v_bp_target - v_bplus_s) < 1.0e-3_dp) then
                v_bplus_s = v_bp_target
                exit
            end if
            v_bplus_s = v_bplus_s + 0.5_dp * (v_bp_target - v_bplus_s)
        end do

        if (.not. inner_ok) fail_count_s = fail_count_s + 1_i32

        ! Preload every reactive state and OT equilibrium flux (handles mismatched 6L6s)
        call capacitor_reset(c_in,   vg(P_IN)   - vg(P_G1))
        call capacitor_reset(c_g2,   vg(P_G2)   - vg(P_FB))
        call capacitor_reset(c_pres, vg(P_PRES))
        call capacitor_reset(c_cp1,  vg(P_P1)   - vg(Q1_G0))
        call capacitor_reset(c_cp2,  vg(P_P2)   - vg(Q2_G0))
        call ecc83_reset(v_pi1, vg, NP)
        call ecc83_reset(v_pi2, vg, NP)
        call tube_6l6_reset(q1, vg, NP)
        call tube_6l6_reset(q2, vg, NP)
        call transformer_reset(ot, vg, NP)

        vp_prev    = vg
        dc_bplus_s = v_bplus_s
        dc_pi_p1_s = vg(P_P1)
        dc_q1_ip_s = tube_6l6_plate_current(q1, vg, NP)
        dc_q2_ip_s = tube_6l6_plate_current(q2, vg, NP)
        dc_flux_s  = transformer_flux(ot)
    end subroutine solve_all_dc

    ! Initialize power-amp parts with default Silicon / Modern voicing.
    ! Exact same 5-argument ABI signature as clipper_init, triode_init, preamp_init.
    subroutine poweramp_init(fs_hz, os_factor, cap_mode, drive_v, out_trim) &
            bind(C, name="poweramp_init")
        real(dp),     value, intent(in) :: fs_hz, drive_v, out_trim
        integer(i32), value, intent(in) :: os_factor, cap_mode

        fs_hz_s    = clamp_val(fs_hz,    8000.0_dp, 384000.0_dp, 48000.0_dp)
        drive_v_s  = clamp_val(drive_v,  0.05_dp,   50.0_dp,     10.0_dp)
        out_trim_s = clamp_val(out_trim, 1.0e-5_dp, 10.0_dp,     0.03_dp)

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

        ! Resistors (Ohms)
        call resistor_init(r_in,       P_IN,    0_i32,   10000.0_dp)
        call resistor_init(r_g1,       P_G1,    P_KBIAS, 1000000.0_dp)
        call resistor_init(r_g2,       P_G2,    P_KBIAS, 1000000.0_dp)
        call resistor_init(r_bias,     P_K,     P_KBIAS, 680.0_dp)
        call resistor_init(r_tail,     P_KBIAS, 0_i32,   15000.0_dp)
        call resistor_init(r_p1,       P_P1,    0_i32,   82000.0_dp)
        call resistor_init(r_p2,       P_P2,    0_i32,   100000.0_dp)
        call resistor_init(r_pres_gnd, P_FB,    0_i32,   4700.0_dp)
        call resistor_init(r_pres_r,   P_FB,    P_PRES,  4100.0_dp)
        call resistor_init(r_nfb,      N_OUT,   P_FB,    47000.0_dp)
        call resistor_init(r_gl1,      Q1_G0,   0_i32,   220000.0_dp)
        call resistor_init(r_gs1,      Q1_G0,   Q1_G,    1500.0_dp)
        call resistor_init(r_sc1,      Q1_S,    0_i32,   1000.0_dp)
        call resistor_init(r_gl2,      Q2_G0,   0_i32,   220000.0_dp)
        call resistor_init(r_gs2,      Q2_G0,   Q2_G,    1500.0_dp)
        call resistor_init(r_sc2,      Q2_S,    0_i32,   1000.0_dp)
        call resistor_init(r_ct,       N_BCT,   0_i32,   10.0_dp)
        call resistor_init(r_spk,      N_OUT,   0_i32,   8.0_dp)

        ! Capacitors (microfarads)
        call capacitor_init(c_in,   P_IN,   P_G1,  0.022_dp)
        call capacitor_init(c_g2,   P_G2,   P_FB,  0.1_dp)
        call capacitor_init(c_pres, P_PRES, 0_i32, 0.022_dp)
        call capacitor_init(c_cp1,  P_P1,   Q1_G0, 0.047_dp)
        call capacitor_init(c_cp2,  P_P2,   Q2_G0, 0.047_dp)

        ! Phase inverter 12AX7 halves
        call ecc83_init(v_pi1, P_P1, P_G1, P_K, 1.0_dp)
        call ecc83_init(v_pi2, P_P2, P_G2, P_K, 1.0_dp)

        ! Default Modern voicing: Silicon rectifier, crisp Presence, 0.70 Wb OT iron
        call poweramp_set_voicing(0.60_dp, 47000.0_dp, 0.70_dp, 0.0_dp, RECT_SILICON)
    end subroutine poweramp_init

    ! Set power-amp voicing parameters (4 floats in xmm0..xmm3, rect_mode in edi).
    !   presence  : 0.0..1.0 (0 = dark flat NFB, 1 = heavy HF NFB bypass)
    !   nfb_r     : global feedback resistor in Ohms (47k tight, 100k loose, 1e7 off)
    !   lam_sat   : OT saturation flux linkage in Wb (0.6-0.9 bloom, 0.0 linear)
    !   mismatch  : 0.0..0.35 (scales Q2 k_health to 1.0 - mismatch)
    !   rect_mode : 0 = Silicon diodes (RECT_SILICON), 1 = 5U4GB tube (RECT_TUBE)
    subroutine poweramp_set_voicing(presence, nfb_r, lam_sat, mismatch, rect_mode) &
            bind(C, name="poweramp_set_voicing")
        real(dp),     value, intent(in) :: presence, nfb_r, lam_sat, mismatch
        integer(i32), value, intent(in) :: rect_mode

        real(dp) :: p_val, nfb_val, pres_ohms, inv_p

        p_val     = clamp_val(presence, 0.0_dp,    1.0_dp,  0.60_dp)
        nfb_val   = clamp_val(nfb_r,    1000.0_dp, 1.0e7_dp, 47000.0_dp)
        lam_sat_s = clamp_val(lam_sat,  0.0_dp,    10.0_dp, 0.70_dp)
        mm_s      = clamp_val(mismatch, 0.0_dp,    0.35_dp, 0.0_dp)

        if (rect_mode == RECT_TUBE) then
            v_tx_s  = V_TX_TUBE
            r_sag_s = R_SAG_TUBE
        else
            v_tx_s  = V_TX_SI
            r_sag_s = R_SAG_SI
        end if

        inv_p     = 1.0_dp - p_val
        pres_ohms = 100.0_dp + (inv_p * inv_p) * 25000.0_dp
        call resistor_set_value(r_pres_r, pres_ohms)
        call resistor_set_value(r_nfb,    nfb_val)

        ! Re-init 6L6GC pair (for mismatch) and OT core (for lam_sat)
        call tube_6l6_init(q1, Q1_P, Q1_S, Q1_G, 0_i32, 1.0_dp)
        call tube_6l6_init(q2, Q2_P, Q2_S, Q2_G, 0_i32, 1.0_dp - mm_s)
        call transformer_init(ot, Q1_P, N_BCT, Q2_P, N_OUT, 0_i32, N_E, &
                              4000.0_dp, 8.0_dp, 20.0_dp, lam_sat_s)

        v_in_prev_s      = 0.0_dp
        max_iters_s      = 0_i32
        fail_count_s     = 0_i32
        total_substeps_s = 0_c_int64_t
        total_iters_s    = 0_c_int64_t

        call solve_all_dc()
    end subroutine poweramp_set_voicing

    ! Solve one oversampled substep of the coupled 20-unknown power amp.
    subroutine step_power(v_in, v_out)
        real(dp), intent(in)  :: v_in
        real(dp), intent(out) :: v_out

        real(dp)     :: G(NP, NP), rhs(NP), vg(NP), vn(NP)
        real(dp)     :: i_in, max_dv, dv, i_draw, a_sag
        integer(i32) :: iter, iters_used, i, info
        logical      :: lim1, lim2, lim3, lim4, any_lim, ok, fin

        i_in       = v_in * r_in%g
        vg         = vp_prev
        ok         = .false.
        iters_used = MAX_NR_ITERS
        total_substeps_s = total_substeps_s + 1_c_int64_t

        do iter = 1_i32, MAX_NR_ITERS
            iters_used = iter
            call clear_system(G, rhs, NP)
            call stamp_static_parts(G, rhs, i_in, v_bplus_s)

            call capacitor_stamp(c_in,   G, rhs, NP, dt_sub_s, cap_mode_s)
            call capacitor_stamp(c_g2,   G, rhs, NP, dt_sub_s, cap_mode_s)
            call capacitor_stamp(c_pres, G, rhs, NP, dt_sub_s, cap_mode_s)
            call capacitor_stamp(c_cp1,  G, rhs, NP, dt_sub_s, cap_mode_s)
            call capacitor_stamp(c_cp2,  G, rhs, NP, dt_sub_s, cap_mode_s)

            call ecc83_stamp(v_pi1, G, rhs, NP, vg, dt_sub_s, cap_mode_s, lim1)
            call ecc83_stamp(v_pi2, G, rhs, NP, vg, dt_sub_s, cap_mode_s, lim2)
            call tube_6l6_stamp(q1, G, rhs, NP, vg, dt_sub_s, cap_mode_s, lim3)
            call tube_6l6_stamp(q2, G, rhs, NP, vg, dt_sub_s, cap_mode_s, lim4)
            call transformer_stamp(ot, G, rhs, NP, vg, dt_sub_s, cap_mode_s)
            any_lim = lim1 .or. lim2 .or. lim3 .or. lim4

            call solve_linear(G, rhs, vn, NP, info)
            if (info /= 0_i32) exit

            fin    = .true.
            max_dv = 0.0_dp
            do i = 1_i32, NP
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
            call capacitor_commit(c_in,   vg, NP, dt_sub_s, cap_mode_s)
            call capacitor_commit(c_g2,   vg, NP, dt_sub_s, cap_mode_s)
            call capacitor_commit(c_pres, vg, NP, dt_sub_s, cap_mode_s)
            call capacitor_commit(c_cp1,  vg, NP, dt_sub_s, cap_mode_s)
            call capacitor_commit(c_cp2,  vg, NP, dt_sub_s, cap_mode_s)
            call ecc83_commit(v_pi1, vg, NP, dt_sub_s, cap_mode_s)
            call ecc83_commit(v_pi2, vg, NP, dt_sub_s, cap_mode_s)
            call tube_6l6_commit(q1, vg, NP, dt_sub_s, cap_mode_s)
            call tube_6l6_commit(q2, vg, NP, dt_sub_s, cap_mode_s)
            call transformer_commit(ot, vg, NP, dt_sub_s, cap_mode_s)
            vp_prev = vg

            ! Dual-rate Backward Euler B+ reservoir sag update
            i_draw    = measure_bplus_draw(vg)
            a_sag     = dt_sub_s / C_RES_F
            v_bplus_s = (v_bplus_s + a_sag * (v_tx_s / r_sag_s - i_draw)) / &
                        (1.0_dp + a_sag / r_sag_s)
            v_bplus_s = clamp_val(v_bplus_s, 200.0_dp, 500.0_dp, v_tx_s)
        else
            fail_count_s = fail_count_s + 1_i32
            call reset_grid_diodes(vp_prev)
        end if

        v_out = vp_prev(N_OUT)
    end subroutine step_power

    ! Process an in-place mono float32 buffer of length n_samples.
    subroutine poweramp_process(buf, n_samples) bind(C, name="poweramp_process")
        integer(i32),  value, intent(in)    :: n_samples
        real(c_float),        intent(inout) :: buf(n_samples)

        integer(i32) :: i, k
        real(dp)     :: v_in_target, v_sub, frac, inv_os, v_sub_out, v_sum, scaled

        if (n_samples <= 0_i32) return
        inv_os = 1.0_dp / real(os_factor_s, dp)

        do i = 1_i32, n_samples
            v_in_target = real(buf(i), dp) * drive_v_s
            v_sum       = 0.0_dp

            do k = 1_i32, os_factor_s
                frac  = real(k, dp) * inv_os
                v_sub = v_in_prev_s + (v_in_target - v_in_prev_s) * frac
                call step_power(v_sub, v_sub_out)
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
    end subroutine poweramp_process

    ! Retrieve NR convergence stats.
    subroutine poweramp_get_stats(max_iters, fail_count, total_substeps, total_iters) &
            bind(C, name="poweramp_get_stats")
        integer(i32),       intent(out) :: max_iters, fail_count
        integer(c_int64_t), intent(out) :: total_substeps, total_iters

        max_iters      = max_iters_s
        fail_count     = fail_count_s
        total_substeps = total_substeps_s
        total_iters    = total_iters_s
    end subroutine poweramp_get_stats

    ! Retrieve DC snapshot (V, A, Wb) to verify bias, 6L6 match, and core flux.
    subroutine poweramp_get_dc(v_bplus, v_pi_p1, q1_ip, q2_ip, flux_dc) &
            bind(C, name="poweramp_get_dc")
        real(dp), intent(out) :: v_bplus, v_pi_p1, q1_ip, q2_ip, flux_dc

        v_bplus = dc_bplus_s
        v_pi_p1 = dc_pi_p1_s
        q1_ip   = dc_q1_ip_s
        q2_ip   = dc_q2_ip_s
        flux_dc = dc_flux_s
    end subroutine poweramp_get_dc

end module poweramp_mod
