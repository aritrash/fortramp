module tube_6l6_mod
    use mna_core,      only: dp, i32, stamp_current_source
    use capacitor_mod, only: capacitor_t, capacitor_init, capacitor_reset, &
                             capacitor_stamp, capacitor_commit
    use sidiode_mod,   only: sidiode_t, sidiode_init_custom, sidiode_reset, &
                             sidiode_stamp, sidiode_current
    implicit none

    private
    public :: tube_6l6_t
    public :: tube_6l6_init
    public :: tube_6l6_init_custom
    public :: tube_6l6_reset
    public :: tube_6l6_eval
    public :: tube_6l6_stamp
    public :: tube_6l6_commit
    public :: tube_6l6_plate_current
    public :: tube_6l6_screen_current
    public :: tube_6l6_grid_current

    ! Typical approximate Koren-style fit constants for a 6L6GC beam tetrode.
    ! Convention used here: BOTH Ip and Ig2 include the factor 2.0 (matching
    ! Koren's PWR + PWRS form for E1 > 0). If importing a SPICE sheet where
    ! G2 omits that factor of 2, double KG2 before calling init_custom.
    real(dp), parameter :: MU_6L6  = 8.7_dp
    real(dp), parameter :: EX_6L6  = 1.35_dp
    real(dp), parameter :: KG1_6L6 = 1460.0_dp
    real(dp), parameter :: KG2_6L6 = 15520.0_dp
    real(dp), parameter :: KP_6L6  = 48.0_dp
    real(dp), parameter :: KVB_6L6 = 12.0_dp

    ! Typical approximate 6L6GC inter-electrode capacitances (in uF):
    !   Cg1p ~ 0.6 pF, Cg1k ~ 10 pF (lumps input + grid-screen cap), Cpk ~ 6.5 pF
    real(dp), parameter :: CG1P_6L6_UF = 0.6e-6_dp
    real(dp), parameter :: CG1K_6L6_UF = 10.0e-6_dp
    real(dp), parameter :: CPK_6L6_UF  = 6.5e-6_dp

    ! Control-grid-to-cathode diode fit for positive-grid overdrive compression:
    !   Is = 10 nA (~2 mV drop on a 220 kOhm grid leak), n = 2.5
    real(dp), parameter :: IG_IS_6L6 = 1.0e-8_dp
    real(dp), parameter :: IG_N_6L6  = 2.5_dp

    ! Small leakage conductance for numerical safety in cutoff
    real(dp), parameter :: G_MIN_TUBE = 1.0e-12_dp

    ! Safe softplus thresholds: exp(-80) ~ 1.8e-35, exp(-30) ~ 9.3e-14
    real(dp), parameter :: X_MAX_SOFT = 30.0_dp
    real(dp), parameter :: X_MIN_SOFT = -80.0_dp

    real(dp), parameter :: K_HEALTH_MIN = 0.05_dp
    real(dp), parameter :: K_HEALTH_MAX = 2.0_dp

    type :: tube_6l6_t
        integer(i32) :: np  = 0_i32   ! Plate node index (0 = ground)
        integer(i32) :: ng2 = 0_i32   ! Screen grid node index (0 = ground)
        integer(i32) :: ng1 = 0_i32   ! Control grid node index (0 = ground)
        integer(i32) :: nk  = 0_i32   ! Cathode node index (0 = ground)

        ! Koren beam-tetrode parameters
        real(dp) :: mu       = MU_6L6
        real(dp) :: ex       = EX_6L6
        real(dp) :: kg1      = KG1_6L6
        real(dp) :: kg2      = KG2_6L6
        real(dp) :: kp       = KP_6L6
        real(dp) :: kvb      = KVB_6L6
        real(dp) :: k_health = 1.0_dp   ! Emission scaling (1.0 = nominal)
        real(dp) :: inv_mu   = 1.0_dp / MU_6L6
        real(dp) :: inv_kp   = 1.0_dp / KP_6L6
        real(dp) :: inv_kvb  = 1.0_dp / KVB_6L6
        real(dp) :: ex_m1    = EX_6L6 - 1.0_dp
        real(dp) :: c_p      = 2.0_dp / KG1_6L6
        real(dp) :: c_g2     = 2.0_dp / KG2_6L6
        real(dp) :: last_ip  = 0.0_dp
        real(dp) :: last_ig2 = 0.0_dp

        ! Embedded helper devices
        type(sidiode_t)   :: grid_diode
        type(capacitor_t) :: cg1p       ! Plate        <-> Control grid
        type(capacitor_t) :: cg1k       ! Control grid <-> Cathode
        type(capacitor_t) :: cpk        ! Plate        <-> Cathode
    end type tube_6l6_t

contains

    ! Wire a standard 6L6GC beam tetrode between (plate, screen, grid1, cathode).
    ! Single tuning parameter: k_health (1.0 = nominal; offset two tubes for mismatch).
    subroutine tube_6l6_init(t, np, ng2, ng1, nk, k_health)
        type(tube_6l6_t), intent(out) :: t
        integer(i32),     intent(in)  :: np, ng2, ng1, nk
        real(dp),         intent(in)  :: k_health

        call tube_6l6_init_custom(t, np, ng2, ng1, nk, MU_6L6, EX_6L6, &
                                  KG1_6L6, KG2_6L6, KP_6L6, KVB_6L6, k_health)
    end subroutine tube_6l6_init

    ! Escape hatch for alternate 6L6/EL34/KT88 fits (keep matched parameter sets together).
    subroutine tube_6l6_init_custom(t, np, ng2, ng1, nk, mu, ex, kg1, kg2, kp, kvb, k_health)
        type(tube_6l6_t), intent(out) :: t
        integer(i32),     intent(in)  :: np, ng2, ng1, nk
        real(dp),         intent(in)  :: mu, ex, kg1, kg2, kp, kvb, k_health

        real(dp) :: kh_safe

        if (k_health >= K_HEALTH_MIN .and. k_health <= K_HEALTH_MAX) then
            kh_safe = k_health
        else if (k_health < K_HEALTH_MIN) then
            kh_safe = K_HEALTH_MIN
        else if (k_health > K_HEALTH_MAX) then
            kh_safe = K_HEALTH_MAX
        else
            kh_safe = 1.0_dp
        end if

        t%np       = np
        t%ng2      = ng2
        t%ng1      = ng1
        t%nk       = nk
        t%k_health = kh_safe

        if (mu > 0.1_dp) then
            t%mu = mu
        else
            t%mu = MU_6L6
        end if

        if (ex > 1.0_dp) then
            t%ex = ex
        else
            t%ex = EX_6L6
        end if

        if (kg1 > 1.0e-3_dp) then
            t%kg1 = kg1
        else
            t%kg1 = KG1_6L6
        end if

        if (kg2 > 1.0e-3_dp) then
            t%kg2 = kg2
        else
            t%kg2 = KG2_6L6
        end if

        if (kp > 1.0e-3_dp) then
            t%kp = kp
        else
            t%kp = KP_6L6
        end if

        if (kvb > 1.0e-3_dp) then
            t%kvb = kvb
        else
            t%kvb = KVB_6L6
        end if

        t%inv_mu   = 1.0_dp / t%mu
        t%inv_kp   = 1.0_dp / t%kp
        t%inv_kvb  = 1.0_dp / t%kvb
        t%ex_m1    = t%ex - 1.0_dp
        t%c_p      = (2.0_dp * t%k_health) / t%kg1
        t%c_g2     = (2.0_dp * t%k_health) / t%kg2
        t%last_ip  = 0.0_dp
        t%last_ig2 = 0.0_dp

        call sidiode_init_custom(t%grid_diode, ng1, nk, IG_IS_6L6, IG_N_6L6)
        call capacitor_init(t%cg1p, np,  ng1, CG1P_6L6_UF)
        call capacitor_init(t%cg1k, ng1, nk,  CG1K_6L6_UF)
        call capacitor_init(t%cpk,  np,  nk,  CPK_6L6_UF)
    end subroutine tube_6l6_init_custom

    ! Preload parasitic cap voltages and grid-diode NR anchor after a DC bias solve.
    subroutine tube_6l6_reset(t, v_sol, n)
        type(tube_6l6_t), intent(inout) :: t
        integer(i32),     intent(in)    :: n
        real(dp),         intent(in)    :: v_sol(n)

        real(dp) :: vp, vg1, vk

        vp  = 0.0_dp
        vg1 = 0.0_dp
        vk  = 0.0_dp
        if (t%np  > 0_i32) vp  = v_sol(t%np)
        if (t%ng1 > 0_i32) vg1 = v_sol(t%ng1)
        if (t%nk  > 0_i32) vk  = v_sol(t%nk)

        call capacitor_reset(t%cg1p, vp  - vg1)
        call capacitor_reset(t%cg1k, vg1 - vk)
        call capacitor_reset(t%cpk,  vp  - vk)
        call sidiode_reset(t%grid_diode, vg1 - vk)
    end subroutine tube_6l6_reset

    ! Evaluate Koren plate current Ip (np -> nk), screen current Ig2 (ng2 -> nk),
    ! and all analytical partial derivatives:
    !   Plate:  gp = dIp/dVpk,   gg2_p = dIp/dVg2k,   gm_p = dIp/dVg1k
    !   Screen: gg2_g2 = dIg2/dVg2k, gm_g2 = dIg2/dVg1k
    subroutine tube_6l6_eval(t, vpk, vg2k, vg1k, ip, gp, gg2_p, gm_p, ig2, gg2_g2, gm_g2)
        type(tube_6l6_t), intent(in)  :: t
        real(dp),         intent(in)  :: vpk, vg2k, vg1k
        real(dp),         intent(out) :: ip, gp, gg2_p, gm_p
        real(dp),         intent(out) :: ig2, gg2_g2, gm_g2

        real(dp) :: u, x, exp_x, ln1pe, sigma
        real(dp) :: e1, de1_dvg2, de1_dvg1, e1_pow_m1, e1_pow, df_de1
        real(dp) :: inv_vg2k, ratio, at_val, dat_dv

        ! Default cutoff state (also handles vg2k <= 0 or NaN vg2k)
        ip     = G_MIN_TUBE * vpk
        gp     = G_MIN_TUBE
        gg2_p  = 0.0_dp
        gm_p   = 0.0_dp
        ig2    = G_MIN_TUBE * vg2k
        gg2_g2 = G_MIN_TUBE
        gm_g2  = 0.0_dp

        if (.not. (vg2k > 0.0_dp)) return

        inv_vg2k = 1.0_dp / vg2k
        u        = t%inv_mu + vg1k * inv_vg2k
        x        = t%kp * u

        ! Numerically stable softplus ln(1 + exp(x)) and sigmoid derivative
        if (x > X_MAX_SOFT) then
            ln1pe    = x
            sigma    = 1.0_dp
            e1       = (vg2k * t%inv_mu) + vg1k
            de1_dvg2 = t%inv_mu
            de1_dvg1 = 1.0_dp
        else if (x >= X_MIN_SOFT) then
            exp_x    = exp(x)
            ln1pe    = log(1.0_dp + exp_x)
            sigma    = exp_x / (1.0_dp + exp_x)
            e1       = (vg2k * t%inv_kp) * ln1pe
            de1_dvg2 = (ln1pe * t%inv_kp) - sigma * (vg1k * inv_vg2k)
            de1_dvg1 = sigma
        else
            ! Handles x < -80 AND NaN vg1k safely
            return
        end if

        if (.not. (e1 > 0.0_dp)) return

        e1_pow_m1 = e1 ** t%ex_m1
        e1_pow    = e1 * e1_pow_m1
        df_de1    = t%ex * e1_pow_m1

        ! Screen-grid current remains active whenever Vg2k > 0 (even if Vpk <= 0)
        ig2    = t%c_g2 * e1_pow + G_MIN_TUBE * vg2k
        gg2_g2 = t%c_g2 * df_de1 * de1_dvg2 + G_MIN_TUBE
        gm_g2  = t%c_g2 * df_de1 * de1_dvg1
        if (gg2_g2 < G_MIN_TUBE) gg2_g2 = G_MIN_TUBE

        ! Plate current turns on smoothly via atan(Vpk / Kvb) for Vpk > 0
        if (vpk > 0.0_dp) then
            ratio  = vpk * t%inv_kvb
            at_val = atan(ratio)
            dat_dv = t%inv_kvb / (1.0_dp + ratio * ratio)

            ip    = t%c_p * e1_pow * at_val + G_MIN_TUBE * vpk
            gp    = t%c_p * e1_pow * dat_dv + G_MIN_TUBE
            gg2_p = t%c_p * df_de1 * de1_dvg2 * at_val
            gm_p  = t%c_p * df_de1 * de1_dvg1 * at_val
        end if
    end subroutine tube_6l6_eval

    ! Stamp linearized plate current, screen current, grid diode, and parasitic caps
    ! into the MNA system (caps are skipped when dt <= 0 for DC solves).
    subroutine tube_6l6_stamp(t, G, rhs, n, v_guess, dt, cap_mode, was_limited)
        type(tube_6l6_t), intent(inout) :: t
        integer(i32),     intent(in)    :: n, cap_mode
        real(dp),         intent(inout) :: G(n, n)
        real(dp),         intent(inout) :: rhs(n)
        real(dp),         intent(in)    :: v_guess(n)
        real(dp),         intent(in)    :: dt
        logical,          intent(out)   :: was_limited

        real(dp) :: vp, vg2, vg1, vk, vpk, vg2k, vg1k
        real(dp) :: ip, gp, gg2_p, gm_p, ig2, gg2_g2, gm_g2
        real(dp) :: g_sum_p, g_sum_g2, i_eq_p, i_eq_g2

        vp  = 0.0_dp
        vg2 = 0.0_dp
        vg1 = 0.0_dp
        vk  = 0.0_dp
        if (t%np  > 0_i32) vp  = v_guess(t%np)
        if (t%ng2 > 0_i32) vg2 = v_guess(t%ng2)
        if (t%ng1 > 0_i32) vg1 = v_guess(t%ng1)
        if (t%nk  > 0_i32) vk  = v_guess(t%nk)

        vpk  = vp  - vk
        vg2k = vg2 - vk
        vg1k = vg1 - vk

        call tube_6l6_eval(t, vpk, vg2k, vg1k, ip, gp, gg2_p, gm_p, ig2, gg2_g2, gm_g2)
        t%last_ip  = ip
        t%last_ig2 = ig2

        ! 1. Plate current (np -> nk):
        !    Ip ~ gp*Vp + gg2_p*Vg2 + gm_p*Vg1 - (gp + gg2_p + gm_p)*Vk - i_eq_p
        g_sum_p = gp + gg2_p + gm_p
        i_eq_p  = gp * vpk + gg2_p * vg2k + gm_p * vg1k - ip

        if (t%np > 0_i32) then
            G(t%np, t%np) = G(t%np, t%np) + gp
            if (t%ng2 > 0_i32) G(t%np, t%ng2) = G(t%np, t%ng2) + gg2_p
            if (t%ng1 > 0_i32) G(t%np, t%ng1) = G(t%np, t%ng1) + gm_p
            if (t%nk  > 0_i32) G(t%np, t%nk)  = G(t%np, t%nk)  - g_sum_p
        end if

        if (t%nk > 0_i32) then
            if (t%np  > 0_i32) G(t%nk, t%np)  = G(t%nk, t%np)  - gp
            if (t%ng2 > 0_i32) G(t%nk, t%ng2) = G(t%nk, t%ng2) - gg2_p
            if (t%ng1 > 0_i32) G(t%nk, t%ng1) = G(t%nk, t%ng1) - gm_p
            G(t%nk, t%nk) = G(t%nk, t%nk) + g_sum_p
        end if

        call stamp_current_source(rhs, n, t%nk, t%np, i_eq_p)

        ! 2. Screen-grid current (ng2 -> nk):
        !    Ig2 ~ gg2_g2*Vg2 + gm_g2*Vg1 - (gg2_g2 + gm_g2)*Vk - i_eq_g2
        g_sum_g2 = gg2_g2 + gm_g2
        i_eq_g2  = gg2_g2 * vg2k + gm_g2 * vg1k - ig2

        if (t%ng2 > 0_i32) then
            G(t%ng2, t%ng2) = G(t%ng2, t%ng2) + gg2_g2
            if (t%ng1 > 0_i32) G(t%ng2, t%ng1) = G(t%ng2, t%ng1) + gm_g2
            if (t%nk  > 0_i32) G(t%ng2, t%nk)  = G(t%ng2, t%nk)  - g_sum_g2
        end if

        if (t%nk > 0_i32) then
            if (t%ng2 > 0_i32) G(t%nk, t%ng2) = G(t%nk, t%ng2) - gg2_g2
            if (t%ng1 > 0_i32) G(t%nk, t%ng1) = G(t%nk, t%ng1) - gm_g2
            G(t%nk, t%nk) = G(t%nk, t%nk) + g_sum_g2
        end if

        call stamp_current_source(rhs, n, t%nk, t%ng2, i_eq_g2)

        ! 3. Positive control-grid conduction diode and parasitic caps
        call sidiode_stamp(t%grid_diode, G, rhs, n, v_guess, was_limited)
        call capacitor_stamp(t%cg1p, G, rhs, n, dt, cap_mode)
        call capacitor_stamp(t%cg1k, G, rhs, n, dt, cap_mode)
        call capacitor_stamp(t%cpk,  G, rhs, n, dt, cap_mode)
    end subroutine tube_6l6_stamp

    ! Commit all three parasitic capacitor states ONCE after NR converges.
    subroutine tube_6l6_commit(t, v_sol, n, dt, cap_mode)
        type(tube_6l6_t), intent(inout) :: t
        integer(i32),     intent(in)    :: n, cap_mode
        real(dp),         intent(in)    :: v_sol(n)
        real(dp),         intent(in)    :: dt

        call capacitor_commit(t%cg1p, v_sol, n, dt, cap_mode)
        call capacitor_commit(t%cg1k, v_sol, n, dt, cap_mode)
        call capacitor_commit(t%cpk,  v_sol, n, dt, cap_mode)
    end subroutine tube_6l6_commit

    ! Return plate current Ip (A, plate -> cathode) at solved node voltages v.
    function tube_6l6_plate_current(t, v, n) result(ip)
        type(tube_6l6_t), intent(in) :: t
        integer(i32),     intent(in) :: n
        real(dp),         intent(in) :: v(n)
        real(dp) :: ip, vp, vg2, vg1, vk
        real(dp) :: gp_u, gg2p_u, gmp_u, ig2_u, gg2g2_u, gmg2_u

        vp  = 0.0_dp
        vg2 = 0.0_dp
        vg1 = 0.0_dp
        vk  = 0.0_dp
        if (t%np  > 0_i32) vp  = v(t%np)
        if (t%ng2 > 0_i32) vg2 = v(t%ng2)
        if (t%ng1 > 0_i32) vg1 = v(t%ng1)
        if (t%nk  > 0_i32) vk  = v(t%nk)

        call tube_6l6_eval(t, vp - vk, vg2 - vk, vg1 - vk, &
                           ip, gp_u, gg2p_u, gmp_u, ig2_u, gg2g2_u, gmg2_u)
    end function tube_6l6_plate_current

    ! Return screen-grid current Ig2 (A, screen -> cathode) at solved node voltages v.
    function tube_6l6_screen_current(t, v, n) result(ig2)
        type(tube_6l6_t), intent(in) :: t
        integer(i32),     intent(in) :: n
        real(dp),         intent(in) :: v(n)
        real(dp) :: ig2, vp, vg2, vg1, vk
        real(dp) :: ip_u, gp_u, gg2p_u, gmp_u, gg2g2_u, gmg2_u

        vp  = 0.0_dp
        vg2 = 0.0_dp
        vg1 = 0.0_dp
        vk  = 0.0_dp
        if (t%np  > 0_i32) vp  = v(t%np)
        if (t%ng2 > 0_i32) vg2 = v(t%ng2)
        if (t%ng1 > 0_i32) vg1 = v(t%ng1)
        if (t%nk  > 0_i32) vk  = v(t%nk)

        call tube_6l6_eval(t, vp - vk, vg2 - vk, vg1 - vk, &
                           ip_u, gp_u, gg2p_u, gmp_u, ig2, gg2g2_u, gmg2_u)
    end function tube_6l6_screen_current

    ! Return control-grid conduction current Ig1 (A, grid1 -> cathode).
    function tube_6l6_grid_current(t, v, n) result(ig1)
        type(tube_6l6_t), intent(in) :: t
        integer(i32),     intent(in) :: n
        real(dp),         intent(in) :: v(n)
        real(dp) :: ig1

        ig1 = sidiode_current(t%grid_diode, v, n)
    end function tube_6l6_grid_current

end module tube_6l6_mod
