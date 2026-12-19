module ecc83_mod
    use mna_core,      only: dp, i32, stamp_current_source
    use capacitor_mod, only: capacitor_t, capacitor_init, capacitor_reset, &
                             capacitor_stamp, capacitor_commit
    use sidiode_mod,   only: sidiode_t, sidiode_init_custom, sidiode_reset, &
                             sidiode_stamp, sidiode_current
    implicit none

    private
    public :: ecc83_t
    public :: ecc83_init
    public :: ecc83_init_custom
    public :: ecc83_reset
    public :: ecc83_eval
    public :: ecc83_stamp
    public :: ecc83_commit
    public :: ecc83_plate_current
    public :: ecc83_grid_current

    ! Typical approximate Koren (1996) fit constants for a 12AX7 / ECC83
    real(dp), parameter :: MU_12AX7  = 100.0_dp
    real(dp), parameter :: EX_12AX7  = 1.4_dp
    real(dp), parameter :: KG1_12AX7 = 1060.0_dp
    real(dp), parameter :: KP_12AX7  = 600.0_dp
    real(dp), parameter :: KVB_12AX7 = 300.0_dp

    ! Typical approximate ECC83 inter-electrode capacitances (in uF for capacitor_mod)
    !   Cgp ~ 1.7 pF (creates Miller effect), Cgk ~ 1.6 pF, Cpk ~ 0.46 pF
    real(dp), parameter :: CGP_12AX7_UF = 1.7e-6_dp
    real(dp), parameter :: CGK_12AX7_UF = 1.6e-6_dp
    real(dp), parameter :: CPK_12AX7_UF = 0.46e-6_dp

    ! Grid-to-cathode diode fit:
    !   Is = 1 nA keeps reverse leak shift to ~1 mV across a 1 MOhm grid leak,
    !   while conducting ~1.0 mA around Vgk = +1.0 V (n = 2.8).
    real(dp), parameter :: IG_IS_12AX7 = 1.0e-9_dp
    real(dp), parameter :: IG_N_12AX7  = 2.8_dp

    ! Small plate-cathode leak conductance (prevents floating plate in cutoff)
    real(dp), parameter :: G_MIN_PK = 1.0e-12_dp

    ! Safe softplus thresholds: exp(-80) ~ 1.8e-35, exp(-30) ~ 9.3e-14
    real(dp), parameter :: X_MAX_SOFT = 30.0_dp
    real(dp), parameter :: X_MIN_SOFT = -80.0_dp

    real(dp), parameter :: K_HEALTH_MIN = 0.05_dp
    real(dp), parameter :: K_HEALTH_MAX = 2.0_dp

    type :: ecc83_t
        integer(i32) :: np = 0_i32   ! Plate node index (0 = ground)
        integer(i32) :: ng = 0_i32   ! Grid node index (0 = ground)
        integer(i32) :: nk = 0_i32   ! Cathode node index (0 = ground)

        ! Koren model parameters
        real(dp) :: mu       = MU_12AX7
        real(dp) :: ex       = EX_12AX7
        real(dp) :: kg1      = KG1_12AX7
        real(dp) :: kp       = KP_12AX7
        real(dp) :: kvb      = KVB_12AX7
        real(dp) :: k_health = 1.0_dp     ! Emission scaling (1.0 = nominal tube)
        real(dp) :: inv_mu   = 1.0_dp / MU_12AX7
        real(dp) :: inv_kp   = 1.0_dp / KP_12AX7
        real(dp) :: ex_m1    = EX_12AX7 - 1.0_dp
        real(dp) :: coeff_p  = 2.0_dp / KG1_12AX7
        real(dp) :: coeff_dp = (2.0_dp * EX_12AX7) / KG1_12AX7
        real(dp) :: last_ip  = 0.0_dp

        ! Embedded helper devices
        type(sidiode_t)   :: grid_diode
        type(capacitor_t) :: cgp          ! Plate <-> Grid
        type(capacitor_t) :: cgk          ! Grid  <-> Cathode
        type(capacitor_t) :: cpk          ! Plate <-> Cathode
    end type ecc83_t

contains

    ! Wire a standard 12AX7/ECC83 triode section between (plate, grid, cathode).
    ! Single tuning parameter: k_health (1.0 = nominal, <1.0 = worn, >1.0 = hot).
    subroutine ecc83_init(t, np, ng, nk, k_health)
        type(ecc83_t), intent(out) :: t
        integer(i32),  intent(in)  :: np, ng, nk
        real(dp),      intent(in)  :: k_health

        call ecc83_init_custom(t, np, ng, nk, MU_12AX7, EX_12AX7, &
                               KG1_12AX7, KP_12AX7, KVB_12AX7, k_health)
    end subroutine ecc83_init

    ! Escape hatch for alternate 12AX7 brand fits or closely related triodes
    ! (e.g. 12AT7, 12AU7, 12AY7).
    subroutine ecc83_init_custom(t, np, ng, nk, mu, ex, kg1, kp, kvb, k_health)
        type(ecc83_t), intent(out) :: t
        integer(i32),  intent(in)  :: np, ng, nk
        real(dp),      intent(in)  :: mu, ex, kg1, kp, kvb, k_health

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
        t%ng       = ng
        t%nk       = nk
        t%k_health = kh_safe

        if (mu > 0.1_dp) then
            t%mu = mu
        else
            t%mu = MU_12AX7
        end if

        if (ex > 1.0_dp) then
            t%ex = ex
        else
            t%ex = EX_12AX7
        end if

        if (kg1 > 1.0e-3_dp) then
            t%kg1 = kg1
        else
            t%kg1 = KG1_12AX7
        end if

        if (kp > 1.0e-3_dp) then
            t%kp = kp
        else
            t%kp = KP_12AX7
        end if

        if (kvb > 0.0_dp) then
            t%kvb = kvb
        else
            t%kvb = KVB_12AX7
        end if

        t%inv_mu   = 1.0_dp / t%mu
        t%inv_kp   = 1.0_dp / t%kp
        t%ex_m1    = t%ex - 1.0_dp
        t%coeff_p  = (2.0_dp * t%k_health) / t%kg1
        t%coeff_dp = t%coeff_p * t%ex
        t%last_ip  = 0.0_dp

        call sidiode_init_custom(t%grid_diode, ng, nk, IG_IS_12AX7, IG_N_12AX7)
        call capacitor_init(t%cgp, np, ng, CGP_12AX7_UF)
        call capacitor_init(t%cgk, ng, nk, CGK_12AX7_UF)
        call capacitor_init(t%cpk, np, nk, CPK_12AX7_UF)
    end subroutine ecc83_init_custom

    ! Preload parasitic cap voltages and grid-diode NR anchor after a DC bias solve.
    subroutine ecc83_reset(t, v_sol, n)
        type(ecc83_t), intent(inout) :: t
        integer(i32),  intent(in)    :: n
        real(dp),      intent(in)    :: v_sol(n)

        real(dp) :: vp, vg, vk

        vp = 0.0_dp
        vg = 0.0_dp
        vk = 0.0_dp
        if (t%np > 0_i32) vp = v_sol(t%np)
        if (t%ng > 0_i32) vg = v_sol(t%ng)
        if (t%nk > 0_i32) vk = v_sol(t%nk)

        call capacitor_reset(t%cgp, vp - vg)
        call capacitor_reset(t%cgk, vg - vk)
        call capacitor_reset(t%cpk, vp - vk)
        call sidiode_reset(t%grid_diode, vg - vk)
    end subroutine ecc83_reset

    ! Evaluate Koren triode plate current Ip (A, plate -> cathode) and analytical
    ! partial derivatives gp = dIp/dVpk (S), gm = dIp/dVgk (S).
    subroutine ecc83_eval(t, vpk, vgk, ip, gp, gm)
        type(ecc83_t), intent(in)  :: t
        real(dp),      intent(in)  :: vpk, vgk
        real(dp),      intent(out) :: ip, gp, gm

        real(dp) :: s, u, x, exp_x, ln1pe, sigma
        real(dp) :: e1, de1_dvp, de1_dvg, e1_pow_m1, did_de1, inv_s, inv_s2
        logical  :: asymp_pos

        ! Cutoff (also catches NaN vpk safely)
        if (.not. (vpk > 0.0_dp)) then
            ip = G_MIN_PK * vpk
            gp = G_MIN_PK
            gm = 0.0_dp
            return
        end if

        s     = sqrt(t%kvb + vpk * vpk)
        inv_s = 1.0_dp / s
        u     = t%inv_mu + vgk * inv_s
        x     = t%kp * u

        ! Numerically stable softplus ln(1 + exp(x)) and sigmoid derivative
        if (x > X_MAX_SOFT) then
            ln1pe     = x
            sigma     = 1.0_dp
            asymp_pos = .true.
        else if (x >= X_MIN_SOFT) then
            exp_x     = exp(x)
            ln1pe     = log(1.0_dp + exp_x)
            sigma     = exp_x / (1.0_dp + exp_x)
            asymp_pos = .false.
        else
            ! Handles x < -80 AND NaN vgk safely
            ip = G_MIN_PK * vpk
            gp = G_MIN_PK
            gm = 0.0_dp
            return
        end if

        e1 = (vpk * t%inv_kp) * ln1pe
        if (.not. (e1 > 0.0_dp)) then
            ip = G_MIN_PK * vpk
            gp = G_MIN_PK
            gm = 0.0_dp
            return
        end if

        ! Analytical partials of E1 with respect to Vpk and Vgk.
        ! In the x > 30 regime, simplify algebraically to avoid cancellation:
        !   1/mu + vgk/s - vgk*vpk^2/s^3  ==  1/mu + vgk*kvb/s^3
        inv_s2 = inv_s * inv_s
        if (asymp_pos) then
            de1_dvp = t%inv_mu + (vgk * t%kvb) * (inv_s2 * inv_s)
        else
            de1_dvp = (ln1pe * t%inv_kp) - sigma * (vgk * vpk * vpk) * (inv_s2 * inv_s)
        end if
        de1_dvg = (vpk * inv_s) * sigma

        ! Koren's SPICE form uses (PWR(E1,EX) + PWRS(E1,EX)) / KG1 = 2 * E1^EX / KG1
        e1_pow_m1 = e1 ** t%ex_m1
        did_de1   = t%coeff_dp * e1_pow_m1

        ip = t%coeff_p * (e1 * e1_pow_m1) + G_MIN_PK * vpk
        gp = did_de1 * de1_dvp + G_MIN_PK
        gm = did_de1 * de1_dvg

        if (gp < G_MIN_PK) gp = G_MIN_PK
    end subroutine ecc83_eval

    ! Stamp linearized triode plate current, grid-conduction diode, and
    ! parasitic capacitances (skipped automatically when dt <= 0 for DC solves).
    subroutine ecc83_stamp(t, G, rhs, n, v_guess, dt, cap_mode, was_limited)
        type(ecc83_t), intent(inout) :: t
        integer(i32),  intent(in)    :: n, cap_mode
        real(dp),      intent(inout) :: G(n, n)
        real(dp),      intent(inout) :: rhs(n)
        real(dp),      intent(in)    :: v_guess(n)
        real(dp),      intent(in)    :: dt
        logical,       intent(out)   :: was_limited

        real(dp) :: vp, vg, vk, vpk, vgk, ip, gp, gm, i_eq

        vp = 0.0_dp
        vg = 0.0_dp
        vk = 0.0_dp
        if (t%np > 0_i32) vp = v_guess(t%np)
        if (t%ng > 0_i32) vg = v_guess(t%ng)
        if (t%nk > 0_i32) vk = v_guess(t%nk)

        vpk = vp - vk
        vgk = vg - vk

        call ecc83_eval(t, vpk, vgk, ip, gp, gm)
        t%last_ip = ip

        ! Linearized plate current leaving np and entering nk:
        !   Ip ~ gp * Vp + gm * Vg - (gp + gm) * Vk - i_eq
        i_eq = gp * vpk + gm * vgk - ip

        if (t%np > 0_i32) then
            G(t%np, t%np) = G(t%np, t%np) + gp
            if (t%ng > 0_i32) G(t%np, t%ng) = G(t%np, t%ng) + gm
            if (t%nk > 0_i32) G(t%np, t%nk) = G(t%np, t%nk) - (gp + gm)
        end if

        if (t%nk > 0_i32) then
            if (t%np > 0_i32) G(t%nk, t%np) = G(t%nk, t%np) - gp
            if (t%ng > 0_i32) G(t%nk, t%ng) = G(t%nk, t%ng) - gm
            G(t%nk, t%nk) = G(t%nk, t%nk) + (gp + gm)
        end if

        call stamp_current_source(rhs, n, t%nk, t%np, i_eq)

        ! Grid-to-cathode diode and inter-electrode capacitances
        call sidiode_stamp(t%grid_diode, G, rhs, n, v_guess, was_limited)
        call capacitor_stamp(t%cgp, G, rhs, n, dt, cap_mode)
        call capacitor_stamp(t%cgk, G, rhs, n, dt, cap_mode)
        call capacitor_stamp(t%cpk, G, rhs, n, dt, cap_mode)
    end subroutine ecc83_stamp

    ! Commit all three parasitic capacitor states ONCE after NR converges.
    subroutine ecc83_commit(t, v_sol, n, dt, cap_mode)
        type(ecc83_t), intent(inout) :: t
        integer(i32),  intent(in)    :: n, cap_mode
        real(dp),      intent(in)    :: v_sol(n)
        real(dp),      intent(in)    :: dt

        call capacitor_commit(t%cgp, v_sol, n, dt, cap_mode)
        call capacitor_commit(t%cgk, v_sol, n, dt, cap_mode)
        call capacitor_commit(t%cpk, v_sol, n, dt, cap_mode)
    end subroutine ecc83_commit

    ! Return plate current Ip (A, plate -> cathode) at solved node voltages v.
    function ecc83_plate_current(t, v, n) result(ip)
        type(ecc83_t), intent(in) :: t
        integer(i32),  intent(in) :: n
        real(dp),      intent(in) :: v(n)
        real(dp) :: ip, vp, vg, vk, gp_u, gm_u

        vp = 0.0_dp
        vg = 0.0_dp
        vk = 0.0_dp
        if (t%np > 0_i32) vp = v(t%np)
        if (t%ng > 0_i32) vg = v(t%ng)
        if (t%nk > 0_i32) vk = v(t%nk)

        call ecc83_eval(t, vp - vk, vg - vk, ip, gp_u, gm_u)
    end function ecc83_plate_current

    ! Return grid conduction current Ig (A, grid -> cathode) at solved node voltages v.
    function ecc83_grid_current(t, v, n) result(ig)
        type(ecc83_t), intent(in) :: t
        integer(i32),  intent(in) :: n
        real(dp),      intent(in) :: v(n)
        real(dp) :: ig

        ig = sidiode_current(t%grid_diode, v, n)
    end function ecc83_grid_current

end module ecc83_mod
