module zendiode_mod
    use mna_core,    only: dp, i32, stamp_conductance, stamp_current_source
    use sidiode_mod, only: VT_300K, pnjlim, shockley_eval
    implicit none

    private
    public :: zendiode_t
    public :: zendiode_init
    public :: zendiode_init_custom
    public :: zendiode_reset
    public :: zendiode_eval
    public :: zendiode_stamp
    public :: zendiode_current

    real(dp), parameter :: SQRT2         = 1.4142135623730951_dp
    real(dp), parameter :: G_MIN_DEFAULT = 1.0e-12_dp
    real(dp), parameter :: I_LIN_DEFAULT = 10.0_dp

    ! Forward silicon junction (typical 1N4148-class small-signal curve)
    real(dp), parameter :: IS_FWD_DEFAULT = 2.52e-9_dp
    real(dp), parameter :: N_FWD_DEFAULT  = 1.752_dp

    ! Reverse Zener breakdown defaults: Ibv = 5 mA right at -Vz, nbv = 1.5
    real(dp), parameter :: I_BV_DEFAULT = 5.0e-3_dp
    real(dp), parameter :: N_BV_DEFAULT = 1.5_dp

    ! Keep Vz above forward turn-on so the two knees stay cleanly separated,
    ! up to high-voltage regulator/bias Zeners used in tube power supplies.
    real(dp), parameter :: VZ_DEFAULT = 5.1_dp
    real(dp), parameter :: VZ_MIN     = 1.8_dp
    real(dp), parameter :: VZ_MAX     = 400.0_dp

    type :: zendiode_t
        integer(i32) :: na = 0_i32   ! Anode node index (0 = ground)
        integer(i32) :: nb = 0_i32   ! Cathode node index (0 = ground)
        real(dp)     :: vz = VZ_DEFAULT

        ! Forward junction precomputed constants
        real(dp) :: is_fwd     = 0.0_dp
        real(dp) :: vte_fwd    = VT_300K
        real(dp) :: v_crit_fwd = 0.0_dp
        real(dp) :: v_lin_fwd  = 0.0_dp
        real(dp) :: i_lin_fwd  = I_LIN_DEFAULT
        real(dp) :: g_lin_fwd  = 0.0_dp

        ! Reverse breakdown junction precomputed constants (in u = -Vd - Vz)
        real(dp) :: i_bv      = I_BV_DEFAULT
        real(dp) :: vte_bv    = VT_300K
        real(dp) :: v_crit_bv = 0.0_dp
        real(dp) :: v_lin_bv  = 0.0_dp
        real(dp) :: i_lin_bv  = I_LIN_DEFAULT
        real(dp) :: g_lin_bv  = 0.0_dp
        real(dp) :: i_rev_off = 0.0_dp   ! Offset so reverse current = 0 at Vd = 0

        real(dp) :: g_min     = G_MIN_DEFAULT
        real(dp) :: v_prev_nr = 0.0_dp   ! Previous NR junction voltage (Va - Vb)
    end type zendiode_t

contains

    ! Wire a Zener diode between anode na and cathode nb with single parameter
    ! vz_volts (breakdown voltage in Volts at 5 mA test current).
    subroutine zendiode_init(z, na, nb, vz_volts)
        type(zendiode_t), intent(out) :: z
        integer(i32),     intent(in)  :: na, nb
        real(dp),         intent(in)  :: vz_volts

        call zendiode_init_custom(z, na, nb, vz_volts, I_BV_DEFAULT, N_BV_DEFAULT)
    end subroutine zendiode_init

    ! Escape hatch for specifying custom reverse breakdown knee (Ibv in A, nbv >= 0.5).
    subroutine zendiode_init_custom(z, na, nb, vz_volts, i_bv, n_bv)
        type(zendiode_t), intent(out) :: z
        integer(i32),     intent(in)  :: na, nb
        real(dp),         intent(in)  :: vz_volts, i_bv, n_bv

        real(dp) :: vz_safe, ibv_safe, nbv_safe, exp_lin, g_unused

        ! Ordered checks trap NaN into the else branch cleanly
        if (vz_volts >= VZ_MIN .and. vz_volts <= VZ_MAX) then
            vz_safe = vz_volts
        else if (vz_volts < VZ_MIN) then
            vz_safe = VZ_MIN
        else if (vz_volts > VZ_MAX) then
            vz_safe = VZ_MAX
        else
            vz_safe = VZ_DEFAULT
        end if

        if (i_bv >= 1.0e-12_dp .and. i_bv <= 1.0_dp) then
            ibv_safe = i_bv
        else if (i_bv < 1.0e-12_dp) then
            ibv_safe = 1.0e-12_dp
        else if (i_bv > 1.0_dp) then
            ibv_safe = 1.0_dp
        else
            ibv_safe = I_BV_DEFAULT
        end if

        if (n_bv >= 0.5_dp .and. n_bv <= 10.0_dp) then
            nbv_safe = n_bv
        else if (n_bv < 0.5_dp) then
            nbv_safe = 0.5_dp
        else if (n_bv > 10.0_dp) then
            nbv_safe = 10.0_dp
        else
            nbv_safe = N_BV_DEFAULT
        end if

        z%na        = na
        z%nb        = nb
        z%vz        = vz_safe
        z%g_min     = G_MIN_DEFAULT
        z%v_prev_nr = 0.0_dp

        ! Forward silicon junction setup
        z%is_fwd     = IS_FWD_DEFAULT
        z%vte_fwd    = N_FWD_DEFAULT * VT_300K
        z%v_crit_fwd = z%vte_fwd * log(z%vte_fwd / (SQRT2 * z%is_fwd))
        if (z%v_crit_fwd < 2.0_dp * z%vte_fwd) z%v_crit_fwd = 2.0_dp * z%vte_fwd

        exp_lin     = I_LIN_DEFAULT / z%is_fwd + 1.0_dp
        z%v_lin_fwd = z%vte_fwd * log(exp_lin)
        z%i_lin_fwd = z%is_fwd * (exp_lin - 1.0_dp)
        z%g_lin_fwd = (z%is_fwd / z%vte_fwd) * exp_lin

        ! Reverse breakdown junction setup in shifted coordinate u = -Vd - Vz
        z%i_bv      = ibv_safe
        z%vte_bv    = nbv_safe * VT_300K
        z%v_crit_bv = z%vte_bv * log(z%vte_bv / (SQRT2 * z%i_bv))
        if (z%v_crit_bv < 2.0_dp * z%vte_bv) z%v_crit_bv = 2.0_dp * z%vte_bv

        exp_lin    = I_LIN_DEFAULT / z%i_bv + 1.0_dp
        z%v_lin_bv = z%vte_bv * log(exp_lin)
        z%i_lin_bv = z%i_bv * (exp_lin - 1.0_dp)
        z%g_lin_bv = (z%i_bv / z%vte_bv) * exp_lin

        ! Evaluate reverse helper at Vd = 0 (u = -Vz) so reverse leakage cancels to 0 at 0 V
        call shockley_eval(-z%vz, z%i_bv, z%vte_bv, z%v_lin_bv, &
                           z%i_lin_bv, z%g_lin_bv, 0.0_dp, z%i_rev_off, g_unused)
    end subroutine zendiode_init_custom

    ! Preload NR limiting anchor voltage (call after DC solve or rollback).
    subroutine zendiode_reset(z, v_init)
        type(zendiode_t), intent(inout) :: z
        real(dp),         intent(in)    :: v_init

        z%v_prev_nr = v_init
    end subroutine zendiode_reset

    ! Evaluate total Zener current i_d (A, anode -> cathode) and slope g_d = di/dv (S).
    subroutine zendiode_eval(z, v, i_d, g_d)
        type(zendiode_t), intent(in)  :: z
        real(dp),         intent(in)  :: v
        real(dp),         intent(out) :: i_d, g_d

        real(dp) :: i_fwd, g_fwd, u, i_aux, g_aux

        call shockley_eval(v, z%is_fwd, z%vte_fwd, z%v_lin_fwd, &
                           z%i_lin_fwd, z%g_lin_fwd, 0.0_dp, i_fwd, g_fwd)

        u = -v - z%vz
        call shockley_eval(u, z%i_bv, z%vte_bv, z%v_lin_bv, &
                           z%i_lin_bv, z%g_lin_bv, 0.0_dp, i_aux, g_aux)

        ! Chain rule: d/dv[-f(-v - Vz)] = +f'(-v - Vz), keeping g_d strictly positive
        i_d = i_fwd - (i_aux - z%i_rev_off) + z%g_min * v
        g_d = g_fwd + g_aux + z%g_min
    end subroutine zendiode_eval

    ! Stamp linearized Zener companion model into G and rhs for one NR step.
    subroutine zendiode_stamp(z, G, rhs, n, v_guess, was_limited)
        type(zendiode_t), intent(inout) :: z
        integer(i32),     intent(in)    :: n
        real(dp),         intent(inout) :: G(n, n)
        real(dp),         intent(inout) :: rhs(n)
        real(dp),         intent(in)    :: v_guess(n)
        logical,          intent(out)   :: was_limited

        real(dp) :: va, vb, v_raw, v_lim_fwd, u_raw, u_old, u_lim
        real(dp) :: v_lim, i_d, g_d, i_eq
        logical  :: lim_fwd, lim_rev

        va = 0.0_dp
        vb = 0.0_dp
        if (z%na > 0_i32) va = v_guess(z%na)
        if (z%nb > 0_i32) vb = v_guess(z%nb)
        v_raw = va - vb

        ! Limit forward knee (Vd > 0) and reverse knee (u = -Vd - Vz > 0) independently
        call pnjlim(v_raw, z%v_prev_nr, z%vte_fwd, z%v_crit_fwd, v_lim_fwd, lim_fwd)

        u_raw = -v_raw - z%vz
        u_old = -z%v_prev_nr - z%vz
        call pnjlim(u_raw, u_old, z%vte_bv, z%v_crit_bv, u_lim, lim_rev)

        if (lim_fwd .and. lim_rev) then
            if (abs(v_lim_fwd - v_raw) <= abs(-(u_lim + z%vz) - v_raw)) then
                v_lim = v_lim_fwd
            else
                v_lim = -(u_lim + z%vz)
            end if
        else if (lim_fwd) then
            v_lim = v_lim_fwd
        else if (lim_rev) then
            v_lim = -(u_lim + z%vz)
        else
            v_lim = v_raw
        end if

        was_limited = lim_fwd .or. lim_rev
        z%v_prev_nr = v_lim

        call zendiode_eval(z, v_lim, i_d, g_d)

        ! i(na -> nb) ~ g_d * (Va - Vb) - i_eq  =>  source points nb -> na
        i_eq = g_d * v_lim - i_d
        call stamp_conductance(G, n, z%na, z%nb, g_d)
        call stamp_current_source(rhs, n, z%nb, z%na, i_eq)
    end subroutine zendiode_stamp

    ! Compute exact (unlimited) Zener current from anode na -> cathode nb (Amps).
    function zendiode_current(z, v, n) result(i_amps)
        type(zendiode_t), intent(in) :: z
        integer(i32),     intent(in) :: n
        real(dp),         intent(in) :: v(n)
        real(dp) :: i_amps, va, vb, vd, g_unused

        va = 0.0_dp
        vb = 0.0_dp
        if (z%na > 0_i32) va = v(z%na)
        if (z%nb > 0_i32) vb = v(z%nb)
        vd = va - vb

        call zendiode_eval(z, vd, i_amps, g_unused)
    end function zendiode_current

end module zendiode_mod
