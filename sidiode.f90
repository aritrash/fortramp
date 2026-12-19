module sidiode_mod
    use mna_core, only: dp, i32, stamp_conductance, stamp_current_source
    implicit none

    private
    public :: SI_1N4148, SI_1N4007, VT_300K
    public :: sidiode_t
    public :: sidiode_init
    public :: sidiode_init_custom
    public :: sidiode_reset
    public :: pnjlim
    public :: shockley_eval
    public :: sidiode_stamp
    public :: sidiode_current

    ! Preset selectors (single parameter for common silicon diodes)
    integer(i32), parameter :: SI_1N4148 = 1_i32
    integer(i32), parameter :: SI_1N4007 = 2_i32

    ! Thermal voltage k_B * T / q at T = 300 K (~25.852 mV)
    real(dp), parameter :: VT_300K = 0.025851991_dp
    real(dp), parameter :: SQRT2   = 1.4142135623730951_dp

    ! Parallel leakage conductance (keeps Jacobian nonsingular in reverse bias)
    real(dp), parameter :: G_MIN_DEFAULT = 1.0e-12_dp

    ! Linear tangent continuation starts at 10 A to prevent exp() overflow
    ! and extreme matrix ill-conditioning during aggressive NR steps.
    real(dp), parameter :: I_LIN_DEFAULT = 10.0_dp

    ! Reverse-bias floor for exp(x): exp(-80) ~ 1.8e-35 (effectively 0)
    real(dp), parameter :: X_MIN_EXP = -80.0_dp

    type :: sidiode_t
        integer(i32) :: na        = 0_i32          ! Anode node index (0 = ground)
        integer(i32) :: nb        = 0_i32          ! Cathode node index (0 = ground)
        real(dp)     :: is_sat    = 0.0_dp         ! Saturation current Is (A)
        real(dp)     :: n_id      = 1.0_dp         ! Ideality factor n
        real(dp)     :: vte       = VT_300K        ! Effective thermal voltage n * Vt (V)
        real(dp)     :: v_crit    = 0.0_dp         ! SPICE pnjlim threshold voltage (V)
        real(dp)     :: v_lin     = 0.0_dp         ! Linear continuation knee voltage (V)
        real(dp)     :: i_lin     = I_LIN_DEFAULT  ! Shockley current at v_lin (A)
        real(dp)     :: g_lin     = 0.0_dp         ! Shockley slope dI/dV at v_lin (S)
        real(dp)     :: g_min     = G_MIN_DEFAULT  ! Parallel leak conductance (S)
        real(dp)     :: v_prev_nr = 0.0_dp         ! Previous NR junction voltage (Va - Vb)
    end type sidiode_t

contains

    ! Wire a preset silicon diode between anode na and cathode nb.
    ! Parameter values are typical approximate SPICE-style Shockley fits.
    subroutine sidiode_init(d, na, nb, model_id)
        type(sidiode_t), intent(out) :: d
        integer(i32),    intent(in)  :: na, nb, model_id

        select case (model_id)
        case (SI_1N4007)
            ! Typical power rectifier fit (1N4007 class)
            call sidiode_init_custom(d, na, nb, 7.02e-9_dp, 1.98_dp)
        case default
            ! Typical small-signal switching/clipping fit (1N4148 class)
            call sidiode_init_custom(d, na, nb, 2.52e-9_dp, 1.752_dp)
        end select
    end subroutine sidiode_init

    ! Wire a silicon diode with explicit Shockley parameters (Is in Amps, n dimensionless).
    subroutine sidiode_init_custom(d, na, nb, is_sat, n_id)
        type(sidiode_t), intent(out) :: d
        integer(i32),    intent(in)  :: na, nb
        real(dp),        intent(in)  :: is_sat, n_id

        real(dp) :: is_safe, n_safe, exp_lin, x_lin

        ! Guard against zero/negative/NaN inputs
        if (is_sat > 1.0e-30_dp) then
            is_safe = is_sat
        else
            is_safe = 2.52e-9_dp
        end if

        if (n_id > 0.1_dp) then
            n_safe = n_id
        else
            n_safe = 1.0_dp
        end if

        d%na        = na
        d%nb        = nb
        d%is_sat    = is_safe
        d%n_id      = n_safe
        d%vte       = n_safe * VT_300K
        d%g_min     = G_MIN_DEFAULT
        d%v_prev_nr = 0.0_dp

        ! SPICE critical voltage where exponential slope starts taking off
        d%v_crit = d%vte * log(d%vte / (SQRT2 * is_safe))
        if (d%v_crit < 2.0_dp * d%vte) d%v_crit = 2.0_dp * d%vte

        ! Precompute C1-continuous linear tangent continuation at I_LIN_DEFAULT
        exp_lin = I_LIN_DEFAULT / is_safe + 1.0_dp
        x_lin   = log(exp_lin)
        d%v_lin = d%vte * x_lin
        d%i_lin = is_safe * (exp_lin - 1.0_dp)
        d%g_lin = (is_safe / d%vte) * exp_lin
    end subroutine sidiode_init_custom

    ! Preload the NR limiting anchor voltage (e.g. after a DC bias solve or rollback).
    subroutine sidiode_reset(d, v_init)
        type(sidiode_t), intent(inout) :: d
        real(dp),        intent(in)    :: v_init

        d%v_prev_nr = v_init
    end subroutine sidiode_reset

    ! SPICE-style junction voltage limiter (DEVpnjlim).
    ! Shared helper: lediode, zendiode, and tube grid diodes can reuse this directly.
    subroutine pnjlim(v_new, v_old, vte, v_crit, v_out, was_limited)
        real(dp), intent(in)  :: v_new, v_old, vte, v_crit
        real(dp), intent(out) :: v_out
        logical,  intent(out) :: was_limited

        real(dp) :: arg

        if (v_new > v_crit .and. abs(v_new - v_old) > 2.0_dp * vte) then
            if (v_old > 0.0_dp) then
                arg = 1.0_dp + (v_new - v_old) / vte
                if (arg > 0.0_dp) then
                    v_out = v_old + vte * log(arg)
                else
                    v_out = v_crit
                end if
            else
                v_out = vte * log(v_new / vte)
            end if
            was_limited = .true.
        else
            v_out       = v_new
            was_limited = .false.
        end if
    end subroutine pnjlim

    ! Evaluate Shockley current i_d (A) and slope g_d = di/dv (S) at voltage v (V),
    ! with reverse-bias exp underflow floor and C1 linear continuation above v_lin.
    subroutine shockley_eval(v, is_sat, vte, v_lin, i_lin, g_lin, g_min, i_d, g_d)
        real(dp), intent(in)  :: v, is_sat, vte, v_lin, i_lin, g_lin, g_min
        real(dp), intent(out) :: i_d, g_d

        real(dp) :: x, exp_val

        ! Negated comparison keeps NaN out of exp()
        if (.not. (v <= v_lin)) then
            i_d = i_lin + g_lin * (v - v_lin) + g_min * v
            g_d = g_lin + g_min
        else
            x = v / vte
            if (x < X_MIN_EXP) then
                i_d = -is_sat + g_min * v
                g_d = g_min
            else
                exp_val = exp(x)
                i_d     = is_sat * (exp_val - 1.0_dp) + g_min * v
                g_d     = (is_sat / vte) * exp_val + g_min
            end if
        end if
    end subroutine shockley_eval

    ! Stamp the linearized diode companion model into G and rhs for one NR step.
    ! Note: d is intent(inout) because v_prev_nr tracks the last limited voltage.
    subroutine sidiode_stamp(d, G, rhs, n, v_guess, was_limited)
        type(sidiode_t), intent(inout) :: d
        integer(i32),    intent(in)    :: n
        real(dp),        intent(inout) :: G(n, n)
        real(dp),        intent(inout) :: rhs(n)
        real(dp),        intent(in)    :: v_guess(n)
        logical,         intent(out)   :: was_limited

        real(dp) :: va, vb, v_raw, v_lim, i_d, g_d, i_eq

        va = 0.0_dp
        vb = 0.0_dp
        if (d%na > 0_i32) va = v_guess(d%na)
        if (d%nb > 0_i32) vb = v_guess(d%nb)
        v_raw = va - vb

        call pnjlim(v_raw, d%v_prev_nr, d%vte, d%v_crit, v_lim, was_limited)
        d%v_prev_nr = v_lim

        call shockley_eval(v_lim, d%is_sat, d%vte, d%v_lin, d%i_lin, d%g_lin, d%g_min, i_d, g_d)

        ! i(na -> nb) ~ g_d * (Va - Vb) - i_eq  =>  source points nb -> na
        i_eq = g_d * v_lim - i_d
        call stamp_conductance(G, n, d%na, d%nb, g_d)
        call stamp_current_source(rhs, n, d%nb, d%na, i_eq)
    end subroutine sidiode_stamp

    ! Compute exact (unlimited) diode current from anode na -> cathode nb (Amps).
    function sidiode_current(d, v, n) result(i_amps)
        type(sidiode_t), intent(in) :: d
        integer(i32),    intent(in) :: n
        real(dp),        intent(in) :: v(n)
        real(dp) :: i_amps, va, vb, vd, g_unused

        va = 0.0_dp
        vb = 0.0_dp
        if (d%na > 0_i32) va = v(d%na)
        if (d%nb > 0_i32) vb = v(d%nb)
        vd = va - vb

        call shockley_eval(vd, d%is_sat, d%vte, d%v_lin, d%i_lin, d%g_lin, d%g_min, i_amps, g_unused)
    end function sidiode_current

end module sidiode_mod
