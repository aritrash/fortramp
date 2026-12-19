module lediode_mod
    use mna_core,    only: dp, i32
    use sidiode_mod, only: sidiode_t, VT_300K, sidiode_init_custom, &
                           sidiode_reset, sidiode_stamp, sidiode_current
    implicit none

    private
    public :: LED_RED, LED_YELLOW, LED_GREEN, LED_WHITE, LED_BLUE
    public :: lediode_t
    public :: lediode_init
    public :: lediode_init_custom
    public :: lediode_reset
    public :: lediode_stamp
    public :: lediode_current

    ! Typical nominal forward voltages (Volts) for common 5 mm LED colors
    real(dp), parameter :: LED_RED    = 1.8_dp
    real(dp), parameter :: LED_YELLOW = 2.0_dp
    real(dp), parameter :: LED_GREEN  = 2.1_dp
    real(dp), parameter :: LED_WHITE  = 3.1_dp
    real(dp), parameter :: LED_BLUE   = 3.2_dp

    ! Reference curve constants used to derive Is from a single Vf parameter:
    !   I_ref = 10 mA, n = 2.5 (typical rough LED ideality factor)
    real(dp), parameter :: I_REF_LED     = 1.0e-2_dp
    real(dp), parameter :: N_LED_DEFAULT = 2.5_dp

    ! Safe Vf clamp range (keeps derived Is safely above sidiode's 1e-30 A floor)
    real(dp), parameter :: VF_MIN = 0.5_dp
    real(dp), parameter :: VF_MAX = 3.8_dp

    type :: lediode_t
        type(sidiode_t) :: junc            ! Reused Shockley junction + NR state
        real(dp)        :: vf_nom = LED_RED
    end type lediode_t

contains

    ! Wire an LED between anode na and cathode nb using a single parameter:
    ! vf_nom (nominal forward voltage in Volts at 10 mA).
    subroutine lediode_init(d, na, nb, vf_nom)
        type(lediode_t), intent(out) :: d
        integer(i32),    intent(in)  :: na, nb
        real(dp),        intent(in)  :: vf_nom

        real(dp) :: vf_safe, vte, is_sat

        ! Ordered range check also traps NaN into the else branch without warnings
        if (vf_nom >= VF_MIN .and. vf_nom <= VF_MAX) then
            vf_safe = vf_nom
        else if (vf_nom < VF_MIN) then
            vf_safe = VF_MIN
        else if (vf_nom > VF_MAX) then
            vf_safe = VF_MAX
        else
            vf_safe = LED_RED
        end if

        ! Invert Shockley (ignoring the negligible -1 term) to solve Is from Vf
        vte    = N_LED_DEFAULT * VT_300K
        is_sat = I_REF_LED * exp(-vf_safe / vte)

        d%vf_nom = vf_safe
        call sidiode_init_custom(d%junc, na, nb, is_sat, N_LED_DEFAULT)
    end subroutine lediode_init

    ! Escape hatch for an explicit measured/SPICE LED fit (Is in A, n dimensionless).
    subroutine lediode_init_custom(d, na, nb, is_sat, n_id)
        type(lediode_t), intent(out) :: d
        integer(i32),    intent(in)  :: na, nb
        real(dp),        intent(in)  :: is_sat, n_id

        call sidiode_init_custom(d%junc, na, nb, is_sat, n_id)
        ! Derive equivalent Vf at I_REF_LED using the sanitized junction params
        d%vf_nom = d%junc%vte * log(I_REF_LED / d%junc%is_sat + 1.0_dp)
    end subroutine lediode_init_custom

    ! Preload NR limiting anchor voltage (call after DC solve or rollback).
    subroutine lediode_reset(d, v_init)
        type(lediode_t), intent(inout) :: d
        real(dp),        intent(in)    :: v_init

        call sidiode_reset(d%junc, v_init)
    end subroutine lediode_reset

    ! Stamp linearized LED companion model into G and rhs for one NR step.
    subroutine lediode_stamp(d, G, rhs, n, v_guess, was_limited)
        type(lediode_t), intent(inout) :: d
        integer(i32),    intent(in)    :: n
        real(dp),        intent(inout) :: G(n, n)
        real(dp),        intent(inout) :: rhs(n)
        real(dp),        intent(in)    :: v_guess(n)
        logical,         intent(out)   :: was_limited

        call sidiode_stamp(d%junc, G, rhs, n, v_guess, was_limited)
    end subroutine lediode_stamp

    ! Compute exact (unlimited) LED current from anode na -> cathode nb (Amps).
    function lediode_current(d, v, n) result(i_amps)
        type(lediode_t), intent(in) :: d
        integer(i32),    intent(in) :: n
        real(dp),        intent(in) :: v(n)
        real(dp) :: i_amps

        i_amps = sidiode_current(d%junc, v, n)
    end function lediode_current

end module lediode_mod
