module resistor_mod
    use mna_core, only: dp, i32, stamp_conductance
    implicit none

    private
    public :: resistor_t
    public :: resistor_init
    public :: resistor_set_value
    public :: resistor_stamp
    public :: resistor_current

    ! Minimum resistance floor (1 milliohm) to prevent division by zero
    ! or infinite conductance if a pot knob sweeps down to 0 Ohms.
    real(dp), parameter :: R_MIN = 1.0e-3_dp

    type :: resistor_t
        integer(i32) :: na     = 0       ! Node A index (0 = ground)
        integer(i32) :: nb     = 0       ! Node B index (0 = ground)
        real(dp)     :: r_ohms = 0.0_dp  ! Resistance in Ohms
        real(dp)     :: g      = 0.0_dp  ! Precomputed conductance (1 / R) in Siemens
    end type resistor_t

contains

    ! Wire a resistor between nodes na and nb with value r_ohms (Ohms).
    subroutine resistor_init(r, na, nb, r_ohms)
        type(resistor_t), intent(out) :: r
        integer(i32),     intent(in)  :: na, nb
        real(dp),         intent(in)  :: r_ohms

        r%na = na
        r%nb = nb
        call resistor_set_value(r, r_ohms)
    end subroutine resistor_init

    ! Update resistance (useful for live knobs, pots, or cold-clipper Rk sweeps).
    subroutine resistor_set_value(r, r_ohms)
        type(resistor_t), intent(inout) :: r
        real(dp),         intent(in)    :: r_ohms

        ! Also catches NaN (since NaN > R_MIN evaluates to false)
        if (r_ohms > R_MIN) then
            r%r_ohms = r_ohms
        else
            r%r_ohms = R_MIN
        end if

        r%g = 1.0_dp / r%r_ohms
    end subroutine resistor_set_value

    ! Stamp the resistor into the n x n MNA conductance matrix G.
    subroutine resistor_stamp(r, G, n)
        type(resistor_t), intent(in)    :: r
        integer(i32),     intent(in)    :: n
        real(dp),         intent(inout) :: G(n, n)

        call stamp_conductance(G, n, r%na, r%nb, r%g)
    end subroutine resistor_stamp

    ! Compute current flowing from na -> nb (Amps) from solved node voltages v.
    function resistor_current(r, v, n) result(i_amps)
        type(resistor_t), intent(in) :: r
        integer(i32),     intent(in) :: n
        real(dp),         intent(in) :: v(n)
        real(dp) :: i_amps, va, vb

        va = 0.0_dp
        vb = 0.0_dp
        if (r%na > 0) va = v(r%na)
        if (r%nb > 0) vb = v(r%nb)

        i_amps = r%g * (va - vb)
    end function resistor_current

end module resistor_mod
