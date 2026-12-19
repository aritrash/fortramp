module capacitor_mod
    use mna_core, only: dp, i32, stamp_conductance, stamp_current_source
    implicit none

    private
    public :: CAP_BE, CAP_TRAP
    public :: capacitor_t
    public :: capacitor_init
    public :: capacitor_set_value
    public :: capacitor_reset
    public :: capacitor_stamp
    public :: capacitor_commit
    public :: capacitor_current

    ! Integration schemes for discretizing i = C * dv/dt
    integer(i32), parameter :: CAP_BE   = 0_i32   ! Backward Euler
    integer(i32), parameter :: CAP_TRAP = 1_i32   ! Trapezoidal rule

    real(dp), parameter :: UF_TO_F = 1.0e-6_dp

    type :: capacitor_t
        integer(i32) :: na     = 0_i32   ! Node A index (0 = ground)
        integer(i32) :: nb     = 0_i32   ! Node B index (0 = ground)
        real(dp)     :: c_uf   = 0.0_dp  ! Value in microfarads (parameter units)
        real(dp)     :: c_f    = 0.0_dp  ! Value in Farads (internal SI units)
        real(dp)     :: v_prev = 0.0_dp  ! Last converged voltage (Va - Vb)
        real(dp)     :: i_prev = 0.0_dp  ! Last converged current (na -> nb)
    end type capacitor_t

contains

    ! Wire a capacitor between nodes na and nb with value c_uf (microfarads).
    subroutine capacitor_init(c, na, nb, c_uf)
        type(capacitor_t), intent(out) :: c
        integer(i32),      intent(in)  :: na, nb
        real(dp),          intent(in)  :: c_uf

        c%na     = na
        c%nb     = nb
        c%v_prev = 0.0_dp
        c%i_prev = 0.0_dp
        call capacitor_set_value(c, c_uf)
    end subroutine capacitor_init

    ! Set or update capacitance in microfarads.
    ! A value <= 0 (or NaN) disables the capacitor as an open circuit (0 F).
    subroutine capacitor_set_value(c, c_uf)
        type(capacitor_t), intent(inout) :: c
        real(dp),          intent(in)    :: c_uf

        if (c_uf > 0.0_dp) then
            c%c_uf = c_uf
            c%c_f  = c_uf * UF_TO_F
        else
            c%c_uf   = 0.0_dp
            c%c_f    = 0.0_dp
            c%i_prev = 0.0_dp
        end if
    end subroutine capacitor_set_value

    ! Preload the capacitor state (use after a DC bias solve to avoid startup pops).
    subroutine capacitor_reset(c, v_init)
        type(capacitor_t), intent(inout) :: c
        real(dp),          intent(in)    :: v_init

        c%v_prev = v_init
        c%i_prev = 0.0_dp
    end subroutine capacitor_reset

    ! Stamp the companion conductance and history current source into G and rhs.
    ! Safe to call on every Newton-Raphson iteration because it never mutates state.
    subroutine capacitor_stamp(c, G, rhs, n, dt, mode)
        type(capacitor_t), intent(in)    :: c
        integer(i32),      intent(in)    :: n, mode
        real(dp),          intent(inout) :: G(n, n)
        real(dp),          intent(inout) :: rhs(n)
        real(dp),          intent(in)    :: dt

        real(dp) :: g_eq, i_eq

        ! Open circuit (or invalid/NaN dt or capacitance) -> skip stamp
        if (.not. (c%c_f > 0.0_dp .and. dt > 0.0_dp)) return

        if (mode == CAP_TRAP) then
            g_eq = (2.0_dp * c%c_f) / dt
            i_eq = g_eq * c%v_prev + c%i_prev
        else
            g_eq = c%c_f / dt
            i_eq = g_eq * c%v_prev
        end if

        ! i(na -> nb) = g_eq * (Va - Vb) - i_eq  =>  source points nb -> na
        call stamp_conductance(G, n, c%na, c%nb, g_eq)
        call stamp_current_source(rhs, n, c%nb, c%na, i_eq)
    end subroutine capacitor_stamp

    ! Commit the new capacitor voltage and current.
    ! Call ONCE per time step, strictly AFTER Newton-Raphson has converged.
    subroutine capacitor_commit(c, v, n, dt, mode)
        type(capacitor_t), intent(inout) :: c
        integer(i32),      intent(in)    :: n, mode
        real(dp),          intent(in)    :: v(n)
        real(dp),          intent(in)    :: dt

        real(dp) :: va, vb, v_now, g_eq

        if (.not. (c%c_f > 0.0_dp .and. dt > 0.0_dp)) return

        va = 0.0_dp
        vb = 0.0_dp
        if (c%na > 0) va = v(c%na)
        if (c%nb > 0) vb = v(c%nb)
        v_now = va - vb

        if (mode == CAP_TRAP) then
            g_eq     = (2.0_dp * c%c_f) / dt
            c%i_prev = g_eq * (v_now - c%v_prev) - c%i_prev
        else
            g_eq     = c%c_f / dt
            c%i_prev = g_eq * (v_now - c%v_prev)
        end if

        c%v_prev = v_now
    end subroutine capacitor_commit

    ! Return the last converged current flowing from na -> nb (Amps).
    function capacitor_current(c) result(i_amps)
        type(capacitor_t), intent(in) :: c
        real(dp) :: i_amps

        i_amps = c%i_prev
    end function capacitor_current

end module capacitor_mod
