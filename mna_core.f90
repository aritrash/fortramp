module mna_core
    use, intrinsic :: iso_c_binding, only: c_double, c_int32_t
    implicit none

    private
    public :: dp, i32, PIVOT_TOL
    public :: clear_system
    public :: stamp_conductance
    public :: stamp_current_source
    public :: solve_linear

    integer, parameter :: dp  = c_double
    integer, parameter :: i32 = c_int32_t

    ! Minimum acceptable pivot magnitude (guards against singular or NaN matrices)
    real(dp), parameter :: PIVOT_TOL = 1.0e-15_dp

contains

    ! Zero out the n x n conductance matrix G and length-n RHS vector rhs.
    subroutine clear_system(G, rhs, n)
        integer(i32), intent(in)  :: n
        real(dp),     intent(out) :: G(n, n)
        real(dp),     intent(out) :: rhs(n)

        integer(i32) :: i, j

        do j = 1, n
            do i = 1, n
                G(i, j) = 0.0_dp
            end do
            rhs(j) = 0.0_dp
        end do
    end subroutine clear_system

    ! Stamp a conductance g_val (in Siemens) between nodes na and nb.
    ! Node 0 represents ground and is skipped.
    subroutine stamp_conductance(G, n, na, nb, g_val)
        integer(i32), intent(in)    :: n, na, nb
        real(dp),     intent(inout) :: G(n, n)
        real(dp),     intent(in)    :: g_val

        if (na > 0) G(na, na) = G(na, na) + g_val
        if (nb > 0) G(nb, nb) = G(nb, nb) + g_val

        if (na > 0 .and. nb > 0) then
            G(na, nb) = G(na, nb) - g_val
            G(nb, na) = G(nb, na) - g_val
        end if
    end subroutine stamp_conductance

    ! Stamp a current source of i_val (Amps) pushing current from n_from into n_to.
    ! Node 0 represents ground and is skipped.
    !
    ! Companion model note: if i(a -> b) = g_d * (v_a - v_b) - I_eq,
    ! call stamp_current_source(rhs, n, nb, na, I_eq).
    subroutine stamp_current_source(rhs, n, n_from, n_to, i_val)
        integer(i32), intent(in)    :: n, n_from, n_to
        real(dp),     intent(inout) :: rhs(n)
        real(dp),     intent(in)    :: i_val

        if (n_from > 0) rhs(n_from) = rhs(n_from) - i_val
        if (n_to   > 0) rhs(n_to)   = rhs(n_to)   + i_val
    end subroutine stamp_current_source

    ! Solve G * x = rhs in place using Gaussian elimination with partial pivoting.
    ! G and rhs are overwritten during elimination.
    !
    ! info codes:
    !   0  = solved cleanly
    !  -1  = invalid system size (n <= 0)
    !  >0  = singular or NaN pivot encountered at column index `info`
    subroutine solve_linear(G, rhs, x, n, info)
        integer(i32), intent(in)    :: n
        real(dp),     intent(inout) :: G(n, n)
        real(dp),     intent(inout) :: rhs(n)
        real(dp),     intent(out)   :: x(n)
        integer(i32), intent(out)   :: info

        integer(i32) :: i, j, k, piv_row
        real(dp)     :: piv_abs, cand, tmp, inv_piv, factor, sum_val

        if (n <= 0) then
            info = -1
            return
        end if

        ! --- Forward elimination (column-major friendly) ---
        do k = 1, n
            ! 1. Search column k (rows k..n) for largest-magnitude pivot
            piv_row = k
            piv_abs = abs(G(k, k))
            do i = k + 1, n
                cand = abs(G(i, k))
                if (cand > piv_abs) then
                    piv_abs = cand
                    piv_row = i
                end if
            end do

            ! Negated comparison catches zero, near-zero, AND NaN pivots
            if (.not. (piv_abs > PIVOT_TOL)) then
                info = k
                return
            end if

            ! 2. Swap rows k and piv_row across remaining columns k..n and rhs
            if (piv_row /= k) then
                do j = k, n
                    tmp           = G(k, j)
                    G(k, j)       = G(piv_row, j)
                    G(piv_row, j) = tmp
                end do
                tmp          = rhs(k)
                rhs(k)       = rhs(piv_row)
                rhs(piv_row) = tmp
            end if

            ! 3. Store elimination multipliers in place below the diagonal
            inv_piv = 1.0_dp / G(k, k)
            do i = k + 1, n
                G(i, k) = G(i, k) * inv_piv
            end do

            ! 4. Update RHS entries below row k
            do i = k + 1, n
                rhs(i) = rhs(i) - G(i, k) * rhs(k)
            end do

            ! 5. Update trailing submatrix (outer j = column, inner i = contiguous row)
            do j = k + 1, n
                factor = G(k, j)
                do i = k + 1, n
                    G(i, j) = G(i, j) - G(i, k) * factor
                end do
            end do
        end do

        ! --- Back substitution ---
        do i = n, 1, -1
            sum_val = rhs(i)
            do j = i + 1, n
                sum_val = sum_val - G(i, j) * x(j)
            end do
            x(i) = sum_val / G(i, i)
        end do

        info = 0
    end subroutine solve_linear

end module mna_core
