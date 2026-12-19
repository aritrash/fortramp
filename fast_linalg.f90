module fast_linalg_mod
    use mna_core, only: dp, i32
    implicit none

    private
    public :: MAX_SCHUR
    public :: solve_3x3
    public :: solve_5x5
    public :: solve_12x12
    public :: schur_factor

    integer(i32), parameter :: MAX_SCHUR = 24_i32
    real(dp),     parameter :: PIV_MIN   = 1.0e-30_dp

contains

    ! Fixed 3x3 linear solver with partial pivoting (already 6.81 ns/call).
    subroutine solve_3x3(A, b, x, info)
        real(dp),     intent(in)  :: A(3, 3), b(3)
        real(dp),     intent(out) :: x(3)
        integer(i32), intent(out) :: info

        real(dp)     :: M(3, 3), r(3), piv_val, t, inv_p, f
        integer(i32) :: p, j

        M(1, 1) = A(1, 1); M(2, 1) = A(2, 1); M(3, 1) = A(3, 1)
        M(1, 2) = A(1, 2); M(2, 2) = A(2, 2); M(3, 2) = A(3, 2)
        M(1, 3) = A(1, 3); M(2, 3) = A(2, 3); M(3, 3) = A(3, 3)
        r(1)    = b(1);    r(2)    = b(2);    r(3)    = b(3)

        p       = 1_i32
        piv_val = abs(M(1, 1))
        if (abs(M(2, 1)) > piv_val) then
            piv_val = abs(M(2, 1))
            p       = 2_i32
        end if
        if (abs(M(3, 1)) > piv_val) then
            piv_val = abs(M(3, 1))
            p       = 3_i32
        end if
        if (.not. (piv_val > PIV_MIN)) then
            x(1) = 0.0_dp; x(2) = 0.0_dp; x(3) = 0.0_dp
            info = 1_i32
            return
        end if
        if (p /= 1_i32) then
            do j = 1_i32, 3_i32
                t = M(1, j); M(1, j) = M(p, j); M(p, j) = t
            end do
            t = r(1); r(1) = r(p); r(p) = t
        end if

        inv_p   = 1.0_dp / M(1, 1)
        f       = M(2, 1) * inv_p
        M(2, 2) = M(2, 2) - f * M(1, 2)
        M(2, 3) = M(2, 3) - f * M(1, 3)
        r(2)    = r(2)    - f * r(1)

        f       = M(3, 1) * inv_p
        M(3, 2) = M(3, 2) - f * M(1, 2)
        M(3, 3) = M(3, 3) - f * M(1, 3)
        r(3)    = r(3)    - f * r(1)

        p       = 2_i32
        piv_val = abs(M(2, 2))
        if (abs(M(3, 2)) > piv_val) then
            piv_val = abs(M(3, 2))
            p       = 3_i32
        end if
        if (.not. (piv_val > PIV_MIN)) then
            x(1) = 0.0_dp; x(2) = 0.0_dp; x(3) = 0.0_dp
            info = 1_i32
            return
        end if
        if (p /= 2_i32) then
            t = M(2, 2); M(2, 2) = M(3, 2); M(3, 2) = t
            t = M(2, 3); M(2, 3) = M(3, 3); M(3, 3) = t
            t = r(2);    r(2)    = r(3);    r(3)    = t
        end if

        f       = M(3, 2) / M(2, 2)
        M(3, 3) = M(3, 3) - f * M(2, 3)
        r(3)    = r(3)    - f * r(2)

        if (.not. (abs(M(3, 3)) > PIV_MIN)) then
            x(1) = 0.0_dp; x(2) = 0.0_dp; x(3) = 0.0_dp
            info = 1_i32
            return
        end if

        x(3) = r(3) / M(3, 3)
        x(2) = (r(2) - M(2, 3) * x(3)) / M(2, 2)
        x(1) = (r(1) - M(1, 2) * x(2) - M(1, 3) * x(3)) / M(1, 1)
        info = 0_i32
    end subroutine solve_3x3

    ! Fully unrolled 5x5 solver: zero loops, constant subscripts for SRA,
    ! partial pivoting via select case, and cached pivot reciprocals.
    subroutine solve_5x5(A, b, x, info)
        real(dp),     intent(in)  :: A(5, 5), b(5)
        real(dp),     intent(out) :: x(5)
        integer(i32), intent(out) :: info

        real(dp)     :: M(5, 5), r(5), piv_val, t, f
        real(dp)     :: inv1, inv2, inv3, inv4
        integer(i32) :: p

        M(1, 1) = A(1, 1); M(2, 1) = A(2, 1); M(3, 1) = A(3, 1); M(4, 1) = A(4, 1); M(5, 1) = A(5, 1)
        M(1, 2) = A(1, 2); M(2, 2) = A(2, 2); M(3, 2) = A(3, 2); M(4, 2) = A(4, 2); M(5, 2) = A(5, 2)
        M(1, 3) = A(1, 3); M(2, 3) = A(2, 3); M(3, 3) = A(3, 3); M(4, 3) = A(4, 3); M(5, 3) = A(5, 3)
        M(1, 4) = A(1, 4); M(2, 4) = A(2, 4); M(3, 4) = A(3, 4); M(4, 4) = A(4, 4); M(5, 4) = A(5, 4)
        M(1, 5) = A(1, 5); M(2, 5) = A(2, 5); M(3, 5) = A(3, 5); M(4, 5) = A(4, 5); M(5, 5) = A(5, 5)
        r(1) = b(1); r(2) = b(2); r(3) = b(3); r(4) = b(4); r(5) = b(5)

        ! --- Column 1 ---
        p = 1_i32; piv_val = abs(M(1, 1))
        if (abs(M(2, 1)) > piv_val) then; piv_val = abs(M(2, 1)); p = 2_i32; end if
        if (abs(M(3, 1)) > piv_val) then; piv_val = abs(M(3, 1)); p = 3_i32; end if
        if (abs(M(4, 1)) > piv_val) then; piv_val = abs(M(4, 1)); p = 4_i32; end if
        if (abs(M(5, 1)) > piv_val) then; piv_val = abs(M(5, 1)); p = 5_i32; end if
        if (.not. (piv_val > PIV_MIN)) then
            x = 0.0_dp; info = 1_i32; return
        end if
        select case (p)
        case (2_i32)
            t = M(1, 1); M(1, 1) = M(2, 1); M(2, 1) = t
            t = M(1, 2); M(1, 2) = M(2, 2); M(2, 2) = t
            t = M(1, 3); M(1, 3) = M(2, 3); M(2, 3) = t
            t = M(1, 4); M(1, 4) = M(2, 4); M(2, 4) = t
            t = M(1, 5); M(1, 5) = M(2, 5); M(2, 5) = t
            t = r(1);    r(1)    = r(2);    r(2)    = t
        case (3_i32)
            t = M(1, 1); M(1, 1) = M(3, 1); M(3, 1) = t
            t = M(1, 2); M(1, 2) = M(3, 2); M(3, 2) = t
            t = M(1, 3); M(1, 3) = M(3, 3); M(3, 3) = t
            t = M(1, 4); M(1, 4) = M(3, 4); M(3, 4) = t
            t = M(1, 5); M(1, 5) = M(3, 5); M(3, 5) = t
            t = r(1);    r(1)    = r(3);    r(3)    = t
        case (4_i32)
            t = M(1, 1); M(1, 1) = M(4, 1); M(4, 1) = t
            t = M(1, 2); M(1, 2) = M(4, 2); M(4, 2) = t
            t = M(1, 3); M(1, 3) = M(4, 3); M(4, 3) = t
            t = M(1, 4); M(1, 4) = M(4, 4); M(4, 4) = t
            t = M(1, 5); M(1, 5) = M(4, 5); M(4, 5) = t
            t = r(1);    r(1)    = r(4);    r(4)    = t
        case (5_i32)
            t = M(1, 1); M(1, 1) = M(5, 1); M(5, 1) = t
            t = M(1, 2); M(1, 2) = M(5, 2); M(5, 2) = t
            t = M(1, 3); M(1, 3) = M(5, 3); M(5, 3) = t
            t = M(1, 4); M(1, 4) = M(5, 4); M(5, 4) = t
            t = M(1, 5); M(1, 5) = M(5, 5); M(5, 5) = t
            t = r(1);    r(1)    = r(5);    r(5)    = t
        end select

        inv1 = 1.0_dp / M(1, 1)
        f = M(2, 1) * inv1
        M(2, 2) = M(2, 2) - f * M(1, 2); M(2, 3) = M(2, 3) - f * M(1, 3)
        M(2, 4) = M(2, 4) - f * M(1, 4); M(2, 5) = M(2, 5) - f * M(1, 5)
        r(2)    = r(2)    - f * r(1)

        f = M(3, 1) * inv1
        M(3, 2) = M(3, 2) - f * M(1, 2); M(3, 3) = M(3, 3) - f * M(1, 3)
        M(3, 4) = M(3, 4) - f * M(1, 4); M(3, 5) = M(3, 5) - f * M(1, 5)
        r(3)    = r(3)    - f * r(1)

        f = M(4, 1) * inv1
        M(4, 2) = M(4, 2) - f * M(1, 2); M(4, 3) = M(4, 3) - f * M(1, 3)
        M(4, 4) = M(4, 4) - f * M(1, 4); M(4, 5) = M(4, 5) - f * M(1, 5)
        r(4)    = r(4)    - f * r(1)

        f = M(5, 1) * inv1
        M(5, 2) = M(5, 2) - f * M(1, 2); M(5, 3) = M(5, 3) - f * M(1, 3)
        M(5, 4) = M(5, 4) - f * M(1, 4); M(5, 5) = M(5, 5) - f * M(1, 5)
        r(5)    = r(5)    - f * r(1)

        ! --- Column 2 ---
        p = 2_i32; piv_val = abs(M(2, 2))
        if (abs(M(3, 2)) > piv_val) then; piv_val = abs(M(3, 2)); p = 3_i32; end if
        if (abs(M(4, 2)) > piv_val) then; piv_val = abs(M(4, 2)); p = 4_i32; end if
        if (abs(M(5, 2)) > piv_val) then; piv_val = abs(M(5, 2)); p = 5_i32; end if
        if (.not. (piv_val > PIV_MIN)) then
            x = 0.0_dp; info = 1_i32; return
        end if
        select case (p)
        case (3_i32)
            t = M(2, 2); M(2, 2) = M(3, 2); M(3, 2) = t
            t = M(2, 3); M(2, 3) = M(3, 3); M(3, 3) = t
            t = M(2, 4); M(2, 4) = M(3, 4); M(3, 4) = t
            t = M(2, 5); M(2, 5) = M(3, 5); M(3, 5) = t
            t = r(2);    r(2)    = r(3);    r(3)    = t
        case (4_i32)
            t = M(2, 2); M(2, 2) = M(4, 2); M(4, 2) = t
            t = M(2, 3); M(2, 3) = M(4, 3); M(4, 3) = t
            t = M(2, 4); M(2, 4) = M(4, 4); M(4, 4) = t
            t = M(2, 5); M(2, 5) = M(4, 5); M(4, 5) = t
            t = r(2);    r(2)    = r(4);    r(4)    = t
        case (5_i32)
            t = M(2, 2); M(2, 2) = M(5, 2); M(5, 2) = t
            t = M(2, 3); M(2, 3) = M(5, 3); M(5, 3) = t
            t = M(2, 4); M(2, 4) = M(5, 4); M(5, 4) = t
            t = M(2, 5); M(2, 5) = M(5, 5); M(5, 5) = t
            t = r(2);    r(2)    = r(5);    r(5)    = t
        end select

        inv2 = 1.0_dp / M(2, 2)
        f = M(3, 2) * inv2
        M(3, 3) = M(3, 3) - f * M(2, 3); M(3, 4) = M(3, 4) - f * M(2, 4); M(3, 5) = M(3, 5) - f * M(2, 5)
        r(3)    = r(3)    - f * r(2)

        f = M(4, 2) * inv2
        M(4, 3) = M(4, 3) - f * M(2, 3); M(4, 4) = M(4, 4) - f * M(2, 4); M(4, 5) = M(4, 5) - f * M(2, 5)
        r(4)    = r(4)    - f * r(2)

        f = M(5, 2) * inv2
        M(5, 3) = M(5, 3) - f * M(2, 3); M(5, 4) = M(5, 4) - f * M(2, 4); M(5, 5) = M(5, 5) - f * M(2, 5)
        r(5)    = r(5)    - f * r(2)

        ! --- Column 3 ---
        p = 3_i32; piv_val = abs(M(3, 3))
        if (abs(M(4, 3)) > piv_val) then; piv_val = abs(M(4, 3)); p = 4_i32; end if
        if (abs(M(5, 3)) > piv_val) then; piv_val = abs(M(5, 3)); p = 5_i32; end if
        if (.not. (piv_val > PIV_MIN)) then
            x = 0.0_dp; info = 1_i32; return
        end if
        select case (p)
        case (4_i32)
            t = M(3, 3); M(3, 3) = M(4, 3); M(4, 3) = t
            t = M(3, 4); M(3, 4) = M(4, 4); M(4, 4) = t
            t = M(3, 5); M(3, 5) = M(4, 5); M(4, 5) = t
            t = r(3);    r(3)    = r(4);    r(4)    = t
        case (5_i32)
            t = M(3, 3); M(3, 3) = M(5, 3); M(5, 3) = t
            t = M(3, 4); M(3, 4) = M(5, 4); M(5, 4) = t
            t = M(3, 5); M(3, 5) = M(5, 5); M(5, 5) = t
            t = r(3);    r(3)    = r(5);    r(5)    = t
        end select

        inv3 = 1.0_dp / M(3, 3)
        f = M(4, 3) * inv3
        M(4, 4) = M(4, 4) - f * M(3, 4); M(4, 5) = M(4, 5) - f * M(3, 5)
        r(4)    = r(4)    - f * r(3)

        f = M(5, 3) * inv3
        M(5, 4) = M(5, 4) - f * M(3, 4); M(5, 5) = M(5, 5) - f * M(3, 5)
        r(5)    = r(5)    - f * r(3)

        ! --- Column 4 ---
        p = 4_i32; piv_val = abs(M(4, 4))
        if (abs(M(5, 4)) > piv_val) then; piv_val = abs(M(5, 4)); p = 5_i32; end if
        if (.not. (piv_val > PIV_MIN)) then
            x = 0.0_dp; info = 1_i32; return
        end if
        if (p == 5_i32) then
            t = M(4, 4); M(4, 4) = M(5, 4); M(5, 4) = t
            t = M(4, 5); M(4, 5) = M(5, 5); M(5, 5) = t
            t = r(4);    r(4)    = r(5);    r(5)    = t
        end if

        inv4 = 1.0_dp / M(4, 4)
        f = M(5, 4) * inv4
        M(5, 5) = M(5, 5) - f * M(4, 5)
        r(5)    = r(5)    - f * r(4)

        if (.not. (abs(M(5, 5)) > PIV_MIN)) then
            x = 0.0_dp; info = 1_i32; return
        end if

        ! Back-substitution reusing cached pivot reciprocals (only 1 division left)
        x(5) = r(5) / M(5, 5)
        x(4) = (r(4) - M(4, 5) * x(5)) * inv4
        x(3) = (r(3) - M(3, 4) * x(4) - M(3, 5) * x(5)) * inv3
        x(2) = (r(2) - M(2, 3) * x(3) - M(2, 4) * x(4) - M(2, 5) * x(5)) * inv2
        x(1) = (r(1) - M(1, 2) * x(2) - M(1, 3) * x(3) - M(1, 4) * x(4) - M(1, 5) * x(5)) * inv1
        info = 0_i32
    end subroutine solve_5x5

    ! Unrolled-stage 12x12 solver: compile-time slice bounds eliminate variable-trip
    ! vector peels, and cached inv_d(1:11) removes 11 serial divisions in back-sub.
    subroutine solve_12x12(A, b, x, info)
        real(dp),     intent(in)  :: A(12, 12), b(12)
        real(dp),     intent(out) :: x(12)
        integer(i32), intent(out) :: info

        real(dp)     :: M(12, 12), r(12), fac(12), inv_d(11)
        real(dp)     :: piv_val, t, inv_p, pkj, xj
        integer(i32) :: i, j, p

        do j = 1_i32, 12_i32
            do i = 1_i32, 12_i32
                M(i, j) = A(i, j)
            end do
            r(j) = b(j)
        end do

        ! --- Stage 1 ---
        p = 1_i32; piv_val = abs(M(1, 1))
        do i = 2_i32, 12_i32
            if (abs(M(i, 1)) > piv_val) then; piv_val = abs(M(i, 1)); p = i; end if
        end do
        if (.not. (piv_val > PIV_MIN)) then; x = 0.0_dp; info = 1_i32; return; end if
        if (p /= 1_i32) then
            do j = 1_i32, 12_i32; t = M(1, j); M(1, j) = M(p, j); M(p, j) = t; end do
            t = r(1); r(1) = r(p); r(p) = t
        end if
        inv_p = 1.0_dp / M(1, 1); inv_d(1) = inv_p
        do i = 2_i32, 12_i32; fac(i) = M(i, 1) * inv_p; r(i) = r(i) - fac(i) * r(1); end do
        do j = 2_i32, 12_i32
            pkj = M(1, j)
            do i = 2_i32, 12_i32; M(i, j) = M(i, j) - fac(i) * pkj; end do
        end do

        ! --- Stage 2 ---
        p = 2_i32; piv_val = abs(M(2, 2))
        do i = 3_i32, 12_i32
            if (abs(M(i, 2)) > piv_val) then; piv_val = abs(M(i, 2)); p = i; end if
        end do
        if (.not. (piv_val > PIV_MIN)) then; x = 0.0_dp; info = 1_i32; return; end if
        if (p /= 2_i32) then
            do j = 2_i32, 12_i32; t = M(2, j); M(2, j) = M(p, j); M(p, j) = t; end do
            t = r(2); r(2) = r(p); r(p) = t
        end if
        inv_p = 1.0_dp / M(2, 2); inv_d(2) = inv_p
        do i = 3_i32, 12_i32; fac(i) = M(i, 2) * inv_p; r(i) = r(i) - fac(i) * r(2); end do
        do j = 3_i32, 12_i32
            pkj = M(2, j)
            do i = 3_i32, 12_i32; M(i, j) = M(i, j) - fac(i) * pkj; end do
        end do

        ! --- Stage 3 ---
        p = 3_i32; piv_val = abs(M(3, 3))
        do i = 4_i32, 12_i32
            if (abs(M(i, 3)) > piv_val) then; piv_val = abs(M(i, 3)); p = i; end if
        end do
        if (.not. (piv_val > PIV_MIN)) then; x = 0.0_dp; info = 1_i32; return; end if
        if (p /= 3_i32) then
            do j = 3_i32, 12_i32; t = M(3, j); M(3, j) = M(p, j); M(p, j) = t; end do
            t = r(3); r(3) = r(p); r(p) = t
        end if
        inv_p = 1.0_dp / M(3, 3); inv_d(3) = inv_p
        do i = 4_i32, 12_i32; fac(i) = M(i, 3) * inv_p; r(i) = r(i) - fac(i) * r(3); end do
        do j = 4_i32, 12_i32
            pkj = M(3, j)
            do i = 4_i32, 12_i32; M(i, j) = M(i, j) - fac(i) * pkj; end do
        end do

        ! --- Stage 4 ---
        p = 4_i32; piv_val = abs(M(4, 4))
        do i = 5_i32, 12_i32
            if (abs(M(i, 4)) > piv_val) then; piv_val = abs(M(i, 4)); p = i; end if
        end do
        if (.not. (piv_val > PIV_MIN)) then; x = 0.0_dp; info = 1_i32; return; end if
        if (p /= 4_i32) then
            do j = 4_i32, 12_i32; t = M(4, j); M(4, j) = M(p, j); M(p, j) = t; end do
            t = r(4); r(4) = r(p); r(p) = t
        end if
        inv_p = 1.0_dp / M(4, 4); inv_d(4) = inv_p
        do i = 5_i32, 12_i32; fac(i) = M(i, 4) * inv_p; r(i) = r(i) - fac(i) * r(4); end do
        do j = 5_i32, 12_i32
            pkj = M(4, j)
            do i = 5_i32, 12_i32; M(i, j) = M(i, j) - fac(i) * pkj; end do
        end do

        ! --- Stage 5 ---
        p = 5_i32; piv_val = abs(M(5, 5))
        do i = 6_i32, 12_i32
            if (abs(M(i, 5)) > piv_val) then; piv_val = abs(M(i, 5)); p = i; end if
        end do
        if (.not. (piv_val > PIV_MIN)) then; x = 0.0_dp; info = 1_i32; return; end if
        if (p /= 5_i32) then
            do j = 5_i32, 12_i32; t = M(5, j); M(5, j) = M(p, j); M(p, j) = t; end do
            t = r(5); r(5) = r(p); r(p) = t
        end if
        inv_p = 1.0_dp / M(5, 5); inv_d(5) = inv_p
        do i = 6_i32, 12_i32; fac(i) = M(i, 5) * inv_p; r(i) = r(i) - fac(i) * r(5); end do
        do j = 6_i32, 12_i32
            pkj = M(5, j)
            do i = 6_i32, 12_i32; M(i, j) = M(i, j) - fac(i) * pkj; end do
        end do

        ! --- Stage 6 ---
        p = 6_i32; piv_val = abs(M(6, 6))
        do i = 7_i32, 12_i32
            if (abs(M(i, 6)) > piv_val) then; piv_val = abs(M(i, 6)); p = i; end if
        end do
        if (.not. (piv_val > PIV_MIN)) then; x = 0.0_dp; info = 1_i32; return; end if
        if (p /= 6_i32) then
            do j = 6_i32, 12_i32; t = M(6, j); M(6, j) = M(p, j); M(p, j) = t; end do
            t = r(6); r(6) = r(p); r(p) = t
        end if
        inv_p = 1.0_dp / M(6, 6); inv_d(6) = inv_p
        do i = 7_i32, 12_i32; fac(i) = M(i, 6) * inv_p; r(i) = r(i) - fac(i) * r(6); end do
        do j = 7_i32, 12_i32
            pkj = M(6, j)
            do i = 7_i32, 12_i32; M(i, j) = M(i, j) - fac(i) * pkj; end do
        end do

        ! --- Stage 7 ---
        p = 7_i32; piv_val = abs(M(7, 7))
        do i = 8_i32, 12_i32
            if (abs(M(i, 7)) > piv_val) then; piv_val = abs(M(i, 7)); p = i; end if
        end do
        if (.not. (piv_val > PIV_MIN)) then; x = 0.0_dp; info = 1_i32; return; end if
        if (p /= 7_i32) then
            do j = 7_i32, 12_i32; t = M(7, j); M(7, j) = M(p, j); M(p, j) = t; end do
            t = r(7); r(7) = r(p); r(p) = t
        end if
        inv_p = 1.0_dp / M(7, 7); inv_d(7) = inv_p
        do i = 8_i32, 12_i32; fac(i) = M(i, 7) * inv_p; r(i) = r(i) - fac(i) * r(7); end do
        do j = 8_i32, 12_i32
            pkj = M(7, j)
            do i = 8_i32, 12_i32; M(i, j) = M(i, j) - fac(i) * pkj; end do
        end do

        ! --- Stage 8 ---
        p = 8_i32; piv_val = abs(M(8, 8))
        do i = 9_i32, 12_i32
            if (abs(M(i, 8)) > piv_val) then; piv_val = abs(M(i, 8)); p = i; end if
        end do
        if (.not. (piv_val > PIV_MIN)) then; x = 0.0_dp; info = 1_i32; return; end if
        if (p /= 8_i32) then
            do j = 8_i32, 12_i32; t = M(8, j); M(8, j) = M(p, j); M(p, j) = t; end do
            t = r(8); r(8) = r(p); r(p) = t
        end if
        inv_p = 1.0_dp / M(8, 8); inv_d(8) = inv_p
        do i = 9_i32, 12_i32; fac(i) = M(i, 8) * inv_p; r(i) = r(i) - fac(i) * r(8); end do
        do j = 9_i32, 12_i32
            pkj = M(8, j)
            do i = 9_i32, 12_i32; M(i, j) = M(i, j) - fac(i) * pkj; end do
        end do

        ! --- Stage 9 ---
        p = 9_i32; piv_val = abs(M(9, 9))
        do i = 10_i32, 12_i32
            if (abs(M(i, 9)) > piv_val) then; piv_val = abs(M(i, 9)); p = i; end if
        end do
        if (.not. (piv_val > PIV_MIN)) then; x = 0.0_dp; info = 1_i32; return; end if
        if (p /= 9_i32) then
            do j = 9_i32, 12_i32; t = M(9, j); M(9, j) = M(p, j); M(p, j) = t; end do
            t = r(9); r(9) = r(p); r(p) = t
        end if
        inv_p = 1.0_dp / M(9, 9); inv_d(9) = inv_p
        do i = 10_i32, 12_i32; fac(i) = M(i, 9) * inv_p; r(i) = r(i) - fac(i) * r(9); end do
        do j = 10_i32, 12_i32
            pkj = M(9, j)
            do i = 10_i32, 12_i32; M(i, j) = M(i, j) - fac(i) * pkj; end do
        end do

        ! --- Stage 10 ---
        p = 10_i32; piv_val = abs(M(10, 10))
        if (abs(M(11, 10)) > piv_val) then; piv_val = abs(M(11, 10)); p = 11_i32; end if
        if (abs(M(12, 10)) > piv_val) then; piv_val = abs(M(12, 10)); p = 12_i32; end if
        if (.not. (piv_val > PIV_MIN)) then; x = 0.0_dp; info = 1_i32; return; end if
        if (p /= 10_i32) then
            do j = 10_i32, 12_i32; t = M(10, j); M(10, j) = M(p, j); M(p, j) = t; end do
            t = r(10); r(10) = r(p); r(p) = t
        end if
        inv_p = 1.0_dp / M(10, 10); inv_d(10) = inv_p
        fac(11) = M(11, 10) * inv_p; r(11) = r(11) - fac(11) * r(10)
        fac(12) = M(12, 10) * inv_p; r(12) = r(12) - fac(12) * r(10)
        pkj = M(10, 11); M(11, 11) = M(11, 11) - fac(11) * pkj; M(12, 11) = M(12, 11) - fac(12) * pkj
        pkj = M(10, 12); M(11, 12) = M(11, 12) - fac(11) * pkj; M(12, 12) = M(12, 12) - fac(12) * pkj

        ! --- Stage 11 ---
        p = 11_i32; piv_val = abs(M(11, 11))
        if (abs(M(12, 11)) > piv_val) then; piv_val = abs(M(12, 11)); p = 12_i32; end if
        if (.not. (piv_val > PIV_MIN)) then; x = 0.0_dp; info = 1_i32; return; end if
        if (p == 12_i32) then
            t = M(11, 11); M(11, 11) = M(12, 11); M(12, 11) = t
            t = M(11, 12); M(11, 12) = M(12, 12); M(12, 12) = t
            t = r(11);     r(11)     = r(12);     r(12)     = t
        end if
        inv_p = 1.0_dp / M(11, 11); inv_d(11) = inv_p
        pkj      = M(12, 11) * inv_p
        M(12, 12) = M(12, 12) - pkj * M(11, 12)
        r(12)    = r(12)    - pkj * r(11)

        if (.not. (abs(M(12, 12)) > PIV_MIN)) then
            x = 0.0_dp; info = 1_i32; return
        end if

        ! Back-substitution reusing cached inv_d(1:11) (only 1 division left)
        do i = 1_i32, 12_i32
            x(i) = r(i)
        end do
        xj = x(12) / M(12, 12); x(12) = xj
        do i = 1_i32, 11_i32; x(i) = x(i) - M(i, 12) * xj; end do
        xj = x(11) * inv_d(11); x(11) = xj
        do i = 1_i32, 10_i32; x(i) = x(i) - M(i, 11) * xj; end do
        xj = x(10) * inv_d(10); x(10) = xj
        do i = 1_i32, 9_i32;  x(i) = x(i) - M(i, 10) * xj; end do
        xj = x(9)  * inv_d(9);  x(9)  = xj
        do i = 1_i32, 8_i32;  x(i) = x(i) - M(i, 9)  * xj; end do
        xj = x(8)  * inv_d(8);  x(8)  = xj
        do i = 1_i32, 7_i32;  x(i) = x(i) - M(i, 8)  * xj; end do
        xj = x(7)  * inv_d(7);  x(7)  = xj
        do i = 1_i32, 6_i32;  x(i) = x(i) - M(i, 7)  * xj; end do
        xj = x(6)  * inv_d(6);  x(6)  = xj
        do i = 1_i32, 5_i32;  x(i) = x(i) - M(i, 6)  * xj; end do
        xj = x(5)  * inv_d(5);  x(5)  = xj
        do i = 1_i32, 4_i32;  x(i) = x(i) - M(i, 5)  * xj; end do
        xj = x(4)  * inv_d(4);  x(4)  = xj
        x(1) = x(1) - M(1, 4) * xj; x(2) = x(2) - M(2, 4) * xj; x(3) = x(3) - M(3, 4) * xj
        xj = x(3)  * inv_d(3);  x(3)  = xj
        x(1) = x(1) - M(1, 3) * xj; x(2) = x(2) - M(2, 3) * xj
        xj = x(2)  * inv_d(2);  x(2)  = xj
        x(1) = (x(1) - M(1, 2) * xj) * inv_d(1)

        info = 0_i32
    end subroutine solve_12x12

    ! Precompute exact Schur complement / Kron reduction.
    subroutine schur_factor(G_full, n, idx_a, na, idx_b, nb, S0, P, W, Binv, info)
        integer(i32), intent(in)  :: n, na, nb
        real(dp),     intent(in)  :: G_full(n, n)
        integer(i32), intent(in)  :: idx_a(na), idx_b(nb)
        real(dp),     intent(out) :: S0(na, na), P(na, nb), W(nb, na), Binv(nb, nb)
        integer(i32), intent(out) :: info

        real(dp)     :: Gaa(MAX_SCHUR, MAX_SCHUR), Gab(MAX_SCHUR, MAX_SCHUR)
        real(dp)     :: Gba(MAX_SCHUR, MAX_SCHUR), M(MAX_SCHUR, MAX_SCHUR)
        real(dp)     :: piv_val, t, inv_p, f, acc
        integer(i32) :: i, j, k, p_row, q

        if (na <= 0_i32 .or. nb <= 0_i32 .or. na > MAX_SCHUR .or. &
            nb > MAX_SCHUR .or. (na + nb) /= n) then
            info = 2_i32
            return
        end if

        do i = 1_i32, na
            if (idx_a(i) < 1_i32 .or. idx_a(i) > n) then
                info = 2_i32
                return
            end if
        end do
        do i = 1_i32, nb
            if (idx_b(i) < 1_i32 .or. idx_b(i) > n) then
                info = 2_i32
                return
            end if
        end do

        do j = 1_i32, na
            do i = 1_i32, na
                Gaa(i, j) = G_full(idx_a(i), idx_a(j))
            end do
            do i = 1_i32, nb
                Gba(i, j) = G_full(idx_b(i), idx_a(j))
            end do
        end do
        do j = 1_i32, nb
            do i = 1_i32, na
                Gab(i, j) = G_full(idx_a(i), idx_b(j))
            end do
            do i = 1_i32, nb
                M(i, j) = G_full(idx_b(i), idx_b(j))
                if (i == j) then
                    Binv(i, j) = 1.0_dp
                else
                    Binv(i, j) = 0.0_dp
                end if
            end do
        end do

        do k = 1_i32, nb
            p_row   = k
            piv_val = abs(M(k, k))
            do i = k + 1_i32, nb
                if (abs(M(i, k)) > piv_val) then
                    piv_val = abs(M(i, k))
                    p_row   = i
                end if
            end do
            if (.not. (piv_val > PIV_MIN)) then
                info = 1_i32
                return
            end if

            if (p_row /= k) then
                do j = k, nb
                    t           = M(k, j)
                    M(k, j)     = M(p_row, j)
                    M(p_row, j) = t
                end do
                do j = 1_i32, nb
                    t              = Binv(k, j)
                    Binv(k, j)     = Binv(p_row, j)
                    Binv(p_row, j) = t
                end do
            end if

            inv_p   = 1.0_dp / M(k, k)
            M(k, k) = 1.0_dp
            do j = k + 1_i32, nb
                M(k, j) = M(k, j) * inv_p
            end do
            do j = 1_i32, nb
                Binv(k, j) = Binv(k, j) * inv_p
            end do

            do i = 1_i32, nb
                if (i == k) cycle
                f       = M(i, k)
                M(i, k) = 0.0_dp
                do j = k + 1_i32, nb
                    M(i, j) = M(i, j) - f * M(k, j)
                end do
                do j = 1_i32, nb
                    Binv(i, j) = Binv(i, j) - f * Binv(k, j)
                end do
            end do
        end do

        do j = 1_i32, na
            do i = 1_i32, nb
                acc = 0.0_dp
                do q = 1_i32, nb
                    acc = acc + Binv(i, q) * Gba(q, j)
                end do
                W(i, j) = acc
            end do
        end do

        do j = 1_i32, nb
            do i = 1_i32, na
                acc = 0.0_dp
                do q = 1_i32, nb
                    acc = acc + Gab(i, q) * Binv(q, j)
                end do
                P(i, j) = acc
            end do
        end do

        do j = 1_i32, na
            do i = 1_i32, na
                acc = Gaa(i, j)
                do q = 1_i32, nb
                    acc = acc - Gab(i, q) * W(q, j)
                end do
                S0(i, j) = acc
            end do
        end do

        info = 0_i32
    end subroutine schur_factor

end module fast_linalg_mod
