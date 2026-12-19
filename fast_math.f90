module fast_math_mod
    use, intrinsic :: iso_fortran_env, only: int64
    use mna_core, only: dp, i32
    implicit none

    private
    public :: fast_exp
    public :: fast_log
    public :: fast_pow
    public :: fast_sinh
    public :: fast_cosh
    public :: fast_sinh_cosh
    public :: fast_atan

    real(dp), parameter :: LN2      = 0.69314718055994530942_dp
    real(dp), parameter :: INV_LN2  = 1.44269504088896340736_dp
    real(dp), parameter :: SQRT2    = 1.41421356237309504880_dp
    real(dp), parameter :: SQRT3    = 1.73205080756887729353_dp
    real(dp), parameter :: PI_HALF  = 1.57079632679489661923_dp
    real(dp), parameter :: PI_SIX   = 0.52359877559829887308_dp
    real(dp), parameter :: TAN_PI12 = 0.26794919243112270647_dp  ! 2 - sqrt(3)

    ! IEEE-754 binary64 bit patterns (constructed cleanly without BOZ warnings)
    integer(int64), parameter :: ONE_BITS  = ishft(1023_int64, 52)
    integer(int64), parameter :: MANT_MASK = ishft(1_int64, 52) - 1_int64

contains

    ! Fast double-precision exp(x) via base-2 reduction and degree-11 Horner Taylor.
    ! Max relative error across normal inputs is ~7e-15 (|r| <= ln(2)/2).
    pure function fast_exp(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y

        real(dp)     :: xc, r, p, pow2k
        integer(i32) :: k

        if (x <= -708.0_dp) then
            y = 0.0_dp
            return
        else if (x >= 700.0_dp) then
            xc = 700.0_dp
        else if (.not. (abs(x) < 708.0_dp)) then
            y = x   ! Propagate NaN
            return
        else
            xc = x
        end if

        k = int(xc * INV_LN2 + merge(0.5_dp, -0.5_dp, xc >= 0.0_dp), i32)
        r = xc - real(k, dp) * LN2

        p = 1.0_dp / 39916800.0_dp
        p = 1.0_dp / 3628800.0_dp + r * p
        p = 1.0_dp / 362880.0_dp  + r * p
        p = 1.0_dp / 40320.0_dp   + r * p
        p = 1.0_dp / 5040.0_dp    + r * p
        p = 1.0_dp / 720.0_dp     + r * p
        p = 1.0_dp / 120.0_dp     + r * p
        p = 1.0_dp / 24.0_dp      + r * p
        p = 1.0_dp / 6.0_dp       + r * p
        p = 0.5_dp                + r * p
        p = 1.0_dp                + r * p
        p = 1.0_dp                + r * p

        pow2k = transfer(ishft(int(k + 1023_i32, int64), 52), 1.0_dp)
        y     = p * pow2k
    end function fast_exp

    ! Fast double-precision ln(x) via IEEE-754 exponent extract and atanh series.
    ! Mantissa reduced into [1/sqrt(2), sqrt(2)] -> |t| <= 0.1716, error ~4e-13.
    pure function fast_log(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y

        integer(int64) :: bits
        integer(i32)   :: exp_i
        real(dp)       :: m, t, t2, p

        if (.not. (x < 1.0e308_dp)) then
            y = x   ! Propagate +Inf / NaN
            return
        else if (x < 1.0e-304_dp) then
            y = -700.0_dp
            return
        end if

        bits  = transfer(x, 0_int64)
        exp_i = int(ishft(bits, -52), i32) - 1023_i32
        m     = transfer(ior(iand(bits, MANT_MASK), ONE_BITS), 1.0_dp)

        if (m > SQRT2) then
            m     = m * 0.5_dp
            exp_i = exp_i + 1_i32
        end if

        t  = (m - 1.0_dp) / (m + 1.0_dp)
        t2 = t * t

        p = 1.0_dp / 13.0_dp
        p = 1.0_dp / 11.0_dp + t2 * p
        p = 1.0_dp / 9.0_dp  + t2 * p
        p = 1.0_dp / 7.0_dp  + t2 * p
        p = 1.0_dp / 5.0_dp  + t2 * p
        p = 1.0_dp / 3.0_dp  + t2 * p
        p = 1.0_dp           + t2 * p

        y = real(exp_i, dp) * LN2 + 2.0_dp * t * p
    end function fast_log

    ! Fast base^ex for strictly positive base (typical Koren tube exponents).
    pure function fast_pow(base, ex) result(y)
        real(dp), intent(in) :: base, ex
        real(dp) :: y

        if (base <= 0.0_dp) then
            y = 0.0_dp
        else
            y = fast_exp(ex * fast_log(base))
        end if
    end function fast_pow

    ! Compute both sinh(x) and cosh(x) from a single fast_exp call.
    ! Uses Taylor series for |x| < 0.01 to avoid cancellation near zero.
    pure subroutine fast_sinh_cosh(x, s_val, c_val)
        real(dp), intent(in)  :: x
        real(dp), intent(out) :: s_val, c_val

        real(dp) :: xc, x2, e, inv_e

        if (abs(x) < 1.0e-2_dp) then
            x2    = x * x
            s_val = x * (1.0_dp + x2 * (1.0_dp / 6.0_dp + x2 * (1.0_dp / 120.0_dp)))
            c_val = 1.0_dp + x2 * (0.5_dp + x2 * (1.0_dp / 24.0_dp))
            return
        end if

        if (.not. (abs(x) <= 700.0_dp)) then
            if (x < -700.0_dp) then
                xc = -700.0_dp
            else if (x > 700.0_dp) then
                xc = 700.0_dp
            else
                s_val = x   ! Propagate NaN
                c_val = x
                return
            end if
        else
            xc = x
        end if

        e     = fast_exp(xc)
        inv_e = 1.0_dp / e
        s_val = 0.5_dp * (e - inv_e)
        c_val = 0.5_dp * (e + inv_e)
    end subroutine fast_sinh_cosh

    pure function fast_sinh(x) result(s_val)
        real(dp), intent(in) :: x
        real(dp) :: s_val, c_val

        call fast_sinh_cosh(x, s_val, c_val)
    end function fast_sinh

    pure function fast_cosh(x) result(c_val)
        real(dp), intent(in) :: x
        real(dp) :: s_val, c_val

        call fast_sinh_cosh(x, s_val, c_val)
    end function fast_cosh

    ! Fast double-precision atan(x) via pi/2 + pi/6 reduction (|z| <= 2 - sqrt(3)).
    ! Truncation error at |z| = 0.26795 is ~1.1e-11.
    pure function fast_atan(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y

        real(dp) :: ax, t, z, z2, p, r
        logical  :: neg, inv_flag, shift_flag

        ax = abs(x)
        if (.not. (ax < 1.0e30_dp)) then
            if (x > 0.0_dp) then
                y = PI_HALF
            else if (x < 0.0_dp) then
                y = -PI_HALF
            else
                y = x   ! Propagate NaN
            end if
            return
        end if

        neg      = (x < 0.0_dp)
        inv_flag = (ax > 1.0_dp)
        if (inv_flag) then
            t = 1.0_dp / ax
        else
            t = ax
        end if

        shift_flag = (t > TAN_PI12)
        if (shift_flag) then
            z = (SQRT3 * t - 1.0_dp) / (SQRT3 + t)
        else
            z = t
        end if

        z2 = z * z
        p  = 1.0_dp / 15.0_dp
        p  = 1.0_dp / 13.0_dp - z2 * p
        p  = 1.0_dp / 11.0_dp - z2 * p
        p  = 1.0_dp / 9.0_dp  - z2 * p
        p  = 1.0_dp / 7.0_dp  - z2 * p
        p  = 1.0_dp / 5.0_dp  - z2 * p
        p  = 1.0_dp / 3.0_dp  - z2 * p
        p  = 1.0_dp           - z2 * p

        r = z * p
        if (shift_flag) r = PI_SIX + r
        if (inv_flag)   r = PI_HALF - r
        if (neg)        r = -r
        y = r
    end function fast_atan

end module fast_math_mod
