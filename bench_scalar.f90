program bench_scalar
    use, intrinsic :: iso_fortran_env, only: int64
    use mna_core, only: dp, i32
    implicit none

    integer(i32), parameter :: N_IT = 5000000_i32
    integer(int64) :: t0, t1, rate
    integer(i32)   :: k, arg_n
    real(dp)       :: eps, y, x, sh, ch, e, ie, ex_v, sink

    arg_n = command_argument_count()
    eps   = 1.0e-9_dp * real(arg_n, dp)
    ex_v  = 0.4_dp + eps
    sink  = 0.0_dp

    y = 0.4_dp + eps
    call system_clock(t0, rate)
    do k = 1_i32, N_IT
        y = exp(-1.5_dp + 0.01_dp * y)
    end do
    call system_clock(t1); sink = sink + y
    call report("scalar exp", t0, t1, rate)

    y = 1.5_dp + eps
    call system_clock(t0)
    do k = 1_i32, N_IT
        y = log(2.0_dp + 0.1_dp * y)
    end do
    call system_clock(t1); sink = sink + y
    call report("scalar log", t0, t1, rate)

    y = 1.5_dp + eps
    call system_clock(t0)
    do k = 1_i32, N_IT
        y = (2.0_dp + 0.1_dp * y) ** ex_v
    end do
    call system_clock(t1); sink = sink + y
    call report("scalar pow(x,0.4)", t0, t1, rate)

    y = 1.5_dp + eps
    call system_clock(t0)
    do k = 1_i32, N_IT
        y = exp(ex_v * log(2.0_dp + 0.1_dp * y))
    end do
    call system_clock(t1); sink = sink + y
    call report("scalar exp(c*log)", t0, t1, rate)

    y = 0.5_dp + eps
    call system_clock(t0)
    do k = 1_i32, N_IT
        y = atan(1.5_dp + 0.1_dp * y)
    end do
    call system_clock(t1); sink = sink + y
    call report("scalar atan", t0, t1, rate)

    y = 0.2_dp + eps
    call system_clock(t0)
    do k = 1_i32, N_IT
        x  = 0.3_dp + 0.05_dp * y
        sh = sinh(x); ch = cosh(x)
        y  = sh + 0.5_dp * ch
    end do
    call system_clock(t1); sink = sink + y
    call report("scalar sinh+cosh", t0, t1, rate)

    y = 0.2_dp + eps
    call system_clock(t0)
    do k = 1_i32, N_IT
        x  = 0.3_dp + 0.05_dp * y
        e  = exp(x); ie = 1.0_dp / e
        sh = 0.5_dp * (e - ie); ch = 0.5_dp * (e + ie)
        y  = sh + 0.5_dp * ch
    end do
    call system_clock(t1); sink = sink + y
    call report("scalar exp->sh+ch", t0, t1, rate)

    write(*, '(A, ES12.4)') "sink=", sink

contains
    subroutine report(label, c0, c1, crate)
        character(*),   intent(in) :: label
        integer(int64), intent(in) :: c0, c1, crate
        write(*, '(A20, F8.2, A)') label, (real(c1 - c0, dp) * 1.0e9_dp) / (real(crate, dp) * real(N_IT, dp)), " ns/call"
    end subroutine report
end program bench_scalar
