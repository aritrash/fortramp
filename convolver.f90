module convolver_mod
    use, intrinsic :: iso_c_binding, only: c_float
    use mna_core, only: dp, i32
    implicit none

    private
    public :: CONV_NORM_NONE, CONV_NORM_ENERGY, CONV_NORM_L1
    public :: convolver_init
    public :: convolver_load_ir
    public :: convolver_reset
    public :: convolver_process
    public :: convolver_get_info

    ! Normalization selectors for convolver_load_ir
    integer(i32), parameter :: CONV_NORM_NONE   = 0_i32   ! Raw IR gain
    integer(i32), parameter :: CONV_NORM_ENERGY = 1_i32   ! 1 / sqrt(sum(h^2))
    integer(i32), parameter :: CONV_NORM_L1     = 2_i32   ! 1 / sum(|h|)

    ! UPOLS FFT geometry: 512-sample hop (~10.67 ms @ 48 kHz), 1024-pt FFT
    integer(i32), parameter :: LOG2_N    = 10_i32
    integer(i32), parameter :: N_FFT     = 1024_i32
    integer(i32), parameter :: BLK       = 512_i32
    integer(i32), parameter :: N_HALF    = 512_i32
    integer(i32), parameter :: MAX_PARTS = 128_i32
    integer(i32), parameter :: MAX_TAPS  = MAX_PARTS * BLK   ! 65,536 taps (~1.365 s @ 48 kHz)

    real(dp), parameter :: PI        = 3.14159265358979323846_dp
    real(dp), parameter :: TWO_PI    = 6.28318530717958647692_dp
    real(dp), parameter :: INV_N_FFT = 1.0_dp / real(N_FFT, dp)

    ! Precomputed FFT lookup tables (computed once in convolver_init)
    integer(i32), save :: bit_rev(0:N_FFT - 1)
    real(dp),     save :: tw_re(0:N_HALF - 1)
    real(dp),     save :: tw_im(0:N_HALF - 1)

    ! Partitioned IR spectra and frequency-domain delay line (bins 0..N_HALF only).
    ! Left uninitialized so they live in .bss (0 bytes on disk, ~2 MB virtual RAM).
    real(dp), save :: H_re(0:N_HALF, 0:MAX_PARTS - 1)
    real(dp), save :: H_im(0:N_HALF, 0:MAX_PARTS - 1)
    real(dp), save :: fdl_re(0:N_HALF, 0:MAX_PARTS - 1)
    real(dp), save :: fdl_im(0:N_HALF, 0:MAX_PARTS - 1)

    ! Overlap-save sliding window, output FIFO, and scratch FFT buffers
    real(dp), save :: x_win(0:N_FFT - 1)
    real(dp), save :: out_buf(0:BLK - 1)
    real(dp), save :: fft_re(0:N_FFT - 1)
    real(dp), save :: fft_im(0:N_FFT - 1)
    real(dp), save :: acc_re(0:N_FFT - 1)
    real(dp), save :: acc_im(0:N_FFT - 1)

    ! Persistent state and metadata
    logical,      save :: inited_s    = .false.
    logical,      save :: ir_loaded_s = .false.
    real(dp),     save :: fs_host_s   = 48000.0_dp
    real(dp),     save :: ir_gain_s   = 0.0_dp
    integer(i32), save :: n_parts_s   = 0_i32
    integer(i32), save :: n_taps_s    = 0_i32
    integer(i32), save :: fdl_pos_s   = 0_i32
    integer(i32), save :: in_pos_s    = 0_i32
    integer(i32), save :: out_pos_s   = 0_i32

contains

    ! Precompute bit-reversal indices and forward twiddle factors, then clear state.
    subroutine convolver_init(fs_host) bind(C, name="convolver_init")
        real(dp), value, intent(in) :: fs_host

        integer(i32) :: i, b, v, r, k
        real(dp)     :: theta

        if (fs_host >= 8000.0_dp .and. fs_host <= 384000.0_dp) then
            fs_host_s = fs_host
        else
            fs_host_s = 48000.0_dp
        end if

        do i = 0_i32, N_FFT - 1_i32
            v = i
            r = 0_i32
            do b = 1_i32, LOG2_N
                r = ior(ishft(r, 1_i32), iand(v, 1_i32))
                v = ishft(v, -1_i32)
            end do
            bit_rev(i) = r
        end do

        do k = 0_i32, N_HALF - 1_i32
            theta    = -TWO_PI * real(k, dp) * INV_N_FFT
            tw_re(k) = cos(theta)
            tw_im(k) = sin(theta)
        end do

        ir_loaded_s = .false.
        ir_gain_s   = 0.0_dp
        n_parts_s   = 0_i32
        n_taps_s    = 0_i32
        inited_s    = .true.

        call convolver_reset()
    end subroutine convolver_init

    ! Clear audio overlap window, output FIFO, and frequency-domain delay line.
    ! Leaves the currently loaded IR spectra untouched.
    subroutine convolver_reset() bind(C, name="convolver_reset")
        integer(i32) :: i, k, p

        do i = 0_i32, N_FFT - 1_i32
            x_win(i) = 0.0_dp
        end do
        do i = 0_i32, BLK - 1_i32
            out_buf(i) = 0.0_dp
        end do

        do p = 0_i32, MAX_PARTS - 1_i32
            do k = 0_i32, N_HALF
                fdl_re(k, p) = 0.0_dp
                fdl_im(k, p) = 0.0_dp
            end do
        end do

        fdl_pos_s = 0_i32
        in_pos_s  = 0_i32
        out_pos_s = 0_i32
    end subroutine convolver_reset

    ! In-place iterative radix-2 DIT Cooley-Tukey FFT on length-1024 arrays.
    subroutine fft_exec(re, im, inverse)
        real(dp), intent(inout) :: re(0:N_FFT - 1)
        real(dp), intent(inout) :: im(0:N_FFT - 1)
        logical,  intent(in)    :: inverse

        integer(i32) :: i, j, r, stage, half_len, blk_len, step_tw, start_i, tw_idx
        integer(i32) :: idx1, idx2
        real(dp)     :: tmp, sign_im, wr, wi, tr, ti

        ! Bit-reversal permutation
        do i = 0_i32, N_FFT - 1_i32
            r = bit_rev(i)
            if (r > i) then
                tmp   = re(i)
                re(i) = re(r)
                re(r) = tmp
                tmp   = im(i)
                im(i) = im(r)
                im(r) = tmp
            end if
        end do

        if (inverse) then
            sign_im = 1.0_dp
        else
            sign_im = -1.0_dp
        end if

        half_len = 1_i32
        step_tw  = N_HALF
        do stage = 1_i32, LOG2_N
            blk_len = ishft(half_len, 1_i32)
            do start_i = 0_i32, N_FFT - 1_i32, blk_len
                tw_idx = 0_i32
                do j = 0_i32, half_len - 1_i32
                    idx1 = start_i + j
                    idx2 = idx1 + half_len
                    wr   = tw_re(tw_idx)
                    wi   = tw_im(tw_idx) * sign_im
                    if (inverse) wi = -tw_im(tw_idx)
                    tr       = wr * re(idx2) - wi * im(idx2)
                    ti       = wr * im(idx2) + wi * re(idx2)
                    re(idx2) = re(idx1) - tr
                    im(idx2) = im(idx1) - ti
                    re(idx1) = re(idx1) + tr
                    im(idx1) = im(idx1) + ti
                    tw_idx   = tw_idx + step_tw
                end do
            end do
            half_len = blk_len
            step_tw  = ishft(step_tw, -1_i32)
        end do
    end subroutine fft_exec

    ! Blackman-windowed sinc interpolation at fractional input sample t_in.
    ! Note: ir_buf is 1-based assumed-size, so input sample j sits at ir_buf(j + 1).
    function resamp_sample(ir_buf, ir_len, t_in, fc, half_w) result(val)
        real(c_float), intent(in) :: ir_buf(*)
        integer(i32),  intent(in) :: ir_len, half_w
        real(dp),      intent(in) :: t_in, fc
        real(dp) :: val

        integer(i32) :: c_idx, j_lo, j_hi, j
        real(dp)     :: d, u, x_w, sinc_v, win_v, w, acc, w_sum, s_in

        c_idx = int(t_in, i32)
        j_lo  = max(0_i32, c_idx - half_w)
        j_hi  = min(ir_len - 1_i32, c_idx + half_w)

        acc   = 0.0_dp
        w_sum = 0.0_dp
        do j = j_lo, j_hi
            d   = t_in - real(j, dp)
            x_w = d / real(half_w, dp)
            if (abs(x_w) >= 1.0_dp) cycle

            u = 2.0_dp * fc * d
            if (abs(u) < 1.0e-9_dp) then
                sinc_v = 1.0_dp
            else
                sinc_v = sin(PI * u) / (PI * u)
            end if

            win_v = 0.42_dp - 0.5_dp * cos(PI * (x_w + 1.0_dp)) &
                            + 0.08_dp * cos(TWO_PI * (x_w + 1.0_dp))
            w = sinc_v * win_v

            s_in = real(ir_buf(j + 1_i32), dp)
            if (.not. (abs(s_in) <= 1.0e6_dp)) s_in = 0.0_dp

            acc   = acc + s_in * w
            w_sum = w_sum + w
        end do

        if (abs(w_sum) > 1.0e-9_dp) then
            val = acc / w_sum
        else
            val = 0.0_dp
        end if
    end function resamp_sample

    ! Load a mono float32 IR into partitioned spectra (resampling if fs_ir /= fs_host).
    ! System V ABI registers:
    !   rdi = ir_buf, esi = ir_len, xmm0 = fs_ir, edx = norm_mode, xmm1 = wet_gain
    subroutine convolver_load_ir(ir_buf, ir_len, fs_ir, norm_mode, wet_gain) &
            bind(C, name="convolver_load_ir")
        real(c_float), intent(in)        :: ir_buf(*)
        integer(i32),  value, intent(in) :: ir_len, norm_mode
        real(dp),      value, intent(in) :: fs_ir, wet_gain

        integer(i32) :: out_len, n_parts, p, n, idx, k, half_w
        real(dp)     :: step, fc, out_len_f, wet_safe, s_val
        real(dp)     :: e_sum, l1_sum, norm_gain, total_gain
        logical      :: exact_rate

        if (.not. inited_s) call convolver_init(48000.0_dp)

        call convolver_reset()
        ir_loaded_s = .false.
        ir_gain_s   = 0.0_dp
        n_parts_s   = 0_i32
        n_taps_s    = 0_i32

        if (ir_len <= 0_i32) return
        if (.not. (fs_ir >= 8000.0_dp .and. fs_ir <= 384000.0_dp)) return

        if (abs(wet_gain) <= 100.0_dp) then
            wet_safe = wet_gain
        else
            wet_safe = 1.0_dp
        end if

        if (abs(fs_ir - fs_host_s) <= 0.5_dp) then
            exact_rate = .true.
            step       = 1.0_dp
            fc         = 0.45_dp
            half_w     = 16_i32
            out_len    = min(ir_len, MAX_TAPS)
        else
            exact_rate = .false.
            step       = fs_ir / fs_host_s
            fc         = 0.45_dp / max(1.0_dp, step)
            half_w     = min(64_i32, max(16_i32, int(16.0_dp * max(1.0_dp, step), i32)))
            out_len_f  = real(ir_len, dp) / step
            if (out_len_f >= real(MAX_TAPS, dp)) then
                out_len = MAX_TAPS
            else if (out_len_f <= 0.0_dp) then
                out_len = 0_i32
            else
                out_len = int(out_len_f, i32)
            end if
        end if

        if (out_len <= 0_i32) return

        n_parts = (out_len + BLK - 1_i32) / BLK
        if (n_parts > MAX_PARTS) n_parts = MAX_PARTS

        e_sum  = 0.0_dp
        l1_sum = 0.0_dp

        ! Build each 512-sample partition zero-padded to 1024 and forward-FFT once
        do p = 0_i32, n_parts - 1_i32
            do n = 0_i32, N_FFT - 1_i32
                fft_re(n) = 0.0_dp
                fft_im(n) = 0.0_dp
            end do

            do n = 0_i32, BLK - 1_i32
                idx = p * BLK + n
                if (idx >= out_len) exit

                if (exact_rate) then
                    s_val = real(ir_buf(idx + 1_i32), dp)
                    if (.not. (abs(s_val) <= 1.0e6_dp)) s_val = 0.0_dp
                else
                    s_val = resamp_sample(ir_buf, ir_len, real(idx, dp) * step, fc, half_w)
                end if

                fft_re(n) = s_val
                e_sum     = e_sum + s_val * s_val
                l1_sum    = l1_sum + abs(s_val)
            end do

            call fft_exec(fft_re, fft_im, .false.)

            do k = 0_i32, N_HALF
                H_re(k, p) = fft_re(k)
                H_im(k, p) = fft_im(k)
            end do
        end do

        if (.not. (e_sum > 1.0e-24_dp)) return

        select case (norm_mode)
        case (CONV_NORM_ENERGY)
            norm_gain = 1.0_dp / sqrt(e_sum)
        case (CONV_NORM_L1)
            if (l1_sum > 1.0e-12_dp) then
                norm_gain = 1.0_dp / l1_sum
            else
                norm_gain = 1.0_dp
            end if
        case default
            norm_gain = 1.0_dp
        end select

        total_gain = norm_gain * wet_safe

        ! Apply normalization in frequency domain (avoids running a second FFT pass)
        do p = 0_i32, n_parts - 1_i32
            do k = 0_i32, N_HALF
                H_re(k, p) = H_re(k, p) * total_gain
                H_im(k, p) = H_im(k, p) * total_gain
            end do
        end do

        n_parts_s   = n_parts
        n_taps_s    = out_len
        ir_gain_s   = total_gain
        ir_loaded_s = .true.
    end subroutine convolver_load_ir

    ! Execute one 512-sample overlap-save block:
    !   1. FFT x_win(0:1023) -> FDL slot fdl_pos_s
    !   2. Partitioned complex MAC across bins 0..N_HALF + Hermitian mirror
    !   3. Inverse FFT -> copy valid linear output (512:1023) into out_buf(0:511)
    !   4. Slide x_win(512:1023) -> x_win(0:511)
    subroutine process_block()
        integer(i32) :: i, k, p, slot
        real(dp)     :: xr, xi, hr, hi

        do i = 0_i32, N_FFT - 1_i32
            fft_re(i) = x_win(i)
            fft_im(i) = 0.0_dp
        end do
        call fft_exec(fft_re, fft_im, .false.)

        do k = 0_i32, N_HALF
            fdl_re(k, fdl_pos_s) = fft_re(k)
            fdl_im(k, fdl_pos_s) = fft_im(k)
        end do

        ! Partition 0 initializes accumulator directly
        do k = 0_i32, N_HALF
            xr        = fdl_re(k, fdl_pos_s)
            xi        = fdl_im(k, fdl_pos_s)
            hr        = H_re(k, 0_i32)
            hi        = H_im(k, 0_i32)
            acc_re(k) = xr * hr - xi * hi
            acc_im(k) = xr * hi + xi * hr
        end do

        ! Remaining partitions (column-major stride-1 reads)
        do p = 1_i32, n_parts_s - 1_i32
            slot = fdl_pos_s - p
            if (slot < 0_i32) slot = slot + MAX_PARTS
            do k = 0_i32, N_HALF
                xr        = fdl_re(k, slot)
                xi        = fdl_im(k, slot)
                hr        = H_re(k, p)
                hi        = H_im(k, p)
                acc_re(k) = acc_re(k) + (xr * hr - xi * hi)
                acc_im(k) = acc_im(k) + (xr * hi + xi * hr)
            end do
        end do

        ! DC & Nyquist are purely real; mirror bins 1..511 -> 1023..513
        acc_im(0_i32)  = 0.0_dp
        acc_im(N_HALF) = 0.0_dp
        do k = 1_i32, N_HALF - 1_i32
            acc_re(N_FFT - k) =  acc_re(k)
            acc_im(N_FFT - k) = -acc_im(k)
        end do

        call fft_exec(acc_re, acc_im, .true.)

        ! Valid non-aliased linear convolution sits in the upper half (512..1023)
        do i = 0_i32, BLK - 1_i32
            out_buf(i) = acc_re(BLK + i) * INV_N_FFT
        end do

        ! Slide upper half of input window into lower half for next overlap block
        do i = 0_i32, BLK - 1_i32
            x_win(i) = x_win(BLK + i)
        end do

        fdl_pos_s = fdl_pos_s + 1_i32
        if (fdl_pos_s >= MAX_PARTS) fdl_pos_s = 0_i32
    end subroutine process_block

    ! Convolve an in-place mono float32 buffer of arbitrary length n_samples.
    ! Fixed latency is BLK = 512 samples (~10.67 ms @ 48 kHz).
    ! Acts as a clean pass-through if no IR is loaded.
    subroutine convolver_process(buf, n_samples) bind(C, name="convolver_process")
        integer(i32),  value, intent(in)    :: n_samples
        real(c_float),        intent(inout) :: buf(n_samples)

        integer(i32) :: i
        real(dp)     :: x_in

        if (n_samples <= 0_i32 .or. .not. ir_loaded_s) return

        do i = 1_i32, n_samples
            x_in                 = real(buf(i), dp)
            buf(i)               = real(out_buf(out_pos_s), c_float)
            x_win(BLK + in_pos_s) = x_in

            in_pos_s  = in_pos_s + 1_i32
            out_pos_s = out_pos_s + 1_i32

            if (in_pos_s >= BLK) then
                call process_block()
                in_pos_s  = 0_i32
                out_pos_s = 0_i32
            end if
        end do
    end subroutine convolver_process

    ! Retrieve loaded IR metadata and applied gain (for harness diagnostics).
    subroutine convolver_get_info(n_parts, n_taps, blk_size, fft_size, ir_gain) &
            bind(C, name="convolver_get_info")
        integer(i32), intent(out) :: n_parts, n_taps, blk_size, fft_size
        real(dp),     intent(out) :: ir_gain

        n_parts  = n_parts_s
        n_taps   = n_taps_s
        blk_size = BLK
        fft_size = N_FFT
        ir_gain  = ir_gain_s
    end subroutine convolver_get_info

end module convolver_mod
