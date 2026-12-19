default rel

global _start

extern convolver_init
extern convolver_load_ir
extern convolver_process
extern convolver_get_info

; Linux x86-64 syscall numbers & flags
%define SYS_READ       0
%define SYS_WRITE      1
%define SYS_CLOSE      3
%define SYS_LSEEK      8
%define SYS_EXIT       60
%define SYS_OPENAT     257

%define AT_FDCWD       -100
%define O_WR_CREATE    577          ; O_WRONLY | O_CREAT | O_TRUNC
%define FILE_MODE      0x1a4        ; 0644
%define SEEK_SET       0
%define SEEK_CUR       1

; Build-time knobs
%define IR_NORM_MODE   1            ; 0 = raw, 1 = unit-energy (1/sqrt(sum h^2)), 2 = L1
%define IN_STEREO_MODE 0            ; 0 = 0.5*(L+R) sum, 1 = Left only, 2 = Right only
%define IR_STEREO_MODE 0            ; 0 = 0.5*(L+R) sum, 1 = Left mic, 2 = Right mic
%define CHUNK_FRAMES   4096
%define IR_MAX_FRAMES  262144       ; ~5.46 s @ 48 kHz (convolver caps at 65,536 host taps)

; wav_info struct layout (40 bytes):
;   +0  qword fd
;   +8  qword data_bytes
;   +16 qword total_frames
;   +24 dword sample_rate
;   +28 dword channels
;   +32 dword bits_per_sample
;   +36 dword fmt_code (1 = PCM int, 3 = IEEE float32)

section .rodata
    align 16
    abs_mask_f64   dq 0x7fffffffffffffff, 0x0
    abs_mask_f32   dd 0x7fffffff, 0, 0, 0
    oor_limit_f64  dq 1.0e15

    align 8
    ir_wet_gain    dq 0.18          ; Trim applied after normalization (adjust from Peak readout)
    scale_x1000    dq 1000.0

    align 4
    inv_32768      dd 0x38000000    ; 2^-15 = 1.0 / 32768.0
    inv_8388608    dd 0x34000000    ; 2^-23 = 1.0 / 8388608.0
    inv_2147483648 dd 0x30000000    ; 2^-31 = 1.0 / 2147483648.0
    half_f         dd 0.5
    one_f          dd 1.0
    max_i16_f      dd 32767.0
    min_i16_f      dd -32767.0

section .data
    in_wav  dq -1, 0, 0, 0, 0
    ir_wav  dq -1, 0, 0, 0, 0
    fd_out  dq -1

    msg_usage      db "Usage: ./conv_run <amp_in.wav> <cab_out.wav> <ir.wav>", 10, 0
    msg_open_in    db "Error: could not open input WAV.", 10, 0
    msg_open_ir    db "Error: could not open IR WAV.", 10, 0
    msg_open_out   db "Error: could not create output WAV.", 10, 0
    msg_bad_in     db "Error: unsupported input WAV (need 16/24/32-bit PCM or f32, 1-2 ch).", 10, 0
    msg_bad_ir     db "Error: unsupported IR WAV (need 16/24/32-bit PCM or f32, 1-2 ch).", 10, 0
    msg_ir_empty   db "Error: IR WAV is empty or silent.", 10, 0
    msg_io_err     db "Error: file I/O failed.", 10, 0
    msg_oor        db "NaN/OOR", 10, 0

    hdr_ir         db "--- Cab IR ---", 10, 0
    lbl_ir_fs      db "IR rate (Hz):     ", 0
    lbl_ir_ch      db "IR channels:      ", 0
    lbl_ir_bits    db "IR bits/sample:   ", 0
    lbl_ir_fmt     db "IR fmt (1=PCM,3=F):", 0
    lbl_ir_in      db "IR frames read:   ", 0
    lbl_ir_taps    db "IR host taps:     ", 0
    lbl_ir_parts   db "FFT partitions:   ", 0
    lbl_ir_blk     db "Block latency:    ", 0
    lbl_ir_gain    db "IR gain (x1000):  ", 0

    hdr_run        db "--- Convolution Stats ---", 10, 0
    lbl_in_fs      db "Input rate (Hz):  ", 0
    lbl_in_ch      db "Input channels:   ", 0
    lbl_in_bits    db "Input bits/samp:  ", 0
    lbl_frames     db "Output frames:    ", 0
    lbl_peak       db "Peak out (x1000): ", 0
    lbl_clips      db "Clipped samples:  ", 0
    lbl_cycles     db "DSP cycles:       ", 0
    lbl_cpf        db "Cycles / frame:   ", 0

section .bss
    align 16
    float_buf      resd CHUNK_FRAMES
    ir_f32_buf     resd IR_MAX_FRAMES
    in_raw_buf     resb (CHUNK_FRAMES * 8)   ; worst case: stereo 32-bit
    out_pcm_buf    resb (CHUNK_FRAMES * 4)   ; dual-mono stereo s16le

    align 8
    in_path        resq 1
    out_path       resq 1
    ir_path        resq 1
    ir_loaded      resq 1
    skip_rem       resq 1
    frames_written resq 1
    clip_count     resq 1
    t_start        resq 1
    total_cycles   resq 1
    c_ir_gain      resq 1

    c_nparts       resd 1
    c_ntaps        resd 1
    c_blk          resd 1
    c_fft          resd 1
    peak_out_f     resd 1
    mxcsr_tmp      resd 1

    hdr_buf        resb 16
    fmt_buf        resb 48
    out_wav_hdr    resb 44
    num_buf        resb 32

section .text
_start:
    mov  rax, [rsp]
    cmp  rax, 4
    jl   .err_usage
    mov  rax, [rsp + 16]
    mov  [in_path], rax
    mov  rax, [rsp + 24]
    mov  [out_path], rax
    mov  rax, [rsp + 32]
    mov  [ir_path], rax

    ; Keep rsp 16-byte aligned for all calls into compiled Fortran
    and  rsp, -16

    ; Enable FTZ (bit 15) and DAZ (bit 6) in MXCSR to kill denormal stalls
    stmxcsr dword [mxcsr_tmp]
    or      dword [mxcsr_tmp], 0x8040
    ldmxcsr dword [mxcsr_tmp]

    ; 1. Open and parse input WAV header
    mov  rdi, [in_path]
    lea  rsi, [in_wav]
    call wav_open
    cmp  eax, -1
    je   .err_open_in
    cmp  eax, -2
    je   .err_bad_in
    test eax, eax
    js   .err_io

    ; 2. Open and parse cab IR WAV header
    mov  rdi, [ir_path]
    lea  rsi, [ir_wav]
    call wav_open
    cmp  eax, -1
    je   .err_open_ir
    cmp  eax, -2
    je   .err_bad_ir
    test eax, eax
    js   .err_io

    ; 3. Read IR WAV samples into mono float32 buffer (capped at IR_MAX_FRAMES)
    mov  r12, [ir_wav + 16]
    mov  rax, IR_MAX_FRAMES
    cmp  r12, rax
    cmova r12, rax
    xor  r13d, r13d                 ; ir_loaded = 0

    mov  r14d, dword [ir_wav + 32]
    shr  r14d, 3
    imul r14d, dword [ir_wav + 28]  ; IR block_align

.ir_load_loop:
    test r12, r12
    jz   .ir_load_done

    mov   rbx, CHUNK_FRAMES
    cmp   r12, rbx
    cmovb rbx, r12

    mov  rdi, [ir_wav + 0]
    lea  rsi, [in_raw_buf]
    mov  rdx, rbx
    imul rdx, r14
    call read_exact
    test rax, rax
    js   .err_io
    jz   .ir_load_done

    xor  edx, edx
    div  r14
    test rax, rax
    jz   .ir_load_done
    mov  rbx, rax

    lea  rsi, [in_raw_buf]
    lea  rdi, [ir_f32_buf]
    lea  rdi, [rdi + r13 * 4]
    mov  rcx, rbx
    mov  r8d, dword [ir_wav + 28]
    mov  r9d, dword [ir_wav + 32]
    mov  r10d, dword [ir_wav + 36]
    mov  r11d, IR_STEREO_MODE
    call decode_samples_f32

    add  r13, rbx
    sub  r12, rbx
    jmp  .ir_load_loop

.ir_load_done:
    mov  [ir_loaded], r13
    mov  rdi, [ir_wav + 0]
    mov  eax, SYS_CLOSE
    syscall
    mov  qword [ir_wav + 0], -1

    cmp  qword [ir_loaded], 0
    je   .err_ir_empty

    ; 4. Initialize convolver at input host rate & load IR (resamples automatically if needed)
    cvtsi2sd xmm0, dword [in_wav + 24]
    call     convolver_init

    lea      rdi, [ir_f32_buf]
    mov      esi, dword [ir_loaded]
    cvtsi2sd xmm0, dword [ir_wav + 24]
    mov      edx, IR_NORM_MODE
    movsd    xmm1, [ir_wet_gain]
    call     convolver_load_ir

    lea  rdi, [c_nparts]
    lea  rsi, [c_ntaps]
    lea  rdx, [c_blk]
    lea  rcx, [c_fft]
    lea  r8,  [c_ir_gain]
    call convolver_get_info

    cmp  dword [c_ntaps], 0
    jle  .err_ir_empty

    ; 5. Create output WAV and write placeholder 44-byte header
    mov  eax, SYS_OPENAT
    mov  edi, AT_FDCWD
    mov  rsi, [out_path]
    mov  edx, O_WR_CREATE
    mov  r10d, FILE_MODE
    syscall
    test rax, rax
    js   .err_open_out
    mov  [fd_out], rax

    xor  edi, edi
    mov  esi, dword [in_wav + 24]
    call fill_out_header
    mov  rdi, [fd_out]
    lea  rsi, [out_wav_hdr]
    mov  edx, 44
    call write_exact
    test rax, rax
    js   .err_io

    ; 6. Stream input WAV through convolver (trim first c_blk latency frames)
    mov  eax, dword [c_blk]
    mov  [skip_rem], rax
    mov  qword [frames_written], 0
    mov  qword [clip_count], 0
    mov  qword [total_cycles], 0
    mov  dword [peak_out_f], 0

    mov  r12, [in_wav + 16]         ; frames remaining
    mov  r14d, dword [in_wav + 32]
    shr  r14d, 3
    imul r14d, dword [in_wav + 28]  ; input block_align

.audio_loop:
    test r12, r12
    jz   .flush_latency

    mov   rbx, CHUNK_FRAMES
    cmp   r12, rbx
    cmovb rbx, r12

    mov  rdi, [in_wav + 0]
    lea  rsi, [in_raw_buf]
    mov  rdx, rbx
    imul rdx, r14
    call read_exact
    test rax, rax
    js   .err_io
    jz   .flush_latency

    xor  edx, edx
    div  r14
    test rax, rax
    jz   .flush_latency
    mov  rbx, rax

    lea  rsi, [in_raw_buf]
    lea  rdi, [float_buf]
    mov  rcx, rbx
    mov  r8d, dword [in_wav + 28]
    mov  r9d, dword [in_wav + 32]
    mov  r10d, dword [in_wav + 36]
    mov  r11d, IN_STEREO_MODE
    call decode_samples_f32

    lea  rsi, [float_buf]
    mov  edi, ebx
    call process_and_write_chunk
    test eax, eax
    js   .err_io

    sub  r12, rbx
    jmp  .audio_loop

.flush_latency:
    ; Push c_blk trailing zeros so output aligns sample-for-sample with input
    mov  ecx, dword [c_blk]
    cmp  ecx, CHUNK_FRAMES
    jbe  .flush_ok
    mov  ecx, CHUNK_FRAMES
.flush_ok:
    mov  r12d, ecx
    cld
    lea  rdi, [float_buf]
    xor  eax, eax
    rep  stosd

    lea  rsi, [float_buf]
    mov  edi, r12d
    call process_and_write_chunk
    test eax, eax
    js   .err_io

    ; 7. Finalize output 44-byte WAV header
    mov  eax, SYS_LSEEK
    mov  rdi, [fd_out]
    xor  esi, esi
    xor  edx, edx                   ; SEEK_SET
    syscall
    test rax, rax
    js   .err_io

    mov  rax, [frames_written]
    shl  rax, 2
    mov  edi, eax
    mov  esi, dword [in_wav + 24]
    call fill_out_header
    mov  rdi, [fd_out]
    lea  rsi, [out_wav_hdr]
    mov  edx, 44
    call write_exact
    test rax, rax
    js   .err_io

    mov  eax, SYS_CLOSE
    mov  rdi, [fd_out]
    syscall
    mov  eax, SYS_CLOSE
    mov  rdi, [in_wav + 0]
    syscall

    ; 8. Print IR metadata and convolution stats
    mov  edi, 1
    lea  rsi, [hdr_ir]
    call print_cstr_fd

    mov  edi, 1
    lea  rsi, [lbl_ir_fs]
    call print_cstr_fd
    mov  edi, dword [ir_wav + 24]
    call print_u64

    mov  edi, 1
    lea  rsi, [lbl_ir_ch]
    call print_cstr_fd
    mov  edi, dword [ir_wav + 28]
    call print_u64

    mov  edi, 1
    lea  rsi, [lbl_ir_bits]
    call print_cstr_fd
    mov  edi, dword [ir_wav + 32]
    call print_u64

    mov  edi, 1
    lea  rsi, [lbl_ir_fmt]
    call print_cstr_fd
    mov  edi, dword [ir_wav + 36]
    call print_u64

    mov  edi, 1
    lea  rsi, [lbl_ir_in]
    call print_cstr_fd
    mov  rdi, [ir_loaded]
    call print_u64

    mov  edi, 1
    lea  rsi, [lbl_ir_taps]
    call print_cstr_fd
    mov  edi, dword [c_ntaps]
    call print_u64

    mov  edi, 1
    lea  rsi, [lbl_ir_parts]
    call print_cstr_fd
    mov  edi, dword [c_nparts]
    call print_u64

    mov  edi, 1
    lea  rsi, [lbl_ir_blk]
    call print_cstr_fd
    mov  edi, dword [c_blk]
    call print_u64

    mov   edi, 1
    lea   rsi, [lbl_ir_gain]
    call  print_cstr_fd
    movsd xmm0, [c_ir_gain]
    movsd xmm1, [scale_x1000]
    call  print_scaled_sd

    mov  edi, 1
    lea  rsi, [hdr_run]
    call print_cstr_fd

    mov  edi, 1
    lea  rsi, [lbl_in_fs]
    call print_cstr_fd
    mov  edi, dword [in_wav + 24]
    call print_u64

    mov  edi, 1
    lea  rsi, [lbl_in_ch]
    call print_cstr_fd
    mov  edi, dword [in_wav + 28]
    call print_u64

    mov  edi, 1
    lea  rsi, [lbl_in_bits]
    call print_cstr_fd
    mov  edi, dword [in_wav + 32]
    call print_u64

    mov  edi, 1
    lea  rsi, [lbl_frames]
    call print_cstr_fd
    mov  rdi, [frames_written]
    call print_u64

    mov      edi, 1
    lea      rsi, [lbl_peak]
    call     print_cstr_fd
    cvtss2sd xmm0, dword [peak_out_f]
    movsd    xmm1, [scale_x1000]
    call     print_scaled_sd

    mov  edi, 1
    lea  rsi, [lbl_clips]
    call print_cstr_fd
    mov  rdi, [clip_count]
    call print_u64

    mov  edi, 1
    lea  rsi, [lbl_cycles]
    call print_cstr_fd
    mov  rdi, [total_cycles]
    call print_u64

    mov  edi, 1
    lea  rsi, [lbl_cpf]
    call print_cstr_fd
    mov  rdi, [total_cycles]
    mov  rsi, [frames_written]
    call print_cpf

    mov  eax, SYS_EXIT
    xor  edi, edi
    syscall

; --- Error paths (scoped strictly inside _start) ---
.err_usage:
    mov  edi, 2
    lea  rsi, [msg_usage]
    call print_cstr_fd
    jmp  .exit_fail
.err_open_in:
    mov  edi, 2
    lea  rsi, [msg_open_in]
    call print_cstr_fd
    jmp  .exit_fail
.err_open_ir:
    mov  edi, 2
    lea  rsi, [msg_open_ir]
    call print_cstr_fd
    jmp  .cleanup_err
.err_open_out:
    mov  edi, 2
    lea  rsi, [msg_open_out]
    call print_cstr_fd
    jmp  .cleanup_err
.err_bad_in:
    mov  edi, 2
    lea  rsi, [msg_bad_in]
    call print_cstr_fd
    jmp  .cleanup_err
.err_bad_ir:
    mov  edi, 2
    lea  rsi, [msg_bad_ir]
    call print_cstr_fd
    jmp  .cleanup_err
.err_ir_empty:
    mov  edi, 2
    lea  rsi, [msg_ir_empty]
    call print_cstr_fd
    jmp  .cleanup_err
.err_io:
    mov  edi, 2
    lea  rsi, [msg_io_err]
    call print_cstr_fd
.cleanup_err:
    mov  rdi, [fd_out]
    test rdi, rdi
    js   .cl_ir
    mov  eax, SYS_CLOSE
    syscall
.cl_ir:
    mov  rdi, [ir_wav + 0]
    test rdi, rdi
    js   .cl_in
    mov  eax, SYS_CLOSE
    syscall
.cl_in:
    mov  rdi, [in_wav + 0]
    test rdi, rdi
    js   .exit_fail
    mov  eax, SYS_CLOSE
    syscall
.exit_fail:
    mov  eax, SYS_EXIT
    mov  edi, 1
    syscall

; --- Helpers ---

; Open and parse a RIFF/WAVE file (16/24/32-bit PCM, IEEE float32, or WAVE_FORMAT_EXTENSIBLE).
; Inputs:  rdi = path, rsi = wav_info ptr (40 bytes)
; Returns: eax = 0 (ok), -1 (open failed), -2 (invalid/unsupported WAV), -3 (I/O error)
wav_open:
    push rbx
    push r12
    push r13
    push r14
    push r15                        ; 5 pushes -> rsp 16-byte aligned

    mov  r12, rdi
    mov  r13, rsi
    mov  qword [r13 + 0], -1

    mov  eax, SYS_OPENAT
    mov  edi, AT_FDCWD
    mov  rsi, r12
    xor  edx, edx                   ; O_RDONLY
    xor  r10d, r10d
    syscall
    test rax, rax
    js   .wo_open_err
    mov  rbx, rax
    mov  [r13 + 0], rbx

    ; Validate 12-byte RIFF/WAVE header
    mov  rdi, rbx
    lea  rsi, [hdr_buf]
    mov  edx, 12
    call read_exact
    test rax, rax
    js   .wo_io_err
    cmp  rax, 12
    jne  .wo_bad
    cmp  dword [hdr_buf + 0], 'RIFF'
    jne  .wo_bad
    cmp  dword [hdr_buf + 8], 'WAVE'
    jne  .wo_bad

    xor  r15d, r15d                 ; got_fmt = 0
.wo_loop:
    mov  rdi, rbx
    lea  rsi, [hdr_buf]
    mov  edx, 8
    call read_exact
    test rax, rax
    js   .wo_io_err
    cmp  rax, 8
    jne  .wo_bad

    mov  r14d, dword [hdr_buf + 4]  ; uint32 chunk_size

    cmp  dword [hdr_buf + 0], 'fmt '
    je   .wo_fmt
    cmp  dword [hdr_buf + 0], 'data'
    je   .wo_data

    ; Skip unknown chunk + odd-byte RIFF pad
    mov  rax, r14
    and  rax, 1
    add  r14, rax
    test r14, r14
    jz   .wo_loop
    mov  eax, SYS_LSEEK
    mov  rdi, rbx
    mov  rsi, r14
    mov  edx, SEEK_CUR
    syscall
    test rax, rax
    js   .wo_bad
    jmp  .wo_loop

.wo_fmt:
    cmp  r14, 16
    jb   .wo_bad
    mov  rdi, rbx
    lea  rsi, [fmt_buf]
    mov  edx, 16
    call read_exact
    test rax, rax
    js   .wo_io_err
    cmp  rax, 16
    jne  .wo_bad
    sub  r14, 16

    movzx eax, word [fmt_buf + 0]
    cmp  eax, 1
    je   .wo_set_fmt
    cmp  eax, 3
    je   .wo_set_fmt
    cmp  eax, 0xfffe                ; WAVE_FORMAT_EXTENSIBLE
    jne  .wo_bad

    cmp  r14, 24
    jb   .wo_bad
    mov  rdi, rbx
    lea  rsi, [fmt_buf + 16]
    mov  edx, 24
    call read_exact
    test rax, rax
    js   .wo_io_err
    cmp  rax, 24
    jne  .wo_bad
    sub  r14, 24

    ; Verify KSDATAFORMAT_SUBTYPE_PCM (1) or IEEE_FLOAT (3) GUID suffix
    cmp  dword [fmt_buf + 28], 0x00100000
    jne  .wo_bad
    mov  rax, 0x719b3800aa000080
    cmp  qword [fmt_buf + 32], rax
    jne  .wo_bad
    mov  eax, dword [fmt_buf + 24]
    cmp  eax, 1
    je   .wo_set_fmt
    cmp  eax, 3
    jne  .wo_bad

.wo_set_fmt:
    mov  [r13 + 36], eax            ; fmt_code = 1 or 3

    movzx eax, word [fmt_buf + 2]
    cmp  eax, 1
    je   .wo_ch_ok
    cmp  eax, 2
    jne  .wo_bad
.wo_ch_ok:
    mov  [r13 + 28], eax            ; channels

    mov  eax, dword [fmt_buf + 4]
    cmp  eax, 8000
    jb   .wo_bad
    cmp  eax, 384000
    ja   .wo_bad
    mov  [r13 + 24], eax            ; sample_rate

    movzx ecx, word [fmt_buf + 14]  ; bits_per_sample
    cmp  dword [r13 + 36], 3
    jne  .wo_chk_pcm_bits
    cmp  ecx, 32
    jne  .wo_bad
    jmp  .wo_bits_ok
.wo_chk_pcm_bits:
    cmp  ecx, 16
    je   .wo_bits_ok
    cmp  ecx, 24
    je   .wo_bits_ok
    cmp  ecx, 32
    jne  .wo_bad
.wo_bits_ok:
    mov  [r13 + 32], ecx

    ; Verify block_align == channels * (bits / 8)
    shr  ecx, 3
    imul ecx, dword [r13 + 28]
    movzx eax, word [fmt_buf + 12]
    cmp  eax, ecx
    jne  .wo_bad

    mov  r15d, 1

    ; Skip any extra fmt bytes + odd-byte RIFF pad (subtracting 16/24 kept parity)
    mov  rax, r14
    and  rax, 1
    add  r14, rax
    test r14, r14
    jz   .wo_loop
    mov  eax, SYS_LSEEK
    mov  rdi, rbx
    mov  rsi, r14
    mov  edx, SEEK_CUR
    syscall
    test rax, rax
    js   .wo_bad
    jmp  .wo_loop

.wo_data:
    cmp  r15d, 1
    jne  .wo_bad
    mov  [r13 + 8], r14             ; data_bytes

    mov  ecx, dword [r13 + 32]
    shr  ecx, 3
    imul ecx, dword [r13 + 28]
    mov  rax, r14
    xor  edx, edx
    div  rcx
    mov  [r13 + 16], rax            ; total_frames

    xor  eax, eax
    jmp  .wo_ret

.wo_open_err:
    mov  eax, -1
    jmp  .wo_ret
.wo_bad:
    mov  eax, SYS_CLOSE
    mov  rdi, rbx
    syscall
    mov  qword [r13 + 0], -1
    mov  eax, -2
    jmp  .wo_ret
.wo_io_err:
    mov  eax, SYS_CLOSE
    mov  rdi, rbx
    syscall
    mov  qword [r13 + 0], -1
    mov  eax, -3
.wo_ret:
    pop  r15
    pop  r14
    pop  r13
    pop  r12
    pop  rbx
    ret

; Decode a single WAV sample at [rbx] into float32 xmm0.
; Inputs: rbx=ptr, r9d=bits (16/24/32), r10d=fmt_code (1=PCM, 3=f32).
; Clobbers: eax, edx, xmm0. Preserves all other registers.
decode_one_sample:
    cmp  r10d, 3
    je   .dos_f32
    cmp  r9d, 16
    je   .dos_s16
    cmp  r9d, 24
    je   .dos_s24

    ; 32-bit signed int
    mov      eax, dword [rbx]
    cvtsi2ss xmm0, eax
    mulss    xmm0, dword [inv_2147483648]
    ret

.dos_s16:
    movsx    eax, word [rbx]
    cvtsi2ss xmm0, eax
    mulss    xmm0, dword [inv_32768]
    ret

.dos_s24:
    movzx    eax, byte [rbx]
    movzx    edx, byte [rbx + 1]
    shl      edx, 8
    or       eax, edx
    movsx    edx, byte [rbx + 2]
    shl      edx, 16
    or       eax, edx
    cvtsi2ss xmm0, eax
    mulss    xmm0, dword [inv_8388608]
    ret

.dos_f32:
    movss    xmm0, dword [rbx]
    ucomiss  xmm0, xmm0
    jnp      .dos_ok
    xorps    xmm0, xmm0
.dos_ok:
    ret

; Decode n_frames from raw WAV buffer into mono float32.
; Inputs: rsi=raw, rdi=out_f32, rcx=n_frames, r8d=ch, r9d=bits, r10d=fmt, r11d=stereo_mode
decode_samples_f32:
    push rbx
    push r12
    push r13

    mov  r12d, r9d
    shr  r12d, 3                    ; bytes per sample (2, 3, or 4)
    mov  r13d, r12d
    imul r13d, r8d                  ; bytes per frame

    test rcx, rcx
    jz   .ds_done

    cmp  r8d, 2
    jne  .ds_single_loop
    test r11d, r11d
    jz   .ds_st_sum
    cmp  r11d, 2
    jne  .ds_single_loop
    add  rsi, r12                   ; Right channel only

.ds_single_loop:
    mov   rbx, rsi
    call  decode_one_sample
    movss dword [rdi], xmm0
    add   rsi, r13
    add   rdi, 4
    dec   rcx
    jnz   .ds_single_loop
    jmp   .ds_done

.ds_st_sum:
    mov    rbx, rsi
    call   decode_one_sample
    movaps xmm1, xmm0
    lea    rbx, [rsi + r12]
    call   decode_one_sample
    addss  xmm0, xmm1
    mulss  xmm0, dword [half_f]
    movss  dword [rdi], xmm0
    add    rsi, r13
    add    rdi, 4
    dec    rcx
    jnz    .ds_st_sum

.ds_done:
    pop  r13
    pop  r12
    pop  rbx
    ret

; Run convolver_process on float_buf, trim latency prefix, track peak/clips, write s16le stereo.
; Inputs: rsi=float_buf, edi=n_frames. Returns eax=0 (ok) or -1 (write error).
process_and_write_chunk:
    push rbx
    push r12
    push r13
    push r14
    push r15                        ; 5 pushes -> rsp 16-byte aligned

    mov  r13, rsi
    mov  r12d, edi

    lfence
    rdtsc
    shl  rdx, 32
    or   rax, rdx
    mov  [t_start], rax

    mov  rdi, r13
    mov  esi, r12d
    call convolver_process

    lfence
    rdtsc
    shl  rdx, 32
    or   rax, rdx
    sub  rax, [t_start]
    add  [total_cycles], rax

    ; Trim initial c_blk latency samples
    mov  rax, [skip_rem]
    cmp  rax, r12
    jb   .pwc_emit
    sub  rax, r12
    mov  [skip_rem], rax
    xor  eax, eax
    jmp  .pwc_ret

.pwc_emit:
    mov  r14, rax                   ; skip count in this chunk
    mov  qword [skip_rem], 0
    mov  r15, r12
    sub  r15, r14                   ; frames to emit
    test r15, r15
    jz   .pwc_ok

    lea   rsi, [r13 + r14 * 4]
    lea   rdi, [out_pcm_buf]
    mov   rcx, r15
    movss xmm2, dword [max_i16_f]
    movss xmm3, dword [min_i16_f]
    movss xmm5, dword [peak_out_f]
    movss xmm6, dword [one_f]
    movaps xmm7, [abs_mask_f32]

.pwc_conv:
    movss    xmm0, dword [rsi]
    ucomiss  xmm0, xmm0
    jnp      .pwc_not_nan
    xorps    xmm0, xmm0
.pwc_not_nan:
    movaps   xmm4, xmm0
    andps    xmm4, xmm7
    maxss    xmm5, xmm4
    comiss   xmm4, xmm6
    jbe      .pwc_no_clip
    inc      qword [clip_count]
.pwc_no_clip:
    mulss    xmm0, xmm2
    maxss    xmm0, xmm3
    minss    xmm0, xmm2
    cvtss2si eax, xmm0
    mov      word [rdi], ax
    mov      word [rdi + 2], ax
    add      rsi, 4
    add      rdi, 4
    dec      rcx
    jnz      .pwc_conv

    movss dword [peak_out_f], xmm5

    mov  rdi, [fd_out]
    lea  rsi, [out_pcm_buf]
    mov  rdx, r15
    shl  rdx, 2
    call write_exact
    test rax, rax
    js   .pwc_err

    add  [frames_written], r15
.pwc_ok:
    xor  eax, eax
    jmp  .pwc_ret
.pwc_err:
    mov  eax, -1
.pwc_ret:
    pop  r15
    pop  r14
    pop  r13
    pop  r12
    pop  rbx
    ret

; Fill 44-byte canonical PCM s16le dual-mono stereo header. edi=data_bytes, esi=sample_rate.
fill_out_header:
    mov  dword [out_wav_hdr + 0],  'RIFF'
    mov  eax, edi
    add  eax, 36
    mov  dword [out_wav_hdr + 4],  eax
    mov  dword [out_wav_hdr + 8],  'WAVE'
    mov  dword [out_wav_hdr + 12], 'fmt '
    mov  dword [out_wav_hdr + 16], 16
    mov  word  [out_wav_hdr + 20], 1
    mov  word  [out_wav_hdr + 22], 2
    mov  dword [out_wav_hdr + 24], esi
    mov  eax, esi
    shl  eax, 2
    mov  dword [out_wav_hdr + 28], eax
    mov  word  [out_wav_hdr + 32], 4
    mov  word  [out_wav_hdr + 34], 16
    mov  dword [out_wav_hdr + 36], 'data'
    mov  dword [out_wav_hdr + 40], edi
    ret

read_exact:
    push rbx
    push r12
    push r13
    push r14
    mov  rbx, rdi
    mov  r12, rsi
    mov  r13, rdx
    xor  r14d, r14d
.r_loop:
    test r13, r13
    jz   .r_done
    mov  eax, SYS_READ
    mov  rdi, rbx
    mov  rsi, r12
    mov  rdx, r13
    syscall
    cmp  rax, -4
    je   .r_loop
    test rax, rax
    js   .r_err
    jz   .r_done
    add  r12, rax
    sub  r13, rax
    add  r14, rax
    jmp  .r_loop
.r_done:
    mov  rax, r14
.r_err:
    pop  r14
    pop  r13
    pop  r12
    pop  rbx
    ret

write_exact:
    push rbx
    push r12
    push r13
    mov  rbx, rdi
    mov  r12, rsi
    mov  r13, rdx
.w_loop:
    test r13, r13
    jz   .w_ok
    mov  eax, SYS_WRITE
    mov  rdi, rbx
    mov  rsi, r12
    mov  rdx, r13
    syscall
    cmp  rax, -4
    je   .w_loop
    test rax, rax
    js   .w_err
    jz   .w_zero
    add  r12, rax
    sub  r13, rax
    jmp  .w_loop
.w_ok:
    xor  eax, eax
    jmp  .w_ret
.w_zero:
    mov  rax, -1
.w_err:
.w_ret:
    pop  r13
    pop  r12
    pop  rbx
    ret

print_cstr_fd:
    mov  r8, rsi
.len_loop:
    cmp  byte [r8], 0
    je   .len_done
    inc  r8
    jmp  .len_loop
.len_done:
    mov  rdx, r8
    sub  rdx, rsi
    mov  eax, SYS_WRITE
    syscall
    ret

print_cpf:
    test rsi, rsi
    jz   .pc_zero
    mov  rax, rdi
    xor  edx, edx
    div  rsi
    mov  rdi, rax
    jmp  print_u64
.pc_zero:
    xor  edi, edi
    jmp  print_u64

print_scaled_sd:
    mulsd    xmm0, xmm1
    ucomisd  xmm0, xmm0
    jp       .ps_oor
    movsd    xmm2, xmm0
    andpd    xmm2, [abs_mask_f64]
    comisd   xmm2, [oor_limit_f64]
    jae      .ps_oor
    cvtsd2si rdi, xmm0
    jmp      print_i64
.ps_oor:
    mov  edi, 1
    lea  rsi, [msg_oor]
    jmp  print_cstr_fd

print_i64:
    mov  rax, rdi
    xor  r9d, r9d
    test rax, rax
    jns  .pi_pos
    neg  rax
    mov  r9d, 1
.pi_pos:
    lea  r8, [num_buf + 31]
    mov  byte [r8], 10
    mov  rcx, 10
.pi_digits:
    xor  edx, edx
    div  rcx
    add  dl, '0'
    dec  r8
    mov  byte [r8], dl
    test rax, rax
    jnz  .pi_digits
    test r9d, r9d
    jz   .pi_write
    dec  r8
    mov  byte [r8], '-'
.pi_write:
    mov  rsi, r8
    lea  rdx, [num_buf + 32]
    sub  rdx, r8
    mov  eax, SYS_WRITE
    mov  edi, 1
    syscall
    ret

print_u64:
    mov  rax, rdi
    lea  r8, [num_buf + 31]
    mov  byte [r8], 10
    mov  rcx, 10
.digit_loop:
    xor  edx, edx
    div  rcx
    add  dl, '0'
    dec  r8
    mov  byte [r8], dl
    test rax, rax
    jnz  .digit_loop
    mov  rsi, r8
    lea  rdx, [num_buf + 32]
    sub  rdx, r8
    mov  eax, SYS_WRITE
    mov  edi, 1
    syscall
    ret

section .note.GNU-stack noalloc noexec nowrite progbits
