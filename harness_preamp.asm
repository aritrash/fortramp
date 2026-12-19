global _start

extern preamp_init
extern preamp_set_voicing
extern preamp_process
extern preamp_get_stats
extern preamp_get_dc

; Linux x86-64 syscall numbers & flags
%define SYS_READ     0
%define SYS_WRITE    1
%define SYS_CLOSE    3
%define SYS_LSEEK    8
%define SYS_EXIT     60
%define SYS_OPENAT   257

%define AT_FDCWD     -100
%define O_WR_CREATE  577            ; O_WRONLY | O_CREAT | O_TRUNC
%define FILE_MODE    0x1a4          ; 0644
%define SEEK_CUR     1

; Build-time harness knobs
%define OS_FACTOR    4              ; 4x oversampling (192 kHz inner step at 48 kHz)
%define CAP_MODE     1              ; 0 = Backward Euler (CAP_BE), 1 = Trapezoidal (CAP_TRAP)
%define STEREO_MODE  0              ; 0 = 0.5*(L+R) sum, 1 = Left only, 2 = Right only
%define CHUNK_FRAMES 4096           ; frames per read/process/write chunk

section .rodata
    align 16
    abs_mask_f64  dq 0x7fffffffffffffff, 0x0
    oor_limit_f64 dq 1.0e15

    align 8
    ; Input/output staging
    drive_v       dq 3.0            ; Volts mapped to full-scale +/-1.0
    out_trim      dq 0.045          ; Scales FMV output before float32 clamp

    ; Live preamp voicing controls (passed to preamp_set_voicing in xmm0..xmm5)
    knob_gain     dq 0.75           ; 0.0..2.0 (V1A -> V1B interstage drive)
    knob_bass     dq 0.55           ; 0.0..1.0 (FMV 1 MOhm bass pot)
    knob_mid      dq 0.45           ; 0.0..1.0 (FMV 25 kOhm mid pot)
    knob_treb     dq 0.65           ; 0.0..1.0 (FMV 250 kOhm treble pot)
    knob_cold_rk  dq 39000.0        ; V1B cathode Rk in Ohms (39k = cold clip, 1.5k = warm)
    knob_flair_r  dq 18000.0        ; Series R into LED+Zener/Si clamp (10k = bite, 1e7 = bypass)

    ; Display scaling factors
    scale_mv      dq 1000.0         ; V -> mV
    scale_pa      dq 1.0e12         ; A -> pA

    align 4
    inv_32768     dd 0.000030517578125   ; 1.0 / 32768.0
    inv_65536     dd 0.0000152587890625  ; 1.0 / 65536.0
    max_i16_f     dd 32767.0
    min_i16_f     dd -32767.0

section .data
    fd_in  dq -1
    fd_out dq -1

    msg_usage     db "Usage: ./preamp_run <input.wav> <output.wav>", 10, 0
    msg_open_in   db "Error: could not open input WAV.", 10, 0
    msg_open_out  db "Error: could not create output WAV.", 10, 0
    msg_bad_wav   db "Error: expected PCM s16le mono/stereo WAV.", 10, 0
    msg_io_err    db "Error: file I/O failed.", 10, 0
    msg_oor       db "NaN/OOR", 10, 0

    lbl_v1a_vp    db "DC V1A Vp (mV):   ", 0
    lbl_v1b_vp    db "DC V1B Vp (mV):   ", 0
    lbl_v2a_vp    db "DC V2A Vp (mV):   ", 0
    lbl_v2b_vk    db "DC V2B Vk (mV):   ", 0
    lbl_v2b_ig    db "DC V2B Ig (pA):   ", 0

    lbl_fs        db "Sample rate (Hz): ", 0
    lbl_ch        db "Input channels:   ", 0
    lbl_frames    db "Frames processed: ", 0
    lbl_subs      db "Block solves:     ", 0
    lbl_max_it    db "Max NR iters:     ", 0
    lbl_fails     db "NR failures:      ", 0
    lbl_tot_it    db "Total NR iters:   ", 0
    lbl_cycles    db "DSP cycles:       ", 0
    lbl_cpf       db "Cycles / frame:   ", 0

section .bss
    align 16
    float_buf     resd CHUNK_FRAMES
    in_pcm_buf    resb (CHUNK_FRAMES * 4)
    out_pcm_buf   resb (CHUNK_FRAMES * 4)

    align 8
    in_path       resq 1
    out_path      resq 1
    data_bytes    resq 1
    frames_left   resq 1
    frames_done   resq 1
    t_start       resq 1
    total_cycles  resq 1
    stat_subs     resq 1
    stat_iters    resq 1
    dc_v1a_vp     resq 1
    dc_v1b_vp     resq 1
    dc_v2a_vp     resq 1
    dc_v2b_vk     resq 1
    dc_v2b_ig     resq 1

    in_channels   resd 1
    sample_rate   resd 1
    got_fmt       resd 1
    stat_max_it   resd 1
    stat_fails    resd 1
    mxcsr_tmp     resd 1

    hdr_buf       resb 16
    fmt_buf       resb 16
    out_wav_hdr   resb 44
    num_buf       resb 32

section .text
_start:
    mov  rax, [rsp]
    cmp  rax, 3
    jl   .err_usage
    mov  rax, [rsp + 16]
    mov  [rel in_path], rax
    mov  rax, [rsp + 24]
    mov  [rel out_path], rax

    ; Keep rsp 16-byte aligned for all calls into compiled Fortran
    and  rsp, -16

    ; Enable FTZ (bit 15) and DAZ (bit 6) in MXCSR to kill denormal stalls
    stmxcsr dword [rel mxcsr_tmp]
    or      dword [rel mxcsr_tmp], 0x8040
    ldmxcsr dword [rel mxcsr_tmp]

    ; 1. Open input WAV (read-only)
    mov  eax, SYS_OPENAT
    mov  edi, AT_FDCWD
    mov  rsi, [rel in_path]
    xor  edx, edx                   ; O_RDONLY
    xor  r10d, r10d
    syscall
    test rax, rax
    js   .err_open_in
    mov  [rel fd_in], rax

    ; 2. Validate RIFF/WAVE header (12 bytes)
    mov  rdi, [rel fd_in]
    lea  rsi, [rel hdr_buf]
    mov  edx, 12
    call read_exact
    test rax, rax
    js   .err_io
    cmp  rax, 12
    jne  .err_wav
    cmp  dword [rel hdr_buf + 0], 'RIFF'
    jne  .err_wav
    cmp  dword [rel hdr_buf + 8], 'WAVE'
    jne  .err_wav

    ; 3. Walk chunks until 'data' (handles JUNK, LIST, bext, etc.)
    mov  dword [rel got_fmt], 0
.chunk_loop:
    mov  rdi, [rel fd_in]
    lea  rsi, [rel hdr_buf]
    mov  edx, 8
    call read_exact
    test rax, rax
    js   .err_io
    cmp  rax, 8
    jne  .err_wav

    mov  r14d, dword [rel hdr_buf + 4]

    cmp  dword [rel hdr_buf + 0], 'fmt '
    je   .read_fmt
    cmp  dword [rel hdr_buf + 0], 'data'
    je   .found_data

    ; Unknown chunk: skip chunk_size + odd-byte RIFF pad
    mov  rax, r14
    and  rax, 1
    add  r14, rax
    test r14, r14
    jz   .chunk_loop
    mov  eax, SYS_LSEEK
    mov  rdi, [rel fd_in]
    mov  rsi, r14
    mov  edx, SEEK_CUR
    syscall
    test rax, rax
    js   .err_wav
    jmp  .chunk_loop

.read_fmt:
    cmp  r14, 16
    jb   .err_wav
    mov  rdi, [rel fd_in]
    lea  rsi, [rel fmt_buf]
    mov  edx, 16
    call read_exact
    test rax, rax
    js   .err_io
    cmp  rax, 16
    jne  .err_wav

    cmp  word [rel fmt_buf + 0], 1
    jne  .err_wav
    movzx eax, word [rel fmt_buf + 2]
    cmp  eax, 1
    je   .ch_ok
    cmp  eax, 2
    jne  .err_wav
.ch_ok:
    mov  [rel in_channels], eax
    mov  eax, dword [rel fmt_buf + 4]
    test eax, eax
    jz   .err_wav
    mov  [rel sample_rate], eax
    cmp  word [rel fmt_buf + 14], 16
    jne  .err_wav
    mov  dword [rel got_fmt], 1

    sub  r14, 16
    mov  rax, r14
    and  rax, 1
    add  r14, rax
    test r14, r14
    jz   .chunk_loop
    mov  eax, SYS_LSEEK
    mov  rdi, [rel fd_in]
    mov  rsi, r14
    mov  edx, SEEK_CUR
    syscall
    test rax, rax
    js   .err_wav
    jmp  .chunk_loop

.found_data:
    cmp  dword [rel got_fmt], 1
    jne  .err_wav
    mov  [rel data_bytes], r14

    mov  ecx, dword [rel in_channels]
    mov  rax, r14
    shr  rax, cl
    mov  [rel frames_left], rax
    mov  qword [rel frames_done], 0
    mov  qword [rel total_cycles], 0

    ; 4. Open output WAV and write placeholder 44-byte header
    mov  eax, SYS_OPENAT
    mov  edi, AT_FDCWD
    mov  rsi, [rel out_path]
    mov  edx, O_WR_CREATE
    mov  r10d, FILE_MODE
    syscall
    test rax, rax
    js   .err_open_out
    mov  [rel fd_out], rax

    xor  edi, edi
    call fill_out_header
    mov  rdi, [rel fd_out]
    lea  rsi, [rel out_wav_hdr]
    mov  edx, 44
    call write_exact
    test rax, rax
    js   .err_io

    ; 5. Initialize 4-triode preamp:
    ;    preamp_init(fs_hz, os_factor, cap_mode, drive_v, out_trim)
    cvtsi2sd xmm0, dword [rel sample_rate]
    mov      edi, OS_FACTOR
    mov      esi, CAP_MODE
    movsd    xmm1, [rel drive_v]
    movsd    xmm2, [rel out_trim]
    call     preamp_init

    ; Apply explicit voicing knobs from .rodata (re-solves DC & resets counters):
    ;    preamp_set_voicing(gain, bass, mid, treb, cold_rk, flair_r)
    movsd xmm0, [rel knob_gain]
    movsd xmm1, [rel knob_bass]
    movsd xmm2, [rel knob_mid]
    movsd xmm3, [rel knob_treb]
    movsd xmm4, [rel knob_cold_rk]
    movsd xmm5, [rel knob_flair_r]
    call  preamp_set_voicing

    ; 6. Chunked read -> int16->f32 -> Fortran DSP (timed) -> f32->s16 stereo -> write
.audio_loop:
    mov  rax, [rel frames_left]
    test rax, rax
    jz   .finish

    mov   rdx, CHUNK_FRAMES
    cmp   rax, rdx
    cmova rax, rdx
    mov   rbx, rax

    mov  ecx, dword [rel in_channels]
    mov  rdx, rbx
    shl  rdx, cl

    mov  rdi, [rel fd_in]
    lea  rsi, [rel in_pcm_buf]
    call read_exact
    test rax, rax
    js   .err_io
    jz   .finish

    mov  ecx, dword [rel in_channels]
    shr  rax, cl
    test rax, rax
    jz   .finish
    mov  r15, rax

    ; Convert PCM s16le -> mono float32
    mov  rcx, r15
    lea  rsi, [rel in_pcm_buf]
    lea  rdi, [rel float_buf]
    cmp  dword [rel in_channels], 1
    jne  .conv_in_stereo

    movss    xmm2, dword [rel inv_32768]
.conv_in_mono:
    movsx    eax, word [rsi]
    cvtsi2ss xmm0, eax
    mulss    xmm0, xmm2
    movss    dword [rdi], xmm0
    add      rsi, 2
    add      rdi, 4
    dec      rcx
    jnz      .conv_in_mono
    jmp      .run_dsp

%if STEREO_MODE == 0
.conv_in_stereo:
    movss    xmm2, dword [rel inv_65536]
.conv_st_loop:
    movsx    eax, word [rsi]
    movsx    edx, word [rsi + 2]
    add      eax, edx
    cvtsi2ss xmm0, eax
    mulss    xmm0, xmm2
    movss    dword [rdi], xmm0
    add      rsi, 4
    add      rdi, 4
    dec      rcx
    jnz      .conv_st_loop
%elif STEREO_MODE == 1
.conv_in_stereo:
    movss    xmm2, dword [rel inv_32768]
.conv_st_loop:
    movsx    eax, word [rsi]
    cvtsi2ss xmm0, eax
    mulss    xmm0, xmm2
    movss    dword [rdi], xmm0
    add      rsi, 4
    add      rdi, 4
    dec      rcx
    jnz      .conv_st_loop
%else
.conv_in_stereo:
    movss    xmm2, dword [rel inv_32768]
.conv_st_loop:
    movsx    eax, word [rsi + 2]
    cvtsi2ss xmm0, eax
    mulss    xmm0, xmm2
    movss    dword [rdi], xmm0
    add      rsi, 4
    add      rdi, 4
    dec      rcx
    jnz      .conv_st_loop
%endif

.run_dsp:
    lfence
    rdtsc
    shl  rdx, 32
    or   rax, rdx
    mov  [rel t_start], rax

    lea  rdi, [rel float_buf]
    mov  esi, r15d
    call preamp_process

    lfence
    rdtsc
    shl  rdx, 32
    or   rax, rdx
    sub  rax, [rel t_start]
    add  [rel total_cycles], rax

    ; Convert mono float32 -> dual-mono stereo s16le (NaN clamped to 0)
    mov   rcx, r15
    lea   rsi, [rel float_buf]
    lea   rdi, [rel out_pcm_buf]
    movss xmm2, dword [rel max_i16_f]
    movss xmm3, dword [rel min_i16_f]
.conv_out_loop:
    movss    xmm0, dword [rsi]
    ucomiss  xmm0, xmm0
    jnp      .out_not_nan
    xorps    xmm0, xmm0
.out_not_nan:
    mulss    xmm0, xmm2
    maxss    xmm0, xmm3
    minss    xmm0, xmm2
    cvtss2si eax, xmm0
    mov      word [rdi], ax
    mov      word [rdi + 2], ax
    add      rsi, 4
    add      rdi, 4
    dec      rcx
    jnz      .conv_out_loop

    mov  rdi, [rel fd_out]
    lea  rsi, [rel out_pcm_buf]
    mov  rdx, r15
    shl  rdx, 2
    call write_exact
    test rax, rax
    js   .err_io

    add  [rel frames_done], r15
    sub  [rel frames_left], r15
    cmp  r15, rbx
    jb   .finish
    jmp  .audio_loop

.finish:
    ; 7. Seek back to byte 0 and write finalized WAV header
    mov  eax, SYS_LSEEK
    mov  rdi, [rel fd_out]
    xor  esi, esi
    xor  edx, edx                   ; SEEK_SET
    syscall
    test rax, rax
    js   .err_io

    mov  rax, [rel frames_done]
    shl  rax, 2
    mov  edi, eax
    call fill_out_header
    mov  rdi, [rel fd_out]
    lea  rsi, [rel out_wav_hdr]
    mov  edx, 44
    call write_exact
    test rax, rax
    js   .err_io

    mov  eax, SYS_CLOSE
    mov  rdi, [rel fd_out]
    syscall
    mov  eax, SYS_CLOSE
    mov  rdi, [rel fd_in]
    syscall

    ; 8. Pull and print DC operating points across all 4 triode sections:
    ;    preamp_get_dc(v1a_vp, v1b_vp, v2a_vp, v2b_vk, v2b_ig)
    lea  rdi, [rel dc_v1a_vp]
    lea  rsi, [rel dc_v1b_vp]
    lea  rdx, [rel dc_v2a_vp]
    lea  rcx, [rel dc_v2b_vk]
    lea  r8,  [rel dc_v2b_ig]
    call preamp_get_dc

    mov   edi, 1
    lea   rsi, [rel lbl_v1a_vp]
    call  print_cstr_fd
    movsd xmm0, [rel dc_v1a_vp]
    movsd xmm1, [rel scale_mv]
    call  print_scaled_sd

    mov   edi, 1
    lea   rsi, [rel lbl_v1b_vp]
    call  print_cstr_fd
    movsd xmm0, [rel dc_v1b_vp]
    movsd xmm1, [rel scale_mv]
    call  print_scaled_sd

    mov   edi, 1
    lea   rsi, [rel lbl_v2a_vp]
    call  print_cstr_fd
    movsd xmm0, [rel dc_v2a_vp]
    movsd xmm1, [rel scale_mv]
    call  print_scaled_sd

    mov   edi, 1
    lea   rsi, [rel lbl_v2b_vk]
    call  print_cstr_fd
    movsd xmm0, [rel dc_v2b_vk]
    movsd xmm1, [rel scale_mv]
    call  print_scaled_sd

    mov   edi, 1
    lea   rsi, [rel lbl_v2b_ig]
    call  print_cstr_fd
    movsd xmm0, [rel dc_v2b_ig]
    movsd xmm1, [rel scale_pa]
    call  print_scaled_sd

    ; 9. Pull aggregate NR convergence stats and print summary
    lea  rdi, [rel stat_max_it]
    lea  rsi, [rel stat_fails]
    lea  rdx, [rel stat_subs]
    lea  rcx, [rel stat_iters]
    call preamp_get_stats

    mov  edi, 1
    lea  rsi, [rel lbl_fs]
    call print_cstr_fd
    mov  edi, dword [rel sample_rate]
    call print_u64

    mov  edi, 1
    lea  rsi, [rel lbl_ch]
    call print_cstr_fd
    mov  edi, dword [rel in_channels]
    call print_u64

    mov  edi, 1
    lea  rsi, [rel lbl_frames]
    call print_cstr_fd
    mov  rdi, [rel frames_done]
    call print_u64

    mov  edi, 1
    lea  rsi, [rel lbl_subs]
    call print_cstr_fd
    mov  rdi, [rel stat_subs]
    call print_u64

    mov  edi, 1
    lea  rsi, [rel lbl_max_it]
    call print_cstr_fd
    mov  edi, dword [rel stat_max_it]
    call print_u64

    mov  edi, 1
    lea  rsi, [rel lbl_fails]
    call print_cstr_fd
    mov  edi, dword [rel stat_fails]
    call print_u64

    mov  edi, 1
    lea  rsi, [rel lbl_tot_it]
    call print_cstr_fd
    mov  rdi, [rel stat_iters]
    call print_u64

    mov  edi, 1
    lea  rsi, [rel lbl_cycles]
    call print_cstr_fd
    mov  rdi, [rel total_cycles]
    call print_u64

    mov  edi, 1
    lea  rsi, [rel lbl_cpf]
    call print_cstr_fd
    mov  rax, [rel frames_done]
    test rax, rax
    jz   .cpf_zero
    mov  rcx, rax
    mov  rax, [rel total_cycles]
    xor  edx, edx
    div  rcx
    mov  rdi, rax
    jmp  .cpf_print
.cpf_zero:
    xor  edi, edi
.cpf_print:
    call print_u64

    mov  eax, SYS_EXIT
    xor  edi, edi
    syscall

; --- Error paths ---
.err_usage:
    mov  edi, 2
    lea  rsi, [rel msg_usage]
    call print_cstr_fd
    jmp  .exit_fail
.err_open_in:
    mov  edi, 2
    lea  rsi, [rel msg_open_in]
    call print_cstr_fd
    jmp  .exit_fail
.err_open_out:
    mov  edi, 2
    lea  rsi, [rel msg_open_out]
    call print_cstr_fd
    jmp  .cleanup_in
.err_wav:
    mov  edi, 2
    lea  rsi, [rel msg_bad_wav]
    call print_cstr_fd
    jmp  .cleanup_err
.err_io:
    mov  edi, 2
    lea  rsi, [rel msg_io_err]
    call print_cstr_fd
.cleanup_err:
    mov  rdi, [rel fd_out]
    test rdi, rdi
    js   .cleanup_in
    mov  eax, SYS_CLOSE
    syscall
.cleanup_in:
    mov  rdi, [rel fd_in]
    test rdi, rdi
    js   .exit_fail
    mov  eax, SYS_CLOSE
    syscall
.exit_fail:
    mov  eax, SYS_EXIT
    mov  edi, 1
    syscall

; --- Helpers ---

fill_out_header:
    mov  dword [rel out_wav_hdr + 0],  'RIFF'
    mov  eax, edi
    add  eax, 36
    mov  dword [rel out_wav_hdr + 4],  eax
    mov  dword [rel out_wav_hdr + 8],  'WAVE'
    mov  dword [rel out_wav_hdr + 12], 'fmt '
    mov  dword [rel out_wav_hdr + 16], 16
    mov  word  [rel out_wav_hdr + 20], 1
    mov  word  [rel out_wav_hdr + 22], 2
    mov  eax,  dword [rel sample_rate]
    mov  dword [rel out_wav_hdr + 24], eax
    shl  eax,  2
    mov  dword [rel out_wav_hdr + 28], eax
    mov  word  [rel out_wav_hdr + 32], 4
    mov  word  [rel out_wav_hdr + 34], 16
    mov  dword [rel out_wav_hdr + 36], 'data'
    mov  dword [rel out_wav_hdr + 40], edi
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
    cmp  rax, -4                    ; EINTR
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
    cmp  rax, -4                    ; EINTR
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

print_scaled_sd:
    mulsd    xmm0, xmm1
    ucomisd  xmm0, xmm0
    jp       .ps_oor
    movsd    xmm2, xmm0
    andpd    xmm2, [rel abs_mask_f64]
    comisd   xmm2, [rel oor_limit_f64]
    jae      .ps_oor
    cvtsd2si rdi, xmm0
    jmp      print_i64
.ps_oor:
    mov  edi, 1
    lea  rsi, [rel msg_oor]
    jmp  print_cstr_fd

print_i64:
    mov  rax, rdi
    xor  r9d, r9d
    test rax, rax
    jns  .pi_pos
    neg  rax
    mov  r9d, 1
.pi_pos:
    lea  r8, [rel num_buf + 31]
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
    lea  rdx, [rel num_buf + 32]
    sub  rdx, r8
    mov  eax, SYS_WRITE
    mov  edi, 1
    syscall
    ret

print_u64:
    mov  rax, rdi
    lea  r8, [rel num_buf + 31]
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
    lea  rdx, [rel num_buf + 32]
    sub  rdx, r8
    mov  eax, SYS_WRITE
    mov  edi, 1
    syscall
    ret

section .note.GNU-stack noalloc noexec nowrite progbits
