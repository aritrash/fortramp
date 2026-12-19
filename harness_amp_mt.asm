default rel

global _start

extern preamp_init
extern preamp_set_voicing
extern preamp_process
extern preamp_get_stats
extern preamp_get_dc

extern poweramp_init
extern poweramp_set_voicing
extern poweramp_process
extern poweramp_get_stats
extern poweramp_get_dc

; Linux x86-64 syscall numbers & flags
%define SYS_READ       0
%define SYS_WRITE      1
%define SYS_CLOSE      3
%define SYS_LSEEK      8
%define SYS_MMAP       9
%define SYS_MUNMAP     11
%define SYS_PREAD64    17
%define SYS_PWRITE64   18
%define SYS_FORK       57
%define SYS_EXIT       60
%define SYS_WAIT4      61
%define SYS_OPENAT     257

%define AT_FDCWD       -100
%define O_WR_CREATE    577          ; O_WRONLY | O_CREAT | O_TRUNC
%define FILE_MODE      0x1a4        ; 0644
%define SEEK_CUR       1
%define PROT_RW        3            ; PROT_READ | PROT_WRITE
%define MAP_SH_ANON    0x21         ; MAP_SHARED | MAP_ANONYMOUS

; Build-time harness knobs
%define DEFAULT_WORKERS 4           ; override anytime via CLI arg 3
%define MAX_WORKERS     16
%define MIN_FRAMES_PW   96000       ; >= 2 s per worker at 48 kHz (auto-reduces for tiny files)
%define OS_FACTOR       4           ; 4x oversampling (192 kHz inner step at 48 kHz)
%define CAP_MODE        1           ; 0 = Backward Euler (CAP_BE), 1 = Trapezoidal (CAP_TRAP)
%define PA_RECT_MODE    0           ; 0 = Silicon diodes, 1 = 5U4GB tube rectifier sag
%define STEREO_MODE     0           ; 0 = 0.5*(L+R) sum, 1 = Left only, 2 = Right only
%define CHUNK_FRAMES    4096

; Shared mmap stats layout: 64 bytes per worker
;   +0  qword pre_subs      +32 qword pre_cycles
;   +8  qword pre_iters     +40 qword pa_cycles
;   +16 qword pa_subs       +48 dword pre_max_it, +52 dword pre_fails
;   +24 qword pa_iters      +56 dword pa_max_it,  +60 dword pa_fails
%define STATS_STRIDE    64
%define STATS_MAP_LEN   4096

section .rodata
    align 16
    abs_mask_f64  dq 0x7fffffffffffffff, 0x0
    oor_limit_f64 dq 1.0e15

    align 8
	; --- Preamp staging & early-2000s scooped nu-metal Recto voicing ---
    pre_drive_v   dq 2.8            ; Lets V1A stay tight instead of fuzzing Stage 1
    pre_out_trim  dq 0.045
    pre_gain      dq 0.72           ; Audio-tapered inside preamp.f90 (0.0..1.0)
    pre_bass      dq 0.42           ; Tight palm-muted chugs
    pre_mid       dq 0.28           ; Scooped early-2000s mid pocket
    pre_treb      dq 0.58           ; Smooth top end
    pre_cold_rk   dq 39000.0        ; Classic Dual Rec cold-clipper bias
    pre_flair_r   dq 120000.0       ; Subtle soft-knee LED/Zener warmth (1.0e7 = pure all-tube)

    ; --- Power amp ---
    pa_drive_v    dq 9.0            ; Cleaner, tighter 6L6 push-pull headroom
    pa_out_trim   dq 0.024
    pa_presence   dq 0.30           ; Was 0.60 — brings NFB back to tame piercing 2-5 kHz
    pa_nfb_r      dq 47000.0
    pa_lam_sat    dq 0.85           ; Slightly stiffer iron core for tighter low end
    pa_mismatch   dq 0.0

    ; Display scaling factors
    scale_mv      dq 1000.0
    scale_ua      dq 1.0e6
    scale_pa      dq 1.0e12

    align 4
    inv_32768     dd 0.000030517578125
    inv_65536     dd 0.0000152587890625
    max_i16_f     dd 32767.0
    min_i16_f     dd -32767.0

section .data
    fd_in  dq -1
    fd_out dq -1

    msg_usage     db "Usage: ./amp_run_mt <input.wav> <output.wav> [workers]", 10, 0
    msg_open_in   db "Error: could not open input WAV.", 10, 0
    msg_open_out  db "Error: could not create output WAV.", 10, 0
    msg_bad_wav   db "Error: expected PCM s16le mono/stereo WAV.", 10, 0
    msg_io_err    db "Error: file I/O failed.", 10, 0
    msg_mmap_err  db "Error: mmap failed.", 10, 0
    msg_fork_err  db "Error: fork failed.", 10, 0
    msg_child_err db "Error: worker process failed.", 10, 0
    msg_oor       db "NaN/OOR", 10, 0

    hdr_pre_dc    db "--- Preamp DC ---", 10, 0
    lbl_v1a_vp    db "DC V1A Vp (mV):   ", 0
    lbl_v1b_vp    db "DC V1B Vp (mV):   ", 0
    lbl_v2a_vp    db "DC V2A Vp (mV):   ", 0
    lbl_v2b_vk    db "DC V2B Vk (mV):   ", 0
    lbl_v2b_ig    db "DC V2B Ig (pA):   ", 0

    hdr_pa_dc     db "--- Power Amp DC ---", 10, 0
    lbl_pa_bp     db "DC B+ (mV):       ", 0
    lbl_pa_pi     db "DC PI P1 (mV):    ", 0
    lbl_pa_q1     db "DC Q1 Ip (uA):    ", 0
    lbl_pa_q2     db "DC Q2 Ip (uA):    ", 0
    lbl_pa_flx    db "DC OT Flux (uWb): ", 0

    hdr_stats     db "--- Parallel Solver & Timing ---", 10, 0
    lbl_fs        db "Sample rate (Hz): ", 0
    lbl_ch        db "Input channels:   ", 0
    lbl_workers   db "Workers used:     ", 0
    lbl_warmup    db "Warmup (frames):  ", 0
    lbl_frames    db "Output frames:    ", 0

    lbl_pre_subs  db "Pre block solves: ", 0
    lbl_pre_max   db "Pre max NR iters: ", 0
    lbl_pre_fail  db "Pre NR failures:  ", 0
    lbl_pre_it    db "Pre tot NR iters: ", 0
    lbl_pre_sum   db "Pre sum cyc/frm:  ", 0

    lbl_pa_subs   db "PA substeps:      ", 0
    lbl_pa_max    db "PA max NR iters:  ", 0
    lbl_pa_fail   db "PA NR failures:   ", 0
    lbl_pa_it     db "PA tot NR iters:  ", 0
    lbl_pa_sum    db "PA sum cyc/frm:   ", 0

    lbl_wall_cyc  db "Wall DSP cycles:  ", 0
    lbl_eff_cpf   db "Eff. wall cyc/fr: ", 0

section .bss
    align 16
    float_buf     resd CHUNK_FRAMES
    in_pcm_buf    resb (CHUNK_FRAMES * 4)
    out_pcm_buf   resb (CHUNK_FRAMES * 4)

    align 8
    in_path       resq 1
    out_path      resq 1
    workers_arg   resq 1
    data_bytes    resq 1
    data_offset   resq 1
    total_frames  resq 1
    warmup_frames resq 1
    n_workers     resq 1
    stats_base    resq 1
    child_pids    resq MAX_WORKERS

    wall_start    resq 1
    wall_cycles   resq 1
    t_start       resq 1
    w_pre_cyc     resq 1
    w_pa_cyc      resq 1

    agg_pre_subs  resq 1
    agg_pre_it    resq 1
    agg_pa_subs   resq 1
    agg_pa_it     resq 1
    agg_pre_cyc   resq 1
    agg_pa_cyc    resq 1

    dc_v1a_vp     resq 1
    dc_v1b_vp     resq 1
    dc_v2a_vp     resq 1
    dc_v2b_vk     resq 1
    dc_v2b_ig     resq 1
    dc_pa_bp      resq 1
    dc_pa_pi      resq 1
    dc_pa_q1      resq 1
    dc_pa_q2      resq 1
    dc_pa_flx     resq 1

    in_channels   resd 1
    sample_rate   resd 1
    got_fmt       resd 1
    cur_wid       resd 1
    wstatus       resd 1
    fork_err_flag resd 1
    child_err_cnt resd 1
    mxcsr_tmp     resd 1

    agg_pre_max   resd 1
    agg_pre_fail  resd 1
    agg_pa_max    resd 1
    agg_pa_fail   resd 1

    hdr_buf       resb 16
    fmt_buf       resb 16
    out_wav_hdr   resb 44
    num_buf       resb 32

section .text
_start:
    mov  rax, [rsp]
    cmp  rax, 3
    jl   .err_usage
    mov  rcx, [rsp + 16]
    mov  [rel in_path], rcx
    mov  rcx, [rsp + 24]
    mov  [rel out_path], rcx
    mov  qword [rel workers_arg], 0
    cmp  rax, 4
    jl   .no_warg
    mov  rcx, [rsp + 32]
    mov  [rel workers_arg], rcx
.no_warg:
    ; Keep rsp 16-byte aligned for all calls into compiled Fortran
    and  rsp, -16

    ; Parse optional worker count (defaults to DEFAULT_WORKERS, clamped to 1..MAX_WORKERS)
    mov  eax, DEFAULT_WORKERS
    mov  rsi, [rel workers_arg]
    test rsi, rsi
    jz   .set_wcnt
    call parse_u32
    test eax, eax
    jnz  .w_parsed
    mov  eax, DEFAULT_WORKERS
.w_parsed:
    cmp  eax, MAX_WORKERS
    jbe  .set_wcnt
    mov  eax, MAX_WORKERS
.set_wcnt:
    mov  [rel n_workers], rax

    ; Enable FTZ (bit 15) and DAZ (bit 6) in MXCSR (inherited by forked children)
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
    mov  eax, dword [fmt_buf + 4]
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

    ; Capture exact byte offset where PCM payload begins (for atomic pread64)
    mov  eax, SYS_LSEEK
    mov  rdi, [rel fd_in]
    xor  esi, esi
    mov  edx, SEEK_CUR
    syscall
    test rax, rax
    js   .err_io
    mov  [rel data_offset], rax

    mov  ecx, dword [rel in_channels]
    mov  rax, r14
    shr  rax, cl
    mov  [rel total_frames], rax

    ; Warmup = 0.75 s (sample_rate * 3 / 4) for seamless cap / OT / B+ continuity
    mov  eax, dword [rel sample_rate]
    lea  rax, [rax + rax * 2]
    shr  rax, 2
    mov  [rel warmup_frames], rax

    ; Auto-cap worker count for short files (>= ~2 s per worker)
    mov  rax, [rel total_frames]
    xor  edx, edx
    mov  rcx, MIN_FRAMES_PW
    div  rcx
    test rax, rax
    jnz  .cap_ok
    mov  eax, 1
.cap_ok:
    cmp  [rel n_workers], rax
    jbe  .wcnt_final
    mov  [rel n_workers], rax
.wcnt_final:

    ; 4. Create output WAV and write placeholder 44-byte header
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
    xor  r10d, r10d
    call pwrite_exact
    test rax, rax
    js   .err_io

    ; 5. Initialize preamp + power amp ONCE before forking (DC state shared via CoW)
    cvtsi2sd xmm0, dword [rel sample_rate]
    mov      edi, OS_FACTOR
    mov      esi, CAP_MODE
    movsd    xmm1, [rel pre_drive_v]
    movsd    xmm2, [rel pre_out_trim]
    call     preamp_init

    movsd xmm0, [rel pre_gain]
    movsd xmm1, [rel pre_bass]
    movsd xmm2, [rel pre_mid]
    movsd xmm3, [rel pre_treb]
    movsd xmm4, [rel pre_cold_rk]
    movsd xmm5, [rel pre_flair_r]
    call  preamp_set_voicing

    cvtsi2sd xmm0, dword [rel sample_rate]
    mov      edi, OS_FACTOR
    mov      esi, CAP_MODE
    movsd    xmm1, [rel pa_drive_v]
    movsd    xmm2, [rel pa_out_trim]
    call     poweramp_init

    movsd xmm0, [rel pa_presence]
    movsd xmm1, [rel pa_nfb_r]
    movsd xmm2, [rel pa_lam_sat]
    movsd xmm3, [rel pa_mismatch]
    mov   edi, PA_RECT_MODE
    call  poweramp_set_voicing

    ; 6. Map 4 KB shared anonymous page for per-worker stats
    mov  eax, SYS_MMAP
    xor  edi, edi                   ; addr = NULL
    mov  esi, STATS_MAP_LEN
    mov  edx, PROT_RW
    mov  r10d, MAP_SH_ANON
    mov  r8, -1
    xor  r9d, r9d
    syscall
    cmp  rax, -4095
    jae  .err_mmap
    mov  [rel stats_base], rax

    ; 7. Start wall-clock TSC timer and launch worker pool
    lfence
    rdtsc
    shl  rdx, 32
    or   rax, rdx
    mov  [rel wall_start], rax

    mov  dword [rel fork_err_flag], 0
    mov  dword [rel child_err_cnt], 0

    cmp  qword [rel n_workers], 1
    jne  .spawn_pool

    ; Single-worker path runs inline (zero fork overhead)
    xor  edi, edi
    call run_worker
    test eax, eax
    jnz  .err_io
    jmp  .pool_done

.spawn_pool:
    xor  r12d, r12d                 ; spawned count / next worker_id
.fork_loop:
    cmp  r12, [rel n_workers]
    jae  .wait_all
    mov  eax, SYS_FORK
    syscall
    test rax, rax
    js   .fork_failed
    jz   .in_child

    lea  rcx, [rel child_pids]
    mov  [rcx + r12 * 8], rax
    inc  r12
    jmp  .fork_loop

.fork_failed:
    mov  dword [rel fork_err_flag], 1
    ; Fall through to reap any workers already spawned

.wait_all:
    xor  r13d, r13d
.wait_loop:
    cmp  r13, r12
    jae  .wait_done
    lea  rcx, [rel child_pids]
    mov  rdi, [rcx + r13 * 8]
.wait_retry:
    mov  eax, SYS_WAIT4
    lea  rsi, [rel wstatus]
    xor  edx, edx
    xor  r10d, r10d
    syscall
    cmp  rax, -4                    ; EINTR
    je   .wait_retry
    test rax, rax
    js   .wait_mark_err
    cmp  dword [rel wstatus], 0
    je   .wait_next
.wait_mark_err:
    inc  dword [rel child_err_cnt]
.wait_next:
    inc  r13
    jmp  .wait_loop

.wait_done:
    cmp  dword [rel fork_err_flag], 0
    jne  .err_fork
    cmp  dword [rel child_err_cnt], 0
    jne  .err_child
    jmp  .pool_done

.in_child:
    ; Worker process: run slice using private CoW state, then _exit directly
    mov  edi, r12d
    call run_worker
    test eax, eax
    jnz  .child_fail
    mov  eax, SYS_EXIT
    xor  edi, edi
    syscall
.child_fail:
    mov  eax, SYS_EXIT
    mov  edi, 1
    syscall

.pool_done:
    lfence
    rdtsc
    shl  rdx, 32
    or   rax, rdx
    sub  rax, [rel wall_start]
    mov  [rel wall_cycles], rax

    ; 8. Write finalized 44-byte WAV header at offset 0
    mov  rax, [rel total_frames]
    shl  rax, 2
    mov  edi, eax
    call fill_out_header
    mov  rdi, [rel fd_out]
    lea  rsi, [rel out_wav_hdr]
    mov  edx, 44
    xor  r10d, r10d
    call pwrite_exact
    test rax, rax
    js   .err_io

    mov  eax, SYS_CLOSE
    mov  rdi, [rel fd_out]
    syscall
    mov  eax, SYS_CLOSE
    mov  rdi, [rel fd_in]
    syscall

    ; 9. Print DC operating points (identical across all workers)
    lea  rdi, [rel dc_v1a_vp]
    lea  rsi, [rel dc_v1b_vp]
    lea  rdx, [rel dc_v2a_vp]
    lea  rcx, [rel dc_v2b_vk]
    lea  r8,  [rel dc_v2b_ig]
    call preamp_get_dc

    mov  edi, 1
    lea  rsi, [rel hdr_pre_dc]
    call print_cstr_fd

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

    lea  rdi, [rel dc_pa_bp]
    lea  rsi, [rel dc_pa_pi]
    lea  rdx, [rel dc_pa_q1]
    lea  rcx, [rel dc_pa_q2]
    lea  r8,  [rel dc_pa_flx]
    call poweramp_get_dc

    mov  edi, 1
    lea  rsi, [rel hdr_pa_dc]
    call print_cstr_fd

    mov   edi, 1
    lea   rsi, [rel lbl_pa_bp]
    call  print_cstr_fd
    movsd xmm0, [rel dc_pa_bp]
    movsd xmm1, [rel scale_mv]
    call  print_scaled_sd

    mov   edi, 1
    lea   rsi, [rel lbl_pa_pi]
    call  print_cstr_fd
    movsd xmm0, [rel dc_pa_pi]
    movsd xmm1, [rel scale_mv]
    call  print_scaled_sd

    mov   edi, 1
    lea   rsi, [rel lbl_pa_q1]
    call  print_cstr_fd
    movsd xmm0, [rel dc_pa_q1]
    movsd xmm1, [rel scale_ua]
    call  print_scaled_sd

    mov   edi, 1
    lea   rsi, [rel lbl_pa_q2]
    call  print_cstr_fd
    movsd xmm0, [rel dc_pa_q2]
    movsd xmm1, [rel scale_ua]
    call  print_scaled_sd

    mov   edi, 1
    lea   rsi, [rel lbl_pa_flx]
    call  print_cstr_fd
    movsd xmm0, [rel dc_pa_flx]
    movsd xmm1, [rel scale_ua]
    call  print_scaled_sd

    ; 10. Aggregate per-worker stats from shared mmap page
    mov  qword [rel agg_pre_subs], 0
    mov  qword [rel agg_pre_it],   0
    mov  qword [rel agg_pa_subs],  0
    mov  qword [rel agg_pa_it],    0
    mov  qword [rel agg_pre_cyc],  0
    mov  qword [rel agg_pa_cyc],   0
    mov  dword [rel agg_pre_max],  0
    mov  dword [rel agg_pre_fail], 0
    mov  dword [rel agg_pa_max],   0
    mov  dword [rel agg_pa_fail],  0

    xor  rcx, rcx
    mov  rbx, [rel stats_base]
.agg_loop:
    cmp  rcx, [rel n_workers]
    jae  .agg_done
    mov  rax, [rbx + 0]
    add  [rel agg_pre_subs], rax
    mov  rax, [rbx + 8]
    add  [rel agg_pre_it], rax
    mov  rax, [rbx + 16]
    add  [rel agg_pa_subs], rax
    mov  rax, [rbx + 24]
    add  [rel agg_pa_it], rax
    mov  rax, [rbx + 32]
    add  [rel agg_pre_cyc], rax
    mov  rax, [rbx + 40]
    add  [rel agg_pa_cyc], rax

    mov  eax, dword [rbx + 48]
    cmp  eax, dword [rel agg_pre_max]
    jbe  .no_pmax
    mov  dword [rel agg_pre_max], eax
.no_pmax:
    mov  eax, dword [rbx + 52]
    add  dword [rel agg_pre_fail], eax

    mov  eax, dword [rbx + 56]
    cmp  eax, dword [rel agg_pa_max]
    jbe  .no_pamax
    mov  dword [rel agg_pa_max], eax
.no_pamax:
    mov  eax, dword [rbx + 60]
    add  dword [rel agg_pa_fail], eax

    add  rbx, STATS_STRIDE
    inc  rcx
    jmp  .agg_loop
.agg_done:

    mov  eax, SYS_MUNMAP
    mov  rdi, [rel stats_base]
    mov  esi, STATS_MAP_LEN
    syscall

    ; Print summary
    mov  edi, 1
    lea  rsi, [rel hdr_stats]
    call print_cstr_fd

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
    lea  rsi, [rel lbl_workers]
    call print_cstr_fd
    mov  rdi, [rel n_workers]
    call print_u64

    mov  edi, 1
    lea  rsi, [rel lbl_warmup]
    call print_cstr_fd
    mov  rdi, [rel warmup_frames]
    call print_u64

    mov  edi, 1
    lea  rsi, [rel lbl_frames]
    call print_cstr_fd
    mov  rdi, [rel total_frames]
    call print_u64

    mov  edi, 1
    lea  rsi, [rel lbl_pre_subs]
    call print_cstr_fd
    mov  rdi, [rel agg_pre_subs]
    call print_u64

    mov  edi, 1
    lea  rsi, [rel lbl_pre_max]
    call print_cstr_fd
    mov  edi, dword [rel agg_pre_max]
    call print_u64

    mov  edi, 1
    lea  rsi, [rel lbl_pre_fail]
    call print_cstr_fd
    mov  edi, dword [rel agg_pre_fail]
    call print_u64

    mov  edi, 1
    lea  rsi, [rel lbl_pre_it]
    call print_cstr_fd
    mov  rdi, [rel agg_pre_it]
    call print_u64

    mov  edi, 1
    lea  rsi, [rel lbl_pre_sum]
    call print_cstr_fd
    mov  rdi, [rel agg_pre_cyc]
    mov  rsi, [rel total_frames]
    call print_cpf

    mov  edi, 1
    lea  rsi, [rel lbl_pa_subs]
    call print_cstr_fd
    mov  rdi, [rel agg_pa_subs]
    call print_u64

    mov  edi, 1
    lea  rsi, [rel lbl_pa_max]
    call print_cstr_fd
    mov  edi, dword [rel agg_pa_max]
    call print_u64

    mov  edi, 1
    lea  rsi, [rel lbl_pa_fail]
    call print_cstr_fd
    mov  edi, dword [rel agg_pa_fail]
    call print_u64

    mov  edi, 1
    lea  rsi, [rel lbl_pa_it]
    call print_cstr_fd
    mov  rdi, [rel agg_pa_it]
    call print_u64

    mov  edi, 1
    lea  rsi, [rel lbl_pa_sum]
    call print_cstr_fd
    mov  rdi, [rel agg_pa_cyc]
    mov  rsi, [rel total_frames]
    call print_cpf

    mov  edi, 1
    lea  rsi, [rel lbl_wall_cyc]
    call print_cstr_fd
    mov  rdi, [rel wall_cycles]
    call print_u64

    mov  edi, 1
    lea  rsi, [rel lbl_eff_cpf]
    call print_cstr_fd
    mov  rdi, [rel wall_cycles]
    mov  rsi, [rel total_frames]
    call print_cpf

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
.err_mmap:
    mov  edi, 2
    lea  rsi, [rel msg_mmap_err]
    call print_cstr_fd
    jmp  .cleanup_err
.err_fork:
    mov  edi, 2
    lea  rsi, [rel msg_fork_err]
    call print_cstr_fd
    jmp  .cleanup_err
.err_child:
    mov  edi, 2
    lea  rsi, [rel msg_child_err]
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

; --- Worker body (edi = worker_id) ---
; Uses atomic pread64/pwrite64; returns 0 on success, -1 on I/O error.
run_worker:
    push rbx
    push r12
    push r13
    push r14
    push r15                        ; 5 pushes (40 bytes) -> keeps rsp 16-byte aligned

    mov  dword [rel cur_wid], edi
    mov  qword [rel w_pre_cyc], 0
    mov  qword [rel w_pa_cyc],  0

    ; slice_start = (total_frames * wid) / n_workers
    mov  rax, [rel total_frames]
    mov  ecx, edi
    mul  rcx
    mov  rcx, [rel n_workers]
    div  rcx
    mov  r12, rax

    ; slice_end = (total_frames * (wid + 1)) / n_workers
    mov  rax, [rel total_frames]
    mov  ecx, dword [rel cur_wid]
    inc  ecx
    mul  rcx
    mov  rcx, [rel n_workers]
    div  rcx
    mov  r13, rax

    ; cur_frame = max(0, slice_start - warmup_frames)
    mov  r14, r12
    mov  rax, [rel warmup_frames]
    cmp  r14, rax
    jbe  .rw_zero_start
    sub  r14, rax
    jmp  .rw_rem
.rw_zero_start:
    xor  r14d, r14d
.rw_rem:
    mov  r15, r13
    sub  r15, r14                   ; frames_rem = slice_end - cur_frame

.rw_loop:
    test r15, r15
    jz   .rw_done

    mov   rbx, CHUNK_FRAMES
    cmp   r15, rbx
    cmovb rbx, r15                  ; req_frames

    mov  ecx, dword [rel in_channels]
    mov  r10, r14
    shl  r10, cl
    add  r10, [rel data_offset]     ; atomic read offset
    mov  rdx, rbx
    shl  rdx, cl                    ; bytes to read

    mov  rdi, [rel fd_in]
    lea  rsi, [rel in_pcm_buf]
    call pread_exact
    test rax, rax
    js   .rw_err
    jz   .rw_done

    mov  ecx, dword [rel in_channels]
    shr  rax, cl                    ; actual complete frames
    test rax, rax
    jz   .rw_done
    mov  rbx, rax

    ; Convert PCM s16le -> mono float32
    mov  rcx, rbx
    lea  rsi, [rel in_pcm_buf]
    lea  rdi, [rel float_buf]
    cmp  dword [rel in_channels], 1
    jne  .rw_stereo

    movss    xmm2, dword [rel inv_32768]
.rw_mono:
    movsx    eax, word [rsi]
    cvtsi2ss xmm0, eax
    mulss    xmm0, xmm2
    movss    dword [rdi], xmm0
    add      rsi, 2
    add      rdi, 4
    dec      rcx
    jnz      .rw_mono
    jmp      .rw_dsp

%if STEREO_MODE == 0
.rw_stereo:
    movss    xmm2, dword [rel inv_65536]
.rw_st_loop:
    movsx    eax, word [rsi]
    movsx    edx, word [rsi + 2]
    add      eax, edx
    cvtsi2ss xmm0, eax
    mulss    xmm0, xmm2
    movss    dword [rdi], xmm0
    add      rsi, 4
    add      rdi, 4
    dec      rcx
    jnz      .rw_st_loop
%elif STEREO_MODE == 1
.rw_stereo:
    movss    xmm2, dword [rel inv_32768]
.rw_st_loop:
    movsx    eax, word [rsi]
    cvtsi2ss xmm0, eax
    mulss    xmm0, xmm2
    movss    dword [rdi], xmm0
    add      rsi, 4
    add      rdi, 4
    dec      rcx
    jnz      .rw_st_loop
%else
.rw_stereo:
    movss    xmm2, dword [rel inv_32768]
.rw_st_loop:
    movsx    eax, word [rsi + 2]
    cvtsi2ss xmm0, eax
    mulss    xmm0, xmm2
    movss    dword [rdi], xmm0
    add      rsi, 4
    add      rdi, 4
    dec      rcx
    jnz      .rw_st_loop
%endif

.rw_dsp:
    lfence
    rdtsc
    shl  rdx, 32
    or   rax, rdx
    mov  [rel t_start], rax

    lea  rdi, [rel float_buf]
    mov  esi, ebx
    call preamp_process

    lfence
    rdtsc
    shl  rdx, 32
    or   rax, rdx
    sub  rax, [rel t_start]
    add  [rel w_pre_cyc], rax

    lfence
    rdtsc
    shl  rdx, 32
    or   rax, rdx
    mov  [rel t_start], rax

    lea  rdi, [rel float_buf]
    mov  esi, ebx
    call poweramp_process

    lfence
    rdtsc
    shl  rdx, 32
    or   rax, rdx
    sub  rax, [rel t_start]
    add  [rel w_pa_cyc], rax

    ; Discard warmup samples strictly before slice_start
    mov  rax, r14
    add  rax, rbx                   ; chunk_end
    cmp  rax, r12
    jbe  .rw_skip_write

    xor  r8d, r8d                   ; skip = 0
    cmp  r14, r12
    jae  .rw_do_write
    mov  r8, r12
    sub  r8, r14
.rw_do_write:
    mov  rcx, rbx
    sub  rcx, r8                    ; write_frames = actual_frames - skip
    test rcx, rcx
    jz   .rw_skip_write
    mov  r9, rcx

    lea   rsi, [rel float_buf]
    lea   rsi, [rsi + r8 * 4]
    lea   rdi, [rel out_pcm_buf]
    movss xmm2, dword [rel max_i16_f]
    movss xmm3, dword [rel min_i16_f]
.rw_out_conv:
    movss    xmm0, dword [rsi]
    ucomiss  xmm0, xmm0
    jnp      .rw_not_nan
    xorps    xmm0, xmm0
.rw_not_nan:
    mulss    xmm0, xmm2
    maxss    xmm0, xmm3
    minss    xmm0, xmm2
    cvtss2si eax, xmm0
    mov      word [rdi], ax
    mov      word [rdi + 2], ax
    add      rsi, 4
    add      rdi, 4
    dec      rcx
    jnz      .rw_out_conv

    ; Atomic write to byte offset 44 + (cur_frame + skip) * 4
    mov  r10, r14
    add  r10, r8
    shl  r10, 2
    add  r10, 44
    mov  rdx, r9
    shl  rdx, 2
    mov  rdi, [rel fd_out]
    lea  rsi, [rel out_pcm_buf]
    call pwrite_exact
    test rax, rax
    js   .rw_err

.rw_skip_write:
    add  r14, rbx
    cmp  rbx, r15
    jae  .rw_done
    sub  r15, rbx
    jmp  .rw_loop

.rw_done:
    ; Write per-worker stats directly into shared MAP_SHARED slot
    mov  ecx, dword [rel cur_wid]
    shl  rcx, 6
    mov  rbx, [rel stats_base]
    add  rbx, rcx

    lea  rdi, [rbx + 48]
    lea  rsi, [rbx + 52]
    lea  rdx, [rbx + 0]
    lea  rcx, [rbx + 8]
    call preamp_get_stats

    lea  rdi, [rbx + 56]
    lea  rsi, [rbx + 60]
    lea  rdx, [rbx + 16]
    lea  rcx, [rbx + 24]
    call poweramp_get_stats

    mov  rax, [rel w_pre_cyc]
    mov  [rbx + 32], rax
    mov  rax, [rel w_pa_cyc]
    mov  [rbx + 40], rax

    xor  eax, eax
    jmp  .rw_ret
.rw_err:
    mov  eax, -1
.rw_ret:
    pop  r15
    pop  r14
    pop  r13
    pop  r12
    pop  rbx
    ret

; --- Helpers ---

parse_u32:
    xor  eax, eax
    movzx ecx, byte [rsi]
    test ecx, ecx
    jz   .pu_bad
.pu_loop:
    movzx ecx, byte [rsi]
    test ecx, ecx
    jz   .pu_done
    sub  ecx, '0'
    cmp  ecx, 9
    ja   .pu_bad
    cmp  eax, 100000
    ja   .pu_bad
    imul eax, eax, 10
    add  eax, ecx
    inc  rsi
    jmp  .pu_loop
.pu_bad:
    xor  eax, eax
.pu_done:
    ret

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

; Atomic pread64 loop: rdi=fd, rsi=buf, rdx=count, r10=offset.
pread_exact:
    push rbx
    push r12
    push r13
    push r14
    push r15
    mov  rbx, rdi
    mov  r12, rsi
    mov  r13, rdx
    mov  r15, r10
    xor  r14d, r14d
.pr_loop:
    test r13, r13
    jz   .pr_done
    mov  eax, SYS_PREAD64
    mov  rdi, rbx
    mov  rsi, r12
    mov  rdx, r13
    mov  r10, r15
    syscall
    cmp  rax, -4
    je   .pr_loop
    test rax, rax
    js   .pr_err
    jz   .pr_done
    add  r12, rax
    add  r15, rax
    sub  r13, rax
    add  r14, rax
    jmp  .pr_loop
.pr_done:
    mov  rax, r14
.pr_err:
    pop  r15
    pop  r14
    pop  r13
    pop  r12
    pop  rbx
    ret

; Atomic pwrite64 loop: rdi=fd, rsi=buf, rdx=count, r10=offset.
pwrite_exact:
    push rbx
    push r12
    push r13
    push r14
    mov  rbx, rdi
    mov  r12, rsi
    mov  r13, rdx
    mov  r14, r10
.pw_loop:
    test r13, r13
    jz   .pw_ok
    mov  eax, SYS_PWRITE64
    mov  rdi, rbx
    mov  rsi, r12
    mov  rdx, r13
    mov  r10, r14
    syscall
    cmp  rax, -4
    je   .pw_loop
    test rax, rax
    js   .pw_err
    jz   .pw_zero
    add  r12, rax
    add  r14, rax
    sub  r13, rax
    jmp  .pw_loop
.pw_ok:
    xor  eax, eax
    jmp  .pw_ret
.pw_zero:
    mov  rax, -1
.pw_err:
.pw_ret:
    pop  r14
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
