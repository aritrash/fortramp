#define _GNU_SOURCE
#include <alsa/asoundlib.h>
#include <errno.h>
#include <fcntl.h>
#include <math.h>
#include <pthread.h>
#include <sched.h>
#include <signal.h>
#include <stdatomic.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <termios.h>
#include <time.h>
#include <unistd.h>
#include <xmmintrin.h>

/* Fortran bind(C) entry points */
extern void preamp_init(double fs_hz, int32_t os_factor, int32_t cap_mode,
                        double drive_v, double out_trim);
extern void preamp_set_voicing(double gain, double bass, double mid, double treb,
                               double cold_rk, double flair_r);
extern void preamp_process(float *buf, int32_t n_samples);
extern void preamp_get_stats(int32_t *max_iters, int32_t *fail_count,
                             int64_t *total_substeps, int64_t *total_iters);

extern void poweramp_init(double fs_hz, int32_t os_factor, int32_t cap_mode,
                          double drive_v, double out_trim);
extern void poweramp_set_voicing(double presence, double nfb_r, double lam_sat,
                                 double mismatch, int32_t rect_mode);
extern void poweramp_process(float *buf, int32_t n_samples);
extern void poweramp_get_stats(int32_t *max_iters, int32_t *fail_count,
                               int64_t *total_substeps, int64_t *total_iters);

extern void convolver_init(double fs_host);
extern void convolver_load_ir(const float *ir_buf, int32_t ir_len, double fs_ir,
                              int32_t norm_mode, double wet_gain);
extern void convolver_process(float *buf, int32_t n_samples);
extern void convolver_get_info(int32_t *n_parts, int32_t *n_taps,
                               int32_t *blk_size, int32_t *fft_size,
                               double *ir_gain);

struct pcm_dev {
    snd_pcm_t *pcm;
    snd_pcm_format_t fmt;
    unsigned int ch;
    unsigned int rate;
    snd_pcm_uframes_t period;
    snd_pcm_uframes_t buf_frames;
    unsigned int bytes_per_sample;
};

struct config {
    const char *cap_name;
    const char *play_name;
    const char *ir_path;
    unsigned int rate;
    snd_pcm_uframes_t period;
    unsigned int periods;
    int os_factor;
    int in_ch;          /* 0 = ch1, 1 = ch2, -1 = 0.5*(L+R) */
    int cpu_pin;
    double pre_drive;
    double pre_trim;
    double pa_drive;
    double pa_trim;
    double ir_trim;
    float master_vol;
};

/* Shared lock-free control & telemetry state */
static _Atomic int g_stop = 0;

/* bit 0 = preamp dirty, bit 1 = poweramp dirty */
static _Atomic int g_voicing_dirty = 0;
static _Atomic float g_gain = 0.72f;
static _Atomic float g_bass = 0.42f;
static _Atomic float g_mid  = 0.28f;
static _Atomic float g_treb = 0.58f;
static _Atomic float g_pres = 0.30f;
static _Atomic int   g_rect = 0;        /* 0 = Silicon, 1 = Tube 5U4GB */

static _Atomic float g_master_vol = 1.0f;
static _Atomic int   g_cab_bypass = 0;
static _Atomic int   g_muted      = 0;

static _Atomic uint64_t g_cpu_sum_ns   = 0;
static _Atomic uint64_t g_cpu_cnt      = 0;
static _Atomic uint32_t g_cpu_max_x10  = 0;
static _Atomic uint32_t g_peak_in_x1k  = 0;
static _Atomic uint32_t g_peak_out_x1k = 0;
static _Atomic uint64_t g_xruns        = 0;
static _Atomic int32_t  g_pre_fails    = 0;
static _Atomic int32_t  g_pa_fails     = 0;
static _Atomic int      g_rt_active    = 0;

static struct config g_cfg;
static struct termios g_orig_term;
static int g_term_saved = 0;
static int g_orig_flags = -1;

static void on_signal(int sig) {
    (void)sig;
    atomic_store_explicit(&g_stop, 1, memory_order_release);
}

static void restore_terminal(void) {
    if (g_term_saved) {
        tcsetattr(STDIN_FILENO, TCSANOW, &g_orig_term);
        g_term_saved = 0;
    }
    if (g_orig_flags >= 0) {
        fcntl(STDIN_FILENO, F_SETFL, g_orig_flags);
        g_orig_flags = -1;
    }
}

static void enable_raw_stdin(void) {
    if (!isatty(STDIN_FILENO)) return;
    if (tcgetattr(STDIN_FILENO, &g_orig_term) == 0) {
        struct termios raw = g_orig_term;
        raw.c_lflag &= (tcflag_t)~(ICANON | ECHO);
        raw.c_cc[VMIN] = 0;
        raw.c_cc[VTIME] = 0;
        if (tcsetattr(STDIN_FILENO, TCSANOW, &raw) == 0) {
            g_term_saved = 1;
            atexit(restore_terminal);
        }
    }
    int fl = fcntl(STDIN_FILENO, F_GETFL, 0);
    if (fl >= 0) {
        g_orig_flags = fl;
        fcntl(STDIN_FILENO, F_SETFL, fl | O_NONBLOCK);
    }
}

static uint16_t read_u16_le(const uint8_t *p) {
    return (uint16_t)((uint16_t)p[0] | ((uint16_t)p[1] << 8));
}

static uint32_t read_u32_le(const uint8_t *p) {
    return (uint32_t)p[0] |
           ((uint32_t)p[1] << 8) |
           ((uint32_t)p[2] << 16) |
           ((uint32_t)p[3] << 24);
}

static float decode_raw_sample(const uint8_t *p, uint16_t fmt, uint16_t bits) {
    if (fmt == 3 && bits == 32) {
        float v;
        memcpy(&v, p, sizeof(v));
        return isfinite(v) ? v : 0.0f;
    }
    if (fmt == 1 && bits == 16) {
        int16_t v = (int16_t)read_u16_le(p);
        return (float)v * (1.0f / 32768.0f);
    }
    if (fmt == 1 && bits == 24) {
        int32_t v = (int32_t)p[0] | ((int32_t)p[1] << 8) | ((int32_t)(int8_t)p[2] << 16);
        return (float)v * (1.0f / 8388608.0f);
    }
    if (fmt == 1 && bits == 32) {
        int32_t v = (int32_t)read_u32_le(p);
        return (float)v * (1.0f / 2147483648.0f);
    }
    return 0.0f;
}

static int wav_load_mono_f32(const char *path, float **out_buf, int32_t *out_len,
                             double *out_rate) {
    static const uint8_t EXT_TAIL[12] = {
        0x00, 0x00, 0x00, 0x00, 0x10, 0x00, 0x80, 0x00, 0x00, 0xAA, 0x00, 0x38
    };
    FILE *fp = fopen(path, "rb");
    if (!fp) {
        fprintf(stderr, "Error: cannot open IR '%s': %s\n", path, strerror(errno));
        return -1;
    }

    uint8_t hdr[12];
    if (fread(hdr, 1, 12, fp) != 12 ||
        memcmp(hdr, "RIFF", 4) != 0 || memcmp(hdr + 8, "WAVE", 4) != 0) {
        fprintf(stderr, "Error: '%s' is not a valid RIFF/WAVE file.\n", path);
        fclose(fp);
        return -1;
    }

    int got_fmt = 0, got_data = 0;
    uint16_t fmt_code = 0, ch = 0, bits = 0, block_align = 0;
    uint32_t rate = 0, data_bytes = 0;
    long data_off = 0;

    while (!got_data) {
        uint8_t chdr[8];
        if (fread(chdr, 1, 8, fp) != 8) break;
        uint32_t csize = read_u32_le(chdr + 4);
        long next_pos = ftell(fp) + (long)csize + (long)(csize & 1u);

        if (memcmp(chdr, "fmt ", 4) == 0) {
            if (csize < 16) break;
            uint8_t fb[40];
            size_t to_read = csize < sizeof(fb) ? csize : sizeof(fb);
            if (fread(fb, 1, to_read, fp) != to_read) break;

            uint16_t tag = read_u16_le(fb);
            ch          = read_u16_le(fb + 2);
            rate        = read_u32_le(fb + 4);
            block_align = read_u16_le(fb + 12);
            bits        = read_u16_le(fb + 14);

            if (tag == 1 || tag == 3) {
                fmt_code = tag;
            } else if (tag == 0xFFFE && to_read >= 40 &&
                       memcmp(fb + 28, EXT_TAIL + 4, 8) == 0 &&
                       fb[36] == 0x9B && fb[37] == 0x71) {
                uint32_t sub = read_u32_le(fb + 24);
                if (sub == 1 || sub == 3) fmt_code = (uint16_t)sub;
            }
            got_fmt = (fmt_code != 0);
        } else if (memcmp(chdr, "data", 4) == 0) {
            data_off = ftell(fp);
            data_bytes = csize;
            got_data = 1;
            break;
        }
        if (fseek(fp, next_pos, SEEK_SET) != 0) break;
    }

    if (!got_fmt || !got_data || (ch != 1 && ch != 2) ||
        rate < 8000 || rate > 384000 ||
        (fmt_code == 3 && bits != 32) ||
        (fmt_code == 1 && bits != 16 && bits != 24 && bits != 32) ||
        block_align != (uint16_t)(ch * (bits / 8))) {
        fprintf(stderr, "Error: unsupported IR WAV format in '%s'.\n", path);
        fclose(fp);
        return -1;
    }

    uint32_t n_frames = data_bytes / block_align;
    if (n_frames == 0) {
        fprintf(stderr, "Error: IR WAV '%s' has zero frames.\n", path);
        fclose(fp);
        return -1;
    }
    if (n_frames > 262144u) n_frames = 262144u;

    uint8_t *raw = malloc((size_t)n_frames * block_align);
    float *mono = malloc((size_t)n_frames * sizeof(float));
    if (!raw || !mono) {
        free(raw);
        free(mono);
        fclose(fp);
        return -1;
    }

    if (fseek(fp, data_off, SEEK_SET) != 0 ||
        fread(raw, block_align, n_frames, fp) != n_frames) {
        fprintf(stderr, "Error: failed reading IR data from '%s'.\n", path);
        free(raw);
        free(mono);
        fclose(fp);
        return -1;
    }
    fclose(fp);

    unsigned int bps = bits / 8;
    for (uint32_t i = 0; i < n_frames; i++) {
        const uint8_t *fp_row = raw + (size_t)i * block_align;
        if (ch == 1) {
            mono[i] = decode_raw_sample(fp_row, fmt_code, bits);
        } else {
            float l = decode_raw_sample(fp_row, fmt_code, bits);
            float r = decode_raw_sample(fp_row + bps, fmt_code, bits);
            mono[i] = 0.5f * (l + r);
        }
    }
    free(raw);

    *out_buf  = mono;
    *out_len  = (int32_t)n_frames;
    *out_rate = (double)rate;
    return 0;
}

static unsigned int fmt_bytes(snd_pcm_format_t fmt) {
    switch (fmt) {
    case SND_PCM_FORMAT_S16_LE:   return 2;
    case SND_PCM_FORMAT_S24_3LE:  return 3;
    case SND_PCM_FORMAT_S24_LE:   return 4;
    case SND_PCM_FORMAT_S32_LE:   return 4;
    case SND_PCM_FORMAT_FLOAT_LE: return 4;
    default:                      return 0;
    }
}

static float pcm_read_sample(const uint8_t *p, snd_pcm_format_t fmt) {
    float v = 0.0f;
    switch (fmt) {
    case SND_PCM_FORMAT_S16_LE: {
        int16_t s = (int16_t)read_u16_le(p);
        v = (float)s * (1.0f / 32768.0f);
        break;
    }
    case SND_PCM_FORMAT_S24_3LE: {
        int32_t s = (int32_t)p[0] | ((int32_t)p[1] << 8) | ((int32_t)(int8_t)p[2] << 16);
        v = (float)s * (1.0f / 8388608.0f);
        break;
    }
    case SND_PCM_FORMAT_S24_LE: {
        /* 24-bit signed in low 3 bytes of 32-bit word */
        int32_t s = ((int32_t)read_u32_le(p) << 8) >> 8;
        v = (float)s * (1.0f / 8388608.0f);
        break;
    }
    case SND_PCM_FORMAT_S32_LE: {
        int32_t s = (int32_t)read_u32_le(p);
        v = (float)s * (1.0f / 2147483648.0f);
        break;
    }
    case SND_PCM_FORMAT_FLOAT_LE:
        memcpy(&v, p, sizeof(v));
        break;
    default:
        break;
    }
    return isfinite(v) ? v : 0.0f;
}

static void pcm_write_sample(uint8_t *p, snd_pcm_format_t fmt, float x) {
    if (!isfinite(x)) x = 0.0f;
    if (x > 0.9999f)  x = 0.9999f;
    if (x < -0.9999f) x = -0.9999f;

    switch (fmt) {
    case SND_PCM_FORMAT_S16_LE: {
        int16_t s = (int16_t)lrintf(x * 32767.0f);
        p[0] = (uint8_t)((uint16_t)s & 0xFFu);
        p[1] = (uint8_t)(((uint16_t)s >> 8) & 0xFFu);
        break;
    }
    case SND_PCM_FORMAT_S24_3LE: {
        int32_t s = (int32_t)lrintf(x * 8388607.0f);
        p[0] = (uint8_t)((uint32_t)s & 0xFFu);
        p[1] = (uint8_t)(((uint32_t)s >> 8) & 0xFFu);
        p[2] = (uint8_t)(((uint32_t)s >> 16) & 0xFFu);
        break;
    }
    case SND_PCM_FORMAT_S24_LE: {
        int32_t s = (int32_t)lrintf(x * 8388607.0f);
        uint32_t u = (uint32_t)s & 0x00FFFFFFu;
        memcpy(p, &u, sizeof(u));
        break;
    }
    case SND_PCM_FORMAT_S32_LE: {
        int32_t s = (int32_t)lrintf(x * 2147483647.0f);
        memcpy(p, &s, sizeof(s));
        break;
    }
    case SND_PCM_FORMAT_FLOAT_LE:
        memcpy(p, &x, sizeof(x));
        break;
    default:
        break;
    }
}

static int open_pcm(struct pcm_dev *dev, const char *name, snd_pcm_stream_t dir,
                    unsigned int rate, snd_pcm_uframes_t period,
                    unsigned int periods, unsigned int pref_ch) {
    static const snd_pcm_format_t PREF_FMTS[] = {
        SND_PCM_FORMAT_S32_LE,
        SND_PCM_FORMAT_S24_3LE,
        SND_PCM_FORMAT_S24_LE,
        SND_PCM_FORMAT_S16_LE,
        SND_PCM_FORMAT_FLOAT_LE
    };
    memset(dev, 0, sizeof(*dev));

    int err = snd_pcm_open(&dev->pcm, name, dir, 0);
    if (err < 0) {
        fprintf(stderr, "Error: snd_pcm_open('%s', %s) failed: %s\n",
                name, dir == SND_PCM_STREAM_CAPTURE ? "CAP" : "PLAY",
                snd_strerror(err));
        if (err == -EBUSY) {
            fprintf(stderr, "  (Device is held open by PipeWire or another app — "
                            "switch its profile/output away or pause it first.)\n");
        }
        return err;
    }

    snd_pcm_hw_params_t *hw;
    snd_pcm_hw_params_alloca(&hw);
    if ((err = snd_pcm_hw_params_any(dev->pcm, hw)) < 0 ||
        (err = snd_pcm_hw_params_set_access(dev->pcm, hw,
                                            SND_PCM_ACCESS_RW_INTERLEAVED)) < 0) {
        fprintf(stderr, "Error: hw_params init failed on '%s': %s\n", name, snd_strerror(err));
        goto fail;
    }

    snd_pcm_format_t chosen = SND_PCM_FORMAT_UNKNOWN;
    for (size_t i = 0; i < sizeof(PREF_FMTS) / sizeof(PREF_FMTS[0]); i++) {
        if (snd_pcm_hw_params_test_format(dev->pcm, hw, PREF_FMTS[i]) == 0) {
            chosen = PREF_FMTS[i];
            break;
        }
    }
    if (chosen == SND_PCM_FORMAT_UNKNOWN ||
        (err = snd_pcm_hw_params_set_format(dev->pcm, hw, chosen)) < 0) {
        fprintf(stderr, "Error: no supported sample format on '%s'.\n", name);
        err = -EINVAL;
        goto fail;
    }

    unsigned int cmin = 1, cmax = 2;
    snd_pcm_hw_params_get_channels_min(hw, &cmin);
    snd_pcm_hw_params_get_channels_max(hw, &cmax);
    unsigned int ch = pref_ch;
    if (ch < cmin) ch = cmin;
    if (ch > cmax) ch = cmax;
    if ((err = snd_pcm_hw_params_set_channels(dev->pcm, hw, ch)) < 0) {
        fprintf(stderr, "Error: set_channels(%u) failed on '%s': %s\n",
                ch, name, snd_strerror(err));
        goto fail;
    }

    unsigned int actual_rate = rate;
    if ((err = snd_pcm_hw_params_set_rate_near(dev->pcm, hw, &actual_rate, 0)) < 0) {
        fprintf(stderr, "Error: set_rate_near(%u) failed on '%s': %s\n",
                rate, name, snd_strerror(err));
        goto fail;
    }

    snd_pcm_uframes_t actual_period = period;
    if ((err = snd_pcm_hw_params_set_period_size_near(dev->pcm, hw,
                                                      &actual_period, 0)) < 0) {
        fprintf(stderr, "Error: set_period_size_near failed on '%s': %s\n",
                name, snd_strerror(err));
        goto fail;
    }

    unsigned int actual_periods = periods;
    if ((err = snd_pcm_hw_params_set_periods_near(dev->pcm, hw,
                                                  &actual_periods, 0)) < 0) {
        fprintf(stderr, "Error: set_periods_near failed on '%s': %s\n",
                name, snd_strerror(err));
        goto fail;
    }

    if ((err = snd_pcm_hw_params(dev->pcm, hw)) < 0) {
        fprintf(stderr, "Error: snd_pcm_hw_params commit failed on '%s': %s\n",
                name, snd_strerror(err));
        goto fail;
    }

    snd_pcm_uframes_t buf_frames = 0;
    snd_pcm_hw_params_get_buffer_size(hw, &buf_frames);

    snd_pcm_sw_params_t *sw;
    snd_pcm_sw_params_alloca(&sw);
    snd_pcm_sw_params_current(dev->pcm, sw);
    snd_pcm_sw_params_set_avail_min(dev->pcm, sw, actual_period);
    if (dir == SND_PCM_STREAM_PLAYBACK) {
        snd_pcm_uframes_t thresh = actual_period * (actual_periods >= 2 ? 2 : 1);
        if (thresh > buf_frames) thresh = buf_frames;
        snd_pcm_sw_params_set_start_threshold(dev->pcm, sw, thresh);
    } else {
        snd_pcm_sw_params_set_start_threshold(dev->pcm, sw, actual_period);
    }
    if ((err = snd_pcm_sw_params(dev->pcm, sw)) < 0) {
        fprintf(stderr, "Error: snd_pcm_sw_params failed on '%s': %s\n",
                name, snd_strerror(err));
        goto fail;
    }

    dev->fmt = chosen;
    dev->ch = ch;
    dev->rate = actual_rate;
    dev->period = actual_period;
    dev->buf_frames = buf_frames;
    dev->bytes_per_sample = fmt_bytes(chosen);
    return 0;

fail:
    snd_pcm_close(dev->pcm);
    dev->pcm = NULL;
    return err;
}

static inline uint64_t now_ns(void) {
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    return (uint64_t)ts.tv_sec * 1000000000ULL + (uint64_t)ts.tv_nsec;
}

static inline float soft_limit(float x) {
    if (x > 0.85f) {
        return 0.85f + 0.12f * tanhf((x - 0.85f) * 8.333333f);
    }
    if (x < -0.85f) {
        return -0.85f + 0.12f * tanhf((x + 0.85f) * 8.333333f);
    }
    return x;
}

static int resync_duplex(struct pcm_dev *cap, struct pcm_dev *play,
                         const uint8_t *silence, unsigned int prefill_periods) {
    snd_pcm_drop(cap->pcm);
    snd_pcm_drop(play->pcm);
    if (snd_pcm_prepare(cap->pcm) < 0 || snd_pcm_prepare(play->pcm) < 0) {
        return -1;
    }
    for (unsigned int i = 0; i < prefill_periods; i++) {
        snd_pcm_sframes_t w = snd_pcm_writei(play->pcm, silence, play->period);
        if (w < 0) return -1;
    }
    if (snd_pcm_start(cap->pcm) < 0) return -1;
    return 0;
}

struct audio_ctx {
    struct pcm_dev cap;
    struct pcm_dev play;
    unsigned int period;
    unsigned int prefill_periods;
};

__attribute__((noinline)) static void prefault_stack(void) {
    volatile uint8_t pad[65536];
    for (size_t i = 0; i < sizeof(pad); i += 4096) {
        pad[i] = 0;
    }
}

static void *audio_thread(void *arg) {
    struct audio_ctx *ctx = (struct audio_ctx *)arg;
    const unsigned int n = ctx->period;
    const unsigned int cap_bpf = ctx->cap.ch * ctx->cap.bytes_per_sample;
    const unsigned int play_bpf = ctx->play.ch * ctx->play.bytes_per_sample;
    const double period_ns = (double)n * 1.0e9 / (double)ctx->play.rate;

    /* Enable FTZ/DAZ to eliminate subnormal slowdowns */
    _mm_setcsr(_mm_getcsr() | 0x8040u);

    /* Pin to target P-core */
    if (g_cfg.cpu_pin >= 0) {
        cpu_set_t set;
        CPU_ZERO(&set);
        CPU_SET(g_cfg.cpu_pin, &set);
        if (pthread_setaffinity_np(pthread_self(), sizeof(set), &set) != 0) {
            fprintf(stderr, "Warning: could not pin audio thread to CPU %d.\n",
                    g_cfg.cpu_pin);
        }
    }

    /* Request SCHED_FIFO (non-fatal if unprivileged) */
    struct sched_param sp;
    sp.sched_priority = 70;
    if (pthread_setschedparam(pthread_self(), SCHED_FIFO, &sp) == 0) {
        atomic_store_explicit(&g_rt_active, 1, memory_order_release);
    }

    uint8_t *cap_raw  = calloc(n, cap_bpf);
    uint8_t *play_raw = calloc(n, play_bpf);
    uint8_t *silence  = calloc(n, play_bpf);
    float   *dsp_buf  = calloc(n, sizeof(float));
    if (!cap_raw || !play_raw || !silence || !dsp_buf) {
        free(cap_raw); free(play_raw); free(silence); free(dsp_buf);
        atomic_store_explicit(&g_stop, 1, memory_order_release);
        return NULL;
    }

    prefault_stack();
    if (mlockall(MCL_CURRENT) != 0) {
        fprintf(stderr, "Warning: mlockall failed (%s) — continuing unlocked.\n",
                strerror(errno));
    }

    if (resync_duplex(&ctx->cap, &ctx->play, silence, ctx->prefill_periods) < 0) {
        fprintf(stderr, "Error: failed initial ALSA duplex sync.\n");
        free(cap_raw); free(play_raw); free(silence); free(dsp_buf);
        atomic_store_explicit(&g_stop, 1, memory_order_release);
        return NULL;
    }

    int fade_rem = 0;
    const int fade_len = (int)n;

    while (!atomic_load_explicit(&g_stop, memory_order_acquire)) {
        /* 1. Read one full capture period */
        snd_pcm_uframes_t got = 0;
        int need_resync = 0;
        while (got < n && !atomic_load_explicit(&g_stop, memory_order_acquire)) {
            snd_pcm_sframes_t r = snd_pcm_readi(
                ctx->cap.pcm, cap_raw + got * cap_bpf, n - got);
            if (r == -EPIPE) {
                atomic_fetch_add_explicit(&g_xruns, 1, memory_order_relaxed);
                need_resync = 1;
                break;
            } else if (r == -ESTRPIPE) {
                while ((r = snd_pcm_resume(ctx->cap.pcm)) == -EAGAIN) usleep(1000);
                if (r < 0) need_resync = 1;
                break;
            } else if (r < 0) {
                if (r == -EINTR) continue;
                need_resync = 1;
                break;
            }
            got += (snd_pcm_uframes_t)r;
        }
        if (atomic_load_explicit(&g_stop, memory_order_acquire)) break;
        if (need_resync) {
            if (resync_duplex(&ctx->cap, &ctx->play, silence, ctx->prefill_periods) < 0) break;
            continue;
        }

        /* 2. Apply pending voicing edits inside the RT thread with short fade-in */
        int dirty = atomic_exchange_explicit(&g_voicing_dirty, 0, memory_order_acq_rel);
        if (dirty & 1) {
            preamp_set_voicing(
                (double)atomic_load_explicit(&g_gain, memory_order_relaxed),
                (double)atomic_load_explicit(&g_bass, memory_order_relaxed),
                (double)atomic_load_explicit(&g_mid,  memory_order_relaxed),
                (double)atomic_load_explicit(&g_treb, memory_order_relaxed),
                39000.0, 120000.0);
            fade_rem = fade_len;
        }
        if (dirty & 2) {
            poweramp_set_voicing(
                (double)atomic_load_explicit(&g_pres, memory_order_relaxed),
                47000.0, 0.85, 0.0,
                atomic_load_explicit(&g_rect, memory_order_relaxed));
            fade_rem = fade_len;
        }

        /* 3. Decode selected capture channel to mono float32 & track peak in */
        float peak_in = 0.0f;
        for (unsigned int i = 0; i < n; i++) {
            const uint8_t *row = cap_raw + i * cap_bpf;
            float s;
            if (ctx->cap.ch >= 2 && g_cfg.in_ch < 0) {
                float l = pcm_read_sample(row, ctx->cap.fmt);
                float r = pcm_read_sample(row + ctx->cap.bytes_per_sample, ctx->cap.fmt);
                s = 0.5f * (l + r);
            } else {
                unsigned int sel = 0;
                if (ctx->cap.ch > 1 && g_cfg.in_ch > 0) {
                    sel = (unsigned int)g_cfg.in_ch;
                    if (sel >= ctx->cap.ch) sel = ctx->cap.ch - 1;
                }
                s = pcm_read_sample(row + sel * ctx->cap.bytes_per_sample, ctx->cap.fmt);
            }
            float a = fabsf(s);
            if (a > peak_in) peak_in = a;
            dsp_buf[i] = s;
        }

        /* 4. Run full Fortran DSP chain */
        uint64_t t0 = now_ns();
        preamp_process(dsp_buf, (int32_t)n);
        poweramp_process(dsp_buf, (int32_t)n);
        if (!atomic_load_explicit(&g_cab_bypass, memory_order_relaxed)) {
            convolver_process(dsp_buf, (int32_t)n);
        }
        uint64_t dt_ns = now_ns() - t0;

        /* 5. Master trim, mute, soft safety limiter & duplicate to playback channels */
        float vol = atomic_load_explicit(&g_master_vol, memory_order_relaxed);
        int muted = atomic_load_explicit(&g_muted, memory_order_relaxed);
        float peak_out = 0.0f;

        for (unsigned int i = 0; i < n; i++) {
            float y = muted ? 0.0f : dsp_buf[i] * vol;
            if (fade_rem > 0) {
                float g = (float)(fade_len - fade_rem + 1) / (float)fade_len;
                y *= g;
                fade_rem--;
            }
            y = soft_limit(y);
            float a = fabsf(y);
            if (a > peak_out) peak_out = a;

            uint8_t *row = play_raw + i * play_bpf;
            for (unsigned int c = 0; c < ctx->play.ch; c++) {
                pcm_write_sample(row + c * ctx->play.bytes_per_sample, ctx->play.fmt, y);
            }
        }

        /* 6. Write one full playback period */
        snd_pcm_uframes_t sent = 0;
        while (sent < n && !atomic_load_explicit(&g_stop, memory_order_acquire)) {
            snd_pcm_sframes_t w = snd_pcm_writei(
                ctx->play.pcm, play_raw + sent * play_bpf, n - sent);
            if (w == -EPIPE) {
                atomic_fetch_add_explicit(&g_xruns, 1, memory_order_relaxed);
                need_resync = 1;
                break;
            } else if (w == -ESTRPIPE) {
                while ((w = snd_pcm_resume(ctx->play.pcm)) == -EAGAIN) usleep(1000);
                if (w < 0) need_resync = 1;
                break;
            } else if (w < 0) {
                if (w == -EINTR) continue;
                need_resync = 1;
                break;
            }
            sent += (snd_pcm_uframes_t)w;
        }
        if (need_resync && !atomic_load_explicit(&g_stop, memory_order_acquire)) {
            if (resync_duplex(&ctx->cap, &ctx->play, silence, ctx->prefill_periods) < 0) break;
        }

        /* 7. Cheap lock-free telemetry update */
        atomic_fetch_add_explicit(&g_cpu_sum_ns, dt_ns, memory_order_relaxed);
        atomic_fetch_add_explicit(&g_cpu_cnt, 1, memory_order_relaxed);

        uint32_t pct_x10 = (uint32_t)lrint(((double)dt_ns * 1000.0) / period_ns);
        uint32_t old_max = atomic_load_explicit(&g_cpu_max_x10, memory_order_relaxed);
        if (pct_x10 > old_max) atomic_store_explicit(&g_cpu_max_x10, pct_x10, memory_order_relaxed);

        uint32_t pin = (uint32_t)lrintf(peak_in * 1000.0f);
        if (pin > atomic_load_explicit(&g_peak_in_x1k, memory_order_relaxed)) {
            atomic_store_explicit(&g_peak_in_x1k, pin, memory_order_relaxed);
        }
        uint32_t pout = (uint32_t)lrintf(peak_out * 1000.0f);
        if (pout > atomic_load_explicit(&g_peak_out_x1k, memory_order_relaxed)) {
            atomic_store_explicit(&g_peak_out_x1k, pout, memory_order_relaxed);
        }

        int32_t mi, fc;
        int64_t ts, ti;
        preamp_get_stats(&mi, &fc, &ts, &ti);
        atomic_store_explicit(&g_pre_fails, fc, memory_order_relaxed);
        poweramp_get_stats(&mi, &fc, &ts, &ti);
        atomic_store_explicit(&g_pa_fails, fc, memory_order_relaxed);
    }

    snd_pcm_drop(ctx->cap.pcm);
    snd_pcm_drop(ctx->play.pcm);
    free(cap_raw);
    free(play_raw);
    free(silence);
    free(dsp_buf);
    return NULL;
}

static float clampf_v(float x, float lo, float hi) {
    if (x < lo) return lo;
    if (x > hi) return hi;
    return x;
}

static void handle_key(int c) {
    float v;
    switch (c) {
    case 'q': case 'Q':
        atomic_store_explicit(&g_stop, 1, memory_order_release);
        break;
    case 'g':
        v = clampf_v(atomic_load(&g_gain) - 0.05f, 0.0f, 1.0f);
        atomic_store(&g_gain, v);
        atomic_fetch_or(&g_voicing_dirty, 1);
        break;
    case 'G':
        v = clampf_v(atomic_load(&g_gain) + 0.05f, 0.0f, 1.0f);
        atomic_store(&g_gain, v);
        atomic_fetch_or(&g_voicing_dirty, 1);
        break;
    case 'b':
        v = clampf_v(atomic_load(&g_bass) - 0.05f, 0.0f, 1.0f);
        atomic_store(&g_bass, v);
        atomic_fetch_or(&g_voicing_dirty, 1);
        break;
    case 'B':
        v = clampf_v(atomic_load(&g_bass) + 0.05f, 0.0f, 1.0f);
        atomic_store(&g_bass, v);
        atomic_fetch_or(&g_voicing_dirty, 1);
        break;
    case 'm':
        v = clampf_v(atomic_load(&g_mid) - 0.05f, 0.0f, 1.0f);
        atomic_store(&g_mid, v);
        atomic_fetch_or(&g_voicing_dirty, 1);
        break;
    case 'M':
        v = clampf_v(atomic_load(&g_mid) + 0.05f, 0.0f, 1.0f);
        atomic_store(&g_mid, v);
        atomic_fetch_or(&g_voicing_dirty, 1);
        break;
    case 't':
        v = clampf_v(atomic_load(&g_treb) - 0.05f, 0.0f, 1.0f);
        atomic_store(&g_treb, v);
        atomic_fetch_or(&g_voicing_dirty, 1);
        break;
    case 'T':
        v = clampf_v(atomic_load(&g_treb) + 0.05f, 0.0f, 1.0f);
        atomic_store(&g_treb, v);
        atomic_fetch_or(&g_voicing_dirty, 1);
        break;
    case 'p':
        v = clampf_v(atomic_load(&g_pres) - 0.05f, 0.0f, 1.0f);
        atomic_store(&g_pres, v);
        atomic_fetch_or(&g_voicing_dirty, 2);
        break;
    case 'P':
        v = clampf_v(atomic_load(&g_pres) + 0.05f, 0.0f, 1.0f);
        atomic_store(&g_pres, v);
        atomic_fetch_or(&g_voicing_dirty, 2);
        break;
    case 'r': case 'R':
        atomic_store(&g_rect, atomic_load(&g_rect) ? 0 : 1);
        atomic_fetch_or(&g_voicing_dirty, 2);
        break;
    case '[':
        v = clampf_v(atomic_load(&g_master_vol) * 0.85f, 0.05f, 4.0f);
        atomic_store(&g_master_vol, v);
        break;
    case ']':
        v = clampf_v(atomic_load(&g_master_vol) * 1.18f, 0.05f, 4.0f);
        atomic_store(&g_master_vol, v);
        break;
    case 'c': case 'C':
        atomic_store(&g_cab_bypass, atomic_load(&g_cab_bypass) ? 0 : 1);
        break;
    case 's': case 'S':
        atomic_store(&g_muted, atomic_load(&g_muted) ? 0 : 1);
        break;
    default:
        break;
    }
}

static void print_usage(const char *prog) {
    printf("Usage: %s [options]\n"
           "  --cap DEV        ALSA capture device (default: hw:2,0)\n"
           "  --play DEV       ALSA playback device (default: hw:2,0)\n"
           "  --ir FILE        Cab IR WAV file (default: faIR_MR_GreedSacrifice.wav)\n"
           "  --in-ch N        0=ch1, 1=ch2 (e.g. M-Track Inst), -1=sum L+R (default: 0)\n"
           "  --rate HZ        Sample rate (default: 48000)\n"
           "  --period N       ALSA period frames (default: 128)\n"
           "  --periods N      ALSA period count (default: 3)\n"
           "  --os N           Oversampling factor 1..8 (default: 4)\n"
           "  --cpu N          Pin audio thread to CPU core (-1=unpinned, default: 0)\n"
           "  --pre-drive V    Preamp input V/FS (default: 2.8)\n"
           "  --pa-drive V     Power amp drive V/FS (default: 9.0)\n"
           "  --ir-trim X      IR post-norm gain (default: 0.25)\n"
           "  --vol X          Initial master volume (default: 1.0)\n",
           prog);
}

int main(int argc, char **argv) {
    g_cfg.cap_name   = "hw:2,0";
    g_cfg.play_name  = "hw:2,0";
    g_cfg.ir_path    = "faIR_MR_GreedSacrifice.wav";
    g_cfg.rate       = 48000;
    g_cfg.period     = 128;
    g_cfg.periods    = 3;
    g_cfg.os_factor  = 4;
    g_cfg.in_ch      = 0;
    g_cfg.cpu_pin    = 0;
    g_cfg.pre_drive  = 2.8;
    g_cfg.pre_trim   = 0.045;
    g_cfg.pa_drive   = 9.0;
    g_cfg.pa_trim    = 0.024;
    g_cfg.ir_trim    = 0.25;
    g_cfg.master_vol = 1.0f;

    for (int i = 1; i < argc; i++) {
        if (strcmp(argv[i], "--help") == 0 || strcmp(argv[i], "-h") == 0) {
            print_usage(argv[0]);
            return 0;
        } else if (strcmp(argv[i], "--cap") == 0 && i + 1 < argc) {
            g_cfg.cap_name = argv[++i];
        } else if (strcmp(argv[i], "--play") == 0 && i + 1 < argc) {
            g_cfg.play_name = argv[++i];
        } else if (strcmp(argv[i], "--ir") == 0 && i + 1 < argc) {
            g_cfg.ir_path = argv[++i];
        } else if (strcmp(argv[i], "--in-ch") == 0 && i + 1 < argc) {
            g_cfg.in_ch = atoi(argv[++i]);
        } else if (strcmp(argv[i], "--rate") == 0 && i + 1 < argc) {
            g_cfg.rate = (unsigned int)atoi(argv[++i]);
        } else if (strcmp(argv[i], "--period") == 0 && i + 1 < argc) {
            g_cfg.period = (snd_pcm_uframes_t)strtoul(argv[++i], NULL, 10);
        } else if (strcmp(argv[i], "--periods") == 0 && i + 1 < argc) {
            g_cfg.periods = (unsigned int)atoi(argv[++i]);
        } else if (strcmp(argv[i], "--os") == 0 && i + 1 < argc) {
            g_cfg.os_factor = atoi(argv[++i]);
        } else if (strcmp(argv[i], "--cpu") == 0 && i + 1 < argc) {
            g_cfg.cpu_pin = atoi(argv[++i]);
        } else if (strcmp(argv[i], "--pre-drive") == 0 && i + 1 < argc) {
            g_cfg.pre_drive = atof(argv[++i]);
        } else if (strcmp(argv[i], "--pa-drive") == 0 && i + 1 < argc) {
            g_cfg.pa_drive = atof(argv[++i]);
        } else if (strcmp(argv[i], "--ir-trim") == 0 && i + 1 < argc) {
            g_cfg.ir_trim = atof(argv[++i]);
        } else if (strcmp(argv[i], "--vol") == 0 && i + 1 < argc) {
            g_cfg.master_vol = clampf_v((float)atof(argv[++i]), 0.05f, 4.0f);
        } else {
            fprintf(stderr, "Unknown option: %s\n", argv[i]);
            print_usage(argv[0]);
            return 1;
        }
    }
    atomic_store(&g_master_vol, g_cfg.master_vol);

    /* 1. Load IR WAV */
    float *ir_buf = NULL;
    int32_t ir_len = 0;
    double ir_rate = 0.0;
    if (wav_load_mono_f32(g_cfg.ir_path, &ir_buf, &ir_len, &ir_rate) < 0) {
        return 1;
    }

    /* 2. Open capture & playback ALSA streams */
    struct audio_ctx ctx;
    memset(&ctx, 0, sizeof(ctx));
    unsigned int cap_pref = (g_cfg.in_ch >= 1 || g_cfg.in_ch < 0) ? 2u : 1u;
    if (open_pcm(&ctx.cap, g_cfg.cap_name, SND_PCM_STREAM_CAPTURE,
                 g_cfg.rate, g_cfg.period, g_cfg.periods, cap_pref) < 0) {
        free(ir_buf);
        return 1;
    }
    if (open_pcm(&ctx.play, g_cfg.play_name, SND_PCM_STREAM_PLAYBACK,
                 ctx.cap.rate, ctx.cap.period, g_cfg.periods, 2u) < 0) {
        snd_pcm_close(ctx.cap.pcm);
        free(ir_buf);
        return 1;
    }

    ctx.period = (unsigned int)(ctx.cap.period < ctx.play.period ?
                                ctx.cap.period : ctx.play.period);
    unsigned int play_periods = (unsigned int)(ctx.play.buf_frames / ctx.period);
    ctx.prefill_periods = (play_periods > 1) ? (play_periods - 1) : 1;

    /* 3. Initialize DSP engines at actual negotiated sample rate */
    double fs = (double)ctx.play.rate;
    preamp_init(fs, g_cfg.os_factor, 1 /* CAP_TRAP */, g_cfg.pre_drive, g_cfg.pre_trim);
    preamp_set_voicing(0.72, 0.42, 0.28, 0.58, 39000.0, 120000.0);

    poweramp_init(fs, g_cfg.os_factor, 1 /* CAP_TRAP */, g_cfg.pa_drive, g_cfg.pa_trim);
    poweramp_set_voicing(0.30, 47000.0, 0.85, 0.0, 0 /* RECT_SILICON */);

    convolver_init(fs);
    convolver_load_ir(ir_buf, ir_len, ir_rate, 1 /* CONV_NORM_ENERGY */, g_cfg.ir_trim);
    free(ir_buf);

    int32_t c_parts = 0, c_taps = 0, c_blk = 0, c_fft = 0;
    double c_gain = 0.0;
    convolver_get_info(&c_parts, &c_taps, &c_blk, &c_fft, &c_gain);

    double lat_ms = ((double)ctx.play.buf_frames + (double)c_blk) * 1000.0 / fs;
    printf("=== FortrAmp Live ===\n");
    printf("Capture : %s  %u Hz  %u ch  %s  period=%lu buf=%lu  in-ch=%d\n",
           g_cfg.cap_name, ctx.cap.rate, ctx.cap.ch, snd_pcm_format_name(ctx.cap.fmt),
           (unsigned long)ctx.cap.period, (unsigned long)ctx.cap.buf_frames, g_cfg.in_ch);
    printf("Playback: %s  %u Hz  %u ch  %s  period=%lu buf=%lu\n",
           g_cfg.play_name, ctx.play.rate, ctx.play.ch, snd_pcm_format_name(ctx.play.fmt),
           (unsigned long)ctx.play.period, (unsigned long)ctx.play.buf_frames);
    printf("DSP     : %dx OS (%.0f kHz)  IR=%s (%d taps, %d parts, blk=%d, gain=%.3f)\n",
           g_cfg.os_factor, fs * g_cfg.os_factor * 0.001, g_cfg.ir_path,
           c_taps, c_parts, c_blk, c_gain);
    printf("Est. out+cab latency: %.2f ms (excl. USB/ADC/DAC)  CPU pin: %d\n",
           lat_ms, g_cfg.cpu_pin);
    printf("Keys: [g/G]Gain [b/B]Bass [m/M]Mid [t/T]Treb [p/P]Pres [r]Rect "
           "[[/]]Vol [c]Cab [s]Mute [q]Quit\n\n");

    signal(SIGINT, on_signal);
    signal(SIGTERM, on_signal);
    enable_raw_stdin();

    pthread_t thr;
    pthread_attr_t attr;
    int rc = pthread_attr_init(&attr);
    if (rc == 0) {
        pthread_attr_setstacksize(&attr, 1024u * 1024u);
        rc = pthread_create(&thr, &attr, audio_thread, &ctx);
        pthread_attr_destroy(&attr);
    } else {
        rc = pthread_create(&thr, NULL, audio_thread, &ctx);
    }
    if (rc != 0) {
        fprintf(stderr, "Error: pthread_create failed: %s\n", strerror(rc));
        snd_pcm_close(ctx.cap.pcm);
        snd_pcm_close(ctx.play.pcm);
        return 1;
    }

    /* Main thread: poll keyboard + print live telemetry every ~500 ms */
    double period_ns = (double)ctx.period * 1.0e9 / fs;
    int ticks = 0;
    while (!atomic_load_explicit(&g_stop, memory_order_acquire)) {
        if (isatty(STDIN_FILENO)) {
            uint8_t ch;
            while (read(STDIN_FILENO, &ch, 1) == 1) handle_key(ch);
        }
        usleep(20000);
        if (++ticks < 25) continue;
        ticks = 0;

        uint64_t sum_ns = atomic_exchange(&g_cpu_sum_ns, 0);
        uint64_t cnt    = atomic_exchange(&g_cpu_cnt, 0);
        uint32_t max10  = atomic_exchange(&g_cpu_max_x10, 0);
        uint32_t pin    = atomic_exchange(&g_peak_in_x1k, 0);
        uint32_t pout   = atomic_exchange(&g_peak_out_x1k, 0);
        uint64_t xruns  = atomic_load(&g_xruns);
        int32_t  pf     = atomic_load(&g_pre_fails);
        int32_t  paf    = atomic_load(&g_pa_fails);
        int      rt     = atomic_load(&g_rt_active);

        double avg_pct = (cnt > 0) ? ((double)sum_ns / (double)cnt) * 100.0 / period_ns : 0.0;
        printf("\r[%s] CPU %4.1f%% (pk %4.1f%%) | In %.2f Out %.2f | XR %llu | "
               "F %d/%d | G%.2f B%.2f M%.2f T%.2f P%.2f %s V%.2f %s%s   ",
               rt ? "RT" : "OS",
               avg_pct, max10 * 0.1,
               pin * 0.001, pout * 0.001,
               (unsigned long long)xruns, pf, paf,
               atomic_load(&g_gain), atomic_load(&g_bass),
               atomic_load(&g_mid), atomic_load(&g_treb),
               atomic_load(&g_pres),
               atomic_load(&g_rect) ? "5U4" : "Si ",
               atomic_load(&g_master_vol),
               atomic_load(&g_cab_bypass) ? "BYP" : "CAB",
               atomic_load(&g_muted) ? " MUTE" : "");
        fflush(stdout);
    }

    pthread_join(thr, NULL);
    restore_terminal();

    printf("\nStopped. Total xruns: %llu  Pre fails: %d  PA fails: %d\n",
           (unsigned long long)atomic_load(&g_xruns),
           atomic_load(&g_pre_fails),
           atomic_load(&g_pa_fails));

    snd_pcm_close(ctx.cap.pcm);
    snd_pcm_close(ctx.play.pcm);
    return 0;
}
