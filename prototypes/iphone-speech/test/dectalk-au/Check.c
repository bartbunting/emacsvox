// Copyright (C) 2026 Emacsvox contributors
// SPDX-License-Identifier: GPL-2.0-or-later
// Exercise the same bounded stream the extension renders, without an audio device.
#define _POSIX_C_SOURCE 200809L
#include "Stream.h"
#include "OmnivoxMobile.h"
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

#define check(test) do { if (!(test)) { \
    fprintf(stderr, "Failed at line %d, %s\n", __LINE__, #test); exit(1); \
} } while (0)

static double ms(void) {
    struct timespec t;
    clock_gettime(CLOCK_MONOTONIC, &t);
    return 1000.0 * t.tv_sec + t.tv_nsec / 1e6;
}

static DTProgress poll_stream(DTStream *s, uint32_t id, uint32_t minimum) {
    DTProgress p;
    double deadline = ms() + 3000;
    do {
        check(dt_progress(s, id, &p));
        check(!p.failed && p.available <= DT_CAPACITY);
        if (p.done || p.available >= minimum) return p;
        const struct timespec delay = { .tv_nsec = 1000000 };
        nanosleep(&delay, NULL);
    } while (ms() < deadline);
    check(false);
    return p;
}

static void silent(DTStream *s) {
    float block[DT_BLOCK];
    memset(block, 1, sizeof(block));
    check(dt_render(s, block, DT_BLOCK) == 0);
    for (size_t i = 0; i < DT_BLOCK; ++i) check(block[i] == 0);
}

static size_t render(DTStream *s, uint32_t id, unsigned voice, unsigned rate,
                     unsigned pitch, const char *text) {
    OvMix *mix = ov_ios_mix_new();
    OvToken *token = ov_ios_token_new();
    check(mix && token && ov_ios_mix_begin_voice(mix, 1, "both", ""));
    double begin = ms();
    check(dt_start(s, id, voice, rate, pitch, (const uint8_t *)text, strlen(text)));
    size_t mono = 0, stereo = 0;
    double first = 0;
    float peak = 0;
    for (;;) {
        DTProgress p = poll_stream(s, id, 1);
        float block[DT_BLOCK];
        uint32_t n = p.available < DT_BLOCK ? p.available : DT_BLOCK;
        if (n) check(dt_render(s, block, n) == n);
        bool end = p.done && n == p.available;
        OvPcm *pcm = ov_ios_mix_speech(mix, block, n, DT_RATE, 1, end, token);
        check(pcm);
        mono += n;
        size_t frames = ov_ios_frames(pcm);
        if (!stereo && frames) first = ms() - begin;
        stereo += frames;
        const float *out = ov_ios_samples(pcm);
        for (size_t i = 0; i < frames * 2; ++i) {
            check(isfinite(out[i]));
            peak = fmaxf(peak, fabsf(out[i]));
        }
        ov_ios_pcm_free(pcm);
        if (end) {
            check(mono > 0 && stereo == 4 * mono && peak > 0.01f);
            check(p.marker > 0 && p.marker < mono);
            printf("Voice %u at %u wpm, first mixed frames %.1f ms, %zu mono, mark %u, %zu stereo\n",
                   voice, rate, first, mono, p.marker, stereo);
            break;
        }
    }
    ov_ios_token_free(token);
    ov_ios_mix_free(mix);
    silent(s);
    return mono;
}

int main(int argc, char **argv) {
    setbuf(stdout, NULL);
    check(argc == 2 && !dt_open("relative.dic") && !dt_open("/") && !dt_open(NULL));
    DTStream *s = dt_open(argv[1]);
    check(s && !dt_open(argv[1]));
    silent(s);
    const uint8_t text[] = "Test";
    check(!dt_start(s, 1, 9, 180, 0, text, 4));
    check(!dt_start(s, 1, 0, 601, 0, text, 4));
    check(!dt_start(s, 1, 0, 180, 501, text, 4));
    check(!dt_start(s, 1, 0, 180, 0, text, 5)); // Embedded NUL.
    check(!dt_start(s, 1, 0, 180, 0, text, DT_TEXT + 1));
    const char *phrase = "Hello from the phone.";
    uint32_t id = 0;
    for (unsigned voice = 0; voice < 9; ++voice)
        render(s, ++id, voice, 180, 0, phrase);
    render(s, ++id, 0, 180, 0, "Hello [:nb] literal text."); // Must stay Paul.
    size_t slow = render(s, ++id, 0, 120, 130, phrase);
    check(render(s, ++id, 0, 360, 130, phrase) < slow);
    const uint8_t long_text[] = "Old speech that must stop immediately. This keeps the ring filled.";
    for (int test = 0; test < 13; ++test) {
        check(dt_start(s, ++id, 1, 120, 0, long_text, sizeof(long_text) - 1));
        const struct timespec delay = { .tv_nsec = test * 500000 };
        nanosleep(&delay, NULL);
        if (test % 2) check(dt_stop(s, id));
        render(s, ++id, 2, 300, 0, "Next line.");
    }
    for (int test = 0; test < 5; ++test) {
        ++id;
        check(dt_start(s, id, 1, 120, 0, long_text, sizeof(long_text) - 1));
        DTProgress p = poll_stream(s, id, DT_CAPACITY);
        check(p.available == DT_CAPACITY && !p.done);
        check(!dt_start(s, id, 1, 100, 0, long_text, sizeof(long_text) - 1));
        check(!dt_stop(s, id - 1));
        double start = ms();
        check(dt_stop(s, id));
        printf("Full ring stop %.1f ms\n", ms() - start);
        check(!dt_progress(s, id, &p));
        silent(s);
        render(s, ++id, 2, 180, 0, phrase);
    }
    dt_close(s);
    s = dt_open(argv[1]);
    check(s && dt_start(s, 1, 0, 120, 0, long_text, sizeof(long_text) - 1));
    check(poll_stream(s, 1, DT_CAPACITY).available == DT_CAPACITY);
    dt_close(s);
    return 0;
}
