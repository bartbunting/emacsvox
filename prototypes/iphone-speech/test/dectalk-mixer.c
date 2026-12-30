// Copyright (C) 2026 Emacsvox contributors
// SPDX-License-Identifier: GPL-2.0-or-later
// Local probe only. One engine, one fixed utterance at a time, no audio device.
#include <math.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <stdatomic.h>
#include <string.h>
#include "OmnivoxMobile.h"
#include "ttsapi.h"

_Static_assert(sizeof(LONG) == sizeof(void *), "callback must carry a pointer");
_Static_assert(sizeof(DWORD) == 4, "DECtalk counter size");

enum { rate = 11025, block = 512, records = 128 };
static struct {
    TTS_BUFFER_T buffer;
    int16_t pcm[block];
    TTS_PHONEME_T phonemes[records];
    TTS_INDEX_T indexes[records];
} slots[4];
static LPTTS_HANDLE_T engine;
static atomic_bool recycling;
static float mono[10 * rate];
static size_t count, marks, position;

#define check(test) do { if (!(test)) { \
    fprintf(stderr, "Failed at line %d, %s\n", __LINE__, #test); exit(1); \
} } while (0)
#define ok(call) check((call) == MMSYSERR_NOERROR)

static void capture(LONG unused, LONG address, DWORD instance, UINT message) {
    (void)unused;
    (void)instance;
    if (message != TTS_MSG_BUFFER || !address || !recycling) return;
    TTS_BUFFER_T *b = (TTS_BUFFER_T *)address;
    check(b == &slots[0].buffer || b == &slots[1].buffer ||
          b == &slots[2].buffer || b == &slots[3].buffer);
    size_t n = b->dwBufferLength / 2;
    check(b->dwBufferLength % 2 == 0 && n <= block && count + n <= 10 * rate);
    check(b->dwNumberOfIndexMarks <= records && b->dwNumberOfPhonemeChanges <= records);
    for (size_t i = 0; i < n; ++i)
        mono[count++] = ((int16_t *)b->lpData)[i] / 32768.0f;
    for (size_t i = 0; i < b->dwNumberOfIndexMarks; ++i) {
        check(b->lpIndexArray[i].dwIndexValue == 42);
        position = b->lpIndexArray[i].dwIndexSampleNumber;
        ++marks;
    }
    b->dwBufferLength = b->dwNumberOfIndexMarks = b->dwNumberOfPhonemeChanges = 0;
    ok(TextToSpeechAddBuffer(engine, b));
}

static void render(char *utterance, SPEAKER_T speaker) {
    ok(TextToSpeechReset(engine, 0));
    count = marks = 0;
    ok(TextToSpeechSetRate(engine, 180));
    ok(TextToSpeechSpeak(engine, utterance, TTS_FORCE));
    ok(TextToSpeechSync(engine));
    SPEAKER_T actual;
    ok(TextToSpeechGetSpeaker(engine, &actual));
    check(actual == speaker);
    check(count > rate / 4 && marks == 1 && position > 0 && position < count);
    OvMix *mix = ov_ios_mix_new();
    OvToken *token = ov_ios_token_new();
    check(mix && token && ov_ios_mix_begin_voice(mix, 1, "both", ""));
    OvPcm *out = ov_ios_mix_speech(mix, mono, count, rate, 1, true, token);
    check(out);
    size_t frames = ov_ios_frames(out);
    const float *samples = ov_ios_samples(out);
    check(frames == 4 * count && samples);
    float peak = 0;
    for (size_t i = 0; i < frames * 2; ++i) {
        check(isfinite(samples[i]));
        peak = fmaxf(peak, fabsf(samples[i]));
    }
    printf("%.5s %zu mono samples, marker at %zu, %zu stereo frames, peak %.3f\n",
           utterance, count, position, frames, peak);
    check(peak > 0.01f);
    ov_ios_pcm_free(out);
    ov_ios_token_free(token);
    ov_ios_mix_free(mix);
}

int main(int argc, char **argv) {
    check(argc == 2 && argv[1][0] == '/' && strlen(argv[1]) < 256);
    ok(TextToSpeechStartupExFonix(&engine, WAVE_MAPPER, DO_NOT_USE_AUDIO_DEVICE,
                                  capture, 0, argv[1]));
    ok(TextToSpeechOpenInMemory(engine, WAVE_FORMAT_1M16));
    recycling = true;
    for (size_t i = 0; i < 4; ++i) {
        slots[i].buffer = (TTS_BUFFER_T){
            .lpData = (char *)slots[i].pcm, .dwMaximumBufferLength = sizeof(slots[i].pcm),
            .lpPhonemeArray = slots[i].phonemes, .dwMaximumNumberOfPhonemeChanges = records,
            .lpIndexArray = slots[i].indexes, .dwMaximumNumberOfIndexMarks = records,
        };
        ok(TextToSpeechAddBuffer(engine, &slots[i].buffer));
    }
    char utterance[] = "[:np] Hello [:index mark 42] from the phone.";
    const struct { char code; SPEAKER_T id; } voices[] = {
        {'p', PAUL}, {'b', BETTY}, {'h', HARRY}, {'f', FRANK}, {'k', KIT},
        {'r', RITA}, {'u', URSULA}, {'d', DENNIS}, {'w', WENDY},
    };
    for (size_t i = 0; i < sizeof(voices) / sizeof(*voices); ++i) {
        utterance[3] = voices[i].code;
        render(utterance, voices[i].id);
    }
    recycling = false;
    ok(TextToSpeechCloseInMemory(engine));
    ok(TextToSpeechShutdown(engine));
}
