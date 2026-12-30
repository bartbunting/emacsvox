// Copyright (C) 2026 Emacsvox contributors
// SPDX-License-Identifier: GPL-2.0-or-later
#define _POSIX_C_SOURCE 200809L
#include "Stream.h"
#include <pthread.h>
#include <stdatomic.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <time.h>
#include "ttsapi.h"

_Static_assert(sizeof(LONG) == sizeof(void *) && sizeof(DWORD) == 4, "DECtalk ABI");
_Static_assert(ATOMIC_INT_LOCK_FREE == 2 && ATOMIC_BOOL_LOCK_FREE == 2, "render atomics");

enum { RECORDS = 128, SLOTS = 4 };
struct DTStream {
    LPTTS_HANDLE_T engine;
    struct {
        TTS_BUFFER_T buffer;
        int16_t samples[DT_BLOCK];
        TTS_PHONEME_T sounds[RECORDS];
        TTS_INDEX_T marks[RECORDS];
    } slots[SLOTS];
    bool opened, running;
    uint32_t id;
    pthread_t worker;
    char command[DT_TEXT + 80];
    SPEAKER_T speaker;
    float audio[DT_CAPACITY];
    atomic_uint produced, consumed, marker;
    atomic_bool stopped, done, failed, reading, recycling;
};

// The native instance value truncates pointers to 32 bits. Never pass it an address.
static _Atomic(DTStream *) owner;
static const struct { char code; SPEAKER_T speaker; } voices[] = {
    {'p', PAUL}, {'b', BETTY}, {'h', HARRY}, {'f', FRANK}, {'k', KIT},
    {'r', RITA}, {'u', URSULA}, {'d', DENNIS}, {'w', WENDY},
};

static void pause_worker(void) {
    const struct timespec delay = { .tv_nsec = 1000000 };
    nanosleep(&delay, NULL);
}

// DECtalk serializes its buffer callbacks. Only its producer may wait for room.
// Stop releases this wait before asking DECtalk to reset.
static void capture(LONG unused, LONG address, DWORD instance, UINT message) {
    (void)unused;
    (void)instance;
    DTStream *s = atomic_load(&owner);
    if (!s || message != TTS_MSG_BUFFER || !s->recycling) return;
    TTS_BUFFER_T *b = (TTS_BUFFER_T *)address;
    unsigned slot = 0;
    while (slot < SLOTS && b != &s->slots[slot].buffer) ++slot;
    if (slot == SLOTS || b->dwBufferLength > sizeof(s->slots[slot].samples) ||
        b->dwBufferLength % 2 || b->dwNumberOfIndexMarks > RECORDS ||
        b->dwNumberOfPhonemeChanges > RECORDS) {
        s->failed = true;
        return;
    }
    uint32_t n = b->dwBufferLength / 2, start = s->produced;
    while (!s->stopped && !s->failed && start - s->consumed + n > DT_CAPACITY)
        pause_worker();
    if (!s->stopped && !s->failed) {
        for (unsigned i = 0; i < b->dwNumberOfIndexMarks; ++i) {
            TTS_INDEX_T mark = s->slots[slot].marks[i];
            if (mark.dwIndexValue == 42) s->marker = mark.dwIndexSampleNumber;
        }
        for (uint32_t i = 0; i < n; ++i)
            s->audio[(start + i) % DT_CAPACITY] = s->slots[slot].samples[i] / 32768.0f;
        s->produced = start + n;
    }
    b->dwBufferLength = b->dwNumberOfIndexMarks = b->dwNumberOfPhonemeChanges = 0;
    if (s->recycling && TextToSpeechAddBuffer(s->engine, b)) s->failed = true;
}

DTStream *dt_open(const char *path) {
    // Startup copies the name into a 500-byte array before reading the file.
    struct stat file;
    if (!path || path[0] != '/' || strlen(path) >= 500 || stat(path, &file) ||
        !S_ISREG(file.st_mode) || !file.st_size) return NULL;
    DTStream *s = calloc(1, sizeof(*s)), *empty = NULL;
    if (!s || !atomic_compare_exchange_strong(&owner, &empty, s)) {
        free(s);
        return NULL;
    }
    s->stopped = true;
    if (TextToSpeechStartupExFonix(&s->engine, WAVE_MAPPER, DO_NOT_USE_AUDIO_DEVICE,
                                   capture, 0, (char *)path) ||
        TextToSpeechOpenInMemory(s->engine, WAVE_FORMAT_1M16)) goto fail;
    s->opened = s->recycling = true;
    for (unsigned i = 0; i < SLOTS; ++i) {
        s->slots[i].buffer = (TTS_BUFFER_T){
            .lpData = (char *)s->slots[i].samples,
            .dwMaximumBufferLength = sizeof(s->slots[i].samples),
            .lpIndexArray = s->slots[i].marks, .dwMaximumNumberOfIndexMarks = RECORDS,
            .lpPhonemeArray = s->slots[i].sounds, .dwMaximumNumberOfPhonemeChanges = RECORDS,
        };
        if (TextToSpeechAddBuffer(s->engine, &s->slots[i].buffer)) goto fail;
    }
    return s;
fail:
    dt_close(s);
    return NULL;
}

static void *synthesize(void *opaque) {
    DTStream *s = opaque;
    SPEAKER_T actual;
    if (!s->stopped && (TextToSpeechSpeak(s->engine, s->command, TTS_FORCE) ||
                        TextToSpeechSync(s->engine) ||
                        TextToSpeechGetSpeaker(s->engine, &actual) ||
                        actual != s->speaker || !s->produced)) s->failed = true;
    s->done = true;
    return NULL;
}

bool dt_stop(DTStream *s, uint32_t id) {
    if (!s->running || s->id != id) return false;
    s->stopped = true;
    bool reset = s->done || !TextToSpeechReset(s->engine, 0);
    pthread_join(s->worker, NULL);
    s->running = false;
    return reset;
}

void dt_close(DTStream *s) {
    if (!s) return;
    dt_stop(s, s->id);
    s->recycling = false;
    if (s->opened) TextToSpeechCloseInMemory(s->engine);
    if (s->engine) TextToSpeechShutdown(s->engine);
    atomic_store(&owner, NULL);
    free(s);
}

bool dt_start(DTStream *s, uint32_t id, uint32_t voice, uint32_t rate,
              uint32_t pitch, const uint8_t *text, uint32_t length) {
    if (id <= s->id || voice >= sizeof(voices) / sizeof(*voices) || rate < 75 || rate > 600 ||
        (pitch && (pitch < 50 || pitch > 500)) || !length || length > DT_TEXT || !text)
        return false;

    // Accept literal ASCII. Only this adapter can issue DECtalk commands.
    char literal[DT_TEXT + 1], parameter[24] = "";
    for (uint32_t i = 0; i < length; ++i) {
        uint8_t c = text[i];
        if (c == '[' || c == ']' || c == '\t' || c == '\n' || c == '\r') c = ' ';
        if (c < 32 || c > 126) return false;
        literal[i] = (char)c;
    }
    literal[length] = 0;
    char *first = literal + strspn(literal, " ");
    if (!*first) return false;
    char *rest = first + strcspn(first, " ");
    if (pitch) snprintf(parameter, sizeof(parameter), " :dv ap %u", pitch);

    if (s->running && !dt_stop(s, s->id)) return false;
    if (TextToSpeechReset(s->engine, 0) || TextToSpeechSetRate(s->engine, rate)) return false;
    while (s->reading) pause_worker();
    snprintf(s->command, sizeof(s->command), "[:n%c%s] %.*s%s%s", voices[voice].code,
             parameter, (int)(rest - first), first,
             rest[strspn(rest, " ")] ? " [:index mark 42]" : "", rest);
    s->id = id;
    s->speaker = voices[voice].speaker;
    s->marker = UINT32_MAX;
    s->produced = s->consumed = 0;
    s->done = s->failed = false;
    s->stopped = false;
    s->running = pthread_create(&s->worker, NULL, synthesize, s) == 0;
    if (!s->running) s->stopped = true;
    return s->running;
}

bool dt_progress(DTStream *s, uint32_t id, DTProgress *p) {
    if (!s->running || s->id != id) return false;
    p->done = s->done;
    p->failed = s->failed;
    uint32_t consumed = s->consumed;
    p->available = s->produced - consumed;
    p->marker = s->marker;
    return true;
}

uint32_t dt_render(DTStream *s, float *out, uint32_t frames) {
    memset(out, 0, frames * sizeof(float));
    if (atomic_exchange(&s->reading, true)) return 0;
    uint32_t n = 0;
    if (!s->stopped && !s->failed) {
        uint32_t start = s->consumed, ready = s->produced - start;
        n = frames < ready ? frames : ready;
        for (uint32_t i = 0; i < n; ++i) out[i] = s->audio[(start + i) % DT_CAPACITY];
        s->consumed = start + n;
    }
    s->reading = false;
    return n;
}
