// Copyright (C) 2026 Emacsvox contributors
// SPDX-License-Identifier: GPL-2.0-or-later
#pragma once

#include <stdbool.h>
#include <stdint.h>

// The DECtalk headers define their own BOOL. Only Stream.c includes them.
enum { DT_RATE = 11025, DT_BLOCK = 512, DT_CAPACITY = 4096, DT_TEXT = 512 };
typedef struct DTStream DTStream;
typedef struct {
    uint32_t available;
    uint32_t marker;  // Native frame at the first word boundary, or UINT32_MAX.
    bool done;
    bool failed;
} DTProgress;

// One owner per extension process. Serialize all calls except dt_render.
// Request numbers increase for the lifetime of the instance.
DTStream *dt_open(const char *dictionary);
void dt_close(DTStream *stream);
bool dt_start(DTStream *stream, uint32_t id, uint32_t voice, uint32_t rate,
              uint32_t pitch, const uint8_t *text, uint32_t length);
bool dt_progress(DTStream *stream, uint32_t id, DTProgress *progress);
bool dt_stop(DTStream *stream, uint32_t id);

// One render consumer. Never block, allocate or call the synthesizer here.
// Output is mono float PCM. Any unfilled frames are silent.
uint32_t dt_render(DTStream *stream, float *output, uint32_t frames);
