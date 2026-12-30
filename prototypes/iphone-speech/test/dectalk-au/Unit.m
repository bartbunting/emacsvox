// Copyright (C) 2026 Emacsvox contributors
// SPDX-License-Identifier: GPL-2.0-or-later
@import AVFoundation;
@import AudioToolbox;
#include "Stream.h"

// The host may retain the channel after releasing the unit. The render block
// also retains this object, so neither path can access a freed stream.
@interface DTChannel : NSObject <AUMessageChannel> {
@public
    DTStream *stream;
    float scratch[DT_BLOCK];
@private
    uint32_t current;
    BOOL enabled;
}
- (void)setEnabled:(BOOL)value;
@end

static BOOL number(id value, uint32_t *out) {
    if (![value isKindOfClass:NSNumber.class]) return NO;
    double n = [value doubleValue];
    if (!(n >= 0 && n <= UINT32_MAX) || (uint32_t)n != n) return NO;
    *out = (uint32_t)n;
    return YES;
}

@implementation DTChannel
- (void)dealloc {
    dt_close(stream);
}

- (void)setEnabled:(BOOL)value {
    @synchronized (self) {
        enabled = value;
        if (!value && current) {
            dt_stop(stream, current);
            current = 0;
        }
    }
}

- (NSDictionary *)callAudioUnit:(NSDictionary *)message {
    @synchronized (self) {
        uint32_t request, voice, rate, pitch;
        if (!enabled || ![message isKindOfClass:NSDictionary.class] ||
            !number(message[@"id"], &request) || !request)
            return @{@"error": @"No active unit or invalid request."};

        id command = message[@"command"];
        if ([@"identify" isEqual:command]) {
            return @{@"id": @(request), @"pid": @(NSProcessInfo.processInfo.processIdentifier)};
        } else if ([@"start" isEqual:command]) {
            NSData *text = message[@"text"];
            if (![text isKindOfClass:NSData.class] || text.length > DT_TEXT ||
                !number(message[@"voice"], &voice) || !number(message[@"rate"], &rate) ||
                !number(message[@"pitch"], &pitch) ||
                !dt_start(stream, request, voice, rate, pitch, text.bytes, (uint32_t)text.length))
                return @{@"error": @"DECtalk could not start this request."};
            current = request;
        } else if ([@"stop" isEqual:command] && dt_stop(stream, request)) {
            current = 0;
        } else if ([@"status" isEqual:command]) {
            DTProgress p;
            if (!dt_progress(stream, request, &p) || p.failed)
                return @{@"error": @"DECtalk synthesis failed or was cancelled."};
            return @{@"id": @(request), @"ready": @(p.available),
                     @"done": @(p.done), @"marker": @(p.marker)};
        } else {
            return @{@"error": @"Unknown command or expired request."};
        }
        return @{@"id": @(request)};
    }
}
@end

@interface DTUnit : AUAudioUnit {
    AUAudioUnitBusArray *inputs;
    AUAudioUnitBusArray *outputs;
    DTChannel *channel;
}
@end

@implementation DTUnit
- (instancetype)initWithComponentDescription:(AudioComponentDescription)description
                                      options:(AudioComponentInstantiationOptions)options
                                        error:(NSError **)error {
    self = [super initWithComponentDescription:description options:options error:error];
    if (!self) return nil;

    AVAudioFormat *format = [[AVAudioFormat alloc] initStandardFormatWithSampleRate:DT_RATE
                                                                           channels:1];
    AUAudioUnitBus *output = [[AUAudioUnitBus alloc] initWithFormat:format error:error];
    if (!output) return nil;
    inputs = [[AUAudioUnitBusArray alloc] initWithAudioUnit:self
        busType:AUAudioUnitBusTypeInput busses:@[]];
    outputs = [[AUAudioUnitBusArray alloc] initWithAudioUnit:self
        busType:AUAudioUnitBusTypeOutput busses:@[output]];
    self.maximumFramesToRender = DT_BLOCK;
    channel = [DTChannel new];
    NSBundle *bundle = [NSBundle bundleForClass:DTUnit.class];
    NSString *path = [bundle pathForResource:@"dtalk_us" ofType:@"dic"];
    channel->stream = dt_open(path.fileSystemRepresentation);
    if (!channel->stream) {
        if (error) *error = [NSError errorWithDomain:NSOSStatusErrorDomain
            code:kAudioUnitErr_FailedInitialization
            userInfo:@{NSLocalizedDescriptionKey: @"DECtalk needs its dictionary and a free instance."}];
        return nil;
    }
    return self;
}

- (AUAudioUnitBusArray *)inputBusses { return inputs; }
- (AUAudioUnitBusArray *)outputBusses { return outputs; }

- (id<AUMessageChannel>)messageChannelFor:(NSString *)name {
    if ([name isEqualToString:@"org.emacsvox.dectalk.probe"]) return channel;
    return [super messageChannelFor:name];
}

- (BOOL)allocateRenderResourcesAndReturnError:(NSError **)error {
    AVAudioFormat *format = outputs[0].format;
    if (format.channelCount != 1 || format.sampleRate != DT_RATE ||
        format.commonFormat != AVAudioPCMFormatFloat32 || self.maximumFramesToRender > DT_BLOCK) {
        if (error) *error = [NSError errorWithDomain:NSOSStatusErrorDomain
            code:kAudioUnitErr_FormatNotSupported userInfo:nil];
        return NO;
    }
    if (![super allocateRenderResourcesAndReturnError:error]) return NO;
    [channel setEnabled:YES];
    return YES;
}

- (void)deallocateRenderResources {
    [channel setEnabled:NO];
    [super deallocateRenderResources];
}

- (void)dealloc {
    [channel setEnabled:NO];
}

- (AUInternalRenderBlock)internalRenderBlock {
    DTChannel *source = channel;
    return ^AUAudioUnitStatus(AudioUnitRenderActionFlags *flags, const AudioTimeStamp *timestamp,
                              AUAudioFrameCount count, NSInteger bus, AudioBufferList *data,
                              const AURenderEvent *events, AURenderPullInputBlock pull) {
        if (bus != 0) return kAudioUnitErr_InvalidElement;
        if (count > DT_BLOCK) return kAudioUnitErr_TooManyFramesToProcess;
        if (!data || data->mNumberBuffers != 1 || data->mBuffers[0].mNumberChannels != 1)
            return kAudio_ParamError;
        AudioBuffer *b = &data->mBuffers[0];
        UInt32 bytes = count * sizeof(float);
        if (!b->mData) b->mData = source->scratch;
        else if (b->mDataByteSize < bytes) return kAudio_ParamError;
        b->mDataByteSize = bytes;
        uint32_t rendered = dt_render(source->stream, b->mData, count);
        if (!rendered && flags) *flags |= kAudioUnitRenderAction_OutputIsSilence;
        return noErr;
    };
}
@end

// A headless Audio Unit uses the factory as the extension's principal class.
@interface DTFactory : NSObject <AUAudioUnitFactory>
@end

@implementation DTFactory
- (void)beginRequestWithExtensionContext:(NSExtensionContext *)context {}
- (AUAudioUnit *)createAudioUnitWithComponentDescription:(AudioComponentDescription)desc
                                                  error:(NSError **)error {
    return [[DTUnit alloc] initWithComponentDescription:desc options:0 error:error];
}
@end
