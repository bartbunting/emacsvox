// Copyright (C) 2026 Emacsvox contributors
// SPDX-License-Identifier: GPL-2.0-or-later
import AudioToolbox
import AVFoundation

final class PhoneUnit: SpeechUnit {
  private let unit: AUAudioUnit
  private let channel: AUMessageChannel
  private let pull: AURenderBlock
  private let buffer: AVAudioPCMBuffer
  private var timestamp = AudioTimeStamp()

  static func connect() async throws -> SpeechUnit {
    let component = AudioComponentDescription(componentType: kAudioUnitType_Generator,
      componentSubType: 0x44746b70, componentManufacturer: 0x456d7678, // Dtkp, Emvx
      componentFlags: 0, componentFlagsMask: 0)
    let unit = try await AUAudioUnit.instantiate(with: component, options: .loadOutOfProcess)
    return try PhoneUnit(unit)
  }

  private init(_ unit: AUAudioUnit) throws {
    guard unit.outputBusses.count == 1 else {
      throw ProbeError("Expected one DECtalk audio output.")
    }
    let format = unit.outputBusses[0].format
    guard format.sampleRate == 11025, format.channelCount == 1, format.commonFormat == .pcmFormatFloat32,
          let buffer = AVAudioPCMBuffer(pcmFormat: format, frameCapacity: 512) else {
      throw ProbeError("Expected mono DECtalk audio at 11025 hertz.")
    }
    unit.maximumFramesToRender = 512
    try unit.allocateRenderResources()
    self.unit = unit
    self.buffer = buffer
    channel = unit.messageChannel(for: "org.emacsvox.dectalk.probe")
    pull = unit.renderBlock
    timestamp.mFlags = .sampleTimeValid
  }

  deinit { unit.deallocateRenderResources() }

  func send(_ message: [AnyHashable: Any]) throws -> [AnyHashable: Any] {
    guard let reply = channel.callAudioUnit?(message) else {
      throw ProbeError("DECtalk did not answer the Audio Unit message.")
    }
    return reply
  }

  func render(_ frames: Int) throws -> [Float] {
    var flags = AudioUnitRenderActionFlags()
    buffer.frameLength = AVAudioFrameCount(frames)
    let list = buffer.mutableAudioBufferList
    let code = pull(&flags, &timestamp, buffer.frameLength, 0, list, nil)
    guard code == noErr, !flags.contains(.unitRenderAction_OutputIsSilence),
          list.pointee.mBuffers.mDataByteSize == frames * MemoryLayout<Float>.size,
          let samples = list.pointee.mBuffers.mData?.assumingMemoryBound(to: Float.self) else {
      throw ProbeError("DECtalk render failed with status \(code).")
    }
    timestamp.mSampleTime += Double(frames)
    return Array(UnsafeBufferPointer(start: samples, count: frames))
  }
}
