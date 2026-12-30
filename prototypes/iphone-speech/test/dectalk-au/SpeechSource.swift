// Copyright (C) 2026 Emacsvox contributors
// SPDX-License-Identifier: GPL-2.0-or-later
import Foundation
import OmnivoxMobile

struct ProbeError: LocalizedError {
  let errorDescription: String?
  init(_ message: String) { errorDescription = message }
}

protocol SpeechUnit: AnyObject {
  func send(_ message: [AnyHashable: Any]) throws -> [AnyHashable: Any]
  func render(_ frames: Int) throws -> [Float]
}

struct SpeechRequest {
  let text: String
  let voice, rate, pitch: Int

  func literal() throws -> Data {
    let bytes = text.utf8
    guard bytes.count <= 512,
          bytes.allSatisfy({ (32...126).contains($0) || [9, 10, 13].contains($0) }),
          bytes.contains(where: { $0 > 32 && $0 != 91 && $0 != 93 }) else {
      throw ProbeError("Enter up to 512 characters of plain English ASCII text.")
    }
    return Data(bytes)
  }
}

struct SpeechBlock {
  let stereo: [Float]
  let end: Bool
  let marker: UInt32?
}

private final class Mixer {
  private let mix = ov_ios_mix_new()
  private let token = ov_ios_token_new()
  private var input = 0, output = 0

  init() throws {
    guard mix != nil, token != nil, ov_ios_mix_begin_voice(mix, 1, "both", "") else {
      throw ProbeError("Could not start the Omnivox mixer.")
    }
  }

  deinit {
    if let token { ov_ios_token_free(token) }
    if let mix { ov_ios_mix_free(mix) }
  }

  func convert(_ samples: [Float], end: Bool) throws -> [Float] {
    let pcm = samples.withUnsafeBufferPointer {
      ov_ios_mix_speech(mix, $0.baseAddress, $0.count, 11025, 1, end, token)
    }
    guard let pcm else { throw ProbeError("Omnivox could not mix the speech.") }
    defer { ov_ios_pcm_free(pcm) }
    input += samples.count
    let frames = ov_ios_frames(pcm)
    output += frames
    if end && (input == 0 || output != input * 4) {
      throw ProbeError("The speech ended with an incomplete audio buffer.")
    }
    if frames == 0 { return [] } // The converter needs another block.
    guard let data = ov_ios_samples(pcm) else { throw ProbeError("Missing mixer samples.") }
    return Array(UnsafeBufferPointer(start: data, count: 2 * frames))
  }
}

// Calls into the extension are synchronous. Keep them and the mixer off the UI
// and device render threads. Share one pending load when Speak is tapped twice.
actor SpeechSource {
  private let open: () async throws -> SpeechUnit
  private var loading: Task<SpeechUnit, Error>?
  private var unit: SpeechUnit?
  private var mixer: Mixer?
  private var latest: UInt32 = 0
  private var waiting: UInt32?

  init(open: @escaping () async throws -> SpeechUnit) { self.open = open }

  private func command(_ operation: String, _ id: UInt32,
                       _ values: [AnyHashable: Any] = [:]) throws -> [AnyHashable: Any] {
    var message = values
    message["command"] = operation
    message["id"] = id
    guard let result = try unit?.send(message) else { throw ProbeError("Audio Unit unavailable.") }
    if let message = result["error"] as? String { throw ProbeError(message) }
    guard result["id"] as? UInt32 == id else { throw ProbeError("Unexpected Audio Unit reply.") }
    return result
  }

  private func reset() {
    if mixer != nil { _ = try? command("stop", latest) }
    mixer = nil
    unit = nil
    loading = nil
  }

  func start(_ request: SpeechRequest, id: UInt32) async throws {
    let text = try request.literal()
    guard id > latest, !Task.isCancelled else { throw CancellationError() }
    if mixer != nil { try stop(latest) }
    latest = id
    waiting = id
    defer { if waiting == id { waiting = nil } }
    do {
      if unit == nil {
        let pending = loading ?? Task { try await open() }
        loading = pending
        let connected = try await pending.value
        guard waiting == id, !Task.isCancelled else { throw CancellationError() }
        unit = connected
        loading = nil
        // iOS lacks AUAudioUnit.isLoadedInProcess. Check before sending text.
        let identity = try command("identify", id)
        guard let pid = identity["pid"] as? Int32, pid > 0,
              pid != ProcessInfo.processInfo.processIdentifier else {
          throw ProbeError("Expected DECtalk in a separate process.")
        }
      }
      let next = try Mixer()
      _ = try command("start", id, ["voice": request.voice, "rate": request.rate,
                                     "pitch": request.pitch, "text": text])
      mixer = next
    } catch {
      if id == latest && !(error is CancellationError) { reset() }
      throw error
    }
  }

  // A delayed Stop can only release its own generation.
  @discardableResult
  func stop(_ id: UInt32) throws -> Bool {
    guard id >= latest else { return false }
    let previous = latest
    latest = id
    waiting = nil
    guard mixer != nil else { return false }
    mixer = nil
    do {
      _ = try command("stop", previous)
      return true
    } catch {
      unit = nil
      throw error
    }
  }

  func next(_ id: UInt32) throws -> SpeechBlock? {
    guard id == latest, let unit, let mixer, !Task.isCancelled else { throw CancellationError() }
    do {
      let status = try command("status", id)
      guard let ready = status["ready"] as? UInt32, ready <= 4096,
            let done = status["done"] as? Bool, let marker = status["marker"] as? UInt32
      else { throw ProbeError("Invalid speech progress from the Audio Unit.") }
      if ready == 0 && !done { return nil }

      // Pull only the frames the producer has published. Padding a temporary
      // underrun with silence would move all subsequent word boundaries.
      let count = min(512, Int(ready))
      let mono = count > 0 ? try unit.render(count) : []
      guard mono.count == count else { throw ProbeError("Short Audio Unit render.") }
      let end = done && count == Int(ready)
      let samples = try mixer.convert(mono, end: end)
      if end { try stop(id) }
      return SpeechBlock(stereo: samples, end: end, marker: marker == .max ? nil : marker)
    } catch {
      reset()
      throw error
    }
  }
}
