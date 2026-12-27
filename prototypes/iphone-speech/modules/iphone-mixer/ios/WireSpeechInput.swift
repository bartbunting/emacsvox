// Copyright (C) 2026 Bart Bunting
// SPDX-License-Identifier: GPL-2.0-or-later
import Foundation

// One write can end with an empty PCM buffer, a delegate reply, or both.
// The same synthesizer can already be reading the next word when a late
// reply arrives. Match the utterance and close each input only once.
final class WireSpeechInput: NSObject {
  enum End: String { case emptyBuffer, didFinish, didCancel, invalidBuffer }
  struct Progress {
    var lastFrames: Int?
    var end: End?
    var otherUtterances = 0
  }
  private let utterance: AnyObject, done: (End) -> Void
  private let lock = NSLock()
  private var publishing = 0, state = Progress()

  init(_ utterance: AnyObject, done: @escaping (End) -> Void) {
    self.utterance = utterance
    self.done = done
  }

  var progress: Progress { lock.withLock { state } }

  func buffer(frames: Int, publish: () -> Void) {
    guard frames != 0 else { finish(.emptyBuffer, for: utterance); return }
    let accepted = lock.withLock {
      guard state.end == nil else { return false }
      state.lastFrames = frames
      publishing += 1
      return true
    }
    guard accepted else { return }
    // A producer can wait for playback capacity. Keep the main queue free
    // to deliver Stop and playback callbacks while it publishes the PCM.
    publish()
    let pending = lock.withLock {
      publishing -= 1
      return publishing == 0 ? state.end : nil
    }
    if let pending { done(pending) }
  }

  func finish(_ reason: End, for utterance: AnyObject) {
    let ready = lock.withLock {
      guard state.end == nil else { return false }
      guard utterance === self.utterance else {
        state.otherUtterances += 1
        return false
      }
      state.end = reason
      return publishing == 0
    }
    if ready { done(reason) }
  }
}

#if canImport(AVFoundation)
import AVFoundation

extension WireSpeechInput: AVSpeechSynthesizerDelegate {
  func collect(_ publish: @escaping (AVAudioPCMBuffer) -> Void) -> AVSpeechSynthesizer.BufferCallback {
    { [weak self] buffer in
      guard let self else { return }
      guard let pcm = buffer as? AVAudioPCMBuffer else {
        self.finish(.invalidBuffer, for: self.utterance)
        return
      }
      self.buffer(frames: Int(pcm.frameLength)) { publish(pcm) }
    }
  }

  func speechSynthesizer(_ synthesizer: AVSpeechSynthesizer, didFinish utterance: AVSpeechUtterance) {
    finish(.didFinish, for: utterance)
  }

  func speechSynthesizer(_ synthesizer: AVSpeechSynthesizer, didCancel utterance: AVSpeechUtterance) {
    finish(.didCancel, for: utterance)
  }
}
#endif
