// Copyright (C) 2026 Emacsvox contributors
// SPDX-License-Identifier: GPL-2.0-or-later
import AVFoundation
import SwiftUI

@MainActor
private final class Probe: ObservableObject {
  @Published var status = "Ready."
  @Published var first = ""
  @Published var stopped = ""
  @Published var marker = ""
  @Published var busy = false
  private var source = SpeechSource(open: PhoneUnit.connect)
  private var engine: AVAudioEngine?
  private let player = AVAudioPlayerNode()
  private let format = AVAudioFormat(standardFormatWithSampleRate: 44100, channels: 2)!
  private var task: Task<Void, Never>?
  private var serial: UInt32 = 0
  private var queued = 0
  private var progress = 0.0
  private var now: Double { ProcessInfo.processInfo.systemUptime }

  private func elapsed(_ start: Double) -> Int { Int(((now - start) * 1000).rounded()) }

  // Only a deliberate speech request may activate audio. Leave VoiceOver mixed in.
  private func enqueue(_ stereo: [Float], id: UInt32) throws {
    if engine == nil {
      let engine = AVAudioEngine()
      engine.attach(player)
      engine.connect(player, to: engine.mainMixerNode, format: format)
      self.engine = engine
    }
    guard let engine else { throw ProbeError("Audio output unavailable.") }
    if !engine.isRunning {
      let session = AVAudioSession.sharedInstance()
      try session.setCategory(.playback, mode: .default, options: .mixWithOthers)
      try session.setActive(true)
      try engine.start()
    }
    let frames = AVAudioFrameCount(stereo.count / 2)
    guard let buffer = AVAudioPCMBuffer(pcmFormat: format, frameCapacity: frames),
          let planes = buffer.floatChannelData else { throw ProbeError("Cannot allocate playback audio.") }
    buffer.frameLength = frames
    for i in 0..<Int(frames) {
      planes[0][i] = stereo[2 * i]
      planes[1][i] = stereo[2 * i + 1]
    }
    queued += 1
    player.scheduleBuffer(buffer, completionCallbackType: .dataPlayedBack) { [weak self] _ in
      Task { @MainActor in
        guard let self, self.serial == id else { return }
        self.queued -= 1
        self.progress = self.now
      }
    }
    if !player.isPlaying { player.play() }
  }

  private func releaseAudio() {
    guard let engine else { return }
    player.stop()
    engine.stop()
    try? AVAudioSession.sharedInstance().setActive(false, options: .notifyOthersOnDeactivation)
  }

  // Stop local playback before any extension call. Completions for discarded
  // buffers cannot reduce the new request's queue count.
  private func interrupt() -> UInt32? {
    let previous = busy ? serial : nil
    serial += 1
    task?.cancel()
    if engine != nil { player.stop() }
    queued = 0
    busy = true
    progress = now
    let id = serial
    Task { [weak self] in
      while let self, self.serial == id && self.busy {
        if self.now - self.progress > 5 {
          self.fail("No progress for five seconds. Playback stopped.")
          return
        }
        try? await Task.sleep(nanoseconds: 250_000_000)
      }
    }
    return previous
  }

  private func fail(_ reason: String) {
    let old = source, id = serial
    serial += 1
    task?.cancel()
    releaseAudio()
    busy = false
    status = reason
    UIAccessibility.post(notification: .announcement, argument: reason)
    source = SpeechSource(open: PhoneUnit.connect)
    Task { _ = try? await old.stop(id) }
  }

  func stop() {
    guard busy else { return }
    let start = now
    let previous = interrupt()!
    let id = serial
    let local = elapsed(start)
    status = "Playback stopped. Waiting for DECtalk."
    releaseAudio()
    task = Task {
      do {
        let sent = try await source.stop(previous)
        guard serial == id else { return }
        stopped = stopReport(start, local, sent)
        busy = false
        status = "Stopped."
      } catch {
        if serial == id { fail(error.localizedDescription) }
      }
    }
  }

  private func stopReport(_ start: Double, _ local: Int, _ sent: Bool) -> String {
    let remote = sent ? "DECtalk acknowledged after \(elapsed(start)) milliseconds."
                      : "No synthesis was active."
    return "Local stop returned after \(local) milliseconds. \(remote)"
  }

  func speak(_ request: SpeechRequest, replace: Bool = false) {
    let start = now
    let previous = interrupt()
    let id = serial
    let local = elapsed(start)
    first = ""
    marker = ""
    if previous == nil { stopped = "" }
    status = "Starting DECtalk."
    task = Task {
      do {
        if let previous {
          let sent = try await source.stop(previous)
          try Task.checkCancellation()
          stopped = stopReport(start, local, sent)
        }
        try await source.start(request, id: id)
        var end = false
        while !end || queued > 0 {
          try Task.checkCancellation()
          if !end && queued < 3, let block = try await source.next(id) {
            try Task.checkCancellation()
            end = block.end
            if !block.stereo.isEmpty {
              let mixed = elapsed(start)
              try enqueue(block.stereo, id: id)
              progress = now
              if first.isEmpty {
                first = "First mix after \(mixed) milliseconds. Queued after \(elapsed(start)) milliseconds."
                status = "Playing through Omnivox."
                if replace {
                  Task {
                    try await Task.sleep(nanoseconds: 250_000_000)
                    guard serial == id && busy else { return }
                    speak(SpeechRequest(text: "New speech. Huge Harry.", voice: 2, rate: 180, pitch: 0))
                  }
                }
              }
            }
            if end, let frame = block.marker {
              marker = "First word boundary at \(Int(frame) * 1000 / 11025) milliseconds."
            }
          } else {
            try await Task.sleep(nanoseconds: 3_000_000)
          }
        }
        releaseAudio()
        busy = false
        status = "Finished."
      } catch {
        if serial == id { fail(error.localizedDescription) }
      }
    }
  }
}

@main
struct DECtalkProbe: App {
  @Environment(\.scenePhase) private var scene
  @StateObject private var probe = Probe()
  @State private var text = "Hello from DECtalk on the iPhone."
  @State private var voice = 0
  @State private var rate = 180
  @State private var pitch = 120
  @State private var customPitch = false
  private let names = ["Perfect Paul", "Beautiful Betty", "Huge Harry", "Frail Frank", "Kit the Kid",
                       "Rough Rita", "Uppity Ursula", "Doctor Dennis", "Whispering Wendy"]

  var body: some Scene {
    WindowGroup {
      NavigationStack {
        Form {
          Section("Speech") {
            TextField("Text to speak", text: $text, axis: .vertical)
              .autocorrectionDisabled()
              .accessibilityHint("Use up to 512 plain English ASCII characters.")
            Picker("Voice", selection: $voice) {
              ForEach(names.indices, id: \.self) { Text(names[$0]).tag($0) }
            }
            Stepper("\(rate) words per minute", value: $rate, in: 75...600, step: 15)
            Toggle("Set pitch", isOn: $customPitch)
              .accessibilityHint("Leave off for the selected voice’s normal pitch.")
            if customPitch {
              Stepper("Pitch \(pitch) hertz", value: $pitch, in: 50...500, step: 10)
            }
          }
          Section {
            Button("Speak") {
              probe.speak(SpeechRequest(text: text, voice: voice, rate: rate, pitch: customPitch ? pitch : 0))
            }.accessibilityHint("Replaces any speech that is playing.")
            Button("Stop") { probe.stop() }.disabled(!probe.busy)
            Button("Test interruption") {
              probe.speak(SpeechRequest(text: "This long sentence from Paul should stop very early.",
                                        voice: 0, rate: 120, pitch: 0), replace: true)
            }.accessibilityHint("Starts Paul and switches to Huge Harry after a quarter of a second.")
          }
          Section("Results") {
            Text(probe.status)
            if !probe.stopped.isEmpty { Text(probe.stopped) }
            if !probe.first.isEmpty { Text(probe.first) }
            if !probe.marker.isEmpty { Text(probe.marker) }
          }
        }.navigationTitle("DECtalk probe")
      }
      .onChange(of: scene) { if $0 == .background { probe.stop() } }
      .onReceive(NotificationCenter.default.publisher(for: AVAudioSession.interruptionNotification)) {
        if ($0.userInfo?[AVAudioSessionInterruptionTypeKey] as? UInt) == AVAudioSession.InterruptionType.began.rawValue {
          probe.stop()
        }
      }
    }
  }
}
