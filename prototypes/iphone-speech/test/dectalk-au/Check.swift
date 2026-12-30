// Copyright (C) 2026 Emacsvox contributors
// SPDX-License-Identifier: GPL-2.0-or-later
// Stand in for Apple's transport. Both ends still use the real native libraries.
import Foundation

private final class LocalUnit: SpeechUnit {
  let stream: OpaquePointer
  var nextError: String?
  var starts = 0
  var stops = 0
  var pid = ProcessInfo.processInfo.processIdentifier

  init() { stream = dt_open("/dtalk_us.dic")! }
  deinit { dt_close(stream) }

  func send(_ message: [AnyHashable: Any]) throws -> [AnyHashable: Any] {
    let id = message["id"] as! UInt32
    var reply: [AnyHashable: Any] = ["id": NSNumber(value: id)]
    switch message["command"] as! String {
    case "identify":
      precondition(message["text"] == nil)
      reply["pid"] = NSNumber(value: pid)
    case "start":
      starts += 1
      let data = message["text"] as! Data
      let ok = data.withUnsafeBytes {
        dt_start(stream, id, UInt32(message["voice"] as! Int), UInt32(message["rate"] as! Int),
                 UInt32(message["pitch"] as! Int), $0.bindMemory(to: UInt8.self).baseAddress,
                 UInt32(data.count))
      }
      precondition(ok)
    case "stop":
      stops += 1
      precondition(dt_stop(stream, id))
    case "status":
      if let nextError {
        self.nextError = nil
        return ["error": nextError]
      }
      var p = DTProgress()
      precondition(dt_progress(stream, id, &p) && !p.failed)
      reply["ready"] = NSNumber(value: p.available)
      // Always force a final empty pull, even if the producer finished early.
      reply["done"] = NSNumber(value: p.done && p.available == 0)
      reply["marker"] = NSNumber(value: p.marker)
    default: fatalError("Unknown command")
    }
    return reply
  }

  func render(_ frames: Int) throws -> [Float] {
    var samples = [Float](repeating: 0, count: frames)
    precondition(dt_render(stream, &samples, UInt32(frames)) == frames)
    return samples
  }
}

private actor Gate {
  private var pending: CheckedContinuation<Void, Never>?
  func wait() async { await withCheckedContinuation { pending = $0 } }
  func isWaiting() -> Bool { pending != nil }
  func resume() { pending!.resume() }
}

@main
enum Check {
  static func main() async throws {
    let unit = LocalUnit(), gate = Gate()
    let source = SpeechSource { await gate.wait(); return unit }
    let first = SpeechRequest(text: "Old speech. Stop while this is playing.", voice: 0, rate: 120, pitch: 0)
    let next = SpeechRequest(text: "New speech.", voice: 2, rate: 240, pitch: 100)
    for invalid in ["", "[]\n", "a\u{0}b", "é", String(repeating: "a", count: 513)] {
      let bad = SpeechRequest(text: invalid, voice: 0, rate: 180, pitch: 0)
      precondition((try? bad.literal()) == nil)
    }

    let pending = Task { try await source.start(first, id: 1) }
    while !(await gate.isWaiting()) { await Task.yield() }
    try await source.stop(1)
    await gate.resume()
    do { try await pending.value; fatalError("Started after Stop") } catch is CancellationError {}
    precondition(unit.starts == 0)

    let sameProcess = SpeechSource { unit }
    do { try await sameProcess.start(first, id: 1); fatalError("Accepted an in-process unit") }
    catch is ProbeError { precondition(unit.starts == 0) }
    unit.pid += 1 // Simulate the extension process for the remaining transport checks.
    try await source.start(first, id: 2)
    try await source.start(next, id: 3)
    let stopped = try await source.stop(2)
    precondition(!stopped && unit.stops == 1)
    do { _ = try await source.next(2); fatalError("Read an expired stream") } catch is CancellationError {}
    var frames = 0
    var peak: Float = 0
    while true {
      guard let block = try await source.next(3) else {
        try await Task.sleep(nanoseconds: 1_000_000)
        continue
      }
      frames += block.stereo.count / 2
      peak = max(peak, block.stereo.map(abs).max() ?? 0)
      if block.end {
        precondition(frames > 0 && peak > 0.01 && peak.isFinite && unit.stops == 2)
        precondition(block.marker! * 4 < frames)
        break
      }
    }

    unit.nextError = "Simulated extension failure"
    try await source.start(first, id: 4)
    do { _ = try await source.next(4); fatalError("Ignored extension failure") }
    catch let error as ProbeError { precondition(error.errorDescription == "Simulated extension failure") }
    precondition(unit.stops == 3)
    print("Swift host passed cancellation during load, replacement, late Stop, \(frames) stereo frames and failure handling.")
  }
}
