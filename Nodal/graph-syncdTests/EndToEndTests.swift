import Foundation
import Testing

/// Locates this test bundle, next to which Xcode builds `graph-syncd`.
private final class BundleMarker {}

/// Runs the built `graph-syncd` and returns its exit status and error output.
private func graphSyncd(_ arguments: [String]) throws -> (status: Int32, errors: String) {
    let process = Process()
    process.executableURL = Bundle(for: BundleMarker.self).bundleURL.deletingLastPathComponent()
        .appending(path: "graph-syncd.app/Contents/MacOS/graph-syncd")
    process.arguments = arguments
    let pipe = Pipe()
    process.standardError = pipe
    process.standardInput = FileHandle.nullDevice
    try process.run()
    let errors = pipe.fileHandleForReading.readDataToEndOfFile()
    process.waitUntilExit()
    return (process.terminationStatus, String(decoding: errors, as: UTF8.self))
}

/// The service is a stub until the new sync engine is built. Launchd restarts it only after a
/// failure, so `run` succeeds.
@Test func theStubSyncsNothing() throws {
    let run = try graphSyncd(["run"])
    #expect(run.status == 0)
    #expect(run.errors.contains("(sync-not-available)"))
    #expect(try graphSyncd(["add", "g"]).status == 1)
}
