import Foundation
import GraphStore

/// The service's launchd agent, which the Mac Catalyst build of Nodal embeds
/// and registers (docs/storage-sync-next/processes-on-one-device.md, The macOS service).
public enum LaunchAgent {
    public static let label = "io.github.lehmacdj.graph-syncd"
    public static let plistName = "\(label).plist"

    /// Where the app embeds the service's bundle, relative to the app's
    /// bundle.
    public static let embeddedBundle = "Contents/Helpers/graph-syncd.app"
    /// The executable launchd runs, relative to the app's bundle.
    public static let embeddedProgram = "\(embeddedBundle)/Contents/MacOS/graph-syncd"

    /// Whether the copy of the app in `bundle` may turn the service on or off
    /// and change `ProgramLink`. macOS has one registration for all copies of
    /// the app, so any other copy, such as one that Xcode started, would take
    /// the service away from the installed one.
    public static func isOwned(byAppAt bundle: URL) -> Bool {
        bundle.standardizedFileURL.path == "/Applications/Nodal.app"
    }

    /// The agent's property list, for a plist embedded in
    /// `Contents/Library/LaunchAgents` and registered with
    /// `SMAppService.agent(plistName:)`: `BundleProgram` is relative to the
    /// app bundle. launchd starts the service again after any end, since it
    /// ends by itself only in a crash, and with 0 only when a signal asks it to:
    /// whoever wants it off takes it from launchd, and any other signal would
    /// leave the Mac without sync until the next login. `arguments` come
    /// before `run`, e.g. `--config <path>`.
    public static func plist(
        bundleProgram: String = embeddedProgram, arguments: [String] = []
    ) throws -> Data {
        let plist: [String: Any] = [
            "Label": label,
            "RunAtLoad": true,
            "KeepAlive": true,
            "BundleProgram": bundleProgram,
            "ProgramArguments": [(bundleProgram as NSString).lastPathComponent] + arguments
                + ["run"],
        ]
        return try PropertyListSerialization.data(
            fromPropertyList: plist, format: .xml, options: 0)
    }

    /// Whether launchd has the agent loaded in the user's GUI domain.
    public static func isLoaded(launchctl: any Launchctl, userID: uid_t = getuid()) throws -> Bool {
        let arguments = ["print", "gui/\(userID)/\(label)"]
        let (status, output) = try launchctl.run(arguments)
        if status == 0 { return true }
        if status == notLoadedStatus { return false }
        throw ServiceError.launchctl(arguments: arguments, status: status, output: output)
    }

    /// `launchctl print` exits with this when the service is not loaded.
    static let notLoadedStatus: Int32 = 113
}

/// Runs `launchctl`; tests substitute a fake.
public protocol Launchctl: Sendable {
    /// Runs `launchctl <arguments>`, returning its exit status and combined
    /// output.
    func run(_ arguments: [String]) throws -> (status: Int32, output: String)
}

#if os(macOS)
public struct SystemLaunchctl: Launchctl {
    public init() {}

    public func run(_ arguments: [String]) throws -> (status: Int32, output: String) {
        let process = Process()
        process.executableURL = URL(filePath: "/bin/launchctl")
        process.arguments = arguments
        let pipe = Pipe()
        process.standardOutput = pipe
        process.standardError = pipe
        try process.run()
        let output = pipe.fileHandleForReading.readDataToEndOfFile()
        process.waitUntilExit()
        return (process.terminationStatus, String(decoding: output, as: UTF8.self))
    }
}
#endif

/// The symbolic link `program` next to the configuration
/// (`~/Library/Application Support/graph-syncd/program`), which the app
/// points at its embedded `graph-syncd` and `ge sync` runs.
public enum ProgramLink {
    /// The link beside a configuration file.
    public static func url(besideConfiguration configURL: URL) -> URL {
        configURL.deletingLastPathComponent().appending(path: "program")
    }

    public static var defaultURL: URL {
        url(besideConfiguration: ConfigurationFile.defaultURL)
    }

    /// The link's target; nil if there is no link.
    public static func target(_ link: URL) -> String? {
        try? FileManager.default.destinationOfSymbolicLink(atPath: link.path)
    }

    /// Points the link at `executable`, replacing an earlier link.
    public static func point(_ link: URL, at executable: URL) throws {
        if target(link) == executable.path { return }
        let manager = FileManager.default
        let temporary = link.deletingLastPathComponent()
            .appending(path: ".program-\(UUID().uuidString)")
        do {
            try manager.createDirectory(
                at: link.deletingLastPathComponent(), withIntermediateDirectories: true)
            try manager.createSymbolicLink(
                atPath: temporary.path, withDestinationPath: executable.path)
            // rename(2) replaces the link atomically.
            guard rename(temporary.path, link.path) == 0 else {
                let code = errno
                try? manager.removeItem(at: temporary)
                throw ServiceError.programLink(
                    path: link.path, reason: systemReason(code))
            }
        } catch let error as ServiceError {
            throw error
        } catch {
            throw ServiceError.programLink(path: link.path, reason: describe(error))
        }
    }

    /// Removes the link if it points into `bundle`; another program's link
    /// stays.
    public static func remove(_ link: URL, ifInside bundle: URL) throws {
        guard let target = target(link) else { return }
        let prefix = bundle.standardizedFileURL.path(percentEncoded: false)
        let inside = prefix.hasSuffix("/") ? prefix : prefix + "/"
        guard target.hasPrefix(inside) else { return }
        do {
            try FileManager.default.removeItem(at: link)
        } catch {
            throw ServiceError.programLink(path: link.path, reason: describe(error))
        }
    }
}
