import Foundation

/// The service's launchd agent (docs/storage-sync.md, Installing the
/// service).
public enum LaunchAgent {
    public static let label = "io.github.lehmacdj.graph-syncd"
    public static let plistName = "\(label).plist"

    /// `~/Library/LaunchAgents`.
    public static var userAgentsDirectory: URL {
        URL.libraryDirectory.appending(path: "LaunchAgents")
    }

    /// How launchd finds the executable.
    public enum Program: Sendable, Equatable {
        /// An absolute path (the standalone install).
        case path(String)
        /// A path relative to the enclosing app bundle, for a plist embedded
        /// in `Contents/Library/LaunchAgents` and registered with
        /// `SMAppService.agent(plistName:)`, e.g. `Contents/MacOS/graph-syncd`.
        case bundleProgram(String)
    }

    /// The agent's property list: run at login, and restarted if it exits
    /// unsuccessfully (a crash), not after a clean exit. `arguments` come
    /// before `run`, e.g. `--config <path>`.
    public static func plist(program: Program, arguments: [String] = []) throws -> Data {
        var plist: [String: Any] = [
            "Label": label,
            "RunAtLoad": true,
            "KeepAlive": ["SuccessfulExit": false],
        ]
        switch program {
        case .path(let path):
            plist["ProgramArguments"] = [path] + arguments + ["run"]
        case .bundleProgram(let path):
            plist["BundleProgram"] = path
            plist["ProgramArguments"] = [(path as NSString).lastPathComponent] + arguments
                + ["run"]
        }
        return try PropertyListSerialization.data(
            fromPropertyList: plist, format: .xml, options: 0)
    }
}

/// Runs `launchctl`; tests substitute a recorder.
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

/// Installing, uninstalling and restarting the agent in the user's GUI
/// domain. With no `launchctl` only the plist is written or removed.
public struct LaunchAgentInstaller: Sendable {
    public var agentsDirectory: URL
    public var launchctl: (any Launchctl)?
    public var userID: uid_t

    public init(agentsDirectory: URL, launchctl: (any Launchctl)?, userID: uid_t = getuid()) {
        self.agentsDirectory = agentsDirectory
        self.launchctl = launchctl
        self.userID = userID
    }

    public var plistURL: URL { agentsDirectory.appending(path: LaunchAgent.plistName) }
    var domain: String { "gui/\(userID)" }
    var service: String { "\(domain)/\(LaunchAgent.label)" }

    /// `launchctl print` exits with this when the service is not loaded.
    static let notLoadedStatus: Int32 = 113

    /// Writes the plist (replacing an earlier one) and loads it, unloading
    /// an earlier copy first.
    public func install(executable: URL, arguments: [String] = []) throws {
        let data = try LaunchAgent.plist(program: .path(executable.path), arguments: arguments)
        do {
            try FileManager.default.createDirectory(
                at: agentsDirectory, withIntermediateDirectories: true)
            try data.write(to: plistURL, options: .atomic)
        } catch {
            throw ServiceError.launchAgent(path: plistURL.path, reason: describe(error))
        }
        guard let launchctl else { return }
        if try isLoaded() { try check(launchctl, ["bootout", service]) }
        try check(launchctl, ["bootstrap", domain, plistURL.path])
    }

    /// Unloads the agent if it is loaded and removes the plist. Returns
    /// false if there was nothing to remove.
    @discardableResult
    public func uninstall() throws -> Bool {
        var removed = false
        if let launchctl, try isLoaded() {
            try check(launchctl, ["bootout", service])
            removed = true
        }
        do {
            try FileManager.default.removeItem(at: plistURL)
            removed = true
        } catch let error as CocoaError where error.code == .fileNoSuchFile {
        } catch {
            throw ServiceError.launchAgent(path: plistURL.path, reason: describe(error))
        }
        return removed
    }

    /// Restarts the agent so that it reads its configuration again; false
    /// if it is not loaded (nothing to restart).
    @discardableResult
    public func restartIfLoaded() throws -> Bool {
        guard let launchctl, try isLoaded() else { return false }
        try check(launchctl, ["kickstart", "-k", service])
        return true
    }

    public func isLoaded() throws -> Bool {
        guard let launchctl else { return false }
        let (status, output) = try launchctl.run(["print", service])
        if status == 0 { return true }
        if status == Self.notLoadedStatus { return false }
        throw ServiceError.launchctl(arguments: ["print", service], status: status, output: output)
    }

    private func check(_ launchctl: any Launchctl, _ arguments: [String]) throws {
        let (status, output) = try launchctl.run(arguments)
        guard status == 0 else {
            throw ServiceError.launchctl(arguments: arguments, status: status, output: output)
        }
    }
}
