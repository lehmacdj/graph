import Foundation
import GraphStore
import GraphSync

/// The `graph-syncd` program, which `ge sync` runs
/// (docs/storage-sync/commands-and-configuration.md, `ge sync`).
public enum GraphSyncd {
    /// Runs a command line (`argv`, the program name first) and returns the
    /// exit status.
    /// - Parameter conditions: see `ServiceContext`.
    public static func main(
        _ argv: [String], conditions: (@Sendable () -> AsyncStream<DeviceConditions>)? = nil
    ) async -> Int32 {
        let name = Invocation.programName(argv0: argv.first)
        do {
            let invocation = try Invocation.parse(Array(argv.dropFirst()), programName: name)
            var context = ServiceContext(for: invocation)
            context.conditions = conditions
            return await execute(invocation.command, context)
        } catch {
            FileHandle.standardError.write(Data("\(name): \(error.description)\n".utf8))
            return error.exitStatus
        }
    }

    /// Runs a parsed command, and reports its error.
    public static func execute(
        _ command: Invocation.Command, _ context: ServiceContext
    ) async -> Int32 {
        var context = context
        context.configuration.onWait = { [output = context.output] in
            output("Waiting until another ge sync command has changed the configuration…")
        }
        do {
            return try await SyncCommands(context: context).execute(command)
        } catch {
            context.errorOutput("\(context.programName): \(describe(error))")
            return (error as? ServiceError)?.exitStatus ?? 1
        }
    }
}
