import Darwin
import SyncService

// The macOS sync service, a stub until the new sync engine is built. Everything
// but the entry point is in GraphKit's SyncService module.
exit(GraphSyncd.main(CommandLine.arguments))
