import Darwin
import SyncService

// The macOS sync service (docs/storage-sync.md, Processes on one device).
// Everything but the entry point is in GraphKit's SyncService module.
exit(await GraphSyncd.main(Array(CommandLine.arguments.dropFirst())))
