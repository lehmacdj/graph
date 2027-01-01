import AppIntents // else Xcode warns that it finds none in this target
import Darwin
import SyncService

// The macOS sync service (docs/storage-sync-next/processes-on-one-device.md).
// Everything but the entry point is in GraphKit's SyncService module.
#if SWIFT_PACKAGE
// The program for the end-to-end tests, which must not depend on how the machine is connected.
exit(await GraphSyncd.main(CommandLine.arguments))
#else
exit(await GraphSyncd.main(CommandLine.arguments, connections: Connection.changes))
#endif
