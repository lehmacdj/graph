import AppIntents // else Xcode warns that it finds none in this target
import Darwin
import SyncService

// The macOS sync service (docs/storage-sync-next/processes-on-one-device.md).
// Everything but the entry point is in GraphKit's SyncService module.
exit(await GraphSyncd.main(CommandLine.arguments))
