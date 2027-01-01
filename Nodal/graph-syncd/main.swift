import AppIntents // else Xcode warns that it finds none in this target
import Darwin
import GraphSync
import SyncService

// The macOS sync service (docs/storage-sync/processes-on-one-device.md).
// Everything but the entry point is in GraphKit's SyncService module.
#if SWIFT_PACKAGE
// The program for the end-to-end tests, which must not depend on the machine.
exit(await GraphSyncd.main(CommandLine.arguments))
#else
exit(await GraphSyncd.main(CommandLine.arguments, conditions: DeviceConditions.changes))
#endif
