// swift-tools-version: 6.2

import PackageDescription

let package = Package(
    name: "GraphKit",
    platforms: [.iOS(.v26), .macOS(.v26)],
    products: [
        .library(name: "GraphStore", targets: ["GraphStore"]),
        .library(name: "GraphLogStore", targets: ["GraphLogStore", "GraphLog"]),
        .library(name: "GraphSync", targets: ["GraphSync"]),
        .library(name: "SyncService", targets: ["SyncService"]),
    ],
    targets: [
        // A link to our copy of SQLite, which every implementation compiles. No options that
        // change what is built: it is as it is released (shared/sqlite/README.md). Its source is
        // never patched, so nobody can fix what the compiler warns of in it. Only the warnings
        // that it gives are off, since `everything` would let errors pass too.
        .target(
            name: "CSQLite",
            exclude: ["README.md", "SHA3-256"],
            publicHeadersPath: ".",
            cSettings: [
                .disableWarning("shorten-64-to-32"),
                .disableWarning("ambiguous-macro"),
                .disableWarning("#warnings"),  // for iOS, without gethostuuid()
            ]
        ),
        .target(
            name: "GraphStore",
            dependencies: ["CSQLite"]
        ),
        .target(
            name: "GraphEncryption",
            dependencies: ["GraphStore"]
        ),
        .target(
            name: "GraphLog",
            dependencies: ["GraphEncryption", "GraphStore"]
        ),
        .target(
            name: "GraphLogStore",
            dependencies: ["GraphLog", "GraphEncryption", "GraphStore"],
            // Links to the definitions that every implementation shares.
            resources: [
                .embedInCode("Shared/file-types.json"), .embedInCode("Shared/system-nodes.json"),
            ]
        ),
        .target(
            name: "GraphSync",
            dependencies: ["GraphLogStore", "GraphLog", "GraphEncryption", "GraphStore"]
        ),
        .target(
            name: "SyncService",
            dependencies: ["GraphSync", "GraphLogStore", "GraphEncryption", "GraphStore"]
        ),
        // The service as a plain program, for the end-to-end tests. Xcode builds the app.
        .executableTarget(
            name: "graph-syncd-for-tests",
            dependencies: ["SyncService"]
        ),
        // Run by hand (cli/docs/Testing.md, Speed). Not in a product, so the app never has it.
        .executableTarget(
            name: "sync-bench",
            dependencies: [
                "GraphSync", "GraphLogStore", "GraphLog", "GraphEncryption", "GraphStore",
            ]
        ),
        // What several test targets need to read the shared vectors.
        .target(
            name: "VectorBytes",
            dependencies: ["GraphEncryption", "GraphStore"],
            path: "Tests/VectorBytes"
        ),
        .target(
            name: "ObjectStoreTesting",
            dependencies: ["GraphSync"],
            path: "Tests/ObjectStoreTesting"
        ),
        // For tests that use many databases at once.
        .target(
            name: "SQLiteWithoutTotals",
            dependencies: ["CSQLite"],
            path: "Tests/SQLiteWithoutTotals"
        ),
        .testTarget(
            name: "GraphStoreTests",
            dependencies: ["GraphStore"]
        ),
        .testTarget(
            name: "GraphEncryptionTests",
            // GraphLog only for reading the segments in the vectors.
            dependencies: ["GraphEncryption", "GraphLog", "GraphStore", "VectorBytes"]
        ),
        .testTarget(
            name: "GraphLogTests",
            dependencies: ["GraphLog", "GraphEncryption", "GraphStore", "VectorBytes"]
        ),
        .testTarget(
            name: "GraphLogStoreTests",
            dependencies: [
                "GraphLogStore", "GraphLog", "GraphEncryption", "GraphStore", "SQLiteWithoutTotals",
            ]
        ),
        .testTarget(
            name: "GraphSyncTests",
            dependencies: [
                "GraphSync", "GraphLogStore", "GraphLog", "GraphEncryption", "GraphStore",
                "ObjectStoreTesting", "SQLiteWithoutTotals", "VectorBytes", "CSQLite",
            ],
            resources: [.copy("Resources")]
        ),
        .testTarget(
            name: "SyncServiceTests",
            dependencies: [
                "SyncService", "GraphSync", "GraphLogStore", "GraphLog", "GraphEncryption",
                "GraphStore", "ObjectStoreTesting", "SQLiteWithoutTotals", "CSQLite",
            ]
        ),
        .testTarget(
            name: "EndToEndTests",
            dependencies: [
                "graph-syncd-for-tests", "GraphLogStore", "GraphLog", "GraphEncryption",
                "GraphStore", "CSQLite",
            ]
        ),
    ],
    swiftLanguageModes: [.v6]
)
