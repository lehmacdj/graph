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
        .target(
            name: "GraphStore"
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
        // What several test targets need to read the shared vectors.
        .target(
            name: "VectorBytes",
            dependencies: ["GraphEncryption", "GraphStore"],
            path: "Tests/VectorBytes"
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
            dependencies: ["GraphLogStore", "GraphLog", "GraphEncryption", "GraphStore"]
        ),
        .testTarget(
            name: "GraphSyncTests",
            dependencies: [
                "GraphSync", "GraphLogStore", "GraphLog", "GraphEncryption", "GraphStore",
                "VectorBytes",
            ],
            resources: [.copy("Resources")]
        ),
        .testTarget(
            name: "SyncServiceTests",
            dependencies: [
                "SyncService", "GraphSync", "GraphLogStore", "GraphLog", "GraphEncryption",
                "GraphStore",
            ]
        ),
        .testTarget(
            name: "EndToEndTests",
            dependencies: [
                "graph-syncd-for-tests", "GraphLogStore", "GraphLog", "GraphEncryption",
                "GraphStore",
            ]
        ),
    ],
    swiftLanguageModes: [.v6]
)
