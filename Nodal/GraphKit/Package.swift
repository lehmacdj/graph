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
            // A link to the definitions that every implementation shares.
            resources: [.embedInCode("Shared/system-nodes.json")]
        ),
        .target(
            name: "GraphSync",
            dependencies: ["GraphLogStore", "GraphLog", "GraphEncryption", "GraphStore"]
        ),
        .target(
            name: "SyncService",
            dependencies: ["GraphSync", "GraphLogStore", "GraphEncryption", "GraphStore"]
        ),
        .testTarget(
            name: "GraphStoreTests",
            dependencies: ["GraphStore"]
        ),
        .testTarget(
            name: "GraphEncryptionTests",
            // GraphLog only for reading the segments in the vectors.
            dependencies: ["GraphEncryption", "GraphLog", "GraphStore"]
        ),
        .testTarget(
            name: "GraphLogTests",
            dependencies: ["GraphLog", "GraphEncryption", "GraphStore"]
        ),
        .testTarget(
            name: "GraphLogStoreTests",
            dependencies: ["GraphLogStore", "GraphLog", "GraphEncryption", "GraphStore"]
        ),
        .testTarget(
            name: "GraphSyncTests",
            dependencies: [
                "GraphSync", "GraphLogStore", "GraphLog", "GraphEncryption", "GraphStore",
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
    ],
    swiftLanguageModes: [.v6]
)
