// swift-tools-version: 6.2

import PackageDescription

/// x86 SIMD back ends of BLAKE3 are not vendored; only the portable and NEON
/// implementations are.
let blake3Defines: [CSetting] = [
    .define("BLAKE3_NO_SSE2"),
    .define("BLAKE3_NO_SSE41"),
    .define("BLAKE3_NO_AVX2"),
    .define("BLAKE3_NO_AVX512"),
]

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
            name: "CBLAKE3",
            exclude: [
                // Compiled through blake3_neon_aarch64.c, only on AArch64.
                "blake3_neon.c",
                "LICENSE_A2",
                "LICENSE_A2LLVM",
                "LICENSE_CC0",
                "VENDORED.md",
            ],
            cSettings: blake3Defines
        ),
        .target(
            name: "GraphStore",
            dependencies: ["CBLAKE3"]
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
            dependencies: ["GraphStore"]
        ),
        .target(
            name: "SyncService",
            dependencies: ["GraphStore", "GraphSync"]
        ),
        .testTarget(
            name: "GraphStoreTests",
            dependencies: ["GraphStore"],
            resources: [.copy("Resources")]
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
            dependencies: ["GraphSync", "GraphStore"],
            resources: [.copy("Resources")]
        ),
        .testTarget(
            name: "SyncServiceTests",
            dependencies: ["SyncService", "GraphSync", "GraphStore"]
        ),
    ],
    swiftLanguageModes: [.v6]
)
