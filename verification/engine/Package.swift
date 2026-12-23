// swift-tools-version: 6.2

import PackageDescription

let package = Package(
    name: "EngineRuns",
    platforms: [.macOS(.v26)],
    dependencies: [.package(path: "../../Nodal/GraphKit")],
    targets: [
        .executableTarget(
            name: "EngineRuns",
            dependencies: [
                .product(name: "GraphLogStore", package: "GraphKit"),
                .product(name: "GraphStore", package: "GraphKit"),
                .product(name: "GraphSync", package: "GraphKit"),
            ],
            path: "swift")
    ],
    // One world at a time, whose parts call each other in turn.
    swiftLanguageModes: [.v5]
)
