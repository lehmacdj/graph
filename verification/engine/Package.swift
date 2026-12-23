// swift-tools-version: 6.2

import PackageDescription

let package = Package(
    name: "EngineRuns",
    platforms: [.macOS(.v26)],
    products: [.library(name: "Seeded", type: .dynamic, targets: ["Seeded"])],
    dependencies: [.package(path: "../../Nodal/GraphKit")],
    targets: [
        // Replacing functions of the system takes a dynamic library that is
        // loaded first, so the program starts itself again with it.
        .target(
            name: "Seeded", path: "seeded", linkerSettings: [.linkedFramework("Security")]),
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
