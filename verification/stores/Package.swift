// swift-tools-version: 6.2

import PackageDescription

let package = Package(
    name: "StoreDriver",
    platforms: [.macOS(.v26)],
    dependencies: [.package(path: "../../Nodal/GraphKit")],
    targets: [
        .executableTarget(
            name: "StoreDriver",
            dependencies: [.product(name: "GraphLogStore", package: "GraphKit")],
            path: "swift")
    ],
    swiftLanguageModes: [.v6]
)
