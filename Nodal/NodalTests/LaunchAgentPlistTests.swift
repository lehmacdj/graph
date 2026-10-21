//
//  LaunchAgentPlistTests.swift
//  NodalTests
//
//  Created by Devin Lehmacher on 10/21/26.
//

import Foundation
import SyncService
import Testing

/// The Mac Catalyst build embeds `Nodal/LaunchAgents/io.github.lehmacdj.graph-syncd.plist` for
/// `SMAppService`; it must be what `graph-syncd print-plist --bundle-program
/// Contents/MacOS/graph-syncd` prints.
@Test func embeddedLaunchAgentPlistMatchesTheService() throws {
    let url = URL(filePath: #filePath)
        .deletingLastPathComponent()
        .appending(path: "../Nodal/LaunchAgents/\(LaunchAgent.plistName)")
    let embedded = try PropertyListSerialization.propertyList(from: Data(contentsOf: url), format: nil)
    let expected = try PropertyListSerialization.propertyList(
        from: LaunchAgent.plist(program: .bundleProgram("Contents/MacOS/graph-syncd")),
        format: nil
    )
    #expect((embedded as? NSDictionary) == (expected as? NSDictionary))
}
