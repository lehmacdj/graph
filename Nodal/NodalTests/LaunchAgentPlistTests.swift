//
//  LaunchAgentPlistTests.swift
//  NodalTests
//
//  Created by Devin Lehmacher on 10/21/26.
//

import Foundation
import SyncService
import Testing

private final class InTestBundle {}

/// The Mac Catalyst build embeds `Nodal/LaunchAgents/io.github.lehmacdj.graph-syncd.plist` for
/// `SMAppService`; it must be what `graph-syncd print-plist` prints: `BundleProgram` is the
/// executable of `graph-syncd.app`, which the app embeds at `Contents/Helpers/graph-syncd.app`.
///
/// The test bundle has a copy of that file, made by the build: Xcode Cloud runs tests without the source
/// code.
@Test func embeddedLaunchAgentPlistMatchesTheService() throws {
    let url = try #require(
        Bundle(for: InTestBundle.self).url(forResource: LaunchAgent.plistName, withExtension: nil))
    let embedded = try PropertyListSerialization.propertyList(from: Data(contentsOf: url), format: nil)
    let expected = try PropertyListSerialization.propertyList(
        from: LaunchAgent.plist(),
        format: nil
    )
    #expect((embedded as? NSDictionary) == (expected as? NSDictionary))
    #expect(
        (embedded as? NSDictionary)?["BundleProgram"] as? String
            == "Contents/Helpers/graph-syncd.app/Contents/MacOS/graph-syncd"
    )
}
