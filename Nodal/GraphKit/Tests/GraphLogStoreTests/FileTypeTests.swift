import Foundation
import Testing
@testable import GraphLogStore

/// The table of types that the programs know, `shared/file-types.json`.
@Suite struct FileTypeTests {
    @Test func hasEveryTypeOnce() {
        #expect(Set(FileType.all.map(\.mime)).count == FileType.all.count)
    }

    @Test func hasNamesInLowercase() throws {
        for type in FileType.all {
            #expect(type.mime.description.wholeMatch(of: #/[a-z]+\/[a-z0-9.+\-]+/#) != nil)
            #expect(Set(type.extensions).count == type.extensions.count)
            for name in type.extensions {
                #expect(name.wholeMatch(of: #/[a-z0-9]{1,20}/#) != nil, "\(name)")
            }
        }
    }

    @Test func leadsToTypesOfTheTableWithoutACycle() throws {
        // each round takes away the types that lead only to ones taken before
        var known: Set<MediaType> = []
        var left = FileType.all
        while !left.isEmpty {
            let next = left.filter { known.isSuperset(of: $0.kindOf) }
            try #require(!next.isEmpty, "a cycle or an unknown type in \(left.map(\.mime))")
            known.formUnion(next.map(\.mime))
            left.removeAll { known.contains($0.mime) }
        }
    }

    @Test func hasTheTypesThatTheRulesName() {
        for name in ["plain", "noeol", "markdown", "uri-list"] {
            #expect(FileType.byMediaType[MediaType("text", name)] != nil)
        }
        #expect(FileType.byMediaType[MediaType("application", "octet-stream")] == nil)
    }
}
