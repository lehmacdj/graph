import Foundation
import GraphEncryption
import GraphStore
import Testing
@testable import GraphLog

/// What the vectors don't cover.
@Suite struct OperationTests {
    let device = DeviceID(hex: "00112233445566778899aabbccddeeff")!
    let node = NodeID("Ab3dEf6hIj9L")!

    func operation(_ actions: [LogAction]) -> LogOperation {
        LogOperation(
            device: device, previous: ChangeID(hex: device.hex), timestamp: HLC(wall: 1, counter: 0),
            program: "test", zone: 0, actions: actions)
    }

    func tags(_ count: Int) -> [ActionTag] {
        (0..<count).map { n in
            var id = Data(count: 15)
            id.append(UInt8(n))
            return .other(ChangeID(bytes: id)!, UInt64(n * 40))
        }
    }

    /// Every place where an item can cross the end of a small window.
    @Test func windowsGiveTheSameResult() throws {
        let actions: [LogAction] = [
            .addNode(node, created: HLC(wall: -5, counter: 6), fileModified: -7),
            .setData(node, .inline(Data("hello".utf8)), replaces: tags(3)),
            .addEdge(LogEdge(source: .origin, label: node, sink: node)),
            .removeNode(node, removed: [.own(0), .own(1)] + tags(2)),
        ]
        let encoded = try operation(actions).encoded()
        let largest = actions.map { $0.cbor.encoded().count }.max()!
        for itemCap in largest...(encoded.count + 1) {
            var largestRead = 0
            let source = ByteSource(count: encoded.count) { range in
                largestRead = max(largestRead, range.count)
                return encoded.subdata(in: range)
            }
            var seen: [LogAction] = []
            let verdict = try LogOperation.read(source, itemCap: itemCap) { seen.append($1) }
            #expect(verdict == LogOperation.decode(encoded).verdict)
            #expect(seen == actions)
            #expect(largestRead <= itemCap)
        }
        let tooSmall = try LogOperation.read(ByteSource(encoded), itemCap: largest - 1)
        #expect(tooSmall.id == nil)
    }

    /// Every cut and every changed byte gives a verdict, without a crash.
    @Test func damagedBytes() throws {
        let encoded = try operation([
            .setData(node, .inline(Data("hello".utf8)), replaces: tags(3)),
            .removeNode(node, removed: tags(2)),
        ]).encoded()
        for index in encoded.indices {
            #expect(LogOperation.decode(encoded.prefix(index)).verdict.id == nil)
            for value in [0x00, 0x1b, 0x7f, 0x9b, 0xbb, 0xff] as [UInt8] {
                var changed = encoded
                changed[index] = value
                let (verdict, decoded) = LogOperation.decode(changed)
                // Whatever still decodes has only one encoding.
                if let decoded { #expect(try decoded.encoded() == changed) }
                #expect((decoded == nil) == { if case .valid = verdict { false } else { true } }())
            }
        }
    }

    @Test func listsAreWrittenInOrder() throws {
        let mixed = tags(5).reversed() + tags(3)
        let encoded = try operation([.removeNode(node, removed: mixed)]).encoded()
        #expect(LogOperation.decode(encoded).valid?.actions == [
            .removeNode(node, removed: tags(5))
        ])
    }

    @Test func errorsOfTheSourceAreThrown() {
        struct Unreadable: Error {}
        let source = ByteSource(count: 10) { _ in throw Unreadable() }
        #expect(throws: Unreadable.self) { try LogOperation.read(source) }
    }

    // MARK: Limits

    /// The head of a list grows from its 24th tag on, so a run can fit without it and not with it.
    @Test func dividedRemovalsFitWithTheHeadOfTheirList() {
        let removal = LogAction.removeNode(node, removed: tags(100))
        for itemCap in 500...600 {
            let sizes = removal.divided(itemCap: itemCap).map { $0.cbor.encoded().count }
            #expect(sizes.max()! <= itemCap)
        }
    }

    @Test func longRemovalsAreDivided() throws {
        let edge = LogEdge(source: .origin, label: node, sink: node)
        for removal in [
            LogAction.removeNode(node, removed: tags(100)),
            .removeEdge(edge, removed: tags(100).reversed()),
        ] {
            let itemCap = 500
            let parts = removal.divided(itemCap: itemCap)
            var seen: [ActionTag] = []
            for part in parts {
                #expect(part.cbor.encoded().count <= itemCap)
                switch part {
                case .removeNode(node, let removed), .removeEdge(edge, let removed):
                    #expect(!removed.isEmpty)
                    seen += removed
                default: Issue.record("another action")
                }
            }
            #expect(parts.count > 1)
            #expect(seen == tags(100))
            #expect(removal.divided().count == 1)
        }
        #expect(LogAction.removeNode(node, removed: []).divided() == [
            .removeNode(node, removed: [])
        ])
    }

    @Test func actionsOverTheCapAreRefused() {
        let content = Data(count: ItemReader.itemCap)
        #expect(throws: OperationLimitError.self) {
            try operation([.setData(node, .inline(content), replaces: [])]).encoded()
        }
    }

    // MARK: Ids

    /// Only an unsigned 5 under key 0 has the content count as its hash, in every version.
    @Test(arguments: [1, 2] as [UInt64]) func kindsThatAreNearlySetData(version: UInt64) {
        func change(_ kind: CBOR, _ content: Data) -> Data {
            CBOR.map([
                0: .unsigned(version), 5: .array([.map([0: kind, 4: .bytes(content)])]),
                7: .bytes(Data(count: 8)),
            ]).encoded()
        }
        let content = Data("content".utf8)
        for (kind, isReplaced) in [
            (.unsigned(5), true), (.float16(0x4500), false), (.tagged(1, .unsigned(5)), false),
        ] as [(CBOR, Bool)] {
            var actions = ContentHasher()
            actions.update(CBOR.map([
                0: kind, 4: .bytes(isReplaced ? Data(ContentHash(of: content).bytes) : content),
            ]).encoded())
            let map = CBOR.map([
                0: .unsigned(version), 5: .bytes(actions.hash.bytes), 7: .bytes(Data(count: 8)),
            ]).encoded()
            let id = LogOperation.decode(change(kind, content)).verdict.id
            #expect(id?.bytes == ContentHash(of: map).bytes.prefix(16))
        }
    }

    // MARK: Segments

    @Test func positionsAreCountedFromOne() throws {
        let graph = GraphID(uncheckedBytes: Data(count: 16))
        let device = DeviceID(uncheckedBytes: Data(count: 16))
        for (positions, isValid) in [(0...0, false), (0...1, false), (1...1, true)]
            as [(ClosedRange<UInt64>, Bool)]
        {
            let segment = LogSegment.encode(
                graph: graph, device: device, positions: positions, operations: [])
            let verdict = try LogSegment.read(
                ByteSource(segment), graph: graph, device: device, positions: positions)
            #expect((verdict == .valid) == isValid)
        }
    }

    // MARK: Files

    /// A large segment is read from a file in pieces of at most the item cap.
    @Test func segmentInAFile() throws {
        let vector = try #require(
            OperationVectors.shared.segments.first { $0.name == "large-operation" })
        let url = FileManager.default.temporaryDirectory
            .appending(path: "GraphLogTests-\(UUID().uuidString)")
        try vector.bytes().write(to: url)
        let file = try FileHandle(forReadingFrom: url)
        defer {
            try? file.close()
            try? FileManager.default.removeItem(at: url)
        }
        var largestRead = 0
        let source = ByteSource(count: try #require(vector.length)) { range in
            largestRead = max(largestRead, range.count)
            try file.seek(toOffset: UInt64(range.lowerBound))
            return try file.read(upToCount: range.count) ?? Data()
        }
        let verdict = try LogSegment.read(
            source, graph: OperationVectors.shared.graph.keys.graph,
            device: DeviceID(hex: vector.device)!, positions: vector.first...vector.last)
        #expect(verdict == .valid)
        #expect(largestRead <= ItemReader.itemCap)
    }
}
