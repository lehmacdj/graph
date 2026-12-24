import Foundation
import GraphStore

/// What a device's status in the bucket says
/// (docs/storage-sync-next/devices-and-the-directory.md, The status object).
public struct DeviceStatus: Sendable, Equatable {
    public static let formatVersion: UInt64 = 1

    /// When a device was retired, and by which device.
    public struct Retirement: Sendable, Hashable {
        /// Milliseconds since the epoch.
        public var wall: Int64
        public var by: DeviceID

        public init(wall: Int64, by: DeviceID) {
            self.wall = wall
            self.by = by
        }
    }

    public var graph: GraphID
    public var device: DeviceID
    /// How many positions of the device's log are announced.
    public var count: UInt64
    /// The changes from which every change leads back, through what each names
    /// as its previous one, that the device holds and the bucket has.
    public var lastIDs: Set<ChangeID>
    public var name: String
    /// The program and system that wrote it, only to be shown.
    public var program: String
    public var retired: Retirement?
    /// Elements that this version doesn't know. A device that rewrites
    /// another one's status keeps them.
    public var laterElements: [CBOR]

    public init(
        graph: GraphID, device: DeviceID, count: UInt64, lastIDs: Set<ChangeID>,
        name: String, program: String, retired: Retirement? = nil, laterElements: [CBOR] = []
    ) {
        self.graph = graph
        self.device = device
        self.count = count
        self.lastIDs = lastIDs
        self.name = name
        self.program = program
        self.retired = retired
        self.laterElements = laterElements
    }

    static let longestName = 255

    /// A device's name as it may be written, since readers refuse some: without U+0000,
    /// and cut after a whole character to so many bytes of UTF-8.
    static func name(from name: String) -> String {
        var result = ""
        for character in String(String.UnicodeScalarView(name.unicodeScalars.filter { $0 != "\0" })) {
            if result.utf8.count + character.utf8.count > longestName { break }
            result.append(character)
        }
        return result
    }

    public func encoded() -> Data {
        CBOR.array([
            .unsigned(Self.formatVersion), .bytes(graph.bytes), .bytes(device.bytes),
            .unsigned(count), .array(lastIDs.sorted().map { .bytes($0.bytes) }), .text(name),
            .text(program),
            retired.map { .array([.integer($0.wall), .bytes($0.by.bytes)]) } ?? .null,
        ] + laterElements).encoded()
    }

    /// Reads the content of the status that is stored under `device`'s name.
    public static func read(
        _ content: Data, graph: GraphID, device: DeviceID
    ) -> RecordContent<DeviceStatus> {
        RecordContent.read(content, formatVersion) { items throws(InvalidRecord) in
            guard items.count >= 8 else { throw InvalidRecord("It has too few elements") }
            guard items[1].bytesValue == graph.bytes else {
                throw InvalidRecord("It belongs to another graph")
            }
            guard items[2].bytesValue == device.bytes else {
                throw InvalidRecord("It belongs to another device")
            }
            guard let count = items[3].naturalValue else {
                throw InvalidRecord("Its number of positions is malformed")
            }
            let lastIDs: [ChangeID] = try readIDs(items[4], "ids of its last changes")
            guard let name = items[5].textValue, let program = items[6].textValue,
                !name.utf8.contains(0), !program.utf8.contains(0)
            else { throw InvalidRecord("Its device name or program isn't a text") }
            var retired: Retirement?
            if !items[7].isNull {
                guard let pair = items[7].arrayValue, pair.count == 2,
                    let wall = pair[0].int64Value,
                    let by = pair[1].bytesValue.flatMap(DeviceID.init(bytes:))
                else { throw InvalidRecord("Its retirement is malformed") }
                retired = Retirement(wall: wall, by: by)
            }
            return DeviceStatus(
                graph: graph, device: device, count: count, lastIDs: Set(lastIDs), name: name,
                program: program, retired: retired, laterElements: Array(items.dropFirst(8)))
        }
    }
}

/// The list of the device ids that ever wrote to the bucket
/// (docs/storage-sync-next/devices-and-the-directory.md, The directory).
public struct DeviceDirectory: Sendable, Equatable {
    public static let formatVersion: UInt64 = 1

    public var graph: GraphID
    public var devices: Set<DeviceID>
    /// Elements that this version doesn't know, which every rewrite keeps.
    public var laterElements: [CBOR]

    public init(graph: GraphID, devices: Set<DeviceID>, laterElements: [CBOR] = []) {
        self.graph = graph
        self.devices = devices
        self.laterElements = laterElements
    }

    public func encoded() -> Data {
        CBOR.array([
            .unsigned(Self.formatVersion), .bytes(graph.bytes),
            .array(devices.sorted().map { .bytes($0.bytes) }),
        ] + laterElements).encoded()
    }

    public static func read(
        _ content: Data, graph: GraphID
    ) -> RecordContent<DeviceDirectory> {
        RecordContent.read(content, formatVersion) { items throws(InvalidRecord) in
            guard items.count >= 3 else { throw InvalidRecord("It has too few elements") }
            guard items[1].bytesValue == graph.bytes else {
                throw InvalidRecord("It belongs to another graph")
            }
            let devices: [DeviceID] = try readIDs(items[2], "devices")
            return DeviceDirectory(
                graph: graph, devices: Set(devices), laterElements: Array(items.dropFirst(3)))
        }
    }
}

/// What the content of a status or of the directory turned out to be.
public enum RecordContent<Record: Sendable & Equatable>: Sendable, Equatable {
    case valid(Record)
    /// A newer program wrote it: an upgrade is needed, and it must not be
    /// overwritten.
    case newerVersion(UInt64)
    case junk(reason: String)

    fileprivate static func read(
        _ content: Data, _ knownVersion: UInt64,
        _ body: ([CBOR]) throws(InvalidRecord) -> Record
    ) -> RecordContent {
        // The version comes first, since a newer one may hold what this
        // decoder refuses.
        let start = [UInt8](content.prefix(18))
        var position = 0
        guard let (major, count) = try? CBOR.decodeHead(in: start, at: &position),
            major == 4, count >= 1,
            let (type, version) = try? CBOR.decodeHead(in: start, at: &position), type == 0
        else { return .junk(reason: "It has no format version") }
        guard version == knownVersion else { return .newerVersion(version) }
        do throws(CBORDecodingError) {
            let items = try CBOR.decode(content).arrayValue ?? []
            do throws(InvalidRecord) {
                return .valid(try body(items))
            } catch {
                return .junk(reason: error.reason)
            }
        } catch {
            return .junk(reason: "It is malformed: \(error)")
        }
    }
}

/// Reads a list of ids, which must be in order, each once.
private func readIDs<ID: FixedBytesIdentifier>(
    _ item: CBOR, _ what: String
) throws(InvalidRecord) -> [ID] {
    guard let entries = item.arrayValue else { throw InvalidRecord("It has no list of \(what)") }
    var ids: [ID] = []
    for entry in entries {
        guard let id = entry.bytesValue.flatMap(ID.init(bytes:)) else {
            throw InvalidRecord("Its list of \(what) has something else in it")
        }
        if let last = ids.last, last >= id {
            throw InvalidRecord("Its list of \(what) isn't sorted")
        }
        ids.append(id)
    }
    return ids
}

private struct InvalidRecord: Error {
    let reason: String
    init(_ reason: String) { self.reason = reason }
}
