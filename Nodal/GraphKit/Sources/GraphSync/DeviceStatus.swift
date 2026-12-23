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
    /// The seq through which the device's operations are announced.
    public var head: UInt64
    /// The last seq of each device that the device has applied, from 1.
    public var vector: [DeviceID: UInt64]
    public var name: String
    /// The program and system that wrote it, only to be shown.
    public var program: String
    public var retired: Retirement?
    /// Elements that this version doesn't know. A device that rewrites
    /// another one's status keeps them.
    public var laterElements: [CBOR]

    public init(
        graph: GraphID, device: DeviceID, head: UInt64, vector: [DeviceID: UInt64],
        name: String, program: String, retired: Retirement? = nil, laterElements: [CBOR] = []
    ) {
        self.graph = graph
        self.device = device
        self.head = head
        self.vector = vector
        self.name = name
        self.program = program
        self.retired = retired
        self.laterElements = laterElements
    }

    /// The version vector as the status holds it.
    public var encodedVector: Data { vectorItem.encoded() }

    private var vectorItem: CBOR {
        .array(vector.sorted { $0.key < $1.key }.map {
            .array([.bytes($0.key.bytes), .unsigned($0.value)])
        })
    }

    public func encoded() -> Data {
        CBOR.array([
            .unsigned(Self.formatVersion), .bytes(graph.bytes), .bytes(device.bytes),
            .unsigned(head), vectorItem, .text(name), .text(program),
            retired.map { .array([.integer($0.wall), .bytes($0.by.bytes)]) } ?? .null,
        ] + laterElements).encoded()
    }

    /// Reads what `encodedVector` gives, or nil if this isn't one.
    static func vector(encoded: Data) -> [DeviceID: UInt64]? {
        guard let item = try? CBOR.decode(encoded) else { return nil }
        return try? readVector(item)
    }

    private static func readVector(_ item: CBOR) throws(InvalidRecord) -> [DeviceID: UInt64] {
        guard let entries = item.arrayValue else {
            throw InvalidRecord("It has no version vector")
        }
        var vector: [DeviceID: UInt64] = [:]
        var last: DeviceID?
        for entry in entries {
            guard let pair = entry.arrayValue, pair.count == 2,
                let device = pair[0].bytesValue.flatMap(DeviceID.init(bytes:)),
                let seq = pair[1].int64Value, seq >= 1
            else { throw InvalidRecord("An entry of its version vector is malformed") }
            if let last, last >= device {
                throw InvalidRecord("Its version vector isn't sorted")
            }
            last = device
            vector[device] = UInt64(seq)
        }
        return vector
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
            guard let head = items[3].int64Value, head >= 0 else {
                throw InvalidRecord("Its head isn't a seq")
            }
            let vector = try readVector(items[4])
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
                graph: graph, device: device, head: UInt64(head), vector: vector, name: name,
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
            guard let entries = items[2].arrayValue else {
                throw InvalidRecord("It has no list of devices")
            }
            var devices: [DeviceID] = []
            for entry in entries {
                guard let device = entry.bytesValue.flatMap(DeviceID.init(bytes:)) else {
                    throw InvalidRecord("It lists something that isn't a device id")
                }
                if let last = devices.last, last >= device {
                    throw InvalidRecord("Its devices aren't sorted")
                }
                devices.append(device)
            }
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

private struct InvalidRecord: Error {
    let reason: String
    init(_ reason: String) { self.reason = reason }
}
