/// The fields of a JSON object that this version doesn't know. A newer one wrote them, and
/// they stay when this one rewrites the file.
package struct UnknownFields: Sendable, Equatable {
    private var values: [String: JSONValue] = [:]

    package init() {}

    package init(of decoder: any Decoder, besides known: [any CodingKey]) throws {
        let names = Set(known.map(\.stringValue))
        let fields = try decoder.container(keyedBy: FieldName.self)
        for name in fields.allKeys where !names.contains(name.stringValue) {
            values[name.stringValue] = try fields.decode(JSONValue.self, forKey: name)
        }
    }

    package func encode(to encoder: any Encoder) throws {
        var fields = encoder.container(keyedBy: FieldName.self)
        for (name, value) in values { try fields.encode(value, forKey: FieldName(name)) }
    }

    /// Adds those of `other` that this lacks.
    package mutating func add(_ other: UnknownFields) {
        values.merge(other.values) { own, _ in own }
    }
}

private struct FieldName: CodingKey {
    var stringValue: String
    var intValue: Int? { nil }

    init(_ name: String) { stringValue = name }
    init(stringValue: String) { self.init(stringValue) }
    init?(intValue: Int) { nil }
}

/// Any value of a JSON file, to be written again as it is.
package enum JSONValue: Codable, Sendable, Equatable {
    case null, bool(Bool), integer(Int64), natural(UInt64), number(Double), string(String)
    case array([JSONValue]), object([String: JSONValue])

    package init(from decoder: any Decoder) throws {
        let value = try decoder.singleValueContainer()
        if value.decodeNil() {
            self = .null
        } else if let bool = try? value.decode(Bool.self) {
            self = .bool(bool)
        } else if let integer = try? value.decode(Int64.self) {
            self = .integer(integer)
        } else if let natural = try? value.decode(UInt64.self) {
            self = .natural(natural)
        } else if let number = try? value.decode(Double.self) {
            self = .number(number)
        } else if let string = try? value.decode(String.self) {
            self = .string(string)
        } else if let array = try? value.decode([JSONValue].self) {
            self = .array(array)
        } else {
            self = .object(try value.decode([String: JSONValue].self))
        }
    }

    package func encode(to encoder: any Encoder) throws {
        var value = encoder.singleValueContainer()
        switch self {
        case .null: try value.encodeNil()
        case .bool(let bool): try value.encode(bool)
        case .integer(let integer): try value.encode(integer)
        case .natural(let natural): try value.encode(natural)
        case .number(let number): try value.encode(number)
        case .string(let string): try value.encode(string)
        case .array(let array): try value.encode(array)
        case .object(let object): try value.encode(object)
        }
    }
}
