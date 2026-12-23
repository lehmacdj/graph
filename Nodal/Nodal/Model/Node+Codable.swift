//
//  Node+Codable.swift
//  Nodal
//
//  Created by Devin Lehmacher on 1/12/25.
//

extension Node<NoAugmentation>: Decodable, Encodable {
    enum NodeKeys: String, CodingKey {
        case id
        case incoming
        case outgoing
    }

    public init(from decoder: Decoder) throws {
        let dto = try NodeDTO(from: decoder)
        id = dto.id
        var incomingDict = [EdgeLabel: [NID]](minimumCapacity: dto.incoming.count)
        for c in dto.incoming {
            incomingDict.appendSeq([c.id], toKey: EdgeLabel(c.transition))
        }
        incoming = incomingDict.mapValues { Set($0) }
        var outgoingDict = [EdgeLabel: [NID]](minimumCapacity: dto.outgoing.count)
        for c in dto.outgoing {
            outgoingDict.appendSeq([c.id], toKey: EdgeLabel(c.transition))
        }
        outgoing = outgoingDict.mapValues { Set($0) }
        facts = nil
        self.augmentation = NoAugmentation()
    }

    public func encode(to encoder: Encoder) throws {
        let incoming = self.incoming.flatMap { ts in ts.value.map { ConnectDTO(transition: ts.key.text, id: $0) } }
        let outgoing = self.outgoing.flatMap { ts in ts.value.map { ConnectDTO(transition: ts.key.text, id: $0) } }
        try NodeDTO(id: id, incoming: incoming, outgoing: outgoing).encode(to: encoder)
    }
}
