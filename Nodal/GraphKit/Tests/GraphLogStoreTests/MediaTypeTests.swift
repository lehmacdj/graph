import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Testing
@testable import GraphLogStore

/// docs/storage-sync-vectors/types.json, on which `ge` must agree. The app
/// only writes texts, which have no name and which it can't ask file(1) about,
/// so these are the cases of a text in which that decides nothing.
@Suite struct MediaTypeVectorTests {
    struct Vectors: Decodable {
        struct Vector: Decodable, CustomTestStringConvertible {
            let note, hex, file, type: String
            let name: String?
            var testDescription: String { note }

            var text: String? {
                let digits = Array(hex)
                let content = stride(from: 0, to: digits.count, by: 2).map {
                    UInt8(String(digits[$0...$0 + 1]), radix: 16)!
                }
                return String(validating: content, as: UTF8.self)
            }
        }
        let cases: [Vector]

        static let written = (readVectors("types.json") as Vectors).cases.filter {
            $0.name == nil && $0.text != nil
                && [
                    "text/plain", "text/csv", "message/rfc822", "application/octet-stream",
                    "inode/x-empty",
                ].contains($0.file)
        }
    }

    @Test(arguments: Vectors.written)
    func types(_ vector: Vectors.Vector) {
        let found = MediaType(ofText: vector.text!)
        // what isn't text is what file(1) says
        #expect(found?.description ?? vector.file == vector.type)
    }
}
