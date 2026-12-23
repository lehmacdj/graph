import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Testing
@testable import GraphLogStore

/// docs/storage-sync-vectors/types.json, on which `ge` must agree. GraphKit
/// has no file(1), so it only has the cases in which that says no more than
/// that a content is text or data.
@Suite struct MediaTypeVectorTests {
    struct Vectors: Decodable {
        struct Vector: Decodable, CustomTestStringConvertible {
            let note, hex, file, type: String
            let name: String?
            var testDescription: String { note }
        }
        let cases: [Vector]

        static let unspecific: [Vector] = {
            var url = URL(filePath: #filePath)
            for _ in 0..<5 { url.deleteLastPathComponent() }
            url.append(path: "docs/storage-sync-vectors/types.json")
            let all = try! JSONDecoder().decode(Vectors.self, from: Data(contentsOf: url)).cases
            return all.filter {
                ["text/plain", "application/octet-stream", "inode/x-empty"].contains($0.file)
            }
        }()
    }

    @Test(arguments: Vectors.unspecific)
    func types(_ vector: Vectors.Vector) {
        let digits = Array(vector.hex)
        let content = Data(stride(from: 0, to: digits.count, by: 2).map {
            UInt8(String(digits[$0...$0 + 1]), radix: 16)!
        })
        let found = MediaType(ofText: content, name: vector.name)
        // what isn't text is what file(1) says
        #expect(found?.description ?? vector.file == vector.type)
    }
}
