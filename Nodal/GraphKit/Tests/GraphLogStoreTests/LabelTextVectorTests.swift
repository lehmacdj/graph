import Foundation
import Testing
@testable import GraphLogStore

/// docs/storage-sync-vectors/label-texts.json, on which `ge` must agree.
@Suite struct LabelTextVectorTests {
    struct Vectors: Decodable {
        struct Vector: Decodable, CustomTestStringConvertible {
            let name, text, nfc: String
            var testDescription: String { name }
        }
        let normalization: [Vector]

        static let shared: Vectors = {
            var url = URL(filePath: #filePath)
            for _ in 0..<5 { url.deleteLastPathComponent() }
            url.append(path: "docs/storage-sync-vectors/label-texts.json")
            return try! JSONDecoder().decode(Vectors.self, from: Data(contentsOf: url))
        }()
    }

    @Test(arguments: Vectors.shared.normalization)
    func normalization(_ vector: Vectors.Vector) {
        var text = String.UnicodeScalarView()
        for point in vector.text.split(separator: " ") {
            text.append(Unicode.Scalar(UInt32(point, radix: 16)!)!)
        }
        let normalized = LabelReader.normalized(String(text))
        for result in [normalized, LabelReader.normalized(normalized)] {
            let points = result.unicodeScalars.map { String($0.value, radix: 16) }
            #expect(points.joined(separator: " ") == vector.nfc)
        }
    }
}
