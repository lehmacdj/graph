import Foundation
import GraphLog

/// A media type, in lowercase and without parameters.
public struct MediaType: Hashable, Sendable, CustomStringConvertible {
    public let type: String
    public let subtype: String

    public init(_ type: String, _ subtype: String) {
        self.type = type
        self.subtype = subtype
    }

    init?(_ text: String) {
        let parts = text.split(separator: "/", omittingEmptySubsequences: false)
        guard parts.count == 2 else { return nil }
        self.init(String(parts[0]), String(parts[1]))
    }

    public var description: String { "\(type)/\(subtype)" }

    /// The type of a content that is only known to be text or data, or nil if
    /// it isn't text. `name` is the name or URL that it is imported from
    /// (docs/storage-sync-next/imports-types-and-migration.md, How a type is
    /// found, step 2). `ge` finds the same (`Models.ContentType`).
    public init?(ofText content: Data, name: String? = nil) {
        guard let text = String(validating: content, as: UTF8.self),
            !text.unicodeScalars.contains("\0")
        else { return nil }
        let lines = text.unicodeScalars.split(separator: "\n", omittingEmptySubsequences: false)
            .map { String($0.last == "\r" ? $0.dropLast() : $0) }
        let signs = MarkdownSigns()
        let filled = lines.filter { $0.contains(signs.filled) }
        if !filled.isEmpty, filled.allSatisfy({ $0.wholeMatch(of: signs.url) != nil }) {
            self.init("text", "uri-list")
        } else if name.map(Self.isMarkdownName) == true || signs.count(in: lines) >= 2 {
            self.init("text", "markdown")
        } else {
            self.init("text", "plain")
        }
    }

    private static func isMarkdownName(_ name: String) -> Bool {
        // the path of a URL
        let path = name.contains("://") ? name.prefix { $0 != "?" && $0 != "#" } : name[...]
        return [".md", ".markdown"].contains { path.lowercased().hasSuffix($0) }
    }
}

/// The signs of Markdown in a text outside of fenced code.
private struct MarkdownSigns {
    let filled = #/\S/#.matchingSemantics(.unicodeScalar)
    let url = #/[A-Za-z][A-Za-z0-9+.\-]*:\/\/\S+/#.matchingSemantics(.unicodeScalar)
    private let fence = #/^ {0,3}```[^`]*$/#.matchingSemantics(.unicodeScalar)
    private let closingFence = #/^ {0,3}```\s*$/#.matchingSemantics(.unicodeScalar)
    private let item = #/^\s*([\-*+]|[0-9]{1,9}[.\)]) +\S/#.matchingSemantics(.unicodeScalar)
    private let ofLine = [
        #/^#{1,6} +\S/#,
        // a link or image
        #/\[[^\]]*\]\([^()\s]+\)/#,
        // a task
        #/^\s*[\-*+] \[[ xX]\] /#,
        // bold text
        #/\*\*[^\s*](?:[^*]*[^\s*])?\*\*/#,
        // the separator line of a table
        #/^\s*\|?\s*:?-+:?\s*(?:\|\s*:?-+:?\s*)+\|?\s*$/#,
    ].map { $0.matchingSemantics(.unicodeScalar) }

    /// How many different signs there are.
    func count(in lines: [String]) -> Int {
        var found: Set<Int> = []
        var hasFence = false
        var hasList = false
        var lastItem: Character?
        var index = 0
        while index < lines.count {
            let line = lines[index]
            if line.contains(fence),
                let end = lines[(index + 1)...].firstIndex(where: { $0.contains(closingFence) })
            {
                hasFence = true
                lastItem = nil
                index = end + 1
                continue
            }
            for (sign, regex) in ofLine.enumerated() where line.contains(regex) {
                found.insert(sign)
            }
            if let match = line.firstMatch(of: item) {
                // the bullet, or what follows the number
                if match.1.last == lastItem { hasList = true }
                lastItem = match.1.last
            } else if line.contains(filled), line.unicodeScalars.first?.properties.isWhitespace == false {
                lastItem = nil
            }
            index += 1
        }
        return found.count + (hasFence ? 1 : 0) + (hasList ? 1 : 0)
    }
}
