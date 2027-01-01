import Foundation
import GraphLogStore

/// Which prefixes a new place of a graph can have (docs/storage-sync/object-storage.md, Layout).
extension SyncRemote {
    /// What is wrong with the first part of the prefix that a new one can't have.
    package var prefixFault: String? {
        if prefix.isEmpty { return nil }
        // As scalars, since a "/" and an accent after it are one character.
        for part in prefix.unicodeScalars.split(separator: "/", omittingEmptySubsequences: false) {
            let text = String(part)
            if text.isEmpty { return "it has an empty part, since two \"/\" follow each other" }
            let name = "its part \"\(Self.shown(text))\""
            if let other = text.first(where: { !Self.isAllowed($0) }) {
                if other == " " { return "\(name) has a space" }
                guard let hidden = other.unicodeScalars.first(where: Self.isHidden) else {
                    return "\(name) has \"\(other)\""
                }
                return "\(name) has a character that can't be shown, "
                    + String(format: "U+%04X", hidden.value)
            }
            if text.hasSuffix(".") {
                return "\(name) ends with a dot, which some object storage leaves out"
            }
        }
        return nil
    }

    /// What to say beside the fact that no graph was found here, if the prefix can be why.
    public var prefixAdvice: String? {
        prefixFault.map {
            "Perhaps it is the prefix: \($0). Check in the bucket how it is spelled there"
        }
    }

    /// The text with "?" for what can't be shown.
    package static func shown(_ text: String) -> String {
        String(String.UnicodeScalarView(text.unicodeScalars.map { isHidden($0) ? "?" : $0 }))
    }

    private static func isAllowed(_ character: Character) -> Bool {
        String(character).wholeMatch(of: /[a-zA-Z0-9._-]/) != nil
    }

    private static func isHidden(_ scalar: Unicode.Scalar) -> Bool {
        switch scalar.properties.generalCategory {
        case .control, .format, .lineSeparator, .paragraphSeparator, .privateUse, .surrogate, .unassigned:
            true
        case .spaceSeparator: scalar != " "
        default: false
        }
    }
}
