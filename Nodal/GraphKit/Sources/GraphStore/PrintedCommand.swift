import Foundation

/// A command that the user may run in a shell, as it stands in a message. A key of the terminal can
/// paste what is between two backticks at the prompt, so a command that isn't complete, such as one
/// with a placeholder, gets none.
/// - Parameter arguments: as a shell takes them (`shellQuoted`).
package func shellCommand(_ program: String, _ arguments: String...) -> String {
    "`" + ([program] + arguments).joined(separator: " ") + "`"
}

/// A word as zsh and bash take it, in quotes if it needs any. Backticks and control characters are
/// written as the octal digits of their bytes.
package func shellQuoted(_ word: String) -> String {
    let safe = CharacterSet(
        charactersIn: "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789-_./:=@%+,")
    if !word.isEmpty, word.unicodeScalars.allSatisfy(safe.contains) { return word }
    func isEscaped(_ scalar: Unicode.Scalar) -> Bool {
        scalar == "`" || scalar.properties.generalCategory == .control
    }
    guard word.unicodeScalars.contains(where: isEscaped) else {
        return "'" + word.replacingOccurrences(of: "'", with: "'\\''") + "'"
    }
    return "$'" + word.unicodeScalars.map { scalar in
        if isEscaped(scalar) {
            return String(scalar).utf8.map { byte in
                let digits = String(byte, radix: 8)
                return "\\" + String(repeating: "0", count: 3 - digits.count) + digits
            }.joined()
        }
        return scalar == "'" || scalar == "\\" ? "\\\(scalar)" : String(scalar)
    }.joined() + "'"
}
