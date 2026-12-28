import Foundation
import Testing

@testable import GraphStore

struct PrintedCommandTests {
    @Test func quotesOnlyWhatNeedsIt() {
        #expect(shellCommand("ge sync add", shellQuoted("/g/a.g")) == "`ge sync add /g/a.g`")
        #expect(shellQuoted("/g/it's") == #"'/g/it'\''s'"#)
        #expect(shellQuoted("") == "''")
        #expect(shellQuoted("a`b\n'\\") == #"$'a\140b\012\'\\'"#)
    }

    #if os(macOS)
    /// A shell gets the same word, and the quoted one has no backtick or line break.
    @Test(arguments: ["a b", "it's", "a`b`1", "a\r\n1\t\u{1B}\u{7F}", "\u{85}1 ß `", #"$x "y" !z \n`"#])
    func staysTheSameInAShell(_ word: String) throws {
        let quoted = shellQuoted(word)
        #expect(!quoted.unicodeScalars.contains { $0 == "`" || $0 == "\n" || $0 == "\r" })
        for shell in ["bash", "zsh"] {
            let process = Process()
            process.executableURL = URL(filePath: "/bin/\(shell)")
            process.arguments = ["-c", "printf %s " + quoted]
            let pipe = Pipe()
            process.standardOutput = pipe
            try process.run()
            let output = try pipe.fileHandleForReading.readToEnd() ?? Data()
            process.waitUntilExit()
            #expect(output == Data(word.utf8), "\(shell)")
        }
    }
    #endif
}
