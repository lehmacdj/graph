import Testing
@testable import GraphStore

@Suite struct SQLiteTextTests {
    /// SQLite would end a text at U+0000 if it weren't told the length.
    @Test(arguments: ["", "a\0b", "\0", "e\u{301}"])
    func keepsEveryCodePoint(_ text: String) throws {
        let db = try SQLiteConnection(path: ":memory:", create: true)
        var found: [SQLRow] = []
        try db.forEach("SELECT ?1, length(CAST(?1 AS BLOB))", [text]) { found.append($0) }
        #expect(found.count == 1)
        #expect(Array(found[0].text(0).utf8) == Array(text.utf8))
        #expect(found[0].int(1) == Int64(text.utf8.count))
    }
}
