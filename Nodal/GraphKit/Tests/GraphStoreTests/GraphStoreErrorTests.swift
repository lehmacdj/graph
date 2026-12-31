import Foundation
import GraphStore
import Testing

@Suite struct GraphStoreErrorTests {
    @Test func saysWhatAFailureOfSQLiteMeans() {
        // an extended code, as a full disk gave
        let shared = GraphStoreError.sqlite(code: 4618, message: "disk I/O error", context: "SELECT 1")
        #expect(shared.description == "reading or writing the graph's database failed, as it does when "
            + "the disk is full, failing or gone (sqlite-error 4618: disk I/O error)")
        let full = GraphStoreError.sqlite(
            code: 13, message: "database or disk is full", context: "COMMIT")
        #expect(full.description == "the disk with the graph's database is full, so this wasn't saved; "
            + "free some space and try again (disk-full, sqlite-error 13: database or disk is full)")
        let busy = GraphStoreError.sqlite(code: 5, message: "database is locked", context: "COMMIT")
        #expect(busy.description == "the graph's database was in use by another program for too long; "
            + "try again (sqlite-error 5: database is locked)")
        // What helps is in the words of `ge`.
        let advice = "ge <dir> -e fsck says what helps, such as ge sync rebuild <dir>, which keeps what "
            + "was edited since the last backup"
        #expect(GraphStoreError.sqlite(code: 267, message: "x", context: "").description
            == "the graph's database is damaged; keep it. \(advice) (sqlite-error 267: x)")
        // Only damage makes a value too long.
        #expect(GraphStoreError.sqlite(code: 18, message: "x", context: "").description
            == "the graph's database is damaged; keep it. \(advice) (sqlite-error 18: x)")
        #expect(GraphStoreError.sqlite(code: 26, message: "x", context: "").description
            == "the graph's graph.sqlite3 is not a database; keep it. \(advice) (sqlite-error 26: x)")
        // one without words of its own
        let unknown = GraphStoreError.sqlite(
            code: 1, message: "no such table: edge", context: "SELECT s FROM edge")
        #expect(unknown.description
            == "the graph's database failed (sqlite-error 1: no such table: edge)")
    }

    @Test func saysWhatAnErrorOfTheSystemMeans() {
        #expect(GraphStoreError.fileSystem(path: "/g/a", errno: ENOSPC).description
            == "can't use /g/a: the disk is full; free some space and try again (disk-full, errno 28)")
        #expect(GraphStoreError.fileSystem(path: "/g/a", errno: EACCES).description
            == "can't use /g/a: there is no permission for it (errno 13)")
        #expect(systemReason(EROFS) == "its disk can only be read; use another place (errno 30)")
        #expect(systemReason(EIO)
            == "its disk could not read or write it, and may be failing or gone (errno 5)")
        #expect([EDEADLK, ETIMEDOUT].allSatisfy { systemReason($0).contains("in iCloud") })
        // which a connection fails with too
        #expect(!describe(POSIXError(.ETIMEDOUT)).contains("in iCloud"))
        // one without words of its own
        #expect(systemReason(ENOTEMPTY)
            == "the system could not do it: Directory not empty (errno 66)")
    }

    /// In the words of `ge`. No screen of the app could finish it.
    @Test func saysWhoFinishesRemovingAGraph() {
        #expect(GraphStoreError.inMaintenance(.removing).description
            == "The graph is being removed from this device by a newer version of the program, "
            + "which has to finish that; this version can't (graph-in-maintenance: removing)")
    }

    @Test func describesErrorsOfFoundation() throws {
        let missing = "/nowhere/\(UUID().uuidString)/a"
        let read = #expect(throws: (any Error).self) { try Data(contentsOf: URL(filePath: missing)) }
        #expect(describe(try #require(read))
            == "can't use \(missing): it isn't there (errno 2, NSCocoaErrorDomain 260)")
        #expect(describe(POSIXError(.ENOSPC))
            == "the disk is full; free some space and try again (disk-full, errno 28)")
        let network = describe(URLError(.notConnectedToInternet))
        #expect(network.hasSuffix("(NSURLErrorDomain -1009)"))
        // The code stays at the end, where GraphSyncState reads it.
        let refused = URLError(.cannotConnectToHost, userInfo: [
            NSUnderlyingErrorKey: NSError(domain: NSPOSIXErrorDomain, code: Int(ECONNREFUSED)),
        ])
        #expect(describe(refused).hasSuffix("(NSURLErrorDomain -1004)"))
    }

    @Test func describesJSONWithoutTheTypesOfTheProgram() throws {
        struct Content: Decodable {
            var graphs: [Int]
        }
        func failure(_ json: String) throws -> String {
            let error = #expect(throws: (any Error).self) {
                try JSONDecoder().decode(Content.self, from: Data(json.utf8))
            }
            return describe(try #require(error))
        }
        #expect(try failure(#"{"graphs": 3}"#)
            == "invalid JSON: graphs is a value of another kind (NSCocoaErrorDomain 4864)")
        #expect(try failure("{}") == "invalid JSON: graphs is missing (NSCocoaErrorDomain 4865)")
        #expect(try failure("{ no").hasPrefix("invalid JSON: "))
    }

    @Test func describesOtherErrorsByTheirWordsOrTheirCode() {
        struct Worded: Error, CustomStringConvertible { var description: String { "too late (late)" } }
        struct Silent: Error {}
        #expect(describe(Worded()) == "too late (late)")
        #expect(describe(Silent()).hasPrefix("something failed unexpectedly ("))
    }
}
