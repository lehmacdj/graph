import GraphStore
import Testing

@Suite struct GraphStoreErrorTests {
    @Test func saysWhatAFailureOfSQLiteMeans() {
        // an extended code, as a full disk gave
        let shared = GraphStoreError.sqlite(code: 4618, message: "disk I/O error", context: "SELECT 1")
        #expect(shared.description == "reading or writing the graph's database failed, as it does when "
            + "the disk is full (sqlite-error 4618, disk I/O error: disk I/O error; in SELECT 1)")
        let full = GraphStoreError.sqlite(
            code: 13, message: "database or disk is full", context: "COMMIT")
        #expect(full.description.hasPrefix("the disk with the graph's database is full (sqlite-error 13, "))
    }
}
