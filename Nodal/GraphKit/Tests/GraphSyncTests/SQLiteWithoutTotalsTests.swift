import CSQLite
import Testing

/// Otherwise all threads of the tests wait for one lock most of the time.
@Test func noTotalOfSQLitesMemoryIsKept() throws {
    let memory = try #require(sqlite3_malloc(1_000))
    defer { sqlite3_free(memory) }
    #expect(sqlite3_memory_used() == 0)
}
