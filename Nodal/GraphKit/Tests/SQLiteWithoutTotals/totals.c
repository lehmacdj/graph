#include "SQLiteWithoutTotals.h"
#include "sqlite3.h"

// SQLite adds up all memory that it takes, under one lock for the whole process. No program of
// ours reads the sum. With as many databases at once as the tests have, their threads mostly
// waited for that lock. This can only be turned off before SQLite is first used, and Swift can't
// call sqlite3_config, so it happens when the bundle of tests is loaded.
__attribute__((constructor)) static void turnOffTotals(void) {
  sqlite3_config(SQLITE_CONFIG_MEMSTATUS, 0);
}
