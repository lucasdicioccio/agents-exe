/*
** What a call that may only read is allowed to do on a SQLite connection.
**
** SQLite asks agents_sqlite_only_reads about everything a statement will do,
** when it prepares it. That includes the statements that SQLite and its virtual
** tables run by themselves while one executes (a `pragma_...` table, the
** `optimize` function of a full-text table, the ATTACH in a VACUUM). So nothing
** here depends on how the SQL is written.
**
** It allows what is known to read, and refuses the rest, what a later SQLite
** adds included. The first refusal is noted for the message to the caller.
*/
#include <sqlite3.h>
#include <string.h>

/* Read from Haskell (System.Agents.Tools.SqliteToolbox.ReadOnly): the offsets matter. */
typedef struct {
    int refused;            /* the action code of the first refusal, 0 for none */
    int refuse_user_version;
    char name[56];          /* the pragma that was refused */
} agents_sqlite_guard;

/* These read whatever their argument is: a table, an index, a number of errors. */
static const char *const reads_about[] = {
    "foreign_key_check", "foreign_key_list", "index_info", "index_list",
    "index_xinfo", "integrity_check", "quick_check", "table_info", "table_list",
    "table_xinfo", 0
};

/* These read without an argument, and set with one. */
static const char *const reads_alone[] = {
    "application_id", "auto_vacuum", "collation_list", "compile_options",
    "data_version", "database_list", "encoding", "foreign_keys",
    "freelist_count", "function_list", "max_page_count", "module_list",
    "page_count", "page_size", "pragma_list", "query_only", "schema_version",
    "user_version", 0
};

static int among(const char *const *names, const char *name)
{
    for (; *names; names++)
        if (sqlite3_stricmp(*names, name) == 0) return 1;
    return 0;
}

static int reading_pragma(const agents_sqlite_guard *guard, const char *name, const char *argument)
{
    if (!name) return 0;
    if (guard->refuse_user_version && sqlite3_stricmp(name, "user_version") == 0) return 0;
    return among(reads_about, name) || (!argument && among(reads_alone, name));
}

static int agents_sqlite_only_reads(void *context, int action, const char *arg1,
                                    const char *arg2, const char *database, const char *source)
{
    agents_sqlite_guard *guard = context;
    int allowed = 0;
    (void)database;
    (void)source;
    switch (action) {
    case SQLITE_SELECT:
    case SQLITE_READ:
    case SQLITE_RECURSIVE:
    case SQLITE_TRANSACTION:
    case SQLITE_SAVEPOINT:
        allowed = 1;
        break;
    case SQLITE_FUNCTION:
        allowed = arg2 && sqlite3_stricmp(arg2, "load_extension") != 0;
        break;
    case SQLITE_PRAGMA:
        allowed = reading_pragma(guard, arg1, arg2);
        break;
    }
    if (allowed) return SQLITE_OK;
    if (!guard->refused) {
        guard->refused = action;
        if (action == SQLITE_PRAGMA && arg1) {
            strncpy(guard->name, arg1, sizeof guard->name - 1);
            guard->name[sizeof guard->name - 1] = 0;
        }
    }
    return SQLITE_DENY;
}

int agents_sqlite_guard_on(sqlite3 *db, agents_sqlite_guard *guard, int refuse_user_version)
{
    memset(guard, 0, sizeof *guard);
    guard->refuse_user_version = refuse_user_version;
    return sqlite3_set_authorizer(db, agents_sqlite_only_reads, guard);
}

int agents_sqlite_guard_off(sqlite3 *db)
{
    return sqlite3_set_authorizer(db, 0, 0);
}
