#define _GNU_SOURCE 1

#include "pia_runtime.h"
#include "pia_runtime_internal.h"
#include <dlfcn.h>
#include <limits.h>
#include <pthread.h>
#include <stdlib.h>
#include <string.h>

/* SQLite executor behind std_sql (dlopen, optional dependency),
   split from pia_runtime.c. */

/* SQLite executor behind std_sql, loaded lazily with dlopen (same
   optional-dependency policy as the EVP/TLS blocks). Untyped
   parameters are bound as TEXT (the SqlQuery API carries
   list[str]); the typed API binds SqlText/SqlInt/SqlReal/SqlNull.
   Cells come back as TEXT via sqlite3_column_text (length from
   sqlite3_column_bytes when available, so embedded NULs survive),
   with SQL NULL mapped to "" (lossy: NULL and empty string are
   indistinguishable). */
#if defined(__linux__)
typedef struct PiaSqliteDb PiaSqliteDb;
typedef struct PiaSqliteStmt PiaSqliteStmt;
typedef int (*PiaFnSqlOpen)(const char *, PiaSqliteDb **);
typedef int (*PiaFnSqlClose)(PiaSqliteDb *);
typedef int (*PiaFnSqlBusyTimeout)(PiaSqliteDb *, int);
typedef int (*PiaFnSqlPrepare)(PiaSqliteDb *, const char *, int, PiaSqliteStmt **, const char **);
typedef int (*PiaFnSqlBindText)(PiaSqliteStmt *, int, const char *, int, void *);
typedef int (*PiaFnSqlBindInt64)(PiaSqliteStmt *, int, long long);
typedef int (*PiaFnSqlBindDouble)(PiaSqliteStmt *, int, double);
typedef int (*PiaFnSqlBindNull)(PiaSqliteStmt *, int);
typedef int (*PiaFnSqlBindCount)(PiaSqliteStmt *);
typedef int (*PiaFnSqlStep)(PiaSqliteStmt *);
typedef const unsigned char *(*PiaFnSqlColumnText)(PiaSqliteStmt *, int);
typedef int (*PiaFnSqlColumnBytes)(PiaSqliteStmt *, int);
typedef int (*PiaFnSqlColumnCount)(PiaSqliteStmt *);
typedef int (*PiaFnSqlColumnType)(PiaSqliteStmt *, int);
typedef int (*PiaFnSqlFinalize)(PiaSqliteStmt *);
typedef const char *(*PiaFnSqlErrmsg)(PiaSqliteDb *);
typedef int (*PiaFnSqlChanges)(PiaSqliteDb *);
typedef int (*PiaFnSqlAuthorizer)(void *, int, const char *, const char *, const char *, const char *);
typedef int (*PiaFnSqlSetAuthorizer)(PiaSqliteDb *, PiaFnSqlAuthorizer, void *);

typedef struct {
    int available;
    PiaFnSqlOpen open;
    PiaFnSqlClose close;
    PiaFnSqlBusyTimeout busy_timeout;
    PiaFnSqlPrepare prepare;
    PiaFnSqlBindText bind_text;
    PiaFnSqlBindInt64 bind_int64;
    PiaFnSqlBindDouble bind_double;
    PiaFnSqlBindNull bind_null;
    PiaFnSqlBindCount bind_parameter_count;
    PiaFnSqlStep step;
    PiaFnSqlColumnText column_text;
    PiaFnSqlColumnBytes column_bytes;
    PiaFnSqlColumnCount column_count;
    PiaFnSqlColumnType column_type;
    PiaFnSqlFinalize finalize;
    PiaFnSqlErrmsg errmsg;
    PiaFnSqlChanges changes;
    PiaFnSqlSetAuthorizer set_authorizer;
} PiaSqliteDl;

static PiaSqliteDl pia_sqlite_dl;
static pthread_once_t pia_sqlite_once = PTHREAD_ONCE_INIT;

static void pia_sqlite_load_once(void) {
    void *handle = pia_dlopen_fallback("libsqlite3.so.3", "libsqlite3.so");
    if (handle == NULL) return;
#define PIA_SQL_LOAD(field, name)                                                                                      \
    do {                                                                                                               \
        void *pia_sym = dlsym(handle, name);                                                                           \
        if (pia_sym != NULL) memcpy(&pia_sqlite_dl.field, &pia_sym, sizeof(pia_sym));                                  \
    } while (0)
    PIA_SQL_LOAD(open, "sqlite3_open");
    PIA_SQL_LOAD(close, "sqlite3_close");
    PIA_SQL_LOAD(busy_timeout, "sqlite3_busy_timeout");
    PIA_SQL_LOAD(prepare, "sqlite3_prepare_v2");
    PIA_SQL_LOAD(bind_text, "sqlite3_bind_text");
    PIA_SQL_LOAD(bind_int64, "sqlite3_bind_int64");
    PIA_SQL_LOAD(bind_double, "sqlite3_bind_double");
    PIA_SQL_LOAD(bind_null, "sqlite3_bind_null");
    PIA_SQL_LOAD(bind_parameter_count, "sqlite3_bind_parameter_count");
    PIA_SQL_LOAD(step, "sqlite3_step");
    PIA_SQL_LOAD(column_text, "sqlite3_column_text");
    PIA_SQL_LOAD(column_bytes, "sqlite3_column_bytes");
    PIA_SQL_LOAD(column_count, "sqlite3_column_count");
    PIA_SQL_LOAD(column_type, "sqlite3_column_type");
    PIA_SQL_LOAD(finalize, "sqlite3_finalize");
    PIA_SQL_LOAD(errmsg, "sqlite3_errmsg");
    PIA_SQL_LOAD(changes, "sqlite3_changes");
    PIA_SQL_LOAD(set_authorizer, "sqlite3_set_authorizer");
#undef PIA_SQL_LOAD
    pia_sqlite_dl.available =
        pia_sqlite_dl.open != NULL && pia_sqlite_dl.close != NULL && pia_sqlite_dl.busy_timeout != NULL &&
        pia_sqlite_dl.prepare != NULL && pia_sqlite_dl.bind_text != NULL &&
        pia_sqlite_dl.bind_parameter_count != NULL && pia_sqlite_dl.step != NULL && pia_sqlite_dl.column_text != NULL &&
        pia_sqlite_dl.column_count != NULL && pia_sqlite_dl.column_type != NULL && pia_sqlite_dl.finalize != NULL &&
        pia_sqlite_dl.errmsg != NULL && pia_sqlite_dl.changes != NULL;
}

static int pia_sqlite_available(void) {
    pthread_once(&pia_sqlite_once, pia_sqlite_load_once);
    return pia_sqlite_dl.available;
}

#define PIA_SQLITE_OK 0
#define PIA_SQLITE_ROW 100
#define PIA_SQLITE_DONE 101
#define PIA_SQLITE_NULL 5

static PValue pia_sqlite_error(PiaSqliteDb *db, const char *fallback) {
    const char *message = db != NULL ? pia_sqlite_dl.errmsg(db) : NULL;
    return pia_err_value(pia_str(message != NULL ? message : fallback));
}

/* Authorizer: the single statement a template may run must stay inside
   the one opened database. ATTACH/DETACH would escape the db.execute
   grant scope (arbitrary files as databases), PRAGMA can rewrite
   schema/writable state, and load_extension is native code loading.
   Action codes (sqlite.h): PRAGMA=19, ATTACH=24, DETACH=25,
   FUNCTION=31; SQLITE_DENY=1, SQLITE_OK=0. */
#define PIA_SQLITE_DENY 1
static int pia_sql_authorizer(void *data, int action, const char *arg1, const char *arg2, const char *arg3, const char *arg4) {
    (void)data;
    (void)arg1;
    (void)arg3;
    (void)arg4;
    if (action == 19 || action == 24 || action == 25) return PIA_SQLITE_DENY;
    if (action == 31 && arg2 != NULL && strcmp(arg2, "load_extension") == 0) return PIA_SQLITE_DENY;
    return PIA_SQLITE_OK;
}

/* Open [db_path], prepare the single statement in [sql], bind
   [params] as TEXT. On error returns 0 and sets [*error]. */
static void pia_sql_require_shapes(PValue db_path, PValue sql, PValue params) {
    if (db_path.tag != P_STR || sql.tag != P_STR || params.tag != P_LIST) {
        pia_fail("sql execution requires str path, sql and params");
    }
}

static int pia_sqlite_prepare_bound(PValue db_path,
                                    PValue sql,
                                    PValue params,
                                    int typed,
                                    PiaSqliteDb **db_out,
                                    PiaSqliteStmt **stmt_out,
                                    PValue *error) {
    PiaSqliteDb *db = NULL;
    PiaSqliteStmt *stmt = NULL;
    const char *tail = NULL;
    int rc = 0;
    *db_out = NULL;
    *stmt_out = NULL;
    pia_sql_require_shapes(db_path, sql, params);
    if (sql.len > (size_t)INT_MAX) {
        *error = pia_err_value(pia_str("sql statement too large"));
        return 0;
    }
    if (memchr(db_path.data, '\0', db_path.len) != NULL) {
        *error = pia_err_value(pia_str("invalid database path"));
        return 0;
    }
    rc = pia_sqlite_dl.open(db_path.data, &db);
    if (rc != PIA_SQLITE_OK) {
        *error = pia_sqlite_error(db, "cannot open database");
        if (db != NULL) pia_sqlite_dl.close(db);
        return 0;
    }
    if (pia_sqlite_dl.busy_timeout(db, 5000) != PIA_SQLITE_OK) {
        *error = pia_sqlite_error(db, "cannot set busy timeout");
        pia_sqlite_dl.close(db);
        return 0;
    }
    if (pia_sqlite_dl.set_authorizer != NULL) {
        (void)pia_sqlite_dl.set_authorizer(db, pia_sql_authorizer, NULL);
    }
    rc = pia_sqlite_dl.prepare(db, sql.data, (int)sql.len, &stmt, &tail);
    if (rc != PIA_SQLITE_OK || stmt == NULL) {
        *error = pia_sqlite_error(db, "cannot prepare statement");
        pia_sqlite_dl.close(db);
        return 0;
    }
    if (tail != NULL) {
        while (*tail == ' ' || *tail == '\t' || *tail == '\n' || *tail == '\r' || *tail == ';') { tail++; }
        if (*tail != '\0') {
            *error = pia_err_value(pia_str("multiple statements not allowed"));
            goto fail;
        }
    }
    if (pia_sqlite_dl.bind_parameter_count(stmt) != (int)params.item_count) {
        *error = pia_err_value(pia_str("parameter count mismatch"));
        goto fail;
    }
    for (size_t index = 0; index < params.item_count; index++) {
        PValue param = params.items[index];
        if (!typed) {
            if (param.tag != P_STR) pia_fail("sql parameters must be str");
            rc = pia_sqlite_dl.bind_text(stmt, (int)index + 1, param.data, (int)param.len, (void *)(uintptr_t)-1);
        } else if (param.tag == P_ENUM && param.name != NULL && strcmp(param.name, "SqlText") == 0) {
            if (param.item_count != 1 || param.items[0].tag != P_STR) {
                *error = pia_err_value(pia_str("SqlText requires str value"));
                goto fail;
            }
            rc = pia_sqlite_dl.bind_text(
                stmt, (int)index + 1, param.items[0].data, (int)param.items[0].len, (void *)(uintptr_t)-1);
        } else if (param.tag == P_ENUM && param.name != NULL && strcmp(param.name, "SqlInt") == 0) {
            if (param.item_count != 1 || param.items[0].tag != P_INT) {
                *error = pia_err_value(pia_str("SqlInt requires int value"));
                goto fail;
            }
            if (pia_sqlite_dl.bind_int64 == NULL) {
                *error = pia_err_value(pia_str("typed SQL unavailable (sqlite3_bind_int64)"));
                goto fail;
            }
            rc = pia_sqlite_dl.bind_int64(stmt, (int)index + 1, param.items[0].int_value);
        } else if (param.tag == P_ENUM && param.name != NULL && strcmp(param.name, "SqlReal") == 0) {
            if (param.item_count != 1 || param.items[0].tag != P_FLOAT) {
                *error = pia_err_value(pia_str("SqlReal requires float value"));
                goto fail;
            }
            if (pia_sqlite_dl.bind_double == NULL) {
                *error = pia_err_value(pia_str("typed SQL unavailable (sqlite3_bind_double)"));
                goto fail;
            }
            rc = pia_sqlite_dl.bind_double(stmt, (int)index + 1, param.items[0].float_value);
        } else if (param.tag == P_ENUM && param.name != NULL && strcmp(param.name, "SqlNull") == 0) {
            if (pia_sqlite_dl.bind_null == NULL) {
                *error = pia_err_value(pia_str("typed SQL unavailable (sqlite3_bind_null)"));
                goto fail;
            }
            rc = pia_sqlite_dl.bind_null(stmt, (int)index + 1);
        } else {
            *error = pia_err_value(pia_str("typed sql parameters must be SqlParam values"));
            goto fail;
        }
        if (rc != PIA_SQLITE_OK) {
            *error = pia_sqlite_error(db, "cannot bind parameter");
            goto fail;
        }
    }
    *db_out = db;
    *stmt_out = stmt;
    return 1;

fail:
    pia_sqlite_dl.finalize(stmt);
    pia_sqlite_dl.close(db);
    return 0;
}

static PValue pia_sql_exec_impl(PValue db_path, PValue sql, PValue params, int typed) {
    pia_require_grant("db.execute", db_path);
    PiaSqliteDb *db = NULL;
    PiaSqliteStmt *stmt = NULL;
    PValue error = pia_unit();
    int changes = 0;
    int rc = PIA_SQLITE_DONE;
    pia_sql_require_shapes(db_path, sql, params);
    if (!pia_sqlite_available()) { return pia_err_value(pia_str("SQLite library unavailable (libsqlite3)")); }
    if (!pia_sqlite_prepare_bound(db_path, sql, params, typed, &db, &stmt, &error)) return error;
    do { rc = pia_sqlite_dl.step(stmt); } while (rc == PIA_SQLITE_ROW);
    if (rc != PIA_SQLITE_DONE) {
        error = pia_sqlite_error(db, "statement execution failed");
        pia_sqlite_dl.finalize(stmt);
        pia_sqlite_dl.close(db);
        return error;
    }
    changes = pia_sqlite_dl.changes(db);
    pia_sqlite_dl.finalize(stmt);
    pia_sqlite_dl.close(db);
    return pia_ok_value(pia_int((long long)changes));
}

static PValue pia_sql_query_impl(PValue db_path, PValue sql, PValue params, int typed) {
    pia_require_grant("db.execute", db_path);
    PiaSqliteDb *db = NULL;
    PiaSqliteStmt *stmt = NULL;
    PValue error = pia_unit();
    PValue *rows = NULL;
    size_t row_count = 0;
    size_t capacity = 0;
    int rc = PIA_SQLITE_DONE;
    pia_sql_require_shapes(db_path, sql, params);
    if (!pia_sqlite_available()) { return pia_err_value(pia_str("SQLite library unavailable (libsqlite3)")); }
    if (!pia_sqlite_prepare_bound(db_path, sql, params, typed, &db, &stmt, &error)) return error;
    while ((rc = pia_sqlite_dl.step(stmt)) == PIA_SQLITE_ROW) {
        int columns = pia_sqlite_dl.column_count(stmt);
        PValue *items = (PValue *)pia_xmalloc(pia_checked_size_mul(sizeof(PValue), columns == 0 ? 1 : (size_t)columns));
        for (int column = 0; column < columns; column++) {
            if (pia_sqlite_dl.column_type(stmt, column) == PIA_SQLITE_NULL) {
                items[column] = pia_str_len("", 0);
            } else {
                const unsigned char *text = pia_sqlite_dl.column_text(stmt, column);
                size_t text_len = 0;
                if (text != NULL) {
                    /* sqlite3_column_bytes preserves embedded NULs
                       in BLOB/TEXT cells; strlen would truncate. */
                    text_len = pia_sqlite_dl.column_bytes != NULL ? (size_t)pia_sqlite_dl.column_bytes(stmt, column)
                                                                  : strlen((const char *)text);
                }
                items[column] = pia_str_len(text == NULL ? "" : (const char *)text, text_len);
            }
        }
        if (row_count == capacity) {
            capacity = capacity == 0 ? 8 : pia_checked_size_add(capacity, capacity);
            rows = (PValue *)pia_xrealloc(rows, pia_checked_size_mul(sizeof(PValue), capacity));
        }
        rows[row_count++] = pia_list((size_t)columns, items);
        pia_gc_free(items);
        pia_gc_write_barrier(rows, pia_checked_size_mul(sizeof(PValue), row_count));
    }
    if (rc != PIA_SQLITE_DONE) {
        error = pia_sqlite_error(db, "statement execution failed");
        pia_sqlite_dl.finalize(stmt);
        pia_sqlite_dl.close(db);
        if (rows != NULL) pia_gc_free(rows);
        return error;
    }
    if (rows == NULL) rows = (PValue *)pia_xmalloc(sizeof(PValue));
    pia_sqlite_dl.finalize(stmt);
    pia_sqlite_dl.close(db);
    {
        PValue result = pia_list(row_count, rows);
        pia_gc_free(rows);
        return pia_ok_value(result);
    }
}

PValue pia_sql_exec(PValue db_path, PValue sql, PValue params) { return pia_sql_exec_impl(db_path, sql, params, 0); }

PValue pia_sql_query(PValue db_path, PValue sql, PValue params) { return pia_sql_query_impl(db_path, sql, params, 0); }

PValue pia_sql_exec_typed(PValue db_path, PValue sql, PValue params) {
    return pia_sql_exec_impl(db_path, sql, params, 1);
}

PValue pia_sql_query_typed(PValue db_path, PValue sql, PValue params) {
    return pia_sql_query_impl(db_path, sql, params, 1);
}
#else
PValue pia_sql_exec(PValue db_path, PValue sql, PValue params) {
    (void)db_path;
    (void)sql;
    (void)params;
    return pia_err_value(pia_str("SQLite library unavailable (libsqlite3)"));
}
PValue pia_sql_query(PValue db_path, PValue sql, PValue params) {
    (void)db_path;
    (void)sql;
    (void)params;
    return pia_err_value(pia_str("SQLite library unavailable (libsqlite3)"));
}
PValue pia_sql_exec_typed(PValue db_path, PValue sql, PValue params) {
    (void)db_path;
    (void)sql;
    (void)params;
    return pia_err_value(pia_str("SQLite library unavailable (libsqlite3)"));
}
PValue pia_sql_query_typed(PValue db_path, PValue sql, PValue params) {
    (void)db_path;
    (void)sql;
    (void)params;
    return pia_err_value(pia_str("SQLite library unavailable (libsqlite3)"));
}
#endif
