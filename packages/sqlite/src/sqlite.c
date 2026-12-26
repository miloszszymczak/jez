// The package 'sqlite': what 'sqlite.jez' needs from SQLite. Each call has the address of a connection, and only one
// thread at a time makes one for the same connection.

#include "jez.h"
#include "jez-sql.h"

#define SQLITE_API __attribute__((visibility("hidden")))
#include "sqlite/sqlite3.h"

enum { KEPT = 64 };

// A query that is ready to run. It stays for the next time, as long as there is room.
typedef struct {
  sqlite3_stmt *statement;
  char *text;
  int32_t length;
  bool is_used;
  int64_t last_use;
} Prepared;

typedef struct {
  Handle handle;
  sqlite3 *db;
  sqlite3_stmt *version;  // asks for the version of the schema
  int64_t schema;
  int64_t uses;
  int64_t limit;  // when the current call has to end, in nanoseconds, or 0
  Prepared kept[KEPT];
} Base;

static Base *base_of(int64_t at) { return (Base *)(intptr_t)at; }
static sqlite3_stmt *statement_of(int64_t at) { return (sqlite3_stmt *)(intptr_t)at; }

static int64_t now(void) {
  struct timespec time;
  clock_gettime(CLOCK_MONOTONIC, &time);
  return time.tv_sec * INT64_C(1000000000) + time.tv_nsec;
}

static void end_base(void *self) {
  Base *base = self;
  for (int i = 0; i < KEPT; i++) {
    sqlite3_finalize(base->kept[i].statement);
    free(base->kept[i].text);
  }
  sqlite3_finalize(base->version);
  // Queries that nobody has kept can still be open. SQLite waits for them.
  sqlite3_stmt *open;
  while ((open = sqlite3_next_stmt(base->db, NULL)) != NULL) sqlite3_finalize(open);
  sqlite3_close_v2(base->db);
  free(base);
}

static int is_late(void *self) {
  Base *base = self;
  return base->limit != 0 && now() > base->limit;
}

// For the translated queries: the last characters of a text, and an exclusive 'or'.
static void last_characters(sqlite3_context *context, int count, sqlite3_value **values) {
  (void)count;
  if (sqlite3_value_type(values[0]) == SQLITE_NULL || sqlite3_value_type(values[1]) == SQLITE_NULL) return;
  const char *text = (const char *)sqlite3_value_text(values[0]);
  int size = sqlite3_value_bytes(values[0]), at = size;
  sqlite3_int64 left = sqlite3_value_int64(values[1]);
  while (at > 0 && left > 0) if ((text[--at] & 0xc0) != 0x80) left--;
  sqlite3_result_text(context, text + at, size - at, SQLITE_TRANSIENT);
}
static void exclusive_or(sqlite3_context *context, int count, sqlite3_value **values) {
  (void)count;
  if (sqlite3_value_type(values[0]) == SQLITE_NULL || sqlite3_value_type(values[1]) == SQLITE_NULL) return;
  sqlite3_result_int64(context, sqlite3_value_int64(values[0]) ^ sqlite3_value_int64(values[1]));
}

// `mode` is 0 for reading and writing, 1 if there has to be a file, and 2 for only reading.
int64_t jez_sqlite_open(const Text *path, int32_t mode) {
  Base *base = calloc(1, sizeof *base);
  char *name = copy_of(path);
  if (base == NULL || name == NULL) out_of_memory();
  base->handle.end = end_base;
  int flags = mode == 2 ? SQLITE_OPEN_READONLY : SQLITE_OPEN_READWRITE | (mode == 0 ? SQLITE_OPEN_CREATE : 0);
  int status = sqlite3_open_v2(name, &base->db, flags | SQLITE_OPEN_EXRESCODE, NULL);
  free(name);
  if (base->db == NULL) out_of_memory();
  if (status == SQLITE_OK) {
    int kind = SQLITE_UTF8 | SQLITE_DETERMINISTIC | SQLITE_INNOCUOUS;
    sqlite3_create_function(base->db, "jez_right", 2, kind, NULL, last_characters, NULL, NULL);
    sqlite3_create_function(base->db, "jez_xor", 2, kind, NULL, exclusive_or, NULL, NULL);
    sqlite3_progress_handler(base->db, 20000, is_late, base);
  }
  return (int64_t)(intptr_t)base;
}

int32_t jez_sqlite_code(int64_t at) { return sqlite3_extended_errcode(base_of(at)->db); }
Text *jez_sqlite_message(int64_t at) {
  const char *text = sqlite3_errmsg(base_of(at)->db);
  return readable_text(text, strlen(text));
}
// Where in the query the error is, in bytes, or -1.
int32_t jez_sqlite_place(int64_t at) { return sqlite3_error_offset(base_of(at)->db); }

void jez_sqlite_limit(int64_t at, int64_t seconds, int32_t nanoseconds) {
  // Longer than a century is as good as no limit.
  base_of(at)->limit = seconds > INT64_C(3000000000) ? 0 : now() + (seconds < 0 ? 0 : seconds * INT64_C(1000000000) + nanoseconds);
}

// Each U+0001 stands for a value, which SQLite writes as '?'.
static char *with_places(const char *text, int32_t length) {
  char *copy = malloc((size_t)length + 1);
  if (copy == NULL) out_of_memory();
  for (int32_t i = 0; i < length; i++) copy[i] = text[i] == 1 ? '?' : text[i];
  copy[length] = 0;
  return copy;
}

// SQLite prepares a query again by itself if a table has changed, but its columns have to be known before.
static void look_at_schema(Base *base) {
  if (base->version == NULL && sqlite3_prepare_v3(base->db, "pragma schema_version", -1, SQLITE_PREPARE_PERSISTENT, &base->version, NULL) != SQLITE_OK) return;
  int64_t schema = sqlite3_step(base->version) == SQLITE_ROW ? sqlite3_column_int64(base->version, 0) : base->schema;
  sqlite3_reset(base->version);
  if (schema == base->schema) return;
  base->schema = schema;
  for (int i = 0; i < KEPT; i++) {
    Prepared *one = &base->kept[i];
    if (one->is_used) continue;
    sqlite3_finalize(one->statement);
    free(one->text);
    *one = (Prepared){0};
  }
}

// Returns 0 if the query is wrong, or if there is none in the text.
int64_t jez_sqlite_prepare(int64_t at, const Text *query) {
  Base *base = base_of(at);
  Prepared *oldest = NULL;
  look_at_schema(base);
  for (int i = 0; i < KEPT; i++) {
    Prepared *one = &base->kept[i];
    if (one->is_used) continue;
    if (one->statement != NULL && one->length == query->length && memcmp(one->text, query->bytes, (size_t)query->length) == 0) {
      one->is_used = true;
      one->last_use = ++base->uses;
      return (int64_t)(intptr_t)one->statement;
    }
    if (oldest == NULL || one->last_use < oldest->last_use) oldest = one;
  }
  char *text = with_places(query->bytes, query->length);
  sqlite3_stmt *statement = NULL;
  const char *rest = NULL;
  int status = sqlite3_prepare_v3(base->db, text, query->length + 1, SQLITE_PREPARE_PERSISTENT, &statement, &rest);
  if (status == SQLITE_OK && statement != NULL) {
    while (*rest == ' ' || *rest == '\n' || *rest == '\r' || *rest == '\t' || *rest == ';') rest++;
    // Nobody would run what comes behind the first query.
    if (*rest != 0 && !(rest[0] == '-' && rest[1] == '-') && !(rest[0] == '/' && rest[1] == '*')) {
      sqlite3_finalize(statement);
      statement = NULL;
      sqlite3_set_errmsg(base->db, SQLITE_ERROR, "there are several queries. Use 'runScript' for them");
    }
  } else if (status == SQLITE_OK) sqlite3_set_errmsg(base->db, SQLITE_ERROR, "there is no query in the text");
  free(text);
  if (statement == NULL) return 0;
  if (oldest != NULL) {
    sqlite3_finalize(oldest->statement);
    free(oldest->text);
    char *copy = malloc((size_t)query->length + 1);
    if (copy == NULL) out_of_memory();
    memcpy(copy, query->bytes, (size_t)query->length);
    *oldest = (Prepared){.statement = statement, .text = copy, .length = query->length, .is_used = true, .last_use = ++base->uses};
  }
  return (int64_t)(intptr_t)statement;
}

void jez_sqlite_release(int64_t at, int64_t which) {
  Base *base = base_of(at);
  sqlite3_stmt *statement = statement_of(which);
  for (int i = 0; i < KEPT; i++) {
    if (base->kept[i].statement != statement) continue;
    sqlite3_reset(statement);
    sqlite3_clear_bindings(statement);
    base->kept[i].is_used = false;
    return;
  }
  sqlite3_finalize(statement);
}

// Ends all that somebody has left open who was cancelled.
void jez_sqlite_clean(int64_t at, bool writes) {
  Base *base = base_of(at);
  base->limit = 0;
  sqlite3_stmt *next;
  for (sqlite3_stmt *one = sqlite3_next_stmt(base->db, NULL); one != NULL; one = next) {
    next = sqlite3_next_stmt(base->db, one);
    if (one == base->version) continue;
    jez_sqlite_release(at, (int64_t)(intptr_t)one);
  }
  if (sqlite3_get_autocommit(base->db)) return;
  sqlite3_exec(base->db, writes ? "rollback; pragma query_only = off" : "rollback", NULL, NULL, NULL);
}

bool jez_sqlite_reads(int64_t which) { return sqlite3_stmt_readonly(statement_of(which)) != 0; }
int32_t jez_sqlite_values(int64_t which) { return sqlite3_bind_parameter_count(statement_of(which)); }
int32_t jez_sqlite_columns(int64_t which) { return sqlite3_column_count(statement_of(which)); }
Text *jez_sqlite_name(int64_t which, int32_t column) {
  const char *name = sqlite3_column_name(statement_of(which), column);
  if (name == NULL) out_of_memory();
  return readable_text(name, strlen(name));
}

// The values of a query count from 1 on.
void jez_sqlite_bind_null(int64_t which, int32_t place) { sqlite3_bind_null(statement_of(which), place); }
void jez_sqlite_bind_whole(int64_t which, int32_t place, int64_t value) { sqlite3_bind_int64(statement_of(which), place, value); }
void jez_sqlite_bind_real(int64_t which, int32_t place, double value) { sqlite3_bind_double(statement_of(which), place, value); }
void jez_sqlite_bind_text(int64_t which, int32_t place, const Text *text) { sqlite3_bind_text(statement_of(which), place, text->bytes, text->length, SQLITE_TRANSIENT); }
void jez_sqlite_bind_bytes(int64_t which, int32_t place, const Array *bytes) {
  if (bytes->length == 0) sqlite3_bind_zeroblob(statement_of(which), place, 0);
  else sqlite3_bind_blob(statement_of(which), place, bytes + 1, bytes->length, SQLITE_TRANSIENT);
}
// SQLite has no exact numbers. Up to 15 digits come back the same from a Double, and others are only right as a text.
void jez_sqlite_bind_exact(int64_t which, int32_t place, const Text *text) {
  sqlite3_stmt *statement = statement_of(which);
  if (exact_read(text->bytes, text->length) == 0) {
    Exact size = exact_size(exact_result.high, exact_result.low);
    if (size < exact_power(15) && exact_result.scale <= 22) {
      char *copy = copy_of(text);
      if (copy == NULL) out_of_memory();
      if (exact_result.scale == 0) sqlite3_bind_int64(statement, place, strtoll(copy, NULL, 10));
      else sqlite3_bind_double(statement, place, strtod(copy, NULL));
      free(copy);
      return;
    }
  }
  sqlite3_bind_text(statement, place, text->bytes, text->length, SQLITE_TRANSIENT);
}

static SqlCell cell_at(sqlite3_stmt *statement, int column) {
  switch (sqlite3_column_type(statement, column)) {
    case SQLITE_INTEGER: return (SqlCell){.form = CELL_WHOLE, .whole = sqlite3_column_int64(statement, column)};
    case SQLITE_FLOAT: return (SqlCell){.form = CELL_REAL, .real = sqlite3_column_double(statement, column)};
    case SQLITE_TEXT: {
      const char *bytes = (const char *)sqlite3_column_text(statement, column);
      return (SqlCell){.form = CELL_TEXT, .bytes = bytes, .size = sqlite3_column_bytes(statement, column)};
    }
    case SQLITE_BLOB: {
      const char *bytes = sqlite3_column_blob(statement, column);
      return (SqlCell){.form = CELL_BYTES, .bytes = bytes ? bytes : "", .size = sqlite3_column_bytes(statement, column)};
    }
    default: return (SqlCell){.form = CELL_NULL};
  }
}

// Runs the query until it has given `most` rows, or 64 kB of them, or until its end, and adds them to the text that is
// being put together. `kinds` are those of `_Fit`. Returns 1 if there can be more, 0 at the end, -1 after an error, and
// -2 less the number of the field if a value doesn't fit.
int32_t jez_sqlite_rows(int64_t which, const Array *columns, const Array *kinds, int32_t most) {
  sqlite3_stmt *statement = statement_of(which);
  const int32_t *from = (const int32_t *)(columns + 1), *kind = (const int32_t *)(kinds + 1);
  int32_t count = columns->length;
  for (int32_t rows = 0; rows < most; rows++) {
    if (rows > 0 && jez_pg_place() > 65536) return 1;
    int status = sqlite3_step(statement);
    if (status == SQLITE_DONE) return 0;
    if (status != SQLITE_ROW) return -1;
    if (count == 0) continue;
    put_char('D');
    int32_t place = jez_pg_place();
    pg_put32(0);
    pg_put16(count);
    for (int32_t i = 0; i < count; i++) {
      SqlCell cell = cell_at(statement, from[i]);
      if (!sql_put_cell(&cell, kind[i] % 256, kind[i] >= 256)) return -2 - i;
    }
    pg_fill32((size_t)place, jez_pg_place() - place);
  }
  return 1;
}

// What is in a column of the current row, for a message.
Text *jez_sqlite_found(int64_t which, int32_t column) {
  SqlCell cell = cell_at(statement_of(which), column);
  jez_begin_text();
  sql_show_cell(&cell);
  return jez_end_text();
}

// Runs the query once for each row, with values that are bound one row after the other. For `insert`.
bool jez_sqlite_step(int64_t which) {
  sqlite3_stmt *statement = statement_of(which);
  int status;
  while ((status = sqlite3_step(statement)) == SQLITE_ROW) {}
  // The error stays with the connection.
  if (status == SQLITE_DONE) sqlite3_reset(statement);
  return status == SQLITE_DONE;
}

int64_t jez_sqlite_changed(int64_t at) { return sqlite3_changes64(base_of(at)->db); }

// All queries in a text. Returns whether they have worked.
bool jez_sqlite_script(int64_t at, const Text *text) {
  char *copy = copy_of(text);
  if (copy == NULL) out_of_memory();
  int status = sqlite3_exec(base_of(at)->db, copy, NULL, NULL, NULL);
  free(copy);
  return status == SQLITE_OK;
}
int64_t jez_sqlite_total(int64_t at) { return sqlite3_total_changes64(base_of(at)->db); }

// How many rows there are in the bytes that `jez_sqlite_rows` has made.
int32_t jez_sqlite_count(const Array *rows) {
  int32_t count = 0;
  for (int64_t at = 0; at < rows->length; at += 1 + (int64_t)pg_get32(BYTES(rows) + at + 1)) count++;
  return count;
}

Text *jez_sqlite_file(int64_t at) {
  const char *name = sqlite3_db_filename(base_of(at)->db, NULL);
  return name == NULL ? text_of("", 0) : readable_text(name, strlen(name));
}

bool jez_sqlite_is_same(const Array *a, const Array *b) { return a == b; }

// What the command 'jez sql' says to its tool.
Text *jez_sqlite_setting(const Text *name) {
  char *key = copy_of(name);
  const char *value = getenv(key);
  free(key);
  return readable_text(value == NULL ? "" : value, value == NULL ? 0 : strlen(value));
}
