// The form of the rows of a database, for drivers. A part of the same version as `jez.h`.
// It is the binary format of PostgreSQL, and types have the numbers that they have there.
#ifndef JEZ_SQL_H
#define JEZ_SQL_H

#include "jez.h"

static inline uint16_t pg_get16(const unsigned char *from) { return (uint16_t)(from[0] << 8 | from[1]); }
static inline uint32_t pg_get32(const unsigned char *from) {
  uint32_t value;
  memcpy(&value, from, 4);
  return __builtin_bswap32(value);
}
static inline uint64_t pg_get64(const unsigned char *from) {
  uint64_t value;
  memcpy(&value, from, 8);
  return __builtin_bswap64(value);
}

// The types of PostgreSQL that this knows. Others have numbers from 16384 on.
enum {
  PG_BOOL = 16, PG_BYTEA = 17, PG_CHAR = 18, PG_NAME = 19, PG_INT8 = 20, PG_INT2 = 21, PG_INT4 = 23, PG_TEXT = 25, PG_OID = 26, PG_JSON = 114, PG_XML = 142,
  PG_FLOAT4 = 700, PG_FLOAT8 = 701, PG_BPCHAR = 1042, PG_VARCHAR = 1043, PG_DATE = 1082, PG_TIME = 1083, PG_TIMESTAMP = 1114,
  PG_INSTANT = 1184, PG_INTERVAL = 1186, PG_NUMERIC = 1700, PG_UUID = 2950, PG_JSONB = 3802, PG_FIRST_OWN = 16384
};

#pragma GCC visibility push(hidden)

// Numbers in the text that is being put together
static inline void pg_put16(int32_t value) {
  uint16_t bytes = __builtin_bswap16((uint16_t)value);
  put((const char *)&bytes, 2);
}
static inline void pg_put32(int32_t value) {
  uint32_t bytes = __builtin_bswap32((uint32_t)value);
  put((const char *)&bytes, 4);
}
static inline void pg_put64(int64_t value) {
  uint64_t bytes = __builtin_bswap64((uint64_t)value);
  put((const char *)&bytes, 8);
}

// Fills in 4 bytes that were left out before. `at` counts from the start of the text.
static inline void pg_fill32(size_t at, int32_t value) {
  uint32_t bytes = __builtin_bswap32((uint32_t)value);
  memcpy(own->captured + own->captured_start + at, &bytes, 4);
}

int32_t jez_pg_place(void);
void pg_put_query(const Text *text);

// The type of the elements of an array, or 0 for one that isn't known, or that is none.
int32_t jez_pg_element(int32_t type);

typedef struct {
  uint32_t state[8];
  uint64_t length;
  unsigned char block[64];
} Sha256;

void sha256_start(Sha256 *h);
void sha256_add(Sha256 *h, const void *data, size_t size);
void sha256_end(Sha256 *h, unsigned char *result);

// From version 2 on, for databases with other forms of values. A cell is a value as they have it.
typedef enum {
  CELL_NULL, CELL_WHOLE,
  CELL_UNSIGNED,  // `whole` without a sign
  CELL_REAL, CELL_TEXT, CELL_BYTES,
  CELL_MOMENT,    // microseconds since 1970
  CELL_LENGTH     // microseconds
} CellForm;

typedef struct {
  CellForm form;
  int32_t size;
  int64_t whole;
  double real;
  const char *bytes;
} SqlCell;

// The type of PostgreSQL for a field. `kind` is the character that the compiler uses for its type.
int32_t sql_type_for(int32_t kind, bool is_array);
// Writes a value with its size, as a part of a row. Returns false if it doesn't fit the type, and has written `null` then.
bool sql_put_cell(const SqlCell *cell, int32_t kind, bool is_array);
// Writes what is in a cell, for a message.
void sql_show_cell(const SqlCell *cell);

#pragma GCC visibility pop

#endif
