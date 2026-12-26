// The package 'jez.sql': the form of rows, which is the binary format of PostgreSQL, and
// values as text for 'COPY'. Drivers use a part of it through 'jez-sql.h'.

// SHA-256

static const uint32_t sha256_numbers[64] = {
    0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5, 0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174,
    0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da, 0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7, 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967,
    0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85, 0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070,
    0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3, 0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2};

static uint32_t roll_right(uint32_t x, int count) { return x >> count | x << (32 - count); }

static void sha256_block(uint32_t *state, const unsigned char *bytes) {
  uint32_t words[64], s[8];
  for (int i = 0; i < 16; i++) words[i] = pg_get32(bytes + 4 * i);
  for (int i = 16; i < 64; i++) {
    uint32_t a = words[i - 15], b = words[i - 2];
    words[i] = words[i - 16] + (roll_right(a, 7) ^ roll_right(a, 18) ^ a >> 3) + words[i - 7] + (roll_right(b, 17) ^ roll_right(b, 19) ^ b >> 10);
  }
  memcpy(s, state, sizeof s);
  for (int i = 0; i < 64; i++) {
    uint32_t one = s[7] + (roll_right(s[4], 6) ^ roll_right(s[4], 11) ^ roll_right(s[4], 25)) + ((s[4] & s[5]) ^ (~s[4] & s[6])) + sha256_numbers[i] + words[i];
    uint32_t two = (roll_right(s[0], 2) ^ roll_right(s[0], 13) ^ roll_right(s[0], 22)) + ((s[0] & s[1]) ^ (s[0] & s[2]) ^ (s[1] & s[2]));
    memmove(s + 1, s, 7 * sizeof *s);
    s[4] += one;
    s[0] = one + two;
  }
  for (int i = 0; i < 8; i++) state[i] += s[i];
}

void sha256_start(Sha256 *h) {
  *h = (Sha256){.state = {0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a, 0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19}};
}

void sha256_add(Sha256 *h, const void *data, size_t size) {
  const unsigned char *bytes = data;
  while (size > 0) {
    size_t used = h->length % 64, part = size < 64 - used ? size : 64 - used;
    memcpy(h->block + used, bytes, part);
    h->length += part;
    bytes += part;
    size -= part;
    if (h->length % 64 == 0) sha256_block(h->state, h->block);
  }
}

void sha256_end(Sha256 *h, unsigned char *result) {
  uint64_t bits = __builtin_bswap64(h->length * 8);
  static const unsigned char filling[64] = {0x80};
  size_t used = h->length % 64;
  sha256_add(h, filling, used < 56 ? 56 - used : 120 - used);
  sha256_add(h, &bits, 8);
  for (int i = 0; i < 32; i++) result[i] = (unsigned char)(h->state[i / 4] >> (24 - 8 * (i % 4)));
}

// Writing messages

static size_t pg_place(void) { return own->captured_length - own->captured_start; }

void jez_pg_start(void) { jez_begin_text(); }
int32_t jez_pg_place(void) {
  size_t place = pg_place();
  if (place > 0x3fffffff) jez_stop("a message to the database is larger than 1 GB", 45);
  return (int32_t)place;
}
void jez_pg_done(Array *to) {
  memcpy(to + 1, own->captured + own->captured_start, (size_t)to->length);
  leave_text(own);
}

// Starts a message, and returns its place for `jez_pg_end`. The first one of a connection has no kind.
int32_t jez_pg_message(int32_t kind) {
  if (kind != 0) put_char((char)kind);
  int32_t place = jez_pg_place();
  pg_put32(0);
  return place;
}
void jez_pg_end(int32_t place) { pg_fill32((size_t)place, jez_pg_place() - place); }

void jez_pg_put_text(const Text *text) { put(text->bytes, (size_t)text->length); }
void jez_pg_put_byte(int32_t value) { put_char((char)value); }

// Writes a query with '$1' and so on in place of each U+0001.
void pg_put_query(const Text *text) {
  const char *at = text->bytes, *end = at + text->length;
  int32_t number = 0;
  while (at < end) {
    const char *next = memchr(at, 1, (size_t)(end - at));
    if (next == NULL) next = end;
    put(at, (size_t)(next - at));
    if (next < end) {
      put_char('$');
      jez_write_int64(++number);
      next++;
    }
    at = next;
  }
}
Text *jez_sql_shown(const Text *text) {
  jez_begin_text();
  pg_put_query(text);
  return jez_end_text();
}

static const struct { int32_t type, array; const char *name; } pg_types[] = {
    {PG_BOOL, 1000, "boolean"}, {PG_BYTEA, 1001, "bytea"}, {PG_CHAR, 1002, "\"char\""}, {PG_NAME, 1003, "name"}, {PG_INT8, 1016, "bigint"}, {PG_INT2, 1005, "smallint"}, {PG_INT4, 1007, "integer"}, {PG_TEXT, 1009, "text"}, {PG_OID, 1028, "oid"},
    {PG_JSON, 199, "json"}, {PG_XML, 143, "xml"}, {PG_FLOAT4, 1021, "real"}, {PG_FLOAT8, 1022, "double precision"}, {PG_BPCHAR, 1014, "character"}, {PG_VARCHAR, 1015, "character varying"}, {PG_DATE, 1182, "date"}, {PG_TIME, 1183, "time"},
    {PG_TIMESTAMP, 1115, "timestamp"}, {PG_INSTANT, 1185, "timestamp with time zone"}, {PG_INTERVAL, 1187, "interval"}, {PG_NUMERIC, 1231, "numeric"}, {PG_UUID, 2951, "uuid"}, {PG_JSONB, 3807, "jsonb"}, {790, 791, "money"}, {869, 1041, "inet"}, {650, 651, "cidr"}, {1266, 1270, "time with time zone"}, {600, 1017, "point"}, {2278, 0, "void"}, {2249, 2287, "record"}};
enum { PG_TYPE_COUNT = sizeof pg_types / sizeof *pg_types };

int32_t jez_pg_element(int32_t type) {
  for (int i = 0; i < PG_TYPE_COUNT; i++)
    if (pg_types[i].array == type && type != 0) return pg_types[i].type;
  return 0;
}

Text *jez_pg_type_name(int32_t type) {
  jez_begin_text();
  for (int i = 0; i < PG_TYPE_COUNT; i++) {
    if (pg_types[i].type != type && (pg_types[i].array != type || type == 0)) continue;
    put_text(pg_types[i].name);
    if (pg_types[i].type != type) put_text("[]");
    return jez_end_text();
  }
  put_text("a type of its own");
  return jez_end_text();
}

// A value inside the text of an array, in quotes.
void jez_pg_put_element(const Text *text) {
  put_char('"');
  const char *at = text->bytes, *end = at + text->length;
  while (at < end) {
    const char *next = at;
    while (next < end && *next != '"' && *next != '\\') next++;
    put(at, (size_t)(next - at));
    if (next < end) {
      put_char('\\');
      put_char(*next++);
    }
    at = next;
  }
  put_char('"');
}

// Bytes in the text of an array
void jez_pg_put_hex_element(const Array *bytes) {
  static const char digits[] = "0123456789abcdef";
  const unsigned char *b = BYTES(bytes);
  put_text("\"\\\\x");
  for (int32_t i = 0; i < bytes->length; i++) {
    char two[2] = {digits[b[i] >> 4], digits[b[i] & 15]};
    put(two, 2);
  }
  put_char('"');
}

void jez_pg_put_number(int64_t value) { jez_write_int64(value); }
Text *jez_pg_text(void) { return jez_end_text(); }

// Bytes in a row of COPY, where a backslash needs another one
void jez_pg_put_hex_field(const Array *bytes) {
  const unsigned char *b = BYTES(bytes);
  put_text("\\\\x");
  for (int32_t i = 0; i < bytes->length; i++) {
    char two[2] = {"0123456789abcdef"[b[i] >> 4], "0123456789abcdef"[b[i] & 15]};
    put(two, 2);
  }
}

// A value in a row of COPY, where some characters have another meaning.
void jez_pg_put_field(const Text *text) {
  const char *at = text->bytes, *end = at + text->length;
  while (at < end) {
    const char *next = at;
    while (next < end && *next != '\\' && *next != '\n' && *next != '\r' && *next != '\t') next++;
    put(at, (size_t)(next - at));
    if (next < end) {
      char two[2] = {'\\', *next == '\\' ? '\\' : *next == '\n' ? 'n' : *next == '\r' ? 'r' : 't'};
      put(two, 2);
      next++;
    }
    at = next;
  }
}

// Reading rows

static _Thread_local char rows_reason[600];

typedef enum { ROWS_RIGHT, ROWS_NULL, ROWS_TOO_BIG, ROWS_DAMAGED, ROWS_WRONG } RowProblem;

// Lies in an Array[Byte]. The bytes that it points to have to live as long.
typedef struct {
  const unsigned char *at, *end;
  const unsigned char *value;  // the current element of an array
  const unsigned char *items, *items_end;
  int32_t value_size, value_type;
  int32_t items_left;
  int32_t count;    // of the columns
  int32_t fields;
  int32_t problem, failed;  // the first field that was wrong
  int64_t changed;          // what the server says about how many rows there were
  int32_t error, error_size;  // where the last piece has the message of an error, or -1
  int32_t places[];  // for each column, its type, its place from `row` on and its size; and after that the columns for the fields
} Rows;

static inline Rows *rows_of(const Array *rows) { return (Rows *)(rows + 1); }

int32_t jez_sql_size(int32_t columns, int32_t fields) {
  int64_t size = (int64_t)sizeof(Rows) + (3 * (int64_t)columns + fields) * 4;
  return (int32_t)size;
}

// `types` are those of the columns, and `chosen` has the column for each field.
void jez_sql_open(Array *rows, const Array *types, const Array *chosen) {
  Rows *r = rows_of(rows);
  *r = (Rows){.count = types->length, .fields = chosen->length, .failed = -1, .error = -1, .changed = -1};
  memcpy(r->places, types + 1, (size_t)types->length * 4);
  memcpy(r->places + 3 * types->length, chosen + 1, (size_t)chosen->length * 4);
}

void jez_sql_piece(Array *rows, const Array *bytes, int32_t start, int32_t end) {
  Rows *r = rows_of(rows);
  r->at = BYTES(bytes) + start;
  r->end = BYTES(bytes) + end;
  r->error = -1;
}

// Goes to the next row in the piece. Returns false after the last one.
bool jez_sql_next(Array *rows, const Array *bytes) {
  Rows *r = rows_of(rows);
  const unsigned char *at = r->at;
  while (at < r->end && r->problem == 0) {
    int32_t size = (int32_t)pg_get32(at + 1);
    const unsigned char *end = at + 1 + size;
    if (*at != 'D') {
      if (*at == 'C') {
        // The number behind the last space, as in 'INSERT 0 5'
        const unsigned char *text = at + 5;
        int64_t number = -1;
        for (; text < end && *text != 0; text++) number = *text == ' ' ? 0 : *text >= '0' && *text <= '9' && number >= 0 ? number * 10 + (*text - '0') : -1;
        r->changed = number;
      } else if (*at == 'E') {
        r->error = (int32_t)(at + 5 - BYTES(bytes));
        r->error_size = size - 4;
      }
      at = end;
      continue;
    }
    int32_t count = r->count;
    const unsigned char *value = at + 7;
    if (size < 6 || pg_get16(at + 5) != count) {
      r->problem = ROWS_DAMAGED;
      break;
    }
    int32_t *places = r->places + count;
    for (int32_t i = 0; i < count; i++) {
      if (end - value < 4) {
        r->problem = ROWS_DAMAGED;
        break;
      }
      int32_t length = (int32_t)pg_get32(value);
      value += 4;
      places[2 * i] = (int32_t)(value - at);
      places[2 * i + 1] = length;
      if (length > 0) {
        if (end - value < length) {
          r->problem = ROWS_DAMAGED;
          break;
        }
        value += length;
      }
    }
    r->items = at;  // the row, until an array is read
    r->value = at;
    r->at = end;
    return r->problem == 0;
  }
  r->at = at;
  return false;
}

int64_t jez_sql_changed(const Array *rows) { return rows_of(rows)->changed; }
int32_t jez_sql_error(const Array *rows) { return rows_of(rows)->error; }
int32_t jez_sql_error_size(const Array *rows) { return rows_of(rows)->error_size; }
int32_t jez_sql_problem(const Array *rows) { return rows_of(rows)->problem; }
int32_t jez_sql_failed(const Array *rows) { return rows_of(rows)->failed; }
int32_t jez_sql_failed_type(const Array *rows) { return rows_of(rows)->value_type; }
bool jez_sql_is_right(const Array *rows) { return rows_of(rows)->problem == 0; }

typedef struct { const unsigned char *bytes; int32_t size, type; } Column;

static void rows_fail(Rows *r, RowProblem problem, int32_t field, int32_t type) {
  if (r->problem != 0) return;
  r->problem = problem;
  if (field >= 0 || r->failed < 0) r->failed = field;
  r->value_type = type;
}

// A field from 0 on, or -1 for the current element of an array. The size is -1 for `null`.
static inline Column column_of(const Rows *r, int32_t field) {
  if (field < 0) return (Column){r->value, r->value_size, r->value_type};
  int32_t column = r->places[3 * r->count + field];
  const int32_t *place = r->places + r->count + 2 * column;
  return (Column){r->items + place[0], place[1], r->places[column]};
}

// The same for a value that has to be there, with at least this many bytes.
static inline Column needed_column(Rows *r, int32_t field, int32_t size) {
  static const unsigned char nothing[16];
  Column column = column_of(r, field);
  if (__builtin_expect(column.size >= size, 1)) return column;
  rows_fail(r, column.size < 0 ? ROWS_NULL : ROWS_DAMAGED, field, column.type);
  return (Column){nothing, 0, column.type};
}

// Whether the query has a column for the field. It can do without if the field has a default value.
bool jez_sql_has(const Array *rows, int32_t field) { return rows_of(rows)->places[3 * rows_of(rows)->count + field] >= 0; }

// Whether all of these fields are `null`, as on the empty side of an outer join.
bool jez_sql_are_null(const Array *rows, int32_t from, int32_t to) {
  for (int32_t field = from; field < to; field++)
    if (jez_sql_has(rows, field) && column_of(rows_of(rows), field).size >= 0) return false;
  return true;
}

bool jez_sql_is_null(const Array *rows, int32_t field) { return column_of(rows_of(rows), field).size < 0; }

// A numeric: digits to the base 10,000, the place of the first one, the sign, and how many digits are behind the point.
static bool pg_exact(Column column, bool *is_negative, Exact *size, int32_t *scale) {
  if (column.size < 8) return false;
  int32_t count = pg_get16(column.bytes), weight = (int16_t)pg_get16(column.bytes + 2), sign = pg_get16(column.bytes + 4);
  *scale = pg_get16(column.bytes + 6);
  *is_negative = sign == 0x4000;
  *size = 0;
  if ((sign != 0 && sign != 0x4000) || column.size < 8 + 2 * count) return false;
  // Zeros at the end can be left out if there is no room for them.
  while (*scale > EXACT_DIGITS) (*scale)--;
  Exact most = exact_power(EXACT_DIGITS);
  for (int32_t place = weight; place >= -((*scale + 3) / 4); place--) {
    int32_t index = weight - place;
    uint32_t digits = index < count ? pg_get16(column.bytes + 8 + 2 * index) : 0;
    int32_t kept = place >= 0 ? 4 : *scale + 4 * place + 4;
    if (kept > 4) kept = 4;
    uint32_t power = (uint32_t)exact_power(4 - kept);
    if (digits % power != 0) return false;
    digits /= power;
    uint32_t shift = (uint32_t)exact_power(kept);
    if (*size > (most - 1 - digits) / shift) return false;
    *size = *size * shift + digits;
  }
  // Digits behind the last one that has room
  for (int32_t index = weight + (*scale + 3) / 4 + 1; index < count; index++)
    if (index >= 0 && pg_get16(column.bytes + 8 + 2 * index) != 0) return false;
  return true;
}

static int64_t pg_whole(Rows *r, Column column, int32_t field) {
  switch (column.type) {
    case PG_INT4: if (column.size == 4) return (int32_t)pg_get32(column.bytes); break;
    case PG_INT8: if (column.size == 8) return (int64_t)pg_get64(column.bytes); break;
    case PG_INT2: if (column.size == 2) return (int16_t)pg_get16(column.bytes); break;
    case PG_OID: if (column.size == 4) return pg_get32(column.bytes); break;
    case PG_NUMERIC: {
      bool is_negative;
      Exact size;
      int32_t scale;
      bool is_right = pg_exact(column, &is_negative, &size, &scale);
      if (is_right && size % exact_power(scale) == 0) {
        size /= exact_power(scale);
        if (size <= (Exact)INT64_MAX + is_negative) return is_negative ? (int64_t)-(uint64_t)size : (int64_t)size;
      }
      rows_fail(r, ROWS_TOO_BIG, field, column.type);
      return 0;
    }
  }
  rows_fail(r, ROWS_DAMAGED, field, column.type);
  return 0;
}

// `bits` is the size of the type in jez, and is negative for one without a sign.
int64_t jez_sql_whole(Array *rows, int32_t field, int32_t bits) {
  Rows *r = rows_of(rows);
  Column column = needed_column(r, field, 1);
  if (column.size == 0) return 0;
  int64_t value = pg_whole(r, column, field);
  if (bits == 64) return value;
  bool fits = bits > 0 ? value >= -((int64_t)1 << (bits - 1)) && value < (int64_t)1 << (bits - 1) : value >= 0 && (bits == -64 || value < (int64_t)1 << -bits);
  if (__builtin_expect(!fits, 0)) rows_fail(r, ROWS_TOO_BIG, field, column.type);
  return value;
}

double jez_sql_real(Array *rows, int32_t field) {
  Rows *r = rows_of(rows);
  Column column = needed_column(r, field, 1);
  if (column.type == PG_FLOAT8 && column.size == 8) {
    uint64_t bits = pg_get64(column.bytes);
    double value;
    memcpy(&value, &bits, 8);
    return value;
  }
  if (column.type == PG_FLOAT4 && column.size == 4) {
    uint32_t bits = pg_get32(column.bytes);
    float value;
    memcpy(&value, &bits, 4);
    return value;
  }
  if (column.size == 0) return 0;
  if (column.type != PG_NUMERIC) return (double)pg_whole(r, column, field);
  // Its text has the nearest number.
  if (column.size < 8) return 0;
  int32_t count = pg_get16(column.bytes), weight = (int16_t)pg_get16(column.bytes + 2), sign = pg_get16(column.bytes + 4);
  if (sign == 0xC000) return NAN;
  if (sign == 0xD000) return INFINITY;
  if (sign == 0xF000) return -INFINITY;
  char text[128];
  size_t used = 0;
  // More digits than these can't matter, except that there are some.
  int32_t shown = count < 25 ? count : 25;
  if (column.size < 8 + 2 * count) shown = 0;
  if (sign != 0) text[used++] = '-';
  text[used++] = '0';
  for (int32_t i = 0; i < shown; i++) used += (size_t)snprintf(text + used, sizeof text - used, "%04u", pg_get16(column.bytes + 8 + 2 * i) % 10000);
  if (shown < count) text[used++] = '1';
  snprintf(text + used, sizeof text - used, "e%d", 4 * (weight - shown + 1) - (shown < count));
  return strtod(text, NULL);
}

bool jez_sql_flag(Array *rows, int32_t field) { return needed_column(rows_of(rows), field, 1).bytes[0] != 0; }

static Text *pg_text(const char *bytes, int32_t size) {
  // The server only sends UTF-8, but nothing here may depend on that.
  return readable_text(bytes, (size_t)size);
}

Text *jez_sql_text(Array *rows, int32_t field) {
  Rows *r = rows_of(rows);
  Column column = needed_column(r, field, 0);
  if (column.type == PG_UUID && column.size == 16) {
    char text[36], *to = text;
    for (int i = 0; i < 16; i++) {
      if (i == 4 || i == 6 || i == 8 || i == 10) *to++ = '-';
      *to++ = "0123456789abcdef"[column.bytes[i] >> 4];
      *to++ = "0123456789abcdef"[column.bytes[i] & 15];
    }
    return text_of(text, sizeof text);
  }
  // The binary format of jsonb starts with its version.
  bool has_version = column.type == PG_JSONB && column.size > 0 && column.bytes[0] == 1;
  return pg_text((const char *)column.bytes + has_version, column.size - has_version);
}

int32_t jez_sql_bytes_size(Array *rows, int32_t field) { return needed_column(rows_of(rows), field, 0).size; }
void jez_sql_bytes(Array *rows, int32_t field, Array *to) { memcpy(to + 1, needed_column(rows_of(rows), field, 0).bytes, (size_t)to->length); }

// For `jez_decimal_high` and the others.
void jez_sql_exact(Array *rows, int32_t field) {
  Rows *r = rows_of(rows);
  Column column = needed_column(r, field, 1);
  exact_give(false, 0, 0);
  if (column.size == 0) return;
  if (column.type != PG_NUMERIC) {
    int64_t value = pg_whole(r, column, field);
    exact_give(value < 0, value < 0 ? -(Exact)value & ~(uint64_t)0 : (Exact)value, 0);
    return;
  }
  bool is_negative;
  Exact size;
  int32_t scale;
  if (!pg_exact(column, &is_negative, &size, &scale)) rows_fail(r, ROWS_TOO_BIG, field, column.type);
  else exact_give(is_negative, size, scale);
}

enum { DAYS_TO_2000 = 10957 };

// Days since 1970
int64_t jez_sql_days(Array *rows, int32_t field) {
  Rows *r = rows_of(rows);
  Column column = needed_column(r, field, 4);
  if (column.size == 0) return 0;
  int32_t days = (int32_t)pg_get32(column.bytes);
  // 'infinity', or a year that `Date` doesn't have
  if (days == INT32_MIN || days == INT32_MAX || days > 2921939 || days < -4371587) rows_fail(r, ROWS_TOO_BIG, field, column.type);
  return (int64_t)days + DAYS_TO_2000;
}

// Microseconds: of the day, or since 1970
int64_t jez_sql_micros(Array *rows, int32_t field) {
  Rows *r = rows_of(rows);
  Column column = needed_column(r, field, 8);
  if (column.size == 0) return 0;
  int64_t micros = (int64_t)pg_get64(column.bytes);
  if (column.type == PG_TIME) {
    if (micros >= 86400000000) rows_fail(r, ROWS_TOO_BIG, field, column.type);  // '24:00'
    return micros;
  }
  if (micros > 252455616000000000 || micros < -377705116800000000) {
    rows_fail(r, ROWS_TOO_BIG, field, column.type);
    return 0;
  }
  return micros + (int64_t)DAYS_TO_2000 * 86400000000;
}

// The parts of an interval: 0 months, 1 days, 2 microseconds
int64_t jez_sql_length(Array *rows, int32_t field, int32_t part) {
  Column column = needed_column(rows_of(rows), field, 16);
  if (column.size == 0) return 0;
  return part == 0 ? (int32_t)pg_get32(column.bytes + 12) : part == 1 ? (int32_t)pg_get32(column.bytes + 8) : (int64_t)pg_get64(column.bytes);
}

// Starts to read an array, and returns how many elements it has.
int32_t jez_sql_items(Array *rows, int32_t field) {
  Rows *r = rows_of(rows);
  Column column = needed_column(r, field, 12);
  if (column.size == 0) return 0;
  int32_t dimensions = (int32_t)pg_get32(column.bytes);
  r->value_type = (int32_t)pg_get32(column.bytes + 8);
  if (dimensions == 0) return 0;
  if (dimensions != 1 || column.size < 20) {
    if (r->problem == 0) snprintf(rows_reason, sizeof rows_reason, "it has an array of %d dimensions, and only one is possible", dimensions);
    rows_fail(r, ROWS_WRONG, field, column.type);
    return 0;
  }
  r->value = column.bytes + 20;
  r->items_end = column.bytes + column.size;
  r->value_size = 0;
  r->items_left = (int32_t)pg_get32(column.bytes + 12);
  // Each one takes at least the 4 bytes of its size.
  if (r->items_left < 0 || r->items_left > (column.size - 20) / 4) {
    rows_fail(r, ROWS_DAMAGED, field, column.type);
    return 0;
  }
  r->failed = field;
  return r->items_left;
}

bool jez_sql_next_item(Array *rows) {
  Rows *r = rows_of(rows);
  if (r->items_left == 0 || r->problem != 0) {
    if (r->problem == 0) r->failed = -1;
    return false;
  }
  r->items_left--;
  if (r->value_size > 0) r->value += r->value_size;
  int32_t size = r->items_end - r->value < 4 ? INT32_MAX : (int32_t)pg_get32(r->value);
  if (size > 0 && r->items_end - r->value - 4 < size) {
    rows_fail(r, ROWS_DAMAGED, -1, r->value_type);
    return false;
  }
  r->value += 4;
  r->value_size = size;
  return true;
}

// Rows are read while nothing else uses the bytes.
void jez_sql_keep(const Array *bytes) { (void)bytes; }

// Says what is wrong with the value of a field. The text is only there until this thread does something else.
void jez_sql_fail(Array *rows, int32_t field, const Text *reason) {
  Rows *r = rows_of(rows);
  if (r->problem != 0) return;
  rows_fail(r, ROWS_WRONG, field, column_of(r, field).type);
  snprintf(rows_reason, sizeof rows_reason, "%.*s", (int)(reason->length < 590 ? reason->length : 590), reason->bytes);
}
Text *jez_sql_reason(void) { return readable_text(rows_reason, strlen(rows_reason)); }

// The SHA-256 of a text, without what Windows adds to the ends of lines.
Text *jez_sql_digest(const Text *text) {
  unsigned char result[32];
  char hex[65];
  Sha256 h;
  sha256_start(&h);
  for (int32_t i = 0; i < text->length; i++) if (text->bytes[i] != '\r') sha256_add(&h, text->bytes + i, 1);
  sha256_end(&h, result);
  for (int i = 0; i < 32; i++) snprintf(hex + 2 * i, 3, "%02x", result[i]);
  return text_of(hex, 64);
}
