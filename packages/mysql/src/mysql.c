// The package 'mysql': the packets of MySQL's protocol, and what proves a password.
//
// Nothing here waits. Packets are put together like texts, with `put`. All numbers have their lowest byte first.

#include "jez.h"
#include "jez-sql.h"

// Writing

void jez_mysql_put_number(int64_t value, int32_t size) { put((const char *)&value, (size_t)size); }
void jez_mysql_put_real(double value) { put((const char *)&value, 8); }
void jez_mysql_put_text(const Text *text) { put(text->bytes, (size_t)text->length); }
void jez_mysql_put_bytes(const Array *bytes) { put((const char *)(bytes + 1), (size_t)bytes->length); }

static void put_size(uint64_t size) {
  if (size < 251) put_char((char)size);
  else if (size < 65536) {
    put_char((char)0xfc);
    jez_mysql_put_number((int64_t)size, 2);
  } else if (size < 16777216) {
    put_char((char)0xfd);
    jez_mysql_put_number((int64_t)size, 3);
  } else {
    put_char((char)0xfe);
    jez_mysql_put_number((int64_t)size, 8);
  }
}
void jez_mysql_put_sized(const Text *text) {
  put_size((uint64_t)text->length);
  put(text->bytes, (size_t)text->length);
}
void jez_mysql_put_sized_bytes(const Array *bytes) {
  put_size((uint64_t)bytes->length);
  jez_mysql_put_bytes(bytes);
}

// Each U+0001 stands for a value, which MySQL writes as '?'.
void jez_mysql_put_query(const Text *text) {
  const char *at = text->bytes, *end = at + text->length;
  while (at < end) {
    const char *next = memchr(at, 1, (size_t)(end - at));
    put(at, (size_t)((next == NULL ? end : next) - at));
    if (next == NULL) break;
    put_char('?');
    at = next + 1;
  }
}

enum { MOST = 0xffffff };

// Fills in the header of a packet that has 4 bytes for it. A longer one is made of several, and then this
// returns how many bytes `jez_mysql_split` needs for them.
int32_t jez_mysql_frame(Array *bytes, int32_t number) {
  int64_t size = bytes->length - 4;
  if (size >= MOST) return (int32_t)(bytes->length + size / MOST * 4);
  unsigned char *header = (unsigned char *)(bytes + 1);
  header[0] = (unsigned char)size;
  header[1] = (unsigned char)(size >> 8);
  header[2] = (unsigned char)(size >> 16);
  header[3] = (unsigned char)number;
  return 0;
}
void jez_mysql_split(const Array *bytes, Array *to) {
  const unsigned char *from = (const unsigned char *)(bytes + 1) + 4;
  unsigned char *at = (unsigned char *)(to + 1);
  int64_t left = bytes->length - 4;
  for (int number = 0; left >= 0; number++) {
    int64_t size = left < MOST ? left : MOST;
    at[0] = (unsigned char)size;
    at[1] = (unsigned char)(size >> 8);
    at[2] = (unsigned char)(size >> 16);
    at[3] = (unsigned char)number;
    memcpy(at + 4, from, (size_t)size);
    at += 4 + size;
    from += size;
    left = size == MOST ? left - size : -1;
  }
}

// Reading. All functions get the bytes, and positions in them that jez knows to be right.

static unsigned char *bytes_of(const Array *bytes) { return (unsigned char *)(bytes + 1); }

static uint64_t number_at(const unsigned char *at, int size) {
  uint64_t value = 0;
  for (int i = 0; i < size; i++) value |= (uint64_t)at[i] << 8 * i;
  return value;
}

int64_t jez_mysql_number(const Array *bytes, int32_t at, int32_t size) {
  return at + size > bytes->length ? 0 : (int64_t)number_at(bytes_of(bytes) + at, size);
}

// Reads a size of 1, 3, 4 or 9 bytes. Returns false if it isn't there completely. Null has the size -1.
static bool size_at(const unsigned char **at, const unsigned char *end, int64_t *size) {
  if (*at >= end) return false;
  int first = *(*at)++, more = first < 251 ? 0 : first == 0xfc ? 2 : first == 0xfd ? 3 : first == 0xfe ? 8 : 0;
  if (end - *at < more) return false;
  *size = first == 251 ? -1 : more == 0 ? first : (int64_t)number_at(*at, more);
  *at += more;
  return true;
}
// Such a size in an answer, and what comes behind it.
int64_t jez_mysql_size(const Array *bytes, int32_t at) {
  const unsigned char *from = bytes_of(bytes) + at;
  int64_t size = 0;
  size_at(&from, bytes_of(bytes) + bytes->length, &size);
  return size;
}
int32_t jez_mysql_after(const Array *bytes, int32_t at) {
  int64_t size;
  const unsigned char *from = bytes_of(bytes) + at;
  size_at(&from, bytes_of(bytes) + bytes->length, &size);
  return (int32_t)(from - bytes_of(bytes));
}

Text *jez_mysql_text(const Array *bytes, int32_t from, int32_t to) {
  return to <= from ? text_of("", 0) : readable_text((const char *)bytes_of(bytes) + from, (size_t)(to - from));
}
// Where the next byte 0 is, or `end`
int32_t jez_mysql_zero(const Array *bytes, int32_t at, int32_t end) {
  while (at < end && bytes_of(bytes)[at] != 0) at++;
  return at;
}
void jez_mysql_copy(const Array *bytes, int32_t from, Array *to) { memcpy(to + 1, bytes_of(bytes) + from, (size_t)to->length); }
bool jez_mysql_is_same(const Array *a, const Array *b) { return a == b; }

bool jez_mysql_has(const Array *a, const Array *b) { return a->length == b->length && memcmp(a + 1, b + 1, (size_t)a->length) == 0; }

// How many bytes the packet at `at` needs, as far as that is known.
int32_t jez_mysql_needs(const Array *bytes, int32_t at, int32_t end) {
  int64_t from = at;
  while (end - from >= 4) {
    int64_t size = (int64_t)number_at(bytes_of(bytes) + from, 3);
    from += 4 + size;
    if (size < MOST) return from - at > INT32_MAX ? INT32_MAX : (int32_t)(from - at);
  }
  return from - at + 4 > INT32_MAX ? INT32_MAX : (int32_t)(from - at + 4);
}

// Returns 0 if the packet isn't there completely. Otherwise, the lower half has the bytes that it takes, and the upper
// half the size of its content, which starts at `at + 4`. A long one is put together there first.
int64_t jez_mysql_packet(Array *bytes, int32_t at, int32_t end) {
  int32_t total = jez_mysql_needs(bytes, at, end);
  if (end - at < 4 || total > end - at) return 0;
  unsigned char *start = bytes_of(bytes) + at, *from = start, *to = start + 4;
  int64_t size;
  do {
    size = (int64_t)number_at(from, 3);
    if (from != start) memmove(to, from + 4, (size_t)size);
    to += size;
    from += 4 + size;
  } while (size == MOST);
  return (int64_t)(to - start - 4) << 32 | total;
}

// The names of the parts are those of the protocol: catalog, schema, table, org_table, name, org_name.
static bool skip_parts(const unsigned char **at, const unsigned char *end, int count, int64_t *size) {
  for (int i = 0; i < count; i++) {
    if (!size_at(at, end, size) || *size < 0 || *size > end - *at) return false;
    if (i < count - 1) *at += *size;
  }
  return true;
}
Text *jez_mysql_column_name(const Array *bytes, int32_t from, int32_t to) {
  const unsigned char *at = bytes_of(bytes) + from;
  int64_t size;
  return skip_parts(&at, bytes_of(bytes) + to, 5, &size) ? readable_text((const char *)at, (size_t)size) : text_of("", 0);
}
// The type, 256 for a number without a sign, 512 for bytes, 1024 for a part of the primary key, and 2048 if the server
// counts it up
int32_t jez_mysql_column(const Array *bytes, int32_t from, int32_t to) {
  const unsigned char *at = bytes_of(bytes) + from, *end = bytes_of(bytes) + to;
  int64_t size;
  if (!skip_parts(&at, end, 6, &size) || end - at - size < 11) return 0;
  at += size + 1;
  int flags = (int)number_at(at + 7, 2);
  return at[6] | (flags & 0x20 ? 256 : 0) | (number_at(at, 2) == 63 ? 512 : 0) | (flags & 2 ? 1024 : 0) | (flags & 0x200 ? 2048 : 0);
}

static int64_t days_of(int64_t year, int month, int day) {
  year -= month <= 2;
  int64_t era = year / 400, of_era = year - era * 400;
  int64_t of_year = (153 * (month + (month > 2 ? -3 : 9)) + 2) / 5 + day - 1;
  return era * 146097 + of_era * 365 + of_era / 4 - of_era / 100 + of_year - 719468;
}

// Reads one value, and goes behind it. `type` is from `jez_mysql_column`.
static bool cell_from(const unsigned char **at, const unsigned char *end, int type, bool is_binary, SqlCell *cell) {
  int kind = type & 255;
  bool is_unsigned = (type & 256) != 0;
  int whole = kind == 1 ? 1 : kind == 2 || kind == 13 ? 2 : kind == 3 || kind == 9 ? 4 : kind == 8 ? 8 : 0;
  if (is_binary && (whole > 0 || kind == 4 || kind == 5)) {
    int size = whole > 0 ? whole : kind == 4 ? 4 : 8;
    if (end - *at < size) return false;
    uint64_t bits = number_at(*at, size);
    *at += size;
    if (whole > 0) {
      int shift = 64 - 8 * size;
      *cell = (SqlCell){.form = is_unsigned || kind == 13 ? CELL_UNSIGNED : CELL_WHOLE, .whole = is_unsigned || kind == 13 ? (int64_t)bits : (int64_t)(bits << shift) >> shift};
    } else if (kind == 4) {
      float value;
      uint32_t half = (uint32_t)bits;
      memcpy(&value, &half, 4);
      // The Double with the same digits, as MySQL shows it
      char text[32];
      snprintf(text, sizeof text, "%.6g", (double)value);
      if (strtof(text, NULL) != value) snprintf(text, sizeof text, "%.9g", (double)value);
      *cell = (SqlCell){.form = CELL_REAL, .real = strtod(text, NULL)};
    } else {
      cell->form = CELL_REAL;
      memcpy(&cell->real, &bits, 8);
    }
    return true;
  }
  int64_t size;
  if (!size_at(at, end, &size) || size > end - *at) return false;
  if (size < 0) {
    *cell = (SqlCell){.form = CELL_NULL};
    return true;
  }
  const unsigned char *from = *at;
  *at += size;
  if (is_binary && (kind == 7 || kind == 10 || kind == 12)) {
    if (size != 0 && size != 4 && size != 7 && size != 11) return false;
    int month = size > 0 ? from[2] : 0, day = size > 0 ? from[3] : 0;
    // MySQL has days that aren't any, such as the 0th.
    if (month == 0 || day == 0) *cell = (SqlCell){.form = CELL_TEXT, .bytes = "a date with zeros", .size = 17};
    else {
      int64_t micros = days_of((int64_t)number_at(from, 2), month, day) * 86400;
      if (size > 4) micros += from[4] * 3600 + from[5] * 60 + from[6];
      micros = micros * 1000000 + (size > 7 ? (int64_t)number_at(from + 7, 4) : 0);
      *cell = (SqlCell){.form = CELL_MOMENT, .whole = micros};
    }
  } else if (is_binary && kind == 11) {
    if (size != 0 && size != 8 && size != 12) return false;
    int64_t micros = 0;
    if (size > 0) {
      micros = ((int64_t)number_at(from + 1, 4) * 86400 + from[5] * 3600 + from[6] * 60 + from[7]) * 1000000 + (size > 8 ? (int64_t)number_at(from + 8, 4) : 0);
      if (from[0] == 1) micros = -micros;
    }
    *cell = (SqlCell){.form = CELL_LENGTH, .whole = micros};
  } else if (whole > 0 || kind == 4 || kind == 5) {
    char text[64];
    if (size >= (int64_t)sizeof text) return false;
    memcpy(text, from, (size_t)size);
    text[size] = 0;
    if (whole > 0) *cell = (SqlCell){.form = is_unsigned ? CELL_UNSIGNED : CELL_WHOLE, .whole = is_unsigned ? (int64_t)strtoull(text, NULL, 10) : strtoll(text, NULL, 10)};
    else *cell = (SqlCell){.form = CELL_REAL, .real = strtod(text, NULL)};
  } else {
    bool is_text = kind == 0 || kind == 246 || kind == 245 || kind == 7 || kind == 10 || kind == 11 || kind == 12 || (kind != 16 && kind != 255 && (type & 512) == 0);
    *cell = (SqlCell){.form = is_text ? CELL_TEXT : CELL_BYTES, .bytes = (const char *)from, .size = (int32_t)size};
  }
  return true;
}

static bool cells_from(const unsigned char *at, const unsigned char *end, const int32_t *types, int32_t count, bool is_binary, SqlCell *cells) {
  const unsigned char *nulls = at + 1;
  if (is_binary) {
    if (end - at < 1 + (count + 9) / 8) return false;
    at += 1 + (count + 9) / 8;
  }
  for (int32_t i = 0; i < count; i++) {
    if (is_binary && nulls[(i + 2) / 8] >> (i + 2) % 8 & 1) cells[i] = (SqlCell){.form = CELL_NULL};
    else if (!cell_from(&at, end, types[i], is_binary, &cells[i])) return false;
  }
  return true;
}

enum { MORE = 0, OVER = 1, FAILED = 2, MISFIT = 3, STRANGE = 4 };

// Adds rows to the text that is being put together, until there are no more bytes or no more rows. Returns where it has
// stopped. `state` has the reason, how many rows are still wanted, and the field that
// doesn't fit with the place of its row. Rows that nobody
// wants are left out.
int32_t jez_mysql_rows(Array *bytes, int32_t at, int32_t end, const Array *types, const Array *columns, const Array *kinds, bool is_binary, Array *state) {
  int32_t *told = (int32_t *)(state + 1), count = types->length;
  const int32_t *type = (const int32_t *)(types + 1), *from = (const int32_t *)(columns + 1), *kind = (const int32_t *)(kinds + 1);
  SqlCell few[32], *cells = count <= 32 ? few : malloc((size_t)count * sizeof *cells);
  if (cells == NULL) out_of_memory();
  told[0] = MORE;
  while (true) {
    int64_t packet = jez_mysql_packet(bytes, at, end);
    if (packet == 0) break;
    int32_t size = (int32_t)(packet >> 32);
    const unsigned char *row = bytes_of(bytes) + at + 4;
    if (size == 0) told[0] = STRANGE;
    else if (row[0] == 0xff) told[0] = FAILED;
    else if (row[0] == 0xfe && size < 9) told[0] = OVER;
    if (told[0] != MORE) break;
    if (told[1] > 0) {
      if (!cells_from(row, row + size, type, count, is_binary, cells)) {
        told[0] = STRANGE;
        break;
      }
      size_t start = own->captured_length;
      put_char('D');
      int32_t place = jez_pg_place();
      pg_put32(0);
      pg_put16(columns->length);
      for (int32_t i = 0; i < columns->length && told[0] == MORE; i++) {
        SqlCell cell = cells[from[i]];
        int32_t wanted = kind[i] % 256;
        // Some functions give texts as bytes.
        if (cell.form == CELL_BYTES && (wanted == 's' || wanted == 'e' || wanted == 'j' || kind[i] >= 256) && is_utf8((const unsigned char *)cell.bytes, cell.size)) cell.form = CELL_TEXT;
        if (!sql_put_cell(&cell, wanted, kind[i] >= 256)) {
          told[0] = MISFIT;
          told[2] = i;
          told[3] = at;
        }
      }
      if (told[0] == MISFIT) {
        own->captured_length = start;
        at += (int32_t)(packet & INT32_MAX);
        break;
      }
      pg_fill32((size_t)place, jez_pg_place() - place);
      told[1]--;
    }
    at += (int32_t)(packet & INT32_MAX);
  }
  if (cells != few) free(cells);
  return at;
}

// What is in a column of the row at `at`, for a message.
Text *jez_mysql_found(const Array *bytes, int32_t at, const Array *types, int32_t column, bool is_binary) {
  int32_t count = types->length;
  SqlCell *cells = calloc((size_t)count, sizeof *cells);
  if (cells == NULL) out_of_memory();
  const unsigned char *row = bytes_of(bytes) + at + 4;
  int64_t size = (int64_t)number_at(row - 4, 3);
  if (row + size <= bytes_of(bytes) + bytes->length) cells_from(row, row + size, (const int32_t *)(types + 1), count, is_binary, cells);
  jez_begin_text();
  sql_show_cell(&cells[column]);
  free(cells);
  return jez_end_text();
}

// 'PT-5400S' as '-01:30:00'. A text with days or months stays as it is.
Text *jez_mysql_length(const Text *text) {
  const char *at = text->bytes, *end = at + text->length;
  jez_begin_text();
  if (text->length < 4 || at[1] != 'T') put(at, (size_t)text->length);
  else {
    at += 2;
    if (*at == '-') put_char(*at++);
    long long seconds = strtoll(at, NULL, 10);
    char shown[48];
    snprintf(shown, sizeof shown, "%02lld:%02lld:%02lld", seconds / 3600, seconds / 60 % 60, seconds % 60);
    put_text(shown);
    while (at < end && *at != '.' && *at != 'S') at++;
    put(at, (size_t)(end - at - 1));
  }
  return jez_end_text();
}

// '%40' stands for a '@'.
Text *jez_mysql_decoded(const Text *text) {
  jez_begin_text();
  for (int32_t i = 0; i < text->length; i++) {
    char c = text->bytes[i];
    if (c == '%' && i + 2 < text->length && hex_digit(text->bytes[i + 1]) >= 0 && hex_digit(text->bytes[i + 2]) >= 0) {
      put_char((char)(hex_digit(text->bytes[i + 1]) << 4 | hex_digit(text->bytes[i + 2])));
      i += 2;
    } else put_char(c);
  }
  return jez_end_text();
}

// Passwords

typedef struct {
  uint32_t state[5];
  uint64_t length;
  unsigned char block[64];
} Sha1;

static uint32_t roll_left(uint32_t x, int count) { return x << count | x >> (32 - count); }

static void sha1_block(Sha1 *h) {
  uint32_t words[80], a = h->state[0], b = h->state[1], c = h->state[2], d = h->state[3], e = h->state[4];
  for (int i = 0; i < 16; i++) words[i] = (uint32_t)h->block[4 * i] << 24 | (uint32_t)h->block[4 * i + 1] << 16 | (uint32_t)h->block[4 * i + 2] << 8 | h->block[4 * i + 3];
  for (int i = 16; i < 80; i++) words[i] = roll_left(words[i - 3] ^ words[i - 8] ^ words[i - 14] ^ words[i - 16], 1);
  for (int i = 0; i < 80; i++) {
    uint32_t mixed = i < 20 ? ((b & c) | (~b & d)) + 0x5a827999 : i < 40 ? (b ^ c ^ d) + 0x6ed9eba1 : i < 60 ? ((b & c) | (b & d) | (c & d)) + 0x8f1bbcdc : (b ^ c ^ d) + 0xca62c1d6;
    uint32_t all = roll_left(a, 5) + mixed + e + words[i];
    e = d;
    d = c;
    c = roll_left(b, 30);
    b = a;
    a = all;
  }
  h->state[0] += a;
  h->state[1] += b;
  h->state[2] += c;
  h->state[3] += d;
  h->state[4] += e;
}
static void sha1_start(Sha1 *h) { *h = (Sha1){.state = {0x67452301, 0xefcdab89, 0x98badcfe, 0x10325476, 0xc3d2e1f0}}; }
static void sha1_add(Sha1 *h, const void *data, size_t size) {
  const unsigned char *bytes = data;
  for (size_t i = 0; i < size; i++) {
    h->block[h->length++ % 64] = bytes[i];
    if (h->length % 64 == 0) sha1_block(h);
  }
}
static void sha1_end(Sha1 *h, unsigned char *result) {
  uint64_t bits = h->length * 8;
  sha1_add(h, "\x80", 1);
  while (h->length % 64 != 56) sha1_add(h, "", 1);
  unsigned char size[8];
  for (int i = 0; i < 8; i++) size[i] = (unsigned char)(bits >> (56 - 8 * i));
  sha1_add(h, size, 8);
  for (int i = 0; i < 20; i++) result[i] = (unsigned char)(h->state[i / 4] >> (24 - 8 * (i % 4)));
}

static void sha1_of(const void *a, size_t a_size, const void *b, size_t b_size, unsigned char *result) {
  Sha1 h;
  sha1_start(&h);
  sha1_add(&h, a, a_size);
  sha1_add(&h, b, b_size);
  sha1_end(&h, result);
}
static void sha256_of(const void *a, size_t a_size, const void *b, size_t b_size, unsigned char *result) {
  Sha256 h;
  sha256_start(&h);
  sha256_add(&h, a, a_size);
  sha256_add(&h, b, b_size);
  sha256_end(&h, result);
}

// Writes the proof for 'mysql_native_password', or with `is_new` for 'caching_sha2_password'. `salt` is what the server
// has chosen for this connection.
void jez_mysql_put_proof(const Text *password, const Array *salt, bool is_new) {
  unsigned char once[32], twice[32], mixed[32];
  size_t size = is_new ? 32 : 20;
  if (is_new) {
    sha256_of(password->bytes, (size_t)password->length, "", 0, once);
    sha256_of(once, 32, "", 0, twice);
    sha256_of(twice, 32, salt + 1, (size_t)salt->length, mixed);
  } else {
    sha1_of(password->bytes, (size_t)password->length, "", 0, once);
    sha1_of(once, 20, "", 0, twice);
    sha1_of(salt + 1, (size_t)salt->length, twice, 20, mixed);
  }
  for (size_t i = 0; i < size; i++) put_char((char)(once[i] ^ mixed[i]));
}

// Numbers of up to 4096 bits for RSA, with the lowest 32 bits first
enum { LIMBS = 129 };
typedef struct { uint32_t at[LIMBS]; } Large;

static bool is_less(const Large *a, const Large *b) {
  for (int i = LIMBS - 1; i >= 0; i--) if (a->at[i] != b->at[i]) return a->at[i] < b->at[i];
  return false;
}
// a = (a + b) % n, where both are less than n.
static void add_large(Large *a, const Large *b, const Large *n) {
  uint64_t carry = 0;
  for (int i = 0; i < LIMBS; i++) {
    carry += (uint64_t)a->at[i] + b->at[i];
    a->at[i] = (uint32_t)carry;
    carry >>= 32;
  }
  if (is_less(a, n)) return;
  int64_t borrow = 0;
  for (int i = 0; i < LIMBS; i++) {
    borrow += (int64_t)a->at[i] - n->at[i];
    a->at[i] = (uint32_t)borrow;
    borrow >>= 32;
  }
}
static Large times_large(const Large *a, const Large *b, const Large *n, int bits) {
  Large result = {0};
  for (int i = bits - 1; i >= 0; i--) {
    Large same = result;
    add_large(&result, &same, n);
    if (a->at[i / 32] >> i % 32 & 1) add_large(&result, b, n);
  }
  return result;
}
static Large large_from(const unsigned char *bytes, int size) {
  Large result = {0};
  for (int i = 0; i < size; i++) result.at[i / 4] |= (uint32_t)bytes[size - 1 - i] << 8 * (i % 4);
  return result;
}

// Goes into a part of a key in DER, or returns false.
static bool der_part(const unsigned char **at, const unsigned char **end, int kind) {
  if (*end - *at < 2 || **at != kind) return false;
  int64_t size = (*at)[1];
  *at += 2;
  if (size > 128) {
    int count = (int)size - 128;
    if (count > 2 || *end - *at < count) return false;
    size = 0;
    for (int i = 0; i < count; i++) size = size << 8 | *(*at)++;
  }
  if (size > *end - *at) return false;
  *end = *at + size;
  return true;
}

// Writes the password in a form that only the owner of the key can read: RSA with OAEP and SHA-1, as MySQL has it.
// Returns false if the key isn't one, or is too short.
bool jez_mysql_put_secret(const Text *password, const Array *salt, const Text *key) {
  // 'PUBLIC KEY' in PEM is DER in base 64.
  unsigned char der[1200];
  int size = 0;
  uint32_t bits = 0;
  int count = 0;
  const char *start = "-----BEGIN PUBLIC KEY-----", *at = key->bytes, *last = at + key->length;
  if (key->length < 26 || memcmp(at, start, 26) != 0) return false;
  for (at += 26; at < last && *at != '-' && *at != '='; at++) {
    int value = *at >= 'A' && *at <= 'Z' ? *at - 'A' : *at >= 'a' && *at <= 'z' ? *at - 'a' + 26 : *at >= '0' && *at <= '9' ? *at - '0' + 52 : *at == '+' ? 62 : *at == '/' ? 63 : -1;
    if (value < 0) continue;
    bits = bits << 6 | (uint32_t)value;
    if (++count % 4 == 0) {
      if (size + 3 > (int)sizeof der) return false;
      der[size++] = (unsigned char)(bits >> 16);
      der[size++] = (unsigned char)(bits >> 8);
      der[size++] = (unsigned char)bits;
    }
  }
  if (count % 4 >= 2) der[size++] = (unsigned char)(count % 4 == 2 ? bits >> 4 : bits >> 10);
  if (count % 4 == 3) der[size++] = (unsigned char)(bits >> 2);

  const unsigned char *from = der, *end = der + size;
  if (!der_part(&from, &end, 0x30)) return false;
  const unsigned char *inner = from, *inner_end = end;
  if (!der_part(&inner, &inner_end, 0x30)) return false;
  from = inner_end;
  if (!der_part(&from, &end, 0x03) || from == end || *from++ != 0 || !der_part(&from, &end, 0x30)) return false;
  const unsigned char *modulus = from, *modulus_end = end;
  if (!der_part(&modulus, &modulus_end, 0x02)) return false;
  const unsigned char *exponent = modulus_end, *exponent_end = end;
  if (!der_part(&exponent, &exponent_end, 0x02) || exponent_end - exponent > 8) return false;
  while (modulus < modulus_end && *modulus == 0) modulus++;
  int length = (int)(modulus_end - modulus);
  if (length < 256 || length > 512) return false;
  uint64_t power = 0;
  for (; exponent < exponent_end; exponent++) power = power << 8 | *exponent;
  // An 'e' of 1 would leave the password readable.
  if (power < 3) return false;

  // The message is 0, a mask, and the padded password with its end mark.
  int room = length - 21, message = password->length + 1;
  if (message > room - 21 || salt->length == 0) return false;
  unsigned char block[512] = {0}, *seed = block + 1, *data = block + 21;
  Array *random = malloc(sizeof *random + 20);
  if (random == NULL) out_of_memory();
  random->length = 20;
  jez_socket_random(random, 20);
  memcpy(seed, random + 1, 20);
  free(random);
  sha1_of("", 0, "", 0, data);
  data[room - message - 1] = 1;
  const unsigned char *salted = (const unsigned char *)(salt + 1);
  for (int i = 0; i < message; i++) data[room - message + i] = (unsigned char)((i < password->length ? password->bytes[i] : 0) ^ salted[i % salt->length]);
  unsigned char mask[20], counter[4] = {0};
  for (int i = 0; i < room; i++) {
    if (i % 20 == 0) {
      counter[2] = (unsigned char)(i / 20 >> 8);
      counter[3] = (unsigned char)(i / 20);
      sha1_of(seed, 20, counter, 4, mask);
    }
    data[i] ^= mask[i % 20];
  }
  counter[2] = counter[3] = 0;
  Sha1 h;
  sha1_start(&h);
  sha1_add(&h, data, (size_t)room);
  sha1_add(&h, counter, 4);
  sha1_end(&h, mask);
  for (int i = 0; i < 20; i++) seed[i] ^= mask[i];

  Large n = large_from(modulus, length), base = large_from(block, length), result = {.at = {1}};
  for (int i = 63 - __builtin_clzll(power); i >= 0; i--) {
    result = times_large(&result, &result, &n, 8 * length);
    if (power >> i & 1) result = times_large(&result, &base, &n, 8 * length);
  }
  for (int i = length - 1; i >= 0; i--) put_char((char)(result.at[i / 4] >> 8 * (i % 4)));
  return true;
}

// What the command 'jez sql' says to its tool.
Text *jez_mysql_setting(const Text *name) {
  char *key = copy_of(name);
  const char *value = getenv(key);
  free(key);
  return readable_text(value == NULL ? "" : value, value == NULL ? 0 : strlen(value));
}
