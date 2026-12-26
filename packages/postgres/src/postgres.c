// The messages of PostgreSQL's protocol 3.0, which types of columns and values fit, and what
// proves a password.
//
// Nothing here waits. Messages are put together like texts, with `put`.

#include "jez.h"
#include "jez-sql.h"

// Passwords

// What HMAC does with a key first: a state inside and one outside.
typedef struct { Sha256 inside, outside; } HmacKey;

static void hmac_key(HmacKey *made, const void *key, size_t size) {
  unsigned char block[64] = {0};
  if (size > 64) {
    Sha256 h;
    sha256_start(&h);
    sha256_add(&h, key, size);
    sha256_end(&h, block);
  } else memcpy(block, key, size);
  for (int i = 0; i < 64; i++) block[i] ^= 0x36;
  sha256_start(&made->inside);
  sha256_add(&made->inside, block, 64);
  for (int i = 0; i < 64; i++) block[i] ^= 0x36 ^ 0x5c;
  sha256_start(&made->outside);
  sha256_add(&made->outside, block, 64);
}

static void hmac(const HmacKey *key, const void *data, size_t size, unsigned char *result) {
  Sha256 h = key->inside;
  sha256_add(&h, data, size);
  sha256_end(&h, result);
  h = key->outside;
  sha256_add(&h, result, 32);
  sha256_end(&h, result);
}

static void hmac_text(const void *key, size_t size, const char *text, unsigned char *result) {
  HmacKey made;
  hmac_key(&made, key, size);
  hmac(&made, text, strlen(text), result);
}

static void put_base64(const unsigned char *bytes, int size) {
  static const char digits[] = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
  for (int i = 0; i < size; i += 3) {
    uint32_t all = (uint32_t)bytes[i] << 16 | (i + 1 < size ? (uint32_t)bytes[i + 1] << 8 : 0) | (i + 2 < size ? bytes[i + 2] : 0);
    char four[4] = {digits[all >> 18], digits[all >> 12 & 63], i + 1 < size ? digits[all >> 6 & 63] : '=', i + 2 < size ? digits[all & 63] : '='};
    put(four, 4);
  }
}

// Writes the proof that this side knows the password, as RFC 5802 says, and then in a
// line of its own what the server has to answer. `messages` is all that both have said
// so far, as the RFC puts it together. This takes some milliseconds on purpose.
Text *jez_pg_proof(const Text *password, const Array *salt, int32_t rounds, const Text *messages) {
  HmacKey key;
  hmac_key(&key, password->bytes, (size_t)password->length);
  unsigned char last[32], salted[32], client[32], stored[32], signature[32], server[32];
  Sha256 h = key.inside;
  sha256_add(&h, salt + 1, (size_t)salt->length);
  sha256_add(&h, "\0\0\0\1", 4);
  sha256_end(&h, last);
  h = key.outside;
  sha256_add(&h, last, 32);
  sha256_end(&h, last);
  memcpy(salted, last, 32);
  for (int32_t i = 1; i < rounds; i++) {
    hmac(&key, last, 32, last);
    for (int j = 0; j < 32; j++) salted[j] ^= last[j];
  }
  hmac_text(salted, 32, "Client Key", client);
  sha256_start(&h);
  sha256_add(&h, client, 32);
  sha256_end(&h, stored);
  hmac_key(&key, stored, 32);
  hmac(&key, messages->bytes, (size_t)messages->length, signature);
  for (int i = 0; i < 32; i++) client[i] ^= signature[i];
  hmac_text(salted, 32, "Server Key", server);
  hmac_key(&key, server, 32);
  hmac(&key, messages->bytes, (size_t)messages->length, signature);
  jez_begin_text();
  put_base64(client, 32);
  put_char('\n');
  put_base64(signature, 32);
  return jez_end_text();
}

static uint32_t roll_left(uint32_t x, int count) { return x << count | x >> (32 - count); }

static void md5_block(uint32_t *state, const unsigned char *bytes) {
  static const unsigned char turns[16] = {7, 12, 17, 22, 5, 9, 14, 20, 4, 11, 16, 23, 6, 10, 15, 21};
  uint32_t a = state[0], b = state[1], c = state[2], d = state[3];
  for (int i = 0; i < 64; i++) {
    uint32_t mixed = i < 16 ? (b & c) | (~b & d) : i < 32 ? (d & b) | (~d & c) : i < 48 ? b ^ c ^ d : c ^ (b | ~d);
    int word = (i < 16 ? i : i < 32 ? 5 * i + 1 : i < 48 ? 3 * i + 5 : 7 * i) % 16;
    uint32_t number = (uint32_t)(int64_t)floor(fabs(sin(i + 1)) * 4294967296.0);
    uint32_t value;
    memcpy(&value, bytes + 4 * word, 4);
    uint32_t all = a + mixed + number + value;
    a = d;
    d = c;
    c = b;
    b += roll_left(all, turns[i / 16 * 4 + i % 4]);
  }
  state[0] += a;
  state[1] += b;
  state[2] += c;
  state[3] += d;
}

static void md5_hex(const char *bytes, size_t size, char *result) {
  uint32_t state[4] = {0x67452301, 0xefcdab89, 0x98badcfe, 0x10325476};
  size_t at = 0;
  for (; at + 64 <= size; at += 64) md5_block(state, (const unsigned char *)bytes + at);
  unsigned char last[128] = {0};
  size_t left = size - at;
  memcpy(last, bytes + at, left);
  last[left] = 0x80;
  uint64_t bits = (uint64_t)size * 8;
  size_t blocks = left < 56 ? 1 : 2;
  memcpy(last + blocks * 64 - 8, &bits, 8);
  for (size_t i = 0; i < blocks; i++) md5_block(state, last + 64 * i);
  for (int i = 0; i < 16; i++) snprintf(result + 2 * i, 3, "%02x", state[i / 4] >> 8 * (i % 4) & 0xff);
}

Text *jez_pg_md5(const Text *user, const Text *password, const Array *salt) {
  size_t size = (size_t)password->length + (size_t)user->length;
  char *all = malloc(size + 36);
  if (all == NULL) out_of_memory();
  memcpy(all, password->bytes, (size_t)password->length);
  memcpy(all + password->length, user->bytes, (size_t)user->length);
  char hex[33];
  md5_hex(all, size, hex);
  memcpy(all, hex, 32);
  memcpy(all + 32, salt + 1, 4);
  md5_hex(all, 36, hex);
  free(all);
  jez_begin_text();
  put_text("md5");
  put(hex, 32);
  return jez_end_text();
}

// '%C3%A9' in an address stands for 'é'. Without a right number behind it, '%' stays.
Text *jez_pg_decoded(const Text *text) {
  jez_begin_text();
  for (int32_t i = 0; i < text->length; i++) {
    int first = i + 2 < text->length && text->bytes[i] == '%' ? hex_digit(text->bytes[i + 1]) : -1;
    int second = first < 0 ? -1 : hex_digit(text->bytes[i + 2]);
    if (second < 0) put_char(text->bytes[i]);
    else {
      put_char((char)(first << 4 | second));
      i += 2;
    }
  }
  size_t start = own->captured_start;
  Text *result = readable_text(own->captured + start, own->captured_length - start);
  leave_text(own);
  return result;
}

// Writing messages

// The end of a text is a 0, so none can be in it.
void jez_pg_put_name(const Text *text) {
  put(text->bytes, (size_t)text->length);
  put_char(0);
}
void jez_pg_put_short(int32_t value) { pg_put16(value); }
void jez_pg_put_int(int32_t value) { pg_put32(value); }
void jez_pg_put_bytes(const Array *bytes) { put((const char *)(bytes + 1), (size_t)bytes->length); }

// A value whose size comes first
void jez_pg_put_sized(const Text *text) {
  pg_put32(text->length);
  put(text->bytes, (size_t)text->length);
}
void jez_pg_put_sized_bytes(const Array *bytes) {
  pg_put32(bytes->length);
  put((const char *)(bytes + 1), (size_t)bytes->length);
}
// Fills in the size of what has been written since `place`, where 4 bytes are left for it.
void jez_pg_fill(int32_t place) { pg_fill32((size_t)place, jez_pg_place() - place - 4); }

void jez_pg_put_query(const Text *text) {
  pg_put_query(text);
  put_char(0);
}

// Types

static bool pg_is_text(int32_t type) { return type == PG_TEXT || type == PG_VARCHAR || type == PG_BPCHAR || type == PG_NAME || type == PG_CHAR; }
static bool pg_is_number(int32_t type) { return type == PG_INT2 || type == PG_INT4 || type == PG_INT8 || type == PG_OID || type == PG_FLOAT4 || type == PG_FLOAT8 || type == PG_NUMERIC || type == 790; }
static bool pg_is_known(int32_t type) { return pg_is_text(type) || pg_is_number(type) || type == PG_BOOL || type == PG_BYTEA || type == PG_DATE || type == PG_TIME || type == PG_TIMESTAMP || type == PG_INSTANT || type == PG_INTERVAL; }

// How a column of this type becomes a value of the kind that the compiler names:
// 0 not at all, 1 from the binary format, 2 from text.
int32_t jez_pg_reads(int32_t type, int32_t kind) {
  bool is_whole = type == PG_INT2 || type == PG_INT4 || type == PG_INT8 || type == PG_OID;
  switch (kind) {
    case 'w': return is_whole || type == PG_NUMERIC;
    case 'r': return pg_is_number(type) && type != 790;
    case 'f': return type == PG_FLOAT4 || type == PG_INT2;
    case 'b': return type == PG_BOOL;
    case 's': return pg_is_text(type) || type == PG_JSON || type == PG_JSONB || type == PG_XML || type == PG_UUID ? 1 : pg_is_known(type) || jez_pg_element(type) != 0 ? 0 : 2;
    case 'e': return pg_is_text(type) ? 1 : type >= PG_FIRST_OWN ? 2 : 0;
    case 'y': return type == PG_BYTEA;
    case 'x': return is_whole || type == PG_NUMERIC;
    case 'd': return type == PG_DATE;
    case 't': return type == PG_TIME;
    case 'u': return type == PG_TIMESTAMP;
    case 'z': return type == PG_INSTANT;
    case 'p': return type == PG_INTERVAL;
    case 'j': return type == PG_JSON || type == PG_JSONB || pg_is_text(type);
    default: return 0;
  }
}

// The same for a value of a query: 0 not at all, 1 in the binary format, 2 as text.
int32_t jez_pg_writes(int32_t type, int32_t kind) {
  switch (kind) {
    case 'w': return type == PG_INT2 || type == PG_INT4 || type == PG_INT8 || type == PG_FLOAT8 ? 1 : pg_is_number(type) ? 2 : 0;
    case 'r': return type == PG_FLOAT8 ? 1 : pg_is_number(type) ? 2 : 0;
    case 'x': return pg_is_number(type) ? 2 : 0;
    case 'b': return type == PG_BOOL;
    case 's': return pg_is_text(type) ? 1 : (pg_is_known(type) && type != PG_INTERVAL) || jez_pg_element(type) != 0 ? 0 : 2;
    case 'y': return type == PG_BYTEA;
    case 'd': return type == PG_DATE || type == PG_TIMESTAMP ? 2 : 0;
    case 't': return type == PG_TIME ? 2 : 0;
    case 'u': return type == PG_TIMESTAMP ? 2 : 0;
    case 'z': return type == PG_INSTANT ? 2 : 0;
    case 'p': return type == PG_INTERVAL ? 2 : 0;
    case 'j': return type == PG_JSON || type == PG_JSONB || pg_is_text(type) ? 2 : 0;
    default: return 0;
  }
}

// Whether a whole number fits into the type.
bool jez_pg_fits(int32_t type, int64_t value) {
  return type == PG_INT2 ? value == (int16_t)value : type == PG_INT4 ? value == (int32_t)value : type == PG_OID ? value >= 0 && value <= UINT32_MAX : true;
}

void jez_pg_put_whole(int32_t type, int64_t value) {
  if (type == PG_INT2) {
    pg_put32(2);
    pg_put16((int32_t)value);
  } else if (type == PG_INT4) {
    pg_put32(4);
    pg_put32((int32_t)value);
  } else {
    pg_put32(8);
    if (type == PG_FLOAT8) {
      double real = (double)value;
      memcpy(&value, &real, 8);
    }
    pg_put64(value);
  }
}
void jez_pg_put_real(double value) {
  int64_t bits;
  memcpy(&bits, &value, 8);
  pg_put32(8);
  pg_put64(bits);
}
void jez_pg_put_flag(bool value) {
  pg_put32(1);
  put_char(value);
}

// Reading messages

// Goes over the messages from `from` to `to` up to the end of one answer. The result
// has the place behind the last whole one, and above that what is there: 0 the answer
// goes on, 1 it has ended, 2 the next one tells about something that others have sent,
// 3 the server wants data for COPY, 4 nothing here is a message. 8 is added if one of
// them is an error.
int64_t jez_pg_scan(const Array *buffer, int32_t from, int32_t to) {
  const unsigned char *bytes = BYTES(buffer);
  int32_t at = from;
  int64_t found = 0, error = 0;
  while (found == 0 && to - at >= 5) {
    uint32_t size = pg_get32(bytes + at + 1);
    if (size < 4 || size > 0x40000000) {
      found = 4;
      break;
    }
    if ((uint32_t)(to - at - 1) < size) break;
    unsigned char kind = bytes[at];
    if (kind == 'A') {
      found = 2;
      break;
    }
    at += (int32_t)size + 1;
    if (kind == 'Z') found = 1;
    else if (kind == 'G') found = 3;
    else if (kind == 'E') error = 8;
  }
  return (found | error) << 32 | at;
}

// How much room the message that starts here needs, or 0 if that isn't there yet.
int32_t jez_pg_needs(const Array *buffer, int32_t from, int32_t to) {
  if (to - from < 5) return 0;
  uint32_t size = pg_get32(BYTES(buffer) + from + 1);
  return size > 0x40000000 ? 0 : (int32_t)size + 1;
}

// The place of the first message of this kind, or -1.
int32_t jez_pg_find(const Array *buffer, int32_t from, int32_t to, int32_t kind) {
  const unsigned char *bytes = BYTES(buffer);
  for (int32_t at = from; at < to; at += (int32_t)pg_get32(bytes + at + 1) + 1)
    if (bytes[at] == kind) return at;
  return -1;
}

int32_t jez_pg_get_int(const Array *buffer, int32_t at) { return (int32_t)pg_get32(BYTES(buffer) + at); }
int32_t jez_pg_get_short(const Array *buffer, int32_t at) { return pg_get16(BYTES(buffer) + at); }

// The text from here up to a 0.
Text *jez_pg_get_text(const Array *buffer, int32_t at, int32_t end) {
  const char *start = (const char *)BYTES(buffer) + at;
  return readable_text(start, strnlen(start, (size_t)(end - at)));
}
// The place behind that 0.
int32_t jez_pg_after(const Array *buffer, int32_t at, int32_t end) {
  const char *start = (const char *)BYTES(buffer) + at;
  int32_t size = (int32_t)strnlen(start, (size_t)(end - at));
  return at + size + 1 < end ? at + size + 1 : end;
}

bool jez_pg_is_same(const Array *a, const Array *b) { return a == b; }

void jez_pg_random(Array *result) { jez_socket_random(result, result->length); }

// A number that others read without a lock.
void jez_pg_publish(Array *number, int64_t value) { __atomic_store_n((int64_t *)(number + 1), value, __ATOMIC_RELEASE); }
int64_t jez_pg_published(const Array *number) { return __atomic_load_n((const int64_t *)(number + 1), __ATOMIC_ACQUIRE); }

// What the command 'jez sql' says to its tool.
Text *jez_sql_setting(const Text *name) {
  char *key = copy_of(name);
  const char *value = getenv(key);
  free(key);
  return readable_text(value == NULL ? "" : value, value == NULL ? 0 : strlen(value));
}
