// The reader for JSON, buffers of bytes and Deflate, for native packages with another format.
// A part of the same version as `jez.h`.
#ifndef JEZ_JSON_H
#define JEZ_JSON_H

#include "jez.h"

#if defined(__ARM_NEON)
#include <arm_neon.h>
#elif defined(__SSE2__)
#include <emmintrin.h>
#endif

#pragma GCC visibility push(hidden)

// Both directions of Deflate add to such a buffer, whose memory belongs to the caller.
typedef struct {
  unsigned char *bytes;
  size_t length, capacity;
} ByteBuffer;

void byte_room(ByteBuffer *out, size_t more);
void byte_add(ByteBuffer *out, const void *bytes, size_t length);

// `inflate` returns false if the bytes are damaged, or if there would be more than `limit`. `used` gets how many belong to it.
bool inflate(const unsigned char *bytes, size_t length, ByteBuffer *out, size_t limit, size_t *used);
void deflate(const unsigned char *bytes, size_t size, ByteBuffer *out);

// The checksum of gzip, which Avro also puts behind a block with Snappy.
uint32_t crc32_of(const unsigned char *bytes, size_t length);

// Copies `length` bytes from `distance` before the end. The two places can overlap.
static inline void byte_repeat(ByteBuffer *out, size_t distance, size_t length) {
  byte_room(out, length + 8);
  unsigned char *to = out->bytes + out->length;
  const unsigned char *from = to - distance;
  out->length += length;
  if (distance >= 8) {
    // Up to 7 bytes behind the end are overwritten, and there is room for them.
    for (size_t done = 0; done < length; done += 8) memcpy(to + done, from + done, 8);
  } else {
    for (size_t i = 0; i < length; i++) to[i] = from[i];
  }
}

// How many bytes are the same.
static inline int deflate_same(const unsigned char *a, const unsigned char *b, int limit) {
  int length = 0;
  for (; length + 8 <= limit; length += 8) {
    uint64_t left, right;
    memcpy(&left, a + length, 8);
    memcpy(&right, b + length, 8);
    if (left != right) return length + (__builtin_ctzll(left ^ right) >> 3);
  }
  while (length < limit && a[length] == b[length]) length++;
  return length;
}

// The reader borrows the input. Its state lives in a jez Array[Byte].
typedef enum {
  JSON_OK, JSON_EXPECTED, JSON_END, JSON_BOM, JSON_DEPTH, JSON_CONTROL, JSON_LINE_BREAK,
  JSON_ESCAPE, JSON_HEX, JSON_SURROGATE, JSON_ZERO, JSON_BITS, JSON_RANGE, JSON_CUSTOM, JSON_DUPLICATE,
  JSON_UNKNOWN, JSON_MISSING
} JsonProblem;

typedef enum {
  JSON_OBJECT, JSON_LIST, JSON_VALUE, JSON_MORE_ITEMS, JSON_MORE_FIELDS, JSON_COLON, JSON_KEY,
  JSON_TEXT, JSON_NULL, JSON_TRUE, JSON_FALSE, JSON_BOOLEAN, JSON_NUMBER, JSON_DIGIT, JSON_FRACTION,
  JSON_EXPONENT, JSON_WHOLE, JSON_FINISHED
} JsonExpected;

typedef struct {
  const char *start, *at, *end, *last, *place, *number_start, *number_end;
  int64_t whole;
  double decimal;
  int32_t depth, limit, detail, key_hash;
  bool fresh, strict, last_wins;
  bool special;  // whether NaN and infinite numbers can be there, as in YAML
  bool lenient;  // whether a text can be read as a number and the other way around, as in HOCON
  JsonProblem problem;
  JsonExpected expected;
  int32_t reason_length;
  char reason[512];
} JsonReader;

typedef struct {
  const char *bytes;
  int32_t length;
  char *allocated;
  char small[256];
} JsonText;

typedef struct {
  uint64_t digits;
  int64_t exponent;
  int32_t count;
  bool negative, whole;
} JsonNumber;

typedef struct {
  const char *key;
  int32_t index;
  char closing;
  bool selected;
} JsonStep;

typedef struct {
  JsonStep *steps;
  size_t depth, room;
  JsonStep small[128];
} JsonWalk;

// All of these stop at the first problem, and leave it in the reader.
void json_problem(JsonReader *r, JsonProblem problem, const char *place);
bool json_expected(JsonReader *r, JsonExpected expected, const char *at);
bool json_begin(JsonReader *r, int opening);
bool json_read_escaped(JsonReader *r, JsonText *text, const char *start, const char *at);
bool json_boolean(JsonReader *r);
bool json_special_number(JsonReader *r, double *value);
bool json_read_number(JsonReader *r, JsonNumber *number);
double json_as_decimal(const JsonReader *r, JsonNumber number);
void json_walk(JsonReader *r, JsonWalk *walk, const char *stop);
void json_drop_text(Text *text);

static inline JsonReader *json_reader(Array *reader) { return (JsonReader *)(reader + 1); }

static inline void json_open(JsonReader *r, const char *start, const char *end, int32_t depth, bool strict, bool last_wins) {
  r->at = r->start = r->last = start;
  r->end = end;
  r->depth = 0;
  r->limit = depth < 0 ? 0 : depth;
  r->fresh = false;
  r->strict = strict;
  r->last_wins = last_wins;
  r->special = r->lenient = false;
  r->problem = JSON_OK;
  r->number_start = r->number_end = r->at;
  r->key_hash = 0;
  r->whole = 0;
  r->decimal = 0;
}

static inline bool json_space_byte(char c) { return c == ' ' || c == '\n' || c == '\r' || c == '\t'; }

#if defined(__ARM_NEON)
static inline uint64_t json_mask(uint8x16_t matches) {
  return vget_lane_u64(vreinterpret_u64_u8(vshrn_n_u16(vreinterpretq_u16_u8(matches), 4)), 0);
}
#endif

static inline const char *json_spaces(const char *at, const char *end) {
  if (at == end || !json_space_byte(*at)) return at;
  do {
    at++;
    if (at == end || !json_space_byte(*at)) return at;
  } while (end - at < 16);
#if defined(__ARM_NEON) || defined(__SSE2__)
  while (end - at >= 16) {
#if defined(__ARM_NEON)
    uint8x16_t bytes = vld1q_u8((const uint8_t *)at);
    uint8x16_t lines = vorrq_u8(vceqq_u8(bytes, vdupq_n_u8('\r')), vceqq_u8(bytes, vdupq_n_u8('\n')));
    uint8x16_t spaces = vorrq_u8(vceqq_u8(bytes, vdupq_n_u8(' ')), vceqq_u8(bytes, vdupq_n_u8('\t')));
    uint64_t other = ~json_mask(vorrq_u8(lines, spaces));
    if (other) return at + (__builtin_ctzll(other) >> 2);
#else
    __m128i bytes = _mm_loadu_si128((const __m128i_u *)at);
    __m128i lines = _mm_or_si128(_mm_cmpeq_epi8(bytes, _mm_set1_epi8('\r')), _mm_cmpeq_epi8(bytes, _mm_set1_epi8('\n')));
    __m128i spaces = _mm_or_si128(_mm_cmpeq_epi8(bytes, _mm_set1_epi8(' ')), _mm_cmpeq_epi8(bytes, _mm_set1_epi8('\t')));
    unsigned other = (unsigned)_mm_movemask_epi8(_mm_or_si128(lines, spaces)) ^ 0xffffu;
    if (other) return at + __builtin_ctz(other);
#endif
    at += 16;
  }
#endif
  while (at < end && json_space_byte(*at)) at++;
  return at;
}

static inline const char *json_special(const char *at, const char *end) {
#if defined(__ARM_NEON) || defined(__SSE2__)
  while (end - at >= 16) {
#if defined(__ARM_NEON)
    uint8x16_t bytes = vld1q_u8((const uint8_t *)at);
    uint8x16_t escapes = vorrq_u8(vceqq_u8(bytes, vdupq_n_u8('"')), vceqq_u8(bytes, vdupq_n_u8('\\')));
    uint64_t mask = json_mask(vorrq_u8(escapes, vcltq_u8(bytes, vdupq_n_u8(' '))));
    if (mask) return at + (__builtin_ctzll(mask) >> 2);
#else
    __m128i bytes = _mm_loadu_si128((const __m128i_u *)at);
    __m128i escapes = _mm_or_si128(_mm_cmpeq_epi8(bytes, _mm_set1_epi8('"')), _mm_cmpeq_epi8(bytes, _mm_set1_epi8('\\')));
    __m128i controls = _mm_cmpeq_epi8(_mm_and_si128(bytes, _mm_set1_epi8((char)0xe0)), _mm_setzero_si128());
    unsigned mask = (unsigned)_mm_movemask_epi8(_mm_or_si128(escapes, controls));
    if (mask) return at + __builtin_ctz(mask);
#endif
    at += 16;
  }
#endif
  while (at < end && (unsigned char)*at >= ' ' && *at != '"' && *at != '\\') at++;
  return at;
}

static inline unsigned char json_byte(const JsonReader *r) { return r->at < r->end ? (unsigned char)*r->at : 0; }

static inline bool json_next(JsonReader *r, char closing) {
  if (r->problem) return false;
  r->at = json_spaces(r->at, r->end);
  if (r->at == r->end) return json_expected(r, JSON_VALUE, r->at);
  if (*r->at == closing) {
    r->last = r->at++;
    r->fresh = false;
    r->depth--;
    return false;
  }
  if (r->fresh) {
    r->fresh = false;
    return true;
  }
  if (*r->at != ',') return json_expected(r, closing == ']' ? JSON_MORE_ITEMS : JSON_MORE_FIELDS, r->at);
  r->at = json_spaces(r->at + 1, r->end);
  return true;
}

static inline bool json_colon(JsonReader *r) {
  if (r->at < r->end && *r->at == ':') {
    r->at++;
    return true;
  }
  r->at = json_spaces(r->at, r->end);
  if (json_byte(r) != ':') return json_expected(r, JSON_COLON, r->at);
  r->at++;
  return true;
}

static inline bool json_read_text(JsonReader *r, JsonText *text, JsonExpected expected) {
  if (json_byte(r) != '"') return json_expected(r, expected, r->at);
  r->last = r->at;
  const char *start = r->at + 1;
  const char *at = json_special(start, r->end);
  if (at < r->end && *at == '"') {
    r->at = at + 1;
    if (text) {
      text->bytes = start;
      text->length = (int32_t)(at - start);
    }
    return true;
  }

  return json_read_escaped(r, text, start, at);
}

static inline bool json_literal(JsonReader *r, const char *word, size_t length, JsonExpected expected) {
  r->last = r->at;
  if ((size_t)(r->end - r->at) >= length && memcmp(r->at, word, length) == 0) {
    r->at += length;
    return true;
  }
  const char *at = r->at;
  while (at < r->end && *at == word[at - r->at]) at++;
  return json_expected(r, expected, at);
}

static inline bool json_digit(char c) { return (unsigned)(c - '0') < 10; }

// Reads a whole number that takes up the whole text. Returns false if there is none, or if it is too large.
// The largest distance from 0 that fits in this many bits. A number of bits
// below 0 stands for a type without a sign, such as -8 for Byte.
static inline uint64_t largest_whole(int32_t bits, bool is_negative) {
  if (bits < 0) return is_negative ? 0 : UINT64_MAX >> (64 + bits);
  return (UINT64_C(1) << (bits - 1)) - !is_negative;
}

static inline bool json_fits(JsonNumber number, int32_t bits) {
  return number.count <= 19 && number.digits <= largest_whole(bits, number.negative);
}

static inline int64_t json_signed(JsonNumber number) {
  if (!number.negative || number.digits == 0) return (int64_t)number.digits;
  return -(int64_t)(number.digits - 1) - 1;
}

static inline void json_walk_start(JsonWalk *walk) {
  walk->steps = walk->small;
  walk->depth = 0;
  walk->room = sizeof walk->small / sizeof *walk->small;
}

static inline void json_walk_end(JsonWalk *walk) {
  if (walk->steps != walk->small) free(walk->steps);
}

static inline void json_put_quoted(const char *at, const char *end) {
  static const char hex[] = "0123456789abcdef";
  if (at == end) {
    put("\"\"", 2);
    return;
  }
  const char *special = json_special(at, end);
  if (special == end && end - at <= 62) {
    char quoted[64];
    size_t length = (size_t)(end - at);
    quoted[0] = '"';
    memcpy(quoted + 1, at, length);
    quoted[length + 1] = '"';
    put(quoted, length + 2);
    return;
  }

  put_char('"');
  while (true) {
    if (special != at) put(at, (size_t)(special - at));
    if (special == end) break;
    unsigned char c = (unsigned char)*special;
    const char *escapes = "\"\\\b\f\n\r\t";
    const char *one = c ? strchr(escapes, c) : NULL;
    if (one) {
      char escape[2] = {'\\', "\"\\bfnrt"[one - escapes]};
      put(escape, sizeof escape);
    } else {
      char escape[6] = {'\\', 'u', '0', '0', hex[c >> 4], hex[c & 15]};
      put(escape, sizeof escape);
    }
    at = special + 1;
    special = json_special(at, end);
  }
  put_char('"');
}

#pragma GCC visibility pop

#endif
