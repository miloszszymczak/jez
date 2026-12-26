// What compresses the blocks of an Avro file: Snappy, and reading Zstandard (RFC 8878). The runtime has Deflate.

// Snappy

static bool unsnappy(const unsigned char *at, size_t length, ByteBuffer *out, size_t limit) {
  const unsigned char *end = at + length;
  uint64_t size = 0;
  for (int shift = 0;; shift += 7) {
    if (at == end || shift > 28) return false;
    size |= (uint64_t)(*at & 127) << shift;
    if (*at++ < 128) break;
  }
  // A copy of 64 bytes takes 3, so a larger size can't be right.
  if (size > limit || size > (uint64_t)length * 32) return false;
  size_t start = out->length, wanted = start + size;
  byte_room(out, size + 8);
  while (at < end) {
    int tag = *at & 3;
    size_t count = (size_t)(*at++ >> 2) + 1, distance = 0;
    if (tag == 0) {
      if (count > 60) {
        size_t bytes = count - 60;
        if ((size_t)(end - at) < bytes) return false;
        count = 0;
        for (size_t i = 0; i < bytes; i++) count |= (size_t)*at++ << (8 * i);
        count++;
      }
      if ((size_t)(end - at) < count || wanted - out->length < count) return false;
      byte_add(out, at, count);
      at += count;
      continue;
    }
    int bytes = tag == 1 ? 1 : tag == 2 ? 2 : 4;
    if (end - at < bytes) return false;
    if (tag == 1) {
      distance = (count - 1) >> 3 << 8;
      count = ((count - 1) & 7) + 4;
    }
    for (int i = 0; i < bytes; i++) distance |= (size_t)*at++ << (8 * i);
    if (distance == 0 || distance > out->length - start || wanted - out->length < count) return false;
    byte_repeat(out, distance, count);
  }
  return out->length == wanted;
}

static void snappy_literal(ByteBuffer *out, const unsigned char *bytes, size_t length) {
  if (length == 0) return;
  size_t rest = length - 1;
  unsigned char tag[5] = {(unsigned char)(rest << 2)};
  size_t used = 1;
  if (rest >= 60) {
    while (rest > 0) {
      tag[used++] = (unsigned char)rest;
      rest >>= 8;
    }
    tag[0] = (unsigned char)((58 + used) << 2);
  }
  byte_add(out, tag, used);
  byte_add(out, bytes, length);
}

static void snappy(const unsigned char *bytes, size_t length, ByteBuffer *out) {
  byte_room(out, length + length / 6 + 32);
  for (size_t rest = length;; rest >>= 7) {
    unsigned char byte = (unsigned char)((rest & 127) | (rest > 127 ? 128 : 0));
    byte_add(out, &byte, 1);
    if (rest <= 127) break;
  }
  // Like the original, this works on pieces of 64 KB, so that distances have 16 bits.
  uint16_t table[1 << 14];
  for (size_t start = 0; start < length; start += 65536) {
    const unsigned char *piece = bytes + start;
    int size = length - start < 65536 ? (int)(length - start) : 65536, at = 0, written = 0, misses = 32;
    memset(table, 0, sizeof table);
    while (at + 4 < size) {
      uint32_t four, other;
      memcpy(&four, piece + at, 4);
      uint32_t hash = four * 0x1e35a7bd >> 18;
      int place = table[hash];
      table[hash] = (uint16_t)at;
      memcpy(&other, piece + place, 4);
      if (place >= at || other != four) {
        // Bytes that don't get smaller are gone through in larger and larger steps.
        at += misses++ >> 5;
        continue;
      }
      misses = 32;
      snappy_literal(out, piece + written, (size_t)(at - written));
      int same = 4 + deflate_same(piece + place + 4, piece + at + 4, size - at - 4), distance = at - place;
      at += same;
      written = at;
      while (same > 0) {
        int part = same > 67 ? 64 : same > 64 ? 60 : same;
        if (part >= 4 && part < 12 && distance < 2048) {
          unsigned char copy[2] = {(unsigned char)(1 | (part - 4) << 2 | distance >> 8 << 5), (unsigned char)distance};
          byte_add(out, copy, 2);
        } else {
          unsigned char copy[3] = {(unsigned char)(2 | (part - 1) << 2), (unsigned char)distance, (unsigned char)(distance >> 8)};
          byte_add(out, copy, 3);
        }
        same -= part;
      }
    }
    snappy_literal(out, piece + written, (size_t)(size - written));
  }
}

// Zstandard

enum { ZSTD_BLOCK = 1 << 17, ZSTD_HUFFMAN_LOG = 11 };

// Reads bits from the end to the start. `left` is how many there are, and is less than 0 if more were taken.
typedef struct {
  const unsigned char *bytes;
  int64_t left;
} ZstdBits;

typedef struct { uint16_t base; uint8_t symbol, bits; } ZstdState;
typedef struct { ZstdState states[512]; int log; } ZstdTable;

typedef struct {
  struct { uint8_t symbol, bits; } codes[1 << ZSTD_HUFFMAN_LOG];
  int log;  // 0 if there is none
  ZstdTable lengths, offsets, matches;
  bool has_tables;
  uint32_t repeated[3];
  unsigned char literals[ZSTD_BLOCK + 8];
  size_t literal_count;
} Zstd;

static bool zstd_open_bits(ZstdBits *b, const unsigned char *bytes, size_t length) {
  if (length == 0 || bytes[length - 1] == 0) return false;
  b->bytes = bytes;
  b->left = (int64_t)length * 8 - (__builtin_clz(bytes[length - 1]) - 24) - 1;
  return true;
}

// The `count` bits before the place `left`, where those before the start are 0. At most 56.
static inline uint64_t zstd_peek(const ZstdBits *b, int count) {
  if (count == 0) return 0;
  int64_t from = b->left - count;
  int missing = 0;
  if (from < 0) {
    missing = (int)(from < -64 ? 64 : -from);
    if (missing >= count) return 0;
    from = 0;
  }
  int64_t first = from >> 3, last = (b->left - 1) >> 3;
  uint64_t value = 0;
  if (first + 8 <= last + 1) memcpy(&value, b->bytes + first, 8);
  else for (int64_t i = first; i <= last; i++) value |= (uint64_t)b->bytes[i] << (8 * (i - first));
  value >>= from & 7;
  value &= (UINT64_C(1) << (count - missing)) - 1;
  return value << missing;
}

static inline uint64_t zstd_take(ZstdBits *b, int count) {
  uint64_t value = zstd_peek(b, count);
  b->left -= count;
  return value;
}

// Makes the table for some probabilities, where -1 is less than one state.
static bool zstd_table(ZstdTable *table, const int16_t *counts, int symbols, int log) {
  int size = 1 << log, high = size;
  uint16_t next[256];
  for (int s = 0; s < symbols; s++) {
    next[s] = (uint16_t)(counts[s] == -1 ? 1 : counts[s]);
    if (counts[s] == -1) table->states[--high].symbol = (uint8_t)s;
  }
  int step = (size >> 1) + (size >> 3) + 3, place = 0;
  for (int s = 0; s < symbols; s++)
    for (int i = 0; i < counts[s]; i++) {
      table->states[place].symbol = (uint8_t)s;
      do place = (place + step) & (size - 1); while (place >= high);
    }
  if (place != 0) return false;
  for (int i = 0; i < size; i++) {
    ZstdState *state = &table->states[i];
    uint32_t count = next[state->symbol]++;
    state->bits = (uint8_t)(log - (31 - __builtin_clz(count)));
    state->base = (uint16_t)((count << state->bits) - (uint32_t)size);
  }
  table->log = log;
  return true;
}

// Reads probabilities. Returns how many bytes they take, or 0 if they are damaged.
static size_t zstd_read_counts(const unsigned char *bytes, size_t length, int16_t *counts, int *symbols, int most, int longest, int *log) {
  size_t bit = 0;
#define ZSTD_BITS(count) ({ \
    uint32_t value = 0; \
    for (int i = 0; i < (count); i++, bit++) value |= bit / 8 < length ? (uint32_t)(bytes[bit / 8] >> (bit & 7) & 1) << i : 0; \
    value; })
  *log = (int)ZSTD_BITS(4) + 5;
  if (*log > longest) return 0;
  int left = 1 << *log, symbol = 0;
  while (left > 0) {
    if (symbol >= most || bit / 8 >= length) return 0;
    int bits = 32 - __builtin_clz((unsigned)left + 1);
    uint32_t value = ZSTD_BITS(bits - 1), low = (1u << bits) - 1 - (uint32_t)(left + 1);
    if (value >= low && ZSTD_BITS(1)) {
      value += 1u << (bits - 1);
      if (value >= 1u << (bits - 1)) value -= low;
    }
    int count = (int)value - 1;
    counts[symbol++] = (int16_t)count;
    left -= count < 0 ? 1 : count;
    if (count != 0) continue;
    uint32_t more;
    do {
      more = ZSTD_BITS(2);
      for (uint32_t i = 0; i < more; i++) {
        if (symbol >= most) return 0;
        counts[symbol++] = 0;
      }
    } while (more == 3 && bit / 8 < length);
  }
#undef ZSTD_BITS
  if (left != 0 || (bit + 7) / 8 > length) return 0;
  *symbols = symbol;
  return (bit + 7) / 8;
}

// Reads the codes for literals. Returns how many bytes they take, or 0.
static size_t zstd_huffman(Zstd *z, const unsigned char *bytes, size_t length) {
  if (length < 1) return 0;
  uint8_t weights[256] = {0};
  int count = 0, header = bytes[0];
  size_t used;
  if (header >= 128) {
    count = header - 127;
    used = 1 + (size_t)(count + 1) / 2;
    if (used > length) return 0;
    for (int i = 0; i < count; i++) weights[i] = i % 2 == 0 ? bytes[1 + i / 2] >> 4 : bytes[1 + i / 2] & 15;
  } else {
    used = 1 + (size_t)header;
    if (header == 0 || used > length) return 0;
    int16_t counts[256];
    int symbols, log;
    size_t read = zstd_read_counts(bytes + 1, (size_t)header, counts, &symbols, 256, 6, &log);
    ZstdTable table;
    ZstdBits b;
    if (read == 0 || !zstd_table(&table, counts, symbols, log) || !zstd_open_bits(&b, bytes + 1 + read, (size_t)header - read)) return 0;
    // Two states take turns.
    uint32_t states[2];
    states[0] = (uint32_t)zstd_take(&b, log);
    states[1] = (uint32_t)zstd_take(&b, log);
    if (b.left < 0) return 0;
    for (int turn = 0;; turn ^= 1) {
      if (count >= 254) return 0;
      ZstdState state = table.states[states[turn]];
      weights[count++] = state.symbol;
      if (b.left < state.bits) {
        weights[count++] = table.states[states[turn ^ 1]].symbol;
        break;
      }
      states[turn] = state.base + (uint32_t)zstd_take(&b, state.bits);
    }
  }
  // The last weight isn't written. It makes the sum a power of 2.
  uint32_t sum = 0;
  for (int i = 0; i < count; i++) {
    if (weights[i] > ZSTD_HUFFMAN_LOG + 1) return 0;
    if (weights[i] > 0) sum += 1u << (weights[i] - 1);
  }
  if (sum == 0) return 0;
  int log = 32 - __builtin_clz(sum);
  uint32_t rest = (1u << log) - sum;
  if (log > ZSTD_HUFFMAN_LOG || (rest & (rest - 1)) != 0) return 0;
  weights[count++] = (uint8_t)(32 - __builtin_clz(rest));
  uint32_t place = 0;
  for (int weight = 1; weight <= log; weight++)
    for (int s = 0; s < count; s++) {
      if (weights[s] != weight) continue;
      for (uint32_t i = 0; i < 1u << (weight - 1); i++, place++) {
        if (place >= 1u << log) return 0;
        z->codes[place].symbol = (uint8_t)s;
        z->codes[place].bits = (uint8_t)(log + 1 - weight);
      }
    }
  if (place != 1u << log) return 0;
  z->log = log;
  return used;
}

static bool zstd_stream(const Zstd *z, const unsigned char *bytes, size_t length, unsigned char *to, size_t count) {
  ZstdBits b;
  if (!zstd_open_bits(&b, bytes, length)) return false;
  size_t i = 0;
  while (i < count) {
    // Five codes of at most 11 bits.
    uint64_t bits = zstd_peek(&b, 55);
    int used = 0;
    for (int n = 0; n < 5 && i < count; n++) {
      uint32_t place = (uint32_t)(bits >> (55 - used - z->log)) & ((1u << z->log) - 1);
      to[i++] = z->codes[place].symbol;
      used += z->codes[place].bits;
    }
    b.left -= used;
    if (b.left < 0) return false;
  }
  return b.left == 0;
}

// Returns how many bytes the literals of a block take, or 0.
static size_t zstd_literals(Zstd *z, const unsigned char *bytes, size_t length) {
  if (length < 1) return 0;
  int kind = bytes[0] & 3, format = bytes[0] >> 2 & 3;
  uint64_t header = 0;
  for (size_t i = 0; i < 5 && i < length; i++) header |= (uint64_t)bytes[i] << (8 * i);
  if (kind < 2) {
    size_t used = format == 1 ? 2 : format == 3 ? 3 : 1;
    size_t count = format == 1 ? header >> 4 & 0xfff : format == 3 ? header >> 4 & 0xfffff : header >> 3 & 31;
    size_t taken = kind == 0 ? count : 1;
    if (used + taken > length || count > ZSTD_BLOCK) return 0;
    if (kind == 0) memcpy(z->literals, bytes + used, count);
    else memset(z->literals, bytes[used], count);
    z->literal_count = count;
    return used + taken;
  }
  int bits = format < 2 ? 10 : format == 2 ? 14 : 18;
  size_t used = format < 2 ? 3 : format == 2 ? 4 : 5;
  size_t count = header >> 4 & ((1u << bits) - 1), size = header >> (4 + bits) & ((1u << bits) - 1);
  if (used + size > length || count > ZSTD_BLOCK) return 0;
  const unsigned char *at = bytes + used, *end = at + size;
  if (kind == 2) {
    size_t codes = zstd_huffman(z, at, size);
    if (codes == 0) return 0;
    at += codes;
  } else if (z->log == 0) {
    return 0;
  }
  z->literal_count = count;
  if (format == 0) return zstd_stream(z, at, (size_t)(end - at), z->literals, count) ? used + size : 0;
  if (end - at < 6) return 0;
  size_t sizes[4], part = (count + 3) / 4, all = 6;
  for (int i = 0; i < 3; i++) all += sizes[i] = at[2 * i] | (size_t)at[2 * i + 1] << 8;
  if (all > (size_t)(end - at) || part * 3 > count) return 0;
  sizes[3] = (size_t)(end - at) - all;
  at += 6;
  for (int i = 0; i < 4; i++) {
    if (!zstd_stream(z, at, sizes[i], z->literals + part * (size_t)i, i < 3 ? part : count - part * 3)) return 0;
    at += sizes[i];
  }
  return used + size;
}

static const uint32_t zstd_length_base[] = {0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 18, 20, 22, 24, 28, 32, 40, 48, 64, 128, 256, 512, 1024, 2048, 4096, 8192, 16384, 32768, 65536};
static const uint8_t zstd_length_bits[] = {0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 1, 1, 1, 2, 2, 3, 3, 4, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16};
static const uint32_t zstd_match_base[] = {3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23, 24, 25, 26, 27, 28, 29, 30, 31, 32, 33, 34, 35, 37, 39, 41, 43, 47, 51, 59, 67, 83, 99, 131, 259, 515, 1027, 2051, 4099, 8195, 16387, 32771, 65539};
static const uint8_t zstd_match_bits[] = {0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 1, 1, 1, 2, 2, 3, 3, 4, 4, 5, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16};
static const int16_t zstd_length_counts[] = {4, 3, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 1, 1, 1, 2, 2, 2, 2, 2, 2, 2, 2, 2, 3, 2, 1, 1, 1, 1, 1, -1, -1, -1, -1};
static const int16_t zstd_match_counts[] = {1, 4, 3, 2, 2, 2, 2, 2, 2, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, -1, -1, -1, -1, -1, -1, -1};
static const int16_t zstd_offset_counts[] = {1, 1, 1, 1, 1, 1, 2, 2, 2, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, -1, -1, -1, -1, -1};

// Gets one of the three tables of a block. Returns the bytes behind it, or NULL.
static const unsigned char *zstd_get_table(Zstd *z, ZstdTable *table, int mode, const unsigned char *at, const unsigned char *end, const int16_t *usual, int usual_count, int usual_log, int most, int longest) {
  if (mode == 0) return zstd_table(table, usual, usual_count, usual_log) ? at : NULL;
  if (mode == 3) return z->has_tables ? at : NULL;
  if (mode == 1) {
    if (at == end || *at >= most) return NULL;
    table->states[0] = (ZstdState){0, *at, 0};
    table->log = 0;
    return at + 1;
  }
  int16_t counts[64];
  int symbols, log;
  size_t used = zstd_read_counts(at, (size_t)(end - at), counts, &symbols, most, longest, &log);
  return used > 0 && zstd_table(table, counts, symbols, log) ? at + used : NULL;
}

static bool zstd_block(Zstd *z, const unsigned char *bytes, size_t length, ByteBuffer *out, size_t start) {
  size_t used = zstd_literals(z, bytes, length);
  if (used == 0 || used >= length) return false;
  const unsigned char *at = bytes + used, *end = bytes + length;
  uint32_t count = *at++;
  if (count >= 128) {
    if (end - at < (count == 255 ? 2 : 1)) return false;
    if (count == 255) {
      count = (uint32_t)(at[0] | at[1] << 8) + 0x7f00;
      at += 2;
    } else {
      count = ((count - 128) << 8) + *at++;
    }
  }
  const unsigned char *literal = z->literals, *literal_end = literal + z->literal_count;
  if (count == 0) {
    byte_add(out, literal, z->literal_count);
    return at == end;
  }
  if (at == end) return false;
  int modes = *at++;
  if ((modes & 3) != 0) return false;
  if ((at = zstd_get_table(z, &z->lengths, modes >> 6, at, end, zstd_length_counts, 36, 6, 36, 9)) == NULL) return false;
  if ((at = zstd_get_table(z, &z->offsets, modes >> 4 & 3, at, end, zstd_offset_counts, 29, 5, 32, 8)) == NULL) return false;
  if ((at = zstd_get_table(z, &z->matches, modes >> 2 & 3, at, end, zstd_match_counts, 53, 6, 53, 9)) == NULL) return false;
  z->has_tables = true;
  ZstdBits b;
  if (!zstd_open_bits(&b, at, (size_t)(end - at))) return false;
  uint32_t length_state = (uint32_t)zstd_take(&b, z->lengths.log), offset_state = (uint32_t)zstd_take(&b, z->offsets.log), match_state = (uint32_t)zstd_take(&b, z->matches.log);
  size_t block_start = out->length;
  for (uint32_t i = 0; i < count; i++) {
    ZstdState l = z->lengths.states[length_state], o = z->offsets.states[offset_state], m = z->matches.states[match_state];
    uint64_t offset = (UINT64_C(1) << o.symbol) + zstd_take(&b, o.symbol);
    size_t match = zstd_match_base[m.symbol] + (size_t)zstd_take(&b, zstd_match_bits[m.symbol]);
    size_t literals = zstd_length_base[l.symbol] + (size_t)zstd_take(&b, zstd_length_bits[l.symbol]);
    if (offset > 3) {
      offset -= 3;
      z->repeated[2] = z->repeated[1];
      z->repeated[1] = z->repeated[0];
      z->repeated[0] = (uint32_t)offset;
    } else {
      // One of the last three. Without literals, it is the one after that.
      int index = (int)offset - 1 + (literals == 0);
      offset = index == 3 ? z->repeated[0] - 1 : z->repeated[index];
      if (index > 1) z->repeated[2] = z->repeated[1];
      if (index > 0) z->repeated[1] = z->repeated[0];
      z->repeated[0] = (uint32_t)offset;
    }
    if (i + 1 < count) {
      length_state = l.base + (uint32_t)zstd_take(&b, l.bits);
      match_state = m.base + (uint32_t)zstd_take(&b, m.bits);
      offset_state = o.base + (uint32_t)zstd_take(&b, o.bits);
    }
    if (b.left < 0 || (size_t)(literal_end - literal) < literals) return false;
    byte_add(out, literal, literals);
    literal += literals;
    if (offset == 0 || offset > out->length - start || out->length - block_start + match > ZSTD_BLOCK) return false;
    byte_repeat(out, (size_t)offset, match);
  }
  byte_add(out, literal, (size_t)(literal_end - literal));
  return b.left == 0 && out->length - block_start <= ZSTD_BLOCK;
}

static inline uint64_t turn_left(uint64_t value, int by) { return value << by | value >> (64 - by); }

// xxHash64 with the seed 0, the checksum of Zstandard.
static uint64_t xxhash64(const unsigned char *at, size_t length) {
  const uint64_t p1 = 0x9e3779b185ebca87, p2 = 0xc2b2ae3d27d4eb4f, p3 = 0x165667b19e3779f9, p4 = 0x85ebca77c2b2ae63, p5 = 0x27d4eb2f165667c5;
  const unsigned char *end = at + length;
  uint64_t hash = p5, word;
  if (length >= 32) {
    uint64_t v[4] = {p1 + p2, p2, 0, -p1};
    for (; end - at >= 32; at += 32)
      for (int i = 0; i < 4; i++) {
        memcpy(&word, at + 8 * i, 8);
        v[i] = turn_left(v[i] + word * p2, 31) * p1;
      }
    hash = turn_left(v[0], 1) + turn_left(v[1], 7) + turn_left(v[2], 12) + turn_left(v[3], 18);
    for (int i = 0; i < 4; i++) hash = (hash ^ turn_left(v[i] * p2, 31) * p1) * p1 + p4;
  }
  hash += length;
  for (; end - at >= 8; at += 8) {
    memcpy(&word, at, 8);
    hash = turn_left(hash ^ turn_left(word * p2, 31) * p1, 27) * p1 + p4;
  }
  if (end - at >= 4) {
    uint32_t four;
    memcpy(&four, at, 4);
    hash = turn_left(hash ^ four * p1, 23) * p2 + p3;
    at += 4;
  }
  for (; at < end; at++) hash = turn_left(hash ^ *at * p5, 11) * p1;
  hash = (hash ^ hash >> 33) * p2;
  hash = (hash ^ hash >> 29) * p3;
  return hash ^ hash >> 32;
}

static bool unzstd(const unsigned char *at, size_t length, ByteBuffer *out, size_t limit) {
  const unsigned char *end = at + length;
  size_t before = out->length;
  Zstd *z = malloc(sizeof *z);
  if (z == NULL) out_of_memory();
  bool is_right = length > 0;
  while (is_right && at < end) {
    uint32_t magic = 0;
    if (end - at >= 4) memcpy(&magic, at, 4);
    if (magic >> 4 == 0x184d2a5 && end - at >= 8) {
      // Something else that readers have to skip.
      uint32_t size;
      memcpy(&size, at + 4, 4);
      is_right = (size_t)(end - at - 8) >= size;
      at += is_right ? 8 + (size_t)size : 0;
      continue;
    }
    if (magic != 0xfd2fb528 || end - at < 6) {
      is_right = false;
      break;
    }
    int about = at[4];
    at += 5;
    bool is_single = about >> 5 & 1;
    size_t dictionary = (size_t[]){0, 1, 2, 4}[about & 3], sizes = (size_t[]){is_single, 2, 4, 8}[about >> 6];
    // A dictionary would have to come from somewhere else.
    is_right = dictionary == 0 && (about & 8) == 0 && (size_t)(end - at) >= sizes + !is_single;
    if (!is_right) break;
    at += sizes + !is_single;
    z->log = 0;
    z->has_tables = false;
    z->repeated[0] = 1;
    z->repeated[1] = 4;
    z->repeated[2] = 8;
    size_t start = out->length;
    for (bool is_last = false; is_right && !is_last;) {
      if (end - at < 3) {
        is_right = false;
        break;
      }
      uint32_t header = (uint32_t)(at[0] | at[1] << 8 | at[2] << 16);
      at += 3;
      is_last = header & 1;
      int kind = header >> 1 & 3;
      size_t size = header >> 3, taken = kind == 1 ? 1 : size;
      if (kind == 3 || size > ZSTD_BLOCK || (size_t)(end - at) < taken) {
        is_right = false;
      } else if (kind == 0) {
        byte_add(out, at, size);
      } else if (kind == 1) {
        byte_room(out, size + 1);
        memset(out->bytes + out->length, *at, size);
        out->length += size;
      } else {
        is_right = zstd_block(z, at, size, out, start);
      }
      if (out->length - before > limit) is_right = false;
      if (is_right) at += taken;
    }
    if (is_right && about & 4) {
      uint32_t sum = 0;
      is_right = end - at >= 4;
      if (is_right) memcpy(&sum, at, 4);
      is_right = is_right && sum == (uint32_t)xxhash64(out->bytes + start, out->length - start);
      at += 4;
    }
  }
  free(z);
  return is_right;
}
