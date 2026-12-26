// Deflate, as in RFC 1951: what is inside of gzip, zip and most Avro files.
//
// Both directions add to a `ByteBuffer`, whose memory belongs to the caller.

void byte_room(ByteBuffer *out, size_t more) {
  if (out->capacity - out->length >= more) return;
  size_t capacity = (out->length + more) * 2;
  unsigned char *bytes = realloc(out->bytes, capacity);
  if (bytes == NULL) out_of_memory();
  out->bytes = bytes;
  out->capacity = capacity;
}

void byte_add(ByteBuffer *out, const void *bytes, size_t length) {
  byte_room(out, length + 1);
  if (length > 0) memcpy(out->bytes + out->length, bytes, length);
  out->length += length;
}

static const uint16_t deflate_length_base[] = {3, 4, 5, 6, 7, 8, 9, 10, 11, 13, 15, 17, 19, 23, 27, 31, 35, 43, 51, 59, 67, 83, 99, 115, 131, 163, 195, 227, 258};
static const uint8_t deflate_length_bits[] = {0, 0, 0, 0, 0, 0, 0, 0, 1, 1, 1, 1, 2, 2, 2, 2, 3, 3, 3, 3, 4, 4, 4, 4, 5, 5, 5, 5, 0};
static const uint16_t deflate_distance_base[] = {1, 2, 3, 4, 5, 7, 9, 13, 17, 25, 33, 49, 65, 97, 129, 193, 257, 385, 513, 769, 1025, 1537, 2049, 3073, 4097, 6145, 8193, 12289, 16385, 24577};
static const uint8_t deflate_distance_bits[] = {0, 0, 0, 0, 1, 1, 2, 2, 3, 3, 4, 4, 5, 5, 6, 6, 7, 7, 8, 8, 9, 9, 10, 10, 11, 11, 12, 12, 13, 13};
static const uint8_t deflate_code_order[] = {16, 17, 18, 0, 8, 7, 9, 6, 10, 5, 11, 4, 12, 3, 13, 2, 14, 1, 15};

static uint32_t reverse_bits(uint32_t value, int count) {
  uint32_t result = 0;
  for (int i = 0; i < count; i++) result |= (value >> i & 1) << (count - 1 - i);
  return result;
}

// Reading

enum { INFLATE_FAST = 10, INFLATE_LONGEST = 15 };

// `fast` has the symbol and the length of every code of up to 10 bits. Longer ones are found by counting.
typedef struct {
  uint16_t fast[1 << INFLATE_FAST];
  uint16_t counts[INFLATE_LONGEST + 1], symbols[288];
} InflateTable;

typedef struct {
  const unsigned char *at, *end;
  uint64_t bits;
  int count;
  int missing;  // bits behind the end that were taken as 0
} BitReader;

static inline void bits_fill(BitReader *r) {
  if (r->end - r->at >= 8) {
    uint64_t more;
    memcpy(&more, r->at, 8);
    r->bits |= more << r->count;
    int bytes = (63 - r->count) >> 3;
    r->at += bytes;
    r->count += bytes * 8;
    return;
  }
  while (r->count <= 56) {
    if (r->at < r->end) r->bits |= (uint64_t)*r->at++ << r->count;
    else r->missing += 8;
    r->count += 8;
  }
}

static inline uint32_t bits_take(BitReader *r, int count) {
  uint32_t value = (uint32_t)(r->bits & ((UINT64_C(1) << count) - 1));
  r->bits >>= count;
  r->count -= count;
  return value;
}

// Whether more bits were used than there are.
static inline bool bits_ended(const BitReader *r) { return r->missing > r->count; }

static bool inflate_table(InflateTable *table, const uint8_t *lengths, int count) {
  memset(table->counts, 0, sizeof table->counts);
  memset(table->fast, 0, sizeof table->fast);
  for (int i = 0; i < count; i++) table->counts[lengths[i]]++;
  table->counts[0] = 0;
  int left = 1, used = 0;
  uint16_t starts[INFLATE_LONGEST + 2] = {0};
  uint32_t codes[INFLATE_LONGEST + 2] = {0};
  for (int length = 1; length <= INFLATE_LONGEST; length++) {
    left = left * 2 - table->counts[length];
    if (left < 0) return false;
    used += table->counts[length];
    starts[length + 1] = (uint16_t)(starts[length] + table->counts[length]);
    codes[length + 1] = (codes[length] + table->counts[length]) << 1;
  }
  // Only a single code, of one bit, may leave others unused.
  if (left > 0 && !(used == 0 || (used == 1 && table->counts[1] == 1))) return false;
  for (int i = 0; i < count; i++) {
    int length = lengths[i];
    if (length == 0) continue;
    table->symbols[starts[length]++] = (uint16_t)i;
    uint32_t code = codes[length]++;
    if (length > INFLATE_FAST) continue;
    for (uint32_t place = reverse_bits(code, length); place < 1 << INFLATE_FAST; place += 1u << length)
      table->fast[place] = (uint16_t)(i << 4 | length);
  }
  return true;
}

// Returns -1 for bits that are no code.
static inline int inflate_symbol(BitReader *r, const InflateTable *table) {
  uint16_t entry = table->fast[r->bits & ((1 << INFLATE_FAST) - 1)];
  if (entry != 0) {
    bits_take(r, entry & 15);
    return entry >> 4;
  }
  int code = 0, first = 0, index = 0;
  for (int length = 1; length <= INFLATE_LONGEST; length++) {
    code |= (int)(r->bits >> (length - 1) & 1);
    int count = table->counts[length];
    if (code - count < first) {
      bits_take(r, length);
      return table->symbols[index + code - first];
    }
    index += count;
    first = (first + count) << 1;
    code <<= 1;
  }
  return -1;
}

static bool inflate_tables(BitReader *r, InflateTable *literals, InflateTable *distances) {
  bits_fill(r);
  int literal_count = (int)bits_take(r, 5) + 257, distance_count = (int)bits_take(r, 5) + 1, code_count = (int)bits_take(r, 4) + 4;
  if (literal_count > 286 || distance_count > 30) return false;
  uint8_t lengths[320] = {0};
  for (int i = 0; i < code_count; i++) {
    bits_fill(r);
    lengths[deflate_code_order[i]] = (uint8_t)bits_take(r, 3);
  }
  if (!inflate_table(literals, lengths, 19)) return false;
  memset(lengths, 0, sizeof lengths);
  for (int i = 0; i < literal_count + distance_count;) {
    bits_fill(r);
    int symbol = inflate_symbol(r, literals);
    if (symbol < 0 || bits_ended(r)) return false;
    if (symbol < 16) {
      lengths[i++] = (uint8_t)symbol;
      continue;
    }
    if (symbol == 16 && i == 0) return false;
    uint8_t repeated = symbol == 16 ? lengths[i - 1] : 0;
    int times = symbol == 16 ? 3 + (int)bits_take(r, 2) : symbol == 17 ? 3 + (int)bits_take(r, 3) : 11 + (int)bits_take(r, 7);
    if (i + times > literal_count + distance_count) return false;
    while (times-- > 0) lengths[i++] = repeated;
  }
  return lengths[256] != 0 && inflate_table(literals, lengths, literal_count) && inflate_table(distances, lengths + literal_count, distance_count);
}

// Adds what the bytes stand for. `used` gets how many of them belong to it. Returns false if they are damaged,
// or if there would be more than `limit` bytes.
bool inflate(const unsigned char *bytes, size_t length, ByteBuffer *out, size_t limit, size_t *used) {
  BitReader r = {.at = bytes, .end = bytes + length};
  size_t start = out->length;
  InflateTable *tables = malloc(2 * sizeof *tables);
  if (tables == NULL) out_of_memory();
  bool is_right = true, is_last = false;
  while (is_right && !is_last) {
    bits_fill(&r);
    is_last = bits_take(&r, 1);
    int kind = (int)bits_take(&r, 2);
    if (bits_ended(&r) || kind == 3) {
      is_right = false;
    } else if (kind == 0) {
      bits_take(&r, r.count & 7);
      bits_fill(&r);
      uint32_t size = bits_take(&r, 16), inverse = bits_take(&r, 16);
      is_right = !bits_ended(&r) && size == (inverse ^ 0xffff);
      // Gives back the bytes that were read ahead.
      r.at -= (r.count - r.missing) / 8;
      r.bits = 0;
      r.count = r.missing = 0;
      if (!is_right || (size_t)(r.end - r.at) < size || out->length - start + size > limit) {
        is_right = false;
      } else {
        byte_add(out, r.at, size);
        r.at += size;
      }
    } else {
      if (kind == 1) {
        uint8_t lengths[288 + 30];
        for (int i = 0; i < 288; i++) lengths[i] = i < 144 ? 8 : i < 256 ? 9 : i < 280 ? 7 : 8;
        memset(lengths + 288, 5, 30);
        inflate_table(&tables[0], lengths, 288);
        // Two codes of 5 bits stay unused.
        inflate_table(&tables[1], lengths + 288, 30);
        memset(tables[1].fast, 0, sizeof tables[1].fast);
        for (uint32_t code = 0; code < 30; code++)
          for (uint32_t place = reverse_bits(code, 5); place < 1 << INFLATE_FAST; place += 32) tables[1].fast[place] = (uint16_t)(code << 4 | 5);
        memset(tables[1].counts, 0, sizeof tables[1].counts);
      } else {
        is_right = inflate_tables(&r, &tables[0], &tables[1]);
      }
      while (is_right) {
        bits_fill(&r);
        int symbol = inflate_symbol(&r, &tables[0]);
        if (symbol >= 0 && symbol < 256) {
          // Three of them need 45 bits, so one filling is enough.
          byte_room(out, 4);
          out->bytes[out->length++] = (unsigned char)symbol;
          symbol = inflate_symbol(&r, &tables[0]);
          if (symbol >= 0 && symbol < 256) {
            out->bytes[out->length++] = (unsigned char)symbol;
            if (bits_ended(&r) || out->length - start > limit) is_right = false;
            continue;
          }
          bits_fill(&r);
        }
        if (symbol == 256) {
          is_right = !bits_ended(&r) && out->length - start <= limit;
          break;
        }
        if (symbol < 0 || symbol > 285) {
          is_right = false;
          break;
        }
        size_t size = deflate_length_base[symbol - 257] + bits_take(&r, deflate_length_bits[symbol - 257]);
        bits_fill(&r);
        int place = inflate_symbol(&r, &tables[1]);
        if (place < 0 || place > 29) {
          is_right = false;
          break;
        }
        size_t distance = deflate_distance_base[place] + bits_take(&r, deflate_distance_bits[place]);
        if (bits_ended(&r) || distance > out->length - start || out->length - start + size > limit) is_right = false;
        else byte_repeat(out, distance, size);
      }
    }
  }
  free(tables);
  if (used != NULL) *used = (size_t)(r.at - bytes) - (size_t)((r.count - r.missing) / 8);
  return is_right;
}

// Writing

enum { DEFLATE_WINDOW = 32768, DEFLATE_HASHES = 32768, DEFLATE_SYMBOLS = 32768, DEFLATE_TRIES = 64, DEFLATE_ENOUGH = 128 };

typedef struct {
  ByteBuffer *out;
  uint64_t bits;
  int count;
} BitWriter;

static inline void bits_put(BitWriter *w, uint32_t value, int count) {
  w->bits |= (uint64_t)value << w->count;
  w->count += count;
  if (w->count < 32) return;
  byte_room(w->out, 8);
  uint32_t full = (uint32_t)w->bits;
  memcpy(w->out->bytes + w->out->length, &full, 4);
  w->out->length += 4;
  w->bits >>= 32;
  w->count -= 32;
}

static void bits_end(BitWriter *w) {
  for (; w->count > 0; w->count -= 8) {
    unsigned char byte = (unsigned char)w->bits;
    byte_add(w->out, &byte, 1);
    w->bits >>= 8;
  }
  w->bits = 0;
  w->count = 0;
}

typedef struct {
  uint16_t codes[288];
  uint8_t lengths[288];
} DeflateCodes;

typedef struct {
  uint32_t count;
  int16_t symbol;
} DeflateLeaf;

static int compare_leaves(const void *a, const void *b) {
  const DeflateLeaf *left = a, *right = b;
  if (left->count != right->count) return left->count < right->count ? -1 : 1;
  return left->symbol - right->symbol;
}

// Gives frequent symbols short codes, of at most `limit` bits.
static void deflate_codes(DeflateCodes *codes, const uint32_t *counts, int size, int limit) {
  DeflateLeaf leaves[288];
  int used = 0;
  for (int i = 0; i < size; i++)
    if (counts[i] > 0) leaves[used++] = (DeflateLeaf){counts[i], (int16_t)i};
  memset(codes, 0, sizeof *codes);
  // There have to be two codes at least, so that none has 0 bits.
  for (int i = 0; used < 2; i++)
    if (counts[i] == 0) leaves[used++] = (DeflateLeaf){1, (int16_t)i};
  qsort(leaves, (size_t)used, sizeof *leaves, compare_leaves);

  // Huffman's way with two rows, both in order: the leaves, and what was joined so far.
  uint32_t joined[288];
  int parent_of_leaf[288], parent_of_joined[288], leaf = 0, inner = 0;
  for (int made = 0; made < used - 1; made++) {
    uint32_t sum = 0;
    for (int i = 0; i < 2; i++) {
      if (leaf < used && (inner == made || leaves[leaf].count <= joined[inner])) {
        sum += leaves[leaf].count;
        parent_of_leaf[leaf++] = made;
      } else {
        sum += joined[inner];
        parent_of_joined[inner++] = made;
      }
    }
    joined[made] = sum;
  }
  int depths[288], of_length[INFLATE_LONGEST + 1] = {0};
  depths[used - 2] = 0;
  for (int i = used - 3; i >= 0; i--) depths[i] = depths[parent_of_joined[i]] + 1;
  for (int i = 0; i < used; i++) {
    int depth = depths[parent_of_leaf[i]] + 1;
    of_length[depth > limit ? limit : depth]++;
  }
  // Codes that were cut off take too much room, so shorter ones have to get longer.
  uint32_t taken = 0;
  for (int length = 1; length <= limit; length++) taken += (uint32_t)of_length[length] << (limit - length);
  while (taken > 1u << limit) {
    int length = limit - 1;
    while (of_length[length] == 0) length--;
    of_length[length]--;
    of_length[length + 1] += 2;
    of_length[limit]--;
    taken--;
  }
  // The rarest symbols come first, so they get the longest codes.
  int next = 0;
  for (int length = limit; length > 0; length--)
    for (int i = 0; i < of_length[length]; i++) codes->lengths[leaves[next++].symbol] = (uint8_t)length;
  uint32_t starts[INFLATE_LONGEST + 2] = {0};
  for (int length = 1; length <= limit; length++) starts[length + 1] = (starts[length] + (uint32_t)of_length[length]) << 1;
  for (int i = 0; i < size; i++)
    if (codes->lengths[i] > 0) codes->codes[i] = (uint16_t)reverse_bits(starts[codes->lengths[i]]++, codes->lengths[i]);
}

static inline int deflate_length_symbol(int length) {
  if (length == 258) return 28;
  int rest = length - 3;
  if (rest < 8) return rest;
  int top = 31 - __builtin_clz((unsigned)rest);
  return (top - 1) * 4 + (rest >> (top - 2) & 3);
}

static inline int deflate_distance_symbol(int distance) {
  int rest = distance - 1;
  if (rest < 4) return rest;
  int top = 31 - __builtin_clz((unsigned)rest);
  return top * 2 + (rest >> (top - 1) & 1);
}

// A literal has the distance 0.
typedef struct { uint16_t value, distance; } DeflateToken;

typedef struct {
  int32_t heads[DEFLATE_HASHES], before[DEFLATE_WINDOW];
  DeflateToken tokens[DEFLATE_SYMBOLS];
  uint32_t literal_counts[288], distance_counts[30];
  int count;
} Deflater;

static void deflate_stored(BitWriter *w, const unsigned char *bytes, size_t length, bool is_last) {
  do {
    size_t part = length < 65535 ? length : 65535;
    bits_put(w, is_last && part == length, 3);
    bits_end(w);
    uint16_t sizes[2] = {(uint16_t)part, (uint16_t)~part};
    byte_add(w->out, sizes, sizeof sizes);
    byte_add(w->out, bytes, part);
    bytes += part;
    length -= part;
  } while (length > 0);
}

static void deflate_block(Deflater *d, BitWriter *w, const unsigned char *bytes, size_t length, bool is_last) {
  DeflateCodes literals, distances, code_lengths;
  d->literal_counts[256] = 1;
  deflate_codes(&literals, d->literal_counts, 286, 15);
  deflate_codes(&distances, d->distance_counts, 30, 15);
  int literal_count = 286, distance_count = 30;
  while (literal_count > 257 && literals.lengths[literal_count - 1] == 0) literal_count--;
  while (distance_count > 1 && distances.lengths[distance_count - 1] == 0) distance_count--;

  // The lengths of the codes, with a short form for the same one several times.
  uint8_t all[320], symbols[320], extras[320];
  memcpy(all, literals.lengths, (size_t)literal_count);
  memcpy(all + literal_count, distances.lengths, (size_t)distance_count);
  int total = literal_count + distance_count, used = 0;
  uint32_t counts[19] = {0};
  for (int i = 0; i < total;) {
    int run = 1;
    while (i + run < total && all[i + run] == all[i]) run++;
    int symbol = all[i], extra = 0, step = 1;
    if (symbol == 0 && run >= 3) {
      step = run > 138 ? 138 : run;
      symbol = step > 10 ? 18 : 17;
      extra = step - (step > 10 ? 11 : 3);
    } else if (i > 0 && all[i - 1] == symbol && run >= 3) {
      step = run > 6 ? 6 : run;
      symbol = 16;
      extra = step - 3;
    }
    symbols[used] = (uint8_t)symbol;
    extras[used++] = (uint8_t)extra;
    counts[symbol]++;
    i += step;
  }
  deflate_codes(&code_lengths, counts, 19, 7);
  int code_count = 19;
  while (code_count > 4 && code_lengths.lengths[deflate_code_order[code_count - 1]] == 0) code_count--;

  uint64_t size = 17 + (uint64_t)code_count * 3;
  for (int i = 0; i < 19; i++) size += (uint64_t)counts[i] * (code_lengths.lengths[i] + (i == 16 ? 2u : i == 17 ? 3u : i == 18 ? 7u : 0u));
  for (int i = 0; i < 286; i++) size += (uint64_t)d->literal_counts[i] * (literals.lengths[i] + (i > 256 ? deflate_length_bits[i - 257] : 0u));
  for (int i = 0; i < 30; i++) size += (uint64_t)d->distance_counts[i] * (distances.lengths[i] + (uint32_t)deflate_distance_bits[i]);
  if (size / 8 >= length + length / 65535 * 5 + 5) {
    deflate_stored(w, bytes, length, is_last);
    return;
  }

  bits_put(w, (uint32_t)is_last | 2 << 1, 3);
  bits_put(w, (uint32_t)(literal_count - 257), 5);
  bits_put(w, (uint32_t)(distance_count - 1), 5);
  bits_put(w, (uint32_t)(code_count - 4), 4);
  for (int i = 0; i < code_count; i++) bits_put(w, code_lengths.lengths[deflate_code_order[i]], 3);
  for (int i = 0; i < used; i++) {
    bits_put(w, code_lengths.codes[symbols[i]], code_lengths.lengths[symbols[i]]);
    if (symbols[i] >= 16) bits_put(w, extras[i], symbols[i] == 16 ? 2 : symbols[i] == 17 ? 3 : 7);
  }
  for (int i = 0; i < d->count; i++) {
    DeflateToken token = d->tokens[i];
    if (token.distance == 0) {
      bits_put(w, literals.codes[token.value], literals.lengths[token.value]);
      continue;
    }
    int symbol = deflate_length_symbol(token.value), place = deflate_distance_symbol(token.distance);
    bits_put(w, literals.codes[symbol + 257], literals.lengths[symbol + 257]);
    bits_put(w, (uint32_t)(token.value - deflate_length_base[symbol]), deflate_length_bits[symbol]);
    bits_put(w, distances.codes[place], distances.lengths[place]);
    bits_put(w, (uint32_t)(token.distance - deflate_distance_base[place]), deflate_distance_bits[place]);
  }
  bits_put(w, literals.codes[256], literals.lengths[256]);
}

static inline uint32_t deflate_hash(const unsigned char *at) {
  uint32_t four;
  memcpy(&four, at, 4);
  return four * 2654435761u >> 17;
}

// Looks for the longest text before `at` that is the same, if it is longer than `least`.
static int deflate_find(const Deflater *d, const unsigned char *bytes, int32_t at, int32_t length, int least, int *distance) {
  int limit = length - at < 258 ? length - at : 258, best = least;
  if (limit < 4 || best >= limit) return least;
  int32_t place = d->heads[deflate_hash(bytes + at)];
  int tries = least >= 32 ? DEFLATE_TRIES / 4 : DEFLATE_TRIES;
  for (; tries > 0 && place >= 0 && at - place < DEFLATE_WINDOW; tries--) {
    if (bytes[place + best] == bytes[at + best]) {
      int same = deflate_same(bytes + place, bytes + at, limit);
      if (same > best) {
        best = same;
        *distance = at - place;
        if (best >= DEFLATE_ENOUGH || best == limit) break;
      }
    }
    int32_t next = d->before[place & (DEFLATE_WINDOW - 1)];
    if (next >= place) break;
    place = next;
  }
  return best;
}

static inline void deflate_remember(Deflater *d, const unsigned char *bytes, int32_t at, int32_t length) {
  if (length - at < 4) return;
  uint32_t hash = deflate_hash(bytes + at);
  d->before[at & (DEFLATE_WINDOW - 1)] = d->heads[hash];
  d->heads[hash] = at;
}

static inline void deflate_token(Deflater *d, int value, int distance) {
  d->tokens[d->count++] = (DeflateToken){(uint16_t)value, (uint16_t)distance};
  if (distance == 0) {
    d->literal_counts[value]++;
  } else {
    d->literal_counts[deflate_length_symbol(value) + 257]++;
    d->distance_counts[deflate_distance_symbol(distance)]++;
  }
}

// `length` has to fit in 31 bits.
void deflate(const unsigned char *bytes, size_t size, ByteBuffer *out) {
  Deflater *d = malloc(sizeof *d);
  if (d == NULL) out_of_memory();
  memset(d->heads, 0xff, sizeof d->heads);
  BitWriter w = {.out = out};
  int32_t length = (int32_t)size, at = 0, start = 0;
  int found = 0, distance = 0;
  bool is_open = false;  // whether the byte before `at` still has to be written, maybe with a match of `found` bytes
  do {
    d->count = 0;
    memset(d->literal_counts, 0, sizeof d->literal_counts);
    memset(d->distance_counts, 0, sizeof d->distance_counts);
    int32_t written = at - is_open;
    while (at < length && d->count < DEFLATE_SYMBOLS - 2) {
      int next_distance = 0, least = is_open && found > 3 ? found : 3;
      int next = found >= DEFLATE_ENOUGH ? least : deflate_find(d, bytes, at, length, least, &next_distance);
      if (next_distance == 0) next = 0;
      if (is_open && found > 3 && next <= found) {
        // The match that starts one byte before is better.
        deflate_token(d, found, distance);
        int32_t end = at - 1 + found;
        for (; at < end; at++) deflate_remember(d, bytes, at, length);
        written = at;
        is_open = false;
        found = 0;
        continue;
      }
      if (is_open) {
        deflate_token(d, bytes[at - 1], 0);
        written = at;
      }
      deflate_remember(d, bytes, at, length);
      is_open = true;
      found = next;
      distance = next_distance;
      at++;
    }
    if (at == length && is_open) {
      // A match can't start at the last byte.
      deflate_token(d, bytes[at - 1], 0);
      written = at;
      is_open = false;
    }
    deflate_block(d, &w, bytes + start, (size_t)(written - start), at == length);
    start = written;
  } while (at < length);
  bits_end(&w);
  free(d);
}

// The checksum of gzip

static uint32_t crc32_table[4][256];

static void crc32_prepare(void) {
  for (uint32_t i = 0; i < 256; i++) {
    uint32_t crc = i;
    for (int bit = 0; bit < 8; bit++) crc = crc >> 1 ^ (0xedb88320 & -(crc & 1));
    crc32_table[0][i] = crc;
  }
  for (int t = 1; t < 4; t++)
    for (int i = 0; i < 256; i++) crc32_table[t][i] = crc32_table[t - 1][i] >> 8 ^ crc32_table[0][crc32_table[t - 1][i] & 255];
}

uint32_t crc32_of(const unsigned char *bytes, size_t length) {
  static pthread_once_t once = PTHREAD_ONCE_INIT;
  pthread_once(&once, crc32_prepare);
  uint32_t crc = 0xffffffff;
  for (; length >= 4; bytes += 4, length -= 4) {
    uint32_t four;
    memcpy(&four, bytes, 4);
    crc ^= four;
    crc = crc32_table[3][crc & 255] ^ crc32_table[2][crc >> 8 & 255] ^ crc32_table[1][crc >> 16 & 255] ^ crc32_table[0][crc >> 24];
  }
  for (; length > 0; bytes++, length--) crc = crc >> 8 ^ crc32_table[0][(crc ^ *bytes) & 255];
  return ~crc;
}
