// The headers of HTTP/2, for 'jez.http': HPACK, as in RFC 7541, and the rules of
// RFC 9113 for what a message can have. Everything else is in 'two.jez'.
//
// What the last call has read or written stays with the thread, in `two`, until
// `jez_http2_done` or the next call.

typedef struct {
  const char *name, *value;
} StaticHeader;

static const StaticHeader static_headers[] = {
    {":authority", ""}, {":method", "GET"}, {":method", "POST"}, {":path", "/"}, {":path", "/index.html"}, {":scheme", "http"},
    {":scheme", "https"}, {":status", "200"}, {":status", "204"}, {":status", "206"}, {":status", "304"}, {":status", "400"},
    {":status", "404"}, {":status", "500"}, {"accept-charset", ""}, {"accept-encoding", "gzip, deflate"}, {"accept-language", ""},
    {"accept-ranges", ""}, {"accept", ""}, {"access-control-allow-origin", ""}, {"age", ""}, {"allow", ""}, {"authorization", ""},
    {"cache-control", ""}, {"content-disposition", ""}, {"content-encoding", ""}, {"content-language", ""}, {"content-length", ""},
    {"content-location", ""}, {"content-range", ""}, {"content-type", ""}, {"cookie", ""}, {"date", ""}, {"etag", ""}, {"expect", ""},
    {"expires", ""}, {"from", ""}, {"host", ""}, {"if-match", ""}, {"if-modified-since", ""}, {"if-none-match", ""}, {"if-range", ""},
    {"if-unmodified-since", ""}, {"last-modified", ""}, {"link", ""}, {"location", ""}, {"max-forwards", ""}, {"proxy-authenticate", ""},
    {"proxy-authorization", ""}, {"range", ""}, {"referer", ""}, {"refresh", ""}, {"retry-after", ""}, {"server", ""}, {"set-cookie", ""},
    {"strict-transport-security", ""}, {"transfer-encoding", ""}, {"user-agent", ""}, {"vary", ""}, {"via", ""}, {"www-authenticate", ""}};

enum { STATIC_COUNT = sizeof static_headers / sizeof *static_headers };
_Static_assert(STATIC_COUNT == 61, "the RFC has 61 of these");

// The code of Huffman. Codes of the same length follow each other in the order of
// their characters, and longer ones come after shorter ones, so the lengths say it all.
static const unsigned char code_lengths[256] = {
    13, 23, 28, 28, 28, 28, 28, 28, 28, 24, 30, 28, 28, 30, 28, 28, 28, 28, 28, 28, 28, 28, 30, 28, 28, 28, 28, 28, 28, 28, 28, 28,  //
    6,  10, 10, 12, 13, 6,  8,  11, 10, 10, 8,  11, 8,  6,  6,  6,  5,  5,  5,  6,  6,  6,  6,  6,  6,  6,  7,  8,  15, 6,  12, 10,  //
    13, 6,  7,  7,  7,  7,  7,  7,  7,  7,  7,  7,  7,  7,  7,  7,  7,  7,  7,  7,  7,  7,  7,  7,  8,  7,  8,  13, 19, 13, 14, 6,   //
    15, 5,  6,  5,  6,  5,  6,  6,  6,  5,  7,  7,  6,  6,  6,  5,  6,  7,  6,  5,  5,  6,  7,  7,  7,  7,  7,  15, 11, 14, 13, 28,  //
    20, 22, 20, 20, 22, 22, 22, 23, 22, 23, 23, 23, 23, 23, 24, 23, 24, 24, 22, 23, 24, 23, 23, 23, 23, 21, 22, 23, 22, 23, 23, 24,  //
    22, 21, 20, 22, 22, 23, 23, 21, 23, 22, 22, 24, 21, 22, 23, 23, 21, 21, 22, 21, 23, 22, 23, 23, 20, 22, 22, 22, 23, 22, 22, 23,  //
    26, 26, 20, 19, 22, 23, 22, 25, 26, 26, 26, 27, 27, 26, 24, 25, 19, 21, 26, 27, 27, 26, 27, 24, 21, 21, 26, 26, 28, 27, 27, 27,  //
    20, 24, 20, 21, 22, 21, 21, 23, 22, 22, 25, 25, 24, 24, 26, 23, 26, 27, 26, 26, 27, 27, 27, 27, 27, 28, 27, 27, 27, 27, 27, 26};

enum { LONGEST_CODE = 30 };

static struct {
  uint32_t code[256];
  uint32_t first[LONGEST_CODE + 2];  // the first code with each length
  int32_t count[LONGEST_CODE + 2], place[LONGEST_CODE + 2];
  unsigned char character[256];  // in the order of their codes
} huffman;
static pthread_once_t huffman_once = PTHREAD_ONCE_INIT;

static void make_huffman(void) {
  uint32_t code = 0;
  int32_t place = 0;
  for (int length = 1; length <= LONGEST_CODE; length++) {
    code <<= 1;
    huffman.first[length] = code;
    huffman.place[length] = place;
    for (int c = 0; c < 256; c++)
      if (code_lengths[c] == length) {
        huffman.code[c] = code++;
        huffman.character[place++] = (unsigned char)c;
        huffman.count[length]++;
      }
  }
}

static bool add_unpacked(const unsigned char *bytes, int64_t size, ByteBuffer *out) {
  pthread_once(&huffman_once, make_huffman);
  uint64_t bits = 0;
  int count = 0;  // how many of the lower bits of `bits` aren't used yet
  int64_t at = 0;
  byte_room(out, (size_t)size * 2);
  while (true) {
    while (count <= 56 && at < size) {
      bits = bits << 8 | bytes[at++];
      count += 8;
    }
    int length = 5;
    uint32_t place = 0;
    for (; length <= LONGEST_CODE && length <= count; length++) {
      place = (uint32_t)(bits >> (count - length)) & ((1u << length) - 1);
      if (place - huffman.first[length] < (uint32_t)huffman.count[length] && place >= huffman.first[length]) break;
    }
    if (length > LONGEST_CODE) return false;
    // The rest has to be the start of the longest code, which only has ones.
    if (length > count) return count < 8 && (bits & ((1u << count) - 1)) == (1u << count) - 1;
    unsigned char c = huffman.character[huffman.place[length] + (int32_t)(place - huffman.first[length])];
    byte_add(out, &c, 1);
    count -= length;
  }
}

static int64_t packed_size(const unsigned char *bytes, int64_t size) {
  int64_t bits = 0;
  for (int64_t i = 0; i < size; i++) bits += code_lengths[bytes[i]];
  return (bits + 7) / 8;
}

// What a side has sent before and can refer to: a table whose newest entry is the
// first one. It lies in an Array[Long] of 'two.jez'.
enum { TABLE_BYTES = 4096, ENTRY_COST = 32 };

typedef struct {
  int32_t limit, used, count, newest, end;
  struct {
    int32_t at, name_size, value_size;
  } entries[TABLE_BYTES / ENTRY_COST];  // a ring
  unsigned char text[2 * TABLE_BYTES];  // names and values, each entry behind the older ones
} HeaderTable;

enum { MOST_ENTRIES = TABLE_BYTES / ENTRY_COST };

int32_t jez_http2_table_size(void) { return (int32_t)((sizeof(HeaderTable) + 7) / 8); }
void jez_http2_table(Array *array) { ((HeaderTable *)(array + 1))->limit = TABLE_BYTES; }

static int oldest_of(const HeaderTable *table) { return (table->newest - table->count + 1 + MOST_ENTRIES) % MOST_ENTRIES; }

static void drop_entries(HeaderTable *table, int64_t room) {
  while (table->count > 0 && table->used > room) {
    int oldest = oldest_of(table);
    table->used -= table->entries[oldest].name_size + table->entries[oldest].value_size + ENTRY_COST;
    table->count--;
  }
}

static void add_entry(HeaderTable *table, const unsigned char *name, int64_t name_size, const unsigned char *value, int64_t value_size) {
  int64_t cost = name_size + value_size + ENTRY_COST;
  drop_entries(table, table->limit - cost);
  if (cost > table->limit) return;
  if (table->end + name_size + value_size > (int64_t)sizeof table->text) {
    int oldest = oldest_of(table);
    int32_t from = table->count == 0 ? table->end : table->entries[oldest].at;
    memmove(table->text, table->text + from, (size_t)(table->end - from));
    for (int i = 0; i < table->count; i++) table->entries[(oldest + i) % MOST_ENTRIES].at -= from;
    table->end -= from;
  }
  table->newest = (table->newest + 1) % MOST_ENTRIES;
  table->entries[table->newest].at = table->end;
  table->entries[table->newest].name_size = (int32_t)name_size;
  table->entries[table->newest].value_size = (int32_t)value_size;
  if (name_size > 0) memcpy(table->text + table->end, name, (size_t)name_size);
  if (value_size > 0) memcpy(table->text + table->end + name_size, value, (size_t)value_size);
  table->end += (int32_t)(name_size + value_size);
  table->used += (int32_t)cost;
  table->count++;
}

// Reading

enum { FOR_REQUEST = 0, FOR_ANSWER = 1, FOR_TRAILERS = 2 };

// The numbers that 'two.jez' asks for: these, and then the places of all headers, as in `Head`.
enum { METHOD = 0, SCHEME = 2, AUTHORITY = 4, PATH = 6, STATUS = 8, LENGTH, EXPECTS, COOKIES, HEADERS };

static _Thread_local struct {
  ByteBuffer text;
  ByteBuffer numbers;  // each an `int32_t`, except the length, which is in `length`
  int64_t length;
} two;

void jez_http2_done(void) {
  free(two.text.bytes);
  free(two.numbers.bytes);
  two.text = two.numbers = (ByteBuffer){0};
}

int64_t jez_http2_number(int32_t place) { return place == LENGTH ? two.length : ((const int32_t *)(void *)two.numbers.bytes)[place]; }

Text *jez_http2_text(int32_t place) {
  const int32_t *numbers = (const int32_t *)(void *)two.numbers.bytes;
  return text_or_latin((const char *)two.text.bytes + numbers[place], numbers[place + 1] - numbers[place]);
}

typedef struct {
  const unsigned char *at, *end;
} HeaderBlock;

// A number whose first part is in the lower `bits` of a byte. Returns -1 if it is damaged or too large.
static int64_t read_number(HeaderBlock *block, int bits) {
  if (block->at == block->end) return -1;
  int64_t mask = (1 << bits) - 1, number = *block->at++ & mask;
  if (number < mask) return number;
  for (int shift = 0; shift <= 21; shift += 7) {
    if (block->at == block->end) return -1;
    unsigned char c = *block->at++;
    number += (int64_t)(c & 0x7F) << shift;
    if (c < 0x80) return number;
  }
  return -1;
}

// Adds a text to `two.text`.
static bool read_text(HeaderBlock *block) {
  if (block->at == block->end) return false;
  bool is_packed = *block->at & 0x80;
  int64_t size = read_number(block, 7);
  if (size < 0 || size > block->end - block->at) return false;
  const unsigned char *from = block->at;
  block->at += size;
  if (is_packed) return add_unpacked(from, size, &two.text);
  byte_add(&two.text, from, (size_t)size);
  return true;
}

static bool add_known(const HeaderTable *table, int64_t index, bool with_value, size_t *name_end) {
  if (index < 1 || index > STATIC_COUNT + table->count) return false;
  if (index <= STATIC_COUNT) {
    const StaticHeader *found = &static_headers[index - 1];
    byte_add(&two.text, found->name, strlen(found->name));
    *name_end = two.text.length;
    if (with_value) byte_add(&two.text, found->value, strlen(found->value));
    return true;
  }
  int place = (table->newest - (int)(index - STATIC_COUNT - 1) + MOST_ENTRIES) % MOST_ENTRIES;
  const unsigned char *text = table->text + table->entries[place].at;
  int32_t name_size = table->entries[place].name_size;
  byte_add(&two.text, text, (size_t)name_size);
  *name_end = two.text.length;
  if (with_value) byte_add(&two.text, text + name_size, (size_t)table->entries[place].value_size);
  return true;
}

static void set_place(int place, size_t from, size_t to) {
  int32_t *numbers = (int32_t *)(void *)two.numbers.bytes;
  numbers[place] = (int32_t)from;
  numbers[place + 1] = (int32_t)to;
}

static bool has_word(const unsigned char *bytes, size_t size, const char *word) { return size == strlen(word) && memcmp(bytes, word, size) == 0; }

static bool is_target(const unsigned char *path, size_t size) {
  for (size_t i = 0; i < size; i++)
    if (path[i] <= ' ' || path[i] >= 0x7F || path[i] == '#') return false;
  return size > 0;
}

// Checks a header that has just been read, and adds it to the numbers. Returns 0 or what is wrong.
static int32_t take_header(int kind, size_t from, size_t name_end, size_t to, int32_t most, bool *has_others) {
  const unsigned char *name = two.text.bytes + from, *value = two.text.bytes + name_end;
  size_t name_size = name_end - from, size = to - name_end;
  for (size_t i = 0; i < size; i++)
    if (!is_in_value(value[i])) return BAD_VALUE;
  if (size > 0 && (value[0] == ' ' || value[0] == '\t' || value[size - 1] == ' ' || value[size - 1] == '\t')) return BAD_VALUE;
  int32_t *numbers = (int32_t *)(void *)two.numbers.bytes;
  if (name_size > 0 && name[0] == ':') {
    static const char *const names[] = {":method", ":scheme", ":authority", ":path"};
    if (*has_others || kind == FOR_TRAILERS) return BAD_TWO;
    if (kind == FOR_ANSWER) {
      if (!has_word(name, name_size, ":status") || numbers[STATUS] != 0 || size != 3 || value[0] < '1' || value[0] > '5' || value[1] < '0' || value[1] > '9' || value[2] < '0' || value[2] > '9') return BAD_TWO;
      numbers[STATUS] = (value[0] - '0') * 100 + (value[1] - '0') * 10 + (value[2] - '0');
      return 0;
    }
    for (int i = 0; i < 4; i++)
      if (has_word(name, name_size, names[i])) {
        if (numbers[2 * i] >= 0) return BAD_TWO;
        set_place(2 * i, name_end, to);
        return 0;
      }
    return BAD_TWO;
  }
  *has_others = true;
  if (name_size == 0) return BAD_NAME;
  for (size_t i = 0; i < name_size; i++)
    if (!is_token(name[i]) || (name[i] >= 'A' && name[i] <= 'Z')) return BAD_NAME;
  static const char *const forbidden[] = {"connection", "proxy-connection", "keep-alive", "transfer-encoding", "upgrade"};
  for (size_t i = 0; i < sizeof forbidden / sizeof *forbidden; i++)
    if (has_word(name, name_size, forbidden[i])) return BAD_TWO;
  if (has_word(name, name_size, "te") && !(kind == FOR_REQUEST && is_same_word(value, (int64_t)size, "trailers"))) return BAD_TWO;
  if (kind == FOR_TRAILERS) return 0;
  if (has_word(name, name_size, "content-length")) {
    int64_t length = read_length(value, (int64_t)size);
    if (length < 0 || (two.length >= 0 && two.length != length)) return BAD_LENGTH;
    two.length = length;
  }
  if (kind == FOR_REQUEST && has_word(name, name_size, "expect")) {
    if (!is_same_word(value, (int64_t)size, "100-continue")) return UNKNOWN_EXPECT;
    numbers[EXPECTS] = 1;
  }
  if (has_word(name, name_size, "cookie")) numbers[COOKIES]++;
  int64_t count = (int64_t)(two.numbers.length / sizeof(int32_t) - HEADERS) / 4;
  if (count == most) return MANY_HEADERS;
  int32_t place[4] = {(int32_t)from, (int32_t)name_end, (int32_t)name_end, (int32_t)to};
  byte_add(&two.numbers, place, sizeof place);
  return 0;
}

// What a request needs all together.
static int32_t check_request(void) {
  const int32_t *numbers = (const int32_t *)(void *)two.numbers.bytes;
  const unsigned char *text = two.text.bytes;
  if (numbers[METHOD] < 0) return BAD_TWO;
  const unsigned char *method = text + numbers[METHOD], *path = text + numbers[PATH];
  size_t method_size = (size_t)(numbers[METHOD + 1] - numbers[METHOD]), path_size = (size_t)(numbers[PATH + 1] - numbers[PATH]);
  if (method_size == 0) return BAD_TWO;
  for (size_t i = 0; i < method_size; i++)
    if (!is_token(method[i])) return BAD_TWO;
  if (has_word(method, method_size, "CONNECT")) return HAS_CONNECT;
  if (numbers[SCHEME] < 0 || numbers[PATH] < 0 || !is_target(path, path_size)) return BAD_TWO;
  if (path[0] != '/' && !(path_size == 1 && path[0] == '*' && has_word(method, method_size, "OPTIONS"))) return BAD_TWO;
  const unsigned char *host = numbers[AUTHORITY] < 0 ? NULL : text + numbers[AUTHORITY];
  size_t host_size = host == NULL ? 0 : (size_t)(numbers[AUTHORITY + 1] - numbers[AUTHORITY]);
  int64_t count = (int64_t)(two.numbers.length / sizeof(int32_t) - HEADERS) / 4;
  bool has_header = false;
  for (int64_t i = 0; i < count; i++) {
    const int32_t *place = numbers + HEADERS + 4 * i;
    if (!has_word(text + place[0], (size_t)(place[1] - place[0]), "host")) continue;
    size_t size = (size_t)(place[3] - place[2]);
    if (has_header || (host != NULL && (size != host_size || strncasecmp((const char *)host, (const char *)text + place[2], size) != 0))) return BAD_HOST;
    has_header = true;
    host = text + place[2];
    host_size = size;
  }
  if (host_size == 0) return BAD_HOST;
  for (size_t i = 0; i < host_size; i++)
    if (!is_in_host(host[i])) return BAD_HOST;
  return 0;
}

// Reads a whole block of headers. Returns how many there are, what is wrong with
// the message, or `BAD_TABLE` if nothing after it can be understood.
int32_t jez_http2_read(Array *table_array, const Array *array, int32_t start, int32_t end, int32_t kind, int32_t most, int32_t most_bytes) {
  HeaderTable *table = (HeaderTable *)(table_array + 1);
  HeaderBlock block = {BYTES(array) + start, BYTES(array) + end};
  two.text.length = 0;
  two.numbers.length = 0;
  two.length = -1;
  static const int32_t none[HEADERS] = {-1, -1, -1, -1, -1, -1, -1, -1, 0, 0, 0, 0};
  byte_add(&two.numbers, none, sizeof none);
  byte_room(&two.text, 1);
  int32_t problem = 0;
  int64_t total = 0;
  bool has_others = false, is_first = true;
  while (block.at < block.end) {
    unsigned char c = *block.at;
    if ((c & 0xE0) == 0x20) {
      // Another size for the table, which only comes first.
      int64_t size = read_number(&block, 5);
      if (!is_first || size < 0 || size > TABLE_BYTES) return BAD_TABLE;
      table->limit = (int32_t)size;
      drop_entries(table, size);
      continue;
    }
    is_first = false;
    size_t from = two.text.length, name_end = from;
    if (c & 0x80) {
      if (!add_known(table, read_number(&block, 7), true, &name_end)) return BAD_TABLE;
    } else {
      bool is_kept = c & 0x40;
      int64_t index = read_number(&block, is_kept ? 6 : 4);
      if (index < 0 || !(index == 0 ? read_text(&block) : add_known(table, index, false, &name_end))) return BAD_TABLE;
      name_end = two.text.length;
      if (!read_text(&block)) return BAD_TABLE;
      if (is_kept) add_entry(table, two.text.bytes + from, (int64_t)(name_end - from), two.text.bytes + name_end, (int64_t)(two.text.length - name_end));
    }
    size_t to = two.text.length;
    total += (int64_t)(to - from) + ENTRY_COST;
    if (problem == 0) problem = total > (int64_t)most_bytes + (int64_t)most * ENTRY_COST ? LARGE_HEAD : take_header(kind, from, name_end, to, most, &has_others);
    // The table has to go on, also for a message that is wrong. Its text isn't needed.
    if (problem != 0) two.text.length = 0;
  }
  if (problem == 0 && kind == FOR_REQUEST) problem = check_request();
  if (problem == 0 && kind == FOR_ANSWER && ((const int32_t *)(void *)two.numbers.bytes)[STATUS] == 0) problem = BAD_TWO;
  return problem != 0 ? problem : (int32_t)((two.numbers.length / sizeof(int32_t) - HEADERS) / 4);
}

// Writing

static void add_number(ByteBuffer *out, unsigned char start, int bits, int64_t number) {
  int64_t mask = (1 << bits) - 1;
  unsigned char c = (unsigned char)(start | (number < mask ? number : mask));
  byte_add(out, &c, 1);
  if (number < mask) return;
  for (number -= mask; number >= 0x80; number >>= 7) {
    c = (unsigned char)(0x80 | (number & 0x7F));
    byte_add(out, &c, 1);
  }
  c = (unsigned char)number;
  byte_add(out, &c, 1);
}

static void add_text(ByteBuffer *out, const unsigned char *bytes, int64_t size) {
  int64_t packed = packed_size(bytes, size);
  if (packed >= size) {
    add_number(out, 0, 7, size);
    byte_add(out, bytes, (size_t)size);
    return;
  }
  pthread_once(&huffman_once, make_huffman);
  add_number(out, 0x80, 7, packed);
  byte_room(out, (size_t)packed);
  unsigned char *to = out->bytes + out->length;
  uint64_t bits = 0;
  int count = 0;
  for (int64_t i = 0; i < size; i++) {
    bits = bits << code_lengths[bytes[i]] | huffman.code[bytes[i]];
    for (count += code_lengths[bytes[i]]; count >= 8; count -= 8) *to++ = (unsigned char)(bits >> (count - 8));
  }
  if (count > 0) *to++ = (unsigned char)(bits << (8 - count) | (0xFFu >> count));
  out->length += (size_t)packed;
}

// Makes the frames for headers. `text` has a line for each name and each value. Only
// the static table is used, so the frames of several streams can be made in any order.
// Returns their size, for `jez_http2_bytes`.
int32_t jez_http2_head(const Text *text, int32_t stream, bool ends, int32_t frame_size) {
  ByteBuffer block = {0};
  const char *at = text->bytes, *end = at + text->length;
  while (at < end) {
    const char *name_end = memchr(at, '\n', (size_t)(end - at));
    const char *value = name_end + 1;
    const char *value_end = memchr(value, '\n', (size_t)(end - value));
    int64_t name_size = name_end - at, size = value_end - value;
    int index = 0;
    bool is_whole = false;
    for (int i = 0; i < STATIC_COUNT && !is_whole; i++) {
      const char *known = static_headers[i].name;
      if (strncasecmp(known, at, (size_t)name_size) != 0 || known[name_size] != 0) continue;
      if (index == 0) index = i + 1;
      if (has_word((const unsigned char *)value, (size_t)size, static_headers[i].value) && size > 0) {
        index = i + 1;
        is_whole = true;
      }
    }
    if (is_whole) add_number(&block, 0x80, 7, index);
    else {
      // Nobody on the way may keep these in a table, where someone could guess them.
      bool is_secret = is_same_word((const unsigned char *)at, name_size, "authorization") || is_same_word((const unsigned char *)at, name_size, "cookie") || is_same_word((const unsigned char *)at, name_size, "set-cookie");
      add_number(&block, is_secret ? 0x10 : 0, 4, index);
      if (index == 0) {
        ByteBuffer small = {0};
        byte_add(&small, at, (size_t)name_size);
        for (size_t i = 0; i < small.length; i++)
          if (small.bytes[i] >= 'A' && small.bytes[i] <= 'Z') small.bytes[i] |= 0x20;
        add_text(&block, small.bytes, name_size);
        free(small.bytes);
      }
      add_text(&block, (const unsigned char *)value, size);
    }
    at = value_end + 1;
  }
  two.text.length = 0;
  size_t done = 0;
  do {
    size_t size = block.length - done < (size_t)frame_size ? block.length - done : (size_t)frame_size;
    bool is_first = done == 0, is_last = done + size == block.length;
    unsigned char head[9] = {(unsigned char)(size >> 16), (unsigned char)(size >> 8), (unsigned char)size, is_first ? 1 : 9,
                             (unsigned char)((is_last ? 4 : 0) | (is_first && ends ? 1 : 0)),
                             (unsigned char)(stream >> 24), (unsigned char)(stream >> 16), (unsigned char)(stream >> 8), (unsigned char)stream};
    byte_add(&two.text, head, sizeof head);
    if (size > 0) byte_add(&two.text, block.bytes + done, size);
    done += size;
  } while (done < block.length);
  free(block.bytes);
  return (int32_t)two.text.length;
}

void jez_http2_bytes(Array *to) { memcpy(BYTES(to), two.text.bytes, two.text.length); }

// Headers that belong to one connection of HTTP/1.1, or that HTTP/2 says in another way.
bool jez_http2_is_left_out(const Text *name) {
  static const char *const names[] = {"connection", "proxy-connection", "keep-alive", "transfer-encoding", "upgrade", "te", "host", "content-length"};
  for (size_t i = 0; i < sizeof names / sizeof *names; i++)
    if (is_same_word((const unsigned char *)name->bytes, name->length, names[i])) return true;
  return false;
}
