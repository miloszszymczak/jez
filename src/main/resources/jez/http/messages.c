// Reads the messages of HTTP/1.1, for 'jez.http'.
//
// Two servers that understand a message differently let an attacker hide a second
// one in it. So this accepts only one form of everything: lines end with CR LF, a
// body has either one length or chunks, and nothing is repaired. RFC 9112 allows
// more for the sake of old programs, but never requires it.

// What is wrong with a message. A result of -1 is the first one here.
static const struct {
  int32_t status;
  const char *reason;
} http_problems[] = {
    {400, "a line doesn't end with CR LF"},
    {400, "the first line is wrong"},
    {505, "the version is not HTTP/1.0 or HTTP/1.1"},
    {400, "the name of a header is wrong"},
    {400, "a header has a character that isn't allowed"},
    {400, "a header goes on in the next line"},
    {431, "the headers are too large"},
    {431, "there are too many headers"},
    {414, "the address is too long"},
    {400, "it needs exactly one correct 'Host'"},
    {400, "'Content-Length' is wrong"},
    {400, "it has 'Content-Length' and 'Transfer-Encoding'"},
    {501, "'chunked' is the only known 'Transfer-Encoding'"},
    {400, "'Transfer-Encoding' needs HTTP/1.1"},
    {400, "a chunk is wrong"},
    {413, "the body is too large"},
    {417, "'100-continue' is the only known 'Expect'"},
    {501, "CONNECT is not supported"},
    {400, "a header that matters for the whole message comes after its body"},
    {400, "it has something that HTTP/2 doesn't allow"},
    {400, "the headers are damaged"},
};

enum {
  BAD_LINE_END = -1,
  BAD_FIRST_LINE = -2,
  BAD_VERSION = -3,
  BAD_NAME = -4,
  BAD_VALUE = -5,
  FOLDED = -6,
  LARGE_HEAD = -7,
  MANY_HEADERS = -8,
  LONG_TARGET = -9,
  BAD_HOST = -10,
  BAD_LENGTH = -11,
  TWO_LENGTHS = -12,
  UNKNOWN_CODING = -13,
  EARLY_CODING = -14,
  BAD_CHUNK = -15,
  LARGE_BODY = -16,
  UNKNOWN_EXPECT = -17,
  HAS_CONNECT = -18,
  LATE_HEADER = -19,
  BAD_TWO = -20,
  BAD_TABLE = -21
};

int32_t jez_http_status(int32_t problem) { return http_problems[-problem - 1].status; }
Text *jez_http_reason(int32_t problem) { return text_of(http_problems[-problem - 1].reason, (int64_t)strlen(http_problems[-problem - 1].reason)); }

// A 'token' of the RFC, which names and methods are.
static bool is_token(unsigned char c) {
  if ((c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')) return true;
  return c != 0 && strchr("!#$%&'*+-.^_`|~", c) != NULL;
}

static bool is_in_value(unsigned char c) { return c == '\t' || (c >= ' ' && c != 0x7F); }

static bool is_same_word(const unsigned char *bytes, int64_t size, const char *word) {
  return size == (int64_t)strlen(word) && strncasecmp((const char *)bytes, word, (size_t)size) == 0;
}

// Looks for the empty line after the headers of a message that starts at `start`.
// Everything before `from` has been searched. Returns the position after it, or 0
// if it isn't there yet.
int32_t jez_http_end(const Array *array, int32_t start, int32_t from, int32_t end) {
  const unsigned char *bytes = BYTES(array);
  // Something else than HTTP, such as the start of TLS, may never send a line.
  if (from == start && start < end && !is_token(bytes[start])) return BAD_FIRST_LINE;
  for (int32_t i = from; i < end; i++) {
    const unsigned char *found = memchr(bytes + i, '\n', (size_t)(end - i));
    if (found == NULL) return 0;
    i = (int32_t)(found - bytes);
    if (i == start || bytes[i - 1] != '\r') return BAD_LINE_END;
    if (i - 2 >= start && bytes[i - 2] == '\n') return i + 1;
  }
  return 0;
}

// Whether at least one line is there.
bool jez_http_has_line(const Array *array, int32_t start, int32_t end) { return memchr(BYTES(array) + start, '\n', (size_t)(end - start)) != NULL; }

// What `jez_http_head` finds, as numbers in an Array[Long]. After them come the
// headers: where the name starts and ends, and the same for the value.
typedef struct {
  int64_t count;
  int64_t method, method_end, target, target_end;  // for an answer, the target is the reason
  int64_t minor, status;
  int64_t length;  // of the body, or -1
  int64_t is_chunked, closes, stays, expects;
  int64_t headers[];
} Head;

_Static_assert(sizeof(Head) == 12 * 8, "'http.jez' has another size for this");

static int32_t read_version(const unsigned char *at, int64_t size, Head *head) {
  if (size != 8 || memcmp(at, "HTTP/", 5) != 0 || at[6] != '.' || at[5] < '0' || at[5] > '9' || at[7] < '0' || at[7] > '9') return BAD_FIRST_LINE;
  if (at[5] != '1' || at[7] > '1') return BAD_VERSION;
  head->minor = at[7] - '0';
  return 0;
}

static bool is_in_host(unsigned char c) {
  if ((c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')) return true;
  return c != 0 && strchr("-._~%!$&'()*+,;=:[]", c) != NULL;
}

// Where the host of an address with 'http://' is. Returns false for one without.
static bool host_in(const unsigned char *target, int64_t size, const unsigned char **host, int64_t *host_size) {
  int64_t skipped = size > 7 && strncasecmp((const char *)target, "http://", 7) == 0 ? 7 : size > 8 && strncasecmp((const char *)target, "https://", 8) == 0 ? 8 : 0;
  if (skipped == 0) return false;
  int64_t end = skipped;
  while (end < size && target[end] != '/' && target[end] != '?') end++;
  *host = target + skipped;
  *host_size = end - skipped;
  return end > skipped;
}

static int32_t read_request_line(const unsigned char *bytes, int64_t start, int64_t end, Head *head) {
  int64_t i = start;
  while (i < end && is_token(bytes[i])) i++;
  if (i == start || i == end || bytes[i] != ' ') return BAD_FIRST_LINE;
  head->method = start;
  head->method_end = i++;
  int64_t target = i;
  // Everything else has to be written with '%'. What comes after '#' is only for the browser.
  while (i < end && bytes[i] > ' ' && bytes[i] < 0x7F && bytes[i] != '#') i++;
  if (i == target || i == end || bytes[i] != ' ') return BAD_FIRST_LINE;
  head->target = target;
  head->target_end = i;
  int32_t problem = read_version(bytes + i + 1, end - i - 1, head);
  if (problem != 0) return problem;
  int64_t size = head->method_end - start;
  if (size == 7 && memcmp(bytes + start, "CONNECT", 7) == 0) return HAS_CONNECT;
  if (bytes[target] == '/') return 0;
  if (i - target == 1 && bytes[target] == '*') return size == 7 && memcmp(bytes + start, "OPTIONS", 7) == 0 ? 0 : BAD_FIRST_LINE;
  const unsigned char *host;
  int64_t host_size;
  return host_in(bytes + target, i - target, &host, &host_size) ? 0 : BAD_FIRST_LINE;
}

static int32_t read_status_line(const unsigned char *bytes, int64_t start, int64_t end, Head *head) {
  if (end - start < 12) return BAD_FIRST_LINE;
  int32_t problem = read_version(bytes + start, 8, head);
  if (problem != 0) return problem;
  const unsigned char *at = bytes + start + 8;
  if (at[0] != ' ' || at[1] < '1' || at[1] > '5' || at[2] < '0' || at[2] > '9' || at[3] < '0' || at[3] > '9') return BAD_FIRST_LINE;
  head->status = (at[1] - '0') * 100 + (at[2] - '0') * 10 + (at[3] - '0');
  // Some servers leave out the space if there is no reason.
  int64_t i = start + 12;
  if (i < end && bytes[i++] != ' ') return BAD_FIRST_LINE;
  head->target = i;
  head->target_end = end;
  for (; i < end; i++)
    if (!is_in_value(bytes[i])) return BAD_FIRST_LINE;
  return 0;
}

static int64_t read_length(const unsigned char *value, int64_t size) {
  if (size < 1 || size > 18) return BAD_LENGTH;
  int64_t length = 0;
  for (int64_t i = 0; i < size; i++) {
    if (value[i] < '0' || value[i] > '9') return BAD_LENGTH;
    length = length * 10 + (value[i] - '0');
  }
  return length;
}

static void read_connection(const unsigned char *value, int64_t size, Head *head) {
  for (int64_t i = 0; i <= size;) {
    int64_t end = i;
    while (end < size && value[end] != ',') end++;
    int64_t from = i, to = end;
    while (from < to && (value[from] == ' ' || value[from] == '\t')) from++;
    while (from < to && (value[to - 1] == ' ' || value[to - 1] == '\t')) to--;
    if (is_same_word(value + from, to - from, "close")) head->closes = 1;
    if (is_same_word(value + from, to - from, "keep-alive")) head->stays = 1;
    i = end + 1;
  }
}

// Reads the first line and the headers, which `jez_http_end` has found. Returns 0 or what is wrong.
int32_t jez_http_head(const Array *array, int32_t start, int32_t end, bool is_request, int32_t most, Array *result) {
  const unsigned char *bytes = BYTES(array);
  Head *head = (Head *)(result + 1);
  int64_t line_end = (const unsigned char *)memchr(bytes + start, '\n', (size_t)(end - start)) - bytes - 1;
  head->length = -1;
  int32_t problem = is_request ? read_request_line(bytes, start, line_end, head) : read_status_line(bytes, start, line_end, head);
  if (problem != 0) return problem;
  const unsigned char *host = NULL;
  int64_t host_size = 0;
  int32_t hosts = 0;
  // The last two bytes are the empty line.
  for (int64_t line = line_end + 2; line < end - 2; line = line_end + 2) {
    line_end = (const unsigned char *)memchr(bytes + line, '\n', (size_t)(end - line)) - bytes - 1;
    if (bytes[line] == ' ' || bytes[line] == '\t') return FOLDED;
    int64_t name_end = line;
    while (name_end < line_end && is_token(bytes[name_end])) name_end++;
    if (name_end == line || name_end == line_end || bytes[name_end] != ':') return BAD_NAME;
    int64_t from = name_end + 1, to = line_end;
    for (int64_t i = from; i < to; i++)
      if (!is_in_value(bytes[i])) return BAD_VALUE;
    while (from < to && (bytes[from] == ' ' || bytes[from] == '\t')) from++;
    while (from < to && (bytes[to - 1] == ' ' || bytes[to - 1] == '\t')) to--;
    if (head->count == most) return MANY_HEADERS;
    int64_t *place = head->headers + 4 * head->count++;
    place[0] = line;
    place[1] = name_end;
    place[2] = from;
    place[3] = to;

    const unsigned char *name = bytes + line, *value = bytes + from;
    int64_t size = name_end - line, value_size = to - from;
    if (is_same_word(name, size, "content-length")) {
      int64_t length = read_length(value, value_size);
      if (length < 0) return BAD_LENGTH;
      // Some servers send the same one twice.
      if (head->length >= 0 && (is_request || head->length != length)) return BAD_LENGTH;
      head->length = length;
    } else if (is_same_word(name, size, "transfer-encoding")) {
      if (head->is_chunked || !is_same_word(value, value_size, "chunked")) return UNKNOWN_CODING;
      head->is_chunked = 1;
    } else if (is_same_word(name, size, "connection")) {
      read_connection(value, value_size, head);
    } else if (is_same_word(name, size, "host")) {
      hosts++;
      host = value;
      host_size = value_size;
    } else if (is_request && is_same_word(name, size, "expect") && head->minor == 1) {
      if (!is_same_word(value, value_size, "100-continue")) return UNKNOWN_EXPECT;
      head->expects = 1;
    }
  }
  if (head->is_chunked && head->length >= 0) return TWO_LENGTHS;
  if (head->is_chunked && head->minor == 0) return EARLY_CODING;
  if (!is_request) return 0;
  if (hosts > 1 || (hosts == 0 && head->minor == 1)) return BAD_HOST;
  for (int64_t i = 0; i < host_size; i++)
    if (!is_in_host(host[i])) return BAD_HOST;
  // An address can also have the host. Which one counts must not be a question.
  const unsigned char *other;
  int64_t other_size;
  if (host_in(bytes + head->target, head->target_end - head->target, &other, &other_size)) {
    for (int64_t i = 0; i < other_size; i++)
      if (!is_in_host(other[i])) return BAD_HOST;
    if (hosts == 1 && (other_size != host_size || strncasecmp((const char *)other, (const char *)host, (size_t)host_size) != 0)) return BAD_HOST;
  }
  return 0;
}

// Where the body of a message with chunks is, in an Array[Long].
typedef struct {
  int64_t phase;
  int64_t left;    // of this chunk
  int64_t digits;  // of its size
  int64_t extra;   // bytes of extensions and trailers so far
  int64_t total;   // bytes of the body so far
  int64_t written;  // by the last call
  int64_t is_done;
  int64_t name_size;
  unsigned char name[24];  // the start of a trailer's name
} Chunks;

_Static_assert(sizeof(Chunks) == 11 * 8, "'http.jez' has another size for this");

enum { SIZE = 0, EXTENSION, SIZE_LF, DATA, DATA_CR, DATA_LF, TRAILER, TRAILER_NAME, TRAILER_VALUE, TRAILER_LF, LAST_LF };

// More than this for each body only makes work. Extensions and trailers are left out anyway.
enum { MOST_EXTRA = 8192 };

// Whoever doesn't leave these out could understand the message differently.
static bool is_late(const Chunks *chunks) {
  static const char *const names[] = {"content-length", "transfer-encoding", "connection", "host", "expect"};
  for (size_t i = 0; i < sizeof names / sizeof *names; i++)
    if (is_same_word(chunks->name, chunks->name_size, names[i])) return true;
  return false;
}

// Reads the bytes from `at` up to `end`, and writes what is in the chunks to
// `result`, which needs as much room. Returns where it has stopped, which is only
// before `end` if the body has ended, or what is wrong.
int32_t jez_http_chunks(Array *state, const Array *from, int32_t at, int32_t end, Array *result, int64_t most) {
  Chunks *chunks = (Chunks *)(state + 1);
  const unsigned char *bytes = BYTES(from);
  unsigned char *to = BYTES(result);
  chunks->written = 0;
  while (at < end) {
    if (chunks->phase == DATA) {
      int64_t size = chunks->left < end - at ? chunks->left : end - at;
      memcpy(to + chunks->written, bytes + at, (size_t)size);
      chunks->written += size;
      chunks->left -= size;
      at += (int32_t)size;
      if (chunks->left == 0) chunks->phase = DATA_CR;
      continue;
    }
    unsigned char c = bytes[at++];
    switch (chunks->phase) {
      case SIZE: {
        int digit = hex_digit((char)c);
        if (digit >= 0) {
          if (++chunks->digits > 15) return BAD_CHUNK;
          chunks->left = chunks->left * 16 + digit;
        } else if (chunks->digits == 0) return BAD_CHUNK;
        else if (c == '\r') chunks->phase = SIZE_LF;
        else if (c == ';') chunks->phase = EXTENSION;
        else return BAD_CHUNK;
        break;
      }
      case EXTENSION:
        if (c == '\r') chunks->phase = SIZE_LF;
        else if (c <= ' ' || c >= 0x7F) return BAD_CHUNK;
        else if (++chunks->extra > MOST_EXTRA) return LARGE_HEAD;
        break;
      case SIZE_LF:
        if (c != '\n') return BAD_CHUNK;
        if (chunks->left > most - chunks->total) return LARGE_BODY;
        chunks->total += chunks->left;
        chunks->digits = 0;
        chunks->phase = chunks->left == 0 ? TRAILER : DATA;
        break;
      case DATA_CR:
        if (c != '\r') return BAD_CHUNK;
        chunks->phase = DATA_LF;
        break;
      case DATA_LF:
        if (c != '\n') return BAD_CHUNK;
        chunks->phase = SIZE;
        break;
      case TRAILER:
        if (c == '\r') chunks->phase = LAST_LF;
        else if (!is_token(c)) return BAD_NAME;
        else {
          chunks->phase = TRAILER_NAME;
          chunks->name[0] = c;
          chunks->name_size = 1;
        }
        break;
      case TRAILER_NAME:
        if (c == ':') {
          if (is_late(chunks)) return LATE_HEADER;
          chunks->phase = TRAILER_VALUE;
        } else if (!is_token(c)) return BAD_NAME;
        else {
          if (chunks->name_size < (int64_t)sizeof chunks->name) chunks->name[chunks->name_size] = c;
          chunks->name_size++;
        }
        if (++chunks->extra > MOST_EXTRA) return LARGE_HEAD;
        break;
      case TRAILER_VALUE:
        if (c == '\r') chunks->phase = TRAILER_LF;
        else if (!is_in_value(c)) return BAD_VALUE;
        if (++chunks->extra > MOST_EXTRA) return LARGE_HEAD;
        break;
      case TRAILER_LF:
        if (c != '\n') return BAD_LINE_END;
        chunks->phase = TRAILER;
        break;
      default:
        if (c != '\n') return BAD_LINE_END;
        chunks->is_done = 1;
        return at;
    }
  }
  return at;
}

// Copies a text into an array with enough room.
void jez_http_copy_text(const Text *from, Array *to, int32_t at) { memcpy(BYTES(to) + at, from->bytes, (size_t)from->length); }

// Some bytes as a text. Without UTF-8, each byte is a character, as in old programs.
static Text *text_or_latin(const char *bytes, int32_t size) {
  if (is_utf8((const unsigned char *)bytes, size)) return text_of(bytes, size);
  int32_t others = 0;
  for (int32_t i = 0; i < size; i++) others += (unsigned char)bytes[i] >= 0x80;
  Text *text = new_text((int64_t)size + others, size);
  char *to = text->bytes;
  for (int32_t i = 0; i < size; i++) to += encode((unsigned char)bytes[i], to);
  return text;
}

Text *jez_http_text(const Array *from, int32_t start, int32_t end) { return text_or_latin((const char *)BYTES(from) + start, end - start); }

// Writing. Nothing that a program puts into a message can start a new line.

bool jez_http_is_token(const Text *text) {
  for (int32_t i = 0; i < text->length; i++)
    if (!is_token((unsigned char)text->bytes[i])) return false;
  return text->length > 0;
}

// The value of a header. Characters that aren't allowed become spaces.
Text *jez_http_value(const Text *text) {
  Text *result = text_of(text->bytes, text->length);
  for (int32_t i = 0; i < result->length; i++)
    if (!is_in_value((unsigned char)result->bytes[i])) result->bytes[i] = ' ';
  return result;
}

// Writes what an address can't have with '%'. What has a '%' already stays.
Text *jez_http_target(const Text *text) {
  int64_t others = 0;
  for (int32_t i = 0; i < text->length; i++) {
    unsigned char c = (unsigned char)text->bytes[i];
    others += c <= ' ' || c >= 0x7F || c == '#';
  }
  int64_t size = text->length + 2 * others;
  Text *result = new_text(size, size);
  char *to = result->bytes;
  for (int32_t i = 0; i < text->length; i++) {
    unsigned char c = (unsigned char)text->bytes[i];
    if (c <= ' ' || c >= 0x7F || c == '#') {
      *to++ = '%';
      *to++ = "0123456789ABCDEF"[c >> 4];
      *to++ = "0123456789ABCDEF"[c & 15];
    } else *to++ = (char)c;
  }
  return result;
}

static bool is_plain(unsigned char c) { return (c >= '0' && c <= '9') || ((c | 32) >= 'a' && (c | 32) <= 'z') || c == '-' || c == '.' || c == '_' || c == '~'; }

// Writes all but letters, digits and '-._~' with '%', so that it can be a part of an address.
Text *jez_http_encode(const Text *text) {
  int64_t others = 0;
  for (int32_t i = 0; i < text->length; i++) others += !is_plain((unsigned char)text->bytes[i]);
  int64_t size = text->length + 2 * others;
  Text *result = new_text(size, size);
  char *to = result->bytes;
  for (int32_t i = 0; i < text->length; i++) {
    unsigned char c = (unsigned char)text->bytes[i];
    if (is_plain(c)) *to++ = (char)c;
    else {
      *to++ = '%';
      *to++ = "0123456789ABCDEF"[c >> 4];
      *to++ = "0123456789ABCDEF"[c & 15];
    }
  }
  return result;
}

// Writes the bytes that a text with '%' stands for, which are never more, and returns how many.
static int32_t decode(const Text *text, bool is_query, char *bytes) {
  const unsigned char *from = (const unsigned char *)text->bytes;
  char *to = bytes;
  for (int32_t i = 0; i < text->length; i++) {
    int high = from[i] == '%' && i + 2 < text->length ? hex_digit((char)from[i + 1]) : -1;
    int low = high >= 0 ? hex_digit((char)from[i + 2]) : -1;
    if (low >= 0) {
      *to++ = (char)(high << 4 | low);
      i += 2;
    } else *to++ = is_query && from[i] == '+' ? ' ' : (char)from[i];
  }
  return (int32_t)(to - bytes);
}

// Reads what is written with '%', and in a query also '+' for a space. If the
// result would not be a text, everything stays as it is.
Text *jez_http_decode(const Text *text, bool is_query) {
  char *bytes = malloc((size_t)text->length + 1);
  if (bytes == NULL) out_of_memory();
  int32_t size = decode(text, is_query, bytes);
  bool is_text = is_utf8((const unsigned char *)bytes, size);
  Text *result = is_text ? text_of(bytes, size) : text_of(text->bytes, text->length);
  free(bytes);
  return result;
}

// Whether each '%' in a part of a path has two digits, and all of it is a text without control characters.
bool jez_http_can_decode(const Text *text) {
  const unsigned char *from = (const unsigned char *)text->bytes;
  for (int32_t i = 0; i < text->length; i++)
    if (from[i] == '%' && (i + 2 >= text->length || hex_digit((char)from[i + 1]) < 0 || hex_digit((char)from[i + 2]) < 0)) return false;
  char *bytes = malloc((size_t)text->length + 1);
  if (bytes == NULL) out_of_memory();
  int32_t size = decode(text, false, bytes);
  bool result = is_utf8((const unsigned char *)bytes, size);
  for (int32_t i = 0; i < size; i++) result &= (unsigned char)bytes[i] >= ' ' && bytes[i] != 0x7F;
  free(bytes);
  return result;
}

bool jez_http_same_name(const Text *a, const Text *b) { return a->length == b->length && strncasecmp(a->bytes, b->bytes, (size_t)a->length) == 0; }

// The time for 'Date', such as 'Sun, 06 Nov 1994 08:49:37 GMT'.
Text *jez_http_date_of(int64_t seconds) {
  static const char days[] = "SunMonTueWedThuFriSat", months[] = "JanFebMarAprMayJunJulAugSepOctNovDec";
  time_t now = (time_t)seconds;
  struct tm at;
  gmtime_r(&now, &at);
  char text[64];
  int size = snprintf(text, sizeof text, "%.3s, %02d %.3s %04d %02d:%02d:%02d GMT", days + 3 * at.tm_wday, at.tm_mday, months + 3 * at.tm_mon, at.tm_year + 1900, at.tm_hour, at.tm_min, at.tm_sec);
  return text_of(text, size);
}

Text *jez_http_date(void) { return jez_http_date_of(time(NULL)); }

// The usual text for a status, or an empty one.
Text *jez_http_status_text(int32_t status) {
  static const struct {
    int32_t status;
    const char *text;
  } all[] = {
      {100, "Continue"}, {101, "Switching Protocols"}, {103, "Early Hints"},
      {200, "OK"}, {201, "Created"}, {202, "Accepted"}, {203, "Non-Authoritative Information"}, {204, "No Content"}, {205, "Reset Content"}, {206, "Partial Content"},
      {300, "Multiple Choices"}, {301, "Moved Permanently"}, {302, "Found"}, {303, "See Other"}, {304, "Not Modified"}, {307, "Temporary Redirect"}, {308, "Permanent Redirect"},
      {400, "Bad Request"}, {401, "Unauthorized"}, {402, "Payment Required"}, {403, "Forbidden"}, {404, "Not Found"}, {405, "Method Not Allowed"}, {406, "Not Acceptable"},
      {407, "Proxy Authentication Required"}, {408, "Request Timeout"}, {409, "Conflict"}, {410, "Gone"}, {411, "Length Required"}, {412, "Precondition Failed"},
      {413, "Content Too Large"}, {414, "URI Too Long"}, {415, "Unsupported Media Type"}, {416, "Range Not Satisfiable"}, {417, "Expectation Failed"},
      {421, "Misdirected Request"}, {422, "Unprocessable Content"}, {425, "Too Early"}, {426, "Upgrade Required"}, {428, "Precondition Required"}, {429, "Too Many Requests"},
      {431, "Request Header Fields Too Large"}, {451, "Unavailable For Legal Reasons"},
      {500, "Internal Server Error"}, {501, "Not Implemented"}, {502, "Bad Gateway"}, {503, "Service Unavailable"}, {504, "Gateway Timeout"}, {505, "HTTP Version Not Supported"},
  };
  for (size_t i = 0; i < sizeof all / sizeof *all; i++)
    if (all[i].status == status) return text_of(all[i].text, (int64_t)strlen(all[i].text));
  return text_of("", 0);
}

// Old programs can send an empty line before a request. Returns its size, or -1 if only half of it is there.
int32_t jez_http_blank(const Array *array, int32_t at, int32_t end) {
  const unsigned char *bytes = BYTES(array) + at;
  if (at == end || bytes[0] != '\r') return 0;
  return end - at == 1 ? -1 : bytes[1] == '\n' ? 2 : 0;
}

bool jez_http_same_secret(const Text *a, const Text *b) {
  // The length isn't secret.
  if (a->length != b->length) return false;
  volatile unsigned char differs = 0;
  for (int32_t i = 0; i < a->length; i++) differs |= (unsigned char)(a->bytes[i] ^ b->bytes[i]);
  return differs == 0;
}

// gzip, as in RFC 1952. The result stays with the thread for `jez_http_zip_bytes`, which comes right after.

static _Thread_local ByteBuffer http_zipped;

int32_t jez_http_zip(const Array *bytes) {
  const unsigned char *from = (const unsigned char *)(bytes + 1);
  size_t size = (size_t)bytes->length;
  static const unsigned char head[10] = {0x1f, 0x8b, 8, 0, 0, 0, 0, 0, 0, 0xff};
  ByteBuffer out = {0};
  byte_add(&out, head, sizeof head);
  deflate(from, size, &out);
  uint32_t sum = crc32_of(from, size), length = (uint32_t)size;
  unsigned char tail[8];
  for (int i = 0; i < 4; i++) {
    tail[i] = (unsigned char)(sum >> (8 * i));
    tail[4 + i] = (unsigned char)(length >> (8 * i));
  }
  byte_add(&out, tail, sizeof tail);
  http_zipped = out;
  return (int32_t)out.length;
}

// Returns the size, or -1 if the bytes are damaged or would become more than `most`.
int32_t jez_http_unzip(const Array *bytes, int64_t most) {
  const unsigned char *b = (const unsigned char *)(bytes + 1);
  size_t size = (size_t)bytes->length, at = 0;
  size_t limit = most > INT32_MAX - 64 ? INT32_MAX - 64 : (size_t)most;
  ByteBuffer out = {0};
  bool is_right = size > 0;
  // Several of them can follow each other.
  while (is_right && at < size) {
    if (size - at < 18 || b[at] != 0x1f || b[at + 1] != 0x8b || b[at + 2] != 8 || (b[at + 3] & 0xe0) != 0) {
      is_right = false;
      break;
    }
    int flags = b[at + 3];
    at += 10;
    if (flags & 4) at = size - at < 2 ? size : at + 2 + (size_t)(b[at] | b[at + 1] << 8);
    // The name of a file, and a comment.
    for (int part = 8; part <= 16; part *= 2)
      if (flags & part) {
        while (at < size && b[at] != 0) at++;
        at++;
      }
    if (flags & 2) at += 2;
    size_t used = 0, start = out.length;
    if (at >= size || !inflate(b + at, size - at, &out, limit - start, &used) || size - at - used < 8) {
      is_right = false;
      break;
    }
    at += used;
    uint32_t sum = 0, length = 0;
    for (int i = 0; i < 4; i++) {
      sum |= (uint32_t)b[at + (size_t)i] << (8 * i);
      length |= (uint32_t)b[at + 4 + (size_t)i] << (8 * i);
    }
    at += 8;
    is_right = length == (uint32_t)(out.length - start) && sum == crc32_of(out.bytes + start, out.length - start);
  }
  if (!is_right) {
    free(out.bytes);
    return -1;
  }
  http_zipped = out;
  return (int32_t)out.length;
}

void jez_http_zip_bytes(Array *to) {
  if (http_zipped.length > 0) memcpy(to + 1, http_zipped.bytes, http_zipped.length);
  free(http_zipped.bytes);
  http_zipped = (ByteBuffer){0};
}

// Forms and cookies

// Where the text starts, not before `from`, or -1.
int32_t jez_http_find(const Array *bytes, int32_t from, const Text *text) {
  const char *all = (const char *)(bytes + 1);
  int32_t last = bytes->length - text->length;
  while (from <= last) {
    const char *found = memchr(all + from, text->bytes[0], (size_t)(last - from + 1));
    if (found == NULL) return -1;
    if (memcmp(found, text->bytes, (size_t)text->length) == 0) return (int32_t)(found - all);
    from = (int32_t)(found - all) + 1;
  }
  return -1;
}

// What RFC 6265 allows in the value of a cookie.
bool jez_http_is_cookie(const Text *text) {
  for (int32_t i = 0; i < text->length; i++) {
    unsigned char c = (unsigned char)text->bytes[i];
    if (c <= ' ' || c >= 0x7f || c == '"' || c == ',' || c == ';' || c == '\\') return false;
  }
  return true;
}

// 32 digits that nobody can guess, for what separates the parts of a form.
Text *jez_http_random(void) {
  unsigned char bytes[16];
  if (getentropy(bytes, sizeof bytes) != 0) {
    static const char message[] = "the system has no random numbers";
    jez_stop(message, sizeof message - 1);
  }
  char text[33];
  for (int i = 0; i < 16; i++) snprintf(text + 2 * i, 3, "%02x", bytes[i]);
  return text_of(text, 32);
}
