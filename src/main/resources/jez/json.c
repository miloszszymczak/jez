// The reader borrows the input. Its state lives in a jez Array[Byte].

static const char *const json_expectations[] = {
  [JSON_OBJECT] = "an object", [JSON_LIST] = "a list", [JSON_VALUE] = "a value",
  [JSON_MORE_ITEMS] = "',' or ']'", [JSON_MORE_FIELDS] = "',' or '}'", [JSON_COLON] = "':'",
  [JSON_KEY] = "a key", [JSON_TEXT] = "a text", [JSON_NULL] = "null", [JSON_TRUE] = "true",
  [JSON_FALSE] = "false", [JSON_BOOLEAN] = "true or false", [JSON_NUMBER] = "a number",
  [JSON_DIGIT] = "a digit", [JSON_FRACTION] = "a digit after the point",
  [JSON_EXPONENT] = "a digit in the exponent", [JSON_WHOLE] = "a whole number", [JSON_FINISHED] = "the end"
};

int32_t jez_json_size(void) { return sizeof(JsonReader); }

void json_problem(JsonReader *r, JsonProblem problem, const char *place) {
  if (r->problem) return;
  r->problem = problem;
  r->place = place;
}

// A strict reader doesn't accept unknown fields. With `last_wins`, a key can be there twice.
void jez_json_open(Array *reader, const Text *text, int32_t depth, bool strict, bool last_wins) {
  JsonReader *r = json_reader(reader);
  json_open(r, text->bytes, text->bytes + text->length, depth, strict, last_wins);
  if (text->length >= 3 && memcmp(r->at, "\xef\xbb\xbf", 3) == 0) json_problem(r, JSON_BOM, r->at);
}

bool json_expected(JsonReader *r, JsonExpected expected, const char *at) {
  if (r->problem) return false;
  r->expected = expected;
  json_problem(r, at == r->end ? JSON_END : JSON_EXPECTED, at);
  return false;
}

int32_t jez_json_peek(Array *reader) {
  JsonReader *r = json_reader(reader);
  if (r->problem) return 0;
  r->at = json_spaces(r->at, r->end);
  return json_byte(r);
}

// Turns '{"0":a,"1":b}' into '[    a,    b]' if all keys are numbers. They are in order, and the text is only for this.
static void json_as_list(JsonReader *r) {
  for (int pass = 0; pass < 2; pass++) {
    char *at = (char *)r->at;
    int32_t depth = 0;
    bool is_key = false;
    for (; at < r->end; at++) {
      char c = *at;
      if (c == '"') {
        char *start = at++;
        bool is_number = *at != '"';
        for (; *at != '"'; at++) {
          if (*at == '\\') at++;
          is_number = is_number && *at >= '0' && *at <= '9';
        }
        if (!is_key) continue;
        is_key = false;
        if (!is_number) return;
        if (pass == 1) memset(start, ' ', (size_t)(at + 2 - start));
        at++;
      } else if (c == '{' || c == '[') is_key = depth++ == 0;
      else if (c == ',') is_key = depth == 1;
      else if ((c == '}' || c == ']') && --depth == 0) {
        if (is_key) return;  // it is empty
        if (pass == 1) {
          *(char *)r->at = '[';
          *at = ']';
        }
        break;
      }
    }
  }
}

bool json_begin(JsonReader *r, int opening) {
  if (r->lenient && opening == '[' && json_byte(r) == '{') json_as_list(r);
  if (json_byte(r) != opening) return json_expected(r, opening == '{' ? JSON_OBJECT : JSON_LIST, r->at);
  if (r->depth == r->limit) {
    json_problem(r, JSON_DEPTH, r->at);
    return false;
  }
  r->last = r->at++;
  r->fresh = true;
  r->depth++;
  return true;
}

bool jez_json_begin(Array *reader, int32_t opening) {
  JsonReader *r = json_reader(reader);
  if (r->problem) return false;
  r->at = json_spaces(r->at, r->end);
  return json_begin(r, opening);
}

bool jez_json_item(Array *reader) { return json_next(json_reader(reader), ']'); }
bool jez_json_has_key(Array *reader) { return json_next(json_reader(reader), '}'); }

static int json_hex4(const char *at) {
  int value = 0;
  for (int i = 0; i < 4; i++) {
    int digit = hex_digit(at[i]);
    if (digit < 0) return -1;
    value = value * 16 + digit;
  }
  return value;
}

// Reads one escape, returning its UTF-8 bytes if the caller needs them.
static int json_escape(JsonReader *r, const char **at, char *out) {
  const char *slash = *at;
  const char *code = slash + 1;
  if (code == r->end) {
    json_problem(r, JSON_END, code);
    return 0;
  }
  const char *escapes = "\"\\/bfnrt";
  const char *one = *code ? strchr(escapes, *code) : NULL;
  if (one) {
    if (out) *out = "\"\\/\b\f\n\r\t"[one - escapes];
    *at = code + 1;
    return 1;
  }
  if (*code != 'u') {
    json_problem(r, JSON_ESCAPE, code);
    return 0;
  }
  const char *digits = code + 1;
  int value = r->end - digits >= 4 ? json_hex4(digits) : -1;
  if (value < 0) {
    json_problem(r, JSON_HEX, digits);
    return 0;
  }
  const char *next = digits + 4;
  if (value >= 0xd800 && value <= 0xdfff) {
    int low = value < 0xdc00 && r->end - next >= 6 && next[0] == '\\' && next[1] == 'u' ? json_hex4(next + 2) : -1;
    if (low < 0xdc00 || low > 0xdfff) {
      json_problem(r, JSON_SURROGATE, slash);
      return 0;
    }
    value = 0x10000 + (value - 0xd800) * 1024 + (low - 0xdc00);
    next += 6;
  }
  *at = next;
  return out ? (int)encode(value, out) : 1;
}

bool json_read_escaped(JsonReader *r, JsonText *text, const char *start, const char *at) {
  size_t used = 0;
  size_t room = text ? sizeof text->small : 0;
  char *out = text ? text->small : NULL;
  while (true) {
    if (out) {
      size_t length = (size_t)(at - start);
      if (used + length + 4 > room) {
        room = (used + length + 4) * 2;
        if (text->allocated) {
          out = realloc(text->allocated, room);
        } else {
          out = malloc(room);
          if (out) memcpy(out, text->small, used);
        }
        if (!out) out_of_memory();
        text->allocated = out;
      }
      memcpy(out + used, start, length);
      used += length;
    }
    if (at == r->end) {
      json_problem(r, JSON_END, at);
      return false;
    }
    if (*at == '"') {
      r->at = at + 1;
      if (text) {
        text->bytes = out;
        text->length = (int32_t)used;
      }
      return true;
    }
    if (*at != '\\') {
      json_problem(r, *at == '\r' || *at == '\n' ? JSON_LINE_BREAK : JSON_CONTROL, at);
      return false;
    }
    int length = json_escape(r, &at, out ? out + used : NULL);
    if (!length) return false;
    used += (size_t)length;
    start = at;
    at = json_special(at, r->end);
  }
}

static Text *json_empty(void) { return new_text(0, 0); }

// Few texts have escapes, so the memory for them is only taken in here.
__attribute__((noinline)) static Text *json_take_escaped(JsonReader *r, bool key) {
  JsonText text = {.allocated = NULL};
  bool valid = json_read_text(r, &text, key ? JSON_KEY : JSON_TEXT);
  if (valid && key) valid = json_colon(r);
  Text *result = valid ? text_of(text.bytes, text.length) : json_empty();
  if (text.allocated) free(text.allocated);
  return result;
}

static inline Text *json_take_text(JsonReader *r, bool key) {
  if (r->problem) return json_empty();
  r->at = json_spaces(r->at, r->end);
  if (json_byte(r) == '"') {
    const char *start = r->at + 1;
    const char *stop = json_special(start, r->end);
    if (stop < r->end && *stop == '"') {
      r->last = r->at;
      r->at = stop + 1;
      return !key || json_colon(r) ? text_of(start, stop - start) : json_empty();
    }
  }
  if (r->lenient && !key && json_byte(r) != '"' && json_byte(r) != 'n' && json_byte(r) != '{' && json_byte(r) != '[') {
    // A number or 'true', as it was written.
    const char *start = r->last = r->at;
    while (r->at < r->end && *r->at != ',' && *r->at != ']' && *r->at != '}') r->at++;
    return text_of(start, r->at - start);
  }
  return json_take_escaped(r, key);
}

Text *jez_json_text(Array *reader) { return json_take_text(json_reader(reader), false); }
Text *jez_json_key(Array *reader) { return json_take_text(json_reader(reader), true); }

static inline bool json_equal(const Text *text, const char *bytes, int32_t length) {
  return text->length == length && memcmp(text->bytes, bytes, (size_t)length) == 0;
}

static inline uint64_t json_word(const char *at) {
  uint64_t word;
  memcpy(&word, at, sizeof word);
  return word;
}

// Whether the bytes are the same. There can be more bytes to read up to the ends.
static inline bool json_same(const char *left, const char *left_end, const char *right, const char *right_end, int32_t length) {
  if (left_end - left < length + 8 || right_end - right < length + 8) {
    return left_end - left >= length && right_end - right >= length && memcmp(left, right, (size_t)length) == 0;
  }
  int32_t at = 0;
  for (; at + 8 <= length; at += 8) {
    if (json_word(left + at) != json_word(right + at)) return false;
  }
  // The first bytes in memory are the lowest ones on all computers that jez runs on.
  uint64_t mask = (UINT64_C(1) << (8 * (length - at))) - 1;
  return ((json_word(left + at) ^ json_word(right + at)) & mask) == 0;
}

// A name is known by the place where it starts, times 256, plus its length. This stands
// for a length that is too large, or for a name that is written with a '\\' in JSON.
enum { JSON_LONG_NAME = 255 };

static int32_t json_code_of(const char *names, const char *name, int32_t length) {
  bool is_long = length >= JSON_LONG_NAME || json_special(name, name + length) != name + length;
  return (int32_t)(name - names) * 256 + (is_long ? JSON_LONG_NAME : length);
}

__attribute__((noinline)) static int32_t json_search_field(JsonReader *r, const Text *names) {
  const char *end = names->bytes + names->length;
  JsonText text = {.allocated = NULL};
  int32_t found = -1;
  if (json_read_text(r, &text, JSON_KEY) && json_colon(r)) {
    found = -2;
    for (const char *name = names->bytes; name < end;) {
      const char *stop = memchr(name, '\n', (size_t)(end - name));
      if (stop - name == text.length && memcmp(name, text.bytes, (size_t)text.length) == 0) {
        found = json_code_of(names->bytes, name, text.length);
        break;
      }
      name = stop + 1;
    }
  }
  if (text.allocated) free(text.allocated);
  return found;
}

// Reads the next key of an object. `names` has the known ones, each on its own line. The result
// is the code of one, -2 for another key, or -1 at the end. The name `expected` is tried first.
int32_t jez_json_field(Array *reader, const Text *names, int32_t expected) {
  JsonReader *r = json_reader(reader);
  if (!json_next(r, '}')) return -1;
  if (json_byte(r) != '"') {
    json_expected(r, JSON_KEY, r->at);
    return -1;
  }

  const char *key = r->at + 1;
  const char *end = names->bytes + names->length;
  int32_t length = expected & 255;
  if (length != JSON_LONG_NAME && r->end - key > length && key[length] == '"' && json_same(names->bytes + (expected >> 8), end, key, r->end, length)) {
    r->last = r->at;
    r->at = key + length + 1;
    return json_colon(r) ? expected : -1;
  }

  return json_search_field(r, names);
}

static inline void json_count_text(Text *text) {
  int32_t references = __atomic_load_n(&text->references, __ATOMIC_RELAXED);
  if (references > 0) text->references++;
#ifdef JEZ_THREADS
  else if (references < 0 && references >= INT32_MIN / 2) __atomic_fetch_sub(&text->references, 1, __ATOMIC_RELAXED);
#endif
}

void json_drop_text(Text *text) {
  int32_t references = __atomic_load_n(&text->references, __ATOMIC_RELAXED);
  if (references == 1) jez_release_sized(text, text_size(text->length));
  else if (references != 0) give_up_text(text);
}

Text *jez_json_shared_key(Array *reader, Array *seen) {
  JsonReader *r = json_reader(reader);
  if (r->problem) return json_empty();
  r->at = json_spaces(r->at, r->end);
  JsonText text = {.allocated = NULL};
  Text *result;
  if (!json_read_text(r, &text, JSON_KEY) || !json_colon(r)) {
    result = json_empty();
  } else {
    uint64_t hash = hash_bytes(text.bytes, (uint64_t)text.length, hash_seed);
    r->key_hash = (int32_t)hash;
    if (text.length <= 32 && seen->length > 0) {
      Text **slot = (Text **)(seen + 1) + ((hash >> 32) & (uint32_t)(seen->length - 1));
      result = *slot;
      if (!json_equal(result, text.bytes, text.length)) {
        json_drop_text(result);
        *slot = result = text_of(text.bytes, text.length);
      }
      json_count_text(result);
    } else {
      result = text_of(text.bytes, text.length);
    }
  }
  if (text.allocated) free(text.allocated);
  return result;
}

int32_t jez_json_key_hash(Array *reader) {
  JsonReader *r = json_reader(reader);
  return r->problem ? 0 : r->key_hash;
}

bool jez_json_null(Array *reader) {
  JsonReader *r = json_reader(reader);
  if (r->problem) return false;
  r->at = json_spaces(r->at, r->end);
  return json_byte(r) == 'n' && json_literal(r, "null", 4, JSON_NULL);
}

bool json_boolean(JsonReader *r) {
  if (r->lenient && json_byte(r) == '"') {
    static const char *const words[] = {"\"true\"", "\"yes\"", "\"on\"", "\"false\"", "\"no\"", "\"off\""};
    for (int i = 0; i < 6; i++) {
      size_t length = strlen(words[i]);
      if ((size_t)(r->end - r->at) < length || memcmp(r->at, words[i], length) != 0) continue;
      r->last = r->at;
      r->at += length;
      return i < 3;
    }
  }
  switch (json_byte(r)) {
    case 't': return json_literal(r, "true", 4, JSON_TRUE);
    case 'f': json_literal(r, "false", 5, JSON_FALSE); return false;
    default: return json_expected(r, JSON_BOOLEAN, r->at);
  }
}

bool jez_json_boolean(Array *reader) {
  JsonReader *r = json_reader(reader);
  if (r->problem) return false;
  r->at = json_spaces(r->at, r->end);
  return json_boolean(r);
}

void jez_json_allow_special(Array *reader) { json_reader(reader)->special = true; }

// 'NaN', 'Infinity' or '-Infinity'
bool json_special_number(JsonReader *r, double *value) {
  if (!r->special) return false;
  bool is_negative = r->at < r->end && *r->at == '-';
  const char *at = r->at + is_negative;
  size_t left = (size_t)(r->end - at);
  bool is_nan = left >= 3 && memcmp(at, "NaN", 3) == 0;
  if (!is_nan && !(left >= 8 && memcmp(at, "Infinity", 8) == 0)) return false;
  *value = is_nan ? NAN : is_negative ? -INFINITY : INFINITY;
  r->last = r->number_start = r->at;
  r->at = r->number_end = at + (is_nan ? 3 : 8);
  return true;
}

// Goes to the number in a text such as "8080", and over the zeros before a number.
static void json_unquote(JsonReader *r) {
  if (json_byte(r) == '"') {
    char *start = (char *)r->at, *at = start + 1;
    while (*at == ' ') at++;
    char *first = at;
    if (*at == '-') at++;
    while (json_digit(*at) || *at == '.' || *at == 'e' || *at == 'E' || *at == '-' || *at == '+') at++;
    char *last = at;
    while (*at == ' ') at++;
    if (*at != '"' || last == first || !json_digit(last[-1])) return;
    // The text is only for this reader, so it can change.
    *start = *at = ' ';
    r->at = first;
  }
  while (r->end - r->at > 1 && *r->at == '0' && json_digit(r->at[1])) r->at++;
}

// The part of a text before its unit, and the unit. '1.5 GB' is 1.5 and 'GB'.
static bool json_split_unit(const char *text, const char *end, const char **number_end, const char **unit) {
  while (end > text && end[-1] == ' ') end--;
  const char *at = text;
  if (at < end && *at == '-') at++;
  const char *first = at;
  while (at < end && (json_digit(*at) || *at == '.')) at++;
  if (at == first || !json_digit(*first) || !json_digit(at[-1])) return false;
  *number_end = at;
  while (at < end && *at == ' ') at++;
  *unit = at;
  for (; at < end; at++)
    if (!((*at >= 'a' && *at <= 'z') || (*at >= 'A' && *at <= 'Z'))) return false;
  return true;
}

static bool json_is_unit(const char *unit, size_t length, const char *names) {
  while (*names != 0) {
    size_t size = strcspn(names, " ");
    if (size == length && memcmp(names, unit, size) == 0) return true;
    names += size + (names[size] == ' ');
  }
  return false;
}

// Multiplies the digits of a number with a unit. Returns false if that doesn't fit.
static bool json_times(const char *text, const char *end, int64_t unit, int64_t *value) {
  bool is_negative = *text == '-', has_point = memchr(text, '.', (size_t)(end - text)) != NULL;
  if (has_point) {
    char copy[64];
    if (end - text >= (int64_t)sizeof copy) return false;
    memcpy(copy, text, (size_t)(end - text));
    copy[end - text] = 0;
    double result = strtod(copy, NULL) * (double)unit;
    if (!(result > -9.2e18 && result < 9.2e18)) return false;
    *value = (int64_t)result;
    return true;
  }
  int64_t whole = 0;
  for (const char *at = text + is_negative; at < end; at++)
    if (__builtin_mul_overflow(whole, 10, &whole) || __builtin_add_overflow(whole, *at - '0', &whole)) return false;
  return !__builtin_mul_overflow(is_negative ? -whole : whole, unit, value);
}

// A size such as "5 MB", as a number of bytes. Returns whether this is one.
static bool json_size(JsonReader *r, int32_t bits, int64_t *value) {
  static const char *const units[] = {
    "B b byte bytes", "kB kilobyte kilobytes", "MB megabyte megabytes", "GB gigabyte gigabytes", "TB terabyte terabytes", "PB petabyte petabytes", "EB exabyte exabytes",
    "K k Ki KiB kibibyte kibibytes", "M m Mi MiB mebibyte mebibytes", "G g Gi GiB gibibyte gibibytes", "T t Ti TiB tebibyte tebibytes", "P p Pi PiB pebibyte pebibytes", "E e Ei EiB exbibyte exbibytes"
  };
  const char *start = r->at + 1, *end = memchr(start, '"', (size_t)(r->end - start)), *number_end, *unit;
  while (start < end && *start == ' ') start++;
  if (end == NULL || !json_split_unit(start, end, &number_end, &unit)) return false;
  const char *unit_end = end;
  while (unit_end > unit && unit_end[-1] == ' ') unit_end--;
  if (unit_end == unit) return false;
  int index = 0;
  while (index < 13 && !json_is_unit(unit, (size_t)(unit_end - unit), units[index])) index++;
  if (index == 13) return false;
  int64_t size = 1;
  for (int i = 0; i < (index < 7 ? index : index - 6); i++) size *= index < 7 ? 1000 : 1024;
  r->last = r->at;
  if (!json_times(start, number_end, size, value) || (*value < 0 ? 0 - (uint64_t)*value : (uint64_t)*value) > largest_whole(bits, *value < 0)) {
    r->detail = bits;
    json_problem(r, JSON_BITS, r->at);
    *value = 0;
  }
  r->at = end + 1;
  return true;
}

bool jez_json_is_lenient(Array *reader) { return json_reader(reader)->lenient; }
void jez_json_allow_lenient(Array *reader) { json_reader(reader)->lenient = true; }

// Turns '10s' into 'PT10S', or '2 weeks' into 'P2W'. Anything else stays as it is.
Text *jez_json_length(const Text *text, bool is_period) {
  static const char *const periods[] = {"d day days", "w week weeks", "m mo month months", "y year years"};
  static const char *const units[] = {
    "ns nano nanos nanosecond nanoseconds", "us micro micros microsecond microseconds", "ms milli millis millisecond milliseconds",
    "s second seconds", "m minute minutes", "h hour hours", "d day days"
  };
  static const int64_t sizes[] = {1, 1000, 1000000, 1000000000, 60000000000, 3600000000000, 86400000000000};
  const char *start = text->bytes, *end = start + text->length, *number_end, *unit;
  while (start < end && *start == ' ') start++;
  if (!json_split_unit(start, end, &number_end, &unit)) return text_of(text->bytes, text->length);
  while (end > unit && end[-1] == ' ') end--;
  size_t length = (size_t)(end - unit);
  char made[64];
  int size = 0;
  if (is_period) {
    int index = 0;
    while (length > 0 && index < 4 && !json_is_unit(unit, length, periods[index])) index++;
    if (index < 4 && number_end - start < 20 && memchr(start, '.', (size_t)(number_end - start)) == NULL)
      size = snprintf(made, sizeof made, "%sP%.*s%c", *start == '-' ? "-" : "", (int)(number_end - start) - (*start == '-'), start + (*start == '-'), "DWMY"[index]);
  } else {
    int index = 0;
    while (length > 0 && index < 7 && !json_is_unit(unit, length, units[index])) index++;
    if (length == 0) index = 2;
    int64_t nanos;
    if (index < 7 && json_times(start, number_end, sizes[index], &nanos) && nanos != INT64_MIN) {
      int64_t whole = nanos < 0 ? -nanos : nanos;
      size = snprintf(made, sizeof made, "%sPT%lld.%09lldS", nanos < 0 ? "-" : "", (long long)(whole / 1000000000), (long long)(whole % 1000000000));
    }
  }
  return size > 0 ? text_of(made, size) : text_of(text->bytes, text->length);
}

bool json_read_number(JsonReader *r, JsonNumber *number) {
  double value;
  if (number == NULL && json_special_number(r, &value)) return true;
  if (r->lenient) json_unquote(r);
  const char *start = r->at;
  const char *end = r->end;
  if (start == end) return json_expected(r, JSON_NUMBER, start);
  bool negative = *start == '-';
  const char *at = start + negative;
  if (at == end || !json_digit(*at)) return json_expected(r, negative ? JSON_DIGIT : JSON_NUMBER, at);
  const char *first = at;
  uint64_t digits = (uint64_t)(*at++ - '0');
  if (digits == 0 && at < end && json_digit(*at)) {
    json_problem(r, JSON_ZERO, first);
    return false;
  }
  while (at < end && json_digit(*at)) digits = digits * 10 + (uint64_t)(*at++ - '0');
  int32_t count = (int32_t)(at - first);
  int64_t exponent = 0;
  bool whole = true;
  if (at < end && *at == '.') {
    whole = false;
    const char *fraction = ++at;
    while (at < end && json_digit(*at)) digits = digits * 10 + (uint64_t)(*at++ - '0');
    if (at == fraction) return json_expected(r, JSON_FRACTION, at);
    exponent = fraction - at;
    count -= (int32_t)exponent;
  }
  if (at < end && (*at == 'e' || *at == 'E')) {
    whole = false;
    at++;
    bool less = at < end && *at == '-';
    if (at < end && (*at == '-' || *at == '+')) at++;
    const char *power = at;
    int64_t magnitude = 0;
    while (at < end && json_digit(*at)) {
      if (magnitude <= INT32_MAX) magnitude = magnitude * 10 + (*at - '0');
      at++;
    }
    if (at == power) return json_expected(r, JSON_EXPONENT, at);
    exponent += less ? -magnitude : magnitude;
  }
  r->last = r->number_start = start;
  r->at = r->number_end = at;
  if (number) *number = (JsonNumber){digits, exponent, count, negative, whole};
  return true;
}

int64_t jez_json_whole(Array *reader, int32_t bits) {
  JsonReader *r = json_reader(reader);
  if (r->problem) return 0;
  r->at = json_spaces(r->at, r->end);
  if (r->lenient && json_byte(r) == '"') {
    int64_t size;
    if (json_size(r, bits, &size)) return size;
    json_unquote(r);
  }
  if (json_byte(r) != '-' && !json_digit((char)json_byte(r))) {
    json_expected(r, JSON_WHOLE, r->at);
    return 0;
  }
  JsonNumber number;
  if (!json_read_number(r, &number)) return 0;
  if (!number.whole) {
    json_expected(r, JSON_WHOLE, r->last);
    return 0;
  }
  if (json_fits(number, bits)) return json_signed(number);
  // 20 digits only fit without a sign, if the first one is 1. Those that don't fit started again at 0.
  if (bits == -64 && number.count == 20 && !number.negative && *r->number_start == '1' && number.digits >= 10000000000000000000u) return (int64_t)number.digits;
  r->detail = bits;
  json_problem(r, JSON_BITS, r->last);
  return 0;
}

double json_as_decimal(const JsonReader *r, JsonNumber number) {
  if (number.count > 19) return text_to_decimal(r->number_start, (int32_t)(r->number_end - r->number_start));
  double value = decimal_from_digits(number.digits, number.exponent);
  return number.negative ? -value : value;
}

double jez_json_decimal(Array *reader) {
  JsonReader *r = json_reader(reader);
  if (r->problem) return 0;
  r->at = json_spaces(r->at, r->end);
  JsonNumber number;
  double value;
  if (json_special_number(r, &value)) return value;
  if (!json_read_number(r, &number)) return 0;
  value = json_as_decimal(r, number);
  if (isfinite(value)) return value;
  r->detail = 64;
  json_problem(r, JSON_RANGE, r->last);
  return 0;
}

// The digits of a number, for a 'Decimal'.
Text *jez_json_exact(Array *reader) {
  JsonReader *r = json_reader(reader);
  if (r->problem) return json_empty();
  r->at = json_spaces(r->at, r->end);
  JsonNumber number;
  double value;
  if (json_special_number(r, &value)) {
    r->at = r->last;
    json_expected(r, JSON_NUMBER, r->at);
  }
  if (r->problem || !json_read_number(r, &number)) return json_empty();
  return text_of(r->number_start, r->number_end - r->number_start);
}

float jez_json_single(Array *reader) {
  JsonReader *r = json_reader(reader);
  if (r->problem) return 0;
  r->at = json_spaces(r->at, r->end);
  JsonNumber number;
  double special;
  if (json_special_number(r, &special)) return (float)special;
  if (!json_read_number(r, &number)) return 0;
  float value;
  if (number.count > 19) {
    value = text_to_single(r->number_start, (int32_t)(r->number_end - r->number_start));
  } else {
    value = single_from_digits(number.digits, number.exponent);
    if (number.negative) value = -value;
  }
  if (isfinite(value)) return value;
  r->detail = 32;
  json_problem(r, JSON_RANGE, r->last);
  return 0;
}

static void json_trim_number(const JsonReader *r, JsonNumber *number) {
  if (number->count <= 19) {
    while (number->digits && number->digits % 10 == 0) {
      number->digits /= 10;
      number->exponent++;
    }
    return;
  }
  // Recover the significant digits when a long spelling has extra zeros.
  uint64_t digits = 0;
  int32_t count = 0;
  int32_t zeros = 0;
  const char *at = r->number_start + number->negative;
  for (; at < r->number_end && *at != 'e' && *at != 'E'; at++) {
    if (*at == '.') continue;
    if (*at == '0') {
      if (count) zeros++;
    } else {
      if ((int64_t)count + zeros >= 19) {
        number->count = 20;
        return;
      }
      while (zeros) {
        digits *= 10;
        count++;
        zeros--;
      }
      digits = digits * 10 + (uint64_t)(*at - '0');
      count++;
    }
  }
  number->digits = digits;
  number->count = count;
  number->exponent += zeros;
}

int32_t jez_json_number(Array *reader) {
  JsonReader *r = json_reader(reader);
  if (r->problem) return 0;
  r->at = json_spaces(r->at, r->end);
  JsonNumber number;
  if (json_special_number(r, &r->decimal)) return 2;
  if (!json_read_number(r, &number)) return 0;
  if (number.whole && !(number.negative && number.digits == 0 && number.count == 1)) {
    if (!json_fits(number, 64)) return 3;
    r->whole = json_signed(number);
    return 1;
  }
  r->decimal = json_as_decimal(r, number);
  double magnitude = fabs(r->decimal);
  if (!isfinite(magnitude)) return 3;
  if (magnitude >= 2.2250738585072014e-308 && number.count <= 15) return 2;
  json_trim_number(r, &number);
  if (number.count > 19) return 3;
  if (magnitude == 0) return number.digits == 0 ? 2 : 3;
  int exponent;
  uint64_t digits = shortest_digits(magnitude, &exponent);
  return digits == number.digits && exponent == number.exponent ? 2 : 3;
}

int64_t jez_json_last_whole(Array *reader) {
  JsonReader *r = json_reader(reader);
  return r->problem ? 0 : r->whole;
}

double jez_json_last_decimal(Array *reader) {
  JsonReader *r = json_reader(reader);
  return r->problem ? 0 : r->decimal;
}

Text *jez_json_last_digits(Array *reader) {
  JsonReader *r = json_reader(reader);
  return r->problem ? json_empty() : text_of(r->number_start, r->number_end - r->number_start);
}

// For bytes, which don't have to be a text.
void jez_json_open_bytes(Array *reader, const Array *bytes, int32_t depth, bool strict, bool last_wins) {
  JsonReader *r = json_reader(reader);
  const char *start = (const char *)(bytes + 1);
  json_open(r, start, start + bytes->length, depth, strict, last_wins);
  if (bytes->length >= 3 && memcmp(start, "\xef\xbb\xbf", 3) == 0) json_problem(r, JSON_BOM, start);
  else if (!is_utf8((const unsigned char *)start, bytes->length)) {
    static const char reason[] = "these bytes are not text in UTF-8";
    memcpy(r->reason, reason, sizeof reason - 1);
    r->reason_length = sizeof reason - 1;
    json_problem(r, JSON_CUSTOM, start);
  }
}

static void json_descend(JsonWalk *walk, char closing) {
  if (walk->depth == walk->room) {
    size_t room = walk->room * 2;
    JsonStep *steps = malloc(room * sizeof(JsonStep));
    if (!steps) out_of_memory();
    memcpy(steps, walk->steps, walk->depth * sizeof(JsonStep));
    if (walk->steps != walk->small) free(walk->steps);
    walk->steps = steps;
    walk->room = room;
  }
  walk->steps[walk->depth++] = (JsonStep){.index = -1, .closing = closing};
}

// When replaying, the selected steps describe the path at the stopping point.
void json_walk(JsonReader *r, JsonWalk *walk, const char *stop) {
  bool value = true;
  while (!r->problem) {
    if (value) {
      r->at = json_spaces(r->at, r->end);
      if (stop && stop <= r->at) return;
      unsigned char opening = json_byte(r);
      switch (opening) {
        case '{':
        case '[':
          if (json_begin(r, opening)) json_descend(walk, opening == '{' ? '}' : ']');
          break;
        case '"': json_read_text(r, NULL, JSON_TEXT); break;
        case 'n': json_literal(r, "null", 4, JSON_NULL); break;
        case 't':
        case 'f': json_boolean(r); break;
        default: json_read_number(r, NULL); break;
      }
      if (stop && (r->problem || stop < r->at)) return;
      if (walk->depth == 0) return;
      value = false;
    } else {
      JsonStep *step = &walk->steps[walk->depth - 1];
      step->selected = false;
      const char *delimiter = json_spaces(r->at, r->end);
      if (stop && stop <= delimiter && (!r->fresh || delimiter == r->end || *delimiter == step->closing)) return;
      if (!json_next(r, step->closing)) {
        if (r->problem || --walk->depth == 0) return;
        continue;
      }
      if (step->closing == '}') {
        step->key = r->at;
        if (!json_read_text(r, NULL, JSON_KEY)) return;
        step->selected = true;
        if (stop && stop < r->at) return;
        if (!json_colon(r)) return;
      } else {
        step->index++;
        step->selected = true;
      }
      value = true;
    }
  }
}

void jez_json_skip(Array *reader) {
  JsonReader *r = json_reader(reader);
  if (r->problem) return;
  r->at = json_spaces(r->at, r->end);
  const char *start = r->at;
  JsonWalk walk;
  json_walk_start(&walk);
  json_walk(r, &walk, NULL);
  json_walk_end(&walk);
  if (!r->problem) r->last = start;
}

// Where the reader is, for `jez_json_skip_from`.
int64_t jez_json_mark(Array *reader) {
  JsonReader *r = json_reader(reader);
  return (int64_t)(r->at - r->start) << 32 | r->depth;
}

void jez_json_clear(Array *reader) { json_reader(reader)->problem = JSON_OK; }

// Goes on behind the value that starts at the mark, after a mistake in it.
void jez_json_skip_from(Array *reader, int64_t mark) {
  JsonReader *r = json_reader(reader);
  r->at = r->start + (mark >> 32);
  r->depth = (int32_t)mark;
  r->fresh = false;
  jez_json_skip(reader);
}

bool jez_json_finish(Array *reader) {
  JsonReader *r = json_reader(reader);
  if (r->problem) return false;
  r->at = json_spaces(r->at, r->end);
  if (r->at == r->end) {
    if (r->depth == 0 && (r->last != r->start || json_spaces(r->start, r->end) != r->end)) return true;
    return json_expected(r, JSON_VALUE, r->at);
  }
  return json_expected(r, JSON_FINISHED, r->at);
}

bool jez_json_failed(Array *reader) { return json_reader(reader)->problem != JSON_OK; }

void jez_json_fail(Array *reader, const Text *reason) {
  JsonReader *r = json_reader(reader);
  if (r->problem) return;
  int32_t length = reason->length;
  // The reader can keep a copy without keeping the caller's text alive.
  if (length > (int32_t)sizeof r->reason) {
    length = (int32_t)sizeof r->reason;
    while ((reason->bytes[length] & 0xc0) == 0x80) length--;
  }
  memcpy(r->reason, reason->bytes, (size_t)length);
  r->reason_length = length;
  json_problem(r, JSON_CUSTOM, r->last);
}

// For a key that was there before.
void jez_json_twice(Array *reader) {
  JsonReader *r = json_reader(reader);
  if (!r->last_wins) json_problem(r, JSON_DUPLICATE, r->last);
}

// For a key that no field has.
void jez_json_unknown(Array *reader) {
  JsonReader *r = json_reader(reader);
  if (r->strict) json_problem(r, JSON_UNKNOWN, r->last);
  else jez_json_skip(reader);
}

void jez_json_missing(Array *reader, const Text *name) {
  JsonReader *r = json_reader(reader);
  if (r->problem) return;
  // A name longer than this is cut off.
  int32_t length = name->length < (int32_t)sizeof r->reason ? name->length : (int32_t)sizeof r->reason;
  while (length > 0 && length < name->length && (name->bytes[length] & 0xc0) == 0x80) length--;
  memcpy(r->reason, name->bytes, (size_t)length);
  r->reason_length = length;
  json_problem(r, JSON_MISSING, r->last);
}

// Looks for a key in the object that comes next, and gives its value, a text. Reading goes on before the object.
Text *jez_json_tag(Array *reader, const Text *name) {
  JsonReader *r = json_reader(reader);
  if (r->problem) return json_empty();
  r->at = json_spaces(r->at, r->end);
  JsonReader ahead = *r;
  JsonText text = {.allocated = NULL};
  bool found = false;
  if (json_begin(&ahead, '{')) {
    while (!found && json_next(&ahead, '}')) {
      if (!json_read_text(&ahead, &text, JSON_KEY) || !json_colon(&ahead)) break;
      found = json_equal(name, text.bytes, text.length);
      if (text.allocated) free(text.allocated);
      text.allocated = NULL;
      if (found) {
        ahead.at = json_spaces(ahead.at, ahead.end);
        found = json_read_text(&ahead, &text, JSON_TEXT);
        break;
      }
      JsonWalk walk;
      json_walk_start(&walk);
      json_walk(&ahead, &walk, NULL);
      json_walk_end(&walk);
    }
  }
  Text *result = found ? text_of(text.bytes, text.length) : json_empty();
  if (text.allocated) free(text.allocated);
  if (ahead.problem) *r = ahead;
  // The place of a mistake in the value, if there is no such case.
  else r->last = ahead.last;
  if (!found) jez_json_missing(reader, name);
  return result;
}

void jez_json_put_raw(const Text *text) { jez_write_string(text); }
void jez_json_put_text(const Text *text) { json_put_quoted(text->bytes, text->bytes + text->length); }

// Writes a comma unless it would be the first in an object or a list.
void jez_json_put_comma(void) {
  char last = own->captured[own->captured_length - 1];
  if (last != '{' && last != '[') put_char(',');
}

void jez_json_put_member(const Text *key, bool comma) {
  if (comma) put_char(',');
  jez_json_put_text(key);
  put_char(':');
}

void jez_json_put_whole(int64_t value) { jez_write_int64(value); }
void jez_json_put_decimal(double value) { jez_write_float64(value); }
void jez_json_put_single(float value) { jez_write_float32(value); }

static void json_found(const JsonReader *r) {
  const char *at = r->place;
  bool punctuation = r->expected == JSON_MORE_ITEMS || r->expected == JSON_MORE_FIELDS || r->expected == JSON_COLON;
  if (at == r->end) {
    put_text("the end");
  } else if (*at == '"' && (r->expected == JSON_OBJECT || r->expected == JSON_LIST)) {
    put_text("a text");
  } else if (*at == '"') {
    const char *end = at + 1;
    while (end < r->end && end - at < 32 && (unsigned char)*end >= ' ' && *end != '"') {
      if (*end++ == '\\' && end < r->end && (unsigned char)*end >= ' ') end++;
    }
    if (end < r->end && *end == '"') put(at, (size_t)(end - at + 1));
    else put_text("a text");
  } else if (*at == '{' && !punctuation) {
    put_text("an object");
  } else if (*at == '[' && !punctuation) {
    put_text("a list");
  } else if (json_digit(*at) || *at == '-' || *at == 't' || *at == 'f' || *at == 'n' || (r->special && (*at == 'N' || *at == 'I'))) {
    const char *end = at;
    while (end < r->end && end - at < 32 &&
           (json_digit(*end) || (*end >= 'a' && *end <= 'z') || *end == 'N' || *end == 'I' || *end == 'E' || *end == '-' || *end == '+' || *end == '.')) end++;
    put(at, (size_t)(end - at));
    if (end < r->end && end - at == 32) put_text("...");
  } else if (*at == 0) {
    put_text("a NUL byte");
  } else if ((unsigned char)*at < ' ') {
    put_text("a control character");
  } else {
    const char *first = at;
    while (first > r->start && (*first & 0xc0) == 0x80) first--;
    const char *end = first + 1;
    while (end < r->end && (*end & 0xc0) == 0x80) end++;
    put_char('\'');
    put(first, (size_t)(end - first));
    put_char('\'');
  }
}

static JsonReader json_replay(const JsonReader *r, const char *at) {
  return (JsonReader){.start = r->start, .at = at, .last = at, .end = r->end, .limit = r->limit, .special = r->special, .lenient = r->lenient};
}

Text *jez_json_reason(Array *reader) {
  JsonReader *r = json_reader(reader);
  if (!r->problem) return json_empty();
  if (r->problem == JSON_CUSTOM) return text_of(r->reason, r->reason_length);
  jez_begin_text();
  switch (r->problem) {
    case JSON_EXPECTED:
      put_text("expected ");
      put_text(json_expectations[r->expected]);
      put_text(", found ");
      json_found(r);
      break;
    case JSON_END: put_text("the text ends in the middle of a value"); break;
    case JSON_BOM: put_text("JSON can't start with a byte order mark"); break;
    case JSON_DEPTH:
      put_text("nested more than ");
      jez_write_int64(r->limit);
      put_text(" deep");
      break;
    case JSON_CONTROL: put_text("a text can't have a control character in it"); break;
    case JSON_LINE_BREAK: put_text("a text can't have a line break in it"); break;
    case JSON_ESCAPE: put_text("expected a text escape after '\\'"); break;
    case JSON_HEX: put_text("expected four hexadecimal digits after '\\u'"); break;
    case JSON_SURROGATE: put_text("a Unicode surrogate needs its partner"); break;
    case JSON_ZERO: put_text("a number can't start with 0"); break;
    case JSON_BITS:
      if (r->number_end - r->number_start <= 32) put(r->number_start, (size_t)(r->number_end - r->number_start));
      else {
        put(r->number_start, 32);
        put_text("...");
      }
      put_text(" doesn't fit in ");
      jez_write_int64(r->detail < 0 ? -r->detail : r->detail);
      put_text(r->detail < 0 ? " bits without a sign" : " bits");
      break;
    case JSON_RANGE:
      put_text(r->detail == 64 ? "the number doesn't fit in a Double" : "the number doesn't fit in a Float");
      break;
    case JSON_MISSING:
      put_text("the key '");
      put(r->reason, (size_t)r->reason_length);
      put_text("' is missing");
      break;
    case JSON_UNKNOWN:
    case JSON_DUPLICATE: {
      JsonReader replay = json_replay(r, r->place);
      JsonText key = {.allocated = NULL};
      if (json_read_text(&replay, &key, JSON_KEY)) {
        put_text("the key '");
        put(key.bytes, (size_t)key.length);
        put_text(r->problem == JSON_DUPLICATE ? "' is there twice" : "' isn't expected here");
      }
      free(key.allocated);
      break;
    }
    default: break;
  }
  return jez_end_text();
}

static bool json_name(const char *bytes, int32_t length) {
  if (length == 0) return false;
  const unsigned char *at = (const unsigned char *)bytes;
  const unsigned char *end = at + length;
  bool first = true;
  while (at < end) {
    int32_t c = *at++;
    if (c >= 0x80) {
      c &= c < 0xe0 ? 0x1f : c < 0xf0 ? 0x0f : 0x07;
      while (at < end && (*at & 0xc0) == 0x80) c = (c << 6) | (*at++ & 0x3f);
    }
    if (c != '_' && !jez_character_is_letter(c) && (first || !jez_character_is_digit(c))) return false;
    first = false;
  }
  return true;
}

// The path to a key of the object at `path`.
Text *jez_json_join(const Text *path, const Text *key) {
  jez_begin_text();
  jez_write_string(path);
  if (json_name(key->bytes, key->length)) {
    if (path->length > 0) put_char('.');
    jez_write_string(key);
  } else {
    put_char('[');
    json_put_quoted(key->bytes, key->bytes + key->length);
    put_char(']');
  }
  return jez_end_text();
}

Text *jez_json_path(Array *reader) {
  JsonReader *r = json_reader(reader);
  if (!r->problem || r->place == r->start) return json_empty();
  JsonReader replay = json_replay(r, r->start);
  JsonWalk walk;
  json_walk_start(&walk);
  json_walk(&replay, &walk, r->place);
  jez_begin_text();
  bool first = true;
  for (size_t i = 0; i < walk.depth && walk.steps[i].selected; i++) {
    JsonStep step = walk.steps[i];
    if (step.closing == ']') {
      put_char('[');
      jez_write_int64(step.index);
      put_char(']');
    } else {
      replay = json_replay(r, step.key);
      JsonText key = {.allocated = NULL};
      if (json_read_text(&replay, &key, JSON_KEY)) {
        if (json_name(key.bytes, key.length)) {
          if (!first) put_char('.');
          put(key.bytes, (size_t)key.length);
        } else {
          put_char('[');
          json_put_quoted(key.bytes, key.bytes + key.length);
          put_char(']');
        }
      }
      free(key.allocated);
    }
    first = false;
  }
  json_walk_end(&walk);
  return jez_end_text();
}

int32_t jez_json_line(Array *reader) {
  JsonReader *r = json_reader(reader);
  if (!r->problem) return 1;
  const char *at = r->start;
  int32_t line = 1;
  while (at < r->place) {
    if (*at == '\r' || *at == '\n') {
      if (*at == '\r' && at + 1 < r->place && at[1] == '\n') at++;
      if (line < INT32_MAX) line++;
    }
    at++;
  }
  return line;
}

int32_t jez_json_column(Array *reader) {
  JsonReader *r = json_reader(reader);
  if (!r->problem) return 1;
  const char *start = r->place;
  while (start > r->start && start[-1] != '\n' && start[-1] != '\r') start--;
  int32_t count = count_characters(start, (size_t)(r->place - start));
  return count < INT32_MAX ? count + 1 : count;
}

static void json_indent(int32_t depth) {
  static const char spaces[] = "                                ";
  put_char('\n');
  while (depth >= 16) {
    put(spaces, 32);
    depth -= 16;
  }
  if (depth) put(spaces, (size_t)depth * 2);
}

Text *jez_json_pretty(const Text *text) {
  const char *at = text->bytes;
  const char *end = at + text->length;
  int32_t depth = 0;
  jez_begin_text();
  while (at < end) {
    char c = *at++;
    switch (c) {
      case '[':
      case '{':
        put_char(c);
        if (at < end && *at == (c == '[' ? ']' : '}')) put_char(*at++);
        else json_indent(++depth);
        break;
      case ']':
      case '}':
        json_indent(--depth);
        put_char(c);
        break;
      case ',':
        put_char(c);
        json_indent(depth);
        break;
      case ':': put(": ", 2); break;
      case '"': {
        const char *start = at - 1;
        at = json_special(at, end);
        while (at < end && *at == '\\' && end - at >= 2) at = json_special(at + 2, end);
        if (at < end) at++;
        put(start, (size_t)(at - start));
        break;
      }
      default: {
        const char *start = at - 1;
        while (at < end && *at != ',' && *at != ']' && *at != '}') at++;
        put(start, (size_t)(at - start));
        break;
      }
    }
  }
  return jez_end_text();
}

// Whether the text that is being written is JSON. Then it can't have NaN and infinite numbers, which a value from YAML
// can have.
static _Thread_local bool json_is_exact;

void jez_json_start(void) {
  json_is_exact = true;
  jez_begin_text();
}

void jez_json_start_special(void) {
  json_is_exact = false;
  jez_begin_text();
}

bool jez_json_is_exact(void) { return json_is_exact; }

Text *jez_json_done(void) {
  json_is_exact = false;
  return jez_end_text();
}

// The number of bytes that were written, for the array that `jez_json_done_bytes` fills.
int32_t jez_json_written(void) {
  size_t length = own->captured_length - own->captured_start;
  if (length > INT32_MAX) jez_stop("a text is too long", 18);
  return (int32_t)length;
}

void jez_json_done_bytes(Array *to) {
  json_is_exact = false;
  Own *mine = own;
  memcpy(to + 1, mine->captured + mine->captured_start, (size_t)to->length);
  leave_text(mine);
}

// Where the mistake is, as a number of bytes.
int32_t jez_json_place(Array *reader) {
  JsonReader *r = json_reader(reader);
  return r->problem ? (int32_t)(r->place - r->start) : 0;
}

int32_t jez_json_item_capacity(const Array *items) { return items->capacity; }
int32_t jez_json_field_capacity(const Array *fields) { return fields->capacity; }
void jez_json_keep_input(const Text *text) { (void)text; }

// Files with a value in each line.

// Fills `ends` with the positions where slices end, which is always behind a
// line. With `is_last`, the last slice has all that is left. Returns how many there are.
int32_t jez_json_split(const Array *bytes, int32_t from, bool is_last, int32_t size, Array *ends) {
  const char *all = (const char *)(bytes + 1), *end = all + bytes->length, *last = all + from;
  int32_t *found = (int32_t *)(ends + 1), count = 0;
  while (end - last > size) {
    const char *next = memchr(last + size - 1, '\n', (size_t)(end - last - size + 1));
    if (next == NULL) break;
    last = next + 1;
    found[count++] = (int32_t)(last - all);
  }
  if (is_last) {
    if (last < end) found[count++] = bytes->length;
  } else {
    const char *stop = end;
    while (stop > last && stop[-1] != '\n') stop--;
    if (stop > last) found[count++] = (int32_t)(stop - all);
  }
  return count;
}

bool jez_json_are_texts(const Array *bytes, int32_t from, int32_t to) {
  return is_utf8((const unsigned char *)(bytes + 1) + from, to - from);
}

// Lets a reader go to the line that starts at `from`, and returns where it ends.
int32_t jez_json_open_line(Array *reader, const Array *bytes, int32_t from, int32_t to, int32_t depth, bool strict) {
  const char *start = (const char *)(bytes + 1) + from;
  const char *end = memchr(start, '\n', (size_t)(to - from));
  if (end == NULL) end = start + (to - from);
  json_open(json_reader(reader), start, end, depth, strict, false);
  return from + (int32_t)(end - start);
}

bool jez_json_is_blank(Array *reader) {
  JsonReader *r = json_reader(reader);
  return json_spaces(r->start, r->end) == r->end;
}

void jez_json_keep_bytes(const Array *bytes) { (void)bytes; }
