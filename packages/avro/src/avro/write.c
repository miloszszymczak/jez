// From JSON to Avro's binary form, for one schema. The JSON comes from the writer of `jez.json`, so a mistake here
// is a value that the schema doesn't allow.

typedef struct {
  JsonReader json;
  char problem[300];
  char path[200];
  int32_t path_start;
  int32_t depth;
} AvroWriter;

static bool avro_encode(AvroWriter *w, const AvroType *type);

static __attribute__((format(printf, 2, 3))) bool avro_refuse(AvroWriter *w, const char *format, ...) {
  if (w->problem[0] != 0) return false;
  va_list args;
  va_start(args, format);
  vsnprintf(w->problem, sizeof w->problem, format, args);
  va_end(args);
  return false;
}

static int avro_varint(int64_t value, unsigned char *to) {
  uint64_t rest = (uint64_t)value << 1 ^ (uint64_t)(value >> 63);
  int count = 0;
  for (; rest > 127; rest >>= 7) to[count++] = (unsigned char)(rest | 128);
  to[count++] = (unsigned char)rest;
  return count;
}

static void avro_put_long(int64_t value) {
  unsigned char bytes[10];
  put((const char *)bytes, (size_t)avro_varint(value, bytes));
}

// Puts a number in front of what was written since `start`.
static void avro_put_before(size_t start, int64_t value) {
  unsigned char bytes[10];
  size_t size = (size_t)avro_varint(value, bytes);
  put((const char *)bytes, size);
  Own *mine = own;
  memmove(mine->captured + start + size, mine->captured + start, mine->captured_length - size - start);
  memcpy(mine->captured + start, bytes, size);
}

static const char *avro_found(AvroWriter *w) {
  switch (json_byte(&w->json)) {
    case '"': return "a text";
    case '{': return "an object";
    case '[': return "a list";
    case 't': return "true";
    case 'f': return "false";
    case 'n': return "null";
    default: return "a number";
  }
}

static bool avro_expected(AvroWriter *w, const AvroType *type) { return avro_refuse(w, "expected %s, found %s", avro_show_type(type), avro_found(w)); }

// A number of 128 bits with the highest byte first, in as few bytes as it needs, or in `size` bytes if that isn't 0.
static bool avro_put_twos(AvroWriter *w, __int128 value, int32_t size, bool has_length) {
  unsigned char bytes[16];
  for (int i = 0; i < 16; i++) bytes[15 - i] = (unsigned char)(value >> (8 * i));
  int start = 0;
  while (start < 15 && ((bytes[start] == 0 && bytes[start + 1] < 128) || (bytes[start] == 255 && bytes[start + 1] >= 128))) start++;
  int needed = 16 - start;
  if (size > 0 && needed > size) return avro_refuse(w, "the number doesn't fit in %d bytes", size);
  if (has_length) avro_put_long(needed);
  for (int i = needed; i < size; i++) put_char(value < 0 ? '\xff' : 0);
  put((const char *)bytes + start, (size_t)needed);
  return true;
}

static bool avro_encode_exact(AvroWriter *w, const AvroType *type) {
  JsonNumber number;
  if ((json_byte(&w->json) != '-' && !json_digit((char)json_byte(&w->json))) || !json_read_number(&w->json, &number)) return avro_expected(w, type);
  const char *digits = w->json.number_start;
  int32_t length = (int32_t)(w->json.number_end - digits);
  if (exact_read(digits, length) != 0) return avro_refuse(w, "%.*s has more than 38 digits", length < 60 ? length : 60, digits);
  bool is_negative = exact_result.high < 0;
  Exact size = exact_size(exact_result.high, exact_result.low);
  int32_t scale = exact_result.scale;
  if (type->logical == AVRO_BIG_DECIMAL) {
    size_t start = own->captured_length;
    avro_put_twos(w, is_negative ? -(__int128)size : (__int128)size, 0, true);
    avro_put_long(scale);
    avro_put_before(start, (int64_t)(own->captured_length - start));
    return true;
  }
  for (; scale > type->scale && size % 10 == 0; scale--) size /= 10;
  if (scale > type->scale) return avro_refuse(w, "%.*s has more than %d digits behind the point", length, digits, type->scale);
  int32_t zeros = type->scale - scale;
  bool fits = size == 0 || (exact_digits(size) + zeros <= type->precision && exact_digits(size) + zeros <= EXACT_DIGITS);
  if (!fits) return avro_refuse(w, "%.*s has more than %d digits with %d behind the point", length, digits, type->precision, type->scale);
  if (size > 0) size *= exact_power(zeros);
  return avro_put_twos(w, is_negative ? -(__int128)size : (__int128)size, type->kind == AVRO_FIXED ? type->count : 0, type->kind == AVRO_BYTES);
}

// Reads some digits, and returns false if there are fewer.
static bool avro_read_digits(const char **at, const char *end, int count, int64_t *value) {
  *value = 0;
  for (; count > 0; count--, ++*at) {
    if (*at == end || !json_digit(**at)) return false;
    *value = *value * 10 + (**at - '0');
  }
  return true;
}

static bool avro_read_day(const char **at, const char *end, int64_t *days) {
  bool is_negative = *at < end && **at == '-';
  if (*at < end && (**at == '-' || **at == '+')) ++*at;
  int count = 0;
  while (*at + count < end && json_digit((*at)[count]) && count < 12) count++;
  int64_t year, month, day;
  if (count < 4 || !avro_read_digits(at, end, count, &year) || *at == end || *(*at)++ != '-') return false;
  if (!avro_read_digits(at, end, 2, &month) || *at == end || *(*at)++ != '-' || !avro_read_digits(at, end, 2, &day)) return false;
  if (is_negative) year = -year;
  static const int8_t sizes[] = {31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31};
  bool is_leap = year % 4 == 0 && (year % 100 != 0 || year % 400 == 0);
  if (month < 1 || month > 12 || day < 1 || day > sizes[month - 1] + (month == 2 && is_leap)) return false;
  year -= month <= 2;
  int64_t era = (year >= 0 ? year : year - 399) / 400, rest = year - era * 400;
  int64_t of_year = (153 * (month > 2 ? month - 3 : month + 9) + 2) / 5 + day - 1;
  *days = era * 146097 + rest * 365 + rest / 4 - rest / 100 + of_year - 719468;
  return true;
}

static bool avro_read_clock(const char **at, const char *end, int64_t *seconds, int64_t *nanos) {
  int64_t hour, minute, second = 0;
  if (!avro_read_digits(at, end, 2, &hour) || *at == end || *(*at)++ != ':' || !avro_read_digits(at, end, 2, &minute)) return false;
  if (*at < end && **at == ':' && (++*at, !avro_read_digits(at, end, 2, &second))) return false;
  if (hour > 23 || minute > 59 || second > 59) return false;
  *seconds = hour * 3600 + minute * 60 + second;
  *nanos = 0;
  if (*at < end && (**at == '.' || **at == ',')) {
    const char *start = ++*at;
    int64_t unit = 100000000;
    for (; *at < end && json_digit(**at); ++*at, unit /= 10) *nanos += (**at - '0') * unit;
    if (*at == start || *at - start > 9) return false;
  }
  return true;
}

// Digits below the unit of the schema are cut off.
static bool avro_encode_time(AvroWriter *w, const AvroType *type) {
  JsonText text = {.allocated = NULL};
  if (json_byte(&w->json) != '"') return avro_expected(w, type);
  if (!json_read_text(&w->json, &text, JSON_TEXT)) return avro_refuse(w, "a text is damaged");
  const char *at = text.bytes, *end = at + text.length;
  AvroTime kind = avro_time_of(type->logical);
  int64_t days = 0, seconds = 0, nanos = 0, value = 0;
  bool is_right = kind == AVRO_CLOCK || avro_read_day(&at, end, &days), fits = true;
  if (kind != AVRO_DAY) {
    if (kind != AVRO_CLOCK) is_right = is_right && at < end && (*at == 'T' || *at == ' ' || *at == 't') && (at++, true);
    is_right = is_right && avro_read_clock(&at, end, &seconds, &nanos);
    if (kind == AVRO_INSTANT && is_right) {
      int64_t hours, minutes = 0;
      if (at < end && (*at == 'Z' || *at == 'z')) at++;
      else if (at < end && (*at == '+' || *at == '-')) {
        int sign = *at++ == '-' ? -1 : 1;
        is_right = avro_read_digits(&at, end, 2, &hours);
        if (is_right && at < end && *at == ':') at++;
        if (is_right && at < end) is_right = avro_read_digits(&at, end, 2, &minutes);
        seconds -= sign * (hours * 3600 + minutes * 60);
      } else is_right = false;
    }
  }
  is_right = is_right && at == end;
  if (is_right && kind == AVRO_DAY) {
    value = days;
    fits = days >= INT32_MIN && days <= INT32_MAX;
  } else if (is_right) {
    int64_t unit = type->logical == AVRO_TIME_MILLIS || type->logical == AVRO_INSTANT_MILLIS || type->logical == AVRO_LOCAL_MILLIS ? 1000
                 : type->logical == AVRO_INSTANT_NANOS || type->logical == AVRO_LOCAL_NANOS ? 1000000000 : 1000000;
    // In 128 bits, because the first multiplication can already be too much just before the sum fits.
    __int128 all = ((__int128)days * 86400 + seconds) * unit + nanos / (1000000000 / unit);
    fits = all >= INT64_MIN && all <= INT64_MAX;
    value = (int64_t)all;
  }
  int shown = text.length < 60 ? text.length : 60;
  if (!is_right) avro_refuse(w, "'%.*s' is not a %s", shown, text.bytes, avro_show_type(type));
  else if (!fits) avro_refuse(w, "%.*s doesn't fit in %s", shown, text.bytes, avro_logicals[type->logical]);
  else avro_put_long(value);
  if (text.allocated) free(text.allocated);
  return is_right && fits;
}

static bool avro_encode_text(AvroWriter *w, const AvroType *type) {
  JsonText text = {.allocated = NULL};
  if (json_byte(&w->json) != '"') return avro_expected(w, type);
  if (!json_read_text(&w->json, &text, JSON_TEXT)) return avro_refuse(w, "a text is damaged");
  bool is_right = true;
  if (type->kind == AVRO_STRING) {
    avro_put_long(text.length);
    put(text.bytes, (size_t)text.length);
  } else if (type->kind == AVRO_ENUM) {
    int32_t index = 0;
    while (index < type->count && !avro_same(type->symbols[index], (AvroName){text.bytes, text.length})) index++;
    if (index < type->count) avro_put_long(index);
    else is_right = avro_refuse(w, "the enum '%.*s' has no '%.*s'", AVRO_SHOW(type->name), text.length < 60 ? text.length : 60, text.bytes);
  } else if (type->logical == AVRO_UUID) {
    unsigned char bytes[16];
    int digits = 0;
    for (int32_t i = 0; i < text.length && is_right; i++) {
      int digit = hex_digit(text.bytes[i]);
      if (text.bytes[i] == '-') continue;
      is_right = digit >= 0 && digits < 32;
      if (is_right) bytes[digits / 2] = (unsigned char)(digits % 2 == 0 ? digit << 4 : bytes[digits / 2] | digit);
      digits++;
    }
    is_right = is_right && digits == 32;
    if (is_right) put((const char *)bytes, 16);
    else avro_refuse(w, "'%.*s' is not a uuid", text.length < 60 ? text.length : 60, text.bytes);
  } else {
    // Base64, as `jez.json` writes bytes.
    int32_t length = text.length;
    while (length > 0 && text.length - length < 2 && text.bytes[length - 1] == '=') length--;
    int32_t count = (int32_t)((int64_t)length * 3 / 4);
    is_right = length % 4 != 1;
    if (is_right && type->kind == AVRO_FIXED && count != type->count) is_right = avro_refuse(w, "expected %d bytes, found %d", type->count, count);
    if (is_right && type->kind == AVRO_BYTES) avro_put_long(count);
    uint32_t found = 0;
    for (int32_t i = 0; i < length && is_right; i++) {
      int digit = base64_digit(text.bytes[i]);
      is_right = digit >= 0;
      found = found << 6 | (uint32_t)digit;
      if (i % 4 != 0) put_char((char)(found >> (6 - i % 4 * 2)));
    }
    if (!is_right) avro_refuse(w, "the text for bytes is not Base64");
  }
  if (text.allocated) free(text.allocated);
  return is_right;
}

static bool avro_encode_number(AvroWriter *w, const AvroType *type) {
  JsonReader *json = &w->json;
  double value;
  JsonNumber number = {0};
  bool is_special = json_special_number(json, &value);
  if (!is_special) {
    if (json_byte(json) != '-' && !json_digit((char)json_byte(json))) return avro_expected(w, type);
    if (!json_read_number(json, &number)) return avro_refuse(w, "a number is damaged");
  }
  int32_t length = (int32_t)(json->number_end - json->number_start), shown = length < 60 ? length : 60;
  if (type->kind <= AVRO_LONG) {
    if (is_special || !number.whole) return avro_refuse(w, "expected a whole number, found %.*s", shown, json->number_start);
    if (!json_fits(number, type->kind == AVRO_INT ? 32 : 64)) return avro_refuse(w, "%.*s doesn't fit in %s", shown, json->number_start, avro_kinds[type->kind]);
    avro_put_long(json_signed(number));
    return true;
  }
  if (type->kind == AVRO_FLOAT) {
    float single = is_special ? (float)value : text_to_single(json->number_start, length);
    if (!is_special && !isfinite(single)) return avro_refuse(w, "%.*s doesn't fit in float", shown, json->number_start);
    put((const char *)&single, 4);
    return true;
  }
  if (!is_special) value = json_as_decimal(json, number);
  if (!is_special && !isfinite(value)) return avro_refuse(w, "%.*s doesn't fit in double", shown, json->number_start);
  put((const char *)&value, 8);
  return true;
}

// A value for a field that isn't in the JSON.
static bool avro_encode_absent(AvroWriter *w, const AvroField *field) {
  const AvroType *type = field->type;
  if (type->kind == AVRO_NULL) return true;
  // What the program has is None, so null comes before the default value of the schema.
  if (type->kind == AVRO_UNION)
    for (int32_t i = 0; i < type->count; i++)
      if (type->types[i]->kind == AVRO_NULL) {
        avro_put_long(i);
        return true;
      }
  if (field->value == NULL) return avro_refuse(w, "the field '%.*s' is missing", AVRO_SHOW(field->name));
  JsonReader outside = w->json;
  json_open(&w->json, field->value, field->value_end, 200, false, true);
  bool is_right = avro_encode(w, type);
  w->json = outside;
  return is_right || avro_path(w->path, &w->path_start, field->name.bytes, field->name.length, true);
}

static bool avro_encode_field(AvroWriter *w, const AvroField *field) {
  w->json.at = json_spaces(w->json.at, w->json.end);
  return avro_encode(w, field->type) || avro_path(w->path, &w->path_start, field->name.bytes, field->name.length, true);
}

// Whether a key is the tag that jez puts into the cases of an enum. Reading goes on behind its value.
static bool avro_is_tag(AvroWriter *w, const AvroType *type, AvroName key) {
  if (type->tag.length > 0 ? !avro_same(key, type->tag) : !avro_is(key, "type")) return false;
  JsonReader ahead = w->json;
  ahead.at = json_spaces(ahead.at, ahead.end);
  JsonText text = {.allocated = NULL};
  bool is_tag = json_byte(&ahead) == '"' && json_read_text(&ahead, &text, JSON_TEXT) && avro_same((AvroName){text.bytes, text.length}, type->label);
  if (text.allocated) free(text.allocated);
  if (is_tag) w->json = ahead;
  return is_tag;
}

// Fields in any order: finds all of them first.
static bool avro_encode_scattered(AvroWriter *w, const AvroType *type) {
  JsonReader *places = calloc((size_t)type->count + 1, sizeof *places);
  if (places == NULL) out_of_memory();
  bool is_right = true;
  if (json_begin(&w->json, '{')) while (is_right && json_next(&w->json, '}')) {
    JsonText text = {.allocated = NULL};
    if (!json_read_text(&w->json, &text, JSON_KEY) || !json_colon(&w->json)) break;
    AvroName key = {text.bytes, text.length};
    int32_t index = 0;
    while (index < type->count && !avro_same(type->fields[index].name, key)) index++;
    if (index < type->count) {
      places[index] = w->json;
      avro_skip(&w->json);
    } else if (!avro_is_tag(w, type, key)) {
      is_right = avro_refuse(w, "the record '%.*s' has no field '%.*s'", AVRO_SHOW(type->name), AVRO_SHOW(key));
    }
    if (text.allocated) free(text.allocated);
  }
  JsonReader behind = w->json;
  for (int32_t i = 0; i < type->count && is_right; i++) {
    if (places[i].start == NULL) {
      is_right = avro_encode_absent(w, &type->fields[i]);
    } else {
      w->json = places[i];
      is_right = avro_encode_field(w, &type->fields[i]);
    }
  }
  free(places);
  w->json = behind;
  return is_right;
}

static bool avro_encode_tuple(AvroWriter *w, const AvroType *type) {
  int32_t index = 0;
  json_begin(&w->json, '[');
  while (json_next(&w->json, ']')) {
    if (index == type->count) return avro_refuse(w, "expected %d values, found more", type->count);
    if (!avro_encode_field(w, &type->fields[index++])) return false;
  }
  return index == type->count || avro_refuse(w, "expected %d values, found %d", type->count, index);
}

static bool avro_encode_record(AvroWriter *w, const AvroType *type) {
  if (json_byte(&w->json) == '[' && (type->is_tuple || type->count > 0)) {
    if (!type->is_tuple) return avro_expected(w, type);
    return avro_encode_tuple(w, type);
  }
  if (json_byte(&w->json) != '{') return avro_expected(w, type);
  // The fields are nearly always in the order of the schema, maybe with some left out.
  JsonReader start = w->json;
  size_t written = own->captured_length;
  int32_t next = 0;
  bool is_ordered = json_begin(&w->json, '{');
  while (is_ordered && json_next(&w->json, '}')) {
    JsonText text = {.allocated = NULL};
    if (!json_read_text(&w->json, &text, JSON_KEY) || !json_colon(&w->json)) break;
    AvroName key = {text.bytes, text.length};
    int32_t index = next;
    while (index < type->count && !avro_same(type->fields[index].name, key)) index++;
    if (index == type->count) {
      is_ordered = avro_is_tag(w, type, key);
    } else {
      for (; next < index && is_ordered; next++) is_ordered = avro_encode_absent(w, &type->fields[next]);
      if (is_ordered && !avro_encode_field(w, &type->fields[next++])) {
        if (text.allocated) free(text.allocated);
        return false;
      }
    }
    if (text.allocated) free(text.allocated);
  }
  if (is_ordered) {
    for (; next < type->count; next++)
      if (!avro_encode_absent(w, &type->fields[next])) return false;
    return true;
  }
  own->captured_length = written;
  w->json = start;
  w->problem[0] = 0;
  w->path_start = 200;
  return avro_encode_scattered(w, type);
}

static bool avro_encode_items(AvroWriter *w, const AvroType *type) {
  bool is_map = type->kind == AVRO_MAP;
  if (json_byte(&w->json) != (is_map ? '{' : '[')) return avro_expected(w, type);
  size_t start = own->captured_length;
  int64_t count = 0;
  json_begin(&w->json, is_map ? '{' : '[');
  while (json_next(&w->json, is_map ? '}' : ']')) {
    JsonText key = {.allocated = NULL};
    if (is_map) {
      if (!json_read_text(&w->json, &key, JSON_KEY) || !json_colon(&w->json)) break;
      avro_put_long(key.length);
      put(key.bytes, (size_t)key.length);
      w->json.at = json_spaces(w->json.at, w->json.end);
    }
    bool is_right = avro_encode(w, type->types[0]);
    char step[24];
    int length = snprintf(step, sizeof step, "[%lld]", (long long)count++);
    if (!is_right && is_map) avro_path(w->path, &w->path_start, key.bytes, key.length, true);
    if (!is_right && !is_map) avro_path(w->path, &w->path_start, step, length, false);
    if (key.allocated) free(key.allocated);
    if (!is_right) return false;
  }
  if (count > 0) avro_put_before(start, count);
  put_char(0);
  return true;
}

// Whether the first byte of a value can belong to a type.
static bool avro_may_be(const AvroType *type, unsigned char byte) {
  switch (type->kind) {
    case AVRO_NULL: return byte == 'n';
    case AVRO_BOOLEAN: return byte == 't' || byte == 'f';
    case AVRO_INT: case AVRO_LONG: return type->logical == AVRO_PLAIN ? byte == '-' || json_digit((char)byte) : byte == '"';
    case AVRO_FLOAT: case AVRO_DOUBLE: return byte == '-' || byte == 'N' || byte == 'I' || json_digit((char)byte);
    case AVRO_ARRAY: return byte == '[';
    case AVRO_RECORD: return byte == '{' || (byte == '[' && type->is_tuple);
    case AVRO_MAP: return byte == '{';
    default: return avro_is_exact(type) ? byte == '-' || json_digit((char)byte) : byte == '"';
  }
}

// When a type of a union is tried. What only takes few values comes first: "Red" is rather a symbol than some bytes.
static int32_t avro_turn(const AvroType *type, bool is_text, bool is_whole) {
  if (is_text) return type->kind == AVRO_STRING && type->logical == AVRO_PLAIN ? 1 : type->kind == AVRO_ENUM || type->logical != AVRO_PLAIN ? 0 : 2;
  if (type->kind == AVRO_FLOAT) return 3;  // it could lose digits
  return !is_whole ? 0 : type->kind == AVRO_DOUBLE ? 2 : avro_is_exact(type) ? 1 : 0;
}

static bool avro_encode_union(AvroWriter *w, const AvroType *type) {
  unsigned char byte = json_byte(&w->json);
  int32_t count = 0, only = -1, tagged = -1;
  for (int32_t i = 0; i < type->count; i++) {
    if (!avro_may_be(type->types[i], byte)) continue;
    count++;
    only = i;
  }
  if (count == 0) return avro_refuse(w, "%s fits none of the types that are allowed here", avro_found(w));
  // A case of an enum says which record it is.
  for (int32_t i = 0; i < type->count && count > 1 && byte == '{' && tagged < 0; i++) {
    if (type->types[i]->kind != AVRO_RECORD) continue;
    JsonReader start = w->json;
    json_begin(&w->json, '{');
    while (tagged < 0 && json_next(&w->json, '}')) {
      JsonText text = {.allocated = NULL};
      if (!json_read_text(&w->json, &text, JSON_KEY) || !json_colon(&w->json)) break;
      if (avro_is_tag(w, type->types[i], (AvroName){text.bytes, text.length})) tagged = i;
      else avro_skip(&w->json);
      if (text.allocated) free(text.allocated);
    }
    w->json = start;
  }
  if (count == 1 || tagged >= 0) {
    int32_t index = count == 1 ? only : tagged;
    avro_put_long(index);
    return avro_encode(w, type->types[index]);
  }
  JsonReader start = w->json;
  size_t written = own->captured_length;
  int32_t depth = w->depth;
  bool is_whole = true;
  if (byte != '"')
    for (const char *at = start.at; at < start.end && strchr(",]} \t\r\n", *at) == NULL; at++) is_whole &= *at == '-' || json_digit(*at);
  for (int32_t n = 0; n < 4 * type->count; n++) {
    int32_t i = n % type->count;
    if (!avro_may_be(type->types[i], byte) || avro_turn(type->types[i], byte == '"', is_whole) != n / type->count) continue;
    avro_put_long(i);
    if (avro_encode(w, type->types[i])) return true;
    own->captured_length = written;
    w->json = start;
    w->depth = depth;
    w->problem[0] = 0;
    w->path_start = 200;
  }
  return avro_refuse(w, "%s fits none of the types that are allowed here", avro_found(w));
}

static bool avro_encode(AvroWriter *w, const AvroType *type) {
  w->json.at = json_spaces(w->json.at, w->json.end);
  unsigned char byte = json_byte(&w->json);
  switch (type->kind) {
    case AVRO_NULL: return json_literal(&w->json, "null", 4, JSON_NULL) || avro_expected(w, type);
    case AVRO_BOOLEAN:
      if (byte != 't' && byte != 'f') return avro_expected(w, type);
      put_char(json_boolean(&w->json) ? 1 : 0);
      return true;
    case AVRO_INT: case AVRO_LONG: case AVRO_FLOAT: case AVRO_DOUBLE:
      return type->logical == AVRO_PLAIN ? avro_encode_number(w, type) : avro_encode_time(w, type);
    case AVRO_FIXED:
      if (type->logical == AVRO_DURATION) return avro_refuse(w, "a duration of Avro can only be read");
      // fall through
    case AVRO_BYTES: return avro_is_exact(type) ? avro_encode_exact(w, type) : avro_encode_text(w, type);
    case AVRO_STRING: case AVRO_ENUM: return avro_encode_text(w, type);
    default: break;
  }
  if (++w->depth > AVRO_DEPTH) return avro_refuse(w, "values are more than %d levels deep", AVRO_DEPTH);
  bool is_right = type->kind == AVRO_UNION ? avro_encode_union(w, type) : type->kind == AVRO_RECORD ? avro_encode_record(w, type) : avro_encode_items(w, type);
  w->depth--;
  return is_right;
}

static void avro_open_writer(AvroWriter *w, const char *start, const char *end) {
  json_open(&w->json, start, end, 10000, false, true);
  w->json.special = true;
  w->problem[0] = 0;
  w->path_start = 200;
  w->depth = 0;
}

static Text *avro_refusal(const AvroWriter *w) {
  AvroReader r = {.path_start = w->path_start};
  memcpy(r.problem, w->problem, sizeof r.problem);
  memcpy(r.path, w->path, sizeof r.path);
  return avro_reason(&r);
}
