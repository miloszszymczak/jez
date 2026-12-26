// The package 'jez.sql': databases other than PostgreSQL. Their values become rows as in 'rows.c', and queries that
// the compiler has written for PostgreSQL become those of the other database.

enum { DIALECT_SQLITE = 1, DIALECT_MYSQL = 2 };
static const int64_t DAY_MICROS = 86400000000, EPOCH_MICROS = (int64_t)DAYS_TO_2000 * 86400000000;

int32_t sql_type_for(int32_t kind, bool is_array) {
  int32_t type = PG_TEXT;
  switch (kind) {
    case 'w': type = PG_INT8; break;
    case 'r': case 'f': type = PG_FLOAT8; break;
    case 'b': type = PG_BOOL; break;
    case 'y': type = PG_BYTEA; break;
    case 'x': type = PG_NUMERIC; break;
    case 'd': type = PG_DATE; break;
    case 't': type = PG_TIME; break;
    case 'u': type = PG_TIMESTAMP; break;
    case 'z': type = PG_INSTANT; break;
    case 'p': type = PG_INTERVAL; break;
    case 'j': type = PG_JSON; break;
  }
  if (is_array) for (int i = 0; i < PG_TYPE_COUNT; i++) if (pg_types[i].type == type) return pg_types[i].array;
  return type;
}
int32_t jez_sql_type_for(int32_t kind, bool is_array) { return sql_type_for(kind, is_array); }

// Dates and times as text

typedef struct { const char *at, *end; } Letters;

static bool letter(Letters *t, char c) {
  if (t->at == t->end || *t->at != c) return false;
  t->at++;
  return true;
}

// A number with exactly this many digits, or -1.
static int32_t fixed_digits(Letters *t, int count) {
  if (t->end - t->at < count) return -1;
  int32_t value = 0;
  for (int i = 0; i < count; i++) {
    if (!json_digit(t->at[i])) return -1;
    value = value * 10 + (t->at[i] - '0');
  }
  t->at += count;
  return value;
}

// Microseconds behind a point, if there is one. Further digits are left out.
static int64_t fraction_of(Letters *t) {
  if (!letter(t, '.')) return 0;
  int64_t value = 0;
  int count = 0;
  for (; t->at < t->end && json_digit(*t->at); t->at++) if (count < 6) { value = value * 10 + (*t->at - '0'); count++; }
  while (count++ < 6) value *= 10;
  return value;
}

// Days since 1970, by the calendar that also counts before 1582.
static int64_t days_from(int64_t year, int32_t month, int32_t day) {
  year -= month <= 2;
  int64_t era = (year >= 0 ? year : year - 399) / 400, of_era = year - era * 400;
  int64_t of_year = (153 * (month + (month > 2 ? -3 : 9)) + 2) / 5 + day - 1;
  return era * 146097 + of_era * 365 + of_era / 4 - of_era / 100 + of_year - 719468;
}

static bool date_of(Letters *t, int64_t *days) {
  int32_t year = fixed_digits(t, 4);
  if (year < 0 || !letter(t, '-')) return false;
  int32_t month = fixed_digits(t, 2);
  if (month < 1 || month > 12 || !letter(t, '-')) return false;
  int32_t day = fixed_digits(t, 2);
  bool is_leap = (year % 4 == 0 && year % 100 != 0) || year % 400 == 0;
  static const int8_t sizes[] = {31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31};
  if (day < 1 || day > sizes[month - 1] + (month == 2 && is_leap)) return false;
  *days = days_from(year, month, day);
  return true;
}

static bool time_of(Letters *t, int64_t *micros) {
  int32_t hour = fixed_digits(t, 2);
  if (hour < 0 || hour > 23 || !letter(t, ':')) return false;
  int32_t minute = fixed_digits(t, 2), second = 0;
  if (minute < 0 || minute > 59) return false;
  if (letter(t, ':')) {
    second = fixed_digits(t, 2);
    if (second < 0 || second > 59) return false;
  }
  *micros = (hour * 3600 + minute * 60 + second) * INT64_C(1000000) + fraction_of(t);
  return true;
}

// '2026-01-02 03:04:05.6', also with a 'T' or without the time. An Instant can have a 'Z' or a distance to it.
static bool moment_of(Letters *t, bool has_zone, int64_t *micros) {
  int64_t days, time = 0;
  if (!date_of(t, &days)) return false;
  if ((letter(t, ' ') || letter(t, 'T')) && !time_of(t, &time)) return false;
  *micros = days * DAY_MICROS + time;
  if (has_zone && t->at < t->end && !letter(t, 'Z')) {
    bool is_less = letter(t, '-');
    if (!is_less && !letter(t, '+')) return false;
    int32_t hours = fixed_digits(t, 2);
    letter(t, ':');
    int32_t minutes = t->at < t->end ? fixed_digits(t, 2) : 0;
    if (hours < 0 || hours > 23 || minutes < 0 || minutes > 59) return false;
    int64_t distance = (hours * 60 + minutes) * INT64_C(60000000);
    *micros += is_less ? distance : -distance;
  }
  return t->at == t->end;
}

typedef struct { int64_t months, days, micros; } Span;

// 'P1Y2M3DT4H5M6.7S', in which each number can have a sign, or '-12:30:05.5'.
static bool span_of(Letters *t, Span *span) {
  *span = (Span){0};
  bool is_less = letter(t, '-');
  if (!letter(t, 'P')) {
    int64_t hours = 0, micros;
    const char *start = t->at;
    for (; t->at < t->end && json_digit(*t->at); t->at++) if (hours < 100000000) hours = hours * 10 + (*t->at - '0');
    if (t->at == start || !letter(t, ':')) return false;
    int32_t minutes = fixed_digits(t, 2);
    if (minutes < 0 || minutes > 59 || !letter(t, ':')) return false;
    int32_t seconds = fixed_digits(t, 2);
    if (seconds < 0 || seconds > 59) return false;
    micros = (hours * 3600 + minutes * 60 + seconds) * 1000000 + fraction_of(t);
    span->micros = is_less ? -micros : micros;
    return t->at == t->end;
  }
  bool is_time = false, has_any = false;
  while (t->at < t->end) {
    if (!is_time && letter(t, 'T')) is_time = true;
    bool is_negative = letter(t, '-') != is_less;
    const char *start = t->at;
    int64_t value = 0;
    for (; t->at < t->end && json_digit(*t->at); t->at++) {
      if (value > INT64_C(100000000000)) return false;
      value = value * 10 + (*t->at - '0');
    }
    if (t->at == start) return false;
    bool has_point = t->at < t->end && *t->at == '.';
    int64_t fraction = fraction_of(t);
    if (t->at == t->end) return false;
    char unit = *t->at++;
    if (has_point && !(is_time && unit == 'S')) return false;
    int64_t sign = is_negative ? -1 : 1;
    if (is_time && unit == 'H') span->micros += sign * value * 3600000000;
    else if (is_time && unit == 'M') span->micros += sign * value * 60000000;
    else if (is_time && unit == 'S') span->micros += sign * (value * 1000000 + fraction);
    else if (!is_time && unit == 'Y') span->months += sign * value * 12;
    else if (!is_time && unit == 'M') span->months += sign * value;
    else if (!is_time && unit == 'W') span->days += sign * value * 7;
    else if (!is_time && unit == 'D') span->days += sign * value;
    else return false;
    has_any = true;
  }
  return has_any && llabs(span->months) < INT32_MAX && llabs(span->days) < INT32_MAX;
}

// Values

// The number that `exact_read` or `exact_give` has left, in the form of 'rows.c'.
static void put_numeric(void) {
  ExactResult found = exact_result;
  bool is_negative = found.high < 0;
  Exact size = exact_size(found.high, found.low);
  // Groups of 4 digits: those behind the point start right after it.
  int32_t behind = (found.scale + 3) / 4, count = 0;
  uint16_t groups[24];
  Exact power = exact_power(found.scale), whole = size / power, rest = size % power;
  uint16_t before[12];
  int32_t before_count = 0;
  for (; whole > 0; whole /= 10000) before[before_count++] = (uint16_t)(whole % 10000);
  for (int32_t i = before_count - 1; i >= 0; i--) groups[count++] = before[i];
  int32_t left = found.scale;
  for (int32_t i = 0; i < behind; i++) {
    int32_t kept = left < 4 ? left : 4;
    left -= kept;
    Exact shift = exact_power(left);
    uint32_t digits = (uint32_t)(rest / shift);
    rest %= shift;
    for (int32_t k = kept; k < 4; k++) digits *= 10;
    groups[count++] = (uint16_t)digits;
  }
  pg_put32(8 + 2 * count);
  pg_put16(count);
  pg_put16(before_count - 1);
  pg_put16(is_negative ? 0x4000 : 0);
  pg_put16(found.scale);
  for (int32_t i = 0; i < count; i++) pg_put16(groups[i]);
}

static bool is_word(const SqlCell *cell, const char *word) { return (size_t)cell->size == strlen(word) && strncasecmp(cell->bytes, word, (size_t)cell->size) == 0; }

static bool put_whole_from(const SqlCell *cell) {
  int64_t value = cell->whole;
  if (cell->form == CELL_UNSIGNED && value < 0) return false;
  if (cell->form == CELL_REAL) {
    if (!(cell->real >= -0x1p63 && cell->real < 0x1p63) || cell->real != floor(cell->real)) return false;
    value = (int64_t)cell->real;
  } else if (cell->form == CELL_TEXT) {
    if (exact_read(cell->bytes, cell->size) != 0) return false;
    bool is_negative = exact_result.high < 0;
    Exact size = exact_size(exact_result.high, exact_result.low), power = exact_power(exact_result.scale);
    if (size % power != 0 || (size /= power) > (Exact)INT64_MAX + is_negative) return false;
    value = is_negative ? (int64_t)-(uint64_t)size : (int64_t)size;
  } else if (cell->form == CELL_BYTES) {
    // MySQL's 'bit'
    if (cell->size > 8 || (cell->size == 8 && cell->bytes[0] < 0)) return false;
    value = 0;
    for (int32_t i = 0; i < cell->size; i++) value = value << 8 | (unsigned char)cell->bytes[i];
  } else if (cell->form > CELL_UNSIGNED) return false;
  pg_put32(8);
  pg_put64(value);
  return true;
}

static bool put_real_from(const SqlCell *cell) {
  double value = cell->real;
  if (cell->form == CELL_WHOLE) value = (double)cell->whole;
  else if (cell->form == CELL_UNSIGNED) value = (double)(uint64_t)cell->whole;
  else if (cell->form == CELL_TEXT) {
    char text[400], *end;
    if (cell->size == 0 || cell->size >= (int32_t)sizeof text || json_space_byte(cell->bytes[0])) return false;
    memcpy(text, cell->bytes, (size_t)cell->size);
    text[cell->size] = 0;
    value = strtod(text, &end);
    if (end != text + cell->size) return false;
  } else if (cell->form != CELL_REAL) return false;
  uint64_t bits;
  memcpy(&bits, &value, 8);
  pg_put32(8);
  pg_put64((int64_t)bits);
  return true;
}

static bool put_exact_from(const SqlCell *cell) {
  char text[40];
  const char *bytes = text;
  int64_t length;
  if (cell->form == CELL_TEXT) {
    bytes = cell->bytes;
    length = cell->size;
  } else if (cell->form == CELL_WHOLE) length = snprintf(text, sizeof text, "%lld", (long long)cell->whole);
  else if (cell->form == CELL_UNSIGNED) length = snprintf(text, sizeof text, "%llu", (unsigned long long)cell->whole);
  else if (cell->form == CELL_REAL) {
    // The shortest text that stands for the same number
    int digits = 15;
    do length = snprintf(text, sizeof text, "%.*g", digits, cell->real);
    while (digits++ < 17 && strtod(text, NULL) != cell->real);
  } else return false;
  if (exact_read(bytes, length) != 0) return false;
  put_numeric();
  return true;
}

static bool put_flag_from(const SqlCell *cell) {
  bool value;
  if (cell->form == CELL_WHOLE || cell->form == CELL_UNSIGNED) {
    if (cell->whole != 0 && cell->whole != 1) return false;
    value = cell->whole != 0;
  } else if (cell->form == CELL_BYTES && cell->size == 1 && (cell->bytes[0] & ~1) == 0) value = cell->bytes[0] != 0;
  else if (cell->form == CELL_TEXT && (is_word(cell, "true") || is_word(cell, "false"))) value = cell->size == 4;
  else return false;
  pg_put32(1);
  put_char(value ? 1 : 0);
  return true;
}

static bool put_bytes_from(const char *bytes, int32_t size) {
  pg_put32(size);
  put(bytes, (size_t)size);
  return true;
}

static bool put_time_from(const SqlCell *cell, int32_t kind) {
  Letters t = {cell->bytes, cell->bytes + cell->size};
  int64_t value = cell->whole;
  if (kind == 'd') {
    if (cell->form == CELL_TEXT) {
      if (!date_of(&t, &value) || t.at != t.end) return false;
    } else if (cell->form == CELL_MOMENT && value % DAY_MICROS == 0) value /= DAY_MICROS;
    else return false;
    pg_put32(4);
    pg_put32((int32_t)(value - DAYS_TO_2000));
    return true;
  }
  if (kind == 't') {
    if (cell->form == CELL_TEXT) {
      if (!time_of(&t, &value) || t.at != t.end) return false;
    } else if (cell->form != CELL_LENGTH || value < 0 || value >= DAY_MICROS) return false;
  } else {
    if (cell->form == CELL_TEXT) {
      if (!moment_of(&t, kind == 'z', &value)) return false;
    } else if (cell->form == CELL_WHOLE && kind == 'z') {
      // Seconds since 1970, as programs often keep them in SQLite
      if (llabs(value) > INT64_C(253402300799)) return false;
      value *= 1000000;
    } else if (cell->form != CELL_MOMENT) return false;
    value -= EPOCH_MICROS;
  }
  pg_put32(8);
  pg_put64(value);
  return true;
}

static bool put_span_from(const SqlCell *cell) {
  Span span = {.micros = cell->whole};
  Letters t = {cell->bytes, cell->bytes + cell->size};
  if (cell->form == CELL_TEXT ? !span_of(&t, &span) : cell->form != CELL_LENGTH) return false;
  pg_put32(16);
  pg_put64(span.micros);
  pg_put32((int32_t)span.days);
  pg_put32((int32_t)span.months);
  return true;
}

static bool put_one(const SqlCell *cell, int32_t kind) {
  if (cell->form == CELL_NULL) {
    pg_put32(-1);
    return true;
  }
  switch (kind) {
    case 'w': return put_whole_from(cell);
    case 'r': case 'f': return put_real_from(cell);
    case 'x': return put_exact_from(cell);
    case 'b': return put_flag_from(cell);
    case 'd': case 't': case 'u': case 'z': return put_time_from(cell, kind);
    case 'p': return put_span_from(cell);
    case 'y': return (cell->form == CELL_BYTES || cell->form == CELL_TEXT) && put_bytes_from(cell->bytes, cell->size);
    case 'j':
      // A column with JSON can have a number by itself.
      if (cell->form == CELL_WHOLE || cell->form == CELL_REAL) {
        char text[40];
        int length = cell->form == CELL_WHOLE ? snprintf(text, sizeof text, "%lld", (long long)cell->whole) : snprintf(text, sizeof text, "%.17g", cell->real);
        return put_bytes_from(text, length);
      }
  }
  return cell->form == CELL_TEXT && put_bytes_from(cell->bytes, cell->size);
}

// Bytes in a list are digits to the base 16.
static bool put_hex_from(const JsonText *text) {
  if (text->length % 2 != 0) return false;
  for (int32_t i = 0; i < text->length; i++) if (hex_digit(text->bytes[i]) < 0) return false;
  pg_put32(text->length / 2);
  for (int32_t i = 0; i < text->length; i += 2) put_char((char)(hex_digit(text->bytes[i]) << 4 | hex_digit(text->bytes[i + 1])));
  return true;
}

// A list in JSON as an array
static bool put_list(const SqlCell *cell, int32_t kind) {
  if (cell->form != CELL_TEXT) return false;
  JsonReader r;
  json_open(&r, cell->bytes, cell->bytes + cell->size, 1, true, false);
  r.at = json_spaces(r.at, r.end);
  if (!json_begin(&r, '[')) return false;
  size_t place = pg_place();
  int32_t count = 0;
  bool is_right = true;
  pg_put32(0);
  pg_put32(1);
  pg_put32(0);
  pg_put32(sql_type_for(kind, false));
  pg_put32(0);
  pg_put32(1);
  while (is_right && json_next(&r, ']')) {
    char c = (char)json_byte(&r);
    SqlCell one = {.form = CELL_NULL};
    JsonText text = {0};
    count++;
    if (c == '"') {
      if (!json_read_text(&r, &text, JSON_TEXT)) break;
      one = (SqlCell){.form = CELL_TEXT, .bytes = text.bytes, .size = text.length};
      is_right = kind == 'y' ? put_hex_from(&text) : kind != 'w' && kind != 'r' && kind != 'f' && put_one(&one, kind);
      free(text.allocated);
      continue;
    }
    if (c == 'n') json_literal(&r, "null", 4, JSON_NULL);
    else if (c == 't' || c == 'f') {
      one = (SqlCell){.form = CELL_WHOLE, .whole = c == 't'};
      is_right = kind == 'b' && (c == 't' ? json_literal(&r, "true", 4, JSON_TRUE) : json_literal(&r, "false", 5, JSON_FALSE));
    } else {
      JsonNumber number;
      const char *start = r.at;
      if (!json_read_number(&r, &number)) break;
      one = (SqlCell){.form = CELL_TEXT, .bytes = start, .size = (int32_t)(r.at - start)};
      is_right = kind == 'w' || kind == 'r' || kind == 'f' || kind == 'x';
    }
    is_right = is_right && put_one(&one, kind);
  }
  r.at = json_spaces(r.at, r.end);
  if (!is_right || r.problem != JSON_OK || r.at != r.end) return false;
  pg_fill32(place, (int32_t)(pg_place() - place - 4));
  if (count > 0) pg_fill32(place + 16, count);
  else {
    // Without elements, there are no dimensions.
    pg_fill32(place, 12);
    pg_fill32(place + 4, 0);
    own->captured_length = own->captured_start + place + 16;
  }
  return true;
}

bool sql_put_cell(const SqlCell *cell, int32_t kind, bool is_array) {
  size_t length = own->captured_length;
  if (is_array && cell->form != CELL_NULL ? put_list(cell, kind) : put_one(cell, kind)) return true;
  own->captured_length = length;
  pg_put32(-1);
  return false;
}

void sql_show_cell(const SqlCell *cell) {
  if (cell->form == CELL_WHOLE || cell->form == CELL_UNSIGNED || cell->form == CELL_REAL) {
    put_text("the number ");
    if (cell->form == CELL_REAL) jez_write_float64(cell->real);
    else if (cell->form == CELL_WHOLE || cell->whole >= 0) jez_write_int64(cell->whole);
    else {
      char text[24];
      snprintf(text, sizeof text, "%llu", (unsigned long long)cell->whole);
      put_text(text);
    }
  } else if (cell->form == CELL_TEXT) {
    int32_t size = cell->size < 40 ? cell->size : 40;
    while (size < cell->size && size > 0 && (cell->bytes[size] & 0xc0) == 0x80) size--;
    put_text("the text \"");
    if (is_utf8((const unsigned char *)cell->bytes, size)) put(cell->bytes, (size_t)size);
    put_text(size < cell->size ? "...\"" : "\"");
  } else put_text(cell->form == CELL_MOMENT ? "a date with a time" : cell->form == CELL_LENGTH ? "a length of time" : cell->form == CELL_NULL ? "null" : "bytes");
}

void jez_sql_put_quoted(const Text *text) { json_put_quoted(text->bytes, text->bytes + text->length); }

// Moments get the form 'YYYY-MM-DD HH:MM:SS.f' in UTC, whose order as a text is the order in time. Lengths of time are
// '5 seconds 3 microseconds' or '14 months 3 days' for PostgreSQL, and as in ISO 8601 here.
Text *jez_sql_plain(int32_t kind, const Text *text) {
  jez_begin_text();
  const char *at = text->bytes, *end = at + text->length;
  if (kind == 'p') {
    long long first = strtoll(at, NULL, 10);
    const char *second = memchr(at, ' ', (size_t)(end - at));
    second = second ? memchr(second + 1, ' ', (size_t)(end - second - 1)) : NULL;
    long long other = second ? strtoll(second, NULL, 10) : 0;
    char shown[80];
    const char *unit = memchr(at, ' ', (size_t)(end - at));
    if (unit != NULL && unit[1] == 'm') snprintf(shown, sizeof shown, "P%lldM%lldD", first, other);
    else {
      bool is_less = first < 0 && other > 0;
      if (is_less) {
        first++;
        other = 1000000 - other;
      }
      if (other == 0) snprintf(shown, sizeof shown, "PT%lldS", first);
      else snprintf(shown, sizeof shown, "PT%s%lld.%06lldS", first < 0 || is_less ? "-" : "", llabs(first), llabs(other));
    }
    put_text(shown);
  } else if (kind == 'u' || kind == 'z') {
    const char *point = memchr(at, '.', (size_t)(end - at));
    if (end > at && end[-1] == 'Z') end--;
    const char *last = end;
    if (point != NULL) {
      if (last - point > 7) last = point + 7;
      while (last[-1] == '0') last--;
      if (last == point + 1) last = point;
    }
    for (; at < last; at++) put_char(*at == 'T' ? ' ' : *at);
    // The seconds are always there, so that texts can be compared.
    if (last - text->bytes == 16) put_text(":00");
  } else put(at, (size_t)text->length);
  return jez_end_text();
}

// Whether a value between these texts is in parentheses behind 'in'.
bool jez_sql_is_list(const Text *before, const Text *after) {
  const char *start = before->bytes, *at = start + before->length;
  while (at > start && json_space_byte(at[-1])) at--;
  if (at == start || *--at != '(') return false;
  while (at > start && json_space_byte(at[-1])) at--;
  if (at - start < 3 || strncasecmp(at - 2, "in", 2) != 0 || !json_space_byte(at[-3])) return false;
  const char *next = json_spaces(after->bytes, after->bytes + after->length);
  return next < after->bytes + after->length && *next == ')';
}

// Queries from code

typedef struct {
  ByteBuffer out;
  const char *at, *end;
  int32_t dialect;
} Translation;

static void add(Translation *t, const char *text) { byte_add(&t->out, text, strlen(text)); }

static void insert(Translation *t, size_t place, const char *text) {
  size_t length = strlen(text), moved = t->out.length - place;
  byte_room(&t->out, length);
  memmove(t->out.bytes + place + length, t->out.bytes + place, moved);
  memcpy(t->out.bytes + place, text, length);
  t->out.length += length;
}

static bool comes(const Translation *t, const char *text) {
  size_t length = strlen(text);
  return (size_t)(t->end - t->at) >= length && memcmp(t->at, text, length) == 0;
}

static bool is_letter(char c) { return (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || json_digit(c) || c == '_'; }

// A text or a name in quotes, in which two of them stand for one.
static void copy_quoted(Translation *t) {
  char quote = *t->at;
  const char *start = t->at++;
  while (t->at < t->end) {
    if (*t->at == '\\' && quote == '\'' && t->dialect == DIALECT_MYSQL) {
      // Such a character has a meaning in the texts of MySQL.
      byte_add(&t->out, start, (size_t)(t->at + 1 - start));
      start = t->at;
    }
    if (*t->at++ != quote) continue;
    if (t->at == t->end || *t->at != quote) break;
    t->at++;
  }
  byte_add(&t->out, start, (size_t)(t->at - start));
}

// Changes what is in `out` from `start` on into the type that is next, behind '::'.
static void cast_to_next(Translation *t, size_t start) {
  t->at += 2;
  const char *name = t->at;
  while (t->at < t->end && is_letter(*t->at)) t->at++;
  size_t size = (size_t)(t->at - name);
  if (comes(t, "[]")) {
    t->at += 2;
    return;
  }
  static const struct { const char *name, *sqlite, *mysql; } types[] = {
      {"int8", "integer", "signed"}, {"int4", "integer", "signed"}, {"int2", "integer", "signed"}, {"bool", "integer", "signed"}, {"float8", "real", "double"}, {"float4", "real", "double"},
      {"numeric", "numeric", "decimal(65, 30)"}, {"text", "text", "char"}, {"bytea", "blob", "binary"}, {"date", "", "date"}, {"time", "text", "time(6)"}, {"timestamp", "text", "datetime(6)"}, {"timestamptz", "text", "datetime(6)"}};
  for (size_t i = 0; i < sizeof types / sizeof *types; i++) {
    if (strlen(types[i].name) != size || memcmp(types[i].name, name, size) != 0) continue;
    const char *type = t->dialect == DIALECT_SQLITE ? types[i].sqlite : types[i].mysql;
    // MySQL gets a Decimal with its own number of digits.
    if (t->dialect == DIALECT_MYSQL && type[0] == 'd' && type[1] == 'e' && t->out.length == start + 1 && t->out.bytes[start] == 1) return;
    insert(t, start, *type ? "cast(" : "date(");
    if (*type) {
      add(t, " as ");
      add(t, type);
    }
    add(t, ")");
    return;
  }
}

static void translate(Translation *t);

// The arguments of a function, with both parentheses.
static void translate_arguments(Translation *t) {
  add(t, "(");
  t->at++;
  translate(t);
  if (t->at < t->end) t->at++;
  add(t, ")");
}

static void translate_function(Translation *t, const char *name, size_t size, size_t start) {
  bool is_mysql = t->dialect == DIALECT_MYSQL;
#define IS(word) (size == strlen(word) && memcmp(name, word, size) == 0)
  if (IS("starts_with")) {
    add(t, "(instr");
    translate_arguments(t);
    add(t, " = 1)");
  } else if (IS("extract") && !is_mysql) {
    // extract(year from x)
    t->at++;
    char unit = comes(t, "mi") ? 'M' : comes(t, "mo") ? 'm' : comes(t, "y") ? 'Y' : comes(t, "d") ? 'd' : 'H';
    while (!comes(t, " from ")) t->at++;
    t->at += 6;
    char text[] = "cast(strftime('%Y', ";
    text[16] = unit;
    add(t, text);
    translate(t);
    t->at++;
    add(t, ") as integer)");
  } else if (IS("trunc") && is_mysql) {
    add(t, "truncate");
    translate_arguments(t);
    t->out.length--;
    add(t, ", 0)");
  } else {
    if (IS("strpos")) add(t, "instr");
    else if (IS("cardinality")) add(t, is_mysql ? "json_length" : "json_array_length");
    else if (IS("length") && is_mysql) add(t, "char_length");
    else if (IS("right") && !is_mysql) add(t, "jez_right");
    else byte_add(&t->out, name, size);
    translate_arguments(t);
  }
  (void)start;
#undef IS
}

// Goes on until the ')' that belongs to a '(' before, or until the end. A unit is a value, a column, a call or something
// in parentheses. Operators only have units around them, because the compiler writes parentheses around all else.
static void translate(Translation *t) {
  bool is_mysql = t->dialect == DIALECT_MYSQL, has_limit = false;
  size_t start = t->out.length, first = 0;
  const char *behind = NULL;  // what comes after the next unit, which then forms one together with that from `first` on
  while (t->at < t->end && *t->at != ')') {
    char c = *t->at;
    size_t here = t->out.length;
    if (c == '(') {
      start = here;
      translate_arguments(t);
    } else if (c == '\'' || c == 1 || json_digit(c)) {
      start = here;
      if (c == '\'') copy_quoted(t);
      else do byte_add(&t->out, t->at++, 1); while (c != 1 && t->at < t->end && (is_letter(*t->at) || *t->at == '.'));
    } else if (c == '"' || is_letter(c)) {
      start = here;
      const char *name = t->at;
      while (t->at < t->end && is_letter(*t->at)) t->at++;
      size_t size = (size_t)(t->at - name);
#define IS(word) (size == strlen(word) && memcmp(name, word, size) == 0)
      if (size > 0 && t->at < t->end && *t->at == '(') translate_function(t, name, size, start);
      else if (IS("is") && (comes(t, " distinct from ") || comes(t, " not distinct from "))) {
        bool is_same = comes(t, " not");
        t->at += is_same ? 19 : 15;
        // The unit before is still the last one, behind the space.
        start = first;
        if (!is_mysql) {
          add(t, is_same ? "is " : "is not ");
          continue;
        }
        if (!is_same) {
          insert(t, start, "(not ");
          behind = ")";
        }
        add(t, "<=> ");
        continue;
      } else if (IS("offset") && !has_limit) {
        add(t, is_mysql ? "limit 18446744073709551615 offset" : "limit -1 offset");
        continue;
      } else {
        if (IS("limit")) has_limit = true;
        byte_add(&t->out, name, size);
        bool is_column = size == 0 || (t->at < t->end && *t->at == '.');
        while (t->at < t->end && (*t->at == '"' || *t->at == '.')) {
          if (*t->at == '"') copy_quoted(t);
          else {
            byte_add(&t->out, t->at++, 1);
            while (t->at < t->end && is_letter(*t->at)) byte_add(&t->out, t->at++, 1);
          }
        }
        if (!is_column && !IS("true") && !IS("false") && !IS("null")) continue;
      }
#undef IS
    } else if (comes(t, "= any(")) {
      start = first;
      t->at += 6;
      const char *argument = t->at;
      if (*argument == 1 && argument + 1 < t->end && argument[1] == ')') {
        // The driver writes the elements out.
        add(t, "in (\1)");
        t->at += 2;
      } else if (is_mysql) {
        // The column is the first argument there. No value of the query is in it.
        Translation inner = {.at = t->at, .end = t->end, .dialect = t->dialect};
        translate(&inner);
        byte_add(&inner.out, "", 1);
        t->at = inner.at + 1;
        while (t->out.length > start && t->out.bytes[t->out.length - 1] == ' ') t->out.length--;
        insert(t, start, ", json_array(");
        insert(t, start, (const char *)inner.out.bytes);
        insert(t, start, "json_contains(");
        add(t, "))");
        free(inner.out.bytes);
      } else {
        add(t, "in (select value from json_each(");
        translate(t);
        t->at++;
        add(t, "))");
      }
      continue;
    } else if (c == '#' && !is_mysql) {
      start = first;
      insert(t, start, "jez_xor(");
      t->at++;
      add(t, ",");
      behind = ")";
      continue;
    } else if (c == '#') {
      t->at++;
      add(t, "^");
      continue;
    } else if (c == '/' && comes(t, "/  ")) {
      t->at += 3;
      add(t, is_mysql ? "div " : "/ ");
      continue;
    } else {
      byte_add(&t->out, t->at++, 1);
      continue;
    }
    // A unit has ended.
    while (comes(t, "::")) cast_to_next(t, start);
    if (behind != NULL) {
      add(t, behind);
      behind = NULL;
    } else first = start;
  }
}

Text *jez_sql_translated(const Text *text, int32_t dialect) {
  Translation t = {.at = text->bytes, .end = text->bytes + text->length, .dialect = dialect};
  // The table of these has a name of its own, 't1'.
  bool is_update = comes(&t, "update "), is_delete = comes(&t, "delete from ");
  if (is_update || is_delete) {
    add(&t, is_delete && dialect == DIALECT_MYSQL ? "delete t1 from " : is_delete ? "delete from " : "update ");
    t.at += is_update ? 7 : 12;
    while (t.at < t.end && *t.at != ' ') {
      if (*t.at == '"') copy_quoted(&t);
      else byte_add(&t.out, t.at++, 1);
    }
    add(&t, " as");
  }
  translate(&t);
  Text *result = text_of((const char *)t.out.bytes, (int64_t)t.out.length);
  free(t.out.bytes);
  return result;
}
