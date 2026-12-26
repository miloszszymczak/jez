// From Avro's binary form to JSON, which the reader of `jez.json` makes values from.
//
// What was written with one schema is often read with another. For each such pair, `avro_plan` works out once
// what to do with each part. A plan without a schema to read with takes everything as it is, for a `Json`.

typedef struct AvroPlan AvroPlan;

typedef struct {
  AvroPlan *plan;    // NULL to skip the field
  const char *key;   // with its quotes and a colon
  int32_t key_length;
} AvroStep;

struct AvroPlan {
  const AvroType *writer, *reader;
  AvroKind as;       // a text or bytes, where both schemas have different ones, or a decimal number
  AvroLogical logical;
  AvroStep *steps;   // for each field or each type of a union
  const char *start; // of an object, with the tag if there is one
  char *problem;     // for a type that can't be read
  bool is_list;
  bool is_empty;     // whether a value can take 0 bytes
};

typedef struct {
  AvroSchema *memory;  // only for `avro_new` and the problem
  const AvroSchema *writer, *reader;
  AvroPlan *root, **all;
  int32_t count, capacity;
  bool is_kept;
} AvroPlans;

static const char *avro_show_type(const AvroType *type) {
  static const char *const others[] = {[AVRO_DECIMAL] = "decimal", [AVRO_BIG_DECIMAL] = "decimal", [AVRO_UUID] = "uuid", [AVRO_DURATION] = "duration", [AVRO_DATE] = "date", [AVRO_TIME_MILLIS] = "time", [AVRO_TIME_MICROS] = "time", [AVRO_INSTANT_MILLIS] = "timestamp", [AVRO_INSTANT_MICROS] = "timestamp", [AVRO_INSTANT_NANOS] = "timestamp", [AVRO_LOCAL_MILLIS] = "local timestamp", [AVRO_LOCAL_MICROS] = "local timestamp", [AVRO_LOCAL_NANOS] = "local timestamp"};
  return type->logical != AVRO_PLAIN ? others[type->logical] : avro_kinds[type->kind];
}

static char *avro_copy(AvroSchema *memory, const char *text) {
  size_t length = strlen(text) + 1;
  return memcpy(avro_new(memory, length), text, length);
}

typedef enum { AVRO_NO_TIME, AVRO_DAY, AVRO_CLOCK, AVRO_INSTANT, AVRO_LOCAL } AvroTime;

static AvroTime avro_time_of(AvroLogical logical) {
  if (logical < AVRO_DATE) return AVRO_NO_TIME;
  return logical == AVRO_DATE ? AVRO_DAY : logical <= AVRO_TIME_MICROS ? AVRO_CLOCK : logical <= AVRO_INSTANT_NANOS ? AVRO_INSTANT : AVRO_LOCAL;
}

static bool avro_is_exact(const AvroType *type) { return type->logical == AVRO_DECIMAL || type->logical == AVRO_BIG_DECIMAL; }

// Whether a record or another type with a name is the one that the reader means.
static bool avro_same_name(const AvroType *writer, const AvroType *reader) {
  AvroName name = avro_short(writer->name);
  if (avro_same(name, avro_short(reader->name))) return true;
  for (int32_t i = 0; i < reader->alias_count; i++)
    if (avro_same(name, avro_short(reader->aliases[i])) || avro_same(writer->name, reader->aliases[i])) return true;
  return false;
}

// Whether values of a type can be read as another one, looking only at the types themselves.
static bool avro_fits(const AvroType *w, const AvroType *r) {
  if (avro_time_of(r->logical) != AVRO_NO_TIME) {
    // A number without a logical type is taken for what the reader expects.
    bool is_number = w->logical == AVRO_PLAIN && (w->kind == r->kind || (w->kind == AVRO_INT && r->kind == AVRO_LONG));
    return is_number || avro_time_of(w->logical) == avro_time_of(r->logical);
  }
  if (avro_is_exact(r)) return avro_is_exact(w) || ((w->kind == AVRO_INT || w->kind == AVRO_LONG) && w->logical == AVRO_PLAIN);
  if (r->logical == AVRO_UUID || (w->logical == AVRO_UUID && r->kind == AVRO_STRING)) return w->logical == AVRO_UUID || w->kind == AVRO_STRING;
  if (r->kind == AVRO_STRING && avro_is_exact(w)) return false;
  switch (r->kind) {
    case AVRO_LONG: return w->kind == AVRO_INT || w->kind == AVRO_LONG;
    case AVRO_FLOAT: return w->kind == AVRO_INT || w->kind == AVRO_LONG || w->kind == AVRO_FLOAT;
    case AVRO_DOUBLE: return w->kind >= AVRO_INT && w->kind <= AVRO_DOUBLE;
    case AVRO_STRING: case AVRO_BYTES: return w->kind == AVRO_STRING || w->kind == AVRO_BYTES || (r->kind == AVRO_BYTES && w->kind == AVRO_FIXED);
    case AVRO_FIXED: return w->kind == AVRO_FIXED && w->count == r->count;
    default: return w->kind == r->kind;
  }
}

// The type of a union that a reader takes, by the rules of the specification: the first one that is the same, or
// else the first one that fits.
static const AvroType *avro_choose(const AvroType *w, const AvroType *r) {
  if (r->kind != AVRO_UNION) return r;
  bool has_name = w->name.length > 0;
  for (int32_t i = 0; i < r->count; i++)
    if (r->types[i]->kind == w->kind && avro_fits(w, r->types[i]) && (!has_name || avro_same_name(w, r->types[i]))) return r->types[i];
  // The name of a record doesn't matter if there is only one.
  const AvroType *only = NULL;
  for (int32_t i = 0; i < r->count; i++) {
    if (!avro_fits(w, r->types[i])) continue;
    if (w->kind != AVRO_RECORD) return r->types[i];
    if (only != NULL || r->types[i]->tag.length > 0) return NULL;
    only = r->types[i];
  }
  return only;
}

// JSON such as '"name":' or '{"type":"Circle"', in the memory of the plan.
static const char *avro_json(AvroSchema *memory, const char *start, AvroName one, const char *middle, AvroName two, const char *last, int32_t *length) {
  jez_begin_text();
  put_text(start);
  if (one.bytes != NULL) json_put_quoted(one.bytes, one.bytes + one.length);
  put_text(middle);
  if (two.bytes != NULL) json_put_quoted(two.bytes, two.bytes + two.length);
  put_text(last);
  Text *text = jez_end_text();
  char *result = avro_new(memory, (size_t)text->length + 1);
  memcpy(result, text->bytes, (size_t)text->length);
  if (length != NULL) *length = text->length;
  json_drop_text(text);
  return result;
}

static AvroPlan *avro_plan(AvroPlans *p, const AvroType *w, const AvroType *r);

static char *avro_unfit(AvroPlans *p, const AvroType *w, const AvroType *r) {
  char text[300];
  if (r->kind == AVRO_UNION && r->count == 2 && r->types[0]->kind == AVRO_NULL) r = r->types[1];
  if (w->kind == AVRO_NULL) snprintf(text, sizeof text, "the value is null");
  else if (w->kind == AVRO_RECORD && r->kind == AVRO_UNION) snprintf(text, sizeof text, "there is no case for the record '%.*s'", AVRO_SHOW(w->name));
  else if (w->kind == AVRO_FIXED && r->kind == AVRO_FIXED) snprintf(text, sizeof text, "expected %d bytes, found %d", r->count, w->count);
  else {
    size_t length = (size_t)snprintf(text, sizeof text, "expected ");
    int32_t count = r->kind == AVRO_UNION ? r->count : 1;
    for (int32_t i = 0; i < count && length < 200; i++)
      length += (size_t)snprintf(text + length, sizeof text - length, "%s%s", i == 0 ? "" : i + 1 < count ? ", " : " or ", avro_show_type(r->kind == AVRO_UNION ? r->types[i] : r));
    snprintf(text + length, sizeof text - length, ", found %s", avro_show_type(w));
  }
  return avro_copy(p->memory, text);
}

static void avro_plan_fields(AvroPlans *p, AvroPlan *plan, const AvroType *w, const AvroType *r) {
  plan->steps = avro_new(p->memory, sizeof *plan->steps * (size_t)(w->count + 1));
  bool *is_found = avro_new(p->memory, (size_t)(r == NULL ? 1 : r->count + 1));
  for (int32_t i = 0; i < w->count; i++) {
    const AvroField *field = &w->fields[i], *target = field;
    if (r != NULL) {
      target = NULL;
      for (int32_t j = 0; j < r->count && target == NULL; j++)
        if (avro_same(field->name, r->fields[j].name)) target = &r->fields[j];
      // An alias counts only if no other field has the name itself.
      for (int32_t j = 0; j < r->count && target == NULL; j++) {
        bool has_own = false;
        for (int32_t k = 0; k < w->count; k++) has_own |= avro_same(w->fields[k].name, r->fields[j].name);
        for (int32_t k = 0; k < r->fields[j].alias_count && !has_own && !is_found[j]; k++)
          if (avro_same(field->name, r->fields[j].aliases[k])) target = &r->fields[j];
      }
      if (target != NULL) is_found[target - r->fields] = true;
    }
    AvroStep *step = &plan->steps[i];
    // What is skipped still has to be gone through.
    step->plan = avro_plan(p, field->type, target == NULL ? NULL : r == NULL ? NULL : target->type);
    if (target != NULL) step->key = avro_json(p->memory, "", target->name, ":", (AvroName){NULL, 0}, "", &step->key_length);
  }
}

static AvroPlan *avro_plan(AvroPlans *p, const AvroType *w, const AvroType *r) {
  if (r != NULL && w->kind != AVRO_UNION && r->kind == AVRO_UNION) {
    const AvroType *chosen = avro_choose(w, r);
    if (chosen == NULL) {
      AvroPlan *plan = avro_new(p->memory, sizeof *plan);
      plan->writer = w;
      plan->problem = avro_unfit(p, w, r);
      return plan;
    }
    r = chosen;
  }
  for (int32_t i = 0; i < p->count; i++)
    if (p->all[i]->writer == w && p->all[i]->reader == r) return p->all[i];
  AvroPlan *plan = avro_new(p->memory, sizeof *plan);
  plan->writer = w;
  plan->reader = r;
  if (w->name.length > 0 || w->kind == AVRO_UNION) {
    // Only these can have themselves inside.
    if (p->count == p->capacity) {
      p->capacity = p->capacity * 2 + 16;
      p->all = realloc(p->all, sizeof *p->all * (size_t)p->capacity);
      if (p->all == NULL) out_of_memory();
    }
    p->all[p->count++] = plan;
  }
  if (w->kind == AVRO_UNION) {
    plan->steps = avro_new(p->memory, sizeof *plan->steps * (size_t)(w->count + 1));
    for (int32_t i = 0; i < w->count; i++) plan->steps[i].plan = avro_plan(p, w->types[i], r);
    return plan;
  }
  if (r != NULL && !avro_fits(w, r)) {
    plan->problem = avro_unfit(p, w, r);
    return plan;
  }
  plan->logical = w->logical;
  plan->as = r == NULL ? w->kind : r->kind;
  if (r != NULL && w->logical == AVRO_PLAIN && avro_time_of(r->logical) != AVRO_NO_TIME) plan->logical = r->logical;
  // Without a logical type on the other side, only the number or the bytes count.
  if (r != NULL && r->logical == AVRO_PLAIN && w->logical != AVRO_PLAIN && !(w->logical == AVRO_UUID && r->kind == AVRO_STRING)) plan->logical = AVRO_PLAIN;
  switch (w->kind) {
    case AVRO_NULL: plan->is_empty = true; break;
    case AVRO_FIXED: plan->is_empty = w->count == 0; break;
    case AVRO_ARRAY: case AVRO_MAP:
      plan->steps = avro_new(p->memory, sizeof *plan->steps);
      plan->steps[0].plan = avro_plan(p, w->types[0], r == NULL ? NULL : r->types[0]);
      break;
    case AVRO_RECORD: {
      const AvroType *shape = r == NULL ? w : r;
      plan->is_list = shape->is_tuple;
      AvroName tag = shape->tag;
      plan->start = tag.length > 0 ? avro_json(p->memory, "{", tag, ":", shape->label, "", NULL) : "{";
      avro_plan_fields(p, plan, w, r);
      plan->is_empty = true;
      for (int32_t i = 0; i < w->count; i++) plan->is_empty &= plan->steps[i].plan->is_empty;
      if (plan->is_list && r != NULL) {
        // The values of a list have no names, so they have to come in the same order.
        bool is_same = w->count == r->count;
        for (int32_t i = 0; is_same && i < w->count; i++) is_same = avro_same(w->fields[i].name, r->fields[i].name);
        if (!is_same) plan->problem = avro_copy(p->memory, "the values of a tuple can't be left out or change their order");
      }
      break;
    }
    default: break;
  }
  return plan;
}

static void avro_free_plans(AvroPlans *p) {
  avro_free(p->memory);
  free(p->all);
  free(p);
}

static struct {
  pthread_rwlock_t lock;
  AvroPlans *plans[AVRO_KEPT];
  int32_t count;
} avro_plan_cache = {.lock = PTHREAD_RWLOCK_INITIALIZER};

// `reader` can be NULL. Has to be given back with `avro_plans_done`.
static AvroPlans *avro_plans(const AvroSchema *writer, const AvroSchema *reader) {
  static _Thread_local AvroPlans *last;
  if (last != NULL && last->writer == writer && last->reader == reader) return last;
  bool can_keep = writer->is_kept && (reader == NULL || reader->is_kept);
  AvroPlans *found = NULL;
  if (can_keep) {
    pthread_rwlock_rdlock(&avro_plan_cache.lock);
    for (int32_t i = 0; i < avro_plan_cache.count && found == NULL; i++)
      if (avro_plan_cache.plans[i]->writer == writer && avro_plan_cache.plans[i]->reader == reader) found = avro_plan_cache.plans[i];
    pthread_rwlock_unlock(&avro_plan_cache.lock);
    if (found != NULL) return last = found;
  }
  AvroPlans *made = calloc(1, sizeof *made);
  if (made == NULL || (made->memory = calloc(1, sizeof *made->memory)) == NULL) out_of_memory();
  made->writer = writer;
  made->reader = reader;
  made->root = avro_plan(made, writer->root, reader == NULL ? NULL : reader->root);
  if (can_keep) {
    pthread_rwlock_wrlock(&avro_plan_cache.lock);
    if (avro_plan_cache.count < AVRO_KEPT) {
      made->is_kept = true;
      avro_plan_cache.plans[avro_plan_cache.count++] = made;
    }
    pthread_rwlock_unlock(&avro_plan_cache.lock);
  }
  if (made->is_kept) last = made;
  return made;
}

static void avro_plans_done(AvroPlans *p) {
  if (!p->is_kept) avro_free_plans(p);
}

// Decoding

typedef struct {
  const unsigned char *at, *end;
  int32_t depth;
  size_t limit;      // where the text that is being written has to end
  char problem[300];
  char path[200];    // where the problem is, filled from the end
  int32_t path_start;
} AvroReader;

enum { AVRO_DEPTH = 128 };

static __attribute__((format(printf, 2, 3))) bool avro_fail(AvroReader *r, const char *format, ...) {
  if (r->problem[0] != 0) return false;
  va_list args;
  va_start(args, format);
  vsnprintf(r->problem, sizeof r->problem, format, args);
  va_end(args);
  return false;
}

// Adds a step in front of the path of a problem.
static bool avro_path(char *path, int32_t *start, const char *step, int32_t length, bool is_name) {
  // A name comes with a point behind it, unless an index follows.
  bool has_point = is_name && *start < 200 && path[*start] != '[';
  if (*start < length + has_point) return false;
  if (has_point) path[--*start] = '.';
  *start -= length;
  memcpy(path + *start, step, (size_t)length);
  return false;
}

static bool avro_ended(AvroReader *r) { return avro_fail(r, "the data ends too early"); }

static inline bool avro_long(AvroReader *r, int64_t *value) {
  uint64_t bits = 0;
  for (int shift = 0;; shift += 7) {
    if (r->at == r->end) return avro_ended(r);
    unsigned char byte = *r->at++;
    // The tenth byte has only one bit of the number.
    if (shift == 63 && byte > 1) return avro_fail(r, "a number is too long");
    bits |= (uint64_t)(byte & 127) << shift;
    if (byte < 128) break;
  }
  *value = (int64_t)(bits >> 1 ^ -(bits & 1));
  return true;
}

static bool avro_int(AvroReader *r, int64_t *value) {
  if (!avro_long(r, value)) return false;
  return (*value >= INT32_MIN && *value <= INT32_MAX) || avro_fail(r, "a number doesn't fit in 32 bits");
}

static bool avro_size(AvroReader *r, int64_t *size) {
  if (!avro_long(r, size)) return false;
  if (*size < 0) return avro_fail(r, "a length is negative");
  return *size <= r->end - r->at || avro_ended(r);
}

static char *avro_digits(char *to, int64_t value, int count) {
  for (int i = count - 1; i >= 0; i--, value /= 10) to[i] = (char)('0' + value % 10);
  return to + count;
}

// Days since 1970, as in the calendar of the package 'jez.time'.
static char *avro_put_day(char *to, int64_t days) {
  days += 719468;
  int64_t era = (days >= 0 ? days : days - 146096) / 146097, day = days - era * 146097;
  int64_t year = (day - day / 1460 + day / 36524 - day / 146096) / 365, rest = day - (365 * year + year / 4 - year / 100), month = (5 * rest + 2) / 153;
  year += era * 400 + (month >= 10);
  if (year < 0) {
    *to++ = '-';
    year = -year;
  }
  int digits = 4;
  for (int64_t rest_of_year = year / 10000; rest_of_year > 0; rest_of_year /= 10) digits++;
  to = avro_digits(to, year, digits);
  *to++ = '-';
  to = avro_digits(to, month < 10 ? month + 3 : month - 9, 2);
  *to++ = '-';
  return avro_digits(to, rest - (153 * month + 2) / 5 + 1, 2);
}

// `part` is below a second, with this many digits.
static char *avro_put_clock(char *to, int64_t second, int64_t part, int digits) {
  to = avro_digits(to, second / 3600, 2);
  *to++ = ':';
  to = avro_digits(to, second / 60 % 60, 2);
  *to++ = ':';
  to = avro_digits(to, second % 60, 2);
  if (part == 0) return to;
  *to++ = '.';
  for (; part % 10 == 0; part /= 10) digits--;
  return avro_digits(to, part, digits);
}

static bool avro_put_time(AvroReader *r, AvroLogical logical, int64_t value) {
  char text[80], *at = text;
  *at++ = '"';
  int digits = logical == AVRO_TIME_MILLIS || logical == AVRO_INSTANT_MILLIS || logical == AVRO_LOCAL_MILLIS ? 3 : logical == AVRO_INSTANT_NANOS || logical == AVRO_LOCAL_NANOS ? 9 : 6;
  int64_t unit = digits == 3 ? 1000 : digits == 6 ? 1000000 : 1000000000;
  if (logical == AVRO_DATE) {
    at = avro_put_day(at, value);
  } else {
    int64_t part = value % unit, second = value / unit;
    if (part < 0) {
      part += unit;
      second--;
    }
    if (logical == AVRO_TIME_MILLIS || logical == AVRO_TIME_MICROS) {
      if (second < 0 || second >= 86400) return avro_fail(r, "a time of the day is outside of the day");
    } else {
      int64_t day = second / 86400;
      second %= 86400;
      if (second < 0) {
        second += 86400;
        day--;
      }
      at = avro_put_day(at, day);
      *at++ = 'T';
    }
    at = avro_put_clock(at, second, part, digits);
    if (logical >= AVRO_INSTANT_MILLIS && logical <= AVRO_INSTANT_NANOS) *at++ = 'Z';
  }
  *at++ = '"';
  put(text, (size_t)(at - text));
  return true;
}

// The digits of a number with two's complement, the highest byte first.
static bool avro_put_exact(AvroReader *r, const unsigned char *bytes, int64_t length, int64_t scale) {
  while (length > 1 && ((bytes[0] == 0 && bytes[1] < 128) || (bytes[0] == 255 && bytes[1] >= 128))) {
    bytes++;
    length--;
  }
  if (length > 32) return avro_fail(r, "a decimal number has more than 77 digits");
  if (scale > 1000 || scale < -1000) return avro_fail(r, "a decimal number has the scale %lld", (long long)scale);
  bool is_negative = length > 0 && bytes[0] >= 128;
  Wide size = {{0}};
  for (int64_t i = 0; i < length; i++) {
    int place = (int)(length - 1 - i);
    size.words[place / 4] |= (uint32_t)(unsigned char)(is_negative ? ~bytes[i] : bytes[i]) << (8 * (place % 4));
  }
  if (is_negative)
    for (int i = 0; i < WIDE_WORDS && ++size.words[i] == 0;) i++;
  char text[1200], *end = text + sizeof text, *at = end;
  for (int64_t i = 0; i < -scale; i++) *--at = '0';
  int words = wide_size(&size) + 1;
  for (int64_t digits = 0; digits <= scale || digits == 0 || words > 0; digits++) {
    if (digits == scale && digits > 0) *--at = '.';
    uint64_t rest = 0;
    for (int i = (words < WIDE_WORDS ? words : WIDE_WORDS) - 1; i >= 0; i--) {
      rest = rest << 32 | size.words[i];
      size.words[i] = (uint32_t)(rest / 10);
      rest %= 10;
    }
    *--at = (char)('0' + rest);
    words = wide_size(&size);
  }
  // '0' with zeros behind it is only '0'.
  if (scale < 0 && *at == '0') at = end - 1;
  if (is_negative) *--at = '-';
  put(at, (size_t)(end - at));
  return true;
}

static void avro_put_base64(const unsigned char *bytes, int64_t length) {
  static const char digits[] = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
  put_char('"');
  for (; length > 0; bytes += 3, length -= 3) {
    uint32_t three = (uint32_t)bytes[0] << 16 | (length > 1 ? (uint32_t)bytes[1] << 8 : 0) | (length > 2 ? bytes[2] : 0);
    char four[4] = {digits[three >> 18], digits[three >> 12 & 63], length > 1 ? digits[three >> 6 & 63] : '=', length > 2 ? digits[three & 63] : '='};
    put(four, 4);
  }
  put_char('"');
}

static void avro_put_uuid(const unsigned char *bytes) {
  char text[38], *at = text;
  *at++ = '"';
  for (int i = 0; i < 16; i++) {
    if (i == 4 || i == 6 || i == 8 || i == 10) *at++ = '-';
    *at++ = "0123456789abcdef"[bytes[i] >> 4];
    *at++ = "0123456789abcdef"[bytes[i] & 15];
  }
  *at = '"';
  put(text, sizeof text);
}

static bool avro_put_bytes(AvroReader *r, const AvroPlan *plan, const unsigned char *bytes, int64_t length) {
  if (plan->logical == AVRO_DECIMAL) return avro_put_exact(r, bytes, length, plan->writer->scale);
  if (plan->logical == AVRO_BIG_DECIMAL) {
    // Has the bytes of the number and then the scale, both in the form of Avro.
    AvroReader inner = {.at = bytes, .end = bytes + length};
    int64_t size, scale;
    if (!avro_size(&inner, &size)) return avro_fail(r, "a decimal number is damaged");
    const unsigned char *digits = inner.at;
    inner.at += size;
    if (!avro_int(&inner, &scale)) return avro_fail(r, "a decimal number is damaged");
    return avro_put_exact(r, digits, size, scale);
  }
  if (plan->logical == AVRO_UUID && plan->writer->kind == AVRO_FIXED) {
    avro_put_uuid(bytes);
    return true;
  }
  if (plan->logical == AVRO_DURATION) {
    uint32_t parts[3];
    memcpy(parts, bytes, 12);
    char text[80];
    int size = snprintf(text, sizeof text, "\"P%uM%uDT%u.%03uS\"", parts[0], parts[1], parts[2] / 1000, parts[2] % 1000);
    put(text, (size_t)size);
    return true;
  }
  if (plan->as != AVRO_STRING) {
    avro_put_base64(bytes, length);
    return true;
  }
  if (!is_utf8(bytes, (int32_t)length)) return avro_fail(r, "a text is not in UTF-8");
  json_put_quoted((const char *)bytes, (const char *)bytes + length);
  return true;
}

// Goes over values without a text for them. A plan without a target only skips.
static bool avro_pass(AvroReader *r, const AvroPlan *plan);
static bool avro_decode(AvroReader *r, const AvroPlan *plan);

// The number of values in the next part of an array or a map, or 0 at the end.
static bool avro_part(AvroReader *r, int64_t *count, const unsigned char **behind) {
  *behind = NULL;
  if (!avro_long(r, count)) return false;
  if (*count >= 0) return true;
  // Then the size follows, so that a reader can skip the part.
  int64_t size;
  if (*count == INT64_MIN) return avro_fail(r, "a length is damaged");
  *count = -*count;
  if (!avro_size(r, &size)) return false;
  *behind = r->at + size;
  return true;
}

static bool avro_items(AvroReader *r, const AvroPlan *plan, bool is_written) {
  bool is_map = plan->writer->kind == AVRO_MAP;
  const AvroPlan *item = plan->steps[0].plan;
  if (is_written) put_char(is_map ? '{' : '[');
  for (int64_t index = 0;;) {
    int64_t count;
    const unsigned char *behind;
    if (!avro_part(r, &count, &behind)) return false;
    if (count == 0) break;
    if (!is_written && behind != NULL) {
      r->at = behind;
      continue;
    }
    // A few bytes could stand for any number of values that take none.
    if (count > (item->is_empty && !is_map ? 1000000 : r->end - r->at)) return item->is_empty ? avro_fail(r, "an array has too many empty values") : avro_ended(r);
    for (; count > 0; count--, index++) {
      if (is_written && index > 0) put_char(',');
      const unsigned char *key = NULL;
      int64_t size = 0;
      if (is_map) {
        if (!avro_size(r, &size)) return false;
        key = r->at;
        r->at += size;
        if (is_written) {
          if (!is_utf8(key, (int32_t)size)) return avro_fail(r, "a key is not a text in UTF-8");
          json_put_quoted((const char *)key, (const char *)key + size);
          put_char(':');
        }
      }
      if (is_written ? avro_decode(r, item) : avro_pass(r, item)) continue;
      char step[24];
      int length = snprintf(step, sizeof step, "[%lld]", (long long)index);
      return is_map ? avro_path(r->path, &r->path_start, (const char *)key, (int32_t)size, true) : avro_path(r->path, &r->path_start, step, length, false);
    }
    if (behind != NULL && r->at != behind) return avro_fail(r, "a part of an array has the wrong size");
  }
  if (is_written) put_char(is_map ? '}' : ']');
  return true;
}

static bool avro_union(AvroReader *r, const AvroPlan *plan, int64_t *index) {
  if (!avro_long(r, index)) return false;
  return (*index >= 0 && *index < plan->writer->count) || avro_fail(r, "a union has no type %lld", (long long)*index);
}

static bool avro_deeper(AvroReader *r) { return ++r->depth <= AVRO_DEPTH || avro_fail(r, "values are more than %d levels deep", AVRO_DEPTH); }

static bool avro_pass(AvroReader *r, const AvroPlan *plan) {
  const AvroType *w = plan->writer;
  int64_t number;
  switch (w->kind) {
    case AVRO_NULL: return true;
    case AVRO_INT: case AVRO_LONG: return avro_long(r, &number);
    case AVRO_ENUM: return avro_long(r, &number);
    case AVRO_STRING: case AVRO_BYTES:
      if (!avro_size(r, &number)) return false;
      r->at += number;
      return true;
    case AVRO_BOOLEAN: case AVRO_FLOAT: case AVRO_DOUBLE: case AVRO_FIXED:
      number = w->kind == AVRO_BOOLEAN ? 1 : w->kind == AVRO_FLOAT ? 4 : w->kind == AVRO_DOUBLE ? 8 : w->count;
      if (r->end - r->at < number) return avro_ended(r);
      r->at += number;
      return true;
    default: break;
  }
  if (!avro_deeper(r)) return false;
  bool is_right = true;
  if (w->kind == AVRO_UNION) {
    is_right = avro_union(r, plan, &number) && avro_pass(r, plan->steps[number].plan);
  } else if (w->kind == AVRO_RECORD) {
    for (int32_t i = 0; is_right && i < w->count; i++) is_right = avro_pass(r, plan->steps[i].plan);
  } else {
    is_right = avro_items(r, plan, false);
  }
  r->depth--;
  return is_right;
}

static bool avro_decode(AvroReader *r, const AvroPlan *plan) {
  const AvroType *w = plan->writer;
  if (plan->problem != NULL) return avro_fail(r, "%s", plan->problem);
  int64_t number;
  switch (w->kind) {
    case AVRO_NULL: put("null", 4); return true;
    case AVRO_BOOLEAN:
      if (r->at == r->end) return avro_ended(r);
      if (*r->at > 1) return avro_fail(r, "a boolean is neither 0 nor 1");
      if (*r->at++ == 1) put("true", 4);
      else put("false", 5);
      return true;
    case AVRO_INT: case AVRO_LONG:
      if (!(w->kind == AVRO_INT ? avro_int(r, &number) : avro_long(r, &number))) return false;
      if (plan->logical >= AVRO_DATE) return avro_put_time(r, plan->logical, number);
      jez_write_int64(number);
      return true;
    case AVRO_FLOAT: case AVRO_DOUBLE: {
      int size = w->kind == AVRO_FLOAT ? 4 : 8;
      if (r->end - r->at < size) return avro_ended(r);
      float single = 0;
      double value = 0;
      if (size == 4) memcpy(&single, r->at, 4);
      else memcpy(&value, r->at, 8);
      r->at += size;
      // As a Double, a Float keeps exactly the value that it has.
      if (size == 4 && plan->as == AVRO_DOUBLE) {
        value = single;
        size = 8;
      }
      if (size == 4) jez_write_float32(single);
      else jez_write_float64(value);
      return true;
    }
    case AVRO_STRING: case AVRO_BYTES:
      if (!avro_size(r, &number)) return false;
      if (number > INT32_MAX) return avro_fail(r, "a text has more than 2 GB");
      r->at += number;
      return avro_put_bytes(r, plan, r->at - number, number);
    case AVRO_FIXED:
      if (r->end - r->at < w->count) return avro_ended(r);
      r->at += w->count;
      return avro_put_bytes(r, plan, r->at - w->count, w->count);
    case AVRO_ENUM: {
      if (!avro_long(r, &number)) return false;
      if (number < 0 || number >= w->count) return avro_fail(r, "the enum '%.*s' has no symbol %lld", AVRO_SHOW(w->name), (long long)number);
      AvroName symbol = w->symbols[number];
      if (plan->reader != NULL && plan->reader->usual.length > 0) {
        bool is_known = false;
        for (int32_t i = 0; i < plan->reader->count; i++) is_known |= avro_same(symbol, plan->reader->symbols[i]);
        if (!is_known) symbol = plan->reader->usual;
      }
      json_put_quoted(symbol.bytes, symbol.bytes + symbol.length);
      return true;
    }
    default: break;
  }
  if (!avro_deeper(r)) return false;
  if (own->captured_length - own->captured_start > r->limit) return avro_fail(r, "the value has more than 2 GB as a text");
  bool is_right = true;
  if (w->kind == AVRO_UNION) {
    is_right = avro_union(r, plan, &number) && avro_decode(r, plan->steps[number].plan);
  } else if (w->kind == AVRO_RECORD) {
    bool needs_comma = !plan->is_list && plan->start[1] != 0;
    if (plan->is_list) put_char('[');
    else put_text(plan->start);
    for (int32_t i = 0; is_right && i < w->count; i++) {
      const AvroStep *step = &plan->steps[i];
      if (step->key == NULL) {
        is_right = avro_pass(r, step->plan);
        continue;
      }
      if (needs_comma) put_char(',');
      needs_comma = true;
      if (!plan->is_list) put(step->key, (size_t)step->key_length);
      is_right = avro_decode(r, step->plan);
      if (!is_right) avro_path(r->path, &r->path_start, w->fields[i].name.bytes, w->fields[i].name.length, true);
    }
    put_char(plan->is_list ? ']' : '}');
  } else {
    is_right = avro_items(r, plan, true);
  }
  r->depth--;
  return is_right;
}

static AvroReader avro_reader(const unsigned char *bytes, size_t length) {
  return (AvroReader){.at = bytes, .end = bytes + length, .limit = 2000000000, .path_start = 200};
}

// The problem of a reader, with its place in front.
static Text *avro_reason(const AvroReader *r) {
  char text[600];
  int length = 200 - r->path_start;
  snprintf(text, sizeof text, "%.*s%s%s", length, r->path + r->path_start, length > 0 ? ": " : "", r->problem);
  size_t size = strlen(text);
  while (size > 0 && !is_utf8((const unsigned char *)text, (int32_t)size)) size--;
  return text_of(text, (int64_t)size);
}

// Whether everything that the writer can write can be read. Goes into each plan once.
static bool avro_look(AvroReader *r, const AvroPlan *plan, const AvroPlan **seen, int32_t *count, int32_t room) {
  if (plan->problem != NULL) return avro_fail(r, "%s", plan->problem);
  const AvroType *w = plan->writer;
  if (w->kind < AVRO_ARRAY || w->kind == AVRO_FIXED) return true;
  if (w->name.length > 0 || w->kind == AVRO_UNION) {
    for (int32_t i = 0; i < *count; i++)
      if (seen[i] == plan) return true;
    if (*count == room) return true;
    seen[(*count)++] = plan;
  }
  if (w->kind == AVRO_ENUM) {
    for (int32_t i = 0; i < w->count && plan->reader->usual.length == 0; i++) {
      bool is_known = false;
      for (int32_t j = 0; j < plan->reader->count; j++) is_known |= avro_same(w->symbols[i], plan->reader->symbols[j]);
      if (!is_known) return avro_fail(r, "the symbol '%.*s' is unknown", AVRO_SHOW(w->symbols[i]));
    }
    return true;
  }
  if (w->kind == AVRO_ARRAY || w->kind == AVRO_MAP) return avro_look(r, plan->steps[0].plan, seen, count, room) || avro_path(r->path, &r->path_start, "[]", 2, false);
  for (int32_t i = 0; i < w->count; i++) {
    if (w->kind == AVRO_UNION && !avro_look(r, plan->steps[i].plan, seen, count, room)) return false;
    if (w->kind == AVRO_RECORD && plan->steps[i].key != NULL && !avro_look(r, plan->steps[i].plan, seen, count, room))
      return avro_path(r->path, &r->path_start, w->fields[i].name.bytes, w->fields[i].name.length, true);
  }
  if (w->kind == AVRO_RECORD)
    for (int32_t j = 0; j < plan->reader->count; j++) {
      const AvroField *field = &plan->reader->fields[j];
      bool is_there = field->value != NULL;
      for (int32_t i = 0; i < w->count && !is_there; i++) {
        is_there = avro_same(w->fields[i].name, field->name);
        for (int32_t k = 0; k < field->alias_count && !is_there; k++) is_there = avro_same(w->fields[i].name, field->aliases[k]);
      }
      if (!is_there) return avro_fail(r, "the field '%.*s' is missing and has no default value", AVRO_SHOW(field->name));
    }
  return true;
}

// Returns an empty text, or what a reader can't read.
Text *jez_avro_can_read(const Text *reader, const Text *writer) {
  AvroSchema *r = avro_schema(reader->bytes, reader->length), *w = avro_schema(writer->bytes, writer->length);
  AvroPlans *plans = avro_plans(w, r);
  AvroReader state = avro_reader(NULL, 0);
  int32_t count = 0, room = plans->count + 1;
  const AvroPlan **seen = malloc(sizeof *seen * (size_t)room);
  if (seen == NULL) out_of_memory();
  avro_look(&state, plans->root, seen, &count, room);
  free(seen);
  Text *result = avro_reason(&state);
  avro_plans_done(plans);
  avro_done(w);
  avro_done(r);
  return result;
}
