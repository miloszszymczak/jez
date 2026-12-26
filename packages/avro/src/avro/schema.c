// Schemas of Avro 1.12. A schema is parsed once and then kept, because each value needs it.

#include <stdarg.h>

typedef enum { AVRO_NULL, AVRO_BOOLEAN, AVRO_INT, AVRO_LONG, AVRO_FLOAT, AVRO_DOUBLE, AVRO_BYTES, AVRO_STRING, AVRO_ARRAY, AVRO_MAP, AVRO_RECORD, AVRO_ENUM, AVRO_FIXED, AVRO_UNION } AvroKind;

static const char *const avro_kinds[] = {"null", "boolean", "int", "long", "float", "double", "bytes", "string", "array", "map", "record", "enum", "fixed", "union"};

typedef enum {
  AVRO_PLAIN, AVRO_DECIMAL, AVRO_BIG_DECIMAL, AVRO_UUID, AVRO_DURATION, AVRO_DATE, AVRO_TIME_MILLIS, AVRO_TIME_MICROS,
  AVRO_INSTANT_MILLIS, AVRO_INSTANT_MICROS, AVRO_INSTANT_NANOS, AVRO_LOCAL_MILLIS, AVRO_LOCAL_MICROS, AVRO_LOCAL_NANOS
} AvroLogical;

static const char *const avro_logicals[] = {
  "", "decimal", "big-decimal", "uuid", "duration", "date", "time-millis", "time-micros", "timestamp-millis", "timestamp-micros",
  "timestamp-nanos", "local-timestamp-millis", "local-timestamp-micros", "local-timestamp-nanos"
};

typedef struct {
  const char *bytes;
  int32_t length;
} AvroName;

typedef struct AvroType AvroType;

typedef struct {
  AvroName name;
  AvroName *aliases;
  int32_t alias_count;
  AvroType *type;
  const char *value, *value_end;  // the default value as JSON, or NULL
} AvroField;

struct AvroType {
  AvroKind kind;
  AvroLogical logical;
  AvroName name;      // with its namespace, for a record, an enum and a fixed
  AvroName *aliases;  // also with the namespace
  int32_t alias_count;
  int32_t count;      // of fields, of symbols or of types in a union, or the size of a fixed
  AvroField *fields;
  AvroName *symbols;
  AvroType **types;   // of a union, or the one of an array or a map
  AvroName usual;     // the symbol that stands for unknown ones
  int32_t precision, scale;
  AvroName tag;       // jez writes the name of a case under this key
  AvroName label;     // that name
  bool is_tuple;      // and a tuple as a list
  bool is_done;       // false while its own fields are read
};

typedef struct AvroBlock {
  struct AvroBlock *next;
  char bytes[];
} AvroBlock;

typedef struct {
  char *text;  // names point into it, or into the blocks
  int32_t length;
  AvroType *root;
  AvroType **named;
  int32_t named_count, named_capacity;
  AvroBlock *blocks;
  char *room;
  size_t left;
  bool is_kept;
  char problem[400];
} AvroSchema;

static void *avro_new(AvroSchema *s, size_t size) {
  size = (size + 15) & ~(size_t)15;
  if (s->left < size) {
    size_t all = size > 4000 ? size : 4000;
    AvroBlock *block = malloc(sizeof *block + 16 + all);
    if (block == NULL) out_of_memory();
    block->next = s->blocks;
    s->blocks = block;
    s->room = (char *)(((uintptr_t)block->bytes + 15) & ~(uintptr_t)15);
    s->left = all;
  }
  void *result = s->room;
  s->room += size;
  s->left -= size;
  memset(result, 0, size);
  return result;
}

static void avro_free(AvroSchema *s) {
  for (AvroBlock *block = s->blocks, *next; block != NULL; block = next) {
    next = block->next;
    free(block);
  }
  free(s->named);
  free(s->text);
  free(s);
}

static __attribute__((format(printf, 2, 3))) void *avro_wrong(AvroSchema *s, const char *format, ...) {
  if (s->problem[0] != 0) return NULL;
  va_list args;
  va_start(args, format);
  vsnprintf(s->problem, sizeof s->problem, format, args);
  va_end(args);
  // A name that was cut off must not end in the middle of a character.
  for (size_t length = strlen(s->problem); length > 0 && !is_utf8((const unsigned char *)s->problem, (int32_t)length);) s->problem[--length] = 0;
  return NULL;
}

// For '%.*s'. Longer names are cut off.
#define AVRO_SHOW(name) ((name).length < 100 ? (name).length : 100), (name).bytes

static inline bool avro_same(AvroName a, AvroName b) { return a.length == b.length && memcmp(a.bytes, b.bytes, (size_t)a.length) == 0; }
static inline bool avro_is(AvroName name, const char *text) { return name.length == (int32_t)strlen(text) && memcmp(name.bytes, text, (size_t)name.length) == 0; }

// The part of a name behind the last point.
static AvroName avro_short(AvroName name) {
  for (int32_t i = name.length; i > 0; i--)
    if (name.bytes[i - 1] == '.') return (AvroName){name.bytes + i, name.length - i};
  return name;
}

static bool avro_is_name(AvroName name, bool with_points) {
  bool is_start = true;
  for (int32_t i = 0; i < name.length; i++) {
    char c = name.bytes[i];
    bool is_letter = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c == '_';
    if (with_points && c == '.' && !is_start) is_start = true;
    else if (is_letter || (!is_start && c >= '0' && c <= '9')) is_start = false;
    else return false;
  }
  return !is_start;
}

static AvroName avro_text(AvroSchema *s, JsonReader *r) {
  JsonText text = {.allocated = NULL};
  AvroName name = {"", 0};
  if (json_read_text(r, &text, JSON_TEXT)) {
    // A text with escapes only lives in `text`.
    bool is_inside = text.bytes >= s->text && text.bytes < s->text + s->length;
    name = (AvroName){text.bytes, text.length};
    if (!is_inside && text.length > 0) {
      char *copy = avro_new(s, (size_t)text.length);
      memcpy(copy, text.bytes, (size_t)text.length);
      name.bytes = copy;
    }
  }
  if (text.allocated) free(text.allocated);
  return name;
}

static void avro_skip(JsonReader *r) {
  JsonWalk walk;
  json_walk_start(&walk);
  json_walk(r, &walk, NULL);
  json_walk_end(&walk);
}

static AvroName avro_full(AvroSchema *s, AvroName name, AvroName space) {
  if (space.length == 0 || memchr(name.bytes, '.', (size_t)name.length) != NULL) return name;
  char *full = avro_new(s, (size_t)(space.length + 1 + name.length));
  memcpy(full, space.bytes, (size_t)space.length);
  full[space.length] = '.';
  memcpy(full + space.length + 1, name.bytes, (size_t)name.length);
  return (AvroName){full, space.length + 1 + name.length};
}

static AvroType *avro_find(const AvroSchema *s, AvroName name) {
  for (int32_t i = 0; i < s->named_count; i++)
    if (avro_same(s->named[i]->name, name)) return s->named[i];
  return NULL;
}

static AvroType *avro_named(AvroSchema *s, AvroName name, AvroName space) {
  for (AvroKind kind = AVRO_NULL; kind <= AVRO_STRING; kind++)
    if (avro_is(name, avro_kinds[kind])) {
      AvroType *type = avro_new(s, sizeof *type);
      type->kind = kind;
      type->is_done = true;
      return type;
    }
  AvroType *found = avro_find(s, avro_full(s, name, space));
  if (found == NULL) found = avro_find(s, name);
  return found != NULL ? found : avro_wrong(s, "there is no type '%.*s' in this schema", AVRO_SHOW(name));
}

// A growing list in the memory of the schema.
#define AVRO_ADD(s, list, count, item) do { \
    if (((count) & ((count) - 1)) == 0) { \
      void *larger = avro_new(s, sizeof *(list) * (size_t)((count) == 0 ? 1 : 2 * (count))); \
      if ((count) > 0) memcpy(larger, list, sizeof *(list) * (size_t)(count)); \
      list = larger; \
    } \
    (list)[(count)++] = item; \
  } while (0)

static AvroType *avro_parse(AvroSchema *s, JsonReader *r, AvroName space);

static void avro_names(AvroSchema *s, JsonReader r, AvroName space, AvroName **names, int32_t *count) {
  if (!json_begin(&r, '[')) return;
  while (json_next(&r, ']')) {
    AvroName name = avro_text(s, &r);
    if (r.problem) break;
    name = avro_full(s, name, space);
    AVRO_ADD(s, *names, *count, name);
  }
  if (r.problem) avro_wrong(s, "a list of names is damaged");
}

typedef enum { AVRO_AT_TYPE, AVRO_AT_NAME, AVRO_AT_SPACE, AVRO_AT_ALIASES, AVRO_AT_FIELDS, AVRO_AT_SYMBOLS, AVRO_AT_ITEMS, AVRO_AT_VALUES, AVRO_AT_SIZE, AVRO_AT_DEFAULT, AVRO_AT_LOGICAL, AVRO_AT_PRECISION, AVRO_AT_SCALE, AVRO_AT_TAG, AVRO_AT_TUPLE, AVRO_AT_CASE, AVRO_KEYS } AvroKey;

static const char *const avro_keys[] = {"type", "name", "namespace", "aliases", "fields", "symbols", "items", "values", "size", "default", "logicalType", "precision", "scale", "tag", "tuple", "case"};

typedef struct {
  JsonReader at[AVRO_KEYS];  // at the value of each key
  bool has[AVRO_KEYS];
  const char *default_end;
} AvroPlaces;

// Finds the keys of an object first, because their order is free.
static bool avro_places(AvroSchema *s, JsonReader *r, AvroPlaces *p) {
  memset(p->has, 0, sizeof p->has);
  if (json_begin(r, '{')) while (json_next(r, '}')) {
    AvroName key = avro_text(s, r);
    if (r->problem || !json_colon(r)) break;
    r->at = json_spaces(r->at, r->end);
    JsonReader value = *r;
    avro_skip(r);
    for (int i = 0; i < AVRO_KEYS; i++)
      if (avro_is(key, avro_keys[i])) {
        p->has[i] = true;
        p->at[i] = value;
        if (i == AVRO_AT_DEFAULT) p->default_end = r->at;
      }
  }
  return !r->problem;
}

static AvroName avro_text_at(AvroSchema *s, AvroPlaces *p, AvroKey key) {
  if (!p->has[key]) return (AvroName){"", 0};
  AvroName name = avro_text(s, &p->at[key]);
  if (p->at[key].problem) avro_wrong(s, "'%s' has to be a text", avro_keys[key]);
  return name;
}

static int32_t avro_number_at(AvroSchema *s, AvroPlaces *p, AvroKey key, int32_t usual) {
  if (!p->has[key]) return usual;
  JsonNumber number;
  if (json_read_number(&p->at[key], &number) && number.whole && json_fits(number, 32) && !number.negative) return (int32_t)number.digits;
  avro_wrong(s, "'%s' has to be a whole number", avro_keys[key]);
  return 0;
}

static void avro_fields(AvroSchema *s, AvroType *record, JsonReader *r, AvroName space) {
  if (!json_begin(r, '[')) {
    avro_wrong(s, "the fields of '%.*s' have to be a list", AVRO_SHOW(record->name));
    return;
  }
  AvroPlaces *p = malloc(sizeof *p);
  if (p == NULL) out_of_memory();
  int32_t count = 0;
  while (s->problem[0] == 0 && json_next(r, ']')) {
    if (!avro_places(s, r, p)) break;
    AvroField field = {.name = avro_text_at(s, p, AVRO_AT_NAME)};
    if (!avro_is_name(field.name, false)) avro_wrong(s, "a field of '%.*s' has the name '%.*s', which Avro doesn't allow", AVRO_SHOW(record->name), AVRO_SHOW(field.name));
    for (int32_t i = 0; i < count; i++)
      if (avro_same(record->fields[i].name, field.name)) avro_wrong(s, "'%.*s' has two fields with the name '%.*s'", AVRO_SHOW(record->name), AVRO_SHOW(field.name));
    if (p->has[AVRO_AT_ALIASES]) avro_names(s, p->at[AVRO_AT_ALIASES], (AvroName){"", 0}, &field.aliases, &field.alias_count);
    if (p->has[AVRO_AT_DEFAULT]) {
      field.value = p->at[AVRO_AT_DEFAULT].at;
      field.value_end = p->default_end;
    }
    if (!p->has[AVRO_AT_TYPE]) avro_wrong(s, "the field '%.*s' of '%.*s' has no type", AVRO_SHOW(field.name), AVRO_SHOW(record->name));
    if (s->problem[0] != 0) break;
    field.type = avro_parse(s, &p->at[AVRO_AT_TYPE], space);
    AVRO_ADD(s, record->fields, count, field);
  }
  free(p);
  record->count = count;
}

static void avro_symbols(AvroSchema *s, AvroType *type, AvroPlaces *p) {
  if (!p->has[AVRO_AT_SYMBOLS]) avro_wrong(s, "the enum '%.*s' has no symbols", AVRO_SHOW(type->name));
  else avro_names(s, p->at[AVRO_AT_SYMBOLS], (AvroName){"", 0}, &type->symbols, &type->count);
  for (int32_t i = 0; i < type->count; i++) {
    if (!avro_is_name(type->symbols[i], false)) avro_wrong(s, "the enum '%.*s' has the symbol '%.*s', which Avro doesn't allow", AVRO_SHOW(type->name), AVRO_SHOW(type->symbols[i]));
    for (int32_t j = 0; j < i; j++)
      if (avro_same(type->symbols[i], type->symbols[j])) avro_wrong(s, "the enum '%.*s' has '%.*s' twice", AVRO_SHOW(type->name), AVRO_SHOW(type->symbols[i]));
  }
  type->usual = avro_text_at(s, p, AVRO_AT_DEFAULT);
}

// Most programs ignore a logical type that doesn't fit, and so does the specification.
static void avro_logical(AvroSchema *s, AvroType *type, AvroPlaces *p) {
  if (!p->has[AVRO_AT_LOGICAL] || json_byte(&p->at[AVRO_AT_LOGICAL]) != '"') return;
  AvroName name = avro_text_at(s, p, AVRO_AT_LOGICAL);
  AvroLogical logical = AVRO_PLAIN;
  for (AvroLogical i = AVRO_DECIMAL; i <= AVRO_LOCAL_NANOS; i++)
    if (avro_is(name, avro_logicals[i])) logical = i;
  bool fits = false;
  switch (logical) {
    case AVRO_PLAIN: break;
    case AVRO_DECIMAL:
      type->precision = avro_number_at(s, p, AVRO_AT_PRECISION, 0);
      type->scale = avro_number_at(s, p, AVRO_AT_SCALE, 0);
      fits = (type->kind == AVRO_BYTES || type->kind == AVRO_FIXED) && type->precision > 0 && type->scale <= type->precision;
      break;
    case AVRO_BIG_DECIMAL: fits = type->kind == AVRO_BYTES; break;
    case AVRO_UUID: fits = type->kind == AVRO_STRING || (type->kind == AVRO_FIXED && type->count == 16); break;
    case AVRO_DURATION: fits = type->kind == AVRO_FIXED && type->count == 12; break;
    case AVRO_DATE: case AVRO_TIME_MILLIS: fits = type->kind == AVRO_INT; break;
    default: fits = type->kind == AVRO_LONG;
  }
  if (fits) type->logical = logical;
}

static AvroType *avro_object(AvroSchema *s, JsonReader *r, AvroName space, AvroPlaces *p) {
  if (!avro_places(s, r, p)) return NULL;
  if (!p->has[AVRO_AT_TYPE]) return avro_wrong(s, "a part of the schema has no 'type'");
  // The type can be a schema again, as in {"type": {"type": "array", ...}}.
  if (json_byte(&p->at[AVRO_AT_TYPE]) != '"') return avro_parse(s, &p->at[AVRO_AT_TYPE], space);
  AvroName kind = avro_text_at(s, p, AVRO_AT_TYPE);
  AvroType *type;
  if (avro_is(kind, "record") || avro_is(kind, "error") || avro_is(kind, "enum") || avro_is(kind, "fixed")) {
    type = avro_new(s, sizeof *type);
    type->kind = avro_is(kind, "enum") ? AVRO_ENUM : avro_is(kind, "fixed") ? AVRO_FIXED : AVRO_RECORD;
    AvroName name = avro_text_at(s, p, AVRO_AT_NAME), inside = p->has[AVRO_AT_SPACE] ? avro_text_at(s, p, AVRO_AT_SPACE) : space;
    type->name = avro_full(s, name, inside);
    if (s->problem[0] != 0) return NULL;
    if (!avro_is_name(type->name, true)) return avro_wrong(s, "the %s '%.*s' has a name that Avro doesn't allow", avro_kinds[type->kind], AVRO_SHOW(type->name));
    if (avro_find(s, type->name) != NULL) return avro_wrong(s, "two types have the name '%.*s'", AVRO_SHOW(type->name));
    space = (AvroName){type->name.bytes, type->name.length - avro_short(type->name).length};
    if (space.length > 0) space.length--;
    if (p->has[AVRO_AT_ALIASES]) avro_names(s, p->at[AVRO_AT_ALIASES], space, &type->aliases, &type->alias_count);
    if (s->named_count == s->named_capacity) {
      s->named_capacity = s->named_capacity * 2 + 8;
      s->named = realloc(s->named, sizeof *s->named * (size_t)s->named_capacity);
      if (s->named == NULL) out_of_memory();
    }
    s->named[s->named_count++] = type;
    if (type->kind == AVRO_FIXED) {
      if (!p->has[AVRO_AT_SIZE]) avro_wrong(s, "the fixed '%.*s' has no size", AVRO_SHOW(type->name));
      type->count = avro_number_at(s, p, AVRO_AT_SIZE, 0);
    } else if (type->kind == AVRO_ENUM) {
      avro_symbols(s, type, p);
    } else {
      type->tag = avro_text_at(s, p, AVRO_AT_TAG);
      type->label = p->has[AVRO_AT_CASE] ? avro_text_at(s, p, AVRO_AT_CASE) : avro_short(type->name);
      type->is_tuple = p->has[AVRO_AT_TUPLE] && json_byte(&p->at[AVRO_AT_TUPLE]) == 't';
      if (!p->has[AVRO_AT_FIELDS]) avro_wrong(s, "the record '%.*s' has no fields", AVRO_SHOW(type->name));
      else avro_fields(s, type, &p->at[AVRO_AT_FIELDS], space);
    }
  } else if (avro_is(kind, "array") || avro_is(kind, "map")) {
    bool is_map = avro_is(kind, "map");
    AvroKey key = is_map ? AVRO_AT_VALUES : AVRO_AT_ITEMS;
    if (!p->has[key]) return avro_wrong(s, "%s has no '%s'", is_map ? "a map" : "an array", avro_keys[key]);
    type = avro_new(s, sizeof *type);
    type->kind = is_map ? AVRO_MAP : AVRO_ARRAY;
    type->types = avro_new(s, sizeof *type->types);
    type->types[0] = avro_parse(s, &p->at[key], space);
  } else {
    type = avro_named(s, kind, space);
    // This is a name of another type, and what else stands here doesn't change that.
    if (type == NULL || type->kind > AVRO_STRING) return type;
  }
  avro_logical(s, type, p);
  type->is_done = true;
  return type;
}

static AvroType *avro_parse(AvroSchema *s, JsonReader *r, AvroName space) {
  if (s->problem[0] != 0) return NULL;
  r->at = json_spaces(r->at, r->end);
  if (json_byte(r) == '"') {
    AvroName name = avro_text(s, r);
    return r->problem ? NULL : avro_named(s, name, space);
  }
  if (json_byte(r) == '{') {
    AvroPlaces *p = malloc(sizeof *p);
    if (p == NULL) out_of_memory();
    AvroType *type = avro_object(s, r, space, p);
    free(p);
    return s->problem[0] == 0 ? type : NULL;
  }
  if (json_byte(r) != '[') return avro_wrong(s, "a schema has to be a text, a list or an object");
  AvroType *type = avro_new(s, sizeof *type);
  type->kind = AVRO_UNION;
  if (json_begin(r, '[')) while (json_next(r, ']')) {
    AvroType *one = avro_parse(s, r, space);
    if (one == NULL) return NULL;
    if (one->kind == AVRO_UNION) return avro_wrong(s, "a union can't have another union directly in it");
    for (int32_t i = 0; i < type->count; i++) {
      bool is_twice = one->kind == type->types[i]->kind && (one->name.length == 0 || avro_same(one->name, type->types[i]->name));
      if (is_twice) return avro_wrong(s, "a union has the type '%s' twice", avro_kinds[one->kind]);
    }
    AVRO_ADD(s, type->types, type->count, one);
  }
  type->is_done = true;
  return type;
}

static AvroSchema *avro_open(const char *text, int32_t length) {
  AvroSchema *s = calloc(1, sizeof *s);
  if (s == NULL || (s->text = malloc((size_t)length + 1)) == NULL) out_of_memory();
  memcpy(s->text, text, (size_t)length);
  s->text[length] = 0;
  s->length = length;
  JsonReader r = {0};
  json_open(&r, s->text, s->text + length, 200, false, true);
  if (!is_utf8((const unsigned char *)text, length)) {
    avro_wrong(s, "the schema is not a text in UTF-8");
    return s;
  }
  // Looks at all of the JSON first. Afterwards, only its meaning can be wrong.
  JsonReader all = r;
  avro_skip(&all);
  all.at = json_spaces(all.at, all.end);
  if (all.problem || all.at < all.end) {
    const char *place = all.problem ? all.place : all.at;
    int line = 1, column = 1;
    for (const char *at = s->text; at < place; at++)
      if (*at == '\n') {
        line++;
        column = 1;
      } else if ((*at & 0xc0) != 0x80) column++;
    avro_wrong(s, "the schema is not right JSON (line %d, column %d)", line, column);
    return s;
  }
  s->root = avro_parse(s, &r, (AvroName){"", 0});
  if (s->root == NULL) avro_wrong(s, "the schema is damaged");
  return s;
}

// Keeps the schemas and pairs of them that were used. There is a limit, because a server could see any number of them.

enum { AVRO_KEPT = 256 };

typedef struct {
  uint64_t hash;
  AvroSchema *schema;
} AvroKept;

static struct {
  pthread_rwlock_t lock;
  AvroKept schemas[AVRO_KEPT * 2];
  int32_t count;
} avro_cache = {.lock = PTHREAD_RWLOCK_INITIALIZER};

// Has to be given back with `avro_done`.
static AvroSchema *avro_schema(const char *text, int32_t length) {
  uint64_t hash = hash_of(text, (uint64_t)length);
  uint32_t place = (uint32_t)hash % (AVRO_KEPT * 2);
  AvroSchema *found = NULL;
  pthread_rwlock_rdlock(&avro_cache.lock);
  for (; found == NULL && avro_cache.schemas[place].schema != NULL; place = (place + 1) % (AVRO_KEPT * 2)) {
    AvroSchema *one = avro_cache.schemas[place].schema;
    if (avro_cache.schemas[place].hash == hash && one->length == length && memcmp(one->text, text, (size_t)length) == 0) found = one;
  }
  pthread_rwlock_unlock(&avro_cache.lock);
  if (found != NULL) return found;
  AvroSchema *made = avro_open(text, length);
  if (made->problem[0] != 0) return made;
  pthread_rwlock_wrlock(&avro_cache.lock);
  if (avro_cache.count < AVRO_KEPT) {
    // Another thread could have added the same one in the meantime. Then both stay.
    place = (uint32_t)hash % (AVRO_KEPT * 2);
    while (avro_cache.schemas[place].schema != NULL) place = (place + 1) % (AVRO_KEPT * 2);
    made->is_kept = true;
    avro_cache.schemas[place] = (AvroKept){hash, made};
    avro_cache.count++;
  }
  pthread_rwlock_unlock(&avro_cache.lock);
  return made;
}

static void avro_done(AvroSchema *s) {
  if (!s->is_kept) avro_free(s);
}

// The one form that all equal schemas share, 'Parsing Canonical Form' in the specification. Names in a schema have
// no characters that would need an escape.

static void avro_put_name(AvroName name) {
  put_char('"');
  put(name.bytes, (size_t)name.length);
  put_char('"');
}

static void avro_put_canonical(const AvroType *type, const AvroType **written, int32_t *count) {
  if (type->name.length > 0) {
    for (int32_t i = 0; i < *count; i++)
      if (written[i] == type) {
        avro_put_name(type->name);
        return;
      }
    written[(*count)++] = type;
  }
  char number[24];
  switch (type->kind) {
    case AVRO_UNION:
      put_char('[');
      for (int32_t i = 0; i < type->count; i++) {
        if (i > 0) put_char(',');
        avro_put_canonical(type->types[i], written, count);
      }
      put_char(']');
      break;
    case AVRO_ARRAY: case AVRO_MAP:
      put_text(type->kind == AVRO_MAP ? "{\"type\":\"map\",\"values\":" : "{\"type\":\"array\",\"items\":");
      avro_put_canonical(type->types[0], written, count);
      put_char('}');
      break;
    case AVRO_RECORD:
      put_text("{\"name\":");
      avro_put_name(type->name);
      put_text(",\"type\":\"record\",\"fields\":[");
      for (int32_t i = 0; i < type->count; i++) {
        put_text(i > 0 ? ",{\"name\":" : "{\"name\":");
        avro_put_name(type->fields[i].name);
        put_text(",\"type\":");
        avro_put_canonical(type->fields[i].type, written, count);
        put_char('}');
      }
      put_text("]}");
      break;
    case AVRO_ENUM:
      put_text("{\"name\":");
      avro_put_name(type->name);
      put_text(",\"type\":\"enum\",\"symbols\":[");
      for (int32_t i = 0; i < type->count; i++) {
        if (i > 0) put_char(',');
        avro_put_name(type->symbols[i]);
      }
      put_text("]}");
      break;
    case AVRO_FIXED:
      put_text("{\"name\":");
      avro_put_name(type->name);
      snprintf(number, sizeof number, "%d", type->count);
      put_text(",\"type\":\"fixed\",\"size\":");
      put_text(number);
      put_char('}');
      break;
    default:
      put_char('"');
      put_text(avro_kinds[type->kind]);
      put_char('"');
  }
}

static void avro_canonical(const AvroSchema *s) {
  const AvroType **written = malloc(sizeof *written * (size_t)(s->named_count + 1));
  if (written == NULL) out_of_memory();
  int32_t count = 0;
  avro_put_canonical(s->root, written, &count);
  free(written);
}

// Returns an empty text, or what is wrong.
Text *jez_avro_check(const Text *text) {
  AvroSchema *s = avro_schema(text->bytes, text->length);
  Text *result = text_of(s->problem, (int64_t)strlen(s->problem));
  avro_done(s);
  return result;
}

Text *jez_avro_canonical(const Text *text) {
  AvroSchema *s = avro_schema(text->bytes, text->length);
  jez_begin_text();
  if (s->problem[0] == 0) avro_canonical(s);
  avro_done(s);
  return jez_end_text();
}

// The checksum 'CRC-64-AVRO' of a canonical form.
int64_t jez_avro_fingerprint(const Text *canonical) {
  const uint64_t empty = 0xc15d213aa4d7a795;
  uint64_t result = empty;
  for (int32_t i = 0; i < canonical->length; i++) {
    result ^= (unsigned char)canonical->bytes[i];
    for (int bit = 0; bit < 8; bit++) result = result >> 1 ^ (empty & -(result & 1));
  }
  return (int64_t)result;
}
