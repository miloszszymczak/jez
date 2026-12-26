// Reads HOCON into a tree. It uses the memory, the buffer and 'yaml_fail' of the parser for YAML.
//
// A key can be there several times, so each has all its values in order, the last of which counts most. What they give
// together is only found in 'resolver.c'.

typedef enum { HOCON_SCALAR, HOCON_LIST, HOCON_OBJECT, HOCON_REFERENCE, HOCON_JOINED, HOCON_BELOW } HoconKind;

typedef struct HoconNode HoconNode;
typedef struct HoconShape HoconShape;

typedef struct HoconSource {
  const char *name;  // the path of the file, or NULL
  const char *text;
  int32_t length;
} HoconSource;

typedef struct HoconPath {
  struct HoconPath *parent;
  const char *name;
  int32_t length;
} HoconPath;

// All values that a key has.
typedef struct {
  const char *name;
  int32_t length, count, room;
  uint32_t hash;
  HoconNode **values;
} HoconField;

// One place in the text that sets a key, for changes of the text.
typedef struct HoconPlace {
  struct HoconPlace *next;
  HoconPath *path;  // from the object that it is in
  HoconNode *value;
  int32_t mark, separator, after, end;
} HoconPlace;

struct HoconNode {
  HoconKind kind;
  char type;  // of a scalar: '"' quoted, 'a' unquoted, ' ' space between others, '1' a number, 't', 'f' or '0' for null
  bool is_open;     // it is being looked up
  bool is_around;   // a reference inside of it is being looked up
  bool is_written;  // its value is being written
  bool is_optional, has_braces;
  const HoconSource *source;
  int32_t at, end, column;
  const char *text;  // of a scalar
  int32_t length, count, room;
  HoconNode **items;  // of a list, or the pieces of what stands next to each other
  HoconField *fields;
  int32_t *slots;  // of a table with the places of the fields, if there are many
  int32_t slot_count;
  HoconPlace *first_place, *last_place;
  HoconPath *path;    // what a reference is about
  int32_t skipped;    // how many names at its start come from the place of an 'include'
  HoconNode *local;   // the file of a reference that was included inside of a list
  HoconShape *shape;  // what it gives, once that is known
  HoconNode *holder;  // the object or the list that it is in
  int64_t stamp;      // the last search that has seen it
};

typedef struct {
  YamlParser *p;
  const HoconSource *source;  // also where a mistake is
  HoconPath *path;   // of what is being read, or NULL at the start
  int32_t skipped;   // how much of it comes from an 'include'
  HoconNode *local;
  bool is_in_list, has_files, is_only_text;
  int32_t includes;
  int64_t read;      // the bytes of all files
  int64_t limit;
} HoconParser;

_Noreturn static void hocon_fail(HoconParser *h, int32_t at, const char *format, ...) {
  char text[256];
  va_list arguments;
  va_start(arguments, format);
  vsnprintf(text, sizeof text, format, arguments);
  va_end(arguments);
  yaml_fail(h->p, at, "%s", text);
}

static inline char hocon_byte(const HoconParser *h, int32_t at) { return at < h->p->end ? h->p->text[at] : 0; }

// The bytes of a space here that is no end of a line, or 0. Unicode has many.
static int32_t hocon_space(const HoconParser *h, int32_t at) {
  unsigned char c = (unsigned char)hocon_byte(h, at);
  if (c == ' ' || c == '\t' || c == '\r' || c == 11 || c == 12 || (c >= 28 && c <= 31)) return 1;
  if (c < 0xC2) return 0;
  unsigned char second = (unsigned char)hocon_byte(h, at + 1), third = (unsigned char)hocon_byte(h, at + 2);
  if (c == 0xC2) return second == 0xA0 ? 2 : 0;
  bool is_space = (c == 0xE1 && second == 0x9A && third == 0x80) || (c == 0xE2 && second == 0x80 && (third <= 0x8A || third == 0xA8 || third == 0xA9 || third == 0xAF)) ||
                  (c == 0xE2 && second == 0x81 && third == 0x9F) || (c == 0xE3 && second == 0x80 && third == 0x80) || (c == 0xEF && second == 0xBB && third == 0xBF);
  return is_space ? 3 : 0;
}

static bool hocon_is_comment(const HoconParser *h, int32_t at) { return hocon_byte(h, at) == '#' || (hocon_byte(h, at) == '/' && hocon_byte(h, at + 1) == '/'); }

// Goes over spaces and a comment in this line.
static void hocon_blanks(HoconParser *h) {
  YamlParser *p = h->p;
  for (int32_t size; (size = hocon_space(h, p->at)) > 0;) p->at += size;
  if (hocon_is_comment(h, p->at))
    while (p->at < p->end && p->text[p->at] != '\n') p->at++;
}

static void hocon_lines(HoconParser *h) {
  hocon_blanks(h);
  while (hocon_byte(h, h->p->at) == '\n') {
    h->p->line = ++h->p->at;
    hocon_blanks(h);
  }
}

static HoconNode *hocon_node(HoconParser *h, HoconKind kind, int32_t at) {
  HoconNode *node = yaml_memory(h->p, sizeof *node);
  *node = (HoconNode){.kind = kind, .source = h->source, .at = at, .end = at, .text = ""};
  return node;
}

static void hocon_add(YamlParser *p, HoconNode *node, HoconNode *item) {
  if (node->count == node->room) {
    node->room = node->room * 2 + 4;
    HoconNode **items = yaml_memory(p, (size_t)node->room * sizeof *items);
    if (node->count > 0) memcpy(items, node->items, (size_t)node->count * sizeof *items);
    node->items = items;
  }
  item->holder = node;
  node->items[node->count++] = item;
}

// The fields of an object

static uint32_t hocon_hash(const char *name, int32_t length) {
  uint64_t hash = 14695981039346656037u;
  for (int32_t i = 0; i < length; i++) hash = (hash ^ (unsigned char)name[i]) * 1099511628211u;
  return (uint32_t)(hash ^ hash >> 32);
}

static HoconField *hocon_find(const HoconNode *object, const char *name, int32_t length) {
  uint32_t hash = hocon_hash(name, length);
  if (object->slots == NULL) {
    for (int32_t i = 0; i < object->count; i++) {
      HoconField *field = &object->fields[i];
      if (field->hash == hash && field->length == length && memcmp(field->name, name, (size_t)length) == 0) return field;
    }
    return NULL;
  }
  for (uint32_t at = hash & (uint32_t)(object->slot_count - 1); object->slots[at] >= 0; at = (at + 1) & (uint32_t)(object->slot_count - 1)) {
    HoconField *field = &object->fields[object->slots[at]];
    if (field->hash == hash && field->length == length && memcmp(field->name, name, (size_t)length) == 0) return field;
  }
  return NULL;
}

static HoconField *hocon_field(YamlParser *p, HoconNode *object, const char *name, int32_t length) {
  HoconField *found = hocon_find(object, name, length);
  if (found != NULL) return found;
  if (object->count == object->room) {
    object->room = object->room * 2 + 4;
    HoconField *fields = yaml_memory(p, (size_t)object->room * sizeof *fields);
    if (object->count > 0) memcpy(fields, object->fields, (size_t)object->count * sizeof *fields);
    object->fields = fields;
  }
  HoconField *field = &object->fields[object->count++];
  *field = (HoconField){.name = name, .length = length, .hash = hocon_hash(name, length)};
  if (object->count > 16) {
    bool is_new = object->count * 2 > object->slot_count;
    if (is_new) {
      object->slot_count = object->slot_count == 0 ? 64 : object->slot_count * 2;
      object->slots = yaml_memory(p, (size_t)object->slot_count * sizeof *object->slots);
      memset(object->slots, 0xFF, (size_t)object->slot_count * sizeof *object->slots);
    }
    for (int32_t i = is_new ? 0 : object->count - 1; i < object->count; i++) {
      uint32_t at = object->fields[i].hash & (uint32_t)(object->slot_count - 1);
      while (object->slots[at] >= 0) at = (at + 1) & (uint32_t)(object->slot_count - 1);
      object->slots[at] = i;
    }
  }
  return field;
}

static void hocon_put_value(YamlParser *p, HoconNode *object, HoconField *field, HoconNode *value) {
  value->holder = object;
  if (field->count == field->room) {
    field->room = field->room * 3 + 1;
    HoconNode **values = yaml_memory(p, (size_t)field->room * sizeof *values);
    if (field->count > 0) memcpy(values, field->values, (size_t)field->count * sizeof *values);
    field->values = values;
  }
  field->values[field->count++] = value;
}

// Scalars

static YamlType hocon_type_of(const char *text, int32_t length) {
  // Numbers are the same as in YAML, except for '.5', '+1' and those with another base.
  char c = text[0];
  if (c != '-' && !yaml_is_digit(c)) return YAML_TEXT;
  YamlType type = yaml_type_of(text, length);
  return type == YAML_WHOLE || type == YAML_DECIMAL ? type : YAML_TEXT;
}

static bool hocon_is_reserved(char c) { return c != 0 && strchr("$\"{}[]:=,+#`^?!@*&\\", c) != NULL; }

// Quoted text goes into the buffer.
static void hocon_quoted(HoconParser *h) {
  YamlParser *p = h->p;
  int32_t start = p->at;
  if (hocon_byte(h, start + 1) == '"' && hocon_byte(h, start + 2) == '"') {
    int32_t from = p->at += 3;
    while (true) {
      if (p->at >= p->end) hocon_fail(h, start, "this text has no closing '\"\"\"'");
      if (p->text[p->at] == '"' && hocon_byte(h, p->at + 1) == '"' && hocon_byte(h, p->at + 2) == '"') break;
      if (p->text[p->at++] == '\n') p->line = p->at;
    }
    // More quotes belong to the text.
    int32_t to = p->at;
    p->at += 3;
    while (hocon_byte(h, p->at) == '"') p->at++, to++;
    yaml_put(&p->buffer, p->text + from, (size_t)(to - from));
    return;
  }
  p->at++;
  while (true) {
    int32_t from = p->at;
    while (p->at < p->end && p->text[p->at] != '"' && p->text[p->at] != '\\' && (unsigned char)p->text[p->at] >= ' ') p->at++;
    yaml_put(&p->buffer, p->text + from, (size_t)(p->at - from));
    char c = hocon_byte(h, p->at);
    if (p->at >= p->end || c == '\n') hocon_fail(h, start, "this text has no closing quote. One with several lines needs '\"\"\"'");
    if (c == '"') break;
    if (c != '\\') hocon_fail(h, p->at, "a control character can only be there as an escape");
    int32_t place = p->at;
    c = hocon_byte(h, p->at + 1);
    p->at += 2;
    if (c == 'u') {
      uint32_t code = yaml_escaped_pair(p);
      if (code >= 0xD800 && code < 0xE000) hocon_fail(h, place, "there is no such character");
      yaml_put_code(&p->buffer, code);
      continue;
    }
    const char *names = "\"\\/bfnrt", *found = c == 0 ? NULL : strchr(names, c);
    if (found == NULL) hocon_fail(h, place, "this escape has no meaning. For a backslash, write '\\\\'");
    yaml_put_char(&p->buffer, "\"\\/\b\f\n\r\t"[found - names]);
  }
  p->at++;
}

// Goes over text without quotes and without spaces.
static void hocon_unquoted(HoconParser *h) {
  YamlParser *p = h->p;
  while (p->at < p->end) {
    char c = p->text[p->at];
    if (hocon_is_reserved(c) || c == '\n' || hocon_is_comment(h, p->at) || hocon_space(h, p->at) > 0) return;
    p->at++;
  }
}

// Reads the names of a path, up to a character that can't be in one.
static HoconPath *hocon_path(HoconParser *h, HoconPath *parent) {
  YamlParser *p = h->p;
  int32_t start = p->at;
  bool has_quotes = false;
  size_t kept = 0;  // spaces behind this are dropped at the end
  p->buffer.size = 0;
  while (true) {
    int32_t from = p->at;
    for (int32_t size; (size = hocon_space(h, p->at)) > 0;) p->at += size;
    if (p->at > from && !(p->buffer.size == 0 && !has_quotes && from == start)) yaml_put(&p->buffer, p->text + from, (size_t)(p->at - from));
    char c = hocon_byte(h, p->at);
    if (c == '"') {
      hocon_quoted(h);
      has_quotes = true;
      kept = p->buffer.size;
      continue;
    }
    from = p->at;
    hocon_unquoted(h);
    if (p->at == from) break;
    for (int32_t i = from; i <= p->at; i++) {
      if (i < p->at && p->text[i] != '.') continue;
      yaml_put(&p->buffer, p->text + from, (size_t)(i - from));
      kept = p->buffer.size;
      if (i == p->at) break;
      if (p->buffer.size == 0 && !has_quotes) hocon_fail(h, i, "a name is missing before this '.'. An empty one needs quotes");
      HoconPath *made = yaml_memory(p, sizeof *made);
      *made = (HoconPath){parent, yaml_kept(p, p->buffer.bytes, p->buffer.size), (int32_t)p->buffer.size};
      parent = made;
      p->buffer.size = kept = 0;
      has_quotes = false;
      from = i + 1;
    }
  }
  if (kept == 0 && !has_quotes) hocon_fail(h, p->at, p->at > start && p->text[p->at - 1] == '.' ? "a name is missing behind the '.'. An empty one needs quotes" : "expected a key");
  HoconPath *made = yaml_memory(p, sizeof *made);
  *made = (HoconPath){parent, yaml_kept(p, p->buffer.bytes == NULL ? "" : p->buffer.bytes, kept), (int32_t)kept};
  return made;
}

// Values

static HoconNode *hocon_object(HoconParser *h, bool has_braces);

static HoconNode *hocon_reference(HoconParser *h) {
  YamlParser *p = h->p;
  HoconNode *node = hocon_node(h, HOCON_REFERENCE, p->at);
  if (hocon_byte(h, p->at + 1) != '{') hocon_fail(h, p->at, "a '$' outside of quotes needs a '{' behind it");
  p->at += 2;
  if (hocon_byte(h, p->at) == '?') {
    node->is_optional = true;
    p->at++;
  }
  HoconPath *before = NULL;
  if (h->local != NULL) node->local = h->local;
  else if (h->skipped > 0) {
    // The path of the 'include' comes first.
    before = h->path;
    int32_t depth = 0;
    for (const HoconPath *at = before; at != NULL; at = at->parent) depth++;
    for (; depth > h->skipped; depth--) before = before->parent;
    node->skipped = h->skipped;
  }
  node->path = hocon_path(h, before);
  if (hocon_byte(h, p->at) != '}') hocon_fail(h, p->at, "expected a '}' behind the path");
  node->end = ++p->at;
  return node;
}

static HoconNode *hocon_value(HoconParser *h);

static HoconNode *hocon_list(HoconParser *h) {
  YamlParser *p = h->p;
  int32_t start = p->at++;
  HoconNode *list = hocon_node(h, HOCON_LIST, start);
  list->has_braces = true;
  bool was_in_list = h->is_in_list;
  h->is_in_list = true;
  yaml_enter(p, start);
  hocon_lines(h);
  while (hocon_byte(h, p->at) != ']') {
    if (p->at >= p->end) hocon_fail(h, start, "this '[' has no ']'");
    if (p->text[p->at] == ',') hocon_fail(h, p->at, "expected a value or ']', found ','");
    hocon_add(p, list, hocon_value(h));
    int32_t line = p->line;
    hocon_lines(h);
    if (hocon_byte(h, p->at) == ',') {
      p->at++;
      hocon_lines(h);
    } else if (p->line == line && p->at < p->end && p->text[p->at] != ']') hocon_fail(h, p->at, "expected ',' or ']', found '%c'", p->text[p->at]);
  }
  list->end = ++p->at;
  p->depth--;
  h->is_in_list = was_in_list;
  return list;
}

// Everything in this line up to a comma, a closing bracket or a comment.
static HoconNode *hocon_value(HoconParser *h) {
  YamlParser *p = h->p;
  HoconNode *joined = hocon_node(h, HOCON_JOINED, p->at);
  while (true) {
    int32_t from = p->at;
    char c = hocon_byte(h, from);
    HoconNode *piece;
    if (c == '{') piece = hocon_object(h, true);
    else if (c == '[') piece = hocon_list(h);
    else if (c == '$') piece = hocon_reference(h);
    else {
      piece = hocon_node(h, HOCON_SCALAR, from);
      if (c == '"') {
        p->buffer.size = 0;
        hocon_quoted(h);
        piece->type = '"';
        piece->length = (int32_t)p->buffer.size;
        piece->text = yaml_kept(p, p->buffer.bytes == NULL ? "" : p->buffer.bytes, p->buffer.size);
      } else {
        // '1e+30' is the only place for a '+' without quotes.
        int32_t number = from;
        while (number < p->end && p->text[number] != 0 && strchr("0123456789eE+-.", p->text[number]) != NULL) number++;
        if (number > from && memchr(p->text + from, '+', (size_t)(number - from)) != NULL && hocon_type_of(p->text + from, number - from) != YAML_TEXT) p->at = number;
        else hocon_unquoted(h);
        if (p->at == from) {
          if (c == 0 && from >= p->end) hocon_fail(h, from, "expected a value");
          if (c == '\n' || c == ',' || c == '}' || c == ']' || c == '#' || c == '/') hocon_fail(h, from, "expected a value");
          hocon_fail(h, from, "a text with '%c' needs quotes", c);
        }
        piece->text = p->text + from;
        piece->length = p->at - from;
        piece->type = yaml_is_one_of(piece->text, piece->length, "true") ? 't' : yaml_is_one_of(piece->text, piece->length, "false") ? 'f' : yaml_is_one_of(piece->text, piece->length, "null") ? '0'
                    : hocon_type_of(piece->text, piece->length) != YAML_TEXT ? '1' : 'a';
      }
    }
    piece->end = p->at;
    hocon_add(p, joined, piece);
    int32_t space = p->at;
    for (int32_t size; (size = hocon_space(h, p->at)) > 0;) p->at += size;
    c = hocon_byte(h, p->at);
    if (c == 0 || c == '\n' || c == ',' || c == '}' || c == ']' || hocon_is_comment(h, p->at)) {
      p->at = space;
      break;
    }
    if (hocon_is_reserved(c) && c != '{' && c != '[' && c != '$' && c != '"') hocon_fail(h, p->at, "a text with '%c' needs quotes", c);
    if (p->at > space) {
      piece = hocon_node(h, HOCON_SCALAR, space);
      piece->type = ' ';
      piece->text = p->text + space;
      piece->length = p->at - space;
      hocon_add(p, joined, piece);
    }
  }
  joined->end = p->at;
  return joined->count == 1 ? joined->items[0] : joined;
}

// Files

static HoconNode *hocon_file(HoconParser *h, HoconSource *source);

// Reads a file into the memory of the parser. Returns NULL if there is none.
static HoconSource *hocon_open(HoconParser *h, const char *name, int32_t at) {
  FILE *file = fopen(name, "rb");
  if (file == NULL) {
    if (errno == ENOENT || errno == ENOTDIR) return NULL;
    hocon_fail(h, at, "can't read '%.150s': %s", name, strerror(errno));
  }
  // Nothing in this loop can fail except for the limit, which closes the file first.
  YamlBuffer *buffer = &h->p->buffer;
  buffer->size = 0;
  char part[16384];
  size_t size;
  while ((size = fread(part, 1, sizeof part, file)) > 0) {
    yaml_put(buffer, part, size);
    if ((h->read += (int64_t)size) > h->limit) {
      fclose(file);
      hocon_fail(h, at, "the text and its files have more than %lld bytes", (long long)h->limit);
    }
  }
  int problem = ferror(file) ? errno : 0;
  fclose(file);
  if (problem != 0) hocon_fail(h, at, "can't read '%.150s': %s", name, strerror(problem));
  if (!is_utf8((const unsigned char *)buffer->bytes, (int32_t)buffer->size)) hocon_fail(h, at, "'%.150s' is not a text in UTF-8", name);
  HoconSource *source = yaml_memory(h->p, sizeof *source);
  *source = (HoconSource){yaml_kept(h->p, name, strlen(name)), yaml_kept(h->p, buffer->bytes == NULL ? "" : buffer->bytes, buffer->size), (int32_t)buffer->size};
  return source;
}

static void hocon_merge_file(HoconParser *h, HoconNode *object, HoconSource *source, int32_t at) {
  if (++h->includes > 100) hocon_fail(h, at, "more than 100 files are included in each other");
  HoconNode *root = hocon_file(h, source);
  h->includes--;
  if (root->kind != HOCON_OBJECT) hocon_fail(h, at, "'%.150s' has a list, and an 'include' needs an object", source->name);
  for (int32_t i = 0; i < root->count; i++) {
    HoconField *field = hocon_field(h->p, object, root->fields[i].name, root->fields[i].length);
    for (int32_t j = 0; j < root->fields[i].count; j++) hocon_put_value(h->p, object, field, root->fields[i].values[j]);
  }
}

// Tries a name with an ending. Returns whether there is such a file.
static bool hocon_try_file(HoconParser *h, HoconNode *object, const char *folder, size_t folder_length, const char *name, const char *ending, int32_t at) {
  size_t length = strlen(name);
  char *path = yaml_memory(h->p, folder_length + length + 8);
  memcpy(path, folder, folder_length);
  memcpy(path + folder_length, name, length);
  strcpy(path + folder_length + length, ending);
  HoconSource *source = hocon_open(h, path, at);
  if (source != NULL) hocon_merge_file(h, object, source, at);
  return source != NULL;
}

static bool hocon_word(HoconParser *h, const char *word) {
  size_t length = strlen(word);
  if ((size_t)(h->p->end - h->p->at) < length || memcmp(h->p->text + h->p->at, word, length) != 0) return false;
  h->p->at += (int32_t)length;
  return true;
}

static void hocon_include(HoconParser *h, HoconNode *object) {
  YamlParser *p = h->p;
  int32_t start = p->at;
  p->at += 7;
  hocon_blanks(h);
  int32_t closing = 0;
  bool is_required = false;
  if (hocon_word(h, "required(")) {
    is_required = true;
    closing++;
    hocon_blanks(h);
  }
  int32_t place = p->at;
  if (hocon_word(h, "file(")) {
    closing++;
    hocon_blanks(h);
  } else if (hocon_word(h, "url(")) hocon_fail(h, place, "a file from a URL can't be included");
  else if (hocon_word(h, "classpath(")) hocon_fail(h, place, "there is no classpath here. Use the name of a file");
  if (hocon_byte(h, p->at) != '"') hocon_fail(h, p->at, "'include' needs the name of a file in quotes. A key with this name needs quotes too");
  p->buffer.size = 0;
  hocon_quoted(h);
  if (p->buffer.size == 0 || memchr(p->buffer.bytes, 0, p->buffer.size) != NULL) hocon_fail(h, place, "this can't be the name of a file");
  const char *name = yaml_kept(p, p->buffer.bytes, p->buffer.size);
  for (; closing > 0; closing--) {
    hocon_blanks(h);
    if (hocon_byte(h, p->at) != ')') hocon_fail(h, p->at, "expected a ')'");
    p->at++;
  }
  if (h->is_only_text) return;
  if (!h->has_files) hocon_fail(h, start, "this text can't include files. 'Hocon.load' and 'folder' allow it");
  if (strstr(name, "://") != NULL) hocon_fail(h, place, "a file from a URL can't be included");
  const char *folder = h->source->name, *slash = strrchr(folder, '/');
  size_t folder_length = slash == NULL || name[0] == '/' ? 0 : (size_t)(slash + 1 - folder), length = strlen(name);
  bool is_found;
  if (length > 11 && strcmp(name + length - 11, ".properties") == 0) hocon_fail(h, place, "a file with '.properties' can't be included");
  if ((length > 5 && strcmp(name + length - 5, ".conf") == 0) || (length > 5 && strcmp(name + length - 5, ".json") == 0)) is_found = hocon_try_file(h, object, folder, folder_length, name, "", place);
  else {
    // The last one counts most.
    is_found = hocon_try_file(h, object, folder, folder_length, name, ".json", place);
    is_found = hocon_try_file(h, object, folder, folder_length, name, ".conf", place) || is_found;
  }
  if (is_required && !is_found) hocon_fail(h, place, "there is no file '%.150s'", name);
}

// Objects

static void hocon_member(HoconParser *h, HoconNode *object) {
  YamlParser *p = h->p;
  int32_t mark = p->at;
  if (p->end - mark >= 7 && memcmp(p->text + mark, "include", 7) == 0 && (hocon_space(h, mark + 7) > 0 || strchr("\"=:{\n", hocon_byte(h, mark + 7)) != NULL)) {
    hocon_include(h, object);
    return;
  }
  char c = hocon_byte(h, mark);
  if (c == ',' || c == ']' || c == '[' || c == '{') hocon_fail(h, mark, "expected a key, found '%c'", c);
  HoconPath *path = hocon_path(h, NULL), *last = path;
  hocon_lines(h);
  int32_t separator = p->at;
  c = hocon_byte(h, separator);
  bool adds = c == '+' && hocon_byte(h, separator + 1) == '=';
  if (c == ':' || c == '=' || adds) {
    p->at += adds ? 2 : 1;
  } else if (c != '{') hocon_fail(h, separator, "expected '=', ':' or '{' behind the key");
  int32_t after = p->at;
  if (c != '{') hocon_lines(h);
  // The names in the right order, and objects for all but the last one.
  int32_t depth = 0;
  for (const HoconPath *at = path; at != NULL; at = at->parent) depth++;
  HoconPath **names = yaml_memory(p, (size_t)depth * sizeof *names);
  for (int32_t i = depth; i-- > 0; last = last->parent) names[i] = last;
  HoconPath *before = h->path;
  for (int32_t i = 0; i < depth; i++) {
    yaml_enter(p, mark);
    HoconPath *longer = yaml_memory(p, sizeof *longer);
    *longer = (HoconPath){h->path, names[i]->name, names[i]->length};
    h->path = longer;
  }
  HoconNode *value = hocon_value(h);
  HoconPlace *place = yaml_memory(p, sizeof *place);
  *place = (HoconPlace){.path = path, .value = value, .mark = mark, .separator = separator, .after = after, .end = value->end};
  if (object->last_place == NULL) object->first_place = place;
  else object->last_place->next = place;
  object->last_place = place;
  if (adds) {
    // 'a += 1' is 'a = ${?a} [1]'. A path can't lead into a list, so what is below is meant there.
    HoconNode *list = hocon_node(h, HOCON_LIST, value->at), *joined = hocon_node(h, HOCON_JOINED, value->at);
    HoconNode *old = hocon_node(h, h->is_in_list ? HOCON_BELOW : HOCON_REFERENCE, mark);
    old->is_optional = true;
    old->path = h->path;
    hocon_add(p, list, value);
    hocon_add(p, joined, old);
    hocon_add(p, joined, list);
    value = joined;
  }
  HoconNode *target = object;
  for (int32_t i = 0; i < depth - 1; i++) {
    HoconNode *inner = hocon_node(h, HOCON_OBJECT, mark);
    hocon_put_value(p, target, hocon_field(p, target, names[i]->name, names[i]->length), inner);
    target = inner;
  }
  hocon_put_value(p, target, hocon_field(p, target, path->name, path->length), value);
  h->path = before;
  p->depth -= depth;
}

static HoconNode *hocon_object(HoconParser *h, bool has_braces) {
  YamlParser *p = h->p;
  int32_t start = p->at;
  HoconNode *object = hocon_node(h, HOCON_OBJECT, start);
  object->has_braces = has_braces;
  if (has_braces) {
    p->at++;
    yaml_enter(p, start);
  }
  hocon_lines(h);
  object->column = -1;
  while (has_braces ? hocon_byte(h, p->at) != '}' : p->at < p->end) {
    if (p->at >= p->end) hocon_fail(h, start, "this '{' has no '}'");
    if (!has_braces && p->text[p->at] == '}') hocon_fail(h, p->at, "this '}' has no '{'");
    if (object->column < 0) object->column = p->at - p->line;
    hocon_member(h, object);
    int32_t line = p->line;
    hocon_lines(h);
    if (hocon_byte(h, p->at) == ',') {
      p->at++;
      hocon_lines(h);
    } else if (p->line == line && p->at < p->end && p->text[p->at] != '}') hocon_fail(h, p->at, "expected ',' or a new line, found '%c'", p->text[p->at]);
  }
  if (has_braces) {
    p->at++;
    p->depth--;
  }
  object->end = p->at;
  return object;
}

// The object or the list of a whole file.
static HoconNode *hocon_file(HoconParser *h, HoconSource *source) {
  YamlParser *p = h->p;
  HoconParser outer = *h;
  const char *text = p->text;
  int32_t at = p->at, end = p->end, line = p->line;
  h->source = source;
  // Paths in the file start at the place of the 'include'.
  h->skipped = 0;
  for (const HoconPath *name = h->path; name != NULL; name = name->parent) h->skipped++;
  p->text = source->text;
  p->at = p->line = 0;
  p->end = source->length;
  for (int32_t i = 0; i < source->length; i++)
    if (source->text[i] == 0) hocon_fail(h, i, "a character with the code 0 can only be there as an escape");
  hocon_lines(h);
  HoconNode *root = hocon_node(h, HOCON_OBJECT, p->at);
  char c = hocon_byte(h, p->at);
  if (outer.is_in_list) {
    // What it is becomes known only below, but references need it now.
    h->local = root;
    h->skipped = 0;
  }
  HoconNode *made = c == '[' ? hocon_list(h) : hocon_object(h, c == '{');
  if (made->kind == HOCON_OBJECT) {
    *root = *made;
    made = root;
  }
  hocon_lines(h);
  if (p->at < p->end) hocon_fail(h, p->at, "nothing can stand behind the last bracket");
  p->text = text;
  p->at = at;
  p->end = end;
  p->line = line;
  outer.read = h->read;
  *h = outer;
  return made;
}
