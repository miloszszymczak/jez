// Reads YAML 1.2.2 into a tree, and turns the tree into JSON for the reader in json.c.
//
// The functions follow the text from left to right and never go back. 'n' is always the
// indentation of what is around a value: -1 for a document, or the column of a map or a list.
// A mistake leaves all functions at once.

#include <setjmp.h>
#include <stdarg.h>

typedef enum { YAML_SCALAR, YAML_LIST, YAML_MAP, YAML_ALIAS } YamlKind;

typedef struct YamlNode YamlNode;
struct YamlNode {
  YamlKind kind;
  char style;  // ':' plain, '\'', '"', '|' or '>' for scalars, '{' for lists and maps in brackets, or 0
  bool is_open;
  bool is_pair;  // 'a: 1' as an element of a list in brackets, without its own
  const char *anchor, *tag, *value;  // the value of a scalar, or the name of an alias
  int32_t anchor_length, tag_length, length;
  // Positions in the text: with its anchor and tag, without them, and the end. 'mark' is where its '-', '?' or key
  // starts, and 'after' the place behind the '-' or ':' that it belongs to.
  int32_t start, content, end, mark, after, column, count;
  YamlNode *first, *last, *next;  // a map has a key and its value in turn
  YamlNode *target;
};

typedef struct YamlBlock {
  struct YamlBlock *next;
  size_t used, size;
  _Alignas(16) char bytes[];
} YamlBlock;

typedef struct YamlAnchor {
  struct YamlAnchor *next;
  YamlNode *node;
} YamlAnchor;

typedef struct YamlHandle {
  struct YamlHandle *next;
  const char *name, *prefix;
  int32_t name_length, prefix_length;
} YamlHandle;

typedef struct YamlDocument {
  struct YamlDocument *next;
  YamlNode *root;
  bool has_start, has_end;
} YamlDocument;

typedef struct {
  char *bytes;
  size_t size, room;
} YamlBuffer;

typedef struct {
  const char *text;
  int32_t at, end, line;  // 'line' is where the current one starts
  int32_t depth, limit;
  YamlBlock *memory;
  YamlBuffer buffer;  // for the scalar that is being read
  YamlAnchor *anchors[256];
  YamlHandle *handles;
  YamlDocument *documents, *last;
  int32_t count;
  jmp_buf stop;
  int32_t problem_at;
  char problem[256];
} YamlParser;

typedef struct {
  const char *anchor, *tag;
  int32_t anchor_length, tag_length, start, end;
  bool exists;
} YamlProperties;

_Noreturn static void yaml_fail(YamlParser *p, int32_t at, const char *format, ...) {
  va_list arguments;
  va_start(arguments, format);
  vsnprintf(p->problem, sizeof p->problem, format, arguments);
  va_end(arguments);
  // A character can be cut off in the middle.
  size_t length = strlen(p->problem);
  if (length == sizeof p->problem - 1) {
    while (length > 0 && (p->problem[length - 1] & 0xC0) == 0x80) length--;
    if (length > 0 && (p->problem[length - 1] & 0x80) != 0) length--;
    p->problem[length] = 0;
  }
  p->problem_at = at;
  longjmp(p->stop, 1);
}

static void *yaml_memory(YamlParser *p, size_t size) {
  size = (size + 15) & ~(size_t)15;
  if (p->memory == NULL || p->memory->size - p->memory->used < size) {
    size_t room = size > 65536 ? size : p->memory == NULL ? 4096 : 65536;
    YamlBlock *block = malloc(sizeof *block + room);
    if (block == NULL) out_of_memory();
    *block = (YamlBlock){.next = p->memory, .size = room};
    p->memory = block;
  }
  void *made = p->memory->bytes + p->memory->used;
  p->memory->used += size;
  return made;
}

static const char *yaml_kept(YamlParser *p, const char *bytes, size_t length) {
  char *made = yaml_memory(p, length + 1);
  memcpy(made, bytes, length);
  made[length] = 0;
  return made;
}

static void yaml_put(YamlBuffer *buffer, const char *bytes, size_t length) {
  if (buffer->room - buffer->size < length) {
    size_t room = buffer->room * 2 + length + 64;
    char *made = realloc(buffer->bytes, room);
    if (made == NULL) out_of_memory();
    buffer->bytes = made;
    buffer->room = room;
  }
  if (length > 0) memcpy(buffer->bytes + buffer->size, bytes, length);
  buffer->size += length;
}

static inline void yaml_put_char(YamlBuffer *buffer, char c) { yaml_put(buffer, &c, 1); }

static void yaml_put_code(YamlBuffer *buffer, uint32_t c) {
  char bytes[4];
  yaml_put(buffer, bytes, encode((int32_t)c, bytes));
}

// Characters

// 0 at the end, which the text itself can't have.
static inline char yaml_byte(const YamlParser *p, int32_t at) { return at < p->end ? p->text[at] : 0; }
static inline bool yaml_is_break(char c) { return c == '\n' || c == '\r'; }
static inline bool yaml_is_blank(char c) { return c == ' ' || c == '\t'; }
static inline bool yaml_is_space(char c) { return yaml_is_blank(c) || yaml_is_break(c) || c == 0; }
static inline bool yaml_is_bracket(char c) { return c == ',' || c == '[' || c == ']' || c == '{' || c == '}'; }

static void yaml_next_line(YamlParser *p) {
  if (p->text[p->at] == '\r' && yaml_byte(p, p->at + 1) == '\n') p->at++;
  p->line = ++p->at;
}

static inline void yaml_blanks(YamlParser *p) {
  while (p->at < p->end && yaml_is_blank(p->text[p->at])) p->at++;
}

// A line with '---' or '...'.
static bool yaml_is_marker(const YamlParser *p, int32_t at) {
  char c = yaml_byte(p, at);
  return at == p->line && (c == '-' || c == '.') && yaml_byte(p, at + 1) == c && yaml_byte(p, at + 2) == c && yaml_is_space(yaml_byte(p, at + 3));
}

// Goes to the next character that is no space and in no comment.
static void yaml_skip(YamlParser *p) {
  while (p->at < p->end) {
    char c = p->text[p->at];
    if (yaml_is_blank(c)) p->at++;
    else if (yaml_is_break(c)) yaml_next_line(p);
    else if (c == '#' && (p->at == p->line || yaml_is_blank(p->text[p->at - 1])))
      while (p->at < p->end && !yaml_is_break(p->text[p->at])) p->at++;
    else return;
  }
}

static inline int32_t yaml_spaces(const YamlParser *p) {
  int32_t at = p->line;
  while (at < p->at && p->text[at] == ' ') at++;
  return at - p->line;
}

// Whether there is only space before this place in its line.
static inline bool yaml_is_fresh(const YamlParser *p) {
  int32_t at = p->line;
  while (at < p->at && yaml_is_blank(p->text[at])) at++;
  return at == p->at;
}

static bool yaml_has_tab_before(const YamlParser *p, int32_t at) {
  while (at > p->line && yaml_is_blank(p->text[at - 1]))
    if (p->text[--at] == '\t') return true;
  return false;
}

static inline bool yaml_is_done(const YamlParser *p) { return p->at >= p->end || yaml_is_marker(p, p->at); }

// '-', '?' or ':' with a space behind it.
static inline bool yaml_is_sign(const YamlParser *p, char sign) { return yaml_byte(p, p->at) == sign && yaml_is_space(yaml_byte(p, p->at + 1)); }

static void yaml_check_characters(YamlParser *p) {
  const unsigned char *text = (const unsigned char *)p->text;
  for (int32_t i = 0; i < p->end; i++) {
    unsigned char c = text[i];
    bool is_wrong = c < ' ' ? c != '\t' && c != '\n' && c != '\r' : c == 0x7F;
    if (c == 0xC2) is_wrong = text[i + 1] < 0xA0 && text[i + 1] != 0x85;
    if (c == 0xEF && text[i + 1] == 0xBF) is_wrong = text[i + 2] >= 0xBE;
    if (is_wrong) yaml_fail(p, i, "a control character can only be there as an escape in double quotes");
  }
}

// Nodes

static void yaml_enter(YamlParser *p, int32_t at) {
  if (++p->depth > p->limit) yaml_fail(p, at, "nested more than %d deep", p->limit);
}

static YamlNode *yaml_node(YamlParser *p, YamlKind kind, char style, int32_t start) {
  YamlNode *node = yaml_memory(p, sizeof *node);
  *node = (YamlNode){.kind = kind, .style = style, .start = start, .content = start, .end = start, .mark = start, .value = ""};
  return node;
}

static void yaml_add(YamlNode *parent, YamlNode *node) {
  if (parent->last == NULL) parent->first = node;
  else parent->last->next = node;
  parent->last = node;
  parent->count++;
  if (node->end > parent->end) parent->end = node->end;
}

static YamlNode *yaml_scalar(YamlParser *p, char style, int32_t start) {
  YamlNode *node = yaml_node(p, YAML_SCALAR, style, start);
  if (p->buffer.size > INT32_MAX) yaml_fail(p, start, "a text is too long");
  node->value = yaml_kept(p, p->buffer.bytes == NULL ? "" : p->buffer.bytes, p->buffer.size);
  node->length = (int32_t)p->buffer.size;
  node->end = p->at;
  return node;
}

static unsigned yaml_slot(const char *name, int32_t length) {
  uint32_t hash = 2166136261u;
  for (int32_t i = 0; i < length; i++) hash = (hash ^ (unsigned char)name[i]) * 16777619u;
  return (hash ^ hash >> 16) & 255;
}

static void yaml_attach(YamlParser *p, YamlNode *node, YamlProperties properties) {
  if (!properties.exists) return;
  if (node->kind == YAML_ALIAS) yaml_fail(p, properties.start, "an alias can't have an anchor or a tag");
  if (node->mark == node->start) node->mark = properties.start;
  node->start = properties.start;
  node->anchor = properties.anchor;
  node->anchor_length = properties.anchor_length;
  node->tag = properties.tag;
  node->tag_length = properties.tag_length;
  if (node->anchor != NULL) {
    YamlAnchor *anchor = yaml_memory(p, sizeof *anchor);
    YamlAnchor **slot = &p->anchors[yaml_slot(node->anchor, node->anchor_length)];
    *anchor = (YamlAnchor){.next = *slot, .node = node};
    *slot = anchor;
  }
}

static YamlNode *yaml_empty(YamlParser *p, int32_t at, YamlProperties properties) {
  YamlNode *node = yaml_node(p, YAML_SCALAR, ':', at);
  yaml_attach(p, node, properties);
  if (properties.exists) {
    node->content = node->end = properties.end;
  }
  return node;
}

// Anchors, tags and aliases

static YamlNode *yaml_alias(YamlParser *p) {
  int32_t start = p->at++;
  while (!yaml_is_space(yaml_byte(p, p->at)) && !yaml_is_bracket(p->text[p->at])) p->at++;
  YamlNode *node = yaml_node(p, YAML_ALIAS, 0, start);
  node->value = p->text + start + 1;
  node->length = p->at - start - 1;
  node->end = p->at;
  if (node->length == 0) yaml_fail(p, start, "a '*' needs the name of an anchor");
  YamlAnchor *anchor = p->anchors[yaml_slot(node->value, node->length)];
  while (anchor != NULL && (anchor->node->anchor_length != node->length || memcmp(anchor->node->anchor, node->value, (size_t)node->length) != 0)) anchor = anchor->next;
  if (anchor == NULL) yaml_fail(p, start, "there is no anchor '&%.*s' before this", node->length > 100 ? 100 : node->length, node->value);
  node->target = anchor->node;
  return node;
}

static int yaml_hex(char c) { return c >= '0' && c <= '9' ? c - '0' : (c | 32) >= 'a' && (c | 32) <= 'f' ? (c | 32) - 'a' + 10 : -1; }

static void yaml_tag(YamlParser *p, YamlProperties *properties) {
  int32_t start = p->at++;
  p->buffer.size = 0;
  int32_t from = start, to;
  if (yaml_byte(p, p->at) == '<') {
    from = ++p->at;
    while (!yaml_is_space(yaml_byte(p, p->at)) && p->text[p->at] != '>') p->at++;
    to = p->at;
    if (yaml_byte(p, p->at) != '>' || to == from) yaml_fail(p, start, "a tag that starts with '!<' needs a '>'");
    p->at++;
  } else {
    int32_t second = -1;
    while (!yaml_is_space(yaml_byte(p, p->at)) && !yaml_is_bracket(p->text[p->at])) {
      if (p->text[p->at] == '!' && second < 0) second = p->at;
      p->at++;
    }
    to = p->at;
    // '!a!b' and '!!b' have a handle, whose meaning can come from '%TAG'.
    int32_t length = second < 0 ? 1 : second + 1 - start;
    if (to > start + 1) {
      const YamlHandle *handle = p->handles;
      while (handle != NULL && (handle->name_length != length || memcmp(handle->name, p->text + start, (size_t)length) != 0)) handle = handle->next;
      if (handle != NULL) yaml_put(&p->buffer, handle->prefix, (size_t)handle->prefix_length);
      else if (length == 1) yaml_put_char(&p->buffer, '!');
      else if (length == 2) yaml_put(&p->buffer, "tag:yaml.org,2002:", 18);
      else yaml_fail(p, start, "the tag handle '%.*s' needs a '%%TAG' at the start of this document", length > 100 ? 100 : length, p->text + start);
      if (second >= 0 && second + 1 == to) yaml_fail(p, start, "a tag needs a name");
      from = start + length;
    }
  }
  while (from < to) {
    char c = p->text[from++];
    if (c == '%') {
      int high = yaml_hex(yaml_byte(p, from)), low = high < 0 ? -1 : yaml_hex(yaml_byte(p, from + 1));
      if (low < 0 || from + 1 >= to) yaml_fail(p, from - 1, "a '%%' in a tag needs two hexadecimal digits");
      c = (char)(high * 16 + low);
      from += 2;
    }
    yaml_put_char(&p->buffer, c);
  }
  if (!is_utf8((const unsigned char *)p->buffer.bytes, (int32_t)p->buffer.size)) yaml_fail(p, start, "the tag is not a text in UTF-8");
  properties->tag = yaml_kept(p, p->buffer.bytes, p->buffer.size);
  properties->tag_length = (int32_t)p->buffer.size;
}

// Reads '&a !b' in one line, in any order.
static YamlProperties yaml_properties(YamlParser *p, bool is_flow) {
  YamlProperties found = {.start = p->at, .exists = true};
  while (true) {
    char c = yaml_byte(p, p->at);
    int32_t start = p->at;
    if (c == '&') {
      if (found.anchor != NULL) yaml_fail(p, start, "a value can't have two anchors");
      p->at++;
      while (!yaml_is_space(yaml_byte(p, p->at)) && !yaml_is_bracket(p->text[p->at])) p->at++;
      found.anchor = p->text + start + 1;
      found.anchor_length = p->at - start - 1;
      if (found.anchor_length == 0) yaml_fail(p, start, "an anchor needs a name");
    } else {
      if (found.tag != NULL) yaml_fail(p, start, "a value can't have two tags");
      yaml_tag(p, &found);
    }
    char after = yaml_byte(p, p->at);
    if (!yaml_is_space(after) && !(is_flow && yaml_is_bracket(after))) yaml_fail(p, p->at, "a space is needed behind an anchor or a tag");
    int32_t end = found.end = p->at;
    yaml_blanks(p);
    c = yaml_byte(p, p->at);
    if (c != '&' && c != '!') return found;
    if (p->at == end) yaml_fail(p, p->at, "a space is needed behind an anchor or a tag");
  }
}

static YamlProperties yaml_both(YamlParser *p, YamlProperties outer, YamlProperties inner) {
  if (!inner.exists) return outer;
  if (!outer.exists) return inner;
  outer.end = inner.end;
  if (outer.anchor != NULL && inner.anchor != NULL) yaml_fail(p, inner.start, "a value can't have two anchors");
  if (outer.tag != NULL && inner.tag != NULL) yaml_fail(p, inner.start, "a value can't have two tags");
  if (inner.anchor != NULL) {
    outer.anchor = inner.anchor;
    outer.anchor_length = inner.anchor_length;
  } else {
    outer.tag = inner.tag;
    outer.tag_length = inner.tag_length;
  }
  return outer;
}

// Scalars

// Goes over the end of a line and all empty lines behind it, and returns how many of these there are.
static int32_t yaml_breaks(YamlParser *p) {
  int32_t empty = -1;
  while (p->at < p->end) {
    if (!yaml_is_break(p->text[p->at])) break;
    yaml_next_line(p);
    empty++;
    yaml_blanks(p);
  }
  return empty;
}

static void yaml_fold(YamlParser *p, int32_t empty) {
  if (empty == 0) yaml_put_char(&p->buffer, ' ');
  for (int32_t i = 0; i < empty; i++) yaml_put_char(&p->buffer, '\n');
}

static YamlNode *yaml_plain(YamlParser *p, int32_t n, bool is_flow) {
  int32_t start = p->at;
  char c = p->text[start], next = yaml_byte(p, start + 1);
  bool can_start = c == '-' || c == '?' || c == ':' ? !yaml_is_space(next) && !(is_flow && yaml_is_bracket(next)) : strchr(",[]{}#&*!|>'\"%@`", c) == NULL;
  if (!can_start) {
    if (c == '\t' || strchr("-?:,[]{}#", c) != NULL) yaml_fail(p, start, "a '%c' is not expected here", c);
    yaml_fail(p, start, "a text that starts with '%c' needs quotes", c);
  }
  p->buffer.size = 0;
  while (true) {
    int32_t from = p->at, to = p->at;
    while (p->at < p->end) {
      c = p->text[p->at];
      if (yaml_is_break(c)) break;
      if (c == ':') {
        next = yaml_byte(p, p->at + 1);
        if (yaml_is_space(next) || (is_flow && yaml_is_bracket(next))) break;
      }
      if (c == '#' && p->at > start && yaml_is_blank(p->text[p->at - 1])) break;
      if (is_flow && yaml_is_bracket(c)) break;
      p->at++;
      if (!yaml_is_blank(c)) to = p->at;
    }
    yaml_put(&p->buffer, p->text + from, (size_t)(to - from));
    bool goes_on = p->at < p->end && yaml_is_break(p->text[p->at]);
    p->at = to;
    if (!goes_on) break;
    int32_t line = p->line;
    yaml_blanks(p);
    int32_t empty = yaml_breaks(p);
    c = yaml_byte(p, p->at);
    if (c == 0 || c == '#' || yaml_spaces(p) <= n || yaml_is_marker(p, p->at) || (is_flow && (yaml_is_bracket(c) || (c == ':' && (yaml_is_space(yaml_byte(p, p->at + 1)) || yaml_is_bracket(p->text[p->at + 1])))))) {
      p->at = to;
      p->line = line;
      break;
    }
    yaml_fold(p, empty);
  }
  return yaml_scalar(p, ':', start);
}

// The next line of a text in quotes.
static int32_t yaml_quoted_line(YamlParser *p, int32_t n, int32_t start) {
  int32_t empty = yaml_breaks(p);
  if (p->at >= p->end) yaml_fail(p, start, "this text has no closing quote");
  if (yaml_is_marker(p, p->at)) yaml_fail(p, start, "this text has no closing quote before the end of the document");
  if (yaml_spaces(p) <= n) yaml_fail(p, p->at, "the lines of a text in quotes need more spaces before them");
  return empty;
}

static uint32_t yaml_escaped_code(YamlParser *p, int digits) {
  uint32_t code = 0;
  for (int i = 0; i < digits; i++) {
    int digit = yaml_hex(yaml_byte(p, p->at));
    if (digit < 0) yaml_fail(p, p->at, "an escape needs %d hexadecimal digits here", digits);
    code = code * 16 + (uint32_t)digit;
    p->at++;
  }
  return code;
}

// Four digits, and those of a second escape if both are halves of one character. A half alone stays one, which is a mistake.
static uint32_t yaml_escaped_pair(YamlParser *p) {
  uint32_t code = yaml_escaped_code(p, 4);
  if (code < 0xD800 || code >= 0xDC00 || yaml_byte(p, p->at) != '\\' || yaml_byte(p, p->at + 1) != 'u') return code;
  p->at += 2;
  uint32_t second = yaml_escaped_code(p, 4);
  return second >= 0xDC00 && second < 0xE000 ? 0x10000 + ((code - 0xD800) << 10) + second - 0xDC00 : 0xD800;
}

static YamlNode *yaml_quoted(YamlParser *p, int32_t n) {
  int32_t start = p->at;
  char quote = p->text[p->at++];
  YamlBuffer *buffer = &p->buffer;
  buffer->size = 0;
  size_t kept = 0;  // spaces behind this are dropped at the end of a line
  while (true) {
    if (p->at >= p->end) yaml_fail(p, start, "this text has no closing quote");
    int32_t from = p->at;
    char c;
    while (p->at < p->end && (c = p->text[p->at]) != quote && !yaml_is_break(c) && !(c == '\\' && quote == '"')) p->at++;
    if (p->at > from) {
      yaml_put(buffer, p->text + from, (size_t)(p->at - from));
      int32_t last = p->at;
      while (last > from && yaml_is_blank(p->text[last - 1])) last--;
      if (last > from) kept = buffer->size - (size_t)(p->at - last);
    }
    if (p->at >= p->end) continue;
    c = p->text[p->at];
    if (yaml_is_break(c)) {
      buffer->size = kept;
      yaml_fold(p, yaml_quoted_line(p, n, start));
      kept = buffer->size;
    } else if (c == quote) {
      p->at++;
      if (quote == '"' || yaml_byte(p, p->at) != '\'') break;
      p->at++;
      yaml_put_char(buffer, '\'');
      kept = buffer->size;
    } else {
      int32_t place = p->at++;
      c = yaml_byte(p, p->at);
      if (yaml_is_break(c)) {
        int32_t empty = yaml_quoted_line(p, n, start);
        for (int32_t i = 0; i < empty; i++) yaml_put_char(buffer, '\n');
      } else {
        p->at++;
        uint32_t code;
        switch (c) {
          case '0': code = 0; break;
          case 'a': code = 7; break;
          case 'b': code = 8; break;
          case 't': case '\t': code = 9; break;
          case 'n': code = 10; break;
          case 'v': code = 11; break;
          case 'f': code = 12; break;
          case 'r': code = 13; break;
          case 'e': code = 27; break;
          case ' ': case '"': case '/': case '\\': code = (uint32_t)c; break;
          case 'N': code = 0x85; break;
          case '_': code = 0xA0; break;
          case 'L': code = 0x2028; break;
          case 'P': code = 0x2029; break;
          case 'x': code = yaml_escaped_code(p, 2); break;
          case 'u': code = yaml_escaped_pair(p); break;
          case 'U': code = yaml_escaped_code(p, 8); break;
          default: yaml_fail(p, place, "this escape has no meaning in YAML. For a backslash, write '\\\\' or use single quotes");
        }
        if (code > 0x10FFFF || (code >= 0xD800 && code < 0xE000)) yaml_fail(p, place, "there is no such character");
        yaml_put_code(buffer, code);
      }
      kept = buffer->size;
    }
  }
  return yaml_scalar(p, quote, start);
}

// '|' and '>'
static YamlNode *yaml_block_scalar(YamlParser *p, int32_t n) {
  int32_t start = p->at;
  char style = p->text[p->at++], chomp = 0;
  int32_t indent = 0;
  while (true) {
    char c = yaml_byte(p, p->at);
    if ((c == '+' || c == '-') && chomp == 0) chomp = c;
    else if (c >= '1' && c <= '9' && indent == 0) indent = (n < 0 ? 0 : n) + c - '0';
    else break;
    p->at++;
  }
  int32_t header = p->at;
  yaml_blanks(p);
  if (yaml_byte(p, p->at) == '#' && p->at > header)
    while (p->at < p->end && !yaml_is_break(p->text[p->at])) p->at++;
  if (p->at < p->end && !yaml_is_break(p->text[p->at])) yaml_fail(p, p->at, "the text starts in the line below '%c'", style);
  int32_t end = header;
  if (p->at < p->end) yaml_next_line(p);
  YamlBuffer *buffer = &p->buffer;
  buffer->size = 0;
  int32_t empty = 0, longest = 0;  // empty lines that are not written yet, and the most spaces in one at the start
  bool is_first = true, was_deeper = false;
  while (p->at < p->end) {
    int32_t at = p->at;
    while (at < p->end && p->text[at] == ' ' && (indent == 0 || at - p->line < indent)) at++;
    int32_t spaces = at - p->line;
    char c = yaml_byte(p, at);
    if (yaml_is_break(c) || c == 0) {
      if (c == 0) {
        if (at > p->line) empty++;
        p->at = at;
        break;
      }
      if (indent == 0 && spaces > longest) longest = spaces;
      p->at = at;
      yaml_next_line(p);
      empty++;
      continue;
    }
    if (indent == 0) {
      if (spaces <= n) {
        if (c == '\t') yaml_fail(p, at, "a tab can't be used for indentation");
        break;
      }
      if (yaml_is_marker(p, p->at)) break;
      if (longest > spaces) yaml_fail(p, at, "an empty line before this has more spaces than the text");
      indent = spaces;
    }
    if (spaces < indent || yaml_is_marker(p, p->at)) {
      if (spaces > n && c != '#' && !yaml_is_marker(p, p->at)) yaml_fail(p, at, "this line needs as many spaces before it as the first one of the text");
      break;
    }
    bool is_deeper = yaml_is_blank(c);
    if (style == '|' || is_first || is_deeper || was_deeper) {
      for (int32_t i = is_first ? 0 : -1; i < empty; i++) yaml_put_char(buffer, '\n');
    } else yaml_fold(p, empty);
    int32_t to = at;
    while (to < p->end && !yaml_is_break(p->text[to])) to++;
    yaml_put(buffer, p->text + at, (size_t)(to - at));
    end = p->at = to;
    was_deeper = is_deeper;
    is_first = false;
    empty = 0;
    if (p->at < p->end) yaml_next_line(p);
  }
  // Without '+', only the end of the last line stays, and nothing with '-'. The end of the text also ends a line.
  if (chomp == '+') for (int32_t i = is_first ? 0 : -1; i < empty; i++) yaml_put_char(buffer, '\n');
  else if (chomp == 0 && !is_first) yaml_put_char(buffer, '\n');
  YamlNode *node = yaml_scalar(p, style, start);
  node->end = end;
  if (chomp == '+') {
    // The empty lines belong to it, but not the end of the last one.
    int32_t last = p->at;
    if (last == p->line && last > end && p->text[last - 1] == '\n') last--;
    if (last > end && p->text[last - 1] == '\r' && yaml_byte(p, last) == '\n') last--;
    if (last > end) node->end = last;
  }
  return node;
}

// Lists and maps in brackets

static YamlNode *yaml_flow(YamlParser *p, int32_t n);

static void yaml_flow_skip(YamlParser *p, int32_t n) {
  int32_t line = p->line;
  yaml_skip(p);
  if (p->line == line || p->at >= p->end) return;
  char c = p->text[p->at];
  if (yaml_is_marker(p, p->at)) yaml_fail(p, p->at, "a '%.3s' can't be inside of brackets", p->text + p->at);
  int32_t spaces = yaml_spaces(p);
  // The closing bracket often stands below the key, which the specification doesn't have.
  if (spaces < n || (spaces == n && c != ']' && c != '}')) yaml_fail(p, p->at, "the lines inside of brackets need more spaces before them");
}

static inline bool yaml_is_json(const YamlNode *key) { return key->end > key->content && (key->style == '"' || key->style == '\'' || key->style == '{'); }

// A ':' that separates a key from its value.
static bool yaml_is_colon(const YamlParser *p, const YamlNode *key) {
  if (yaml_byte(p, p->at) != ':') return false;
  char next = yaml_byte(p, p->at + 1);
  return yaml_is_space(next) || yaml_is_bracket(next) || (key != NULL && yaml_is_json(key));
}

static YamlNode *yaml_flow_node(YamlParser *p, int32_t n) {
  int32_t start = p->at;
  YamlProperties properties = {0};
  char c = yaml_byte(p, p->at);
  if (c == '&' || c == '!') {
    properties = yaml_properties(p, true);
    yaml_flow_skip(p, n);
    c = yaml_byte(p, p->at);
  }
  if (c == ',' || c == ']' || c == '}' || c == 0 || yaml_is_colon(p, NULL)) return yaml_empty(p, start, properties);
  YamlNode *node = c == '*' ? yaml_alias(p) : c == '"' || c == '\'' ? yaml_quoted(p, n) : c == '[' || c == '{' ? yaml_flow(p, n) : yaml_plain(p, n, true);
  yaml_attach(p, node, properties);
  return node;
}

static YamlNode *yaml_flow_value(YamlParser *p, int32_t n, YamlNode *map, YamlNode *key) {
  YamlNode *value;
  if (yaml_is_colon(p, key)) {
    int32_t after = ++p->at;
    yaml_flow_skip(p, n);
    value = yaml_flow_node(p, n);
    value->after = after;
  } else value = yaml_empty(p, key->end, (YamlProperties){0});
  yaml_add(map, key);
  yaml_add(map, value);
  return value;
}

static YamlNode *yaml_flow(YamlParser *p, int32_t n) {
  int32_t start = p->at;
  bool is_map = p->text[p->at++] == '{';
  char closing = is_map ? '}' : ']';
  YamlNode *node = yaml_node(p, is_map ? YAML_MAP : YAML_LIST, '{', start);
  yaml_enter(p, start);
  yaml_flow_skip(p, n);
  while (yaml_byte(p, p->at) != closing) {
    if (p->at >= p->end) yaml_fail(p, start, "this '%c' has no '%c'", is_map ? '{' : '[', closing);
    char c = p->text[p->at];
    if (c == ',' || c == ']' || c == '}') yaml_fail(p, p->at, "expected a value or '%c', found '%c'", closing, c);
    int32_t mark = p->at, line = p->line;
    char next = yaml_byte(p, p->at + 1);
    bool is_explicit = c == '?' && (yaml_is_space(next) || yaml_is_bracket(next));
    if (is_explicit) {
      p->at++;
      yaml_flow_skip(p, n);
    }
    YamlNode *key = yaml_flow_node(p, n);
    key->mark = mark;
    if (is_map) {
      yaml_flow_skip(p, n);
      yaml_flow_value(p, n, node, key);
    } else {
      if (is_explicit) yaml_flow_skip(p, n);
      else yaml_blanks(p);
      if (is_explicit || yaml_is_colon(p, key)) {
        if (!is_explicit && p->line != line) yaml_fail(p, mark, "a key can't have several lines here");
        YamlNode *pair = yaml_node(p, YAML_MAP, '{', mark);
        pair->is_pair = true;
        yaml_flow_value(p, n, pair, key);
        key = pair;
      }
      yaml_add(node, key);
    }
    yaml_flow_skip(p, n);
    c = yaml_byte(p, p->at);
    if (c == ',') {
      p->at++;
      yaml_flow_skip(p, n);
    } else if (c == 0) yaml_fail(p, start, "this '%c' has no '%c'", is_map ? '{' : '[', closing);
    else if (c != closing) yaml_fail(p, p->at, "expected ',' or '%c'", closing);
  }
  node->end = ++p->at;
  p->depth--;
  return node;
}

// Lists and maps by indentation

static YamlNode *yaml_block_node(YamlParser *p, int32_t n, bool has_list_here, bool can_be_compact);

// What stands below a list or a map: its next element, or the end of it.
static bool yaml_goes_on(YamlParser *p, int32_t column) {
  yaml_skip(p);
  if (yaml_is_done(p)) return false;
  if (!yaml_is_fresh(p)) yaml_fail(p, p->at, "a new line is needed here");
  int32_t spaces = yaml_spaces(p);
  bool has_tab = spaces < p->at - p->line;
  if (spaces < column && !has_tab) return false;
  if (has_tab) yaml_fail(p, p->line + spaces, "a tab can't be used for indentation");
  if (spaces > column) yaml_fail(p, p->at, "this line has more spaces before it than the ones around it");
  return true;
}

static YamlNode *yaml_block_list(YamlParser *p, int32_t column, YamlProperties properties) {
  YamlNode *list = yaml_node(p, YAML_LIST, 0, p->at);
  list->column = column;
  yaml_attach(p, list, properties);
  yaml_enter(p, p->at);
  do {
    int32_t mark = p->at++;
    YamlNode *item = yaml_block_node(p, column, false, true);
    item->mark = mark;
    item->after = mark + 1;
    yaml_add(list, item);
  } while (yaml_goes_on(p, column) && yaml_is_sign(p, '-'));
  p->depth--;
  return list;
}

// A key in one line.
static YamlNode *yaml_block_key(YamlParser *p, int32_t n) {
  int32_t start = p->at, line = p->line;
  YamlProperties properties = {0};
  char c = yaml_byte(p, p->at);
  if (c == '&' || c == '!') {
    properties = yaml_properties(p, false);
    c = yaml_byte(p, p->at);
  }
  if (yaml_is_sign(p, ':')) return yaml_empty(p, start, properties);
  if (yaml_is_space(c)) yaml_fail(p, start, "expected a key");
  if (yaml_is_sign(p, '-')) yaml_fail(p, p->at, "an element of a list can't be here, next to the keys of a map");
  YamlNode *key = c == '*' ? yaml_alias(p) : c == '"' || c == '\'' ? yaml_quoted(p, n) : c == '[' || c == '{' ? yaml_flow(p, n) : yaml_plain(p, n, false);
  yaml_attach(p, key, properties);
  if (p->line != line) yaml_fail(p, start, "a key can't have several lines");
  return key;
}

// 'key' is the first one, if it has been read already.
static YamlNode *yaml_block_map(YamlParser *p, int32_t column, YamlProperties properties, YamlNode *key, int32_t start) {
  YamlNode *map = yaml_node(p, YAML_MAP, 0, start);
  map->column = column;
  yaml_attach(p, map, properties);
  yaml_enter(p, p->at);
  do {
    YamlNode *value;
    if (key == NULL && yaml_is_sign(p, '?')) {
      int32_t mark = p->at++;
      key = yaml_block_node(p, column, true, true);
      key->mark = mark;
      yaml_skip(p);
      if (yaml_is_fresh(p) && !yaml_is_done(p) && p->at - p->line == column && yaml_spaces(p) == column && yaml_is_sign(p, ':')) {
        int32_t after = ++p->at;
        value = yaml_block_node(p, column, true, true);
        value->after = after;
      } else value = yaml_empty(p, key->end, (YamlProperties){0});
    } else {
      if (key == NULL) key = yaml_block_key(p, column);
      yaml_blanks(p);
      if (!yaml_is_sign(p, ':')) yaml_fail(p, p->at, yaml_byte(p, p->at) == ':' ? "a space is needed behind this ':'" : "expected a ':' behind the key");
      int32_t after = ++p->at;
      value = yaml_block_node(p, column, true, false);
      value->after = after;
    }
    yaml_add(map, key);
    yaml_add(map, value);
    if (value->after > map->end) map->end = value->after;
    key = NULL;
  } while (yaml_goes_on(p, column));
  p->depth--;
  return map;
}

// Any value. 'has_list_here' allows a list whose '-' stands below the key, and 'can_be_compact' a list or a map that
// starts in this line.
static YamlNode *yaml_block_node(YamlParser *p, int32_t n, bool has_list_here, bool can_be_compact) {
  YamlProperties outer = {0};
  int32_t from = p->at;
  while (true) {
    yaml_skip(p);
    if (yaml_is_done(p)) return yaml_empty(p, from, outer);
    bool is_fresh = yaml_is_fresh(p);
    int32_t start = p->at, column = start - p->line;
    bool has_tab = yaml_has_tab_before(p, start);
    if (is_fresh) {
      int32_t spaces = yaml_spaces(p);
      if (spaces <= n && !(spaces == n && has_list_here && column == n && yaml_is_sign(p, '-'))) {
        if (spaces < column) yaml_fail(p, p->line + spaces, "a tab can't be used for indentation");
        return yaml_empty(p, from, outer);
      }
    }
    char c = p->text[start];
    YamlProperties inner = {0};
    if (c == '&' || c == '!') {
      inner = yaml_properties(p, false);
      c = yaml_byte(p, p->at);
      if (yaml_is_space(c) || c == '#') {
        outer = yaml_both(p, outer, inner);
        continue;
      }
    }
    bool is_list = yaml_is_sign(p, '-'), is_map = yaml_is_sign(p, '?') || yaml_is_sign(p, ':');
    if (is_list || (is_map && c == '?')) {
      if (inner.exists) yaml_fail(p, inner.start, "an anchor or a tag of a list or a map stands in the line before it");
    }
    YamlNode *node = NULL;
    if (!is_list && !is_map) {
      if (c == '|' || c == '>') {
        node = yaml_block_scalar(p, n);
        yaml_attach(p, node, yaml_both(p, outer, inner));
        return node;
      }
      int32_t line = p->line;
      node = c == '*' ? yaml_alias(p) : c == '"' || c == '\'' ? yaml_quoted(p, n) : c == '[' || c == '{' ? yaml_flow(p, n) : yaml_plain(p, n, false);
      int32_t end = p->at;
      yaml_blanks(p);
      if (yaml_byte(p, p->at) != ':' || !yaml_is_sign(p, ':')) {
        if (yaml_byte(p, p->at) == ':') yaml_fail(p, p->at, "a space is needed behind this ':'");
        p->at = end;
        yaml_attach(p, node, yaml_both(p, outer, inner));
        return node;
      }
      if (p->line != line) yaml_fail(p, p->at, node->style == ':' ? "this line belongs to the text that starts before it, which can't have a ': '. Check the spaces before it, or use quotes" : "a key can't have several lines");
      yaml_attach(p, node, inner);
      p->at = end;
    }
    if (!is_fresh && !can_be_compact) yaml_fail(p, is_list || c == '?' ? start : p->at, is_list ? "a list can't start in this line" : "a map can't start in this line. A text with ': ' in it needs quotes");
    if (has_tab) yaml_fail(p, start - 1, "a tab can't be used for indentation");
    if (is_list) return yaml_block_list(p, column, outer);
    if (is_map && c == ':') node = yaml_empty(p, start, inner);
    return yaml_block_map(p, column, outer, node, start);
  }
}

// Documents

static void yaml_add_handle(YamlParser *p, const char *name, int32_t name_length, const char *prefix, int32_t prefix_length) {
  for (const YamlHandle *handle = p->handles; handle != NULL; handle = handle->next)
    if (handle->name_length == name_length && memcmp(handle->name, name, (size_t)name_length) == 0) yaml_fail(p, p->line, "this '%%TAG' is there twice");
  YamlHandle *handle = yaml_memory(p, sizeof *handle);
  *handle = (YamlHandle){p->handles, name, prefix, name_length, prefix_length};
  p->handles = handle;
}

static int32_t yaml_word(YamlParser *p) {
  yaml_blanks(p);
  int32_t start = p->at;
  while (!yaml_is_space(yaml_byte(p, p->at))) p->at++;
  return start;
}

static void yaml_directive(YamlParser *p, bool *has_version) {
  int32_t start = yaml_word(p), length = p->at - start;
  if (length == 5 && memcmp(p->text + start, "%YAML", 5) == 0) {
    if (*has_version) yaml_fail(p, start, "a document can only have one '%%YAML'");
    *has_version = true;
    int32_t version = yaml_word(p);
    if (p->at - version < 3 || p->text[version] != '1' || p->text[version + 1] != '.') yaml_fail(p, version, "only YAML 1 can be read");
    for (int32_t i = version + 2; i < p->at; i++)
      if (p->text[i] < '0' || p->text[i] > '9') yaml_fail(p, i, "expected the version of YAML, such as 1.2");
  } else if (length == 4 && memcmp(p->text + start, "%TAG", 4) == 0) {
    int32_t name = yaml_word(p), name_length = p->at - name, prefix = yaml_word(p), prefix_length = p->at - prefix;
    if (name_length == 0 || p->text[name] != '!' || p->text[name + name_length - 1] != '!' || prefix_length == 0) yaml_fail(p, start, "a '%%TAG' needs a handle such as '!a!', and what it stands for");
    yaml_add_handle(p, p->text + name, name_length, p->text + prefix, prefix_length);
  } else {
    // Others are for later versions, and have to be ignored.
    while (p->at < p->end && !yaml_is_break(p->text[p->at]) && !(p->text[p->at] == '#' && yaml_is_blank(p->text[p->at - 1]))) p->at++;
  }
  int32_t end = p->at, line = p->line;
  yaml_skip(p);
  if (p->line == line && p->at < p->end) yaml_fail(p, end, "nothing else can stand in this line");
}

static void yaml_parse(YamlParser *p) {
  yaml_check_characters(p);
  bool can_have_directives = true;
  while (true) {
    if (p->end - p->at >= 3 && memcmp(p->text + p->at, "\xEF\xBB\xBF", 3) == 0) p->line = p->at += 3;
    yaml_skip(p);
    memset(p->anchors, 0, sizeof p->anchors);
    p->handles = NULL;
    bool has_directives = false, has_version = false;
    while (can_have_directives && yaml_byte(p, p->at) == '%' && p->at == p->line) {
      yaml_directive(p, &has_version);
      has_directives = true;
    }
    if (p->at >= p->end && !has_directives) return;
    bool has_start = yaml_is_marker(p, p->at) && p->text[p->at] == '-';
    if (has_directives && !has_start) yaml_fail(p, p->at, "a '---' is needed between the directives and the document");
    if (!has_start && yaml_is_marker(p, p->at)) {
      // A '...' without a document before it.
      p->at += 3;
      int32_t line = p->line;
      yaml_skip(p);
      if (p->line == line && p->at < p->end) yaml_fail(p, p->at, "nothing else can stand in this line");
      can_have_directives = true;
      continue;
    }
    YamlDocument *document = yaml_memory(p, sizeof *document);
    *document = (YamlDocument){.has_start = has_start};
    if (has_start) p->at += 3;
    document->root = yaml_block_node(p, -1, false, false);
    yaml_skip(p);
    if (!yaml_is_done(p)) yaml_fail(p, p->at, yaml_is_fresh(p) ? "this doesn't belong to the value before it" : "a new line is needed here");
    if (p->last == NULL) p->documents = document;
    else p->last->next = document;
    p->last = document;
    p->count++;
    can_have_directives = false;
    if (p->at < p->end && p->text[p->at] == '.') {
      document->has_end = true;
      p->at += 3;
      int32_t line = p->line;
      yaml_skip(p);
      if (p->line == line && p->at < p->end) yaml_fail(p, p->at, "nothing else can stand in this line");
      can_have_directives = true;
    }
  }
}

static void yaml_start(YamlParser *p, const char *text, int32_t length, int32_t limit) {
  *p = (YamlParser){.text = text, .end = length, .limit = limit};
}

static void yaml_free(YamlParser *p) {
  while (p->memory != NULL) {
    YamlBlock *next = p->memory->next;
    free(p->memory);
    p->memory = next;
  }
  free(p->buffer.bytes);
  p->buffer = (YamlBuffer){0};
}
