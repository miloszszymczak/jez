// Files of Avro, and single values. A file starts with its schema. After that come blocks of rows, each compressed on
// its own and with the same 16 bytes behind it, which are random for each file.

#include <sys/random.h>

#include "jez.h"
#include "jez-json.h"

#include "avro/codecs.c"
#include "avro/schema.c"
#include "avro/read.c"
#include "avro/write.c"

typedef enum { AVRO_CODEC_NONE, AVRO_CODEC_DEFLATE, AVRO_CODEC_SNAPPY, AVRO_CODEC_ZSTANDARD, AVRO_CODECS } AvroCodec;

static const char *const avro_codecs[] = {"null", "deflate", "snappy", "zstandard"};

enum { AVRO_SYNC = 16, AVRO_BLOCK = 1 << 17 };

typedef struct {
  AvroName schema, codec;
  const unsigned char *sync;
} AvroHeader;

// Returns false if the header isn't complete or damaged. Then the reader has the problem.
static bool avro_read_header(AvroReader *r, AvroHeader *header) {
  *header = (AvroHeader){.schema = {NULL, 0}, .codec = {"null", 4}};
  if (r->end - r->at < 4) return avro_ended(r);
  if (memcmp(r->at, "Obj\1", 4) != 0) return avro_fail(r, "this is not an Avro file");
  r->at += 4;
  int64_t count, size;
  const unsigned char *behind;
  do {
    if (!avro_part(r, &count, &behind)) return false;
    for (int64_t i = 0; i < count; i++) {
      if (!avro_size(r, &size)) return false;
      AvroName key = {(const char *)r->at, (int32_t)size};
      r->at += size;
      if (!avro_size(r, &size)) return false;
      AvroName value = {(const char *)r->at, (int32_t)size};
      r->at += size;
      if (avro_is(key, "avro.schema")) header->schema = value;
      if (avro_is(key, "avro.codec")) header->codec = value;
    }
  } while (count > 0);
  if (r->end - r->at < AVRO_SYNC) return avro_ended(r);
  header->sync = r->at;
  r->at += AVRO_SYNC;
  return true;
}

// Looks at the start of a file. Returns its schema, or what is wrong. The numbers are where the blocks start, or -1 for
// a problem, the codec, and the 16 bytes.
Text *jez_avro_start(const Array *bytes, Array *numbers) {
  int32_t *result = (int32_t *)(numbers + 1);
  const unsigned char *all = (const unsigned char *)(bytes + 1);
  AvroReader r = avro_reader(all, (size_t)bytes->length);
  AvroHeader header;
  result[0] = -1;
  if (!avro_read_header(&r, &header)) return text_of(r.problem, (int64_t)strlen(r.problem));
  const char *problem = header.schema.bytes == NULL ? "the file has no schema" : NULL;
  char text[200];
  int codec = 0;
  while (codec < AVRO_CODECS && !avro_is(header.codec, avro_codecs[codec])) codec++;
  if (codec == AVRO_CODECS && problem == NULL) {
    bool is_text = is_utf8((const unsigned char *)header.codec.bytes, header.codec.length);
    snprintf(text, sizeof text, "the file is compressed with '%.*s', which jez can't read", AVRO_SHOW(is_text ? header.codec : ((AvroName){"?", 1})));
    problem = text;
  }
  if (problem != NULL) return text_of(problem, (int64_t)strlen(problem));
  AvroSchema *s = avro_schema(header.schema.bytes, header.schema.length);
  Text *answer = s->problem[0] != 0 ? text_of(s->problem, (int64_t)strlen(s->problem)) : text_of(header.schema.bytes, header.schema.length);
  if (s->problem[0] == 0) {
    result[0] = (int32_t)(r.at - all);
    result[1] = codec;
    memcpy(result + 2, header.sync, AVRO_SYNC);
  }
  avro_done(s);
  return answer;
}

// Fills `ends` with the places where slices end, which is always behind a block, and returns how many there are.
int32_t jez_avro_split(const Array *bytes, int32_t from, bool is_last, int32_t size, Array *ends) {
  const unsigned char *all = (const unsigned char *)(bytes + 1), *end = all + bytes->length;
  AvroReader r = avro_reader(all + from, (size_t)(bytes->length - from));
  int32_t *found = (int32_t *)(ends + 1), count = 0;
  // No block starts like a file, because its number of rows would be negative.
  if (bytes->length - from >= 4 && memcmp(r.at, "Obj\1", 4) == 0) {
    AvroHeader header;
    if (!avro_read_header(&r, &header)) {
      if (!is_last) return 0;
      found[0] = bytes->length;
      return 1;
    }
  }
  const unsigned char *last = r.at, *complete = r.at;
  bool is_damaged = false;
  while (r.at < end) {
    int64_t rows, length;
    if (!avro_long(&r, &rows) || !avro_long(&r, &length)) {
      is_damaged = end - complete >= 20;
      break;
    }
    if (rows < 0 || length < 0 || length > INT32_MAX - 64) {
      is_damaged = true;
      break;
    }
    if (end - r.at < length + AVRO_SYNC) break;
    r.at += length + AVRO_SYNC;
    complete = r.at;
    if (complete - last >= size) {
      last = complete;
      found[count++] = (int32_t)(complete - all);
    }
  }
  // Whoever reads the last slice finds what is wrong with it.
  if ((is_last || is_damaged) && last < end) found[count++] = bytes->length;
  else if (complete > last) found[count++] = (int32_t)(complete - all);
  return count;
}

typedef struct {
  ByteBuffer data;
  AvroReader reader;
  int64_t left;  // rows
} AvroRows;

// Opens the block at `from`. Returns an empty text, or what is wrong. The numbers are where the open block is in
// memory, where the next one starts, how many rows the last call of `jez_avro_rows` read, and whether it had a problem.
Text *jez_avro_open_block(const Array *bytes, int32_t from, int32_t to, const Array *start, Array *numbers) {
  const unsigned char *all = (const unsigned char *)(bytes + 1);
  const int32_t *header = (const int32_t *)(start + 1);
  int64_t *result = (int64_t *)(numbers + 1);
  AvroReader r = avro_reader(all + from, (size_t)(to - from));
  int64_t rows, length;
  const char *problem = NULL;
  result[0] = 0;
  if (!avro_long(&r, &rows) || !avro_size(&r, &length)) problem = strcmp(r.problem, "the data ends too early") == 0 ? "the file ends in the middle of a block" : "a block of the file is damaged";
  else if (rows < 0) problem = "a block of the file is damaged";
  else if (r.end - r.at < length + AVRO_SYNC) problem = "the file ends in the middle of a block";
  else if (memcmp(r.at + length, header + 2, AVRO_SYNC) != 0) problem = "a block of the file is damaged";
  if (problem != NULL) return text_of(problem, (int64_t)strlen(problem));
  result[1] = r.at + length + AVRO_SYNC - all;
  AvroRows *open = calloc(1, sizeof *open);
  if (open == NULL) out_of_memory();
  size_t size = (size_t)length, limit = 2000000000;
  bool is_right = true;
  switch ((AvroCodec)header[1]) {
    case AVRO_CODEC_DEFLATE: is_right = inflate(r.at, size, &open->data, limit, NULL); break;
    case AVRO_CODEC_ZSTANDARD: is_right = unzstd(r.at, size, &open->data, limit); break;
    case AVRO_CODEC_SNAPPY: {
      is_right = size >= 4 && unsnappy(r.at, size - 4, &open->data, limit);
      if (is_right) {
        const unsigned char *sum = r.at + size - 4;
        uint32_t wanted = (uint32_t)sum[0] << 24 | (uint32_t)sum[1] << 16 | (uint32_t)sum[2] << 8 | sum[3];
        is_right = crc32_of(open->data.bytes, open->data.length) == wanted;
      }
      break;
    }
    default: break;
  }
  if (!is_right) {
    free(open->data.bytes);
    free(open);
    problem = "a compressed block of the file is damaged";
    return text_of(problem, (int64_t)strlen(problem));
  }
  open->reader = header[1] == AVRO_CODEC_NONE ? avro_reader(r.at, size) : avro_reader(open->data.bytes, open->data.length);
  open->left = rows;
  result[0] = (int64_t)(intptr_t)open;
  return text_of("", 0);
}

// The next rows as JSON, each on a line of its own. If there is a problem in one of them, it is what the last call returns.
Text *jez_avro_rows(Array *numbers, const Text *writer, const Text *reader) {
  int64_t *result = (int64_t *)(numbers + 1);
  AvroRows *open = (AvroRows *)(intptr_t)result[0];
  AvroSchema *w = avro_schema(writer->bytes, writer->length), *r = reader->length == 0 ? NULL : avro_schema(reader->bytes, reader->length);
  AvroPlans *plans = avro_plans(w, r);
  result[2] = result[3] = 0;
  jez_begin_text();
  Own *mine = own;
  while (open->left > 0 && open->reader.problem[0] == 0 && mine->captured_length - mine->captured_start < 1 << 20) {
    size_t before = mine->captured_length;
    open->reader.depth = 0;
    if (!avro_decode(&open->reader, plans->root)) {
      mine->captured_length = before;
      break;
    }
    put_char('\n');
    open->left--;
    result[2]++;
  }
  if (open->left == 0 && open->reader.at < open->reader.end && open->reader.problem[0] == 0) avro_fail(&open->reader, "a block has more bytes than its rows");
  bool has_rows = result[2] > 0;
  Text *text = jez_end_text();
  if (!has_rows && open->reader.problem[0] != 0) {
    json_drop_text(text);
    text = avro_reason(&open->reader);
    result[3] = 1;
  }
  avro_plans_done(plans);
  if (r != NULL) avro_done(r);
  avro_done(w);
  return text;
}

void jez_avro_close_block(Array *numbers) {
  int64_t *result = (int64_t *)(numbers + 1);
  AvroRows *open = (AvroRows *)(intptr_t)result[0];
  result[0] = 0;
  if (open == NULL) return;
  free(open->data.bytes);
  free(open);
}

// Lets a reader go to the row that starts at `from`, and returns where the next one starts.
int32_t jez_avro_open_row(Array *reader, const Text *rows, int32_t from) {
  const char *start = rows->bytes + from, *end = memchr(start, '\n', (size_t)(rows->length - from));
  json_open(json_reader(reader), start, end, 10000, false, true);
  json_reader(reader)->special = true;
  return (int32_t)(end + 1 - rows->bytes);
}

// Writing

// Rows in JSON, one after another, in Avro's form: a byte 1, their number in 8 bytes, and the rows. Or a byte 0 and what is wrong.
Text *jez_avro_encode_rows(const Text *json, const Text *schema) {
  AvroSchema *s = avro_schema(schema->bytes, schema->length);
  AvroWriter w;
  avro_open_writer(&w, json->bytes, json->bytes + json->length);
  if (s->problem[0] != 0) memcpy(w.problem, s->problem, sizeof w.problem - 1), w.problem[sizeof w.problem - 1] = 0;
  int64_t count = 0;
  jez_begin_text();
  put("\1", 1);
  put((const char *)&count, 8);
  while (w.problem[0] == 0 && (w.json.at = json_spaces(w.json.at, w.json.end)) < w.json.end) {
    w.json.depth = 0;
    if (avro_encode(&w, s->root)) count++;
  }
  Own *mine = own;
  memcpy(mine->captured + mine->captured_start + 1, &count, 8);
  if (w.problem[0] != 0) {
    Text *problem = avro_refusal(&w);
    mine->captured_length = mine->captured_start;
    put_char(0);
    put(problem->bytes, (size_t)problem->length);
    json_drop_text(problem);
  }
  avro_done(s);
  return jez_end_text();
}

static void avro_put_block(ByteBuffer *rows, int64_t count, AvroCodec codec, const Text *sync, ByteBuffer *room) {
  const ByteBuffer *data = rows;
  room->length = 0;
  if (codec == AVRO_CODEC_DEFLATE) deflate(rows->bytes, rows->length, room);
  if (codec == AVRO_CODEC_SNAPPY) {
    snappy(rows->bytes, rows->length, room);
    uint32_t sum = crc32_of(rows->bytes, rows->length);
    unsigned char bytes[4] = {(unsigned char)(sum >> 24), (unsigned char)(sum >> 16), (unsigned char)(sum >> 8), (unsigned char)sum};
    byte_add(room, bytes, 4);
  }
  if (codec != AVRO_CODEC_NONE) data = room;
  avro_put_long(count);
  avro_put_long((int64_t)data->length);
  put((const char *)data->bytes, data->length);
  put(sync->bytes, AVRO_SYNC);
  rows->length = 0;
}

// Makes blocks of what `jez_avro_encode_rows` returned. If something was wrong, the result starts with a byte 0, which
// no block does.
Text *jez_avro_pack(const Array *parts, int32_t codec, const Text *sync) {
  Text *const *texts = (Text *const *)(parts + 1);
  for (int32_t i = 0; i < parts->length; i++)
    if (texts[i]->bytes[0] == 0) return text_of(texts[i]->bytes, texts[i]->length);
  ByteBuffer rows = {0}, room = {0};
  int64_t count = 0;
  jez_begin_text();
  for (int32_t i = 0; i < parts->length; i++) {
    int64_t more;
    memcpy(&more, texts[i]->bytes + 1, 8);
    byte_add(&rows, texts[i]->bytes + 9, (size_t)texts[i]->length - 9);
    count += more;
    if (count > 0 && (rows.length >= AVRO_BLOCK || i + 1 == parts->length)) {
      avro_put_block(&rows, count, (AvroCodec)codec, sync, &room);
      count = 0;
    }
  }
  free(rows.bytes);
  free(room.bytes);
  return jez_end_text();
}

Text *jez_avro_sync(void) {
  char bytes[AVRO_SYNC];
  if (getentropy(bytes, sizeof bytes) != 0) abort();
  return text_of(bytes, sizeof bytes);
}

Text *jez_avro_header(const Text *schema, int32_t codec, const Text *sync) {
  jez_begin_text();
  put("Obj\1", 4);
  avro_put_long(2);
  const char *values[] = {"avro.schema", schema->bytes, "avro.codec", avro_codecs[codec]};
  size_t sizes[] = {11, (size_t)schema->length, 10, strlen(avro_codecs[codec])};
  for (int i = 0; i < 4; i++) {
    avro_put_long((int64_t)sizes[i]);
    put(values[i], sizes[i]);
  }
  put_char(0);
  put(sync->bytes, AVRO_SYNC);
  return jez_end_text();
}

// How many characters of a reason are the path in front of it.
static int64_t avro_path_size(const char *path, int32_t start) {
  int64_t size = 0;
  for (const char *at = path + start; at < path + 200; at++) size += ((unsigned char)*at & 0xC0) != 0x80;
  return size;
}

// The bytes from `from` on as JSON. The first number is 1 if there is a problem, which is the result then, and the
// second one is how many characters of it are its path.
Text *jez_avro_decode(const Array *bytes, int32_t from, const Text *writer, const Text *reader, Array *numbers) {
  int64_t *result = (int64_t *)(numbers + 1);
  AvroSchema *w = avro_schema(writer->bytes, writer->length), *r = reader->length == 0 ? NULL : avro_schema(reader->bytes, reader->length);
  AvroPlans *plans = avro_plans(w, r);
  AvroReader state = avro_reader((const unsigned char *)(bytes + 1) + from, (size_t)(bytes->length - from));
  jez_begin_text();
  if (avro_decode(&state, plans->root) && state.at < state.end) avro_fail(&state, "%lld bytes are left behind the value", (long long)(state.end - state.at));
  Text *text = jez_end_text();
  result[0] = state.problem[0] != 0;
  if (result[0]) {
    json_drop_text(text);
    text = avro_reason(&state);
    result[1] = avro_path_size(state.path, state.path_start);
  }
  avro_plans_done(plans);
  if (r != NULL) avro_done(r);
  avro_done(w);
  return text;
}

// One value in Avro's form. The numbers are as above.
Text *jez_avro_encode(const Text *json, const Text *schema, Array *numbers) {
  AvroSchema *s = avro_schema(schema->bytes, schema->length);
  AvroWriter w;
  avro_open_writer(&w, json->bytes, json->bytes + json->length);
  jez_begin_text();
  avro_encode(&w, s->root);
  Text *text = jez_end_text();
  bool is_wrong = w.problem[0] != 0;
  int64_t *result = (int64_t *)(numbers + 1);
  result[0] = is_wrong;
  if (is_wrong) {
    json_drop_text(text);
    text = avro_refusal(&w);
    result[1] = avro_path_size(w.path, w.path_start);
  }
  avro_done(s);
  return text;
}
