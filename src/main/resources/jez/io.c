// Reads and writes files.

#include <errno.h>
#include <fcntl.h>
#include <glob.h>
#include <sys/stat.h>

char *copy_of(const Text *text) {
  char *copy = malloc((size_t)text->length + 1);
  if (copy == NULL) out_of_memory();
  memcpy(copy, text->bytes, (size_t)text->length);
  copy[text->length] = 0;
  return copy;
}

bool is_utf8(const unsigned char *b, int32_t length) {
  int32_t i = 0;
  while (i < length) {
    // Most texts have long parts of plain characters, whose highest bit is 0.
    uint64_t next[2];
    while (length - i >= (int32_t)sizeof next && (memcpy(next, b + i, sizeof next), ((next[0] | next[1]) & 0x8080808080808080) == 0)) i += (int32_t)sizeof next;
    if (i == length) break;
    if (b[i] < 0x80) {
      i++;
      continue;
    }
    int32_t more = b[i] >= 0xC2 && b[i] < 0xE0 ? 1 : (b[i] & 0xF0) == 0xE0 ? 2 : b[i] >= 0xF0 && b[i] < 0xF5 ? 3 : 0;
    if (more == 0 || length - i <= more) return false;
    for (int32_t j = 1; j <= more; j++)
      if ((b[i + j] & 0xC0) != 0x80) return false;
    // No longer forms of small numbers, no halves of pairs, and nothing above 10FFFF.
    if ((b[i] == 0xE0 && b[i + 1] < 0xA0) || (b[i] == 0xED && b[i + 1] > 0x9F) || (b[i] == 0xF0 && b[i + 1] < 0x90) ||
        (b[i] == 0xF4 && b[i + 1] > 0x8F))
      return false;
    i += more + 1;
  }
  return true;
}

// The number of the output that a path names, or -1. Linux would open the file behind it once more, with a place of its
// own, so that what the program prints and what it writes there would replace each other.
static int output_of(const char *name) {
  if (strcmp(name, "/dev/stdout") == 0 || strcmp(name, "/dev/fd/1") == 0) return STDOUT_FILENO;
  return strcmp(name, "/dev/stderr") == 0 || strcmp(name, "/dev/fd/2") == 0 ? STDERR_FILENO : -1;
}

// Returns NULL and sets `errno` if that fails.
static FILE *open_file(const Text *path, const char *mode) {
  char *name = copy_of(path);
  int output = mode[0] != 'r' && strlen(name) == (size_t)path->length ? output_of(name) : -1;
  if (output >= 0) {
    free(name);
    // What the program has printed before comes first.
    fflush(stdout);
    int same = dup(output);
    FILE *file = same < 0 ? NULL : fdopen(same, "wb");
    if (file == NULL && same >= 0) close(same);
    return file;
  }
  // A 0 inside the name would cut it short and could open another file.
  FILE *file = strlen(name) == (size_t)path->length ? fopen(name, mode) : (errno = ENOENT, NULL);
  int error = errno;
  free(name);
  errno = error;
  return file;
}

// Reads all that is left of a file, whose bytes the caller has to free. Returns 0, or the error.
static int read_rest(FILE *file, char **result, size_t *result_size) {
  size_t size = 0, capacity = 1 << 16;
  // One byte more than the file has, so that reading sees its end at once.
  struct stat about;
  if (fstat(fileno(file), &about) == 0 && S_ISREG(about.st_mode) && about.st_size > 0) capacity = (size_t)about.st_size + 1;
  char *bytes = malloc(capacity);
  if (bytes == NULL) out_of_memory();
  size_t count;
  while ((count = fread(bytes + size, 1, capacity - size, file)) > 0) {
    size += count;
    if (size == capacity) {
      capacity *= 2;
      bytes = realloc(bytes, capacity);
      if (bytes == NULL) out_of_memory();
    }
  }
  int error = ferror(file) ? errno : 0;
  if (error != 0) {
    free(bytes);
    return error;
  }
  *result = bytes;
  *result_size = size;
  return 0;
}

static int read_file(const Text *path, char **result, size_t *result_size) {
  FILE *file = open_file(path, "rb");
  if (file == NULL) return errno;
  int error = read_rest(file, result, result_size);
  fclose(file);
  return error;
}

static Text *reason_of(int error) {
  char reason[256];
  if (strerror_r(error, reason, sizeof reason) != 0) snprintf(reason, sizeof reason, "error %d", error);
  return text_of(reason, (int64_t)strlen(reason));
}

typedef struct {
  const Text *path;
  char *bytes;
  size_t size;
  int error;
} Reading;

static void do_read(void *data) {
  Reading *reading = data;
  reading->error = read_file(reading->path, &reading->bytes, &reading->size);
}

typedef struct {
  const Text *path;
  const char *bytes;
  size_t size;
  bool adds;
  int error;
} Writing;

static void do_write(void *data) {
  Writing *writing = data;
  FILE *file = open_file(writing->path, writing->adds ? "ab" : "wb");
  if (file == NULL) {
    writing->error = errno;
    return;
  }
  writing->error = fwrite(writing->bytes, 1, writing->size, file) < writing->size ? errno : 0;
  // The last part is only written now, so this can fail too.
  if (fclose(file) != 0 && writing->error == 0) writing->error = errno;
}

// These two return an empty text, or what went wrong.

Text *jez_file_write_bytes(const Text *path, const Array *bytes, bool adds) {
  Writing writing = {path, (const char *)(bytes + 1), (size_t)bytes->length, adds, 0};
  block(do_write, &writing);
  return writing.error == 0 ? text_of("", 0) : reason_of(writing.error);
}

// What has been read stays in `read_bytes` until `jez_file_text` or `jez_file_bytes` takes it.
Text *jez_file_read(const Text *path, bool is_text) {
  Reading reading = {.path = path};
  block(do_read, &reading);
  if (reading.error != 0) return reason_of(reading.error);
  Own *mine = own;
  mine->read_bytes = reading.bytes;
  mine->read_size = reading.size;
  const char *problem = mine->read_size > INT32_MAX ? "it has more than 2147483647 bytes"
                        : is_text && !is_utf8((const unsigned char *)mine->read_bytes, (int32_t)mine->read_size) ? "it is not text in UTF-8" : "";
  if (*problem != 0) free(mine->read_bytes);
  return text_of(problem, (int64_t)strlen(problem));
}

Text *jez_file_write(const Text *path, const Text *text, bool adds) {
  Writing writing = {path, text->bytes, (size_t)text->length, adds, 0};
  block(do_write, &writing);
  return writing.error == 0 ? text_of("", 0) : reason_of(writing.error);
}

int32_t jez_file_size(void) { return (int32_t)own->read_size; }

void jez_file_bytes(Array *to) {
  Own *mine = own;
  memcpy(to + 1, mine->read_bytes, mine->read_size);
  free(mine->read_bytes);
  mine->read_bytes = NULL;
}

Text *jez_file_text(void) {
  Own *mine = own;
  Text *text = text_of(mine->read_bytes, (int64_t)mine->read_size);
  free(mine->read_bytes);
  mine->read_bytes = NULL;
  return text;
}

// Reading in parts. Each call opens the file and closes it again, so nothing has
// to be cleaned up if the work ends early.

// Lies in an Array[Long] of 'library.jez'.
typedef struct {
  int64_t device, node;  // tell whether it is still the same file
  int64_t size, at;
  int64_t is_whole;      // all of it waits in `read_bytes`, because it is small or no file on a disk
} Source;

typedef struct {
  const Text *path;
  Source *source;
  char *to;     // for a whole file, `do_open` makes it
  size_t size;
  int error;
  const char *problem;
  bool in_parts;
} PartReading;

static void do_open(void *data) {
  PartReading *reading = data;
  FILE *file = open_file(reading->path, "rb");
  struct stat about;
  if (file == NULL || fstat(fileno(file), &about) != 0) reading->error = errno;
  else if (S_ISDIR(about.st_mode)) reading->error = EISDIR;
  else if (reading->in_parts && !S_ISREG(about.st_mode)) reading->problem = "only a file on a disk can be read in chunks";
  else {
    bool is_whole = !S_ISREG(about.st_mode) || about.st_size <= 1 << 18;
    *reading->source = (Source){(int64_t)about.st_dev, (int64_t)about.st_ino, (int64_t)about.st_size, 0, is_whole};
    if (is_whole) reading->error = read_rest(file, &reading->to, &reading->size);
  }
  if (file != NULL) fclose(file);
}

static void do_read_part(void *data) {
  PartReading *reading = data;
  Source *source = reading->source;
  FILE *file = open_file(reading->path, "rb");
  struct stat about;
  if (file == NULL || fstat(fileno(file), &about) != 0) {
    reading->error = errno;
    if (file != NULL) fclose(file);
    return;
  }
  if (source->device != (int64_t)about.st_dev || source->node != (int64_t)about.st_ino) {
    reading->problem = "another file has replaced it in the meantime";
  } else {
    size_t done = 0;
    while (done < reading->size) {
      ssize_t count = pread(fileno(file), reading->to + done, reading->size - done, (off_t)(source->at + (int64_t)done));
      if (count < 0 && errno == EINTR) continue;
      if (count < 0) reading->error = errno;
      if (count == 0) reading->problem = "it has become shorter in the meantime";
      if (count <= 0) break;
      done += (size_t)count;
    }
    source->at += (int64_t)done;
  }
  fclose(file);
}

static Text *problem_of(const PartReading *reading) {
  if (reading->error != 0) return reason_of(reading->error);
  return reading->problem != NULL ? text_of(reading->problem, (int64_t)strlen(reading->problem)) : text_of("", 0);
}

// These two return an empty text, or what went wrong.

// `in_parts` rejects what can only be read at once.
Text *jez_file_open(const Text *path, bool in_parts, Array *state) {
  Source *source = (Source *)(state + 1);
  PartReading opening = {.path = path, .source = source, .in_parts = in_parts};
  block(do_open, &opening);
  if (opening.error != 0 || opening.problem != NULL || !source->is_whole) return problem_of(&opening);
  if (opening.size > INT32_MAX) {
    free(opening.to);
    opening.problem = "it has more than 2147483647 bytes, and is not a file on a disk";
    return problem_of(&opening);
  }
  Own *mine = own;
  mine->read_bytes = opening.to;
  mine->read_size = opening.size;
  source->size = source->at = (int64_t)opening.size;
  return problem_of(&opening);
}

// Fills an array with `kept` bytes from another one and the next bytes of the file.
Text *jez_file_part(const Text *path, Array *state, const Array *from, int32_t start, int32_t kept, Array *to) {
  char *bytes = (char *)(to + 1);
  memcpy(bytes, (const char *)(from + 1) + start, (size_t)kept);
  PartReading reading = {.path = path, .source = (Source *)(state + 1), .to = bytes + kept, .size = (size_t)(to->length - kept)};
  if (reading.size > 0) block(do_read_part, &reading);
  return problem_of(&reading);
}

// Writing a file that only gets its name once all of it is there.

enum { DRAFT_ENDING = 14 };

// The files that are not complete yet. If the work that writes one is cancelled, or
// the program stops, they are deleted. `writer` is a `Fiber`, or NULL outside of one.
typedef struct Draft {
  struct Draft *next;
  const void *writer;
  char *path;
} Draft;

static pthread_mutex_t drafts_lock = PTHREAD_MUTEX_INITIALIZER;
static Draft *_Atomic drafts;

static const void *this_writer(void) {
#ifdef JEZ_THREADS
  return own->worker == NULL ? NULL : own->worker->current;
#else
  return NULL;
#endif
}

static void delete_all_drafts(void) {
  pthread_mutex_lock(&drafts_lock);
  for (Draft *draft = drafts; draft != NULL; draft = draft->next) unlink(draft->path);
  pthread_mutex_unlock(&drafts_lock);
}

static void remember_draft(const char *path) {
  Draft *draft = malloc(sizeof *draft);
  if (draft == NULL) out_of_memory();
  *draft = (Draft){.writer = this_writer(), .path = strdup(path)};
  if (draft->path == NULL) out_of_memory();
  static bool is_ready = false;
  pthread_mutex_lock(&drafts_lock);
  if (!is_ready) atexit(delete_all_drafts);
  is_ready = true;
  draft->next = drafts;
  drafts = draft;
  pthread_mutex_unlock(&drafts_lock);
}

// Forgets the one with this path, or deletes all of a writer if `path` is NULL.
static void end_drafts(const void *writer, const char *path) {
  pthread_mutex_lock(&drafts_lock);
  Draft *kept = NULL, *next;
  for (Draft *draft = drafts; draft != NULL; draft = next) {
    next = draft->next;
    if (path != NULL ? strcmp(draft->path, path) == 0 : draft->writer == writer) {
      if (path == NULL) unlink(draft->path);
      free(draft->path);
      free(draft);
    } else {
      draft->next = kept;
      kept = draft;
    }
  }
  drafts = kept;
  pthread_mutex_unlock(&drafts_lock);
}

#ifdef JEZ_THREADS
static void delete_drafts(const void *writer) {
  if (drafts != NULL) end_drafts(writer, NULL);
}
#endif

// Creates an empty file next to the one that it will replace, and returns its
// path, or what went wrong. `state` has the error, and 1 or 2 to write to the path itself.
// With 1, that has to happen at once, because whoever reads it sees an end after each time.
Text *jez_file_draft(const Text *path, Array *state) {
  int64_t *result = (int64_t *)(state + 1);
  result[0] = result[1] = 0;
  char *name = copy_of(path);
  struct stat about;
  bool exists = strlen(name) == (size_t)path->length && stat(name, &about) == 0;
  if (strlen(name) != (size_t)path->length) result[0] = ENOENT;
  else if (exists && S_ISDIR(about.st_mode)) result[0] = EISDIR;
  else if (exists && strncmp(name, "/dev/", 5) == 0) result[1] = 2;
  else if (exists && !S_ISREG(about.st_mode)) result[1] = 1;
  if (result[0] != 0 || result[1] != 0) {
    free(name);
    // What the program has printed before comes first, if this is the same place.
    if (result[1] != 0) fflush(stdout);
    return result[0] != 0 ? reason_of((int)result[0]) : text_of(path->bytes, path->length);
  }
  // A link stays, and the file that it leads to is replaced.
  struct stat link;
  if (exists && lstat(name, &link) == 0 && S_ISLNK(link.st_mode)) {
    char *real = realpath(name, NULL);
    if (real != NULL && is_utf8((const unsigned char *)real, (int32_t)strlen(real))) {
      free(name);
      name = real;
    } else free(real);
  }
  size_t length = strlen(name);
  char *draft = malloc(length + DRAFT_ENDING + 1);
  if (draft == NULL) out_of_memory();
  memcpy(draft, name, length);
  struct timespec now;
  clock_gettime(CLOCK_REALTIME, &now);
  uint32_t number = (uint32_t)now.tv_nsec ^ (uint32_t)getpid() << 12 ^ (uint32_t)(uintptr_t)own;
  int file;
  do snprintf(draft + length, DRAFT_ENDING + 1, ".part-%08x", number++);
  while ((file = open(draft, O_WRONLY | O_CREAT | O_EXCL | O_CLOEXEC, 0666)) < 0 && errno == EEXIST);
  if (file < 0) result[0] = errno;
  else {
    if (exists) fchmod(file, about.st_mode & 07777);
    close(file);
    remember_draft(draft);
  }
  Text *made = file < 0 ? reason_of((int)result[0]) : text_of(draft, (int64_t)(length + DRAFT_ENDING));
  free(draft);
  free(name);
  return made;
}

// Gives the file its name, or deletes it. Returns an empty text, or what went wrong.
Text *jez_file_finish(const Text *draft, bool is_right) {
  char *from = copy_of(draft), *to = copy_of(draft);
  to[draft->length - DRAFT_ENDING] = 0;
  int error = is_right && rename(from, to) != 0 ? errno : 0;
  if (!is_right || error != 0) unlink(from);
  end_drafts(NULL, from);
  free(from);
  free(to);
  return error == 0 ? text_of("", 0) : reason_of(error);
}

typedef struct {
  const Text *path;
  const Array *texts;
  int error;
} TextsWriting;

static void do_write_texts(void *data) {
  TextsWriting *writing = data;
  FILE *file = open_file(writing->path, "ab");
  if (file == NULL) {
    writing->error = errno;
    return;
  }
  Text *const *texts = (Text *const *)(writing->texts + 1);
  for (int32_t i = 0; i < writing->texts->length && writing->error == 0; i++)
    if (fwrite(texts[i]->bytes, 1, (size_t)texts[i]->length, file) < (size_t)texts[i]->length) writing->error = errno;
  if (fclose(file) != 0 && writing->error == 0) writing->error = errno;
}

bool jez_starts_with_zero(const Text *text) { return text->length > 0 && text->bytes[0] == 0; }

// Adds texts to the end of a file.
Text *jez_file_write_texts(const Text *path, const Array *texts) {
  TextsWriting writing = {path, texts, 0};
  block(do_write_texts, &writing);
  return writing.error == 0 ? text_of("", 0) : reason_of(writing.error);
}

// Finds the files that a path with '*' stands for.

typedef struct {
  const Text *path;
  int64_t *state;  // the paths, how many there are, and whether all of them are texts
} Matching;

static void do_match(void *data) {
  Matching *matching = data;
  char *path = copy_of(matching->path), **found = NULL;
  size_t length = strlen(path), count = 0;
  struct stat about;
  if (strchr(path, '*') == NULL || stat(path, &about) == 0) {
    found = malloc(sizeof *found);
    if (found == NULL) out_of_memory();
    found[count++] = path;
  } else {
    // Only '*' has a meaning.
    char *pattern = malloc(length * 2 + 1), *to = pattern;
    if (pattern == NULL) out_of_memory();
    for (const char *at = path; *at != 0; at++) {
      if (*at == '?' || *at == '[' || *at == '\\') *to++ = '\\';
      *to++ = *at;
    }
    *to = 0;
    glob_t all;
    if (glob(pattern, 0, NULL, &all) == 0) {
      found = malloc((all.gl_pathc + 1) * sizeof *found);
      if (found == NULL) out_of_memory();
      for (; count < all.gl_pathc; count++) {
        found[count] = strdup(all.gl_pathv[count]);
        if (found[count] == NULL) out_of_memory();
        if (!is_utf8((const unsigned char *)found[count], (int32_t)strlen(found[count]))) matching->state[2] = 0;
      }
    }
    globfree(&all);
    free(pattern);
    free(path);
  }
  matching->state[0] = (int64_t)(intptr_t)found;
  matching->state[1] = (int64_t)count;
}

// Returns how many there are, or -1 if one of them has a name that isn't a text.
int32_t jez_file_match(const Text *path, Array *state) {
  Matching matching = {path, (int64_t *)(state + 1)};
  matching.state[2] = 1;
  block(do_match, &matching);
  return matching.state[2] ? (int32_t)matching.state[1] : -1;
}

Text *jez_file_matched(Array *state, int32_t index) {
  char **found = (char **)(intptr_t)((int64_t *)(state + 1))[0];
  return text_of(found[index], (int64_t)strlen(found[index]));
}

void jez_file_match_end(Array *state) {
  int64_t *all = (int64_t *)(state + 1);
  char **found = (char **)(intptr_t)all[0];
  for (int64_t i = 0; i < all[1]; i++) free(found[i]);
  free(found);
}
