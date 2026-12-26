// The arguments of the program, and lines from the standard input.

static int32_t argument_count = 0;
static char **argument_values = NULL;

void jez_start(int32_t count, char **values) {
  argument_count = count;
  argument_values = values;
}

// Puts U+FFFD in place of each byte that isn't part of a character in UTF-8.
Text *readable_text(const char *bytes, size_t length) {
  if (length > INT32_MAX / 3) jez_stop("a text from outside the program is too long", 43);
  const unsigned char *b = (const unsigned char *)bytes;
  if (is_utf8(b, (int32_t)length)) return text_of(bytes, (int64_t)length);
  char *result = malloc(length * 3);
  if (result == NULL) out_of_memory();
  size_t size = 0;
  for (size_t i = 0; i < length;) {
    int32_t width = b[i] < 0x80 ? 1 : b[i] < 0xE0 ? 2 : b[i] < 0xF0 ? 3 : 4;
    if (length - i >= (size_t)width && is_utf8(b + i, width)) {
      memcpy(result + size, b + i, (size_t)width);
      size += (size_t)width;
      i += (size_t)width;
    } else {
      memcpy(result + size, "\xEF\xBF\xBD", 3);
      size += 3;
      i++;
    }
  }
  Text *text = text_of(result, (int64_t)size);
  free(result);
  return text;
}

// The first value is the name of the program.
int32_t jez_argument_count(void) { return argument_count > 0 ? argument_count - 1 : 0; }

Text *jez_argument(int32_t index) { return readable_text(argument_values[index + 1], strlen(argument_values[index + 1])); }

typedef struct {
  char *bytes;
  size_t capacity;
  ssize_t length;  // -1 at the end of the input
} Line;

#ifdef JEZ_THREADS
// One helper thread reads the lines, because nothing can stop it while it waits
// for one. If the `Future` that asked is cancelled, the next one gets the line.
// This doesn't use `stdin`, which would stay locked, also when the program ends.

static struct {
  pthread_mutex_t lock;
  bool is_reading, has_line;
  Line line;
  Waiting *waiting;  // the first one gets the next line
  Job job;

  // Only for the thread that reads.
  char bytes[8192];
  size_t at, end;
} lines = {.lock = PTHREAD_MUTEX_INITIALIZER};

static void read_line(Line *line) {
  line->length = 0;
  for (;;) {
    if (lines.at == lines.end) {
      ssize_t size;
      do size = read(STDIN_FILENO, lines.bytes, sizeof lines.bytes);
      while (size < 0 && errno == EINTR);
      lines.at = 0;
      lines.end = size > 0 ? (size_t)size : 0;
      if (size <= 0) {
        if (line->length == 0) line->length = -1;
        return;
      }
    }
    const char *start = lines.bytes + lines.at;
    const char *found = memchr(start, '\n', lines.end - lines.at);
    size_t size = found != NULL ? (size_t)(found - start) + 1 : lines.end - lines.at;
    if (line->capacity - (size_t)line->length < size) {
      line->capacity = ((size_t)line->length + size) * 2;
      line->bytes = realloc(line->bytes, line->capacity);
      if (line->bytes == NULL) out_of_memory();
    }
    memcpy(line->bytes + line->length, start, size);
    line->length += (ssize_t)size;
    lines.at += size;
    if (found != NULL) return;
  }
}

static void read_shared_line(void *unused) {
  (void)unused;
  Line line = {NULL, 0, 0};
  read_line(&line);
  pthread_mutex_lock(&lines.lock);
  lines.line = line;
  lines.has_line = true;
  lines.is_reading = false;
  if (lines.waiting != NULL) wake_waiting(lines.waiting->fiber);
  pthread_mutex_unlock(&lines.lock);
}

// Returns -1 also if the `Future` is cancelled.
static Line next_line(void) {
  Line line = {NULL, 0, -1};
  Worker *worker = own->worker;
  pthread_mutex_lock(&lines.lock);
  if (worker == NULL) read_line(&line);
  else {
    Waiting waiting = {worker->current, NULL, true};
    Waiting **last = &lines.waiting;
    while (*last != NULL) last = &(*last)->next;
    *last = &waiting;
    while (!is_cancelled(worker->current)) {
      if (lines.has_line && lines.waiting == &waiting) {
        line = lines.line;
        lines.has_line = false;
        break;
      }
      if (!lines.has_line && !lines.is_reading) {
        lines.is_reading = true;
        lines.job = (Job){read_shared_line, NULL, NULL, NULL};
        start_job(&lines.job);
      }
      begin_wait(worker->current, false);
      pthread_mutex_unlock(&lines.lock);
      wait_for_call(worker, 0);
      pthread_mutex_lock(&lines.lock);
    }
    remove_waiting(&lines.waiting, &waiting);
    // The next one takes the line, or starts to read another one.
    if (lines.waiting != NULL) wake_waiting(lines.waiting->fiber);
  }
  pthread_mutex_unlock(&lines.lock);
  return line;
}
#else
static Line next_line(void) {
  Line line = {own->line_bytes, own->line_capacity, 0};
  own->line_bytes = NULL;
  line.length = getline(&line.bytes, &line.capacity, stdin);
  return line;
}
#endif

// Returns whether there was a line. The end of the line is not part of it. The
// line stays in `line_bytes` until `jez_input_text` takes it.
bool jez_input_read(const Text *question) {
  fwrite(question->bytes, 1, (size_t)question->length, stdout);
  fflush(stdout);
  Line line = next_line();
  Own *mine = own;
  free(mine->line_bytes);
  mine->line_bytes = line.bytes;
  mine->line_capacity = line.capacity;
  if (line.length < 0) return false;
  size_t length = (size_t)line.length;
  if (length > 0 && line.bytes[length - 1] == '\n') length--;
  if (length > 0 && line.bytes[length - 1] == '\r') length--;
  mine->line_length = length;
  return true;
}

Text *jez_input_text(void) { return readable_text(own->line_bytes, own->line_length); }

void jez_print_error(const Text *message) {
  fflush(stdout);
  fwrite(message->bytes, 1, (size_t)message->length, stderr);
  fputc('\n', stderr);
}

static int test_status;

bool jez_test_chosen(int32_t index) { return argument_count > 1 && atoi(argument_values[1]) == index; }

// Several threads can fail at the same time. The message goes out in one piece.
void jez_test_failed(const Text *message) {
  __atomic_store_n(&test_status, 1, __ATOMIC_RELAXED);
  jez_print_error(message);
}

int64_t jez_test_status(void) { return __atomic_load_n(&test_status, __ATOMIC_RELAXED); }
