// The part of every jez program that is written in C. The compiler links it in.

#ifdef __APPLE__
#include <malloc/malloc.h>
#include <sys/random.h>
#else
#include <malloc.h>
#endif
#include <math.h>
#include <pthread.h>
#include <sched.h>
#include <stdatomic.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <unistd.h>

// What each thread has for itself. The compiler's code uses the fields up to
// `freed`, so `Emitter.scala` has to know their order. The others are explained
// below, where they are used.
//
// The gaps make programs up to 80% faster. Without them, clang reads two of the
// fields at once, and the processor waits if one of them was only just written.
typedef struct {
  void *free_lists[17];
  void **dead_start, *gap_1, **dead_top, *gap_2, **dead_end;
  int32_t freed[17];  // how many objects came into each list since `jez_set_aside`
  char *chunk;  // where the next block starts
  size_t chunk_left;
  char *block[17];  // what is left of a new block for each size class
  size_t block_left[17];
  void *returned[17];
  void *set_aside[17];
  int32_t returned_count[17];
  bool is_capturing;
  char *captured;
  size_t captured_start, captured_length, captured_capacity;
  char *read_bytes;
  size_t read_size;
  char *line_bytes;
  size_t line_capacity, line_length;
  struct Worker *worker;  // in `futures.c`
  int32_t locks;          // how many `Shared`s it uses at the moment
  char *net_bytes;        // in `net.c`, as the next one
  uint32_t net_events;
} Own;

// Only a program with JEZ_THREADS has several threads. On Macs, a variable of a
// thread costs a call each time, because the system creates it when it is needed.
// JEZ_OWN_SLOT reads the thread's address of its data directly instead, as Go does.
#ifndef JEZ_THREADS
Own jez_own;
#define own (&jez_own)
#elif !defined JEZ_OWN_SLOT
_Thread_local Own jez_own;
#define own (&jez_own)
#else
static pthread_key_t own_key;
int64_t jez_own_offset;

static inline Own *own_data(void) {
  uintptr_t slots;
  __asm__("mrs %0, TPIDRRO_EL0" : "=r"(slots));
  return *(Own **)((slots & ~(uintptr_t)7) + (uintptr_t)jez_own_offset);
}
#define own own_data()

// Runs before everything else that uses this file.
__attribute__((constructor(101))) static void prepare_first_thread(void) {
  static Own first;
  if (pthread_key_create(&own_key, NULL) != 0 || pthread_setspecific(own_key, &first) != 0) abort();
  jez_own_offset = (int64_t)own_key * 8;
  if (own != &first) abort();
}
#endif

static void out_of_memory(void);

// Where the functions below write to: the standard output, or the text that is
// being put together between `jez_begin_text` and `jez_end_text`. A value can
// put together texts while it is written into another one, so `captured` can hold
// several unfinished texts, each after the start of the one around it.

static void put(const char *text, size_t length) {
  Own *mine = own;
  if (!mine->is_capturing) {
    fwrite(text, 1, length, stdout);
    return;
  }
  if (mine->captured_capacity - mine->captured_length < length) {
    mine->captured_capacity = (mine->captured_length + length) * 2;
    mine->captured = realloc(mine->captured, mine->captured_capacity);
    if (mine->captured == NULL) out_of_memory();
  }
  memcpy(mine->captured + mine->captured_length, text, length);
  mine->captured_length += length;
}

static void put_text(const char *text) { put(text, strlen(text)); }

static void put_char(char c) { put(&c, 1); }

void jez_write_text(const char *text, int64_t length) { put(text, (size_t)length); }

void jez_write_bool(bool value) { put_text(value ? "true" : "false"); }

static void put_whole(uint64_t rest, bool is_negative) {
  char buffer[20];
  char *start = buffer + sizeof buffer;
  do {
    *--start = (char)('0' + rest % 10);
    rest /= 10;
  } while (rest != 0);
  if (is_negative) *--start = '-';
  put(start, (size_t)(buffer + sizeof buffer - start));
}

// Negating as unsigned also works for the smallest number.
void jez_write_int64(int64_t value) { put_whole(value < 0 ? -(uint64_t)value : (uint64_t)value, value < 0); }
void jez_write_uint64(int64_t value) { put_whole((uint64_t)value, false); }

// Writes a hash of an object's address. Objects start at a multiple of 16, and
// each step can be undone, so two objects within 64 GB never get the same hash.
void jez_write_identity(const void *data) {
  uint32_t hash = (uint32_t)((uintptr_t)data >> 4);
  hash = (hash ^ hash >> 16) * 0x45d9f3bu;
  hash = (hash ^ hash >> 16) * 0x45d9f3bu;
  char text[9];
  snprintf(text, sizeof text, "%08x", hash ^ hash >> 16);
  put(text, 8);
}

void jez_write_float64(double value) {
  char text[26];
  int length = decimal_to_text(value, text);
  put(text, (size_t)length);
}

void jez_write_float32(float value) {
  char text[26];
  int length = single_to_text(value, text);
  put(text, (size_t)length);
}

// Numbers with 16 bits. The processor converts them, except in the first x86-64 processors.
static inline uint32_t bits_of_single(float value) {
  uint32_t bits;
  memcpy(&bits, &value, sizeof bits);
  return bits;
}

static inline float single_of_bits(uint32_t bits) {
  float value;
  memcpy(&value, &bits, sizeof value);
  return value;
}

static inline float half_to_single(uint16_t half) {
  // The factor corrects the exponent, also for numbers that have none of their own.
  uint32_t bits = bits_of_single(single_of_bits((half & 0x7fffu) << 13) * 0x1p112f);
  uint32_t special = (half & 0x7c00u) == 0x7c00u ? 0x7f800000u : 0;
  return single_of_bits(bits | special | (half & 0x8000u) << 16);
}

// Gives the closest number, and the even one of two that are equally close.
static inline uint16_t single_to_half(float value) {
  uint32_t bits = bits_of_single(value), size = bits & 0x7fffffffu;
  uint32_t normal = size - (112u << 23), rounded = (normal + 0xfffu + (normal >> 13 & 1)) >> 13;
  uint32_t tiny = bits_of_single(single_of_bits(size) + 0.5f) - 0x3f000000u;
  uint32_t special = size > 0x7f800000u ? 0x7e00u : 0x7c00u;
  uint32_t result = size >= 0x47800000u ? special : size < 0x38800000u ? tiny : rounded;
  return (uint16_t)(result | (bits >> 16 & 0x8000u));
}

#if defined(__x86_64__)
// Clang calls these for the first x86-64 processors. Older systems don't have them.
__attribute__((weak)) float __extendhfsf2(_Float16 value) {
  uint16_t bits;
  memcpy(&bits, &value, sizeof bits);
  return half_to_single(bits);
}

__attribute__((weak)) _Float16 __truncsfhf2(float value) {
  uint16_t bits = single_to_half(value);
  _Float16 result;
  memcpy(&result, &bits, sizeof result);
  return result;
}

__attribute__((weak)) _Float16 __truncdfhf2(double value) {
  // Rounding twice is only right if the last bit tells that something was cut off.
  float single = (float)value;
  if ((double)single != value && value == value && value - value == 0) {
    uint32_t bits = bits_of_single(single);
    if (fabs((double)single) > fabs(value)) bits--;
    single = single_of_bits(bits | 1);
  }
  return __truncsfhf2(single);
}
#endif

// Writes the fewest digits that give the same number with 16 bits.
void jez_write_float16(float value) {
  uint16_t half = single_to_half(value);
  if (value - value == 0) {
    for (int digits = 0; digits < 5; digits++) {
      char text[24];
      snprintf(text, sizeof text, "%.*e", digits, (double)value);
      float shorter = strtof(text, NULL);
      if (single_to_half(shorter) != half) continue;
      value = shorter;
      break;
    }
  }
  jez_write_float32(value);
}

// Only one thread can stop the program. Others that try it wait until it has ended.
static void begin_to_stop(void) {
  static pthread_mutex_t stopping = PTHREAD_MUTEX_INITIALIZER;
  pthread_mutex_lock(&stopping);
}

_Noreturn void jez_stop(const char *message, int64_t length) {
  begin_to_stop();
  fflush(stdout);
  fwrite(message, 1, (size_t)length, stderr);
  fputc('\n', stderr);
  exit(1);
}

_Noreturn void jez_stop_at_index(const char *message, int64_t length, int32_t index, int32_t size) {
  begin_to_stop();
  fflush(stdout);
  fwrite(message, 1, (size_t)length, stderr);
  fprintf(stderr, "there is no element %d, because the size is %d\n", index, size);
  exit(1);
}

static void out_of_memory(void) { jez_stop("out of memory", 13); }

// Memory for objects that are too large for a size class, and for all objects
// in a program that is compiled with JEZ_CHECK_MEMORY. Such a program never
// reuses memory, overwrites what it frees, and reports what it did not free.
// It stops at 4 GB, so that a mistake doesn't take all the memory of the computer.
// With clang's AddressSanitizer, it does give memory back, because that finds
// everything that reads it later. On Linux, it would also report it as lost.

#if defined __has_feature
#if __has_feature(address_sanitizer)
#define JEZ_FINDS_LATE_READS
#endif
#endif

#ifdef JEZ_CHECK_MEMORY
static _Atomic int64_t live_objects = 0;
static _Atomic int64_t allocated_bytes = 0;

__attribute__((destructor)) static void report_live_objects(void) {
  if (live_objects != 0) fprintf(stderr, "%lld objects not freed\n", (long long)live_objects);
}
#endif

void *jez_allocate(int64_t size) {
#ifdef JEZ_CHECK_MEMORY
  if ((allocated_bytes += size) > 4ll << 30) jez_stop("this test needs more than 4 GB of memory", 40);
#endif
  void *data = malloc((size_t)size);
  if (data == NULL) out_of_memory();
#ifdef JEZ_CHECK_MEMORY
  live_objects++;
#endif
  return data;
}

void jez_release(void *data) {
#ifdef JEZ_CHECK_MEMORY
  live_objects--;
#endif
#if defined JEZ_CHECK_MEMORY && !defined JEZ_FINDS_LATE_READS
  memset(data, 0xDD, 16);  // no object is smaller
#else
  free(data);
#endif
}

// Memory for small objects. Class n is for objects of up to n * 16 bytes. The
// compiler's code takes objects from the thread's `free_lists` and puts them back.
//
// The last object that was freed is the next one to be used, because it is still in
// the cache. But if a program frees a lot, for example a large tree, then such a list
// goes back and forth through all of the memory, and so would the data that is made
// next: going through a list was 30 times slower then. So a thread counts what it
// frees. After 256 KB, it sets the list aside. What it had set aside before goes back
// to the blocks of 64 KB where the objects are. Later, the objects of one block are
// handed out together, in the order of their addresses. A thread that frees and
// creates objects in turn gets its own list back each time, and needs no block.
//
// The blocks belong to all threads. An object can be freed by another thread than the
// one that created it. If the objects always go the same way, one thread would
// otherwise get more and more free memory, and the other one always need new.
// Objects that several threads used at once are collected in `returned` first.

#define BLOCK_SIZE ((uintptr_t)1 << 16)
#define CHUNK_SIZE ((uintptr_t)1 << 20)

#ifdef JEZ_THREADS
#define SHARED _Atomic
#else
#define SHARED
#endif

// Memory for objects of one size class. A chunk starts with these, one for each of its blocks.
typedef struct Block {
  void *SHARED free;
  struct Block *next;  // while the block waits for its objects to be used again
} Block;

// The blocks with free objects for each size class, the first of which waits for the longest time.
static struct {
  Block *SHARED first;
  Block *last;
} waiting_blocks[17];

#ifdef JEZ_THREADS
static pthread_mutex_t blocks_lock = PTHREAD_MUTEX_INITIALIZER;
static void lock_blocks(void) { pthread_mutex_lock(&blocks_lock); }
static void unlock_blocks(void) { pthread_mutex_unlock(&blocks_lock); }
#else
static void lock_blocks(void) {}
static void unlock_blocks(void) {}
#endif

static inline uintptr_t block_start(const void *data) { return (uintptr_t)data & ~(BLOCK_SIZE - 1); }

// Gives a list of objects back to the blocks where they are.
static void give_back(void *list, int64_t size_class) {
  while (list != NULL) {
    // Neighbors in the list are often in the same block.
    uintptr_t start = block_start(list), chunk = start & ~(CHUNK_SIZE - 1);
    void *first = list, *last = list;
    while ((list = *(void **)last) != NULL && block_start(list) == start) last = list;
    Block *block = (Block *)chunk + (start - chunk) / BLOCK_SIZE;
#ifdef JEZ_THREADS
    void *before = atomic_load_explicit(&block->free, memory_order_relaxed);
    do *(void **)last = before;
    while (!atomic_compare_exchange_weak_explicit(&block->free, &before, first, memory_order_release, memory_order_relaxed));
#else
    void *before = block->free;
    *(void **)last = before;
    block->free = first;
#endif
    if (before != NULL) continue;
    lock_blocks();
    block->next = NULL;
    if (waiting_blocks[size_class].first == NULL) waiting_blocks[size_class].first = block;
    else waiting_blocks[size_class].last->next = block;
    waiting_blocks[size_class].last = block;
    unlock_blocks();
  }
}

// Returns the free objects of a block as a list, in the order of their addresses, or NULL.
static void *take_block(int64_t size_class) {
  if (waiting_blocks[size_class].first == NULL) return NULL;
  lock_blocks();
  Block *block = waiting_blocks[size_class].first;
  if (block != NULL) waiting_blocks[size_class].first = block->next;
  unlock_blocks();
  if (block == NULL) return NULL;
#ifdef JEZ_THREADS
  void *list = atomic_exchange_explicit(&block->free, NULL, memory_order_acquire);
#else
  void *list = block->free;
  block->free = NULL;
#endif
  // One bit for each place where an object can start.
  uint64_t places[BLOCK_SIZE / 16 / 64] = {0};
  uintptr_t start = block_start(list);
  for (void *object = list; object != NULL; object = *(void **)object) {
    uintptr_t place = ((uintptr_t)object - start) / 16;
    places[place / 64] |= 1ull << (place % 64);
  }
  void *first = NULL, **end = &first;
  for (uintptr_t i = 0; i < BLOCK_SIZE / 16 / 64; i++) {
    for (uint64_t rest = places[i]; rest != 0; rest &= rest - 1) {
      void **object = (void **)(start + (i * 64 + (uintptr_t)__builtin_ctzll(rest)) * 16);
      *end = object;
      end = object;
    }
  }
  *end = NULL;
  return first;
}

void jez_set_aside(int64_t size_class) {
  Own *mine = own;
  void *before = mine->set_aside[size_class];
  mine->set_aside[size_class] = mine->free_lists[size_class];
  mine->free_lists[size_class] = NULL;
  mine->freed[size_class] = 0;
  give_back(before, size_class);
}

// The compiler's code calls this after it has freed many objects at once. It doesn't
// count the others one by one, because that would make programs up to 20% slower.
void jez_set_all_aside(void) {
  for (int64_t size_class = 1; size_class <= 16; size_class++)
    if (own->free_lists[size_class] != NULL) jez_set_aside(size_class);
}

#ifdef JEZ_THREADS
void jez_return(void *data, int64_t size_class) {
  Own *mine = own;
  *(void **)data = mine->returned[size_class];
  mine->returned[size_class] = data;
  if (++mine->returned_count[size_class] < 4096 / (size_class * 16)) return;
  mine->returned[size_class] = NULL;
  mine->returned_count[size_class] = 0;
  give_back(data, size_class);
}
#endif

// Returns a list of objects that were used before, or NULL.
static void *take_returned(int64_t size_class) {
  Own *mine = own;
  void *list = mine->set_aside[size_class];
  if (list != NULL) {
    mine->set_aside[size_class] = NULL;
    return list;
  }
#ifdef JEZ_THREADS
  list = mine->returned[size_class];
  if (list != NULL) {
    mine->returned[size_class] = NULL;
    mine->returned_count[size_class] = 0;
    return list;
  }
#endif
  return take_block(size_class);
}

// Called when a list is empty. Returns one object and adds some more to the
// list, but not too many, because that would touch memory before it is needed.
void *jez_refill(int64_t size_class) {
  Own *mine = own;
  void **list = take_returned(size_class);
  if (list != NULL) {
    mine->free_lists[size_class] = *list;
    return list;
  }
  size_t size = (size_t)size_class * 16;
  size_t wanted = 4096 / size * size;
  if (mine->block_left[size_class] < wanted) {
    size_t used = 0;
    if (mine->chunk_left == 0) {
      mine->chunk_left = CHUNK_SIZE;
      mine->chunk = aligned_alloc(CHUNK_SIZE, CHUNK_SIZE);
      if (mine->chunk == NULL) out_of_memory();
      used = CHUNK_SIZE / BLOCK_SIZE * sizeof(Block);
      memset(mine->chunk, 0, used);
    }
    mine->block[size_class] = mine->chunk + used;
    mine->block_left[size_class] = BLOCK_SIZE - used;
    mine->chunk += BLOCK_SIZE;
    mine->chunk_left -= BLOCK_SIZE;
  }
  char *first = mine->block[size_class], *end = first + wanted;
  mine->block[size_class] = end;
  mine->block_left[size_class] -= wanted;
  for (char *object = first + size; object < end; object += size)
    *(void **)object = object + size < end ? object + size : NULL;
  mine->free_lists[size_class] = first + size;
  return first;
}

// A stack of objects that nothing refers to any more, but that are not freed
// yet. The compiler's code pushes and pops them.
void jez_grow_dead(void) {
  Own *mine = own;
  size_t used = (size_t)(mine->dead_top - mine->dead_start);
  size_t capacity = used == 0 ? 256 : used * 2;
  mine->dead_start = realloc(mine->dead_start, capacity * sizeof *mine->dead_start);
  if (mine->dead_start == NULL) out_of_memory();
  mine->dead_top = mine->dead_start + used;
  mine->dead_end = mine->dead_start + capacity;
}

#ifdef JEZ_THREADS
// Every thread besides the first one calls these at its start and at its end.

void jez_enter_thread(void) {
#ifdef JEZ_OWN_SLOT
  Own *data = calloc(1, sizeof *data);
  if (data == NULL || pthread_setspecific(own_key, data) != 0) out_of_memory();
#endif
}

void jez_give_up_own(void);  // in the compiler's code

// The free memory of the thread is lost, because threads only end together with the program.
void jez_leave_thread(void) {
  jez_give_up_own();
  Own *mine = own;
  free(mine->dead_start);
  free(mine->captured);
  free(mine->line_bytes);
  free(mine->net_bytes);
#ifdef JEZ_OWN_SLOT
  pthread_setspecific(own_key, NULL);
  free(mine);
#endif
}
#endif

// Memory for arrays and texts, whose size is only known when the program runs.

// Whether the size classes are for objects of this size.
static bool is_small(int64_t size) {
#ifdef JEZ_CHECK_MEMORY
  (void)size;
  return false;
#else
  return size <= 256;
#endif
}

static void *new_sized(int64_t size) {
  if (is_small(size)) {
    int64_t size_class = (size + 15) / 16;
    Own *mine = own;
    void *first = mine->free_lists[size_class];
    if (first == NULL) return jez_refill(size_class);
    mine->free_lists[size_class] = *(void **)first;
    return first;
  }
  return jez_allocate(size);
}

void jez_release_sized(void *data, int64_t size) {
  if (is_small(size)) {
    int64_t size_class = (size + 15) / 16;
#ifdef JEZ_THREADS
    if (*(int32_t *)data < 0) {  // several threads used it
      jez_return(data, size_class);
      return;
    }
#endif
    Own *mine = own;
    *(void **)data = mine->free_lists[size_class];
    mine->free_lists[size_class] = data;
#ifdef JEZ_THREADS
    if (++mine->freed[size_class] >= 65536 / size_class) jez_set_aside(size_class);
#endif
    return;
  }
  jez_release(data);
}

// The number of references to new data. It is below 0 for data that several
// threads can use. JEZ_ALL_SHARED treats all data like that, for tests.
#ifdef JEZ_ALL_SHARED
#define ONE_REFERENCE (-1)
#else
#define ONE_REFERENCE 1
#endif

// How arrays and texts start. The compiler's code relies on this.
typedef struct {
  int32_t references;
  int32_t number;  // tells the compiler's code what this is, and is 0 for a text
  int32_t length;  // of a text, in bytes
  int32_t capacity;
} Array;

void *jez_new_array(int64_t capacity, int64_t element_size, int32_t number, int32_t length) {
  Array *array = new_sized((int64_t)sizeof(Array) + capacity * element_size);
  *array = (Array){ONE_REFERENCE, number, length, (int32_t)capacity};
  return array;
}

// Moves the elements of an array that nothing else refers to into a larger one.
void *jez_grow_array(Array *array, int64_t element_size) {
  int64_t capacity = array->capacity < 4 ? 8 : (int64_t)array->capacity * 2;
  if (capacity > INT32_MAX) capacity = INT32_MAX;
  if (capacity == array->length) out_of_memory();
#ifndef JEZ_CHECK_MEMORY
  // Large memory often grows without a copy, because the system only moves its addresses.
  if (!is_small((int64_t)sizeof(Array) + array->capacity * element_size)) {
    array = realloc(array, (size_t)((int64_t)sizeof(Array) + capacity * element_size));
    if (array == NULL) out_of_memory();
    array->capacity = (int32_t)capacity;
    return array;
  }
#endif
  Array *larger = jez_new_array(capacity, element_size, array->number, array->length);
  memcpy(larger + 1, array + 1, (size_t)(array->length * element_size));
  jez_release_sized(array, (int64_t)sizeof(Array) + array->capacity * element_size);
  return larger;
}

// Texts

typedef struct {
  int32_t references;
  int32_t number;
  int32_t length;  // in bytes
  int32_t characters;
  char bytes[];
} Text;

#ifdef JEZ_THREADS
bool jez_drop_shared(void *data);  // in the compiler's code. Returns whether it was the last reference.
#endif

static int64_t text_size(int64_t length) { return (int64_t)sizeof(Text) + length; }

static Text *new_text(int64_t length, int64_t characters) {
  if (length > INT32_MAX) jez_stop("a string can't have more than 2147483647 bytes", 46);
  Text *text = new_sized(text_size(length));
  text->references = ONE_REFERENCE;
  text->number = 0;
  text->length = (int32_t)length;
  text->characters = (int32_t)characters;
  return text;
}

static int32_t count_characters(const char *bytes, size_t length) {
  int32_t count = 0;
  // All bytes of a character except the first look like 10xxxxxx.
  for (size_t i = 0; i < length; i++) count += (bytes[i] & 0xC0) != 0x80;
  return count;
}

void jez_write_string(const Text *text) { put(text->bytes, (size_t)text->length); }

static size_t encode(int32_t c, char *bytes) {
  if (c < 0x80) {
    bytes[0] = (char)c;
    return 1;
  }
  if (c < 0x800) {
    bytes[0] = (char)(0xC0 | c >> 6);
    bytes[1] = (char)(0x80 | (c & 0x3F));
    return 2;
  }
  if (c < 0x10000) {
    bytes[0] = (char)(0xE0 | c >> 12);
    bytes[1] = (char)(0x80 | (c >> 6 & 0x3F));
    bytes[2] = (char)(0x80 | (c & 0x3F));
    return 3;
  }
  bytes[0] = (char)(0xF0 | c >> 18);
  bytes[1] = (char)(0x80 | (c >> 12 & 0x3F));
  bytes[2] = (char)(0x80 | (c >> 6 & 0x3F));
  bytes[3] = (char)(0x80 | (c & 0x3F));
  return 4;
}

void jez_write_character(int32_t c) {
  char bytes[4];
  put(bytes, encode(c, bytes));
}

void jez_begin_text(void) {
  // No text starts at 0, because the start of the one around it comes before it.
  Own *mine = own;
  size_t around = mine->captured_start;
  mine->is_capturing = true;
  put((const char *)&around, sizeof around);
  mine->captured_start = mine->captured_length;
}

// Goes back to the text around the one that is finished.
static inline void leave_text(Own *mine) {
  mine->captured_length = mine->captured_start - sizeof mine->captured_start;
  memcpy(&mine->captured_start, mine->captured + mine->captured_length, sizeof mine->captured_start);
  mine->is_capturing = mine->captured_start > 0;
}

Text *jez_end_text(void) {
  Own *mine = own;
  const char *bytes = mine->captured + mine->captured_start;
  size_t length = mine->captured_length - mine->captured_start;
  Text *text = new_text((int64_t)length, count_characters(bytes, length));
  memcpy(text->bytes, bytes, length);
  leave_text(mine);
  return text;
}

#ifdef JEZ_THREADS
// The parts of a line are put together first, so that lines of several threads don't mix.

void jez_begin_line(void) { jez_begin_text(); }

void jez_end_line(void) {
  Own *mine = own;
  size_t start = mine->captured_start, length = mine->captured_length - start;
  leave_text(mine);
  // Inside a text, the line goes there, a few bytes before where it is now.
  if (mine->is_capturing) {
    memmove(mine->captured + mine->captured_length, mine->captured + start, length);
    mine->captured_length += length;
  } else fwrite(mine->captured + start, 1, length, stdout);
}
#endif

// Decodes the character that starts at a position in bytes.
int32_t jez_character_from(const Text *text, int32_t position) {
  const unsigned char *b = (const unsigned char *)text->bytes + position;
  if (b[0] < 0x80) return b[0];
  if (b[0] < 0xE0) return (b[0] & 0x1F) << 6 | (b[1] & 0x3F);
  if (b[0] < 0xF0) return (b[0] & 0x0F) << 12 | (b[1] & 0x3F) << 6 | (b[2] & 0x3F);
  return (b[0] & 0x07) << 18 | (b[1] & 0x3F) << 12 | (b[2] & 0x3F) << 6 | (b[3] & 0x3F);
}

// Finds a character by its index, which must be in range.
int32_t jez_character_at(const Text *text, int32_t index) {
  int32_t position = 0;
  for (;; position++)
    if ((text->bytes[position] & 0xC0) != 0x80 && index-- == 0) return jez_character_from(text, position);
}

bool jez_text_equal(const Text *a, const Text *b) {
  if (a == b) return true;
  int32_t length = a->length;
  if (length != b->length) return false;
  if (length < 8 || length > 16) return memcmp(a->bytes, b->bytes, (size_t)length) == 0;
  // Two parts that can overlap.
  return ((read_8(a->bytes) ^ read_8(b->bytes)) | (read_8(a->bytes + length - 8) ^ read_8(b->bytes + length - 8))) == 0;
}

// Returns a negative number, 0 or a positive number. The order of the bytes is the order of the characters.
int32_t jez_text_compare(const Text *a, const Text *b) {
  int order = memcmp(a->bytes, b->bytes, (size_t)(a->length < b->length ? a->length : b->length));
  return order != 0 ? order : (a->length > b->length) - (a->length < b->length);
}

// Eight bytes of a text from a position on, as a number whose order is that of
// the bytes. Where the text has ended, they are 0.
int64_t jez_text_start(const Text *text, int32_t from) {
  int32_t left = text->length - from;
  if (left <= 0) return INT64_MIN;
  uint64_t bytes;
  if (left >= 8) bytes = __builtin_bswap64(read_8(text->bytes + from));
  else {
    // The last eight bytes, which can begin in what is stored before the text.
    memcpy(&bytes, (const char *)text + offsetof(Text, bytes) + text->length - 8, 8);
    bytes = __builtin_bswap64(bytes) << (8 - left) * 8;
  }
  return (int64_t)(bytes ^ UINT64_C(1) << 63);
}

// How many bytes two texts share at their start, up to a limit that is not above the size of the first.
int32_t jez_text_shared(const Text *a, const Text *b, int32_t limit) {
  int32_t end = b->length < limit ? b->length : limit, at = 0;
  for (; at + 8 <= end; at += 8) {
    uint64_t differences = read_8(a->bytes + at) ^ read_8(b->bytes + at);
    if (differences != 0) return at + (__builtin_ctzll(differences) >> 3);
  }
  while (at < end && a->bytes[at] == b->bytes[at]) at++;
  return at;
}

// The memory that a large text really has, which can be more than it needs.
static int64_t large_room(Text *text) {
#ifdef __APPLE__
  return (int64_t)malloc_size(text);
#else
  return (int64_t)malloc_usable_size(text);
#endif
}

// Like memcpy, but faster for a few bytes.
static inline void copy_bytes(char *to, const char *from, size_t length) {
  if (length > 16) {
    memcpy(to, from, length);
  } else if (length >= 8) {
    uint64_t first = read_8(from), last = read_8(from + length - 8);
    memcpy(to, &first, 8);
    memcpy(to + length - 8, &last, 8);
  } else if (length >= 4) {
    uint32_t first = read_4(from), last = read_4(from + length - 4);
    memcpy(to, &first, 4);
    memcpy(to + length - 4, &last, 4);
  } else if (length > 0) {
    char first = from[0], middle = from[length / 2], last = from[length - 1];
    to[0] = first;
    to[length / 2] = middle;
    to[length - 1] = last;
  }
}

// Another thread can be changing the count, but only if it is below 0.
static inline bool is_only_reference(const Text *text) { return __atomic_load_n(&text->references, __ATOMIC_RELAXED) == 1; }

// Gives up a reference to a text that has others, or that several threads use.
static void give_up_text(Text *text) {
#ifdef JEZ_THREADS
  if (__atomic_load_n(&text->references, __ATOMIC_RELAXED) < 0) {
    if (jez_drop_shared(text)) jez_release_sized(text, text_size(text->length));
    return;
  }
#endif
  text->references--;
}

// Takes over `a`. If nothing else refers to it, the bytes are added at its end,
// with some room for more, so that adding to a text again and again stays fast.
static inline Text *add_bytes(Text *a, const char *bytes, int32_t more, int32_t characters) {
  int64_t length = (int64_t)a->length + more;
  int64_t before = text_size(a->length);
  int64_t after = text_size(length);
  bool is_only = is_only_reference(a);
  int64_t room = !is_only ? 0 : is_small(before) ? (before + 15) / 16 * 16 : large_room(a);
  if (after <= room) {
    copy_bytes(a->bytes + a->length, bytes, (size_t)more);
    a->length = (int32_t)length;
    a->characters += characters;
    return a;
  }
  Text *joined;
  if (is_only && !is_small(after) && length < INT32_MAX / 2) {
    joined = jez_allocate(after + after / 2);
    *joined = (Text){ONE_REFERENCE, 0, (int32_t)length, a->characters + characters};
  } else {
    joined = new_text(length, (int64_t)a->characters + characters);
  }
  copy_bytes(joined->bytes, a->bytes, (size_t)a->length);
  copy_bytes(joined->bytes + a->length, bytes, (size_t)more);
  if (is_only)
    jez_release_sized(a, before);
  else
    give_up_text(a);
  return joined;
}

Text *jez_text_join(Text *a, const Text *b) { return add_bytes(a, b->bytes, b->length, b->characters); }

Text *jez_text_join_character(Text *a, int32_t c) {
  // The most common case: a small text with room left in its size class.
  int64_t before = text_size(a->length);
  if (is_only_reference(a) && c < 0x80 && is_small(before) && before % 16 != 0) {
    a->bytes[a->length++] = (char)c;
    a->characters++;
    return a;
  }
  char bytes[4];
  size_t length = encode(c, bytes);
  return add_bytes(a, bytes, (int32_t)length, 1);
}


static Text *text_of(const char *bytes, int64_t length) {
  Text *text = new_text(length, count_characters(bytes, (size_t)length));
  if (length > 0) memcpy(text->bytes, bytes, (size_t)length);
  return text;
}

// Different for every run of a program, so that nobody can prepare many texts with the same hash.
static uint64_t hash_seed;

__attribute__((constructor)) static void choose_seed(void) {
  if (getentropy(&hash_seed, sizeof hash_seed) != 0) hash_seed = (uint64_t)time(NULL);
}

// Equal texts have the same hash.
int32_t jez_text_hash(const Text *text) { return (int32_t)hash_bytes(text->bytes, (uint64_t)text->length, hash_seed); }

// The same in each run and on every system.
int64_t jez_text_long_hash(const Text *text) { return (int64_t)hash_bytes(text->bytes, (uint64_t)text->length, 0); }

// The functions that jez's library calls. Positions are in bytes, except where it says something else.

_Noreturn void jez_stop_with(const Text *place, const Text *message) {
  begin_to_stop();
  fflush(stdout);
  fwrite(place->bytes, 1, (size_t)place->length, stderr);
  fwrite(message->bytes, 1, (size_t)message->length, stderr);
  fputc('\n', stderr);
  exit(1);
}

_Noreturn void jez_stop_with_index(const Text *place, int32_t index, int32_t size) {
  jez_stop_at_index(place->bytes, place->length, index, size);
}

int32_t jez_text_bytes(const Text *text) { return text->length; }

// Counts the characters that start before a position.
int32_t jez_text_characters(const Text *text, int32_t end) {
  return text->characters == text->length ? end : count_characters(text->bytes, (size_t)end);
}

Text *jez_text_cut(const Text *text, int32_t start, int32_t end) { return text_of(text->bytes + start, end - start); }

// Another text with the same content, for a thread that uses it often. Several
// threads that count references to one text have to wait for each other.
Text *jez_text_copy(const Text *text) { return text_of(text->bytes, (size_t)text->length); }

// The position of a character. The position after the last one is that of the end.
static int32_t position_of(const Text *text, int32_t index) {
  if (text->characters == text->length) return index;
  int32_t position = 0;
  for (; position < text->length; position++)
    if ((text->bytes[position] & 0xC0) != 0x80 && index-- == 0) break;
  return position;
}

// The characters from the index `start` up to the index `end`, as far as they exist.
Text *jez_text_part(const Text *text, int32_t start, int32_t end) {
  if (start < 0) start = 0;
  if (end > text->characters) end = text->characters;
  if (start >= end) return new_text(0, 0);
  int32_t first = position_of(text, start);
  int32_t last = position_of(text, end);
  Text *part = new_text(last - first, end - start);
  memcpy(part->bytes, text->bytes + first, (size_t)(last - first));
  return part;
}

// Returns -1 if the part isn't there. An empty part is everywhere.
// Looks from 'from' to 'end' without ever going back in the text, as Knuth, Morris and Pratt do.
static const char *find_steadily(const char *from, const char *end, const char *part, int32_t length) {
  // How much of the part's start is still right if the character behind the first `i` of them is wrong.
  int32_t *shorter = malloc((size_t)length * sizeof *shorter);
  if (shorter == NULL) out_of_memory();
  shorter[0] = 0;
  for (int32_t i = 1, right = 0; i < length; i++) {
    while (right > 0 && part[i] != part[right]) right = shorter[right - 1];
    if (part[i] == part[right]) right++;
    shorter[i] = right;
  }
  const char *found = NULL;
  for (int32_t right = 0; from < end && found == NULL; from++) {
    while (right > 0 && *from != part[right]) right = shorter[right - 1];
    if (*from == part[right]) right++;
    if (right == length) found = from - length + 1;
  }
  free(shorter);
  return found;
}

static int32_t find_between(const char *bytes, int32_t start, int32_t stop, const Text *part) {
  if (part->length == 0) return start;
  const char *from = bytes + start;
  const char *end = bytes + stop;
  // Fast for usual texts. In one such as "aaaaaaaa", most places look right at first, so that is given up after some work.
  int64_t work = 0;
  while (end - from >= part->length) {
    from = memchr(from, part->bytes[0], (size_t)(end - from - part->length + 1));
    if (from == NULL) return -1;
    int32_t right = 1;
    while (right < part->length && from[right] == part->bytes[right]) right++;
    if (right == part->length) return (int32_t)(from - bytes);
    from++;
    work += right;
    if (work > 4096 && work / 16 > from - bytes - start) {
      const char *found = find_steadily(from, end, part->bytes, part->length);
      return found == NULL ? -1 : (int32_t)(found - bytes);
    }
  }
  return -1;
}

int32_t jez_text_find(const Text *text, const Text *part, int32_t start) { return find_between(text->bytes, start, text->length, part); }

bool jez_text_starts(const Text *text, const Text *part) {
  return text->length >= part->length && memcmp(text->bytes, part->bytes, (size_t)part->length) == 0;
}

bool jez_text_ends(const Text *text, const Text *part) {
  int32_t start = text->length - part->length;
  return start >= 0 && memcmp(text->bytes + start, part->bytes, (size_t)part->length) == 0;
}

static Text *in_other_case(const Text *text, int32_t (*change)(int32_t)) {
  jez_begin_text();
  for (int32_t i = 0; i < text->length; i++)
    if ((text->bytes[i] & 0xC0) != 0x80) jez_write_character(change(jez_character_from(text, i)));
  return jez_end_text();
}

Text *jez_text_upper(const Text *text) { return in_other_case(text, jez_character_upper); }

Text *jez_text_lower(const Text *text) { return in_other_case(text, jez_character_lower); }

Text *jez_text_trim(const Text *text) {
  int32_t start = 0;
  int32_t end = text->length;
  while (start < end) {
    if ((text->bytes[start] & 0xC0) != 0x80 && !jez_character_is_space(jez_character_from(text, start))) break;
    start++;
  }
  while (start < end) {
    int32_t last = end - 1;
    while ((text->bytes[last] & 0xC0) == 0x80) last--;
    if (!jez_character_is_space(jez_character_from(text, last))) break;
    end = last;
  }
  return text_of(text->bytes + start, end - start);
}

Text *jez_text_replace(const Text *text, const Text *old, const Text *by) {
  jez_begin_text();
  int32_t position = 0;
  if (old->length == 0) {
    // There is an empty text before every character and at the end.
    for (; position < text->length; position++) {
      if ((text->bytes[position] & 0xC0) != 0x80) jez_write_string(by);
      put_char(text->bytes[position]);
    }
    jez_write_string(by);
    return jez_end_text();
  }
  for (;;) {
    int32_t found = jez_text_find(text, old, position);
    if (found < 0) break;
    put(text->bytes + position, (size_t)(found - position));
    jez_write_string(by);
    position = found + old->length;
  }
  put(text->bytes + position, (size_t)(text->length - position));
  return jez_end_text();
}

static bool is_digit(char c) { return c >= '0' && c <= '9'; }

// Reads a whole number that takes up the whole text. Returns false if there is none, or if it is too large.
// The largest distance from 0 that fits in this many bits. A number of bits
// below 0 stands for a type without a sign, such as -8 for Byte.
static inline uint64_t largest_whole(int32_t bits, bool is_negative) {
  if (bits < 0) return is_negative ? 0 : UINT64_MAX >> (64 + bits);
  return (UINT64_C(1) << (bits - 1)) - !is_negative;
}

static bool read_whole(const char *bytes, int32_t length, int32_t bits, int64_t *result) {
  int32_t position = length > 0 && (bytes[0] == '-' || bytes[0] == '+');
  bool is_negative = position == 1 && bytes[0] == '-';
  if (position == length) return false;
  uint64_t largest = largest_whole(bits, is_negative);
  uint64_t value = 0;
  for (; position < length; position++) {
    if (!is_digit(bytes[position])) return false;
    uint64_t digit = (uint64_t)(bytes[position] - '0');
    if (digit > largest || value > (largest - digit) / 10) return false;
    value = value * 10 + digit;
  }
  *result = (int64_t)(is_negative ? 0 - value : value);
  return true;
}

bool jez_text_is_whole(const Text *text, int32_t bits) {
  int64_t result;
  return read_whole(text->bytes, text->length, bits, &result);
}

// Numbers that only fit in 64 bits without a sign give these bits.
static int64_t to_whole(const char *bytes, int32_t length) {
  int64_t result = 0;
  if (!read_whole(bytes, length, 64, &result)) read_whole(bytes, length, -64, &result);
  return result;
}

int64_t jez_text_to_whole(const Text *text) { return to_whole(text->bytes, text->length); }

// Whether the text is a number as jez writes it, or one like it.
static bool is_decimal(const char *at, int32_t length) {
  const char *end = at + length;
  if (at < end && (*at == '-' || *at == '+')) at++;
  size_t left = (size_t)(end - at);
  if ((left == 8 && memcmp(at, "Infinity", 8) == 0) || (left == 3 && memcmp(at, "NaN", 3) == 0)) return true;
  int digits = 0;
  for (; at < end && is_digit(*at); at++) digits = 1;
  if (at < end && *at == '.')
    for (at++; at < end && is_digit(*at); at++) digits = 1;
  if (digits == 0) return false;
  if (at < end && (*at == 'e' || *at == 'E')) {
    at++;
    if (at < end && (*at == '-' || *at == '+')) at++;
    if (at == end) return false;
    while (at < end && is_digit(*at)) at++;
  }
  return at == end;
}

bool jez_text_is_decimal(const Text *text) { return is_decimal(text->bytes, text->length); }

static double to_decimal(const char *bytes, int32_t length) {
  return text_to_decimal(bytes, length);
}

double jez_text_to_decimal(const Text *text) { return to_decimal(text->bytes, text->length); }

// Views. The compiler's step 'Views' calls these for the bytes of a text from 'start' up to 'end', instead of the
// functions above for a copy of them.

static inline bool is_ascii(const Text *text) { return text->characters == text->length; }

int32_t jez_view_size(const Text *text, int32_t start, int32_t end) {
  return is_ascii(text) ? end - start : count_characters(text->bytes + start, (size_t)(end - start));
}

void jez_view_write(const Text *text, int32_t start, int32_t end) { put(text->bytes + start, (size_t)(end - start)); }

int32_t jez_view_hash(const Text *text, int32_t start, int32_t end) {
  return (int32_t)hash_bytes(text->bytes + start, (uint64_t)(end - start), hash_seed);
}

int64_t jez_view_long_hash(const Text *text, int32_t start, int32_t end) {
  return (int64_t)hash_bytes(text->bytes + start, (uint64_t)(end - start), 0);
}

static inline bool same_bytes(const char *a, const char *b, int32_t length) {
  if (length < 8 || length > 16) return memcmp(a, b, (size_t)length) == 0;
  return ((read_8(a) ^ read_8(b)) | (read_8(a + length - 8) ^ read_8(b + length - 8))) == 0;
}

bool jez_view_equal(const Text *text, int32_t start, int32_t end, const Text *other) {
  return end - start == other->length && same_bytes(text->bytes + start, other->bytes, other->length);
}

bool jez_view_equal_view(const Text *text, int32_t start, int32_t end, const Text *other, int32_t from, int32_t to) {
  return end - start == to - from && same_bytes(text->bytes + start, other->bytes + from, to - from);
}

bool jez_view_starts(const Text *text, int32_t start, int32_t end, const Text *part) {
  return end - start >= part->length && memcmp(text->bytes + start, part->bytes, (size_t)part->length) == 0;
}

bool jez_view_ends(const Text *text, int32_t start, int32_t end, const Text *part) {
  return end - start >= part->length && memcmp(text->bytes + end - part->length, part->bytes, (size_t)part->length) == 0;
}

int32_t jez_view_find(const Text *text, int32_t start, int32_t end, const Text *part, int32_t from) {
  int32_t found = find_between(text->bytes, start + from, end, part);
  return found < 0 ? -1 : found - start;
}

int32_t jez_view_characters(const Text *text, int32_t start, int32_t end, int32_t before) {
  (void)end;
  return is_ascii(text) ? before : count_characters(text->bytes + start, (size_t)before);
}

// The position of a character of the view, up to its end.
int32_t jez_view_position(const Text *text, int32_t start, int32_t end, int32_t index) {
  if (index <= 0) return start;
  if (is_ascii(text)) return index < end - start ? start + index : end;
  int32_t position = start;
  for (; position < end; position++)
    if ((text->bytes[position] & 0xC0) != 0x80 && index-- == 0) break;
  return position;
}

// The same, but never before 'least'.
int32_t jez_view_position_after(const Text *text, int32_t start, int32_t end, int32_t index, int32_t least) {
  int32_t position = jez_view_position(text, start, end, index);
  return position < least ? least : position;
}

int32_t jez_view_character_at(const Text *text, int32_t start, int32_t end, int32_t index) {
  return jez_character_from(text, jez_view_position(text, start, end, index));
}

int32_t jez_view_trim_start(const Text *text, int32_t start, int32_t end) {
  while (start < end) {
    if ((text->bytes[start] & 0xC0) != 0x80 && !jez_character_is_space(jez_character_from(text, start))) break;
    start++;
  }
  return start;
}

int32_t jez_view_trim_end(const Text *text, int32_t start, int32_t end) {
  while (start < end) {
    int32_t last = end - 1;
    while ((text->bytes[last] & 0xC0) == 0x80) last--;
    if (!jez_character_is_space(jez_character_from(text, last))) break;
    end = last;
  }
  return end;
}

bool jez_view_is_whole(const Text *text, int32_t start, int32_t end, int32_t bits) {
  int64_t result;
  return read_whole(text->bytes + start, end - start, bits, &result);
}

int64_t jez_view_to_whole(const Text *text, int32_t start, int32_t end) { return to_whole(text->bytes + start, end - start); }

bool jez_view_is_decimal(const Text *text, int32_t start, int32_t end) { return is_decimal(text->bytes + start, end - start); }

double jez_view_to_decimal(const Text *text, int32_t start, int32_t end) { return to_decimal(text->bytes + start, end - start); }

// What 'split' finds. An empty separator is between all characters.
int32_t jez_view_parts(const Text *text, int32_t start, int32_t end, const Text *separator) {
  if (separator->length == 0) return jez_view_size(text, start, end);
  int32_t count = 1;
  if (separator->length == 1) {
    // The processor compares many bytes at once.
    for (int32_t i = start; i < end; i++) count += text->bytes[i] == separator->bytes[0];
    return count;
  }
  for (int32_t found; (found = find_between(text->bytes, start, end, separator)) >= 0; start = found + separator->length) count++;
  return count;
}

void jez_view_split(const Text *text, int32_t start, int32_t end, const Text *separator, Array *places) {
  uint64_t *next = (uint64_t *)(places + 1);
  if (separator->length == 0) {
    while (start < end) {
      int32_t after = start + 1;
      while (after < end && (text->bytes[after] & 0xC0) == 0x80) after++;
      *next++ = (uint64_t)after << 32 | (uint32_t)start;
      start = after;
    }
    return;
  }
  for (int32_t found; (found = find_between(text->bytes, start, end, separator)) >= 0; start = found + separator->length)
    *next++ = (uint64_t)found << 32 | (uint32_t)start;
  *next = (uint64_t)end << 32 | (uint32_t)start;
}
