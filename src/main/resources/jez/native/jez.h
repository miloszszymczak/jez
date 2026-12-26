// What C code outside of the runtime can use: the runtime itself, and native packages.
// Its version is the one that 'native' names in 'project.jp'. Whoever changes something
// here so that such a package needs a change too has to give it a new version.
#ifndef JEZ_H
#define JEZ_H

#define JEZ_NATIVE 2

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
extern Own jez_own;
#define own (&jez_own)
#elif !defined JEZ_OWN_SLOT
extern _Thread_local Own jez_own;
#define own (&jez_own)
#else
extern int64_t jez_own_offset;

static inline Own *own_data(void) {
  uintptr_t slots;
  __asm__("mrs %0, TPIDRRO_EL0" : "=r"(slots));
  return *(Own **)((slots & ~(uintptr_t)7) + (uintptr_t)jez_own_offset);
}
#define own own_data()
#endif

// How arrays and texts start. The compiler's code relies on this.
typedef struct {
  int32_t references;
  int32_t number;  // tells the compiler's code what this is, and is 0 for a text
  int32_t length;  // of a text, in bytes
  int32_t capacity;
} Array;

typedef struct {
  int32_t references;
  int32_t number;
  int32_t length;  // in bytes
  int32_t characters;
  char bytes[];
} Text;

#define BYTES(array) ((unsigned char *)((array) + 1))

// No other library that a program loads can mix these up with its own.
#pragma GCC visibility push(hidden)

// Ends the program with a message.
_Noreturn void jez_stop(const char *message, int64_t length);
void out_of_memory(void);

// Where these write to: the standard output, or the text that is being put together
// between `jez_begin_text` and `jez_end_text`.
void put(const char *text, size_t length);
void put_text(const char *text);
void put_char(char c);
void jez_write_int64(int64_t value);
void jez_write_float64(double value);
void jez_write_float32(float value);
void jez_begin_text(void);
Text *jez_end_text(void);

// Goes back to the text around the one that is finished.
static inline void leave_text(Own *mine) {
  mine->captured_length = mine->captured_start - sizeof mine->captured_start;
  memcpy(&mine->captured_start, mine->captured + mine->captured_length, sizeof mine->captured_start);
  mine->is_capturing = mine->captured_start > 0;
}

// Making texts. `readable_text` puts U+FFFD in place of what isn't UTF-8.
Text *new_text(int64_t length, int64_t characters);
Text *text_of(const char *bytes, int64_t length);
Text *readable_text(const char *bytes, size_t length);
bool is_utf8(const unsigned char *b, int32_t length);
char *copy_of(const Text *text);
int hex_digit(char c);
int base64_digit(char c);
uint64_t hash_of(const char *bytes, uint64_t length);  // another one in each run of the program
void jez_socket_random(Array *result, int32_t count);
float text_to_single(const char *bytes, int32_t length);

// Exact numbers. `exact_give` keeps the result for a `Decimal`, and returns false if it has too many digits.

enum { EXACT_DIGITS = 38, WIDE_WORDS = 8 };
typedef unsigned __int128 Exact;

// A number of 256 bits, with the lowest ones first.
typedef struct { uint32_t words[WIDE_WORDS]; } Wide;
typedef struct { int64_t high, low; int32_t scale; } ExactResult;

extern _Thread_local ExactResult exact_result;
Exact exact_power(int32_t exponent);
Exact exact_size(int64_t high, int64_t low);  // without the sign
bool exact_give(bool is_negative, Exact size, int32_t scale);
int32_t exact_digits(Exact value);
int32_t exact_read(const char *at, int64_t length);
int wide_size(const Wide *value);

// From version 2 on: the start of something that a `_Handle` in jez stands for. `end` frees it.
typedef struct { void (*end)(void *self); } Handle;

#pragma GCC visibility pop

#endif
