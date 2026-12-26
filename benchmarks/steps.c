// The work of 'steps_eager.jez' in C, as a mark for what the processor can do.
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <time.h>

enum { COUNT = 1000000, ROUNDS = 40 };

__attribute__((noinline)) static int32_t work(const int32_t *values, int32_t number) {
  uint32_t sum = 0;
  for (int i = 0; i < COUNT; i++) {
    int32_t x = (int32_t)((uint32_t)values[i] * 7 + (uint32_t)number);
    if (x % 3 != 0) sum += (uint32_t)((x ^ 5) & 1023);
  }
  return (int32_t)sum;
}

static int64_t now(void) {
  struct timespec time;
  clock_gettime(CLOCK_MONOTONIC, &time);
  return time.tv_sec * 1000000000LL + time.tv_nsec;
}

int main(void) {
  int32_t *values = malloc(COUNT * sizeof *values);
  if (values == NULL) return 1;
  for (int i = 0; i < COUNT; i++) values[i] = i;
  int64_t times[ROUNDS];
  int32_t results[ROUNDS];
  for (int i = 0; i < ROUNDS; i++) {
    int64_t start = now();
    results[i] = work(values, i);
    times[i] = now() - start;
  }
  for (int i = 0; i < ROUNDS; i++) printf("%d\n", results[i]);
  printf("times");
  for (int i = 0; i < ROUNDS; i++) printf(" %lld", (long long)times[i]);
  printf("\n");
  free(values);
  return 0;
}
