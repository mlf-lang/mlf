#include <assert.h>
#include <stdint.h>
#include <string.h>

long externalDatum = 3;
long externalFunction(long n) { return n * 5; }

extern long checkedBranch(long);
extern long callHost(long);
extern long readPrivate(void);
extern const char message[];
extern const struct {
  const long *second;
  long (*external)(long);
  long (*branch)(long);
} metadata;
extern struct {
  uint32_t number;
  uint8_t bytes[4];
  uint64_t reserved;
  long *datum;
} state;

int main(void) {
  assert(checkedBranch(-10) == -1);
  assert(checkedBranch(6) == 15);
  assert(checkedBranch(7) == 5);
  assert(callHost(4) == 35);
  assert(readPrivate() == 41);
  assert(((uintptr_t)&metadata & 15) == 0);
  assert(*metadata.second == 41);
  assert(metadata.external(9) == 45);
  assert(metadata.branch(100) == 98);
  assert(memcmp(message, "\xce\xbb\xe9\x9b\xaa\0", 6) == 0);
  assert(((uintptr_t)&state & 15) == 0);
  assert(state.number == 0x98765432);
  assert(memcmp(state.bytes, "\x07\0\xff\x08", 4) == 0);
  assert(state.reserved == 0);
  assert(state.datum == &externalDatum);
  *state.datum = 6;
  assert(callHost(3) == 45);
}
