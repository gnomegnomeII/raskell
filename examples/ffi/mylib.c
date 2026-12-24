#include <stdint.h>
#include <stdlib.h>
#include <string.h>

int64_t rs_add2(int64_t a, int64_t b) { return a + b; }
int64_t rs_mul3(int64_t a, int64_t b, int64_t c) { return a * b * c; }
char *rs_greet(const char *name) {
  size_t n = strlen(name);
  char *out = malloc(n + 7);
  memcpy(out, "hi, ", 4);
  memcpy(out + 4, name, n);
  out[4 + n] = '!';
  out[5 + n] = 0;
  return out;
}
int64_t rs_const7(void) { return 7; }
