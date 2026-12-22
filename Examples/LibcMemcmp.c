#include <stddef.h>

int lc_memcmp(const void *a, const void *b, size_t n) {
  size_t i;
  int d;
  i = 0UL;
  for (;;) {
    if ((i < n)) {
      d = (((int)(*(((const unsigned char *)a) + ((size_t)i)))) - ((int)(*(((const unsigned char *)b) + ((size_t)i)))));
      if (d) {
        return d;
      } else {
      }
    } else {
      return ((int)0UL);
    }
    i = (i + 1UL);
  }
}
