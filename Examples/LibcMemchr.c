#include <stddef.h>

void *lc_memchr(const void *s, int c, size_t n) {
  size_t i;
  i = 0UL;
  for (;;) {
    if ((i < n)) {
      if ((((int)(*(((const unsigned char *)s) + ((size_t)i)))) == ((int)((unsigned char)c)))) {
        return ((void *)(((const unsigned char *)s) + ((size_t)i)));
      } else {
      }
    } else {
      return ((void *)0UL);
    }
    i = (i + 1UL);
  }
}
