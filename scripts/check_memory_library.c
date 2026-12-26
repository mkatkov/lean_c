/* Host differential check. Compile with Examples/MemoryLibrary.c. */
#include <assert.h>
#include <limits.h>
#include <stdio.h>
#include <string.h>

int leanc_memcmp(const void *, const void *, size_t);
void *leanc_memchr(const void *, int, size_t);
void *leanc_memset(void *, int, size_t);
void *leanc_memcpy(void *, const void *, size_t);
void *leanc_memmove(void *, const void *, size_t);
size_t leanc_consume_record(void *, int, size_t);

_Static_assert(CHAR_BIT == 8, "requires 8-bit bytes");
static int sign(int x) { return (x > 0) - (x < 0); }

int main(void) {
    static const unsigned char src[] = {7,3,3,255,0,7,129,1,3,0,128,7,0,1,254,7};
    static const int targets[] = {INT_MIN,-257,-1,0,1,3,7,42,128,255,256,263,INT_MAX};
    unsigned char a[sizeof src], b[sizeof src];
    size_t calls = 0;
    for (size_t n = 0; n <= sizeof src; ++n) {
        for (size_t i = 0; i + n <= sizeof src; ++i) {
            for (size_t j = 0; j + n <= sizeof src; ++j) {
                assert(sign(leanc_memcmp(src+i, src+j, n)) == sign(memcmp(src+i, src+j, n)));
                memcpy(a, src, sizeof src);
                memcpy(b, src, sizeof src);
                memmove(b+i, b+j, n);
                assert(leanc_memmove(a+i, a+j, n) == a+i);
                assert(memcmp(a, b, sizeof src) == 0);
                memset(a, 0, sizeof src);
                memset(b, 0, sizeof src);
                memcpy(b+i, src+j, n);
                assert(leanc_memcpy(a+i, src+j, n) == a+i);
                assert(memcmp(a, b, sizeof src) == 0);
                memset(a, 0, sizeof src);
                assert(leanc_memmove(a+i, src+j, n) == a+i);
                assert(memcmp(a, b, sizeof src) == 0);
                calls += 4;
            }
            for (size_t k = 0; k < sizeof targets / sizeof *targets; ++k) {
                int c = targets[k];
                memcpy(a, src, sizeof src);
                memcpy(b, src, sizeof src);
                assert(leanc_memchr(a+i, c, n) == memchr(a+i, c, n));
                assert(memcmp(a, src, sizeof src) == 0);
                unsigned char *hit = memchr(b+i, c, n);
                size_t left = n;
                if (hit) {
                    left -= (size_t)(hit - (b+i)) + 1;
                    memmove(b+i, hit+1, left);
                    memset(b+i+left, 0, n-left);
                }
                assert(leanc_consume_record(a+i, c, n) == left);
                assert(memcmp(a, b, sizeof src) == 0);
                memset(b+i, c, n);
                assert(leanc_memset(a+i, c, n) == a+i);
                assert(memcmp(a, b, sizeof src) == 0);
                calls += 3;
            }
        }
    }
    printf("%zu memory library calls passed\n", calls);
}
