"""Check the sign, exact difference and final bytes of the emitted lc_memcmp.

These host tests do not establish memory safety or the number of reads.
"""
from check_libc_memchr import ROOT, run_checks


SOURCE = ROOT / "Examples" / "LibcMemcmp.c"
PROTOTYPE = "int lc_memcmp(const void *, const void *, size_t);"
HARNESS = r"""
#include <limits.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

_Static_assert(CHAR_BIT == 8, "The byte model requires eight-bit bytes");
static unsigned char data[512];
static size_t cases;

static int sign(int x) {
    return (x > 0) - (x < 0);
}

static void check(size_t a, size_t b, size_t n) {
    unsigned char before[sizeof data];
    memcpy(before, data, sizeof data);
    int host = memcmp(before + a, before + b, n);
    size_t i = 0;
    while (i < n && before[a + i] == before[b + i])
        ++i;
    int expected = i == n ? 0 : before[a + i] - before[b + i];
    int actual = lc_memcmp(data + a, data + b, n);
    int changed = memcmp(before, data, sizeof data) != 0;
    if (sign(actual) != sign(host) || actual != expected || changed) {
        fprintf(stderr, "a=%zu b=%zu n=%zu host=%d expected=%d actual=%d changed=%d\n",
                a, b, n, host, expected, actual, changed);
        exit(EXIT_FAILURE);
    }
    ++cases;
}

int main(void) {
    /* Every byte pair, with a later difference in the opposite direction. */
    for (unsigned a = 0; a <= UCHAR_MAX; ++a) {
        for (unsigned b = 0; b <= UCHAR_MAX; ++b) {
            data[0] = data[257] = (unsigned char)a;
            data[1] = data[256] = (unsigned char)b;
            check(0, 256, 2);
        }
    }
    /* Identical slices, every prefix and every first mismatch position.
       A mismatch just past the endpoint must have no effect. */
    for (size_t i = 0; i < sizeof data; ++i)
        data[i] = (unsigned char)(i * 73u + 19u);
    for (size_t n = 0; n <= sizeof data; ++n)
        check(0, 0, n);
    for (size_t i = 0; i < 256; ++i) {
        data[256 + i] ^= UCHAR_MAX;
        for (size_t n = 0; n <= 256; ++n) {
            check(0, 256, n);
            check(256, 0, n);
        }
        data[256 + i] ^= UCHAR_MAX;
    }
    /* Overlapping ranges with a long common prefix. */
    memset(data, 0, sizeof data);
    data[400] = UCHAR_MAX;
    for (size_t n = 0; n <= sizeof data - 7; ++n) {
        check(1, 7, n);
        check(7, 1, n);
    }
    printf("%zu lc_memcmp checks passed\n", cases);
    return EXIT_SUCCESS;
}
"""


if __name__ == "__main__":
    run_checks(SOURCE, PROTOTYPE, HARNESS)
