"""Compare the emitted lc_memchr to the host C library with GCC and Clang.

Run python3 scripts/check_libc_memchr.py after generating Examples/LibcMemchr.c.
This checks observable results and final buffer contents on the host. It does
not prove memory safety or show that reads stopped at the first match.
"""
from pathlib import Path
import shutil
import subprocess
import tempfile


ROOT = Path(__file__).resolve().parents[1]
SOURCE = ROOT / "Examples" / "LibcMemchr.c"
FLAGS = ["-std=c11", "-pedantic-errors", "-Wall", "-Wextra", "-Werror",
         "-O2", "-fno-builtin-memchr", "-fno-builtin-memcmp"]
PROTOTYPE = "void *lc_memchr(const void *s, int c, size_t n);"
HARNESS = r"""
#include <limits.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

_Static_assert(CHAR_BIT == 8, "The byte model requires eight-bit bytes");
static unsigned char data[576];
static unsigned char before[sizeof data];
static size_t cases;

static void check(size_t offset, size_t n, int needle) {
    unsigned char *start = data + offset;
    memcpy(before, data, sizeof data);
    void *expected = memchr(start, needle, n);
    void *actual = lc_memchr(start, needle, n);
    int changed = memcmp(before, data, sizeof data) != 0;
    if (actual != expected || changed) {
        fprintf(stderr, "offset=%zu n=%zu c=%d expected=%p actual=%p changed=%d\n",
                offset, n, needle, expected, actual, changed);
        exit(EXIT_FAILURE);
    }
    ++cases;
}

int main(void) {
    static const size_t offsets[] = {0, 1, 7, 63};
    static const int edges[] = {INT_MIN, -257, -256, -1, 256, 257, INT_MAX};

    /* A full byte permutation repeated twice. Each prefix tests the first
       occurrence, misses, and the boundary immediately before a match. */
    for (size_t i = 0; i < sizeof data; ++i)
        data[i] = (unsigned char)(i * 73u + 19u);
    for (size_t j = 0; j < sizeof offsets / sizeof offsets[0]; ++j) {
        size_t offset = offsets[j];
        for (size_t n = 0; n <= sizeof data - offset; ++n) {
            for (int c = 0; c <= UCHAR_MAX; ++c)
                check(offset, n, c);
            for (size_t k = 0; k < sizeof edges / sizeof edges[0]; ++k)
                check(offset, n, edges[k]);
        }
    }
    /* A long miss followed by a match at the very last byte. Keep a
       duplicate outside the search range and then introduce one inside. */
    memset(data, 0, sizeof data);
    data[0] = data[sizeof data - 1] = UCHAR_MAX;
    check(1, sizeof data - 2, -1);
    check(1, sizeof data - 1, -1);
    data[2] = UCHAR_MAX;
    check(1, sizeof data - 1, -1);
    check(2, sizeof data - 2, 256);
    printf("%zu lc_memchr checks passed\n", cases);
    return EXIT_SUCCESS;
}
"""


def compilers():
    gcc = shutil.which("gcc")
    if gcc:
        yield [gcc]
    clang = shutil.which("clang")
    if not clang and shutil.which("lean"):
        prefix = subprocess.run(["lean", "--print-prefix"], cwd=ROOT, text=True,
                                capture_output=True)
        if prefix.returncode == 0:
            clang = shutil.which("clang", path=Path(prefix.stdout.strip()) / "bin")
    if clang:
        cmd = [clang]
        # Lean ships its builtin headers outside Clang's default path.
        # This applies also when lake env puts that compiler on PATH.
        headers = Path(clang).resolve().parents[1] / "include" / "clang"
        if (headers / "stddef.h").is_file():
            cmd.extend(["-isystem", headers])
            if gcc:
                libgcc = subprocess.check_output([gcc, "-print-libgcc-file-name"], text=True)
                cmd.append(f"--gcc-install-dir={Path(libgcc.strip()).parent}")
        yield cmd


def run_checks(source, prototype, checks):
    if not source.is_file():
        raise SystemExit(f"Missing emitted file {source}")
    commands = list(compilers())
    if not commands:
        raise SystemExit("GCC or Clang is required")
    with tempfile.TemporaryDirectory() as tmp:
        harness = Path(tmp) / "check.c"
        harness.write_text("#include <stddef.h>\n" + prototype + "\n" + checks)
        binary = Path(tmp) / "check"
        for cc in commands:
            print(f"Testing with {cc[0]}", flush=True)
            # Check prototype compatibility before linking independent units.
            subprocess.run([*cc, *FLAGS, "-include", source, "-fsyntax-only", "-x", "c", "-"],
                           input="#include <stddef.h>\n" + prototype + "\n",
                           text=True, check=True, timeout=30)
            subprocess.run([*cc, *FLAGS, source, harness, "-o", binary], check=True, timeout=30)
            subprocess.run([binary], check=True, timeout=30)


def main():
    run_checks(SOURCE, PROTOTYPE, HARNESS)


if __name__ == "__main__":
    main()
