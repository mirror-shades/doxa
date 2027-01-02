#include <stdio.h>
#include <stdlib.h>
#ifdef _WIN32
#include <windows.h>
#else
#include <time.h>
#endif

static long long monotonic_ns(void) {
#ifdef _WIN32
    static LARGE_INTEGER freq = {0};
    if (freq.QuadPart == 0) QueryPerformanceFrequency(&freq);
    LARGE_INTEGER c;
    QueryPerformanceCounter(&c);
    unsigned long long ticks = (unsigned long long)c.QuadPart;
    unsigned long long f = (unsigned long long)freq.QuadPart;
    return (long long)((ticks / f) * 1000000000ULL + (ticks % f) * 1000000000ULL / f);
#else
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    return (long long)ts.tv_sec * 1000000000LL + ts.tv_nsec;
#endif
}

/* Longer than any line here. */
#define LINE_CAP 64

/* Line formatting: an int, a float and a string per line, formatted once into
   the line's own allocation, as on the Doxa side. `%.17g` drops trailing zeros,
   and `i + 0.25` is exact in binary, so its text is `<i>.25` on both sides. */
int main(void) {
    const long long lines = 1000000;
    const char *names[4] = {"alpha", "beta", "gamma", "delta"};
    long long checksum = 0;

    long long t0 = monotonic_ns();

    for (long long i = 0; i < lines; i++) {
        double x = (double)i + 0.25;
        char *line = malloc(LINE_CAP);
        int len = snprintf(line, LINE_CAP, "%lld: %.17g %s|", i, x, names[i % 4]);
        checksum += len;
        free(line);
    }

    long long t1 = monotonic_ns();

    printf("%lld, %lld\n", t1 - t0, checksum);
    return 0;
}
