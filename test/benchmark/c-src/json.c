#include <stdio.h>
#include <stdlib.h>
#include <string.h>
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

/* The document so far, and whether the next value follows another. */
static char *text;
static size_t length, capacity;
static int follows;

static void put(const char *bytes, size_t count) {
    if (length + count > capacity) {
        capacity = (length + count) * 2;
        text = realloc(text, capacity);
        if (text == NULL) abort();
    }
    memcpy(text + length, bytes, count);
    length += count;
}

static void quote(const char *s) {
    put("\"", 1);
    for (const char *start = s;; s++) {
        if (*s != '\0' && *s != '"' && *s != '\\' && (unsigned char)*s >= 0x20) continue;
        put(start, (size_t)(s - start));
        start = s + 1;
        if (*s == '\0') break;
        char escape[8];
        int count = *s == '"' || *s == '\\' ? snprintf(escape, sizeof escape, "\\%c", *s)
                                            : snprintf(escape, sizeof escape, "\\u%04x", *s);
        put(escape, (size_t)count);
    }
    put("\"", 1);
}

static void separate(void) {
    if (follows) put(",", 1);
}

static void open_with(const char *bracket) {
    separate();
    put(bracket, 1);
    follows = 0;
}

static void close_with(const char *bracket) {
    put(bracket, 1);
    follows = 1;
}

static void write_key(const char *name) {
    separate();
    quote(name);
    put(":", 1);
    follows = 0;
}

static void write_text(const char *value) {
    separate();
    quote(value);
    follows = 1;
}

static void write_int(long long value) {
    char digits[32];
    separate();
    put(digits, (size_t)snprintf(digits, sizeof digits, "%lld", value));
    follows = 1;
}

static void write_boolean(int value) {
    separate();
    put(value ? "true" : "false", value ? 4 : 5);
    follows = 1;
}

/* The JSON writer a call at a time: each document is an array of small
   objects, copied out as `finish` returns it on the Doxa side. */
int main(void) {
    const long long documents = 100, records = 1000;
    const char *names[4] = {"alpha", "beta", "gamma", "delta"};
    long long checksum = 0;

    long long t0 = monotonic_ns();

    for (long long d = 0; d < documents; d++) {
        open_with("[");
        for (long long i = 0; i < records; i++) {
            open_with("{");
            write_key("id");
            write_int(i);
            write_key("name");
            write_text(names[i % 4]);
            write_key("even");
            write_boolean(i % 2 == 0);
            close_with("}");
        }
        close_with("]");
        char *document = malloc(length);
        if (document == NULL) abort();
        memcpy(document, text, length);
        checksum += (long long)length;
        free(document);
        length = 0;
        follows = 0;
    }

    long long t1 = monotonic_ns();

    printf("%lld, %lld\n", t1 - t0, checksum);
    free(text);
    return 0;
}
