#define _POSIX_C_SOURCE 200809L
#include "kernel.h"

#include <ctype.h>
#include <errno.h>
#include <inttypes.h>
#include <math.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

typedef struct {
    int box;
    double a[10];
    double gap;
} Query;

static int parse(char *line, Query *q) {
    const char *separators = " \t\r\n";
    char *kind = strtok(line, separators);
    if (!kind) return 0;
    q->box = strcmp(kind, "sphere_box") == 0;
    if (!q->box && strcmp(kind, "sphere_sphere") != 0) return -1;
    int count = q->box ? 10 : 8;
    for (int i = 0; i < count; ++i) {
        char *token = strtok(NULL, separators), *end;
        if (!token) return -1;
        q->a[i] = strtod(token, &end);
        if (*end || end == token || !isfinite(q->a[i])) return -1;
        if ((i == 3 || i >= 7) && q->a[i] < 0) return -1;
    }
    return strtok(NULL, separators) ? -1 : 1;
}

static void now(struct timespec *t) {
    if (clock_gettime(CLOCK_MONOTONIC, t)) {
        perror("clock_gettime"); exit(EXIT_FAILURE);
    }
}

int main(int argc, char **argv) {
    uintmax_t repetitions = 1;
    if (argc == 2) {
        char *end;
        errno = 0;
        repetitions = strtoumax(argv[1], &end, 10);
        if (!isdigit((unsigned char)argv[1][0]) || *end || errno) repetitions = 0;
    }
    if (argc > 2 || !repetitions) {
        fprintf(stderr, "Usage: %s [positive repetitions] < cases.txt\n", argv[0]);
        return 2;
    }

    char *line = NULL;
    Query *queries = NULL;
    size_t line_size = 0, capacity = 0, count = 0, line_number = 0;
    while (getline(&line, &line_size, stdin) >= 0) {
        Query q = {0};
        ++line_number;
        int status = parse(line, &q);
        if (status < 0) {
            fprintf(stderr, "Invalid collision query at line %zu\n", line_number);
            return 2;
        }
        if (!status) continue;
        if (count == capacity) {
            if (capacity > SIZE_MAX / 2 / sizeof(q)) return 1;
            capacity = capacity ? 2 * capacity : 64;
            Query *grown = realloc(queries, capacity * sizeof(q));
            if (!grown) { perror("realloc"); return 1; }
            queries = grown;
        }
        queries[count++] = q;
    }
    free(line);
    if (ferror(stdin)) { perror("stdin"); return 1; }
    if (!count || repetitions > UINTMAX_MAX / count) {
        fprintf(stderr, "Empty input or query count overflow\n");
        return 2;
    }

    Kernel kernel = {0};
    if (!kernel_init(&kernel)) return 1;
    for (size_t i = 0; i < count; ++i) {
        queries[i].gap = gap(&kernel, queries[i].box, queries[i].a);
        if (!isfinite(queries[i].gap)) {
            fprintf(stderr, "Nonfinite result for query %zu\n", i + 1);
            return 1;
        }
    }

    double checksum = 0;
    struct timespec start, end;
    now(&start);
    for (uintmax_t rep = 0; rep < repetitions; ++rep)
        for (size_t i = 0; i < count; ++i)
            checksum += gap(&kernel, queries[i].box, queries[i].a);
    now(&end);
    const uintmax_t total = repetitions * count;
    const double ns = 1e9 * (end.tv_sec - start.tv_sec) + (end.tv_nsec - start.tv_nsec);
    for (size_t i = 0; i < count; ++i) printf("%.17g\n", queries[i].gap);
    fprintf(stderr, "queries=%" PRIuMAX " ns_per_query=%.3f checksum=%.17g\n",
            total, ns / (double)total, checksum);
    kernel_free(&kernel);
    free(queries);
    return fflush(stdout) == 0 ? 0 : 1;
}
