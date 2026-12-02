#define _POSIX_C_SOURCE 200809L
#include <mujoco/mujoco.h>

#include <errno.h>
#include <float.h>
#include <inttypes.h>
#include <math.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

typedef struct {
  int target;
  mjtNum first[3], second[3], radius, size[3], margin;
} Query;

static int parse_query(char *line, Query *q) {
  char *kind = strtok(line, " \t\r\n");
  if (!kind) return 0;
  int box = strcmp(kind, "sphere_box") == 0;
  if (!box && strcmp(kind, "sphere_sphere") != 0) return -1;
  double values[10] = {0};
  int fields = box ? 10 : 8;
  for (int i = 0; i < fields; ++i) {
    char *token = strtok(NULL, " \t\r\n");
    if (!token) return -1;
    char *end;
    errno = 0;
    values[i] = strtod(token, &end);
    if (end == token || *end || errno == ERANGE || !isfinite(values[i])) return -1;
  }
  if (strtok(NULL, " \t\r\n") || values[3] <= 0 || values[7] <= 0 ||
      (box && (values[8] <= 0 || values[9] <= 0))) return -1;
  q->target = box ? 2 : 1;
  q->radius = values[3];
  for (int axis = 0; axis < 3; ++axis) {
    q->first[axis] = values[axis];
    q->second[axis] = values[4 + axis];
    q->size[axis] = values[7 + axis];
  }
  // Both objects contain their centers, so the center distance bounds any
  // positive surface separation. Include a small positive margin at tangency.
  double distance = hypot(hypot(q->second[0] - q->first[0], q->second[1] - q->first[1]),
                          q->second[2] - q->first[2]);
  q->margin = nextafter(fmax(1.0, distance), INFINITY);
  return isfinite(q->margin) ? 1 : -1;
}

static size_t read_queries(Query **result) {
  char *line = NULL;
  size_t capacity = 0, line_capacity = 0, count = 0, line_no = 0;
  while (getline(&line, &line_capacity, stdin) >= 0) {
    Query q;
    ++line_no;
    int status = parse_query(line, &q);
    if (status < 0) {
      fprintf(stderr, "Invalid collision query at line %zu\n", line_no);
      exit(EXIT_FAILURE);
    }
    if (!status) continue;
    if (count == capacity) {
      if (capacity > SIZE_MAX / 2 / sizeof(q)) exit(EXIT_FAILURE);
      capacity = capacity ? 2 * capacity : 128;
      Query *grown = realloc(*result, capacity * sizeof(q));
      if (!grown) { perror("realloc"); exit(EXIT_FAILURE); }
      *result = grown;
    }
    (*result)[count++] = q;
  }
  if (ferror(stdin)) { perror("stdin"); exit(EXIT_FAILURE); }
  free(line);
  return count;
}

static void timestamp(struct timespec *t) {
  if (clock_gettime(CLOCK_MONOTONIC, t)) { perror("clock_gettime"); exit(EXIT_FAILURE); }
}

int main(int argc, char **argv) {
  uintmax_t repetitions = 1;
  if (argc == 2) {
    char *end;
    errno = 0;
    repetitions = strtoumax(argv[1], &end, 10);
    if (*argv[1] < '0' || *argv[1] > '9' || *end || errno || !repetitions) repetitions = 0;
  }
  if (argc > 2 || !repetitions) {
    fprintf(stderr, "Usage: %s [positive repetitions] < cases.txt\n", argv[0]);
    return 2;
  }
  if (mj_version() != mjVERSION_HEADER || mj_version() != 4000001) {
    fprintf(stderr, "Expected the MuJoCo 4.0.1 headers and library\n");
    return 1;
  }
  Query *queries = NULL;
  size_t count = read_queries(&queries);
  if (!count) { fprintf(stderr, "No collision queries\n"); return 2; }
  mjtNum *gaps = calloc(count, sizeof(*gaps));
  if (!gaps) { perror("calloc"); return 1; }
  const char *xml = "<mujoco><worldbody><geom type='sphere' size='1'/>"
                    "<geom type='sphere' size='1'/><geom type='box' size='1 1 1'/>"
                    "</worldbody></mujoco>";
  char error[1024] = "";
  mjSpec *spec = mj_parseXMLString(xml, NULL, error, sizeof(error));
  mjModel *m = spec ? mj_compile(spec, NULL) : NULL;
  if (!m) { fprintf(stderr, "%s\n", spec ? mjs_getError(spec) : error); return 1; }
  mjData *d = mj_makeData(m);
  if (!d) { fprintf(stderr, "Failed to allocate MuJoCo data\n"); return 1; }
  mj_forward(m, d);
  mjfCollision fn[] = {NULL, mjCOLLISIONFUNC[mjGEOM_SPHERE][mjGEOM_SPHERE],
                             mjCOLLISIONFUNC[mjGEOM_SPHERE][mjGEOM_BOX]};
  struct timespec start, finish;
  timestamp(&start);
  for (uintmax_t r = 0; r < repetitions; ++r) {
    for (size_t i = 0; i < count; ++i) {
      const Query *q = queries + i;
      int j = q->target;
      memcpy(d->geom_xpos, q->first, sizeof(q->first));
      memcpy(d->geom_xpos + 3*j, q->second, sizeof(q->second));
      m->geom_size[0] = q->radius;
      memcpy(m->geom_size + 3*j, q->size, sizeof(q->size));
      mjPreContact contact;
      int found = fn[j](m, d, &contact, 0, j, q->margin);
      gaps[i] = found == 1 ? contact.dist : NAN;
    }
  }
  timestamp(&finish);
  for (size_t i = 0; i < count; ++i) {
    if (!isfinite(gaps[i])) { fprintf(stderr, "No finite gap for query %zu\n", i + 1); return 1; }
    printf("%.17g\n", (double)gaps[i]);
  }
  double elapsed = (finish.tv_sec - start.tv_sec) * 1e9 + (finish.tv_nsec - start.tv_nsec);
  fprintf(stderr, "ns/query: %.3f\n", elapsed / ((double)count * repetitions));
  mj_deleteData(d);
  mj_deleteModel(m);
  mj_deleteSpec(spec);
  free(queries);
  free(gaps);
  return ferror(stdout) ? 1 : 0;
}
