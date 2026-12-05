// Diagnostic, until the MSL speed gauge measures this cost itself (that change
// replaces this file and its CI step): what one floating-point operation costs on this runner
// when its operands and results are subnormal, against the same work on normal
// values. CPUs differ widely here (some take a microcode assist per subnormal
// operation, others pay nothing), and a model whose states carry subnormal
// values runs at that cost. Prints one line per operation: normal seconds,
// subnormal seconds and their ratio.
#include <float.h>
#include <stdio.h>
#include <time.h>

#define LANES 4096
#define PASSES 20000
static volatile double sink;
static double lane[LANES];

static double seconds(void) {
  struct timespec t;
  clock_gettime(CLOCK_MONOTONIC, &t);
  return t.tv_sec + 1e-9 * t.tv_nsec;
}

// Each kernel keeps its lanes near `base` for every pass, so a subnormal base
// stays subnormal throughout. One loop per operation, with no branch inside,
// so the vectorised build really runs vector code.
static void multiply_add(double base) {
  for (int p = 0; p < PASSES; p++)
    for (int i = 0; i < LANES; i++) lane[i] = lane[i] * 0.9999999 + base * 1e-7;
}
static void multiply(double base) {
  (void)base;
  for (int p = 0; p < PASSES; p++)
    for (int i = 0; i < LANES; i++) lane[i] = lane[i] * 1.0000001 * 0.9999999;
}
static void add(double base) {
  for (int p = 0; p < PASSES; p++)
    for (int i = 0; i < LANES; i++) lane[i] = (lane[i] + base) - base;
}
static void divide(double base) {
  (void)base;
  for (int p = 0; p < PASSES; p++)
    for (int i = 0; i < LANES; i++) lane[i] = lane[i] / 1.0000001 * 1.0000001;
}

static double time_op(void (*kernel)(double), double base) {
  for (int i = 0; i < LANES; i++) lane[i] = base * (1.0 + i * 1e-6);
  double start = seconds();
  kernel(base);
  double elapsed = seconds() - start;
  double sum = 0;
  for (int i = 0; i < LANES; i++) sum += lane[i];
  sink = sum;
  return elapsed;
}

int main(void) {
  static const char *name[] = {"multiply-add", "multiply", "add", "divide"};
  static void (*const kernel[])(double) = {multiply_add, multiply, add, divide};
  for (int op = 0; op < 4; op++) {
    double normal = time_op(kernel[op], 1.0), subnormal = time_op(kernel[op], DBL_MIN * 1e-3);
    printf("subnormal cost %-12s normal %.3f s  subnormal %.3f s  ratio %.2f\n", name[op], normal,
           subnormal, subnormal / normal);
  }
  return 0;
}
