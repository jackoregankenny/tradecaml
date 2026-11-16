/* A monotonic nanosecond clock for timing single table operations. */
#include <caml/mlvalues.h>
#include <time.h>

value table_bench_ns(value unit) {
  (void)unit;
#ifdef __APPLE__
  return Val_long(clock_gettime_nsec_np(CLOCK_UPTIME_RAW));
#else
  struct timespec ts;
  clock_gettime(CLOCK_MONOTONIC, &ts);
  return Val_long((long)ts.tv_sec * 1000000000L + ts.tv_nsec);
#endif
}
