/* A monotonic nanosecond clock for md_bench: Unix.gettimeofday is
   microseconds, too coarse for single operations. */
#include <stdint.h>
#include <time.h>
#include <caml/mlvalues.h>

intnat md_now(value unit) {
  (void)unit;
#ifdef __APPLE__
  return (intnat)clock_gettime_nsec_np(CLOCK_UPTIME_RAW);
#else
  struct timespec ts;
  clock_gettime(CLOCK_MONOTONIC, &ts);
  return (intnat)ts.tv_sec * 1000000000 + ts.tv_nsec;
#endif
}

value md_now_byte(value unit) { return Val_long(md_now(unit)); }
