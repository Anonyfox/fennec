/* How long this process's threads have waited, RUNNABLE, for a CPU — in nanoseconds: time other
   processes took the CPUs, which a test's budget must not count. 0 where the system does not say.
   (Upstreamed from lfm's vendored hunt.) Returns an OCaml int: 63 bits of nanoseconds is ~146 years. */
#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/signals.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <fcntl.h>
#include <time.h>
#include <unistd.h>
#include <sys/resource.h>

/* The rest of the runtime's system needs, here rather than via [Unix]: the runtime is linked into
   browser bundles (fur's core keeps inline tests), and the Unix module's initialisation (exception
   registration + its printer, which keeps all of Printf alive) is paid by every bundle that links
   it. Each has a JS twin (fennec_runnable_stubs.js); a browser never runs a test. */

/* a monotonic clock, in nanoseconds */
value fennec_hunt_now_ns(value unit) {
  (void)unit;
  struct timespec ts;
  clock_gettime(CLOCK_MONOTONIC, &ts);
  return Val_long((intnat)ts.tv_sec * 1000000000 + ts.tv_nsec);
}

/* this process's CPU time (user + system), in nanoseconds */
value fennec_hunt_cpu_ns(value unit) {
  (void)unit;
  struct rusage ru;
  if (getrusage(RUSAGE_SELF, &ru) != 0) return Val_long(0);
  intnat us = (intnat)(ru.ru_utime.tv_sec + ru.ru_stime.tv_sec) * 1000000 + ru.ru_utime.tv_usec + ru.ru_stime.tv_usec;
  return Val_long(us * 1000);
}

value fennec_hunt_isatty_stdout(value unit) {
  (void)unit;
  return Val_bool(isatty(1));
}

value fennec_hunt_setenv(value k, value v) {
  setenv(String_val(k), String_val(v), 1);
  return Val_unit;
}

/* the timing lock's file: an fd, or -1 */
value fennec_hunt_lock_open(value path) {
  int fd = open(String_val(path), O_CREAT | O_RDWR | O_CLOEXEC, 0600);
  return Val_int(fd);
}

value fennec_hunt_lock_close(value fd) {
  close(Int_val(fd));
  return Val_unit;
}

/* lock bytes [0, len) of the file (len 0 = to EOF and beyond): kind 0 unlock, 1 exclusive, 2 shared;
   blocks for 1/2 with the runtime released (other domains' tests keep running). Errors are ignored:
   the lock only keeps samples apart, it never decides an outcome. */
value fennec_hunt_lock(value fd, value kind, value len) {
  struct flock fl;
  memset(&fl, 0, sizeof fl);
  int k = Int_val(kind);
  fl.l_type = k == 0 ? F_UNLCK : k == 1 ? F_WRLCK : F_RDLCK;
  fl.l_whence = SEEK_SET;
  fl.l_start = 0;
  fl.l_len = Long_val(len);
  int f = Int_val(fd);
  caml_enter_blocking_section();
  (void)fcntl(f, k == 0 ? F_SETLK : F_SETLKW, &fl);
  caml_leave_blocking_section();
  return Val_unit;
}

#if defined(__APPLE__)
#include <libproc.h>
#include <mach/mach_time.h>
#include <sys/resource.h>
#include <unistd.h>

value fennec_runnable_ns(value unit) {
  (void)unit;
  struct rusage_info_v4 ri;
  if (proc_pid_rusage(getpid(), RUSAGE_INFO_V4, (rusage_info_t *)&ri) != 0) return Val_long(0);
  static mach_timebase_info_data_t tb;
  if (tb.denom == 0) mach_timebase_info(&tb);
  return Val_long((intnat)(ri.ri_runnable_time * tb.numer / tb.denom));
}
#elif defined(__linux__)
#include <dirent.h>
#include <stdio.h>

/* each thread's second schedstat field: nanoseconds spent waiting on a run queue */
value fennec_runnable_ns(value unit) {
  (void)unit;
  int64_t total = 0;
  DIR *d = opendir("/proc/self/task");
  if (d == NULL) return Val_long(0);
  struct dirent *e;
  while ((e = readdir(d)) != NULL) {
    if (e->d_name[0] == '.') continue;
    char path[96];
    snprintf(path, sizeof path, "/proc/self/task/%s/schedstat", e->d_name);
    FILE *f = fopen(path, "r");
    if (f == NULL) continue;
    unsigned long long run = 0, wait = 0;
    if (fscanf(f, "%llu %llu", &run, &wait) == 2) total += (int64_t)wait;
    fclose(f);
  }
  closedir(d);
  return Val_long((intnat)total);
}
#else
value fennec_runnable_ns(value unit) {
  (void)unit;
  return Val_long(0);
}
#endif
