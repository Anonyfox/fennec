#include <sys/resource.h>
#ifdef __APPLE__
#include <sys/sysctl.h>
#endif
#include <caml/alloc.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <caml/unixsupport.h>

static value as_int(rlim_t n) { return Val_long(n > (rlim_t)Max_long ? Max_long : (long)n); }

/* what this process may have open at a time, and the most that it may ask for */
value paw_open_files(value unit) {
  (void)unit;
  struct rlimit limit;
  if (getrlimit(RLIMIT_NOFILE, &limit) != 0) caml_uerror("getrlimit", Nothing);
#ifdef __APPLE__ /* it says that there is no limit, and has one */
  int each;
  size_t size = sizeof each;
  if (sysctlbyname("kern.maxfilesperproc", &each, &size, NULL, 0) == 0 && limit.rlim_max > (rlim_t)each) limit.rlim_max = (rlim_t)each;
#endif
  value both = caml_alloc_tuple(2);
  Store_field(both, 0, as_int(limit.rlim_cur));
  Store_field(both, 1, as_int(limit.rlim_max));
  return both;
}

value paw_allow_open_files(value most) {
  struct rlimit limit;
  if (getrlimit(RLIMIT_NOFILE, &limit) != 0) caml_uerror("getrlimit", Nothing);
  limit.rlim_cur = (rlim_t)Long_val(most);
  if (setrlimit(RLIMIT_NOFILE, &limit) != 0) caml_uerror("setrlimit", Nothing);
  return Val_unit;
}
