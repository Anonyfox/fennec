/* The compiler asks for the folder it is in twice for each place in a program that a debugger could stop at. macOS takes 25 microseconds to answer, which for a file of some hundred lines
   was more than all the rest. A copy never leaves its folder, so it asks once. */

#define _GNU_SOURCE
#include <dlfcn.h>
#include <errno.h>
#include <stddef.h>
#include <string.h>

static char here[4096];
static int is_known;

static char *ask(char *into, size_t room) {
  static char *(*real)(char *, size_t);
  if (!real) real = (char *(*)(char *, size_t))dlsym(RTLD_NEXT, "getcwd");
  if (real) return real(into, room);
  errno = ENOSYS;
  return NULL;
}

/* instead of the system's, for all of this program */
char *getcwd(char *into, size_t room) {
  if (!is_known || !into) return ask(into, room);
  size_t size = strlen(here) + 1;
  if (size <= room) return memcpy(into, here, size);
  errno = ERANGE;
  return NULL;
}

/* external stay_here : unit -> unit */
long fennec_stay_here(long unit) {
  is_known = ask(here, sizeof here) != NULL;
  return unit;
}
