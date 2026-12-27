/* The system's own word on what has changed: kqueue where that is, inotify on Linux. Both have the event ready before the write that
   caused it returns to whoever wrote, so whoever has saved a file and asks afterwards is never told too little.

   inotify watches a folder and names the file. kqueue names nothing and has to have each file open; those get high numbers, for select
   takes none above 1023. */

#include <errno.h>
#include <fcntl.h>
#include <string.h>
#include <unistd.h>
#include <caml/alloc.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <caml/unixsupport.h>

enum { AT_ONCE = 256 };

#if defined(__linux__)

#include <limits.h>
#include <sys/inotify.h>

value fennec_saves_open(value unit) {
  (void)unit;
  int fd = inotify_init1(IN_NONBLOCK | IN_CLOEXEC);
  if (fd < 0) caml_uerror("inotify_init1", Nothing);
  return Val_int(fd);
}

/* the number that its events have, or -1 when it is not there any more */
value fennec_saves_add(value fd, value path, value is_folder) {
  if (!Bool_val(is_folder)) return Val_int(-1);
  int id = inotify_add_watch(Int_val(fd), String_val(path),
                             IN_CLOSE_WRITE | IN_CREATE | IN_DELETE | IN_MOVED_FROM | IN_MOVED_TO | IN_ONLYDIR | IN_EXCL_UNLINK);
  if (id < 0 && errno != ENOENT && errno != ENOTDIR) caml_uerror("inotify_add_watch", path);
  return Val_int(id);
}

value fennec_saves_forget(value fd, value id) {
  inotify_rm_watch(Int_val(fd), Int_val(id));
  return Val_unit;
}

/* (number, name of the file in that folder), and -1 for "some got lost" */
value fennec_saves_read(value fd) {
  CAMLparam0();
  CAMLlocal4(list, cell, event, name);
  _Alignas(struct inotify_event) char buffer[AT_ONCE * (sizeof(struct inotify_event) + 32) + NAME_MAX + 1];
  ssize_t length = read(Int_val(fd), buffer, sizeof buffer);
  if (length < 0 && errno != EAGAIN && errno != EINTR) caml_uerror("read", Nothing);
  list = Val_emptylist;
  for (char *at = buffer; at < buffer + length;) {
    struct inotify_event *one = (struct inotify_event *)at;
    at += sizeof *one + one->len;
    if (one->mask & IN_IGNORED) continue;
    name = caml_copy_string(one->len ? one->name : "");
    event = caml_alloc_small(2, 0);
    Field(event, 0) = Val_int(one->mask & IN_Q_OVERFLOW ? -1 : one->wd);
    Field(event, 1) = name;
    cell = caml_alloc_small(2, 0);
    Field(cell, 0) = event;
    Field(cell, 1) = list;
    list = cell;
  }
  CAMLreturn(list);
}

#else

#include <sys/event.h>
#include <sys/resource.h>
#include <sys/time.h>
#include <sys/types.h>

#ifndef O_EVTONLY
#define O_EVTONLY O_RDONLY
#endif

enum { ABOVE_SELECT = 1024, WANTED = 65536 };

value fennec_saves_open(value unit) {
  (void)unit;
  struct rlimit limit;
  if (getrlimit(RLIMIT_NOFILE, &limit) == 0 && limit.rlim_cur < WANTED) {
    limit.rlim_cur = limit.rlim_max < WANTED ? limit.rlim_max : WANTED;
    setrlimit(RLIMIT_NOFILE, &limit);
  }
  int fd = kqueue();
  if (fd < 0) caml_uerror("kqueue", Nothing);
  fcntl(fd, F_SETFD, FD_CLOEXEC);
  return Val_int(fd);
}

value fennec_saves_add(value fd, value path, value is_folder) {
  (void)is_folder;
  int low = open(String_val(path), O_EVTONLY | O_CLOEXEC | O_NONBLOCK);
  if (low < 0) {
    if (errno == ENOENT || errno == ENOTDIR || errno == EACCES || errno == ELOOP) return Val_int(-1);
    caml_uerror("open", path);
  }
  int id = fcntl(low, F_DUPFD_CLOEXEC, ABOVE_SELECT);
  int why = errno;
  close(low);
  if (id < 0) caml_unix_error(why, "fcntl", path);
  struct kevent change;
  EV_SET(&change, id, EVFILT_VNODE, EV_ADD | EV_CLEAR, NOTE_WRITE | NOTE_EXTEND | NOTE_DELETE | NOTE_RENAME, 0, NULL);
  if (kevent(Int_val(fd), &change, 1, NULL, 0, NULL) < 0) {
    why = errno;
    close(id);
    caml_unix_error(why, "kevent", path);
  }
  return Val_int(id);
}

value fennec_saves_forget(value fd, value id) {
  (void)fd;
  close(Int_val(id));
  return Val_unit;
}

value fennec_saves_read(value fd) {
  CAMLparam0();
  CAMLlocal4(list, cell, event, name);
  struct kevent events[AT_ONCE];
  struct timespec now = {0, 0};
  int count = kevent(Int_val(fd), NULL, 0, events, AT_ONCE, &now);
  if (count < 0 && errno != EINTR) caml_uerror("kevent", Nothing);
  list = Val_emptylist;
  name = caml_copy_string("");
  for (int i = 0; i < count; i++) {
    event = caml_alloc_small(2, 0);
    Field(event, 0) = Val_int(events[i].ident);
    Field(event, 1) = name;
    cell = caml_alloc_small(2, 0);
    Field(cell, 0) = event;
    Field(cell, 1) = list;
    list = cell;
  }
  CAMLreturn(list);
}

#endif
