/* How many columns the terminal behind a file descriptor has; 0 when there is none. */

#include <caml/mlvalues.h>
#include <sys/ioctl.h>

value fennec_tty_columns(value fd) {
  struct winsize size;
  return Val_int(ioctl(Int_val(fd), TIOCGWINSZ, &size) == 0 ? size.ws_col : 0);
}
