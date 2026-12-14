#include <caml/fail.h>
#include <caml/mlvalues.h>

#include <errno.h>
#include <stdio.h>
#include <string.h>
#include <sys/syscall.h>
#include <unistd.h>

/* Fills [v_buf] with bytes from [getrandom(2)], retrying on short reads and EINTR.

   This makes the syscall directly rather than calling glibc's [getrandom], which can be
   served from the vDSO by a userspace generator. Each draw needs to reach the kernel so
   that Antithesis can control it. */
CAMLprim value antithesis_random_getrandom(value v_buf) {
  unsigned char *buf = Bytes_val(v_buf);
  size_t len = caml_string_length(v_buf);
  size_t pos = 0;
  while (pos < len) {
    long n = syscall(SYS_getrandom, buf + pos, len - pos, 0);
    if (n < 0) {
      if (errno == EINTR)
        continue;
      char msg[128];
      snprintf(msg, sizeof msg, "getrandom: %s", strerror(errno));
      caml_failwith(msg);
    }
    pos += n;
  }
  return Val_unit;
}
