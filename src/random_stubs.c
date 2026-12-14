#ifdef _WIN32
#define _CRT_RAND_S
#endif

#include <caml/fail.h>
#include <caml/mlvalues.h>

#include <errno.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#ifdef __linux__
#include <sys/syscall.h>
#include <unistd.h>
#endif

/* On Linux, fills [v_buf] with bytes from [getrandom(2)], retrying on short reads and EINTR.

   This makes the syscall directly rather than calling glibc's [getrandom], which can be
   served from the vDSO by a userspace generator. Each draw needs to reach the kernel so
   that Antithesis can control it. */
CAMLprim value antithesis_random_getrandom(value v_buf) {
  unsigned char *buf = Bytes_val(v_buf);
  size_t len = caml_string_length(v_buf);
#if defined(__linux__)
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
#elif defined(__APPLE__) || defined(__FreeBSD__) || defined(__OpenBSD__) || defined(__NetBSD__)
  arc4random_buf(buf, len);
#elif defined(_WIN32)
  while (len > 0) {
    unsigned int word;
    if (rand_s(&word) != 0)
      caml_failwith("rand_s failed");
    size_t n = len < sizeof word ? len : sizeof word;
    memcpy(buf, &word, n);
    buf += n;
    len -= n;
  }
#else
  FILE *source = fopen("/dev/urandom", "rb");
  if (!source)
    caml_failwith("cannot open /dev/urandom");
  size_t n = fread(buf, 1, len, source);
  fclose(source);
  if (n != len)
    caml_failwith("short read from /dev/urandom");
#endif
  return Val_unit;
}
