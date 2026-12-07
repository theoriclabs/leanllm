// Advisory POSIX file locking for cross-process OAuth credential refresh serialization.
#include <lean/lean.h>
#include <sys/file.h>
#include <fcntl.h>
#include <unistd.h>
#include <errno.h>
#include <string.h>
#include <stdint.h>

LEAN_EXPORT lean_obj_res leanllm_flock_acquire(b_lean_obj_arg path_obj, lean_obj_arg w) {
  (void)w;
  const char *path = lean_string_cstr(path_obj);
  int fd = open(path, O_CREAT | O_RDWR, 0600);
  if (fd < 0) {
    return lean_io_result_mk_error(lean_mk_io_user_error(lean_mk_string(strerror(errno))));
  }
  while (flock(fd, LOCK_EX) < 0) {
    if (errno == EINTR) continue;
    int saved = errno;
    close(fd);
    return lean_io_result_mk_error(lean_mk_io_user_error(lean_mk_string(strerror(saved))));
  }
  return lean_io_result_mk_ok(lean_box_uint32((uint32_t)fd));
}

LEAN_EXPORT lean_obj_res leanllm_flock_release(uint32_t fd_u32, lean_obj_arg w) {
  (void)w;
  int fd = (int)fd_u32;
  flock(fd, LOCK_UN);
  close(fd);
  return lean_io_result_mk_ok(lean_box(0));
}
