#include <lean/lean.h>
#include <errno.h>
#include <fcntl.h>
#include <stdio.h>
#include <string.h>
#include <unistd.h>

/* Reading a byte range of a file, backing `Orchestra.Utils.FileRange`.

   Lean's file handles read from where they are and cannot seek, so reading what was appended to a
   log since the last look would mean reading the whole file again. `pread` reads the range alone. */

static lean_obj_res io_error_from_errno(const char *prefix) {
    char buf[256];
    snprintf(buf, sizeof(buf), "%s: %s", prefix, strerror(errno));
    return lean_io_result_mk_error(lean_mk_io_user_error(lean_mk_string(buf)));
}

/* lean_orchestra_read_range: up to `len` bytes of the file at `path` from byte `offset`; fewer
   when the file ends first. */
LEAN_EXPORT lean_obj_res lean_orchestra_read_range(b_lean_obj_arg path, uint64_t offset,
                                                   uint64_t len, lean_obj_arg world) {
    (void)world;
    int fd = open(lean_string_cstr(path), O_RDONLY | O_CLOEXEC);
    if (fd < 0) return io_error_from_errno(lean_string_cstr(path));
    lean_object *arr = lean_alloc_sarray(1, 0, len);
    uint8_t *data = lean_sarray_cptr(arr);
    uint64_t got = 0;
    while (got < len) {
        ssize_t n = pread(fd, data + got, len - got, (off_t)(offset + got));
        if (n < 0) {
            if (errno == EINTR) continue;
            int saved = errno;
            close(fd);
            lean_dec(arr);
            errno = saved;
            return io_error_from_errno(lean_string_cstr(path));
        }
        if (n == 0) break;
        got += (uint64_t)n;
    }
    close(fd);
    lean_sarray_set_size(arr, got);
    return lean_io_result_mk_ok(arr);
}

/* lean_orchestra_read_link: what the link at `path` points to, as written in it (`readlink`).
   Lean has no `readlink`, and following a chain of links one at a time needs it. */
LEAN_EXPORT lean_obj_res lean_orchestra_read_link(b_lean_obj_arg path, lean_obj_arg world) {
    (void)world;
    char buf[4096];
    ssize_t n = readlink(lean_string_cstr(path), buf, sizeof(buf) - 1);
    if (n < 0) return io_error_from_errno(lean_string_cstr(path));
    if ((size_t)n >= sizeof(buf) - 1) {
        errno = ENAMETOOLONG;
        return io_error_from_errno(lean_string_cstr(path));
    }
    buf[n] = '\0';
    return lean_io_result_mk_ok(lean_mk_string(buf));
}

/* lean_orchestra_fsync_path: what was written to the file or directory at `path` is on disk
   (`fsync`). Lean's handles only `fflush`, which leaves it in the kernel's cache, where a crash
   loses it; a directory's `fsync` keeps a rename done in it. */
LEAN_EXPORT lean_obj_res lean_orchestra_fsync_path(b_lean_obj_arg path, lean_obj_arg world) {
    (void)world;
    int fd = open(lean_string_cstr(path), O_RDONLY | O_CLOEXEC);
    if (fd < 0) return io_error_from_errno(lean_string_cstr(path));
    int rc;
    do rc = fsync(fd); while (rc < 0 && errno == EINTR);
    if (rc < 0) {
        int saved = errno;
        close(fd);
        errno = saved;
        return io_error_from_errno(lean_string_cstr(path));
    }
    close(fd);
    return lean_io_result_mk_ok(lean_box(0));
}
