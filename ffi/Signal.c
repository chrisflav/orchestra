#include <lean/lean.h>
#include <signal.h>
#include <stdlib.h>
#include <string.h>
#include <errno.h>
#include <stdio.h>
#include <unistd.h>

/* Termination-signal handling for the queue daemon.

   The daemon is PID 1 in the container image, so `docker stop` delivers SIGTERM straight to it,
   and Lean installs no handler of its own. That combination has no graceful path at all: the
   kernel drops signals with the default disposition when the target is PID 1, so SIGTERM is
   ignored outright, Docker waits out the whole grace period and then SIGKILLs -- killing
   in-flight agent tasks mid-run and leaving their queue entries stuck in `running`. Installing a
   handler is what makes the signal deliverable in the first place, and lets the daemon take the
   same graceful path as `orchestra queue shutdown`.

   The handler does the least it can: bump a counter. Anything else (logging, cancelling tokens,
   touching the Lean heap) is not async-signal-safe. The daemon polls `lean_orchestra_signal_count`
   from an ordinary thread and does the real work there. */

static volatile sig_atomic_t g_signal_count = 0;

static void orchestra_signal_handler(int signum) {
    (void)signum;
    g_signal_count++;
}

static lean_obj_res io_error_from_errno(const char *prefix) {
    char buf[256];
    snprintf(buf, sizeof(buf), "%s: %s", prefix, strerror(errno));
    return lean_io_result_mk_error(lean_mk_io_user_error(lean_mk_string(buf)));
}

/* lean_orchestra_install_signal_handlers: catch SIGTERM and SIGINT.

   SA_RESTART matters here: the daemon blocks in `accept` on its control socket and in `waitpid`
   on agent subprocesses, and without it those calls would fail with EINTR the moment a signal
   arrives -- turning a graceful shutdown into a burst of spurious errors on every other thread. */
LEAN_EXPORT lean_obj_res lean_orchestra_install_signal_handlers(lean_obj_arg world) {
    struct sigaction sa;
    memset(&sa, 0, sizeof(sa));
    sa.sa_handler = orchestra_signal_handler;
    sigemptyset(&sa.sa_mask);
    sa.sa_flags = SA_RESTART;

    if (sigaction(SIGTERM, &sa, NULL) < 0) return io_error_from_errno("sigaction(SIGTERM)");
    if (sigaction(SIGINT, &sa, NULL) < 0) return io_error_from_errno("sigaction(SIGINT)");
    return lean_io_result_mk_ok(lean_box(0));
}

/* lean_orchestra_signal_count: how many termination signals have been received so far.
   0 means none; the daemon treats the first as "drain" and a second as "stop now". */
LEAN_EXPORT lean_obj_res lean_orchestra_signal_count(lean_obj_arg world) {
    return lean_io_result_mk_ok(lean_box_uint32((uint32_t)g_signal_count));
}

/* lean_orchestra_exit_now: end the process at once, without running exit handlers.

   For the daemon handing its running tasks over to the next one (`Daemon.run`): it leaves from a
   thread of its own while the workers are blocked in the middle of tasks, and the whole point is
   that nothing more happens -- no handler, no destructor, no runtime teardown waiting on a thread
   that is waiting on a pod. stdout and stderr are flushed first, so the last log lines are not
   lost; the caller flushes Lean's own. Only those two: `fflush(NULL)` takes the lock of every
   open stream, and a worker blocked reading a child's pipe (a `kubectl exec` following a run)
   holds that one's until the child next writes -- which kept a handed-over daemon alive, and its
   MCP ports bound, until the agent in the pod printed something. */
LEAN_EXPORT lean_obj_res lean_orchestra_exit_now(uint8_t code, lean_obj_arg world) {
    fflush(stdout);
    fflush(stderr);
    _exit(code);
    return lean_io_result_mk_ok(lean_box(0));
}

/* Set an environment variable of this process. Called once, at startup, before any thread that
   reads the environment exists: `setenv` is not safe against a concurrent `getenv`. */
LEAN_EXPORT lean_obj_res lean_orchestra_setenv(b_lean_obj_arg name, b_lean_obj_arg value,
                                               lean_obj_arg w) {
  (void)w;
  if (setenv(lean_string_cstr(name), lean_string_cstr(value), 1) != 0) {
    return lean_io_result_mk_error(lean_decode_io_error(errno, NULL));
  }
  return lean_io_result_mk_ok(lean_box(0));
}
