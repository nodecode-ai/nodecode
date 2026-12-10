/* exception-port-check.c --- prove patches/0008 survives inherited Mach ports.
 *
 * SPDX-License-Identifier: MIT
 *
 * Installs Mach task exception ports for EXC_MASK_BREAKPOINT and
 * EXC_MASK_BAD_ACCESS (mirroring Crashpad / minidumper hosts such as Zed),
 * then spawns the SBCL binary passed in argv[1] via fork/exec so the child
 * inherits them. The child triggers an arm64 `brk' type-error trap caught by
 * IGNORE-ERRORS and an allocation/GC cycle: on an unpatched Darwin runtime
 * SBCL hangs on `brk' and hits the 5-second timeout; with patches/0008,
 * darwin_init() clears the inherited ports and SBCL exits 0 immediately.
 *
 * Usage: cc -O2 -Wall -o exception-port-check exception-port-check.c
 *        ./exception-port-check /path/to/sbcl
 */
#include <errno.h>
#include <mach/mach.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <sys/wait.h>
#include <unistd.h>

int main(int argc, char **argv) {
  mach_port_t port = MACH_PORT_NULL;
  kern_return_t kr;
  pid_t pid;
  int status = 0;
  int elapsed_ms = 0;

  if (argc < 2) {
    fprintf(stderr, "usage: %s /path/to/sbcl\n", argv[0]);
    return 64;
  }

  kr = mach_port_allocate(mach_task_self(), MACH_PORT_RIGHT_RECEIVE, &port);
  if (kr != KERN_SUCCESS) {
    fprintf(stderr, "exception-port-check: mach_port_allocate failed (%d)\n", kr);
    return 2;
  }
  kr = mach_port_insert_right(mach_task_self(), port, port, MACH_MSG_TYPE_MAKE_SEND);
  if (kr != KERN_SUCCESS) {
    fprintf(stderr, "exception-port-check: mach_port_insert_right failed (%d)\n", kr);
    return 2;
  }
  kr = task_set_exception_ports(
      mach_task_self(),
      EXC_MASK_BREAKPOINT | EXC_MASK_BAD_ACCESS |
      EXC_MASK_BAD_INSTRUCTION | EXC_MASK_ARITHMETIC,
      port,
      (exception_behavior_t)(EXCEPTION_DEFAULT | MACH_EXCEPTION_CODES),
      THREAD_STATE_NONE);
  if (kr != KERN_SUCCESS) {
    fprintf(stderr, "exception-port-check: task_set_exception_ports failed (%d)\n", kr);
    return 2;
  }

  pid = fork();
  if (pid < 0) {
    perror("exception-port-check: fork");
    return 2;
  }
  if (pid == 0) {
    char *const args[] = {
      argv[1], "--noinform", "--non-interactive", "--no-sysinit", "--no-userinit",
      "--eval",
      "(progn "
      "  (ignore-errors (funcall (compile nil (lambda (x) (the fixnum x))) \"trap\")) "
      "  (loop repeat 50000 collect (cons 1 2)) "
      "  (sb-ext:gc :full t) "
      "  (sb-ext:exit :code 0))",
      NULL
    };
    execv(argv[1], args);
    perror("exception-port-check: execv");
    _exit(127);
  }

  while (elapsed_ms < 5000) {
    pid_t got = waitpid(pid, &status, WNOHANG);
    if (got == pid) {
      if (WIFEXITED(status) && WEXITSTATUS(status) == 0) {
        printf("exception-port-check: pass (%dms)\n", elapsed_ms);
        return 0;
      }
      fprintf(stderr, "exception-port-check: child ended abnormally (status=%d)\n", status);
      return 1;
    }
    if (got < 0 && errno != EINTR) {
      perror("exception-port-check: waitpid");
      return 2;
    }
    usleep(50000);
    elapsed_ms += 50;
  }

  kill(pid, SIGKILL);
  waitpid(pid, &status, 0);
  fprintf(stderr, "exception-port-check: FAIL (child hung past 5000ms under inherited Mach exception ports)\n");
  return 1;
}
