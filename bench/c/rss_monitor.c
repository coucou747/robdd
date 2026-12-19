/* Lance un worker depuis un processus léger et récupère son pic RSS par wait4.
   Le superviseur léger évite que le fork de Python/Matplotlib ne fausse le pic. */
#define _DEFAULT_SOURCE
#define _DARWIN_C_SOURCE
#include <errno.h>
#include <signal.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/resource.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <time.h>
#include <unistd.h>

static double now(void) {
  struct timespec t;
  if (clock_gettime(CLOCK_MONOTONIC, &t) != 0) {
    perror("clock_gettime");
    exit(2);
  }
  return (double)t.tv_sec + (double)t.tv_nsec / 1e9;
}

int main(int argc, char **argv) {
  pid_t child, done;
  int status = 0, timed_out = 0, exit_code, stdout_fd, stderr_fd;
  struct rusage usage;
  struct rlimit limit;
  double timeout, start, elapsed;
  char *end;

  int cpu_report = argc >= 2 && strcmp(argv[1], "--exec-cpu") == 0;
  int exec_mode = cpu_report || (argc >= 2 && strcmp(argv[1], "--exec") == 0);
  int timeout_arg = exec_mode ? 2 : 3;
  int memory_arg = exec_mode ? 3 : 4;
  int stdout_arg = exec_mode ? 4 : 5;
  int stderr_arg = exec_mode ? 5 : 6;
  if ((exec_mode && argc < 7) || (!exec_mode && argc != 7)) {
    fprintf(stderr,
            "Usage: rss_monitor WORKER NAME TIMEOUT MEMORY STDOUT_FD STDERR_FD\n"
            "   or: rss_monitor --exec TIMEOUT MEMORY STDOUT_FD STDERR_FD COMMAND [ARG...]\n");
    return 2;
  }
  timeout = strtod(argv[timeout_arg], &end);
  if (*end || timeout <= 0) {
    fprintf(stderr, "Délai invalide\n");
    return 2;
  }
  limit.rlim_cur = limit.rlim_max = (rlim_t)strtoull(argv[memory_arg], &end, 10);
  if (*end || limit.rlim_cur == 0) {
    fprintf(stderr, "Limite mémoire invalide\n");
    return 2;
  }
  stdout_fd = (int)strtol(argv[stdout_arg], &end, 10);
  if (*end || stdout_fd < 0)
    return 2;
  stderr_fd = (int)strtol(argv[stderr_arg], &end, 10);
  if (*end || stderr_fd < 0)
    return 2;

  start = now();
  child = fork();
  if (child < 0) {
    perror("fork");
    return 2;
  }
  if (child == 0) {
    const char error[] = "Impossible de lancer le worker ou de fixer sa limite mémoire\n";
    if (dup2(stdout_fd, STDOUT_FILENO) < 0 || dup2(stderr_fd, STDERR_FILENO) < 0 ||
        setrlimit(RLIMIT_AS, &limit) != 0) {
      (void)write(STDERR_FILENO, error, sizeof(error) - 1);
      _exit(127);
    }
    if (exec_mode)
      execvp(argv[6], &argv[6]);
    else
      execl(argv[1], argv[1], argv[2], (char *)NULL);
    (void)write(STDERR_FILENO, error, sizeof(error) - 1);
    _exit(127);
  }

  for (;;) {
    struct timespec delay = {0, 1000000};
    done = wait4(child, &status, WNOHANG, &usage);
    if (done == child)
      break;
    if (done < 0 && errno != EINTR) {
      perror("wait4");
      (void)kill(child, SIGKILL);
      (void)waitpid(child, NULL, 0);
      return 2;
    }
    if (now() - start >= timeout) {
      timed_out = 1;
      (void)kill(child, SIGKILL);
      do {
        done = wait4(child, &status, 0, &usage);
      } while (done < 0 && errno == EINTR);
      if (done < 0) {
        perror("wait4 après timeout");
        return 2;
      }
      break;
    }
    nanosleep(&delay, NULL);
  }
  elapsed = now() - start;
  exit_code = WIFEXITED(status)     ? WEXITSTATUS(status)
              : WIFSIGNALED(status) ? -WTERMSIG(status)
                                    : 255;
  if (cpu_report)
    printf("%d %d %ld %.9f %.9f\n", exit_code, timed_out, usage.ru_maxrss, elapsed,
           usage.ru_utime.tv_sec + usage.ru_utime.tv_usec / 1e6 + usage.ru_stime.tv_sec +
               usage.ru_stime.tv_usec / 1e6);
  else
    printf("%d %d %ld %.9f\n", exit_code, timed_out, usage.ru_maxrss, elapsed);
  return 0;
}
