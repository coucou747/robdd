/* Diagnostic sampler loaded only during CPU profiling: per-thread CPU sampling, without perf privileges.
   Include before system headers. No allocation, unwinding or symbol lookup
   occurs in the signal handler. Resolve PCs after the workload has finished. */
#ifndef C68MT_CPU_SAMPLER_H
#define C68MT_CPU_SAMPLER_H
#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif
#include <stdint.h>
#include <stdatomic.h>
#include <stdlib.h>
#include <stdio.h>
#include <string.h>
#include <pthread.h>
#include <signal.h>
#include <time.h>
#include <ucontext.h>
#include <sys/syscall.h>
#include <unistd.h>
#include <dlfcn.h>
#include <errno.h>
#define CPU_SAMPLE_CAP 65536
#define CPU_SAMPLE_LANES 1025
#define CPU_SAMPLE_HZ 250
struct cpu_sample_lane {
  _Atomic int ready;
  _Atomic unsigned count, dropped, overruns;
  uintptr_t *pcs;
  timer_t timer;
  clockid_t clock;
  uint64_t started_cpu_ns;
  int error, created;
  _Atomic int timer_live;
  _Atomic uint64_t ended_cpu_ns;
};
static struct cpu_sample_lane cpu_samples[CPU_SAMPLE_LANES];
static pthread_once_t cpu_sample_once = PTHREAD_ONCE_INIT;
static _Thread_local int cpu_sample_started;
static int cpu_sample_enabled, cpu_sample_error, cpu_sample_signal;
static void cpu_sample_dump(void);
static void cpu_sample_handler(int signo, siginfo_t *info, void *context) {
  (void)signo;
  if (info->si_code != SI_TIMER)
    return;
  struct cpu_sample_lane *lane = info->si_value.sival_ptr;
  uintptr_t pc = 0;
#if defined(__x86_64__)
  pc = (uintptr_t)((ucontext_t *)context)->uc_mcontext.gregs[REG_RIP];
#elif defined(__aarch64__)
  pc = (uintptr_t)((ucontext_t *)context)->uc_mcontext.pc;
#endif
  if (info->si_overrun > 0)
    atomic_fetch_add_explicit(&lane->overruns, (unsigned)info->si_overrun, memory_order_relaxed);
  unsigned index = atomic_load_explicit(&lane->count, memory_order_relaxed);
  if (index < CPU_SAMPLE_CAP) {
    lane->pcs[index] = pc;
    atomic_store_explicit(&lane->count, index + 1, memory_order_release);
  } else
    atomic_fetch_add_explicit(&lane->dropped, 1, memory_order_relaxed);
}
static void cpu_sample_setup(void) {
  const char *setting = getenv("ROBDD_C68_CPU_PROFILE");
  if (!setting || strcmp(setting, "1"))
    return;
  cpu_sample_enabled = 1;
  atexit(cpu_sample_dump);
#if !defined(__x86_64__) && !defined(__aarch64__)
  cpu_sample_error = ENOTSUP;
  return;
#endif
  cpu_sample_signal = SIGRTMIN + 6;
  if (cpu_sample_signal > SIGRTMAX) {
    cpu_sample_error = ENOTSUP;
    return;
  }
  struct sigaction action = {0};
  action.sa_sigaction = cpu_sample_handler;
  action.sa_flags = SA_SIGINFO | SA_RESTART;
  sigemptyset(&action.sa_mask);
  if (sigaction(cpu_sample_signal, &action, NULL))
    cpu_sample_error = errno;
}
static void cpu_sample_start(unsigned id) {
  pthread_once(&cpu_sample_once, cpu_sample_setup);
  if (!cpu_sample_enabled || cpu_sample_error || cpu_sample_started)
    return;
  cpu_sample_started = 1;
  if (id >= CPU_SAMPLE_LANES)
    return;
  struct cpu_sample_lane *lane = &cpu_samples[id];
  int expected = 0;
  if (!atomic_compare_exchange_strong(&lane->ready, &expected, -1))
    return;
  lane->pcs = calloc(CPU_SAMPLE_CAP, sizeof(*lane->pcs));
  if (!lane->pcs) {
    lane->error = ENOMEM;
    atomic_store(&lane->ready, 1);
    return;
  }
  struct sigevent event = {0};
  event.sigev_notify = SIGEV_THREAD_ID;
  event.sigev_signo = cpu_sample_signal;
  event.sigev_value.sival_ptr = lane;
  event._sigev_un._tid = (pid_t)syscall(SYS_gettid);
  if (timer_create(CLOCK_THREAD_CPUTIME_ID, &event, &lane->timer))
    lane->error = errno;
  else {
    lane->created = 1;
    atomic_store(&lane->timer_live, 1);
    pthread_getcpuclockid(pthread_self(), &lane->clock);
    struct timespec started;
    clock_gettime(lane->clock, &started);
    lane->started_cpu_ns = (uint64_t)started.tv_sec * 1000000000 + started.tv_nsec;
    sigset_t signals;
    sigemptyset(&signals);
    sigaddset(&signals, cpu_sample_signal);
    pthread_sigmask(SIG_UNBLOCK, &signals, NULL);
    struct itimerspec interval = {.it_interval = {.tv_nsec = 1000000000 / CPU_SAMPLE_HZ},
                                  .it_value = {.tv_nsec = 1000000000 / CPU_SAMPLE_HZ}};
    if (timer_settime(lane->timer, 0, &interval, NULL))
      lane->error = errno;
  }
  atomic_store_explicit(&lane->ready, 1, memory_order_release);
}
static void cpu_sample_finish(unsigned id) {
  if (id >= CPU_SAMPLE_LANES)
    return;
  struct cpu_sample_lane *lane = &cpu_samples[id];
  if (atomic_load_explicit(&lane->ready, memory_order_acquire) != 1 || !lane->created)
    return;
  struct timespec stopped;
  if (!clock_gettime(lane->clock, &stopped))
    atomic_store_explicit(&lane->ended_cpu_ns,
                          (uint64_t)stopped.tv_sec * 1000000000 + stopped.tv_nsec,
                          memory_order_release);
  if (atomic_exchange(&lane->timer_live, 0))
    timer_delete(lane->timer);
}
static int cpu_sample_compare(const void *left, const void *right) {
  uintptr_t a = *(const uintptr_t *)left, b = *(const uintptr_t *)right;
  return (a > b) - (a < b);
}
static void cpu_sample_string(const char *text) {
  putchar('"');
  if (text)
    for (const unsigned char *p = (const unsigned char *)text; *p; p++) {
      if (*p == '"' || *p == '\\')
        putchar('\\');
      if (*p < 32)
        printf("\\u%04x", *p);
      else
        putchar(*p);
    }
  putchar('"');
}
static void cpu_sample_dump(void) {
  for (unsigned i = 0; i < CPU_SAMPLE_LANES; i++)
    if (atomic_load_explicit(&cpu_samples[i].ready, memory_order_acquire) == 1 &&
        atomic_exchange(&cpu_samples[i].timer_live, 0))
      timer_delete(cpu_samples[i].timer);
  printf("BENCH_CPU_PROFILE {\"hz\":%u,\"error\":%d,\"threads\":[", CPU_SAMPLE_HZ,
         cpu_sample_error);
  unsigned emitted = 0;
  for (unsigned id = 0; id < CPU_SAMPLE_LANES; id++) {
    struct cpu_sample_lane *lane = &cpu_samples[id];
    if (atomic_load_explicit(&lane->ready, memory_order_acquire) != 1)
      continue;
    unsigned count = atomic_load_explicit(&lane->count, memory_order_acquire);
    uintptr_t *copy = count ? malloc(count * sizeof(*copy)) : NULL;
    if (copy) {
      memcpy(copy, lane->pcs, count * sizeof(*copy));
      qsort(copy, count, sizeof(*copy), cpu_sample_compare);
    }
    struct timespec stopped = {0};
    uint64_t elapsed = 0;
    uint64_t end = atomic_load_explicit(&lane->ended_cpu_ns, memory_order_acquire);
    if (!end && lane->created && !clock_gettime(lane->clock, &stopped))
      end = (uint64_t)stopped.tv_sec * 1000000000 + stopped.tv_nsec;
    if (!end)
      end = atomic_load_explicit(&lane->ended_cpu_ns, memory_order_acquire);
    if (end >= lane->started_cpu_ns)
      elapsed = end - lane->started_cpu_ns;
    printf("%s{\"id\":%u,\"error\":%d,\"samples\":%u,\"dropped\":%u,\"overruns\":%u,\"cpu_"
           "seconds\":%.9f,\"pcs\":[",
           emitted++ ? "," : "", id,
           lane->error      ? lane->error
           : count && !copy ? ENOMEM
                            : 0,
           count, atomic_load(&lane->dropped), atomic_load(&lane->overruns), elapsed * 1e-9);
    unsigned first = 1;
    if (copy)
      for (unsigned i = 0; i < count;) {
        unsigned j = i + 1;
        while (j < count && copy[j] == copy[i])
          ++j;
        Dl_info info = {0};
        dladdr((void *)copy[i], &info);
        printf("%s{\"pc\":%llu,\"relative\":%llu,\"samples\":%u,\"module\":", first ? "" : ",",
               (unsigned long long)copy[i],
               (unsigned long long)(copy[i] - (uintptr_t)info.dli_fbase), j - i);
        cpu_sample_string(info.dli_fname);
        printf("}");
        first = 0;
        i = j;
      }
    printf("]}");
    free(copy);
  }
  puts("]}");
}
#endif
