/* Configuration deliberately independent of the sequential C68 manager. */
static int mt_parse_size(const char *s, size_t *out) {
  if (!s || *s < '0' || *s > '9')
    return 0;
  size_t n = 0, m = 1;
  while (*s >= '0' && *s <= '9') {
    unsigned d = *s++ - '0';
    if (n > (SIZE_MAX - d) / 10)
      return 0;
    n = n * 10 + d;
  }
  if (*s) {
    const char *units = "KMGTPE", *p = strchr(units, *s++);
    if (!p)
      return 0;
    size_t power = (size_t)(p - units) + 1, base = 1000;
    if (*s == 'i') {
      base = 1024;
      ++s;
    }
    if (*s != 'o' && *s != 'B')
      return 0;
    ++s;
    for (size_t i = 0; i < power; i++) {
      if (m > SIZE_MAX / base)
        return 0;
      m *= base;
    }
  }
  if (*s || !n || n > SIZE_MAX / m)
    return 0;
  *out = n * m;
  return 1;
}
static size_t mt_read_limit(const char *path) {
  FILE *f = fopen(path, "r");
  if (!f)
    return SIZE_MAX;
  char s[128];
  size_t n = SIZE_MAX;
  if (fgets(s, sizeof(s), f)) {
    s[strcspn(s, "\r\n")] = 0;
    char *end;
    errno = 0;
    unsigned long long value = strtoull(s, &end, 10);
    if (!errno && !*end && *s >= '0' && *s <= '9' && value <= SIZE_MAX)
      n = (size_t)value;
  }
  fclose(f);
  return n;
}
static size_t mt_default_limit(void) {
  long pages = sysconf(_SC_PHYS_PAGES), page = sysconf(_SC_PAGESIZE);
  size_t n = pages > 0 && page > 0 && (size_t)pages <= SIZE_MAX / (size_t)page
                 ? (size_t)pages * page
                 : SIZE_MAX;
  size_t c = mt_read_limit("/sys/fs/cgroup/memory.max");
  if (c < n)
    n = c;
  c = mt_read_limit("/sys/fs/cgroup/memory/memory.limit_in_bytes");
  if (c < n)
    n = c;
  FILE *f = fopen("/proc/self/cgroup", "r");
  char line[4096], path[8192];
  if (f) {
    while (fgets(line, sizeof(line), f)) {
      char *a = strchr(line, ':');
      if (!a)
        continue;
      char *b = strchr(a + 1, ':');
      if (!b)
        continue;
      *b++ = 0;
      b[strcspn(b, "\r\n")] = 0;
      int v2 = b == a + 2;
      if (!v2 && !strstr(a + 1, "memory"))
        continue;
      if (*b != '/' || strstr(b, ".."))
        continue;
      const char *base = v2 ? "/sys/fs/cgroup" : "/sys/fs/cgroup/memory";
      snprintf(path, sizeof(path), "%s%s", base, b);
      do {
        size_t len = strlen(path);
        snprintf(path + len, sizeof(path) - len, "/%s",
                 v2 ? "memory.max" : "memory.limit_in_bytes");
        c = mt_read_limit(path);
        if (c < n)
          n = c;
        path[len] = 0;
        char *slash = strrchr(path, '/');
        if (!slash || (size_t)(slash - path) < strlen(base))
          break;
        *slash = 0;
      } while (1);
    }
    fclose(f);
  }
  struct rlimit lim;
  if (!getrlimit(RLIMIT_AS, &lim) && lim.rlim_cur != RLIM_INFINITY && lim.rlim_cur < n)
    n = (size_t)lim.rlim_cur;
  return n / 2;
}
#ifdef __linux__
struct mt_cpu_topology {
  int cpu, socket, core;
};
struct mt_affinity_plan {
  void *storage;
  size_t bytes;
  cpu_set_t *original, *caller, *single;
  int caller_changed;
};
/* Prefer the package with the most available physical cores, then logical
   CPUs, then the smallest package ID. Input CPUs are ordered by Linux ID.
   List one thread of each core before its SMT siblings. */
static int mt_order_socket(const struct mt_cpu_topology *cpus, size_t count, int *order,
                           int *socket, unsigned *cores, unsigned *logical) {
  *socket = -1;
  *cores = *logical = 0;
  for (size_t i = 0; i < count; i++) {
    size_t previous = 0;
    while (previous < i && cpus[previous].socket != cpus[i].socket)
      ++previous;
    if (previous < i)
      continue;
    unsigned physical = 0, threads = 0;
    for (size_t j = 0; j < count; j++)
      if (cpus[j].socket == cpus[i].socket) {
        ++threads;
        size_t k = 0;
        while (k < j && (cpus[k].socket != cpus[j].socket || cpus[k].core != cpus[j].core))
          ++k;
        if (k == j)
          ++physical;
      }
    if (physical > *cores ||
        (physical == *cores &&
         (threads > *logical || (threads == *logical && cpus[i].socket < *socket)))) {
      *socket = cpus[i].socket;
      *cores = physical;
      *logical = threads;
    }
  }
  if (*socket < 0)
    return 3;
  size_t n = 0;
  for (unsigned sibling = 0; sibling < 2; sibling++)
    for (size_t i = 0; i < count; i++)
      if (cpus[i].socket == *socket) {
        size_t k = 0;
        while (k < i && (cpus[k].socket != *socket || cpus[k].core != cpus[i].core))
          ++k;
        if ((k < i) == sibling)
          order[n++] = cpus[i].cpu;
      }
  assert(n == *logical);
  return 0;
}
static int mt_cpu_topology_value(int cpu, const char *field, int *out) {
  char path[160];
  snprintf(path, sizeof(path), "/sys/devices/system/cpu/cpu%d/topology/%s", cpu, field);
  FILE *f = fopen(path, "r");
  if (!f)
    return 0;
  int ok = fscanf(f, "%d", out) == 1 && *out >= 0;
  fclose(f);
  return ok;
}
/* All setup allocations are charged to the manager. Grow the CPU mask if
   Linux's mask exceeds CPU_SETSIZE; CPU IDs can be sparse or above 1023. */
static int mt_affinity_prepare(struct mt_affinity_plan *plan) {
  long configured = sysconf(_SC_NPROCESSORS_CONF);
  size_t capacity = configured > CPU_SETSIZE ? (size_t)configured : CPU_SETSIZE;
  for (;;) {
    if (capacity > INT_MAX || capacity > SIZE_MAX / (sizeof(struct mt_cpu_topology) + sizeof(int)))
      return 2;
    plan->bytes = CPU_ALLOC_SIZE(capacity);
    capacity = plan->bytes * CHAR_BIT;
    if (capacity > INT_MAX)
      return 2;
    size_t topology_bytes = capacity * (sizeof(struct mt_cpu_topology) + sizeof(int));
    if (plan->bytes > (SIZE_MAX - topology_bytes) / 3)
      return 2;
    plan->storage = mt_try_alloc(3 * plan->bytes + topology_bytes, 0);
    if (!plan->storage)
      return 2;
    plan->original = plan->storage;
    plan->caller = (cpu_set_t *)((char *)plan->storage + plan->bytes);
    plan->single = (cpu_set_t *)((char *)plan->storage + 2 * plan->bytes);
    if (!sched_getaffinity(0, plan->bytes, plan->original))
      break;
    int error = errno;
    mt_free(plan->storage);
    plan->storage = NULL;
    if (error != EINVAL)
      return 3;
    if (capacity > (size_t)INT_MAX / 2)
      return 3;
    capacity *= 2;
  }
  struct mt_cpu_topology *cpus =
      (struct mt_cpu_topology *)((char *)plan->storage + 3 * plan->bytes);
  int *order = (int *)(cpus + capacity);
  size_t count = 0;
  for (size_t i = 0; i < capacity; i++)
    if (CPU_ISSET_S(i, plan->bytes, plan->original)) {
      struct mt_cpu_topology *cpu = &cpus[count++];
      cpu->cpu = (int)i;
      if (!mt_cpu_topology_value(cpu->cpu, "physical_package_id", &cpu->socket) ||
          !mt_cpu_topology_value(cpu->cpu, "core_id", &cpu->core))
        return 3;
    }
  int status =
      mt_order_socket(cpus, count, order, &mt.socket_id, &mt.socket_cores, &mt.socket_cpus);
  if (status)
    return status;
  mt.worker_cpus = mt_try_alloc(mt.workers * sizeof(*mt.worker_cpus), 0);
  if (!mt.worker_cpus)
    return 2;
  CPU_ZERO_S(plan->bytes, plan->caller);
  for (unsigned w = 0; w < mt.workers; w++) {
    mt.worker_cpus[w] = order[w % mt.socket_cpus];
    CPU_SET_S(mt.worker_cpus[w], plan->bytes, plan->caller);
  }
  /* OCaml is monothreaded: keep its native calls and first-touch allocations
     on the same package as the pool. Existing unrelated threads are untouched. */
  if (pthread_setaffinity_np(pthread_self(), plan->bytes, plan->caller))
    return 3;
  plan->caller_changed = 1;
  return 0;
}
#endif
static pthread_mutex_t *mt_segment_lock(unsigned index) {
  unsigned stride = MT_CACHE_COUNT + 1, slot = index % stride;
  struct mt_shard *shard = &mt.shards[index / stride];
  return slot ? &shard->cache[slot - 1].lock : &shard->lock;
}
/* 0 success, 1 invalid configuration, 2 memory/thread failure, 3 affinity/topology failure. */
int backend_68mt_init(unsigned workers, unsigned segments) {
#ifndef __linux__
  (void)workers;
  (void)segments;
  return 3;
#else
  if (!workers || !segments || (segments & (segments - 1)) || workers > 1024 ||
      segments > (1u << 20))
    return 1;
  pthread_mutex_lock(&mt.init_lock);
  if (mt.initialized) {
    int result = workers == mt.workers && segments == mt.segments ? 0 : 1;
    pthread_mutex_unlock(&mt.init_lock);
    return result;
  }
  const char *setting = getenv("ROBDD_C68MT_MEMORY_LIMIT");
  if (setting && !mt_parse_size(setting, &mt.limit)) {
    pthread_mutex_unlock(&mt.init_lock);
    return 1;
  }
  if (!setting)
    mt.limit = mt_default_limit();
  mt.workers = workers;
  mt.segments = segments;
  mt.queue_cap = 4 * workers;
  mt.segment_shift = 0;
  while ((1u << mt.segment_shift) < segments)
    ++mt.segment_shift;
  mt.split_depth = 0;
  while (((size_t)1 << mt.split_depth) < 4 * workers)
    ++mt.split_depth;
  size_t stack = MT_STACK + (size_t)sysconf(_SC_PAGESIZE);
  mt.stack_bytes = stack * workers;
  if (mt.stack_bytes > SIZE_MAX - sizeof(mt) || mt.stack_bytes + sizeof(mt) > mt.limit) {
    mt.workers = mt.segments = 0;
    mt.stack_bytes = 0;
    pthread_mutex_unlock(&mt.init_lock);
    return 2;
  }
  mt.used = mt.peak = mt.stack_bytes + sizeof(mt);
  struct mt_affinity_plan affinity = {0};
  unsigned locks = 0, created = 0;
  pthread_attr_t attr;
  int status = mt_affinity_prepare(&affinity);
  if (status)
    goto failure;
  status = 2;
  /* mt_try_alloc promises max_align_t, not a cache line. Keep its original
     pointer for accounting/free, and align the zeroed array within a charged
     payload large enough for the complete array plus worst-case padding. */
  if (segments > (SIZE_MAX - (MT_CACHE_LINE - 1)) / sizeof(*mt.shards))
    goto failure;
  mt.shards_storage = mt_try_alloc((size_t)segments * sizeof(*mt.shards) + MT_CACHE_LINE - 1, 0);
  mt.shards = mt.shards_storage
                  ? (struct mt_shard *)(((uintptr_t)mt.shards_storage + MT_CACHE_LINE - 1) &
                                        ~(uintptr_t)(MT_CACHE_LINE - 1))
                  : NULL;
  mt.threads = mt_try_alloc(workers * sizeof(*mt.threads), 0);
  mt.worker_stats = mt_try_alloc(workers * sizeof(*mt.worker_stats), 0);
  mt.worker_wakes_storage = mt_try_alloc(workers * sizeof(*mt.worker_wakes) + MT_CACHE_LINE - 1, 0);
  mt.worker_wakes =
      mt.worker_wakes_storage
          ? (struct mt_worker_wake *)(((uintptr_t)mt.worker_wakes_storage + MT_CACHE_LINE - 1) &
                                      ~(uintptr_t)(MT_CACHE_LINE - 1))
          : NULL;
  const char *metrics_setting = getenv("ROBDD_C68MT_METRICS");
  mt.metrics_enabled = metrics_setting && !strcmp(metrics_setting, "1");
  mt.worker_metrics =
      mt.metrics_enabled ? mt_try_alloc(workers * sizeof(*mt.worker_metrics), 0) : NULL;
  status = 2;
  if (!mt.shards || !mt.threads || !mt.worker_stats || !mt.worker_wakes ||
      (mt.metrics_enabled && !mt.worker_metrics))
    goto failure;
  for (; mt.worker_wakes_ready < workers; mt.worker_wakes_ready++)
    if (pthread_cond_init(&mt.worker_wakes[mt.worker_wakes_ready].condition, NULL))
      goto failure;
  for (; locks < (MT_CACHE_COUNT + 1) * segments; locks++)
    if (pthread_mutex_init(mt_segment_lock(locks), NULL))
      goto failure;
  if (pthread_attr_init(&attr))
    goto failure;
  int error = pthread_attr_setstacksize(&attr, MT_STACK);
  if (!error)
    error = pthread_attr_setguardsize(&attr, (size_t)sysconf(_SC_PAGESIZE));
  if (!error)
    for (; created < workers; created++) {
      CPU_ZERO_S(affinity.bytes, affinity.single);
      CPU_SET_S(mt.worker_cpus[created], affinity.bytes, affinity.single);
      if (pthread_attr_setaffinity_np(&attr, affinity.bytes, affinity.single)) {
        status = 3;
        break;
      }
      error =
          pthread_create(&mt.threads[created], &attr, mt_worker, (void *)(uintptr_t)(created + 1));
      if (error) {
        if (error == EINVAL)
          status = 3;
        break;
      }
    }
  pthread_attr_destroy(&attr);
  if (error || created != workers)
    goto failure;
  mt_free(affinity.storage);
  mt.initialized = 1;
  pthread_mutex_unlock(&mt.init_lock);
  return 0;
failure:
  pthread_mutex_lock(&mt.pool_lock);
  mt.stopping = 1;
  mt_wake_all_workers_locked();
  pthread_mutex_unlock(&mt.pool_lock);
  for (unsigned i = 0; i < created; i++)
    pthread_join(mt.threads[i], NULL);
  for (unsigned i = 0; i < mt.worker_wakes_ready; i++)
    pthread_cond_destroy(&mt.worker_wakes[i].condition);
  mt.worker_wakes_ready = 0;
  mt_free(mt.worker_wakes_storage);
  mt.worker_wakes_storage = NULL;
  mt.worker_wakes = NULL;
  for (unsigned i = 0; i < locks; i++)
    pthread_mutex_destroy(mt_segment_lock(i));
  mt_free(mt.shards_storage);
  mt.shards_storage = NULL;
  mt_free(mt.threads);
  mt_free(mt.worker_stats);
  mt.shards = NULL;
  mt.threads = NULL;
  mt.worker_stats = NULL;
  mt_free(mt.worker_metrics);
  mt.worker_metrics = NULL;
  mt.metrics_enabled = 0;
  mt_free(mt.worker_cpus);
  mt.worker_cpus = NULL;
  if (affinity.caller_changed) {
    /* Restore the exact incoming mask on failed initialization. A restore
       failure is reported as affinity failure, never silently ignored. */
    if (pthread_setaffinity_np(pthread_self(), affinity.bytes, affinity.original))
      status = 3;
  }
  mt_free(affinity.storage);
  mt.socket_id = -1;
  mt.socket_cores = mt.socket_cpus = 0;
  mt.stopping = 0;
  mt.used = mt.peak = mt.stack_bytes = 0;
  mt.workers = mt.segments = 0;
  pthread_mutex_unlock(&mt.init_lock);
  return status;
#endif
}
