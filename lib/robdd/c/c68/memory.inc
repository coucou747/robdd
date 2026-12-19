/* Payload plus our aligned allocation header; allocator-internal overhead is
   intentionally outside the native budget, as are operation-local buffers. */
union memory_header68 {
  size_t bytes;
  max_align_t alignment;
};
static size_t memory_used68, memory_limit68;
static int memory_configured68;
static void memory_reclaim68(void);

static int memory_parse68(const char *s, size_t *out) {
  size_t n = 0, multiplier = 1;
  if (!s || *s < '0' || *s > '9')
    return 0;
  do {
    unsigned digit = *s++ - '0';
    if (n > (SIZE_MAX - digit) / 10)
      return 0;
    n = n * 10 + digit;
  } while (*s >= '0' && *s <= '9');
  if (*s) {
    const char *units = "KMGTPE", *unit = strchr(units, *s);
    if (!unit)
      return 0;
    for (size_t i = 0; i <= (size_t)(unit - units); ++i) {
      if (multiplier > SIZE_MAX / 1000)
        return 0;
      multiplier *= 1000;
    }
    ++s;
    if (*s == 'i') { /* KiB/MiB/... use powers of 1024. */
      multiplier = 1;
      for (size_t i = 0; i <= (size_t)(unit - units); ++i) {
        if (multiplier > SIZE_MAX / 1024)
          return 0;
        multiplier *= 1024;
      }
      ++s;
    }
    if (*s != 'o' && *s != 'B')
      return 0;
    ++s;
  }
  if (*s || !n || n > SIZE_MAX / multiplier)
    return 0;
  *out = n * multiplier;
  return 1;
}
static size_t memory_read68(const char *path) {
  FILE *f = fopen(path, "r");
  char value[80];
  size_t n = SIZE_MAX;
  if (f) {
    if (fgets(value, sizeof(value), f)) {
      value[strcspn(value, "\r\n")] = 0;
      char *end;
      errno = 0;
      unsigned long long number = strtoull(value, &end, 10);
      if (errno || *end || value[0] < '0' || value[0] > '9' || number > SIZE_MAX)
        n = SIZE_MAX;
      else
        n = (size_t)number;
    }
    fclose(f);
  }
  return n;
}
static void memory_cgroup68(const char *directory, int v2, size_t *available) {
  char path[8192];
  if (snprintf(path, sizeof(path), "%s/%s", directory,
               v2 ? "memory.max" : "memory.limit_in_bytes") >= (int)sizeof(path))
    return;
  size_t limit = memory_read68(path);
  snprintf(path, sizeof(path), "%s/%s", directory, v2 ? "memory.current" : "memory.usage_in_bytes");
  size_t used = memory_read68(path);
  if (limit != SIZE_MAX) {
    size_t remaining = used == SIZE_MAX ? limit : used < limit ? limit - used : 0;
    if (remaining < *available)
      *available = remaining;
  }
}
static size_t memory_available68(void) {
  long pages = sysconf(_SC_AVPHYS_PAGES), page = sysconf(_SC_PAGESIZE);
  size_t available = pages > 0 && page > 0 && (size_t)pages <= SIZE_MAX / (size_t)page
                         ? (size_t)pages * (size_t)page
                         : SIZE_MAX;
  /* Container namespaces commonly expose the effective group at the mount
     root. Also inspect the process group and its ancestors on host mounts. */
  memory_cgroup68("/sys/fs/cgroup", 1, &available);
  memory_cgroup68("/sys/fs/cgroup/memory", 0, &available);
  FILE *f = fopen("/proc/self/cgroup", "r");
  char line[4096], directory[8192];
  if (f) {
    while (fgets(line, sizeof(line), f)) {
      char *controllers = strchr(line, ':');
      if (!controllers)
        continue;
      char *group = strchr(++controllers, ':');
      if (!group)
        continue;
      *group++ = 0;
      int v2 = !*controllers;
      int memory = 0;
      for (char *token = strtok(controllers, ","); token; token = strtok(NULL, ","))
        if (!strcmp(token, "memory"))
          memory = 1;
      if (!v2 && !memory)
        continue;
      group[strcspn(group, "\r\n")] = 0;
      /* Do not follow namespace-relative parent components outside the mount. */
      if (*group != '/' || strstr(group, ".."))
        continue;
      const char *base = v2 ? "/sys/fs/cgroup" : "/sys/fs/cgroup/memory";
      if (snprintf(directory, sizeof(directory), "%s%s", base, group) >= (int)sizeof(directory))
        continue;
      do {
        memory_cgroup68(directory, v2, &available);
        char *slash = strrchr(directory, '/');
        if (!slash || (size_t)(slash - directory) < strlen(base))
          break;
        *slash = 0;
      } while (1);
    }
    fclose(f);
  }
  return available;
}
static int memory_configure68(void) {
  if (memory_configured68)
    return memory_configured68 > 0;
  const char *value = getenv("ROBDD_C68_MEMORY_LIMIT");
  if (value) {
    if (!memory_parse68(value, &memory_limit68)) {
      memory_configured68 = -1;
      return 0;
    }
  } else
    memory_limit68 = memory_available68() / 2;
  memory_configured68 = 1;
  return 1;
}
static void *memory_try_realloc68(void *p, size_t bytes) {
  if (!memory_configure68() || bytes > SIZE_MAX - sizeof(union memory_header68))
    return NULL;
  union memory_header68 *h = p ? (union memory_header68 *)p - 1 : NULL;
  size_t old = h ? h->bytes : 0, total = bytes + sizeof(*h);
  if (total > old &&
      (memory_used68 > memory_limit68 || total - old > memory_limit68 - memory_used68))
    return NULL;
  h = realloc(h, total);
  if (!h)
    return NULL;
  memory_used68 = memory_used68 - old + total;
  h->bytes = total;
  return h + 1;
}
static void *memory_realloc68(void *p, size_t bytes) {
  void *out = memory_try_realloc68(p, bytes);
  if (!out) {
    memory_reclaim68();
    out = memory_try_realloc68(p, bytes);
  }
  return out;
}
static void *memory_malloc68(size_t bytes) {
  return memory_realloc68(NULL, bytes);
}
static void *memory_calloc68(size_t n, size_t bytes) {
  if (bytes && n > SIZE_MAX / bytes)
    return NULL;
  void *p = memory_malloc68(n * bytes);
  if (p)
    memset(p, 0, n * bytes);
  return p;
}
static void memory_free68(void *p) {
  if (!p)
    return;
  union memory_header68 *h = (union memory_header68 *)p - 1;
  assert(memory_used68 >= h->bytes);
  memory_used68 -= h->bytes;
  free(h);
}
