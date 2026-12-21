/* Exact, per-call DAG counting. Five limbs hold every value through 2^256.
   The input root pins all descendants. Memo storage uses the native budget;
   no OCaml child handles are allocated and complemented edges share entries. */
struct mt_exact_int {
  uint64_t limb[5];
};
struct mt_exact_entry {
  uintptr_t key;
  struct mt_exact_int value;
};
struct mt_exact_job {
  struct mt_exact_entry *entries;
  size_t capacity, size;
  unsigned levels[256], present[256];
  enum robdd_count_status status;
};
static struct mt_exact_int mt_exact_shift(struct mt_exact_int a, unsigned n) {
  struct mt_exact_int out = {{0}};
  unsigned words = n / 64, bits = n % 64;
  for (unsigned i = words; i < 5; i++) {
    out.limb[i] = a.limb[i - words] << bits;
    if (bits && i > words)
      out.limb[i] |= a.limb[i - words - 1] >> (64 - bits);
  }
  return out;
}
static struct mt_exact_int mt_exact_add(struct mt_exact_int a, struct mt_exact_int b) {
  unsigned __int128 carry = 0;
  for (unsigned i = 0; i < 5; i++) {
    carry += (unsigned __int128)a.limb[i] + b.limb[i];
    a.limb[i] = (uint64_t)carry;
    carry >>= 64;
  }
  return a;
}
static struct mt_exact_int mt_exact_complement(struct mt_exact_int a, unsigned level) {
  struct mt_exact_int one = {{1}}, total = mt_exact_shift(one, level);
  uint64_t borrow = 0;
  for (unsigned i = 0; i < 5; i++) {
    unsigned __int128 sub = (unsigned __int128)a.limb[i] + borrow;
    borrow = (unsigned __int128)total.limb[i] < sub;
    total.limb[i] -= (uint64_t)sub;
  }
  return total;
}
static int mt_exact_grow(struct mt_exact_job *job) {
  size_t capacity = job->capacity ? job->capacity * 2 : 1024;
  if (capacity < job->capacity || capacity > SIZE_MAX / sizeof(*job->entries))
    return 0;
  struct mt_exact_entry *entries = mt_alloc(capacity * sizeof(*entries));
  if (!entries)
    return 0;
  for (size_t i = 0; i < job->capacity; i++)
    if (job->entries[i].key) {
      size_t k = mt_mix(job->entries[i].key) & (capacity - 1);
      while (entries[k].key)
        k = (k + 1) & (capacity - 1);
      entries[k] = job->entries[i];
    }
  mt_free(job->entries);
  job->entries = entries;
  job->capacity = capacity;
  return 1;
}
static struct mt_exact_int mt_exact_visit(struct mt_exact_job *job, mt_bdd value) {
  struct mt_exact_int out = {{0}};
  if (job->status != COUNT_OK)
    return out;
  mt_safe();
  if (backend_68mt_deadline_expired()) {
    job->status = COUNT_OUT_OF_MEMORY;
    return out;
  }
  if (value.i == table) {
    unsigned support = mt_walk_leaf_support(value.r.table), allowed = 0;
    for (unsigned i = 0; i < 6; i++)
      allowed |= job->present[i] << i;
    if (support & ~allowed) {
      job->status = COUNT_MISSING_VARIABLE;
      return out;
    }
    out.limb[0] = (uint64_t)__builtin_popcountll(value.r.table) >> (6 - job->levels[5]);
    return out;
  }
  unsigned var = robdd_var(value.r.binary);
  if (var >= 256 || !job->present[var]) {
    job->status = COUNT_MISSING_VARIABLE;
    return out;
  }
  uintptr_t key = (uintptr_t)value.r.binary;
  size_t k = mt_mix(key) & (job->capacity - 1);
  while (job->entries[k].key && job->entries[k].key != key)
    k = (k + 1) & (job->capacity - 1);
  if (job->entries[k].key)
    out = job->entries[k].value;
  else {
    mt_bdd high = robdd_high(value.r.binary), low = robdd_low(value.r.binary);
    struct mt_exact_int a = mt_exact_visit(job, high), b = mt_exact_visit(job, low);
    if (job->status != COUNT_OK)
      return out;
    unsigned vh = high.i == table ? 5 : robdd_var(high.r.binary),
             vl = low.i == table ? 5 : robdd_var(low.r.binary);
    out = mt_exact_add(mt_exact_shift(a, job->levels[var] - job->levels[vh] - 1),
                       mt_exact_shift(b, job->levels[var] - job->levels[vl] - 1));
    if (job->size >= job->capacity - job->capacity / 4 && !mt_exact_grow(job)) {
      job->status = COUNT_OUT_OF_MEMORY;
      return out;
    }
    k = mt_mix(key) & (job->capacity - 1);
    while (job->entries[k].key)
      k = (k + 1) & (job->capacity - 1);
    job->entries[k].key = key;
    job->entries[k].value = out;
    ++job->size;
  }
  return value.not ? mt_exact_complement(out, job->levels[var]) : out;
}
/* Caller supplies 79 bytes (78 decimal digits for 2^256 plus terminator). */
enum robdd_count_status backend_68mt_count_exact(const void *root, const int *vars, size_t nvars,
                                                 char *decimal, uintptr_t *nodes) {
  mt_enter();
  struct mt_exact_job job = {.status = COUNT_OK};
  size_t remaining = nvars;
  for (unsigned v = 0; v < 256; v++) {
    if (remaining && vars[remaining - 1] == (int)v) {
      job.present[v] = 1;
      --remaining;
    }
    job.levels[v] = nvars - remaining;
  }
  if (remaining || nvars > 256)
    job.status = COUNT_MISSING_VARIABLE;
  mt_bdd value = *(const mt_bdd *)root;
  if (job.status == COUNT_OK && value.i == binary && !mt_exact_grow(&job))
    job.status = COUNT_OUT_OF_MEMORY;
  struct mt_exact_int count = mt_exact_visit(&job, value);
  if (job.status == COUNT_OK) {
    unsigned top = value.i == table ? 5 : robdd_var(value.r.binary);
    count = mt_exact_shift(count, nvars - job.levels[top]);
    char reversed[78];
    unsigned length = 0, nonzero;
    do {
      unsigned __int128 remainder = 0;
      nonzero = 0;
      for (int i = 4; i >= 0; i--) {
        unsigned __int128 x = (remainder << 64) | count.limb[i];
        count.limb[i] = (uint64_t)(x / 10);
        remainder = x % 10;
        nonzero |= count.limb[i] != 0;
      }
      reversed[length++] = (char)('0' + remainder);
    } while (nonzero);
    for (unsigned i = 0; i < length; i++)
      decimal[i] = reversed[length - i - 1];
    decimal[length] = 0;
    *nodes = job.size;
  }
  mt_free(job.entries);
  mt_leave();
  return job.status;
}
