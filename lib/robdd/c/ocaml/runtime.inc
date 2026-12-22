/* Keep the OCaml numeric ABI explicit at the only dispatch registry. */
static const struct robdd_backend *const backends[] = {
    [ROBDD_SIMPLE] = &backend_simple,
    [ROBDD_C64] = &backend_64,
    [ROBDD_C65] = &backend_65,
    [ROBDD_C66] = &backend_66,
    [ROBDD_C67] = &backend_67,
    [ROBDD_C68] = &backend_68,
    [ROBDD_C68_NOALLOC] = &backend_68_noalloc,
    [ROBDD_C68MT] = &backend_68mt,
};
_Static_assert(sizeof(backends) / sizeof(*backends) == ROBDD_BACKEND_COUNT,
               "incomplete native backend registry");
static int is_c68_version(int version) {
  return version == ROBDD_C68 || version == ROBDD_C68_NOALLOC || version == ROBDD_C68MT;
}
static int max_variable(int version) {
  return version == ROBDD_C68MT ? UINT16_MAX : is_c68_version(version) ? UINT8_MAX : INT_MAX;
}
static pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;
static _Atomic long live_handles;
static _Atomic long node_calls;
static _Atomic uint64_t external_calls;
#define COUNT_EXTERNAL_CALL() atomic_fetch_add_explicit(&external_calls, 1, memory_order_relaxed)
enum c68_profile_operation {
  C68_CONSTANT,
  C68_NODE,
  C68_TOP,
  C68_CHILDREN,
  C68_COUNT,
  C68_NOT,
  C68_AND,
  C68_OR,
  C68_MULTI_AND,
  C68_REMOVE,
  C68_RENAME,
  C68_TRUTH,
  C68_AND_CREATE_CACHES,
  C68_AND_REMOVE_CACHES,
  C68_AND_CREATE_CACHES_IN_REMOVE,
  C68_AND_REMOVE_CACHES_IN_REMOVE,
  C68_AND_INTERNAL_INCLUSIVE,
  C68_AND_INTERNAL_EXCLUSIVE,
  C68_FIND_CACHE_AND,
  C68_FIND_CACHE_AND_PROBES,
  C68_FIND_CACHE_AND_MAX_PROBES,
  C68_FIND_CACHE_AND_MISSES,
  C68_AND_EXISTS,
  C68_PROFILE_OPERATIONS
};
struct c68_profile_stat {
  uint64_t calls, nanoseconds;
};
static struct c68_profile_stat c68_profile[C68_PROFILE_OPERATIONS];
static uint64_t monotonic_nanoseconds(void) {
  struct timespec now;
  if (clock_gettime(CLOCK_MONOTONIC, &now) != 0)
    return 0;
  return (uint64_t)now.tv_sec * UINT64_C(1000000000) + (uint64_t)now.tv_nsec;
}
static uint64_t profile_start(int version, enum c68_profile_operation operation) {
  (void)operation;
  return version == ROBDD_C68 ? monotonic_nanoseconds() : 0;
}
static void profile_end(enum c68_profile_operation operation, uint64_t started) {
  uint64_t ended;
  if (!started)
    return;
  ended = monotonic_nanoseconds();
  ++c68_profile[operation].calls;
  c68_profile[operation].nanoseconds += ended - started;
}
struct handle {
  const struct robdd_backend *backend;
  void *node;
  int version;
};
#define Handle(v) ((struct handle *)Data_custom_val(v))

static void finalize(value v) {
  struct handle *h = Handle(v);
  if (h->node) {
    pthread_mutex_lock(&mutex);
    h->backend->release(h->node);
    --live_handles;
    pthread_mutex_unlock(&mutex);
    h->node = NULL;
  }
}
static int compare(value av, value bv) {
  struct handle *a = Handle(av), *b = Handle(bv);
  struct robdd_key x, y;
  if (a->version != b->version)
    return a->version < b->version ? -1 : 1;
  pthread_mutex_lock(&mutex);
  x = a->backend->key(a->node);
  y = b->backend->key(b->node);
  pthread_mutex_unlock(&mutex);
#define CMP(field)                                                                                 \
  if (x.field != y.field)                                                                          \
  return x.field < y.field ? -1 : 1
  CMP(kind);
  CMP(pointer);
  CMP(bits);
  CMP(negated);
#undef CMP
  return 0;
}
static uint64_t hash_mix_handle(uint64_t x) {
  x += UINT64_C(0x9e3779b97f4a7c15);
  x = (x ^ (x >> 30)) * UINT64_C(0xbf58476d1ce4e5b9);
  x = (x ^ (x >> 27)) * UINT64_C(0x94d049bb133111eb);
  return x ^ (x >> 31);
}
static intnat hash(value v) {
  struct handle *h = Handle(v);
  struct robdd_key k;
  uint64_t x, y, tags;
  pthread_mutex_lock(&mutex);
  k = h->backend->key(h->node);
  pthread_mutex_unlock(&mutex);
  y = hash_mix_handle((uint64_t)k.pointer);
  tags = ((uint64_t)(unsigned int)k.kind << 33) | ((uint64_t)(unsigned int)!!k.negated << 32) |
         (unsigned int)h->version;
  x = hash_mix_handle(k.bits) ^ ((y << 1) | (y >> 63)) ^ hash_mix_handle(tags);
  return (intnat)(x ^ (x >> 32));
}
static struct custom_operations custom = {"fourinarow.robdd",
                                          finalize,
                                          compare,
                                          hash,
                                          custom_serialize_default,
                                          custom_deserialize_default,
                                          custom_compare_ext_default,
                                          custom_fixed_length_default};
static value empty_handle(int version) {
  value v = caml_alloc_custom_mem(&custom, sizeof(struct handle), 64);
  Handle(v)->backend = backends[version];
  Handle(v)->node = NULL;
  Handle(v)->version = version;
  return v;
}

static void check_robdd_deadline(void) {
  if (backend_68mt_deadline_expired()) {
    backend_68mt_deadline_note_exception();
    const value *exception = caml_named_value("robdd.deadline_exceeded");
    if (!exception)
      caml_failwith("unregistered ROBDD deadline exception");
    caml_raise_constant(*exception);
  }
}
static void raise_robdd_failure(void) {
  check_robdd_deadline();
  caml_raise_out_of_memory();
}
CAMLprim value caml_robdd_deadline_begin(value seconds) {
  CAMLparam1(seconds);
  if (!backend_68mt_deadline_begin(Double_val(seconds)))
    caml_raise_out_of_memory();
  CAMLreturn(Val_unit);
}
CAMLprim value caml_robdd_deadline_end(value unit) {
  CAMLparam1(unit);
  backend_68mt_deadline_end();
  CAMLreturn(Val_unit);
}
CAMLprim value caml_robdd_deadline_last_snapshot(value unit) {
  CAMLparam1(unit);
  CAMLlocal2(result, item);
  struct backend_68mt_deadline_snapshot snapshot;
  backend_68mt_deadline_last_snapshot(&snapshot);
  result = caml_alloc_tuple(15);
  item = caml_copy_int64((int64_t)snapshot.scope_id);
  Store_field(result, 0, item);
  item = caml_copy_int64((int64_t)snapshot.started_ns);
  Store_field(result, 1, item);
  item = caml_copy_int64((int64_t)snapshot.requested_until_ns);
  Store_field(result, 2, item);
  item = caml_copy_int64((int64_t)snapshot.until_ns);
  Store_field(result, 3, item);
  item = caml_copy_int64((int64_t)snapshot.ended_ns);
  Store_field(result, 4, item);
  item = caml_copy_int64((int64_t)snapshot.expired_at_ns);
  Store_field(result, 5, item);
  item = caml_copy_int64((int64_t)snapshot.raised_scope_id);
  Store_field(result, 6, item);
  item = caml_copy_int64((int64_t)snapshot.raised_at_ns);
  Store_field(result, 7, item);
  item = caml_copy_int64((int64_t)snapshot.raised_scope_started_ns);
  Store_field(result, 8, item);
  item = caml_copy_int64((int64_t)snapshot.raised_scope_requested_until_ns);
  Store_field(result, 9, item);
  item = caml_copy_int64((int64_t)snapshot.raised_scope_until_ns);
  Store_field(result, 10, item);
  Store_field(result, 11, Val_int(snapshot.expired_by_worker));
  Store_field(result, 12, Val_bool(snapshot.expired));
  Store_field(result, 13, Val_bool(snapshot.raised_scope_expired));
  Store_field(result, 14, Val_bool(snapshot.valid));
  CAMLreturn(result);
}
CAMLprim value caml_robdd_deadline_clear_snapshot(value unit) {
  CAMLparam1(unit);
  backend_68mt_deadline_clear_snapshot();
  CAMLreturn(Val_unit);
}
