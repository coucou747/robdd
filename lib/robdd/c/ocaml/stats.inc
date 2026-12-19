CAMLprim value caml_robdd_node_calls(value unit) {
  CAMLparam1(unit);
  long count;
  pthread_mutex_lock(&mutex);
  count = node_calls;
  pthread_mutex_unlock(&mutex);
  CAMLreturn(Val_long(count));
}

CAMLprim value caml_robdd_external_calls(value unit) {
  CAMLparam1(unit);
  uint64_t count = atomic_load_explicit(&external_calls, memory_order_relaxed);
  CAMLreturn(Val_long((intnat)(count & (UINTPTR_MAX >> 1))));
}

CAMLprim value caml_robdd_c68_profile_reset(value unit) {
  CAMLparam1(unit);
  int i;
  pthread_mutex_lock(&mutex);
  for (i = 0; i < C68_PROFILE_OPERATIONS; ++i)
    c68_profile[i] = (struct c68_profile_stat){0, 0};
  backend_68_cache_profile_reset();
  pthread_mutex_unlock(&mutex);
  CAMLreturn(Val_unit);
}

CAMLprim value caml_robdd_c68_profile_snapshot(value unit) {
  CAMLparam1(unit);
  CAMLlocal2(out, item);
  uint64_t snapshot[C68_PROFILE_OPERATIONS * 2];
  uint64_t cache_snapshot[16];
  int i;
  pthread_mutex_lock(&mutex);
  for (i = 0; i < C68_PROFILE_OPERATIONS; ++i) {
    snapshot[2 * i] = c68_profile[i].calls;
    snapshot[2 * i + 1] = c68_profile[i].nanoseconds;
  }
  backend_68_cache_profile_snapshot(cache_snapshot);
  pthread_mutex_unlock(&mutex);
  snapshot[2 * C68_AND_CREATE_CACHES] = cache_snapshot[0];
  snapshot[2 * C68_AND_CREATE_CACHES + 1] = cache_snapshot[1];
  snapshot[2 * C68_AND_REMOVE_CACHES] = cache_snapshot[2];
  snapshot[2 * C68_AND_REMOVE_CACHES + 1] = cache_snapshot[3];
  snapshot[2 * C68_AND_CREATE_CACHES_IN_REMOVE] = cache_snapshot[4];
  snapshot[2 * C68_AND_CREATE_CACHES_IN_REMOVE + 1] = cache_snapshot[5];
  snapshot[2 * C68_AND_REMOVE_CACHES_IN_REMOVE] = cache_snapshot[6];
  snapshot[2 * C68_AND_REMOVE_CACHES_IN_REMOVE + 1] = cache_snapshot[7];
  snapshot[2 * C68_AND_INTERNAL_INCLUSIVE] = cache_snapshot[8];
  snapshot[2 * C68_AND_INTERNAL_INCLUSIVE + 1] = cache_snapshot[9];
  snapshot[2 * C68_AND_INTERNAL_EXCLUSIVE] = cache_snapshot[8];
  snapshot[2 * C68_AND_INTERNAL_EXCLUSIVE + 1] = cache_snapshot[10];
  snapshot[2 * C68_FIND_CACHE_AND] = cache_snapshot[11];
  snapshot[2 * C68_FIND_CACHE_AND + 1] = cache_snapshot[12];
  snapshot[2 * C68_FIND_CACHE_AND_PROBES] = cache_snapshot[13];
  snapshot[2 * C68_FIND_CACHE_AND_PROBES + 1] = 0;
  snapshot[2 * C68_FIND_CACHE_AND_MAX_PROBES] = cache_snapshot[14];
  snapshot[2 * C68_FIND_CACHE_AND_MAX_PROBES + 1] = 0;
  snapshot[2 * C68_FIND_CACHE_AND_MISSES] = cache_snapshot[15];
  snapshot[2 * C68_FIND_CACHE_AND_MISSES + 1] = 0;
  out = caml_alloc(C68_PROFILE_OPERATIONS * 2, 0);
  for (i = 0; i < C68_PROFILE_OPERATIONS * 2; ++i) {
    item = caml_copy_int64((int64_t)snapshot[i]);
    Store_field(out, i, item);
  }
  CAMLreturn(out);
}

CAMLprim value caml_robdd_c68_cache_clear(value noalloc) {
  CAMLparam1(noalloc);
  pthread_mutex_lock(&mutex);
  if (Bool_val(noalloc))
    backend_68_noalloc_cache_clear();
  else
    backend_68_cache_clear();
  pthread_mutex_unlock(&mutex);
  CAMLreturn(Val_unit);
}
CAMLprim value caml_robdd_c68_cache_stats(value noalloc) {
  CAMLparam1(noalloc);
  CAMLlocal2(out, item);
  uint64_t snapshot[8];
  pthread_mutex_lock(&mutex);
  if (Bool_val(noalloc))
    backend_68_noalloc_cache_stats(snapshot);
  else
    backend_68_cache_stats(snapshot);
  pthread_mutex_unlock(&mutex);
  out = caml_alloc(8, 0);
  for (int i = 0; i < 8; ++i) {
    item = caml_copy_int64((int64_t)snapshot[i]);
    Store_field(out, i, item);
  }
  CAMLreturn(out);
}
