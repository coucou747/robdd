CAMLprim value caml_robdd_constant(value vv, value vb) {
  CAMLparam2(vv, vb);
  CAMLlocal1(out);
  COUNT_EXTERNAL_CALL();
  check_robdd_deadline();
  int version = Int_val(vv);
  if (version < 0 || version >= ROBDD_BACKEND_COUNT)
    caml_invalid_argument("ROBDD C : version inconnue");
  out = empty_handle(version);
  pthread_mutex_lock(&mutex);
  int configured = version == ROBDD_C68           ? backend_68_cache_config()
                   : version == ROBDD_C68_NOALLOC ? backend_68_noalloc_cache_config()
                                                  : 1;
  if (configured != 1) {
    pthread_mutex_unlock(&mutex);
    caml_invalid_argument("ROBDD_C68_MEMORY_LIMIT : taille positive hors capacité ou mal formée");
  }
  uint64_t started = profile_start(version, C68_CONSTANT);
  Handle(out)->node = backends[version]->constant(Bool_val(vb));
  profile_end(C68_CONSTANT, started);
  if (Handle(out)->node)
    ++live_handles;
  pthread_mutex_unlock(&mutex);
  if (!Handle(out)->node)
    raise_robdd_failure();
  CAMLreturn(out);
}
CAMLprim value caml_robdd_node(value vv, value vi, value vt, value vf) {
  CAMLparam4(vv, vi, vt, vf);
  CAMLlocal1(out);
  COUNT_EXTERNAL_CALL();
  check_robdd_deadline();
  int version = Int_val(vv);
  intnat index = Long_val(vi);
  if (version < 0 || version >= ROBDD_BACKEND_COUNT || index < 0 || index > INT_MAX ||
      Handle(vt)->version != version || Handle(vf)->version != version)
    caml_invalid_argument("ROBDD C : nœud invalide");
  if (index > max_variable(version))
    caml_invalid_argument("ROBDD C : indice hors capacité du backend");
  out = empty_handle(version);
  pthread_mutex_lock(&mutex);
  uint64_t started = profile_start(version, C68_NODE);
  ++node_calls;
  Handle(out)->node = backends[version]->node((int)index, Handle(vt)->node, Handle(vf)->node);
  profile_end(C68_NODE, started);
  if (Handle(out)->node)
    ++live_handles;
  pthread_mutex_unlock(&mutex);
  if (!Handle(out)->node)
    raise_robdd_failure();
  CAMLreturn(out);
}
CAMLprim value caml_robdd_equal(value va, value vb) {
  CAMLparam2(va, vb);
  COUNT_EXTERNAL_CALL();
  check_robdd_deadline();
  struct handle *a = Handle(va), *b = Handle(vb);
  int result;
  if (a->version != b->version)
    CAMLreturn(Val_false);
  pthread_mutex_lock(&mutex);
  result = a->backend->equal(a->node, b->node);
  pthread_mutex_unlock(&mutex);
  CAMLreturn(Val_bool(result));
}

CAMLprim value caml_robdd_top(value vv) {
  CAMLparam1(vv);
  COUNT_EXTERNAL_CALL();
  check_robdd_deadline();
  int result, version = Handle(vv)->version;
  pthread_mutex_lock(&mutex);
  uint64_t started = profile_start(version, C68_TOP);
  result = Handle(vv)->backend->top(Handle(vv)->node);
  profile_end(C68_TOP, started);
  pthread_mutex_unlock(&mutex);
  CAMLreturn(Val_int(result));
}
CAMLprim value caml_robdd_truth(value vv) {
  CAMLparam1(vv);
  COUNT_EXTERNAL_CALL();
  check_robdd_deadline();
  int version = Handle(vv)->version;
  struct robdd_key k;
  pthread_mutex_lock(&mutex);
  uint64_t started = profile_start(version, C68_TRUTH);
  k = Handle(vv)->backend->key(Handle(vv)->node);
  profile_end(C68_COUNT, started);
  pthread_mutex_unlock(&mutex);
  CAMLreturn(Val_bool(k.bits != 0));
}
CAMLprim value caml_robdd_children(value vv) {
  CAMLparam1(vv);
  CAMLlocal3(out, yes, no);
  COUNT_EXTERNAL_CALL();
  check_robdd_deadline();
  struct handle *h = Handle(vv);
  int ok, version = h->version;
  yes = empty_handle(version);
  no = empty_handle(version);
  out = caml_alloc_tuple(2);
  h = Handle(vv);
  pthread_mutex_lock(&mutex);
  uint64_t started = profile_start(version, C68_CHILDREN);
  ok = h->backend->children(h->node, &Handle(yes)->node, &Handle(no)->node);
  profile_end(C68_CHILDREN, started);
  if (Handle(yes)->node)
    ++live_handles;
  if (Handle(no)->node)
    ++live_handles;
  pthread_mutex_unlock(&mutex);
  if (!ok)
    raise_robdd_failure();
  Store_field(out, 0, yes);
  Store_field(out, 1, no);
  CAMLreturn(out);
}
