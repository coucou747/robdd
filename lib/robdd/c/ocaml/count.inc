CAMLprim value caml_robdd_count(value vvars, value vv) {
  CAMLparam2(vvars, vv);
  COUNT_EXTERNAL_CALL();
  check_robdd_deadline();
  mlsize_t n = Wosize_val(vvars), i;
  int *vars = NULL;
  uintptr_t result = 0;
  enum robdd_count_status status;
  if (n > SIZE_MAX / sizeof(*vars))
    raise_robdd_failure();
  if (n) {
    vars = malloc(n * sizeof(*vars));
    if (!vars)
      raise_robdd_failure();
  }
  for (i = 0; i < n; ++i) {
    intnat index = Long_val(Field(vvars, i));
    if (index < 0 || index > INT_MAX || (i && vars[i - 1] <= index)) {
      free(vars);
      caml_invalid_argument("count : indices invalides ou non ordonnés");
    }
    vars[i] = (int)index;
  }
  if (Handle(vv)->version == ROBDD_C68MT) {
    const void *root = Handle(vv)->node;
    caml_enter_blocking_section();
    status = backend_68mt.count(root, vars, n, &result);
    caml_leave_blocking_section();
    free(vars);
    if (status == COUNT_MISSING_VARIABLE)
      caml_invalid_argument("count : variable manquante");
    if (status == COUNT_OUT_OF_MEMORY)
      raise_robdd_failure();
    CAMLreturn(Val_long((intnat)(result & (UINTPTR_MAX >> 1))));
  }
  /* Le verrou protège également les compteurs de références pendant le
     parcours ; aucune allocation OCaml ni exception sous ce verrou. */
  pthread_mutex_lock(&mutex);
  uint64_t started = profile_start(Handle(vv)->version, C68_COUNT);
  const struct robdd_backend *backend = Handle(vv)->backend;
  status = backend->count ? backend->count(Handle(vv)->node, vars, n, &result)
                          : robdd_count(backend, Handle(vv)->node, vars, n, &result);
  profile_end(C68_COUNT, started);
  pthread_mutex_unlock(&mutex);
  free(vars);
  if (status == COUNT_MISSING_VARIABLE)
    caml_invalid_argument("count : variable manquante");
  if (status == COUNT_OUT_OF_MEMORY)
    raise_robdd_failure();
  CAMLreturn(Val_long((intnat)(result & (UINTPTR_MAX >> 1))));
}

CAMLprim value caml_robdd_count_exact(value vvars, value vv) {
  CAMLparam2(vvars, vv);
  CAMLlocal2(out, decimal);
  COUNT_EXTERNAL_CALL();
  check_robdd_deadline();
  if (Handle(vv)->version != ROBDD_C68MT)
    caml_invalid_argument("count_exact: C68MT required");
  mlsize_t n = Wosize_val(vvars);
  int vars[256];
  char buffer[79];
  uintptr_t nodes = 0;
  if (n > 256)
    caml_invalid_argument("count_exact: native domain exceeds 256");
  for (mlsize_t i = 0; i < n; i++) {
    intnat v = Long_val(Field(vvars, i));
    if (v < 0 || v > 255 || (i && vars[i - 1] <= v))
      caml_invalid_argument("count_exact: invalid indices");
    vars[i] = (int)v;
  }
  const void *root = Handle(vv)->node;
  caml_enter_blocking_section();
  enum robdd_count_status status = backend_68mt_count_exact(root, vars, n, buffer, &nodes);
  caml_leave_blocking_section();
  if (status == COUNT_MISSING_VARIABLE)
    caml_invalid_argument("count_exact: missing variable");
  if (status != COUNT_OK || nodes > (UINTPTR_MAX >> 1))
    raise_robdd_failure();
  decimal = caml_copy_string(buffer);
  out = caml_alloc_tuple(2);
  Store_field(out, 0, decimal);
  Store_field(out, 1, Val_long((intnat)nodes));
  CAMLreturn(out);
}

CAMLprim value caml_robdd_node_id(value vv) {
  CAMLparam1(vv);
  COUNT_EXTERNAL_CALL();
  check_robdd_deadline();
  struct handle *h = Handle(vv);
  pthread_mutex_lock(&mutex);
  struct robdd_key key = h->backend->key(h->node);
  pthread_mutex_unlock(&mutex);
  CAMLreturn(caml_copy_nativeint(key.kind ? (intnat)key.pointer : 0));
}
CAMLprim value caml_robdd_count_nodes(value vv) {
  CAMLparam1(vv);
  COUNT_EXTERNAL_CALL();
  check_robdd_deadline();
  if (Handle(vv)->version != ROBDD_C68MT)
    caml_invalid_argument("count_nodes : backend C68MT attendu");
  const void *root = Handle(vv)->node;
  uintptr_t result = 0;
  caml_enter_blocking_section();
  enum robdd_count_status status = backend_68mt_count_nodes(root, &result);
  caml_leave_blocking_section();
  if (status != COUNT_OK || result > (UINTPTR_MAX >> 1))
    raise_robdd_failure();
  CAMLreturn(Val_long((intnat)result));
}
