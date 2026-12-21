CAMLprim value caml_robdd_live_handles(value unit) {
  CAMLparam1(unit);
  long count;
  pthread_mutex_lock(&mutex);
  count = live_handles;
  pthread_mutex_unlock(&mutex);
  CAMLreturn(Val_long(count));
}

/* Les allocations OCaml précèdent le verrou : aucun GC OCaml ne peut
   interrompre l'opérateur C ni finaliser ses arguments pendant son exécution. */
CAMLprim value caml_robdd_not(value va) {
  CAMLparam1(va);
  CAMLlocal1(out);
  COUNT_EXTERNAL_CALL();
  check_robdd_deadline();
  int version = Handle(va)->version;
  out = empty_handle(version);
  pthread_mutex_lock(&mutex);
  uint64_t started = profile_start(version, C68_NOT);
  Handle(out)->node = backends[version]->negate(Handle(va)->node);
  profile_end(C68_NOT, started);
  if (Handle(out)->node)
    ++live_handles;
  pthread_mutex_unlock(&mutex);
  if (!Handle(out)->node)
    raise_robdd_failure();
  CAMLreturn(out);
}

CAMLprim value caml_robdd_boolean(value vop, value va, value vb) {
  CAMLparam3(vop, va, vb);
  CAMLlocal1(out);
  COUNT_EXTERNAL_CALL();
  check_robdd_deadline();
  int version = Handle(va)->version, op = Int_val(vop);
  if (Handle(vb)->version != version || (op != 0 && op != 1))
    caml_invalid_argument("ROBDD C : opérandes incompatibles");
  out = empty_handle(version);
  if (version == ROBDD_C68MT) {
    const void *a = Handle(va)->node, *b = Handle(vb)->node;
    void *result;
    caml_enter_blocking_section();
    result = op == 0 ? backend_68mt.conjunction(a, b) : backend_68mt.disjunction(a, b);
    caml_leave_blocking_section();
    Handle(out)->node = result;
    if (!result)
      raise_robdd_failure();
    ++live_handles;
    CAMLreturn(out);
  }
  pthread_mutex_lock(&mutex);
  uint64_t started = profile_start(version, op == 0 ? C68_AND : C68_OR);
  Handle(out)->node = op == 0 ? backends[version]->conjunction(Handle(va)->node, Handle(vb)->node)
                              : backends[version]->disjunction(Handle(va)->node, Handle(vb)->node);
  profile_end(op == 0 ? C68_AND : C68_OR, started);
  if (Handle(out)->node)
    ++live_handles;
  pthread_mutex_unlock(&mutex);
  if (!Handle(out)->node)
    raise_robdd_failure();
  CAMLreturn(out);
}

CAMLprim value caml_robdd_multi_and(value vv, value varray) {
  CAMLparam2(vv, varray);
  CAMLlocal1(out);
  COUNT_EXTERNAL_CALL();
  check_robdd_deadline();
  int version = Int_val(vv);
  mlsize_t n = Wosize_val(varray), i;
  const void **values;
  if (version < 0 || version >= ROBDD_BACKEND_COUNT || n == 0 || n > SIZE_MAX / sizeof(*values))
    caml_invalid_argument("ROBDD C : conjonction multiple invalide");
  values = malloc(n * sizeof(*values));
  if (!values)
    raise_robdd_failure();
  for (i = 0; i < n; ++i) {
    struct handle *h = Handle(Field(varray, i));
    if (h->version != version) {
      free(values);
      caml_invalid_argument("ROBDD C : versions incompatibles dans conj");
    }
    values[i] = h->node;
  }
  out = empty_handle(version);
  if (version == ROBDD_C68MT) {
    void *result;
    caml_enter_blocking_section();
    result = backend_68mt.multi_conjunction(values, n);
    caml_leave_blocking_section();
    free(values);
    Handle(out)->node = result;
    if (!result)
      raise_robdd_failure();
    ++live_handles;
    CAMLreturn(out);
  }
  pthread_mutex_lock(&mutex);
  uint64_t started = profile_start(version, C68_MULTI_AND);
  Handle(out)->node = backends[version]->multi_conjunction(values, n);
  profile_end(C68_MULTI_AND, started);
  if (Handle(out)->node)
    ++live_handles;
  pthread_mutex_unlock(&mutex);
  free(values);
  if (!Handle(out)->node)
    raise_robdd_failure();
  CAMLreturn(out);
}

CAMLprim value caml_robdd_intersects(value va, value vb) {
  CAMLparam2(va, vb);
  COUNT_EXTERNAL_CALL();
  check_robdd_deadline();
  if (Handle(va)->version != ROBDD_C68MT || Handle(vb)->version != ROBDD_C68MT)
    caml_invalid_argument("C68MT intersects operands");
  const void *a = Handle(va)->node, *b = Handle(vb)->node;
  int result = 0, status;
  caml_enter_blocking_section();
  status = backend_68mt_intersects(a, b, &result);
  caml_leave_blocking_section();
  if (!status)
    raise_robdd_failure();
  CAMLreturn(Val_bool(result));
}
