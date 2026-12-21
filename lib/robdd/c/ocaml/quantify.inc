CAMLprim value caml_robdd_and_exists_bounded(value va, value vb, value vvars, value vwork) {
  CAMLparam4(va, vb, vvars, vwork);
  CAMLlocal2(out, some);
  COUNT_EXTERNAL_CALL();
  check_robdd_deadline();
  intnat work = Long_val(vwork);
  mlsize_t n = Wosize_val(vvars);
  if (Handle(va)->version != ROBDD_C68MT || Handle(vb)->version != ROBDD_C68MT || n > 65536 ||
      work < 1 || (uintnat)work > UINT_MAX)
    caml_invalid_argument("C68MT bounded AndExists");
  for (mlsize_t i = 0; i < n; i++) {
    intnat index = Long_val(Field(vvars, i));
    if (index < 0 || index > 65535 || (i && Long_val(Field(vvars, i - 1)) >= index))
      caml_invalid_argument("C68MT bounded AndExists indices");
  }
  out = empty_handle(ROBDD_C68MT);
  int *indices = n ? malloc(n * sizeof(*indices)) : NULL;
  if (n && !indices)
    raise_robdd_failure();
  for (mlsize_t i = 0; i < n; ++i)
    indices[i] = (int)Long_val(Field(vvars, i));
  const void *a = Handle(va)->node, *b = Handle(vb)->node;
  caml_enter_blocking_section();
  void *result = backend_68mt_bounded_exists(a, b, indices, n, (unsigned)work);
  caml_leave_blocking_section();
  free(indices);
  if (!result) {
    check_robdd_deadline();
    CAMLreturn(Val_none);
  }
  Handle(out)->node = result;
  ++live_handles;
  some = caml_alloc_some(out);
  CAMLreturn(some);
}

CAMLprim value caml_robdd_and_exists_flip(value va, value vb, value vvars, value vmoves) {
  CAMLparam4(va, vb, vvars, vmoves);
  CAMLlocal1(out);
  COUNT_EXTERNAL_CALL();
  check_robdd_deadline();
  mlsize_t n = Wosize_val(vvars), moves = Wosize_val(vmoves);
  if (Handle(va)->version != ROBDD_C68MT || Handle(vb)->version != ROBDD_C68MT || n > 65536 ||
      moves > 65536)
    caml_invalid_argument("C68MT AndExistsFlip operands");
  for (mlsize_t i = 0; i < n; ++i) {
    intnat index = Long_val(Field(vvars, i));
    if (index < 0 || index > 65535 || (i && Long_val(Field(vvars, i - 1)) >= index))
      caml_invalid_argument("C68MT AndExistsFlip indices");
  }
  for (mlsize_t i = 0; i < moves; ++i) {
    intnat index = Long_val(Field(vmoves, i));
    if (index < 0 || index > 65535)
      caml_invalid_argument("C68MT AndExistsFlip moves");
    mlsize_t lo = 0, hi = n;
    while (lo < hi) {
      mlsize_t mid = lo + (hi - lo) / 2;
      if (Long_val(Field(vvars, mid)) < (index ^ 1))
        lo = mid + 1;
      else
        hi = mid;
    }
    if (lo == n || Long_val(Field(vvars, lo)) != (index ^ 1))
      caml_invalid_argument("C68MT AndExistsFlip moves");
  }
  out = empty_handle(ROBDD_C68MT);
  int *indices = n ? malloc(n * sizeof(*indices)) : NULL;
  uint64_t *flip = calloc(1024, sizeof(*flip));
  if ((n && !indices) || !flip) {
    free(indices);
    free(flip);
    raise_robdd_failure();
  }
  for (mlsize_t i = 0; i < n; ++i)
    indices[i] = (int)Long_val(Field(vvars, i));
  for (mlsize_t i = 0; i < moves; ++i) {
    unsigned index = (unsigned)Long_val(Field(vmoves, i));
    flip[index / 64] |= UINT64_C(1) << (index % 64);
  }
  const void *a = Handle(va)->node, *b = Handle(vb)->node;
  caml_enter_blocking_section();
  void *result = backend_68mt_exists_flip(a, b, indices, n, flip);
  caml_leave_blocking_section();
  free(indices);
  free(flip);
  if (!result)
    raise_robdd_failure();
  Handle(out)->node = result;
  ++live_handles;
  CAMLreturn(out);
}

CAMLprim value caml_robdd_and_exists(value vv, value va, value vb, value vvars) {
  CAMLparam4(vv, va, vb, vvars);
  CAMLlocal1(out);
  COUNT_EXTERNAL_CALL();
  check_robdd_deadline();
  int version = Int_val(vv);
  if (version < 0 || version >= ROBDD_BACKEND_COUNT || Handle(va)->version != version ||
      Handle(vb)->version != version || !backends[version]->and_exists)
    caml_invalid_argument("ROBDD : AndExists natif indisponible ou opérandes incompatibles");
  mlsize_t n = Wosize_val(vvars);
  if (n > SIZE_MAX / sizeof(int))
    raise_robdd_failure();
  out = empty_handle(version);
  int *indices = n ? malloc(n * sizeof(*indices)) : NULL;
  if (n && !indices)
    raise_robdd_failure();
  for (mlsize_t i = 0; i < n; ++i) {
    intnat index = Long_val(Field(vvars, i));
    if (index < 0 || index > INT_MAX || (i && indices[i - 1] >= index)) {
      free(indices);
      caml_invalid_argument("ROBDD : indices AndExists invalides");
    }
    indices[i] = (int)index;
  }
  if (version == ROBDD_C68MT) {
    const void *a = Handle(va)->node, *b = Handle(vb)->node;
    void *result;
    caml_enter_blocking_section();
    result = backend_68mt.and_exists(a, b, indices, n);
    caml_leave_blocking_section();
    free(indices);
    Handle(out)->node = result;
    if (!result)
      raise_robdd_failure();
    ++live_handles;
    CAMLreturn(out);
  }
  pthread_mutex_lock(&mutex);
  uint64_t started = profile_start(version, C68_AND_EXISTS);
  Handle(out)->node = backends[version]->and_exists(Handle(va)->node, Handle(vb)->node, indices, n);
  profile_end(C68_AND_EXISTS, started);
  if (Handle(out)->node)
    ++live_handles;
  pthread_mutex_unlock(&mutex);
  free(indices);
  if (!Handle(out)->node)
    raise_robdd_failure();
  CAMLreturn(out);
}

CAMLprim value caml_robdd_polarity_flip(value vv, value va, value vvars) {
  CAMLparam3(vv, va, vvars);
  CAMLlocal1(out);
  COUNT_EXTERNAL_CALL();
  check_robdd_deadline();
  int version = Int_val(vv);
  if (version < 0 || version >= ROBDD_BACKEND_COUNT || Handle(va)->version != version ||
      !backends[version]->polarity_flip)
    caml_invalid_argument("ROBDD : polarity_flip natif indisponible");
  mlsize_t n = Wosize_val(vvars);
  if (n > SIZE_MAX / sizeof(int))
    raise_robdd_failure();
  out = empty_handle(version);
  int *indices = n ? malloc(n * sizeof(*indices)) : NULL;
  if (n && !indices)
    raise_robdd_failure();
  for (mlsize_t i = 0; i < n; ++i) {
    intnat index = Long_val(Field(vvars, i));
    if (index < 0 || index > INT_MAX || (i && indices[i - 1] >= index)) {
      free(indices);
      caml_invalid_argument("ROBDD : indices polarity_flip invalides");
    }
    indices[i] = (int)index;
  }
  if (version == ROBDD_C68MT) {
    const void *a = Handle(va)->node;
    void *result;
    caml_enter_blocking_section();
    result = backend_68mt.polarity_flip(a, indices, n);
    caml_leave_blocking_section();
    free(indices);
    Handle(out)->node = result;
    if (!result)
      raise_robdd_failure();
    ++live_handles;
    CAMLreturn(out);
  }
  pthread_mutex_lock(&mutex);
  Handle(out)->node = backends[version]->polarity_flip(Handle(va)->node, indices, n);
  if (Handle(out)->node)
    ++live_handles;
  pthread_mutex_unlock(&mutex);
  free(indices);
  if (!Handle(out)->node)
    raise_robdd_failure();
  CAMLreturn(out);
}

CAMLprim value caml_robdd_restrict_constants(value va, value vv, value vb) {
  CAMLparam3(va, vv, vb);
  CAMLlocal1(out);
  COUNT_EXTERNAL_CALL();
  check_robdd_deadline();
  mlsize_t n = Wosize_val(vv);
  if (Handle(va)->version != ROBDD_C68MT || n != Wosize_val(vb) || n > 65536)
    caml_invalid_argument("C68MT restrict_constants operands");
  for (mlsize_t i = 0; i < n; ++i) {
    intnat v = Long_val(Field(vv, i)), b = Long_val(Field(vb, i));
    if (v < 0 || v > 65535 || (b != 0 && b != 1) || (i && Long_val(Field(vv, i - 1)) >= v))
      caml_invalid_argument("C68MT restrict_constants bindings");
  }
  out = empty_handle(ROBDD_C68MT);
  int *storage = n ? malloc(2 * n * sizeof(*storage)) : NULL;
  if (n && !storage)
    raise_robdd_failure();
  for (mlsize_t i = 0; i < n; ++i) {
    storage[i] = Int_val(Field(vv, i));
    storage[n + i] = Int_val(Field(vb, i));
  }
  const void *root = Handle(va)->node;
  caml_enter_blocking_section();
  void *result = backend_68mt_restrict(root, storage, n ? storage + n : NULL, n);
  caml_leave_blocking_section();
  free(storage);
  if (!result)
    raise_robdd_failure();
  Handle(out)->node = result;
  ++live_handles;
  CAMLreturn(out);
}

CAMLprim value caml_robdd_and_exists_many(value vr, value vs, value vv) {
  CAMLparam3(vr, vs, vv);
  CAMLlocal2(out, handle);
  COUNT_EXTERNAL_CALL();
  check_robdd_deadline();
  mlsize_t count = Wosize_val(vs), n = Wosize_val(vv);
  if (Handle(vr)->version != ROBDD_C68MT)
    caml_invalid_argument("C68MT AndExistsMany root");
  for (mlsize_t i = 0; i < count; ++i)
    if (Handle(Field(vs, i))->version != ROBDD_C68MT)
      caml_invalid_argument("C68MT AndExistsMany source");
  for (mlsize_t i = 0; i < n; ++i) {
    intnat v = Long_val(Field(vv, i));
    if (v < 0 || v > INT_MAX || (i && Long_val(Field(vv, i - 1)) >= v))
      caml_invalid_argument("C68MT AndExistsMany indices");
  }
  if (count > SIZE_MAX / (2 * sizeof(void *)) || n > SIZE_MAX / sizeof(int))
    raise_robdd_failure();
  out = caml_alloc(count, 0);
  for (mlsize_t i = 0; i < count; ++i)
    Store_field(out, i, Val_unit);
  for (mlsize_t i = 0; i < count; ++i) {
    handle = empty_handle(ROBDD_C68MT);
    Store_field(out, i, handle);
  }
  if (!count)
    CAMLreturn(out);
  const void **sources = malloc(count * sizeof(*sources));
  void **results = malloc(count * sizeof(*results));
  int *vars = n ? malloc(n * sizeof(*vars)) : NULL;
  if (!sources || !results || (n && !vars)) {
    free(sources);
    free(results);
    free(vars);
    raise_robdd_failure();
  }
  for (mlsize_t i = 0; i < count; ++i)
    sources[i] = Handle(Field(vs, i))->node;
  for (mlsize_t i = 0; i < n; ++i)
    vars[i] = Int_val(Field(vv, i));
  const void *root = Handle(vr)->node;
  caml_enter_blocking_section();
  int success = backend_68mt_exists_many(root, sources, count, vars, n, results);
  caml_leave_blocking_section();
  free(vars);
  free(sources);
  if (!success) {
    free(results);
    raise_robdd_failure();
  }
  for (mlsize_t i = 0; i < count; ++i) {
    Handle(Field(out, i))->node = results[i];
    ++live_handles;
  }
  free(results);
  CAMLreturn(out);
}
