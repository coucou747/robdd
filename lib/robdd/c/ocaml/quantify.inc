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

static value exists_flip(value va, value vb, value vvars, value vmoves, value vwork) {
  CAMLparam5(va, vb, vvars, vmoves, vwork);
  CAMLlocal2(out, some);
  intnat work = Long_val(vwork);
  if (work < 0 || (uintnat)work > UINT_MAX)
    caml_invalid_argument("C68MT AndExistsFlip work");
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
  void *result = backend_68mt_bounded_exists_flip(a, b, indices, n, flip, (unsigned)work);
  caml_leave_blocking_section();
  free(indices);
  free(flip);
  if (!result) {
    check_robdd_deadline();
    if (work) CAMLreturn(Val_none);
    raise_robdd_failure();
  }
  Handle(out)->node = result;
  ++live_handles;
  if (work) {
    some = caml_alloc_some(out);
    CAMLreturn(some);
  }
  CAMLreturn(out);
}

CAMLprim value caml_robdd_and_exists_flip(value va, value vb, value vvars, value vmoves) {
  return exists_flip(va, vb, vvars, vmoves, Val_int(0));
}
CAMLprim value caml_robdd_and_exists_flip_bounded(value va, value vb, value vvars, value vmoves, value work) {
  if (Long_val(work) <= 0) return Val_none;
  return exists_flip(va, vb, vvars, vmoves, work);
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

static value exists_many(value vr, value vs, value vv, value vw) {
  CAMLparam4(vr, vs, vv, vw);
  CAMLlocal3(out, handle, prefix);
  intnat work = Long_val(vw);
  if (work < 0 || (uintnat)work > UINT_MAX)
    caml_invalid_argument("C68MT AndExistsMany work");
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
  size_t completed = work ? backend_68mt_exists_many_bounded(root, sources, count, vars, n, results, (unsigned)work)
                          : backend_68mt_exists_many(root, sources, count, vars, n, results) ? count : 0;
  caml_leave_blocking_section();
  free(vars);
  free(sources);
  if (!work && completed != count) {
    free(results);
    raise_robdd_failure();
  }
  for (mlsize_t i = 0; i < completed; ++i) {
    Handle(Field(out, i))->node = results[i];
    ++live_handles;
  }
  free(results);
  if (completed == count) CAMLreturn(out);
  prefix = caml_alloc(completed, 0);
  for (mlsize_t i = 0; i < completed; ++i)
    Store_field(prefix, i, Field(out, i));
  CAMLreturn(prefix);
}

CAMLprim value caml_robdd_and_exists_many(value vr, value vs, value vv) {
  return exists_many(vr, vs, vv, Val_int(0));
}
CAMLprim value caml_robdd_and_exists_many_bounded(value vr, value vs, value vv, value work) {
  if (Long_val(work) <= 0) return Atom(0);
  return exists_many(vr, vs, vv, work);
}

/* Sorted native variable vectors are validated before releasing the runtime. */
static int valid_project_indices(value indices) {
  mlsize_t count = Wosize_val(indices);
  if (count > 65536)
    return 0;
  for (mlsize_t i = 0; i < count; ++i) {
    intnat var = Long_val(Field(indices, i));
    if (var < 0 || var > 65535 ||
        (i && Long_val(Field(indices, i - 1)) >= var))
      return 0;
  }
  return 1;
}
CAMLprim value caml_robdd_project_assign(value va, value vb, value vc, value vk, value vv) {
  CAMLparam5(va, vb, vc, vk, vv);
  CAMLlocal2(out, some);
  COUNT_EXTERNAL_CALL();
  check_robdd_deadline();
  if (Handle(va)->version != ROBDD_C68MT || Handle(vb)->version != ROBDD_C68MT ||
      Handle(vc)->version != ROBDD_C68MT || Handle(vk)->version != ROBDD_C68MT ||
      !valid_project_indices(vv))
    caml_invalid_argument("C68MT AndExistsAssign operands");
  out = empty_handle(ROBDD_C68MT);
  mlsize_t n = Wosize_val(vv);
  int *vars = n ? malloc(n * sizeof(*vars)) : NULL;
  if (n && !vars)
    raise_robdd_failure();
  for (mlsize_t i = 0; i < n; ++i)
    vars[i] = Int_val(Field(vv, i));
  const void *a = Handle(va)->node, *b = Handle(vb)->node;
  const void *cube = Handle(vc)->node, *known = Handle(vk)->node;
  int unsupported;
  caml_enter_blocking_section();
  void *result = backend_68mt_project_assign(a, b, cube, known, vars, n, &unsupported);
  caml_leave_blocking_section();
  free(vars);
  if (!result) {
    check_robdd_deadline();
    if (unsupported)
      CAMLreturn(Val_none);
    raise_robdd_failure();
  }
  Handle(out)->node = result;
  ++live_handles;
  some = caml_alloc_some(out);
  CAMLreturn(some);
}

/* None: the fused traversal cannot preserve order.
   Some None: the work budget was exhausted.
   Some (Some result): a complete native result. */
CAMLprim value caml_robdd_project_rename(value va, value vb, value vv, value vm, value vw) {
  CAMLparam5(va, vb, vv, vm, vw);
  CAMLlocal3(out, some, nested);
  COUNT_EXTERNAL_CALL();
  check_robdd_deadline();
  intnat work = Long_val(vw);
  value vf = Field(vm, 0), vt = Field(vm, 1);
  mlsize_t n = Wosize_val(vv), moves = Wosize_val(vf);
  if (Handle(va)->version != ROBDD_C68MT || Handle(vb)->version != ROBDD_C68MT ||
      work < 0 || (uintnat)work > UINT_MAX || !valid_project_indices(vv) ||
      !valid_project_indices(vf) || Wosize_val(vt) != moves)
    caml_invalid_argument("C68MT fused projection/rename operands");
  for (mlsize_t i = 0; i < moves; ++i) {
    intnat target = Long_val(Field(vt, i));
    if (target < 0 || target > 65535)
      caml_invalid_argument("C68MT fused projection/rename target");
  }
  out = empty_handle(ROBDD_C68MT);
  vf = Field(vm, 0);
  vt = Field(vm, 1);
  int *storage = n + moves ? malloc((n + 2 * moves) * sizeof(*storage)) : NULL;
  if (n + moves && !storage)
    raise_robdd_failure();
  int *from = storage ? storage + n : NULL;
  int *to = from ? from + moves : NULL;
  for (mlsize_t i = 0; i < n; ++i)
    storage[i] = Int_val(Field(vv, i));
  for (mlsize_t i = 0; i < moves; ++i) {
    from[i] = Int_val(Field(vf, i));
    to[i] = Int_val(Field(vt, i));
  }
  const void *a = Handle(va)->node, *b = Handle(vb)->node;
  int unsupported;
  caml_enter_blocking_section();
  void *result = backend_68mt_project_rename(a, b, storage, n, from, to, moves,
                                             (unsigned)work, &unsupported);
  caml_leave_blocking_section();
  free(storage);
  if (!result) {
    check_robdd_deadline();
    if (unsupported)
      CAMLreturn(Val_none);
    if (!work)
      raise_robdd_failure();
    some = caml_alloc_some(Val_none);
    CAMLreturn(some);
  }
  Handle(out)->node = result;
  ++live_handles;
  some = caml_alloc_some(out);
  nested = caml_alloc_some(some);
  CAMLreturn(nested);
}
