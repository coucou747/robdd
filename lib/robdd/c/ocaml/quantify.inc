CAMLprim value caml_robdd_and_exists_bounded(value va, value vb, value vvars, value vwork) {
  CAMLparam4(va, vb, vvars, vwork);
  CAMLlocal2(out, some);
  COUNT_EXTERNAL_CALL();
  intnat work = Long_val(vwork);
  mlsize_t n = Wosize_val(vvars);
  if (Handle(va)->version != ROBDD_C68MT || Handle(vb)->version != ROBDD_C68MT || n > 256 ||
      work < 1 || (uintnat)work > UINT_MAX)
    caml_invalid_argument("C68MT bounded AndExists");
  int indices[256];
  for (mlsize_t i = 0; i < n; i++) {
    intnat index = Long_val(Field(vvars, i));
    if (index < 0 || index > 255 || (i && indices[i - 1] >= index))
      caml_invalid_argument("C68MT bounded AndExists indices");
    indices[i] = (int)index;
  }
  out = empty_handle(ROBDD_C68MT);
  const void *a = Handle(va)->node, *b = Handle(vb)->node;
  caml_enter_blocking_section();
  void *result = backend_68mt_bounded_exists(a, b, indices, n, (unsigned)work);
  caml_leave_blocking_section();
  if (!result)
    CAMLreturn(Val_none);
  Handle(out)->node = result;
  ++live_handles;
  some = caml_alloc_some(out);
  CAMLreturn(some);
}

CAMLprim value caml_robdd_and_exists_flip(value va, value vb, value vvars, value vmoves) {
  CAMLparam4(va, vb, vvars, vmoves);
  CAMLlocal1(out);
  COUNT_EXTERNAL_CALL();
  mlsize_t n = Wosize_val(vvars), moves = Wosize_val(vmoves);
  if (Handle(va)->version != ROBDD_C68MT || Handle(vb)->version != ROBDD_C68MT || n > 256 ||
      moves > 256)
    caml_invalid_argument("C68MT AndExistsFlip operands");
  int indices[256];
  unsigned char quantified[256] = {0};
  uint64_t flip[4] = {0};
  for (mlsize_t i = 0; i < n; i++) {
    intnat index = Long_val(Field(vvars, i));
    if (index < 0 || index > 255 || (i && indices[i - 1] >= index))
      caml_invalid_argument("C68MT AndExistsFlip indices");
    indices[i] = (int)index;
    quantified[index] = 1;
  }
  for (mlsize_t i = 0; i < moves; i++) {
    intnat index = Long_val(Field(vmoves, i));
    if (index < 0 || index > 255 || !quantified[index ^ 1])
      caml_invalid_argument("C68MT AndExistsFlip moves");
    flip[index / 64] |= UINT64_C(1) << (index % 64);
  }
  out = empty_handle(ROBDD_C68MT);
  const void *a = Handle(va)->node, *b = Handle(vb)->node;
  caml_enter_blocking_section();
  void *result = backend_68mt_exists_flip(a, b, indices, n, flip);
  caml_leave_blocking_section();
  if (!result)
    caml_raise_out_of_memory();
  Handle(out)->node = result;
  ++live_handles;
  CAMLreturn(out);
}

CAMLprim value caml_robdd_and_exists(value vv, value va, value vb, value vvars) {
  CAMLparam4(vv, va, vb, vvars);
  CAMLlocal1(out);
  COUNT_EXTERNAL_CALL();
  int version = Int_val(vv);
  if (version < 0 || version >= ROBDD_BACKEND_COUNT || Handle(va)->version != version ||
      Handle(vb)->version != version || !backends[version]->and_exists)
    caml_invalid_argument("ROBDD : AndExists natif indisponible ou opérandes incompatibles");
  mlsize_t n = Wosize_val(vvars);
  if (n > SIZE_MAX / sizeof(int))
    caml_raise_out_of_memory();
  out = empty_handle(version);
  int *indices = n ? malloc(n * sizeof(*indices)) : NULL;
  if (n && !indices)
    caml_raise_out_of_memory();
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
      caml_raise_out_of_memory();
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
    caml_raise_out_of_memory();
  CAMLreturn(out);
}

CAMLprim value caml_robdd_polarity_flip(value vv, value va, value vvars) {
  CAMLparam3(vv, va, vvars);
  CAMLlocal1(out);
  COUNT_EXTERNAL_CALL();
  int version = Int_val(vv);
  if (version < 0 || version >= ROBDD_BACKEND_COUNT || Handle(va)->version != version ||
      !backends[version]->polarity_flip)
    caml_invalid_argument("ROBDD : polarity_flip natif indisponible");
  mlsize_t n = Wosize_val(vvars);
  if (n > SIZE_MAX / sizeof(int))
    caml_raise_out_of_memory();
  out = empty_handle(version);
  int *indices = n ? malloc(n * sizeof(*indices)) : NULL;
  if (n && !indices)
    caml_raise_out_of_memory();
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
      caml_raise_out_of_memory();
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
    caml_raise_out_of_memory();
  CAMLreturn(out);
}
