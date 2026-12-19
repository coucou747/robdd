CAMLprim value caml_robdd_remove_variables(value vv, value va, value vvars) {
  CAMLparam3(vv, va, vvars);
  CAMLlocal1(out);
  int version = Int_val(vv);
  mlsize_t n = Wosize_val(vvars), i;
  int *indices = NULL;
  COUNT_EXTERNAL_CALL();
  if (version < 0 || version >= ROBDD_BACKEND_COUNT || Handle(va)->version != version ||
      !backends[version]->remove_variables)
    caml_invalid_argument("ROBDD : suppression native non disponible");
  if (n > SIZE_MAX / sizeof(*indices))
    caml_raise_out_of_memory();
  if (n) {
    indices = malloc(n * sizeof(*indices));
    if (!indices)
      caml_raise_out_of_memory();
  }
  for (i = 0; i < n; ++i) {
    intnat index = Long_val(Field(vvars, i));
    if (index < 0 || index > INT_MAX || (is_c68_version(version) && index > UINT8_MAX) ||
        (i && indices[i - 1] >= index)) {
      free(indices);
      caml_invalid_argument("ROBDD : indices de suppression invalides");
    }
    indices[i] = (int)index;
  }
  out = empty_handle(version);
  if (version == ROBDD_C68MT) {
    const void *root = Handle(va)->node;
    void *result;
    caml_enter_blocking_section();
    result = backend_68mt.remove_variables(root, indices, n);
    caml_leave_blocking_section();
    free(indices);
    Handle(out)->node = result;
    if (!result)
      caml_raise_out_of_memory();
    ++live_handles;
    CAMLreturn(out);
  }
  pthread_mutex_lock(&mutex);
  uint64_t started = profile_start(version, C68_REMOVE);
  Handle(out)->node = backends[version]->remove_variables(Handle(va)->node, indices, n);
  profile_end(C68_REMOVE, started);
  if (Handle(out)->node)
    ++live_handles;
  pthread_mutex_unlock(&mutex);
  free(indices);
  if (!Handle(out)->node)
    caml_raise_out_of_memory();
  CAMLreturn(out);
}

static void free_rename_support(int version, int *support) {
  if (!support)
    return;
  if (backends[version]->free_support)
    backends[version]->free_support(support);
  else
    free(support);
}

CAMLprim value caml_robdd_rename_variables(value vv, value va, value vfrom, value vto) {
  CAMLparam4(vv, va, vfrom, vto);
  CAMLlocal3(out, support_array, result);
  int version = Int_val(vv), status;
  mlsize_t n = Wosize_val(vfrom), i;
  int *from = NULL, *to = NULL, *support = NULL;
  size_t support_count = 0;
  void *node = NULL;
  COUNT_EXTERNAL_CALL();
  if (version < 0 || version >= ROBDD_BACKEND_COUNT || Handle(va)->version != version ||
      !backends[version]->rename_variables || Wosize_val(vto) != n)
    caml_invalid_argument("ROBDD : renommage natif non disponible");
  if (n > SIZE_MAX / sizeof(*from))
    caml_raise_out_of_memory();
  if (n) {
    from = malloc(n * sizeof(*from));
    to = malloc(n * sizeof(*to));
    if (!from || !to) {
      free(from);
      free(to);
      caml_raise_out_of_memory();
    }
  }
  for (i = 0; i < n; ++i) {
    intnat old_index = Long_val(Field(vfrom, i));
    intnat new_index = Long_val(Field(vto, i));
    if (old_index < 0 || old_index > INT_MAX || new_index < 0 || new_index > INT_MAX ||
        (is_c68_version(version) && (old_index > UINT8_MAX || new_index > UINT8_MAX)) ||
        (i && from[i - 1] >= old_index)) {
      free(from);
      free(to);
      caml_invalid_argument("ROBDD : indices de renommage invalides");
    }
    from[i] = (int)old_index;
    to[i] = (int)new_index;
  }
  out = empty_handle(version);
  if (version == ROBDD_C68MT) {
    const void *root = Handle(va)->node;
    caml_enter_blocking_section();
    status = backend_68mt.rename_variables(root, from, to, n, &node, &support, &support_count);
    caml_leave_blocking_section();
    if (status == 0) {
      Handle(out)->node = node;
      if (node)
        ++live_handles;
    }
  } else {
    pthread_mutex_lock(&mutex);
    uint64_t started = profile_start(version, C68_RENAME);
    status = backends[version]->rename_variables(Handle(va)->node, from, to, n, &node, &support,
                                                 &support_count);
    profile_end(C68_RENAME, started);
    if (status == 0) {
      Handle(out)->node = node;
      if (node)
        ++live_handles;
    }
    pthread_mutex_unlock(&mutex);
  }
  free(from);
  free(to);
  if (status == 2) {
    free_rename_support(version, support);
    caml_invalid_argument("ROBDD : renommage invalide (ordre ou borne C68)");
  }
  if (status != 0 || !node) {
    free_rename_support(version, support);
    caml_raise_out_of_memory();
  }
  if (support_count > Max_wosize) {
    free_rename_support(version, support);
    caml_raise_out_of_memory();
  }
  /* Preserve the at-most-256 native indices on the C stack, and release the
     engine buffer before OCaml allocation can raise or run finalizers. */
  int saved_support[256];
  if (version == ROBDD_C68MT) {
    if (support_count > 256) {
      free_rename_support(version, support);
      caml_raise_out_of_memory();
    }
    if (support_count)
      memcpy(saved_support, support, support_count * sizeof(*support));
    free_rename_support(version, support);
    support = NULL;
  }
  support_array = caml_alloc(support_count, 0);
  for (i = 0; i < support_count; ++i)
    Store_field(support_array, i, Val_long(version == ROBDD_C68MT ? saved_support[i] : support[i]));
  free_rename_support(version, support);
  result = caml_alloc_tuple(2);
  Store_field(result, 0, out);
  Store_field(result, 1, support_array);
  CAMLreturn(result);
}
