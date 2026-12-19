CAMLprim value caml_robdd_c68_and_exists_cache_stats(value noalloc) {
  CAMLparam1(noalloc);
  CAMLlocal2(out, item);
  uint64_t snapshot[9];
  pthread_mutex_lock(&mutex);
  if (Bool_val(noalloc))
    backend_68_noalloc_and_exists_cache_stats(snapshot);
  else
    backend_68_and_exists_cache_stats(snapshot);
  pthread_mutex_unlock(&mutex);
  out = caml_alloc(9, 0);
  for (int i = 0; i < 9; ++i) {
    item = caml_copy_int64((int64_t)snapshot[i]);
    Store_field(out, i, item);
  }
  CAMLreturn(out);
}

CAMLprim value caml_robdd_c68mt_init(value workers, value segments) {
  CAMLparam2(workers, segments);
  intnat w = Long_val(workers), s = Long_val(segments);
  if (w <= 0 || w > 1024 || s <= 0 || s > (1 << 20))
    caml_invalid_argument("C68MT : configuration invalide");
  int result;
  caml_enter_blocking_section();
  result = backend_68mt_init((unsigned)w, (unsigned)s);
  caml_leave_blocking_section();
  if (result == 1)
    caml_invalid_argument(
        "C68MT : configuration incompatible ou ROBDD_C68MT_MEMORY_LIMIT invalide");
  if (result == 3)
    caml_failwith(
        "C68MT : impossible de placer les threads sur un même socket parmi les CPU autorisés");
  if (result)
    caml_raise_out_of_memory();
  CAMLreturn(Val_unit);
}
CAMLprim value caml_robdd_c68mt_collect(value unit) {
  CAMLparam1(unit);
  caml_enter_blocking_section();
  backend_68mt_collect();
  caml_leave_blocking_section();
  CAMLreturn(Val_unit);
}
CAMLprim value caml_robdd_c68mt_stats(value unit) {
  CAMLparam1(unit);
  CAMLlocal2(out, item);
  size_t n = backend_68mt_stats(NULL, 0);
  if (n > Max_wosize || n > SIZE_MAX / sizeof(uint64_t))
    caml_raise_out_of_memory();
  uint64_t *data = NULL;
  for (;;) {
    data = malloc(n * sizeof(*data));
    if (!data)
      caml_raise_out_of_memory();
    size_t actual;
    caml_enter_blocking_section();
    actual = backend_68mt_stats(data, n);
    caml_leave_blocking_section();
    if (actual <= n) {
      n = actual;
      break;
    }
    free(data);
    n = actual;
    if (n > Max_wosize || n > SIZE_MAX / sizeof(*data))
      caml_raise_out_of_memory();
  }
  out = caml_alloc(n, 0);
  for (size_t i = 0; i < n; i++) {
    item = caml_copy_int64((int64_t)data[i]);
    Store_field(out, i, item);
  }
  free(data);
  CAMLreturn(out);
}

CAMLprim value caml_robdd_swap_adjacent(value va) {
  CAMLparam1(va);
  CAMLlocal1(out);
  COUNT_EXTERNAL_CALL();
  if (Handle(va)->version != ROBDD_C68MT)
    caml_invalid_argument("swap_adjacent : C68MT requis");
  out = empty_handle(ROBDD_C68MT);
  const void *root = Handle(va)->node;
  caml_enter_blocking_section();
  void *result = backend_68mt_swap_adjacent(root);
  caml_leave_blocking_section();
  Handle(out)->node = result;
  if (!result)
    caml_raise_out_of_memory();
  ++live_handles;
  CAMLreturn(out);
}
