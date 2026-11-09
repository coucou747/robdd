#include <caml/mlvalues.h>
#include <caml/alloc.h>
#include <caml/custom.h>
#include <caml/memory.h>
#include <caml/fail.h>
#include <pthread.h>
#include <limits.h>
#include <stdlib.h>
#include <stdatomic.h>
#include "backend.h"

extern const struct robdd_backend backend_simple, backend_64, backend_65, backend_66, backend_67, backend_68;
static const struct robdd_backend *backends[] = {
  &backend_simple, &backend_64, &backend_65, &backend_66, &backend_67, &backend_68
};
static pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;
static long live_handles;
static long node_calls;
static _Atomic uint64_t external_calls;
#define COUNT_EXTERNAL_CALL() atomic_fetch_add_explicit(&external_calls, 1, memory_order_relaxed)
struct handle { const struct robdd_backend *backend; void *node; int version; };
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
  if (a->version != b->version) return a->version < b->version ? -1 : 1;
  pthread_mutex_lock(&mutex);
  x = a->backend->key(a->node); y = b->backend->key(b->node);
  pthread_mutex_unlock(&mutex);
#define CMP(field) if (x.field != y.field) return x.field < y.field ? -1 : 1
  CMP(kind); CMP(pointer); CMP(bits); CMP(negated);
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
  tags = ((uint64_t)(unsigned int)k.kind << 33) |
         ((uint64_t)(unsigned int)!!k.negated << 32) | (unsigned int)h->version;
  x = hash_mix_handle(k.bits) ^ ((y << 1) | (y >> 63)) ^ hash_mix_handle(tags);
  return (intnat)(x ^ (x >> 32));
}
static struct custom_operations custom = {
  "fourinarow.robdd", finalize, compare, hash,
  custom_serialize_default, custom_deserialize_default,
  custom_compare_ext_default, custom_fixed_length_default
};
static value empty_handle(int version) {
  value v = caml_alloc_custom_mem(&custom, sizeof(struct handle), 64);
  Handle(v)->backend = backends[version];
  Handle(v)->node = NULL;
  Handle(v)->version = version;
  return v;
}
CAMLprim value caml_robdd_constant(value vv, value vb) {
  CAMLparam2(vv, vb); CAMLlocal1(out);
  COUNT_EXTERNAL_CALL();
  int version = Int_val(vv);
  if (version < 0 || version >= 6) caml_invalid_argument("ROBDD C : version inconnue");
  out = empty_handle(version);
  pthread_mutex_lock(&mutex);
  Handle(out)->node = backends[version]->constant(Bool_val(vb));
  if (Handle(out)->node) ++live_handles;
  pthread_mutex_unlock(&mutex);
  if (!Handle(out)->node) caml_raise_out_of_memory();
  CAMLreturn(out);
}
CAMLprim value caml_robdd_node(value vv, value vi, value vt, value vf) {
  CAMLparam4(vv, vi, vt, vf); CAMLlocal1(out);
  COUNT_EXTERNAL_CALL();
  int version = Int_val(vv); intnat index = Long_val(vi);
  if (version < 0 || version >= 6 || index < 0 || index > INT_MAX ||
      Handle(vt)->version != version || Handle(vf)->version != version)
    caml_invalid_argument("ROBDD C : nœud invalide");
  out = empty_handle(version);
  pthread_mutex_lock(&mutex);
  ++node_calls;
  Handle(out)->node = backends[version]->node((int)index, Handle(vt)->node, Handle(vf)->node);
  if (Handle(out)->node) ++live_handles;
  pthread_mutex_unlock(&mutex);
  if (!Handle(out)->node) caml_raise_out_of_memory();
  CAMLreturn(out);
}
CAMLprim value caml_robdd_top(value vv) {
  CAMLparam1(vv);
  COUNT_EXTERNAL_CALL();
  int result;
  pthread_mutex_lock(&mutex);
  result = Handle(vv)->backend->top(Handle(vv)->node);
  pthread_mutex_unlock(&mutex);
  CAMLreturn(Val_int(result));
}
CAMLprim value caml_robdd_truth(value vv) {
  CAMLparam1(vv);
  COUNT_EXTERNAL_CALL();
  struct robdd_key k;
  pthread_mutex_lock(&mutex);
  k = Handle(vv)->backend->key(Handle(vv)->node);
  pthread_mutex_unlock(&mutex);
  CAMLreturn(Val_bool(k.bits != 0));
}
CAMLprim value caml_robdd_children(value vv) {
  CAMLparam1(vv); CAMLlocal3(out, yes, no);
  COUNT_EXTERNAL_CALL();
  struct handle *h = Handle(vv);
  int ok, version = h->version;
  yes = empty_handle(version);
  no = empty_handle(version);
  out = caml_alloc_tuple(2);
  h = Handle(vv);
  pthread_mutex_lock(&mutex);
  ok = h->backend->children(h->node, &Handle(yes)->node, &Handle(no)->node);
  if (Handle(yes)->node) ++live_handles;
  if (Handle(no)->node) ++live_handles;
  pthread_mutex_unlock(&mutex);
  if (!ok) caml_raise_out_of_memory();
  Store_field(out, 0, yes); Store_field(out, 1, no);
  CAMLreturn(out);
}

CAMLprim value caml_robdd_count(value vvars, value vv) {
  CAMLparam2(vvars, vv);
  COUNT_EXTERNAL_CALL();
  mlsize_t n = Wosize_val(vvars), i;
  int *vars = NULL;
  uintptr_t result = 0;
  enum robdd_count_status status;
  if (n > SIZE_MAX / sizeof(*vars)) caml_raise_out_of_memory();
  if (n) {
    vars = malloc(n * sizeof(*vars));
    if (!vars) caml_raise_out_of_memory();
  }
  for (i = 0; i < n; ++i) {
    intnat index = Long_val(Field(vvars, i));
    if (index < 0 || index > INT_MAX || (i && vars[i - 1] <= index)) {
      free(vars);
      caml_invalid_argument("count : indices invalides ou non ordonnés");
    }
    vars[i] = (int)index;
  }
  /* Le verrou protège également les compteurs de références pendant le
     parcours ; aucune allocation OCaml ni exception sous ce verrou. */
  pthread_mutex_lock(&mutex);
  status = robdd_count(Handle(vv)->backend, Handle(vv)->node, vars, n, &result);
  pthread_mutex_unlock(&mutex);
  free(vars);
  if (status == COUNT_MISSING_VARIABLE)
    caml_invalid_argument("count : variable manquante");
  if (status == COUNT_OUT_OF_MEMORY) caml_raise_out_of_memory();
  CAMLreturn(Val_long((intnat)(result & (UINTPTR_MAX >> 1))));
}

CAMLprim value caml_robdd_live_handles(value unit) {
  CAMLparam1(unit);
  long count;
  pthread_mutex_lock(&mutex); count = live_handles; pthread_mutex_unlock(&mutex);
  CAMLreturn(Val_long(count));
}

/* Les allocations OCaml précèdent le verrou : aucun GC OCaml ne peut
   interrompre l'opérateur C ni finaliser ses arguments pendant son exécution. */
CAMLprim value caml_robdd_not(value va) {
  CAMLparam1(va); CAMLlocal1(out);
  COUNT_EXTERNAL_CALL();
  int version = Handle(va)->version;
  out = empty_handle(version);
  pthread_mutex_lock(&mutex);
  Handle(out)->node = backends[version]->negate(Handle(va)->node);
  if (Handle(out)->node) ++live_handles;
  pthread_mutex_unlock(&mutex);
  if (!Handle(out)->node) caml_raise_out_of_memory();
  CAMLreturn(out);
}

CAMLprim value caml_robdd_boolean(value vop, value va, value vb) {
  CAMLparam3(vop, va, vb); CAMLlocal1(out);
  COUNT_EXTERNAL_CALL();
  int version = Handle(va)->version, op = Int_val(vop);
  if (Handle(vb)->version != version || (op != 0 && op != 1))
    caml_invalid_argument("ROBDD C : opérandes incompatibles");
  out = empty_handle(version);
  pthread_mutex_lock(&mutex);
  Handle(out)->node = op == 0
    ? backends[version]->conjunction(Handle(va)->node, Handle(vb)->node)
    : backends[version]->disjunction(Handle(va)->node, Handle(vb)->node);
  if (Handle(out)->node) ++live_handles;
  pthread_mutex_unlock(&mutex);
  if (!Handle(out)->node) caml_raise_out_of_memory();
  CAMLreturn(out);
}

CAMLprim value caml_robdd_multi_and(value vv, value varray) {
  CAMLparam2(vv, varray); CAMLlocal1(out);
  COUNT_EXTERNAL_CALL();
  int version = Int_val(vv);
  mlsize_t n = Wosize_val(varray), i;
  const void **values;
  if (version < 0 || version >= 6 || n == 0 || n > SIZE_MAX / sizeof(*values))
    caml_invalid_argument("ROBDD C : conjonction multiple invalide");
  values = malloc(n * sizeof(*values));
  if (!values) caml_raise_out_of_memory();
  for (i = 0; i < n; ++i) {
    struct handle *h = Handle(Field(varray, i));
    if (h->version != version) {
      free(values);
      caml_invalid_argument("ROBDD C : versions incompatibles dans conj");
    }
    values[i] = h->node;
  }
  out = empty_handle(version);
  pthread_mutex_lock(&mutex);
  Handle(out)->node = backends[version]->multi_conjunction(values, n);
  if (Handle(out)->node) ++live_handles;
  pthread_mutex_unlock(&mutex);
  free(values);
  if (!Handle(out)->node) caml_raise_out_of_memory();
  CAMLreturn(out);
}

CAMLprim value caml_robdd_remove_variables(value vv, value va, value vvars) {
  CAMLparam3(vv, va, vvars); CAMLlocal1(out);
  int version = Int_val(vv);
  mlsize_t n = Wosize_val(vvars), i;
  int *indices = NULL;
  COUNT_EXTERNAL_CALL();
  if (version < 0 || version >= 6 || Handle(va)->version != version ||
      !backends[version]->remove_variables)
    caml_invalid_argument("ROBDD : suppression native non disponible");
  if (n > SIZE_MAX / sizeof(*indices)) caml_raise_out_of_memory();
  if (n) {
    indices = malloc(n * sizeof(*indices));
    if (!indices) caml_raise_out_of_memory();
  }
  for (i = 0; i < n; ++i) {
    intnat index = Long_val(Field(vvars, i));
    if (index < 0 || index > INT_MAX || (i && indices[i - 1] >= index)) {
      free(indices);
      caml_invalid_argument("ROBDD : indices de suppression invalides");
    }
    indices[i] = (int)index;
  }
  out = empty_handle(version);
  pthread_mutex_lock(&mutex);
  Handle(out)->node = backends[version]->remove_variables(Handle(va)->node, indices, n);
  if (Handle(out)->node) ++live_handles;
  pthread_mutex_unlock(&mutex);
  free(indices);
  if (!Handle(out)->node) caml_raise_out_of_memory();
  CAMLreturn(out);
}

CAMLprim value caml_robdd_rename_variables(value vv, value va, value vfrom, value vto) {
  CAMLparam4(vv, va, vfrom, vto); CAMLlocal3(out, support_array, result);
  int version = Int_val(vv), status;
  mlsize_t n = Wosize_val(vfrom), i;
  int *from = NULL, *to = NULL, *support = NULL;
  size_t support_count = 0;
  void *node = NULL;
  COUNT_EXTERNAL_CALL();
  if (version < 0 || version >= 6 || Handle(va)->version != version ||
      !backends[version]->rename_variables || Wosize_val(vto) != n)
    caml_invalid_argument("ROBDD : renommage natif non disponible");
  if (n > SIZE_MAX / sizeof(*from)) caml_raise_out_of_memory();
  if (n) {
    from = malloc(n * sizeof(*from));
    to = malloc(n * sizeof(*to));
    if (!from || !to) { free(from); free(to); caml_raise_out_of_memory(); }
  }
  for (i = 0; i < n; ++i) {
    intnat old_index = Long_val(Field(vfrom, i));
    intnat new_index = Long_val(Field(vto, i));
    if (old_index < 0 || old_index > INT_MAX || new_index < 0 || new_index > INT_MAX ||
        (i && from[i - 1] >= old_index)) {
      free(from); free(to);
      caml_invalid_argument("ROBDD : indices de renommage invalides");
    }
    from[i] = (int)old_index;
    to[i] = (int)new_index;
  }
  out = empty_handle(version);
  pthread_mutex_lock(&mutex);
  status = backends[version]->rename_variables(Handle(va)->node, from, to, n,
                                               &node, &support, &support_count);
  if (status == 0) {
    Handle(out)->node = node;
    if (node) ++live_handles;
  }
  pthread_mutex_unlock(&mutex);
  free(from); free(to);
  if (status == 2) { free(support); caml_invalid_argument("ROBDD : renommage qui change l'ordre"); }
  if (status != 0 || !node) { free(support); caml_raise_out_of_memory(); }
  if (support_count > Max_wosize) { free(support); caml_raise_out_of_memory(); }
  support_array = caml_alloc(support_count, 0);
  for (i = 0; i < support_count; ++i) Store_field(support_array, i, Val_long(support[i]));
  free(support);
  result = caml_alloc_tuple(2);
  Store_field(result, 0, out);
  Store_field(result, 1, support_array);
  CAMLreturn(result);
}

CAMLprim value caml_robdd_node_calls(value unit) {
  CAMLparam1(unit);
  long count;
  pthread_mutex_lock(&mutex); count = node_calls; pthread_mutex_unlock(&mutex);
  CAMLreturn(Val_long(count));
}

CAMLprim value caml_robdd_external_calls(value unit) {
  CAMLparam1(unit);
  uint64_t count = atomic_load_explicit(&external_calls, memory_order_relaxed);
  CAMLreturn(Val_long((intnat)(count & (UINTPTR_MAX >> 1))));
}
