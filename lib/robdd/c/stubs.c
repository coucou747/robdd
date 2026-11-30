#include <caml/mlvalues.h>
#include <caml/alloc.h>
#include <caml/custom.h>
#include <caml/memory.h>
#include <caml/fail.h>
#include <caml/threads.h>
#include <string.h>
#include <pthread.h>
#include <limits.h>
#include <stdlib.h>
#include <stdatomic.h>
#include <time.h>
#include "backend.h"

extern const struct robdd_backend backend_simple, backend_64, backend_65, backend_66, backend_67, backend_68, backend_68_noalloc, backend_68mt;
extern int backend_68_cache_config(void);
extern int backend_68_noalloc_cache_config(void);
extern void backend_68_cache_profile_reset(void);
extern void backend_68_cache_profile_snapshot(uint64_t *out);
static const struct robdd_backend *backends[] = {
  &backend_simple, &backend_64, &backend_65, &backend_66, &backend_67, &backend_68,
  &backend_68_noalloc, &backend_68mt
};
static int is_c68_version(int version) { return version == 5 || version == 6 || version == 7; }
static pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;
static _Atomic long live_handles;
static _Atomic long node_calls;
static _Atomic uint64_t external_calls;
#define COUNT_EXTERNAL_CALL() atomic_fetch_add_explicit(&external_calls, 1, memory_order_relaxed)
enum c68_profile_operation {
  C68_CONSTANT, C68_NODE, C68_TOP, C68_CHILDREN, C68_COUNT, C68_NOT,
  C68_AND, C68_OR, C68_MULTI_AND, C68_REMOVE, C68_RENAME, C68_TRUTH,
  C68_AND_CREATE_CACHES, C68_AND_REMOVE_CACHES,
  C68_AND_CREATE_CACHES_IN_REMOVE, C68_AND_REMOVE_CACHES_IN_REMOVE,
  C68_AND_INTERNAL_INCLUSIVE, C68_AND_INTERNAL_EXCLUSIVE, C68_FIND_CACHE_AND,
  C68_FIND_CACHE_AND_PROBES, C68_FIND_CACHE_AND_MAX_PROBES,
  C68_FIND_CACHE_AND_MISSES, C68_AND_EXISTS,
  C68_PROFILE_OPERATIONS
};
struct c68_profile_stat { uint64_t calls, nanoseconds; };
static struct c68_profile_stat c68_profile[C68_PROFILE_OPERATIONS];
static uint64_t monotonic_nanoseconds(void) {
  struct timespec now;
  if (clock_gettime(CLOCK_MONOTONIC, &now) != 0) return 0;
  return (uint64_t)now.tv_sec * UINT64_C(1000000000) + (uint64_t)now.tv_nsec;
}
static uint64_t profile_start(int version, enum c68_profile_operation operation) {
  (void)operation;
  return version == 5 ? monotonic_nanoseconds() : 0;
}
static void profile_end(enum c68_profile_operation operation, uint64_t started) {
  uint64_t ended;
  if (!started) return;
  ended = monotonic_nanoseconds();
  ++c68_profile[operation].calls;
  c68_profile[operation].nanoseconds += ended - started;
}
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
  if (version < 0 || version >= 8) caml_invalid_argument("ROBDD C : version inconnue");
  out = empty_handle(version);
  pthread_mutex_lock(&mutex);
  int configured = version == 5 ? backend_68_cache_config() :
                   version == 6 ? backend_68_noalloc_cache_config() : 1;
  if (configured != 1) {
    pthread_mutex_unlock(&mutex);
    caml_invalid_argument("ROBDD_C68_MEMORY_LIMIT : taille positive hors capacité ou mal formée");
  }
  uint64_t started = profile_start(version, C68_CONSTANT);
  Handle(out)->node = backends[version]->constant(Bool_val(vb));
  profile_end(C68_CONSTANT, started);
  if (Handle(out)->node) ++live_handles;
  pthread_mutex_unlock(&mutex);
  if (!Handle(out)->node) caml_raise_out_of_memory();
  CAMLreturn(out);
}
CAMLprim value caml_robdd_node(value vv, value vi, value vt, value vf) {
  CAMLparam4(vv, vi, vt, vf); CAMLlocal1(out);
  COUNT_EXTERNAL_CALL();
  int version = Int_val(vv); intnat index = Long_val(vi);
  if (version < 0 || version >= 8 || index < 0 || index > INT_MAX ||
      Handle(vt)->version != version || Handle(vf)->version != version)
    caml_invalid_argument("ROBDD C : nœud invalide");
  if (is_c68_version(version) && index > UINT8_MAX)
    caml_invalid_argument("ROBDD C68 : indice de variable supérieur à 255");
  out = empty_handle(version);
  pthread_mutex_lock(&mutex);
  uint64_t started = profile_start(version, C68_NODE);
  ++node_calls;
  Handle(out)->node = backends[version]->node((int)index, Handle(vt)->node, Handle(vf)->node);
  profile_end(C68_NODE, started);
  if (Handle(out)->node) ++live_handles;
  pthread_mutex_unlock(&mutex);
  if (!Handle(out)->node) caml_raise_out_of_memory();
  CAMLreturn(out);
}
CAMLprim value caml_robdd_equal(value va, value vb) {
  CAMLparam2(va, vb);
  COUNT_EXTERNAL_CALL();
  struct handle *a = Handle(va), *b = Handle(vb);
  int result;
  if (a->version != b->version) CAMLreturn(Val_false);
  pthread_mutex_lock(&mutex);
  result = a->backend->equal(a->node, b->node);
  pthread_mutex_unlock(&mutex);
  CAMLreturn(Val_bool(result));
}

CAMLprim value caml_robdd_top(value vv) {
  CAMLparam1(vv);
  COUNT_EXTERNAL_CALL();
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
  CAMLparam1(vv); CAMLlocal3(out, yes, no);
  COUNT_EXTERNAL_CALL();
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
  if (Handle(vv)->version == 7) {
    const void *root = Handle(vv)->node;
    caml_enter_blocking_section();
    status = backend_68mt.count(root,vars,n,&result);
    caml_leave_blocking_section();
    free(vars);
    if (status == COUNT_MISSING_VARIABLE) caml_invalid_argument("count : variable manquante");
    if (status == COUNT_OUT_OF_MEMORY) caml_raise_out_of_memory();
    CAMLreturn(Val_long((intnat)(result & (UINTPTR_MAX >> 1))));
  }
  /* Le verrou protège également les compteurs de références pendant le
     parcours ; aucune allocation OCaml ni exception sous ce verrou. */
  pthread_mutex_lock(&mutex);
  uint64_t started = profile_start(Handle(vv)->version, C68_COUNT);
  const struct robdd_backend *backend = Handle(vv)->backend;
  status = backend->count
    ? backend->count(Handle(vv)->node, vars, n, &result)
    : robdd_count(backend, Handle(vv)->node, vars, n, &result);
  profile_end(C68_COUNT, started);
  pthread_mutex_unlock(&mutex);
  free(vars);
  if (status == COUNT_MISSING_VARIABLE)
    caml_invalid_argument("count : variable manquante");
  if (status == COUNT_OUT_OF_MEMORY) caml_raise_out_of_memory();
  CAMLreturn(Val_long((intnat)(result & (UINTPTR_MAX >> 1))));
}

CAMLprim value caml_robdd_count_exact(value vvars,value vv) {
  CAMLparam2(vvars,vv); CAMLlocal2(out,decimal);
  COUNT_EXTERNAL_CALL();
  if(Handle(vv)->version!=7) caml_invalid_argument("count_exact: C68MT required");
  mlsize_t n=Wosize_val(vvars);
  int vars[256]; char buffer[79]; uintptr_t nodes=0;
  if(n>256) caml_invalid_argument("count_exact: native domain exceeds 256");
  for(mlsize_t i=0;i<n;i++) {
    intnat v=Long_val(Field(vvars,i));
    if(v<0 || v>255 || (i && vars[i-1]<=v)) caml_invalid_argument("count_exact: invalid indices");
    vars[i]=(int)v;
  }
  const void *root=Handle(vv)->node;
  caml_enter_blocking_section();
  enum robdd_count_status status=backend_68mt_count_exact(root,vars,n,buffer,&nodes);
  caml_leave_blocking_section();
  if(status==COUNT_MISSING_VARIABLE) caml_invalid_argument("count_exact: missing variable");
  if(status!=COUNT_OK || nodes>(UINTPTR_MAX>>1)) caml_raise_out_of_memory();
  decimal=caml_copy_string(buffer); out=caml_alloc_tuple(2);
  Store_field(out,0,decimal); Store_field(out,1,Val_long((intnat)nodes));
  CAMLreturn(out);
}

CAMLprim value caml_robdd_node_id(value vv) {
  CAMLparam1(vv);
  COUNT_EXTERNAL_CALL();
  struct handle *h=Handle(vv);
  pthread_mutex_lock(&mutex);
  struct robdd_key key=h->backend->key(h->node);
  pthread_mutex_unlock(&mutex);
  CAMLreturn(caml_copy_nativeint(key.kind ? (intnat)key.pointer : 0));
}
CAMLprim value caml_robdd_count_nodes(value vv) {
  CAMLparam1(vv);
  COUNT_EXTERNAL_CALL();
  if(Handle(vv)->version!=7) caml_invalid_argument("count_nodes : backend C68MT attendu");
  const void *root=Handle(vv)->node;
  uintptr_t result=0;
  caml_enter_blocking_section();
  enum robdd_count_status status=backend_68mt_count_nodes(root,&result);
  caml_leave_blocking_section();
  if(status!=COUNT_OK || result>(UINTPTR_MAX>>1)) caml_raise_out_of_memory();
  CAMLreturn(Val_long((intnat)result));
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
  uint64_t started = profile_start(version, C68_NOT);
  Handle(out)->node = backends[version]->negate(Handle(va)->node);
  profile_end(C68_NOT, started);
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
  if (version == 7) {
    const void *a = Handle(va)->node, *b = Handle(vb)->node;
    void *result;
    caml_enter_blocking_section();
    result = op == 0 ? backend_68mt.conjunction(a,b) : backend_68mt.disjunction(a,b);
    caml_leave_blocking_section();
    Handle(out)->node = result;
    if (!result) caml_raise_out_of_memory();
    ++live_handles;
    CAMLreturn(out);
  }
  pthread_mutex_lock(&mutex);
  uint64_t started = profile_start(version, op == 0 ? C68_AND : C68_OR);
  Handle(out)->node = op == 0
    ? backends[version]->conjunction(Handle(va)->node, Handle(vb)->node)
    : backends[version]->disjunction(Handle(va)->node, Handle(vb)->node);
  profile_end(op == 0 ? C68_AND : C68_OR, started);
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
  if (version < 0 || version >= 8 || n == 0 || n > SIZE_MAX / sizeof(*values))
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
  if (version == 7) {
    void *result;
    caml_enter_blocking_section();
    result = backend_68mt.multi_conjunction(values,n);
    caml_leave_blocking_section();
    free(values); Handle(out)->node = result;
    if (!result) caml_raise_out_of_memory();
    ++live_handles; CAMLreturn(out);
  }
  pthread_mutex_lock(&mutex);
  uint64_t started = profile_start(version, C68_MULTI_AND);
  Handle(out)->node = backends[version]->multi_conjunction(values, n);
  profile_end(C68_MULTI_AND, started);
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
  if (version < 0 || version >= 8 || Handle(va)->version != version ||
      !backends[version]->remove_variables)
    caml_invalid_argument("ROBDD : suppression native non disponible");
  if (n > SIZE_MAX / sizeof(*indices)) caml_raise_out_of_memory();
  if (n) {
    indices = malloc(n * sizeof(*indices));
    if (!indices) caml_raise_out_of_memory();
  }
  for (i = 0; i < n; ++i) {
    intnat index = Long_val(Field(vvars, i));
    if (index < 0 || index > INT_MAX ||
        (is_c68_version(version) && index > UINT8_MAX) ||
        (i && indices[i - 1] >= index)) {
      free(indices);
      caml_invalid_argument("ROBDD : indices de suppression invalides");
    }
    indices[i] = (int)index;
  }
  out = empty_handle(version);
  if (version == 7) {
    const void *root = Handle(va)->node; void *result;
    caml_enter_blocking_section();
    result = backend_68mt.remove_variables(root, indices, n);
    caml_leave_blocking_section();
    free(indices); Handle(out)->node = result;
    if (!result) caml_raise_out_of_memory();
    ++live_handles; CAMLreturn(out);
  }
  pthread_mutex_lock(&mutex);
  uint64_t started = profile_start(version, C68_REMOVE);
  Handle(out)->node = backends[version]->remove_variables(Handle(va)->node, indices, n);
  profile_end(C68_REMOVE, started);
  if (Handle(out)->node) ++live_handles;
  pthread_mutex_unlock(&mutex);
  free(indices);
  if (!Handle(out)->node) caml_raise_out_of_memory();
  CAMLreturn(out);
}

static void free_rename_support(int version, int *support) {
  if (!support) return;
  if (backends[version]->free_support) backends[version]->free_support(support);
  else free(support);
}

CAMLprim value caml_robdd_rename_variables(value vv, value va, value vfrom, value vto) {
  CAMLparam4(vv, va, vfrom, vto); CAMLlocal3(out, support_array, result);
  int version = Int_val(vv), status;
  mlsize_t n = Wosize_val(vfrom), i;
  int *from = NULL, *to = NULL, *support = NULL;
  size_t support_count = 0;
  void *node = NULL;
  COUNT_EXTERNAL_CALL();
  if (version < 0 || version >= 8 || Handle(va)->version != version ||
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
        (is_c68_version(version) &&
         (old_index > UINT8_MAX || new_index > UINT8_MAX)) ||
        (i && from[i - 1] >= old_index)) {
      free(from); free(to);
      caml_invalid_argument("ROBDD : indices de renommage invalides");
    }
    from[i] = (int)old_index;
    to[i] = (int)new_index;
  }
  out = empty_handle(version);
  if (version == 7) {
    const void *root = Handle(va)->node;
    caml_enter_blocking_section();
    status = backend_68mt.rename_variables(root, from, to, n, &node, &support, &support_count);
    caml_leave_blocking_section();
    if (status == 0) { Handle(out)->node = node; if (node) ++live_handles; }
  } else {
    pthread_mutex_lock(&mutex);
    uint64_t started = profile_start(version, C68_RENAME);
    status = backends[version]->rename_variables(Handle(va)->node, from, to, n,
                                                 &node, &support, &support_count);
    profile_end(C68_RENAME, started);
    if (status == 0) { Handle(out)->node = node; if (node) ++live_handles; }
    pthread_mutex_unlock(&mutex);
  }
  free(from); free(to);
  if (status == 2) {
    free_rename_support(version, support);
    caml_invalid_argument("ROBDD : renommage invalide (ordre ou borne C68)");
  }
  if (status != 0 || !node) { free_rename_support(version, support); caml_raise_out_of_memory(); }
  if (support_count > Max_wosize) { free_rename_support(version, support); caml_raise_out_of_memory(); }
  /* Preserve the at-most-256 native indices on the C stack, and release the
     engine buffer before OCaml allocation can raise or run finalizers. */
  int saved_support[256];
  if (version == 7) {
    if (support_count > 256) { free_rename_support(version, support); caml_raise_out_of_memory(); }
    if (support_count) memcpy(saved_support, support, support_count * sizeof(*support));
    free_rename_support(version, support); support = NULL;
  }
  support_array = caml_alloc(support_count, 0);
  for (i = 0; i < support_count; ++i) Store_field(support_array, i, Val_long(version == 7 ? saved_support[i] : support[i]));
  free_rename_support(version, support);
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
  CAMLparam1(unit); CAMLlocal2(out, item);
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

extern void backend_68_cache_clear(void);
extern void backend_68_noalloc_cache_clear(void);
extern void backend_68_cache_stats(uint64_t *out);
extern void backend_68_noalloc_cache_stats(uint64_t *out);

CAMLprim value caml_robdd_c68_cache_clear(value noalloc) {
  CAMLparam1(noalloc);
  pthread_mutex_lock(&mutex);
  if (Bool_val(noalloc)) backend_68_noalloc_cache_clear();
  else backend_68_cache_clear();
  pthread_mutex_unlock(&mutex);
  CAMLreturn(Val_unit);
}
CAMLprim value caml_robdd_c68_cache_stats(value noalloc) {
  CAMLparam1(noalloc); CAMLlocal2(out, item);
  uint64_t snapshot[8];
  pthread_mutex_lock(&mutex);
  if (Bool_val(noalloc)) backend_68_noalloc_cache_stats(snapshot);
  else backend_68_cache_stats(snapshot);
  pthread_mutex_unlock(&mutex);
  out = caml_alloc(8, 0);
  for (int i = 0; i < 8; ++i) {
    item = caml_copy_int64((int64_t)snapshot[i]);
    Store_field(out, i, item);
  }
  CAMLreturn(out);
}

extern void *backend_68mt_bounded_exists(const void *,const void *,const int *,size_t,unsigned);

CAMLprim value caml_robdd_and_exists_bounded(value va,value vb,value vvars,value vwork) {
  CAMLparam4(va,vb,vvars,vwork); CAMLlocal2(out,some);
  COUNT_EXTERNAL_CALL();
  intnat work=Long_val(vwork);
  mlsize_t n=Wosize_val(vvars);
  if(Handle(va)->version!=7 || Handle(vb)->version!=7 || n>256 ||
      work<1 || (uintnat)work>UINT_MAX) caml_invalid_argument("C68MT bounded AndExists");
  int indices[256];
  for(mlsize_t i=0;i<n;i++) {
    intnat index=Long_val(Field(vvars,i));
    if(index<0 || index>255 || (i && indices[i-1]>=index))
      caml_invalid_argument("C68MT bounded AndExists indices");
    indices[i]=(int)index;
  }
  out=empty_handle(7);
  const void *a=Handle(va)->node,*b=Handle(vb)->node;
  caml_enter_blocking_section();
  void *result=backend_68mt_bounded_exists(a,b,indices,n,(unsigned)work);
  caml_leave_blocking_section();
  if(!result) CAMLreturn(Val_none);
  Handle(out)->node=result; ++live_handles;
  some=caml_alloc_some(out);
  CAMLreturn(some);
}

CAMLprim value caml_robdd_and_exists_flip(value va,value vb,value vvars,value vmoves) {
  CAMLparam4(va,vb,vvars,vmoves); CAMLlocal1(out);
  COUNT_EXTERNAL_CALL();
  mlsize_t n=Wosize_val(vvars), moves=Wosize_val(vmoves);
  if(Handle(va)->version!=7 || Handle(vb)->version!=7 || n>256 || moves>256)
    caml_invalid_argument("C68MT AndExistsFlip operands");
  int indices[256];
  unsigned char quantified[256]={0};
  uint64_t flip[4]={0};
  for(mlsize_t i=0;i<n;i++) {
    intnat index=Long_val(Field(vvars,i));
    if(index<0 || index>255 || (i && indices[i-1]>=index))
      caml_invalid_argument("C68MT AndExistsFlip indices");
    indices[i]=(int)index; quantified[index]=1;
  }
  for(mlsize_t i=0;i<moves;i++) {
    intnat index=Long_val(Field(vmoves,i));
    if(index<0 || index>255 || !quantified[index^1])
      caml_invalid_argument("C68MT AndExistsFlip moves");
    flip[index/64]|=UINT64_C(1)<<(index%64);
  }
  out=empty_handle(7);
  const void *a=Handle(va)->node,*b=Handle(vb)->node;
  caml_enter_blocking_section();
  void *result=backend_68mt_exists_flip(a,b,indices,n,flip);
  caml_leave_blocking_section();
  if(!result) caml_raise_out_of_memory();
  Handle(out)->node=result; ++live_handles;
  CAMLreturn(out);
}

CAMLprim value caml_robdd_and_exists(value vv, value va, value vb, value vvars) {
  CAMLparam4(vv, va, vb, vvars); CAMLlocal1(out);
  COUNT_EXTERNAL_CALL();
  int version = Int_val(vv);
  if (version < 0 || version >= 8 || Handle(va)->version != version ||
      Handle(vb)->version != version || !backends[version]->and_exists)
    caml_invalid_argument("ROBDD : AndExists natif indisponible ou opérandes incompatibles");
  mlsize_t n = Wosize_val(vvars);
  if (n > SIZE_MAX / sizeof(int)) caml_raise_out_of_memory();
  out = empty_handle(version);
  int *indices = n ? malloc(n * sizeof(*indices)) : NULL;
  if (n && !indices) caml_raise_out_of_memory();
  for (mlsize_t i = 0; i < n; ++i) {
    intnat index = Long_val(Field(vvars, i));
    if (index < 0 || index > INT_MAX || (i && indices[i-1] >= index)) {
      free(indices);
      caml_invalid_argument("ROBDD : indices AndExists invalides");
    }
    indices[i] = (int)index;
  }
  if (version == 7) {
    const void *a = Handle(va)->node, *b = Handle(vb)->node;
    void *result;
    caml_enter_blocking_section();
    result = backend_68mt.and_exists(a,b,indices,n);
    caml_leave_blocking_section();
    free(indices); Handle(out)->node = result;
    if (!result) caml_raise_out_of_memory();
    ++live_handles; CAMLreturn(out);
  }
  pthread_mutex_lock(&mutex);
  uint64_t started = profile_start(version, C68_AND_EXISTS);
  Handle(out)->node = backends[version]->and_exists(Handle(va)->node, Handle(vb)->node, indices, n);
  profile_end(C68_AND_EXISTS, started);
  if (Handle(out)->node) ++live_handles;
  pthread_mutex_unlock(&mutex);
  free(indices);
  if (!Handle(out)->node) caml_raise_out_of_memory();
  CAMLreturn(out);
}

CAMLprim value caml_robdd_polarity_flip(value vv, value va, value vvars) {
  CAMLparam3(vv, va, vvars); CAMLlocal1(out);
  COUNT_EXTERNAL_CALL();
  int version = Int_val(vv);
  if (version < 0 || version >= 8 || Handle(va)->version != version ||
      !backends[version]->polarity_flip)
    caml_invalid_argument("ROBDD : polarity_flip natif indisponible");
  mlsize_t n = Wosize_val(vvars);
  if (n > SIZE_MAX / sizeof(int)) caml_raise_out_of_memory();
  out = empty_handle(version);
  int *indices = n ? malloc(n * sizeof(*indices)) : NULL;
  if (n && !indices) caml_raise_out_of_memory();
  for (mlsize_t i = 0; i < n; ++i) {
    intnat index = Long_val(Field(vvars, i));
    if (index < 0 || index > INT_MAX || (i && indices[i-1] >= index)) {
      free(indices);
      caml_invalid_argument("ROBDD : indices polarity_flip invalides");
    }
    indices[i] = (int)index;
  }
  if (version == 7) {
    const void *a = Handle(va)->node; void *result;
    caml_enter_blocking_section();
    result = backend_68mt.polarity_flip(a,indices,n);
    caml_leave_blocking_section();
    free(indices); Handle(out)->node = result;
    if (!result) caml_raise_out_of_memory();
    ++live_handles; CAMLreturn(out);
  }
  pthread_mutex_lock(&mutex);
  Handle(out)->node = backends[version]->polarity_flip(Handle(va)->node, indices, n);
  if (Handle(out)->node) ++live_handles;
  pthread_mutex_unlock(&mutex);
  free(indices);
  if (!Handle(out)->node) caml_raise_out_of_memory();
  CAMLreturn(out);
}

extern void backend_68_and_exists_cache_stats(uint64_t *out);
extern void backend_68_noalloc_and_exists_cache_stats(uint64_t *out);
CAMLprim value caml_robdd_c68_and_exists_cache_stats(value noalloc) {
  CAMLparam1(noalloc); CAMLlocal2(out, item);
  uint64_t snapshot[9];
  pthread_mutex_lock(&mutex);
  if (Bool_val(noalloc)) backend_68_noalloc_and_exists_cache_stats(snapshot);
  else backend_68_and_exists_cache_stats(snapshot);
  pthread_mutex_unlock(&mutex);
  out = caml_alloc(9, 0);
  for (int i = 0; i < 9; ++i) {
    item = caml_copy_int64((int64_t)snapshot[i]);
    Store_field(out, i, item);
  }
  CAMLreturn(out);
}

extern int backend_68mt_init(unsigned, unsigned);
extern void backend_68mt_collect(void);
extern size_t backend_68mt_stats(uint64_t *, size_t);
CAMLprim value caml_robdd_c68mt_init(value workers,value segments) {
  CAMLparam2(workers,segments);
  intnat w=Long_val(workers),s=Long_val(segments);
  if(w<=0 || w>1024 || s<=0 || s>(1<<20)) caml_invalid_argument("C68MT : configuration invalide");
  int result;
  caml_enter_blocking_section();
  result=backend_68mt_init((unsigned)w,(unsigned)s);
  caml_leave_blocking_section();
  if(result==1) caml_invalid_argument("C68MT : configuration incompatible ou ROBDD_C68MT_MEMORY_LIMIT invalide");
  if(result==3) caml_failwith("C68MT : impossible de placer les threads sur un même socket parmi les CPU autorisés");
  if(result) caml_raise_out_of_memory();
  CAMLreturn(Val_unit);
}
CAMLprim value caml_robdd_c68mt_collect(value unit) {
  CAMLparam1(unit);
  caml_enter_blocking_section(); backend_68mt_collect(); caml_leave_blocking_section();
  CAMLreturn(Val_unit);
}
CAMLprim value caml_robdd_c68mt_stats(value unit) {
  CAMLparam1(unit); CAMLlocal2(out,item);
  size_t n=backend_68mt_stats(NULL,0);
  if(n>Max_wosize || n>SIZE_MAX/sizeof(uint64_t)) caml_raise_out_of_memory();
  uint64_t *data=NULL;
  for (;;) {
    data=malloc(n*sizeof(*data)); if(!data) caml_raise_out_of_memory();
    size_t actual;
    caml_enter_blocking_section(); actual=backend_68mt_stats(data,n); caml_leave_blocking_section();
    if(actual<=n) { n=actual; break; }
    free(data); n=actual;
    if(n>Max_wosize || n>SIZE_MAX/sizeof(*data)) caml_raise_out_of_memory();
  }
  out=caml_alloc(n,0);
  for(size_t i=0;i<n;i++) { item=caml_copy_int64((int64_t)data[i]); Store_field(out,i,item); }
  free(data); CAMLreturn(out);
}

CAMLprim value caml_robdd_swap_adjacent(value va) {
  CAMLparam1(va); CAMLlocal1(out);
  COUNT_EXTERNAL_CALL();
  if (Handle(va)->version != 7) caml_invalid_argument("swap_adjacent : C68MT requis");
  out = empty_handle(7);
  const void *root = Handle(va)->node;
  caml_enter_blocking_section();
  void *result = backend_68mt_swap_adjacent(root);
  caml_leave_blocking_section();
  Handle(out)->node = result;
  if (!result) caml_raise_out_of_memory();
  ++live_handles;
  CAMLreturn(out);
}
