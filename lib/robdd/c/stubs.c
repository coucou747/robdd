#include <caml/mlvalues.h>
#include <caml/alloc.h>
#include <caml/custom.h>
#include <caml/memory.h>
#include <caml/fail.h>
#include <pthread.h>
#include <limits.h>
#include "backend.h"

extern const struct robdd_backend backend_simple, backend_64, backend_65, backend_66, backend_67, backend_68;
static const struct robdd_backend *backends[] = {
  &backend_simple, &backend_64, &backend_65, &backend_66, &backend_67, &backend_68
};
static pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;
static long live_handles;
static long node_calls;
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
  int result;
  pthread_mutex_lock(&mutex);
  result = Handle(vv)->backend->top(Handle(vv)->node);
  pthread_mutex_unlock(&mutex);
  CAMLreturn(Val_int(result));
}
CAMLprim value caml_robdd_truth(value vv) {
  CAMLparam1(vv);
  struct robdd_key k;
  pthread_mutex_lock(&mutex);
  k = Handle(vv)->backend->key(Handle(vv)->node);
  pthread_mutex_unlock(&mutex);
  CAMLreturn(Val_bool(k.bits != 0));
}
CAMLprim value caml_robdd_children(value vv) {
  CAMLparam1(vv); CAMLlocal3(out, yes, no);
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

CAMLprim value caml_robdd_node_calls(value unit) {
  CAMLparam1(unit);
  long count;
  pthread_mutex_lock(&mutex); count = node_calls; pthread_mutex_unlock(&mutex);
  CAMLreturn(Val_long(count));
}
