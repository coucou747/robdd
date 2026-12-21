/* One caller-owned scope per operation budget; worker contexts borrow it
   until every task has joined. No process-global cancellation state. */
struct mt_deadline_scope {
  struct mt_deadline_scope *previous;
  uint64_t until;
  _Atomic int expired;
};
static _Thread_local struct mt_deadline_scope *mt_deadline_scope;
static _Thread_local unsigned mt_deadline_ticks;
int backend_68mt_deadline_begin(double seconds) {
  if (seconds < 0 || seconds != seconds)
    return 0;
  struct mt_deadline_scope *scope = malloc(sizeof(*scope));
  if (!scope)
    return 0;
  uint64_t now = mt_now();
  scope->until =
      seconds >= (double)(UINT64_MAX - now) / 1e9 ? UINT64_MAX : now + (uint64_t)(seconds * 1e9);
  scope->previous = mt_deadline_scope;
  if (scope->previous && scope->previous->until < scope->until)
    scope->until = scope->previous->until;
  atomic_init(&scope->expired, 0);
  mt_deadline_scope = scope;
  return 1;
}
void backend_68mt_deadline_end(void) {
  struct mt_deadline_scope *scope = mt_deadline_scope;
  assert(scope);
  mt_deadline_scope = scope->previous;
  free(scope);
}
static int mt_deadline_expired(struct mt_deadline_scope *scope, int force) {
  if (!scope)
    return 0;
  if (atomic_load_explicit(&scope->expired, memory_order_relaxed))
    return 1;
  if ((force || !(++mt_deadline_ticks & 255)) && mt_now() >= scope->until) {
    atomic_store_explicit(&scope->expired, 1, memory_order_relaxed);
    return 1;
  }
  return 0;
}
int backend_68mt_deadline_expired(void) {
  return mt_deadline_expired(mt_deadline_scope, 1);
}
static void mt_deadline_poll(struct mt_context *ctx, int force) {
  if (ctx && mt_deadline_expired(ctx->deadline, force))
    atomic_store_explicit(&ctx->failed, 1, memory_order_relaxed);
}
static int mt_deadline_lock(pthread_mutex_t *lock) {
  if (!mt_deadline_scope) {
    pthread_mutex_lock(lock);
    return 1;
  }
  for (;;) {
    if (backend_68mt_deadline_expired())
      return 0;
    if (!pthread_mutex_trylock(lock))
      return 1;
    struct timespec delay = {.tv_nsec = 1000000};
    nanosleep(&delay, NULL);
  }
}
