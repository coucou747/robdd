/* One caller-owned scope per operation budget; worker contexts borrow it
   until every task has joined. No process-global cancellation state. */
struct mt_deadline_scope {
  uint64_t id;
  struct mt_deadline_scope *previous;
  uint64_t started;
  uint64_t requested_until;
  uint64_t until;
  uint64_t expired_at;
  unsigned expired_by_worker;
  _Atomic int expired;
};
static _Thread_local struct mt_deadline_scope *mt_deadline_scope;
static _Thread_local unsigned mt_deadline_ticks;
static _Thread_local uint64_t mt_deadline_next_id;
static _Thread_local uint64_t mt_deadline_raised_scope_id;
static _Thread_local uint64_t mt_deadline_raised_at;
static _Thread_local uint64_t mt_deadline_raised_scope_started;
static _Thread_local uint64_t mt_deadline_raised_scope_requested_until;
static _Thread_local uint64_t mt_deadline_raised_scope_until;
static _Thread_local int mt_deadline_raised_scope_expired;
static _Thread_local struct backend_68mt_deadline_snapshot mt_deadline_last;
int backend_68mt_deadline_begin(double seconds) {
  if (seconds < 0 || seconds != seconds)
    return 0;
  struct mt_deadline_scope *scope = malloc(sizeof(*scope));
  if (!scope)
    return 0;
  uint64_t now = mt_now();
  scope->id = ++mt_deadline_next_id;
  scope->started = now;
  scope->requested_until =
      seconds >= (double)(UINT64_MAX - now) / 1e9 ? UINT64_MAX : now + (uint64_t)(seconds * 1e9);
  scope->until = scope->requested_until;
  scope->previous = mt_deadline_scope;
  if (scope->previous && scope->previous->until < scope->until)
    scope->until = scope->previous->until;
  atomic_init(&scope->expired, 0);
  scope->expired_at = 0;
  scope->expired_by_worker = UINT_MAX;
  mt_deadline_scope = scope;
  return 1;
}
void backend_68mt_deadline_end(void) {
  struct mt_deadline_scope *scope = mt_deadline_scope;
  assert(scope);
  int expired = atomic_load_explicit(&scope->expired, memory_order_relaxed);
  /* Nested scopes unwind inside out. Keep the scope that actually expired
     instead of replacing it with a still-live enclosing deadline. */
  if (!mt_deadline_last.valid || (!mt_deadline_last.expired && expired)) {
    mt_deadline_last.scope_id = scope->id;
    mt_deadline_last.started_ns = scope->started;
    mt_deadline_last.requested_until_ns = scope->requested_until;
    mt_deadline_last.until_ns = scope->until;
    mt_deadline_last.ended_ns = mt_now();
    mt_deadline_last.expired = expired;
    mt_deadline_last.expired_at_ns = scope->expired_at;
    mt_deadline_last.expired_by_worker = scope->expired_by_worker;
    mt_deadline_last.valid = 1;
  }
  mt_deadline_scope = scope->previous;
  free(scope);
}
void backend_68mt_deadline_last_snapshot(struct backend_68mt_deadline_snapshot *out) {
  *out = mt_deadline_last;
  out->raised_scope_id = mt_deadline_raised_scope_id;
  out->raised_at_ns = mt_deadline_raised_at;
  out->raised_scope_started_ns = mt_deadline_raised_scope_started;
  out->raised_scope_requested_until_ns = mt_deadline_raised_scope_requested_until;
  out->raised_scope_until_ns = mt_deadline_raised_scope_until;
  out->raised_scope_expired = mt_deadline_raised_scope_expired;
}
void backend_68mt_deadline_clear_snapshot(void) {
  mt_deadline_last.valid = 0;
  mt_deadline_raised_scope_id = 0;
  mt_deadline_raised_at = 0;
  mt_deadline_raised_scope_started = 0;
  mt_deadline_raised_scope_requested_until = 0;
  mt_deadline_raised_scope_until = 0;
  mt_deadline_raised_scope_expired = 0;
}
void backend_68mt_deadline_note_exception(void) {
  struct mt_deadline_scope *scope = mt_deadline_scope;
  mt_deadline_raised_scope_id = scope ? scope->id : 0;
  mt_deadline_raised_at = mt_now();
  mt_deadline_raised_scope_started = scope ? scope->started : 0;
  mt_deadline_raised_scope_requested_until = scope ? scope->requested_until : 0;
  mt_deadline_raised_scope_until = scope ? scope->until : 0;
  mt_deadline_raised_scope_expired =
      scope ? atomic_load_explicit(&scope->expired, memory_order_relaxed) : 0;
}
static int mt_deadline_expired(struct mt_deadline_scope *scope, int force) {
  if (!scope)
    return 0;
  if (atomic_load_explicit(&scope->expired, memory_order_relaxed))
    return 1;
  uint64_t now = mt_now();
  if ((force || !(++mt_deadline_ticks & 255)) && now >= scope->until) {
    int expected = 0;
    if (atomic_compare_exchange_strong_explicit(&scope->expired, &expected, 1,
                                                memory_order_relaxed,
                                                memory_order_relaxed)) {
      scope->expired_at = now;
      scope->expired_by_worker = mt_worker_id;
    }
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
