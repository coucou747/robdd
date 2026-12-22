#ifndef ROBDD_BACKEND_68MT_H
#define ROBDD_BACKEND_68MT_H
#include "common/backend.h"

int backend_68mt_init(unsigned workers, unsigned segments);
int backend_68mt_deadline_begin(double);
void backend_68mt_deadline_end(void);
int backend_68mt_deadline_expired(void);
struct backend_68mt_deadline_snapshot {
  uint64_t scope_id;
  uint64_t started_ns;
  uint64_t requested_until_ns;
  uint64_t until_ns;
  uint64_t ended_ns;
  uint64_t expired_at_ns;
  uint64_t raised_scope_id;
  uint64_t raised_at_ns;
  uint64_t raised_scope_started_ns;
  uint64_t raised_scope_requested_until_ns;
  uint64_t raised_scope_until_ns;
  unsigned expired_by_worker;
  int expired;
  int raised_scope_expired;
  int valid;
};
void backend_68mt_deadline_last_snapshot(struct backend_68mt_deadline_snapshot *);
void backend_68mt_deadline_clear_snapshot(void);
void backend_68mt_deadline_note_exception(void);
void backend_68mt_collect(void);
size_t backend_68mt_stats(uint64_t *out, size_t capacity);
void *backend_68mt_bounded_exists(const void *, const void *, const int *, size_t, unsigned);
enum robdd_count_status backend_68mt_count_exact(const void *, const int *, size_t, char *,
                                                 uintptr_t *);
void *backend_68mt_swap_adjacent(const void *);
void *backend_68mt_exists_flip(const void *, const void *, const int *, size_t, const uint64_t *);
void *backend_68mt_bounded_exists_flip(const void *, const void *, const int *, size_t, const uint64_t *, unsigned);
enum robdd_count_status backend_68mt_count_nodes(const void *, uintptr_t *);
int backend_68mt_intersects(const void *, const void *, int *);
void *backend_68mt_restrict(const void *, const int *, const int *, size_t);
size_t backend_68mt_exists_many_bounded(const void *, const void *const *, size_t, const int *, size_t, void **, unsigned);
int backend_68mt_exists_many(const void *, const void *const *, size_t, const int *, size_t,
                             void **);
void *backend_68mt_project_assign(const void *, const void *, const void *, const void *, const int *, size_t, int *);
void *backend_68mt_project_rename(const void *, const void *, const int *, size_t, const int *, const int *, size_t, unsigned, int *);
#endif
