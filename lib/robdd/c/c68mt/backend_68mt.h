#ifndef ROBDD_BACKEND_68MT_H
#define ROBDD_BACKEND_68MT_H
#include "common/backend.h"

int backend_68mt_init(unsigned workers, unsigned segments);
int backend_68mt_deadline_begin(double);
void backend_68mt_deadline_end(void);
int backend_68mt_deadline_expired(void);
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
