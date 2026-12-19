#ifndef ROBDD_BACKEND_68_H
#define ROBDD_BACKEND_68_H
#include "common/backend.h"

int backend_68_cache_config(void);
void backend_68_cache_profile_reset(void);
void backend_68_cache_profile_snapshot(uint64_t *out);
void backend_68_cache_clear(void);
void backend_68_cache_stats(uint64_t *out);
void backend_68_and_exists_cache_stats(uint64_t *out);
int backend_68_noalloc_cache_config(void);
void backend_68_noalloc_cache_profile_reset(void);
void backend_68_noalloc_cache_profile_snapshot(uint64_t *out);
void backend_68_noalloc_cache_clear(void);
void backend_68_noalloc_cache_stats(uint64_t *out);
void backend_68_noalloc_and_exists_cache_stats(uint64_t *out);
#endif
