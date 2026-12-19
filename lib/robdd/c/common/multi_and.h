#ifndef ROBDD_MULTI_AND_H
#define ROBDD_MULTI_AND_H
#include "common/backend.h"

static void *robdd_multi_and_fallback(const struct robdd_backend *backend,
                                      const void *const *values, size_t length) {
  void *result;
  size_t i;
  if (length == 0)
    return NULL;
  if (length == 1)
    return backend->conjunction(values[0], values[0]);
  result = backend->conjunction(values[0], values[1]);
  if (!result)
    return NULL;
  for (i = 2; i < length; ++i) {
    void *next = backend->conjunction(result, values[i]);
    backend->release(result);
    if (!next)
      return NULL;
    result = next;
  }
  return result;
}
#endif
