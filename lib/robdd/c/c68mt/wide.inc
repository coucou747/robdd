/* Sparse, budgeted traversals for the 16-bit domain. The compact parallel walks
   remain the fast path for roots entirely inside the original 8-bit domain. */
enum mt_wide_mode {
  MT_WIDE_RESTRICT,
  MT_WIDE_SUPPORT,
  MT_WIDE_RENAME,
  MT_WIDE_REMOVE,
  MT_WIDE_FLIP,
  MT_WIDE_SWAP,
  MT_WIDE_COUNT
};
struct mt_wide_job {
  enum mt_wide_mode mode;
  struct transform_context transform;
  const int *domain;
  size_t domain_count;
  uint64_t *support, nodes;
  enum robdd_count_status status;
};
struct mt_wide_frame {
  mt_bdd value, children[4], results[4];
  unsigned var, count, done, initialized, negated;
};
static size_t mt_wide_level(struct mt_wide_job *job, unsigned v, int *present) {
  size_t lo = 0, hi = job->domain_count;
  while (lo < hi) {
    size_t mid = lo + (hi - lo) / 2;
    if (job->domain[mid] > (int)v)
      lo = mid + 1;
    else
      hi = mid;
  }
  if (present)
    *present = lo < job->domain_count && job->domain[lo] == (int)v;
  return job->domain_count - lo;
}
static uint64_t mt_wide_leaf_support(uint64_t bits) {
  uint64_t mask = 0;
  for (unsigned v = 0; v < 6; ++v) {
    unsigned shift = 1u << v;
    uint64_t low = UINT64_MAX / ((UINT64_C(1) << shift) + 1);
    if ((bits ^ (bits >> shift)) & low)
      mask |= UINT64_C(1) << v;
  }
  return mask;
}
static uint64_t mt_wide_swap_table(uint64_t bits) {
  /* Swap adjacent assignment bits in each six-variable truth table. */
  uint64_t out = 0;
  for (unsigned i = 0; i < 64; ++i) {
    unsigned j = ((i & 0x15u) << 1) | ((i & 0x2au) >> 1);
    out |= ((bits >> i) & 1) << j;
  }
  return out;
}
static mt_bdd mt_wide_visit(struct mt_wide_job *job, mt_bdd value) {
  size_t cap = 64, n = 1;
  struct mt_wide_frame *stack = mt_alloc(cap * sizeof(*stack));
  mt_bdd result = mt_table(0);
  int returning = 0;
  if (!stack) {
    atomic_store(&mt_current_context->failed, 1);
    return result;
  }
  stack[0] = (struct mt_wide_frame){.value = value};
  while (n && !allocation_failed68) {
    mt_safe();
    struct mt_wide_frame *f = &stack[n - 1];
    if (job->mode == MT_WIDE_RESTRICT && !f->initialized && f->value.i == binary) {
      f->negated = f->value.not ;
      f->value.not = 0;
    }
    struct transform_key key = transform_key_of(f->value);
    if (job->mode == MT_WIDE_SUPPORT)
      key.negated = 0;
    if (returning) {
      f->results[f->done++] = result;
      result = mt_table(0);
    } else if (!f->initialized) {
      f->initialized = 1;
      if (job->mode == MT_WIDE_RESTRICT &&
          (!job->transform.rename_count ||
           job->transform.from_indices[0] > (f->value.i == binary ? robdd_var(f->value.r.binary)
                                                                  : table_top(f->value.r.table)))) {
        result = mt_copy(f->value);
        if (f->negated)
          result = not(result);
        --n;
        returning = 1;
        continue;
      }
      if (memo_find(&job->transform.memo, key, &result)) {
        retain(result);
        if (f->negated)
          result = not(result);
        --n;
        returning = 1;
        continue;
      }
      if (job->mode == MT_WIDE_SUPPORT) {
        if (f->value.i == table) {
          if (job->support)
            job->support[0] |= mt_wide_leaf_support(f->value.r.table);
          result = mt_table(0);
          --n;
          returning = 1;
          continue;
        }
        ++job->nodes;
        f->var = robdd_var(f->value.r.binary);
        if (job->support)
          job->support[f->var / 64] |= UINT64_C(1) << (f->var % 64);
        if (!memo_insert(&job->transform.memo, key, mt_table(0)))
          goto fail;
      } else if (f->value.i == table && job->mode != MT_WIDE_RENAME) {
        uint64_t bits = f->value.r.table;
        if (job->mode == MT_WIDE_RESTRICT) {
          for (unsigned v = 0; v < 6; ++v)
            if (contains_index(job->transform.from_indices, job->transform.rename_count, v))
              bits = table_branch(bits, v, mapped_index(&job->transform, v));
        } else if (job->mode == MT_WIDE_COUNT) {
          uint64_t support = mt_wide_leaf_support(bits);
          for (unsigned v = 0; v < 6; ++v) {
            int present;
            (void)mt_wide_level(job, v, &present);
            if ((support & (UINT64_C(1) << v)) && !present) {
              job->status = COUNT_MISSING_VARIABLE;
              goto fail;
            }
          }
          bits = (uint64_t)__builtin_popcountll(bits) >> (6 - mt_wide_level(job, 5, NULL));
        } else if (job->mode == MT_WIDE_SWAP)
          bits = mt_wide_swap_table(bits);
        else if (job->mode == MT_WIDE_REMOVE) {
          unsigned mask = 0;
          for (unsigned v = 0; v < 6; ++v)
            if (contains_index(job->transform.remove_indices, job->transform.remove_count, v))
              mask |= 1u << v;
          bits = quantify_table68(bits, mask);
        } else if (job->mode == MT_WIDE_FLIP) {
          for (unsigned v = 0; v < 6; ++v)
            if (mt_selected(mt_current_context, v)) {
              unsigned shift = 1u << v;
              uint64_t low = UINT64_MAX / ((UINT64_C(1) << shift) + 1);
              bits = ((bits & low) << shift) | ((bits >> shift) & low);
            }
        }
        result = mt_table(bits);
        --n;
        returning = 1;
        continue;
      }
      if (f->value.i == table) {
        int v = table_top(f->value.r.table);
        if (v < 0) {
          result = f->value;
          --n;
          returning = 1;
          continue;
        }
        f->var = (unsigned)v;
      } else
        f->var = robdd_var(f->value.r.binary);
      if (job->mode == MT_WIDE_COUNT) {
        int present;
        (void)mt_wide_level(job, f->var, &present);
        if (!present) {
          job->status = COUNT_MISSING_VARIABLE;
          goto fail;
        }
      }
      logical_children(f->value, &f->children[0], &f->children[1]);
      f->count = 2;
      if (job->mode == MT_WIDE_RESTRICT &&
          contains_index(job->transform.from_indices, job->transform.rename_count, f->var)) {
        f->children[0] = f->children[mapped_index(&job->transform, f->var) ? 0 : 1];
        f->count = 1;
      }
      if (job->mode == MT_WIDE_SWAP && (f->var & 1)) {
        mt_bdd high = f->children[0], low = f->children[1];
        f->children[0] = f->children[1] = high;
        f->children[2] = f->children[3] = low;
        if (high.i == binary && robdd_var(high.r.binary) == (int)f->var - 1)
          logical_children(high, &f->children[0], &f->children[1]);
        if (low.i == binary && robdd_var(low.r.binary) == (int)f->var - 1)
          logical_children(low, &f->children[2], &f->children[3]);
        f->count = 4;
      }
    }
    returning = 0;
    if (f->done < f->count) {
      mt_bdd child = f->children[f->done];
      if (n == cap) {
        size_t next = cap * 2;
        struct mt_wide_frame *grown = mt_local_realloc(stack, next * sizeof(*grown));
        if (!grown)
          goto fail;
        stack = grown;
        cap = next;
      }
      stack[n++] = (struct mt_wide_frame){.value = child};
      continue;
    }
    mt_bdd a = f->results[0], b = f->results[1];
    switch (job->mode) {
    case MT_WIDE_RESTRICT:
      result = f->count == 1 ? mt_copy(a) : make(f->var, a, b);
      break;
    case MT_WIDE_SUPPORT:
      result = mt_table(0);
      break;
    case MT_WIDE_RENAME:
      result = make(mapped_index(&job->transform, f->var), a, b);
      break;
    case MT_WIDE_FLIP:
      result = mt_selected(mt_current_context, f->var) ? make(f->var, b, a) : make(f->var, a, b);
      break;
    case MT_WIDE_REMOVE:
      result = contains_index(job->transform.remove_indices, job->transform.remove_count, f->var)
                   ? not(mt_apply_iterative(not(a), not(b), 0))
                   : make(f->var, a, b);
      break;
    case MT_WIDE_COUNT: {
      unsigned vh = f->children[0].i == table ? 5 : robdd_var(f->children[0].r.binary);
      unsigned vl = f->children[1].i == table ? 5 : robdd_var(f->children[1].r.binary);
      size_t level = mt_wide_level(job, f->var, NULL);
      result = mt_table(count_shift68(a.r.table, level - mt_wide_level(job, vh, NULL) - 1) +
                        count_shift68(b.r.table, level - mt_wide_level(job, vl, NULL) - 1));
      break;
    }
    case MT_WIDE_SWAP:
      if (f->count == 4) {
        mt_bdd high = make(f->var - 1, a, f->results[2]);
        mt_bdd low = make(f->var - 1, b, f->results[3]);
        result = make(f->var, high, low);
        mt_unpin(high);
        mt_unpin(low);
      } else
        result = make(f->var + 1, a, b);
      break;
    }
    if (!allocation_failed68 && !memo_insert(&job->transform.memo, key, result))
      goto fail;
    if (f->negated)
      result = not(result);
    for (unsigned i = 0; i < f->done; ++i)
      mt_unpin(f->results[i]);
    --n;
    returning = 1;
  }
  if (allocation_failed68)
    goto fail;
  mt_free(stack);
  transform_context_clear(&job->transform);
  return result;
fail:
  atomic_store(&mt_current_context->failed, 1);
  mt_unpin(result);
  for (size_t i = 0; i < n; ++i)
    for (unsigned j = 0; j < stack[i].done; ++j)
      mt_unpin(stack[i].results[j]);
  mt_free(stack);
  transform_context_clear(&job->transform);
  return mt_table(0);
}
static mt_bdd mt_wide_flip(mt_bdd value) {
  struct mt_wide_job job = {.mode = MT_WIDE_FLIP};
  return mt_wide_visit(&job, value);
}
static int mt_wide_rename(const void *root, const int *from, const int *to, size_t n, void **out,
                          int **support, size_t *count) {
  struct mt_wide_job job = {.mode = MT_WIDE_SUPPORT};
  job.support = mt_alloc(1024 * sizeof(*job.support));
  if (!job.support)
    return 1;
  (void)mt_wide_visit(&job, *(const mt_bdd *)root);
  if (allocation_failed68) {
    mt_free(job.support);
    return 1;
  }
  job.transform =
      (struct transform_context){.from_indices = from, .to_indices = to, .rename_count = n};
  int previous = -1;
  size_t length = 0;
  for (size_t i = 0; i < n; ++i)
    if (to[i] < 0 || to[i] > 65535 || (i && from[i - 1] >= from[i])) {
      mt_free(job.support);
      return 2;
    }
  for (unsigned v = 0; v < 65536; ++v)
    if ((job.support[v / 64] >> (v % 64)) & 1) {
      int mapped = mapped_index(&job.transform, v);
      if (mapped <= previous) {
        mt_free(job.support);
        return 2;
      }
      previous = mapped;
      ++length;
    }
  int *indices = length ? mt_alloc_uninitialized(length * sizeof(*indices)) : NULL;
  if (length && !indices) {
    mt_free(job.support);
    return 1;
  }
  size_t k = 0;
  for (unsigned v = 0; v < 65536; ++v)
    if ((job.support[v / 64] >> (v % 64)) & 1)
      indices[k++] = (int)v;
  mt_free(job.support);
  job.support = NULL;
  job.mode = MT_WIDE_RENAME;
  mt_bdd value = mt_wide_visit(&job, *(const mt_bdd *)root);
  if (allocation_failed68) {
    mt_free(indices);
    return 1;
  }
  void *boxed = mt_box(value);
  if (!boxed) {
    mt_free(indices);
    return 1;
  }
  *out = boxed;
  *support = indices;
  *count = length;
  return 0;
}
