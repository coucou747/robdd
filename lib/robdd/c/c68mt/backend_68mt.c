#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif
#include "c68mt/backend_68mt.h"
#include "common/table.h"
#include "c68mt/engine.inc"

#include "c68mt/roots.inc"
#include "c68mt/dispatch.inc"
#include "c68mt/transforms.inc"
#include "c68mt/assigned.inc"
#include "c68mt/queries.inc"
#include "c68mt/intersects.inc"
#include "c68mt/stats.inc"

const struct robdd_backend backend_68mt = {
    .constant = mt_constant,
    .node = mt_node_native,
    .top = mt_top,
    .children = mt_children,
    .release = mt_destroy,
    .key = mt_key_native,
    .equal = mt_equal_native,
    .negate = mt_negate_native,
    .conjunction = mt_and_native,
    .disjunction = mt_or_native,
    .multi_conjunction = mt_multi_native,
    .remove_variables = mt_remove_native,
    .rename_variables = mt_rename_native,
    .count = mt_count_native,
    .and_exists = mt_exists_native,
    .polarity_flip = mt_flip_native,
    .free_support = mt_free_support,
};
