static unsigned char polarity_flip_vars68[32], polarity_flip_below68[256];
static int polarity_flip_ready68;
static int polarity_flip_selected68(int var) {
  return (polarity_flip_vars68[var >> 3] >> (var & 7)) & 1;
}
static void setcachevars_polarity_flip68(const int *vars, size_t count) {
  unsigned char selected[32] = {0};
  for (size_t i = 0; i < count; ++i)
    if (vars[i] >= 0 && vars[i] <= UINT8_MAX)
      selected[vars[i] >> 3] |= (unsigned char)(1u << (vars[i] & 7));
  if (polarity_flip_ready68 && !memcmp(selected, polarity_flip_vars68, sizeof(selected)))
    return;
  result_cache_clear68(&polarity_flip_cache68);
  memcpy(polarity_flip_vars68, selected, sizeof(selected));
  int any = 0;
  for (int var = 0; var < 256; ++var) {
    any |= polarity_flip_selected68(var);
    polarity_flip_below68[var] = any;
  }
  polarity_flip_ready68 = 1;
}
static robdd polarity_flip_rec68(robdd a) {
  if (allocation_failed68)
    return robdd_of_table(0);
  if (a.i == table) {
    uint64_t value = a.r.table;
    for (int var = 0; var < 6; ++var)
      if (polarity_flip_selected68(var)) {
        unsigned shift = 1u << var;
        uint64_t mask = UINT64_MAX / ((UINT64_C(1) << shift) + 1);
        value = ((value & mask) << shift) | ((value >> shift) & mask);
      }
    return robdd_of_table(value);
  }
  int var = robdd_var(a.r.binary);
  if (!polarity_flip_below68[var]) {
    retain(a);
    return a;
  }
  int negated = a.not ;
  a.not = 0;
  struct and_key68 key = and_key68(a, robdd_of_table(0));
  robdd out;
  if (!result_cache_find68(&polarity_flip_cache68, key, &out)) {
    robdd yes = polarity_flip_rec68(a.r.binary->true);
    robdd no = polarity_flip_rec68(a.r.binary->false);
    out = polarity_flip_selected68(var) ? make(var, no, yes) : make(var, yes, no);
    release(yes);
    release(no);
    result_cache_insert68(&polarity_flip_cache68, key, out);
  }
  return negated ? not(out) : out;
}

static unsigned char and_exists_vars68[32], and_exists_below68[256];
static int and_exists_vars_ready68;
static uint64_t and_exists_vars_changes68;
static int and_exists_quantified68(int var) {
  return (and_exists_vars68[var >> 3] >> (var & 7)) & 1;
}
static void setcachevars_andexists(const int *vars, size_t count) {
  unsigned char selected[32] = {0};
  for (size_t i = 0; i < count; ++i)
    if (vars[i] >= 0 && vars[i] <= UINT8_MAX)
      selected[vars[i] >> 3] |= (unsigned char)(1u << (vars[i] & 7));
  if (and_exists_vars_ready68 && memcmp(selected, and_exists_vars68, sizeof(selected)) == 0)
    return;
  result_cache_clear68(&and_exists_cache68);
  memcpy(and_exists_vars68, selected, sizeof(selected));
  int any = 0;
  for (int var = 0; var < 256; ++var) {
    any |= and_exists_quantified68(var);
    and_exists_below68[var] = any;
  }
  and_exists_vars_ready68 = 1;
  ++and_exists_vars_changes68;
}

struct and_cache_profile {
  uint64_t create_calls, create_nanoseconds;
  uint64_t remove_calls, remove_nanoseconds;
  uint64_t create_in_remove_calls, create_in_remove_nanoseconds;
  uint64_t remove_in_remove_calls, remove_in_remove_nanoseconds;
  uint64_t and_calls, and_inclusive_nanoseconds, and_exclusive_nanoseconds;
  uint64_t find_calls, find_nanoseconds;
  uint64_t find_misses, find_probes, find_max_probes;
};
static struct and_cache_profile and_cache_profile68;
static int and_cache_context_remove68;
static int and_function_profile_enabled68;
struct and_profile_frame68 {
  uint64_t child_and_nanoseconds, child_find_nanoseconds;
  struct and_profile_frame68 *parent;
};
static _Thread_local struct and_profile_frame68 *and_profile_top68;

static uint64_t profile_now_nanoseconds68(void) {
  struct timespec now;
  if (clock_gettime(CLOCK_MONOTONIC, &now) != 0)
    return 0;
  return (uint64_t)now.tv_sec * UINT64_C(1000000000) + (uint64_t)now.tv_nsec;
}

static unsigned long long profile_and68, profile_multi68, profile_cache_hit68, profile_cache_miss68;
static time_t profile_last68;
static int profile_on68 = -1;
static void profile_tick68(int multi, int hit) {
  if (profile_on68 < 0)
    profile_on68 = getenv("ROBDD_PROFILE") != NULL;
  if (!profile_on68)
    return;
  if (multi)
    profile_multi68++;
  else
    profile_and68++;
  if (hit >= 0) {
    if (hit)
      profile_cache_hit68++;
    else
      profile_cache_miss68++;
  }
  if (((profile_and68 + profile_multi68) & 0x3ffff) == 0) {
    time_t now = time(NULL);
    if (now - profile_last68 >= 5) {
      fprintf(stderr,
              "ROBDD_PROFILE C68 and=%llu multi=%llu cache_hit=%llu cache_miss=%llu uid=%llu\n",
              profile_and68, profile_multi68, profile_cache_hit68, profile_cache_miss68,
              (unsigned long long)global_uid);
      fflush(stderr);
      profile_last68 = now;
    }
  }
}

/* Return an owned copy. No bucket pointer survives recursion or rotation. */
static int findInCacheAnd(robdd *out, struct and_key68 key) {
  uint64_t started = and_function_profile_enabled68 ? profile_now_nanoseconds68() : 0;
  int found = result_cache_find68(&and_cache68, key, out);
  profile_tick68(0, found);
  if (and_function_profile_enabled68) {
    uint64_t elapsed = profile_now_nanoseconds68() - started;
    ++and_cache_profile68.find_calls;
    and_cache_profile68.find_nanoseconds += elapsed;
    and_cache_profile68.find_misses += !found;
    if (and_profile_top68)
      and_profile_top68->child_find_nanoseconds += elapsed;
  }
  return found;
}

static inline robdd and_(robdd a, robdd b);

static inline robdd and_body68(robdd a, robdd b) {
  if (allocation_failed68)
    return robdd_of_table(0);
  if (a.i == table && b.i == table)
    return robdd_of_table(a.r.table & b.r.table);
  if ((a.i == table && !a.r.table) || (b.i == table && !b.r.table))
    return false;
  if (a.i == table && a.r.table == UINT64_MAX) {
    retain(b);
    return b;
  }
  if (b.i == table && b.r.table == UINT64_MAX) {
    retain(a);
    return a;
  }
  if (a.i == binary && b.i == binary && a.r.binary == b.r.binary) {
    if (a.not != b.not )
      return false;
    retain(a);
    return a;
  }
  struct and_key68 key = and_key68(a, b);
  robdd out;
  if (findInCacheAnd(&out, key))
    return out;
  int va = a.i == table ? 5 : robdd_var(a.r.binary);
  int vb = b.i == table ? 5 : robdd_var(b.r.binary);
  int var = va > vb ? va : vb;
  robdd ta = a, fa = a, tb = b, fb = b;
  if (va == var) {
    ta = a.r.binary->true;
    fa = a.r.binary->false;
    if (a.not ) {
      ta = not(ta);
      fa = not(fa);
    }
  }
  if (vb == var) {
    tb = b.r.binary->true;
    fb = b.r.binary->false;
    if (b.not ) {
      tb = not(tb);
      fb = not(fb);
    }
  }
  robdd t = and_(ta, tb), f = and_(fa, fb);
  out = make(var, t, f);
  release(t);
  release(f);
  and_insert68(key, out);
  return out;
}

static inline robdd and_(robdd a, robdd b) {
  struct and_profile_frame68 frame = {0, 0, and_profile_top68};
  uint64_t started, elapsed, nested;
  robdd result;
  profile_tick68(0, -1);
  if (!and_function_profile_enabled68)
    return and_body68(a, b);
  started = profile_now_nanoseconds68();
  and_profile_top68 = &frame;
  result = and_body68(a, b);
  elapsed = profile_now_nanoseconds68() - started;
  and_profile_top68 = frame.parent;
  and_cache_profile68.and_calls++;
  and_cache_profile68.and_inclusive_nanoseconds += elapsed;
  nested = frame.child_and_nanoseconds + frame.child_find_nanoseconds;
  and_cache_profile68.and_exclusive_nanoseconds += elapsed > nested ? elapsed - nested : 0;
  if (frame.parent)
    frame.parent->child_and_nanoseconds += elapsed;
  return result;
}

/* Each backend includes this file in its own translation unit. */
static int created_and_cache = 0;

static void and_create_caches() {
  if (created_and_cache++ != 0)
    return;
  uint64_t started = profile_now_nanoseconds68();
  ++and_cache_profile68.create_calls;
  if (and_cache_context_remove68)
    ++and_cache_profile68.create_in_remove_calls;
  if (!and_configure68())
    allocation_failed68 = 1;
  uint64_t elapsed = profile_now_nanoseconds68() - started;
  and_cache_profile68.create_nanoseconds += elapsed;
  if (and_cache_context_remove68)
    and_cache_profile68.create_in_remove_nanoseconds += elapsed;
}
static void and_remove_caches() {
  assert(created_and_cache > 0);
  if (--created_and_cache != 0)
    return;
  ++and_cache_profile68.remove_calls;
  if (and_cache_context_remove68)
    ++and_cache_profile68.remove_in_remove_calls;
}

static inline robdd and (robdd a, robdd b) {
  /* Une opération sur deux tables n'a pas besoin du cache récursif. */
  if (a.i == table && b.i == table)
    return robdd_of_table(table_and(a.r.table, b.r.table));
  if (a.i == table && a.r.table == 0)
    return a;
  if (b.i == table && b.r.table == 0)
    return b;
  if (a.i == table && a.r.table == UINT64_MAX) {
    retain(b);
    return b;
  }
  if (b.i == table && b.r.table == UINT64_MAX) {
    retain(a);
    return a;
  }
  and_create_caches();
  robdd out = and_(a, b);
  and_remove_caches();
  return out;
}

static robdd and_tab_(robdd *tab, int n, int *ntorelease, robdd *torelease) {
  if (n == 0)
    return true;
  if (n == 1) {
    retain(tab[0]);
    return tab[0];
  }
  if (n == 2)
    return and(tab[0], tab[1]);
  robdd a = and_tab_(tab, n / 2, ntorelease, torelease);
  robdd b = and_tab_(tab + n / 2, n - n / 2, ntorelease, torelease);
  robdd out = and(a, b);
  torelease[ntorelease[0]++] = a;
  torelease[ntorelease[0]++] = b;
  return out;
}

static robdd and_tab(robdd *tab, int n) {
  robdd *torelease;
  torelease = calloc(n, sizeof(robdd) * 2);
  if (!torelease && n) {
    allocation_failed68 = 1;
    return false;
  }
  int ntorelease = 0;
  and_create_caches();
  int i, j;
  robdd tmp;
  for (i = 0; i < n; i++) {
    for (j = i + 1; j < n; j++) {
      if ((tab[i].i == table && tab[j].i == binary) ||
          (tab[i].i == binary && tab[j].i == binary &&
           robdd_var(tab[i].r.binary) < robdd_var(tab[j].r.binary))) {
        tmp = tab[i];
        tab[i] = tab[j];
        tab[j] = tmp;
      }
    }
  }

  robdd out = and_tab_(tab, n, &ntorelease, torelease);
  for (i = 0; i < ntorelease; i++) {
    release(torelease[i]);
  }
  free(torelease);
  and_remove_caches();
  return out;
}

static robdd multi_and_(robdd *tab, int n, uint64_t table0) {
  profile_tick68(1, -1);
  int i, j;
  if (table0 == 0)
    return false;
  if (n == 0)
    return robdd_of_table(table0);

  int maxvar = 0, nmaxvar = 0, lastIndice = 0;
  int noalloc = 1;
  for (i = 0; i < n; i++) {
    if (tab[i].i == table) {
      table0 = table_and(tab[i].r.table, table0);
    } else {
      noalloc = 0;
      if (robdd_var(tab[i].r.binary) > maxvar) {
        nmaxvar = 1;
        lastIndice = i;
        maxvar = robdd_var(tab[i].r.binary);
      } else if (robdd_var(tab[i].r.binary) == maxvar) {
        nmaxvar++;
      }
      // ça rend la fonction 5* plus lente
      /*for (j = i + 1; j < n; j ++){
        if (tab[j].i == binary && tab[j].r.binary->uid == tab[i].r.binary->uid){
          if (tab[j].not != tab[i].not) return false;
          tab[j] = tab[n - 1];
          n --;
        }
        }*/
    }
  }
  if (noalloc) {
    return robdd_of_table(table0);
  } else if (nmaxvar == 1) {
    // J'ignore si c'est tant une bonne idée...
    robdd finalAnd = tab[lastIndice];
    tab[lastIndice] = tab[0];
    robdd m = multi_and_(tab + 1, n - 1, table0);
    robdd out = and_(finalAnd, m);
    release(m);
    return out;
  }
  robdd *t, *f;
  int nt = 0, nf = 0;
  t = malloc(sizeof(robdd) * 2 * n);
  f = t + n;
  for (i = 0; i < n; i++) {
    if (tab[i].i == binary) {
      if (robdd_var(tab[i].r.binary) == maxvar) {
        t[nt] = tab[i].r.binary->true;
        f[nf] = tab[i].r.binary->false;
        if (tab[i].not ) {
          f[nf] = not(f[nf]);
          t[nt] = not(t[nt]);
        }
        nt++;
        nf++;
      } else {
        t[nt] = tab[i];
        f[nf] = tab[i];
        nt++;
        nf++;
      }
    }
  }
  robdd trobdd, frobdd;
  if (nf == 0)
    frobdd = robdd_of_table(table0);
  else
    frobdd = multi_and_(f, nf, table0);
  if (nt == 0)
    trobdd = robdd_of_table(table0);
  else
    trobdd = multi_and_(t, nt, table0);
  free(t);
  robdd out = make(maxvar, trobdd, frobdd);
  release(trobdd);
  release(frobdd);
  return out;
}

static robdd multi_and(robdd *tab, int n) {
  and_create_caches();
  robdd out = and_tab(tab, n);
  //robdd out = multi_and_(tab, n, true.r.table);
  and_remove_caches();
  return out;
}

static inline robdd not(robdd a) {
  robdd out;
  out.flags = 0;
  if (a.i == table) {
    out.i = table;
    out.not = 0;
    out.r.table = table_not(a.r.table);
  } else {
    out.i = binary;
    out.r.binary = a.r.binary;
    out.not = !a.not ;
  }
  return out;
}

static inline robdd nvartrue_(int *vars, int l, int n, robdd **cache, robdd end) {
  if (l == 0)
    return n == 0 ? true : end;
  if (n < 0)
    return false;
  if (n == 0) {
    int i;
    robdd acc = true;
    for (i = l - 1; i >= 0; i--) {
      robdd acc0 = make(vars[i], false, acc);
      release(acc);
      acc = acc0;
    }
    return acc;
  }
  if (cache[n][l].r.binary != NULL) {
    retain(cache[n][l]);
    return cache[n][l];
  }
  robdd a = nvartrue_(vars + 1, l - 1, n - 1, cache, end);
  robdd b = nvartrue_(vars + 1, l - 1, n, cache, end);
  robdd out = make(vars[0], a, b);
  retain(out);
  release(a);
  release(b);
  cache[n][l] = out;
  return out;
}

static inline robdd nvartrue(int *vars, int l, int n) {
  int i, j, tmp;
  robdd **cache = calloc(n + 1, sizeof(robdd *));
  for (i = 0; i <= n; i++) {
    cache[i] = calloc(l + 1, sizeof(robdd));
  }
  for (i = 0; i < l; i++) {
    for (j = i + 1; j < l; j++) {
      if (vars[i] < vars[j]) {
        tmp = vars[i];
        vars[i] = vars[j];
        vars[j] = tmp;
      }
    }
  }
  robdd out = nvartrue_(vars, l, n, cache, false);
  for (i = 0; i < n + 1; i++) {
    int j;
    for (j = 0; j < l + 1; j++) {
      if (cache[i][j].r.binary != NULL)
        release(cache[i][j]);
    }
    free(cache[i]);
  }
  free(cache);
  return out;
}

static inline robdd maxnvartrue(int *vars, int l, int n) {
  int i, j, tmp;
  robdd **cache = calloc(n + 1, sizeof(robdd *));
  for (i = 0; i <= n; i++) {
    cache[i] = calloc(l + 1, sizeof(robdd));
  }
  for (i = 0; i < l; i++) {
    for (j = i + 1; j < l; j++) {
      if (vars[i] < vars[j]) {
        tmp = vars[i];
        vars[i] = vars[j];
        vars[j] = tmp;
      }
    }
  }
  robdd out = nvartrue_(vars, l, n, cache, true);
  for (i = 0; i < n + 1; i++) {
    int j;
    for (j = 0; j < l + 1; j++) {
      if (cache[i][j].r.binary != NULL)
        release(cache[i][j]);
    }
    free(cache[i]);
  }
  free(cache);
  return out;
}

static robdd or (robdd a, robdd b) {
  return not(and(not(a), not(b)));
}

/* Quantify table bits by ORing co-factors, then repeating the merged half. */
static uint64_t and_exists_table68(uint64_t value) {
  for (int var = 0; var < 6; ++var) {
    if (and_exists_quantified68(var)) {
      unsigned shift = 1u << var;
      uint64_t mask = UINT64_MAX / ((UINT64_C(1) << shift) + 1);
      uint64_t merged = (value | (value >> shift)) & mask;
      value = merged | (merged << shift);
    }
  }
  return value;
}
static robdd and_exists_rec68(robdd a, robdd b) {
  if (allocation_failed68)
    return false;
  if ((a.i == table && !a.r.table) || (b.i == table && !b.r.table))
    return false;
  if (a.i == table && b.i == table)
    return robdd_of_table(and_exists_table68(a.r.table & b.r.table));
  if (a.i == binary && b.i == binary && a.r.binary == b.r.binary && a.not != b.not )
    return false;
  int va = a.i == table ? 5 : robdd_var(a.r.binary);
  int vb = b.i == table ? 5 : robdd_var(b.r.binary);
  int var = va > vb ? va : vb;
  if (!and_exists_below68[var])
    return and_(a, b);
  struct and_key68 key = and_key68(a, b);
  robdd out;
  if (result_cache_find68(&and_exists_cache68, key, &out))
    return out;
  robdd ta = a, fa = a, tb = b, fb = b;
  if (va == var) {
    ta = a.r.binary->true;
    fa = a.r.binary->false;
    if (a.not ) {
      ta = not(ta);
      fa = not(fa);
    }
  }
  if (vb == var) {
    tb = b.r.binary->true;
    fb = b.r.binary->false;
    if (b.not ) {
      tb = not(tb);
      fb = not(fb);
    }
  }
  robdd t = and_exists_rec68(ta, tb), f = and_exists_rec68(fa, fb);
  out = and_exists_quantified68(var) ? or (t, f) : make(var, t, f);
  release(t);
  release(f);
  result_cache_insert68(&and_exists_cache68, key, out);
  return out;
}
static robdd and_exists(robdd a, robdd b) {
  assert(and_exists_vars_ready68);
  and_create_caches();
  if (!and_exists_configure68())
    allocation_failed68 = 1;
  robdd out = and_exists_rec68(a, b);
  and_remove_caches();
  return out;
}

/* Local count cache: the root keeps all pointer keys alive. */
