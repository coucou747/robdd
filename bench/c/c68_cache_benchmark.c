/* Native cold/warm comparison; compile with -DNOMALLOC for C68-noalloc.
   For the pre-change source add -DC68_LEGACY -DC68_SOURCE='"/path/robdd_68.c"'. */
#ifndef C68_SOURCE
#define C68_SOURCE "c68/engine.inc"
#endif
#include C68_SOURCE

static uint64_t random_state68 = 12345;
static uint64_t random68(void) {
  random_state68 ^= random_state68 << 13;
  random_state68 ^= random_state68 >> 7;
  random_state68 ^= random_state68 << 17;
  return random_state68;
}
static robdd graph68(void) {
  robdd layer[32], next[32];
  for (int j = 0; j < 32; ++j)
    layer[j] = robdd_of_table(random68());
  for (int v = 6; v < 19; ++v) {
    for (int j = 0; j < 32; ++j)
      next[j] = make(v, layer[random68() % 32], not(layer[random68() % 32]));
    for (int j = 0; j < 32; ++j) {
      release(layer[j]);
      layer[j] = next[j];
    }
  }
  robdd out = layer[0];
  for (int j = 1; j < 32; ++j)
    release(layer[j]);
  return out;
}
static void clear68(void) {
#ifndef C68_LEGACY
  and_clear68();
#endif
}
int main(void) {
  true = robdd_of_table(UINT64_MAX);
  false = robdd_of_table(0);
  robdd a = graph68(), b = graph68(), expected = and(a, b);
  for (int warm = 0; warm < 2; ++warm) {
    clear68();
    robdd prime = and(a, b);
    release(prime);
    uint64_t started = profile_now_nanoseconds68();
    for (int i = 0; i < 100; ++i) {
      if (!warm)
        clear68();
      robdd out = and(a, b);
      assert(robdd_eq(out, expected));
      release(out);
    }
    uint64_t elapsed = profile_now_nanoseconds68() - started;
    printf("{\"mode\":\"%s\",\"iterations\":100,\"seconds\":%.9f", warm ? "warm" : "cold",
           (double)elapsed / 1e9);
#ifndef C68_LEGACY
    printf(",\"new_size\":%u,\"old_size\":%u,\"hits_new\":%llu,\"hits_old\":%llu,\"misses\":%llu,"
           "\"promotions\":%llu,\"rotations\":%llu,\"live_nodes\":%llu",
           and_new68 ? kh_size(and_new68) : 0, and_old68 ? kh_size(and_old68) : 0,
           (unsigned long long)hits_new68, (unsigned long long)hits_old68,
           (unsigned long long)misses68, (unsigned long long)promotions68,
           (unsigned long long)rotations68, (unsigned long long)live_nodes68);
#endif
    puts("}");
  }
  release(expected);
  release(a);
  release(b);
  clear68();
  return 0;
}
