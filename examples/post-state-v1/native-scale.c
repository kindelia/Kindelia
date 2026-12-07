#define main kindelia_cli_main
#include "kindelia.c"
#undef main
#include <assert.h>

static double ms(void) {
  struct timespec t;
  assert(clock_gettime(CLOCK_MONOTONIC, &t) == 0);
  return 1000.0 * t.tv_sec + 1e-6 * t.tv_nsec;
}
int main(void) {
  vm_init();
  for (u64 n = 100; n <= 10000; n *= 10) {
    Val root = map_none();
    for (u64 i = n; i; i--) {
      Hash id = hash_with((Hash){{0}}, i);
      Val next = root;
      state_put(&next, id, (Entry){.kind = USER, .key = id, .coin = i});
      val_keep(&next, TYPE_MAP);
      val_lose(root);
      root = next;
    }
    memset(STATE_HASH, 0, sizeof STATE_HASH);
    double t = ms();
    Hash h = state_root_hash(root);
    double took = ms() - t;
    printf("root %llu %s\nms %.6f\n", n, hash_text(h), took);
    val_lose(root);
  }
}
