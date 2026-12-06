#define main kindelia_cli_main
#include "kindelia.c"
#undef main
#include <assert.h>
#include <time.h>

static double ms(void) {
  struct timespec t;
  assert(!clock_gettime(CLOCK_MONOTONIC, &t));
  return t.tv_sec * 1000.0 + t.tv_nsec / 1000000.0;
}

int main(void) {
  vm_init();
  Val root = map_none();
  for (u64 i = 1; i <= 100000; i++) {
    Hash id = hash_with((Hash){{0}}, i);
    Val next = root;
    state_put(&next, id, (Entry){.kind = USER, .key = id, .coin = i});
    val_keep(&next, TYPE_MAP);
    val_lose(root);
    root = next;
    if (i == 1000 || i == 10000 || i == 100000) {
      memset(STATE_HASH, 0, sizeof STATE_HASH);
      double start = ms();
      Hash before = state_commit(root);
      double cold = ms() - start;
      Val changed = root;
      state_put(&changed, id, (Entry){.kind = USER, .key = id, .coin = i + 1});
      start = ms();
      Hash warm = state_commit(changed);
      double delta = ms() - start;
      assert(!hash_same(before, warm));
      memset(STATE_HASH, 0, sizeof STATE_HASH);
      assert(hash_same(warm, state_commit(changed)));
      assert(hash_same(before, state_commit(root)));
      heap_back();
      printf("accounts=%llu cold_ms=%.3f one_change_ms=%.3f cache_bytes=%zu\n",
             i, cold, delta, sizeof STATE_HASH);
    }
  }
  val_lose(root);
}
