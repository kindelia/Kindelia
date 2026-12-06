#define main kindelia_cli_main
#include "kindelia.c"
#undef main
#include <assert.h>

static Val change(Val root, u64 i, u64 coin) {
  Hash id = hash_with((Hash){{0}}, i);
  Val next = root;
  state_put(&next, id, (Entry){.kind = USER, .key = id, .coin = coin});
  val_keep(&next, TYPE_MAP);
  return next;
}

int main(void) {
  vm_init();
  Val root = map_none();
  Val saved[16] = {0};
  for (u64 k = 1; k <= 32000; k++) {
    u64 i = (k*k + 37*k + 17) % 809;
    Val next = change(root, i, k);
    if (k % 17 == 0) {
      u64 slot = k % 16;
      if (saved[slot]) val_lose(saved[slot]);
      saved[slot] = val_hold(root);
    }
    val_lose(root);
    root = next;
    Hash got = state_commit(root);
    if (k % 503 == 0) {
      state_hash_reset();
      assert(hash_same(got, state_commit(root)));
      for (u32 j = 0; j < 16; j++) {
        if (!saved[j]) continue;
        got = state_commit(saved[j]);
        state_hash_reset();
        assert(hash_same(got, state_commit(saved[j])));
      }
    }
  }
  for (u32 j = 0; j < 16; j++) if (saved[j]) val_lose(saved[j]);
  val_lose(root);
  puts("32000 mutations: cached and cold roots agree at current and retained states");
}
