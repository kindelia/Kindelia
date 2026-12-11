#define main kindelia_cli_main
#include "kindelia.c"
#undef main

int main(void) {
  vm_init();
  Hash addr = {{1}};
  Val root = map_none();
  state_put(&root, addr, (Entry){.kind = USER, .key = addr, .coin = 21});
  puts(hash_text(state_root_hash(root)));
  val_keep(&root, TYPE_MAP, HEAP_RUN);
  puts(hash_text(state_root_hash(root)));
  return 0;
}
