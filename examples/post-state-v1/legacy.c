// Produce one deterministic default-format block using the ordinary C miner.
#define main kindelia_cli_main
#include "kindelia.c"
#undef main
#include <assert.h>

int main(int argc, char **argv) {
  assert(argc == 2);
  static Node n;
  START = 1000;
  LEVEL = 0;
  vm_init();
  chain_init(&n.chain, argv[1]);
  n.mining = 1;
  n.mine = (Hash){{11}};
  pthread_mutex_init(&n.job.lock, NULL);
  node_job(&n);
  assert(n.block.size == 88 && HEAD_BYTES == 112);
  // Pin the clock, then pass the miner's bytes to the normal admission path.
  Bytes time = {0};
  bytes_push_u64(&time, START);
  memcpy(n.block.data + 32, time.data, time.size);
  bytes_free(&time);
  assert(chain_add(&n.chain, n.block.data, n.block.size, 1) == TOOK);
  assert(n.chain.best == 0 && n.chain.end == 96);
  u8 head[HEAD_BYTES];
  block_head(n.block.data, n.block.size, head);
  Hash id = head_hash(head);
  assert(hash_same(id, n.chain.links[n.chain.best].hash));
  printf("trace add 96 0 %s %s %s %s\n", hash_text(id), hash_text(id),
         hash_text(state_root_hash(n.chain.root)), hash_text(state_hash_item('B', 0, (const u8 *)"", 0)));
  return 0;
}
