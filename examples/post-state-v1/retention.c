// Offline integration test with the unmodified production BACK and HOLD.
#define main kindelia_cli_main
#include "kindelia.c"
#undef main
#include <assert.h>

static Chain chain;
static const Hash common = {{1}}, miner_a = {{11}}, miner_b = {{22}};

static double ms(void) {
  struct timespec t;
  assert(clock_gettime(CLOCK_MONOTONIC, &t) == 0);
  return 1000.0 * t.tv_sec + 1e-6 * t.tv_nsec;
}

static void add_empty(u64 height, Hash miner) {
  Bytes b = {0};
  Hash parent = height ? chain.links[chain.best].hash : (Hash){{0}};
  bytes_push_hash(&b, parent);
  bytes_push_u64(&b, START + height);
  bytes_push_u64(&b, 0);
  bytes_push_hash(&b, miner);
  Val next = chain_credit_miner(chain.root, miner, height, 0);
  bytes_push_hash(&b, state_commit(next));
  heap_back();
  bytes_push_u64(&b, 0);
  assert(chain_add(&chain, b.data, b.size, 1) == TOOK);
  assert(chain.links[chain.best].height == height);
  bytes_free(&b);
}

static void verify(void) {
  assert(chain.best != NOWHERE);
  assert(state_get(chain.root, miner_a).kind == NONE);
  assert(state_get(chain.root, miner_b).coin != 0);
  Block b = chain_block(&chain, chain.best);
  u8 head[HEAD_BYTES];
  block_head(b.data, b.size, head);
  assert(hash_same(head_hash(head), chain.links[chain.best].hash));
  assert(hash_same(state_commit(chain.root), b.post_state));
  StateProof proof = state_prove(chain.root, miner_b);
  assert(block_verify_state(head, block_tx_root(b.data, b.size),
                            state_root_hash(chain.root), state_book_hash(),
                            miner_b, &proof));
  printf("final %llu %s %s\n", chain.links[chain.best].height,
         hash_text(chain.links[chain.best].hash), hash_text(b.post_state));
  block_free(&b);
}

int main(int argc, char **argv) {
  assert(argc >= 3);
  START = 1000;
  LEVEL = 0;
  vm_init();
  double t = ms();
  chain_init(&chain, argv[2]);
  if (!strcmp(argv[1], "restart")) {
    printf("restart_ms %.3f\n", ms() - t);
    verify();
    return 0;
  }
  assert(argc == 4);
  int build = !strcmp(argv[1], "build");
  int expired = !strcmp(argv[1], "expired") || !strcmp(argv[3], "expired");
  u64 height = expired ? BACK + 1 : BACK - 1;
  add_empty(0, common);
  if (build) {
    for (u64 h = 1; h <= height + 1; h++) add_empty(h, miner_b);
    verify();
    return 0;
  }
  for (u64 h = 1; h <= height; h++) add_empty(h, miner_a);
  Step* genesis = chain_step(&chain, 0);
  assert((genesis && genesis->kept) == !expired);
  printf("limits BACK=%u HOLD=%llu branch_depth=%llu cells=%llu oldest_kept=%llu genesis_kept=%d\n",
         BACK, HOLD, height, chain_step(&chain, chain.best)->spent,
         chain_step(&chain, chain.best)->since, !expired);
  FILE* f = fopen(argv[3], "rb");
  assert(f);
  u64 size;
  u8 body[BLOCK_BYTES];
  for (u64 h = 0; h <= height + 1; h++) {
    assert(fread(&size, 8, 1, f) == 1 && size == sizeof body);
    assert(fread(body, sizeof body, 1, f) == 1);
    if (h == 0) continue;  // Genesis is identical on both sides.
    t = ms();
    assert(chain_add(&chain, body, sizeof body, 1) == TOOK);
    if (h < height + 1) assert(state_get(chain.root, miner_a).coin != 0);
  }
  printf("switch_ms %.3f\n", ms() - t);
  assert(fgetc(f) == EOF);
  fclose(f);
  verify();
}
