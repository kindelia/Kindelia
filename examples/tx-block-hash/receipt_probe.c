// Offline fixture. Takes no input from a peer and opens no network sockets.
#define main kindelia_cli_main
#include "kindelia.c"
#undef main
#include <assert.h>

static Hash append(Chain *chain, Hash parent, u64 height, u64 nonce, Hash miner, Tx *tx) {
  Bytes body = {0};
  bytes_push_hash(&body, parent);
  bytes_push_u64(&body, START + height);
  bytes_push_u64(&body, nonce);
  bytes_push_hash(&body, miner);
  bytes_push_u64(&body, tx != NULL);
  if (tx) tx_push(&body, tx);
  u8 header[HEAD_BYTES];
  block_head(body.data, body.size, header);
  Hash id = head_hash(header);
  assert(chain_add(chain, body.data, body.size, 1) == TOOK);
  fputs("wire ", stdout);
  for (u64 i = 0; i < body.size; i++) printf("%02x", body.data[i]);
  putchar('\n');
  bytes_free(&body);
  return id;
}

// Call the JSON handlers offline; no socket listener or peer.
static void receipt(Node* node, Tx* tx, const char* phase) {
  Bytes answer = {0};
  if (!http_tx(node, &answer, hash_text(tx->hash))) {
    printf("receipt %s null\n", phase);
  } else {
    printf("receipt %s %.*s\n", phase, (int)answer.size, answer.data);
  }
  bytes_free(&answer);
}

static void block_receipt(Node* node, Hash hash, const char* phase) {
  Bytes answer = {0};
  assert(http_block(node, &answer, hash_text(hash)));
  printf("block %s %.*s\n", phase, (int)answer.size, answer.data);
  bytes_free(&answer);
}

int main(void) {
  static Node node;
#define chain node.chain
  START = 1000;
  LEVEL = 0;
  vm_init();
  chain_init(&chain, NULL);
  Hash zero = {{0}}, producer = {{11}}, a = {{1}}, b = {{2}};
  Hash secret = hash_of((const u8 *)"fixture/0", 9);
  Hash next_secret = hash_of((const u8 *)"fixture/1", 9);
  Hash payer = sign_key(secret);
  // First leg executes before the second checks its inclusive height limit.
  // Failure of the second leg must undo the first transfer.
  const char *program =
    "B = ⊤ | ⊤;\n"
    "S = ⊤ | B;\n"
    "I = (S & @1) | (@2 & S);\n"
    "second : B → I = λ{+: λ$ +(++-((2,0,0,0),20,-$),++$)};\n"
    "main : S & @0 & U64 & U64 & @1 → I = λ! λ{\n"
    "-: λ$ λ-rest. +(++-((1,0,0,0),10,-$),+-$);\n"
    "+: λ{\n"
    "-: λ$ λ! λ-from. λ! λ-coin. λ! λh. λ-arg. second([h < 3]);\n"
    "+: λ$ λ-rest. -(-$,-$)\n"
    "}};\n";
  Tx tx = {.from = payer, .next = sign_key(next_secret), .fees = 7, .size = 2048,
           .work = 4194304, .body = (const u8 *)program, .body_size = strlen(program)};
  tx_sign(&tx, secret);
  Bytes raw = {0}; tx_push(&raw, &tx); tx.hash = hash_of(raw.data, raw.size); bytes_free(&raw);
  Hash common = append(&chain, zero, 0, 0, payer, NULL);
  Wait pending = {.tx = tx};
  node.pool = &pending;
  node.pool_size = 1;
  receipt(&node, &tx, "pending");
  node.pool_size = 0;
  node.pool = NULL;
  receipt(&node, &tx, "missing");
  Hash live = append(&chain, common, 1, 1, producer, &tx);
  assert(hash_same(chain.links[chain.best].hash, live));
  const char *why = chain.near[1 % KEEP].why[0];
  if (*why) fprintf(stderr, "A1: %s\n", why);
  assert(!*why);
  assert(state_get(chain.root, a).coin == 10 && state_get(chain.root, b).coin == 20);
  assert(state_get(chain.root, payer).coin == block_reward(0) - 37);
  printf("A1 tx_bytes=%llu size=%llu work_limit=%llu legs=10,20 fee=7 rotated=%u\n",
         tx_bytes(&tx), tx.size, tx.work, hash_same(state_get(chain.root, payer).key, tx.next));
  assert(hash_same(state_get(chain.root, payer).key, tx.next));
  receipt(&node, &tx, "A1");
  block_receipt(&node, live, "A1");
  Hash rival = append(&chain, common, 1, 2, producer, NULL);
  Hash tip = append(&chain, rival, 2, 2, producer, NULL);
  assert(hash_same(chain.links[chain.best].hash, tip));
  assert(state_get(chain.root, a).kind == NONE && state_get(chain.root, b).kind == NONE);
  assert(state_get(chain.root, payer).coin == block_reward(0));
  assert(hash_same(state_get(chain.root, payer).key, payer));
  puts("B2 reorg depth=1 legs=0,0 original_fee_restored=7 original_key_restored=1");
  receipt(&node, &tx, "B2");
  Hash late = tip = append(&chain, tip, 3, 2, producer, &tx); // byte-identical signed body
  assert(hash_same(chain.links[chain.best].hash, tip));
  why = chain.near[3 % KEEP].why[0];
  assert(*why && chain.near[3 % KEEP].block.count == 1);
  assert(state_get(chain.root, a).kind == NONE && state_get(chain.root, b).kind == NONE);
  assert(state_get(chain.root, payer).coin == block_reward(0) - 7);
  assert(hash_same(state_get(chain.root, payer).key, tx.next));
  printf("B3 same_tx_included=1 execution_failed=1 legs=0,0 fee=7 rotated=1 why=%s\n", why);
  for (int h = 4; h <= 5; h++) tip = append(&chain, tip, h, 2, producer, NULL);
  assert(hash_same(chain.links[chain.best].hash, tip));
  assert(chain.links[chain.best].height == 5 && state_get(chain.root, a).kind == NONE);
  puts("B5 two_descendants=1 canonical_effect=failed");
  receipt(&node, &tx, "B5");
  block_receipt(&node, late, "B5");
  block_receipt(&node, live, "orphan");
  return 0;
}
