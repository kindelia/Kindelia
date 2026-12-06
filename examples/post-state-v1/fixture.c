// Offline fixture. Takes no input from a peer and opens no network sockets.
#define main kindelia_cli_main
#include "kindelia.c"
#undef main
#include <assert.h>

static int parity;

static void trace(Chain *chain, const char *phase) {
  u32 index = chain->size - 1;
  printf("trace %s %llu %u %s %s %s %s\n", phase, chain->end,
         chain->links[index].bad, hash_text(chain->links[index].hash),
         hash_text(chain->links[chain->best].hash),
         hash_text(state_root_hash(chain->root)), hash_text(state_book_hash()));
}

static Hash append_claim(Chain *chain, Hash parent, u64 height, u64 nonce, Hash miner, Tx *tx, int wrong) {
  Bytes body = {0};
  bytes_push_hash(&body, parent);
  bytes_push_u64(&body, START + height);
  bytes_push_u64(&body, nonce);
  bytes_push_hash(&body, miner);
  u32 at = hash_zero(parent) ? NOWHERE : chain_find(chain, parent);
  assert(chain_stand(chain, at));
  Val prior = val_hold(chain->root);
  Mark mark = book_mark();
  u64 fees = tx ? tx->fees : 0;
  char why[sizeof ((Near*)0)->why[0]];
  if (tx) assert(tx_apply(&chain->root, tx, tx_key(tx), height, why));
  Val rewarded = chain_credit_miner(chain->root, miner, height, fees);
  Hash post = state_commit(rewarded);
  heap_back();
  val_lose(chain->root);
  chain->root = prior;
  vm_undo(mark);
  if (wrong) post.byte[0] ^= 1;
  bytes_push_hash(&body, post);
  bytes_push_u64(&body, tx != NULL);
  if (tx) tx_push(&body, tx);
  u8 header[HEAD_BYTES];
  block_head(body.data, body.size, header);
  Hash id = head_hash(header);
  assert(chain_add(chain, body.data, body.size, 1) == TOOK);
  assert(chain_stand(chain, chain->best));
  if (hash_same(chain->links[chain->best].hash, id)) {
    assert(hash_same(post, state_commit(chain->root)));
  }
  if (parity) trace(chain, "add");
  bytes_free(&body);
  return id;
}

static Hash append(Chain *chain, Hash parent, u64 height, u64 nonce, Hash miner, Tx *tx) {
  return append_claim(chain, parent, height, nonce, miner, tx, 0);
}

// Wallet Defn action, including the final zero padding of its last U64.
static Tx deployment(Hash payer, Hash secret, Hash next, const char *source) {
  Bytes action = {0};
  bytes_print(&action, "-");
  size_t length = strlen(source), words = (length + 7) / 8;
  for (size_t i = 0; i < words; ++i) {
    u64 n = 0;
    for (size_t j = 0; j < 8 && i * 8 + j < length; ++j)
      n |= (u64)(u8)source[i * 8 + j] << (8 * j);
    bytes_print(&action, "+(0x%llx,", n);
  }
  bytes_print(&action, "-$");
  for (size_t i = 0; i < words; ++i) bytes_print(&action, ")");
  char *body = wallet_body(&action);
  bytes_free(&action);
  Tx tx = {.from = payer, .next = next, .fees = 9, .size = 4096, .work = 4194304,
           .body = (const u8 *)body, .body_size = strlen(body)};
  tx_sign(&tx, secret);
  return tx;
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

static void offline_window(Node* node, Hash tip, u64 first, Hash producer, Tx* tx) {
  Bytes answer = {0};
  for (u64 h = first; h < first + KEEP + 1; h++) {
    tip = append(&node->chain, tip, h, 2, producer, NULL);
  }
  assert(!http_tx(node, &answer, hash_text(tx->hash)));
  bytes_free(&answer);
}
int main(int argc, char **argv) {
  parity = argc == 3 && !strcmp(argv[1], "parity");
  int restart = argc == 3 && !strcmp(argv[1], "restart");
  static Node node;
#define chain node.chain
  START = 1000;
  LEVEL = 0;
  vm_init();
  chain_init(&chain, parity || restart ? argv[2] : NULL);
  if (restart) {
    assert(chain.best != NOWHERE);
    trace(&chain, "restart");
    return 0;
  }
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
  Hash live = append(&chain, common, 1, 1, producer, &tx);
  assert(hash_same(chain.links[chain.best].hash, live));
  Hash paid_root = state_root_hash(chain.root);
  StateProof paid_proof = state_prove(chain.root, a);
  assert(paid_proof.leaf && hash_same(paid_proof.addr, a));
  assert(state_verify(paid_root, a, &paid_proof));
  Val paid_leaf = map_near(chain.root, a);
  assert(paid_leaf && hash_same(val_see_hash(val_fst(paid_leaf)), a));
  assert(hash_same(paid_proof.entry, state_hash_entry(val_snd(paid_leaf))));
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
  if (argc > 1 && !parity) {
    offline_window(&node, live, 2, producer, &tx);
    assert(state_get(chain.root, a).coin == 10 && state_get(chain.root, b).coin == 20);
    assert(hash_same(state_get(chain.root, payer).key, tx.next));
    StateProof proof = state_prove(chain.root, a);
    assert(proof.leaf && hash_same(proof.addr, a));
    const Block* last = &chain.near[chain.links[chain.best].height % KEEP].block;
    u8 accepted_head[HEAD_BYTES];
    block_head(last->data, last->size, accepted_head);
    assert(hash_same(head_hash(accepted_head), chain.links[chain.best].hash));
    assert(block_verify_state(accepted_head, block_tx_root(last->data, last->size),
                             state_root_hash(chain.root), state_book_hash(), a, &proof));
    printf("return_paid head=%llu recent_tx=missing recipient_coins=10,20 rotated=1\n",chain.links[chain.best].height);
    return 0;
  }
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
  if (parity) {
    Hash third = hash_of((const u8 *)"fixture/2", 9);
    Tx deploy = deployment(payer, next_secret, sign_key(third), "first : U64 = 7;\n");
    Hash before = state_commit(chain.root);
    Hash wrong = append_claim(&chain, tip, 4, 2, producer, &deploy, 1);
    assert(chain.links[chain_find(&chain, wrong)].bad);
    assert(hash_same(chain.links[chain.best].hash, tip));
    assert(hash_same(before, state_commit(chain.root)));
    u32 files = FILES_LEN;
    tip = append(&chain, tip, 4, 2, producer, &deploy);
    assert(FILES_LEN == files + 1);
    free((void *)deploy.body);
    Hash fork = tip;
    Hash one_file = state_book_hash();
    deploy = deployment(payer, third, payer, "second_file : U64 = 12;\n");
    tip = append(&chain, tip, 5, 2, producer, &deploy);
    assert(FILES_LEN == files + 2 && hash_same(tip, chain.links[chain.best].hash));
    free((void *)deploy.body);
    Hash side = append(&chain, fork, 5, 3, producer, NULL);
    tip = append(&chain, side, 6, 3, producer, NULL);
    assert(hash_same(chain.links[chain.best].hash, tip));
    assert(FILES_LEN == files + 1 && hash_same(one_file, state_book_hash()));
    // The longest stored path now ends in a wrong claim. Restart must
    // execute it, discard it and recover the same best valid parent.
    wrong = append_claim(&chain, tip, 7, 3, producer, NULL, 1);
    assert(chain.links[chain_find(&chain, wrong)].bad);
    assert(hash_same(chain.links[chain.best].hash, tip));
    return 0;
  }
  for (int h = 4; h <= 5; h++) tip = append(&chain, tip, h, 2, producer, NULL);
  assert(hash_same(chain.links[chain.best].hash, tip));
  assert(chain.links[chain.best].height == 5 && state_get(chain.root, a).kind == NONE);
  puts("B5 two_descendants=1 canonical_effect=failed");
  receipt(&node, &tx, "B5");
  block_receipt(&node, late, "B5");
  block_receipt(&node, live, "orphan");
  offline_window(&node, tip, 6, producer, &tx);
  assert(state_get(chain.root, a).kind == NONE && state_get(chain.root, b).kind == NONE);
  assert(hash_same(state_get(chain.root, payer).key, tx.next));
  Hash live_root = state_root_hash(chain.root);
  StateProof unpaid_proof = state_prove(chain.root, a);
  assert(!hash_same(unpaid_proof.addr, a));
  assert(state_verify(live_root, a, &unpaid_proof));
  const Block* last = &chain.near[chain.links[chain.best].height % KEEP].block;
  u8 accepted_head[HEAD_BYTES];
  block_head(last->data, last->size, accepted_head);
  Hash tx_root = block_tx_root(last->data, last->size);
  Hash book_root = state_book_hash();
  assert(hash_same(head_hash(accepted_head), chain.links[chain.best].hash));
  assert(block_verify_state(accepted_head, tx_root, live_root, book_root, a, &unpaid_proof));
  assert(!block_verify_state(accepted_head, tx_root, paid_root, book_root, a, &paid_proof));
  assert(!block_verify_state(accepted_head, zero, live_root, book_root, a, &unpaid_proof));
  assert(!state_verify(live_root, a, &paid_proof));
  assert(state_verify(paid_root, a, &paid_proof));
  puts("proof=paid_and_absent stale_proof_rejected_on_current_root=1");
  printf("return_failed head=%llu recent_tx=missing recipient_coins=0,0 rotated=1\n",chain.links[chain.best].height);
  // Encode an otherwise valid next block with a wrong claimed state.
  Bytes wrong = {0};
  bytes_push_hash(&wrong, chain.links[chain.best].hash);
  bytes_push_u64(&wrong, START + chain.links[chain.best].height + 1);
  bytes_push_u64(&wrong, 0);
  bytes_push_hash(&wrong, producer);
  bytes_push_hash(&wrong, zero);
  bytes_push_u64(&wrong, 0);
  Hash before = state_commit(chain.root);
  assert(chain_add(&chain, wrong.data, wrong.size, 1) == TOOK);
  u8 wrong_head[HEAD_BYTES];
  block_head(wrong.data, wrong.size, wrong_head);
  u32 wrong_id = chain_find(&chain, head_hash(wrong_head));
  assert(wrong_id != NOWHERE);
  assert(chain.links[wrong_id].bad && hash_same(before, state_commit(chain.root)));
  bytes_free(&wrong);
  puts("wrong_root=reject root_unchanged=1");
  Mark mark = book_mark();
  Hash book = state_book_hash();
  assert(vm_keep("post_state_canary : U64 = 7;\n"));
  assert(!hash_same(book, state_book_hash()));
  vm_undo(mark);
  assert(hash_same(book, state_book_hash()));
  puts("book_root=committed rollback_restores=1");
  return 0;
}
