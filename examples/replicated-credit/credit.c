// Synthetic keys and transport formats, for the fixture only.
#define main kindelia_cli_main
#include "kindelia.c"
#undef main
#include <assert.h>

static Hash seed(const char *label) {
  return hash_of((const u8 *)label, strlen(label));
}

static Hash address(const char *name) {
  return sign_key(seed(name));
}

static void copy_out(const void *data, size_t size) {
  if (fwrite(data, 1, size, stdout) != size) die("cannot write fixture output");
}

enum { CREDIT_FEE = 4096, CREDIT_AMOUNT = 10000 };

static void pay(const char *from, const char *next, Hash to, u64 amount) {
  Bytes action = {0}, raw = {0};
  bytes_print(&action, "++-(");
  bytes_print(&action, "(%llu, %llu, %llu, %llu)", hash_numb(to,0), hash_numb(to,1), hash_numb(to,2), hash_numb(to,3));
  bytes_print(&action, ",%llu,-$)", amount);
  Bytes source = {0};
  bytes_print(&source, "%s", BODY_HEAD);
  bytes_push(&source, action.data, action.size);
  bytes_print(&source, "%s", BODY_TAIL);
  bytes_push(&source, "", 1);
  char *body = (char*)source.data;
  Tx t = {.from = address(from), .next = address(next), .fees = CREDIT_FEE,
          .size = 3072, .work = 4194304, .body = (const u8 *)body, .body_size = strlen(body)};
  assert(t.fees >= fee_least(&t));
  tx_sign(&t, seed(from));
  tx_push(&raw, &t);
  copy_out(raw.data, raw.size);
}

static void mine(Node *n, u64 nonce, const char *order) {
  Chain *c = &n->chain;
  n->mine = c->best == NOWHERE ? address("issuer") : (Hash){{11}};
  n->mining = 1;
  if (order) {
    Bytes raw = bytes_load(order);
    if (!raw.data || !node_tx(n, raw.data, raw.size, NULL)) {
      fprintf(stderr, "order rejected: %s\n", n->why);
      exit(3);
    }
    bytes_free(&raw);
  }
  node_fill(n, c->best);
  assert(n->block_txns == (u32)(order != NULL));
  // Deterministic fixture clock and PoW; admit the full block.
  u64 time = START + BLOCK_TIME * node_height(n);
  if (getenv("CREDIT_TIME")) time = strtoull(getenv("CREDIT_TIME"), NULL, 10);
  memcpy(n->block.data + 32, &time, 8);
  Hash core = block_core(n->block.data, n->block.size);
  while (!diff_meets(n->diff, hash_with(core, nonce))) ++nonce;
  memcpy(n->block.data + 40, &nonce, 8);
  assert(chain_stand(c, c->best));
  assert(chain_add(c, n->block.data, n->block.size, 1) == TOOK);
  assert(c->best == c->size - 1 && !c->links[c->best].bad);
  copy_out(n->block.data, n->block.size);
}

static void opening(Chain *c, Hash addr) {
  assert(c->best != NOWHERE);
  Block b = chain_block(c, c->best);
  StateProof p = state_prove(c->root, addr);
  Entry e = state_get(c->root, addr);
  assert(e.kind == USER || e.kind == NONE);
  Bytes out = {0};
  bytes_push_hash(&out, block_tx_root(b.data, b.size));
  bytes_push_hash(&out, state_root_hash(c->root));
  bytes_push_hash(&out, state_book_hash());
  bytes_push_u64(&out, p.leaf);
  bytes_push_hash(&out, p.addr);
  bytes_push_hash(&out, p.entry);
  bytes_push_u64(&out, p.count);
  for (u32 i = 0; i < p.count; ++i) {
    bytes_push_u64(&out, p.hop[i].bit);
    bytes_push_hash(&out, p.hop[i].sibling);
  }
  if (e.kind == USER) {
    bytes_push_u64(&out, e.coin);
    bytes_push_hash(&out, e.key);
  }
  copy_out(out.data, out.size);
}

// The expected block ID is supplied by independent replay. The header and
// opening may both come from the mirror. Exit 2 means authentication failed.
static int verify(const char *pin, Hash addr, const char *expected, Hash expected_key) {
  Bytes head = bytes_load("header"), data = bytes_load("opening");
  Hash best;
  if (!hash_read(pin, &best) || head.size != HEAD_BYTES ||
      !hash_same(head_hash(head.data), best) || !data.data) return 2;
  Reader r = {data.data, data.size, 0};
  Hash txs = reader_hash(&r), tree = reader_hash(&r), book = reader_hash(&r);
  StateProof p = {0};
  u64 leaf = reader_u64(&r);
  p.addr = reader_hash(&r);
  p.entry = reader_hash(&r);
  u64 count = reader_u64(&r);
  if (r.bad || leaf > 1 || count > 256) return 2;
  p.leaf = (u32)leaf;
  p.count = (u32)count;
  for (u32 i = 0; i < p.count; ++i) {
    p.hop[i].bit = reader_u64(&r);
    p.hop[i].sibling = reader_hash(&r);
  }
  if (!block_verify_state(head.data, txs, tree, book, addr, &p)) return 2;
  if (p.leaf && hash_same(addr, p.addr)) {
    u64 coin = reader_u64(&r);
    Hash key = reader_hash(&r);
    Entry e = {.kind = USER, .key = key, .coin = coin};
    char amount[32];
    snprintf(amount, sizeof amount, "%llu", coin);
    if (strcmp(expected, amount) || !hash_same(key, expected_key) ||
        !hash_same(p.entry, state_hash_entry(entry_val(e)))) return 2;
  } else if (strcmp(expected, "absent")) {
    return 2;
  }
  return r.bad || r.size ? 2 : 0;
}

int main(int argc, char **argv) {
  if (argc < 2) return 1;
  START = 1000;
  LEVEL = getenv("CREDIT_LEVEL") ? strtoul(getenv("CREDIT_LEVEL"), NULL, 10) : 0;
  vm_init();
  const char *op = argv[1];
  if (!strcmp(op, "voucher")) { pay("issuer", "issuer/1", address("claimant"), CREDIT_AMOUNT); return 0; }
  if (!strcmp(op, "spend")) { pay("claimant", "claimant/1", address("payout"), CREDIT_AMOUNT - CREDIT_FEE); return 0; }
  if (!strcmp(op, "address") && argc == 3) { copy_out(address(argv[2]).byte, 32); return 0; }
  if (!strcmp(op, "verify") && argc == 6)
    return verify(argv[2], address(argv[3]), argv[4], address(argv[5]));
  Hash marker;
  if (!strcmp(op, "receipt") && argc == 3 && hash_read(argv[2], &marker)) {
    pay("payout", "payout/1", marker, 1);
    return 0;
  }
  static Node n;
  chain_init(&n.chain, ".");
  if (!strcmp(op, "mine") && (argc == 3 || argc == 4)) {
    mine(&n, strtoull(argv[2], NULL, 10), argc == 4 ? argv[3] : NULL);
  } else if (!strcmp(op, "add") && argc == 3) {
    Bytes b = bytes_load(argv[2]);
    assert(b.data && chain_add(&n.chain, b.data, b.size, 1) == TOOK);
    assert(!n.chain.links[n.chain.size - 1].bad);
  } else if (!strcmp(op, "marker-opening") && argc == 3 && hash_read(argv[2], &marker)) {
    opening(&n.chain, marker);
  } else if (!strcmp(op, "opening") && argc == 3) {
    opening(&n.chain, address(argv[2]));
  } else if (!strcmp(op, "header") && n.chain.best != NOWHERE) {
    u8 h[HEAD_BYTES];
    Block b = chain_block(&n.chain, n.chain.best);
    block_head(b.data, b.size, h);
    copy_out(h, sizeof h);
  } else return 1;
  return 0;
}
