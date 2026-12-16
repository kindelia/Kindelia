// Generate a valid, synthetic, payments fixture reserving the full block size. No network I/O.
#define main kindelia_command
#include "kindelia.c"
#undef main
#include <assert.h>

static Chain chain;
static const Hash miner = {{85}};
static const u64 fee = 7;

static Hash secret(unsigned account, unsigned sequence) {
  char label[96];
  snprintf(label, sizeof label, "offline/full-block/payments/%u/%u", account, sequence);
  return hash_of((const u8*)label, strlen(label));
}

static Hash account_key(unsigned account, unsigned sequence) {
  return sign_key(secret(account, sequence));
}

static Hash beneficiary(unsigned i) { return (Hash){{(u8)(149 * (i + 1))}}; }

static Tx signed_order(unsigned who, unsigned seq, u64 size, const char *body) {
  Tx t = {.from=account_key(who,0), .next=account_key(who,seq+1), .fees=fee,
          .work=4194304, .size=size, .body=(const u8*)body, .body_size=strlen(body)};
  tx_sign(&t, secret(who,seq));
  Bytes wire = {0};
  tx_push(&wire,&t);
  t.hash = hash_of(wire.data,wire.size);
  bytes_free(&wire);
  return t;
}

// Build the same logical block in each wire format. Prefixes are accepted by
// the validator, so all accounts and Book entries have normal chain provenance.
static void make_block(Hash reward, Tx *orders, u32 count) {
  Bytes wire = {0};
  u64 height = chain.size;
  Hash prev = height ? chain.links[chain.best].hash : (Hash){{0}};
  bytes_push_hash(&wire,prev);
  bytes_push_u64(&wire, START+BLOCK_TIME*height);
  bytes_push_u64(&wire, 0);
  bytes_push_hash(&wire, reward);
  Val original = chain.root;
  Mark mark = book_mark();
  u64 fees = 0;
  for (u32 i = 0; i < count; i++) {
    char why[160];
    Hash key;
    assert(tx_open(orders+i,&key));
    if (!tx_apply(&chain.root,orders+i,key,height,why) || *why)
      die("candidate at %llu: %s",height,why);
    fees += orders[i].fees;
  }
#ifdef KIND_POST_STATE_V1
  Val rewarded = chain_credit_miner(chain.root,reward,height,fees);
  bytes_push_hash(&wire,state_commit(rewarded));
  heap_back();
#endif
  chain.root = original;
  book_undo(mark);
  bytes_push_u64(&wire,count);
  for (u32 i = 0; i < count; i++) tx_push(&wire,orders+i);
  assert(chain_add(&chain,wire.data,wire.size,0) == TOOK && chain.best == height);
  assert(!chain.links[height].bad && chain.at == chain.best);
  bytes_free(&wire);
}

int main(int argc,char **argv) {
  assert(argc==3);
  START=1000;
  LEVEL=0;
  vm_init();
  chain_init(&chain,argv[1]);

  make_block(account_key(0,0),NULL,0);
  for (unsigned i=1; i<=32; i++) make_block((Hash){{(u8)i,1}},NULL,0);
  for (unsigned i=0; i<4; i++) make_block(beneficiary(i),NULL,0);

  Bytes program = bytes_load(argv[2]);
  char *body = (char*)program.data;
  assert(body);
  u32 count = BLOCK_SIZE / (TX_BYTES + strlen(body) + 16 * LEAST_ROOM);
  assert(count > 0 && count <= 8);
  Tx orders[8];
  for (unsigned i=0; i<count; i++) {
    u64 size = BLOCK_SIZE / count + (i < BLOCK_SIZE % count);
    orders[i]=signed_order(0,i,size,body);
  }
  make_block(miner,orders,count);
  make_block(miner,NULL,0);
  bytes_free(&program);
}
