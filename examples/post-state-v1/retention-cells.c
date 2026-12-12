// Offline post-state diagnostic across the production C HOLD boundary.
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
  book_undo(mark);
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
#include <inttypes.h>
#include <sys/resource.h>

static Chain ch;
static const Hash zero = {{0}}, miner = {{17}}, winner = {{39}};
static const u64 SALT = 9001;
static const u64 CP = 128;

static Hash secret(u64 n) {
  char buf[80];
  int len = snprintf(buf,sizeof buf,"hold-retention-fixture/%llu",n);
  return hash_of((const u8*)buf,len);
}

static double nowms(void) {
  struct timespec t;
  assert(clock_gettime(CLOCK_MONOTONIC,&t)==0);
  return 1000.0*t.tv_sec + 1e-6*t.tv_nsec;
}

static Hash make(Hash prev, u64 h, Hash producer, u64 nonce, Tx *tx) {
  Hash got = append(&ch,prev,h,nonce,producer,tx);
  if (tx) {
    const char *why = ch.near[h % KEEP].why[0];
    if (*why) die("height %llu: %s",h,why);
  }
  assert(hash_same(ch.links[ch.best].hash,got));
  return got;
}

static Tx order(Hash payer, u64 sequence, const char *action) {
  Bytes a = {0};
  bytes_print(&a,"%s",action);
  char *body=wallet_body(&a);
  bytes_free(&a);
  Tx tx={.from=payer,.next=sign_key(secret(sequence+1)),.fees=0,
    .work=1ull<<28,.size=BLOCK_SIZE,.body=(const u8*)body,.body_size=strlen(body)};
  tx_sign(&tx,secret(sequence));
  return tx;
}

static Hash prefix(Hash payer, const char *source) {
  Hash tip=make(zero,0,payer,0,NULL);
  unsigned index=BOOK_LEN;
  Tx d=deployment(payer,secret(0),sign_key(secret(1)),source);
  tip=make(tip,1,miner,0,&d); free((void*)d.body);
  assert(BOOK_LEN >= index+2);
  char action[150];
  snprintf(action,sizeof action,"+-(%u, %u, %llu, -$)",BOOK_LEN-1,BOOK_LEN-3,SALT);
  Tx install=order(payer,1,action);
  tip=make(tip,2,miner,0,&install); free((void*)install.body);
  assert(state_get(ch.root,hash_with(payer,SALT)).kind==CONT);
  for(u64 h=3;h<=CP;h++) tip=make(tip,h,miner,0,NULL);
  return tip;
}

static void final(Hash payer) {
  const Hash adr=hash_with(payer,SALT);
  assert(state_get(ch.root,adr).kind==CONT);
  Block b=chain_block(&ch,ch.best);
  assert(hash_same(state_commit(ch.root),b.post_state));
  u8 head[HEAD_BYTES];
  block_head(b.data,b.size,head);
  assert(hash_same(head_hash(head),ch.links[ch.best].hash));
  StateProof proof = state_prove(ch.root,adr);
  assert(block_verify_state(head, block_tx_root(b.data,b.size),
    state_root_hash(ch.root), state_book_hash(),adr,&proof));
  printf("final %llu %s %s %s\n",ch.links[ch.best].height,
    hash_text(ch.links[ch.best].hash),hash_text(b.post_state),hash_text(proof.entry));
  block_free(&b);
}

static double switch_ms;
static u64 switches;
static void feed(FILE *f,u64 h,u64 tip) {
  u64 n;
  u8 b[BLOCK_SIZE+HEAD_BYTES+128];
  assert(fread(&n,8,1,f)==1 && n<=sizeof b);
  assert(fread(b,n,1,f)==1);
  // The node's blocks file includes the precomputed key for each tx.
  Block blk;
  assert(block_read(b,n,&blk));
  u64 keys = blk.count*32;
  block_free(&blk);
  assert(fseek(f,keys,SEEK_CUR)==0);
  if(h>tip) {
    double t=nowms();
    u32 old_best=ch.best;
    assert(chain_add(&ch,b,n,1)==TOOK);
    if (old_best != ch.best) {
      switch_ms=nowms()-t; switches++;
      printf("switch_ms %.3f\n",switch_ms);
    }
  }
}

int main(int argc,char **argv) {
  assert(argc>=3);
  setvbuf(stdout,NULL,_IOLBF,0);
  START=1000; LEVEL=0; vm_init();
  double t=nowms();
  chain_init(&ch,argv[2]);
  Hash payer=sign_key(secret(0));
  if(!strcmp(argv[1],"restart")) {
    printf("restart_ms %.3f\n",nowms()-t); final(payer); return 0;
  }
  if(!strcmp(argv[1],"fork")) {
    assert(argc==6);
    struct rusage ru;
    if (getrusage(RUSAGE_SELF,&ru)==0) printf("incumbent_replay_ms %.3f peak_rss_kib=%ld\n",nowms()-t,ru.ru_maxrss);
    u64 old=strtoull(argv[4],NULL,10);
    Step* cp=chain_step(&ch,ch.line[CP]);
    Step* top=chain_step(&ch,ch.best);
    int kept = cp && cp->kept;
    printf("boundary height=%llu depth=%llu cells=%llu HOLD=%llu BACK=%u ancestor_kept=%d since=%llu\n",
      old,old-CP,top->spent-cp->spent,HOLD,BACK,kept,top->since);
    assert(ch.links[ch.best].height==old && old-CP<BACK);
    assert(kept==atoi(argv[5]));
    assert(kept == (top->spent-cp->spent<=HOLD));
    printf("incumbent "); final(payer);
    FILE *f=fopen(argv[3],"rb"); assert(f);
    double start_feed=nowms();
    for(u64 h=0;h<=old+1;h++) feed(f,h,CP);
    fclose(f);
    const double total=nowms()-start_feed;
    assert(switches==1);
    printf("challenger_total_ms %.3f preswitch_ms %.3f\n",total,total-switch_ms);
    if(getrusage(RUSAGE_SELF,&ru)==0) printf("combined_peak_rss_kib %ld\n",ru.ru_maxrss);
    assert(ch.links[ch.best].height==old+1);
    final(payer); return 0;
  }
  assert(argc>=4);
  int resume = !strcmp(argv[1],"resume");
  int challenge = !strcmp(argv[1],"challenge");
  Hash tip;
  u64 start_k=0;
  if(resume) {
    assert(ch.best != NOWHERE && ch.links[ch.best].height >= CP);
    start_k=ch.links[ch.best].height-CP;
    tip=ch.links[ch.best].hash;
    printf("resumed height=%llu startup_ms=%.3f\n",ch.links[ch.best].height,nowms()-t);
  } else {
    Bytes source=bytes_load(argv[3]); assert(source.data);
    tip=prefix(payer,(const char*)source.data); bytes_free(&source);
  }
  if(!strcmp(argv[1],"alt")) {
    assert(argc==5);
    u64 count=strtoull(argv[4],NULL,10);
    for(u64 h=CP+1;h<=count;h++) tip=make(tip,h,winner,1,NULL);
    final(payer); return 0;
  }
  assert(argc==5);
  u64 max = strtoull(argv[4],NULL,10);
  Hash addr=hash_with(payer,SALT); u64 words[4]; memcpy(words,addr.byte,32);
  u64 start_spent = chain_step(&ch,ch.line[CP])->spent;
  for(u64 k=start_k;k<max;k++) {
    u64 h=CP+1+k, leaves=256+256*k;
    // Keep each update within BLOCK_WORK under the current NanoBend costs.
    const u64 max_leaves = 32768;
    if (leaves > max_leaves) leaves = max_leaves;
    if(challenge && (k+1==max || k+2==max)) leaves=leaves*3/4;
    char action[220];
    snprintf(action,sizeof action,"++-((%llu,%llu,%llu,%llu),0,+(%llu,-$))",
      words[0],words[1],words[2],words[3],leaves);
    Tx tx=order(payer,k+2,action);
    tip=make(tip,h,challenge?winner:miner,challenge?1:0,&tx);
    free((void*)tx.body);
    Step *last=chain_step(&ch,ch.best);
    if (k<3 || h%64==0 || last->spent-start_spent>HOLD) printf("grow height=%llu leaves=%llu cells=%llu since=%llu elapsed_ms=%.3f\n",h,leaves,last->spent-start_spent,last->since,nowms()-t);
    assert(ch.links[ch.best].height-CP < BACK);
    if(!challenge && last->spent-start_spent>HOLD) {
      printf("crossed height=%llu\n",h); return 0;
    }
  }
  if(challenge) {
    Step *last=chain_step(&ch,ch.best);
    printf("challenger_cells %llu\n",last->spent-start_spent);
    final(payer);
  } else puts("did_not_cross");
}
