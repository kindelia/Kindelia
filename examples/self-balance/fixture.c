// Offline signed blocks. The seed and synthetic chain are public test data.
#define main kindelia_cli_main
#include "kindelia.c"
#undef main
#include <assert.h>

// The Bend replay includes this allowance in its cumulative link work.
#define REPLAY_HOLD_WORK 2304

static Chain chain;
// Keep the replay's work column independent of the C node's retention counter.
// One transaction per fixture block; chain_add leaves its final FUEL here.
static u64 trace_work;
static Hash secret(u32 n) { return wallet_nth((Hash){{42}}, n); }
static Hash payer, a, b, child, sink = {{99}}, miner = {{123}};

static void show_address(Hash addr) {
  printf("(%llu,%llu,%llu,%llu)\n",hash_numb(addr,0),hash_numb(addr,1),
         hash_numb(addr,2),hash_numb(addr,3));
}

static void entry(Hash addr) {
  Entry e = state_get(chain.root,addr);
  printf(" %llu",e.coin);
  if (e.kind == CONT) {
    book_new();
    FUEL = ~0ULL;
    assert(book_reach(e.kindelia_cli_main));
    Val held = e.stat;
    assert(!val_side(&held,type_stat(e.kindelia_cli_main)));
    printf("/%llu", held);
  }
}

static void block_at(u32 height) {
  Bytes raw = {0};
  Hash parent = height ? chain.links[chain.best].hash : (Hash){{0}};
  bytes_push_hash(&raw, parent);
  bytes_push_u64(&raw, START + BLOCK_TIME * height);
  bytes_push_u64(&raw, 0);
  bytes_push_hash(&raw, height == 0 ? payer : height == 9 ? b : miner);
  bytes_push_u64(&raw, height != 0);
  Tx t = {0};
  if (height) {
    char path[32]; snprintf(path,sizeof(path),"%u.act",height);
    FILE *f = fopen(path,"rb"); assert(f);
    char buffer[16384]; size_t n = fread(buffer,1,sizeof buffer,f);
    assert(n && feof(f)); fclose(f);
    Bytes action = {0}; bytes_push(&action,buffer,n);
    char *body;
    if (buffer[0]=='!') {
      body = strndup(buffer+1,n-1);
    } else {
      Bytes source = {0};
      bytes_print(&source,"%s",BODY_HEAD);
      bytes_push(&source,action.data,action.size);
      bytes_print(&source,"%s",BODY_TAIL);
      bytes_push(&source,"",1);
      body = (char*)source.data;
    }
    bytes_free(&action);
    t = (Tx){.from=payer,.next=sign_key(secret(height)),.fees=9,
             .work=1<<22,.size=16384,.body=(u8*)body,.body_size=strlen(body)};
    char budget[32]; snprintf(budget,sizeof(budget),"%u.work",height);
    FILE *w=fopen(budget,"r");
    if (w) { assert(fscanf(w,"%llu",&t.work)==1); fclose(w); }
    tx_sign(&t,secret(height-1)); tx_push(&raw,&t);
    assert(tx_bytes(&t) <= t.size);
  }
  char path[32]; snprintf(path,sizeof(path),"%u.raw",height);
  FILE *f=fopen(path,"wb"); assert(f && fwrite(raw.data,1,raw.size,f)==raw.size); fclose(f);
  // The C block store does not retain per-transaction diagnostics. Observe
  // the same signed transaction on the parent, then restore the Book and
  // arena before admitting the block through the unmodified chain path.
  char why[160] = "";
  u64 work = 0;
  if (height) {
    Val root = chain.root;
    Mark mark = book_mark();
    Hash key;
    assert(tx_open(&t, &key) && tx_apply(&root, &t, key, height, why));
    work = t.work - FUEL;
    book_undo(mark);
  }
  struct timespec start, end;
  clock_gettime(CLOCK_MONOTONIC, &start);
  assert(chain_add(&chain,raw.data,raw.size,1)==TOOK);
  clock_gettime(CLOCK_MONOTONIC, &end);
  if (height == 6 && getenv("MEASURE_BLOCK")) {
    double ms = 1000.0*(end.tv_sec-start.tv_sec) + 1e-6*(end.tv_nsec-start.tv_nsec);
    fprintf(stderr,"%.3f\n",ms);
  }
  assert(chain.best==height && !chain.links[height].bad);
  if (height) assert(hash_same(state_get(chain.root,payer).key,t.next));
  trace_work += work
                + (height ? 2 : 1) * 520 * REPLAY_HOLD_WORK;
  printf("%u %llu",height,trace_work);
  entry(payer); entry(a); entry(b); entry(child); entry(sink);
  printf(" %s %s\n",hash_text(state_get(chain.root,payer).key),*why ? why : "ok");
  bytes_free(&raw); free((void*)t.body);
}

int main(int argc,char **argv) {
  assert(argc==2); START=1000; LEVEL=0; vm_init();
  payer=sign_key(secret(0)); a=hash_with(payer,1); b=hash_with(payer,2); child=hash_with(payer,3);
#ifdef CHECK_BALANCE
  if (!strcmp(argv[1],"u64")) {
    u32 ext = type_new(SUM,TYPE_ACTN,TYPE_UNIT);
    u32 ret = type_new(SUM,type_new(AND,TYPE_UNIT,TYPE_DATA),type_new(AND,ext,TYPE_UNIT));
    Call calls[2] = {{0}};
    calls[1].retn = ret;
    Exec e = {.calls=calls,.depth=2};
    FUEL = 77;
    u64 amounts[] = {0,1,1ULL<<63,~0ULL};
    for (size_t i=0; i<sizeof amounts/sizeof *amounts; ++i) {
      calls[1].coin=amounts[i];
      Val reply, n;
      assert(exec_actn(&e,val_sign(UNIT,TYPE_UNIT,1),&reply)==ANSWER);
      assert(val_side(&reply,TYPE_DATA)); val_open(reply,&n,&reply);
      assert(n==amounts[i] && !val_side(&reply,TYPE_DATA));
      assert(FUEL==77 && calls[1].coin==n);
    }
    puts("C frame passed 0, 1, 2^63, 2^64-1; no map or action surcharge");
    return 0;
  }
#endif
  if (!strcmp(argv[1],"addresses")) {
    show_address(payer); show_address(a); show_address(b); show_address(child); show_address(sink); return 0;
  }
  chain_init(&chain,NULL);
  for(u32 h=0;h<=(u32)atoi(argv[1]);h++) block_at(h);
}
