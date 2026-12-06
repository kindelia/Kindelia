#define main kindelia_cli_main
#include "kindelia.c"
#undef main
#include <assert.h>
#include <time.h>
static u64 read_le(const u8 *p) {
  u64 x=0;
  for (u32 i=0;i<8;i++) x|=(u64)p[i]<<(8*i);
  return x;
}
static u64 tick(void) {
  struct timespec t;
  if (clock_gettime(CLOCK_MONOTONIC,&t)) abort();
  return (u64)t.tv_sec*1000000000 + t.tv_nsec;
}
int main(int argc,char **argv) {
  assert(argc==2);
  FILE *f=fopen(argv[1],"rb");
  assert(f);
  START = 1000;
  LEVEL = 0;
  vm_init();
  Chain c;
  chain_init(&c,NULL);
  u8 head[8];
  while (fread(head,1,8,f)==8) {
    u64 n=read_le(head);
    assert(n>=120 && n<=16504);
    u8 *p=malloc(n);
    assert(p && fread(p,1,n,f)==n);
    u64 count=read_le(p+112);
    assert(count<=512 && fseek(f,32*count,SEEK_CUR)==0);
    u64 a=tick();
    u32 rc=chain_add(&c,p,n,1);
    u64 b=tick();
    assert(rc==TOOK);
    u32 last=c.size-1;
    printf("ms %.6f\n",(b-a)/1000000.0);
    printf("trace add %llu %u %s %s %s %s\n",c.end,c.links[last].bad,
      hash_text(c.links[last].hash),hash_text(c.links[c.best].hash),
      hash_text(state_root_hash(c.root)),hash_text(state_book_hash()));
    printf("shape %llu %llu\n",n,count);
    free(p);
  }
  assert(feof(f));
  fclose(f);
}
