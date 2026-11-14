/* Compile twice: -DC68MT_BENCH for the parallel engine, without it for C68. */
#ifdef C68MT_BENCH
#include "backend_68mt.c"
static const struct robdd_backend *backend=&backend_68mt;
static void *leaf(uint64_t bits) { mt_enter(); void *p=mt_box(mt_table(bits)); mt_leave(); return p; }
#else
#include "backend_68.c"
static const struct robdd_backend *backend=&backend_68;
static void *leaf(uint64_t bits) { robdd *p=malloc(sizeof(*p)); if(p) *p=robdd_of_table(bits); return p; }
#endif
static uint64_t random_state=123456789;
static uint64_t next_random(void) {
  random_state^=random_state<<13; random_state^=random_state>>7; random_state^=random_state<<17; return random_state;
}
static uint64_t bench_now_ns(void) {
  struct timespec t; clock_gettime(CLOCK_MONOTONIC,&t);
  return (uint64_t)t.tv_sec*UINT64_C(1000000000)+t.tv_nsec;
}
int main(int argc,char **argv) {
  unsigned workers=argc>1 ? (unsigned)atoi(argv[1]) : 1;
  unsigned width=argc>2 ? (unsigned)atoi(argv[2]) : 128;
  unsigned depth=argc>3 ? (unsigned)atoi(argv[3]) : 24;
  unsigned operation=argc>4 ? (unsigned)atoi(argv[4]) : 0;
  unsigned segments=argc>5 ? (unsigned)atoi(argv[5]) : 256;
  unsigned operands=argc>6 ? (unsigned)atoi(argv[6]) : 4;
  unsigned prefix=argc>7 ? (unsigned)atoi(argv[7]) : 0;
#ifdef C68MT_BENCH
  if(backend_68mt_init(workers,segments)) return 2;
#else
  init_terminals();
#endif
  if(width<16 || width>1024 || depth<14 || depth>64 || prefix>64-depth || !operands || operands>1024) return 2;
  void **layer=calloc(width,sizeof(*layer)),**next=calloc(width,sizeof(*next));
  if(!layer || !next) return 2;
  for(unsigned i=0;i<width;i++) if(!(layer[i]=leaf(next_random()))) return 3;
  for(unsigned v=6;v<depth;v++) {
    for(unsigned i=0;i<width;i++) {
      void *inverse=backend->negate(layer[next_random()%width]); if(!inverse) return 3;
      next[i]=backend->node(v,layer[next_random()%width],inverse); backend->release(inverse);
      if(!next[i]) return 3;
    }
    for(unsigned i=0;i<width;i++) { backend->release(layer[i]); layer[i]=next[i]; }
  }
  /* A shared one-sided prefix pushes the actual AND work below the former
     split depth. Default zero preserves every existing benchmark invocation. */
  void *zero=backend->constant(0); if(!zero) return 3;
  for(unsigned v=depth;v<depth+prefix;v++) for(unsigned i=0;i<width;i++) {
    void *wrapped=backend->node(v,layer[i],zero); if(!wrapped) return 3;
    backend->release(layer[i]); layer[i]=wrapped;
  }
  backend->release(zero); depth+=prefix;
  const void **items=calloc(operands,sizeof(*items)); if(!items) return 2;
  struct timespec begin,end; clock_gettime(CLOCK_MONOTONIC,&begin);
  uint64_t checksum=0,apply_ns=0; int vars[256];
  for(unsigned i=0;i<depth;i++) vars[i]=(int)(depth-i-1);
  int quantified[]={0,6,10,14};
  for(unsigned i=0;i<8;i++) {
    void *result; uint64_t apply_started=bench_now_ns();
    if(operation==1) {
      for(unsigned j=0;j<operands;j++) items[j]=layer[(i+j)%width];
      result=backend->multi_conjunction(items,operands);
    }
    else if(operation==2) result=backend->and_exists(layer[i],layer[i+1],quantified,4);
    else result=backend->conjunction(layer[i],layer[i+1]);
    apply_ns+=bench_now_ns()-apply_started;
    if(!result) return 3;
    uintptr_t count; if(backend->count(result,vars,depth,&count)!=COUNT_OK) return 4;
    checksum+=count; backend->release(result);
  }
  clock_gettime(CLOCK_MONOTONIC,&end);
  double seconds=(end.tv_sec-begin.tv_sec)+(end.tv_nsec-begin.tv_nsec)*1e-9;
  printf("{\"seconds\":%.9f,\"apply_seconds\":%.9f,\"checksum\":%llu,\"workers\":%u",seconds,apply_ns*1e-9,(unsigned long long)checksum,workers);
#ifdef C68MT_BENCH
  size_t n=backend_68mt_stats(NULL,0); uint64_t *s=calloc(n,sizeof(*s)); if(!s) return 3;
  backend_68mt_stats(s,n); unsigned busy=0; uint64_t cpu=0;
  for(unsigned i=0;i<workers;i++) { if(s[16+segments*16+i*2]) ++busy; cpu+=s[16+segments*16+i*2+1]; }
  printf(",\"tasks\":%llu,\"busy_workers\":%u,\"worker_cpu_seconds\":%.9f,\"memory_bytes\":%llu,\"peak_bytes\":%llu,\"gc\":%llu",(unsigned long long)s[9],busy,cpu*1e-9,(unsigned long long)s[0],(unsigned long long)s[1],(unsigned long long)s[4]);
  printf(",\"worker_details\":[");
  for(unsigned i=0;i<workers;i++) printf("%s{\"tasks\":%llu,\"cpu_seconds\":%.9f}",i?",":"",
    (unsigned long long)s[16+segments*16+i*2],s[16+segments*16+i*2+1]*1e-9);
  printf("]"); free(s);
#endif
  puts("}");
  for(unsigned i=0;i<width;i++) backend->release(layer[i]); free(layer); free(next); free(items);
  return 0;
}
