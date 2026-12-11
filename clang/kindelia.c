// Kindelia
// ========
//
// The reference client, in C: one program, built from this file. USAGE
// says its commands. A wallet's command makes a Tx and gives it to a node
// at its peer port: without --size, the Tx asks for its own bytes and
// ASK_CELLS new cells; without --fee, it pays the pools' least fee. Each file beside
// this one is one type and what is done with it; they are read in this
// order, each after what it needs.

// Linux's C library declares strcasestr only when asked.
#define _GNU_SOURCE
#include <arpa/inet.h>
#include <errno.h>
#include <fcntl.h>
#include <libgen.h>
#include <netinet/in.h>
#include <sys/select.h>
#include <sys/socket.h>
#include <sys/stat.h>
#include <unistd.h>

#include "nanobend.c"
#include "bytes.c"
#include "hash.c"
#include "sign.c"
#include "vm.c"
#include "state.c"
#include "tx.c"
#include "exec.c"
#include "block.c"
#include "chain.c"
#include "net.c"
#include "node.c"
#if __has_include("explorer.c")
#include "explorer.c"
#endif

// The explorer's HTTP door, if explorer.c is built in (it says HTTP_DOOR);
// else none: a node needs none, a wallet speaks the peer port.
#ifndef HTTP_DOOR
static void http_init(Node* n, u32 port, u32 open) {}
static void http_wait(Node* n, fd_set* reads, fd_set* writes, int* top) {}
static void http_serve(Node* n, fd_set* reads, fd_set* writes) {}
#endif

// Types
// -----

// An option and its value. One that is OFF takes no value: given, it is ON.
typedef struct {
  const char* name;
  const char* value;
} Opt;

// A command's words that are no option, and each --peer.
typedef struct {
  char**       word;
  u32          size;
  const char** peer;
  u32          peers;
} Args;

// Constants
// ---------

static const char* USAGE =
  "kindelia node [--dir DIR] [--net START:LEVEL] [--port N] [--http N]\n"
  "              [--open] [--peer HOST:PORT].. [--mine ADDR]\n"
  "kindelia key [FILE]                      a wallet's address (made if new)\n"
  "kindelia send TO KI                      pays KI to the address TO\n"
  "kindelia deploy FILE.nb                  adds a file to the Book\n"
  "kindelia run FILE.nb                     a transaction with this body (a\n"
  "                                         contract is made and called so)\n"
  "the last four take [--wallet FILE] [--node HOST:PORT] [--fee UNITS]\n"
  "                   [--work N] [--size BYTES]\n";

static const char OFF[] = "";
static const char ON[]  = "1";

// A test network's first difficulty: about one block a second for one
// core. The real network's is 2^32, and its start a constant not yet set.
#define TEST_LEVEL 21

// The new cells that a Tx asks room for, without --size.
#define ASK_CELLS 256

// A body's type line, and its last step: Done.
static const char* BODY_HEAD =
  "S = ⊤ | ⊤;\n"
  "main : S & @0 & U64 & U64 & @1 → (S & @1) | (@2 & S) = λ! λ{\n"
  "  -: λ$ λ-x. +(";
static const char* BODY_TAIL =
  ", +$);\n"
  "  +: λ$ λ-x. -(-$, -$);\n"
  "};\n";

// Globals
// -------

static Opt OPTS[] = {
  {"--dir",    ".chain"},
  {"--net",    NULL},
  {"--port",   "42000"},
  {"--http",   "8420"},
  {"--open",   OFF},
  {"--peer",   NULL},
  {"--mine",   NULL},
  {"--wallet", "wallet.key"},
  {"--node",   "127.0.0.1:42000"},
  {"--fee",    NULL},
  {"--work",   "8388608"},
  {"--size",   NULL},
  {NULL,       NULL},
};

// Opt
// ---

static Opt* opt_find(const char* name) {
  Opt* o = OPTS;
  while (o->name && strcmp(o->name, name)) {
    o++;
  }
  return o;
}

static const char* opt_text(const char* name) {
  return opt_find(name)->value;
}

static u64 opt_numb(const char* name) {
  return strtoull(opt_text(name), NULL, 10);
}

static Args args_read(int argc, char** argv) {
  Args a = {malloc(argc * sizeof(char*)), 0, malloc(argc * sizeof(char*)), 0};
  for (int i = 2; i < argc; i++) {
    Opt* o = opt_find(argv[i]);
    if (strncmp(argv[i], "--", 2)) {
      a.word[a.size++] = argv[i];
    } else if (!o->name) {
      die("unknown option %s", argv[i]);
    } else if (o->value == OFF) {
      o->value = ON;
    } else if (++i == argc || !*argv[i]) {
      die("%s takes a value", o->name);
    } else {
      o->value = argv[i];
    }
    if (o == opt_find("--peer")) {
      a.peer[a.peers++] = o->value;
    }
  }
  return a;
}

// Node
// ----

// Reads a network: 1 if the size bytes at text are "START:LEVEL" and then
// `end`, byte for byte, as the two numbers print.
static u32 network_read(const char* text, u64 size, const char* end,
                        u64* start, u32* level) {
  char  same[64];
  char* colon;
  *start = strtoull(text, &colon, 10);
  *level = *colon == ':' ? (u32)strtoull(colon + 1, NULL, 10) : 0;
  u64 length = snprintf(same, sizeof same, "%llu:%u%s", *start, *level, end);
  return length == size && !memcmp(same, text, size);
}

// The network of a directory: its `net` file's; else --net's, or a new
// test network that starts now, written to the file. A file or a --net
// that is not a network, or a --net that is not the file's, ends the
// process, and no message says a byte of either.
static void node_network(void) {
  const char* dir = opt_text("--dir");
  const char* net = opt_text("--net");
  char  path[1024];
  char  text[64] = "";
  u64   start    = time_now();
  u32   level    = TEST_LEVEL;
  if (net && !network_read(net, strlen(net), "", &start, &level)) {
    die("--net takes a network: START:LEVEL");
  }
  dir_path(path, dir, "net");
  mkdir(dir, 0755);
  FILE* f = fopen(path, "r");
  if (f) {
    u64 size = fread(text, 1, sizeof text - 1, f);
    fclose(f);
    if (!network_read(text, size, "\n", &START, &LEVEL)) {
      die("the directory's net file is not a network");
    }
    if (net && (START != start || LEVEL != level)) {
      die("the directory is of the network %llu:%u", START, LEVEL);
    }
    return;
  }
  int fd = open(path, O_WRONLY | O_CREAT | O_EXCL, 0644);
  START  = start;
  LEVEL  = level;
  f      = fd < 0 ? NULL : fdopen(fd, "w");
  if (!f) {
    die("cannot read or make the directory's net file");
  }
  fprintf(f, "%llu:%u\n", START, LEVEL);
  fclose(f);
}

// Runs a node: forever. Every option is read before a file opens. The loop
// waits for a stream, or for the next tick; a node that mines does not
// wait, and tries nonces between turns.
static int node_run(Args* a) {
  static Node n;
  u32 http = port_read(opt_text("--http"));
  u32 port = port_read(opt_text("--port"));
  const char* mine = opt_text("--mine");
  for (u32 i = 0; i < a->peers; i++) {
    if (i == DIALS) {
      die("more than %u peers", DIALS);
    }
    if (!addr_read(a->peer[i], &n.fixed[i])) {
      die("no such peer: %s", a->peer[i]);
    }
    n.fixeds++;
  }
  if (mine && !hash_read(mine, &n.mine)) {
    die("--mine takes an address: 64 hex digits");
  }
  n.mining = mine != NULL;
  node_network();
  vm_init();
  chain_init(&n.chain, opt_text("--dir"));
  net_init(&n.net, port);
  signal(SIGPIPE, SIG_IGN);
  printf("network %llu:%u, %llu blocks, TCP %u\n", START, LEVEL,
         node_height(&n), port);
  http_init(&n, http, opt_text("--open") == ON);
  fflush(stdout);
  node_fill(&n, n.chain.best);
  for (u64 last = 0;;) {
    fd_set reads;
    fd_set writes;
    int    top  = 0;
    struct timeval wait = {0, n.mining ? 0 : 50000};
    FD_ZERO(&reads);
    FD_ZERO(&writes);
    node_wait(&n, &reads, &writes, &top);
    http_wait(&n, &reads, &writes, &top);
    if (select(top + 1, &reads, &writes, NULL, &wait) < 0) {
      FD_ZERO(&reads);
      FD_ZERO(&writes);
    }
    node_talk(&n, &reads, &writes);
    http_serve(&n, &reads, &writes);
    if (n.mining) {
      node_mine(&n);
    }
    if (time_now() != last) {
      last = time_now();
      node_tick(&n);
    }
  }
}

// Wallet
// ------

static Bytes wallet_file(const char* path) {
  Bytes file = bytes_load(path);
  if (!file.data) {
    die("cannot read %s", path);
  }
  return file;
}

// The node's stream (--node, its peer port), open once a command. Its
// hello names the network, which the wallet takes; the wallet says one
// back, as a peer that listens nowhere.
static int NODE = -1;

// Reads `size` bytes of the node's stream, or ends the process.
static void wallet_full(void* data, u64 size) {
  for (u64 got = 0; got < size;) {
    ssize_t more = read(NODE, (u8*)data + got, size - got);
    if (more <= 0) {
      die("the node hung up");
    }
    got += (u64)more;
  }
}

// The next message of this kind on the node's stream: its bytes, after a
// 0. Others (tips, blocks) are passed over.
static char* wallet_take(u8 kind) {
  for (;;) {
    u8  head[5];
    u32 size;
    wallet_full(head, 5);
    memcpy(&size, head + 1, 4);
    char* data = malloc((u64)size + 1);
    wallet_full(data, size);
    data[size] = 0;
    if (head[0] == kind) {
      return data;
    }
    free(data);
  }
}

// Sends a message of this kind on the node's stream.
static void wallet_put(u8 kind, const void* data, u64 size) {
  Bytes b    = {0};
  u32   head = (u32)size;
  bytes_push(&b, &kind, 1);
  bytes_push(&b, &head, 4);
  bytes_push(&b, data, size);
  if (write(NODE, b.data, b.size) != (ssize_t)b.size) {
    die("the node hung up");
  }
}

// Opens the node's stream, if it is not open, and takes the network.
static void wallet_node(void) {
  const char* node = opt_text("--node");
  Addr        addr;
  if (NODE >= 0) {
    return;
  }
  NODE = socket(AF_INET, SOCK_STREAM, 0);
  if (!addr_read(node, &addr)) {
    die("no such node: %s", node);
  }
  if (connect(NODE, (void*)&addr, sizeof addr)) {
    die("no node answers at %s", node);
  }
  u64* hello = (u64*)wallet_take('h');
  START = hello[0];
  LEVEL = (u32)hello[1];
  u64 mine[4] = {START, LEVEL, hash_numb(hash_random(), 0), 0};
  wallet_put('h', mine, sizeof mine);
}

// Asks the node a wallet's question ('w', its first byte `op`): the
// answer's lines.
static char* wallet_ask(u8 op, const void* data, u64 size) {
  Bytes q = {0};
  wallet_node();
  bytes_push(&q, &op, 1);
  bytes_push(&q, data, size);
  wallet_put('w', q.data, q.size);
  return wallet_take('w');
}

// The value of the line `name VALUE` that the node said.
static char* wallet_field(const char* said, const char* name) {
  u64 size = strlen(name);
  for (const char* at = said; at; at = strchr(at, '\n')) {
    at += *at == '\n';
    if (!strncmp(at, name, size) && at[size] == ' ') {
      return strndup(at + size + 1, strcspn(at + size + 1, "\n"));
    }
  }
  die("the node said: %s", said);
}

// The secret in a wallet's file, 64 hex digits, made if new. The node says
// which network the wallet is on: its secrets are of that network alone.
static Hash wallet_read(const char* path) {
  Hash  secret;
  char  hex[65] = "";
  FILE* f;
  wallet_node();
  f = fopen(path, "r");
  if (!f) {
    secret = hash_random();
    f      = fopen(path, "w");
    if (!f) {
      die("cannot make %s", path);
    }
    fprintf(f, "%s\n", hash_text(secret));
    fclose(f);
    chmod(path, 0600);
    return secret;
  }
  if (!fgets(hex, sizeof hex, f) || !hash_read(hex, &secret)) {
    die("%s is not a wallet", path);
  }
  fclose(f);
  return secret;
}

// The n-th secret of a wallet on its network: each signs one Tx, and one
// file is two accounts on two networks, never one secret signing twice.
static Hash wallet_nth(Hash wallet, u64 n) {
  Bytes b = {0};
  bytes_push_hash(&b, wallet);
  bytes_push_u64(&b, START);
  bytes_push_u64(&b, LEVEL);
  bytes_push_u64(&b, n);
  return hash_of(b.data, b.size);
}

// Gives a Tx to the node, and says the answer: 0 if it joined the pool.
static int wallet_give(const char* hex) {
  u64   size = strlen(hex) / 2;
  u8*   data = malloc(size + 1);
  char* said;
  if (!hex_read(hex, data, size)) {
    die("not hex: %s", hex);
  }
  said = wallet_ask('t', data, size);
  u32   ok   = *wallet_field(said, "ok") == '1';
  printf("%s %s (%s)\n", ok ? "sent" : "pending", wallet_field(said, "hash"),
         wallet_field(said, "why"));
  return !ok;
}

// The secret whose key is `key`, from `from` on (4,096 tried): its number.
static u64 wallet_find(Hash wallet, Hash key, u64 from, const char* path) {
  for (u64 n = from; n < from + 4096; n++) {
    if (hash_same(sign_key(wallet_nth(wallet, n)), key)) {
      return n;
    }
  }
  die("%s is not as it was written, or the account's key is none of this "
      "wallet's: nothing was signed", path);
}

// Signs a Tx of this body, asking room for `cells` new cells and at least
// `work`, with the wallet's next secret, and gives it. A secret signs once
// and no block is final: so the wallet keeps each Tx that it signs, for
// ever, in FILE.START.LEVEL.sent (its network's own), a line of hex each,
// on the disk before the Tx goes. A line holds no number: the Tx says
// which secret signed it (the key that its signature opens to), and the
// lines are in the order signed. A line that is no whole Tx, or that none
// of the wallet's secrets signed after the line before's, stops the
// wallet, and nothing is given: no damage lowers a secret's number. The
// line signed by the account's key on the chain and those after it wait
// for a block: each is given again, never signed anew; one of this body
// means this command was given before, and nothing is signed. The new Tx
// takes the secret after the last line's, or the chain's if later.
static int wallet_send(const char* body, u64 cells, u64 work) {
  Hash  wallet = wallet_read(opt_text("--wallet"));
  Hash  addr   = sign_key(wallet_nth(wallet, 0));
  Hash  key;
  char  path[1100];
  char* entry = wallet_ask('e', addr.byte, 32);
  if (strcmp(wallet_field(entry, "kind"), "account")) {
    die("the account %s has no coin yet", hash_text(addr));
  }
  hash_read(wallet_field(entry, "key"), &key);
  snprintf(path, sizeof path, "%s.%llu.%u.sent", opt_text("--wallet"), START,
           LEVEL);
  Bytes  file  = bytes_load(path);
  Tx*    kept  = malloc((file.size / 2 + 1) * sizeof *kept);
  char** hexes = malloc((file.size / 2 + 1) * sizeof *hexes);
  u64    count = 0;
  u64    nth   = 0;
  u64    from  = 0;
  u32    found = 0;
  for (char* at = (char*)file.data; at < (char*)file.data + file.size;
       count++) {
    char*  end  = memchr(at, '\n', (char*)file.data + file.size - at);
    u64    size = end ? (u64)(end - at) / 2 : 0;
    Reader r    = {malloc(size + 1), size, 0};
    Tx*    tx   = &kept[count];
    if (!size) {
      die("%s is not as it was written: nothing was signed", path);
    }
    *end = 0;
    Hash signer;
    if (!hex_read(at, (u8*)r.data, size) || !tx_read(&r, tx) || r.size
        || !tx_open(tx, &signer)) {
      die("%s is not as it was written: nothing was signed", path);
    }
    u32  next   = count && hash_same(kept[count - 1].next, signer);
    u64  after  = count ? nth + 1 : 0;
    nth = next ? after : wallet_find(wallet, signer, after, path);
    if (!found && hash_same(signer, key)) {
      from  = count;
      found = 1;
    }
    hexes[count] = at;
    at = end + 1;
  }
  if (found) {
    nth += 1;
  } else {
    nth  = wallet_find(wallet, key, count ? nth + 1 : 0, path);
    from = count;
  }
  u32 same = 0;
  for (u64 i = from; i < count; i++) {
    same |= kept[i].body_size == strlen(body)
         && !memcmp(kept[i].body, body, kept[i].body_size);
    wallet_give(hexes[i]);
  }
  if (same) {
    die("this is that transaction: nothing was signed");
  }
  u64 bytes = TX_BYTES + strlen(body);
  Tx  tx    = {.from = addr, .work = opt_numb("--work"), .body = (u8*)body};
  tx.work      = tx.work > work ? tx.work : work;
  tx.body_size = strlen(body);
  tx.size      = opt_text("--size") ? opt_numb("--size") : bytes + 16 * cells;
  if (tx.size < bytes || tx.size > BLOCK_SIZE || tx.work > BLOCK_WORK) {
    die("no block can hold this transaction: %llu bytes, size %llu, work %llu",
        bytes, tx.size, tx.work);
  }
  u64 least = (u64)fee_least(&tx);
  tx.fees = opt_text("--fee") ? opt_numb("--fee") : least;
  if (tx.fees < least) {
    die("no pool takes a fee under %llu: nothing was signed", least);
  }
  tx.next = sign_key(wallet_nth(wallet, nth + 1));
  tx_sign(&tx, wallet_nth(wallet, nth));
  Bytes b = {0};
  tx_push(&b, &tx);
  char* hex = malloc(2 * b.size + 1);
  hex_show(b.data, b.size, hex);
  FILE* f  = fopen(path, "a");
  int   fd = open(dirname(strdup(path)), O_RDONLY);
  if (!f || fprintf(f, "%s\n", hex) < 0 || fflush(f) || fsync(fileno(f))
      || fclose(f) || fd < 0 || fsync(fd)) {
    die("cannot write %s: nothing was sent", path);
  }
  return wallet_give(hex);
}

// A number of Ki, as "12" or "0.5", in units.
static u64 wallet_units(const char* ki) {
  char* dot;
  u64   units = strtoull(ki, &dot, 10) * KI;
  u64   place = KI / 10;
  for (dot += *dot == '.'; isdigit((u8)*dot); dot++, place /= 10) {
    units += (u64)(*dot - '0') * place;
  }
  return units;
}

// Main
// ----

// A command. Send and deploy sign a body that does one action (`actn`,
// as a program writes it), then is Done. A deploy asks room for its
// numbers' cells and ASK_CELLS more: a file that the Book refuses, or
// that needs more, loses its fee.
static int kindelia_run(int argc, char** argv) {
  Args  a    = args_read(argc, argv);
  char* verb = argc > 1 ? argv[1] : "";
  Bytes actn = {0};
  Hash  to   = {{0}};
  u64   cell = ASK_CELLS;
  u64   work = 0;
  if (!strcmp(verb, "node")) {
    return node_run(&a);
  } else if (!strcmp(verb, "key")) {
    Hash wallet = wallet_read(a.size ? a.word[0] : opt_text("--wallet"));
    printf("%s\n", hash_text(sign_key(wallet_nth(wallet, 0))));
    return 0;
  } else if (!strcmp(verb, "run") && a.size == 1) {
    return wallet_send((char*)wallet_file(a.word[0]).data, cell, work);
  } else if (!strcmp(verb, "send") && a.size == 2
             && hash_read(a.word[0], &to)) {
    bytes_print(&actn, "++-((%llu, %llu, %llu, %llu), %llu, -$)",
                hash_numb(to, 0), hash_numb(to, 1), hash_numb(to, 2),
                hash_numb(to, 3), wallet_units(a.word[1]));
  } else if (!strcmp(verb, "deploy") && a.size == 1) {
    Bytes file = wallet_file(a.word[0]);
    u64   size = (file.size + 7) / 8;
    bytes_push(&file, (u8[8]){0}, 8);
    Reader r = {file.data, 8 * size, 0};
    bytes_print(&actn, "-");
    for (u64 i = 0; i < size; i++) {
      bytes_print(&actn, "+(0x%llx,", reader_u64(&r));
    }
    bytes_print(&actn, "-$");
    for (u64 i = 0; i < size; i++) {
      bytes_print(&actn, ")");
    }
    work  = 2 * REACH_WORK + size * 8 * REACH_BYTE;
    cell += (size + 1) / 2;
  } else {
    fprintf(stderr, "%s", USAGE);
    return 1;
  }
  Bytes body = {0};
  bytes_print(&body, "%s", BODY_HEAD);
  bytes_push(&body, actn.data, actn.size);
  bytes_print(&body, "%s", BODY_TAIL);
  bytes_push(&body, "", 1);
  return wallet_send((char*)body.data, cell, work);
}

// The process runs on the stack of NanoBend's loads (stack_main).
typedef struct {
  int    argc;
  char** argv;
  int    rc;
} Main;

static void* main_work(void* arg) {
  Main* m = arg;
  m->rc   = kindelia_run(m->argc, m->argv);
  return NULL;
}

int main(int argc, char** argv) {
  Main m = {argc, argv, 1};
  stack_main(main_work, &m);
  return m.rc;
}
