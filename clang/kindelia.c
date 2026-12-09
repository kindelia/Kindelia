// Kindelia
// ========
//
// The reference client, in C: one program, built from this file.
//
//   kindelia node [--dir DIR] [--net START:LEVEL] [--port N] [--http N]
//                 [--open] [--peer HOST:PORT].. [--mine ADDR] [--threads N]
//   kindelia key  [FILE]                      a wallet's address on the
//                                             node's network, made if new
//   kindelia send TO KI                       pays KI to the address TO
//   kindelia deploy FILE.nb                   adds a file to the Book, and
//                                             says its entries' numbers
//   kindelia make MAIN INIT SALT [NUMBER]..   makes a contract
//   kindelia call ADDR KI [NUMBER]..          pays and calls a contract
//                                             (an address is four NUMBERs)
//   kindelia run FILE.nb                      a transaction with this body
//
// Those that send a Tx (send, deploy, make, call, run) take [--wallet FILE]
// [--node HOST:PORT] [--fee UNITS] [--work N] [--size BYTES]: without
// --size, a Tx asks for its own bytes and the cells its kind needs.
// `deploy` first asks the node whether the Book would take the file, and
// signs nothing if it would not: a key signs once, and a file that is
// refused costs its fee. USAGE says the commands to who runs it. Each file
// beside this one is one type and what is done with it; they are read in
// this order, each after what it needs.

// Linux's C library declares strcasestr only when asked.
#define _GNU_SOURCE
#include <arpa/inet.h>
#include <fcntl.h>
#include <libgen.h>
#include <netdb.h>
#include <netinet/in.h>
#include <pthread.h>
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
#include "http.c"

// Types
// -----

// An option: its name, and its value, the one given or else this one.
// One that is OFF takes no value: given, it is ON.
typedef struct {
  const char* name;
  const char* value;
} Opt;

// A command's words that are no option, each --peer, the cells that its
// Tx may add to the state, and the work that it asks.
typedef struct {
  char**       word;
  u32          size;
  const char** peer;
  u32          peers;
  u64          cells;
  u64          work;
} Args;

// Constants
// ---------

static const char* USAGE =
  "kindelia node [--dir DIR] [--net START:LEVEL] [--port N] [--http N]\n"
  "              [--open] [--peer HOST:PORT].. [--mine ADDR] [--threads N]\n"
  "kindelia key [FILE]                      a wallet's address on the node's\n"
  "                                         network; the file is made if new\n"
  "kindelia send TO KI                      pays KI to the address TO\n"
  "kindelia deploy FILE.nb                  adds a file to the Book, and\n"
  "                                         says its entries' numbers\n"
  "kindelia make MAIN INIT SALT [NUMBER]..  makes a contract\n"
  "kindelia call ADDR KI [NUMBER]..         pays and calls a contract\n"
  "                                         (an address is four NUMBERs)\n"
  "kindelia run FILE.nb                     a transaction with this body\n"
  "wallet commands take [--wallet FILE] [--node HOST:PORT] [--fee UNITS]\n"
  "                     [--work N] [--size BYTES]: without --size, a Tx\n"
  "                     asks for its bytes and the cells its kind needs;\n"
  "                     without --fee, it pays the pools' least fee\n";

static const char OFF[] = "";
static const char ON[]  = "1";

// A test network's first difficulty: about one block a second for one
// core. The real network's is 2^32, and its start a constant not yet set.
#define TEST_LEVEL 21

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
  {"--dir",     ".chain"},
  {"--net",     NULL},
  {"--port",    "42000"},
  {"--http",    "8420"},
  {"--open",    OFF},
  {"--peer",    NULL},
  {"--mine",    NULL},
  {"--threads", "1"},
  {"--wallet",  "wallet.key"},
  {"--node",    "127.0.0.1:8420"},
  {"--fee",     NULL},
  {"--work",    "4194304"},
  {"--size",    "0"},
  {NULL,        NULL},
};

// Opt
// ---

// The option of a name, or the row after the last.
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

// The number that a word writes in decimal, or with `hex` also in hex
// after "0x", as a program writes one. Dies unless the word is all of one,
// under 2^64.
static u64 numb_read(const char* word, u32 hex) {
  char* end;
  hex   = hex && word[0] == '0' && word[1] == 'x';
  errno = 0;
  u64 n = strtoull(word, &end, hex ? 16 : 10);
  if (!isdigit((u8)*word) || errno || *end) {
    die("not a number: %s", word);
  }
  return n;
}

static u64 opt_numb(const char* name) {
  return numb_read(opt_text(name), 0);
}

// Args
// ----

static Args args_read(int argc, char** argv) {
  Args a = {.cells = 64};
  a.word = malloc(argc * sizeof *a.word);
  a.peer = malloc(argc * sizeof *a.peer);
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
  // Each option that takes a number is read now, before any is used.
  const char* numbs[] = {"--port", "--http", "--threads", "--fee", "--work",
                         "--size"};
  for (u32 i = 0; i < 6; i++) {
    opt_numb(numbs[i]);
  }
  a.work = opt_numb("--work");
  return a;
}

// Puts on disk the name of the file at path, which its own fsync does not.
static u32 dir_sync(const char* path) {
  int fd = open(dirname(strdup(path)), O_RDONLY);
  return fd >= 0 && !fsync(fd) && !close(fd);
}

// Node
// ----

// Reads a network: 1 if the size bytes at text are what its two numbers
// print as, "START:LEVEL", and then `end`, byte for byte and no more; else
// 0. The byte after them is 0.
static u32 network_read(const char* text, u64 size, const char* end,
                        u64* start, u32* level) {
  char  same[64];
  char* colon;
  *start = strtoull(text, &colon, 10);
  *level = *colon == ':' ? (u32)strtoull(colon + 1, NULL, 10) : 0;
  u64 length = snprintf(same, sizeof same, "%llu:%u%s", *start, *level, end);
  return length == size && !memcmp(same, text, size);
}

// The network of a directory, made if new: the one its `net` file names,
// or the one asked for, or else a new test network that starts now. Only
// a file that is not there is written, from the two numbers. The file is
// a network and a line's end, whole; a file or a --net that is not a
// network, or a --net that is not the file's, ends the process, and no
// message says a byte of either.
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
  } else {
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
}

// Runs a node: forever.
static int node_run(Args* a) {
  static Node n;
  const char* dir  = opt_text("--dir");
  const char* mine = opt_text("--mine");
  u64  http = port_read(opt_text("--http"));
  u32  port = port_read(opt_text("--port"));
  Addr addr = {0};
  int  yes  = 1;
  node_network();
  vm_init();
  chain_init(&n.chain, dir);
  net_init(&n.net, port);
  for (u32 i = 0; i < a->peers; i++) {
    if (!addr_read(a->peer[i], &addr)) {
      die("no such peer: %s", a->peer[i]);
    }
    if (!net_peer(&n.net, addr, 1)) {
      die("no place for the peer %s", a->peer[i]);
    }
    node_hello(&n, addr, 0, 1);
  }
  n.http = socket(AF_INET, SOCK_STREAM, 0);
  memset(&addr, 0, sizeof addr);
  addr.sin_family      = AF_INET;
  addr.sin_port        = htons((uint16_t)http);
  addr.sin_addr.s_addr = opt_text("--open") == ON ? htonl(INADDR_ANY)
                                                  : htonl(INADDR_LOOPBACK);
  setsockopt(n.http, SOL_SOCKET, SO_REUSEADDR, &yes, sizeof yes);
  struct sockaddr* at = (struct sockaddr*)&addr;
  if (bind(n.http, at, sizeof addr) || listen(n.http, 64)) {
    die("cannot listen on TCP port %llu", http);
  }
  pthread_mutex_init(&n.job.lock, NULL);
  if (pipe(n.job.wake)) {
    die("no pipe");
  }
  if (mine) {
    if (!hash_read(mine, &n.mine)) {
      die("--mine takes an address: 64 hex digits");
    }
    n.mining = 1;
    for (u64 i = 0; i < opt_numb("--threads"); i++) {
      pthread_t miner;
      pthread_create(&miner, NULL, job_mine, &n.job);
    }
  }
  signal(SIGPIPE, SIG_IGN);
  printf("network %llu:%u, %llu blocks, UDP %u, explorer http://%s:%llu/\n",
         START, LEVEL, node_height(&n), port, "127.0.0.1", http);
  fflush(stdout);
  node_fill(&n, n.chain.best);
  for (u64 last = 0, left = 0;;) {
    fd_set fds;
    fd_set out;
    struct timeval wait = {0, left ? 0 : 100000};
    int top = n.net.sock > n.job.wake[0] ? n.net.sock : n.job.wake[0];
    FD_ZERO(&fds);
    FD_ZERO(&out);
    FD_SET(n.net.sock, &fds);
    FD_SET(n.job.wake[0], &fds);
    http_wait(&n, &fds, &out, &top);
    int woke = select(top + 1, &fds, &out, NULL, &wait);
    u32 read = 0;
    if (woke > 0) {
      if (FD_ISSET(n.job.wake[0], &fds)) {
        node_mined(&n);
      }
      for (; FD_ISSET(n.net.sock, &fds) && read < 256; read++) {
        u8     kind;
        Addr   from;
        Reader r;
        if (!net_recv(&n.net, &kind, &from, &r)) {
          break;
        }
        node_hear(&n, kind, from, r);
      }
    }
    left = node_turn(&n, 0) | (read < 256 && node_turn(&n, 1));
    if (woke >= 0) {
      http_serve(&n, &fds, &out);
    }
    if (time_now() != last) {
      last = time_now();
      node_tick(&n);
    }
  }
}

// Wallet
// ------

// The whole file at path, with a 0 after its end.
static Bytes wallet_file(const char* path) {
  Bytes file = bytes_load(path);
  if (!file.data) {
    die("cannot read %s", path);
  }
  return file;
}

// Asks the node: sends an HTTP request, and returns the answer's body.
static char* wallet_ask(const char* path, const char* post) {
  const char* node = opt_text("--node");
  Addr  addr;
  Bytes ask  = {0};
  Bytes out  = {0};
  char  text[4096];
  int   sock = socket(AF_INET, SOCK_STREAM, 0);
  if (!addr_read(node, &addr)) {
    die("no such node: %s", node);
  }
  if (connect(sock, (struct sockaddr*)&addr, sizeof addr)) {
    die("no node answers at %s", node);
  }
  bytes_print(&ask, post ? "POST " : "GET ");
  bytes_push(&ask, path, strlen(path));
  post = post ? post : "";
  bytes_print(&ask, " HTTP/1.1\r\nHost: node\r\nContent-Length: %zu\r\n\r\n",
              strlen(post));
  bytes_push(&ask, post, strlen(post));
  if (write(sock, ask.data, ask.size) != (ssize_t)ask.size) {
    die("the node hung up");
  }
  for (ssize_t more; (more = read(sock, text, sizeof text)) > 0;) {
    bytes_push(&out, text, (u64)more);
  }
  bytes_push(&out, "", 1);
  close(sock);
  char* body = strstr((char*)out.data, "\r\n\r\n");
  if (!body) {
    die("the node said nothing");
  }
  return body + 4;
}

// The `nth` value of the field `name` in the JSON that the node said (a
// field that is no list has one): a number's digits, or a string with its
// escapes undone. NULL past a list's end.
static char* wallet_field(const char* said, const char* name, u32 nth) {
  char  key[64];
  int   skip = snprintf(key, sizeof key, "\"%s\":", name);
  char* text = malloc(strlen(said) + 1);
  const char* at = strstr(said, key);
  if (!at) {
    die("the node said: %s", said);
  }
  at += skip;
  at += *at == '[';
  for (u32 i = 0; i <= nth; i++) {
    u64 size = 0;
    u32 code;
    if (isdigit((u8)*at)) {
      while (isdigit((u8)*at)) {
        text[size++] = *at++;
      }
    } else if (*at == '"') {
      for (at++; *at && *at != '"'; at++) {
        if (sscanf(at, "\\u%4x", &code) == 1) {
          at  += 5;
        } else {
          at  += *at == '\\';
          code = (u8)*at;
        }
        text[size++] = (char)code;
      }
      at += *at == '"';
    } else {
      return NULL;
    }
    text[size] = 0;
    at += *at == ',';
  }
  return text;
}

// The secret in a wallet's file: 64 hex digits. A file that is not there
// is made, of 32 bytes from the system. The node says which network the
// wallet is on: its secrets are of that network alone.
static Hash wallet_read(const char* path) {
  Hash  secret;
  char  hex[65] = "";
  char* info = wallet_ask("/info", NULL);
  FILE* f    = fopen(path, "r");
  START = strtoull(wallet_field(info, "start", 0), NULL, 10);
  LEVEL = (u32)strtoull(wallet_field(info, "level", 0), NULL, 10);
  if (!f) {
    FILE* random = fopen("/dev/urandom", "rb");
    f = fopen(path, "w");
    if (!random || !f || fread(secret.byte, 1, 32, random) != 32) {
      die("cannot make %s", path);
    }
    fclose(random);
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

// The n-th secret of a wallet on its network: each signs one Tx. The
// network is in it, so that one file never signs twice with one secret
// on two networks: there it is two accounts.
static Hash wallet_nth(Hash wallet, u64 n) {
  Bytes b = {0};
  bytes_push_hash(&b, wallet);
  bytes_push_u64(&b, START);
  bytes_push_u64(&b, LEVEL);
  bytes_push_u64(&b, n);
  Hash secret = hash_of(b.data, b.size);
  bytes_free(&b);
  return secret;
}

// The size that a Tx of this body asks for: its bytes and its cells', or
// --size. Dies if no block can hold the Tx: the wallet alone says so, as
// it alone has the Tx.
static u64 wallet_size(Args* a, const char* body) {
  u64 bytes = TX_BYTES + strlen(body);
  u64 size  = opt_numb("--size");
  size = size ? size : bytes + 16 * a->cells;
  if (size < bytes || size > BLOCK_SIZE || a->work > BLOCK_WORK) {
    die("no block can hold this transaction: %llu bytes, size %llu, work %llu",
        bytes, size, a->work);
  }
  return size;
}

// Gives a Tx to the node and prints the answer: 0 if it joined the pool.
static int wallet_give(const char* hex, Hash hash) {
  char* said = wallet_ask("/tx", hex);
  u32   ok   = *wallet_field(said, "ok", 0) == '1';
  printf("%s %s (%s)\n", ok ? "sent" : "pending", hash_text(hash),
         wallet_field(said, "why", 0));
  return !ok;
}

// Signs a Tx of this body with the wallet's next secret and gives it. A
// secret signs once, and no block is final: so the wallet keeps for ever,
// in FILE.START.LEVEL.sent (its network's own), each Tx it signed after
// the number of its secret. The account's key on the chain says which
// secrets a block has seen: each kept Tx of a later one is pending,
// whatever a node said of it: it is given to the node again, never signed
// anew, and shown. One of this body is this Tx: nothing is signed, so a
// command given twice pays once. Else the new Tx takes the secret after
// the last kept one's: the key is looked for from that one down, then up.
// Each kept line ends with the hash of all of the file before it: a file
// whose last one does not stops the wallet.
static int wallet_send(Args* a, const char* body) {
  Hash  wallet = wallet_read(opt_text("--wallet"));
  Hash  addr   = sign_key(wallet_nth(wallet, 0));
  Hash  key;
  char  path[1100];
  snprintf(path, sizeof path, "/entry/%s", hash_text(addr));
  char* entry = wallet_ask(path, NULL);
  if (strcmp(wallet_field(entry, "kind", 0), "account")) {
    die("the account %s has no coin yet", hash_text(addr));
  }
  hash_read(wallet_field(entry, "key", 0), &key);
  snprintf(path, sizeof path, "%s.%llu.%u.sent", opt_text("--wallet"), START,
           LEVEL);
  Bytes old  = bytes_load(path);
  u64   seal = old.size - 65;
  if (old.size && (old.size < 65 || old.data[old.size - 1] != '\n'
      || memcmp(old.data + seal, hash_text(hash_of(old.data, seal)), 64))) {
    die("%s is not as it was written: nothing was signed", path);
  }
  u64   last = old.size;
  while (last && (last == old.size || old.data[last - 1] != '\n')) {
    last--;
  }
  u64   nth  = old.size ? strtoull((char*)old.data + last, NULL, 10) + 1 : 0;
  u64   seen = nth;
  while (!hash_same(sign_key(wallet_nth(wallet, seen)), key)) {
    seen = seen > nth ? seen + 1 : seen ? seen - 1 : nth + 1;
    if (seen >> 20) {
      die("the account's key is none of this wallet's first million");
    }
  }
  nth = seen > nth ? seen : nth;
  u32 same = 0;
  for (char* line = old.data ? strtok((char*)old.data, "\n") : NULL; line;
       line = strtok(NULL, "\n")) {
    char* hex;
    u64   was = strtoull(line, &hex, 10);
    if (was >= seen && *hex++ == ' ') {
      u64    size = strlen(hex) / 2;
      u8*    data = malloc(size);
      Tx     tx;
      Reader r    = {data, size, 0};
      if (!hex_read(hex, data, size) || (tx_read(&r, &tx), r.size != 32)) {
        die("%s is not as it was written: nothing was signed", path);
      }
      hex[2 * size - 64] = 0;
      same |= tx.body_size == strlen(body)
           && !memcmp(tx.body, body, tx.body_size);
      wallet_give(hex, tx.hash);
    }
  }
  if (same) {
    die("this is that transaction: nothing was signed");
  }
  Tx tx = {.from = addr, .work = a->work, .size = wallet_size(a, body),
           .body = (const u8*)body, .body_size = strlen(body)};
  u64 least = (u64)fee_least(&tx);
  tx.fees = opt_text("--fee") ? opt_numb("--fee") : least;
  if (tx.fees < least) {
    die("no pool takes a fee under %llu: nothing was signed", least);
  }
  tx.next = sign_key(wallet_nth(wallet, nth + 1));
  tx_sign(&tx, wallet_nth(wallet, nth));
  Bytes bytes = {0};
  tx_push(&bytes, &tx);
  char* hex = malloc(2 * bytes.size + 1);
  hex_show(bytes.data, bytes.size, hex);
  old = bytes_load(path);
  bytes_print(&old, "%llu ", nth);
  bytes_push(&old, hex, strlen(hex));
  FILE* f = fopen(path, "a");
  if (!f || fprintf(f, "%llu %s%s\n", nth, hex,
                    hash_text(hash_of(old.data, old.size))) < 0 || fflush(f)
      || fsync(fileno(f)) || fclose(f) || !dir_sync(path)) {
    die("cannot write %s: nothing was sent", path);
  }
  return wallet_give(hex, hash_of(bytes.data, bytes.size));
}

// The cells that a payment to this address may add to the state: none to
// an account, a new account's where there is none, any call's to a
// contract.
static u64 wallet_room(Args* a, const char* hex) {
  char path[128];
  snprintf(path, sizeof path, "/entry/%.64s", hex);
  char* kind = wallet_field(wallet_ask(path, NULL), "kind", 0);
  return !strcmp(kind, "account") ? 0
       : !strcmp(kind, "none")    ? SIZE_USER
       : a->cells;
}

// A number of Ki, as "12" or "0.5", in units. Dies unless the word is all
// of one, with 6 decimals at most, under 2^64 units: a payment is signed
// once, so a word that reads as another number must not be sent.
static u64 wallet_units(const char* ki) {
  char* dot;
  u64   whole = strtoull(ki, &dot, 10);
  u64   units = whole * KI;
  u64   place = KI;
  dot += *dot == '.' && isdigit((u8)dot[1]);
  for (; place > 1 && isdigit((u8)*dot); dot++) {
    place /= 10;
    units += (u64)(*dot - '0') * place;
  }
  if (!isdigit((u8)*ki) || whole >= UINT64_MAX / KI || *dot) {
    die("not a number of Ki: %s", ki);
  }
  return units;
}

// Pushes an address as a program writes it: its four numbers.
static void wallet_addr(Bytes* b, const char* hex) {
  Hash addr;
  if (!hash_read(hex, &addr)) {
    die("not an address: %s", hex);
  }
  bytes_print(b, "(%llu, %llu, %llu, %llu)", hash_numb(addr, 0),
              hash_numb(addr, 1), hash_numb(addr, 2), hash_numb(addr, 3));
}

// Pushes the words from `from` on as a list of numbers. A word of 64 hex
// digits is an address: its four numbers.
static void wallet_data(Bytes* b, Args* a, u32 from) {
  u32 size = 0;
  for (u32 i = from; i < a->size; i++) {
    Hash addr;
    if (hash_read(a->word[i], &addr)) {
      for (u32 k = 0; k < 4; k++, size++) {
        bytes_print(b, "+(%llu, ", hash_numb(addr, k));
      }
    } else {
      bytes_print(b, "+(%llu, ", numb_read(a->word[i], 1));
      size++;
    }
  }
  bytes_print(b, "-$");
  for (u32 i = 0; i < size; i++) {
    bytes_print(b, ")");
  }
}

// Asks the node which numbers the Book would give a file's definitions
// now, and prints each with its name: 1, with the cells that its Defn pays
// in *cells; or 0 if the Book would refuse the file (and why is printed).
static u32 wallet_check(const char* text, u64* cells) {
  char* said = wallet_ask("/check", text);
  *cells = strtoull(wallet_field(said, "cells", 0), NULL, 10);
  u64   from = strtoull(wallet_field(said, "from", 0), NULL, 10);
  char* name;
  if (*wallet_field(said, "ok", 0) != '1') {
    printf("refused: %s\n", wallet_field(said, "why", 0));
    return 0;
  }
  for (u32 i = 0; (name = wallet_field(said, "names", i)); i++) {
    printf("@%llu %s\n", from + i, name);
  }
  return 1;
}

// The body that does one action, then is Done.
static char* wallet_body(Bytes* actn) {
  Bytes body = {0};
  bytes_print(&body, "%s", BODY_HEAD);
  bytes_push(&body, actn->data, actn->size);
  bytes_print(&body, "%s", BODY_TAIL);
  bytes_push(&body, "", 1);
  return (char*)body.data;
}

// Main
// ----

int main(int argc, char** argv) {
  Args  a    = args_read(argc, argv);
  char* verb = argc > 1 ? argv[1] : "";
  Bytes actn = {0};
  if (!strcmp(verb, "node")) {
    return node_run(&a);
  }
  if (!strcmp(verb, "key")) {
    Hash wallet = wallet_read(a.size ? a.word[0] : opt_text("--wallet"));
    printf("%s\n", hash_text(sign_key(wallet_nth(wallet, 0))));
    return 0;
  }
  // A send is a call with no number, which asks for the cells that its
  // address needs and no more.
  u32 send = !strcmp(verb, "send") && a.size == 2;
  if (send || (!strcmp(verb, "call") && a.size >= 2)) {
    bytes_print(&actn, "++-(");
    wallet_addr(&actn, a.word[0]);
    bytes_print(&actn, ", %llu, ", wallet_units(a.word[1]));
    wallet_data(&actn, &a, 2);
    bytes_print(&actn, ")");
    a.cells = send ? wallet_room(&a, a.word[0]) : a.cells;
    return wallet_send(&a, wallet_body(&actn));
  }
  if (!strcmp(verb, "make") && a.size >= 3) {
    Hash wallet = wallet_read(opt_text("--wallet"));
    Hash maker  = sign_key(wallet_nth(wallet, 0));
    u64  run    = numb_read(a.word[0], 1);
    u64  init   = numb_read(a.word[1], 1);
    u64  salt   = numb_read(a.word[2], 1);
    bytes_print(&actn, "+-(%llu, %llu, %llu, ", run, init, salt);
    wallet_data(&actn, &a, 3);
    bytes_print(&actn, ")");
    printf("contract %s\n", hash_text(hash_with(maker, salt)));
    return wallet_send(&a, wallet_body(&actn));
  }
  // A Defn pays cells for its file's numbers, definitions and types. A key
  // signs once, and a file that is refused costs its fee: so the node is
  // asked first, which also says the cells, and nothing is signed if it
  // would refuse; but not for a file whose bytes alone no block can hold.
  if (!strcmp(verb, "deploy") && a.size == 1) {
    Bytes file = wallet_file(a.word[0]);
    u8  zero[8] = {0};
    u64 numbers = (file.size + 7) / 8;
    bytes_push(&file, zero, 8);
    Reader r = {file.data, 8 * numbers, 0};
    bytes_print(&actn, "-");
    for (u64 i = 0; i < numbers; i++) {
      bytes_print(&actn, "+(0x%llx,", reader_u64(&r));
    }
    bytes_print(&actn, "-$");
    for (u64 i = 0; i < numbers; i++) {
      bytes_print(&actn, ")");
    }
    u64 work = 2 * REACH_WORK + numbers * 8 * REACH_BYTE;
    a.work = a.work > work ? a.work : work;
    char* body = wallet_body(&actn);
    a.cells = 0;
    wallet_size(&a, body);
    return wallet_check((char*)file.data, &a.cells) ? wallet_send(&a, body) : 1;
  }
  if (!strcmp(verb, "run") && a.size == 1) {
    Bytes file = wallet_file(a.word[0]);
    return wallet_send(&a, (char*)file.data);
  }
  fprintf(stderr, "%s", USAGE);
  return 1;
}
