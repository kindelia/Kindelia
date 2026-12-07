// Http
// ====
//
// What a node answers over HTTP: the explorer's page, the facts that the
// page shows (as JSON), and a door for a wallet's transactions. ROUTES has
// each:
//
//   GET  /                 the explorer
//   GET  /info             the network, the best block, the node
//   GET  /blocks?from=H    the 32 blocks of the best line from height H down
//   GET  /block/X          a block, by height or by hash, with its Txs
//   GET  /tx/HASH          a Tx, in the pool or in one of the last blocks
//   GET  /txs              the last 32 Txs of the best line, the newest first
//   GET  /entry/ADDR       an account or a contract, after the best block
//   GET  /book?from=N      32 files of the Book, from the one that holds
//                          entry N on, and their entries' names
//   GET  /pool?from=K      32 of the Txs that wait, from the K-th
//   POST /tx               a Tx's bytes, in hex: joins the pool, or why not
//   POST /check            a file's text: whether the Book would take it,
//                          and under which numbers
//
// A list is 32 items at the most (HTTP_PAGE), and the state has none: an
// entry is asked by its address. The last blocks are the best line's last
// KEEP, which the chain holds read. The node never waits for a client: a
// connection is read when it has bytes, its answer is made when its
// request is whole and written as its socket takes it, and it is closed if
// it is HTTP_WAIT old and stands still (a browser opens some that it sends
// nothing on).

// Types
// -----

// A connection whose request is still coming, or whose answer (`out`,
// empty before) is still going: `sent` bytes of it went. `since` is in ms.
typedef struct {
  int   sock;
  u32   open;
  u64   since;
  u64   size;
  char  text[1 << 16];
  Bytes out;
  u64   sent;
} Conn;

// What answers the requests that start with `line`: 0 if it finds nothing.
// It is given what follows the line, or a POST's body.
typedef struct {
  const char* line;
  u32 (*serve)(Node* n, Bytes* b, const char* name);
} Route;

// Constants
// ---------

// How old (ms) a connection may be and neither send nor take a byte.
#define HTTP_WAIT 2000

// The explorer's page: EXPLORER.
#include "explorer.c"

// The most items of a list's answer: `?from=K` names the first.
#define HTTP_PAGE 32

// Globals
// -------

static Conn CONNS[16];

// Json
// ----

// Pushes `"name":"text",`.
static void json_text(Bytes* b, const char* name, const char* text, u64 size) {
  bytes_print(b, "\"%s\":\"", name);
  bytes_quote(b, text, size);
  bytes_print(b, "\",");
}

// Ends an object or a list: its last comma becomes the bracket.
static void json_close(Bytes* b, char bracket) {
  if (b->size && b->data[b->size - 1] == ',') {
    b->size--;
  }
  bytes_push(b, &bracket, 1);
}

// Pushes `"names":[..],`: those of the Book's `size` entries from `from`.
static void json_names(Bytes* b, u32 from, u32 size) {
  bytes_print(b, "\"names\":[");
  for (u32 i = from; i < from + size; i++) {
    bytes_print(b, "\"");
    bytes_quote(b, BOOK[i].name, BOOK[i].size);
    bytes_print(b, "\",");
  }
  json_close(b, ']');
  bytes_print(b, ",");
}

// A Tx; `why` (NULL: it has not run) and `height` (under 0: in no block)
// say what became of it.
static void json_tx(Bytes* b, const Tx* tx, const char* why, int height) {
  bytes_print(b, "{\"hash\":\"%s\",\"from\":\"%s\",\"next\":\"%s\",",
              hash_text(tx->hash), hash_text(tx->from), hash_text(tx->next));
  bytes_print(b, "\"fees\":%llu,\"work\":%llu,\"size\":%llu,\"bytes\":%llu,",
              tx->fees, tx->work, tx->size, tx_bytes(tx));
  if (height >= 0) {
    bytes_print(b, "\"height\":%d,", height);
  }
  if (why) {
    json_text(b, "why", why, strlen(why));
  }
  json_text(b, "body", (const char*)tx->body, tx->body_size);
  json_close(b, '}');
}

// A block; `whole`: with its Txs, each with its result if it ran and the
// block is near.
static void json_block(Bytes* b, Chain* c, u32 place, u32 whole) {
  Link* l    = &c->links[place];
  Near* near = &c->near[l->height % KEEP];
  Block full = chain_block(c, place);
  u64   time = l->prev == NOWHERE ? START : c->links[l->prev].time;
  Diff  diff = diff_at(l->height, time);
  u32   line = c->best != NOWHERE && l->height <= c->links[c->best].height
            && c->line[l->height] == place;
  bytes_print(b, "{\"height\":%llu,\"hash\":\"%s\",\"prev\":\"%s\",",
              l->height, hash_text(l->hash), hash_text(full.prev));
  bytes_print(b, "\"time\":%llu,\"nonc\":\"%llu\",", l->time, full.nonc);
  bytes_print(b, "\"mine\":\"%s\",\"count\":%llu,",
              hash_text(full.mine), full.count);
  bytes_print(b, "\"bytes\":%llu,\"difficulty\":%.0f,\"reward\":%llu,",
              full.size, (double)diff_work(diff), block_reward(l->height));
  bytes_print(b, "\"bad\":%u,\"line\":%u,", l->bad, line);
  if (whole) {
    u32 ran = line && near->place == place;
    bytes_print(b, "\"txns\":[");
    for (u64 i = 0; i < full.count; i++) {
      json_tx(b, &full.txns[i], ran ? near->why[i] : NULL, -1);
      bytes_print(b, ",");
    }
    json_close(b, ']');
  }
  json_close(b, '}');
  block_free(&full);
}

// An entry: a contract with its state.
static void json_entry(Bytes* b, Hash addr, Entry e) {
  static char text[1 << 16];
  bytes_print(b, "{\"addr\":\"%s\",\"coin\":%llu,", hash_text(addr), e.coin);
  if (e.kind == USER) {
    bytes_print(b, "\"kind\":\"account\",\"key\":\"%s\"", hash_text(e.key));
  } else if (e.kind == CONT) {
    u32 stat = type_stat(e.main);
    val_text(e.stat, stat, text, sizeof text);
    bytes_print(b, "\"kind\":\"contract\",\"main\":%llu,\"cells\":%llu,",
                e.main, CELLS(stat) ? val_size(e.stat) : 0);
    json_text(b, "stat", text, strlen(text));
  } else {
    bytes_print(b, "\"kind\":\"none\"");
  }
  json_close(b, '}');
}

// Http
// ----

static u32 http_page(Node* n, Bytes* b, const char* name) {
  bytes_push(b, EXPLORER, sizeof(EXPLORER) - 1);
  return 1;
}

static u32 http_info(Node* n, Bytes* b, const char* name) {
  Chain* c = &n->chain;
  bytes_print(b, "{\"start\":%llu,\"level\":%u,\"clock\":%llu,",
              START, LEVEL, time_now());
  bytes_print(b, "\"blocks\":%u,\"book\":%u,\"pool\":%u,\"peers\":%u,",
              c->size, BOOK_LEN, n->pool_size, n->net.size);
  bytes_print(b, "\"mining\":%u,\"mine\":\"%s\",", n->mining,
              hash_text(n->mine));
  if (c->best != NOWHERE) {
    bytes_print(b, "\"best\":");
    json_block(b, c, c->best, 0);
  }
  json_close(b, '}');
  return 1;
}

// A decimal U64: 1, and its value in *out; 0 if not a whole decimal U64.
static u32 http_u64(const char* text, u64* out) {
  if (!isdigit((u8)*text)) {
    return 0;
  }
  u64 n = 0;
  for (; isdigit((u8)*text); text++) {
    u64 d = (u64)(*text - '0');
    if (n > (~(u64)0 - d) / 10) {
      return 0;
    }
    n = n * 10 + d;
  }
  *out = n;
  return *text == 0;
}

// The K of a list's `?from=K`, or `none` if no query follows the path:
// 0 if the suffix is neither empty nor a valid `?from=K`.
static u32 http_from(const char* name, u64 none, u64* out) {
  if (!*name) {
    *out = none;
    return 1;
  }
  return !strncmp(name, "?from=", 6) && http_u64(name + 6, out);
}

static u32 http_blocks(Node* n, Bytes* b, const char* name) {
  Chain* c   = &n->chain;
  u64    top = node_height(n);
  u64    from;
  if (!http_from(name, top, &from)) {
    return 0;
  }
  from = from < top ? from + 1 : top;
  bytes_print(b, "[");
  for (u32 i = 0; i < HTTP_PAGE && from; i++) {
    json_block(b, c, c->line[--from], 0);
    bytes_print(b, ",");
  }
  json_close(b, ']');
  return 1;
}

static u32 http_block(Node* n, Bytes* b, const char* name) {
  Chain* c     = &n->chain;
  Hash   hash;
  u64    height;
  u32    place = NOWHERE;
  if (hash_read(name, &hash)) {
    place = chain_find(c, hash);
  } else if (http_u64(name, &height) && height < node_height(n)) {
    place = c->line[height];
  }
  if (place == NOWHERE) {
    return 0;
  }
  json_block(b, c, place, 1);
  return 1;
}

static u32 http_tx(Node* n, Bytes* b, const char* name) {
  Chain* c = &n->chain;
  Hash   hash;
  if (!hash_read(name, &hash)) {
    return 0;
  }
  for (u32 i = 0; i < n->pool_size; i++) {
    if (hash_same(n->pool[i].tx.hash, hash)) {
      json_tx(b, &n->pool[i].tx, NULL, -1);
      return 1;
    }
  }
  for (u64 h = node_height(n), back = 0; h && back < KEEP; back++) {
    Near* near = &c->near[--h % KEEP];
    u64   size = near->place == c->line[h] ? near->block.count : 0;
    for (u64 i = 0; i < size; i++) {
      if (hash_same(near->block.txns[i].hash, hash)) {
        json_tx(b, &near->block.txns[i], near->why[i], (int)h);
        return 1;
      }
    }
  }
  return 0;
}

static u32 http_txs(Node* n, Bytes* b, const char* name) {
  Chain* c    = &n->chain;
  u32    left = HTTP_PAGE;
  bytes_print(b, "[");
  for (u64 h = node_height(n); h && left && node_height(n) - h < KEEP;) {
    Near* near = &c->near[--h % KEEP];
    u64   size = near->place == c->line[h] ? near->block.count : 0;
    for (u64 i = size; left && i--; left--) {
      json_tx(b, &near->block.txns[i], near->why[i], (int)h);
      bytes_print(b, ",");
    }
  }
  json_close(b, ']');
  return 1;
}

static u32 http_entry(Node* n, Bytes* b, const char* name) {
  Hash addr;
  if (!hash_read(name, &addr)) {
    return 0;
  }
  json_entry(b, addr, state_get(chain_root(&n->chain), addr));
  return 1;
}

// The files from the one that holds the Book's entry K on.
static u32 http_book(Node* n, Bytes* b, const char* name) {
  u64 from;
  if (!http_from(name, 0, &from)) {
    return 0;
  }
  u32 i    = 0;
  for (u32 top = FILES_LEN; i < top;) {
    u32 mid = (i + top) / 2;
    if (file_end(mid) > from) {
      top = mid;
    } else {
      i = mid + 1;
    }
  }
  bytes_print(b, "[");
  for (u32 top = i + HTTP_PAGE; i < FILES_LEN && i < top; i++) {
    u32 size = file_end(i) - FILES[i].book;
    bytes_print(b, "{\"from\":%u,\"size\":%u,", FILES[i].book, size);
    json_names(b, FILES[i].book, size);
    json_text(b, "text", FILES[i].text, strlen(FILES[i].text));
    json_close(b, '}');
    bytes_print(b, ",");
  }
  json_close(b, ']');
  return 1;
}

static u32 http_pool(Node* n, Bytes* b, const char* name) {
  u64 from;
  if (!http_from(name, 0, &from)) {
    return 0;
  }
  bytes_print(b, "[");
  for (u64 i = from; i < n->pool_size && i - from < HTTP_PAGE; i++) {
    json_tx(b, &n->pool[i].tx, NULL, -1);
    b->size--;
    bytes_print(b, ",\"used\":%u},", n->pool[i].used);
  }
  json_close(b, ']');
  return 1;
}

// A wallet's Tx: whether it joined the pool, and why not, or that it
// waits for the next block.
static u32 http_post(Node* n, Bytes* b, const char* hex) {
  u64 size = strlen(hex);
  u8* data = malloc(size / 2 + 1);
  u32 ok   = size % 2 == 0 && hex_read(hex, data, size / 2);
  if (!ok) {
    snprintf(n->why, sizeof n->why, "not hex");
  }
  ok = ok && node_tx(n, data, size / 2, NULL);
  bytes_print(b, "{\"ok\":%u,", ok);
  if (ok) {
    bytes_print(b, "\"hash\":\"%s\",", hash_text(hash_of(data, size / 2)));
  }
  json_text(b, "why", n->why, strlen(n->why));
  json_close(b, '}');
  free(data);
  return 1;
}

// Loads a file as a Defn would, says the numbers that its definitions
// would take now and the cells of size that its Defn pays, and forgets it.
// Whether a Tx can carry the file is the wallet's to say, which has the Tx.
// A request is under 2^16 bytes (Conn), so is a file loaded here.
static u32 http_check(Node* n, Bytes* b, const char* text) {
  Mark mark = book_mark();
  u32  ok   = vm_keep(text);
  bytes_print(b, "{\"ok\":%u,\"from\":%u,\"size\":%u,\"cells\":%llu,", ok,
              mark.book, BOOK_LEN - mark.book,
              defn_cells((strlen(text) + 7) / 8, mark));
  json_names(b, mark.book, BOOK_LEN - mark.book);
  json_text(b, "why", ok ? "" : WHY, ok ? 0 : strlen(WHY));
  json_close(b, '}');
  vm_undo(mark);
  return 1;
}

static const Route ROUTES[] = {
  {"GET / ",        http_page},    // the explorer
  {"GET /info ",    http_info},    // the network, the best block, the node
  {"GET /blocks",   http_blocks},  // ?from=H: the best line's 32 from H down
  {"GET /block/",   http_block},   // a block, by height or hash, and its Txs
  {"GET /tx/",      http_tx},      // a Tx of the pool or of the last blocks
  {"GET /txs ",     http_txs},     // the best line's last 32 Txs, newest first
  {"GET /entry/",   http_entry},   // an account or a contract, by address
  {"GET /book",     http_book},    // ?from=N: 32 files, from entry N's on
  {"GET /pool",     http_pool},    // ?from=K: 32 Txs that wait, from the K-th
  {"POST /tx ",     http_post},    // a Tx in hex: it joins the pool, or why not
  {"POST /check ",  http_check},   // a file's text: would the Book take it?
  {NULL,            NULL},
};

// Makes the answer of a connection's whole request.
static void http_answer(Node* n, Conn* c) {
  Bytes        out  = {0};
  const Route* r    = ROUTES;
  char*        text = c->text;
  char*        name = strstr(text, "\r\n\r\n") + 4;
  while (r->line && strncmp(text, r->line, strlen(r->line))) {
    r++;
  }
  if (r->line && *text == 'G') {
    name = text + strlen(r->line);
    name[strcspn(name, " \r")] = 0;
  }
  u32 ok = r->line && r->serve(n, &out, name);
  if (!ok) {
    bytes_print(&out, "{\"why\":\"not found\"}");
  }
  bytes_print(&c->out,
              "HTTP/1.1 %s\r\nContent-Type: %s; charset=utf-8\r\n"
              "Content-Length: %llu\r\nConnection: close\r\n\r\n",
              ok ? "200 OK" : "404 Not Found",
              r->serve == http_page ? "text/html" : "application/json",
              out.size);
  bytes_push(&c->out, out.data, out.size);
  bytes_free(&out);
}

// Closes a connection, and forgets its answer.
static void http_shut(Conn* c) {
  close(c->sock);
  bytes_free(&c->out);
  c->open = 0;
}

// Whether a request is whole: its head, and its Content-Length of body.
static u32 http_whole(const char* text, u64 size) {
  char* body = strstr(text, "\r\n\r\n");
  char* len  = strcasestr(text, "Content-Length:");
  if (!body) {
    return 0;
  }
  u64 need = (u64)(body + 4 - text);
  need += len && len < body ? strtoull(len + 15, NULL, 10) : 0;
  return size >= need;
}

// Adds the node's HTTP sockets to the sets that the loop waits on: to
// read a request, or to write an answer.
static void http_wait(Node* n, fd_set* reads, fd_set* writes, int* top) {
  FD_SET(n->http, reads);
  *top = *top > n->http ? *top : n->http;
  for (u32 i = 0; i < 16; i++) {
    if (CONNS[i].open) {
      FD_SET(CONNS[i].sock, CONNS[i].out.size ? writes : reads);
      *top = *top > CONNS[i].sock ? *top : CONNS[i].sock;
    }
  }
}

// After the wait: makes the answer of each request that is whole now,
// writes of each answer what its socket takes, drops a connection that is
// answered, closed, sent too much or is HTTP_WAIT old and still, and takes
// a new one, in a free place or in that of the oldest.
static void http_serve(Node* n, fd_set* reads, fd_set* writes) {
  u64   now  = time_ms();
  Conn* spot = &CONNS[0];
  for (u32 i = 0; i < 16; i++) {
    Conn* c    = &CONNS[i];
    u64   room = sizeof c->text - 1 - c->size;
    if (c->open && FD_ISSET(c->sock, reads)) {
      ssize_t more = read(c->sock, c->text + c->size, room);
      c->size += more > 0 ? (u64)more : 0;
      c->text[c->size] = 0;
      if (more > 0 && http_whole(c->text, c->size)) {
        http_answer(n, c);
      } else if (more <= 0 || (u64)more == room) {
        http_shut(c);
      }
    } else if (c->open && FD_ISSET(c->sock, writes)) {
      ssize_t more = write(c->sock, c->out.data + c->sent,
                           c->out.size - c->sent);
      c->sent += more > 0 ? (u64)more : 0;
      if (more <= 0 || c->sent == c->out.size) {
        http_shut(c);
      }
    } else if (c->open && now - c->since > HTTP_WAIT) {
      http_shut(c);
    }
    c->since = c->open ? c->since : 0;
    spot     = c->since < spot->since ? c : spot;
  }
  if (FD_ISSET(n->http, reads)) {
    int sock = accept(n->http, NULL, NULL);
    if (sock < 0) {
      return;
    }
    if (spot->open) {
      http_shut(spot);
    }
    fcntl(sock, F_SETFL, O_NONBLOCK);
    *spot = (Conn){.sock = sock, .open = 1, .since = now};
  }
}
