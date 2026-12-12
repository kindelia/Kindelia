// Net
// ===
//
// How nodes talk: messages over TCP, one stream a peer, `kind 1 | size 4 |
// bytes`; the kinds, the hello and the places: SPEC.md, section 10. None
// of this is the chain's rule. The stream proves the address: no answer
// goes where it was not asked from.
//
// A place is DIALED (this node opened the stream) or ACCEPTED. No number
// of streams that others open takes a place that the node chose. It dials
// the addresses given by hand, and others told by peers, kept one a
// teller's network (IPv4 /16) in slots that a secret picks: an attacker of
// k networks holds k slots. Of the ACCEPTS places, a network takes 2 at
// most, and of full ones a drawn one, once in TAKE_WAIT s.

// Types
// -----

typedef struct sockaddr_in Addr;

// A connection: its socket (-1: none), what came and what waits to go (of
// which `sent` went), and when a byte last came (ms).
typedef struct {
  int   sock;
  Bytes in;
  Bytes out;
  u64   sent;
  u64   seen;
} Conn;

// A peer: its connection, the address it listens on (its hello says the
// port), whether it was dialed, whether its hello came, its name, the tip
// it told last, whether a question to it waits, the bytes of its answer
// (the first of what came) already applied, and its Txs that wait (each
// after its size).
// And its walk (Node): the hashes of the heads that it showed, after the
// block of the tree at `base` (NOWHERE: before the first), how many of
// the first the tree has, the line's count, last time and summed work, and
// whether its last answer of heads was full and all taken; of a line
// longer than a walk, its marks, their count, the one that the walk must
// end at, and what the line was proved to be worth (0: not yet).
typedef struct {
  Conn  conn;
  Addr  addr;
  u32   dialed;
  u32   known;
  u64   name;
  Hash  tip;
  u32   asked;
  u64   done;
  Bytes txs;
  Hash* line;
  u32   size;
  u32   took;
  u32   base;
  u64   high;
  u64   time;
  u128  work;
  u32   open;
  Hash* marks;
  u32   full;
  u32   mark;
  u128  goal;
} Peer;

// The socket that takes streams, the node's name, port and secret, the
// peers, the told addresses, and when each network last took a place.
typedef struct {
  int  sock;
  u64  name;
  u64  port;
  Hash secret;
  Peer peers[64];
  u32  size;
  Addr told[256];
  u64  took[1 << 16];
} Net;

// Constants
// ---------

// The places that the node dials, and those that it accepts.
#define DIALS   16
#define ACCEPTS 48

// The bytes of a message, and those that may wait to go to a connection.
#define MESSAGE_MOST ((u64)1 << 20)
#define OUT_MOST     ((u64)1 << 22)

// A peer that said nothing for this long (ms) is closed: each says its
// best block every second.
#define QUIET 30000

// A network takes a full place at most once in this many seconds.
#define TAKE_WAIT 64

// Conn
// ----

static u32 addr_same(Addr a, Addr b) {
  return a.sin_addr.s_addr == b.sin_addr.s_addr && a.sin_port == b.sin_port;
}

// Reads a port: 1 to 5 decimal digits, at most 65,535; 0 if text is not one.
static u32 port_parse(const char* text, u32* port) {
  u64 size = strspn(text, "0123456789");
  *port = (u32)strtoul(text, NULL, 10);
  return size >= 1 && size <= 5 && !text[size] && *port <= 65535;
}

// A port given by hand: one that is not ends the process.
static u32 port_read(const char* text) {
  u32 port;
  if (!port_parse(text, &port)) {
    die("no such port: %s", text);
  }
  return port;
}

// Reads "a.b.c.d:port" (an IPv4 address in numbers, then a port as
// port_parse reads it); 0 if text is not that. No name is looked up: a
// lookup waits on the network, and the node has one thread.
static u32 addr_read(const char* text, Addr* addr) {
  char  host[16];
  u32   port;
  char* colon = strrchr(text, ':');
  if (!colon || colon - text >= (long)sizeof host
      || !port_parse(colon + 1, &port)) {
    return 0;
  }
  memcpy(host, text, (size_t)(colon - text));
  host[colon - text] = 0;
  *addr = (Addr){.sin_family = AF_INET, .sin_port = htons((uint16_t)port)};
  return inet_pton(AF_INET, host, &addr->sin_addr) == 1;
}

// A socket that takes TCP streams on a port, of every address or of this
// machine's alone, that never waits.
static int conn_listen(u32 port, u32 open) {
  Addr addr = {0};
  int  yes  = 1;
  int  sock = socket(AF_INET, SOCK_STREAM, 0);
  addr.sin_family      = AF_INET;
  addr.sin_port        = htons((uint16_t)port);
  addr.sin_addr.s_addr = htonl(open ? INADDR_ANY : INADDR_LOOPBACK);
  setsockopt(sock, SOL_SOCKET, SO_REUSEADDR, &yes, sizeof yes);
  if (bind(sock, (struct sockaddr*)&addr, sizeof addr) || listen(sock, 64)) {
    die("cannot listen on TCP port %u", port);
  }
  fcntl(sock, F_SETFL, O_NONBLOCK);
  return sock;
}

// A connection of a socket that never waits, whose kernel holds at most
// 64 KiB to send (what waits beyond, the node bounds).
static Conn conn_make(int sock) {
  fcntl(sock, F_SETFL, O_NONBLOCK);
  setsockopt(sock, SOL_SOCKET, SO_SNDBUF, &(int){1 << 16}, sizeof(int));
  return (Conn){.sock = sock, .seen = time_ms()};
}

// Starts a stream to addr; it opens while the loop goes on.
static Conn conn_dial(Addr addr) {
  Conn c = conn_make(socket(AF_INET, SOCK_STREAM, 0));
  connect(c.sock, (struct sockaddr*)&addr, sizeof addr);
  return c;
}

static void conn_shut(Conn* c) {
  if (c->sock >= 0) {
    close(c->sock);
  }
  bytes_free(&c->in);
  bytes_free(&c->out);
  *c = (Conn){.sock = -1};
}

// Takes what the socket has, up to `most` bytes waiting: 0 if the stream
// ended or failed.
static u32 conn_read(Conn* c, u64 most) {
  u8  buf[1 << 16];
  u64 room = most - c->in.size;
  if (!room) {
    return 1;
  }
  ssize_t got = read(c->sock, buf, room < sizeof buf ? room : sizeof buf);
  if (got <= 0) {
    return got < 0 && errno == EAGAIN;
  }
  bytes_push(&c->in, buf, (u64)got);
  c->seen = time_ms();
  return 1;
}

// Gives the socket what it takes of what waits: 0 if the stream failed.
static u32 conn_write(Conn* c) {
  ssize_t put = write(c->sock, c->out.data + c->sent, c->out.size - c->sent);
  if (put < 0) {
    return errno == EAGAIN;
  }
  c->sent += (u64)put;
  if (c->sent == c->out.size) {
    c->sent     = 0;
    c->out.size = 0;
  }
  return 1;
}

// Adds a connection's socket to the sets that the loop waits on: to read
// if `read`, to write if anything waits to go.
static void conn_wait(Conn* c, u32 read, fd_set* r, fd_set* w, int* top) {
  if (c->sock < 0) {
    return;
  }
  if (read) {
    FD_SET(c->sock, r);
  }
  if (c->out.size) {
    FD_SET(c->sock, w);
  }
  *top = *top > c->sock ? *top : c->sock;
}

// Net
// ---

// Draws the node's name and secret, and opens its socket on a port.
static void net_init(Net* net, u32 port) {
  net->name   = hash_numb(hash_random(), 0);
  net->secret = hash_random();
  net->sock = conn_listen(port, 1);
  net->port = port;
}

// The peer at addr, or NULL.
static Peer* net_find(Net* net, Addr addr) {
  for (u32 i = 0; i < net->size; i++) {
    if (addr_same(net->peers[i].addr, addr)) {
      return &net->peers[i];
    }
  }
  return NULL;
}

// The network of an address: its IPv4 /16.
static u64 net_of(Addr addr) {
  return ntohl(addr.sin_addr.s_addr) >> 16;
}

// The places, dialed or not, that peers hold: of addr's network alone, or
// of all (addr NULL).
static u32 net_count(Net* net, u32 dialed, const Addr* addr) {
  u32 count = 0;
  for (u32 i = 0; i < net->size; i++) {
    Peer* p = &net->peers[i];
    count  += p->dialed == dialed && (!addr || net_of(p->addr) == net_of(*addr));
  }
  return count;
}

// Puts an address that a peer at `from` told in the slot of from's
// network, unless the node has a stream with the slot's address: so one
// stream holds one slot, and a slot one place at a time.
static void net_told(Net* net, Addr from, Addr addr) {
  u64 at = hash_numb(hash_with(net->secret, net_of(from)), 0) % 256;
  if (!net_find(net, net->told[at])) {
    net->told[at] = addr;
  }
}

// A told address, drawn at random: the first one from a slot drawn on.
static Addr net_draw(Net* net) {
  u64 at = hash_numb(hash_random(), 0);
  for (u32 i = 0; i < 256 && !net->told[at % 256].sin_port; i++) {
    at++;
  }
  return net->told[at % 256];
}

// Puts a peer out of its place: its stream is closed, and the last peer
// takes the place.
static void net_drop(Net* net, Peer* p) {
  conn_shut(&p->conn);
  free(p->line);
  free(p->marks);
  bytes_free(&p->txs);
  *p = net->peers[--net->size];
}

// A place for a stream of addr: one that the node dialed has one; one
// that it accepted, while its network holds fewer than 2, a free place,
// else that of a drawn peer, if accepted and its network took none in
// TAKE_WAIT s. Else NULL, and the stream is closed.
static Peer* net_peer(Net* net, Conn c, Addr addr, u32 dialed) {
  u64*  took = &net->took[net_of(addr)];
  u32   room = dialed || net_count(net, 0, NULL) < ACCEPTS;
  Peer* p    = room ? NULL
             : &net->peers[hash_numb(hash_random(), 0) % net->size];
  u32   take = p && !p->dialed && time_now() >= *took + TAKE_WAIT;
  if ((!dialed && net_count(net, 0, &addr) >= 2) || !(room || take)
      || (room && net->size == 64)) {
    conn_shut(&c);
    return NULL;
  }
  if (take) {
    *took = time_now();
    net_drop(net, p);
  }
  p  = &net->peers[net->size++];
  *p = (Peer){.conn = c, .addr = addr, .dialed = dialed};
  return p;
}

// Sends a message to a peer. One that does not read what it is sent is
// closed (its out holds OUT_MOST).
static void net_send(Peer* p, u8 kind, const u8* data, u64 size) {
  u32 head = (u32)size;
  if (p->conn.out.size + 5 + size > OUT_MOST) {
    conn_shut(&p->conn);
  }
  if (p->conn.sock < 0) {
    return;
  }
  bytes_push(&p->conn.out, &kind, 1);
  bytes_push(&p->conn.out, &head, 4);
  bytes_push(&p->conn.out, data, size);
}

// Sends a message to every peer whose hello came, but `not` (NULL: to all).
// A Tx goes only to a peer with less than a block's bytes waiting to go to
// it, so no block or answer waits behind more Txs than that: a Tx not told
// is told by the pool's retell (node_tick).
static void net_tell(Net* net, Peer* not, u8 kind, const u8* data, u64 size) {
  for (u32 i = 0; i < net->size; i++) {
    Peer* p     = &net->peers[i];
    u64   waits = p->conn.out.size - p->conn.sent;
    if (p->known && p != not && (kind != 't' || waits < BLOCK_SIZE)) {
      net_send(p, kind, data, size);
    }
  }
}

// The first whole message that came of a connection: 1, with its kind and
// bytes (good until the connection is read again); 0 if none is whole. A
// message too big ends the stream (*bad).
static u32 conn_message(Conn* c, u8* kind, Reader* r, u32* bad) {
  u32 size;
  if (c->in.size < 5) {
    return 0;
  }
  memcpy(&size, c->in.data + 1, 4);
  *bad |= size >= MESSAGE_MOST;
  if (*bad || c->in.size < 5 + (u64)size) {
    return 0;
  }
  *kind = c->in.data[0];
  *r    = (Reader){c->in.data + 5, size, 0};
  return 1;
}

// Drops the first `size` bytes that came of a connection.
static void conn_take(Conn* c, u64 size) {
  memmove(c->in.data, c->in.data + size, c->in.size - size);
  c->in.size -= size;
}
