// Net
// ===
//
// How nodes talk: messages over UDP, cut in packets of 1,024 bytes at
// most, to a few peers. None of this is the chain's rule: a node may talk
// any way it likes. The packet, the kinds of message, the parts in which a
// message is put together, and how an address proves that it is a peer:
// SPEC.md, section 10 (Packets, Peers).
//
//   packet = kind 1 | name 4 | index 1 | count 1 | up to 1,017 bytes
//
// A message of `count` packets, 32 at the most and each but the last
// full, is whole when all have come; `name` tells one sender's messages
// apart. A packet lost is a message lost: what matters is asked again (a
// node says its best block every second).
//
// A question ('n', 'g') has one answer, one message ('d', 'a'), and a peer
// is asked one at a time: again once its answer came, or a second passed.
// A message of more packets than one, a peer's alone, is put together in
// one of that peer's own 8 parts, where a new one puts out the least
// lately seen: no peer's packets put out another's, and they come in any
// order. A told block that is put out is fetched by the next question. A
// message of one packet takes no part.
//
//   'h' hello   start 8 | level 8 | mine 8 | yours 8 | ask 8 | who 8
//   'p' tip     hash 32                    my best block
//   'n' next    yours 8 | hashes           send me the heads of your line
//                                          after the first of these that
//                                          it holds
//   'd' heads   up to 256 heads
//   'g' get     yours 8 | hashes           send me its blocks after that
//                                          one, or its heads if that one
//                                          is not the first
//   'a' blocks  blocks, each after its size (8)
//   'b' block   a block's bytes
//   't' tx      a transaction's bytes
//
// A packet says where it came from, and that can be a lie: a node that
// answered anyone would send its blocks to whoever a liar named. So a peer
// is an address that proved it reads what is sent to it: each node has a
// token for each address (a hash of the address under a secret of its
// own), says it in its hello (`mine`), and takes as a peer the address
// whose hello says it back (`yours`). A hello that does not is answered
// with a hello, never with more than it sent. A question says the token
// too, and no other is answered; all else is heard of a peer alone. A
// hello names in `who` a peer of its sender that speaks (0: none), so that
// a node finds peers. There are 64 peers at the most, and no IP holds
// them all (net_gives); one quiet for 30 s is told nothing but a hello.

// Types
// -----

typedef struct sockaddr_in Addr;

// A message whose packets are still coming.
typedef struct {
  u32  name;
  u32  count;
  u32  have;
  u64  last;
  u64  seen;
  u8   data[32 * 1017];
} Part;

// A peer: where it is, its count as it came, when it last spoke (ms),
// whether it was given by hand (such a peer is never forgotten), whether
// it proved its address, its token for this node, whether it was asked
// for a name that it did not give yet, the Txs that it said and that wait
// to be taken (each after its size), when it was last asked for its line
// (ms), the parts of its messages (for one more, the least lately seen
// goes: no peer's packets put out another's), and its walk (Node): the
// hashes of the heads that it showed, in their order after the block of
// the tree at `base` (NOWHERE: before the first block), how many of the
// first of them the tree has, how many blocks its line has up to the
// last, that one's time, the line's summed difficulty, and whether the
// peer's last answer of heads was full, and all taken: its line goes on
// after the walk; and, of a line longer than a walk, its marks, their
// count, the one that the walk must end at, and what the line was proved
// to be worth (0: not yet).
typedef struct {
  Addr  addr;
  u64   came;
  u64   seen;
  u32   fixed;
  u32   known;
  u64   token;
  u32   sought;
  Bytes waits[2];
  u64   asked;
  Part  parts[8];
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

// The peers are those that are told. `came` counts the places taken,
// `seen` the packets put in parts. `owed` is the bytes of blocks that a
// place, or after the places the addresses of one share of the IPs, may
// still be sent, as of `paid`.
typedef struct {
  int  sock;
  u32  name;
  Hash secret;
  Peer peers[64];
  u32  size;
  u64  came;
  u64  seen;
  u64  owed[128];
  u64  paid[128];
} Net;

// Constants
// ---------

#define PACKET 1024
#define CHUNK  (PACKET - 7)

// A peer that said nothing for this long (ms) is told nothing but a hello.
#define QUIET 30000

// The most packets that the loop reads between two turns.
#define READS 256

// Net
// ---

static u32 addr_same(Addr a, Addr b) {
  return a.sin_addr.s_addr == b.sin_addr.s_addr && a.sin_port == b.sin_port;
}

// Reads a port: 1 to 5 decimal digits, at most 65,535; 0 if text is not one.
static u32 port_parse(const char* text, u32* port) {
  u32 size = 0;
  *port = 0;
  while (size <= 5 && text[size] >= '0' && text[size] <= '9') {
    *port = *port * 10 + (u32)(text[size++] - '0');
  }
  return size >= 1 && size <= 5 && text[size] == 0 && *port <= 65535;
}

// A port given by hand: one that is not ends the process.
static u32 port_read(const char* text) {
  u32 port;
  if (!port_parse(text, &port)) {
    die("no such port: %s", text);
  }
  return port;
}

// Reads "host:port" (an IPv4 address or a name, then a port as port_parse
// reads it); 0 if text is not that, or names no host.
static u32 addr_read(const char* text, Addr* addr) {
  char  host[256];
  u32   port;
  char* colon = strrchr(text, ':');
  if (!colon || colon - text >= (long)sizeof host
      || !port_parse(colon + 1, &port)) {
    return 0;
  }
  memcpy(host, text, (size_t)(colon - text));
  host[colon - text] = 0;
  struct addrinfo  want = {.ai_family = AF_INET};
  struct addrinfo* found;
  if (getaddrinfo(host, NULL, &want, &found)) {
    return 0;
  }
  memcpy(addr, found->ai_addr, sizeof *addr);
  freeaddrinfo(found);
  addr->sin_port = htons((uint16_t)port);
  return 1;
}

// Opens the socket of a net that is all zero (a static one) on a port,
// with its 4 MB buffer or not at all, and draws the secret of the tokens.
static void net_init(Net* net, u32 port) {
  Addr      addr   = {0};
  int       big    = 1 << 22;
  socklen_t size   = sizeof big;
  FILE*     random = fopen("/dev/urandom", "rb");
  if (!random || fread(net->secret.byte, 1, 32, random) != 32) {
    die("cannot read /dev/urandom");
  }
  fclose(random);
  net->sock = socket(AF_INET, SOCK_DGRAM, 0);
  addr.sin_family      = AF_INET;
  addr.sin_port        = htons((uint16_t)port);
  addr.sin_addr.s_addr = htonl(INADDR_ANY);
  setsockopt(net->sock, SOL_SOCKET, SO_RCVBUF, &big, sizeof big);
  setsockopt(net->sock, SOL_SOCKET, SO_SNDBUF, &big, sizeof big);
  getsockopt(net->sock, SOL_SOCKET, SO_RCVBUF, &big, &size);
  if (big < 1 << 22) {
    die("the socket's buffer is under 4 MB (Linux: raise net.core.rmem_max)");
  }
  if (bind(net->sock, (struct sockaddr*)&addr, sizeof addr)) {
    die("cannot listen on UDP port %u", port);
  }
}

// This node's token for an address.
static u64 net_token(Net* net, Addr addr) {
  u8 seed[38];
  memcpy(seed, net->secret.byte, 32);
  memcpy(seed + 32, &addr.sin_addr.s_addr, 4);
  memcpy(seed + 36, &addr.sin_port, 2);
  return hash_numb(hash_of(seed, 38), 0);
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

// The places that the IP of addr holds.
static u32 net_held(Net* net, Addr addr) {
  u32 held = 0;
  for (u32 i = 0; i < net->size; i++) {
    held += net->peers[i].addr.sin_addr.s_addr == addr.sin_addr.s_addr;
  }
  return held;
}

// The place that a full table gives to addr, or NULL: the last come, not
// given by hand, of the IP that holds most, if that is two more than the
// IP of addr holds. Each take evens two IPs: the takes end.
static Peer* net_gives(Net* net, Addr addr) {
  Peer* last = NULL;
  u32   most = net_held(net, addr) + 1;
  for (u32 i = 0; i < net->size; i++) {
    Peer* p    = &net->peers[i];
    u32   held = net_held(net, p->addr);
    if (!p->fixed
        && (held > most || (last && held == most && p->came > last->came))) {
      last = p;
      most = held;
    }
  }
  return last;
}

// The peer at addr, who just spoke. A new one takes a free place, or else
// that of a peer, not given by hand, that said nothing for QUIET, or else
// what a full table gives, or it is no peer (NULL).
static Peer* net_peer(Net* net, Addr addr, u32 fixed) {
  u64   now  = time_ms();
  Peer* peer = net_find(net, addr);
  if (peer) {
    peer->seen   = now;
    peer->fixed |= fixed;
    return peer;
  }
  if (net->size < 64) {
    peer = &net->peers[net->size++];
  }
  for (u32 i = 0; i < net->size && !peer; i++) {
    Peer* p = &net->peers[i];
    peer = !p->fixed && now - p->seen >= QUIET ? p : NULL;
  }
  if (!peer) {
    peer = net_gives(net, addr);
  }
  if (peer) {
    free(peer->line);
    free(peer->marks);
    bytes_free(&peer->waits[0]);
    bytes_free(&peer->waits[1]);
    memset(peer, 0, sizeof *peer);
    peer->addr  = addr;
    peer->came  = ++net->came;
    peer->seen  = now;
    peer->fixed = fixed;
  }
  return peer;
}

// Sends a message to addr, in as many packets as it takes.
static void net_send(Net* net, Addr addr, u8 kind, const u8* data, u64 size) {
  u8  packet[PACKET];
  u32 count = (u32)((size + CHUNK - 1) / CHUNK);
  u32 name  = net->name++;
  count = count ? count : 1;
  for (u32 i = 0; i < count; i++) {
    u64 from = (u64)i * CHUNK;
    u64 part = size - from < CHUNK ? size - from : CHUNK;
    packet[0] = kind;
    memcpy(packet + 1, &name, 4);
    packet[5] = (u8)i;
    packet[6] = (u8)count;
    memcpy(packet + 7, data + from, part);
    struct sockaddr* to = (struct sockaddr*)&addr;
    sendto(net->sock, packet, 7 + part, 0, to, sizeof addr);
  }
}

// Sends a message to every peer that spoke of late, but `not` (NULL: to
// all).
static void net_tell(Net* net, Addr* not, u8 kind, const u8* data, u64 size) {
  u64 now = time_ms();
  for (u32 i = 0; i < net->size; i++) {
    Peer* p = &net->peers[i];
    u32   live = p->known && now - p->seen < QUIET;
    u32   skip = not && addr_same(*not, p->addr);
    if (live && !skip) {
      net_send(net, p->addr, kind, data, size);
    }
  }
}

// Takes packets off the socket until one makes a message whole, each
// counted in *read, READS at the most: 1, with its kind, its sender and its
// bytes (which stay good until the next call); 0 when no packet waits, or
// READS were taken. So packets that make no message cannot hold the loop.
static u32 net_recv(Net* net, u8* kind, Addr* from, Reader* r, u32* read) {
  static u8 packet[PACKET];
  while (*read < READS) {
    socklen_t len = sizeof *from;
    ssize_t   n   = recvfrom(net->sock, packet, PACKET, MSG_DONTWAIT,
                             (struct sockaddr*)from, &len);
    if (n < 0) {
      return 0;
    }
    ++*read;
    if (n < 7 || packet[6] == 0 || packet[6] > 32 ||
        packet[5] >= packet[6] || (packet[5] + 1 < packet[6] && n != PACKET)) {
      continue;
    }
    u32   name;
    u32   index = packet[5];
    u32   count = packet[6];
    Peer* peer  = net_find(net, *from);
    Part* part  = NULL;
    memcpy(&name, packet + 1, 4);
    *kind = packet[0];
    *r    = (Reader){packet + 7, (u64)n - 7, 0};
    if (count == 1) {
      return 1;
    }
    if (!peer || !peer->known) {
      continue;
    }
    for (u32 i = 0; i < 8; i++) {
      Part* p = &peer->parts[i];
      if (p->count && p->name == name) {
        part = p;
        break;
      }
      if (!part || p->seen < part->seen) {
        part = p;
      }
    }
    if (!part->count || part->name != name) {
      part->name  = name;
      part->count = count;
      part->have  = 0;
    }
    part->seen  = ++net->seen;
    part->have |= (u32)1 << index;
    memcpy(part->data + (u64)index * CHUNK, packet + 7, (size_t)n - 7);
    if (index == count - 1) {
      part->last = (u64)n - 7;
    }
    if (part->count == count && part->have == (u32)(((u64)1 << count) - 1)) {
      *r = (Reader){part->data, (u64)(count - 1) * CHUNK + part->last, 0};
      part->count = 0;
      part->seen  = 0;
      return 1;
    }
  }
  return 0;
}
