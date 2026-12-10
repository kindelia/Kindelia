// Bytes
// =====
//
// A string of bytes that grows at its end (Bytes), and one that is read
// from its start (Reader). On the chain every number is 8 bytes, the low
// byte first: as it lies in the memory of the machines this client is
// built on, arm64 and x86-64, so a number's bytes are copied as they are.

// Types
// -----

typedef struct {
  u8* data;
  u64 size;
  u64 room;
} Bytes;

// What is left to read, and whether more was asked than there was.
typedef struct {
  const u8* data;
  u64       size;
  u32       bad;
} Reader;

// Prelude
// -------

_Static_assert(__BYTE_ORDER__ == __ORDER_LITTLE_ENDIAN__ && sizeof(void*) == 8,
               "kindelia is for 64-bit machines that keep the low byte first");

// Ends the process, saying why.
static _Noreturn void die(const char* fmt, ...) {
  va_list ap;
  va_start(ap, fmt);
  fprintf(stderr, "kindelia: ");
  vfprintf(stderr, fmt, ap);
  fprintf(stderr, "\n");
  va_end(ap);
  exit(1);
}

// The clock, in seconds since 1970; and milliseconds that no set of the
// clock moves, for the spans between a node's own moments.
static u64 time_now(void) {
  return (u64)time(NULL);
}

static u64 time_ms(void) {
  struct timespec t;
  clock_gettime(CLOCK_MONOTONIC, &t);
  return (u64)t.tv_sec * 1000 + (u64)t.tv_nsec / 1000000;
}

// Bytes
// -----

static void bytes_push(Bytes* b, const void* data, u64 size) {
  if (size > b->room - b->size) {
    if (size > (~(u64)0 - b->size) / 2) {
      die("out of memory");
    }
    b->room = 2 * (b->size + size);
    b->data = realloc(b->data, b->room);
    if (!b->data) {
      die("out of memory");
    }
  }
  if (size) {
    memcpy(b->data + b->size, data, size);
  }
  b->size += size;
}

static void bytes_push_u64(Bytes* b, u64 n) {
  bytes_push(b, &n, 8);
}

// Pushes text, written as printf writes it.
static void bytes_print(Bytes* b, const char* fmt, ...) {
  char    text[1024];
  va_list ap;
  va_start(ap, fmt);
  int n = vsnprintf(text, sizeof text, fmt, ap);
  va_end(ap);
  if (n > 0) {
    bytes_push(b, text, (u64)(n < (int)sizeof text ? n : (int)sizeof text - 1));
  }
}

// Pushes text as the inside of a JSON string.
static void bytes_quote(Bytes* b, const char* text, u64 size) {
  for (u64 i = 0; i < size; i++) {
    u8 c = (u8)text[i];
    if (c == '"' || c == '\\') {
      bytes_print(b, "\\%c", c);
    } else if (c < 32) {
      bytes_print(b, "\\u%04x", c);
    } else {
      bytes_push(b, &c, 1);
    }
  }
}

static void bytes_free(Bytes* b) {
  free(b->data);
  *b = (Bytes){0};
}

// The whole file at path, with a 0 after its end; data is NULL if it
// cannot be read.
static Bytes bytes_load(const char* path) {
  Bytes b = {0};
  FILE* f = fopen(path, "rb");
  if (!f) {
    return b;
  }
  fseek(f, 0, SEEK_END);
  b.room = (u64)ftell(f) + 1;
  b.data = malloc(b.room);
  rewind(f);
  b.size = fread(b.data, 1, b.room - 1, f);
  b.data[b.size] = 0;
  fclose(f);
  return b;
}

// Reader
// ------

// The next `size` bytes; if there are not as many, the reading is bad from
// then on, and gives zeros.
static const u8* reader_take(Reader* r, u64 size) {
  static const u8 zero[32];
  if (r->bad || size > r->size) {
    r->bad  = 1;
    r->size = 0;
    return size <= sizeof zero ? zero : NULL;
  }
  const u8* data = r->data;
  r->data += size;
  r->size -= size;
  return data;
}

static u64 reader_u64(Reader* r) {
  u64 n;
  memcpy(&n, reader_take(r, 8), 8);
  return n;
}

// Hex
// ---

// Writes `size` bytes as 2 * size hex digits and a 0.
static void hex_show(const u8* data, u64 size, char* text) {
  for (u64 i = 0; i < size; i++) {
    snprintf(text + 2 * i, 3, "%02x", data[i]);
  }
}

// Reads `size` bytes from 2 * size hex digits; 0 if text is not that.
static u32 hex_read(const char* text, u8* data, u64 size) {
  for (u64 i = 0; i < 2 * size; i++) {
    char c = text[i];
    u32  d = c >= '0' && c <= '9' ? (u32)(c - '0')
           : c >= 'a' && c <= 'f' ? (u32)(c - 'a' + 10)
           : c >= 'A' && c <= 'F' ? (u32)(c - 'A' + 10)
           : 16;
    if (d == 16) {
      return 0;
    }
    data[i / 2] = (u8)(i % 2 ? data[i / 2] | d : d << 4);
  }
  return text[2 * size] == 0;
}
