#!/usr/bin/env bash
# Repro for issue #285: A mining node exposes candidate-block definitions through the Book API.
# Local run: bash tests/repro/285.sh [clang_dir]
# Convention: exits non-zero before fix (bug reproduced), exits 0 after fix.
set -euo pipefail

REPO="$(cd "$(dirname "$0")/../.." && pwd)"
SRC="${1:-$REPO/clang}"
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT

cat > "$TMP/repro285.c" <<'EOF'
#define _GNU_SOURCE
#define main kindelia_main
#include "kindelia.c"
#undef main

static Bytes call_http(u32 (*fn)(Node*, Bytes*, const char*), Node* n, const char* arg) {
  Bytes b = {0};
  fn(n, &b, arg);
  bytes_push(&b, "", 1);
  return b;
}

int main(void) {
  static Node n;
  START = time_now();
  LEVEL = 0; // difficulty 1
  vm_init();
  chain_init(&n.chain, NULL);
  pthread_mutex_init(&n.job.lock, NULL);
  if (pipe(n.job.wake) != 0) {
    perror("pipe");
    return 2;
  }

  // Create a deterministic wallet and mine block 0 to fund it.
  Hash wallet = hash_of((const u8*)"test-wallet-285", 15);
  Hash sec0   = wallet_nth(wallet, 0);
  Hash sec1   = wallet_nth(wallet, 1);
  Hash addr   = sign_key(sec0);
  Hash next   = sign_key(sec1);

  n.mining = 1;
  n.mine   = addr;
  node_fill(&n, NOWHERE);
  // Solve block 0 (difficulty 1: nonce 0 works).
  Bytes blk0 = {0};
  bytes_push(&blk0, n.block.data, n.block.size);
  node_block(&n, blk0.data, blk0.size, NULL);
  bytes_free(&blk0);
  if (node_height(&n) != 1) {
    fprintf(stderr, "setup failed: expected height 1, got %llu\n", (unsigned long long)node_height(&n));
    return 2;
  }

  // Build a deployment Tx for "Sample = U64;".
  const char* src = "Sample = U64;\n";
  Bytes file = {0};
  bytes_push(&file, src, strlen(src));
  u8 zero[8] = {0};
  u64 numbers = (file.size + 7) / 8;
  bytes_push(&file, zero, 8);
  Reader r = {file.data, 8 * numbers, 0};
  Bytes actn = {0};
  bytes_print(&actn, "-");
  for (u64 i = 0; i < numbers; i++) {
    bytes_print(&actn, "+(0x%llx,", reader_u64(&r));
  }
  bytes_print(&actn, "-$");
  for (u64 i = 0; i < numbers; i++) {
    bytes_print(&actn, ")");
  }
  char* body = wallet_body(&actn);

  Tx tx = {
    .from = addr,
    .next = next,
    .fees = 1000,
    .work = 4194304,
    .size = TX_BYTES + strlen(body) + 16 * 64,
    .body = (const u8*)body,
    .body_size = strlen(body),
  };
  tx_sign(&tx, sec0);
  Bytes tx_bytes = {0};
  tx_push(&tx_bytes, &tx);

  // Submit Tx to pool and pack candidate block 1 (without mining it yet).
  if (!node_tx(&n, tx_bytes.data, tx_bytes.size, NULL)) {
    fprintf(stderr, "setup failed: node_tx rejected: %s\n", n.why);
    return 2;
  }
  node_fill(&n, n.chain.best);

  Bytes info  = call_http(http_info,  &n, "");
  Bytes book3 = call_http(http_book,  &n, "?from=3");
  Bytes check = call_http(http_check, &n, "Next = U64;\n");

  printf("packed candidate (unconfirmed): height=%llu block_txns=%u\n",
         (unsigned long long)node_height(&n), n.block_txns);
  printf("  /info:       %s\n", (char*)info.data);
  printf("  /book?from=3:%s\n", (char*)book3.data);
  printf("  /check:      %s\n", (char*)check.data);

  int fail = 0;
  if (n.block_txns != 1) {
    fprintf(stderr, "FAIL: deployment tx was not packed into candidate block\n");
    fail = 1;
  }
  if (!strstr((char*)info.data, "\"book\":3,")) {
    fprintf(stderr, "FAIL: /info leaked candidate Book count (expected \"book\":3)\n");
    fail = 1;
  }
  if (strcmp((char*)book3.data, "[]") != 0) {
    fprintf(stderr, "FAIL: /book?from=3 exposed unconfirmed candidate definition\n");
    fail = 1;
  }
  if (!strstr((char*)check.data, "\"from\":3,")) {
    fprintf(stderr, "FAIL: /check shifted entry numbering using unconfirmed candidate (expected \"from\":3)\n");
    fail = 1;
  }
  bytes_free(&info);
  bytes_free(&book3);
  bytes_free(&check);

  if (fail) {
    return 1;
  }

  // Confirm that once the candidate block IS mined, Sample appears at @3.
  Bytes blk1 = {0};
  bytes_push(&blk1, n.block.data, n.block.size);
  node_block(&n, blk1.data, blk1.size, NULL);
  bytes_free(&blk1);

  info  = call_http(http_info,  &n, "");
  book3 = call_http(http_book,  &n, "?from=3");
  check = call_http(http_check, &n, "Next = U64;\n");
  printf("after block 1 confirmed: height=%llu\n", (unsigned long long)node_height(&n));
  if (!strstr((char*)info.data, "\"book\":4,") ||
      !strstr((char*)book3.data, "\"Sample\"") ||
      !strstr((char*)check.data, "\"from\":4,")) {
    fprintf(stderr, "FAIL: confirmed block 1 did not publish Sample at @3\n");
    return 1;
  }
  printf("PASS: Book API shows only committed definitions before confirmation, and @3 after\n");
  return 0;
}
EOF

clang -O2 -I"$SRC" -o "$TMP/repro285" "$TMP/repro285.c" -lm -lpthread
"$TMP/repro285"
