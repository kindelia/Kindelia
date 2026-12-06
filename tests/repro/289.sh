#!/usr/bin/env bash
# Repro for issue #289: A late mining worker can overwrite the current block's valid nonce.
# Local run: bash tests/repro/289.sh [clang_dir]
# Convention: exits non-zero before fix (bug reproduced), exits 0 after fix.
set -euo pipefail

REPO="$(cd "$(dirname "$0")/../.." && pwd)"
SRC="${1:-$REPO/clang}"
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT

cat > "$TMP/repro289.c" <<'EOF'
#define _GNU_SOURCE
#include <pthread.h>
#include <stdio.h>
#include <stdlib.h>

static pthread_mutex_t g_ctl = PTHREAD_MUTEX_INITIALIZER;
static pthread_cond_t  g_cv  = PTHREAD_COND_INITIALIZER;
static pthread_t g_worker_a;
static int g_a_set      = 0;
static int g_a_locks    = 0;
static int g_a_ready    = 0;
static int g_a_go       = 0;
static int g_a_done     = 0;
static pthread_t g_worker_b;
static int g_b_set      = 0;
static int g_b_locks    = 0;
static int g_b_done     = 0;

static int test_mutex_lock(pthread_mutex_t* m) {
  pthread_t self = pthread_self();
  pthread_mutex_lock(&g_ctl);
  if (g_a_set && pthread_equal(self, g_worker_a)) {
    g_a_locks++;
    if (g_a_locks == 2) {
      // Worker A solved turn 1 and is about to acquire job->lock to publish.
      g_a_ready = 1;
      pthread_cond_broadcast(&g_cv);
      while (!g_a_go) {
        pthread_cond_wait(&g_cv, &g_ctl);
      }
    } else if (g_a_locks == 3) {
      // Worker A finished publishing and looped around.
      g_a_done = 1;
      pthread_cond_broadcast(&g_cv);
      pthread_mutex_unlock(&g_ctl);
      pthread_exit(NULL);
    }
  } else if (g_b_set && pthread_equal(self, g_worker_b)) {
    g_b_locks++;
    if (g_b_locks == 3) {
      // Worker B finished publishing turn 2 and looped around.
      g_b_done = 1;
      pthread_cond_broadcast(&g_cv);
      pthread_mutex_unlock(&g_ctl);
      pthread_exit(NULL);
    }
  }
  pthread_mutex_unlock(&g_ctl);
  return pthread_mutex_lock(m);
}

#define pthread_mutex_lock test_mutex_lock
#define main kindelia_main
#include "kindelia.c"
#undef pthread_mutex_lock
#undef main

int main(void) {
  static Node n;
  START = time_now();
  LEVEL = 0; // difficulty 1: every nonce meets target
  vm_init();
  chain_init(&n.chain, NULL);
  pthread_mutex_init(&n.job.lock, NULL);
  if (pipe(n.job.wake) != 0) {
    perror("pipe");
    return 2;
  }
  n.mining = 1;
  n.mine.byte[0] = 0x11;
  node_fill(&n, NOWHERE); // turn 1

  pthread_mutex_lock(&g_ctl);
  if (pthread_create(&g_worker_a, NULL, job_mine, &n.job) != 0) {
    perror("pthread_create A");
    return 2;
  }
  g_a_set = 1;
  while (!g_a_ready) {
    pthread_cond_wait(&g_cv, &g_ctl);
  }
  pthread_mutex_unlock(&g_ctl);

  // Advance template to turn 2 with a different core hash.
  n.mine.byte[0] = 0x22;
  node_job(&n); // turn 2

  pthread_mutex_lock(&g_ctl);
  if (pthread_create(&g_worker_b, NULL, job_mine, &n.job) != 0) {
    perror("pthread_create B");
    return 2;
  }
  g_b_set = 1;
  while (!g_b_done) {
    pthread_cond_wait(&g_cv, &g_ctl);
  }
  // Now let stale Worker A attempt to publish turn 1 after turn 2 is solved.
  g_a_go = 1;
  pthread_cond_broadcast(&g_cv);
  while (!g_a_done) {
    pthread_cond_wait(&g_cv, &g_ctl);
  }
  pthread_mutex_unlock(&g_ctl);

  pthread_join(g_worker_a, NULL);
  pthread_join(g_worker_b, NULL);

  u64 pending_turn = n.job.done_turn;
  u64 current_turn = n.job.turn;
  node_mined(&n);
  u64 h = node_height(&n);
  printf("issue #289: current_turn=%llu pending_turn=%llu height_after_mined=%llu\n",
         (unsigned long long)current_turn,
         (unsigned long long)pending_turn,
         (unsigned long long)h);
  if (h != 1) {
    fprintf(stderr, "FAIL: late worker overwrote turn %llu nonce (pending_turn=%llu, height=%llu)\n",
            (unsigned long long)current_turn,
            (unsigned long long)pending_turn,
            (unsigned long long)h);
    return 1;
  }
  printf("PASS: current block's valid nonce preserved and block 0 accepted\n");
  return 0;
}
EOF

clang -O2 -I"$SRC" -o "$TMP/repro289" "$TMP/repro289.c" -lm -lpthread
"$TMP/repro289"
