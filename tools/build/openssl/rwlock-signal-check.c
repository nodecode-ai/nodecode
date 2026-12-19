/* rwlock-signal-check.c --- prove patched libcrypto.3.dylib survives SIGUSR2
 * storms without wedging CRYPTO_THREAD_write_lock on Darwin.
 *
 * SPDX-License-Identifier: MIT
 *
 * Load the shipped library and exercise concurrent context creation and
 * provider lookups while delivering the signal SBCL uses to stop for GC.
 * A watchdog bounds the run if a worker stalls in a pthread operation.
 *
 * Usage: cc -O2 -Wall -pthread -o rwlock-signal-check rwlock-signal-check.c
 *        ./rwlock-signal-check /path/to/libcrypto.3.dylib [rounds]
 */
#include <dlfcn.h>
#include <pthread.h>
#include <signal.h>
#include <stdatomic.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <unistd.h>

#define NUM_WORKERS 8
#define DEFAULT_ROUNDS 200
#define WATCHDOG_SECONDS 15

typedef void *(*ossl_lib_ctx_new_fn)(void);
typedef void (*ossl_lib_ctx_free_fn)(void *);
typedef void *(*evp_kdf_fetch_fn)(void *, const char *, const char *);
typedef void (*evp_kdf_free_fn)(void *);
typedef void *(*evp_mac_fetch_fn)(void *, const char *, const char *);
typedef void (*evp_mac_free_fn)(void *);

static ossl_lib_ctx_new_fn p_ctx_new;
static ossl_lib_ctx_free_fn p_ctx_free;
static evp_kdf_fetch_fn p_kdf_fetch;
static evp_kdf_free_fn p_kdf_free;
static evp_mac_fetch_fn p_mac_fetch;
static evp_mac_free_fn p_mac_free;

static pthread_t workers[NUM_WORKERS];
static int target_rounds = DEFAULT_ROUNDS;
static atomic_int workers_ready = 0;
static atomic_int workers_done = 0;
static atomic_ulong signals_handled = 0;
static atomic_ulong ops_completed = 0;

static void sigusr2_handler(int sig) {
  (void)sig;
  atomic_fetch_add_explicit(&signals_handled, 1, memory_order_relaxed);
}

static void *worker_main(void *arg) {
  (void)arg;
  atomic_fetch_add(&workers_ready, 1);
  while (atomic_load(&workers_ready) < NUM_WORKERS) {
    usleep(100);
  }
  for (int i = 0; i < target_rounds; i++) {
    void *ctx = p_ctx_new();
    if (!ctx) {
      fprintf(stderr, "rwlock-signal-check: OSSL_LIB_CTX_new returned NULL\n");
      _exit(2);
    }
    void *kdf = p_kdf_fetch(ctx, "TLS13-KDF", NULL);
    if (!kdf) {
      fprintf(stderr, "rwlock-signal-check: EVP_KDF_fetch(TLS13-KDF) returned NULL\n");
      _exit(2);
    }
    void *mac = p_mac_fetch(ctx, "HMAC", NULL);
    if (!mac) {
      fprintf(stderr, "rwlock-signal-check: EVP_MAC_fetch(HMAC) returned NULL\n");
      _exit(2);
    }
    p_mac_free(mac);
    p_kdf_free(kdf);
    p_ctx_free(ctx);
    atomic_fetch_add_explicit(&ops_completed, 1, memory_order_relaxed);
  }
  atomic_fetch_add(&workers_done, 1);
  return NULL;
}

static void *watchdog_main(void *arg) {
  (void)arg;
  for (int i = 0; i < WATCHDOG_SECONDS * 20; i++) {
    if (atomic_load(&workers_done) >= NUM_WORKERS) {
      return NULL;
    }
    usleep(50000);
  }
  fprintf(stderr,
          "rwlock-signal-check: FAIL (wedged after %ds; %d/%d workers done, %lu ops, %lu SIGUSR2)\n",
          WATCHDOG_SECONDS, atomic_load(&workers_done), NUM_WORKERS,
          atomic_load(&ops_completed), atomic_load(&signals_handled));
  _exit(1);
}

static void *must_sym(void *handle, const char *name) {
  void *sym = dlsym(handle, name);
  if (!sym) {
    fprintf(stderr, "rwlock-signal-check: dlsym(%s): %s\n", name, dlerror());
    exit(2);
  }
  return sym;
}

int main(int argc, char **argv) {
  if (argc < 2) {
    fprintf(stderr, "usage: %s /path/to/libcrypto.3.dylib [rounds]\n", argv[0]);
    return 64;
  }
  if (argc >= 3) {
    target_rounds = atoi(argv[2]);
    if (target_rounds <= 0) target_rounds = DEFAULT_ROUNDS;
  }

  void *handle = dlopen(argv[1], RTLD_NOW | RTLD_LOCAL);
  if (!handle) {
    fprintf(stderr, "rwlock-signal-check: dlopen(%s): %s\n", argv[1], dlerror());
    return 2;
  }

  p_ctx_new = (ossl_lib_ctx_new_fn)must_sym(handle, "OSSL_LIB_CTX_new");
  p_ctx_free = (ossl_lib_ctx_free_fn)must_sym(handle, "OSSL_LIB_CTX_free");
  p_kdf_fetch = (evp_kdf_fetch_fn)must_sym(handle, "EVP_KDF_fetch");
  p_kdf_free = (evp_kdf_free_fn)must_sym(handle, "EVP_KDF_free");
  p_mac_fetch = (evp_mac_fetch_fn)must_sym(handle, "EVP_MAC_fetch");
  p_mac_free = (evp_mac_free_fn)must_sym(handle, "EVP_MAC_free");

  struct sigaction sa;
  sigemptyset(&sa.sa_mask);
  sa.sa_flags = SA_RESTART;
  sa.sa_handler = sigusr2_handler;
  if (sigaction(SIGUSR2, &sa, NULL) != 0) {
    perror("rwlock-signal-check: sigaction");
    return 2;
  }

  // Check restoration both inside and outside an existing GC mask. Leave
  // an unrelated signal blocked to catch an accidental clear of the mask.
  sigset_t previous, mask, after;
  sigemptyset(&mask);
  sigaddset(&mask, SIGUSR1);
  if (pthread_sigmask(SIG_BLOCK, &mask, &previous) != 0) return 2;
  sigemptyset(&mask);
  sigaddset(&mask, SIGUSR2);
  for (int blocked = 0; blocked <= 1; ++blocked) {
    if (pthread_sigmask(blocked ? SIG_BLOCK : SIG_UNBLOCK, &mask, NULL) != 0) return 2;
    void *ctx = p_ctx_new();
    if (!ctx) return 2;
    p_ctx_free(ctx);
    if (pthread_sigmask(SIG_BLOCK, NULL, &after) != 0 ||
        sigismember(&after, SIGUSR2) != blocked || sigismember(&after, SIGUSR1) != 1) {
      fprintf(stderr, "rwlock-signal-check: FAIL (context changed the signal mask)\n");
      return 1;
    }
  }
  if (pthread_sigmask(SIG_SETMASK, &previous, NULL) != 0) return 2;

  pthread_t watchdog;
  int err = pthread_create(&watchdog, NULL, watchdog_main, NULL);
  if (err) {
    fprintf(stderr, "creating watchdog: %s\n", strerror(err));
    return 2;
  }
  for (int i = 0; i < NUM_WORKERS; i++) {
    err = pthread_create(&workers[i], NULL, worker_main, NULL);
    if (err) {
      fprintf(stderr, "creating worker: %s\n", strerror(err));
      return 2;
    }
  }
  // Keep the worker handles valid until delivery has stopped. A joined
  // worker no longer has a pthread_t that pthread_kill can safely use.
  while (atomic_load(&workers_ready) < NUM_WORKERS) usleep(100);
  while (atomic_load(&workers_done) < NUM_WORKERS) {
    for (int i = 0; i < NUM_WORKERS; i++) {
      pthread_kill(workers[i], SIGUSR2);
    }
    usleep(150);
  }
  for (int i = 0; i < NUM_WORKERS; i++) {
    pthread_join(workers[i], NULL);
  }
  pthread_join(watchdog, NULL);

  unsigned long handled = atomic_load(&signals_handled);
  unsigned long ops = atomic_load(&ops_completed);
  if (handled == 0) {
    fprintf(stderr, "rwlock-signal-check: FAIL (no SIGUSR2 handled; check proved nothing)\n");
    return 1;
  }
  printf("rwlock-signal-check: pass (%d threads x %d rounds = %lu ops, %lu SIGUSR2 handled)\n",
         NUM_WORKERS, target_rounds, ops, handled);
  return 0;
}
