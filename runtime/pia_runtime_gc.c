#define _GNU_SOURCE 1
#include "pia_runtime.h"
#include "pia_runtime_internal.h"
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <pthread.h>
#include <signal.h>
#include <sched.h>
#include <sys/resource.h>
#include <unistd.h>

/* Conservative stack/heap word scans intentionally race mutator
   writes (any word read was a valid pointer at read time); exclude
   the scanner itself from ThreadSanitizer when it is active. */
#if defined(__SANITIZE_THREAD__)
#define PIA_TSAN_IGNORE __attribute__((no_sanitize_thread))
#else
#define PIA_TSAN_IGNORE
#endif

size_t pia_checked_size_add(size_t left, size_t right) {
    if (left > SIZE_MAX - right) pia_fail("allocation size overflow");
    return left + right;
}

size_t pia_checked_size_mul(size_t left, size_t right) {
    if (left != 0 && right > SIZE_MAX / left) pia_fail("allocation size overflow");
    return left * right;
}

/* Call-recursion bound: generated Pia functions call pia_stack_check()
   on entry; it compares the current stack pointer against a per-thread
   limit derived from the thread's real stack bounds (set once by
   generated main / pool workers). Without this, unbounded recursion
   (direct, mutual, through closures) segfaults on stack exhaustion;
   with it, exhaustion is a clean pia_fail. Tail calls reuse the frame
   (goto) and are not depth-checked, matching their constant-stack
   semantics. Threads that never set a base (foreign FFI threads) are
   unchecked rather than misjudged. */
static PIA_THREAD_LOCAL uintptr_t pia_stack_limit = 0;

void pia_stack_set_base(void) {
    char marker = 0;
    uintptr_t here = (uintptr_t)&marker;
    uintptr_t limit = 0;
#if defined(__linux__)
    {
        pthread_attr_t attr;
        if (pthread_getattr_np(pthread_self(), &attr) == 0) {
            void *stack_addr = NULL;
            size_t stack_size = 0;
            if (pthread_attr_getstack(&attr, &stack_addr, &stack_size) == 0 && stack_addr != NULL && stack_size > 0) {
                limit = (uintptr_t)stack_addr + 131072u;
            }
            pthread_attr_destroy(&attr);
        }
    }
#endif
    if (limit == 0) {
        struct rlimit rl;
        if (getrlimit(RLIMIT_STACK, &rl) == 0 && rl.rlim_cur != (rlim_t)-1 && rl.rlim_cur > 1048576) {
            /* Stack grows down from just below `here` (top frames are
               shallow when this runs: generated main / worker entry). */
            limit = here - (uintptr_t)rl.rlim_cur + 131072u;
        }
    }
    if (limit != 0 && limit < here) pia_stack_limit = limit;
    (void)marker;
}

void pia_stack_check(void) {
    if (pia_stack_limit != 0) {
        char marker = 0;
        if ((uintptr_t)&marker < pia_stack_limit) {
            pia_fail("call stack overflow: recursion too deep");
        }
        (void)marker;
    }
}

/* Grow a registry array to next_capacity elements with checked
   arithmetic. Callers pass a next_capacity computed via
   pia_checked_size_add(capacity, capacity) (or a literal), never a
   raw capacity * 2. */
static void *pia_gc_grow_array(void *pointer, size_t next_capacity, size_t element_size) {
    void *grown = realloc(pointer, pia_checked_size_mul(next_capacity, element_size));
    if (grown == NULL) pia_fail("out of memory");
    return grown;
}

static size_t pia_gc_next_capacity(size_t capacity, size_t minimum) {
    return capacity < minimum ? minimum : pia_checked_size_add(capacity, capacity);
}

/* ------------------------------------------------------------------ */
/* Conservative mark-sweep collector over every allocation.           */
/*                                                                    */
/* All Pia heap memory funnels through pia_xmalloc, so each block    */
/* carries a small header and is registered. Collection marks from   */
/* registered roots (module globals), the exception-frame chain and  */
/* a conservative scan of the C stack, then traces marked blocks by  */
/* scanning their contents as potential pointers (interior pointers  */
/* resolve by address range). False positives only retain garbage;   */
/* the collector never needs type information, which suits the       */
/* by-value PValue representation. Cycles are handled by marking.    */
/* At process exit an atexit handler frees every remaining block so  */
/* leak checkers see no abandoned allocations.                       */
/* ------------------------------------------------------------------ */

typedef struct PiaGcHeader {
    size_t size;
    size_t index;
} PiaGcHeader;

typedef struct PiaGcBlock {
    void *base;
    size_t size;
    int marked;
    int scanned;
    int dead;
} PiaGcBlock;

typedef struct PiaGcRoot {
    void *slot;
    size_t size;
} PiaGcRoot;

static PiaGcBlock *pia_gc_blocks = NULL;
static size_t pia_gc_count = 0;
static size_t pia_gc_capacity = 0;
static PiaGcRoot *pia_gc_roots = NULL;
static size_t pia_gc_root_count = 0;
static size_t pia_gc_root_capacity = 0;
static size_t pia_gc_since_collect = 0;
static int pia_gc_collecting = 0;
static pthread_mutex_t pia_gc_lock = PTHREAD_MUTEX_INITIALIZER;
static pthread_once_t pia_gc_once = PTHREAD_ONCE_INIT;
int pia_gc_workers_active = 0;
static int pia_gc_phase = 0;
static size_t pia_gc_sorted_count = 0;
static size_t *pia_gc_queue = NULL;
static size_t pia_gc_queue_count = 0;
static size_t pia_gc_queue_capacity = 0;
/* Frees requested while marking (phase 1) are deferred until the
   finish drain: unregistering then would swap-remove inside the
   sorted prefix and invalidate indices already in the marking
   queue. Processed by pia_gc_process_deferred_locked. */
static void **pia_gc_deferred_frees = NULL;
static size_t pia_gc_deferred_count = 0;
static size_t pia_gc_deferred_capacity = 0;
/* Write barriers (incremental marking): a store of a pointer into
   a heap block happens after this barrier call; the dirty range is
   recorded here (own short-held lock, so mutators holding task or
   channel locks never wait on the GC lock) and shaded at the next
   marking chunk or at the finish pause. Shading the stored words
   directly closes the black-to-white hole: a block already scanned
   this cycle cannot hide a newly stored reference. */
typedef struct {
    const void *start;
    size_t length;
} PiaGcBarrier;
static PiaGcBarrier *pia_gc_barriers = NULL;
static size_t pia_gc_barrier_count = 0;
static size_t pia_gc_barrier_capacity = 0;
static pthread_mutex_t pia_gc_barrier_lock = PTHREAD_MUTEX_INITIALIZER;
static uintptr_t pia_gc_tail_min = ~(uintptr_t)0;
static uintptr_t pia_gc_tail_max = 0;
/* ---- worker registry for the snapshot (ADR 0004 addenda) ----
   Collection runs only on the main thread. The cycle-start
   snapshot does not park workers: it signals each registered
   worker (SIGUSR2) to flush its registers into its slot, then
   seeds stack ranges and captured registers while mutators run. */
static pthread_mutex_t pia_gc_park_lock = PTHREAD_MUTEX_INITIALIZER;
static pthread_t pia_gc_main_thread;

typedef struct {
    pthread_t thread;
    char *stack_lo;
    size_t stack_size;
    jmp_buf registers;
    int captured;
    unsigned long generation;
    int active;
} PiaGcWorker;

/* Worker registry: a dynamically grown directory of individually
   allocated slots. Slots never move and are never freed during the
   run (plain malloc, not GC blocks: a snapshot taken under the park
   lock keeps dereferencing slot pointers while mutators run, and
   generation counters reject entries whose slot was reused), so
   any number of threads can be registered — the former fixed
   256-slot table left threads above the cap with unscanned stacks,
   making their live objects collectable. The directory only grows
   (doubling, under the park lock, which every directory access
   holds) and is released at exit. */
static PiaGcWorker **pia_gc_workers = NULL;
static size_t pia_gc_worker_count = 0;
static size_t pia_gc_worker_capacity = 0;
static PIA_THREAD_LOCAL PiaGcWorker *pia_gc_self_slot = NULL;

/* Signal-assisted register capture for the cycle-start
   snapshot: the collector sends SIGUSR2 to each worker; the
   handler flushes the interrupted thread's registers into its
   slot and flags completion, then execution resumes at once.
   No mutator parking: stacks are seeded below while workers
   run (snapshot words are conservative: any value read was a
   valid pointer at read time, and heap edges are covered by
   marking plus write barriers). */
static void pia_gc_capture_handler(int signal_number) {
    (void)signal_number;
    if (pia_gc_self_slot != NULL) {
        (void)sigsetjmp(pia_gc_self_slot->registers, 0);
        __atomic_store_n(&pia_gc_self_slot->captured, 1, __ATOMIC_RELEASE);
    }
}

/* Caller must hold pia_gc_park_lock. With create, an inactive slot
   is reused when available; otherwise the directory grows and a
   fresh slot is allocated. Growth failure is fatal (pia_fail),
   like every other registry in this file: running a thread with
   an unscanned stack would make its live objects collectable. */
static PiaGcWorker *pia_gc_worker_slot(pthread_t self, int create) {
    PiaGcWorker *free_slot = NULL;
    for (size_t index = 0; index < pia_gc_worker_count; index++) {
        if (pia_gc_workers[index]->active && pthread_equal(pia_gc_workers[index]->thread, self))
            return pia_gc_workers[index];
        if (!pia_gc_workers[index]->active && free_slot == NULL) free_slot = pia_gc_workers[index];
    }
    if (!create) return NULL;
    if (free_slot != NULL) return free_slot;
    if (pia_gc_worker_count == pia_gc_worker_capacity) {
        size_t next_capacity = pia_gc_next_capacity(pia_gc_worker_capacity, 16);
        pia_gc_workers = (PiaGcWorker **)pia_gc_grow_array(pia_gc_workers, next_capacity, sizeof(PiaGcWorker *));
        pia_gc_worker_capacity = next_capacity;
    }
    PiaGcWorker *slot = (PiaGcWorker *)malloc(sizeof(PiaGcWorker));
    if (slot == NULL) pia_fail("out of memory");
    memset(slot, 0, sizeof(PiaGcWorker));
    pia_gc_workers[pia_gc_worker_count++] = slot;
    return slot;
}

void pia_gc_register_worker(void) {
    pthread_t self = pthread_self();
    pthread_attr_t attr;
    void *stack_addr = NULL;
    size_t stack_size = 0;
    if (pthread_getattr_np(self, &attr) == 0) {
        pthread_attr_getstack(&attr, &stack_addr, &stack_size);
        pthread_attr_destroy(&attr);
    }
    pia_enter_critical();
    pthread_mutex_lock(&pia_gc_park_lock);
    PiaGcWorker *slot = pia_gc_worker_slot(self, 1);
    if (slot != NULL) {
        slot->thread = self;
        slot->stack_lo = (char *)stack_addr;
        slot->stack_size = stack_size;
        slot->captured = 0;
        __atomic_add_fetch(&slot->generation, 1, __ATOMIC_ACQ_REL);
        slot->active = 1;
        pia_gc_self_slot = slot;
    }
    pthread_mutex_unlock(&pia_gc_park_lock);
    pia_exit_critical();
}

void pia_gc_unregister_worker(void) {
    pia_gc_self_slot = NULL;
    pthread_t self = pthread_self();
    pia_enter_critical();
    pthread_mutex_lock(&pia_gc_park_lock);
    PiaGcWorker *slot = pia_gc_worker_slot(self, 0);
    if (slot != NULL) slot->active = 0;
    pthread_mutex_unlock(&pia_gc_park_lock);
    pia_exit_critical();
}

static void pia_gc_mark_work_chunk(void);

PValue pia_gc_safepoint(void) {
    pia_task_check_cancel();
    if (__atomic_load_n(&pia_gc_phase, __ATOMIC_ACQUIRE) == 1) pia_gc_mark_work_chunk();
    return pia_unit();
}

/* Snapshot list for one cycle: taken under the park lock at
   capture start, so workers registered afterwards are
   deterministically excluded (they rely on born-marked
   allocations, barriers and heap marking from seeded roots).
   Each entry pins the slot generation it captured; a slot
   reused by a new worker (generation changed) is never scanned
   with the old worker's stack range. */
typedef struct {
    PiaGcWorker *slot;
    pthread_t thread;
    unsigned long generation;
} PiaGcSnapshotEntry;

/* The snapshot array grows on demand (retained, plain malloc) to
   the largest worker count seen; entries are rewritten every
   capture under the park lock. */
static PiaGcSnapshotEntry *pia_gc_snapshot = NULL;
static size_t pia_gc_snapshot_capacity = 0;
static int pia_gc_snapshot_count = 0;

static void pia_gc_capture_workers(void) {
    pia_enter_critical();
    pthread_mutex_lock(&pia_gc_park_lock);
    if (pia_gc_worker_count > pia_gc_snapshot_capacity) {
        size_t next_capacity = pia_gc_next_capacity(pia_gc_snapshot_capacity, 16);
        while (next_capacity < pia_gc_worker_count) next_capacity = pia_checked_size_add(next_capacity, next_capacity);
        pia_gc_snapshot =
            (PiaGcSnapshotEntry *)pia_gc_grow_array(pia_gc_snapshot, next_capacity, sizeof(PiaGcSnapshotEntry));
        pia_gc_snapshot_capacity = next_capacity;
    }
    pia_gc_snapshot_count = 0;
    for (size_t index = 0; index < pia_gc_worker_count; index++) {
        PiaGcWorker *slot = pia_gc_workers[index];
        if (!slot->active) continue;
        __atomic_store_n(&slot->captured, 0, __ATOMIC_RELEASE);
        pia_gc_snapshot[pia_gc_snapshot_count].slot = slot;
        pia_gc_snapshot[pia_gc_snapshot_count].thread = slot->thread;
        pia_gc_snapshot[pia_gc_snapshot_count].generation = __atomic_load_n(&slot->generation, __ATOMIC_ACQUIRE);
        pia_gc_snapshot_count++;
    }
    /* Signal while still holding the park lock: a worker cannot
       unregister/exit and have its pthread_t recycled between the
       snapshot and the kill. The handler needs no lock (TLS slot +
       atomic store), so holding it across pthread_kill is safe. */
    for (int index = 0; index < pia_gc_snapshot_count; index++) {
        PiaGcSnapshotEntry *entry = &pia_gc_snapshot[index];
        if (entry->slot->active && __atomic_load_n(&entry->slot->generation, __ATOMIC_ACQUIRE) == entry->generation)
            (void)pthread_kill(entry->thread, SIGUSR2);
    }
    pthread_mutex_unlock(&pia_gc_park_lock);
    pia_exit_critical();
    /* Bounded wait: a worker in uninterruptible sleep or with
       SIGUSR2 blocked must not hang the collector (and every
       allocation behind pia_gc_lock) forever. Workers that never
       flush simply contribute no captured registers this cycle;
       their stacks are still seeded under generation checks. */
    for (int attempt = 0; attempt < 100000; attempt++) {
        int done = 1;
        for (int index = 0; index < pia_gc_snapshot_count; index++) {
            PiaGcSnapshotEntry *entry = &pia_gc_snapshot[index];
            PiaGcWorker *slot = entry->slot;
            if (slot->active && __atomic_load_n(&slot->generation, __ATOMIC_ACQUIRE) == entry->generation &&
                !__atomic_load_n(&slot->captured, __ATOMIC_ACQUIRE)) {
                done = 0;
                break;
            }
        }
        if (done) break;
        sched_yield();
    }
}

static volatile char *pia_gc_stack_bottom = NULL;
#define PIA_GC_COLLECT_BYTES ((size_t)4 * 1024 * 1024)

static void pia_gc_free_all_at_exit(void);

static struct sigaction pia_gc_prev_sigusr2;
static int pia_gc_prev_sigusr2_valid = 0;
static void (*pia_gc_prev_sigpipe)(int) = NULL;
static int pia_gc_prev_sigpipe_valid = 0;

void pia_gc_restore_signals(void) {
    if (pia_gc_prev_sigusr2_valid) (void)sigaction(SIGUSR2, &pia_gc_prev_sigusr2, NULL);
    if (pia_gc_prev_sigpipe_valid) (void)signal(SIGPIPE, pia_gc_prev_sigpipe);
    pia_preempt_restore_handler();
}

static void pia_gc_init_once(void) {
    struct sigaction action;
    memset(&action, 0, sizeof(action));
    action.sa_handler = pia_gc_capture_handler;
    sigemptyset(&action.sa_mask);
    action.sa_flags = SA_RESTART;
    if (sigaction(SIGUSR2, &action, &pia_gc_prev_sigusr2) != 0) pia_fail("cannot install GC snapshot signal handler");
    pia_gc_prev_sigusr2_valid = 1;
    /* Socket writes to closed peers must surface as EPIPE errors,
       not kill the process with SIGPIPE (SSL_write and other raw
       send paths do not pass MSG_NOSIGNAL). Previous disposition
       is saved and restored at exit. */
    pia_gc_prev_sigpipe = signal(SIGPIPE, SIG_IGN);
    pia_gc_prev_sigpipe_valid = 1;
    pia_gc_main_thread = pthread_self();
    volatile char marker = 0;
    pia_gc_stack_bottom = &marker;
    (void)marker;
    if (atexit(pia_gc_free_all_at_exit) != 0) pia_fail("cannot register gc exit handler");
}

static void pia_gc_ensure_init(void) { pthread_once(&pia_gc_once, pia_gc_init_once); }

void pia_gc_init(void) { pia_gc_ensure_init(); }

void pia_gc_register_root(void *slot, size_t size) {
    pia_gc_ensure_init();
    pia_enter_critical();
    pthread_mutex_lock(&pia_gc_lock);
    if (pia_gc_root_count == pia_gc_root_capacity) {
        size_t next_capacity = pia_gc_next_capacity(pia_gc_root_capacity, 16);
        pia_gc_roots = (PiaGcRoot *)pia_gc_grow_array(pia_gc_roots, next_capacity, sizeof(PiaGcRoot));
        pia_gc_root_capacity = next_capacity;
    }
    pia_gc_roots[pia_gc_root_count].slot = slot;
    pia_gc_roots[pia_gc_root_count].size = size;
    pia_gc_root_count++;
    pthread_mutex_unlock(&pia_gc_lock);
    pia_exit_critical();
}

static PiaGcHeader *pia_gc_header_of(void *base) { return ((PiaGcHeader *)base) - 1; }

static void pia_gc_register(void *base, size_t size) {
    if (pia_gc_count == pia_gc_capacity) {
        size_t next_capacity = pia_gc_next_capacity(pia_gc_capacity, 1024);
        pia_gc_blocks = (PiaGcBlock *)pia_gc_grow_array(pia_gc_blocks, next_capacity, sizeof(PiaGcBlock));
        pia_gc_capacity = next_capacity;
    }
    pia_gc_blocks[pia_gc_count].base = base;
    pia_gc_blocks[pia_gc_count].size = size;
    pia_gc_blocks[pia_gc_count].marked = pia_gc_phase == 1 ? 1 : 0;
    pia_gc_blocks[pia_gc_count].scanned = 0;
    pia_gc_blocks[pia_gc_count].dead = 0;
    pia_gc_header_of(base)->index = pia_gc_count;
    if (pia_gc_phase == 1 && pia_gc_count >= pia_gc_sorted_count) {
        uintptr_t lo = (uintptr_t)base;
        uintptr_t hi = lo + size;
        if (lo < pia_gc_tail_min) pia_gc_tail_min = lo;
        if (hi > pia_gc_tail_max) pia_gc_tail_max = hi;
    }
    pia_gc_count++;
    __atomic_add_fetch(&pia_gc_since_collect, size, __ATOMIC_RELAXED);
}

static void pia_gc_register_locked(void *base, size_t size) {
    pia_enter_critical();
    pthread_mutex_lock(&pia_gc_lock);
    pia_gc_register(base, size);
    pthread_mutex_unlock(&pia_gc_lock);
    pia_exit_critical();
}

static void pia_gc_unregister_index(size_t index) {
    PiaGcHeader *header = pia_gc_header_of(pia_gc_blocks[index].base);
    free(header);
    pia_gc_count--;
    if (index != pia_gc_count) {
        pia_gc_blocks[index] = pia_gc_blocks[pia_gc_count];
        pia_gc_header_of(pia_gc_blocks[index].base)->index = index;
    }
}

/* Caller holds pia_gc_lock. Only called from the finish drain,
   where the marking queue is empty and no binary search follows,
   so swap-remove cannot corrupt marking state. */
static void pia_gc_process_deferred_locked(void) {
    for (size_t index = 0; index < pia_gc_deferred_count; index++) {
        void *memory = pia_gc_deferred_frees[index];
        PiaGcHeader *header = pia_gc_header_of(memory);
        if (header->index < pia_gc_count && pia_gc_blocks[header->index].base == memory)
            pia_gc_unregister_index(header->index);
    }
    pia_gc_deferred_count = 0;
}

void pia_gc_free(void *memory) {
    if (memory == NULL) return;
    pia_enter_critical();
    pthread_mutex_lock(&pia_gc_lock);
    PiaGcHeader *header = pia_gc_header_of(memory);
    if (header->index >= pia_gc_count || pia_gc_blocks[header->index].base != memory)
        pia_fail("pia_gc_free: invalid or double free");
    if (pia_gc_phase == 1) {
        /* Defer to the finish drain (see pia_gc_deferred_frees): the
           block stays allocated and scannable this cycle. */
        for (size_t index = 0; index < pia_gc_deferred_count; index++) {
            if (pia_gc_deferred_frees[index] == memory) {
                pthread_mutex_unlock(&pia_gc_lock);
                pia_exit_critical();
                return;
            }
        }
        if (pia_gc_deferred_count == pia_gc_deferred_capacity) {
            size_t next_capacity = pia_gc_next_capacity(pia_gc_deferred_capacity, 16);
            pia_gc_deferred_frees = (void **)pia_gc_grow_array(pia_gc_deferred_frees, next_capacity, sizeof(void *));
            pia_gc_deferred_capacity = next_capacity;
        }
        pia_gc_deferred_frees[pia_gc_deferred_count++] = memory;
        pthread_mutex_unlock(&pia_gc_lock);
        pia_exit_critical();
        return;
    }
    pia_gc_unregister_index(header->index);
    pthread_mutex_unlock(&pia_gc_lock);
    pia_exit_critical();
}

static int pia_gc_compare_blocks(const void *left, const void *right) {
    const PiaGcBlock *a = (const PiaGcBlock *)left;
    const PiaGcBlock *b = (const PiaGcBlock *)right;
    uintptr_t x = (uintptr_t)a->base;
    uintptr_t y = (uintptr_t)b->base;
    return x < y ? -1 : (x > y ? 1 : 0);
}

static PiaGcBlock *pia_gc_find_block(uintptr_t address) {
    size_t limit = pia_gc_phase == 1 ? pia_gc_sorted_count : pia_gc_count;
    size_t low = 0;
    size_t high = limit;
    while (low < high) {
        size_t middle = low + (high - low) / 2;
        uintptr_t base = (uintptr_t)pia_gc_blocks[middle].base;
        if (address < base)
            high = middle;
        else if (address >= base + pia_gc_blocks[middle].size)
            low = middle + 1;
        else
            return &pia_gc_blocks[middle];
    }
    /* Blocks allocated during marking form an unsorted tail past
       the sorted prefix; a bounded linear scan (skipped unless the
       address falls in the tail range) finds them. */
    if (pia_gc_phase == 1 && address >= pia_gc_tail_min && address < pia_gc_tail_max) {
        for (size_t index = limit; index < pia_gc_count; index++) {
            uintptr_t base = (uintptr_t)pia_gc_blocks[index].base;
            if (address >= base && address < base + pia_gc_blocks[index].size) return &pia_gc_blocks[index];
        }
    }
    return NULL;
}

void pia_gc_write_barrier(const void *start, size_t length) {
    if (start == NULL || length == 0) return;
    if (__atomic_load_n(&pia_gc_phase, __ATOMIC_ACQUIRE) != 1) return;
    pia_enter_critical();
    pthread_mutex_lock(&pia_gc_barrier_lock);
    if (pia_gc_barrier_count == pia_gc_barrier_capacity) {
        size_t next_capacity = pia_gc_next_capacity(pia_gc_barrier_capacity, 256);
        pia_gc_barriers = (PiaGcBarrier *)pia_gc_grow_array(pia_gc_barriers, next_capacity, sizeof(PiaGcBarrier));
        pia_gc_barrier_capacity = next_capacity;
    }
    pia_gc_barriers[pia_gc_barrier_count].start = start;
    pia_gc_barriers[pia_gc_barrier_count].length = length;
    pia_gc_barrier_count++;
    pthread_mutex_unlock(&pia_gc_barrier_lock);
    pia_exit_critical();
}

/* Caller holds pia_gc_lock (all marking call sites do). */
static void pia_gc_queue_push(size_t block_index) {
    if (pia_gc_queue_count == pia_gc_queue_capacity) {
        size_t next_capacity = pia_gc_next_capacity(pia_gc_queue_capacity, 1024);
        pia_gc_queue = (size_t *)pia_gc_grow_array(pia_gc_queue, next_capacity, sizeof(size_t));
        pia_gc_queue_capacity = next_capacity;
    }
    pia_gc_queue[pia_gc_queue_count++] = block_index;
}

static void PIA_TSAN_IGNORE pia_gc_mark_from_words(const char *start, size_t length) {
    size_t offset = 0;
    while (offset + sizeof(void *) <= length) {
        void *word = NULL;
        memcpy(&word, start + offset, sizeof(void *));
        offset += sizeof(void *);
        if (word == NULL) continue;
        PiaGcBlock *block = pia_gc_find_block((uintptr_t)word);
        if (block != NULL && !block->scanned) {
            block->marked = 1;
            block->dead = 0;
            pia_gc_queue_push((size_t)(block - pia_gc_blocks));
        } else if (block != NULL) {
            block->marked = 1;
            block->dead = 0;
        }
    }
}

static void pia_gc_seed_locked(void) {
    for (size_t index = 0; index < pia_gc_root_count; index++)
        pia_gc_mark_from_words((const char *)pia_gc_roots[index].slot, pia_gc_roots[index].size);
    for (PiaExnFrame *frame = pia_exn_top; frame != NULL; frame = frame->prev)
        pia_gc_mark_from_words((const char *)&frame->value, sizeof(frame->value));
    pia_gc_mark_from_words((const char *)&pia_exn_top, sizeof(pia_exn_top));
    {
        jmp_buf registers;
        (void)setjmp(registers);
        pia_gc_mark_from_words((const char *)&registers, sizeof(registers));
    }
    {
        volatile char marker = 0;
        char *current = (char *)&marker;
        char *bottom = (char *)pia_gc_stack_bottom;
        if (bottom != NULL) {
            char *low = current < bottom ? current : bottom;
            char *high = current < bottom ? bottom : current;
            uintptr_t aligned = (uintptr_t)low & ~(uintptr_t)(sizeof(void *) - 1);
            pia_gc_mark_from_words((const char *)aligned, (size_t)(high - (char *)aligned));
        }
        (void)marker;
    }
    for (int worker_index = 0; worker_index < pia_gc_snapshot_count; worker_index++) {
        PiaGcSnapshotEntry *entry = &pia_gc_snapshot[worker_index];
        PiaGcWorker *slot = entry->slot;
        /* Hold the park lock across the scan: the slot cannot be
           unregistered/reused (generation change, stack range
           handed to another thread) while its stack is read.
           Lock order is gc_lock -> park_lock everywhere. */
        pia_enter_critical();
        pthread_mutex_lock(&pia_gc_park_lock);
        if (slot->active && __atomic_load_n(&slot->generation, __ATOMIC_ACQUIRE) == entry->generation) {
            if (slot->stack_lo != NULL && slot->stack_size > 0)
                pia_gc_mark_from_words(slot->stack_lo, slot->stack_size);
            if (__atomic_load_n(&slot->captured, __ATOMIC_ACQUIRE))
                pia_gc_mark_from_words((const char *)&slot->registers, sizeof(jmp_buf));
        }
        pthread_mutex_unlock(&pia_gc_park_lock);
        pia_exit_critical();
    }
}

static void pia_gc_start_marking_locked(void) {
    qsort(pia_gc_blocks, pia_gc_count, sizeof(PiaGcBlock), pia_gc_compare_blocks);
    pia_gc_sorted_count = pia_gc_count;
    for (size_t index = 0; index < pia_gc_count; index++) {
        pia_gc_blocks[index].marked = 0;
        pia_gc_blocks[index].scanned = 0;
        pia_gc_header_of(pia_gc_blocks[index].base)->index = index;
    }
    pia_gc_queue_count = 0;
    pia_gc_tail_min = ~(uintptr_t)0;
    pia_gc_tail_max = 0;
    pia_gc_phase = 1;
    /* Snapshot-at-the-beginning without parking: workers flush
       their registers on SIGUSR2 and keep running; their stacks
       and captured registers are seeded while mutators run.
       Marking then proceeds incrementally and the finish needs
       no pause either (see pia_gc_finish_collect_locked), so a
       whole cycle runs without stopping any mutator. */
    int had_workers = __atomic_load_n(&pia_gc_workers_active, __ATOMIC_ACQUIRE) > 0;
    if (had_workers) pia_gc_capture_workers();
    pia_gc_seed_locked();
}

static void pia_gc_do_mark_work_locked(size_t budget) {
    size_t done = 0;
    while (pia_gc_queue_count > 0 && done < budget) {
        pia_gc_queue_count--;
        PiaGcBlock *block = &pia_gc_blocks[pia_gc_queue[pia_gc_queue_count]];
        if (block->scanned) continue;
        block->scanned = 1;
        done++;
        pia_gc_mark_from_words((const char *)block->base, block->size);
    }
}

/* Shade every word stored through a write barrier since the last
   chunk. Ranges whose block was freed meanwhile (e.g. superseded
   by a realloc) are skipped by the containment check. */
static void pia_gc_apply_barriers_locked(void) {
    PiaGcBarrier *pending = NULL;
    size_t pending_count = 0;
    pthread_mutex_lock(&pia_gc_barrier_lock);
    pending = pia_gc_barriers;
    pending_count = pia_gc_barrier_count;
    pia_gc_barriers = NULL;
    pia_gc_barrier_count = 0;
    pia_gc_barrier_capacity = 0;
    pthread_mutex_unlock(&pia_gc_barrier_lock);
    for (size_t index = 0; index < pending_count; index++) {
        if (pia_gc_find_block((uintptr_t)pending[index].start) != NULL)
            pia_gc_mark_from_words((const char *)pending[index].start, pending[index].length);
    }
    free(pending);
}

static void pia_gc_drain_queue_locked(void) {
    while (pia_gc_queue_count > 0) {
        pia_gc_queue_count--;
        PiaGcBlock *block = &pia_gc_blocks[pia_gc_queue[pia_gc_queue_count]];
        if (block->scanned) continue;
        block->scanned = 1;
        pia_gc_mark_from_words((const char *)block->base, block->size);
    }
}

static int pia_gc_barrier_pending(void) {
    pthread_mutex_lock(&pia_gc_barrier_lock);
    int pending = pia_gc_barrier_count > 0;
    pthread_mutex_unlock(&pia_gc_barrier_lock);
    return pending;
}

static void pia_gc_finish_collect_locked(void) {
    /* Concurrent finish: workers keep running. Drain barriers and
       the marking queue to quiescence, sort the registry (indices
       in the queue are pre-sort, so drain first), then shade any
       stores raced during the sort.
       Sweeping is deferred by one cycle through the dead flag:
       an unmarked block is quarantined (dead=1), and only a block
       that stayed dead through a whole further cycle - unreachable
       from the snapshot rootset at that cycle's start and never
       stored-to meanwhile (barriers would have resurrected it) -
       is freed here, while mutators run. A pointer raced into a
       quarantined block merely resurrects it next cycle. */
    for (;;) {
        pia_gc_apply_barriers_locked();
        pia_gc_drain_queue_locked();
        if (!pia_gc_barrier_pending()) break;
    }
    qsort(pia_gc_blocks, pia_gc_count, sizeof(PiaGcBlock), pia_gc_compare_blocks);
    pia_gc_sorted_count = pia_gc_count;
    for (size_t index = 0; index < pia_gc_count; index++) pia_gc_header_of(pia_gc_blocks[index].base)->index = index;
    pia_gc_queue_count = 0;
    for (size_t index = 0; index < pia_gc_count; index++)
        if (pia_gc_blocks[index].marked && !pia_gc_blocks[index].scanned) pia_gc_queue_push(index);
    /* Drain barriers to quiescence (a single pass raced stores
       arriving during the drain itself), then release frees that
       were deferred during marking, and only then sweep. */
    for (;;) {
        pia_gc_apply_barriers_locked();
        pia_gc_drain_queue_locked();
        if (!pia_gc_barrier_pending()) break;
    }
    pia_gc_process_deferred_locked();
    for (size_t index = 0; index < pia_gc_count;) {
        PiaGcBlock *block = &pia_gc_blocks[index];
        if (block->marked) {
            block->marked = 0;
            block->scanned = 0;
            block->dead = 0;
            index++;
        } else if (block->dead) {
            pia_gc_unregister_index(index);
        } else {
            block->dead = 1;
            block->scanned = 0;
            index++;
        }
    }
    pia_gc_queue_count = 0;
    pia_gc_phase = 0;
    __atomic_store_n(&pia_gc_since_collect, 0, __ATOMIC_RELAXED);
}

/* Concurrent collection: a brief stop-the-world snapshot at
   marking start seeds roots/stacks/registers; heap marking then
   proceeds in bounded chunks at allocation/loop/function
   safepoints while mutators run (stores are write-barriered);
   the finish drains and quarantines/frees under the GC lock
   with no worker parking. New blocks allocated during marking
   start marked-but-unscanned. */
static void pia_gc_collect(void) {
    if (!pthread_equal(pthread_self(), pia_gc_main_thread)) return;
    pia_enter_critical();
    pthread_mutex_lock(&pia_gc_lock);
    if (pia_gc_collecting || pia_gc_count == 0) {
        pthread_mutex_unlock(&pia_gc_lock);
        pia_exit_critical();
        return;
    }
    pia_gc_collecting = 1;
    if (pia_gc_phase == 0) pia_gc_start_marking_locked();
    pia_gc_apply_barriers_locked();
    pia_gc_do_mark_work_locked(256);
    if (pia_gc_queue_count == 0) { pia_gc_finish_collect_locked(); }
    pia_gc_collecting = 0;
    pthread_mutex_unlock(&pia_gc_lock);
    pia_exit_critical();
}

void pia_gc_mark_work_chunk(void) {
    if (__atomic_load_n(&pia_gc_phase, __ATOMIC_ACQUIRE) == 0) return;
    pia_enter_critical();
    pthread_mutex_lock(&pia_gc_lock);
    if (pia_gc_phase == 1 && !pia_gc_collecting) {
        pia_gc_apply_barriers_locked();
        pia_gc_do_mark_work_locked(256);
    }
    pthread_mutex_unlock(&pia_gc_lock);
    pia_exit_critical();
}

static void pia_gc_free_all_at_exit(void) {
    pia_gc_restore_signals();
    /* Give detached task threads a bounded chance to unwind before
       freeing the registry they still read (cancelled tasks stop
       at their next safepoint; a thread stuck in foreign code is
       abandoned after the bound, as process exit would anyway). */
    if (!pia_tasks_wait_all_done(10000)) {
        /* Tasks are still running (stuck in foreign code): exiting
           without freeing avoids racing their GC accesses; the
           OS reclaims everything at process termination. */
        fflush(stdout);
        _exit(0);
    }
    pia_enter_critical();
    /* trylock, not lock: pia_fail (exit) can arrive while this very
       thread holds pia_gc_lock in a growth path; re-locking a
       non-recursive mutex there would deadlock instead of exiting. */
    if (pthread_mutex_trylock(&pia_gc_lock) != 0) {
        fflush(stdout);
        _exit(0);
    }
    if (pia_gc_collecting) {
        pthread_mutex_unlock(&pia_gc_lock);
        pia_exit_critical();
        return;
    }
    pia_gc_collecting = 1;
    while (pia_gc_count > 0) pia_gc_unregister_index(pia_gc_count - 1);
    free(pia_gc_blocks);
    pia_gc_blocks = NULL;
    pia_gc_capacity = 0;
    free(pia_gc_barriers);
    pia_gc_barriers = NULL;
    pia_gc_barrier_count = 0;
    pia_gc_barrier_capacity = 0;
    free(pia_gc_queue);
    pia_gc_queue = NULL;
    pia_gc_queue_count = 0;
    pia_gc_queue_capacity = 0;
    free(pia_gc_deferred_frees);
    pia_gc_deferred_frees = NULL;
    pia_gc_deferred_count = 0;
    pia_gc_deferred_capacity = 0;
    free(pia_gc_roots);
    pia_gc_roots = NULL;
    pia_gc_root_count = 0;
    pia_gc_root_capacity = 0;
    /* Worker registry (plain malloc, see pia_gc_worker_slot):
       release every slot so the exit path stays leak-free. */
    for (size_t index = 0; index < pia_gc_worker_count; index++) free(pia_gc_workers[index]);
    free(pia_gc_workers);
    pia_gc_workers = NULL;
    pia_gc_worker_count = 0;
    pia_gc_worker_capacity = 0;
    free(pia_gc_snapshot);
    pia_gc_snapshot = NULL;
    pia_gc_snapshot_capacity = 0;
    pia_gc_snapshot_count = 0;
    pia_gc_collecting = 0;
    pthread_mutex_unlock(&pia_gc_lock);
    pia_exit_critical();
}

void *pia_xmalloc(size_t size) {
    pia_gc_ensure_init();
    pia_gc_safepoint();
    size_t requested = size == 0 ? 1 : size;
    size_t total = pia_checked_size_add(sizeof(PiaGcHeader), requested);
    pia_enter_critical();
    PiaGcHeader *header = (PiaGcHeader *)malloc(total);
    pia_exit_critical();
    if (header == NULL) pia_fail("out of memory");
    header->size = requested;
    header->index = 0;
    void *memory = (void *)(header + 1);
    pia_gc_register_locked(memory, requested);
    if (!__atomic_load_n(&pia_gc_collecting, __ATOMIC_ACQUIRE) && pthread_equal(pthread_self(), pia_gc_main_thread) &&
        __atomic_load_n(&pia_gc_since_collect, __ATOMIC_ACQUIRE) > PIA_GC_COLLECT_BYTES) {
        pia_gc_collect();
        /* Collection sorts and may have moved registry entries, but the
           block just allocated is reachable from this frame's stack slot
           and from its own header; nothing frees it while in flight. */
    }
    return memory;
}

void *pia_xrealloc(void *pointer, size_t size) {
    pia_gc_ensure_init();
    pia_gc_safepoint();
    if (pointer == NULL) return pia_xmalloc(size);
    size_t requested = size == 0 ? 1 : size;
    /* Validate the pointer and read its size under the GC lock.
       Ownership contract: the caller owns the block exclusively
       for the duration of the realloc (no concurrent free/use);
       the new block is registered before the copy and the old one
       is released through pia_gc_free afterwards. */
    pia_enter_critical();
    pthread_mutex_lock(&pia_gc_lock);
    PiaGcHeader *old_header = pia_gc_header_of(pointer);
    if (old_header->index >= pia_gc_count || pia_gc_blocks[old_header->index].base != pointer)
        pia_fail("pia_xrealloc: invalid pointer");
    size_t old_size = old_header->size;
    pthread_mutex_unlock(&pia_gc_lock);
    pia_exit_critical();
    size_t total = pia_checked_size_add(sizeof(PiaGcHeader), requested);
    pia_enter_critical();
    PiaGcHeader *header = (PiaGcHeader *)malloc(total);
    pia_exit_critical();
    if (header == NULL) pia_fail("out of memory");
    header->size = requested;
    header->index = 0;
    void *memory = (void *)(header + 1);
    pia_gc_register_locked(memory, requested);
    memcpy(memory, pointer, old_size < requested ? old_size : requested);
    pia_gc_free(pointer);
    return memory;
}

char *pia_copy_len(const char *data, size_t len) {
    char *copy = (char *)pia_xmalloc(pia_checked_size_add(len, 1));
    if (len != 0) memcpy(copy, data, len);
    copy[len] = '\0';
    return copy;
}

char *pia_copy(const char *data) { return pia_copy_len(data, strlen(data)); }

PValue pia_make(PiaTag tag) {
    PValue value;
    memset(&value, 0, sizeof(value));
    value.tag = tag;
    return value;
}
