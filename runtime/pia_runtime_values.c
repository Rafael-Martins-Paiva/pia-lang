#define _POSIX_C_SOURCE 200809L
#include "pia_runtime.h"
#include "pia_runtime_internal.h"
#include <errno.h>
#include <limits.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <pthread.h>
#include <time.h>
#include <signal.h>
#include <unistd.h>
#include <sys/socket.h>
#include <sys/un.h>
#include <poll.h>
#include <string.h>

PValue pia_function(PFn fn) { PValue result = pia_make(P_FUNCTION); result.function_value = fn; result.function_env = NULL; return result; }

PValue pia_closure(PFn fn, PValue **captures, size_t count) {
    PValue result = pia_make(P_FUNCTION);
    result.function_value = fn;
    result.function_env = NULL;
    if (count != 0) {
        PValue **saved = (PValue **)pia_xmalloc(pia_checked_size_mul(sizeof(PValue *), count));
        memcpy(saved, captures, pia_checked_size_mul(sizeof(PValue *), count));
        pia_gc_write_barrier(saved, pia_checked_size_mul(sizeof(PValue *), count));
        result.function_env = saved;
    }
    return result;
}

PValue pia_indirect_call(PValue fn, PValue *args) {
    if (fn.tag != P_FUNCTION || fn.function_value == NULL) pia_fail("call on non-function value");
    return fn.function_value(args, fn.function_env);
}

/* Structured spawn (ADR 0004 + parallel addendum): tasks are
   queued by pia_spawn/pia_spawn_value start immediately on worker
   threads by default; PIA_COOPERATIVE=1 forces the original
   cooperative mode (run inline on block_on/await/scope exit).
   Awaiting joins the task's thread; in cooperative mode awaiting
   runs pending tasks FIFO through the target id. The task table
   is a GC-rooted segmented directory shared across threads (see
   pia_task_at below); enqueue and channel operations are
   serialized by mutexes, and the GC
   snapshots roots at marking start via signal register
   capture, then marks incrementally at safepoints and finishes
   without parking workers (sweep deferred one cycle via
   quarantine). */
typedef struct {
    PValue thunk;
    PValue result;
    PValue failure;
    pthread_t thread;
    pthread_t worker_thread;
    int started;
    int joined;
    int done;
    int cancelled;
    int preempt_requested;
    int failed;
} PiaTask;


/* Task table: a fixed directory of independently allocated
   segments (64 tasks each). Segments are allocated on demand,
   never move and are never freed, so task addresses are stable
   for unlocked readers (preemption handler, cooperative scans)
   while the table grows dynamically to PIA_MAX_TASKS entries
   (4096 segments) instead of dying at a small fixed cap. A
   segment pointer is published (atomic store) before the task
   count is incremented past it, so readers that bound-check
   against the count always see a live segment. */
#define PIA_TASK_SEGMENT_SIZE 64
#define PIA_TASK_MAX_SEGMENTS 4096
#define PIA_MAX_TASKS (PIA_TASK_SEGMENT_SIZE * PIA_TASK_MAX_SEGMENTS)
#define PIA_MAX_SCOPES 64

static PiaTask *pia_task_segments[PIA_TASK_MAX_SEGMENTS];

static PiaTask *pia_task_at(size_t id) {
    PiaTask *segment = __atomic_load_n(
        &pia_task_segments[id / PIA_TASK_SEGMENT_SIZE], __ATOMIC_ACQUIRE);
    return &segment[id % PIA_TASK_SEGMENT_SIZE];
}
static size_t pia_task_count = 0;

static size_t pia_task_count_load(void) {
    return __atomic_load_n(&pia_task_count, __ATOMIC_ACQUIRE);
}
static int pia_tasks_rooted = 0;
static pthread_mutex_t pia_task_lock = PTHREAD_MUTEX_INITIALIZER;
static int pia_cooperative_mode = -1;
static PIA_THREAD_LOCAL size_t pia_current_task = (size_t)-1;
int pia_is_cancelled_exception(PValue value) {
    return value.tag == P_EXCEPTION && value.name != NULL && strcmp(value.name, "__pia_cancelled") == 0;
}

static PIA_THREAD_LOCAL int pia_raising_cancel = 0;

static void pia_raise_cancel(void) {
    if (pia_raising_cancel) return;
    pia_raising_cancel = 1;
    if (pia_current_task != (size_t)-1) {
        __atomic_store_n(&pia_task_at(pia_current_task)->cancelled, 1, __ATOMIC_RELEASE);
        __atomic_store_n(&pia_task_at(pia_current_task)->preempt_requested, 0, __ATOMIC_RELEASE);
    }
    PValue ex = pia_exception_new("__pia_cancelled", 0, NULL);
    /* Flag stays set for the whole propagation (finally blocks
       run under it and must not re-raise); pia_call_catching
       clears it when the task settles. Allocation above hits
       safepoints, whose nested check is suppressed by the flag. */
    pia_raise(ex);
    pia_raising_cancel = 0;
}

/* Capturable runtime failures (bounds, div0, overflow, shift,
   missing map key, invalid int): raised as a marker exception
   carrying the message, so user `try` handlers can catch them;
   uncaught at top level they render and fail the process like
   any uncaught raise. */
PValue pia_runtime_error(const char *message) {
    PValue items[1];
    items[0] = pia_str(message);
    pia_raise(pia_exception_new("__pia_runtime_error", 1, items));
    return pia_unit();
}
static PIA_THREAD_LOCAL size_t pia_scope_marks[PIA_MAX_SCOPES];
static PIA_THREAD_LOCAL int pia_scope_depth = 0;

/* Select wakeup: senders/completions broadcast on this condvar
   (generation counter bumped under the mutex so a signal racing
   the waiter's check-then-wait sequence cannot be lost). The
   generated select loop rechecks its cases after every wake;
   a generous timed wait remains as a safety net for any path
   that forgot to signal. */
static pthread_mutex_t pia_wakeup_lock = PTHREAD_MUTEX_INITIALIZER;
static pthread_cond_t pia_wakeup_cond = PTHREAD_COND_INITIALIZER;
static unsigned long long pia_wakeup_generation = 0;

static void pia_wakeup_signal(void) {
    pthread_mutex_lock(&pia_wakeup_lock);
    pia_wakeup_generation++;
    pthread_cond_broadcast(&pia_wakeup_cond);
    pthread_mutex_unlock(&pia_wakeup_lock);
}

static int pia_cooperative(void) {
    int mode = __atomic_load_n(&pia_cooperative_mode, __ATOMIC_ACQUIRE);
    if (mode < 0) {
        const char *env = getenv("PIA_COOPERATIVE");
        mode = (env != NULL && env[0] == '1') ? 1 : 0;
        __atomic_store_n(&pia_cooperative_mode, mode, __ATOMIC_RELEASE);
    }
    return mode;
}

/* Preemptive cancellation (ADR 0004 addendum 7): pia_cancel also
   delivers SIGURG to the target worker thread. The handler itself
   only records the request (async-signal-safe atomic store); the
   raise happens at the next safepoint, EINTR wakeup, or explicit
   poll (pia_spin_forever), including code that never reaches a
   safepoint on its own. Raising is refused inside critical sections
   (runtime mutexes, malloc, GC/park locks) tracked by the TLS
   depth below; there the next safepoint remains the backstop. */
static PIA_THREAD_LOCAL int pia_critical_depth = 0;

void pia_enter_critical(void) { pia_critical_depth++; }

void pia_exit_critical(void) {
    if (pia_critical_depth > 0) pia_critical_depth--;
}

static void pia_preempt_handler(int signal_number) {
    (void)signal_number;
    /* Async-signal-safe: only records the request (atomic store).
       Raising/longjmp happens at the next safepoint, EINTR wakeup,
       or explicit poll (pia_spin_forever). The handler is installed
       without SA_RESTART so blocking syscalls return EINTR and
       their loops can re-check cancellation. */
    if (pia_current_task != (size_t)-1
        && __atomic_load_n(&pia_task_at(pia_current_task)->cancelled,
                           __ATOMIC_ACQUIRE))
        __atomic_store_n(&pia_task_at(pia_current_task)->preempt_requested,
                         1, __ATOMIC_RELEASE);
}

static pthread_once_t pia_preempt_once = PTHREAD_ONCE_INIT;
static struct sigaction pia_preempt_prev;
static int pia_preempt_prev_valid = 0;

static void pia_install_preempt_handler(void) {
    struct sigaction action;
    memset(&action, 0, sizeof(action));
    action.sa_handler = pia_preempt_handler;
    sigemptyset(&action.sa_mask);
    action.sa_flags = 0; /* no SA_RESTART: interrupt blocking calls */
    /* Save the host program's previous disposition so process
       exit can restore it (no permanent signal hijack). */
    if (sigaction(SIGURG, &action, &pia_preempt_prev) == 0)
        pia_preempt_prev_valid = 1;
}

void pia_preempt_restore_handler(void) {
    if (pia_preempt_prev_valid)
        (void)sigaction(SIGURG, &pia_preempt_prev, NULL);
}

static void pia_request_preempt(size_t id) {
    PiaTask *task = pia_task_at(id);
    pthread_once(&pia_preempt_once, pia_install_preempt_handler);
    /* worker_thread is written by the executing worker without
       other synchronization; read it under the task lock. */
    pthread_mutex_lock(&pia_task_lock);
    pthread_t worker = task->worker_thread;
    int started = task->started;
    int joined = task->joined;
    pthread_mutex_unlock(&pia_task_lock);
    if (started && !joined
        && !__atomic_load_n(&task->done, __ATOMIC_ACQUIRE)
        && worker)
        (void)pthread_kill(worker, SIGURG);
}

void pia_task_check_cancel(void) {
    if (pia_current_task == (size_t)-1) return;
    if (__atomic_load_n(&pia_task_at(pia_current_task)->cancelled, __ATOMIC_ACQUIRE))
        pia_raise_cancel();
}

/* Call a task thunk with a catch-all exception frame installed:
   a Pia `raise` that escapes the thunk fails the task (recorded in
   the task slot) instead of reaching pia_raise's no-handler path,
   which aborts the whole process. Capturable runtime failures
   (pia_runtime_error: bounds, div0, overflow, ...) also land
   here when uncaught; hard pia_fail paths (OOM, internal
   invariant violations, panics) keep process-fatal behaviour. */
static int pia_call_catching(PValue thunk, PValue *result, PValue *failure) {
    PiaExnFrame frame;
    frame.prev = pia_exn_top;
    pia_exn_top = &frame;
    if (setjmp(frame.env) == 0) {
        /* Checked here, with the frame installed: raising before
           the frame exists would reach pia_raise's no-handler
           path (render + allocate + safepoint + re-raise). */
        pia_task_check_cancel();
        *result = pia_indirect_call(thunk, NULL);
        pia_exn_top = frame.prev;
        pia_raising_cancel = 0;
        return 0;
    }
    pia_exn_top = frame.prev;
    *failure = frame.value;
    pia_raising_cancel = 0;
    return 1;
}

static const char *pia_task_failure_detail(PiaTask *task) {
    if (task->failure.tag == P_EXCEPTION && task->failure.name != NULL) {
        if (strcmp(task->failure.name, "__pia_runtime_error") == 0
            && task->failure.item_count >= 1
            && task->failure.items[0].tag == P_STR)
            return task->failure.items[0].data;
        return task->failure.name;
    }
    return "exception";
}

static void pia_taskfail_now(PiaTask *task) {
    pia_fail2("task failed", pia_task_failure_detail(task));
}

/* Shared by the worker-thread and cooperative-inline paths: run
   the thunk and record result/failure in the slot. Completion
   (done flag + wakeup) is published separately by the caller via
   pia_task_mark_done, only after the result fields are stored. */
static void pia_task_execute(PiaTask *task) {
    PValue result = pia_unit();
    PValue failure;
    if (pia_call_catching(task->thunk, &result, &failure)) {
        if (pia_is_cancelled_exception(failure)) {
            __atomic_store_n(&task->cancelled, 1, __ATOMIC_RELEASE);
            task->result = pia_unit();
        } else {
            __atomic_store_n(&task->failed, 1, __ATOMIC_RELEASE);
            task->failure = failure;
            task->result = pia_unit();
        }
    } else {
        task->result = result;
    }
}

static void pia_task_mark_done(PiaTask *task) {
    __atomic_store_n(&task->done, 1, __ATOMIC_RELEASE);
    pia_wakeup_signal();
}

static void pia_run_task_body(size_t id) {
    pia_current_task = id;
    pthread_mutex_lock(&pia_task_lock);
    pia_task_at(id)->worker_thread = pthread_self();
    pthread_mutex_unlock(&pia_task_lock);
    PiaTask *task = pia_task_at(id);
    pia_task_execute(task);
    pia_task_mark_done(task);
}

/* Thread pools: a fixed set of long-lived workers draining a
   task-id queue. The default pool (slot 0, created lazily on
   first parallel spawn) backs spawn/spawn_value; `thread_pool`
   handles expose additional pools to Pia programs. Workers
   register with the GC once for their lifetime. */
typedef struct PiaPool {
    pthread_t *workers;
    int worker_count;
    int slot;
    int *queue;
    size_t qhead;
    size_t qcount;
    size_t qcapacity;
    pthread_mutex_t lock;
    pthread_cond_t has_item;
    int shutdown;
} PiaPool;

#define PIA_POOL_MAX 64
#define PIA_POOL_ARG_MAX 256

static PiaPool *pia_pools[PIA_POOL_MAX];
static pthread_mutex_t pia_pool_table_lock = PTHREAD_MUTEX_INITIALIZER;
static PIA_THREAD_LOCAL int pia_current_pool = -1;

static void *pia_pool_worker(void *argument) {
    PiaPool *pool = (PiaPool *)argument;
    pia_current_pool = pool->slot;
    pia_gc_register_worker();
    for (;;) {
        size_t id = 0;
        pthread_mutex_lock(&pool->lock);
        while (pool->qcount == 0 && !pool->shutdown) {
            pthread_cond_wait(&pool->has_item, &pool->lock);
        }
        if (pool->qcount == 0 && pool->shutdown) {
            pthread_mutex_unlock(&pool->lock);
            break;
        }
        id = (size_t)pool->queue[pool->qhead];
        pool->qhead = (pool->qhead + 1) % pool->qcapacity;
        pool->qcount--;
        pthread_mutex_unlock(&pool->lock);
        pia_run_task_body(id);
    }
    pia_gc_unregister_worker();
    __atomic_sub_fetch(&pia_gc_workers_active, 1, __ATOMIC_ACQ_REL);
    return NULL;
}

/* Caller holds pia_pool_table_lock. */
static PiaPool *pia_pool_create_locked(int worker_count) {
    int slot = -1;
    PiaPool *pool = NULL;
    for (int index = 0; index < PIA_POOL_MAX; index++) {
        if (pia_pools[index] == NULL) {
            slot = index;
            break;
        }
    }
    if (slot < 0) return NULL;
    pool = (PiaPool *)pia_xmalloc(sizeof(PiaPool));
    memset(pool, 0, sizeof(PiaPool));
    pool->slot = slot;
    pool->worker_count = worker_count;
    pool->workers = (pthread_t *)pia_xmalloc(
        pia_checked_size_mul(sizeof(pthread_t), (size_t)worker_count));
    pthread_mutex_init(&pool->lock, NULL);
    pthread_cond_init(&pool->has_item, NULL);
    pia_pools[slot] = pool;
    for (int index = 0; index < worker_count; index++) {
        if (pthread_create(&pool->workers[index], NULL, pia_pool_worker,
                           pool)
            != 0) {
            /* Roll back: stop already-started workers via shutdown. */
            pthread_mutex_lock(&pool->lock);
            pool->shutdown = 1;
            pthread_cond_broadcast(&pool->has_item);
            pthread_mutex_unlock(&pool->lock);
            for (int started = 0; started < index; started++)
                pthread_join(pool->workers[started], NULL);
            pia_pools[slot] = NULL;
            return NULL;
        }
        /* Count only workers actually started; each subtracts one
           on exit, so a rolled-back pool leaves the counter balanced. */
        __atomic_add_fetch(&pia_gc_workers_active, 1, __ATOMIC_ACQ_REL);
    }
    return pool;
}

static int pia_default_pool_size(void) {
    const char *env = getenv("PIA_POOL_SIZE");
    long count = 0;
    if (env != NULL && env[0] != '\0') {
        char *end = NULL;
        count = strtol(env, &end, 10);
        if (end != env && *end == '\0' && count >= 1 && count <= PIA_POOL_ARG_MAX)
            return (int)count;
    }
    count = sysconf(_SC_NPROCESSORS_ONLN);
    if (count < 1) count = 4;
    if (count > 8) count = 8;
    return (int)count;
}

static PiaPool *pia_default_pool(void) {
    PiaPool *pool = NULL;
    pthread_mutex_lock(&pia_pool_table_lock);
    pool = pia_pools[0];
    if (pool == NULL) pool = pia_pool_create_locked(pia_default_pool_size());
    pthread_mutex_unlock(&pia_pool_table_lock);
    return pool;
}

static void pia_pool_enqueue(PiaPool *pool, size_t id) {
    pthread_mutex_lock(&pool->lock);
    if (pool->shutdown) {
        pthread_mutex_unlock(&pool->lock);
        pia_fail("thread pool is shut down");
    }
    if (pool->qcount == pool->qcapacity) {
        size_t next_capacity = pool->qcapacity == 0
            ? 16 : pia_checked_size_add(pool->qcapacity, pool->qcapacity);
        int *grown = (int *)pia_xmalloc(
            pia_checked_size_mul(sizeof(int), next_capacity));
        for (size_t index = 0; index < pool->qcount; index++)
            grown[index] = pool->queue[(pool->qhead + index)
                                       % pool->qcapacity];
        if (pool->queue != NULL) pia_gc_free(pool->queue);
        pool->queue = grown;
        pool->qcapacity = next_capacity;
        pool->qhead = 0;
    }
    pool->queue[(pool->qhead + pool->qcount) % pool->qcapacity] = (int)id;
    pool->qcount++;
    pthread_cond_signal(&pool->has_item);
    pthread_mutex_unlock(&pool->lock);
}

static PiaPool *pia_pool_of_handle(PValue handle_value,
                                   const char *operation) {
    long long handle = 0;
    PiaPool *pool = NULL;
    if (handle_value.tag != P_INT) pia_fail2(operation, "requires a thread pool");
    handle = handle_value.int_value;
    if (handle < 1 || handle > PIA_POOL_MAX) return NULL;
    pthread_mutex_lock(&pia_pool_table_lock);
    pool = pia_pools[handle - 1];
    pthread_mutex_unlock(&pia_pool_table_lock);
    return pool;
}

PValue pia_thread_pool_new(PValue size_value) {
    PiaPool *pool = NULL;
    if (size_value.tag != P_INT || size_value.int_value < 1
        || size_value.int_value > PIA_POOL_ARG_MAX) {
        pia_fail("thread_pool size must be an int between 1 and 256");
    }
    pthread_mutex_lock(&pia_pool_table_lock);
    /* Slot 0 is the default pool; user pools take the rest. */
    if (pia_pools[0] == NULL) {
        if (pia_pool_create_locked(pia_default_pool_size()) == NULL) {
            pthread_mutex_unlock(&pia_pool_table_lock);
            pia_fail("too many thread pools");
        }
    }
    pool = pia_pool_create_locked((int)size_value.int_value);
    pthread_mutex_unlock(&pia_pool_table_lock);
    if (pool == NULL) pia_fail("too many thread pools");
    return pia_int((long long)pool->slot + 1);
}

PValue pia_pool_shutdown(PValue handle_value) {
    PiaPool *pool = pia_pool_of_handle(handle_value, "pool_shutdown");
    int already = 0;
    if (pool == NULL) pia_fail("unknown thread pool");
    pthread_mutex_lock(&pool->lock);
    already = pool->shutdown;
    pool->shutdown = 1;
    pthread_cond_broadcast(&pool->has_item);
    pthread_mutex_unlock(&pool->lock);
    if (!already && pia_current_pool != pool->slot) {
        for (int index = 0; index < pool->worker_count; index++)
            pthread_join(pool->workers[index], NULL);
    }
    /* Release the slot so a shut-down pool does not exhaust the
       fixed pool table and stale handles stop resolving. */
    pthread_mutex_lock(&pia_pool_table_lock);
    if (pia_pools[pool->slot] == pool) pia_pools[pool->slot] = NULL;
    pthread_mutex_unlock(&pia_pool_table_lock);
    return pia_unit();
}

static void pia_run_task_inline(size_t index) {
    PiaTask *task = pia_task_at(index);
    if (__atomic_load_n(&task->cancelled, __ATOMIC_ACQUIRE)) {
        task->result = pia_unit();
        pia_task_mark_done(task);
        return;
    }
    size_t saved_current = pia_current_task;
    pia_current_task = index;
    pia_task_execute(task);
    pia_current_task = saved_current;
    pia_task_mark_done(task);
}

/* Spawned tasks run on pool workers (joined at pool shutdown;
   results live in the task table): waiting is observing the
   atomic done flag, woken promptly by the completion broadcast.
   `joined` means "completion observed by a waiter" and only gates
   preemption targeting in cancel. A worker signalled by mistake
   (tid reused after completion) only runs the SIGURG handler's
   benign flag check. */
static void pia_join_task(size_t index) {
    PiaTask *task = pia_task_at(index);
    if (__atomic_load_n(&task->started, __ATOMIC_ACQUIRE)
        && !__atomic_load_n(&task->joined, __ATOMIC_ACQUIRE)) {
        if (pia_current_task == index) pia_fail("task cannot await itself");
        pia_enter_critical();
        pthread_mutex_lock(&pia_wakeup_lock);
        while (!__atomic_load_n(&task->done, __ATOMIC_ACQUIRE)) {
            /* Work helping: a pool worker waiting on a queued task
               runs queued tasks itself instead of idling, so
               recursive spawn+await chains cannot starve a bounded
               pool. The helped task's body saves/restores the
               current-task TLS around the nested run. */
            int helped = 0;
            if (pia_current_pool >= 0) {
                PiaPool *pool = NULL;
                size_t next_id = 0;
                int have_next = 0;
                pthread_mutex_lock(&pia_pool_table_lock);
                pool = pia_pools[pia_current_pool];
                pthread_mutex_unlock(&pia_pool_table_lock);
                if (pool != NULL) {
                    pthread_mutex_lock(&pool->lock);
                    if (pool->qcount > 0) {
                        next_id = (size_t)pool->queue[pool->qhead];
                        pool->qhead =
                            (pool->qhead + 1) % pool->qcapacity;
                        pool->qcount--;
                        have_next = 1;
                    }
                    pthread_mutex_unlock(&pool->lock);
                }
                if (have_next) {
                    size_t saved_current = pia_current_task;
                    pthread_mutex_unlock(&pia_wakeup_lock);
                    pia_run_task_body(next_id);
                    pia_current_task = saved_current;
                    pthread_mutex_lock(&pia_wakeup_lock);
                    helped = 1;
                }
            }
            if (!helped) {
                struct timespec deadline;
                clock_gettime(CLOCK_REALTIME, &deadline);
                deadline.tv_nsec += 10000000L;
                if (deadline.tv_nsec >= 1000000000L) {
                    deadline.tv_nsec -= 1000000000L;
                    deadline.tv_sec += 1;
                }
                (void)pthread_cond_timedwait(&pia_wakeup_cond,
                                             &pia_wakeup_lock, &deadline);
            }
        }
        pthread_mutex_unlock(&pia_wakeup_lock);
        pia_exit_critical();
        __atomic_store_n(&task->joined, 1, __ATOMIC_RELEASE);
    }
}

static void pia_run_or_join(size_t index) {
    if (__atomic_load_n(&pia_task_at(index)->started, __ATOMIC_ACQUIRE)) {
        pia_join_task(index);
    } else if (!__atomic_load_n(&pia_task_at(index)->done, __ATOMIC_ACQUIRE)) {
        pia_run_task_inline(index);
    }
}

static void pia_run_through(size_t target) {
    for (size_t index = 0; index <= target && index < pia_task_count_load(); index++) {
        pia_run_or_join(index);
    }
}

static PValue pia_enqueue_to(PiaPool *pool, PValue thunk) {
    if (thunk.tag != P_FUNCTION || thunk.function_value == NULL) pia_fail("spawn requires a function");
    pia_enter_critical();
    pthread_mutex_lock(&pia_task_lock);
    if (!pia_tasks_rooted) {
        pia_gc_register_root(pia_task_segments, sizeof(pia_task_segments));
        pia_tasks_rooted = 1;
    }
    if (pia_task_count_load() >= PIA_MAX_TASKS) pia_fail("task capacity exceeded");
    size_t id = pia_task_count_load();
    size_t segment_index = id / PIA_TASK_SEGMENT_SIZE;
    if (pia_task_segments[segment_index] == NULL) {
        PiaTask *segment = (PiaTask *)pia_xmalloc(
            pia_checked_size_mul(sizeof(PiaTask), PIA_TASK_SEGMENT_SIZE));
        memset(segment, 0, pia_checked_size_mul(sizeof(PiaTask), PIA_TASK_SEGMENT_SIZE));
        __atomic_store_n(&pia_task_segments[segment_index], segment, __ATOMIC_RELEASE);
    }
    PiaTask *task = pia_task_at(id);
    task->thunk = thunk;
    task->result = pia_unit();
    task->failure = pia_unit();
    task->started = 0;
    task->joined = 0;
    task->done = 0;
    task->cancelled = 0;
    task->preempt_requested = 0;
    task->failed = 0;
    /* Publish the id only after the slot is fully initialized and
       its segment is reachable from the GC-rooted directory. */
    __atomic_store_n(&pia_task_count, id + 1, __ATOMIC_RELEASE);
    if (!pia_cooperative()) {
        PiaPool *target = pool != NULL ? pool : pia_default_pool();
        if (target == NULL) pia_fail("thread pool unavailable");
        __atomic_store_n(&task->started, 1, __ATOMIC_RELEASE);
        pia_pool_enqueue(target, id);
    }
    pthread_mutex_unlock(&pia_task_lock);
    pia_exit_critical();
    return pia_int((long long)id);
}

static PValue pia_enqueue(PValue thunk) {
    return pia_enqueue_to(NULL, thunk);
}

PValue pia_spawn(PValue thunk) {
    return pia_enqueue(thunk);
}

PValue pia_pool_submit(PValue handle_value, PValue thunk) {
    PiaPool *pool = pia_pool_of_handle(handle_value, "pool_submit");
    if (pool == NULL) pia_fail("unknown thread pool");
    return pia_enqueue_to(pool, thunk);
}

PValue pia_spawn_value(PValue thunk) {
    return pia_spawn(thunk);
}

static size_t pia_task_id_checked(PValue task_id, const char *operation) {
    if (task_id.tag != P_INT) pia_fail2(operation, "requires an int task id");
    if (task_id.int_value < 0 || (unsigned long long)task_id.int_value >= (unsigned long long)pia_task_count_load())
        pia_fail("unknown task id");
    return (size_t)task_id.int_value;
}

PValue pia_block_on(PValue task_id) {
    /* Idempotent like await: joining an already-completed task
       (e.g. drained inline by a cooperative recv_blocking) is a
       no-op success, so programs behave the same in both modes. */
    size_t target = pia_task_id_checked(task_id, "block_on");
    PiaTask *task = pia_task_at(target);
    if (task->started) {
        pia_join_task(target);
    } else if (!task->done) {
        pia_run_through(target);
    }
    if (__atomic_load_n(&task->failed, __ATOMIC_ACQUIRE)) pia_taskfail_now(task);
    return pia_unit();
}

PValue pia_await(PValue future_id) {
    size_t target = pia_task_id_checked(future_id, "await");
    PiaTask *task = pia_task_at(target);
    if (task->started) {
        pia_join_task(target);
    } else if (!task->done) {
        pia_run_through(target);
    }
    if (__atomic_load_n(&task->cancelled, __ATOMIC_ACQUIRE))
        pia_fail("await on cancelled task");
    if (__atomic_load_n(&task->failed, __ATOMIC_ACQUIRE)) pia_taskfail_now(task);
    return pia_task_at(target)->result;
}

PValue pia_cancel(PValue task_id) {
    size_t target = pia_task_id_checked(task_id, "cancel");
    pia_enter_critical();
    pthread_mutex_lock(&pia_task_lock);
    PiaTask *task = pia_task_at(target);
    int running = (task->started && !task->joined) || pia_current_task == target;
    if (running || !__atomic_load_n(&task->done, __ATOMIC_ACQUIRE)) {
        __atomic_store_n(&task->cancelled, 1, __ATOMIC_RELEASE);
        if (!task->started && pia_current_task != target) {
            task->result = pia_unit();
            __atomic_store_n(&task->done, 1, __ATOMIC_RELEASE);
        }
    }
    int started_thread = task->started && !task->joined;
    pthread_mutex_unlock(&pia_task_lock);
    pia_exit_critical();
    /* Preempt a running worker thread so compute-only code (no
       safepoint reached) unwinds promptly; queued cooperative
       tasks are marked done above without running. */
    if (started_thread) pia_request_preempt(target);
    pia_wakeup_signal();
    return pia_unit();
}

void pia_scope_enter(void) {
    if (pia_scope_depth >= PIA_MAX_SCOPES) pia_fail("spawn scope nesting too deep");
    pia_scope_marks[pia_scope_depth++] = pia_task_count_load();
}

/* Channels (ADR 0004 slices): unbounded FIFO queues. Each channel
   is an individually allocated, never-moved object; the GC-rooted
   table holds PiaChannel* pointers (doubling growth under the
   channel lock copies pointers only, so condvars waiters sleep on
   are never memcpy'd or freed). Handles are int ids in PValue; ids
   are never reused while a program holds them. send is
   non-blocking; recv on an empty channel yields None. Blocking
   recv waits on the channel condvar in parallel mode, and in
   cooperative mode runs pending tasks until an item arrives (or
   fails on deadlock when no task can ever send). close wakes all
   waiters; recv_blocking on a closed drained channel yields None. */
typedef struct {
    PValue *items;
    size_t head;
    size_t count;
    size_t capacity;
    size_t limit;
    pthread_cond_t has_item;
    pthread_cond_t has_space;
    int closed;
} PiaChannel;

static PiaChannel **pia_channels = NULL;
static pthread_mutex_t pia_channel_lock = PTHREAD_MUTEX_INITIALIZER;
static size_t pia_channel_count = 0;
static size_t pia_channel_capacity = 0;
static int pia_channels_rooted = 0;

/* Caller holds pia_channel_lock. Channel objects are stable, so
   the returned pointer stays valid across waits and table growth. */
static PiaChannel *pia_channel_at(size_t id) { return pia_channels[id]; }

/* Caller holds pia_channel_lock. */
static int pia_channel_pop_locked(PiaChannel *channel, PValue *out) {
    if (channel->head >= channel->count) return 0;
    *out = channel->items[channel->head++];
    if (channel->head == channel->count) {
        channel->head = 0;
        channel->count = 0;
    }
    pthread_cond_signal(&channel->has_space);
    return 1;
}

/* First queued (not started, not done) task in cooperative mode,
   or pia_task_count_load() when none can make progress. */
static size_t pia_next_pending_task(void) {
    size_t count = pia_task_count_load();
    for (size_t index = 0; index < count; index++) {
        PiaTask *task = pia_task_at(index);
        if (!__atomic_load_n(&task->started, __ATOMIC_ACQUIRE)
            && !__atomic_load_n(&task->done, __ATOMIC_ACQUIRE))
            return index;
    }
    return count;
}

static size_t pia_channel_id_checked(PValue channel_id, const char *operation) {
    if (channel_id.tag != P_INT) pia_fail2(operation, "requires a channel");
    if (channel_id.int_value < 0 || (unsigned long long)channel_id.int_value >= (unsigned long long)pia_channel_count)
        pia_fail("unknown channel id");
    return (size_t)channel_id.int_value;
}

static PValue pia_channel_create(size_t limit) {
    PiaChannel *channel = (PiaChannel *)pia_xmalloc(sizeof(PiaChannel));
    memset(channel, 0, sizeof(*channel));
    channel->limit = limit;
    pthread_cond_init(&channel->has_item, NULL);
    pthread_cond_init(&channel->has_space, NULL);
    pia_enter_critical();
    pthread_mutex_lock(&pia_channel_lock);
    if (!pia_channels_rooted) {
        pia_gc_register_root(&pia_channels, sizeof(pia_channels));
        pia_channels_rooted = 1;
    }
    if (pia_channel_count == pia_channel_capacity) {
        size_t next_capacity = pia_channel_capacity == 0
            ? 16 : pia_checked_size_add(pia_channel_capacity, pia_channel_capacity);
        PiaChannel **grown = (PiaChannel **)pia_xmalloc(
            pia_checked_size_mul(sizeof(PiaChannel *), next_capacity));
        memset(grown, 0, pia_checked_size_mul(sizeof(PiaChannel *), next_capacity));
        if (pia_channel_count > 0) {
            memcpy(grown, pia_channels,
                   pia_checked_size_mul(sizeof(PiaChannel *), pia_channel_count));
            pia_gc_write_barrier(grown,
                                 pia_checked_size_mul(sizeof(PiaChannel *), pia_channel_count));
        }
        PiaChannel **previous = pia_channels;
        __atomic_store_n(&pia_channels, grown, __ATOMIC_RELEASE);
        pia_channel_capacity = next_capacity;
        if (previous != NULL) pia_gc_free(previous);
    }
    size_t id = pia_channel_count++;
    pia_channels[id] = channel;
    pia_gc_write_barrier(pia_channel_at(id), sizeof(PiaChannel *));
    pthread_mutex_unlock(&pia_channel_lock);
    pia_exit_critical();
    return pia_int((long long)id);
}

PValue pia_channel_new(void) {
    return pia_channel_create(0);
}

PValue pia_channel_new_bounded(PValue capacity_value) {
    if (capacity_value.tag != P_INT || capacity_value.int_value <= 0) {
        pia_fail("channel capacity must be a positive int");
    }
    return pia_channel_create((size_t)capacity_value.int_value);
}

PValue pia_channel_send(PValue channel_id, PValue value) {
    pia_enter_critical();
    pthread_mutex_lock(&pia_channel_lock);
    size_t id = pia_channel_id_checked(channel_id, "send");
    PiaChannel *channel = pia_channel_at(id);
    for (;;) {
        if (channel->closed) pia_fail("send on closed channel");
        if (channel->limit == 0
            || channel->count - channel->head < channel->limit) {
            break;
        }
        if (pia_cooperative()) {
            size_t next = pia_next_pending_task();
            if (next >= pia_task_count_load()) {
                pthread_mutex_unlock(&pia_channel_lock);
                pia_fail("deadlock: send on full channel with no pending tasks");
            }
            pthread_mutex_unlock(&pia_channel_lock);
            pia_exit_critical();
            pia_run_task_inline(next);
            pia_enter_critical();
            pthread_mutex_lock(&pia_channel_lock);
            channel = pia_channel_at(id);
        } else {
            pthread_cond_wait(&channel->has_space, &pia_channel_lock);
            channel = pia_channel_at(id);
        }
    }
    if (channel->count == channel->capacity) {
        if (channel->head > 0) {
            size_t live = channel->count - channel->head;
            memmove(channel->items, channel->items + channel->head,
                    pia_checked_size_mul(sizeof(PValue), live));
            channel->count = live;
            channel->head = 0;
        }
        if (channel->count == channel->capacity) {
            size_t capacity = channel->capacity == 0
                ? 4 : pia_checked_size_add(channel->capacity, channel->capacity);
            channel->items = (PValue *)pia_xrealloc(channel->items, pia_checked_size_mul(sizeof(PValue), capacity));
            channel->capacity = capacity;
        }
        if (channel->count > 0)
            pia_gc_write_barrier(channel->items, pia_checked_size_mul(sizeof(PValue), channel->count));
    }
    {
        size_t slot = channel->count++;
        channel->items[slot] = value;
        pia_gc_write_barrier(&channel->items[slot], sizeof(PValue));
    }
    pthread_cond_signal(&channel->has_item);
    pia_wakeup_signal();
    pthread_mutex_unlock(&pia_channel_lock);
    pia_exit_critical();
    return pia_unit();
}

PValue pia_channel_recv(PValue channel_id) {
    pia_enter_critical();
    pthread_mutex_lock(&pia_channel_lock);
    size_t id = pia_channel_id_checked(channel_id, "recv");
    PiaChannel *channel = pia_channel_at(id);
    PValue value;
    if (!pia_channel_pop_locked(channel, &value)) {
        pthread_mutex_unlock(&pia_channel_lock);
        pia_exit_critical();
        return pia_enum_new("None", 0, NULL);
    }
    pthread_mutex_unlock(&pia_channel_lock);
    pia_exit_critical();
    return pia_enum_new("Some", 1, &value);
}

PValue pia_channel_recv_blocking(PValue channel_id) {
    pia_enter_critical();
    pthread_mutex_lock(&pia_channel_lock);
    size_t id = pia_channel_id_checked(channel_id, "recv_blocking");
    PiaChannel *channel = pia_channel_at(id);
    for (;;) {
        PValue value;
        if (pia_channel_pop_locked(channel, &value)) {
            pthread_mutex_unlock(&pia_channel_lock);
            pia_exit_critical();
            return pia_enum_new("Some", 1, &value);
        }
        if (channel->closed) {
            pthread_mutex_unlock(&pia_channel_lock);
            pia_exit_critical();
            return pia_enum_new("None", 0, NULL);
        }
        if (pia_cooperative()) {
            size_t next = pia_next_pending_task();
            if (next >= pia_task_count_load()) {
                pthread_mutex_unlock(&pia_channel_lock);
                pia_fail("deadlock: recv_blocking on empty channel with no pending tasks");
            }
            pthread_mutex_unlock(&pia_channel_lock);
            pia_exit_critical();
            pia_run_task_inline(next);
            pia_enter_critical();
            pthread_mutex_lock(&pia_channel_lock);
            channel = pia_channel_at(id);
        } else {
            pthread_cond_wait(&channel->has_item, &pia_channel_lock);
            channel = pia_channel_at(id);
        }
    }
}

PValue pia_channel_close(PValue channel_id) {
    pia_enter_critical();
    pthread_mutex_lock(&pia_channel_lock);
    size_t id = pia_channel_id_checked(channel_id, "close");
    pia_channel_at(id)->closed = 1;
    pthread_cond_broadcast(&pia_channel_at(id)->has_item);
    pthread_cond_broadcast(&pia_channel_at(id)->has_space);
    pia_wakeup_signal();
    pthread_mutex_unlock(&pia_channel_lock);
    pia_exit_critical();
    return pia_unit();
}

int pia_channel_try_recv(PValue channel_id, PValue *out) {
    pia_enter_critical();
    pthread_mutex_lock(&pia_channel_lock);
    size_t id = pia_channel_id_checked(channel_id, "recv");
    PiaChannel *channel = pia_channel_at(id);
    if (!pia_channel_pop_locked(channel, out)) {
        pthread_mutex_unlock(&pia_channel_lock);
        pia_exit_critical();
        return 0;
    }
    pthread_mutex_unlock(&pia_channel_lock);
    pia_exit_critical();
    return 1;
}

int pia_future_ready(PValue future_id) {
    size_t id = pia_task_id_checked(future_id, "await");
    return __atomic_load_n(&pia_task_at(id)->done, __ATOMIC_ACQUIRE);
}

PValue pia_future_result(PValue future_id) {
    size_t id = pia_task_id_checked(future_id, "await");
    if (!__atomic_load_n(&pia_task_at(id)->done, __ATOMIC_ACQUIRE))
        pia_fail("future not ready");
    PiaTask *task = pia_task_at(id);
    if (__atomic_load_n(&task->failed, __ATOMIC_ACQUIRE)) pia_taskfail_now(task);
    return task->result;
}

void pia_select_wait(void) {
    if (pia_cooperative()) {
        size_t next = pia_next_pending_task();
        if (next >= pia_task_count_load()) pia_fail("deadlock: select with no ready cases and no pending tasks");
        pia_run_task_inline(next);
        return;
    }
    pthread_mutex_lock(&pia_wakeup_lock);
    unsigned long long generation = pia_wakeup_generation;
    struct timespec deadline;
    clock_gettime(CLOCK_REALTIME, &deadline);
    deadline.tv_nsec += 50000000L;
    if (deadline.tv_nsec >= 1000000000L) {
        deadline.tv_nsec -= 1000000000L;
        deadline.tv_sec += 1;
    }
    /* Wake promptly on the next completion/send broadcast instead
       of always sleeping out the 50 ms safety-net timeout. */
    while (pia_wakeup_generation == generation) {
        if (pthread_cond_timedwait(&pia_wakeup_cond, &pia_wakeup_lock, &deadline) != 0)
            break;
    }
    pthread_mutex_unlock(&pia_wakeup_lock);
}

void pia_scope_exit(void) {
    if (pia_scope_depth <= 0) pia_fail("spawn scope exit without enter");
    size_t start = pia_scope_marks[--pia_scope_depth];
    for (size_t index = start; index < pia_task_count_load(); index++) {
        pia_run_or_join(index);
    }
}

int pia_tasks_wait_all_done(int max_attempts) {
    for (int attempt = 0; attempt < max_attempts; attempt++) {
        size_t count = pia_task_count_load();
        int all_done = 1;
        for (size_t index = 0; index < count; index++) {
            if (!__atomic_load_n(&pia_task_at(index)->done,
                                 __ATOMIC_ACQUIRE)) {
                all_done = 0;
                break;
            }
        }
        if (all_done) {
            /* Establish a mutex happens-before edge with every pool
               worker's last queue operation, so exit-time freeing
               is ordered after their final GC accesses. */
            pthread_mutex_lock(&pia_pool_table_lock);
            for (int slot = 0; slot < PIA_POOL_MAX; slot++) {
                PiaPool *pool = pia_pools[slot];
                if (pool != NULL) {
                    pthread_mutex_lock(&pool->lock);
                    pthread_mutex_unlock(&pool->lock);
                }
            }
            pthread_mutex_unlock(&pia_pool_table_lock);
            return 1;
        }
        struct timespec pause = { 0, 1000000 };
        (void)nanosleep(&pause, NULL);
    }
    return 0;
}

PValue pia_unit(void) { return pia_make(P_UNIT); }

/* FFI helper for exercising preemptive cancellation across an
   FFI boundary: spins in a tight loop with no safepoint, polling
   the current task's cancellation flags so `cancel` stops it via
   the structured marker exception (finally blocks on the Pia
   side of the FFI call still run). Exposed for
   `#[extern(pia_spin_forever)]` programs. Real FFI loops that
   must be cancellable need an equivalent poll (or a syscall that
   returns EINTR into a checking loop, like pia_sleep_ms). */
PValue pia_spin_forever(void) {
    volatile unsigned long long counter = 0;
    for (;;) {
        counter++;
        if ((counter & 2047ULL) == 0 && pia_current_task != (size_t)-1) {
            PiaTask *task = pia_task_at(pia_current_task);
            if (__atomic_load_n(&task->preempt_requested, __ATOMIC_ACQUIRE)
                || __atomic_load_n(&task->cancelled, __ATOMIC_ACQUIRE))
                pia_raise_cancel();
        }
    }
}

PValue *pia_alloc(void) { PValue *cell = (PValue *)pia_xmalloc(sizeof(PValue)); *cell = pia_make(P_UNIT); return cell; }
PValue pia_bool(int value) { PValue result = pia_make(P_BOOL); result.bool_value = value != 0; return result; }
PValue pia_int(long long value) { PValue result = pia_make(P_INT); result.int_value = value; return result; }
PValue pia_float(double value) { PValue result = pia_make(P_FLOAT); result.float_value = value; return result; }

PValue pia_str_len(const char *data, size_t len) {
    PValue result = pia_make(P_STR);
    result.data = pia_copy_len(data, len);
    result.len = len;
    return result;
}

PValue pia_str(const char *data) { return pia_str_len(data, strlen(data)); }

/* Literal interning: generated code evaluates pia_str_lit for
   every string literal occurrence; short literals are interned
   (one shared GC allocation per distinct content, kept alive
   forever through a registered root table) instead of copying
   on every evaluation. Bounded table; misses beyond the bound
   fall back to a plain allocation. */
#define PIA_INTERN_SIZE 8192
#define PIA_INTERN_MASK (PIA_INTERN_SIZE - 1)
#define PIA_INTERN_MAX_LEN 128
#define PIA_INTERN_PROBES 16

static unsigned long long pia_intern_hashes[PIA_INTERN_SIZE];
static PValue pia_intern_values[PIA_INTERN_SIZE];
static pthread_mutex_t pia_intern_lock = PTHREAD_MUTEX_INITIALIZER;
static int pia_intern_rooted = 0;

PValue pia_str_lit(const char *data, size_t len) {
    unsigned long long hash = 1469598103934665603ULL;
    size_t slot = 0;
    if (len > PIA_INTERN_MAX_LEN) return pia_str_len(data, len);
    for (size_t index = 0; index < len; index++) {
        hash ^= (unsigned char)data[index];
        hash *= 1099511628211ULL;
    }
    if (hash == 0) hash = 1;
    pthread_mutex_lock(&pia_intern_lock);
    if (!pia_intern_rooted) {
        pia_gc_register_root(pia_intern_values, sizeof(pia_intern_values));
        pia_intern_rooted = 1;
    }
    slot = (size_t)hash & PIA_INTERN_MASK;
    for (int probe = 0; probe < PIA_INTERN_PROBES; probe++) {
        size_t at = (slot + (size_t)probe) & PIA_INTERN_MASK;
        if (pia_intern_hashes[at] == hash
            && pia_intern_values[at].len == len
            && (len == 0
                || memcmp(pia_intern_values[at].data, data, len) == 0)) {
            PValue value = pia_intern_values[at];
            pthread_mutex_unlock(&pia_intern_lock);
            return value;
        }
        if (pia_intern_hashes[at] == 0) {
            /* Allocate outside the lock (pia_str_len may safepoint
               into GC marking): drop the lock, allocate, then
               re-check under the lock before publishing. */
            pthread_mutex_unlock(&pia_intern_lock);
            PValue value = pia_str_len(data, len);
            pthread_mutex_lock(&pia_intern_lock);
            if (pia_intern_hashes[at] == 0) {
                pia_intern_hashes[at] = hash;
                pia_intern_values[at] = value;
                pthread_mutex_unlock(&pia_intern_lock);
                return value;
            }
            if (pia_intern_hashes[at] == hash
                && pia_intern_values[at].len == len
                && (len == 0
                    || memcmp(pia_intern_values[at].data, data, len) == 0)) {
                PValue existing = pia_intern_values[at];
                pthread_mutex_unlock(&pia_intern_lock);
                return existing;
            }
            pthread_mutex_unlock(&pia_intern_lock);
            return value;
        }
    }
    pthread_mutex_unlock(&pia_intern_lock);
    return pia_str_len(data, len);
}

PValue pia_bytes_len(const char *data, size_t len) {
    PValue result = pia_make(P_BYTES);
    result.data = pia_copy_len(data, len);
    result.len = len;
    return result;
}

PValue pia_list(size_t count, PValue *items) {
    PValue result = pia_make(P_LIST);
    result.item_count = count;
    result.items = (PValue *)pia_xmalloc(pia_checked_size_mul(sizeof(PValue), count));
    if (count != 0) memcpy(result.items, items, pia_checked_size_mul(sizeof(PValue), count));
    if (count != 0) pia_gc_write_barrier(result.items, pia_checked_size_mul(sizeof(PValue), count));
    return result;
}

PValue pia_list_rest(PValue value, size_t start) {
    if (value.tag != P_LIST) pia_fail("list rest requires list");
    if (start > value.item_count) pia_runtime_error("list rest start out of bounds");
    size_t remaining = value.item_count - start;
    return pia_list(remaining, value.items + start);
}

static int pia_named_is(PValue value, const char *name) {
    return value.tag == P_LIST && value.name != NULL && strcmp(value.name, name) == 0;
}

static PValue pia_named_list(const char *name, size_t count, PValue *items) {
    PValue result = pia_list(count, items);
    result.name = pia_copy(name);
    return result;
}

PValue pia_array_new(size_t count, PValue *items) {
    PValue result = pia_named_list("array", count, items);
    result.aux_index = (void *)(uintptr_t)count;
    return result;
}

/* Mutable array growth: spare capacity lives in aux_index
   (map/set use it for their hash index; arrays never carry one).
   PValue copies share the items buffer but keep their own
   item_count, matching the existing index-assignment aliasing
   semantics: pushing through one alias is invisible to another
   alias's length, and growth always copies to a fresh buffer
   so older aliases keep their (smaller) buffer valid. */
static size_t pia_array_capacity(PValue value) {
    if (value.aux_index == NULL) return value.item_count;
    return (size_t)(uintptr_t)value.aux_index;
}

static PValue pia_array_with_capacity(PValue value, size_t capacity) {
    PValue *items = NULL;
    PValue result = value;
    if (capacity <= pia_array_capacity(value)) return value;
    items = (PValue *)pia_xmalloc(
        pia_checked_size_mul(sizeof(PValue), capacity));
    if (value.item_count != 0)
        memcpy(items, value.items,
               pia_checked_size_mul(sizeof(PValue), value.item_count));
    pia_gc_write_barrier(
        items, pia_checked_size_mul(sizeof(PValue), value.item_count));
    result.items = items;
    result.aux_index = (void *)(uintptr_t)capacity;
    return result;
}

PValue pia_array_push(PValue value, PValue item) {
    size_t capacity = 0;
    if (!pia_named_is(value, "array")) pia_fail("array_push requires array");
    capacity = pia_array_capacity(value);
    if (value.item_count == capacity)
        value = pia_array_with_capacity(value, capacity == 0 ? 4 : pia_checked_size_add(capacity, capacity));
    value.items[value.item_count] = item;
    pia_gc_write_barrier(&value.items[value.item_count], sizeof(PValue));
    value.item_count++;
    return value;
}

PValue pia_list_to_array(PValue value) {
    if (value.tag != P_LIST || value.name != NULL)
        pia_fail("to_array requires list");
    return pia_array_new(value.item_count, value.items);
}

PValue pia_array_to_list(PValue value) {
    if (!pia_named_is(value, "array")) pia_fail("array_to_list requires array");
    return pia_list(value.item_count, value.items);
}

PValue pia_array_reserve(PValue value, PValue capacity_value) {
    if (!pia_named_is(value, "array")) pia_fail("array_reserve requires array");
    if (capacity_value.tag != P_INT || capacity_value.int_value < 0)
        return pia_runtime_error("array_reserve requires non-negative capacity");
    return pia_array_with_capacity(value, (size_t)capacity_value.int_value);
}

/* Hash index for map/set collections: open addressing over a
   power-of-two table of 1-based entry indices (0 = empty), stored
   in the PValue aux_index slot with the capacity in a size_t
   header word before the slots. The index is read-only after
   construction (map index-assign replaces values in place, which
   does not affect key positions; merges rebuild via pia_map_new),
   so PValue copies may share it freely. Lookups fall back to the
   linear scan when aux_index is NULL (e.g. clones) or a collection
   was built by other paths. Iteration order is untouched. */
static uint64_t pia_hash_mix(uint64_t x) {
    x ^= x >> 30;
    x *= 0xbf58476d1ce4e5b9ULL;
    x ^= x >> 27;
    x *= 0x94d049bb133111ebULL;
    x ^= x >> 31;
    return x;
}

static uint64_t pia_hash_bytes(const unsigned char *data, size_t len,
                               uint64_t hash) {
    for (size_t index = 0; index < len; index++) {
        hash ^= (uint64_t)data[index];
        hash *= 1099511628211ULL;
    }
    return hash;
}

static uint64_t pia_hash_string(const char *text, uint64_t hash) {
    return pia_hash_bytes((const unsigned char *)text,
                          text == NULL ? 0 : strlen(text), hash);
}

/* Structural traversals (hash/equal/render/serialize/clone) are
   depth-bounded: cyclic or programmatically over-nested values
   fail with a catchable runtime error instead of overflowing the
   C stack. */

/* Exact int64/float comparison (no lossy double rounding):
   NaN orders above every number (total order) and equal to itself
   here, even though pia_equal keeps IEEE NaN != NaN semantics. */
static int pia_int_float_compare(long long int_value, double float_value) {
    if (isnan(float_value)) return -1;
    if (float_value >= 9223372036854775808.0) return -1;
    if (float_value < -9223372036854775808.0) return 1;
    double floored = floor(float_value);
    long long floor_int = (long long)floored;
    if (int_value < floor_int) return -1;
    if (int_value > floor_int) return 1;
    return floored == float_value ? 0 : -1;
}

static int pia_numeric_compare_values(PValue left, PValue right) {
    if (left.tag == P_INT && right.tag == P_INT)
        return left.int_value < right.int_value ? -1 : left.int_value > right.int_value;
    if (left.tag == P_FLOAT && right.tag == P_FLOAT) {
        if (isnan(left.float_value)) return isnan(right.float_value) ? 0 : 1;
        if (isnan(right.float_value)) return -1;
        return left.float_value < right.float_value ? -1 : left.float_value > right.float_value;
    }
    if (left.tag == P_INT)
        return pia_int_float_compare(left.int_value, right.float_value);
    return -pia_int_float_compare(right.int_value, left.float_value);
}

static int pia_int_float_equal(long long int_value, double float_value) {
    return pia_int_float_compare(int_value, float_value) == 0;
}

/* Consistent with pia_equal: numeric int/float hash by their
   shared double value (-0.0 normalised to +0.0, NaN canonicalised
   so hash collisions stay benign), composites combine
   structurally; sets/maps combine commutatively because their
   equality is order-insensitive. */
static uint64_t pia_hash_value_depth(PValue value, size_t depth) {
    if (depth > PIA_MAX_VALUE_DEPTH) pia_runtime_error("value nesting too deep");
    switch (value.tag) {
        case P_UNIT: return 0x9e3779b97f4a7c15ULL;
        case P_BOOL: return pia_hash_mix(value.bool_value ? 11ULL : 7ULL);
        case P_INT:
        case P_FLOAT: {
            double number = value.tag == P_INT ? (double)value.int_value
                                               : value.float_value;
            if (number == 0.0) number = 0.0;
            uint64_t bits = 0;
            if (isnan(number)) bits = 0x7ff8000000000000ULL;
            else memcpy(&bits, &number, sizeof(bits));
            return pia_hash_mix(bits);
        }
        case P_STR:
        case P_BYTES: {
            uint64_t hash = value.tag == P_STR ? 1469598103934665603ULL
                                               : 1099511628211ULL;
            hash = pia_hash_bytes((const unsigned char *)value.data,
                                  value.len, hash);
            return pia_hash_mix(hash ^ (uint64_t)value.len);
        }
        case P_LIST:
        case P_TUPLE: {
            if (pia_named_is(value, "set")) {
                uint64_t hash = pia_hash_mix(1469598103934665603ULL
                                             ^ (uint64_t)value.item_count
                                             ^ 0x53455421ULL);
                for (size_t index = 0; index < value.item_count; index++)
                    hash ^= pia_hash_mix(pia_hash_value_depth(value.items[index], depth + 1)
                                         + 0x9e3779b97f4a7c15ULL);
                return pia_hash_mix(hash);
            }
            if (pia_named_is(value, "map")) {
                uint64_t hash = pia_hash_mix(1469598103934665603ULL
                                             ^ (uint64_t)value.item_count
                                             ^ 0x4d415021ULL);
                for (size_t index = 0; index < value.item_count; index++) {
                    PValue pair = value.items[index];
                    uint64_t key_hash = pair.item_count > 0
                        ? pia_hash_value_depth(pair.items[0], depth + 1) : 0;
                    uint64_t value_hash = pair.item_count > 1
                        ? pia_hash_value_depth(pair.items[1], depth + 1) : 0;
                    hash ^= pia_hash_mix(key_hash ^ pia_hash_mix(value_hash));
                }
                return pia_hash_mix(hash);
            }
            uint64_t hash = value.name == NULL
                                 ? 1469598103934665603ULL
                                 : pia_hash_string(value.name,
                                                   1469598103934665603ULL);
            for (size_t index = 0; index < value.item_count; index++) {
                hash = pia_hash_mix(hash ^ pia_hash_value_depth(value.items[index], depth + 1)
                                    ^ (uint64_t)index);
            }
            return hash;
        }
        case P_ENUM:
        case P_EXCEPTION: {
            uint64_t hash = pia_hash_string(value.name == NULL ? "" : value.name,
                                            1469598103934665603ULL);
            for (size_t index = 0; index < value.item_count; index++) {
                hash = pia_hash_mix(hash ^ pia_hash_value_depth(value.items[index], depth + 1)
                                    ^ (uint64_t)index);
            }
            return hash;
        }
        case P_RECORD: {
            uint64_t hash = pia_hash_string(value.name == NULL ? "" : value.name,
                                            1469598103934665603ULL);
            for (size_t index = 0; index < value.item_count; index++) {
                hash = pia_hash_mix(hash ^ pia_hash_value_depth(value.items[index], depth + 1)
                                    ^ (uint64_t)index);
                if (value.field_names != NULL && value.field_names[index] != NULL)
                    hash = pia_hash_string(value.field_names[index], hash);
            }
            return hash;
        }
        case P_FUNCTION:
            return pia_hash_mix((uint64_t)(uintptr_t)value.function_value
                                ^ (uint64_t)(uintptr_t)value.function_env);
        case P_DICTIONARY:
            return pia_hash_mix((uint64_t)(uintptr_t)value.dictionary_value);
        case P_BUILDER:
            return pia_hash_mix((uint64_t)(uintptr_t)value.data);
    }
    return 0;
}

static uint64_t pia_hash_value(PValue value) {
    return pia_hash_value_depth(value, 0);
}

/* NaN can never be retrieved from a hash index under IEEE
   equality (NaN != NaN), so it is rejected as a key/member at
   insertion instead of silently becoming unreachable. */
static int pia_contains_nan_depth(PValue value, size_t depth) {
    if (depth > PIA_MAX_VALUE_DEPTH) return 0;
    switch (value.tag) {
        case P_FLOAT: return isnan(value.float_value);
        case P_LIST:
        case P_TUPLE:
        case P_ENUM:
        case P_EXCEPTION:
            for (size_t index = 0; index < value.item_count; index++)
                if (pia_contains_nan_depth(value.items[index], depth + 1)) return 1;
            return 0;
        case P_RECORD:
            for (size_t index = 0; index < value.item_count; index++)
                if (pia_contains_nan_depth(value.items[index], depth + 1)) return 1;
            return 0;
        default: return 0;
    }
}

/* Freeze a map/set key: reject NaN anywhere inside it and store a
   deep clone, so later mutation of the caller's list/record key
   cannot change its hash after insertion (which would corrupt
   the index: lookups would probe the wrong slot forever). */
static PValue pia_freeze_value(PValue value);

static PValue pia_freeze_key(PValue key) {
    if (pia_contains_nan_depth(key, 0))
        pia_runtime_error("NaN cannot be used as a map/set key");
    return pia_freeze_value(key);
}

static uint32_t *pia_hash_slots_alloc(size_t count_hint) {
    size_t capacity = 16;
    size_t *header = NULL;
    size_t needed = pia_checked_size_add(pia_checked_size_add(count_hint, count_hint), 1);
    while (capacity < needed) capacity = pia_checked_size_add(capacity, capacity);
    header = (size_t *)pia_xmalloc(
        pia_checked_size_add(sizeof(size_t),
                             pia_checked_size_mul(sizeof(uint32_t), capacity)));
    header[0] = capacity;
    memset(header + 1, 0, pia_checked_size_mul(sizeof(uint32_t), capacity));
    return (uint32_t *)(header + 1);
}

static size_t pia_hash_capacity(const uint32_t *slots) {
    return ((const size_t *)slots)[-1];
}

PValue pia_set_new(size_t count, PValue *items) {
    PValue *kept = (PValue *)pia_xmalloc(pia_checked_size_mul(sizeof(PValue), count == 0 ? 1 : count));
    uint32_t *slots = pia_hash_slots_alloc(count);
    size_t mask = pia_hash_capacity(slots) - 1;
    size_t kept_count = 0;
    PValue result;
    for (size_t index = 0; index < count; index++) {
        PValue frozen = pia_freeze_key(items[index]);
        size_t pos = (size_t)pia_hash_value(frozen) & mask;
        while (slots[pos] != 0
               && !pia_equal(frozen, kept[slots[pos] - 1])) {
            pos = (pos + 1) & mask;
        }
        if (slots[pos] == 0) {
            kept[kept_count] = frozen;
            slots[pos] = (uint32_t)(kept_count + 1);
            kept_count++;
        }
    }
    result = pia_named_list("set", kept_count, kept);
    result.aux_index = slots;
    return result;
}

int pia_set_contains_indexed(PValue collection, PValue key) {
    uint32_t *slots = NULL;
    size_t mask = 0;
    size_t pos = 0;
    if (collection.aux_index == NULL) {
        for (size_t index = 0; index < collection.item_count; index++)
            if (pia_equal(key, collection.items[index])) return 1;
        return 0;
    }
    slots = (uint32_t *)collection.aux_index;
    mask = pia_hash_capacity(slots) - 1;
    pos = (size_t)pia_hash_value(key) & mask;
    while (slots[pos] != 0) {
        if (pia_equal(key, collection.items[slots[pos] - 1])) return 1;
        pos = (pos + 1) & mask;
    }
    return 0;
}

static int pia_map_find_in(PValue *pairs, size_t count, PValue key) {
    for (size_t index = 0; index < count; index++)
        if (pia_equal(pairs[index].items[0], key)) return (int)index;
    return -1;
}

PValue pia_map_new(size_t pair_count, PValue *items) {
    PValue *pairs = (PValue *)pia_xmalloc(pia_checked_size_mul(sizeof(PValue), pair_count == 0 ? 1 : pair_count));
    uint32_t *slots = pia_hash_slots_alloc(pair_count);
    size_t mask = pia_hash_capacity(slots) - 1;
    size_t kept_count = 0;
    PValue result;
    for (size_t index = 0; index < pair_count; index++) {
        PValue pair_values[2];
        size_t pos = 0;
        pair_values[0] = pia_freeze_key(items[2 * index]);
        pair_values[1] = items[2 * index + 1];
        pos = (size_t)pia_hash_value(pair_values[0]) & mask;
        while (slots[pos] != 0
               && !pia_equal(pair_values[0],
                             pairs[slots[pos] - 1].items[0])) {
            pos = (pos + 1) & mask;
        }
        if (slots[pos] != 0) {
            pairs[slots[pos] - 1] = pia_tuple(2, pair_values);
        } else {
            pairs[kept_count] = pia_tuple(2, pair_values);
            slots[pos] = (uint32_t)(kept_count + 1);
            kept_count++;
        }
    }
    result = pia_named_list("map", kept_count, pairs);
    result.aux_index = slots;
    return result;
}

static int pia_map_find_indexed(PValue collection, PValue key) {
    uint32_t *slots = NULL;
    size_t mask = 0;
    size_t pos = 0;
    if (collection.aux_index == NULL) {
        return pia_map_find_in(collection.items, collection.item_count, key);
    }
    slots = (uint32_t *)collection.aux_index;
    mask = pia_hash_capacity(slots) - 1;
    pos = (size_t)pia_hash_value(key) & mask;
    while (slots[pos] != 0) {
        size_t found = slots[pos] - 1;
        if (pia_equal(collection.items[found].items[0], key)) return (int)found;
        pos = (pos + 1) & mask;
    }
    return -1;
}

int pia_map_contains(PValue collection, PValue key) {
    if (!pia_named_is(collection, "map")) pia_fail("map operation requires map");
    return pia_map_find_indexed(collection, key) >= 0;
}

PValue pia_map_get(PValue collection, PValue key) {
    if (!pia_named_is(collection, "map")) pia_fail("map indexing requires map");
    int found = pia_map_find_indexed(collection, key);
    if (found < 0) pia_runtime_error("map key not found");
    return collection.items[found].items[1];
}

PValue pia_iter_items(PValue collection) {
    if (collection.tag != P_LIST) pia_fail("`for` requires list iterable");
    if (!pia_named_is(collection, "map")) return collection;
    PValue *keys = (PValue *)pia_xmalloc(pia_checked_size_mul(sizeof(PValue), collection.item_count == 0 ? 1 : collection.item_count));
    for (size_t index = 0; index < collection.item_count; index++) keys[index] = collection.items[index].items[0];
    return pia_list(collection.item_count, keys);
}

PValue pia_tuple(size_t count, PValue *items) {
    PValue result = pia_list(count, items);
    result.tag = P_TUPLE;
    return result;
}

PValue pia_record_new(const char *name, size_t count, const char **field_names, PValue *items) {
    PValue result = pia_make(P_RECORD);
    result.name = pia_copy(name);
    result.item_count = count;
    result.items = (PValue *)pia_xmalloc(pia_checked_size_mul(sizeof(PValue), count));
    result.field_names = (char **)pia_xmalloc(pia_checked_size_mul(sizeof(char *), count));
    if (count != 0) memcpy(result.items, items, pia_checked_size_mul(sizeof(PValue), count));
    if (count != 0) pia_gc_write_barrier(result.items, pia_checked_size_mul(sizeof(PValue), count));
    for (size_t index = 0; index < count; index++) result.field_names[index] = pia_copy(field_names[index]);
    if (count != 0) pia_gc_write_barrier(result.field_names, pia_checked_size_mul(sizeof(char *), count));
    return result;
}

PValue pia_enum_new(const char *name, size_t count, PValue *items) {
    PValue result = pia_make(P_ENUM);
    result.name = pia_copy(name);
    result.item_count = count;
    result.items = (PValue *)pia_xmalloc(pia_checked_size_mul(sizeof(PValue), count));
    if (count != 0) memcpy(result.items, items, pia_checked_size_mul(sizeof(PValue), count));
    if (count != 0) pia_gc_write_barrier(result.items, pia_checked_size_mul(sizeof(PValue), count));
    return result;
}

PValue pia_exception_new(const char *name, size_t count, PValue *items) {
    PValue result = pia_enum_new(name, count, items);
    result.tag = P_EXCEPTION;
    return result;
}

typedef struct {
    PValue **originals;
    PValue **copies;
    size_t count;
    size_t capacity;
} PiaCloneMemo;


static void pia_clone_memo_reserve(PiaCloneMemo *memo) {
    if (memo->count == memo->capacity) {
        size_t capacity = memo->capacity == 0
            ? 8 : pia_checked_size_add(memo->capacity, memo->capacity);
        memo->originals = (PValue **)pia_xrealloc(memo->originals, pia_checked_size_mul(sizeof(PValue *), capacity));
        memo->copies = (PValue **)pia_xrealloc(memo->copies, pia_checked_size_mul(sizeof(PValue *), capacity));
        memo->capacity = capacity;
    }
}

static PValue pia_clone_inner(PValue value, PiaCloneMemo *memo, size_t depth) {
    if (depth > PIA_MAX_VALUE_DEPTH) pia_runtime_error("value nesting too deep");
    switch (value.tag) {
        case P_UNIT: return pia_unit();
        case P_BOOL: return pia_bool(value.bool_value);
        case P_INT: return pia_int(value.int_value);
        case P_FLOAT: return pia_float(value.float_value);
        case P_STR: return pia_str_len(value.data == NULL ? "" : value.data, value.len);
        case P_BYTES: return pia_bytes_len(value.data == NULL ? "" : value.data, value.len);
        case P_LIST:
        case P_TUPLE: {
            PValue result = pia_make(value.tag);
            if (value.name != NULL) result.name = pia_copy(value.name);
            result.item_count = value.item_count;
            if (value.item_count == 0) return result;
            for (size_t index = 0; index < memo->count; index++) {
                if (memo->originals[index] == value.items) {
                    result.items = memo->copies[index];
                    return result;
                }
            }
            result.items = (PValue *)pia_xmalloc(pia_checked_size_mul(sizeof(PValue), value.item_count));
            pia_clone_memo_reserve(memo);
            memo->originals[memo->count] = value.items;
            memo->copies[memo->count] = result.items;
            memo->count++;
            for (size_t index = 0; index < value.item_count; index++) result.items[index] = pia_clone_inner(value.items[index], memo, depth + 1);
            pia_gc_write_barrier(result.items, pia_checked_size_mul(sizeof(PValue), value.item_count));
            return result;
        }
        case P_RECORD: {
            PValue result = pia_make(P_RECORD);
            result.name = pia_copy(value.name == NULL ? "" : value.name);
            result.item_count = value.item_count;
            if (value.item_count == 0) return result;
            for (size_t index = 0; index < memo->count; index++) {
                if (memo->originals[index] == value.items) {
                    result.items = memo->copies[index];
                    return result;
                }
            }
            result.items = (PValue *)pia_xmalloc(pia_checked_size_mul(sizeof(PValue), value.item_count));
            result.field_names = (char **)pia_xmalloc(pia_checked_size_mul(sizeof(char *), value.item_count));
            pia_clone_memo_reserve(memo);
            memo->originals[memo->count] = value.items;
            memo->copies[memo->count] = result.items;
            memo->count++;
            for (size_t index = 0; index < value.item_count; index++) {
                result.field_names[index] = pia_copy(value.field_names[index] == NULL ? "" : value.field_names[index]);
                result.items[index] = pia_clone_inner(value.items[index], memo, depth + 1);
            }
            pia_gc_write_barrier(result.items, pia_checked_size_mul(sizeof(PValue), value.item_count));
            pia_gc_write_barrier(result.field_names, pia_checked_size_mul(sizeof(char *), value.item_count));
            return result;
        }
        case P_ENUM:
        case P_EXCEPTION: {
            PValue result = pia_make(value.tag);
            result.name = pia_copy(value.name == NULL ? "" : value.name);
            result.item_count = value.item_count;
            if (value.item_count == 0) return result;
            for (size_t index = 0; index < memo->count; index++) {
                if (memo->originals[index] == value.items) {
                    result.items = memo->copies[index];
                    return result;
                }
            }
            result.items = (PValue *)pia_xmalloc(pia_checked_size_mul(sizeof(PValue), value.item_count));
            pia_clone_memo_reserve(memo);
            memo->originals[memo->count] = value.items;
            memo->copies[memo->count] = result.items;
            memo->count++;
            for (size_t index = 0; index < value.item_count; index++) result.items[index] = pia_clone_inner(value.items[index], memo, depth + 1);
            pia_gc_write_barrier(result.items, pia_checked_size_mul(sizeof(PValue), value.item_count));
            return result;
        }
        case P_FUNCTION:
        case P_DICTIONARY:
        case P_BUILDER: pia_fail("clone requires clonable value"); break;
    }
    return pia_unit();
}

PValue pia_clone(PValue value) {
    PiaCloneMemo memo;
    memset(&memo, 0, sizeof(memo));
    PValue result = pia_clone_inner(value, &memo, 0);
    if (memo.originals != NULL) pia_gc_free(memo.originals);
    if (memo.copies != NULL) pia_gc_free(memo.copies);
    return result;
}

/* Freeze used for map/set keys: deep-copies mutable containers
   (list/tuple/record/enum/exception buffers and str/bytes data)
   so post-insertion mutation cannot change a stored key's hash,
   but shares identity values (function/dictionary/builder) and
   scalars, which pia_clone rejects. Cycle-safe via the same
   buffer memo as clone. */
static PValue pia_freeze_inner(PValue value, PiaCloneMemo *memo, size_t depth) {
    if (depth > PIA_MAX_VALUE_DEPTH) pia_runtime_error("value nesting too deep");
    switch (value.tag) {
        case P_STR: return pia_str_len(value.data == NULL ? "" : value.data, value.len);
        case P_BYTES: return pia_bytes_len(value.data == NULL ? "" : value.data, value.len);
        case P_LIST:
        case P_TUPLE:
        case P_ENUM:
        case P_EXCEPTION: {
            PValue result = pia_make(value.tag);
            if (value.name != NULL) result.name = pia_copy(value.name);
            result.item_count = value.item_count;
            if (value.item_count == 0) return result;
            for (size_t index = 0; index < memo->count; index++) {
                if (memo->originals[index] == value.items) {
                    result.items = memo->copies[index];
                    return result;
                }
            }
            result.items = (PValue *)pia_xmalloc(pia_checked_size_mul(sizeof(PValue), value.item_count));
            pia_clone_memo_reserve(memo);
            memo->originals[memo->count] = value.items;
            memo->copies[memo->count] = result.items;
            memo->count++;
            for (size_t index = 0; index < value.item_count; index++)
                result.items[index] = pia_freeze_inner(value.items[index], memo, depth + 1);
            pia_gc_write_barrier(result.items, pia_checked_size_mul(sizeof(PValue), value.item_count));
            return result;
        }
        case P_RECORD: {
            PValue result = pia_make(P_RECORD);
            result.name = pia_copy(value.name == NULL ? "" : value.name);
            result.item_count = value.item_count;
            if (value.item_count == 0) return result;
            for (size_t index = 0; index < memo->count; index++) {
                if (memo->originals[index] == value.items) {
                    result.items = memo->copies[index];
                    return result;
                }
            }
            result.items = (PValue *)pia_xmalloc(pia_checked_size_mul(sizeof(PValue), value.item_count));
            result.field_names = (char **)pia_xmalloc(pia_checked_size_mul(sizeof(char *), value.item_count));
            pia_clone_memo_reserve(memo);
            memo->originals[memo->count] = value.items;
            memo->copies[memo->count] = result.items;
            memo->count++;
            for (size_t index = 0; index < value.item_count; index++) {
                result.field_names[index] = pia_copy(value.field_names[index] == NULL ? "" : value.field_names[index]);
                result.items[index] = pia_freeze_inner(value.items[index], memo, depth + 1);
            }
            pia_gc_write_barrier(result.items, pia_checked_size_mul(sizeof(PValue), value.item_count));
            pia_gc_write_barrier(result.field_names, pia_checked_size_mul(sizeof(char *), value.item_count));
            return result;
        }
        default: return value;
    }
}

static PValue pia_freeze_value(PValue value) {
    PiaCloneMemo memo;
    memset(&memo, 0, sizeof(memo));
    PValue result = pia_freeze_inner(value, &memo, 0);
    if (memo.originals != NULL) pia_gc_free(memo.originals);
    if (memo.copies != NULL) pia_gc_free(memo.copies);
    return result;
}

int pia_truth(PValue value) {
    if (value.tag != P_BOOL) pia_fail("condition must be bool");
    return value.bool_value;
}

static long long pia_checked_add(long long left, long long right) {
    if ((right > 0 && left > LLONG_MAX - right) || (right < 0 && left < LLONG_MIN - right)) pia_runtime_error("integer overflow");
    return left + right;
}

static long long pia_checked_sub(long long left, long long right) {
    if ((right > 0 && left < LLONG_MIN + right) || (right < 0 && left > LLONG_MAX + right)) pia_runtime_error("integer overflow");
    return left - right;
}

static long long pia_checked_mul(long long left, long long right) {
    unsigned long long a = left < 0 ? (unsigned long long)(-(left + 1)) + 1ULL : (unsigned long long)left;
    unsigned long long b = right < 0 ? (unsigned long long)(-(right + 1)) + 1ULL : (unsigned long long)right;
    int negative = (left < 0) != (right < 0);
    unsigned long long limit = negative ? (unsigned long long)LLONG_MAX + 1ULL : (unsigned long long)LLONG_MAX;
    if (a != 0 && b > limit / a) pia_runtime_error("integer overflow");
    return left * right;
}

static long long pia_checked_div(long long left, long long right) {
    if (right == 0) pia_runtime_error("division by zero");
    if (left == LLONG_MIN && right == -1) pia_runtime_error("integer overflow");
    return left / right;
}

static long long pia_checked_mod(long long left, long long right) {
    if (right == 0) pia_runtime_error("division by zero");
    if (left == LLONG_MIN && right == -1) pia_runtime_error("integer overflow");
    return left % right;
}

PValue pia_neg(PValue value) {
    if (value.tag == P_INT) {
        if (value.int_value == LLONG_MIN) pia_runtime_error("integer overflow");
        return pia_int(-value.int_value);
    }
    if (value.tag == P_FLOAT) return pia_float(-value.float_value);
    pia_fail("negation requires numeric operand");
}

static int pia_both_numeric(PValue left, PValue right, int integer_only) {
    if (left.tag == P_INT && right.tag == P_INT) return 1;
    if (!integer_only && left.tag == P_FLOAT && right.tag == P_FLOAT) return 1;
    if (!integer_only && left.tag == P_INT && right.tag == P_FLOAT) return 1;
    if (!integer_only && left.tag == P_FLOAT && right.tag == P_INT) return 1;
    return 0;
}

static double pia_number(PValue value) { return value.tag == P_INT ? (double)value.int_value : value.float_value; }
static int pia_result_is_float(PValue left, PValue right) { return left.tag == P_FLOAT || right.tag == P_FLOAT; }

PValue pia_add(PValue left, PValue right) {
    if (left.tag == P_INT && right.tag == P_INT) return pia_int(pia_checked_add(left.int_value, right.int_value));
    if (left.tag == P_FLOAT || right.tag == P_FLOAT) {
        if (!pia_both_numeric(left, right, 0)) pia_fail("numeric type mismatch");
        return pia_float(pia_number(left) + pia_number(right));
    }
    if (left.tag == P_STR && right.tag == P_STR) {
        size_t len = pia_checked_size_add(left.len, right.len);
        char *data = (char *)pia_xmalloc(pia_checked_size_add(len, 1));
        if (left.len) memcpy(data, left.data, left.len);
        if (right.len) memcpy(data + left.len, right.data, right.len);
        data[len] = '\0';
        PValue result = pia_make(P_STR);
        result.data = data;
        result.len = len;
        return result;
    }
    if (left.tag == P_BYTES && right.tag == P_BYTES) {
        size_t len = pia_checked_size_add(left.len, right.len);
        char *data = (char *)pia_xmalloc(pia_checked_size_add(len, 1));
        if (left.len) memcpy(data, left.data, left.len);
        if (right.len) memcpy(data + left.len, right.data, right.len);
        data[len] = '\0';
        PValue result = pia_make(P_BYTES);
        result.data = data;
        result.len = len;
        return result;
    }
    if (left.tag == P_LIST && right.tag == P_LIST) {
        if (left.name != NULL || right.name != NULL) {
            if (left.name == NULL || right.name == NULL || strcmp(left.name, right.name) != 0)
                pia_fail("invalid operands for +");
            if (pia_named_is(left, "map")) {
                size_t total = pia_checked_size_add(left.item_count, right.item_count);
                PValue *flat = (PValue *)pia_xmalloc(pia_checked_size_mul(sizeof(PValue), total == 0 ? 2 : total * 2));
                size_t position = 0;
                for (size_t index = 0; index < left.item_count; index++) {
                    flat[position++] = left.items[index].items[0];
                    flat[position++] = left.items[index].items[1];
                }
                for (size_t index = 0; index < right.item_count; index++) {
                    flat[position++] = right.items[index].items[0];
                    flat[position++] = right.items[index].items[1];
                }
                return pia_map_new(total, flat);
            }
            if (pia_named_is(left, "set")) {
                size_t total = pia_checked_size_add(left.item_count, right.item_count);
                PValue *flat = (PValue *)pia_xmalloc(pia_checked_size_mul(sizeof(PValue), total == 0 ? 1 : total));
                if (left.item_count) memcpy(flat, left.items, pia_checked_size_mul(sizeof(PValue), left.item_count));
                if (right.item_count) memcpy(flat + left.item_count, right.items, pia_checked_size_mul(sizeof(PValue), right.item_count));
                return pia_set_new(total, flat);
            }
            if (pia_named_is(left, "array")) {
                size_t count = pia_checked_size_add(left.item_count, right.item_count);
                PValue *items = (PValue *)pia_xmalloc(pia_checked_size_mul(sizeof(PValue), count == 0 ? 1 : count));
                if (left.item_count) memcpy(items, left.items, pia_checked_size_mul(sizeof(PValue), left.item_count));
                if (right.item_count) memcpy(items + left.item_count, right.items, pia_checked_size_mul(sizeof(PValue), right.item_count));
                return pia_named_list("array", count, items);
            }
            pia_fail("invalid operands for +");
        }
        size_t count = pia_checked_size_add(left.item_count, right.item_count);
        PValue *items = (PValue *)pia_xmalloc(pia_checked_size_mul(sizeof(PValue), count));
        if (left.item_count) memcpy(items, left.items, pia_checked_size_mul(sizeof(PValue), left.item_count));
        if (right.item_count) memcpy(items + left.item_count, right.items, pia_checked_size_mul(sizeof(PValue), right.item_count));
        PValue result = pia_list(count, items);
        return result;
    }
    pia_fail("invalid operands for +");
}

PValue pia_arith(PValue left, PValue right, int operation) {
    if (!pia_both_numeric(left, right, operation == PIA_OP_MOD)) pia_fail("arithmetic type mismatch");
    int use_float = operation != 4 && pia_result_is_float(left, right);
    if (operation == PIA_OP_MOD) {
        if (left.tag != P_INT || right.tag != P_INT) pia_fail("modulo requires int");
        return pia_int(pia_checked_mod(left.int_value, right.int_value));
    }
    if (left.tag == P_INT && right.tag == P_INT && !use_float) {
        if (operation == PIA_OP_SUB) return pia_int(pia_checked_sub(left.int_value, right.int_value));
        if (operation == PIA_OP_MUL) return pia_int(pia_checked_mul(left.int_value, right.int_value));
        if (operation == PIA_OP_DIV) return pia_int(pia_checked_div(left.int_value, right.int_value));
    }
    double a = pia_number(left);
    double b = pia_number(right);
    if (operation == PIA_OP_SUB) return pia_float(a - b);
    if (operation == PIA_OP_MUL) return pia_float(a * b);
    if (operation == PIA_OP_DIV) {
        if (b == 0.0) pia_runtime_error("division by zero");
        return pia_float(a / b);
    }
    pia_fail("invalid arithmetic operation");
}

/* Bitwise operators (PIA_BIT_* codes in pia_runtime.h): int
   operands only (enforced by the checker); shift counts outside
   0..63 are a runtime failure rather than undefined behaviour. */
PValue pia_bitwise(PValue left, PValue right, int operation) {
    if (left.tag != P_INT || right.tag != P_INT) pia_fail("bitwise requires int operands");
    long long a = left.int_value;
    long long b = right.int_value;
    switch (operation) {
        case PIA_BIT_AND: return pia_int(a & b);
        case PIA_BIT_OR: return pia_int(a | b);
        case PIA_BIT_XOR: return pia_int(a ^ b);
        case PIA_BIT_SHL:
            if (b < 0 || b > 63) pia_runtime_error("shift count out of range");
            return pia_int((long long)((unsigned long long)a << (unsigned)b));
        case PIA_BIT_SHR:
            if (b < 0 || b > 63) pia_runtime_error("shift count out of range");
            return pia_int(a >> (unsigned)b);
        default: pia_fail("invalid bitwise operation");
    }
}

PValue pia_bitnot(PValue value) {
    if (value.tag != P_INT) pia_fail("bitwise not requires int operand");
    return pia_int(~value.int_value);
}

static int pia_equal_depth(PValue left, PValue right, size_t depth) {
    if (depth > PIA_MAX_VALUE_DEPTH) pia_runtime_error("value nesting too deep");
    if (left.tag != right.tag) {
        if (left.tag == P_INT && right.tag == P_FLOAT)
            return pia_int_float_equal(left.int_value, right.float_value);
        if (left.tag == P_FLOAT && right.tag == P_INT)
            return pia_int_float_equal(right.int_value, left.float_value);
        return 0;
    }
    switch (left.tag) {
        case P_UNIT: return 1;
        case P_DICTIONARY: return left.dictionary_value == right.dictionary_value;
        case P_FUNCTION: return left.function_value == right.function_value && left.function_env == right.function_env;
        case P_BUILDER: return left.data == right.data;
        case P_BOOL: return left.bool_value == right.bool_value;
        case P_INT: return left.int_value == right.int_value;
        case P_FLOAT: return left.float_value == right.float_value;
        case P_STR:
        case P_BYTES: return left.len == right.len && (left.len == 0 || memcmp(left.data, right.data, left.len) == 0);
        case P_LIST:
        case P_TUPLE:
        case P_ENUM:
        case P_EXCEPTION: {
            if (left.item_count != right.item_count) return 0;
            if (left.tag == P_ENUM || left.tag == P_EXCEPTION) {
                const char *lname = left.name == NULL ? "" : left.name;
                const char *rname = right.name == NULL ? "" : right.name;
                if (strcmp(lname, rname) != 0) return 0;
            }
            if (left.tag == P_LIST && (left.name != NULL || right.name != NULL)) {
                if (left.name == NULL || right.name == NULL || strcmp(left.name, right.name) != 0) return 0;
                if (pia_named_is(left, "set")) {
                    for (size_t index = 0; index < left.item_count; index++) {
                        int found = 0;
                        for (size_t other = 0; other < right.item_count; other++) {
                            if (pia_equal_depth(left.items[index], right.items[other], depth + 1)) { found = 1; break; }
                        }
                        if (!found) return 0;
                    }
                    return 1;
                }
                if (pia_named_is(left, "map")) {
                    for (size_t index = 0; index < left.item_count; index++) {
                        int found = 0;
                        if (left.items[index].item_count < 2) return 0;
                        for (size_t other = 0; other < right.item_count; other++) {
                            if (right.items[other].item_count < 2) continue;
                            if (pia_equal_depth(left.items[index].items[0], right.items[other].items[0], depth + 1)
                                && pia_equal_depth(left.items[index].items[1], right.items[other].items[1], depth + 1)) { found = 1; break; }
                        }
                        if (!found) return 0;
                    }
                    return 1;
                }
            }
            for (size_t index = 0; index < left.item_count; index++) if (!pia_equal_depth(left.items[index], right.items[index], depth + 1)) return 0;
            return 1;
        }
        case P_RECORD: {
            if (left.item_count != right.item_count) return 0;
            {
                const char *lname = left.name == NULL ? "" : left.name;
                const char *rname = right.name == NULL ? "" : right.name;
                if (strcmp(lname, rname) != 0) return 0;
            }
            for (size_t index = 0; index < left.item_count; index++) {
                const char *lname = (left.field_names != NULL && left.field_names[index] != NULL) ? left.field_names[index] : "";
                const char *rname = (right.field_names != NULL && right.field_names[index] != NULL) ? right.field_names[index] : "";
                if (strcmp(lname, rname) != 0) return 0;
                if (!pia_equal_depth(left.items[index], right.items[index], depth + 1)) return 0;
            }
            return 1;
        }
    }
    return 0;
}

int pia_equal(PValue left, PValue right) {
    return pia_equal_depth(left, right, 0);
}

int pia_compare(PValue left, PValue right) {
    if (left.tag == P_INT && right.tag == P_INT) return left.int_value < right.int_value ? -1 : left.int_value > right.int_value;
    if ((left.tag == P_INT || left.tag == P_FLOAT) && (right.tag == P_INT || right.tag == P_FLOAT)) {
        return pia_numeric_compare_values(left, right);
    }
    if (left.tag == P_STR && right.tag == P_STR) {
        size_t shorter = left.len < right.len ? left.len : right.len;
        int ordering = shorter == 0 ? 0 : memcmp(left.data, right.data, shorter);
        if (ordering != 0) return ordering < 0 ? -1 : 1;
        return left.len < right.len ? -1 : left.len > right.len;
    }
    if (left.tag == P_BYTES && right.tag == P_BYTES) {
        size_t shorter = left.len < right.len ? left.len : right.len;
        int ordering = shorter == 0 ? 0 : memcmp(left.data, right.data, shorter);
        if (ordering != 0) return ordering < 0 ? -1 : 1;
        return left.len < right.len ? -1 : left.len > right.len;
    }
    pia_fail("ordering requires ordered operands of matching type");
}

/* Field-index cache: (record name, field name, arity) hash ->
   slot index, validated against the current value's own
   field_names before use, so a collision can only cause a miss,
   never a wrong slot. Entries are plain integers touched only
   atomically (pool workers share the table). */
#define PIA_FIELD_CACHE_SIZE 1024
#define PIA_FIELD_CACHE_MASK (PIA_FIELD_CACHE_SIZE - 1)
#define PIA_FIELD_CACHE_PROBES 8

typedef struct PiaFieldCacheEntry {
    unsigned long long hash;
    int index;
} PiaFieldCacheEntry;

static PiaFieldCacheEntry pia_field_cache[PIA_FIELD_CACHE_SIZE];

static unsigned long long pia_field_cache_hash(PValue value,
                                               const char *field_name) {
    const char *record_name = value.name != NULL ? value.name : "";
    unsigned long long hash = 1469598103934665603ULL;
    const unsigned char *cursor = (const unsigned char *)record_name;
    while (*cursor != '\0') {
        hash ^= *cursor++;
        hash *= 1099511628211ULL;
    }
    hash ^= 0xFFULL;
    hash *= 1099511628211ULL;
    cursor = (const unsigned char *)field_name;
    while (*cursor != '\0') {
        hash ^= *cursor++;
        hash *= 1099511628211ULL;
    }
    hash ^= (unsigned long long)value.item_count + 0x9E3779B97F4A7C15ULL;
    hash *= 1099511628211ULL;
    return hash == 0 ? 1 : hash;
}

static int pia_field_lookup(PValue value, const char *field_name,
                            size_t *index_out) {
    unsigned long long hash = pia_field_cache_hash(value, field_name);
    size_t slot = (size_t)hash & PIA_FIELD_CACHE_MASK;
    for (int probe = 0; probe < PIA_FIELD_CACHE_PROBES; probe++) {
        PiaFieldCacheEntry *entry =
            &pia_field_cache[(slot + (size_t)probe) & PIA_FIELD_CACHE_MASK];
        unsigned long long cached =
            __atomic_load_n(&entry->hash, __ATOMIC_ACQUIRE);
        if (cached == 0) break;
        if (cached == hash) {
            int index = __atomic_load_n(&entry->index, __ATOMIC_ACQUIRE);
            if (index >= 0 && (size_t)index < value.item_count
                && strcmp(value.field_names[index], field_name) == 0) {
                *index_out = (size_t)index;
                return 1;
            }
        }
    }
    return 0;
}

static void pia_field_remember(PValue value, const char *field_name,
                               size_t index) {
    unsigned long long hash = pia_field_cache_hash(value, field_name);
    size_t slot = (size_t)hash & PIA_FIELD_CACHE_MASK;
    for (int probe = 0; probe < PIA_FIELD_CACHE_PROBES; probe++) {
        PiaFieldCacheEntry *entry =
            &pia_field_cache[(slot + (size_t)probe) & PIA_FIELD_CACHE_MASK];
        unsigned long long cached =
            __atomic_load_n(&entry->hash, __ATOMIC_ACQUIRE);
        if (cached == 0 || cached == hash) {
            __atomic_store_n(&entry->index, (int)index, __ATOMIC_RELEASE);
            __atomic_store_n(&entry->hash, hash, __ATOMIC_RELEASE);
            return;
        }
    }
}

PValue pia_field(PValue value, const char *field_name) {
    size_t index = 0;
    if (value.tag != P_RECORD) pia_fail("field access on non-record value");
    if (pia_field_lookup(value, field_name, &index))
        return value.items[index];
    for (index = 0; index < value.item_count; index++) {
        if (strcmp(value.field_names[index], field_name) == 0) {
            pia_field_remember(value, field_name, index);
            return value.items[index];
        }
    }
    pia_fail2("unknown field", field_name);
}

void pia_field_set(PValue value, const char *field_name, PValue replacement) {
    size_t index = 0;
    if (value.tag != P_RECORD) pia_fail("field assignment on non-record value");
    if (pia_field_lookup(value, field_name, &index)) {
        value.items[index] = replacement;
        pia_gc_write_barrier(&value.items[index], sizeof(PValue));
        return;
    }
    for (index = 0; index < value.item_count; index++) {
        if (strcmp(value.field_names[index], field_name) == 0) {
            pia_field_remember(value, field_name, index);
            value.items[index] = replacement;
            pia_gc_write_barrier(&value.items[index], sizeof(PValue));
            return;
        }
    }
    pia_fail2("unknown field", field_name);
}

void pia_index_set(PValue collection, PValue index_value, PValue replacement) {
    if (pia_named_is(collection, "map")) {
        int found = pia_map_find_indexed(collection, index_value);
        if (found < 0) pia_runtime_error("map key not found");
        collection.items[found].items[1] = replacement;
        pia_gc_write_barrier(&collection.items[found].items[1], sizeof(PValue));
        return;
    }
    if (pia_named_is(collection, "set")) pia_fail("set does not support index assignment");
    if (index_value.tag != P_INT) pia_fail("index must be int");
    if (index_value.int_value < 0) pia_runtime_error("index out of bounds");
    if (collection.tag != P_LIST) pia_fail("element assignment requires list");
    if ((unsigned long long)index_value.int_value >= (unsigned long long)collection.item_count) pia_runtime_error("index out of bounds");
    size_t index = (size_t)index_value.int_value;
    collection.items[index] = replacement;
    pia_gc_write_barrier(&collection.items[index], sizeof(PValue));
}

PValue pia_index(PValue collection, PValue index_value) {
    if (pia_named_is(collection, "map")) return pia_map_get(collection, index_value);
    if (index_value.tag != P_INT) pia_fail("index must be int");
    if (index_value.int_value < 0) pia_runtime_error("index out of bounds");
    unsigned long long checked_index = (unsigned long long)index_value.int_value;
    if (collection.tag == P_LIST || collection.tag == P_TUPLE) {
        if (checked_index >= (unsigned long long)collection.item_count) pia_runtime_error("index out of bounds");
        size_t index = (size_t)checked_index;
        return collection.items[index];
    }
    if (collection.tag == P_STR) {
        if (checked_index >= (unsigned long long)collection.len) pia_runtime_error("index out of bounds");
        size_t index = (size_t)checked_index;
        return pia_str_len(collection.data + index, 1);
    }
    if (collection.tag == P_BYTES) {
        if (checked_index >= (unsigned long long)collection.len) pia_runtime_error("index out of bounds");
        size_t index = (size_t)checked_index;
        return pia_int((unsigned char)collection.data[index]);
    }
    pia_fail("indexing requires list/str/bytes");
}

/* Reference to a variable cell: the ref list aliases the cell
   itself (items == cell, one PValue), so deref reads and
   whole-value assignments through the ref (`*r = v`) observe and
   mutate the original variable, and rebinding the variable is
   visible through the ref. Field/index writes already worked
   through shared heap buffers; this closes the whole-value case
   for variables, parameters and module globals. */
PValue pia_ref_cell(PValue *cell) {
    PValue result = pia_make(P_LIST);
    result.name = pia_copy("ref");
    result.item_count = 1;
    result.items = cell;
    return result;
}

PValue pia_deref(PValue reference) {
    if (reference.tag != P_LIST || reference.name == NULL || strcmp(reference.name, "ref") != 0 || reference.item_count != 1)
        pia_fail("deref requires a reference");
    return reference.items[0];
}

PValue pia_set_field(PValue reference, PValue field_name, PValue value) {
    if (field_name.tag != P_STR) pia_fail("field assignment requires a string field name");
    char *name = pia_copy_len(field_name.data == NULL ? "" : field_name.data, field_name.len);
    pia_field_set(pia_deref(reference), name, value);
    return pia_unit();
}

PValue pia_set_index(PValue reference, PValue index_value, PValue value) {
    pia_index_set(pia_deref(reference), index_value, value);
    return pia_unit();
}

PValue pia_set_deref(PValue reference, PValue value) {
    if (reference.tag != P_LIST || reference.name == NULL || strcmp(reference.name, "ref") != 0 || reference.item_count != 1)
        pia_fail("deref assignment requires a reference");
    reference.items[0] = value;
    pia_gc_write_barrier(&reference.items[0], sizeof(PValue));
    return pia_unit();
}

size_t pia_len(PValue value) {
    if (value.tag == P_LIST || value.tag == P_TUPLE || value.tag == P_RECORD || value.tag == P_ENUM || value.tag == P_EXCEPTION) return value.item_count;
    if (value.tag == P_STR || value.tag == P_BYTES) return value.len;
    pia_fail("len requires list/str/bytes/tuple");
}


/* ---- DAP debug support (pia debug adapter) --------------------------
   Enabled only when the debuggee was launched with debug hooks
   (generated C calls pia_debug_stmt per statement) and the
   PIA_DEBUG_SOCK environment variable names the adapter's Unix
   socket. Only the main task hooks (spawned tasks run free).
   Protocol (line-based over the socket):
     debuggee -> adapter: "STOP <file> <line> <function>"
     adapter -> debuggee: "BP <line> <0|1> <path...>",
       "GO" | "CONT" | "STEP" | "QUIT"
   The first statement always stops (step-once armed at connect),
   which is the adapter's synchronization point. */
static int pia_debug_enabled = 0;
static int pia_debug_fd = -1;
static pthread_mutex_t pia_debug_lock = PTHREAD_MUTEX_INITIALIZER;
static pthread_cond_t pia_debug_resume_cond = PTHREAD_COND_INITIALIZER;
static int pia_debug_resume = 0;
static int pia_debug_step_once = 0;
static pthread_once_t pia_debug_once = PTHREAD_ONCE_INIT;

#define PIA_DEBUG_BP_MAX 256
typedef struct PiaDebugBp {
    char *file;
    int line;
    int on;
} PiaDebugBp;
static PiaDebugBp pia_debug_bps[PIA_DEBUG_BP_MAX];
static int pia_debug_bp_count = 0;

static void pia_debug_send_line(const char *line) {
    size_t length = strlen(line);
    size_t sent = 0;
    while (sent < length) {
        ssize_t written = send(pia_debug_fd, line + sent, length - sent, 0);
        if (written <= 0) {
            __atomic_store_n(&pia_debug_enabled, 0, __ATOMIC_RELEASE);
            return;
        }
        sent += (size_t)written;
    }
    (void)send(pia_debug_fd, "\n", 1, 0);
}

static void pia_debug_handle_line(char *buffer) {
    size_t length = strlen(buffer);
    while (length > 0
           && (buffer[length - 1] == '\n' || buffer[length - 1] == '\r'))
        buffer[--length] = '\0';
    pthread_mutex_lock(&pia_debug_lock);
    if (strncmp(buffer, "BP ", 3) == 0) {
        int line = 0;
        int on = 0;
        char *cursor = buffer + 3;
        char *path = NULL;
        /* Format: BP <line> <0|1> <path...> (path may contain spaces) */
        line = (int)strtol(cursor, &cursor, 10);
        on = (int)strtol(cursor, &cursor, 10);
        while (*cursor == ' ') cursor++;
        path = cursor;
        int found = -1;
        for (int index = 0; index < pia_debug_bp_count; index++) {
            if (pia_debug_bps[index].line == line
                && strcmp(pia_debug_bps[index].file, path) == 0) {
                found = index;
                break;
            }
        }
        if (found >= 0) {
            pia_debug_bps[found].on = on;
        } else if (pia_debug_bp_count < PIA_DEBUG_BP_MAX) {
            pia_debug_bps[pia_debug_bp_count].file = strdup(path);
            pia_debug_bps[pia_debug_bp_count].line = line;
            pia_debug_bps[pia_debug_bp_count].on = on;
            pia_debug_bp_count++;
        }
    } else if (strcmp(buffer, "GO") == 0 || strcmp(buffer, "CONT") == 0) {
        pia_debug_step_once = 0;
        pia_debug_resume = 1;
        pthread_cond_broadcast(&pia_debug_resume_cond);
    } else if (strcmp(buffer, "STEP") == 0) {
        pia_debug_step_once = 1;
        pia_debug_resume = 1;
        pthread_cond_broadcast(&pia_debug_resume_cond);
    } else if (strcmp(buffer, "QUIT") == 0) {
        __atomic_store_n(&pia_debug_enabled, 0, __ATOMIC_RELEASE);
        pia_debug_resume = 1;
        pthread_cond_broadcast(&pia_debug_resume_cond);
    }
    pthread_mutex_unlock(&pia_debug_lock);
}

static void *pia_debug_reader(void *argument) {
    (void)argument;
    /* Raw read() only: a stdio stream here would deadlock libc
       exit flushing (the runtime's exit path flushes all streams
       and would block on this thread's fgets lock forever). */
    char buffer[8192];
    size_t have = 0;
    for (;;) {
        ssize_t count = read(pia_debug_fd, buffer + have,
                             sizeof(buffer) - 1 - have);
        char *newline = NULL;
        if (count <= 0) break;
        have += (size_t)count;
        buffer[have] = '\0';
        while ((newline = strchr(buffer, '\n')) != NULL) {
            size_t line_length = (size_t)(newline - buffer);
            char saved = buffer[line_length];
            buffer[line_length] = '\0';
            pia_debug_handle_line(buffer);
            buffer[line_length] = saved;
            size_t consumed = line_length + 1;
            memmove(buffer, buffer + consumed, have - consumed);
            have -= consumed;
            buffer[have] = '\0';
        }
        if (have >= sizeof(buffer) - 1) have = 0;
    }
    /* Adapter went away: run free. */
    pthread_mutex_lock(&pia_debug_lock);
    __atomic_store_n(&pia_debug_enabled, 0, __ATOMIC_RELEASE);
    pia_debug_resume = 1;
    pthread_cond_broadcast(&pia_debug_resume_cond);
    pthread_mutex_unlock(&pia_debug_lock);
    return NULL;
}

static void pia_debug_init_once(void) {
    const char *path = getenv("PIA_DEBUG_SOCK");
    struct sockaddr_un address;
    pthread_t reader;
    if (path == NULL || path[0] == '\0') return;
    pia_debug_fd = socket(AF_UNIX, SOCK_STREAM, 0);
    if (pia_debug_fd < 0) return;
    memset(&address, 0, sizeof(address));
    address.sun_family = AF_UNIX;
    if (strlen(path) >= sizeof(address.sun_path)) {
        close(pia_debug_fd);
        pia_debug_fd = -1;
        return;
    }
    strcpy(address.sun_path, path);
    if (connect(pia_debug_fd, (struct sockaddr *)&address,
                sizeof(address))
        != 0) {
        close(pia_debug_fd);
        pia_debug_fd = -1;
        return;
    }
    __atomic_store_n(&pia_debug_enabled, 1, __ATOMIC_RELEASE);
    pia_debug_step_once = 1;
    if (pthread_create(&reader, NULL, pia_debug_reader, NULL) == 0)
        (void)pthread_detach(reader);
    else {
        __atomic_store_n(&pia_debug_enabled, 0, __ATOMIC_RELEASE);
        close(pia_debug_fd);
        pia_debug_fd = -1;
    }
}

void pia_debug_stmt(const char *file, int line, const char *function_name) {
    char message[4096];
    int hit = 0;
    pthread_once(&pia_debug_once, pia_debug_init_once);
    if (!__atomic_load_n(&pia_debug_enabled, __ATOMIC_ACQUIRE)) return;
    if (pia_current_task != (size_t)-1) return;
    pthread_mutex_lock(&pia_debug_lock);
    if (!__atomic_load_n(&pia_debug_enabled, __ATOMIC_ACQUIRE)) {
        pthread_mutex_unlock(&pia_debug_lock);
        return;
    }
    if (pia_debug_step_once) hit = 1;
    if (!hit) {
        for (int index = 0; index < pia_debug_bp_count; index++) {
            if (pia_debug_bps[index].on
                && pia_debug_bps[index].line == line
                && strcmp(pia_debug_bps[index].file, file) == 0) {
                hit = 1;
                break;
            }
        }
    }
    if (!hit) {
        pthread_mutex_unlock(&pia_debug_lock);
        return;
    }
    pia_debug_step_once = 0;
    pia_debug_resume = 0;
    snprintf(message, sizeof(message), "STOP %s %d %s", file, line,
             function_name != NULL ? function_name : "");
    pia_debug_send_line(message);
    while (!pia_debug_resume && __atomic_load_n(&pia_debug_enabled, __ATOMIC_ACQUIRE))
        pthread_cond_wait(&pia_debug_resume_cond, &pia_debug_lock);
    pthread_mutex_unlock(&pia_debug_lock);
}
