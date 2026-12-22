#ifndef PIA_RUNTIME_INTERNAL_H
#define PIA_RUNTIME_INTERNAL_H

#include "pia_runtime.h"

/* Internal helpers shared between pia_runtime.c and pia_runtime_gc.c.
   Not part of the installed public runtime surface. */
size_t pia_checked_size_add(size_t left, size_t right);
size_t pia_checked_size_mul(size_t left, size_t right);
char *pia_copy_len(const char *data, size_t len);
char *pia_copy(const char *data);
PValue pia_make(PiaTag tag);
/* Number of spawned worker threads currently running, maintained by
   the task runtime; the collector defers while nonzero because it
   can only scan the main thread's stack. */
extern int pia_gc_workers_active;
/* Stop-the-world worker registry: spawned threads register their
   stack ranges so the collector can park them at safepoints and
   scan their stacks while they are parked or blocked. */
void pia_gc_register_worker(void);
void pia_gc_unregister_worker(void);
void pia_gc_worker_blocked(int blocked);
void pia_task_check_cancel(void);
int pia_tasks_wait_all_done(int max_attempts);
/* TLS critical-section depth: the preemption signal handler
   refuses to unwind while > 0 (runtime mutexes, malloc, GC and
   park locks); the next safepoint is the backstop there. */
void pia_preempt_restore_handler(void);
void pia_gc_restore_signals(void);
void pia_enter_critical(void);
void pia_exit_critical(void);
size_t pia_len(PValue value);

typedef struct {
    char *data;
    size_t len;
    size_t capacity;
} PiaBuf;

void pia_buf_init(PiaBuf *buffer);
void pia_buf_grow(PiaBuf *buffer, size_t extra);
void pia_buf_add_len(PiaBuf *buffer, const char *data, size_t len);
void pia_buf_add(PiaBuf *buffer, const char *data);
void pia_buf_char(PiaBuf *buffer, char value);
void pia_buf_int(PiaBuf *buffer, long long value);
void pia_buf_float(PiaBuf *buffer, double value);
PValue pia_buf_to_str(PiaBuf *buffer);
PValue pia_buf_to_bytes(PiaBuf *buffer);

#endif
