#ifndef PIA_RUNTIME_INTERNAL_H
#define PIA_RUNTIME_INTERNAL_H

#include "pia_runtime.h"

/* Internal helpers shared between pia_runtime.c and pia_runtime_gc.c.
   Not part of the installed public runtime surface. */
/* Structural traversals (hash/equal/render/serialize/clone) fail
   catchably beyond this nesting depth instead of overflowing the
   C stack on cyclic or programmatically over-nested values. */
#define PIA_MAX_VALUE_DEPTH 512

/* Internal-only exports (kept out of pia_runtime.h: no compiler
   emitter or generated code references them). */
void pia_gc_free(void *memory);
void *pia_xrealloc(void *pointer, size_t size);
PIA_NORETURN void pia_fail2(const char *message, const char *detail);
PValue pia_str_len(const char *data, size_t len);
PValue pia_map_get(PValue collection, PValue key);
int pia_map_contains(PValue collection, PValue key);
int pia_set_contains_indexed(PValue collection, PValue key);
PValue pia_runtime_error(const char *message);

/* Shared across the pia_runtime*.c translation units (core helpers
   live in pia_runtime.c; the rest in their domain files). */
#define PIA_MAX_READ_FILE_BYTES ((size_t)64 * 1024 * 1024)
PValue pia_ok_value(PValue value);
PValue pia_err_value(PValue value);
PValue pia_some_value(PValue value);
PValue pia_none_value(void);
void pia_require_cstr(PValue value, const char *operation);
PValue pia_errno_error(int error_number);
void *pia_dlopen_fallback(const char *first, const char *second);
void pia_require_grant(const char *verb, PValue scope);
void pia_require_str(PValue value, const char *operation);
int pia_contains_byte(const char *data, size_t len, char needle);
int pia_contains_pair(const char *data, size_t len, char first,
                      char second);
int pia_fill_random(unsigned char *out, size_t len);
PValue pia_invalid_socket(void);
int pia_net_unregister_and_close(int fd);
int pia_net_port_of(PValue value, const char *operation, int allow_zero);
PValue pia_tcp_connect_inner(PValue host, PValue port_value,
                             int enforce_grant);
PValue pia_tcp_listen_inner(PValue host, PValue port_value,
                            int enforce_grant);

size_t pia_checked_size_add(size_t left, size_t right);
size_t pia_checked_size_mul(size_t left, size_t right);
char *pia_copy_len(const char *data, size_t len);
char *pia_copy(const char *data);
PValue pia_make(PiaTag tag);
/* Number of spawned worker threads currently running, maintained by
   the task runtime; the collector snapshots their stacks/registers
   at cycle start while nonzero. */
extern int pia_gc_workers_active;
/* Worker registry: spawned threads register their stack ranges so
   the collector can signal them for register capture at cycle
   start and seed their stacks while they keep running. */
void pia_gc_register_worker(void);
void pia_gc_unregister_worker(void);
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
/* Consumes buffer->data (ownership transferred; do not free or
   reuse the buffer afterwards). */
PValue pia_buf_to_str(PiaBuf *buffer);
PValue pia_buf_to_bytes(PiaBuf *buffer);

#endif
