#define _GNU_SOURCE 1

#include "pia_runtime.h"
#include "pia_runtime_internal.h"
#include <errno.h>
#include <limits.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <arpa/inet.h>
#include <fcntl.h>
#include <netdb.h>
#include <poll.h>
#include <pthread.h>
#include <sys/socket.h>
#include <sys/stat.h>
#include <sys/types.h>
#include <dirent.h>
#include <dlfcn.h>
#include <signal.h>
#include <sys/wait.h>
#include <unistd.h>



/* Minimal backtrace for fatal runtime failures: generated Pia
   functions (linked with -rdynamic) are shown by qualified name.
   Best effort only — any failure to resolve symbols just yields a
   shorter (or empty) trace; the process is exiting regardless. */
#if defined(__linux__)
#include <execinfo.h>
static void pia_print_backtrace(void) {
    void *frames[24];
    int count = backtrace(frames, 24);
    if (count <= 2) return;
    char **symbols = backtrace_symbols(frames, count);
    if (symbols == NULL) return;
    int shown = 0;
    for (int index = 2; index < count && shown < 12; index++) {
        const char *open = strchr(symbols[index], '(');
        if (open == NULL) continue;
        const char *plus = strchr(open + 1, '+');
        if (plus == NULL || plus <= open + 1) continue;
        size_t length = (size_t)(plus - (open + 1));
        char name[256];
        if (length >= sizeof(name)) length = sizeof(name) - 1;
        memcpy(name, open + 1, length);
        name[length] = '\0';
        const char *prefix = NULL;
        if (strncmp(name, "pia_fnptr_", 10) == 0) prefix = name + 10;
        else if (strncmp(name, "pia_fn_", 7) == 0) prefix = name + 7;
        else if (strcmp(name, "main") != 0) continue;
        else prefix = name;
        char rendered[256];
        size_t out = 0;
        for (size_t at = 0; prefix[at] != '\0' && out + 2 < sizeof(rendered); at++) {
            if (strncmp(prefix + at, "__mono_", 7) == 0) break;
            if (prefix[at] == '_' && prefix[at + 1] == '_') {
                rendered[out++] = ':';
                rendered[out++] = ':';
                at++;
            } else {
                rendered[out++] = prefix[at];
            }
        }
        rendered[out] = '\0';
        if (shown == 0) fprintf(stderr, "backtrace:\n");
        fprintf(stderr, "  #%d %s\n", shown++, rendered);
    }
    free(symbols);
}
#else
static void pia_print_backtrace(void) {
}
#endif

const int pia_runtime_abi_version = PIA_RUNTIME_ABI_VERSION;

void pia_fail(const char *message) {
    fprintf(stderr, "pia runtime error: %s\n", message);
    pia_print_backtrace();
    exit(1);
}

void pia_fail2(const char *message, const char *detail) {
    fprintf(stderr, "pia runtime error: %s: %s\n", message, detail);
    pia_print_backtrace();
    exit(1);
}

static void *pia_dlopen_fallback(const char *first, const char *second) {
    void *handle = dlopen(first, RTLD_LAZY);
    if (handle == NULL) handle = dlopen(second, RTLD_LAZY);
    return handle;
}

/* Host-configured runtime grants (see the Dynamic privilege grants
   section near pia_has_grant). Defined below; gated primitives call
   this before performing the operation. */
static void pia_require_grant(const char *verb, PValue scope);

static PValue pia_print_to(FILE *stream, PValue value, int flush_first) {
    if (flush_first) (void)fflush(stdout);
    if (value.tag == P_STR || value.tag == P_BYTES) {
        if (value.len) fwrite(value.data, 1, value.len, stream);
    } else {
        PValue rendered = pia_to_str(value);
        if (rendered.len) fwrite(rendered.data, 1, rendered.len, stream);
    }
    fputc('\n', stream);
    if (stream == stderr) (void)fflush(stderr);
    return pia_unit();
}

PValue pia_print(PValue value) {
    return pia_print_to(stdout, value, 0);
}

/* The authorized secret sink writes to stderr, never to the stdout
   data plane: public output (`print`) stays separable from audit
   logs by stream, mirroring the sink distinction in the checker. */
PValue pia_secure_log(PValue value) {
    return pia_print_to(stderr, value, 0);
}

/* Public diagnostic output on stderr: same confidential-sink rules
   as `print` (enforced in the checker), separate stream so errors
   stay visible when stdout is redirected. */
PValue pia_eprint(PValue value) {
    return pia_print_to(stderr, value, 1);
}

PValue pia_len_value(PValue value) { return pia_int((long long)pia_len(value)); }
static PValue pia_ok_value(PValue value) {
    PValue items[1] = { value };
    return pia_enum_new("Ok", 1, items);
}

static PValue pia_err_value(PValue value) {
    PValue items[1] = { value };
    return pia_enum_new("Err", 1, items);
}

static PValue pia_some_value(PValue value) {
    PValue items[1] = { value };
    return pia_enum_new("Some", 1, items);
}

static PValue pia_none_value(void) { return pia_enum_new("None", 0, NULL); }

static void pia_require_cstr(PValue value, const char *operation) {
    if (value.tag != P_STR) pia_fail2(operation, "requires str");
    if (value.len != 0 && memchr(value.data, '\0', value.len) != NULL)
        pia_fail2(operation, "embedded NUL in string");
}

static PValue pia_errno_error(int error_number) {
    const char *message = error_number != 0 ? strerror(error_number) : NULL;
    return pia_err_value(pia_str(message != NULL ? message : "unknown error"));
}

/* Reading is bounded so a hostile or mistaken path cannot exhaust
   memory before the allocation checks abort the process. */
#define PIA_MAX_READ_FILE_BYTES ((size_t)64 * 1024 * 1024)

/* Shared bounded reader for pia_read_file / pia_read_file_bytes
   (the latter defined below with the other fs primitives, hence
   the forward declaration). Invalid paths are Err, never a
   truncated open. Staging buffer is released on error paths. */
static PValue pia_read_file_impl(PValue path, int as_bytes);
PValue pia_read_file(PValue path) {
    return pia_read_file_impl(path, 0);
}

PValue pia_read_file_chunks(PValue path, PValue chunk_size) {
    pia_require_grant("filesystem.read", path);
    pia_require_cstr(path, "read_chunks");
    if (chunk_size.tag != P_INT || chunk_size.int_value <= 0) {
        pia_fail("read_chunks requires positive integer chunk size");
    }
    size_t size = (size_t)chunk_size.int_value;
    if (size > PIA_MAX_READ_FILE_BYTES) {
        return pia_err_value(pia_str("chunk size too large"));
    }
    FILE *file = fopen(path.data, "rb");
    if (file == NULL) return pia_errno_error(errno);
    PValue *chunks = NULL;
    size_t count = 0;
    size_t capacity = 16;
    size_t total = 0;
    chunks = (PValue *)pia_xmalloc(
        pia_checked_size_mul(sizeof(PValue), capacity));
    char *buf = (char *)pia_xmalloc(size);
    size_t n = 0;
    while ((n = fread(buf, 1, size, file)) > 0) {
        total += n;
        if (total > PIA_MAX_READ_FILE_BYTES) {
            pia_gc_free(buf);
            pia_gc_free(chunks);
            (void)fclose(file);
            return pia_err_value(pia_str("file too large"));
        }
        if (count >= capacity) {
            capacity = pia_checked_size_add(capacity, capacity);
            chunks = (PValue *)pia_xrealloc(
                chunks, pia_checked_size_mul(sizeof(PValue), capacity));
        }
        chunks[count++] = pia_str_len(buf, n);
    }
    int error_number = ferror(file) ? errno : 0;
    (void)fclose(file);
    pia_gc_free(buf);
    if (error_number != 0) {
        pia_gc_free(chunks);
        return pia_errno_error(error_number);
    }
    PValue list_val = pia_list(count, chunks);
    pia_gc_free(chunks);
    return pia_ok_value(list_val);
}

static PValue pia_write_file_impl(PValue path, PValue content, const char *mode);
PValue pia_write_file(PValue path, PValue content) {
    return pia_write_file_impl(path, content, "wb");
}

/* Filesystem queries and mutations behind std_fs. Paths with an
   embedded NUL cannot name a file: boolean queries answer false
   and fallible operations return Err, never a truncated path. */
static int pia_path_usable(PValue path) {
    return path.tag == P_STR
        && (path.len == 0 || memchr(path.data, '\0', path.len) == NULL);
}

PValue pia_file_exists(PValue path) {
    pia_require_grant("filesystem.read", path);
    struct stat info;
    return pia_bool(pia_path_usable(path) && stat(path.data, &info) == 0);
}

PValue pia_is_dir(PValue path) {
    pia_require_grant("filesystem.read", path);
    struct stat info;
    return pia_bool(pia_path_usable(path) && stat(path.data, &info) == 0 && S_ISDIR(info.st_mode));
}

PValue pia_list_dir(PValue path) {
    pia_require_grant("filesystem.read", path);
    if (!pia_path_usable(path)) return pia_err_value(pia_str("invalid path"));
    DIR *dir = opendir(path.data);
    if (dir == NULL) return pia_errno_error(errno);
    PValue *items = NULL;
    size_t count = 0;
    size_t capacity = 0;
    struct dirent *entry;
    errno = 0;
    while ((entry = readdir(dir)) != NULL) {
        if (strcmp(entry->d_name, ".") == 0 || strcmp(entry->d_name, "..") == 0) {
            errno = 0;
            continue;
        }
        if (count == capacity) {
            capacity = capacity == 0 ? 8 : pia_checked_size_add(capacity, capacity);
            items = (PValue *)pia_xrealloc(items, pia_checked_size_mul(sizeof(PValue), capacity));
        }
        items[count++] = pia_str(entry->d_name);
        errno = 0;
    }
    int read_error = errno;
    (void)closedir(dir);
    if (read_error != 0) {
        if (items != NULL) pia_gc_free(items);
        return pia_errno_error(read_error);
    }
    if (items == NULL) items = (PValue *)pia_xmalloc(sizeof(PValue));
    /* No barrier here: pia_list copies into a fresh array and
       barriers that copy; the staging array is covered by the
       conservative stack scan while it is live. */
    {
        PValue result = pia_list(count, items);
        pia_gc_free(items);
        return pia_ok_value(result);
    }
}

PValue pia_make_dir(PValue path) {
    pia_require_grant("filesystem.write", path);
    if (!pia_path_usable(path)) return pia_err_value(pia_str("invalid path"));
    if (mkdir(path.data, 0777) != 0) return pia_errno_error(errno);
    return pia_ok_value(pia_unit());
}

PValue pia_remove_path(PValue path) {
    pia_require_grant("filesystem.write", path);
    if (!pia_path_usable(path)) return pia_err_value(pia_str("invalid path"));
    if (remove(path.data) != 0) return pia_errno_error(errno);
    return pia_ok_value(pia_unit());
}

PValue pia_rename_path(PValue from, PValue to) {
    pia_require_grant("filesystem.write", from);
    pia_require_grant("filesystem.write", to);
    if (!pia_path_usable(from) || !pia_path_usable(to))
        return pia_err_value(pia_str("invalid path"));
    if (rename(from.data, to.data) != 0) return pia_errno_error(errno);
    return pia_ok_value(pia_unit());
}

static PValue pia_write_file_impl(PValue path, PValue content, const char *mode) {
    pia_require_grant("filesystem.write", path);
    if (!pia_path_usable(path)) return pia_err_value(pia_str("invalid path"));
    if (content.tag != P_STR) pia_fail("write_file requires str content");
    FILE *file = fopen(path.data, mode);
    if (file == NULL) return pia_errno_error(errno);
    if (content.len != 0 && fwrite(content.data, 1, content.len, file) != content.len) {
        int error_number = errno;
        (void)fclose(file);
        return pia_errno_error(error_number);
    }
    if (fclose(file) != 0) return pia_errno_error(errno);
    return pia_ok_value(pia_unit());
}

PValue pia_append_file(PValue path, PValue content) {
    return pia_write_file_impl(path, content, "ab");
}

static PValue pia_read_file_impl(PValue path, int as_bytes) {
    pia_require_grant("filesystem.read", path);
    if (!pia_path_usable(path)) return pia_err_value(pia_str("invalid path"));
    FILE *file = fopen(path.data, "rb");
    if (file == NULL) return pia_errno_error(errno);
    PiaBuf buffer;
    pia_buf_init(&buffer);
    char chunk[4096];
    size_t count = 0;
    while ((count = fread(chunk, 1, sizeof(chunk), file)) > 0) {
        if (buffer.len + count > PIA_MAX_READ_FILE_BYTES) {
            (void)fclose(file);
            if (buffer.data != NULL) pia_gc_free(buffer.data);
            return pia_err_value(pia_str("file too large"));
        }
        pia_buf_add_len(&buffer, chunk, count);
    }
    if (ferror(file)) {
        int error_number = errno;
        (void)fclose(file);
        if (buffer.data != NULL) pia_gc_free(buffer.data);
        return pia_errno_error(error_number);
    }
    (void)fclose(file);
    return pia_ok_value(as_bytes ? pia_buf_to_bytes(&buffer)
                                  : pia_buf_to_str(&buffer));
}

PValue pia_read_file_bytes(PValue path) {
    return pia_read_file_impl(path, 1);
}

PValue pia_file_stat(PValue path) {
    pia_require_grant("filesystem.read", path);
    if (!pia_path_usable(path)) return pia_err_value(pia_str("invalid path"));
    struct stat info;
    if (stat(path.data, &info) != 0) return pia_errno_error(errno);
    const char *field_names[3] = { "size", "is_dir", "modified_unix_ms" };
    PValue items[3];
    items[0] = pia_int((long long)info.st_size);
    items[1] = pia_bool(S_ISDIR(info.st_mode) ? 1 : 0);
    items[2] = pia_int((long long)info.st_mtime * 1000LL + (long long)(info.st_mtim.tv_nsec / 1000000L));
    return pia_ok_value(pia_record_new("FileInfo", 3, field_names, items));
}

PValue pia_get_env(PValue name) {
    pia_require_grant("env.read", name);
    pia_require_cstr(name, "get_env");
    if (name.len == 0) return pia_none_value();
    const char *value = getenv(name.data);
    if (value == NULL) return pia_none_value();
    return pia_some_value(pia_str(value));
}

PValue pia_now(void) { return pia_int((long long)time(NULL)); }

PValue pia_now_monotonic_ms(void) {
    struct timespec reading;
    if (clock_gettime(CLOCK_MONOTONIC, &reading) != 0) pia_fail("clock_gettime failed");
    return pia_int((long long)reading.tv_sec * 1000LL + (long long)(reading.tv_nsec / 1000000L));
}

PValue pia_sleep_ms(PValue value) {
    if (value.tag != P_INT) pia_fail("sleep_ms requires int milliseconds");
    long long milliseconds = value.int_value < 0 ? 0 : value.int_value;
    struct timespec remaining;
    remaining.tv_sec = (time_t)(milliseconds / 1000LL);
    remaining.tv_nsec = (long)((milliseconds % 1000LL) * 1000000LL);
    while (nanosleep(&remaining, &remaining) != 0 && errno == EINTR) {
        pia_task_check_cancel();
    }
    return pia_unit();
}

static int pia_fill_random(unsigned char *out, size_t len) {
    FILE *source = fopen("/dev/urandom", "rb");
    size_t got = 0;
    if (source == NULL) return 0;
    while (got < len) {
        size_t count = fread(out + got, 1, len - got, source);
        if (count == 0) {
            (void)fclose(source);
            return 0;
        }
        got += count;
    }
    (void)fclose(source);
    return 1;
}

static unsigned long long pia_random_u64(void) {
    /* Fail closed: when no operating-system randomness source is
       available the `rng` capability must not silently degrade to a
       predictable PRNG (time/clock-seeded `rand()`), whose output an
       attacker who knows roughly when the process started can
       reconstruct. */
    unsigned char bytes[8];
    if (!pia_fill_random(bytes, sizeof(bytes)))
        pia_fail("no OS randomness source available");
    unsigned long long value = 0;
    size_t index = 0;
    for (index = 0; index < sizeof(bytes); index++)
        value = (value << 8) | (unsigned long long)bytes[index];
    return value;
}

PValue pia_random_int(PValue minimum_value, PValue maximum_value) {
    if (minimum_value.tag != P_INT || maximum_value.tag != P_INT)
        pia_fail("random_int requires int bounds");
    long long minimum = minimum_value.int_value;
    long long maximum = maximum_value.int_value;
    if (minimum > maximum) pia_fail("random_int requires min <= max");
    unsigned long long range =
        (unsigned long long)maximum - (unsigned long long)minimum + 1ULL;
    if (range == 0) return pia_int((long long)pia_random_u64());
    unsigned long long limit = (0ULL - range) % range;
    unsigned long long candidate = 0;
    do {
        candidate = pia_random_u64();
    } while (candidate < limit);
    unsigned long long result_bits = (unsigned long long)minimum + candidate % range;
    return pia_int((long long)result_bits);
}

/* TCP primitives behind `std_net`. Descriptors are plain ints at this
   layer; the runtime tracks the sockets it opened so a stale or forged
   descriptor is an `Err`, not an operation on an unrelated descriptor
   the process may have opened since. Expected network failures are
   `Err(strerror)`, never process aborts. */
#define PIA_NET_MAX_FDS 1024
#define PIA_NET_CONNECT_TIMEOUT_MS 10000
#define PIA_NET_IO_TIMEOUT_SECONDS 30

static int pia_net_fds[PIA_NET_MAX_FDS];
static size_t pia_net_fd_count = 0;
/* Sockets may be opened, used, and closed from spawned threads while the
   main thread does the same; unsynchronized updates to the table would
   lose registrations and later report live sockets as invalid. */
static pthread_mutex_t pia_net_lock = PTHREAD_MUTEX_INITIALIZER;

static int pia_net_contains(int fd) {
    int found = 0;
    size_t index = 0;
    pthread_mutex_lock(&pia_net_lock);
    for (index = 0; index < pia_net_fd_count; index++) {
        if (pia_net_fds[index] == fd) found = 1;
    }
    pthread_mutex_unlock(&pia_net_lock);
    return found;
}

static int pia_net_register(int fd) {
    int registered = 0;
    pthread_mutex_lock(&pia_net_lock);
    if (pia_net_fd_count < PIA_NET_MAX_FDS) {
        pia_net_fds[pia_net_fd_count] = fd;
        pia_net_fd_count++;
        registered = 1;
    }
    pthread_mutex_unlock(&pia_net_lock);
    return registered;
}

/* Remove and close while holding the table lock: a concurrent
   connect/accept cannot reuse the fd number between unregister
   and close and then have the closer kill the new socket. */
static int pia_net_unregister_and_close(int fd) {
    size_t index = 0;
    int result = 0;
    int saved_errno = 0;
    pthread_mutex_lock(&pia_net_lock);
    for (index = 0; index < pia_net_fd_count; index++) {
        if (pia_net_fds[index] == fd) {
            pia_net_fds[index] = pia_net_fds[pia_net_fd_count - 1];
            pia_net_fd_count--;
            break;
        }
    }
    result = close(fd);
    saved_errno = errno;
    pthread_mutex_unlock(&pia_net_lock);
    errno = saved_errno;
    return result;
}

static PValue pia_invalid_socket(void) {
    return pia_err_value(pia_str("invalid socket"));
}

static void pia_net_set_timeouts(int fd) {
    struct timeval timeout;
    timeout.tv_sec = PIA_NET_IO_TIMEOUT_SECONDS;
    timeout.tv_usec = 0;
    (void)setsockopt(fd, SOL_SOCKET, SO_RCVTIMEO, &timeout, sizeof(timeout));
    (void)setsockopt(fd, SOL_SOCKET, SO_SNDTIMEO, &timeout, sizeof(timeout));
}

static int pia_net_fd_of(PValue value, const char *operation) {
    if (value.tag != P_INT) pia_fail2(operation, "requires int socket");
    if (value.int_value < 0 || value.int_value > INT_MAX)
        pia_fail2(operation, "socket fd out of range");
    return (int)value.int_value;
}

static int pia_net_port_of(PValue value, const char *operation,
                           int allow_zero) {
    if (value.tag != P_INT) pia_fail2(operation, "requires int port");
    if (value.int_value < (allow_zero ? 0 : 1) || value.int_value > 65535)
        return -1;
    return (int)value.int_value;
}

static int pia_sockaddr_set_port(struct sockaddr *address, int port) {
    if (address->sa_family == AF_INET) {
        struct sockaddr_in *ipv4 = (struct sockaddr_in *)address;
        ipv4->sin_port = htons((unsigned short)port);
        return 1;
    }
    if (address->sa_family == AF_INET6) {
        struct sockaddr_in6 *ipv6 = (struct sockaddr_in6 *)address;
        ipv6->sin6_port = htons((unsigned short)port);
        return 1;
    }
    return 0;
}

static long long pia_net_now_ms(void) {
    struct timespec now;
    (void)clock_gettime(CLOCK_MONOTONIC, &now);
    return (long long)now.tv_sec * 1000 + now.tv_nsec / 1000000;
}

/* Connect with a bounded wait: a blocking connect to a filtered host
   would otherwise hang for the kernel's SYN retransmit budget. */
static int pia_net_connect_wait(int fd, struct sockaddr *address,
                                socklen_t address_len) {
    int flags = fcntl(fd, F_GETFL, 0);
    if (flags < 0) return errno;
    if (fcntl(fd, F_SETFL, flags | O_NONBLOCK) < 0) return errno;
    if (connect(fd, address, address_len) == 0) {
        if (fcntl(fd, F_SETFL, flags & ~O_NONBLOCK) < 0) return errno;
        return 0;
    }
    if (errno != EINPROGRESS) return errno;
    {
        /* Deadline-based wait: EINTR retries must not restart the
           full timeout (repeated preemption signals would otherwise
           extend the connect without bound). */
        struct pollfd waiting;
        int polled = 0;
        long long deadline = pia_net_now_ms() + PIA_NET_CONNECT_TIMEOUT_MS;
        waiting.fd = fd;
        waiting.events = POLLOUT;
        waiting.revents = 0;
        for (;;) {
            long long remaining = deadline - pia_net_now_ms();
            if (remaining <= 0) return ETIMEDOUT;
            polled = poll(&waiting, 1, (int)remaining);
            if (polled < 0 && errno == EINTR) {
                pia_task_check_cancel();
                continue;
            }
            break;
        }
        if (polled == 0) return ETIMEDOUT;
        if (polled < 0) return errno;
    }
    {
        int socket_error = 0;
        socklen_t error_len = sizeof(socket_error);
        if (getsockopt(fd, SOL_SOCKET, SO_ERROR, &socket_error,
                       &error_len) < 0)
            return errno;
        if (socket_error != 0) return socket_error;
    }
    if (fcntl(fd, F_SETFL, flags & ~O_NONBLOCK) < 0) return errno;
    return 0;
}

static PValue pia_tcp_connect_inner(PValue host, PValue port_value,
                                     int enforce_grant) {
    int port = pia_net_port_of(port_value, "tcp_connect", 0);
    struct addrinfo hints;
    struct addrinfo *addresses = NULL;
    struct addrinfo *current = NULL;
    int last_error = EINVAL;
    pia_require_cstr(host, "tcp_connect");
    if (enforce_grant) pia_require_grant("net.connect", host);
    if (port < 0) return pia_err_value(pia_str("invalid port"));
    memset(&hints, 0, sizeof(hints));
    hints.ai_family = AF_UNSPEC;
    hints.ai_socktype = SOCK_STREAM;
    if (getaddrinfo(host.data, NULL, &hints, &addresses) != 0) {
        return pia_err_value(pia_str("cannot resolve host"));
    }
    for (current = addresses; current != NULL; current = current->ai_next) {
        int fd = socket(current->ai_family, current->ai_socktype,
                        current->ai_protocol);
        if (fd < 0) {
            last_error = errno;
            continue;
        }
        if (!pia_sockaddr_set_port(current->ai_addr, port)) {
            last_error = EAFNOSUPPORT;
            (void)close(fd);
            continue;
        }
        last_error =
            pia_net_connect_wait(fd, current->ai_addr, current->ai_addrlen);
        if (last_error == 0) {
            pia_net_set_timeouts(fd);
            if (!pia_net_register(fd)) {
                (void)close(fd);
                freeaddrinfo(addresses);
                return pia_err_value(pia_str("too many open sockets"));
            }
            freeaddrinfo(addresses);
            return pia_ok_value(pia_int(fd));
        }
        (void)close(fd);
    }
    freeaddrinfo(addresses);
    return pia_errno_error(last_error);
}

PValue pia_tcp_connect(PValue host, PValue port_value) {
    return pia_tcp_connect_inner(host, port_value, 1);
}

static PValue pia_tcp_listen_inner(PValue host, PValue port_value,
                                   int enforce_grant) {
    if (enforce_grant) pia_require_grant("net.listen", host);
    int port = pia_net_port_of(port_value, "tcp_listen", 1);
    struct addrinfo hints;
    struct addrinfo *addresses = NULL;
    struct addrinfo *current = NULL;
    int last_error = EINVAL;
    pia_require_cstr(host, "tcp_listen");
    if (port < 0) return pia_err_value(pia_str("invalid port"));
    memset(&hints, 0, sizeof(hints));
    hints.ai_family = AF_UNSPEC;
    hints.ai_socktype = SOCK_STREAM;
    hints.ai_flags = AI_PASSIVE;
    {
        char service[16];
        snprintf(service, sizeof(service), "%d", port);
        if (getaddrinfo(host.len == 0 ? NULL : host.data, service, &hints,
                        &addresses) != 0) {
            return pia_err_value(pia_str("cannot resolve host"));
        }
    }
    for (current = addresses; current != NULL; current = current->ai_next) {
        int enabled = 1;
        int fd = socket(current->ai_family, current->ai_socktype,
                        current->ai_protocol);
        if (fd < 0) {
            last_error = errno;
            continue;
        }
        (void)setsockopt(fd, SOL_SOCKET, SO_REUSEADDR, &enabled,
                         sizeof(enabled));
        if (!pia_sockaddr_set_port(current->ai_addr, port)) {
            last_error = EAFNOSUPPORT;
            (void)close(fd);
            continue;
        }
        if (bind(fd, current->ai_addr, current->ai_addrlen) < 0) {
            last_error = errno;
            (void)close(fd);
            continue;
        }
        if (listen(fd, 16) < 0) {
            last_error = errno;
            (void)close(fd);
            continue;
        }
        pia_net_set_timeouts(fd);
        if (!pia_net_register(fd)) {
            (void)close(fd);
            freeaddrinfo(addresses);
            return pia_err_value(pia_str("too many open sockets"));
        }
        freeaddrinfo(addresses);
        return pia_ok_value(pia_int(fd));
    }
    freeaddrinfo(addresses);
    return pia_errno_error(last_error);
}

PValue pia_tcp_listen(PValue host, PValue port_value) {
    return pia_tcp_listen_inner(host, port_value, 1);
}

PValue pia_tcp_accept(PValue fd_value) {
    int fd = pia_net_fd_of(fd_value, "tcp_accept");
    int accepted = 0;
    if (!pia_net_contains(fd)) return pia_invalid_socket();
    do {
        accepted = accept(fd, NULL, NULL);
    } while (accepted < 0 && errno == EINTR);
    if (accepted < 0) return pia_errno_error(errno);
    pia_net_set_timeouts(accepted);
    if (!pia_net_register(accepted)) {
        (void)close(accepted);
        return pia_err_value(pia_str("too many open sockets"));
    }
    return pia_ok_value(pia_int(accepted));
}

PValue pia_tcp_send(PValue fd_value, PValue data) {
    int fd = pia_net_fd_of(fd_value, "tcp_send");
    size_t sent = 0;
#ifdef MSG_NOSIGNAL
    const int flags = MSG_NOSIGNAL;
#else
    const int flags = 0;
#endif
    if (!pia_net_contains(fd)) return pia_invalid_socket();
    if (data.tag != P_STR) pia_fail("tcp_send requires str data");
    if (data.len == 0) return pia_ok_value(pia_int(0));
    do {
        ssize_t count = send(fd, data.data + sent, data.len - sent, flags);
        if (count < 0) {
            if (errno == EINTR) continue;
            if (sent > 0) return pia_ok_value(pia_int((long long)sent));
            return pia_errno_error(errno);
        }
        if (count == 0) break;
        sent += (size_t)count;
    } while (sent < data.len);
    return pia_ok_value(pia_int((long long)sent));
}

PValue pia_tcp_recv(PValue fd_value, PValue max_bytes_value) {
    int fd = pia_net_fd_of(fd_value, "tcp_recv");
    char buffer[65536];
    size_t requested = 0;
    ssize_t count = 0;
    if (!pia_net_contains(fd)) return pia_invalid_socket();
    if (max_bytes_value.tag != P_INT) pia_fail("tcp_recv requires int size");
    if (max_bytes_value.int_value <= 0) {
        return pia_err_value(pia_str("invalid recv size"));
    }
    requested = (size_t)max_bytes_value.int_value;
    if (requested > sizeof(buffer)) requested = sizeof(buffer);
    do {
        count = recv(fd, buffer, requested, 0);
    } while (count < 0 && errno == EINTR);
    if (count < 0) return pia_errno_error(errno);
    if (count == 0) return pia_ok_value(pia_str_len("", 0));
    return pia_ok_value(pia_str_len(buffer, (size_t)count));
}

PValue pia_tcp_close(PValue fd_value) {
    int fd = pia_net_fd_of(fd_value, "tcp_close");
    if (!pia_net_contains(fd)) return pia_invalid_socket();
    if (pia_net_unregister_and_close(fd) < 0) return pia_errno_error(errno);
    return pia_ok_value(pia_unit());
}

PValue pia_udp_bind(PValue port_value) {
    pia_require_grant("net.udp", pia_str(""));
    int port = pia_net_port_of(port_value, "udp_bind", 1);
    struct addrinfo hints;
    struct addrinfo *addresses = NULL;
    struct addrinfo *current = NULL;
    int last_error = EINVAL;
    if (port < 0) return pia_err_value(pia_str("invalid port"));
    memset(&hints, 0, sizeof(hints));
    hints.ai_family = AF_UNSPEC;
    hints.ai_socktype = SOCK_DGRAM;
    hints.ai_flags = AI_PASSIVE;
    {
        char service[16];
        snprintf(service, sizeof(service), "%d", port);
        if (getaddrinfo(NULL, service, &hints, &addresses) != 0) {
            return pia_err_value(pia_str("cannot resolve host"));
        }
    }
    for (current = addresses; current != NULL; current = current->ai_next) {
        int fd = socket(current->ai_family, current->ai_socktype,
                        current->ai_protocol);
        if (fd < 0) {
            last_error = errno;
            continue;
        }
        if (bind(fd, current->ai_addr, current->ai_addrlen) < 0) {
            last_error = errno;
            (void)close(fd);
            continue;
        }
        pia_net_set_timeouts(fd);
        if (!pia_net_register(fd)) {
            (void)close(fd);
            freeaddrinfo(addresses);
            return pia_err_value(pia_str("too many open sockets"));
        }
        freeaddrinfo(addresses);
        return pia_ok_value(pia_int(fd));
    }
    freeaddrinfo(addresses);
    return pia_errno_error(last_error);
}

PValue pia_udp_send_to(PValue fd_value, PValue host, PValue port_value,
                       PValue data) {
    pia_require_grant("net.udp", host);
    int fd = pia_net_fd_of(fd_value, "udp_send_to");
    int port = pia_net_port_of(port_value, "udp_send_to", 0);
    struct addrinfo hints;
    struct addrinfo *addresses = NULL;
    struct addrinfo *current = NULL;
    ssize_t sent = -1;
    int last_error = EINVAL;
    if (!pia_net_contains(fd)) return pia_invalid_socket();
    if (port < 0) return pia_err_value(pia_str("invalid port"));
    if (data.tag != P_STR) pia_fail("udp_send_to requires str data");
    pia_require_cstr(host, "udp_send_to");
    memset(&hints, 0, sizeof(hints));
    hints.ai_family = AF_UNSPEC;
    hints.ai_socktype = SOCK_DGRAM;
    if (getaddrinfo(host.data, NULL, &hints, &addresses) != 0) {
        return pia_err_value(pia_str("cannot resolve host"));
    }
    for (current = addresses; current != NULL && sent < 0;
         current = current->ai_next) {
        if (!pia_sockaddr_set_port(current->ai_addr, port)) continue;
        do {
            sent = sendto(fd, data.data, data.len, 0, current->ai_addr,
                          current->ai_addrlen);
        } while (sent < 0 && errno == EINTR);
        if (sent < 0) last_error = errno;
    }
    freeaddrinfo(addresses);
    if (sent < 0) return pia_errno_error(last_error);
    return pia_ok_value(pia_int((long long)sent));
}

PValue pia_udp_recv_from(PValue fd_value, PValue max_bytes_value) {
    int fd = pia_net_fd_of(fd_value, "udp_recv_from");
    char buffer[65536];
    struct sockaddr_storage sender;
    socklen_t sender_len = sizeof(sender);
    size_t requested = 0;
    ssize_t count = 0;
    if (!pia_net_contains(fd)) return pia_invalid_socket();
    if (max_bytes_value.tag != P_INT) pia_fail("udp_recv_from requires int size");
    if (max_bytes_value.int_value <= 0) {
        return pia_err_value(pia_str("invalid recv size"));
    }
    requested = (size_t)max_bytes_value.int_value;
    if (requested > sizeof(buffer)) requested = sizeof(buffer);
    do {
        count = recvfrom(fd, buffer, requested, 0,
                         (struct sockaddr *)&sender, &sender_len);
    } while (count < 0 && errno == EINTR);
    if (count < 0) return pia_errno_error(errno);
    {
        char host[128];
        host[0] = '\0';
        long long port = 0;
        if (sender.ss_family == AF_INET) {
            struct sockaddr_in *address =
                (struct sockaddr_in *)&sender;
            (void)inet_ntop(AF_INET, &address->sin_addr, host, sizeof(host));
            port = ntohs(address->sin_port);
        } else if (sender.ss_family == AF_INET6) {
            struct sockaddr_in6 *address =
                (struct sockaddr_in6 *)&sender;
            (void)inet_ntop(AF_INET6, &address->sin6_addr, host, sizeof(host));
            port = ntohs(address->sin6_port);
        }
        PValue items[3];
        items[0] = pia_str_len(buffer, (size_t)count);
        items[1] = pia_str(host);
        items[2] = pia_int(port);
        return pia_ok_value(pia_tuple(3, items));
    }
}

PValue pia_set_sock_timeout(PValue fd_value, PValue ms_value) {
    int fd = pia_net_fd_of(fd_value, "set_timeout");
    struct timeval timeout;
    if (!pia_net_contains(fd)) return pia_invalid_socket();
    if (ms_value.tag != P_INT) pia_fail("set_timeout requires int milliseconds");
    if (ms_value.int_value < 0) {
        return pia_err_value(pia_str("invalid timeout"));
    }
    timeout.tv_sec = (time_t)(ms_value.int_value / 1000);
    timeout.tv_usec = (suseconds_t)((ms_value.int_value % 1000) * 1000);
    if (setsockopt(fd, SOL_SOCKET, SO_RCVTIMEO, &timeout, sizeof(timeout)) < 0
        || setsockopt(fd, SOL_SOCKET, SO_SNDTIMEO, &timeout, sizeof(timeout)) < 0) {
        return pia_errno_error(errno);
    }
    return pia_ok_value(pia_unit());
}

/* Readiness poll over registered socket fds: returns the subset
   readable (or at EOF/error) within timeout_ms (0 = immediate,
   negative waits forever per poll(2) convention — we require
   >= 0 to keep Pia-level loops explicit). EINTR wakes into a
   cancellation check, like pia_sleep_ms. */
PValue pia_poll_readable(PValue fds_value, PValue timeout_value) {
    struct pollfd *pollfds = NULL;
    int count = 0;
    int ready = 0;
    PValue *ready_items = NULL;
    size_t ready_count = 0;
    if (fds_value.tag != P_LIST) pia_fail("poll_readable requires list[int] fds");
    if (timeout_value.tag != P_INT) pia_fail("poll_readable requires int timeout");
    if (timeout_value.int_value < 0 || timeout_value.int_value > INT_MAX) {
        return pia_err_value(pia_str("invalid timeout"));
    }
    count = (int)fds_value.item_count;
    if (count == 0) return pia_ok_value(pia_list(0, NULL));
    pollfds = (struct pollfd *)pia_xmalloc(
        pia_checked_size_mul(sizeof(struct pollfd), (size_t)count));
    for (int index = 0; index < count; index++) {
        PValue fd_value = fds_value.items[index];
        int fd = pia_net_fd_of(fd_value, "poll_readable");
        if (!pia_net_contains(fd)) {
            pia_gc_free(pollfds);
            return pia_invalid_socket();
        }
        pollfds[index].fd = fd;
        pollfds[index].events = POLLIN;
        pollfds[index].revents = 0;
    }
    {
        /* Deadline-based: EINTR retries share one timeout budget. */
        long long deadline = pia_net_now_ms() + timeout_value.int_value;
        for (;;) {
            long long remaining = deadline - pia_net_now_ms();
            if (remaining < 0) remaining = 0;
            ready = poll(pollfds, (nfds_t)count, (int)remaining);
            if (ready < 0 && errno == EINTR) {
                pia_task_check_cancel();
                continue;
            }
            break;
        }
    }
    if (ready < 0) {
        PValue error = pia_errno_error(errno);
        pia_gc_free(pollfds);
        return error;
    }
    if (ready > 0) {
        ready_items = (PValue *)pia_xmalloc(
            pia_checked_size_mul(sizeof(PValue), (size_t)count));
        for (int index = 0; index < count; index++) {
            if (pollfds[index].revents != 0) {
                ready_items[ready_count++] =
                    pia_int((long long)pollfds[index].fd);
            }
        }
        pia_gc_write_barrier(
            ready_items,
            pia_checked_size_mul(sizeof(PValue), ready_count));
    }
    pia_gc_free(pollfds);
    if (ready_items == NULL)
        ready_items = (PValue *)pia_xmalloc(sizeof(PValue));
    {
        PValue result = pia_list(ready_count, ready_items);
        pia_gc_free(ready_items);
        return pia_ok_value(result);
    }
}

/* Single-socket readiness for generated select loops: poll one
   fd with the given timeout (0 = immediate check; the select
   loop uses a short blocking poll when no default case exists).
   The socket value is a std_net.Socket record (field fd). */
int pia_socket_readable(PValue socket_value, int timeout_ms) {
    PValue fd_value = pia_field(socket_value, "fd");
    struct pollfd pollfd;
    int ready = 0;
    if (fd_value.tag != P_INT) pia_fail("readable requires a Socket");
    pollfd.fd = pia_net_fd_of(fd_value, "readable");
    if (!pia_net_contains(pollfd.fd)) return 0;
    pollfd.events = POLLIN;
    pollfd.revents = 0;
    for (;;) {
        ready = poll(&pollfd, 1, timeout_ms);
        if (ready < 0 && errno == EINTR) {
            pia_task_check_cancel();
            continue;
        }
        break;
    }
    /* POLLNVAL (closed fd) is not readability: reporting it ready
       would make generated select loops spin on a dead socket. */
    return ready > 0 && pollfd.revents != 0 && (pollfd.revents & POLLNVAL) == 0;
}

PValue pia_tcp_local_port(PValue fd_value) {
    int fd = pia_net_fd_of(fd_value, "tcp_local_port");
    struct sockaddr_storage address;
    socklen_t address_len = sizeof(address);
    if (!pia_net_contains(fd)) return pia_invalid_socket();
    if (getsockname(fd, (struct sockaddr *)&address, &address_len) < 0) {
        return pia_errno_error(errno);
    }
    if (address.ss_family == AF_INET) {
        struct sockaddr_in *ipv4 = (struct sockaddr_in *)&address;
        return pia_ok_value(pia_int((long long)ntohs(ipv4->sin_port)));
    }
    if (address.ss_family == AF_INET6) {
        struct sockaddr_in6 *ipv6 = (struct sockaddr_in6 *)&address;
        return pia_ok_value(pia_int((long long)ntohs(ipv6->sin6_port)));
    }
    return pia_err_value(pia_str("unsupported address family"));
}

/* TLS client connections via libssl, loaded lazily with dlopen
   (same optional-dependency policy as the EVP block below).
   Handles are small ints indexing a fixed table of SSL objects;
   the underlying TCP descriptor is registered in the net table by
   pia_tcp_connect and closed here after SSL_free. pia_tls_connect
   configures no certificate verification (SSL_VERIFY_NONE is the
   OpenSSL client default for a bare SSL_CTX): treat that channel
   as unauthenticated encryption. pia_tls_connect_verified uses
   the system default CA store with peer + hostname verification
   and rejects connections whose chain does not verify. */
#if defined(__linux__)
typedef void *PiaSsl;
typedef void *PiaSslCtx;
typedef const void *(*PiaFnTlsMethod)(void);
typedef PiaSslCtx *(*PiaFnSslCtxNew)(const void *);
typedef PiaSsl *(*PiaFnSslNew)(PiaSslCtx *);
typedef int (*PiaFnSslSetFd)(PiaSsl *, int);
typedef int (*PiaFnSslConnect)(PiaSsl *);
typedef int (*PiaFnSslAccept)(PiaSsl *);
typedef int (*PiaFnSslCtxUseFile)(PiaSslCtx *, const char *, int);
typedef int (*PiaFnSslCtxCheckKey)(const PiaSslCtx *);
typedef int (*PiaFnSslRead)(PiaSsl *, void *, int);
typedef int (*PiaFnSslWrite)(PiaSsl *, const void *, int);
typedef int (*PiaFnSslShutdown)(PiaSsl *);
typedef void (*PiaFnSslFree)(PiaSsl *);
typedef void (*PiaFnSslCtxFree)(PiaSslCtx *);
typedef int (*PiaFnSslGetError)(const PiaSsl *, int);
typedef void (*PiaFnSslCtxSetVerify)(PiaSslCtx *, int, void *);
typedef int (*PiaFnSslCtxSetDefaultPaths)(PiaSslCtx *);
typedef int (*PiaFnSslSet1Host)(PiaSsl *, const char *);
typedef long (*PiaFnSslCtrl)(PiaSsl *, int, long, void *);
typedef long (*PiaFnSslGetVerifyResult)(const PiaSsl *);
typedef unsigned long (*PiaFnErrGet)(void);
typedef void (*PiaFnErrString)(unsigned long, char *, size_t);

typedef struct {
    int available;
    int client_available;
    int server_available;
    PiaFnTlsMethod client_method;
    PiaFnSslCtxNew ctx_new;
    PiaFnSslNew ssl_new;
    PiaFnSslSetFd set_fd;
    PiaFnSslConnect connect;
    PiaFnSslRead read;
    PiaFnSslWrite write;
    PiaFnSslShutdown shutdown;
    PiaFnSslFree ssl_free;
    PiaFnSslCtxFree ctx_free;
    PiaFnTlsMethod server_method;
    PiaFnSslCtxUseFile ctx_use_certificate_file;
    PiaFnSslCtxUseFile ctx_use_private_key_file;
    PiaFnSslCtxCheckKey ctx_check_private_key;
    PiaFnSslAccept accept;
    PiaFnSslGetError get_error;
    PiaFnSslCtxSetVerify ctx_set_verify;
    PiaFnSslCtxSetDefaultPaths ctx_set_default_verify_paths;
    PiaFnSslSet1Host set1_host;
    PiaFnSslCtrl ctrl;
    PiaFnSslGetVerifyResult get_verify_result;
    PiaFnErrGet err_get;
    PiaFnErrString err_string;
} PiaTlsDl;

static PiaTlsDl pia_tls_dl;
static PiaSslCtx *pia_tls_ctx = NULL;
static pthread_once_t pia_tls_once = PTHREAD_ONCE_INIT;

#define PIA_TLS_LOAD(field, name)                                          \
    do {                                                                   \
        void *pia_sym = dlsym(pia_tls_handle, name);                       \
        if (pia_sym != NULL)                                               \
            memcpy(&pia_tls_dl.field, &pia_sym, sizeof(pia_sym));          \
    } while (0)

static void pia_tls_load_once(void) {
    void *pia_tls_handle = pia_dlopen_fallback("libssl.so.3", "libssl.so");
    if (pia_tls_handle == NULL) return;
    PIA_TLS_LOAD(client_method, "TLS_client_method");
    PIA_TLS_LOAD(ctx_new, "SSL_CTX_new");
    PIA_TLS_LOAD(ssl_new, "SSL_new");
    PIA_TLS_LOAD(set_fd, "SSL_set_fd");
    PIA_TLS_LOAD(connect, "SSL_connect");
    PIA_TLS_LOAD(read, "SSL_read");
    PIA_TLS_LOAD(write, "SSL_write");
    PIA_TLS_LOAD(shutdown, "SSL_shutdown");
    PIA_TLS_LOAD(ssl_free, "SSL_free");
    PIA_TLS_LOAD(ctx_free, "SSL_CTX_free");
    PIA_TLS_LOAD(get_error, "SSL_get_error");
    PIA_TLS_LOAD(server_method, "TLS_server_method");
    PIA_TLS_LOAD(ctx_use_certificate_file, "SSL_CTX_use_certificate_file");
    PIA_TLS_LOAD(ctx_use_private_key_file, "SSL_CTX_use_PrivateKey_file");
    PIA_TLS_LOAD(ctx_check_private_key, "SSL_CTX_check_private_key");
    PIA_TLS_LOAD(accept, "SSL_accept");
    PIA_TLS_LOAD(ctx_set_verify, "SSL_CTX_set_verify");
    PIA_TLS_LOAD(ctx_set_default_verify_paths,
                 "SSL_CTX_set_default_verify_paths");
    PIA_TLS_LOAD(set1_host, "SSL_set1_host");
    PIA_TLS_LOAD(ctrl, "SSL_ctrl");
    PIA_TLS_LOAD(get_verify_result, "SSL_get_verify_result");
    void *pia_crypto_handle = pia_dlopen_fallback("libcrypto.so.3", "libcrypto.so");
    if (pia_crypto_handle != NULL) {
        void *pia_sym = dlsym(pia_crypto_handle, "ERR_get_error");
        if (pia_sym != NULL)
            memcpy(&pia_tls_dl.err_get, &pia_sym, sizeof(pia_sym));
        pia_sym = dlsym(pia_crypto_handle, "ERR_error_string_n");
        if (pia_sym != NULL)
            memcpy(&pia_tls_dl.err_string, &pia_sym, sizeof(pia_sym));
    }
    /* Client and server availability are tracked separately: a
       libssl build lacking server symbols must not disable plain
       client connections (and vice versa). */
    pia_tls_dl.client_available =
        pia_tls_dl.client_method != NULL
        && pia_tls_dl.ctx_new != NULL
        && pia_tls_dl.ssl_new != NULL
        && pia_tls_dl.set_fd != NULL
        && pia_tls_dl.connect != NULL
        && pia_tls_dl.read != NULL
        && pia_tls_dl.write != NULL
        && pia_tls_dl.shutdown != NULL
        && pia_tls_dl.ssl_free != NULL
        && pia_tls_dl.ctx_free != NULL
        && pia_tls_dl.get_error != NULL;
    pia_tls_dl.server_available =
        pia_tls_dl.client_available
        && pia_tls_dl.server_method != NULL
        && pia_tls_dl.ctx_use_certificate_file != NULL
        && pia_tls_dl.ctx_use_private_key_file != NULL
        && pia_tls_dl.ctx_check_private_key != NULL
        && pia_tls_dl.accept != NULL;
    pia_tls_dl.available = pia_tls_dl.client_available;
    if (pia_tls_dl.available) {
        pia_tls_ctx = pia_tls_dl.ctx_new(pia_tls_dl.client_method());
        if (pia_tls_ctx == NULL) pia_tls_dl.available = 0;
    }
}

#undef PIA_TLS_LOAD

static int pia_tls_available(void) {
    pthread_once(&pia_tls_once, pia_tls_load_once);
    return pia_tls_dl.available;
}

static int pia_tls_server_available(void) {
    pthread_once(&pia_tls_once, pia_tls_load_once);
    return pia_tls_dl.server_available;
}

static PiaSslCtx *pia_tls_verified_ctx = NULL;
static pthread_once_t pia_tls_verified_once = PTHREAD_ONCE_INIT;

static void pia_tls_verified_ctx_once(void) {
    if (!pia_tls_available()) return;
    if (pia_tls_dl.ctx_set_verify == NULL
        || pia_tls_dl.ctx_set_default_verify_paths == NULL
        || pia_tls_dl.set1_host == NULL
        || pia_tls_dl.get_verify_result == NULL) return;
    PiaSslCtx *ctx = pia_tls_dl.ctx_new(pia_tls_dl.client_method());
    if (ctx == NULL) return;
    if (pia_tls_dl.ctx_set_default_verify_paths(ctx) != 1) {
        pia_tls_dl.ctx_free(ctx);
        return;
    }
    /* SSL_VERIFY_PEER = 1: handshake fails on untrusted chains. */
    pia_tls_dl.ctx_set_verify(ctx, 1, NULL);
    pia_tls_verified_ctx = ctx;
}

static PiaSslCtx *pia_tls_verified_context(void) {
    pthread_once(&pia_tls_verified_once, pia_tls_verified_ctx_once);
    return pia_tls_verified_ctx;
}

#define PIA_TLS_MAX_HANDLES 256
/* Per-connection refcounted wrapper (plain malloc, never GC):
   send/recv acquire a reference under pia_tls_lock and release
   after use; close detaches and drops the table reference. The
   SSL object is freed only when the last reference drops, so a
   concurrent close cannot free an object an in-flight operation
   is still using. */
typedef struct PiaTlsConn {
    PiaSsl *ssl;
    int refs;
    int dead;
} PiaTlsConn;

static PiaTlsConn *pia_tls_conns[PIA_TLS_MAX_HANDLES];
static int pia_tls_handle_fds[PIA_TLS_MAX_HANDLES];
static PiaSslCtx *pia_tls_listener_ctxs[PIA_TLS_MAX_HANDLES];
static pthread_mutex_t pia_tls_lock = PTHREAD_MUTEX_INITIALIZER;

static PiaTlsConn *pia_tls_acquire(int slot) {
    PiaTlsConn *conn = NULL;
    pthread_mutex_lock(&pia_tls_lock);
    conn = pia_tls_conns[slot];
    if (conn != NULL) conn->refs++;
    pthread_mutex_unlock(&pia_tls_lock);
    return conn;
}

static void pia_tls_release_conn(PiaTlsConn *conn) {
    int do_free = 0;
    pthread_mutex_lock(&pia_tls_lock);
    conn->refs--;
    do_free = conn->dead && conn->refs <= 0;
    pthread_mutex_unlock(&pia_tls_lock);
    if (do_free) {
        if (pia_tls_dl.shutdown != NULL) (void)pia_tls_dl.shutdown(conn->ssl);
        pia_tls_dl.ssl_free(conn->ssl);
        free(conn);
    }
}

static int pia_tls_slot_of(PValue value, const char *operation) {
    long long handle = 0;
    if (value.tag != P_INT) pia_fail2(operation, "requires a TLS connection");
    handle = value.int_value;
    if (handle < 1 || handle > PIA_TLS_MAX_HANDLES) return -1;
    return (int)handle - 1;
}

static PValue pia_tls_connect_impl(PValue host, PValue port_value,
                                     int verify) {
    PValue connected;
    PiaSsl *ssl = NULL;
    int fd = -1;
    int slot = -1;
    if (!pia_tls_available()) {
        return pia_err_value(pia_str("TLS library unavailable (libssl)"));
    }
    pia_require_grant("net.tls", host);
    connected = pia_tcp_connect_inner(host, port_value, 0);
    if (connected.tag == P_ENUM && connected.name != NULL
        && strcmp(connected.name, "Err") == 0) {
        return connected;
    }
    if (connected.tag != P_ENUM || connected.item_count != 1
        || connected.items[0].tag != P_INT) {
        if (connected.tag == P_ENUM && connected.item_count >= 1
            && connected.items[0].tag == P_INT)
            pia_net_unregister_and_close((int)connected.items[0].int_value);
        return pia_err_value(pia_str("TLS connect failed"));
    }
    fd = (int)connected.items[0].int_value;
    {
        PiaSslCtx *ctx = verify ? pia_tls_verified_context() : pia_tls_ctx;
        if (ctx == NULL) {
            pia_net_unregister_and_close(fd);
            return pia_err_value(
                pia_str("TLS verified client context unavailable"));
        }
        ssl = pia_tls_dl.ssl_new(ctx);
        if (ssl != NULL && verify) {
            /* Hostname verification is mandatory on the verified
               path: never degrade to chain-only validation. */
            if (host.tag != P_STR || pia_tls_dl.set1_host == NULL
                || pia_tls_dl.set1_host(ssl, host.data) != 1) {
                pia_tls_dl.ssl_free(ssl);
                pia_net_unregister_and_close(fd);
                return pia_err_value(pia_str("TLS hostname verification unavailable"));
            }
            /* SSL_CTRL_SET_TLSEXT_HOSTNAME (55), TLSEXT_NAMETYPE_host_name (0) */
            if (pia_tls_dl.ctrl != NULL)
                (void)pia_tls_dl.ctrl(ssl, 55, 0, (void *)host.data);
        }
    }
    if (ssl == NULL || pia_tls_dl.set_fd(ssl, fd) != 1
        || pia_tls_dl.connect(ssl) != 1) {
        char detail[256];
        detail[0] = '\0';
        if (pia_tls_dl.err_get != NULL && pia_tls_dl.err_string != NULL) {
            unsigned long error_code = pia_tls_dl.err_get();
            if (error_code != 0)
                pia_tls_dl.err_string(error_code, detail, sizeof(detail));
        }
        if (ssl != NULL) pia_tls_dl.ssl_free(ssl);
        pia_net_unregister_and_close(fd);
        if (detail[0] != '\0') return pia_err_value(pia_str(detail));
        return pia_err_value(pia_str("TLS handshake failed"));
    }
    if (verify && (pia_tls_dl.get_verify_result == NULL
        || pia_tls_dl.get_verify_result(ssl) != 0)) {
        pia_tls_dl.ssl_free(ssl);
        pia_net_unregister_and_close(fd);
        return pia_err_value(pia_str("TLS certificate verification failed"));
    }
    {
        PiaTlsConn *conn = (PiaTlsConn *)malloc(sizeof(PiaTlsConn));
        if (conn == NULL) {
            pia_tls_dl.ssl_free(ssl);
            pia_net_unregister_and_close(fd);
            return pia_err_value(pia_str("out of memory"));
        }
        conn->ssl = ssl;
        conn->refs = 1;
        conn->dead = 0;
        pthread_mutex_lock(&pia_tls_lock);
        for (int index = 0; index < PIA_TLS_MAX_HANDLES; index++) {
            if (pia_tls_conns[index] == NULL
                && pia_tls_listener_ctxs[index] == NULL) {
                slot = index;
                pia_tls_conns[index] = conn;
                pia_tls_handle_fds[index] = fd;
                break;
            }
        }
        pthread_mutex_unlock(&pia_tls_lock);
        if (slot < 0) {
            free(conn);
            pia_tls_dl.ssl_free(ssl);
            pia_net_unregister_and_close(fd);
            return pia_err_value(pia_str("too many TLS connections"));
        }
    }
    return pia_ok_value(pia_int((long long)slot + 1));
}

PValue pia_tls_connect(PValue host, PValue port_value) {
    return pia_tls_connect_impl(host, port_value, 0);
}

PValue pia_tls_connect_verified(PValue host, PValue port_value) {
    return pia_tls_connect_impl(host, port_value, 1);
}

PValue pia_tls_send(PValue handle_value, PValue data) {
    int slot = pia_tls_slot_of(handle_value, "tls_send");
    PiaTlsConn *conn = NULL;
    size_t sent = 0;
    if (slot < 0) return pia_invalid_socket();
    if (data.tag != P_STR) pia_fail("tls_send requires str data");
    conn = pia_tls_acquire(slot);
    if (conn == NULL) return pia_invalid_socket();
    while (sent < data.len) {
        int count = pia_tls_dl.write(
            conn->ssl, data.data + sent,
            (int)(data.len - sent > 65536 ? 65536 : data.len - sent));
        if (count <= 0) {
            int error_kind = pia_tls_dl.get_error(conn->ssl, count);
            if (error_kind == 2 || error_kind == 3) continue;
            pia_tls_release_conn(conn);
            if (sent > 0) return pia_ok_value(pia_int((long long)sent));
            return pia_err_value(pia_str("TLS write failed"));
        }
        sent += (size_t)count;
    }
    pia_tls_release_conn(conn);
    return pia_ok_value(pia_int((long long)sent));
}

PValue pia_tls_recv(PValue handle_value, PValue max_bytes_value) {
    int slot = pia_tls_slot_of(handle_value, "tls_recv");
    PiaTlsConn *conn = NULL;
    char buffer[65536];
    size_t requested = 0;
    int count = 0;
    if (slot < 0) return pia_invalid_socket();
    conn = pia_tls_acquire(slot);
    if (conn == NULL) return pia_invalid_socket();
    if (max_bytes_value.tag != P_INT) pia_fail("tls_recv requires int size");
    if (max_bytes_value.int_value <= 0) {
        pia_tls_release_conn(conn);
        return pia_err_value(pia_str("invalid recv size"));
    }
    requested = (size_t)max_bytes_value.int_value;
    if (requested > sizeof(buffer)) requested = sizeof(buffer);
    for (;;) {
        count = pia_tls_dl.read(conn->ssl, buffer, (int)requested);
        if (count > 0) break;
        {
            int error_kind = pia_tls_dl.get_error(conn->ssl, count);
            /* SSL_ERROR_WANT_READ/WRITE: retry (blocking socket). */
            if (error_kind == 2 || error_kind == 3) continue;
            pia_tls_release_conn(conn);
            /* SSL_ERROR_ZERO_RETURN (6): orderly shutdown is EOF,
               every other failure is an error, never masked as EOF. */
            if (error_kind == 6) return pia_ok_value(pia_str_len("", 0));
            return pia_err_value(pia_str("TLS read failed"));
        }
    }
    pia_tls_release_conn(conn);
    return pia_ok_value(pia_str_len(buffer, (size_t)count));
}

PValue pia_tls_listen(PValue port_value, PValue cert_value,
                      PValue key_value) {
    PiaSslCtx *ctx = NULL;
    PValue listened;
    int fd = -1;
    int slot = -1;
    if (!pia_tls_server_available()) {
        return pia_err_value(pia_str("TLS library unavailable (libssl)"));
    }
    pia_require_cstr(cert_value, "tls_listen");
    pia_require_cstr(key_value, "tls_listen");
    pia_require_grant("filesystem.read", cert_value);
    pia_require_grant("filesystem.read", key_value);
    pia_require_grant("net.listen", pia_str(""));
    if (pia_net_port_of(port_value, "tls_listen", 1) < 0) {
        return pia_err_value(pia_str("invalid port"));
    }
    ctx = pia_tls_dl.ctx_new(pia_tls_dl.server_method());
    if (ctx == NULL) return pia_err_value(pia_str("TLS context creation failed"));
    if (pia_tls_dl.ctx_use_certificate_file(ctx, cert_value.data, 1) != 1
        || pia_tls_dl.ctx_use_private_key_file(ctx, key_value.data, 1) != 1
        || pia_tls_dl.ctx_check_private_key(ctx) != 1) {
        pia_tls_dl.ctx_free(ctx);
        return pia_err_value(pia_str("cannot load TLS certificate/key"));
    }
    listened = pia_tcp_listen_inner(pia_str_len("", 0), port_value, 0);
    if (listened.tag == P_ENUM && listened.name != NULL
        && strcmp(listened.name, "Err") == 0) {
        pia_tls_dl.ctx_free(ctx);
        return listened;
    }
    if (listened.tag != P_ENUM || listened.item_count != 1
        || listened.items[0].tag != P_INT) {
        pia_tls_dl.ctx_free(ctx);
        return pia_err_value(pia_str("TLS listen failed"));
    }
    fd = (int)listened.items[0].int_value;
    pthread_mutex_lock(&pia_tls_lock);
    for (int index = 0; index < PIA_TLS_MAX_HANDLES; index++) {
        if (pia_tls_conns[index] == NULL
            && pia_tls_listener_ctxs[index] == NULL) {
            slot = index;
            pia_tls_listener_ctxs[index] = ctx;
            pia_tls_handle_fds[index] = fd;
            break;
        }
    }
    pthread_mutex_unlock(&pia_tls_lock);
    if (slot < 0) {
        pia_tls_dl.ctx_free(ctx);
        pia_net_unregister_and_close(fd);
        return pia_err_value(pia_str("too many TLS listeners"));
    }
    return pia_ok_value(pia_int((long long)slot + 1));
}

PValue pia_tls_accept(PValue handle_value) {
    int slot = pia_tls_slot_of(handle_value, "tls_accept");
    PiaSslCtx *ctx = NULL;
    PiaSsl *ssl = NULL;
    PValue accepted;
    int listen_fd = -1;
    int accepted_fd = -1;
    int conn_slot = -1;
    if (slot < 0) return pia_invalid_socket();
    if (!pia_tls_server_available()) {
        return pia_err_value(pia_str("TLS library unavailable (libssl)"));
    }
    pthread_mutex_lock(&pia_tls_lock);
    ctx = pia_tls_listener_ctxs[slot];
    listen_fd = pia_tls_handle_fds[slot];
    pthread_mutex_unlock(&pia_tls_lock);
    if (ctx == NULL || listen_fd < 0) return pia_invalid_socket();
    accepted = pia_tcp_accept(pia_int((long long)listen_fd));
    if (accepted.tag == P_ENUM && accepted.name != NULL
        && strcmp(accepted.name, "Err") == 0) {
        return accepted;
    }
    if (accepted.tag != P_ENUM || accepted.item_count != 1
        || accepted.items[0].tag != P_INT) {
        return pia_err_value(pia_str("TLS accept failed"));
    }
    accepted_fd = (int)accepted.items[0].int_value;
    ssl = pia_tls_dl.ssl_new(ctx);
    if (ssl == NULL || pia_tls_dl.set_fd(ssl, accepted_fd) != 1
        || pia_tls_dl.accept(ssl) != 1) {
        if (ssl != NULL) pia_tls_dl.ssl_free(ssl);
        pia_net_unregister_and_close(accepted_fd);
        return pia_err_value(pia_str("TLS handshake failed"));
    }
    {
        PiaTlsConn *conn = (PiaTlsConn *)malloc(sizeof(PiaTlsConn));
        if (conn == NULL) {
            pia_tls_dl.ssl_free(ssl);
            pia_net_unregister_and_close(accepted_fd);
            return pia_err_value(pia_str("out of memory"));
        }
        conn->ssl = ssl;
        conn->refs = 1;
        conn->dead = 0;
        pthread_mutex_lock(&pia_tls_lock);
        for (int index = 0; index < PIA_TLS_MAX_HANDLES; index++) {
            if (pia_tls_conns[index] == NULL
                && pia_tls_listener_ctxs[index] == NULL) {
                conn_slot = index;
                pia_tls_conns[index] = conn;
                pia_tls_handle_fds[index] = accepted_fd;
                break;
            }
        }
        pthread_mutex_unlock(&pia_tls_lock);
        if (conn_slot < 0) {
            free(conn);
            pia_tls_dl.ssl_free(ssl);
            pia_net_unregister_and_close(accepted_fd);
            return pia_err_value(pia_str("too many TLS connections"));
        }
    }
    return pia_ok_value(pia_int((long long)conn_slot + 1));
}

PValue pia_tls_close(PValue handle_value) {
    int slot = pia_tls_slot_of(handle_value, "tls_close");
    PiaTlsConn *conn = NULL;
    PiaSslCtx *ctx = NULL;
    int fd = -1;
    if (slot < 0) return pia_invalid_socket();
    pthread_mutex_lock(&pia_tls_lock);
    conn = pia_tls_conns[slot];
    ctx = pia_tls_listener_ctxs[slot];
    fd = pia_tls_handle_fds[slot];
    pia_tls_conns[slot] = NULL;
    pia_tls_listener_ctxs[slot] = NULL;
    pia_tls_handle_fds[slot] = -1;
    if (conn != NULL) conn->dead = 1;
    pthread_mutex_unlock(&pia_tls_lock);
    if (conn == NULL && ctx == NULL) return pia_invalid_socket();
    if (fd >= 0) pia_net_unregister_and_close(fd);
    if (ctx != NULL) pia_tls_dl.ctx_free(ctx);
    /* Drop the table reference: the SSL object is freed (with
       shutdown) here or by the last in-flight release. */
    if (conn != NULL) pia_tls_release_conn(conn);
    return pia_ok_value(pia_unit());
}
#else
PValue pia_tls_connect(PValue host, PValue port_value) {
    (void)host;
    (void)port_value;
    return pia_err_value(pia_str("TLS library unavailable (libssl)"));
}
PValue pia_tls_connect_verified(PValue host, PValue port_value) {
    (void)host;
    (void)port_value;
    return pia_err_value(pia_str("TLS library unavailable (libssl)"));
}
PValue pia_tls_send(PValue handle_value, PValue data) {
    (void)handle_value;
    (void)data;
    return pia_err_value(pia_str("TLS library unavailable (libssl)"));
}
PValue pia_tls_recv(PValue handle_value, PValue max_bytes_value) {
    (void)handle_value;
    (void)max_bytes_value;
    return pia_err_value(pia_str("TLS library unavailable (libssl)"));
}
PValue pia_tls_close(PValue handle_value) {
    (void)handle_value;
    return pia_err_value(pia_str("TLS library unavailable (libssl)"));
}
PValue pia_tls_listen(PValue port_value, PValue cert_value, PValue key_value) {
    (void)port_value;
    (void)cert_value;
    (void)key_value;
    return pia_err_value(pia_str("TLS library unavailable (libssl)"));
}
PValue pia_tls_accept(PValue handle_value) {
    (void)handle_value;
    return pia_err_value(pia_str("TLS library unavailable (libssl)"));
}
#endif

/* Cryptographic primitives behind `std_crypto`: SHA-256 (FIPS 180-4),
   HMAC (RFC 2104), PBKDF2 (RFC 2898), OS randomness, and ChaCha20-Poly1305
   AEAD (RFC 8439). Keys, digests, and ciphertexts travel as
   length-preserved binary strings; only validated parameter shapes are
   `Err`, never aborts, and authentication failure is an `Err` that
   releases no plaintext. */
#define PIA_MAX_RANDOM_BYTES ((size_t)1024 * 1024)
#define PIA_PBKDF2_MAX_ITERATIONS 10000000LL
#define PIA_PBKDF2_MAX_DKLEN 1024LL

typedef struct {
    uint32_t state[8];
    uint64_t bit_length;
    unsigned char buffer[64];
    size_t buffer_len;
    int refs;
    int dead;
} PiaSha256;

static const uint32_t pia_sha256_k[64] = {
    0x428a2f98U, 0x71374491U, 0xb5c0fbcfU, 0xe9b5dba5U, 0x3956c25bU,
    0x59f111f1U, 0x923f82a4U, 0xab1c5ed5U, 0xd807aa98U, 0x12835b01U,
    0x243185beU, 0x550c7dc3U, 0x72be5d74U, 0x80deb1feU, 0x9bdc06a7U,
    0xc19bf174U, 0xe49b69c1U, 0xefbe4786U, 0x0fc19dc6U, 0x240ca1ccU,
    0x2de92c6fU, 0x4a7484aaU, 0x5cb0a9dcU, 0x76f988daU, 0x983e5152U,
    0xa831c66dU, 0xb00327c8U, 0xbf597fc7U, 0xc6e00bf3U, 0xd5a79147U,
    0x06ca6351U, 0x14292967U, 0x27b70a85U, 0x2e1b2138U, 0x4d2c6dfcU,
    0x53380d13U, 0x650a7354U, 0x766a0abbU, 0x81c2c92eU, 0x92722c85U,
    0xa2bfe8a1U, 0xa81a664bU, 0xc24b8b70U, 0xc76c51a3U, 0xd192e819U,
    0xd6990624U, 0xf40e3585U, 0x106aa070U, 0x19a4c116U, 0x1e376c08U,
    0x2748774cU, 0x34b0bcb5U, 0x391c0cb3U, 0x4ed8aa4aU, 0x5b9cca4fU,
    0x682e6ff3U, 0x748f82eeU, 0x78a5636fU, 0x84c87814U, 0x8cc70208U,
    0x90befffaU, 0xa4506cebU, 0xbef9a3f7U, 0xc67178f2U};

static uint32_t pia_rotr32(uint32_t value, unsigned bits) {
    return (value >> bits) | (value << (32U - bits));
}

static uint32_t pia_load32_be(const unsigned char *bytes) {
    return ((uint32_t)bytes[0] << 24) | ((uint32_t)bytes[1] << 16) |
           ((uint32_t)bytes[2] << 8) | (uint32_t)bytes[3];
}

static uint32_t pia_load32_le(const unsigned char *bytes) {
    return (uint32_t)bytes[0] | ((uint32_t)bytes[1] << 8) |
           ((uint32_t)bytes[2] << 16) | ((uint32_t)bytes[3] << 24);
}

static void pia_store32_be(unsigned char *bytes, uint32_t value) {
    bytes[0] = (unsigned char)(value >> 24);
    bytes[1] = (unsigned char)(value >> 16);
    bytes[2] = (unsigned char)(value >> 8);
    bytes[3] = (unsigned char)value;
}

static void pia_store32_le(unsigned char *bytes, uint32_t value) {
    bytes[0] = (unsigned char)value;
    bytes[1] = (unsigned char)(value >> 8);
    bytes[2] = (unsigned char)(value >> 16);
    bytes[3] = (unsigned char)(value >> 24);
}

static void pia_sha256_transform(PiaSha256 *ctx,
                                 const unsigned char block[64]) {
    uint32_t w[64];
    uint32_t a, b, c, d, e, f, g, h;
    int index = 0;
    for (index = 0; index < 16; index++) {
        w[index] = pia_load32_be(block + index * 4);
    }
    for (index = 16; index < 64; index++) {
        uint32_t s0 = pia_rotr32(w[index - 15], 7) ^
                      pia_rotr32(w[index - 15], 18) ^ (w[index - 15] >> 3);
        uint32_t s1 = pia_rotr32(w[index - 2], 17) ^
                      pia_rotr32(w[index - 2], 19) ^ (w[index - 2] >> 10);
        w[index] = w[index - 16] + s0 + w[index - 7] + s1;
    }
    a = ctx->state[0];
    b = ctx->state[1];
    c = ctx->state[2];
    d = ctx->state[3];
    e = ctx->state[4];
    f = ctx->state[5];
    g = ctx->state[6];
    h = ctx->state[7];
    for (index = 0; index < 64; index++) {
        uint32_t big_s1 = pia_rotr32(e, 6) ^ pia_rotr32(e, 11) ^
                          pia_rotr32(e, 25);
        uint32_t ch = (e & f) ^ (~e & g);
        uint32_t temp1 = h + big_s1 + ch + pia_sha256_k[index] + w[index];
        uint32_t big_s0 = pia_rotr32(a, 2) ^ pia_rotr32(a, 13) ^
                          pia_rotr32(a, 22);
        uint32_t maj = (a & b) ^ (a & c) ^ (b & c);
        uint32_t temp2 = big_s0 + maj;
        h = g;
        g = f;
        f = e;
        e = d + temp1;
        d = c;
        c = b;
        b = a;
        a = temp1 + temp2;
    }
    ctx->state[0] += a;
    ctx->state[1] += b;
    ctx->state[2] += c;
    ctx->state[3] += d;
    ctx->state[4] += e;
    ctx->state[5] += f;
    ctx->state[6] += g;
    ctx->state[7] += h;
}

static void pia_sha256_init(PiaSha256 *ctx) {
    ctx->state[0] = 0x6a09e667U;
    ctx->state[1] = 0xbb67ae85U;
    ctx->state[2] = 0x3c6ef372U;
    ctx->state[3] = 0xa54ff53aU;
    ctx->state[4] = 0x510e527fU;
    ctx->state[5] = 0x9b05688cU;
    ctx->state[6] = 0x1f83d9abU;
    ctx->state[7] = 0x5be0cd19U;
    ctx->bit_length = 0;
    ctx->buffer_len = 0;
}

static void pia_sha256_update(PiaSha256 *ctx, const unsigned char *data,
                              size_t len) {
    if (len == 0) return;
    ctx->bit_length += (uint64_t)len * 8ULL;
    while (len > 0) {
        size_t take = 64 - ctx->buffer_len;
        if (take > len) take = len;
        memcpy(ctx->buffer + ctx->buffer_len, data, take);
        ctx->buffer_len += take;
        data += take;
        len -= take;
        if (ctx->buffer_len == 64) {
            pia_sha256_transform(ctx, ctx->buffer);
            ctx->buffer_len = 0;
        }
    }
}

static void pia_sha256_final(PiaSha256 *ctx, unsigned char out[32]) {
    uint64_t bits = ctx->bit_length;
    int index = 0;
    ctx->buffer[ctx->buffer_len++] = 0x80;
    if (ctx->buffer_len > 56) {
        while (ctx->buffer_len < 64) ctx->buffer[ctx->buffer_len++] = 0;
        pia_sha256_transform(ctx, ctx->buffer);
        ctx->buffer_len = 0;
    }
    while (ctx->buffer_len < 56) ctx->buffer[ctx->buffer_len++] = 0;
    for (index = 0; index < 8; index++) {
        ctx->buffer[56 + index] =
            (unsigned char)(bits >> (56 - index * 8));
    }
    pia_sha256_transform(ctx, ctx->buffer);
    for (index = 0; index < 8; index++) {
        pia_store32_be(out + index * 4, ctx->state[index]);
    }
}

static void pia_sha256_digest(const unsigned char *data, size_t len,
                              unsigned char out[32]) {
    PiaSha256 ctx;
    pia_sha256_init(&ctx);
    pia_sha256_update(&ctx, data, len);
    pia_sha256_final(&ctx, out);
}

static void pia_hmac_sha256_parts(const unsigned char *key, size_t key_len,
                                  const unsigned char *first, size_t first_len,
                                  const unsigned char *second,
                                  size_t second_len,
                                  unsigned char out[32]) {
    unsigned char key_block[64];
    unsigned char inner[32];
    unsigned char pads[64];
    PiaSha256 ctx;
    size_t index = 0;
    memset(key_block, 0, sizeof(key_block));
    if (key_len > 64) {
        pia_sha256_digest(key, key_len, key_block);
    } else if (key_len > 0) {
        memcpy(key_block, key, key_len);
    }
    for (index = 0; index < 64; index++) {
        pads[index] = (unsigned char)(key_block[index] ^ 0x36);
    }
    pia_sha256_init(&ctx);
    pia_sha256_update(&ctx, pads, 64);
    pia_sha256_update(&ctx, first, first_len);
    pia_sha256_update(&ctx, second, second_len);
    pia_sha256_final(&ctx, inner);
    for (index = 0; index < 64; index++) {
        pads[index] = (unsigned char)(key_block[index] ^ 0x5c);
    }
    pia_sha256_init(&ctx);
    pia_sha256_update(&ctx, pads, 64);
    pia_sha256_update(&ctx, inner, 32);
    pia_sha256_final(&ctx, out);
}

static void pia_require_str(PValue value, const char *operation) {
    if (value.tag != P_STR) pia_fail2(operation, "requires str");
}

PValue pia_sha256(PValue data) {
    unsigned char digest[32];
    pia_require_str(data, "sha256");
    pia_sha256_digest((const unsigned char *)data.data, data.len, digest);
    return pia_str_len((const char *)digest, 32);
}

PValue pia_hmac_sha256(PValue key, PValue data) {
    unsigned char digest[32];
    pia_require_str(key, "hmac_sha256");
    pia_require_str(data, "hmac_sha256");
    pia_hmac_sha256_parts((const unsigned char *)key.data, key.len,
                          (const unsigned char *)data.data, data.len, NULL, 0,
                          digest);
    return pia_str_len((const char *)digest, 32);
}

PValue pia_pbkdf2_sha256(PValue password, PValue salt, PValue iterations_value,
                         PValue dklen_value) {
    PiaBuf output;
    long long iterations = 0;
    long long dklen = 0;
    long long produced = 0;
    uint32_t block_index = 1;
    if (iterations_value.tag != P_INT || dklen_value.tag != P_INT) {
        pia_fail("pbkdf2_sha256 requires int iterations and length");
    }
    iterations = iterations_value.int_value;
    dklen = dklen_value.int_value;
    pia_require_str(password, "pbkdf2_sha256");
    pia_require_str(salt, "pbkdf2_sha256");
    if (iterations < 1 || iterations > PIA_PBKDF2_MAX_ITERATIONS) {
        return pia_err_value(pia_str("invalid iteration count"));
    }
    if (dklen < 1 || dklen > PIA_PBKDF2_MAX_DKLEN) {
        return pia_err_value(pia_str("invalid derived key length"));
    }
    pia_buf_init(&output);
    while (produced < dklen) {
        unsigned char counter_be[4];
        unsigned char u[32];
        unsigned char t[32];
        long long round = 0;
        size_t take = 0;
        size_t index = 0;
        pia_store32_be(counter_be, block_index);
        pia_hmac_sha256_parts((const unsigned char *)password.data,
                              password.len,
                              (const unsigned char *)salt.data, salt.len,
                              counter_be, 4, u);
        memcpy(t, u, 32);
        for (round = 1; round < iterations; round++) {
            pia_hmac_sha256_parts((const unsigned char *)password.data,
                                  password.len, u, 32, NULL, 0, u);
            for (index = 0; index < 32; index++) {
                t[index] = (unsigned char)(t[index] ^ u[index]);
            }
        }
        take = (size_t)((dklen - produced) < 32 ? (dklen - produced) : 32);
        pia_buf_add_len(&output, (const char *)t, take);
        produced += (long long)take;
        block_index++;
    }
    return pia_ok_value(pia_buf_to_str(&output));
}

PValue pia_crypto_random_bytes(PValue count_value) {
    PiaBuf buffer;
    size_t wanted = 0;
    pia_buf_init(&buffer);
    if (count_value.tag != P_INT) pia_fail("random_bytes requires int count");
    if (count_value.int_value < 0 ||
        count_value.int_value > (long long)PIA_MAX_RANDOM_BYTES) {
        return pia_err_value(pia_str("invalid random byte count"));
    }
    wanted = (size_t)count_value.int_value;
    if (wanted == 0) return pia_ok_value(pia_str_len("", 0));
    pia_buf_grow(&buffer, wanted);
    if (!pia_fill_random((unsigned char *)buffer.data, wanted)) {
        if (buffer.data != NULL) pia_gc_free(buffer.data);
        return pia_err_value(pia_str("no OS randomness source available"));
    }
    buffer.len = wanted;
    buffer.data[wanted] = '\0';
    return pia_ok_value(pia_buf_to_str(&buffer));
}

static uint32_t pia_rotl32(uint32_t value, unsigned bits) {
    return (value << bits) | (value >> (32U - bits));
}

static void pia_quarter_round(uint32_t state[16], int a, int b, int c,
                              int d) {
    state[a] += state[b];
    state[d] ^= state[a];
    state[d] = pia_rotl32(state[d], 16);
    state[c] += state[d];
    state[b] ^= state[c];
    state[b] = pia_rotl32(state[b], 12);
    state[a] += state[b];
    state[d] ^= state[a];
    state[d] = pia_rotl32(state[d], 8);
    state[c] += state[d];
    state[b] ^= state[c];
    state[b] = pia_rotl32(state[b], 7);
}

static void pia_chacha20_block(const unsigned char key[32],
                               const unsigned char nonce[12],
                               uint32_t counter, unsigned char out[64]) {
    uint32_t state[16];
    uint32_t working[16];
    int index = 0;
    int round = 0;
    state[0] = 0x61707865U;
    state[1] = 0x3320646eU;
    state[2] = 0x79622d32U;
    state[3] = 0x6b206574U;
    for (index = 0; index < 8; index++) {
        state[4 + index] = pia_load32_le(key + index * 4);
    }
    state[12] = counter;
    state[13] = pia_load32_le(nonce);
    state[14] = pia_load32_le(nonce + 4);
    state[15] = pia_load32_le(nonce + 8);
    memcpy(working, state, sizeof(state));
    for (round = 0; round < 10; round++) {
        pia_quarter_round(working, 0, 4, 8, 12);
        pia_quarter_round(working, 1, 5, 9, 13);
        pia_quarter_round(working, 2, 6, 10, 14);
        pia_quarter_round(working, 3, 7, 11, 15);
        pia_quarter_round(working, 0, 5, 10, 15);
        pia_quarter_round(working, 1, 6, 11, 12);
        pia_quarter_round(working, 2, 7, 8, 13);
        pia_quarter_round(working, 3, 4, 9, 14);
    }
    for (index = 0; index < 16; index++) {
        pia_store32_le(out + index * 4, working[index] + state[index]);
    }
}

static void pia_chacha20_apply(const unsigned char key[32],
                               const unsigned char nonce[12],
                               uint32_t counter,
                               const unsigned char *input, size_t len,
                               PiaBuf *output) {
    size_t offset = 0;
    while (offset < len) {
        unsigned char keystream[64];
        unsigned char block[64];
        size_t take = len - offset;
        size_t index = 0;
        if (take > 64) take = 64;
        pia_chacha20_block(key, nonce, counter, keystream);
        for (index = 0; index < take; index++) {
            block[index] =
                (unsigned char)(input[offset + index] ^ keystream[index]);
        }
        pia_buf_add_len(output, (const char *)block, take);
        offset += take;
        counter++;
    }
}

#define PIA_POLY_MASK 0x3ffffffULL

typedef struct {
    uint64_t h[5];
    uint64_t r[5];
    uint64_t s[5];
} PiaPoly1305;

static void pia_poly1305_load_limb(const unsigned char *bytes,
                                   uint64_t limbs[5]) {
    uint32_t t0 = pia_load32_le(bytes);
    uint32_t t1 = pia_load32_le(bytes + 4);
    uint32_t t2 = pia_load32_le(bytes + 8);
    uint32_t t3 = pia_load32_le(bytes + 12);
    limbs[0] = (uint64_t)(t0 & 0x3ffffffU);
    limbs[1] = (uint64_t)(((t0 >> 26) | (t1 << 6)) & 0x3ffffffU);
    limbs[2] = (uint64_t)(((t1 >> 20) | (t2 << 12)) & 0x3ffffffU);
    limbs[3] = (uint64_t)(((t2 >> 14) | (t3 << 18)) & 0x3ffffffU);
    limbs[4] = (uint64_t)((t3 >> 8) & 0x3ffffffU);
}

static void pia_poly1305_init(PiaPoly1305 *ctx, const unsigned char key[32]) {
    uint64_t *r = ctx->r;
    int index = 0;
    for (index = 0; index < 5; index++) {
        ctx->h[index] = 0;
    }
    pia_poly1305_load_limb(key, r);
    /* Clamp r per RFC 8439 section 2.5.2. */
    r[1] &= 0x3ffff03ULL;
    r[2] &= 0x3ffc0ffULL;
    r[3] &= 0x3f03fffULL;
    r[4] &= 0x00fffffULL;
    /* s holds 5*r for the multiplication; s[0] is never used there. The
       second key half (pad) is loaded separately at finalization. */
    ctx->s[0] = 0;
    for (index = 1; index < 5; index++) {
        ctx->s[index] = r[index] * 5ULL;
    }
}

static void pia_poly1305_block(PiaPoly1305 *ctx, const unsigned char block[16],
                               int hibit) {
    uint64_t *h = ctx->h;
    uint64_t *r = ctx->r;
    uint64_t *s = ctx->s;
    uint64_t t[5];
    uint64_t d[5];
    uint64_t carry = 0;
    pia_poly1305_load_limb(block, t);
    h[0] += t[0];
    h[1] += t[1];
    h[2] += t[2];
    h[3] += t[3];
    h[4] += t[4] | (hibit ? (1ULL << 24) : 0ULL);
    d[0] = h[0] * r[0] + h[1] * s[4] + h[2] * s[3] + h[3] * s[2] + h[4] * s[1];
    d[1] = h[0] * r[1] + h[1] * r[0] + h[2] * s[4] + h[3] * s[3] + h[4] * s[2];
    d[2] = h[0] * r[2] + h[1] * r[1] + h[2] * r[0] + h[3] * s[4] + h[4] * s[3];
    d[3] = h[0] * r[3] + h[1] * r[2] + h[2] * r[1] + h[3] * r[0] + h[4] * s[4];
    d[4] = h[0] * r[4] + h[1] * r[3] + h[2] * r[2] + h[3] * r[1] + h[4] * r[0];
    carry = d[0] >> 26;
    h[0] = d[0] & PIA_POLY_MASK;
    d[1] += carry;
    carry = d[1] >> 26;
    h[1] = d[1] & PIA_POLY_MASK;
    d[2] += carry;
    carry = d[2] >> 26;
    h[2] = d[2] & PIA_POLY_MASK;
    d[3] += carry;
    carry = d[3] >> 26;
    h[3] = d[3] & PIA_POLY_MASK;
    d[4] += carry;
    carry = d[4] >> 26;
    h[4] = d[4] & PIA_POLY_MASK;
    h[0] += carry * 5ULL;
    carry = h[0] >> 26;
    h[0] &= PIA_POLY_MASK;
    h[1] += carry;
}

static void pia_poly1305_carry(uint64_t h[5]) {
    uint64_t carry = 0;
    carry = h[1] >> 26;
    h[1] &= PIA_POLY_MASK;
    h[2] += carry;
    carry = h[2] >> 26;
    h[2] &= PIA_POLY_MASK;
    h[3] += carry;
    carry = h[3] >> 26;
    h[3] &= PIA_POLY_MASK;
    h[4] += carry;
    carry = h[4] >> 26;
    h[4] &= PIA_POLY_MASK;
    h[0] += carry * 5ULL;
    carry = h[0] >> 26;
    h[0] &= PIA_POLY_MASK;
    h[1] += carry;
}

static void pia_poly1305_finish(PiaPoly1305 *ctx, const uint64_t pad[5],
                                unsigned char tag[16]) {
    uint64_t prime[5];
    int compare = 0;
    int index = 0;
    pia_poly1305_carry(ctx->h);
    pia_poly1305_carry(ctx->h);
    prime[0] = PIA_POLY_MASK - 4ULL;
    prime[1] = PIA_POLY_MASK;
    prime[2] = PIA_POLY_MASK;
    prime[3] = PIA_POLY_MASK;
    prime[4] = PIA_POLY_MASK;
    for (index = 4; index >= 0; index--) {
        if (ctx->h[index] > prime[index]) {
            compare = 1;
            break;
        }
        if (ctx->h[index] < prime[index]) {
            compare = -1;
            break;
        }
    }
    if (compare >= 0) {
        uint64_t borrow = 0;
        for (index = 0; index < 5; index++) {
            uint64_t subtrahend = prime[index] + borrow;
            borrow = ctx->h[index] < subtrahend ? 1 : 0;
            ctx->h[index] -= subtrahend;
        }
    }
    for (index = 0; index < 5; index++) {
        ctx->h[index] += pad[index];
    }
    pia_poly1305_carry(ctx->h);
    {
        uint64_t bits = 0;
        unsigned int bits_in = 0;
        unsigned int out_index = 0;
        for (index = 0; index < 5 && out_index < 16; index++) {
            bits |= ctx->h[index] << bits_in;
            bits_in += 26;
            while (bits_in >= 8 && out_index < 16) {
                tag[out_index] = (unsigned char)(bits & 0xffULL);
                bits >>= 8;
                bits_in -= 8;
                out_index++;
            }
        }
        while (out_index < 16) {
            tag[out_index] = 0;
            out_index++;
        }
    }
}

static void pia_poly1305_mac(const unsigned char *data, size_t len,
                             const unsigned char key[32],
                             unsigned char tag[16]) {
    PiaPoly1305 ctx;
    uint64_t pad[5];
    pia_poly1305_init(&ctx, key);
    pia_poly1305_load_limb(key + 16, pad);
    while (len >= 16) {
        pia_poly1305_block(&ctx, data, 1);
        data += 16;
        len -= 16;
    }
    if (len > 0) {
        unsigned char block[16];
        memset(block, 0, sizeof(block));
        memcpy(block, data, len);
        block[len] = 1;
        pia_poly1305_block(&ctx, block, 0);
    }
    pia_poly1305_finish(&ctx, pad, tag);

}

static void pia_poly1305_aead_tag(const unsigned char key[32],
                                  const unsigned char nonce[12],
                                  const unsigned char *aad, size_t aad_len,
                                  const unsigned char *ciphertext,
                                  size_t ciphertext_len,
                                  unsigned char tag[16]) {
    unsigned char first_block[64];
    unsigned char poly_key[32];
    PiaBuf mac_data;
    size_t padding = 0;
    size_t index = 0;
    unsigned char lengths[16];
    pia_chacha20_block(key, nonce, 0, first_block);
    memcpy(poly_key, first_block, 32);
    pia_buf_init(&mac_data);
    if (aad_len > 0) pia_buf_add_len(&mac_data, (const char *)aad, aad_len);
    padding = (16 - (aad_len % 16)) % 16;
    for (index = 0; index < padding; index++) pia_buf_char(&mac_data, '\0');
    if (ciphertext_len > 0) {
        pia_buf_add_len(&mac_data, (const char *)ciphertext, ciphertext_len);
    }
    padding = (16 - (ciphertext_len % 16)) % 16;
    for (index = 0; index < padding; index++) pia_buf_char(&mac_data, '\0');
    for (index = 0; index < 8; index++) {
        lengths[index] = (unsigned char)(((uint64_t)aad_len) >> (index * 8));
        lengths[8 + index] =
            (unsigned char)(((uint64_t)ciphertext_len) >> (index * 8));
    }
    pia_buf_add_len(&mac_data, (const char *)lengths, 16);
    pia_poly1305_mac((const unsigned char *)mac_data.data, mac_data.len,
                     poly_key, tag);
    if (mac_data.data != NULL) pia_gc_free(mac_data.data);
}

static int pia_aead_check_key_nonce(PValue key, PValue nonce,
                                    const char *operation) {
    pia_require_str(key, operation);
    pia_require_str(nonce, operation);
    if (key.len != 32) return 0;
    if (nonce.len != 12) return 0;
    return 1;
}

PValue pia_chacha20_poly1305_encrypt(PValue key, PValue nonce,
                                     PValue plaintext, PValue aad) {
    PiaBuf ciphertext;
    unsigned char tag[16];
    if (!pia_aead_check_key_nonce(key, nonce, "chacha20_poly1305_encrypt")) {
        if (key.len != 32) {
            return pia_err_value(pia_str("key must be 32 bytes"));
        }
        return pia_err_value(pia_str("nonce must be 12 bytes"));
    }
    pia_require_str(plaintext, "chacha20_poly1305_encrypt");
    pia_require_str(aad, "chacha20_poly1305_encrypt");
    pia_buf_init(&ciphertext);
    pia_chacha20_apply((const unsigned char *)key.data,
                       (const unsigned char *)nonce.data, 1,
                       (const unsigned char *)plaintext.data, plaintext.len,
                       &ciphertext);
    pia_poly1305_aead_tag((const unsigned char *)key.data,
                          (const unsigned char *)nonce.data,
                          (const unsigned char *)aad.data, aad.len,
                          (const unsigned char *)ciphertext.data,
                          ciphertext.len, tag);
    pia_buf_add_len(&ciphertext, (const char *)tag, 16);
    return pia_ok_value(pia_buf_to_str(&ciphertext));
}

PValue pia_chacha20_poly1305_decrypt(PValue key, PValue nonce,
                                     PValue ciphertext, PValue aad) {
    unsigned char expected[16];
    size_t ciphertext_len = 0;
    unsigned char difference = 0;
    PiaBuf plaintext;
    size_t index = 0;
    if (!pia_aead_check_key_nonce(key, nonce, "chacha20_poly1305_decrypt")) {
        if (key.len != 32) {
            return pia_err_value(pia_str("key must be 32 bytes"));
        }
        return pia_err_value(pia_str("nonce must be 12 bytes"));
    }
    pia_require_str(ciphertext, "chacha20_poly1305_decrypt");
    pia_require_str(aad, "chacha20_poly1305_decrypt");
    if (ciphertext.len < 16) {
        return pia_err_value(pia_str("ciphertext too short"));
    }
    ciphertext_len = ciphertext.len - 16;
    pia_poly1305_aead_tag((const unsigned char *)key.data,
                          (const unsigned char *)nonce.data,
                          (const unsigned char *)aad.data, aad.len,
                          (const unsigned char *)ciphertext.data,
                          ciphertext_len, expected);
    for (index = 0; index < 16; index++) {
        difference = (unsigned char)(
            difference |
            (expected[index] ^ ciphertext.data[ciphertext_len + index]));
    }
    if (difference != 0) {
        return pia_err_value(pia_str("authentication failed"));
    }
    pia_buf_init(&plaintext);
    pia_chacha20_apply((const unsigned char *)key.data,
                       (const unsigned char *)nonce.data, 1,
                       (const unsigned char *)ciphertext.data, ciphertext_len,
                       &plaintext);
    return pia_ok_value(pia_buf_to_str(&plaintext));
}

/* Streaming hashes/AEAD: fixed handle tables of heap contexts.
   SHA-256 contexts wrap the one-shot streaming state directly;
   ChaCha20-Poly1305 streams absorb AAD, then ciphertext, then the
   length block through a re-filtered Poly1305 (see
   pia_poly1305_finish). Decrypt streams release plaintext before
   the tag is checked at finalization — verify the tag before
   trusting streamed plaintext. */
#define PIA_STREAM_MAX_HANDLES 64

static PiaSha256 *pia_sha256_handles[PIA_STREAM_MAX_HANDLES];
static pthread_mutex_t pia_sha256_stream_lock = PTHREAD_MUTEX_INITIALIZER;

PValue pia_sha256_stream_new(void) {
    PiaSha256 *ctx = (PiaSha256 *)pia_xmalloc(sizeof(PiaSha256));
    int handle = -1;
    pia_sha256_init(ctx);
    ctx->refs = 1;
    ctx->dead = 0;
    pthread_mutex_lock(&pia_sha256_stream_lock);
    for (int index = 0; index < PIA_STREAM_MAX_HANDLES; index++) {
        if (pia_sha256_handles[index] == NULL) {
            handle = index;
            pia_sha256_handles[index] = ctx;
            break;
        }
    }
    pthread_mutex_unlock(&pia_sha256_stream_lock);
    if (handle < 0) {
        pia_gc_free(ctx);
        return pia_err_value(pia_str("too many hash contexts"));
    }
    return pia_ok_value(pia_int((long long)handle + 1));
}

static void pia_sha256_stream_release(PiaSha256 *ctx) {
    int do_free = 0;
    pthread_mutex_lock(&pia_sha256_stream_lock);
    ctx->refs--;
    do_free = ctx->dead && ctx->refs <= 0;
    pthread_mutex_unlock(&pia_sha256_stream_lock);
    if (do_free) pia_gc_free(ctx);
}

static PiaSha256 *pia_sha256_stream_lookup(PValue handle_value,
                                           const char *operation) {
    long long handle = 0;
    PiaSha256 *ctx = NULL;
    if (handle_value.tag != P_INT) pia_fail2(operation, "requires int handle");
    handle = handle_value.int_value;
    if (handle < 1 || handle > PIA_STREAM_MAX_HANDLES) return NULL;
    pthread_mutex_lock(&pia_sha256_stream_lock);
    ctx = pia_sha256_handles[handle - 1];
    if (ctx != NULL) ctx->refs++;
    pthread_mutex_unlock(&pia_sha256_stream_lock);
    return ctx;
}

PValue pia_sha256_stream_update(PValue handle_value, PValue data) {
    PiaSha256 *ctx = pia_sha256_stream_lookup(handle_value, "sha256_update");
    if (ctx == NULL) return pia_err_value(pia_str("invalid hash context"));
    pia_require_str(data, "sha256_update");
    pia_sha256_update(ctx, (const unsigned char *)data.data, data.len);
    pia_sha256_stream_release(ctx);
    return pia_ok_value(pia_unit());
}

PValue pia_sha256_stream_final(PValue handle_value) {
    long long handle = 0;
    PiaSha256 *ctx = NULL;
    unsigned char digest[32];
    if (handle_value.tag != P_INT) pia_fail("sha256_final requires int handle");
    handle = handle_value.int_value;
    if (handle < 1 || handle > PIA_STREAM_MAX_HANDLES) {
        return pia_err_value(pia_str("invalid hash context"));
    }
    pthread_mutex_lock(&pia_sha256_stream_lock);
    ctx = pia_sha256_handles[handle - 1];
    pia_sha256_handles[handle - 1] = NULL;
    if (ctx != NULL) ctx->dead = 1;
    pthread_mutex_unlock(&pia_sha256_stream_lock);
    if (ctx == NULL) return pia_err_value(pia_str("invalid hash context"));
    pia_sha256_final(ctx, digest);
    pia_sha256_stream_release(ctx);
    return pia_ok_value(pia_str_len((const char *)digest, 32));
}

typedef struct {
    unsigned char key[32];
    unsigned char nonce[12];
    uint32_t counter;
    unsigned char keystream[64];
    size_t keystream_pos;
    PiaPoly1305 mac;
    uint64_t poly_pad[5];
    unsigned char pending[16];
    size_t pending_len;
    uint64_t aad_len;
    uint64_t ct_len;
    int in_data_phase;
    int decrypt;
    int refs;
    int dead;
} PiaAeadStream;

static PiaAeadStream *pia_aead_handles[PIA_STREAM_MAX_HANDLES];
static pthread_mutex_t pia_aead_stream_lock = PTHREAD_MUTEX_INITIALIZER;

static void pia_polystream_absorb(PiaAeadStream *stream,
                                  const unsigned char *data, size_t len) {
    while (len > 0) {
        size_t take = 16 - stream->pending_len;
        if (take > len) take = len;
        memcpy(stream->pending + stream->pending_len, data, take);
        stream->pending_len += take;
        data += take;
        len -= take;
        if (stream->pending_len == 16) {
            pia_poly1305_block(&stream->mac, stream->pending, 1);
            stream->pending_len = 0;
        }
    }
}

static void pia_polystream_pad16(PiaAeadStream *stream) {
    static const unsigned char zeros[16] = {0};
    if (stream->pending_len != 0)
        pia_polystream_absorb(stream, zeros, 16 - stream->pending_len);
}

static void pia_aead_stream_begin_data(PiaAeadStream *stream) {
    if (!stream->in_data_phase) {
        pia_polystream_pad16(stream);
        stream->in_data_phase = 1;
    }
}

static void pia_aead_stream_finish_tag(PiaAeadStream *stream,
                                       unsigned char tag[16]) {
    unsigned char lengths[16];
    pia_aead_stream_begin_data(stream);
    pia_polystream_pad16(stream);
    for (int index = 0; index < 8; index++) {
        lengths[index] =
            (unsigned char)((stream->aad_len >> (index * 8)) & 0xff);
        lengths[8 + index] =
            (unsigned char)((stream->ct_len >> (index * 8)) & 0xff);
    }
    pia_polystream_absorb(stream, lengths, 16);
    if (stream->pending_len > 0) {
        unsigned char block[16];
        memset(block, 0, sizeof(block));
        memcpy(block, stream->pending, stream->pending_len);
        block[stream->pending_len] = 1;
        pia_poly1305_block(&stream->mac, block, 0);
        stream->pending_len = 0;
    }
    pia_poly1305_finish(&stream->mac, stream->poly_pad, tag);
}

/* Drop one reference; on the last drop of a dead context, wipe
   key material before freeing. Caller holds one reference. */
static void pia_aead_stream_release(PiaAeadStream *stream) {
    int do_free = 0;
    pthread_mutex_lock(&pia_aead_stream_lock);
    stream->refs--;
    do_free = stream->dead && stream->refs <= 0;
    if (do_free) {
        memset(stream->key, 0, sizeof(stream->key));
        memset(stream->nonce, 0, sizeof(stream->nonce));
        memset(stream->keystream, 0, sizeof(stream->keystream));
        memset(stream->pending, 0, sizeof(stream->pending));
        memset(&stream->mac, 0, sizeof(stream->mac));
    }
    pthread_mutex_unlock(&pia_aead_stream_lock);
    if (do_free) pia_gc_free(stream);
}

static PValue pia_aead_stream_new(PValue key, PValue nonce, PValue aad,
                                  int decrypt, const char *operation) {
    PiaAeadStream *stream = NULL;
    unsigned char first_block[64];
    unsigned char poly_key[32];
    int handle = -1;
    if (!pia_aead_check_key_nonce(key, nonce, operation)) {
        return pia_err_value(pia_str("key must be 32 bytes, nonce 12 bytes"));
    }
    pia_require_str(aad, operation);
    stream = (PiaAeadStream *)pia_xmalloc(sizeof(PiaAeadStream));
    memset(stream, 0, sizeof(PiaAeadStream));
    memcpy(stream->key, key.data, 32);
    memcpy(stream->nonce, nonce.data, 12);
    stream->counter = 1;
    stream->keystream_pos = 64;
    stream->aad_len = aad.len;
    stream->decrypt = decrypt;
    pia_chacha20_block(stream->key, stream->nonce, 0, first_block);
    memcpy(poly_key, first_block, 32);
    pia_poly1305_init(&stream->mac, poly_key);
    pia_poly1305_load_limb(poly_key + 16, stream->poly_pad);
    if (aad.len > 0)
        pia_polystream_absorb(stream, (const unsigned char *)aad.data,
                              aad.len);
    stream->refs = 1;
    stream->dead = 0;
    pthread_mutex_lock(&pia_aead_stream_lock);
    for (int index = 0; index < PIA_STREAM_MAX_HANDLES; index++) {
        if (pia_aead_handles[index] == NULL) {
            handle = index;
            pia_aead_handles[index] = stream;
            break;
        }
    }
    pthread_mutex_unlock(&pia_aead_stream_lock);
    if (handle < 0) {
        stream->dead = 1;
        pia_aead_stream_release(stream);
        return pia_err_value(pia_str("too many AEAD contexts"));
    }
    return pia_ok_value(pia_int((long long)handle + 1));
}

PValue pia_aead_enc_new(PValue key, PValue nonce, PValue aad) {
    return pia_aead_stream_new(key, nonce, aad, 0, "aead_enc_new");
}

PValue pia_aead_dec_new(PValue key, PValue nonce, PValue aad) {
    return pia_aead_stream_new(key, nonce, aad, 1, "aead_dec_new");
}

static PiaAeadStream *pia_aead_stream_lookup(PValue handle_value,
                                             const char *operation) {
    long long handle = 0;
    PiaAeadStream *stream = NULL;
    if (handle_value.tag != P_INT) pia_fail2(operation, "requires int handle");
    handle = handle_value.int_value;
    if (handle < 1 || handle > PIA_STREAM_MAX_HANDLES) return NULL;
    pthread_mutex_lock(&pia_aead_stream_lock);
    stream = pia_aead_handles[handle - 1];
    if (stream != NULL) stream->refs++;
    pthread_mutex_unlock(&pia_aead_stream_lock);
    return stream;
}

static PiaAeadStream *pia_aead_stream_take(PValue handle_value,
                                           const char *operation) {
    long long handle = 0;
    PiaAeadStream *stream = NULL;
    if (handle_value.tag != P_INT) pia_fail2(operation, "requires int handle");
    handle = handle_value.int_value;
    if (handle < 1 || handle > PIA_STREAM_MAX_HANDLES) return NULL;
    pthread_mutex_lock(&pia_aead_stream_lock);
    stream = pia_aead_handles[handle - 1];
    pia_aead_handles[handle - 1] = NULL;
    if (stream != NULL) stream->dead = 1;
    pthread_mutex_unlock(&pia_aead_stream_lock);
    return stream;
}

PValue pia_aead_stream_update(PValue handle_value, PValue data) {
    PiaAeadStream *stream =
        pia_aead_stream_lookup(handle_value, "aead_stream_update");
    PiaBuf output;
    size_t offset = 0;
    if (stream == NULL) return pia_err_value(pia_str("invalid AEAD context"));
    pia_require_str(data, "aead_stream_update");
    pia_aead_stream_begin_data(stream);
    pia_buf_init(&output);
    while (offset < (size_t)data.len) {
        unsigned char chunk[64];
        size_t take = 0;
        size_t index = 0;
        if (stream->keystream_pos >= 64) {
            pia_chacha20_block(stream->key, stream->nonce, stream->counter,
                               stream->keystream);
            stream->counter++;
            stream->keystream_pos = 0;
        }
        take = 64 - stream->keystream_pos;
        if (take > (size_t)data.len - offset)
            take = (size_t)data.len - offset;
        for (index = 0; index < take; index++) {
            chunk[index] = (unsigned char)(
                (unsigned char)data.data[offset + index]
                ^ stream->keystream[stream->keystream_pos + index]);
        }
        if (stream->decrypt) {
            pia_polystream_absorb(
                stream, (const unsigned char *)data.data + offset, take);
        } else {
            pia_polystream_absorb(stream, chunk, take);
        }
        pia_buf_add_len(&output, (const char *)chunk, take);
        stream->ct_len += take;
        stream->keystream_pos += take;
        offset += take;
    }
    {
        PValue result = pia_ok_value(pia_buf_to_str(&output));
        pia_aead_stream_release(stream);
        return result;
    }
}

PValue pia_aead_enc_final(PValue handle_value) {
    PiaAeadStream *stream =
        pia_aead_stream_take(handle_value, "aead_enc_final");
    unsigned char tag[16];
    if (stream == NULL) return pia_err_value(pia_str("invalid AEAD context"));
    if (stream->decrypt) {
        pia_aead_stream_release(stream);
        return pia_err_value(pia_str("AEAD context is for decryption"));
    }
    pia_aead_stream_finish_tag(stream, tag);
    pia_aead_stream_release(stream);
    return pia_ok_value(pia_str_len((const char *)tag, 16));
}

PValue pia_aead_dec_final(PValue handle_value, PValue tag_value) {
    PiaAeadStream *stream = NULL;
    unsigned char expected[16];
    unsigned char difference = 0;
    if (tag_value.tag != P_STR) pia_fail("aead_dec_final requires str tag");
    if (tag_value.len != 16) {
        return pia_err_value(pia_str("tag must be 16 bytes"));
    }
    stream = pia_aead_stream_take(handle_value, "aead_dec_final");
    if (stream == NULL) return pia_err_value(pia_str("invalid AEAD context"));
    if (!stream->decrypt) {
        pia_aead_stream_release(stream);
        return pia_err_value(pia_str("AEAD context is for encryption"));
    }
    pia_aead_stream_finish_tag(stream, expected);
    pia_aead_stream_release(stream);
    for (int index = 0; index < 16; index++) {
        difference = (unsigned char)(
            difference
            | (expected[index] ^ (unsigned char)tag_value.data[index]));
    }
    if (difference != 0) {
        return pia_err_value(pia_str("authentication failed"));
    }
    return pia_ok_value(pia_unit());
}

/* SQLite executor behind std_sql, loaded lazily with dlopen (same
   optional-dependency policy as the EVP/TLS blocks). Untyped
   parameters are bound as TEXT (the SqlQuery API carries
   list[str]); the typed API binds SqlText/SqlInt/SqlReal/SqlNull.
   Cells come back as TEXT via sqlite3_column_text (length from
   sqlite3_column_bytes when available, so embedded NULs survive),
   with SQL NULL mapped to "" (lossy: NULL and empty string are
   indistinguishable). */
#if defined(__linux__)
typedef struct PiaSqliteDb PiaSqliteDb;
typedef struct PiaSqliteStmt PiaSqliteStmt;
typedef int (*PiaFnSqlOpen)(const char *, PiaSqliteDb **);
typedef int (*PiaFnSqlClose)(PiaSqliteDb *);
typedef int (*PiaFnSqlBusyTimeout)(PiaSqliteDb *, int);
typedef int (*PiaFnSqlPrepare)(PiaSqliteDb *, const char *, int,
                               PiaSqliteStmt **, const char **);
typedef int (*PiaFnSqlBindText)(PiaSqliteStmt *, int, const char *, int, void *);
typedef int (*PiaFnSqlBindInt64)(PiaSqliteStmt *, int, long long);
typedef int (*PiaFnSqlBindDouble)(PiaSqliteStmt *, int, double);
typedef int (*PiaFnSqlBindNull)(PiaSqliteStmt *, int);
typedef int (*PiaFnSqlBindCount)(PiaSqliteStmt *);
typedef int (*PiaFnSqlStep)(PiaSqliteStmt *);
typedef const unsigned char *(*PiaFnSqlColumnText)(PiaSqliteStmt *, int);
typedef int (*PiaFnSqlColumnBytes)(PiaSqliteStmt *, int);
typedef int (*PiaFnSqlColumnCount)(PiaSqliteStmt *);
typedef int (*PiaFnSqlColumnType)(PiaSqliteStmt *, int);
typedef int (*PiaFnSqlFinalize)(PiaSqliteStmt *);
typedef const char *(*PiaFnSqlErrmsg)(PiaSqliteDb *);
typedef int (*PiaFnSqlChanges)(PiaSqliteDb *);

typedef struct {
    int available;
    PiaFnSqlOpen open;
    PiaFnSqlClose close;
    PiaFnSqlBusyTimeout busy_timeout;
    PiaFnSqlPrepare prepare;
    PiaFnSqlBindText bind_text;
    PiaFnSqlBindInt64 bind_int64;
    PiaFnSqlBindDouble bind_double;
    PiaFnSqlBindNull bind_null;
    PiaFnSqlBindCount bind_parameter_count;
    PiaFnSqlStep step;
    PiaFnSqlColumnText column_text;
    PiaFnSqlColumnBytes column_bytes;
    PiaFnSqlColumnCount column_count;
    PiaFnSqlColumnType column_type;
    PiaFnSqlFinalize finalize;
    PiaFnSqlErrmsg errmsg;
    PiaFnSqlChanges changes;
} PiaSqliteDl;

static PiaSqliteDl pia_sqlite_dl;
static pthread_once_t pia_sqlite_once = PTHREAD_ONCE_INIT;

static void pia_sqlite_load_once(void) {
    void *handle = pia_dlopen_fallback("libsqlite3.so.3", "libsqlite3.so");
    if (handle == NULL) return;
#define PIA_SQL_LOAD(field, name)                                          \
    do {                                                                   \
        void *pia_sym = dlsym(handle, name);                               \
        if (pia_sym != NULL)                                               \
            memcpy(&pia_sqlite_dl.field, &pia_sym, sizeof(pia_sym));       \
    } while (0)
    PIA_SQL_LOAD(open, "sqlite3_open");
    PIA_SQL_LOAD(close, "sqlite3_close");
    PIA_SQL_LOAD(busy_timeout, "sqlite3_busy_timeout");
    PIA_SQL_LOAD(prepare, "sqlite3_prepare_v2");
    PIA_SQL_LOAD(bind_text, "sqlite3_bind_text");
    PIA_SQL_LOAD(bind_int64, "sqlite3_bind_int64");
    PIA_SQL_LOAD(bind_double, "sqlite3_bind_double");
    PIA_SQL_LOAD(bind_null, "sqlite3_bind_null");
    PIA_SQL_LOAD(bind_parameter_count, "sqlite3_bind_parameter_count");
    PIA_SQL_LOAD(step, "sqlite3_step");
    PIA_SQL_LOAD(column_text, "sqlite3_column_text");
    PIA_SQL_LOAD(column_bytes, "sqlite3_column_bytes");
    PIA_SQL_LOAD(column_count, "sqlite3_column_count");
    PIA_SQL_LOAD(column_type, "sqlite3_column_type");
    PIA_SQL_LOAD(finalize, "sqlite3_finalize");
    PIA_SQL_LOAD(errmsg, "sqlite3_errmsg");
    PIA_SQL_LOAD(changes, "sqlite3_changes");
#undef PIA_SQL_LOAD
    pia_sqlite_dl.available =
        pia_sqlite_dl.open != NULL && pia_sqlite_dl.close != NULL
        && pia_sqlite_dl.busy_timeout != NULL
        && pia_sqlite_dl.prepare != NULL
        && pia_sqlite_dl.bind_text != NULL
        && pia_sqlite_dl.bind_parameter_count != NULL
        && pia_sqlite_dl.step != NULL
        && pia_sqlite_dl.column_text != NULL
        && pia_sqlite_dl.column_count != NULL
        && pia_sqlite_dl.column_type != NULL
        && pia_sqlite_dl.finalize != NULL
        && pia_sqlite_dl.errmsg != NULL
        && pia_sqlite_dl.changes != NULL;
}

static int pia_sqlite_available(void) {
    pthread_once(&pia_sqlite_once, pia_sqlite_load_once);
    return pia_sqlite_dl.available;
}

#define PIA_SQLITE_OK 0
#define PIA_SQLITE_ROW 100
#define PIA_SQLITE_DONE 101
#define PIA_SQLITE_NULL 5

static PValue pia_sqlite_error(PiaSqliteDb *db, const char *fallback) {
    const char *message = db != NULL ? pia_sqlite_dl.errmsg(db) : NULL;
    return pia_err_value(pia_str(message != NULL ? message : fallback));
}

/* Open [db_path], prepare the single statement in [sql], bind
   [params] as TEXT. On error returns 0 and sets [*error]. */
static void pia_sql_require_shapes(PValue db_path, PValue sql, PValue params) {
    if (db_path.tag != P_STR || sql.tag != P_STR || params.tag != P_LIST) {
        pia_fail("sql execution requires str path, sql and params");
    }
}

static int pia_sqlite_prepare_bound(PValue db_path, PValue sql,
                                    PValue params, int typed,
                                    PiaSqliteDb **db_out,
                                    PiaSqliteStmt **stmt_out,
                                    PValue *error) {
    PiaSqliteDb *db = NULL;
    PiaSqliteStmt *stmt = NULL;
    const char *tail = NULL;
    int rc = 0;
    *db_out = NULL;
    *stmt_out = NULL;
    pia_sql_require_shapes(db_path, sql, params);
    if (sql.len > (size_t)INT_MAX) {
        *error = pia_err_value(pia_str("sql statement too large"));
        return 0;
    }
    if (memchr(db_path.data, '\0', db_path.len) != NULL) {
        *error = pia_err_value(pia_str("invalid database path"));
        return 0;
    }
    rc = pia_sqlite_dl.open(db_path.data, &db);
    if (rc != PIA_SQLITE_OK) {
        *error = pia_sqlite_error(db, "cannot open database");
        if (db != NULL) pia_sqlite_dl.close(db);
        return 0;
    }
    if (pia_sqlite_dl.busy_timeout(db, 5000) != PIA_SQLITE_OK) {
        *error = pia_sqlite_error(db, "cannot set busy timeout");
        pia_sqlite_dl.close(db);
        return 0;
    }
    rc = pia_sqlite_dl.prepare(db, sql.data, (int)sql.len, &stmt, &tail);
    if (rc != PIA_SQLITE_OK || stmt == NULL) {
        *error = pia_sqlite_error(db, "cannot prepare statement");
        pia_sqlite_dl.close(db);
        return 0;
    }
    if (tail != NULL) {
        while (*tail == ' ' || *tail == '\t' || *tail == '\n'
               || *tail == '\r' || *tail == ';') {
            tail++;
        }
        if (*tail != '\0') {
            *error = pia_err_value(pia_str("multiple statements not allowed"));
            goto fail;
        }
    }
    if (pia_sqlite_dl.bind_parameter_count(stmt)
        != (int)params.item_count) {
        *error = pia_err_value(pia_str("parameter count mismatch"));
        goto fail;
    }
    for (size_t index = 0; index < params.item_count; index++) {
        PValue param = params.items[index];
        if (!typed) {
            if (param.tag != P_STR) pia_fail("sql parameters must be str");
            rc = pia_sqlite_dl.bind_text(stmt, (int)index + 1, param.data,
                                         (int)param.len,
                                         (void *)(uintptr_t)-1);
        } else if (param.tag == P_ENUM && param.name != NULL
                   && strcmp(param.name, "SqlText") == 0) {
            if (param.item_count != 1 || param.items[0].tag != P_STR) {
                *error = pia_err_value(pia_str("SqlText requires str value"));
                goto fail;
            }
            rc = pia_sqlite_dl.bind_text(stmt, (int)index + 1,
                                         param.items[0].data,
                                         (int)param.items[0].len,
                                         (void *)(uintptr_t)-1);
        } else if (param.tag == P_ENUM && param.name != NULL
                   && strcmp(param.name, "SqlInt") == 0) {
            if (param.item_count != 1 || param.items[0].tag != P_INT) {
                *error = pia_err_value(pia_str("SqlInt requires int value"));
                goto fail;
            }
            if (pia_sqlite_dl.bind_int64 == NULL) {
                *error = pia_err_value(pia_str("typed SQL unavailable (sqlite3_bind_int64)"));
                goto fail;
            }
            rc = pia_sqlite_dl.bind_int64(stmt, (int)index + 1,
                                          param.items[0].int_value);
        } else if (param.tag == P_ENUM && param.name != NULL
                   && strcmp(param.name, "SqlReal") == 0) {
            if (param.item_count != 1 || param.items[0].tag != P_FLOAT) {
                *error = pia_err_value(pia_str("SqlReal requires float value"));
                goto fail;
            }
            if (pia_sqlite_dl.bind_double == NULL) {
                *error = pia_err_value(pia_str("typed SQL unavailable (sqlite3_bind_double)"));
                goto fail;
            }
            rc = pia_sqlite_dl.bind_double(stmt, (int)index + 1,
                                           param.items[0].float_value);
        } else if (param.tag == P_ENUM && param.name != NULL
                   && strcmp(param.name, "SqlNull") == 0) {
            if (pia_sqlite_dl.bind_null == NULL) {
                *error = pia_err_value(pia_str("typed SQL unavailable (sqlite3_bind_null)"));
                goto fail;
            }
            rc = pia_sqlite_dl.bind_null(stmt, (int)index + 1);
        } else {
            *error = pia_err_value(pia_str("typed sql parameters must be SqlParam values"));
            goto fail;
        }
        if (rc != PIA_SQLITE_OK) {
            *error = pia_sqlite_error(db, "cannot bind parameter");
            goto fail;
        }
    }
    *db_out = db;
    *stmt_out = stmt;
    return 1;

fail:
    pia_sqlite_dl.finalize(stmt);
    pia_sqlite_dl.close(db);
    return 0;
}

static PValue pia_sql_exec_impl(PValue db_path, PValue sql, PValue params,
                                  int typed) {
    pia_require_grant("db.execute", db_path);
    PiaSqliteDb *db = NULL;
    PiaSqliteStmt *stmt = NULL;
    PValue error = pia_unit();
    int changes = 0;
    int rc = PIA_SQLITE_DONE;
    pia_sql_require_shapes(db_path, sql, params);
    if (!pia_sqlite_available()) {
        return pia_err_value(pia_str("SQLite library unavailable (libsqlite3)"));
    }
    if (!pia_sqlite_prepare_bound(db_path, sql, params, typed, &db, &stmt, &error))
        return error;
    do {
        rc = pia_sqlite_dl.step(stmt);
    } while (rc == PIA_SQLITE_ROW);
    if (rc != PIA_SQLITE_DONE) {
        error = pia_sqlite_error(db, "statement execution failed");
        pia_sqlite_dl.finalize(stmt);
        pia_sqlite_dl.close(db);
        return error;
    }
    changes = pia_sqlite_dl.changes(db);
    pia_sqlite_dl.finalize(stmt);
    pia_sqlite_dl.close(db);
    return pia_ok_value(pia_int((long long)changes));
}

static PValue pia_sql_query_impl(PValue db_path, PValue sql, PValue params,
                                   int typed) {
    pia_require_grant("db.execute", db_path);
    PiaSqliteDb *db = NULL;
    PiaSqliteStmt *stmt = NULL;
    PValue error = pia_unit();
    PValue *rows = NULL;
    size_t row_count = 0;
    size_t capacity = 0;
    int rc = PIA_SQLITE_DONE;
    pia_sql_require_shapes(db_path, sql, params);
    if (!pia_sqlite_available()) {
        return pia_err_value(pia_str("SQLite library unavailable (libsqlite3)"));
    }
    if (!pia_sqlite_prepare_bound(db_path, sql, params, typed, &db, &stmt, &error))
        return error;
    while ((rc = pia_sqlite_dl.step(stmt)) == PIA_SQLITE_ROW) {
        int columns = pia_sqlite_dl.column_count(stmt);
        PValue *items = (PValue *)pia_xmalloc(
            pia_checked_size_mul(sizeof(PValue), columns == 0 ? 1 : (size_t)columns));
        for (int column = 0; column < columns; column++) {
            if (pia_sqlite_dl.column_type(stmt, column) == PIA_SQLITE_NULL) {
                items[column] = pia_str_len("", 0);
            } else {
                const unsigned char *text =
                    pia_sqlite_dl.column_text(stmt, column);
                size_t text_len = 0;
                if (text != NULL) {
                    /* sqlite3_column_bytes preserves embedded NULs
                       in BLOB/TEXT cells; strlen would truncate. */
                    text_len = pia_sqlite_dl.column_bytes != NULL
                        ? (size_t)pia_sqlite_dl.column_bytes(stmt, column)
                        : strlen((const char *)text);
                }
                items[column] =
                    pia_str_len(text == NULL ? "" : (const char *)text,
                                text_len);
            }
        }
        if (row_count == capacity) {
            capacity = capacity == 0 ? 8 : pia_checked_size_add(capacity, capacity);
            rows = (PValue *)pia_xrealloc(
                rows, pia_checked_size_mul(sizeof(PValue), capacity));
        }
        rows[row_count++] = pia_list((size_t)columns, items);
        pia_gc_free(items);
        pia_gc_write_barrier(rows, pia_checked_size_mul(sizeof(PValue), row_count));
    }
    if (rc != PIA_SQLITE_DONE) {
        error = pia_sqlite_error(db, "statement execution failed");
        pia_sqlite_dl.finalize(stmt);
        pia_sqlite_dl.close(db);
        if (rows != NULL) pia_gc_free(rows);
        return error;
    }
    if (rows == NULL)
        rows = (PValue *)pia_xmalloc(sizeof(PValue));
    pia_sqlite_dl.finalize(stmt);
    pia_sqlite_dl.close(db);
    {
        PValue result = pia_list(row_count, rows);
        pia_gc_free(rows);
        return pia_ok_value(result);
    }
}

PValue pia_sql_exec(PValue db_path, PValue sql, PValue params) {
    return pia_sql_exec_impl(db_path, sql, params, 0);
}

PValue pia_sql_query(PValue db_path, PValue sql, PValue params) {
    return pia_sql_query_impl(db_path, sql, params, 0);
}

PValue pia_sql_exec_typed(PValue db_path, PValue sql, PValue params) {
    return pia_sql_exec_impl(db_path, sql, params, 1);
}

PValue pia_sql_query_typed(PValue db_path, PValue sql, PValue params) {
    return pia_sql_query_impl(db_path, sql, params, 1);
}
#else
PValue pia_sql_exec(PValue db_path, PValue sql, PValue params) {
    (void)db_path;
    (void)sql;
    (void)params;
    return pia_err_value(pia_str("SQLite library unavailable (libsqlite3)"));
}
PValue pia_sql_query(PValue db_path, PValue sql, PValue params) {
    (void)db_path;
    (void)sql;
    (void)params;
    return pia_err_value(pia_str("SQLite library unavailable (libsqlite3)"));
}
PValue pia_sql_exec_typed(PValue db_path, PValue sql, PValue params) {
    (void)db_path;
    (void)sql;
    (void)params;
    return pia_err_value(pia_str("SQLite library unavailable (libsqlite3)"));
}
PValue pia_sql_query_typed(PValue db_path, PValue sql, PValue params) {
    (void)db_path;
    (void)sql;
    (void)params;
    return pia_err_value(pia_str("SQLite library unavailable (libsqlite3)"));
}
#endif

/* Ed25519 / X25519 via libcrypto EVP, loaded lazily with dlopen so
   generated programs do not gain a link-time OpenSSL dependency:
   without libcrypto.so the primitives return Err (sign/derive) or
   false (verify). Algorithm IDs are the stable NIDs from
   obj_mac.h (NID_ED25519=1087, NID_X25519=1034); every other type
   is an opaque pointer to avoid depending on OpenSSL headers. */
#if defined(__linux__)
typedef void *PiaEvpPkey;
typedef void *PiaEvpCtx;
typedef PiaEvpPkey *(*PiaFnNewRaw)(int, void *, const unsigned char *, size_t);
typedef int (*PiaFnGetRawPublic)(const PiaEvpPkey *, unsigned char *, size_t *);
typedef PiaEvpCtx *(*PiaFnCtxNew)(void);
typedef void (*PiaFnCtxFree)(PiaEvpCtx *);
typedef int (*PiaFnDigestInit)(PiaEvpCtx *, void **, const void *, void *,
                               PiaEvpPkey *);
typedef int (*PiaFnDigestUpdate)(PiaEvpCtx *, const void *, size_t);
typedef int (*PiaFnDigestFinal)(PiaEvpCtx *, unsigned char *, size_t *);
typedef int (*PiaFnDigestVerifyFinal)(PiaEvpCtx *, const unsigned char *,
                                       size_t);
typedef int (*PiaFnDigestSign)(PiaEvpCtx *, unsigned char *, size_t *,
                                const unsigned char *, size_t);
typedef int (*PiaFnDigestVerify)(PiaEvpCtx *, const unsigned char *, size_t,
                                  const unsigned char *, size_t);
typedef void (*PiaFnPkeyFree)(PiaEvpPkey *);
typedef PiaEvpCtx *(*PiaFnPkeyCtxNew)(PiaEvpPkey *, void *);
typedef int (*PiaFnDeriveInit)(PiaEvpCtx *);
typedef int (*PiaFnDeriveSetPeer)(PiaEvpCtx *, PiaEvpPkey *);
typedef int (*PiaFnDerive)(PiaEvpCtx *, unsigned char *, size_t *);

typedef struct {
    int available;
    PiaFnNewRaw new_private;
    PiaFnNewRaw new_public;
    PiaFnGetRawPublic get_public;
    PiaFnCtxNew ctx_new;
    PiaFnCtxFree ctx_free;
    PiaFnDigestInit sign_init;
    PiaFnDigestInit verify_init;
    PiaFnDigestSign sign_oneshot;
    PiaFnDigestVerify verify_oneshot;
    PiaFnPkeyFree pkey_free;
    PiaFnPkeyCtxNew pkey_ctx_new;
    PiaFnDeriveInit derive_init;
    PiaFnDeriveSetPeer derive_set_peer;
    PiaFnDerive derive;
} PiaCryptoDl;

static PiaCryptoDl pia_crypto_dl;
static pthread_once_t pia_crypto_once = PTHREAD_ONCE_INIT;

#define PIA_CRYPTO_LOAD(field, name)                                       \
    do {                                                                   \
        void *pia_sym = dlsym(pia_crypto_handle, name);                    \
        if (pia_sym != NULL)                                               \
            memcpy(&pia_crypto_dl.field, &pia_sym, sizeof(pia_sym));       \
    } while (0)

static void pia_crypto_load_once(void) {
    void *pia_crypto_handle = pia_dlopen_fallback("libcrypto.so.3", "libcrypto.so");
    if (pia_crypto_handle == NULL) return;
    PIA_CRYPTO_LOAD(new_private, "EVP_PKEY_new_raw_private_key");
    PIA_CRYPTO_LOAD(new_public, "EVP_PKEY_new_raw_public_key");
    PIA_CRYPTO_LOAD(get_public, "EVP_PKEY_get_raw_public_key");
    PIA_CRYPTO_LOAD(ctx_new, "EVP_MD_CTX_new");
    PIA_CRYPTO_LOAD(ctx_free, "EVP_MD_CTX_free");
    PIA_CRYPTO_LOAD(sign_init, "EVP_DigestSignInit");
    PIA_CRYPTO_LOAD(verify_init, "EVP_DigestVerifyInit");
    PIA_CRYPTO_LOAD(sign_oneshot, "EVP_DigestSign");
    PIA_CRYPTO_LOAD(verify_oneshot, "EVP_DigestVerify");
    PIA_CRYPTO_LOAD(pkey_free, "EVP_PKEY_free");
    PIA_CRYPTO_LOAD(pkey_ctx_new, "EVP_PKEY_CTX_new");
    PIA_CRYPTO_LOAD(derive_init, "EVP_PKEY_derive_init");
    PIA_CRYPTO_LOAD(derive_set_peer, "EVP_PKEY_derive_set_peer");
    PIA_CRYPTO_LOAD(derive, "EVP_PKEY_derive");
    pia_crypto_dl.available =
        pia_crypto_dl.new_private != NULL
        && pia_crypto_dl.new_public != NULL
        && pia_crypto_dl.get_public != NULL
        && pia_crypto_dl.ctx_new != NULL
        && pia_crypto_dl.ctx_free != NULL
        && pia_crypto_dl.sign_init != NULL
        && pia_crypto_dl.verify_init != NULL
        && pia_crypto_dl.sign_oneshot != NULL
        && pia_crypto_dl.verify_oneshot != NULL
        && pia_crypto_dl.pkey_free != NULL
        && pia_crypto_dl.pkey_ctx_new != NULL
        && pia_crypto_dl.derive_init != NULL
        && pia_crypto_dl.derive_set_peer != NULL
        && pia_crypto_dl.derive != NULL;
}

#undef PIA_CRYPTO_LOAD

static int pia_crypto_available(void) {
    pthread_once(&pia_crypto_once, pia_crypto_load_once);
    return pia_crypto_dl.available;
}

static PValue pia_crypto_unavailable(void) {
    return pia_err_value(pia_str("crypto library unavailable (libcrypto)"));
}

#define PIA_NID_X25519 1034
#define PIA_NID_ED25519 1087

typedef int (*PiaFnPwhash)(unsigned char *, unsigned long long,
                               const char *, unsigned long long,
                               const unsigned char *, unsigned long long,
                               size_t, int);

static PiaFnPwhash pia_sodium_pwhash = NULL;
static pthread_once_t pia_sodium_once = PTHREAD_ONCE_INIT;

static void pia_sodium_load_once(void) {
    void *handle = pia_dlopen_fallback("libsodium.so.23", "libsodium.so");
    if (handle != NULL) {
        void *pia_sym = dlsym(handle, "crypto_pwhash");
        if (pia_sym != NULL)
            memcpy(&pia_sodium_pwhash, &pia_sym, sizeof(pia_sym));
    }
}

static int pia_sodium_available(void) {
    pthread_once(&pia_sodium_once, pia_sodium_load_once);
    return pia_sodium_pwhash != NULL;
}

PValue pia_argon2id(PValue password, PValue salt, PValue out_len_value,
                    PValue ops_value, PValue mem_value) {
    unsigned char *derived = NULL;
    int ok = 0;
    if (!pia_sodium_available()) {
        return pia_err_value(pia_str("crypto library unavailable (libsodium)"));
    }
    pia_require_str(password, "argon2id");
    pia_require_str(salt, "argon2id");
    if (salt.len != 16) {
        return pia_err_value(pia_str("argon2id salt must be 16 bytes"));
    }
    if (out_len_value.tag != P_INT || ops_value.tag != P_INT
        || mem_value.tag != P_INT) {
        pia_fail("argon2id requires int length and limits");
    }
    if (out_len_value.int_value <= 0 || out_len_value.int_value > (long long)PIA_MAX_RANDOM_BYTES
        || ops_value.int_value <= 0 || ops_value.int_value > 100000
        || mem_value.int_value <= 0 || mem_value.int_value > 4294967296LL) {
        return pia_err_value(pia_str("invalid argon2id parameters"));
    }
    derived = (unsigned char *)pia_xmalloc((size_t)out_len_value.int_value);
    /* crypto_pwhash_ALG_ARGON2ID13 = 2 */
    ok = pia_sodium_pwhash(
             derived, (unsigned long long)out_len_value.int_value,
             password.data, (unsigned long long)password.len,
             (const unsigned char *)salt.data,
             (unsigned long long)ops_value.int_value,
             (size_t)mem_value.int_value, 2)
         == 0;
    if (!ok) {
        memset(derived, 0, (size_t)out_len_value.int_value);
        pia_gc_free(derived);
        return pia_err_value(pia_str("argon2id derivation failed"));
    }
    {
        PValue result = pia_str_len((const char *)derived,
                                    (size_t)out_len_value.int_value);
        memset(derived, 0, (size_t)out_len_value.int_value);
        pia_gc_free(derived);
        return pia_ok_value(result);
    }
}


static PValue pia_err_concat(const char *prefix, const char *suffix) {
    PiaBuf buffer;
    pia_buf_init(&buffer);
    pia_buf_add(&buffer, prefix);
    pia_buf_add(&buffer, suffix);
    return pia_err_value(pia_buf_to_str(&buffer));
}

/* Shared raw-public-key derivation for Ed25519/X25519 (identical
   bodies except NID and diagnostic strings). */
static PValue pia_evp_raw_public(PValue secret, int nid,
                                 const char *operation, const char *display) {
    PiaEvpPkey pkey = NULL;
    unsigned char pub[32];
    size_t pub_len = sizeof(pub);
    if (!pia_crypto_available()) return pia_crypto_unavailable();
    pia_require_str(secret, operation);
    if (secret.len != 32)
        return pia_err_concat(display, " secret key must be 32 bytes");
    pkey = pia_crypto_dl.new_private(
        nid, NULL, (const unsigned char *)secret.data, 32);
    if (pkey == NULL) return pia_err_concat(display, " key rejected");
    if (pia_crypto_dl.get_public(pkey, pub, &pub_len) != 1 || pub_len != 32) {
        pia_crypto_dl.pkey_free(pkey);
        return pia_err_concat(display, " public key derivation failed");
    }
    pia_crypto_dl.pkey_free(pkey);
    return pia_ok_value(pia_str_len((const char *)pub, 32));
}

PValue pia_ed25519_public(PValue secret) {
    return pia_evp_raw_public(secret, PIA_NID_ED25519, "ed25519_public", "ed25519");
}

PValue pia_ed25519_sign(PValue secret, PValue message) {
    PiaEvpPkey pkey = NULL;
    PiaEvpCtx *ctx = NULL;
    unsigned char signature[64];
    size_t signature_len = sizeof(signature);
    int ok = 0;
    if (!pia_crypto_available()) return pia_crypto_unavailable();
    pia_require_str(secret, "ed25519_sign");
    pia_require_str(message, "ed25519_sign");
    if (secret.len != 32) {
        return pia_err_value(pia_str("ed25519 secret key must be 32 bytes"));
    }
    pkey = pia_crypto_dl.new_private(
        PIA_NID_ED25519, NULL, (const unsigned char *)secret.data, 32);
    if (pkey == NULL) return pia_err_value(pia_str("ed25519 key rejected"));
    ctx = pia_crypto_dl.ctx_new();
    if (ctx != NULL
        && pia_crypto_dl.sign_init(ctx, NULL, NULL, NULL, pkey) == 1
        && pia_crypto_dl.sign_oneshot(
               ctx, signature, &signature_len,
               (const unsigned char *)message.data, message.len)
               == 1
        && signature_len == 64) {
        ok = 1;
    }
    if (ctx != NULL) pia_crypto_dl.ctx_free(ctx);
    pia_crypto_dl.pkey_free(pkey);
    if (!ok) return pia_err_value(pia_str("ed25519 signing failed"));
    return pia_ok_value(pia_str_len((const char *)signature, 64));
}

PValue pia_ed25519_verify(PValue public_key, PValue message,
                          PValue signature) {
    PiaEvpPkey pkey = NULL;
    PiaEvpCtx *ctx = NULL;
    int verified = 0;
    if (!pia_crypto_available()) return pia_bool(0);
    pia_require_str(public_key, "ed25519_verify");
    pia_require_str(message, "ed25519_verify");
    pia_require_str(signature, "ed25519_verify");
    if (public_key.len != 32 || signature.len != 64) return pia_bool(0);
    pkey = pia_crypto_dl.new_public(
        PIA_NID_ED25519, NULL, (const unsigned char *)public_key.data, 32);
    if (pkey == NULL) return pia_bool(0);
    ctx = pia_crypto_dl.ctx_new();
    if (ctx != NULL
        && pia_crypto_dl.verify_init(ctx, NULL, NULL, NULL, pkey) == 1
        && pia_crypto_dl.verify_oneshot(
               ctx, (const unsigned char *)signature.data, 64,
               (const unsigned char *)message.data, message.len)
               == 1) {
        verified = 1;
    }
    if (ctx != NULL) pia_crypto_dl.ctx_free(ctx);
    pia_crypto_dl.pkey_free(pkey);
    return pia_bool(verified);
}

PValue pia_x25519_public(PValue secret) {
    return pia_evp_raw_public(secret, PIA_NID_X25519, "x25519_public", "x25519");
}

PValue pia_x25519_shared(PValue secret, PValue peer_public) {
    PiaEvpPkey priv = NULL;
    PiaEvpPkey peer = NULL;
    PiaEvpCtx *ctx = NULL;
    unsigned char shared[32];
    size_t shared_len = sizeof(shared);
    int ok = 0;
    if (!pia_crypto_available()) return pia_crypto_unavailable();
    pia_require_str(secret, "x25519_shared");
    pia_require_str(peer_public, "x25519_shared");
    if (secret.len != 32 || peer_public.len != 32) {
        return pia_err_value(pia_str("x25519 keys must be 32 bytes"));
    }
    priv = pia_crypto_dl.new_private(
        PIA_NID_X25519, NULL, (const unsigned char *)secret.data, 32);
    peer = pia_crypto_dl.new_public(
        PIA_NID_X25519, NULL, (const unsigned char *)peer_public.data, 32);
    if (priv != NULL && peer != NULL) {
        ctx = pia_crypto_dl.pkey_ctx_new(priv, NULL);
        if (ctx != NULL
            && pia_crypto_dl.derive_init(ctx) == 1
            && pia_crypto_dl.derive_set_peer(ctx, peer) == 1
            && pia_crypto_dl.derive(ctx, shared, &shared_len) == 1
            && shared_len == 32) {
            ok = 1;
        }
    }
    if (ctx != NULL) pia_crypto_dl.ctx_free(ctx);
    if (peer != NULL) pia_crypto_dl.pkey_free(peer);
    if (priv != NULL) pia_crypto_dl.pkey_free(priv);
    if (!ok) return pia_err_value(pia_str("x25519 agreement failed"));
    return pia_ok_value(pia_str_len((const char *)shared, 32));
}
#else
PValue pia_argon2id(PValue password, PValue salt, PValue out_len,
                    PValue opslimit, PValue memlimit) {
    (void)password;
    (void)salt;
    (void)out_len;
    (void)opslimit;
    (void)memlimit;
    return pia_err_value(pia_str("crypto library unavailable (libsodium)"));
}
PValue pia_ed25519_public(PValue secret) {
    (void)secret;
    return pia_err_value(pia_str("crypto library unavailable (libcrypto)"));
}
PValue pia_ed25519_sign(PValue secret, PValue message) {
    (void)secret;
    (void)message;
    return pia_err_value(pia_str("crypto library unavailable (libcrypto)"));
}
PValue pia_ed25519_verify(PValue public_key, PValue message, PValue signature) {
    (void)public_key;
    (void)message;
    (void)signature;
    return pia_bool(0);
}
PValue pia_x25519_public(PValue secret) {
    (void)secret;
    return pia_err_value(pia_str("crypto library unavailable (libcrypto)"));
}
PValue pia_x25519_shared(PValue secret, PValue peer_public) {
    (void)secret;
    (void)peer_public;
    return pia_err_value(pia_str("crypto library unavailable (libcrypto)"));
}
#endif

/* IFC label wrappers behind `std_security`: labels are erased at
   runtime, so wrapping is the identity on values; the checker owns
   the label semantics. */
PValue pia_secret_wrap(PValue value) { return value; }

PValue pia_untrusted_wrap(PValue value) { return value; }

PValue pia_tenant_wrap(PValue value) { return value; }

PValue pia_scoped_wrap(PValue tenant, PValue value) {
    (void)tenant;
    return value;
}

/* TenantId travels as its name string; only std_security mints
   it (the checker owns the opaque type). */
PValue pia_tenant_id(PValue name) {
    if (name.tag != P_STR) pia_fail("tenant_id requires str name");
    return name;
}

/* Dynamic privilege grants: the host process configures grants
   via the PIA_GRANTS environment variable (comma-separated
   verb:scope entries; scope "*" matches any scope, a trailing
   "*" makes the entry a prefix match). Verbs are the compile-time
   privilege names (`filesystem.read`, `net.connect`, ...); the
   legacy `fs.` prefix is accepted as an alias of `filesystem.`.

   std_security.has_grant exposes the check to Pia code. In
   addition, when PIA_GRANTS is present and non-empty in the
   environment, the gated runtime primitives
   enforce it directly via pia_require_grant below — reads and
   writes are scoped by path, env reads by variable name, connects
   by host, process execution by program, SQL by database path.
   When the variable is unset there is no runtime enforcement and
   only the compile-time privilege system applies; that keeps
   unconfigured programs working exactly as before. Default deny
   applies to has_grant queries in all cases. */
typedef struct PiaGrant {
    char *verb;
    char *scope;
} PiaGrant;

#define PIA_GRANT_MAX 256
static PiaGrant pia_grants[PIA_GRANT_MAX];
static int pia_grant_count = -1;
static int pia_grants_configured = 0;

static void pia_load_grants_once(void) {
    const char *env = getenv("PIA_GRANTS");
    /* Present-but-empty counts as unconfigured: embedders and test
       harnesses routinely export an empty variable, and treating
       that as "deny everything" would be a footgun. */
    pia_grants_configured = env != NULL && env[0] != '\0';
    pia_grant_count = 0;
    if (env == NULL) return;
    const char *cursor = env;
    while (*cursor != '\0' && pia_grant_count < PIA_GRANT_MAX) {
        const char *comma = strchr(cursor, ',');
        size_t entry_len = comma != NULL ? (size_t)(comma - cursor)
                                         : strlen(cursor);
        const char *colon = NULL;
        for (size_t index = 0; index < entry_len; index++) {
            if (cursor[index] == ':') {
                colon = cursor + index;
                break;
            }
        }
        if (colon != NULL && colon > cursor) {
            PiaGrant *grant = &pia_grants[pia_grant_count];
            size_t verb_len = (size_t)(colon - cursor);
            size_t scope_len = entry_len - verb_len - 1;
            grant->verb = (char *)malloc(verb_len + 1);
            grant->scope = (char *)malloc(scope_len + 1);
            if (grant->verb != NULL && grant->scope != NULL) {
                memcpy(grant->verb, cursor, verb_len);
                grant->verb[verb_len] = '\0';
                memcpy(grant->scope, colon + 1, scope_len);
                grant->scope[scope_len] = '\0';
                pia_grant_count++;
            }
        }
        if (comma == NULL) break;
        cursor = comma + 1;
    }
}

static void pia_ensure_grants_loaded(void) {
    static pthread_once_t pia_grants_once = PTHREAD_ONCE_INIT;
    pthread_once(&pia_grants_once, pia_load_grants_once);
}

static int pia_verb_matches(const char *grant_verb, const char *verb) {
    if (strcmp(grant_verb, verb) == 0) return 1;
    if (strncmp(grant_verb, "filesystem.", 11) == 0
        && strncmp(verb, "fs.", 3) == 0)
        return strcmp(grant_verb + 11, verb + 3) == 0;
    if (strncmp(grant_verb, "fs.", 3) == 0
        && strncmp(verb, "filesystem.", 11) == 0)
        return strcmp(grant_verb + 3, verb + 11) == 0;
    return 0;
}

static int pia_grant_match(const char *verb, const char *scope,
                           size_t scope_len) {
    for (int index = 0; index < pia_grant_count; index++) {
        PiaGrant *grant = &pia_grants[index];
        size_t grant_scope_len = strlen(grant->scope);
        if (!pia_verb_matches(grant->verb, verb)) continue;
        if (strcmp(grant->scope, "*") == 0) return 1;
        if (grant_scope_len > 0
            && grant->scope[grant_scope_len - 1] == '*') {
            size_t prefix_len = grant_scope_len - 1;
            if (scope_len >= prefix_len
                && (prefix_len == 0
                    || memcmp(scope, grant->scope, prefix_len) == 0))
                return 1;
            continue;
        }
        if (strlen(grant->scope) == scope_len
            && memcmp(scope, grant->scope, scope_len) == 0)
            return 1;
    }
    return 0;
}

PValue pia_has_grant(PValue verb_value, PValue scope_value) {
    const char *verb = NULL;
    const char *scope = NULL;
    size_t scope_len = 0;
    if (verb_value.tag != P_STR || scope_value.tag != P_STR)
        pia_fail("has_grant requires str verb and scope");
    pia_ensure_grants_loaded();
    verb = verb_value.data;
    scope = scope_value.data;
    scope_len = scope_value.len;
    return pia_bool(pia_grant_match(verb, scope, scope_len));
}

/* Enforcement point used by gated primitives. No-ops unless the
   host configured PIA_GRANTS; denies (fatally, like other runtime
   checks) when no grant covers verb+scope. */
static void pia_require_grant(const char *verb, PValue scope) {
    pia_ensure_grants_loaded();
    if (!pia_grants_configured) return;
    if ((scope.tag != P_STR && scope.tag != P_BYTES)
        || (scope.len > 0 && scope.data == NULL))
        pia_fail("privilege denied by PIA_GRANTS host policy: bad scope");
    if (!pia_grant_match(verb, scope.data != NULL ? scope.data : "",
                         scope.len))
        pia_fail2("privilege denied by PIA_GRANTS host policy", verb);
}

/* Constant-time equality for secrets: always scans the longer
   input, accumulates XOR differences without branching on the
   compared bytes, and never exits early on a mismatch. Lengths
   are treated as public (the scan time depends on the maximum
   length), which is the standard contract for MAC/password
   comparisons whose operands have fixed or public lengths. */
PValue pia_secure_eq(PValue left, PValue right) {
    size_t left_len = 0;
    size_t right_len = 0;
    size_t longest = 0;
    unsigned char difference = 0;
    if ((left.tag != P_STR && left.tag != P_BYTES)
        || (right.tag != P_STR && right.tag != P_BYTES)
        || left.tag != right.tag)
        pia_fail("secure_eq requires two str (or two bytes) values");
    left_len = left.len;
    right_len = right.len;
    longest = left_len > right_len ? left_len : right_len;
    difference = (unsigned char)(left_len != right_len);
    for (size_t index = 0; index < longest; index++) {
        unsigned char left_byte =
            index < left_len ? (unsigned char)left.data[index] : 0;
        unsigned char right_byte =
            index < right_len ? (unsigned char)right.data[index] : 0;
        difference = (unsigned char)(difference | (left_byte ^ right_byte));
    }
    return pia_bool(difference == 0);
}

PValue pia_tenant_id_text(PValue tenant) {
    if (tenant.tag != P_STR) pia_fail("tenant id value required");
    return tenant;
}

PValue pia_trusted_wrap(PValue value) { return value; }

/* Sink-type builders and executors behind `std_html`, `std_sql`,
   `std_process`, `std_net`, and `std_path`/`std_fs`. The checker owns
   the sink types (SafeHtml, TrustedSqlString, ShellCommand,
   UrlTrusted, FilePathSafe); these primitives are the only way the
   owning modules mint them. Values travel as their runtime
   representations (str, or argv list for ShellCommand). */
static int pia_contains_byte(const char *data, size_t len, char needle) {
    size_t index = 0;
    for (index = 0; index < len; index++) {
        if (data[index] == needle) return 1;
    }
    return 0;
}

static int pia_contains_pair(const char *data, size_t len, char first,
                             char second) {
    size_t index = 0;
    for (index = 0; index + 1 < len; index++) {
        if (data[index] == first && data[index + 1] == second) return 1;
    }
    return 0;
}

PValue pia_html_escape(PValue text) {
    PiaBuf output;
    size_t index = 0;
    pia_require_str(text, "html_escape");
    pia_buf_init(&output);
    for (index = 0; index < text.len; index++) {
        char c = text.data[index];
        if (c == '&') pia_buf_add(&output, "&amp;");
        else if (c == '<') pia_buf_add(&output, "&lt;");
        else if (c == '>') pia_buf_add(&output, "&gt;");
        else if (c == '"') pia_buf_add(&output, "&quot;");
        else if (c == '\'') pia_buf_add(&output, "&#39;");
        else pia_buf_char(&output, c);
    }
    return pia_buf_to_str(&output);
}

PValue pia_sql_template(PValue template) {
    pia_require_str(template, "sql_template");
    if (pia_contains_byte(template.data, template.len, '\0')) {
        return pia_err_value(pia_str("invalid sql template"));
    }
    if (pia_contains_byte(template.data, template.len, ';')) {
        return pia_err_value(pia_str("multiple statements not allowed"));
    }
    if (pia_contains_pair(template.data, template.len, '-', '-')) {
        return pia_err_value(pia_str("sql comments not allowed"));
    }
    return pia_ok_value(pia_str_len(template.data, template.len));
}

PValue pia_shell_command(PValue program, PValue args) {
    PValue *items = NULL;
    PValue result;
    size_t index = 0;
    pia_require_str(program, "shell_command");
    if (args.tag != P_LIST) pia_fail("shell_command requires list arguments");
    if (program.len == 0 || pia_contains_byte(program.data, program.len, ' ') ||
        pia_contains_byte(program.data, program.len, '\t') ||
        pia_contains_byte(program.data, program.len, '\n') ||
        pia_contains_byte(program.data, program.len, '\0')) {
        return pia_err_value(pia_str("invalid program"));
    }
    for (index = 0; index < args.item_count; index++) {
        PValue arg = args.items[index];
        if (arg.tag != P_STR) pia_fail("shell_command arguments must be str");
        if (pia_contains_byte(arg.data, arg.len, '\0')) {
            return pia_err_value(pia_str("invalid argument"));
        }
    }
    items = (PValue *)pia_xmalloc(sizeof(PValue) * (args.item_count + 1));
    items[0] = program;
    for (index = 0; index < args.item_count; index++) {
        items[index + 1] = args.items[index];
    }
    result = pia_list(args.item_count + 1, items);
    pia_gc_free(items);
    return pia_ok_value(result);
}

PValue pia_shell_command_with_cwd(PValue program, PValue args, PValue cwd) {
    PValue base = pia_shell_command(program, args);
    if (base.tag == P_ENUM && base.name != NULL && strcmp(base.name, "Err") == 0) return base;
    PValue items[3] = { base.items[0], pia_some_value(cwd), pia_none_value() };
    return pia_ok_value(pia_list(3, items));
}

PValue pia_shell_command_with_env(PValue program, PValue args, PValue env) {
    PValue base = pia_shell_command(program, args);
    if (base.tag == P_ENUM && base.name != NULL && strcmp(base.name, "Err") == 0) return base;
    PValue items[3] = { base.items[0], pia_none_value(), pia_some_value(env) };
    return pia_ok_value(pia_list(3, items));
}

/* Validate cwd/env shapes and embedded NULs in the parent,
   before fork: the child must never be the place a malformed
   command is discovered. Returns an error message or NULL. */
static const char *pia_cwd_env_validate(PValue cwd, PValue env) {
    static const char none_name[] = "None";
    int cwd_none = cwd.tag == P_ENUM && cwd.name != NULL
        && strcmp(cwd.name, none_name) == 0 && cwd.item_count == 0;
    int cwd_some = cwd.tag == P_ENUM && cwd.name != NULL
        && strcmp(cwd.name, "Some") == 0 && cwd.item_count == 1;
    if (!cwd_none && !cwd_some) return "invalid cwd";
    if (cwd_some) {
        PValue path = cwd.items[0];
        if (path.tag != P_STR) return "cwd must be str";
        if (path.len == 0 || pia_contains_byte(path.data, path.len, '\0'))
            return "invalid cwd";
    }
    {
        int env_none = env.tag == P_ENUM && env.name != NULL
            && strcmp(env.name, none_name) == 0 && env.item_count == 0;
        int env_some = env.tag == P_ENUM && env.name != NULL
            && strcmp(env.name, "Some") == 0 && env.item_count == 1;
        if (!env_none && !env_some) return "invalid env";
        if (env_some) {
            PValue env_list = env.items[0];
            if (env_list.tag != P_LIST) return "env must be a list of pairs";
            for (size_t i = 0; i < env_list.item_count; i++) {
                PValue pair = env_list.items[i];
                if (pair.tag != P_TUPLE || pair.item_count != 2)
                    return "env entries must be (str, str) pairs";
                if (pair.items[0].tag != P_STR || pair.items[1].tag != P_STR)
                    return "env entries must be (str, str) pairs";
                if (pia_contains_byte(pair.items[0].data, pair.items[0].len, '\0')
                    || pia_contains_byte(pair.items[1].data, pair.items[1].len, '\0')
                    || pair.items[0].len == 0)
                    return "invalid env entry";
            }
        }
    }
    return NULL;
}

/* Child-side: runs between fork and exec. Uses plain malloc/free
   only — never the GC allocator, whose lock another thread may
   hold at fork time (deadlock) and whose OOM path (pia_fail ->
   exit) must not run in the child. Failures are reported on the
   error pipe like exec failures. Shapes were validated pre-fork. */
static void pia_apply_cwd_env(PValue cwd, PValue env, int err_fd) {
    if (cwd.tag == P_ENUM && cwd.name != NULL && strcmp(cwd.name, "Some") == 0 && cwd.item_count == 1) {
        PValue path = cwd.items[0];
        if (path.tag == P_STR) {
            char *path_str = (char *)malloc(path.len + 1);
            if (path_str == NULL) {
                int failure = ENOMEM;
                (void)!write(err_fd, &failure, sizeof(failure));
                _exit(127);
            }
            memcpy(path_str, path.data, path.len);
            path_str[path.len] = '\0';
            if (chdir(path_str) != 0) {
                int failure = errno;
                (void)!write(err_fd, &failure, sizeof(failure));
                _exit(127);
            }
            free(path_str);
        }
    }
    if (env.tag == P_ENUM && env.name != NULL && strcmp(env.name, "Some") == 0 && env.item_count == 1) {
        PValue env_list = env.items[0];
        if (env_list.tag == P_LIST) {
            for (size_t i = 0; i < env_list.item_count; i++) {
                PValue pair = env_list.items[i];
                if (pair.tag == P_TUPLE && pair.item_count == 2) {
                    PValue k = pair.items[0];
                    PValue v = pair.items[1];
                    if (k.tag == P_STR && v.tag == P_STR) {
                        char *k_str = (char *)malloc(k.len + 1);
                        char *v_str = (char *)malloc(v.len + 1);
                        if (k_str == NULL || v_str == NULL) {
                            free(k_str);
                            free(v_str);
                            int failure = ENOMEM;
                            (void)!write(err_fd, &failure, sizeof(failure));
                            _exit(127);
                        }
                        memcpy(k_str, k.data, k.len);
                        k_str[k.len] = '\0';
                        memcpy(v_str, v.data, v.len);
                        v_str[v.len] = '\0';
                        if (setenv(k_str, v_str, 1) != 0) {
                            int failure = errno;
                            free(k_str);
                            free(v_str);
                            (void)!write(err_fd, &failure, sizeof(failure));
                            _exit(127);
                        }
                        free(k_str);
                        free(v_str);
                    }
                }
            }
        }
    }
}

static int pia_wait_child(pid_t pid, int *status) {
    for (;;) {
        pid_t done = waitpid(pid, status, 0);
        if (done == pid) return 0;
        if (errno == EINTR) continue;
        return errno;
    }
}

static PValue pia_exec_argv_common(PValue program, PValue args, PValue cwd, PValue env, int capture) {
    pia_require_grant("process.exec", program);
    char **argv = NULL;
    int pipe_fds[2];
    int err_pipe[2];
    pid_t pid = 0;
    int exec_errno = 0;
    ssize_t read_count = 0;
    int status = 0;
    size_t index = 0;
    if (program.tag != P_STR || args.tag != P_LIST) {
        pia_fail("exec_argv requires str program and list args");
    }
    if (program.len == 0 || pia_contains_byte(program.data, program.len, '\0')) {
        return pia_err_value(pia_str("invalid program"));
    }
    for (index = 0; index < args.item_count; index++) {
        if (args.items[index].tag != P_STR) {
            pia_fail("exec_argv requires str arguments");
        }
        if (pia_contains_byte(args.items[index].data, args.items[index].len, '\0')) {
            return pia_err_value(pia_str("invalid argument"));
        }
    }
    {
        const char *cwd_env_error = pia_cwd_env_validate(cwd, env);
        if (cwd_env_error != NULL) return pia_err_value(pia_str(cwd_env_error));
    }
    argv = (char **)pia_xmalloc(pia_checked_size_mul(
        sizeof(char *), pia_checked_size_add(args.item_count, 2)));
    argv[0] = program.data;
    for (index = 0; index < args.item_count; index++) {
        argv[index + 1] = args.items[index].data;
    }
    argv[args.item_count + 1] = NULL;

    if (pipe(err_pipe) < 0) {
        pia_gc_free(argv);
        return pia_errno_error(errno);
    }
    if (fcntl(err_pipe[0], F_SETFD, FD_CLOEXEC) < 0
        || fcntl(err_pipe[1], F_SETFD, FD_CLOEXEC) < 0) {
        int error_number = errno;
        (void)close(err_pipe[0]);
        (void)close(err_pipe[1]);
        pia_gc_free(argv);
        return pia_errno_error(error_number);
    }

    if (capture) {
        if (pipe(pipe_fds) < 0) {
            (void)close(err_pipe[0]);
            (void)close(err_pipe[1]);
            pia_gc_free(argv);
            return pia_errno_error(errno);
        }
        if (fcntl(pipe_fds[0], F_SETFD, FD_CLOEXEC) < 0
            || fcntl(pipe_fds[1], F_SETFD, FD_CLOEXEC) < 0) {
            int error_number = errno;
            (void)close(pipe_fds[0]);
            (void)close(pipe_fds[1]);
            (void)close(err_pipe[0]);
            (void)close(err_pipe[1]);
            pia_gc_free(argv);
            return pia_errno_error(error_number);
        }
    }

    pid = fork();
    if (pid < 0) {
        int error_number = errno;
        (void)close(err_pipe[0]);
        (void)close(err_pipe[1]);
        if (capture) {
            (void)close(pipe_fds[0]);
            (void)close(pipe_fds[1]);
        }
        pia_gc_free(argv);
        return pia_errno_error(error_number);
    }
    if (pid == 0) {
        int failure = 0;
        (void)close(err_pipe[0]);
        pia_apply_cwd_env(cwd, env, err_pipe[1]);
        if (capture) {
            (void)close(pipe_fds[0]);
            if (dup2(pipe_fds[1], STDOUT_FILENO) < 0) {
                failure = errno;
                (void)!write(err_pipe[1], &failure, sizeof(failure));
                _exit(127);
            }
            (void)close(pipe_fds[1]);
        } else {
            int devnull = open("/dev/null", O_WRONLY);
            if (devnull >= 0) {
                (void)dup2(devnull, STDOUT_FILENO);
                (void)close(devnull);
            }
        }
        execvp(argv[0], argv);
        failure = errno;
        (void)!write(err_pipe[1], &failure, sizeof(failure));
        _exit(127);
    }
    (void)close(err_pipe[1]);
    if (capture) {
        (void)close(pipe_fds[1]);
    }
    {
        size_t exec_read = 0;
        while (exec_read < sizeof(exec_errno)) {
            ssize_t count = read(err_pipe[0], (char *)&exec_errno + exec_read,
                                 sizeof(exec_errno) - exec_read);
            if (count < 0 && errno == EINTR) continue;
            if (count <= 0) break;
            exec_read += (size_t)count;
        }
        read_count = (ssize_t)exec_read;
    }
    (void)close(err_pipe[0]);

    if (capture) {
        PiaBuf output_buf;
        pia_buf_init(&output_buf);
        char chunk[4096];
        ssize_t n = 0;
        int too_large = 0;
        int read_error = 0;
        for (;;) {
            n = read(pipe_fds[0], chunk, sizeof(chunk));
            if (n > 0) {
                if (output_buf.len + (size_t)n > PIA_MAX_READ_FILE_BYTES) {
                    too_large = 1;
                    break;
                }
                pia_buf_add_len(&output_buf, chunk, (size_t)n);
                continue;
            }
            if (n == 0) break;
            if (errno == EINTR) {
                pia_task_check_cancel();
                continue;
            }
            read_error = errno;
            break;
        }
        if (too_large) (void)kill(pid, SIGKILL);
        (void)close(pipe_fds[0]);
        {
            int wait_error = pia_wait_child(pid, &status);
            pia_gc_free(argv);
            if (wait_error != 0) {
                if (output_buf.data != NULL) pia_gc_free(output_buf.data);
                return pia_errno_error(wait_error);
            }
        }
        if (too_large) {
            if (output_buf.data != NULL) pia_gc_free(output_buf.data);
            return pia_err_value(pia_str("capture output too large"));
        }
        if (read_error != 0) {
            if (output_buf.data != NULL) pia_gc_free(output_buf.data);
            return pia_errno_error(read_error);
        }
        if (read_count == (ssize_t)sizeof(exec_errno)) {
            return pia_errno_error(exec_errno);
        }
        int exit_code = 0;
        if (WIFEXITED(status)) {
            exit_code = WEXITSTATUS(status);
        } else if (WIFSIGNALED(status)) {
            exit_code = 128 + WTERMSIG(status);
        } else {
            return pia_err_value(pia_str("command did not exit"));
        }
        PValue stdout_str = pia_buf_to_str(&output_buf);
        PValue tuple_items[2] = { pia_int(exit_code), stdout_str };
        return pia_ok_value(pia_tuple(2, tuple_items));
    } else {
        int wait_error = pia_wait_child(pid, &status);
        pia_gc_free(argv);
        if (wait_error != 0) return pia_errno_error(wait_error);
        if (read_count == (ssize_t)sizeof(exec_errno)) {
            return pia_errno_error(exec_errno);
        }
        if (WIFEXITED(status)) return pia_ok_value(pia_int(WEXITSTATUS(status)));
        if (WIFSIGNALED(status)) return pia_ok_value(pia_int(128 + WTERMSIG(status)));
        return pia_err_value(pia_str("command did not exit"));
    }
}


/* Unpack a ShellCommand value: either a plain argv list, or the
   extended [argv_list, cwd_option, env_option] shape built by
   shell_command_with_cwd/env. Returns 1 on success; 0 with *error
   set to the Err value to return. Non-list commands are fatal,
   matching the previous per-function behaviour. */
static int pia_command_unpack(PValue command, PValue *program, PValue *args,
                              PValue *cwd, PValue *env, const char *operation,
                              PValue *error) {
    *cwd = pia_none_value();
    *env = pia_none_value();
    if (command.tag == P_LIST && command.item_count == 3 && command.items[0].tag == P_LIST) {
        PValue argv_list = command.items[0];
        if (argv_list.item_count == 0) {
            *error = pia_err_value(pia_str("empty command"));
            return 0;
        }
        *program = argv_list.items[0];
        *args = pia_list(argv_list.item_count - 1,
                         argv_list.item_count > 1 ? &argv_list.items[1] : NULL);
        *cwd = command.items[1];
        *env = command.items[2];
        return 1;
    }
    if (command.tag == P_LIST) {
        if (command.item_count == 0) {
            *error = pia_err_value(pia_str("empty command"));
            return 0;
        }
        *program = command.items[0];
        *args = pia_list(command.item_count - 1,
                         command.item_count > 1 ? &command.items[1] : NULL);
        return 1;
    }
    pia_fail2(operation, "requires ShellCommand");
    return 0;
}

PValue pia_exec_argv(PValue command) {
    PValue program, args, cwd, env, error;
    if (!pia_command_unpack(command, &program, &args, &cwd, &env,
                            "exec_argv requires ShellCommand", &error))
        return error;
    return pia_exec_argv_common(program, args, cwd, env, 0);
}

PValue pia_exec_argv_capture(PValue command) {
    PValue program, args, cwd, env, error;
    if (!pia_command_unpack(command, &program, &args, &cwd, &env,
                            "exec_argv_capture requires ShellCommand", &error))
        return error;
    return pia_exec_argv_common(program, args, cwd, env, 1);
}

static int pia_lower_ascii(char c) {
    if (c >= 'A' && c <= 'Z') return c - 'A' + 'a';
    return (unsigned char)c;
}

static int pia_text_equal_case_insensitive(const char *left, size_t left_len,
                                           const char *right,
                                           size_t right_len) {
    size_t index = 0;
    if (left_len != right_len) return 0;
    for (index = 0; index < left_len; index++) {
        if (pia_lower_ascii(left[index]) != pia_lower_ascii(right[index])) {
            return 0;
        }
    }
    return 1;
}

static int pia_has_prefix_case_insensitive(const char *text, size_t len,
                                           const char *prefix) {
    size_t prefix_len = strlen(prefix);
    if (len < prefix_len) return 0;
    return pia_text_equal_case_insensitive(text, prefix_len, prefix,
                                           prefix_len);
}

static int pia_host_is_local_or_private(const char *host, size_t len) {
    if (pia_text_equal_case_insensitive(host, len, "localhost", 9)) return 1;
    if (pia_text_equal_case_insensitive(host, len, "::1", 3)) return 1;
    if (pia_text_equal_case_insensitive(host, len, "[::1]", 5)) return 1;
    if (pia_has_prefix_case_insensitive(host, len, "127.")) return 1;
    if (pia_has_prefix_case_insensitive(host, len, "169.254.")) return 1;
    if (pia_has_prefix_case_insensitive(host, len, "10.")) return 1;
    if (pia_has_prefix_case_insensitive(host, len, "192.168.")) return 1;
    if (pia_has_prefix_case_insensitive(host, len, "172.")) {
        size_t index = 4;
        int second = 0;
        int digits = 0;
        while (index < len && host[index] >= '0' && host[index] <= '9') {
            /* Stop accumulating once out of the 16..31 window:
               a long digit run must not overflow signed int. */
            if (second <= 99) second = second * 10 + (host[index] - '0');
            digits++;
            index++;
        }
        if (digits > 0 && index < len && host[index] == '.' &&
            second >= 16 && second <= 31) {
            return 1;
        }
    }
    if (pia_text_equal_case_insensitive(host, len, "0.0.0.0", 7)) return 1;
    return 0;
}

static int pia_host_allowed(const char *host, size_t len, PValue allowed) {
    size_t index = 0;
    for (index = 0; index < allowed.item_count; index++) {
        PValue entry = allowed.items[index];
        if (entry.tag != P_STR) continue;
        if (entry.len >= 2 && entry.data[0] == '*' && entry.data[1] == '.') {
            size_t suffix_len = entry.len - 1;
            if (len > suffix_len &&
                pia_text_equal_case_insensitive(host + (len - suffix_len),
                                                suffix_len,
                                                entry.data + 1, suffix_len)) {
                return 1;
            }
        } else if (pia_text_equal_case_insensitive(host, len, entry.data,
                                                   entry.len)) {
            return 1;
        }
    }
    return 0;
}

PValue pia_trust_url(PValue host, PValue port_value, PValue path,
                     PValue allowed) {
    PiaBuf output;
    int port = 0;
    pia_require_str(host, "trust_url");
    pia_require_str(path, "trust_url");
    if (allowed.tag != P_LIST) pia_fail("trust_url requires list allowlist");
    if (port_value.tag != P_INT) pia_fail("trust_url requires int port");
    if (port_value.int_value < 1 || port_value.int_value > 65535) {
        return pia_err_value(pia_str("invalid port"));
    }
    port = (int)port_value.int_value;
    if (host.len == 0 ||
        pia_contains_byte(host.data, host.len, '/') ||
        pia_contains_byte(host.data, host.len, '@') ||
        pia_contains_byte(host.data, host.len, ' ') ||
        pia_contains_byte(host.data, host.len, '\r') ||
        pia_contains_byte(host.data, host.len, '\n') ||
        pia_contains_byte(host.data, host.len, '\0')) {
        return pia_err_value(pia_str("invalid host"));
    }
    if (path.len == 0 || path.data[0] != '/' ||
        pia_contains_byte(path.data, path.len, ' ') ||
        pia_contains_byte(path.data, path.len, '\r') ||
        pia_contains_byte(path.data, path.len, '\n') ||
        pia_contains_byte(path.data, path.len, '\0')) {
        return pia_err_value(pia_str("invalid path"));
    }
    if (pia_host_is_local_or_private(host.data, host.len)) {
        return pia_err_value(pia_str("host is not allowed"));
    }
    if (!pia_host_allowed(host.data, host.len, allowed)) {
        return pia_err_value(pia_str("host not in allowlist"));
    }
    pia_buf_init(&output);
    pia_buf_add(&output, "http://");
    if (pia_contains_byte(host.data, host.len, ':') &&
        !(host.len > 0 && host.data[0] == '[')) {
        pia_buf_char(&output, '[');
        pia_buf_add_len(&output, host.data, host.len);
        pia_buf_char(&output, ']');
    } else {
        pia_buf_add_len(&output, host.data, host.len);
    }
    if (port != 80) {
        pia_buf_char(&output, ':');
        pia_buf_int(&output, port);
    }
    pia_buf_add_len(&output, path.data, path.len);
    return pia_ok_value(pia_buf_to_str(&output));
}

PValue pia_url_trusted_text(PValue url) {
    pia_require_str(url, "url_trusted_text");
    return url;
}

/* Resolve [path] by resolving its longest existing prefix with
   realpath(3) (which follows symlinks) and re-appending the
   non-existing tail lexically. Components after the first missing
   one cannot contain symlinks — a missing directory holds no links —
   so this yields the location the OS would actually open, for both
   existing and to-be-created files. Writes into [out] (PATH_MAX) and
   returns 1 on success. */
static int pia_resolve_finish(const char *resolved, const char *suffix,
                              size_t suffix_len, char *out, size_t out_size) {
    size_t resolved_len = strlen(resolved);
    size_t extra = suffix_len == 0 ? 0 : suffix_len + 1;
    if (resolved_len + extra + 1 > out_size) return 0;
    memcpy(out, resolved, resolved_len);
    if (suffix_len > 0) {
        out[resolved_len] = '/';
        memcpy(out + resolved_len + 1, suffix, suffix_len);
        out[resolved_len + 1 + suffix_len] = '\0';
    } else {
        out[resolved_len] = '\0';
    }
    return 1;
}

static int pia_resolve_path(const char *data, size_t len, char *out,
                            size_t out_size) {
    char work[PATH_MAX];
    char suffix[PATH_MAX];
    char resolved[PATH_MAX];
    size_t suffix_len = 0;
    if (len == 0 || len >= out_size || len >= PATH_MAX) {
        return 0;
    }
    memcpy(work, data, len);
    work[len] = '\0';
    if (strchr(work, '/') == NULL) {
        /* Single-component relative path: resolve against the
           current directory so the longest-existing-prefix logic
           below always has a '/'-anchored candidate. */
        if (len + 2 >= sizeof(work)) return 0;
        memmove(work + 2, work, len + 1);
        work[0] = '.';
        work[1] = '/';
        len += 2;
    }
    suffix[0] = '\0';
    for (;;) {
        if (realpath(work, resolved) != NULL) {
            return pia_resolve_finish(resolved, suffix, suffix_len, out, out_size);
        }
        {
            char *slash = strrchr(work, '/');
            if (slash == NULL) {
                /* Remaining single component (reached after cuts):
                   prepend it to the suffix and retry from ".". */
                size_t component_len = strlen(work);
                size_t needed = component_len + (suffix_len ? 1 : 0);
                if (needed + 1 > sizeof(suffix)) return 0;
                memmove(suffix + needed, suffix, suffix_len + 1);
                if (suffix_len > 0) suffix[component_len] = '/';
                memcpy(suffix, work, component_len);
                suffix_len += needed;
                work[0] = '.';
                work[1] = '\0';
                continue;
            }
            /* Prepend the cut component to the pending suffix. */
            {
                const char *component = slash + 1;
                size_t component_len = strlen(component);
                size_t needed = component_len + (suffix_len ? 1 : 0);
                if (needed + 1 > sizeof(suffix)) {
                    return 0;
                }
                memmove(suffix + needed, suffix, suffix_len + 1);
                if (suffix_len > 0) {
                    suffix[component_len] = '/';
                }
                memcpy(suffix, component, component_len);
                suffix_len += needed;
            }
            if (slash == work) {
                *slash = '\0';
                /* work is now "" — retry with "/" as the prefix. */
                work[0] = '/';
                work[1] = '\0';
                if (realpath(work, resolved) == NULL) {
                    return 0;
                }
                return pia_resolve_finish(resolved, suffix, suffix_len, out, out_size);
            }
            *slash = '\0';
        }
    }
}

PValue pia_file_path_safe(PValue root, PValue text) {
    size_t index = 0;
    size_t segment_start = 0;
    char resolved_root[PATH_MAX];
    char resolved_text[PATH_MAX];
    pia_require_str(root, "file_path_safe");
    pia_require_str(text, "file_path_safe");
    if (text.len == 0 || pia_contains_byte(text.data, text.len, '\0') ||
        pia_contains_byte(root.data, root.len, '\0')) {
        return pia_err_value(pia_str("invalid path"));
    }
    for (index = 0; index <= text.len; index++) {
        if (index == text.len || text.data[index] == '/') {
            size_t segment_len = index - segment_start;
            if (segment_len == 2 && text.data[segment_start] == '.' &&
                text.data[segment_start + 1] == '.') {
                return pia_err_value(pia_str("path escapes confinement"));
            }
            segment_start = index + 1;
        }
    }
    /* Symlink-aware confinement: resolve both paths through the
       filesystem (longest existing prefix, so not-yet-created
       targets resolve through any existing symlinked ancestor)
       and require the target to stay under the resolved root.
       Unresolvable paths fail closed. */
    if (!pia_resolve_path(root.data, root.len, resolved_root,
                          sizeof(resolved_root))
        || !pia_resolve_path(text.data, text.len, resolved_text,
                             sizeof(resolved_text))) {
        return pia_err_value(pia_str("cannot resolve path"));
    }
    {
        size_t root_len = strlen(resolved_root);
        int within =
            strcmp(resolved_text, resolved_root) == 0 ||
            (strncmp(resolved_text, resolved_root, root_len) == 0 &&
             (root_len == 1 || resolved_text[root_len] == '/'));
        if (!within) {
            return pia_err_value(pia_str("path escapes confinement"));
        }
    }
    return pia_ok_value(pia_str_len(text.data, text.len));
}

PValue pia_file_path_text(PValue path) {
    pia_require_str(path, "file_path_text");
    return path;
}

PValue pia_read_line(void) {
    (void)fflush(stdout);
    PiaBuf buffer;
    pia_buf_init(&buffer);
    int saw_any = 0;
    int current = EOF;
    while ((current = fgetc(stdin)) != EOF) {
        saw_any = 1;
        if (current == '\n') break;
        if (buffer.len >= PIA_MAX_READ_FILE_BYTES) {
            pia_runtime_error("input line too large");
        }
        pia_buf_char(&buffer, (char)current);
    }
    if (!saw_any) return pia_none_value();
    if (buffer.len > 0 && buffer.data[buffer.len - 1] == '\r') {
        buffer.len--;
        buffer.data[buffer.len] = '\0';
    }
    return pia_some_value(pia_buf_to_str(&buffer));
}

/* Overwrite a str/bytes buffer in place (best-effort zeroization
   of the live buffer; aliases sharing it observe the wipe). */
PValue pia_wipe_buffer(PValue value) {
    volatile unsigned char *bytes = NULL;
    if (value.tag != P_STR && value.tag != P_BYTES) pia_fail("wipe requires str or bytes");
    bytes = (volatile unsigned char *)value.data;
    for (size_t index = 0; index < value.len; index++) bytes[index] = 0;
    return pia_unit();
}

PValue pia_read_all(void) {
    (void)fflush(stdout);
    PiaBuf buffer;
    pia_buf_init(&buffer);
    char chunk[4096];
    size_t count = 0;
    while ((count = fread(chunk, 1, sizeof(chunk), stdin)) > 0) {
        if (buffer.len + count > PIA_MAX_READ_FILE_BYTES) pia_runtime_error("stdin input too large");
        pia_buf_add_len(&buffer, chunk, count);
    }
    if (ferror(stdin)) pia_runtime_error("error reading stdin");
    return pia_buf_to_str(&buffer);
}

PValue pia_panic(PValue message) {
    if (message.tag == P_STR) pia_fail2("panic", message.data);
    pia_fail("panic");
}

PValue pia_assert(PValue condition, PValue message) {
    if (!pia_truth(condition)) { if (message.tag == P_STR) pia_fail2("assertion failed", message.data); pia_fail("assertion failed"); }
    return pia_unit();
}

PValue pia_declassify(PValue value, PValue reason, PValue authority) { (void)reason; (void)authority; return value; }

PIA_THREAD_LOCAL PiaExnFrame *pia_exn_top = NULL;

PValue pia_raise(PValue value) {
    if (pia_exn_top != NULL) {
        pia_exn_top->value = value;
        longjmp(pia_exn_top->env, 1);
    }
    PValue rendered = pia_to_str(value);
    if (rendered.tag == P_STR) pia_fail2("raised", rendered.data);
    pia_fail("raised");
}
