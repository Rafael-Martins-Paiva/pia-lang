#define _POSIX_C_SOURCE 200809L

#include "pia_runtime.h"
#include "pia_runtime_internal.h"
#include <dirent.h>
#include <errno.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <time.h>

/* Filesystem, environment, time and OS-randomness primitives
   behind std_fs/std_env/std_time/std_rng (split from
   pia_runtime.c; see the header there). */

/* Reading is bounded so a hostile or mistaken path cannot exhaust
   memory before the allocation checks abort the process. */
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

