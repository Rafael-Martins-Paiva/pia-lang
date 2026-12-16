#include "pia_runtime.h"
#include "pia_runtime_internal.h"
#include <time.h>



void pia_fail(const char *message) {
    fprintf(stderr, "pia runtime error: %s\n", message);
    exit(1);
}

void pia_fail2(const char *message, const char *detail) {
    fprintf(stderr, "pia runtime error: %s: %s\n", message, detail);
    exit(1);
}



PValue pia_print(PValue value) {
    if (value.tag == P_STR || value.tag == P_BYTES) { if (value.len) fwrite(value.data, 1, value.len, stdout); }
    else { PValue rendered = pia_to_str(value); if (rendered.len) fwrite(rendered.data, 1, rendered.len, stdout); }
    putchar('\n');
    return pia_unit();
}

/* The authorized secret sink writes to stderr, never to the stdout
   data plane: public output (`print`) stays separable from audit
   logs by stream, mirroring the sink distinction in the checker. */
PValue pia_secure_log(PValue value) {
    if (value.tag == P_STR || value.tag == P_BYTES) { if (value.len) fwrite(value.data, 1, value.len, stderr); }
    else { PValue rendered = pia_to_str(value); if (rendered.len) fwrite(rendered.data, 1, rendered.len, stderr); }
    fputc('\n', stderr);
    (void)fflush(stderr);
    return pia_unit();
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

PValue pia_read_file(PValue path) {
    pia_require_cstr(path, "read_file");
    FILE *file = fopen(path.data, "rb");
    if (file == NULL) return pia_errno_error(errno);
    PiaBuf buffer;
    pia_buf_init(&buffer);
    char chunk[4096];
    size_t count = 0;
    while ((count = fread(chunk, 1, sizeof(chunk), file)) > 0) {
        if (buffer.len + count > PIA_MAX_READ_FILE_BYTES) {
            (void)fclose(file);
            return pia_err_value(pia_str("file too large"));
        }
        pia_buf_add_len(&buffer, chunk, count);
    }
    if (ferror(file)) {
        int error_number = errno;
        (void)fclose(file);
        return pia_errno_error(error_number);
    }
    (void)fclose(file);
    return pia_ok_value(pia_buf_to_str(&buffer));
}

PValue pia_write_file(PValue path, PValue content) {
    pia_require_cstr(path, "write_file");
    if (content.tag != P_STR) pia_fail("write_file requires str content");
    FILE *file = fopen(path.data, "wb");
    if (file == NULL) return pia_errno_error(errno);
    if (content.len != 0 && fwrite(content.data, 1, content.len, file) != content.len) {
        int error_number = errno;
        (void)fclose(file);
        return pia_errno_error(error_number);
    }
    if (fclose(file) != 0) return pia_errno_error(errno);
    return pia_ok_value(pia_unit());
}

PValue pia_get_env(PValue name) {
    pia_require_cstr(name, "get_env");
    if (name.len == 0) return pia_none_value();
    const char *value = getenv(name.data);
    if (value == NULL) return pia_none_value();
    return pia_some_value(pia_str(value));
}

PValue pia_now(void) { return pia_int((long long)time(NULL)); }

static unsigned long long pia_random_u64(void) {
    /* Fail closed: when no operating-system randomness source is
       available the `rng` capability must not silently degrade to a
       predictable PRNG (time/clock-seeded `rand()`), whose output an
       attacker who knows roughly when the process started can
       reconstruct. */
    unsigned char bytes[8];
    FILE *source = fopen("/dev/urandom", "rb");
    if (source == NULL) pia_fail("no OS randomness source available");
    size_t got = 0;
    while (got < sizeof(bytes)) {
        size_t count = fread(bytes + got, 1, sizeof(bytes) - got, source);
        if (count == 0) {
            (void)fclose(source);
            pia_fail("no OS randomness source available");
        }
        got += count;
    }
    (void)fclose(source);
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

PValue pia_read_line(void) {
    (void)fflush(stdout);
    PiaBuf buffer;
    pia_buf_init(&buffer);
    int saw_any = 0;
    int current = EOF;
    while ((current = fgetc(stdin)) != EOF) {
        saw_any = 1;
        if (current == '\n') break;
        pia_buf_char(&buffer, (char)current);
    }
    if (!saw_any) return pia_none_value();
    if (buffer.len > 0 && buffer.data[buffer.len - 1] == '\r') {
        buffer.len--;
        buffer.data[buffer.len] = '\0';
    }
    return pia_some_value(pia_buf_to_str(&buffer));
}

PValue pia_panic(PValue message) {
    if (message.tag == P_STR) pia_fail2("panic", message.data);
    pia_fail("panic"); return pia_unit();
}

PValue pia_assert(PValue condition, PValue message) {
    if (!pia_truth(condition)) { if (message.tag == P_STR) pia_fail2("assertion failed", message.data); pia_fail("assertion failed"); }
    return pia_unit();
}

PValue pia_declassify(PValue value, PValue reason, PValue authority) { (void)reason; (void)authority; return value; }

__thread PiaExnFrame *pia_exn_top = NULL;

PValue pia_raise(PValue value) {
    if (pia_exn_top != NULL) {
        pia_exn_top->value = value;
        longjmp(pia_exn_top->env, 1);
    }
    PValue rendered = pia_to_str(value);
    if (rendered.tag == P_STR) pia_fail2("raised", rendered.data);
    pia_fail("raised"); return pia_unit();
}
