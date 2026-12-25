#define _GNU_SOURCE 1

#include "pia_runtime.h"
#include "pia_runtime_internal.h"
#include <dlfcn.h>
#include <errno.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

/* Core runtime: failure reporting (pia_fail), the ABI stamp,
   public print sinks, and helpers shared by every other runtime
   translation unit (Ok/Err/Some constructors, C-string and
   errno validators, dlopen fallback). Domain primitives live in
   pia_runtime_io.c / _net.c / _tls.c / _crypto.c / _sql.c /
   _sec.c; every pia_runtime*.c file in this directory is built. */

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
        if (strncmp(name, "pia_fnptr_", 10) == 0)
            prefix = name + 10;
        else if (strncmp(name, "pia_fn_", 7) == 0)
            prefix = name + 7;
        else if (strcmp(name, "main") != 0)
            continue;
        else
            prefix = name;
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
static void pia_print_backtrace(void) {}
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

void *pia_dlopen_fallback(const char *first, const char *second) {
    void *handle = dlopen(first, RTLD_LAZY);
    if (handle == NULL) handle = dlopen(second, RTLD_LAZY);
    return handle;
}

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

PValue pia_print(PValue value) { return pia_print_to(stdout, value, 0); }

/* The authorized secret sink writes to stderr, never to the stdout
   data plane: public output (`print`) stays separable from audit
   logs by stream, mirroring the sink distinction in the checker. */
PValue pia_secure_log(PValue value) { return pia_print_to(stderr, value, 0); }

/* Public diagnostic output on stderr: same confidential-sink rules
   as `print` (enforced in the checker), separate stream so errors
   stay visible when stdout is redirected. */
PValue pia_eprint(PValue value) { return pia_print_to(stderr, value, 1); }

PValue pia_len_value(PValue value) { return pia_int((long long)pia_len(value)); }
PValue pia_ok_value(PValue value) {
    PValue items[1] = {value};
    return pia_enum_new("Ok", 1, items);
}

PValue pia_err_value(PValue value) {
    PValue items[1] = {value};
    return pia_enum_new("Err", 1, items);
}

PValue pia_some_value(PValue value) {
    PValue items[1] = {value};
    return pia_enum_new("Some", 1, items);
}

PValue pia_none_value(void) { return pia_enum_new("None", 0, NULL); }

void pia_require_cstr(PValue value, const char *operation) {
    if (value.tag != P_STR) pia_fail2(operation, "requires str");
    if (value.len != 0 && memchr(value.data, '\0', value.len) != NULL) pia_fail2(operation, "embedded NUL in string");
}

PValue pia_errno_error(int error_number) {
    const char *message = error_number != 0 ? strerror(error_number) : NULL;
    return pia_err_value(pia_str(message != NULL ? message : "unknown error"));
}
