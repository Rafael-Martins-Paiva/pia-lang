#define _GNU_SOURCE 1

#include "pia_runtime.h"
#include "pia_runtime_internal.h"
#include <errno.h>
#include <fcntl.h>
#include <limits.h>
#include <poll.h>
#include <pthread.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/wait.h>
#include <unistd.h>

/* IFC label wrappers, dynamic privilege grants, and the
   sink builders/executors (HTML/SQL templates, shell commands,
   process execution, trusted URLs, confined paths, stdin reads,
   panic/assert/raise), split from pia_runtime.c. */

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

static int pia_is_path_verb(const char *verb) {
    return verb != NULL
        && (strncmp(verb, "filesystem.", 11) == 0
            || strncmp(verb, "fs.", 3) == 0
            || strcmp(verb, "db.execute") == 0);
}

/* Lexically normalize a path scope (resolving "." and ".." segments
   without touching the filesystem). Grant matching is string-prefix
   based, so without this a grant for data/… also matches the
   request scope "data/../secret" — a confinement escape through the
   very mechanism meant to enforce it. Returns a malloc'd string. */
static char *pia_normalize_scope_path(const char *scope, size_t len) {
    char *out = (char *)malloc(len + 2);
    size_t out_len = 0;
    int absolute = len > 0 && scope[0] == '/';
    size_t index = 0;
    if (out == NULL) return NULL;
    if (absolute) out[out_len++] = '/';
    while (index < len) {
        size_t start = 0;
        size_t component_len = 0;
        while (index < len && scope[index] == '/') index++;
        if (index >= len) break;
        start = index;
        while (index < len && scope[index] != '/') index++;
        component_len = index - start;
        if (component_len == 1 && scope[start] == '.') continue;
        if (component_len == 2 && scope[start] == '.' && scope[start + 1] == '.') {
            size_t root_len = absolute ? 1 : 0;
            if (out_len > root_len) {
                size_t cut = out_len;
                while (cut > root_len && out[cut - 1] != '/') cut--;
                int last_is_dotdot =
                    out_len - cut == 2 && out[cut] == '.' && out[cut + 1] == '.';
                if (!last_is_dotdot) {
                    out_len = cut > root_len ? cut - 1 : cut;
                    continue;
                }
            }
            if (!absolute) {
                if (out_len > 0) out[out_len++] = '/';
                out[out_len++] = '.';
                out[out_len++] = '.';
            }
            continue;
        }
        if (out_len > 0 && out[out_len - 1] != '/') out[out_len++] = '/';
        memcpy(out + out_len, scope + start, component_len);
        out_len += component_len;
    }
    if (out_len == 0) out[out_len++] = '.';
    out[out_len] = '\0';
    return out;
}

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
        size_t entry_len = comma != NULL ? (size_t)(comma - cursor) : strlen(cursor);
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
                if (pia_is_path_verb(grant->verb)) {
                    char *normalized = pia_normalize_scope_path(
                        grant->scope, strlen(grant->scope));
                    if (normalized != NULL) {
                        free(grant->scope);
                        grant->scope = normalized;
                    }
                }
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
    if (strncmp(grant_verb, "filesystem.", 11) == 0 && strncmp(verb, "fs.", 3) == 0)
        return strcmp(grant_verb + 11, verb + 3) == 0;
    if (strncmp(grant_verb, "fs.", 3) == 0 && strncmp(verb, "filesystem.", 11) == 0)
        return strcmp(grant_verb + 3, verb + 11) == 0;
    return 0;
}

static int pia_grant_match_raw(const char *verb, const char *scope, size_t scope_len) {
    for (int index = 0; index < pia_grant_count; index++) {
        PiaGrant *grant = &pia_grants[index];
        size_t grant_scope_len = strlen(grant->scope);
        if (!pia_verb_matches(grant->verb, verb)) continue;
        if (strcmp(grant->scope, "*") == 0) return 1;
        if (grant_scope_len > 0 && grant->scope[grant_scope_len - 1] == '*') {
            size_t prefix_len = grant_scope_len - 1;
            if (scope_len >= prefix_len && (prefix_len == 0 || memcmp(scope, grant->scope, prefix_len) == 0)) return 1;
            continue;
        }
        if (strlen(grant->scope) == scope_len && memcmp(scope, grant->scope, scope_len) == 0) return 1;
    }
    return 0;
}

/* Path-verb scopes are lexically normalized before matching (grant
   scopes were normalized at load), so "data/../secret" can never
   satisfy a data/… grant. Non-path scopes match verbatim. */
static int pia_grant_match(const char *verb, const char *scope, size_t scope_len) {
    if (pia_is_path_verb(verb)) {
        char *normalized = pia_normalize_scope_path(scope, scope_len);
        int matched = 0;
        if (normalized != NULL) {
            matched = pia_grant_match_raw(verb, normalized, strlen(normalized));
            free(normalized);
            return matched;
        }
    }
    return pia_grant_match_raw(verb, scope, scope_len);
}

PValue pia_has_grant(PValue verb_value, PValue scope_value) {
    const char *verb = NULL;
    const char *scope = NULL;
    size_t scope_len = 0;
    if (verb_value.tag != P_STR || scope_value.tag != P_STR) pia_fail("has_grant requires str verb and scope");
    pia_ensure_grants_loaded();
    verb = verb_value.data;
    scope = scope_value.data;
    scope_len = scope_value.len;
    return pia_bool(pia_grant_match(verb, scope, scope_len));
}

/* Enforcement point used by gated primitives. No-ops unless the
   host configured PIA_GRANTS; denies (fatally, like other runtime
   checks) when no grant covers verb+scope. */
void pia_require_grant(const char *verb, PValue scope) {
    pia_ensure_grants_loaded();
    if (!pia_grants_configured) return;
    if ((scope.tag != P_STR && scope.tag != P_BYTES) || (scope.len > 0 && scope.data == NULL))
        pia_fail("privilege denied by PIA_GRANTS host policy: bad scope");
    if (!pia_grant_match(verb, scope.data != NULL ? scope.data : "", scope.len))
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
    if ((left.tag != P_STR && left.tag != P_BYTES) || (right.tag != P_STR && right.tag != P_BYTES) ||
        left.tag != right.tag)
        pia_fail("secure_eq requires two str (or two bytes) values");
    left_len = left.len;
    right_len = right.len;
    longest = left_len > right_len ? left_len : right_len;
    difference = (unsigned char)(left_len != right_len);
    for (size_t index = 0; index < longest; index++) {
        unsigned char left_byte = index < left_len ? (unsigned char)left.data[index] : 0;
        unsigned char right_byte = index < right_len ? (unsigned char)right.data[index] : 0;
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
int pia_contains_byte(const char *data, size_t len, char needle) {
    size_t index = 0;
    for (index = 0; index < len; index++) {
        if (data[index] == needle) return 1;
    }
    return 0;
}

int pia_contains_pair(const char *data, size_t len, char first, char second) {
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
        if (c == '&')
            pia_buf_add(&output, "&amp;");
        else if (c == '<')
            pia_buf_add(&output, "&lt;");
        else if (c == '>')
            pia_buf_add(&output, "&gt;");
        else if (c == '"')
            pia_buf_add(&output, "&quot;");
        else if (c == '\'')
            pia_buf_add(&output, "&#39;");
        else
            pia_buf_char(&output, c);
    }
    return pia_buf_to_str(&output);
}

PValue pia_sql_template(PValue template) {
    pia_require_str(template, "sql_template");
    if (pia_contains_byte(template.data, template.len, '\0')) { return pia_err_value(pia_str("invalid sql template")); }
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
        pia_contains_byte(program.data, program.len, '\t') || pia_contains_byte(program.data, program.len, '\n') ||
        pia_contains_byte(program.data, program.len, '\0')) {
        return pia_err_value(pia_str("invalid program"));
    }
    for (index = 0; index < args.item_count; index++) {
        PValue arg = args.items[index];
        if (arg.tag != P_STR) pia_fail("shell_command arguments must be str");
        if (pia_contains_byte(arg.data, arg.len, '\0')) { return pia_err_value(pia_str("invalid argument")); }
    }
    items = (PValue *)pia_xmalloc(sizeof(PValue) * (args.item_count + 1));
    items[0] = program;
    for (index = 0; index < args.item_count; index++) { items[index + 1] = args.items[index]; }
    result = pia_list(args.item_count + 1, items);
    pia_gc_free(items);
    return pia_ok_value(result);
}

PValue pia_shell_command_with_cwd(PValue program, PValue args, PValue cwd) {
    PValue base = pia_shell_command(program, args);
    if (base.tag == P_ENUM && base.name != NULL && strcmp(base.name, "Err") == 0) return base;
    PValue items[3] = {base.items[0], pia_some_value(cwd), pia_none_value()};
    return pia_ok_value(pia_list(3, items));
}

PValue pia_shell_command_with_env(PValue program, PValue args, PValue env) {
    PValue base = pia_shell_command(program, args);
    if (base.tag == P_ENUM && base.name != NULL && strcmp(base.name, "Err") == 0) return base;
    PValue items[3] = {base.items[0], pia_none_value(), pia_some_value(env)};
    return pia_ok_value(pia_list(3, items));
}

/* Validate cwd/env shapes and embedded NULs in the parent,
   before fork: the child must never be the place a malformed
   command is discovered. Returns an error message or NULL. */
static const char *pia_cwd_env_validate(PValue cwd, PValue env) {
    static const char none_name[] = "None";
    int cwd_none = cwd.tag == P_ENUM && cwd.name != NULL && strcmp(cwd.name, none_name) == 0 && cwd.item_count == 0;
    int cwd_some = cwd.tag == P_ENUM && cwd.name != NULL && strcmp(cwd.name, "Some") == 0 && cwd.item_count == 1;
    if (!cwd_none && !cwd_some) return "invalid cwd";
    if (cwd_some) {
        PValue path = cwd.items[0];
        if (path.tag != P_STR) return "cwd must be str";
        if (path.len == 0 || pia_contains_byte(path.data, path.len, '\0')) return "invalid cwd";
    }
    {
        int env_none = env.tag == P_ENUM && env.name != NULL && strcmp(env.name, none_name) == 0 && env.item_count == 0;
        int env_some = env.tag == P_ENUM && env.name != NULL && strcmp(env.name, "Some") == 0 && env.item_count == 1;
        if (!env_none && !env_some) return "invalid env";
        if (env_some) {
            PValue env_list = env.items[0];
            if (env_list.tag != P_LIST) return "env must be a list of pairs";
            for (size_t i = 0; i < env_list.item_count; i++) {
                PValue pair = env_list.items[i];
                if (pair.tag != P_TUPLE || pair.item_count != 2) return "env entries must be (str, str) pairs";
                if (pair.items[0].tag != P_STR || pair.items[1].tag != P_STR)
                    return "env entries must be (str, str) pairs";
                if (pia_contains_byte(pair.items[0].data, pair.items[0].len, '\0') ||
                    pia_contains_byte(pair.items[1].data, pair.items[1].len, '\0') || pair.items[0].len == 0)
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
    if (program.tag != P_STR || args.tag != P_LIST) { pia_fail("exec_argv requires str program and list args"); }
    if (program.len == 0 || pia_contains_byte(program.data, program.len, '\0')) {
        return pia_err_value(pia_str("invalid program"));
    }
    for (index = 0; index < args.item_count; index++) {
        if (args.items[index].tag != P_STR) { pia_fail("exec_argv requires str arguments"); }
        if (pia_contains_byte(args.items[index].data, args.items[index].len, '\0')) {
            return pia_err_value(pia_str("invalid argument"));
        }
    }
    {
        const char *cwd_env_error = pia_cwd_env_validate(cwd, env);
        if (cwd_env_error != NULL) return pia_err_value(pia_str(cwd_env_error));
    }
    argv = (char **)pia_xmalloc(pia_checked_size_mul(sizeof(char *), pia_checked_size_add(args.item_count, 2)));
    argv[0] = program.data;
    for (index = 0; index < args.item_count; index++) { argv[index + 1] = args.items[index].data; }
    argv[args.item_count + 1] = NULL;

    if (pipe(err_pipe) < 0) {
        pia_gc_free(argv);
        return pia_errno_error(errno);
    }
    if (fcntl(err_pipe[0], F_SETFD, FD_CLOEXEC) < 0 || fcntl(err_pipe[1], F_SETFD, FD_CLOEXEC) < 0) {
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
        if (fcntl(pipe_fds[0], F_SETFD, FD_CLOEXEC) < 0 || fcntl(pipe_fds[1], F_SETFD, FD_CLOEXEC) < 0) {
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
    if (capture) { (void)close(pipe_fds[1]); }
    {
        size_t exec_read = 0;
        while (exec_read < sizeof(exec_errno)) {
            ssize_t count = read(err_pipe[0], (char *)&exec_errno + exec_read, sizeof(exec_errno) - exec_read);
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
        int reaped = 0;
        int child_status = 0;
        /* Poll instead of blocking in read(): if the direct child
           exits but a grandchild inherits the capture pipe, read()
           would wait for EOF that never comes and run_capture would
           hang forever. Once the direct child is reaped and the pipe
           stays idle for one poll round, stop — captured output is
           the child's, not its descendants'. */
        for (;;) {
            struct pollfd pfd;
            int polled = 0;
            pfd.fd = pipe_fds[0];
            pfd.events = POLLIN;
            pfd.revents = 0;
            polled = poll(&pfd, 1, 100);
            if (polled < 0) {
                if (errno == EINTR) {
                    pia_task_check_cancel();
                    continue;
                }
                read_error = errno;
                break;
            }
            if (polled == 0) {
                if (!reaped) {
                    pid_t done = waitpid(pid, &child_status, WNOHANG);
                    if (done == pid) reaped = 1;
                }
                if (reaped) break;
                continue;
            }
            if ((pfd.revents & (POLLIN | POLLHUP)) == 0) break;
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
            int wait_error = reaped ? 0 : pia_wait_child(pid, &child_status);
            status = child_status;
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
        if (read_count == (ssize_t)sizeof(exec_errno)) { return pia_errno_error(exec_errno); }
        int exit_code = 0;
        if (WIFEXITED(status)) {
            exit_code = WEXITSTATUS(status);
        } else if (WIFSIGNALED(status)) {
            exit_code = 128 + WTERMSIG(status);
        } else {
            return pia_err_value(pia_str("command did not exit"));
        }
        PValue stdout_str = pia_buf_to_str(&output_buf);
        PValue tuple_items[2] = {pia_int(exit_code), stdout_str};
        return pia_ok_value(pia_tuple(2, tuple_items));
    } else {
        int wait_error = pia_wait_child(pid, &status);
        pia_gc_free(argv);
        if (wait_error != 0) return pia_errno_error(wait_error);
        if (read_count == (ssize_t)sizeof(exec_errno)) { return pia_errno_error(exec_errno); }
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
static int pia_command_unpack(
    PValue command, PValue *program, PValue *args, PValue *cwd, PValue *env, const char *operation, PValue *error) {
    *cwd = pia_none_value();
    *env = pia_none_value();
    if (command.tag == P_LIST && command.item_count == 3 && command.items[0].tag == P_LIST) {
        PValue argv_list = command.items[0];
        if (argv_list.item_count == 0) {
            *error = pia_err_value(pia_str("empty command"));
            return 0;
        }
        *program = argv_list.items[0];
        *args = pia_list(argv_list.item_count - 1, argv_list.item_count > 1 ? &argv_list.items[1] : NULL);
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
        *args = pia_list(command.item_count - 1, command.item_count > 1 ? &command.items[1] : NULL);
        return 1;
    }
    pia_fail2(operation, "requires ShellCommand");
    return 0;
}

PValue pia_exec_argv(PValue command) {
    PValue program, args, cwd, env, error;
    if (!pia_command_unpack(command, &program, &args, &cwd, &env, "exec_argv requires ShellCommand", &error))
        return error;
    return pia_exec_argv_common(program, args, cwd, env, 0);
}

PValue pia_exec_argv_capture(PValue command) {
    PValue program, args, cwd, env, error;
    if (!pia_command_unpack(command, &program, &args, &cwd, &env, "exec_argv_capture requires ShellCommand", &error))
        return error;
    return pia_exec_argv_common(program, args, cwd, env, 1);
}

static int pia_lower_ascii(char c) {
    if (c >= 'A' && c <= 'Z') return c - 'A' + 'a';
    return (unsigned char)c;
}

static int pia_text_equal_case_insensitive(const char *left, size_t left_len, const char *right, size_t right_len) {
    size_t index = 0;
    if (left_len != right_len) return 0;
    for (index = 0; index < left_len; index++) {
        if (pia_lower_ascii(left[index]) != pia_lower_ascii(right[index])) { return 0; }
    }
    return 1;
}

static int pia_has_prefix_case_insensitive(const char *text, size_t len, const char *prefix) {
    size_t prefix_len = strlen(prefix);
    if (len < prefix_len) return 0;
    return pia_text_equal_case_insensitive(text, prefix_len, prefix, prefix_len);
}

/* Numeric IPv4 forms accepted by getaddrinfo/inet_aton — decimal,
   octal (leading 0), hex (0x), and the 1/2/3-part abbreviations
   (2130706433, 127.1, 0177.0.0.01, 0x7f000001 all mean 127.0.0.1).
   The lexical prefix checks below miss every one of these, which is
   a standing SSRF bypass for trust_url allowlists. */
static int pia_parse_ipv4_part(const char *text, size_t len, uint32_t *out) {
    uint32_t value = 0;
    size_t index = 0;
    int base = 10;
    if (len == 0) return 0;
    if (len > 2 && text[0] == '0' && (text[1] == 'x' || text[1] == 'X')) {
        base = 16;
        index = 2;
    } else if (len > 1 && text[0] == '0') {
        base = 8;
        index = 1;
    }
    if (index >= len) return 0;
    for (; index < len; index++) {
        char c = text[index];
        int digit = 0;
        if (c >= '0' && c <= '9') digit = c - '0';
        else if (base == 16 && c >= 'a' && c <= 'f') digit = c - 'a' + 10;
        else if (base == 16 && c >= 'A' && c <= 'F') digit = c - 'A' + 10;
        else return 0;
        if (digit >= base) return 0;
        if (value > (0xFFFFFFFFu - (uint32_t)digit) / (uint32_t)base) return 0;
        value = value * (uint32_t)base + (uint32_t)digit;
    }
    *out = value;
    return 1;
}

static int pia_ipv4_is_private(uint32_t ip) {
    uint32_t a = (ip >> 24) & 0xffu;
    uint32_t b = (ip >> 16) & 0xffu;
    if (a == 0 || a == 10 || a == 127) return 1;
    if (a == 100 && b >= 64 && b <= 127) return 1;
    if (a == 169 && b == 254) return 1;
    if (a == 172 && b >= 16 && b <= 31) return 1;
    if (a == 192 && b == 168) return 1;
    if (a == 198 && (b == 18 || b == 19)) return 1;
    if (a >= 224) return 1;
    return 0;
}

static int pia_numeric_host_is_private(const char *host, size_t len) {
    uint32_t parts[4];
    int count = 0;
    size_t start = 0;
    size_t index = 0;
    uint32_t ip = 0;
    int part = 0;
    if (pia_has_prefix_case_insensitive(host, len, "::ffff:")) {
        host += 7;
        len -= 7;
    }
    for (index = 0; index <= len; index++) {
        if (index == len || host[index] == '.') {
            if (count >= 4) return 0;
            if (!pia_parse_ipv4_part(host + start, index - start, &parts[count])) return 0;
            count++;
            start = index + 1;
        }
    }
    if (count == 0) return 0;
    for (part = 0; part + 1 < count; part++) {
        if (parts[part] > 255) return 0;
    }
    if (count > 1) {
        int last_bits = 8 * (5 - count);
        uint32_t last_limit = 1u << last_bits;
        if (parts[count - 1] >= last_limit) return 0;
    }
    for (part = 0; part + 1 < count; part++) {
        ip |= parts[part] << (24 - 8 * part);
    }
    ip |= parts[count - 1];
    return pia_ipv4_is_private(ip);
}

static int pia_host_is_local_or_private(const char *host, size_t len) {
    if (len > 0 && host[len - 1] == '.') len--;
    if (pia_text_equal_case_insensitive(host, len, "localhost", 9)) return 1;
    if (pia_text_equal_case_insensitive(host, len, "::1", 3)) return 1;
    if (pia_text_equal_case_insensitive(host, len, "[::1]", 5)) return 1;
    if (len > 0 && host[len - 1] == '.') len--;
    if (pia_numeric_host_is_private(host, len)) return 1;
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
        if (digits > 0 && index < len && host[index] == '.' && second >= 16 && second <= 31) { return 1; }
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
                pia_text_equal_case_insensitive(host + (len - suffix_len), suffix_len, entry.data + 1, suffix_len)) {
                return 1;
            }
        } else if (pia_text_equal_case_insensitive(host, len, entry.data, entry.len)) {
            return 1;
        }
    }
    return 0;
}

PValue pia_trust_url(PValue host, PValue port_value, PValue path, PValue allowed) {
    PiaBuf output;
    int port = 0;
    pia_require_str(host, "trust_url");
    pia_require_str(path, "trust_url");
    if (allowed.tag != P_LIST) pia_fail("trust_url requires list allowlist");
    if (port_value.tag != P_INT) pia_fail("trust_url requires int port");
    if (port_value.int_value < 1 || port_value.int_value > 65535) { return pia_err_value(pia_str("invalid port")); }
    port = (int)port_value.int_value;
    if (host.len == 0 || pia_contains_byte(host.data, host.len, '/') || pia_contains_byte(host.data, host.len, '@') ||
        pia_contains_byte(host.data, host.len, ' ') || pia_contains_byte(host.data, host.len, '\r') ||
        pia_contains_byte(host.data, host.len, '\n') || pia_contains_byte(host.data, host.len, '\0')) {
        return pia_err_value(pia_str("invalid host"));
    }
    if (path.len == 0 || path.data[0] != '/' || pia_contains_byte(path.data, path.len, ' ') ||
        pia_contains_byte(path.data, path.len, '\r') || pia_contains_byte(path.data, path.len, '\n') ||
        pia_contains_byte(path.data, path.len, '\0')) {
        return pia_err_value(pia_str("invalid path"));
    }
    if (pia_host_is_local_or_private(host.data, host.len)) { return pia_err_value(pia_str("host is not allowed")); }
    if (!pia_host_allowed(host.data, host.len, allowed)) { return pia_err_value(pia_str("host not in allowlist")); }
    pia_buf_init(&output);
    pia_buf_add(&output, "http://");
    if (pia_contains_byte(host.data, host.len, ':') && !(host.len > 0 && host.data[0] == '[')) {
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
static int pia_resolve_finish(const char *resolved, const char *suffix, size_t suffix_len, char *out, size_t out_size) {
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

static int pia_resolve_path(const char *data, size_t len, char *out, size_t out_size) {
    char work[PATH_MAX];
    char suffix[PATH_MAX];
    char resolved[PATH_MAX];
    size_t suffix_len = 0;
    if (len == 0 || len >= out_size || len >= PATH_MAX) { return 0; }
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
                if (needed + 1 > sizeof(suffix)) { return 0; }
                memmove(suffix + needed, suffix, suffix_len + 1);
                if (suffix_len > 0) { suffix[component_len] = '/'; }
                memcpy(suffix, component, component_len);
                suffix_len += needed;
            }
            if (slash == work) {
                *slash = '\0';
                /* work is now "" — retry with "/" as the prefix. */
                work[0] = '/';
                work[1] = '\0';
                if (realpath(work, resolved) == NULL) { return 0; }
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
    if (text.len == 0 || pia_contains_byte(text.data, text.len, '\0') || pia_contains_byte(root.data, root.len, '\0')) {
        return pia_err_value(pia_str("invalid path"));
    }
    for (index = 0; index <= text.len; index++) {
        if (index == text.len || text.data[index] == '/') {
            size_t segment_len = index - segment_start;
            if (segment_len == 2 && text.data[segment_start] == '.' && text.data[segment_start + 1] == '.') {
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
    if (!pia_resolve_path(root.data, root.len, resolved_root, sizeof(resolved_root)) ||
        !pia_resolve_path(text.data, text.len, resolved_text, sizeof(resolved_text))) {
        return pia_err_value(pia_str("cannot resolve path"));
    }
    {
        size_t root_len = strlen(resolved_root);
        int within =
            strcmp(resolved_text, resolved_root) == 0 ||
            (strncmp(resolved_text, resolved_root, root_len) == 0 && (root_len == 1 || resolved_text[root_len] == '/'));
        if (!within) { return pia_err_value(pia_str("path escapes confinement")); }
    }
    /* Return the RESOLVED path, not the caller's text: handing back
       the unresolved string let a symlinked ancestor send the
       eventual open() somewhere other than the location that was
       actually confine-checked. The safe read/write primitives
       re-walk this resolved path component-wise with O_NOFOLLOW
       from pinned dirfds (pia_open_confined), so a symlink swapped
       in afterwards — ancestors or final component — fails closed;
       only a rename swap to a different real directory remains. */
    return pia_ok_value(pia_str_len(resolved_text, strlen(resolved_text)));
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
        if (buffer.len >= PIA_MAX_READ_FILE_BYTES) { pia_runtime_error("input line too large"); }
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
    if (!pia_truth(condition)) {
        if (message.tag == P_STR) pia_fail2("assertion failed", message.data);
        pia_fail("assertion failed");
    }
    return pia_unit();
}

PValue pia_declassify(PValue value, PValue reason, PValue authority) {
    (void)reason;
    (void)authority;
    return value;
}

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
