#define _GNU_SOURCE 1

#include "pia_runtime.h"
#include "pia_runtime_internal.h"
#include <dlfcn.h>
#include <errno.h>
#include <pthread.h>
#include <stdlib.h>
#include <string.h>

/* TLS client/listener primitives via libssl (dlopen, optional
   dependency), split from pia_runtime.c. */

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

