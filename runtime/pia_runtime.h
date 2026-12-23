#ifndef PIA_RUNTIME_H
#define PIA_RUNTIME_H

/* ABI version of the runtime headers/objects: module objects
   and libpia_runtime.a built against different values are
   not link-compatible. Bump on incompatible changes. */
#define PIA_RUNTIME_ABI_VERSION 1

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stdint.h>
#include <limits.h>
#include <errno.h>
#include <math.h>
#include <setjmp.h>

/* Weak definitions let separately compiled modules share identical
  generated infrastructure (trait dispatch stubs, stdlib bodies, fnptr
   wrappers, module initializers, constructors) without multiple-definition
   link errors. */
#if defined(__GNUC__) || defined(__clang__)
#define PIA_WEAK __attribute__((weak))
#else
#define PIA_WEAK
#endif

typedef enum { P_UNIT, P_BOOL, P_INT, P_FLOAT, P_STR, P_BYTES, P_LIST, P_TUPLE, P_RECORD, P_ENUM, P_EXCEPTION, P_FUNCTION, P_DICTIONARY, P_BUILDER } PiaTag;

typedef struct PValue PValue;
typedef PValue (*PFn)(PValue *, void *);
typedef struct PiaDict PiaDict;

struct PiaDict {
    char *key;
    char *rendered_type_args;
    char **concrete_dispatch_targets;
    size_t concrete_dispatch_count;
    char **associated_type_names;
    char **associated_type_mappings;
    size_t associated_type_count;
    PiaDict **nested;
    size_t nested_count;
};

struct PValue {
    PiaTag tag;
    int bool_value;
    long long int_value;
    double float_value;
    char *data;
    size_t len;
    PValue *items;
    size_t item_count;
    char *name;
    char **field_names;
    PFn function_value;
    void *function_env;
    PiaDict *dictionary_value;
    /* Hash index for map/set collections (NULL = linear scan). */
    void *aux_index;
};

typedef struct PiaExnFrame PiaExnFrame;
struct PiaExnFrame {
    jmp_buf env;
    PiaExnFrame *prev;
    volatile PValue value;
};

extern __thread PiaExnFrame *pia_exn_top;

void pia_gc_init(void);
void pia_gc_register_root(void *slot, size_t size);
void pia_gc_free(void *memory);
void *pia_xmalloc(size_t size);
void *pia_xrealloc(void *pointer, size_t size);
void pia_fail(const char *message);
void pia_fail2(const char *message, const char *detail);
PValue pia_function(PFn fn);
PValue pia_closure(PFn fn, PValue **captures, size_t count);
PValue pia_indirect_call(PValue fn, PValue *args);
PValue pia_spawn(PValue thunk);
PValue pia_thread_pool_new(PValue size);
PValue pia_pool_submit(PValue handle, PValue thunk);
PValue pia_pool_shutdown(PValue handle);
PValue pia_block_on(PValue task_id);
PValue pia_spawn_value(PValue thunk);
PValue pia_await(PValue future_id);
PValue pia_cancel(PValue task_id);
void pia_scope_enter(void);
void pia_scope_exit(void);
PValue pia_channel_new(void);
PValue pia_channel_new_bounded(PValue capacity);
PValue pia_channel_send(PValue channel_id, PValue value);
PValue pia_channel_recv(PValue channel_id);
PValue pia_channel_recv_blocking(PValue channel_id);
PValue pia_channel_close(PValue channel_id);
int pia_channel_try_recv(PValue channel_id, PValue *out);
int pia_future_ready(PValue future_id);
PValue pia_future_result(PValue future_id);
void pia_select_wait(void);
PValue pia_ref(PValue value);
PValue pia_ref_cell(PValue *cell);
PValue pia_deref(PValue reference);
PValue pia_set_field(PValue reference, PValue field_name, PValue value);
PValue pia_set_index(PValue reference, PValue index_value, PValue value);
PValue pia_set_deref(PValue reference, PValue value);
PValue pia_unit(void);
PValue *pia_alloc(void);
PValue pia_bool(int value);
PValue pia_int(long long value);
PValue pia_float(double value);
PValue pia_str_len(const char *data, size_t len);
PValue pia_str(const char *data);
PValue pia_str_lit(const char *data, size_t len);
PValue pia_bytes_len(const char *data, size_t len);
PValue pia_list(size_t count, PValue *items);
PValue pia_list_rest(PValue value, size_t start);
/* Native collections share the P_LIST representation with `name`
   set to "array", "set", or "map" (map items are (key, value) pair
   tuples); plain lists have name NULL. */
PValue pia_array_new(size_t count, PValue *items);
PValue pia_array_push(PValue array, PValue item);
PValue pia_array_reserve(PValue array, PValue capacity);
PValue pia_list_to_array(PValue list);
PValue pia_array_to_list(PValue array);
PValue pia_set_new(size_t count, PValue *items);
PValue pia_map_new(size_t pair_count, PValue *items);
PValue pia_map_get(PValue collection, PValue key);
int pia_map_contains(PValue collection, PValue key);
int pia_set_contains_indexed(PValue collection, PValue key);
PValue pia_iter_items(PValue collection);
PValue pia_tuple(size_t count, PValue *items);
PValue pia_record_new(const char *name, size_t count, const char **field_names, PValue *items);
PValue pia_enum_new(const char *name, size_t count, PValue *items);
PValue pia_exception_new(const char *name, size_t count, PValue *items);
int pia_is_cancelled_exception(PValue value);
PValue pia_clone(PValue value);
int pia_truth(PValue value);
PValue pia_neg(PValue value);
PValue pia_add(PValue left, PValue right);
PValue pia_arith(PValue left, PValue right, int operation);
PValue pia_bitwise(PValue left, PValue right, int operation);
PValue pia_bitnot(PValue value);
int pia_equal(PValue left, PValue right);
int pia_compare(PValue left, PValue right);
PValue pia_field(PValue value, const char *field_name);
void pia_field_set(PValue value, const char *field_name, PValue replacement);
void pia_index_set(PValue collection, PValue index_value, PValue replacement);
PValue pia_index(PValue collection, PValue index_value);
PValue pia_to_str(PValue value);
PValue pia_gc_safepoint(void);
PValue pia_spin_forever(void);
void pia_gc_write_barrier(const void *start, size_t length);
PValue pia_serialize(PValue value);
PValue pia_deserialize_with_schema(PValue text, PValue schema);
PValue pia_print(PValue value);
PValue pia_eprint(PValue value);
PValue pia_read_file(PValue path);
PValue pia_read_file_chunks(PValue path, PValue chunk_size);
PValue pia_write_file(PValue path, PValue content);
PValue pia_file_exists(PValue path);
PValue pia_is_dir(PValue path);
PValue pia_list_dir(PValue path);
PValue pia_make_dir(PValue path);
PValue pia_remove_path(PValue path);
PValue pia_rename_path(PValue from, PValue to);
PValue pia_append_file(PValue path, PValue content);
PValue pia_read_file_bytes(PValue path);
PValue pia_file_stat(PValue path);
PValue pia_get_env(PValue name);
PValue pia_now(void);
PValue pia_now_monotonic_ms(void);
PValue pia_sleep_ms(PValue value);
PValue pia_random_int(PValue minimum, PValue maximum);
PValue pia_tcp_connect(PValue host, PValue port);
PValue pia_tcp_listen(PValue host, PValue port);
PValue pia_tcp_accept(PValue fd);
PValue pia_tcp_send(PValue fd, PValue data);
PValue pia_tcp_recv(PValue fd, PValue max_bytes);
PValue pia_tcp_close(PValue fd);
PValue pia_tcp_local_port(PValue fd);
PValue pia_tls_connect(PValue host, PValue port);
PValue pia_tls_connect_verified(PValue host, PValue port);
PValue pia_tls_send(PValue handle, PValue data);
PValue pia_tls_recv(PValue handle, PValue max_bytes);
PValue pia_tls_close(PValue handle);
PValue pia_tls_listen(PValue port, PValue cert_path, PValue key_path);
PValue pia_tls_accept(PValue handle);
PValue pia_udp_bind(PValue port);
PValue pia_udp_send_to(PValue fd, PValue host, PValue port, PValue data);
PValue pia_udp_recv_from(PValue fd, PValue max_bytes);
PValue pia_set_sock_timeout(PValue fd, PValue milliseconds);
PValue pia_poll_readable(PValue fds, PValue timeout_ms);
int pia_socket_readable(PValue socket, int timeout_ms);
PValue pia_sha256(PValue data);
PValue pia_sha256_stream_new(void);
PValue pia_sha256_stream_update(PValue handle, PValue data);
PValue pia_sha256_stream_final(PValue handle);
PValue pia_aead_enc_new(PValue key, PValue nonce, PValue aad);
PValue pia_aead_dec_new(PValue key, PValue nonce, PValue aad);
PValue pia_aead_stream_update(PValue handle, PValue data);
PValue pia_aead_enc_final(PValue handle);
PValue pia_aead_dec_final(PValue handle, PValue tag);
PValue pia_hmac_sha256(PValue key, PValue data);
PValue pia_pbkdf2_sha256(PValue password, PValue salt, PValue iterations,
                         PValue dklen);
PValue pia_crypto_random_bytes(PValue count);
PValue pia_chacha20_poly1305_encrypt(PValue key, PValue nonce,
                                     PValue plaintext, PValue aad);
PValue pia_chacha20_poly1305_decrypt(PValue key, PValue nonce,
                                     PValue ciphertext, PValue aad);
PValue pia_secret_wrap(PValue value);
PValue pia_untrusted_wrap(PValue value);
PValue pia_tenant_wrap(PValue value);
PValue pia_scoped_wrap(PValue tenant, PValue value);
PValue pia_tenant_id(PValue name);
PValue pia_has_grant(PValue verb, PValue scope);
PValue pia_secure_eq(PValue left, PValue right);
void pia_debug_stmt(const char *file, int line, const char *function_name);
PValue pia_tenant_id_text(PValue tenant);
PValue pia_trusted_wrap(PValue value);
PValue pia_html_escape(PValue text);
PValue pia_sql_template(PValue template);
PValue pia_shell_command(PValue program, PValue args);
PValue pia_shell_command_with_cwd(PValue program, PValue args, PValue cwd);
PValue pia_shell_command_with_env(PValue program, PValue args, PValue env);
PValue pia_exec_argv(PValue command);
PValue pia_run_capture(PValue command);
PValue pia_exec_argv_ex(PValue program, PValue args, PValue cwd, PValue env);
PValue pia_exec_argv_capture(PValue command);
PValue pia_trust_url(PValue host, PValue port, PValue path, PValue allowed);
PValue pia_url_trusted_text(PValue url);
PValue pia_file_path_safe(PValue root, PValue text);
PValue pia_file_path_text(PValue path);
PValue pia_read_line(void);
PValue pia_read_all(void);
PValue pia_ed25519_public(PValue secret);
PValue pia_ed25519_sign(PValue secret, PValue message);
PValue pia_ed25519_verify(PValue public_key, PValue message, PValue signature);
PValue pia_x25519_public(PValue secret);
PValue pia_x25519_shared(PValue secret, PValue peer_public);
PValue pia_argon2id(PValue password, PValue salt, PValue out_len,
                    PValue opslimit, PValue memlimit);
PValue pia_sql_exec(PValue db_path, PValue sql, PValue params);
PValue pia_sql_exec_typed(PValue db_path, PValue sql, PValue params);
PValue pia_sql_query(PValue db_path, PValue sql, PValue params);
PValue pia_sql_query_typed(PValue db_path, PValue sql, PValue params);
PValue pia_wipe_buffer(PValue value);
PValue pia_builder_new(void);
PValue pia_builder_push(PValue builder, PValue chunk);
PValue pia_builder_build(PValue builder);
PValue pia_builder_len(PValue builder);
PValue pia_to_char(PValue value);
PValue pia_char_code(PValue value);
PValue pia_char_at(PValue text, PValue index);
PValue pia_chars(PValue text);
PValue pia_char_lower(PValue value);
PValue pia_char_upper(PValue value);
PValue pia_secure_log(PValue value);
PValue pia_len_value(PValue value);
PValue pia_trim(PValue value);
PValue pia_lower(PValue value);
PValue pia_upper(PValue value);
PValue pia_ends_with(PValue value, PValue suffix);
PValue pia_replace(PValue value, PValue before, PValue after);
PValue pia_split(PValue value, PValue separator);
PValue pia_join(PValue values, PValue separator);
PValue pia_starts_with(PValue value, PValue prefix);
PValue pia_in(PValue needle, PValue haystack);
PValue pia_to_int(PValue value);
PValue pia_try_parse_int(PValue value);
PValue pia_to_float(PValue value);
PValue pia_try_parse_float(PValue value);
PValue pia_panic(PValue message);
PValue pia_assert(PValue condition, PValue message);
PValue pia_declassify(PValue value, PValue reason, PValue authority);
PValue pia_raise(PValue value);
PValue pia_runtime_error(const char *message);
PValue pia_dictionary_from_dispatch_name(const char *dispatch_name);
void pia_dictionary_set_key(PValue dictionary, const char *key);
void pia_dictionary_add_target(PValue dictionary, const char *target);
void pia_dictionary_set_rendered_type_args(PValue dictionary, const char *rendered_type_args);
void pia_dictionary_add_associated_type(PValue dictionary, const char *name, const char *type);
void pia_dictionary_add_nested(PValue dictionary, PValue nested);
int pia_dictionary_has_target(PValue dictionary, const char *target);
int pia_dictionary_key_is(PValue dictionary, const char *key);
int pia_dictionary_rendered_type_args_is(PValue dictionary, const char *rendered_type_args);

#endif
