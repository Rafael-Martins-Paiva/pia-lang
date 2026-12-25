#define _GNU_SOURCE 1

#include "pia_runtime.h"
#include "pia_runtime_internal.h"
#include <dlfcn.h>
#include <limits.h>
#include <stdio.h>
#include <pthread.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

/* Cryptographic primitives (SHA-256/HMAC/PBKDF2, ChaCha20-Poly1305
   and streaming variants via libcrypto EVP, Argon2id via libsodium,
   Ed25519/X25519 via libcrypto EVP), split from pia_runtime.c. */

/* Cryptographic primitives behind `std_crypto`: SHA-256 (FIPS 180-4),
   HMAC (RFC 2104), PBKDF2 (RFC 2898), OS randomness, and ChaCha20-Poly1305
   AEAD via libcrypto EVP (RFC 8439; no hand-rolled fallback — without
   libcrypto the AEAD primitives report LibraryUnavailable). Keys,
   digests, and ciphertexts travel as length-preserved binary strings;
   only validated parameter shapes are `Err`, never aborts, and
   authentication failure is an `Err` that releases no plaintext. */
#define PIA_MAX_RANDOM_BYTES ((size_t)1024 * 1024)
/* Aligned with the 2,000,000 cap hash_password/verify_password enforce
   in Pia: a caller-supplied iteration count (e.g. from an encoded
   string at a login endpoint) must not be a CPU-exhaustion dial. */
#define PIA_PBKDF2_MAX_ITERATIONS 2000000LL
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
    0x428a2f98U, 0x71374491U, 0xb5c0fbcfU, 0xe9b5dba5U, 0x3956c25bU, 0x59f111f1U, 0x923f82a4U, 0xab1c5ed5U,
    0xd807aa98U, 0x12835b01U, 0x243185beU, 0x550c7dc3U, 0x72be5d74U, 0x80deb1feU, 0x9bdc06a7U, 0xc19bf174U,
    0xe49b69c1U, 0xefbe4786U, 0x0fc19dc6U, 0x240ca1ccU, 0x2de92c6fU, 0x4a7484aaU, 0x5cb0a9dcU, 0x76f988daU,
    0x983e5152U, 0xa831c66dU, 0xb00327c8U, 0xbf597fc7U, 0xc6e00bf3U, 0xd5a79147U, 0x06ca6351U, 0x14292967U,
    0x27b70a85U, 0x2e1b2138U, 0x4d2c6dfcU, 0x53380d13U, 0x650a7354U, 0x766a0abbU, 0x81c2c92eU, 0x92722c85U,
    0xa2bfe8a1U, 0xa81a664bU, 0xc24b8b70U, 0xc76c51a3U, 0xd192e819U, 0xd6990624U, 0xf40e3585U, 0x106aa070U,
    0x19a4c116U, 0x1e376c08U, 0x2748774cU, 0x34b0bcb5U, 0x391c0cb3U, 0x4ed8aa4aU, 0x5b9cca4fU, 0x682e6ff3U,
    0x748f82eeU, 0x78a5636fU, 0x84c87814U, 0x8cc70208U, 0x90befffaU, 0xa4506cebU, 0xbef9a3f7U, 0xc67178f2U};

static uint32_t pia_rotr32(uint32_t value, unsigned bits) { return (value >> bits) | (value << (32U - bits)); }

static uint32_t pia_load32_be(const unsigned char *bytes) {
    return ((uint32_t)bytes[0] << 24) | ((uint32_t)bytes[1] << 16) | ((uint32_t)bytes[2] << 8) | (uint32_t)bytes[3];
}

static void pia_store32_be(unsigned char *bytes, uint32_t value) {
    bytes[0] = (unsigned char)(value >> 24);
    bytes[1] = (unsigned char)(value >> 16);
    bytes[2] = (unsigned char)(value >> 8);
    bytes[3] = (unsigned char)value;
}

static void pia_sha256_transform(PiaSha256 *ctx, const unsigned char block[64]) {
    uint32_t w[64];
    uint32_t a, b, c, d, e, f, g, h;
    int index = 0;
    for (index = 0; index < 16; index++) { w[index] = pia_load32_be(block + index * 4); }
    for (index = 16; index < 64; index++) {
        uint32_t s0 = pia_rotr32(w[index - 15], 7) ^ pia_rotr32(w[index - 15], 18) ^ (w[index - 15] >> 3);
        uint32_t s1 = pia_rotr32(w[index - 2], 17) ^ pia_rotr32(w[index - 2], 19) ^ (w[index - 2] >> 10);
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
        uint32_t big_s1 = pia_rotr32(e, 6) ^ pia_rotr32(e, 11) ^ pia_rotr32(e, 25);
        uint32_t ch = (e & f) ^ (~e & g);
        uint32_t temp1 = h + big_s1 + ch + pia_sha256_k[index] + w[index];
        uint32_t big_s0 = pia_rotr32(a, 2) ^ pia_rotr32(a, 13) ^ pia_rotr32(a, 22);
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

static void pia_sha256_update(PiaSha256 *ctx, const unsigned char *data, size_t len) {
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
    for (index = 0; index < 8; index++) { ctx->buffer[56 + index] = (unsigned char)(bits >> (56 - index * 8)); }
    pia_sha256_transform(ctx, ctx->buffer);
    for (index = 0; index < 8; index++) { pia_store32_be(out + index * 4, ctx->state[index]); }
}

static void pia_sha256_digest(const unsigned char *data, size_t len, unsigned char out[32]) {
    PiaSha256 ctx;
    pia_sha256_init(&ctx);
    pia_sha256_update(&ctx, data, len);
    pia_sha256_final(&ctx, out);
}

static void pia_hmac_sha256_parts(const unsigned char *key,
                                  size_t key_len,
                                  const unsigned char *first,
                                  size_t first_len,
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
    for (index = 0; index < 64; index++) { pads[index] = (unsigned char)(key_block[index] ^ 0x36); }
    pia_sha256_init(&ctx);
    pia_sha256_update(&ctx, pads, 64);
    pia_sha256_update(&ctx, first, first_len);
    pia_sha256_update(&ctx, second, second_len);
    pia_sha256_final(&ctx, inner);
    for (index = 0; index < 64; index++) { pads[index] = (unsigned char)(key_block[index] ^ 0x5c); }
    pia_sha256_init(&ctx);
    pia_sha256_update(&ctx, pads, 64);
    pia_sha256_update(&ctx, inner, 32);
    pia_sha256_final(&ctx, out);
}

void pia_require_str(PValue value, const char *operation) {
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
    pia_hmac_sha256_parts(
        (const unsigned char *)key.data, key.len, (const unsigned char *)data.data, data.len, NULL, 0, digest);
    return pia_str_len((const char *)digest, 32);
}

PValue pia_pbkdf2_sha256(PValue password, PValue salt, PValue iterations_value, PValue dklen_value) {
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
    if (dklen < 1 || dklen > PIA_PBKDF2_MAX_DKLEN) { return pia_err_value(pia_str("invalid derived key length")); }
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
                              (const unsigned char *)salt.data,
                              salt.len,
                              counter_be,
                              4,
                              u);
        memcpy(t, u, 32);
        for (round = 1; round < iterations; round++) {
            pia_hmac_sha256_parts((const unsigned char *)password.data, password.len, u, 32, NULL, 0, u);
            for (index = 0; index < 32; index++) { t[index] = (unsigned char)(t[index] ^ u[index]); }
        }
        take = (size_t)((dklen - produced) < 32 ? (dklen - produced) : 32);
        pia_buf_add_len(&output, (const char *)t, take);
        produced += (long long)take;
        block_index++;
    }
    return pia_ok_value(pia_buf_to_str(&output));
}

int pia_fill_random(unsigned char *out, size_t len) {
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

PValue pia_crypto_random_bytes(PValue count_value) {
    PiaBuf buffer;
    size_t wanted = 0;
    pia_buf_init(&buffer);
    if (count_value.tag != P_INT) pia_fail("random_bytes requires int count");
    if (count_value.int_value < 0 || count_value.int_value > (long long)PIA_MAX_RANDOM_BYTES) {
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

/* ChaCha20-Poly1305 now runs through libcrypto EVP (loaded in the
   EVP section below); these helpers are its only implementation.
   There is deliberately no hand-rolled fallback: unaudited local
   crypto was the risk being removed. */
static int pia_evp_aead_available(void);
static void *pia_evp_aead_ctx_new(const unsigned char *key, const unsigned char *nonce, const unsigned char *aad, size_t aad_len, int decrypt);
static int pia_evp_aead_update(void *ctx, int decrypt, const unsigned char *in, size_t len, unsigned char *out, size_t *out_len);
static int pia_evp_aead_enc_final(void *ctx, unsigned char tag[16]);
static int pia_evp_aead_dec_final(void *ctx, const unsigned char tag[16]);
static void pia_evp_aead_ctx_free(void *ctx);
static PValue pia_crypto_unavailable(void);
static PValue pia_evp_aead_encrypt_oneshot(PValue key, PValue nonce, PValue plaintext, PValue aad);
static PValue pia_evp_aead_decrypt_oneshot(PValue key, PValue nonce, PValue ciphertext, PValue aad);

static int pia_aead_check_key_nonce(PValue key, PValue nonce, const char *operation) {
    pia_require_str(key, operation);
    pia_require_str(nonce, operation);
    if (key.len != 32) return 0;
    if (nonce.len != 12) return 0;
    return 1;
}

PValue pia_chacha20_poly1305_encrypt(PValue key, PValue nonce, PValue plaintext, PValue aad) {
    if (!pia_aead_check_key_nonce(key, nonce, "chacha20_poly1305_encrypt")) {
        if (key.len != 32) { return pia_err_value(pia_str("key must be 32 bytes")); }
        return pia_err_value(pia_str("nonce must be 12 bytes"));
    }
    pia_require_str(plaintext, "chacha20_poly1305_encrypt");
    pia_require_str(aad, "chacha20_poly1305_encrypt");
    return pia_evp_aead_encrypt_oneshot(key, nonce, plaintext, aad);
}

PValue pia_chacha20_poly1305_decrypt(PValue key, PValue nonce, PValue ciphertext, PValue aad) {
    if (!pia_aead_check_key_nonce(key, nonce, "chacha20_poly1305_decrypt")) {
        if (key.len != 32) { return pia_err_value(pia_str("key must be 32 bytes")); }
        return pia_err_value(pia_str("nonce must be 12 bytes"));
    }
    pia_require_str(ciphertext, "chacha20_poly1305_decrypt");
    pia_require_str(aad, "chacha20_poly1305_decrypt");
    if (ciphertext.len < 16) { return pia_err_value(pia_str("ciphertext too short")); }
    return pia_evp_aead_decrypt_oneshot(key, nonce, ciphertext, aad);
}


/* Streaming hashes/AEAD: fixed handle tables of heap contexts.
   SHA-256 contexts wrap the incremental state directly;
   ChaCha20-Poly1305 streams wrap a libcrypto EVP cipher context
   (AAD fed at creation). Decrypt streams release plaintext before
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

static PiaSha256 *pia_sha256_stream_lookup(PValue handle_value, const char *operation) {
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
    if (handle < 1 || handle > PIA_STREAM_MAX_HANDLES) { return pia_err_value(pia_str("invalid hash context")); }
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
    void *cipher_ctx;
    int decrypt;
    int refs;
    int dead;
} PiaAeadStream;

static PiaAeadStream *pia_aead_handles[PIA_STREAM_MAX_HANDLES];
static pthread_mutex_t pia_aead_stream_lock = PTHREAD_MUTEX_INITIALIZER;

/* Drop one reference; on the last drop of a dead context, free the
   EVP context. Caller holds one reference. */
static void pia_aead_stream_release(PiaAeadStream *stream) {
    int do_free = 0;
    pthread_mutex_lock(&pia_aead_stream_lock);
    stream->refs--;
    do_free = stream->dead && stream->refs <= 0;
    pthread_mutex_unlock(&pia_aead_stream_lock);
    if (do_free) {
        pia_evp_aead_ctx_free(stream->cipher_ctx);
        memset(stream, 0, sizeof(*stream));
        pia_gc_free(stream);
    }
}

static PValue pia_aead_stream_new(PValue key, PValue nonce, PValue aad, int decrypt, const char *operation) {
    PiaAeadStream *stream = NULL;
    int handle = -1;
    if (!pia_aead_check_key_nonce(key, nonce, operation)) {
        return pia_err_value(pia_str("key must be 32 bytes, nonce 12 bytes"));
    }
    pia_require_str(aad, operation);
    if (!pia_evp_aead_available()) return pia_crypto_unavailable();
    stream = (PiaAeadStream *)pia_xmalloc(sizeof(PiaAeadStream));
    memset(stream, 0, sizeof(PiaAeadStream));
    stream->decrypt = decrypt;
    stream->cipher_ctx = pia_evp_aead_ctx_new((const unsigned char *)key.data,
                                              (const unsigned char *)nonce.data,
                                              (const unsigned char *)aad.data,
                                              aad.len,
                                              decrypt);
    if (stream->cipher_ctx == NULL) {
        pia_gc_free(stream);
        return pia_crypto_unavailable();
    }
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

static PiaAeadStream *pia_aead_stream_lookup(PValue handle_value, const char *operation) {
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

static PiaAeadStream *pia_aead_stream_take(PValue handle_value, const char *operation) {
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
    PiaAeadStream *stream = pia_aead_stream_lookup(handle_value, "aead_stream_update");
    unsigned char *out = NULL;
    size_t out_len = 0;
    int ok = 0;
    if (stream == NULL) return pia_err_value(pia_str("invalid AEAD context"));
    pia_require_str(data, "aead_stream_update");
    out = (unsigned char *)pia_xmalloc(data.len > 0 ? data.len : 1);
    ok = pia_evp_aead_update(stream->cipher_ctx,
                              stream->decrypt,
                              (const unsigned char *)data.data,
                              data.len,
                              out,
                              &out_len);
    if (!ok) {
        pia_gc_free(out);
        pia_aead_stream_release(stream);
        return pia_err_value(pia_str("AEAD update failed"));
    }
    {
        PValue result = pia_ok_value(pia_str_len((const char *)out, out_len));
        pia_gc_free(out);
        pia_aead_stream_release(stream);
        return result;
    }
}

PValue pia_aead_enc_final(PValue handle_value) {
    PiaAeadStream *stream = pia_aead_stream_take(handle_value, "aead_enc_final");
    unsigned char tag[16];
    if (stream == NULL) return pia_err_value(pia_str("invalid AEAD context"));
    if (stream->decrypt) {
        pia_aead_stream_release(stream);
        return pia_err_value(pia_str("AEAD context is for decryption"));
    }
    if (!pia_evp_aead_enc_final(stream->cipher_ctx, tag)) {
        pia_aead_stream_release(stream);
        return pia_err_value(pia_str("AEAD finalization failed"));
    }
    pia_aead_stream_release(stream);
    return pia_ok_value(pia_str_len((const char *)tag, 16));
}

PValue pia_aead_dec_final(PValue handle_value, PValue tag_value) {
    PiaAeadStream *stream = NULL;
    if (tag_value.tag != P_STR) pia_fail("aead_dec_final requires str tag");
    if (tag_value.len != 16) { return pia_err_value(pia_str("tag must be 16 bytes")); }
    stream = pia_aead_stream_take(handle_value, "aead_dec_final");
    if (stream == NULL) return pia_err_value(pia_str("invalid AEAD context"));
    if (!stream->decrypt) {
        pia_aead_stream_release(stream);
        return pia_err_value(pia_str("AEAD context is for encryption"));
    }
    if (!pia_evp_aead_dec_final(stream->cipher_ctx, (const unsigned char *)tag_value.data)) {
        pia_aead_stream_release(stream);
        return pia_err_value(pia_str("authentication failed"));
    }
    pia_aead_stream_release(stream);
    return pia_ok_value(pia_unit());
}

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
typedef int (*PiaFnDigestInit)(PiaEvpCtx *, void **, const void *, void *, PiaEvpPkey *);
typedef int (*PiaFnDigestUpdate)(PiaEvpCtx *, const void *, size_t);
typedef int (*PiaFnDigestFinal)(PiaEvpCtx *, unsigned char *, size_t *);
typedef int (*PiaFnDigestVerifyFinal)(PiaEvpCtx *, const unsigned char *, size_t);
typedef int (*PiaFnDigestSign)(PiaEvpCtx *, unsigned char *, size_t *, const unsigned char *, size_t);
typedef int (*PiaFnDigestVerify)(PiaEvpCtx *, const unsigned char *, size_t, const unsigned char *, size_t);
typedef void (*PiaFnPkeyFree)(PiaEvpPkey *);
typedef PiaEvpCtx *(*PiaFnPkeyCtxNew)(PiaEvpPkey *, void *);
typedef int (*PiaFnDeriveInit)(PiaEvpCtx *);
typedef int (*PiaFnDeriveSetPeer)(PiaEvpCtx *, PiaEvpPkey *);
typedef int (*PiaFnDerive)(PiaEvpCtx *, unsigned char *, size_t *);
typedef void *PiaEvpCipher;
typedef PiaEvpCipher *(*PiaFnCipherFetch)(void *, const char *, const char *);
typedef int (*PiaFnCipherInit)(PiaEvpCtx *, PiaEvpCipher *, void *, const unsigned char *, const unsigned char *);
typedef int (*PiaFnCipherUpdate)(PiaEvpCtx *, unsigned char *, int *, const unsigned char *, int);
typedef int (*PiaFnCipherFinal)(PiaEvpCtx *, unsigned char *, int *);
typedef long (*PiaFnCipherCtrl)(PiaEvpCtx *, int, long, void *);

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
    PiaFnCipherFetch cipher_fetch;
    PiaFnCtxNew cipher_ctx_new;
    PiaFnCtxFree cipher_ctx_free;
    PiaFnCipherInit enc_init;
    PiaFnCipherInit dec_init;
    PiaFnCipherUpdate enc_update;
    PiaFnCipherUpdate dec_update;
    PiaFnCipherFinal enc_final;
    PiaFnCipherFinal dec_final;
    PiaFnCipherCtrl cipher_ctrl;
    PiaEvpCipher *cipher;
    int aead_available;
} PiaCryptoDl;

static PiaCryptoDl pia_crypto_dl;
static pthread_once_t pia_crypto_once = PTHREAD_ONCE_INIT;

#define PIA_CRYPTO_LOAD(field, name)                                                                                   \
    do {                                                                                                               \
        void *pia_sym = dlsym(pia_crypto_handle, name);                                                                \
        if (pia_sym != NULL) memcpy(&pia_crypto_dl.field, &pia_sym, sizeof(pia_sym));                                  \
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
    PIA_CRYPTO_LOAD(cipher_fetch, "EVP_CIPHER_fetch");
    PIA_CRYPTO_LOAD(cipher_ctx_new, "EVP_CIPHER_CTX_new");
    PIA_CRYPTO_LOAD(cipher_ctx_free, "EVP_CIPHER_CTX_free");
    PIA_CRYPTO_LOAD(enc_init, "EVP_EncryptInit_ex");
    PIA_CRYPTO_LOAD(dec_init, "EVP_DecryptInit_ex");
    PIA_CRYPTO_LOAD(enc_update, "EVP_EncryptUpdate");
    PIA_CRYPTO_LOAD(dec_update, "EVP_DecryptUpdate");
    PIA_CRYPTO_LOAD(enc_final, "EVP_EncryptFinal_ex");
    PIA_CRYPTO_LOAD(dec_final, "EVP_DecryptFinal_ex");
    PIA_CRYPTO_LOAD(cipher_ctrl, "EVP_CIPHER_CTX_ctrl");
    pia_crypto_dl.available =
        pia_crypto_dl.new_private != NULL && pia_crypto_dl.new_public != NULL && pia_crypto_dl.get_public != NULL &&
        pia_crypto_dl.ctx_new != NULL && pia_crypto_dl.ctx_free != NULL && pia_crypto_dl.sign_init != NULL &&
        pia_crypto_dl.verify_init != NULL && pia_crypto_dl.sign_oneshot != NULL &&
        pia_crypto_dl.verify_oneshot != NULL && pia_crypto_dl.pkey_free != NULL && pia_crypto_dl.pkey_ctx_new != NULL &&
        pia_crypto_dl.derive_init != NULL && pia_crypto_dl.derive_set_peer != NULL && pia_crypto_dl.derive != NULL;
    pia_crypto_dl.aead_available =
        pia_crypto_dl.cipher_fetch != NULL && pia_crypto_dl.cipher_ctx_new != NULL &&
        pia_crypto_dl.cipher_ctx_free != NULL && pia_crypto_dl.enc_init != NULL && pia_crypto_dl.dec_init != NULL &&
        pia_crypto_dl.enc_update != NULL && pia_crypto_dl.dec_update != NULL && pia_crypto_dl.enc_final != NULL &&
        pia_crypto_dl.dec_final != NULL && pia_crypto_dl.cipher_ctrl != NULL;
    if (pia_crypto_dl.aead_available) {
        pia_crypto_dl.cipher = pia_crypto_dl.cipher_fetch(NULL, "CHACHA20-POLY1305", NULL);
        if (pia_crypto_dl.cipher == NULL) pia_crypto_dl.aead_available = 0;
    }
}

#undef PIA_CRYPTO_LOAD

static int pia_crypto_available(void) {
    pthread_once(&pia_crypto_once, pia_crypto_load_once);
    return pia_crypto_dl.available;
}

static PValue pia_crypto_unavailable(void) { return pia_err_value(pia_str("crypto library unavailable (libcrypto)")); }

/* EVP_CTRL_AEAD_* codes (stable OpenSSL ABI, evp.h). */
#define PIA_EVP_CTRL_AEAD_SET_IVLEN 0x9
#define PIA_EVP_CTRL_AEAD_GET_TAG 0x10
#define PIA_EVP_CTRL_AEAD_SET_TAG 0x11

static int pia_evp_aead_available(void) {
    pthread_once(&pia_crypto_once, pia_crypto_load_once);
    return pia_crypto_dl.aead_available;
}

static void *pia_evp_aead_ctx_new(const unsigned char *key, const unsigned char *nonce, const unsigned char *aad, size_t aad_len, int decrypt) {
    PiaEvpCtx *ctx = NULL;
    int aad_out_len = 0;
    if (!pia_evp_aead_available()) return NULL;
    ctx = pia_crypto_dl.cipher_ctx_new();
    if (ctx == NULL) return NULL;
    if (decrypt) {
        if (pia_crypto_dl.dec_init(ctx, pia_crypto_dl.cipher, NULL, NULL, NULL) != 1) goto fail;
        if (pia_crypto_dl.cipher_ctrl(ctx, PIA_EVP_CTRL_AEAD_SET_IVLEN, 12, NULL) < 1) goto fail;
        if (pia_crypto_dl.dec_init(ctx, NULL, NULL, key, nonce) != 1) goto fail;
        if (aad_len > 0 && pia_crypto_dl.dec_update(ctx, NULL, &aad_out_len, aad, (int)aad_len) != 1) goto fail;
    } else {
        if (pia_crypto_dl.enc_init(ctx, pia_crypto_dl.cipher, NULL, NULL, NULL) != 1) goto fail;
        if (pia_crypto_dl.cipher_ctrl(ctx, PIA_EVP_CTRL_AEAD_SET_IVLEN, 12, NULL) < 1) goto fail;
        if (pia_crypto_dl.enc_init(ctx, NULL, NULL, key, nonce) != 1) goto fail;
        if (aad_len > 0 && pia_crypto_dl.enc_update(ctx, NULL, &aad_out_len, aad, (int)aad_len) != 1) goto fail;
    }
    return ctx;
fail:
    pia_crypto_dl.cipher_ctx_free(ctx);
    return NULL;
}

static int pia_evp_aead_update(void *ctx, int decrypt, const unsigned char *in, size_t len, unsigned char *out, size_t *out_len) {
    int produced = 0;
    int ok = decrypt ? pia_crypto_dl.dec_update((PiaEvpCtx *)ctx, out, &produced, in, (int)len)
                     : pia_crypto_dl.enc_update((PiaEvpCtx *)ctx, out, &produced, in, (int)len);
    if (ok != 1) return 0;
    *out_len = (size_t)produced;
    return 1;
}

static int pia_evp_aead_enc_final(void *ctx, unsigned char tag[16]) {
    unsigned char scratch[1];
    int final_len = 0;
    if (pia_crypto_dl.enc_final((PiaEvpCtx *)ctx, scratch, &final_len) != 1) return 0;
    if (pia_crypto_dl.cipher_ctrl((PiaEvpCtx *)ctx, PIA_EVP_CTRL_AEAD_GET_TAG, 16, tag) < 1) return 0;
    return 1;
}

static int pia_evp_aead_dec_final(void *ctx, const unsigned char tag[16]) {
    unsigned char scratch[1];
    int final_len = 0;
    if (pia_crypto_dl.cipher_ctrl((PiaEvpCtx *)ctx, PIA_EVP_CTRL_AEAD_SET_TAG, 16, (void *)tag) < 1) return 0;
    return pia_crypto_dl.dec_final((PiaEvpCtx *)ctx, scratch, &final_len) == 1;
}

static void pia_evp_aead_ctx_free(void *ctx) {
    if (ctx != NULL) pia_crypto_dl.cipher_ctx_free((PiaEvpCtx *)ctx);
}

static PValue pia_evp_aead_encrypt_oneshot(PValue key, PValue nonce, PValue plaintext, PValue aad) {
    void *ctx = NULL;
    unsigned char *out = NULL;
    unsigned char tag[16];
    size_t out_len = 0;
    PiaBuf result;
    if (!pia_evp_aead_available()) return pia_crypto_unavailable();
    ctx = pia_evp_aead_ctx_new((const unsigned char *)key.data,
                               (const unsigned char *)nonce.data,
                               (const unsigned char *)aad.data,
                               aad.len,
                               0);
    if (ctx == NULL) return pia_crypto_unavailable();
    out = (unsigned char *)pia_xmalloc(plaintext.len > 0 ? plaintext.len : 1);
    if (!pia_evp_aead_update(ctx, 0, (const unsigned char *)plaintext.data, plaintext.len, out, &out_len)
        || !pia_evp_aead_enc_final(ctx, tag)) {
        pia_gc_free(out);
        pia_evp_aead_ctx_free(ctx);
        return pia_err_value(pia_str("chacha20-poly1305 encryption failed"));
    }
    pia_evp_aead_ctx_free(ctx);
    pia_buf_init(&result);
    pia_buf_add_len(&result, (const char *)out, out_len);
    pia_buf_add_len(&result, (const char *)tag, 16);
    pia_gc_free(out);
    return pia_ok_value(pia_buf_to_str(&result));
}

static PValue pia_evp_aead_decrypt_oneshot(PValue key, PValue nonce, PValue ciphertext, PValue aad) {
    void *ctx = NULL;
    unsigned char *out = NULL;
    size_t ciphertext_len = ciphertext.len - 16;
    size_t out_len = 0;
    PValue result;
    if (!pia_evp_aead_available()) return pia_crypto_unavailable();
    ctx = pia_evp_aead_ctx_new((const unsigned char *)key.data,
                               (const unsigned char *)nonce.data,
                               (const unsigned char *)aad.data,
                               aad.len,
                               1);
    if (ctx == NULL) return pia_crypto_unavailable();
    out = (unsigned char *)pia_xmalloc(ciphertext_len > 0 ? ciphertext_len : 1);
    if (!pia_evp_aead_update(ctx,
                              1,
                              (const unsigned char *)ciphertext.data,
                              ciphertext_len,
                              out,
                              &out_len)
        || !pia_evp_aead_dec_final(ctx, (const unsigned char *)ciphertext.data + ciphertext_len)) {
        pia_gc_free(out);
        pia_evp_aead_ctx_free(ctx);
        return pia_err_value(pia_str("authentication failed"));
    }
    pia_evp_aead_ctx_free(ctx);
    result = pia_ok_value(pia_str_len((const char *)out, out_len));
    pia_gc_free(out);
    return result;
}

#define PIA_NID_X25519 1034
#define PIA_NID_ED25519 1087

typedef int (*PiaFnPwhash)(unsigned char *,
                           unsigned long long,
                           const char *,
                           unsigned long long,
                           const unsigned char *,
                           unsigned long long,
                           size_t,
                           int);

static PiaFnPwhash pia_sodium_pwhash = NULL;
static pthread_once_t pia_sodium_once = PTHREAD_ONCE_INIT;

static void pia_sodium_load_once(void) {
    void *handle = pia_dlopen_fallback("libsodium.so.23", "libsodium.so");
    if (handle != NULL) {
        void *pia_sym = dlsym(handle, "crypto_pwhash");
        if (pia_sym != NULL) memcpy(&pia_sodium_pwhash, &pia_sym, sizeof(pia_sym));
    }
}

static int pia_sodium_available(void) {
    pthread_once(&pia_sodium_once, pia_sodium_load_once);
    return pia_sodium_pwhash != NULL;
}

PValue pia_argon2id(PValue password, PValue salt, PValue out_len_value, PValue ops_value, PValue mem_value) {
    unsigned char *derived = NULL;
    int ok = 0;
    if (!pia_sodium_available()) { return pia_err_value(pia_str("crypto library unavailable (libsodium)")); }
    pia_require_str(password, "argon2id");
    pia_require_str(salt, "argon2id");
    if (salt.len != 16) { return pia_err_value(pia_str("argon2id salt must be 16 bytes")); }
    if (out_len_value.tag != P_INT || ops_value.tag != P_INT || mem_value.tag != P_INT) {
        pia_fail("argon2id requires int length and limits");
    }
    /* Memory cap lowered from 4 GiB to 512 MiB: ops/mem are
       caller-chosen work factors, and an unbounded memlimit is a
       one-call OOM. Interactive Argon2id needs far less. */
    if (out_len_value.int_value <= 0 || out_len_value.int_value > (long long)PIA_MAX_RANDOM_BYTES ||
        ops_value.int_value <= 0 || ops_value.int_value > 100000 || mem_value.int_value <= 0 ||
        mem_value.int_value > 536870912LL) {
        return pia_err_value(pia_str("invalid argon2id parameters"));
    }
    derived = (unsigned char *)pia_xmalloc((size_t)out_len_value.int_value);
    /* crypto_pwhash_ALG_ARGON2ID13 = 2 */
    ok = pia_sodium_pwhash(derived,
                           (unsigned long long)out_len_value.int_value,
                           password.data,
                           (unsigned long long)password.len,
                           (const unsigned char *)salt.data,
                           (unsigned long long)ops_value.int_value,
                           (size_t)mem_value.int_value,
                           2) == 0;
    if (!ok) {
        memset(derived, 0, (size_t)out_len_value.int_value);
        pia_gc_free(derived);
        return pia_err_value(pia_str("argon2id derivation failed"));
    }
    {
        PValue result = pia_str_len((const char *)derived, (size_t)out_len_value.int_value);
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
static PValue pia_evp_raw_public(PValue secret, int nid, const char *operation, const char *display) {
    PiaEvpPkey pkey = NULL;
    unsigned char pub[32];
    size_t pub_len = sizeof(pub);
    if (!pia_crypto_available()) return pia_crypto_unavailable();
    pia_require_str(secret, operation);
    if (secret.len != 32) return pia_err_concat(display, " secret key must be 32 bytes");
    pkey = pia_crypto_dl.new_private(nid, NULL, (const unsigned char *)secret.data, 32);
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
    if (secret.len != 32) { return pia_err_value(pia_str("ed25519 secret key must be 32 bytes")); }
    pkey = pia_crypto_dl.new_private(PIA_NID_ED25519, NULL, (const unsigned char *)secret.data, 32);
    if (pkey == NULL) return pia_err_value(pia_str("ed25519 key rejected"));
    ctx = pia_crypto_dl.ctx_new();
    if (ctx != NULL && pia_crypto_dl.sign_init(ctx, NULL, NULL, NULL, pkey) == 1 &&
        pia_crypto_dl.sign_oneshot(ctx, signature, &signature_len, (const unsigned char *)message.data, message.len) ==
            1 &&
        signature_len == 64) {
        ok = 1;
    }
    if (ctx != NULL) pia_crypto_dl.ctx_free(ctx);
    pia_crypto_dl.pkey_free(pkey);
    if (!ok) return pia_err_value(pia_str("ed25519 signing failed"));
    return pia_ok_value(pia_str_len((const char *)signature, 64));
}

PValue pia_ed25519_verify(PValue public_key, PValue message, PValue signature) {
    PiaEvpPkey pkey = NULL;
    PiaEvpCtx *ctx = NULL;
    int verified = 0;
    if (!pia_crypto_available()) return pia_bool(0);
    pia_require_str(public_key, "ed25519_verify");
    pia_require_str(message, "ed25519_verify");
    pia_require_str(signature, "ed25519_verify");
    if (public_key.len != 32 || signature.len != 64) return pia_bool(0);
    pkey = pia_crypto_dl.new_public(PIA_NID_ED25519, NULL, (const unsigned char *)public_key.data, 32);
    if (pkey == NULL) return pia_bool(0);
    ctx = pia_crypto_dl.ctx_new();
    if (ctx != NULL && pia_crypto_dl.verify_init(ctx, NULL, NULL, NULL, pkey) == 1 &&
        pia_crypto_dl.verify_oneshot(
            ctx, (const unsigned char *)signature.data, 64, (const unsigned char *)message.data, message.len) == 1) {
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
    if (secret.len != 32 || peer_public.len != 32) { return pia_err_value(pia_str("x25519 keys must be 32 bytes")); }
    priv = pia_crypto_dl.new_private(PIA_NID_X25519, NULL, (const unsigned char *)secret.data, 32);
    peer = pia_crypto_dl.new_public(PIA_NID_X25519, NULL, (const unsigned char *)peer_public.data, 32);
    if (priv != NULL && peer != NULL) {
        ctx = pia_crypto_dl.pkey_ctx_new(priv, NULL);
        if (ctx != NULL && pia_crypto_dl.derive_init(ctx) == 1 && pia_crypto_dl.derive_set_peer(ctx, peer) == 1 &&
            pia_crypto_dl.derive(ctx, shared, &shared_len) == 1 && shared_len == 32) {
            /* Reject low-order peer keys explicitly: an all-zero shared
               secret is a known constant, not a secret. (Whether the
               EVP layer rejects it is version-dependent; do not rely
               on it — this is the classic X25519 invalid-curve check,
               cf. libsodium's crypto_scalarmult.) */
            unsigned char any_nonzero = 0;
            int byte_index = 0;
            for (byte_index = 0; byte_index < 32; byte_index++) {
                any_nonzero = (unsigned char)(any_nonzero | shared[byte_index]);
            }
            ok = any_nonzero != 0;
        }
    }
    if (ctx != NULL) pia_crypto_dl.ctx_free(ctx);
    if (peer != NULL) pia_crypto_dl.pkey_free(peer);
    if (priv != NULL) pia_crypto_dl.pkey_free(priv);
    if (!ok) return pia_err_value(pia_str("x25519 agreement failed"));
    return pia_ok_value(pia_str_len((const char *)shared, 32));
}
#else
PValue pia_argon2id(PValue password, PValue salt, PValue out_len, PValue opslimit, PValue memlimit) {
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
static PValue pia_crypto_unavailable(void) { return pia_err_value(pia_str("crypto library unavailable (libcrypto)")); }
static int pia_evp_aead_available(void) { return 0; }
static void *pia_evp_aead_ctx_new(const unsigned char *key, const unsigned char *nonce, const unsigned char *aad, size_t aad_len, int decrypt) {
    (void)key;
    (void)nonce;
    (void)aad;
    (void)aad_len;
    (void)decrypt;
    return NULL;
}
static int pia_evp_aead_update(void *ctx, int decrypt, const unsigned char *in, size_t len, unsigned char *out, size_t *out_len) {
    (void)ctx;
    (void)decrypt;
    (void)in;
    (void)len;
    (void)out;
    (void)out_len;
    return 0;
}
static int pia_evp_aead_enc_final(void *ctx, unsigned char tag[16]) {
    (void)ctx;
    (void)tag;
    return 0;
}
static int pia_evp_aead_dec_final(void *ctx, const unsigned char tag[16]) {
    (void)ctx;
    (void)tag;
    return 0;
}
static void pia_evp_aead_ctx_free(void *ctx) { (void)ctx; }
static PValue pia_evp_aead_encrypt_oneshot(PValue key, PValue nonce, PValue plaintext, PValue aad) {
    (void)key;
    (void)nonce;
    (void)plaintext;
    (void)aad;
    return pia_crypto_unavailable();
}
static PValue pia_evp_aead_decrypt_oneshot(PValue key, PValue nonce, PValue ciphertext, PValue aad) {
    (void)key;
    (void)nonce;
    (void)ciphertext;
    (void)aad;
    return pia_crypto_unavailable();
}
#endif
